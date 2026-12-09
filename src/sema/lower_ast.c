// Copyright (c) 2024, The paw Authors. All rights reserved.
// This source code is licensed under the MIT License, which can be found in
// LICENSE.md. See AUTHORS.md for a list of contributor names.

#include "resolver.h"

#include "ast/ast.h"
#include "common/str.h"
#include "compiler/code.h"
#include "compiler/compiler.h"
#include "compiler/env.h"
#include "compiler/error.h"
#include "hir/hir.h"

#define LOWERING_ERROR(L_, Kind_, ...) THROW_ERROR((L_)->C, \
        Kind_, .modname = (L_)->m->ident.name, __VA_ARGS__)

#define NEW_NODE(L_, Kind_, ...) \
    hir_new_##Kind_((L_)->hir, __VA_ARGS__)

struct LowerAst {
    struct Allocator a;
    struct Compiler *C;
    struct Pool *pool;
    struct Ast *ast;
    struct Hir *hir;
    paw_Env *P;

    NodeId format_init;
    NodeId format_str;
    NodeId format_expr;

    DeclId adt_did;
    struct SegmentTable *segtab;
    struct HirStmtList *stmts;
    struct AstModuleDecl *m;
};

static struct HirStmt *lower_stmt(struct LowerAst *, struct AstStmt *);
static struct HirExpr *lower_expr(struct LowerAst *, struct AstExpr *);
static struct HirDecl *lower_decl(struct LowerAst *, struct AstDecl *);
static struct HirType *lower_type(struct LowerAst *, struct AstType *);
static struct HirPat *lower_pat(struct LowerAst *, struct AstPat *);

#define DEFINE_LOWER_LIST(name, T)                                                                 \
    static struct Hir##T##List *lower_##name##_list(struct LowerAst *L, struct Ast##T##List *list) \
    {                                                                                              \
        if (list == NULL) return NULL;                                                             \
        struct Hir##T##List *r = Hir##T##List_new(ALLOCATOR_OF(L->hir));                                         \
        for (int i = 0; i < list->count; ++i) {                                                    \
            struct Hir##T *node = lower_##name(L, list->data[i]);                                  \
            if (node != NULL) Hir##T##List_push(r, node);                                  \
        }                                                                                          \
        return r;                                                                                  \
    }
DEFINE_LOWER_LIST(expr, Expr)
DEFINE_LOWER_LIST(decl, Decl)
DEFINE_LOWER_LIST(stmt, Stmt)
DEFINE_LOWER_LIST(type, Type)
DEFINE_LOWER_LIST(pat, Pat)

static struct HirGenericArg lower_generic_arg(struct LowerAst *L, struct AstGenericArg arg)
{
    if (arg.is_type) {
        return (struct HirGenericArg){
            .item = arg.item,
            .is_type = PAW_TRUE,
            .t = lower_type(L, arg.t),
            .target = arg.target,
            .id = arg.id,
        };
    } else {
        return (struct HirGenericArg){
            .item = arg.item,
            .is_type = PAW_FALSE,
            .k = lower_expr(L, arg.k),
            .target = arg.target,
            .id = arg.id,
        };

    }
}

static struct HirGenericArgs *lower_generic_args(struct LowerAst *L, struct AstGenericArgs *list)
{
    if (list == NULL) return NULL;
    struct HirGenericArgs *r = HirGenericArgs_new(ALLOCATOR_OF(L->hir));
    for (int i = 0; i < list->count; ++i) {
        struct HirGenericArg arg = lower_generic_arg(L, list->data[i]);
        HirGenericArgs_push(r, arg);
    }
    return r;
}

static NodeId builtin_id(struct LowerAst *L, enum BuiltinKind kind)
{
    return pawP_builtin_info(L->C, kind)->id;
}

static NodeId variant_id(struct LowerAst *L, NodeId adt, int discr)
{
    struct AstAdtDecl const *option = ast_get_node(L->ast, adt);
    paw_assert(option->id.value == adt.value);
    struct AstDecl *variant = AstDeclList_get(option->variants, discr);
    return variant->hdr.id;
}

static NodeId next_node_id(struct LowerAst *L)
{
    return (NodeId){(unsigned)++L->hir->node_count};
}

static DeclId next_decl_id(struct LowerAst *L)
{
    return (DeclId){
        .value = (unsigned)++L->C->decl_count,
        .modno = (unsigned)L->m->modno,
    };
}

static struct HirIdent make_ident(Str const *name, struct SourceSpan span)
{
    return (struct HirIdent){
        .name = name,
        .span = span,
    };
}

static struct HirIdent lower_ident(struct AstIdent ident)
{
    return make_ident(ident.name, ident.span);
}

static void add_and_register_segment(struct LowerAst *L, struct HirSegments *segments,
        struct SourceSpan span, NodeId id, struct HirIdent ident, struct HirGenericArgs *args, NodeId target, enum ResolvedKind kind)
{
    SegmentTable_insert(L->C->segtab, id, (struct ResolvedSegment){
                .kind = kind,
                // NOTE: Setting both of these will work even if the segment refers to an item. The
                //   code path taken when '.kind == RESOLVED_DECL' checks 'res.id' which is a prefix
                //   of the '.var' struct.
                .var.id = target,
                .var.is_param = PAW_FALSE,
            });
    hir_add_segment(L->hir, segments, span, id, ident, args, target);
}

static struct HirType *unit_type(struct LowerAst *L, struct SourceSpan span)
{
    NodeId const id = next_node_id(L);
    NodeId const target = builtin_id(L, BUILTIN_UNIT);

    struct HirIdent const ident = {
        .name = CSTR(L->C, CSTR_UNIT),
        .span = span,
    };
    struct HirSegments *segments = HirSegments_new(ALLOCATOR_OF(L->hir));
    add_and_register_segment(L, segments, span, id, ident, NULL, target, RESOLVED_DECL);
    struct HirPath const path = hir_path_create(span, segments, HIR_PATH_ITEM);
    return NEW_NODE(L, path_type, span, next_node_id(L), path);
}

static struct HirType *lower_or_create_return_type(struct LowerAst *L, struct SourceSpan parent, struct AstType *type)
{
    if (type != NULL) return lower_type(L, type);
    SpanRef const ref = pawSrc_create_ref(L->C, parent);
    struct SourceSpan const span = SourceSpan_from_ref(ref, SPAN_REF_RETURN_TYPE);
    return unit_type(L, span);
}

static struct HirExpr *unit_lit(struct LowerAst *L, struct SourceSpan span)
{
    return NEW_NODE(L, tuple_lit, span, next_node_id(L), HirExprList_new(ALLOCATOR_OF(L->hir)));
}

static struct HirPath new_unary_path(struct LowerAst *L, struct HirIdent ident, NodeId id, enum HirPathKind kind, NodeId target, enum ResolvedKind res_kind)
{
    struct HirSegments *segments = HirSegments_new(ALLOCATOR_OF(L->hir));
    add_and_register_segment(L, segments, ident.span, id, ident, NULL, target, res_kind);
    return hir_path_create(ident.span, segments, kind);
}

static struct HirExpr *new_unary_path_expr(struct LowerAst *L, struct HirIdent ident, NodeId id, enum HirPathKind kind, NodeId target, enum ResolvedKind res_kind)
{
    struct HirPath const path = new_unary_path(L, ident, id, kind, target, res_kind);
    return NEW_NODE(L, path_expr, ident.span, next_node_id(L), path);
}

static struct HirExpr *lower_block(struct LowerAst *L, struct AstBlock *e)
{
    // Keep track of the statement list so that LetStmt nodes that correspond to
    // bindings unpacking can lower to multiple statements.
    struct HirStmtList *outer = L->stmts;
    L->stmts = HirStmtList_new(ALLOCATOR_OF(L->hir));
    struct AstStmt *const *pstmt;
    LIST_FOREACH (e->stmts, pstmt) {
        struct HirStmt *stmt = lower_stmt(L, *pstmt);
        if (stmt != NULL) HirStmtList_push(L->stmts, stmt);
    }
    struct HirStmtList *stmts = L->stmts;
    L->stmts = outer;

    struct HirExpr *result = e->result != NULL ? lower_expr(L, e->result) : NULL;
    return NEW_NODE(L, block, e->span, e->id, stmts, result);
}

static struct HirExpr *LowerBlock(struct LowerAst *L, struct AstBlock *block)
{
    return lower_block(L, block);
}

static struct HirDecl *LowerFieldDecl(struct LowerAst *L, struct AstFieldDecl *d)
{
    struct HirType *tag = lower_type(L, d->tag);
    struct HirIdent const ident = lower_ident(d->ident);
    return NEW_NODE(L, field_decl, d->span, d->id, d->did, ident, tag, d->is_pub);
}

static struct HirDecl *LowerParamDecl(struct LowerAst *L, struct AstParamDecl *d)
{
    struct HirType *tag = lower_type(L, d->tag);
    struct HirIdent const ident = lower_ident(d->ident);
    return NEW_NODE(L, param_decl, d->span, d->id, d->did, ident, tag, (enum HirMutability)d->mut);
}

static struct HirDecl *LowerVariantDecl(struct LowerAst *L, struct AstVariantDecl *d)
{
    struct HirIdent const ident = lower_ident(d->ident);
    struct HirDeclList *fields = lower_decl_list(L, d->fields);
    return NEW_NODE(L, variant_decl, d->span, d->id, d->did, ident, fields, d->index, L->adt_did);
}

static struct HirPath lower_path(struct LowerAst *L, struct AstPath path)
{
    struct HirSegments *segments = HirSegments_new(ALLOCATOR_OF(L->hir));
    paw_assert(path.segments->count > 0);

    struct AstSegment *psrc;
    enum ResolvedKind last_kind;
    LIST_FOREACH (path.segments, psrc) {
        struct HirGenericArgs *args = lower_generic_args(L, psrc->args);
        struct HirIdent const ident = lower_ident(psrc->ident);
        struct ResolvedSegment const *res = SegmentTable_get(L->segtab, psrc->id);
        if (res->kind != RESOLVED_MODULE) { // strip off module prefix
            struct HirSegment segment = {
                .ident = ident,
                .args = args,
                .span = psrc->span,
                .id = psrc->id,
            };
            if (res->kind == RESOLVED_UPVALUE) {
                segment.target.index = res->upvalue;
            } else {
                segment.target.id = res->id;
            }
            HirSegments_push(segments, segment);
        }
        last_kind = res->kind;
    }

    enum HirPathKind kind;
    switch (last_kind) {
        case RESOLVED_LOCAL:
            paw_assert(path.segments->count == 1);
            kind = HIR_PATH_LOCAL;
            break;
        case RESOLVED_UPVALUE:
            paw_assert(path.segments->count == 1);
            kind = HIR_PATH_UPVALUE;
            break;
        case RESOLVED_ASSOC:
            kind = HIR_PATH_ASSOC;
            break;
        default: {
            // non-import path never ends with a module name
            paw_assert(last_kind == RESOLVED_DECL);
            kind = HIR_PATH_ITEM;
            break;
        }
    }

    return hir_path_create(path.span, segments, kind);
}

static struct HirExpr *LowerProjectionExpr(struct LowerAst *L, struct AstProjectionExpr *e)
{
    return NEW_NODE(L, projection_expr, e->span, e->id, lower_type(L, e->type),
            lower_path(L, e->trait), e->name);
}

static struct HirExpr *LowerReturnExpr(struct LowerAst *L, struct AstReturnExpr *e)
{
    struct HirExpr *expr = e->expr != NULL ? lower_expr(L, e->expr) : NULL;
    return NEW_NODE(L, return_expr, e->span, e->id, expr);
}

static struct HirDecl *LowerFnDecl(struct LowerAst *L, struct AstFnDecl *d);

static struct HirDeclList *lower_methods(struct LowerAst *L, struct AstDeclList *src)
{
    struct HirDeclList *dst = HirDeclList_new(ALLOCATOR_OF(L->hir));
    for (int i = 0; i < src->count; ++i) {
        struct AstDecl *decl = AstDeclList_get(src, i);
        struct AstFnDecl *d = AstGetFnDecl(decl);
        struct HirDecl *result = LowerFnDecl(L, d);
        HirDeclList_push(dst, result);
    }
    return dst;
}

static paw_Bool is_enum_decl(struct HirDecl *decl)
{
    return HirIsAdtDecl(decl) && !HirGetAdtDecl(decl)->is_struct;
}

static struct HirExpr *LowerPathExpr(struct LowerAst *L, struct AstPathExpr *e)
{
    struct HirPath const path = lower_path(L, e->path);
    return NEW_NODE(L, path_expr, e->span, e->id, path);
}

static struct HirExpr *LowerLogicalExpr(struct LowerAst *L, struct AstLogicalExpr *e)
{
    struct HirExpr *lhs = lower_expr(L, e->lhs);
    struct HirExpr *rhs = lower_expr(L, e->rhs);
    return NEW_NODE(L, logical_expr, e->span, e->id, lhs, rhs, e->is_and);
}

static struct HirExpr *LowerTryExpr(struct LowerAst *L, struct AstTryExpr *e)
{
    struct HirExpr *target = lower_expr(L, e->target);
    return NEW_NODE(L, try_expr, e->span, e->id, target);
}

static struct HirExpr *LowerAddrOfExpr(struct LowerAst *L, struct AstAddrOfExpr *e)
{
    struct HirExpr *target = lower_expr(L, e->target);
    return NEW_NODE(L, addrof_expr, e->span, e->id, target, (enum HirMutability)e->mut);
}

static struct HirExpr *LowerUnOpExpr(struct LowerAst *L, struct AstUnOpExpr *e)
{
    if (e->op == UNARY_NEG && AstIsLiteralExpr(e->target)) {
        struct AstLiteralExpr *lit = AstGetLiteralExpr(e->target);
        if (lit->lit_kind == AST_LIT_INT) {
            paw_Uint64 const u = (paw_Uint64)lit->i.value;
            if (u > (paw_Uint)PAW_INT_MAX + 1)
                LOWERING_ERROR(L, IntegerOutOfRange,
                        .uint64 = u,
                        .span = e->span);

            paw_Int const i = u < (paw_Uint)PAW_INT_MAX + 1 ? -(paw_Int)u : PAW_INT_MIN;
            return NEW_NODE(L, int_lit, e->span, e->id, i, lit->i.suffix);
        }
    }
    struct HirExpr *target = lower_expr(L, e->target);
    return NEW_NODE(L, unop_expr, e->span, e->id, target, e->op);
}

static struct HirExpr *LowerBinOpExpr(struct LowerAst *L, struct AstBinOpExpr *e)
{
    struct HirExpr *lhs = lower_expr(L, e->lhs);
    struct HirExpr *rhs = lower_expr(L, e->rhs);
    return NEW_NODE(L, binop_expr, e->span, e->id, lhs, rhs, e->op);
}

static struct HirExpr *push_literal_field(struct LowerAst *L, const char *name, struct HirExpr *expr, HirExprList *fields)
{
    struct HirExpr *field = NEW_NODE(L, named_field_expr, expr->hdr.span,
            next_node_id(L), (struct HirIdent){
                .name = SCAN_STR(L->C, name),
                .span = expr->hdr.span,
            }, expr, fields->count);
    HirExprList_push(fields, field);
    return field;
}

static struct HirPath new_builtin_path_(struct LowerAst *L, struct SourceSpan span, enum BuiltinKind builtin_kind, unsigned cstr_kind)
{
    NodeId const id = next_node_id(L);
    NodeId const target = builtin_id(L, builtin_kind);

    return new_unary_path(L, (struct HirIdent){
                .name = CSTR(L, cstr_kind),
                .span = span,
            }, id, HIR_PATH_ITEM, target, RESOLVED_DECL);
}
#define NEW_BUILTIN_PATH(L_, Span_, Suffix_) \
    new_builtin_path_(L_, Span_, BUILTIN_##Suffix_, CSTR_##Suffix_)

static struct HirExpr *into_range(struct LowerAst *L, struct AstRangeExpr *e)
{
    struct SourceSpan const span = SourceSpan_from_ref(
            pawSrc_create_ref(L->C, e->span), SPAN_REF_RANGE);

    struct HirExpr *lhs = lower_expr(L, e->lhs);
    struct HirExpr *rhs = lower_expr(L, e->rhs);

    struct HirPath const path = e->is_inclusive
        ? NEW_BUILTIN_PATH(L, span, RANGE_INCLUSIVE)
        : NEW_BUILTIN_PATH(L, span, RANGE);
    struct HirExprList *items = HirExprList_new(ALLOCATOR_OF(L->hir));
    push_literal_field(L, "start", lhs, items);
    push_literal_field(L, "end", rhs, items);
    return NEW_NODE(L, composite_lit, span, e->id, path, items);
}

static struct HirExpr *into_range_full(struct LowerAst *L, struct AstRangeExpr *e)
{
    if (e->is_inclusive)
        LOWERING_ERROR(L, InvalidInclusiveRange, e->span);

    struct HirPath const path = NEW_BUILTIN_PATH(L, e->span, RANGE_FULL);
    return NEW_NODE(L, path_expr, e->span, e->id, path);
}

static struct HirExpr *into_range_to(struct LowerAst *L, struct AstRangeExpr *e)
{
    struct HirPath const path = e->is_inclusive
        ? NEW_BUILTIN_PATH(L, e->span, RANGE_TO_INCLUSIVE)
        : NEW_BUILTIN_PATH(L, e->span, RANGE_TO);
    struct HirExpr *rhs = lower_expr(L, e->rhs);
    struct HirExprList *items = HirExprList_new(ALLOCATOR_OF(L->hir));
    push_literal_field(L, "end", rhs, items);
    return NEW_NODE(L, composite_lit, e->span, e->id, path, items);
}

static struct HirExpr *into_range_from(struct LowerAst *L, struct AstRangeExpr *e)
{
    if (e->is_inclusive)
        LOWERING_ERROR(L, InvalidInclusiveRange, e->span);

    struct HirPath const path = NEW_BUILTIN_PATH(L, e->span, RANGE_FROM);
    struct HirExpr *lhs = lower_expr(L, e->lhs);
    struct HirExprList *items = HirExprList_new(ALLOCATOR_OF(L->hir));
    push_literal_field(L, "start", lhs, items);
    return NEW_NODE(L, composite_lit, e->span, e->id, path, items);
}

static struct HirExpr *LowerRangeExpr(struct LowerAst *L, struct AstRangeExpr *e)
{
    if (e->lhs == NULL && e->rhs == NULL) {
        return into_range_full(L, e);
    } else if (e->lhs == NULL) {
        return into_range_to(L, e);
    } else if (e->rhs == NULL) {
        return into_range_from(L, e);
    } else {
        return into_range(L, e);
    }
}

static struct HirExpr *LowerAssignExpr(struct LowerAst *L, struct AstAssignExpr *e)
{
    struct HirExpr *lhs = lower_expr(L, e->lhs);
    struct HirExpr *rhs = lower_expr(L, e->rhs);
    return NEW_NODE(L, assign_expr, e->span, e->id, lhs, rhs);
}

static struct HirExpr *LowerOpAssignExpr(struct LowerAst *L, struct AstOpAssignExpr *e)
{
    struct HirExpr *lhs = lower_expr(L, e->lhs);
    struct HirExpr *rhs = lower_expr(L, e->rhs);
    return NEW_NODE(L, op_assign_expr, e->span, e->id, lhs, rhs, e->op);
}

static struct HirExpr *LowerMatchExpr(struct LowerAst *L, struct AstMatchExpr *e)
{
    struct HirExpr *target = lower_expr(L, e->target);
    HirExprList *arms = lower_expr_list(L, e->arms);
    return NEW_NODE(L, match_expr, e->span, e->id, target, arms);
}

static struct HirExpr *LowerMatchArm(struct LowerAst *L, struct AstMatchArm *e)
{
    struct HirPat *pat = lower_pat(L, e->pat);
    struct HirExpr *guard = e->guard != NULL ? lower_expr(L, e->guard) : NULL;

    struct HirExpr *result = lower_expr(L, e->result);
    return NEW_NODE(L, match_arm, e->span, e->id, pat, guard, result);
}

static struct HirDecl *lower_closure_param(struct LowerAst *L, struct AstParamDecl *d)
{
    struct HirType *tag = d->tag != NULL ? lower_type(L, d->tag)
        : NEW_NODE(L, infer_type, d->span, next_node_id(L));
    struct HirIdent const ident = lower_ident(d->ident);
    return NEW_NODE(L, param_decl, d->span, d->id, d->did, ident, tag, (enum HirMutability)d->mut);
}

static struct HirExpr *LowerClosureExpr(struct LowerAst *L, struct AstClosureExpr *e)
{
    struct AstDecl *const *pparam;
    HirDeclList *params = HirDeclList_new(ALLOCATOR_OF(L->hir));
    LIST_FOREACH (e->params, pparam) {
        struct AstParamDecl *src = AstGetParamDecl(*pparam);
        struct HirDecl *dst = lower_closure_param(L, src);
        HirDeclList_push(params, dst);
    }
    struct HirType *result = e->result != NULL ? lower_type(L, e->result) : NULL;
    struct HirExpr *expr = lower_expr(L, e->expr);
    return NEW_NODE(L, closure_expr, e->span, e->id, e->did, params, result, expr);
}

static struct HirDecl *LowerUseDecl(struct LowerAst *L, struct AstUseDecl *d)
{
    // no corresponding HIR node
    PAW_UNUSED(L);
    PAW_UNUSED(d);
    return NULL;
}

static struct HirDecl *LowerImplDecl(struct LowerAst *L, struct AstImplDecl *d)
{
    struct HirType *type = lower_type(L, d->type);
    struct HirType *trait = d->trait != NULL ? lower_type(L, d->trait) : NULL;
    HirDeclList *generics = lower_decl_list(L, d->generics);
    HirDeclList *types = lower_decl_list(L, d->types);
    HirDeclList *constants = lower_decl_list(L, d->constants);
    HirDeclList *methods = lower_methods(L, d->methods);

    return NEW_NODE(L, impl_decl, d->span, d->id, d->did, type, trait, generics, types, constants, methods);
}

static struct HirDecl *LowerAdtDecl(struct LowerAst *L, struct AstAdtDecl *d)
{
    L->adt_did = d->did; // needed for variant creation
    struct HirIdent const ident = lower_ident(d->ident);
    HirDeclList *generics = lower_decl_list(L, d->generics);
    HirDeclList *variants = lower_decl_list(L, d->variants);
    L->adt_did = INVALID_DECL_ID;

    return NEW_NODE(L, adt_decl, d->span, d->id, d->did, ident, generics,
            variants, d->is_pub, d->is_struct);
}

static struct HirDecl *lower_self_decl(struct LowerAst *L, struct AstTraitDecl *d)
{
    NodeId const self_id = *NodeMap_get(L->C->self_types, d->id);
    struct AstDecl *ast_self = ast_get_node(L->ast, self_id);
    return lower_decl(L, ast_self);
}

static struct HirBoundList *lower_bounds(struct LowerAst *L, struct AstBoundList *bounds)
{
    if (bounds == NULL) return NULL;
    HirBoundList *result = HirBoundList_new(ALLOCATOR_OF(L->hir));
    HirBoundList_reserve(result, AstBoundList_len(bounds));
    LIST_XFOREACH (bounds, struct AstGenericBound const, p)
        HirBoundList_push(result, (struct HirGenericBound){
                    .is_maybe = p->is_maybe,
                    .path = lower_path(L, p->path),
                });
    return result;
}

static struct HirDecl *LowerTraitDecl(struct LowerAst *L, struct AstTraitDecl *d)
{
    HirDeclList *generics = lower_decl_list(L, d->generics);
    if (generics == NULL) generics = HirDeclList_new(ALLOCATOR_OF(L->hir));
    HirDeclList_insert(generics, 0, lower_self_decl(L, d));

    HirDeclList *types = lower_decl_list(L, d->types);
    HirDeclList *methods = lower_methods(L, d->methods);
    return NEW_NODE(L, trait_decl, d->span, d->id, d->did,
            lower_ident(d->ident), generics, types, methods, d->is_pub);
}

static struct HirDecl *LowerConstDecl(struct LowerAst *L, struct AstConstDecl *d)
{
    struct HirIdent const ident = lower_ident(d->ident);
    struct HirType *tag = lower_type(L, d->tag);
    struct HirExpr *init = d->init != NULL ? lower_expr(L, d->init) : NULL;
    return NEW_NODE(L, const_decl, d->span, d->id, d->did, ident, d->annos, tag, init, d->is_pub);
}

static struct HirDecl *LowerTypeDecl(struct LowerAst *L, struct AstTypeDecl *d)
{
    struct HirIdent const ident = lower_ident(d->ident);
    HirDeclList *generics = lower_decl_list(L, d->generics);
    struct HirType *rhs = d->rhs != NULL ? lower_type(L, d->rhs) : NULL;
    HirBoundList *bounds = d->bounds != NULL ? lower_bounds(L, d->bounds) : NULL;
    return NEW_NODE(L, type_decl, d->span, d->id, d->did, ident, generics, bounds, rhs, d->is_pub);
}

// Lower a function call or enumerator constructor
static struct HirExpr *LowerCallExpr(struct LowerAst *L, struct AstCallExpr *e)
{
    struct HirExpr *target = lower_expr(L, e->target);
    HirExprList *args = lower_expr_list(L, e->args);
    return NEW_NODE(L, call_expr, e->span, e->id, target, args);
}

static struct HirExpr *LowerConversionExpr(struct LowerAst *L, struct AstConversionExpr *e)
{
    struct HirExpr *from = lower_expr(L, e->from);
    struct HirType *to = lower_type(L, e->to);
    return NEW_NODE(L, conversion_expr, e->span, e->id, from, to);
}

static struct HirExpr *lower_tuple_lit(struct LowerAst *L, struct AstTupleLit *e, struct SourceSpan span, NodeId id)
{
    HirExprList *elems = lower_expr_list(L, e->elems);
    return NEW_NODE(L, tuple_lit, span, id, elems);
}

static struct HirExpr *lower_array_lit(struct LowerAst *L, struct AstArrayLit *e, struct SourceSpan span, NodeId id)
{
    HirExprList *elems = lower_expr_list(L, e->elems);
    return NEW_NODE(L, array_lit, span, id, elems);
}

static struct HirExpr *LowerFieldExpr(struct LowerAst *L, struct AstFieldExpr *e)
{
    struct HirExpr *value = lower_expr(L, e->value);
    if (e->fid < 0) {
        struct HirExpr *key = lower_expr(L, e->key);
        return NEW_NODE(L, keyed_field_expr, e->span, e->id, key, value);
    }
    struct HirIdent const ident = lower_ident(e->ident);
    return NEW_NODE(L, named_field_expr, e->span, e->id, ident, value, e->fid);
}

static struct HirExpr *lower_composite_lit(struct LowerAst *L, struct AstCompositeLit *e, struct SourceSpan span, NodeId id)
{
    struct HirPath const path = lower_path(L, e->path);
    HirExprList *items = HirExprList_new(ALLOCATOR_OF(L->hir));
    HirExprList_reserve(items, e->items->count);

    struct AstExpr *const *pexpr;
    LIST_FOREACH (e->items, pexpr) {
        struct HirExpr *expr = lower_expr(L, *pexpr);
        HirExprList_push(items, expr);
    }
    return NEW_NODE(L, composite_lit, span, id, path, items);
}

static struct HirExpr *LowerParenExpr(struct LowerAst *L, struct AstParenExpr *e)
{
    return lower_expr(L, e->expr);
}

static struct HirExpr *LowerLiteralExpr(struct LowerAst *L, struct AstLiteralExpr *e)
{
    switch (e->lit_kind) {
        case AST_LIT_BOOL:
            return NEW_NODE(L, bool_lit, e->span, e->id, e->b);
        case AST_LIT_CHAR:
            return NEW_NODE(L, char_lit, e->span, e->id, e->c);
        case AST_LIT_INT:
            return NEW_NODE(L, int_lit, e->span, e->id, e->i.value, e->i.suffix);
        case AST_LIT_FLOAT:
            return NEW_NODE(L, float_lit, e->span, e->id, e->f.value, e->f.suffix);
        case AST_LIT_STR:
            return NEW_NODE(L, str_lit, e->span, e->id, e->s);
        case AST_LIT_TUPLE:
            return lower_tuple_lit(L, &e->tuple, e->span, e->id);
        case AST_LIT_ARRAY:
            return lower_array_lit(L, &e->array, e->span, e->id);
        case AST_LIT_COMPOSITE:
            return lower_composite_lit(L, &e->composite, e->span, e->id);
    }
}

static struct HirPat *binding_pat(struct LowerAst *L, struct SourceSpan span, struct HirIdent ident, NodeId id, enum HirMutability mut)
{
    return NEW_NODE(L, value_binding_pat, span, id, ident, mut);
}

static struct HirExpr *new_none_expr(struct LowerAst *L, struct SourceSpan span)
{
    NodeId const option_id = builtin_id(L, BUILTIN_OPTION);
    NodeId const none_id = variant_id(L, option_id, PAW_OPTION_NONE);

    struct HirIdent const ident = {
        .name = SCAN_STR(L->C, "None"),
        .span = span,
    };
    return new_unary_path_expr(L, ident, next_node_id(L), HIR_PATH_ITEM, none_id, RESOLVED_DECL);
}

static struct HirExpr *new_ok_expr(struct LowerAst *L, struct HirExpr *value, struct SourceSpan span)
{
    NodeId const result_id = builtin_id(L, BUILTIN_RESULT);
    NodeId const ok_id = variant_id(L, result_id, PAW_RESULT_OK);

    struct HirIdent const ident = {
        .name = SCAN_STR(L->C, "Ok"),
        .span = span,
    };
    HirExprList *args = HirExprList_new(ALLOCATOR_OF(L->hir));
    HirExprList_push(args, value);
    struct HirExpr *target = new_unary_path_expr(L, ident, ok_id, HIR_PATH_ITEM, ok_id, RESOLVED_DECL);
    return NEW_NODE(L, call_expr, span, next_node_id(L), target, args);
}

static struct HirExpr *new_err_expr(struct LowerAst *L, struct HirExpr *error, struct SourceSpan span)
{
    NodeId const result_id = builtin_id(L, BUILTIN_RESULT);
    NodeId const err_id = variant_id(L, result_id, PAW_RESULT_ERR);

    struct HirIdent const ident = {
        .name = SCAN_STR(L->C, "Err"),
        .span = span,
    };
    HirExprList *args = HirExprList_new(ALLOCATOR_OF(L->hir));
    HirExprList_push(args, error);
    struct HirExpr *target = new_unary_path_expr(L, ident, err_id, HIR_PATH_ITEM, err_id, RESOLVED_DECL);
    return NEW_NODE(L, call_expr, span, next_node_id(L), target, args);
}

static NodeId option_id(struct LowerAst *L, int discr)
{
    NodeId const option_id = builtin_id(L, BUILTIN_OPTION);
    struct AstAdtDecl const *option = ast_get_node(L->ast, option_id);
    struct AstDecl *variant = AstDeclList_get(option->variants, discr);
    return variant->hdr.id;
}

static struct HirPat *new_some_pat(struct LowerAst *L, struct HirPat *pat, struct SourceSpan span)
{
    NodeId const first_id = next_node_id(L);
    NodeId const second_id = next_node_id(L);
    NodeId const option_id = builtin_id(L, BUILTIN_OPTION);
    NodeId const some_id = variant_id(L, option_id, PAW_OPTION_SOME);

    struct HirSegments *segments = HirSegments_new(ALLOCATOR_OF(L->hir));
    add_and_register_segment(L, segments, span, first_id, make_ident(CSTR(L->C, CSTR_OPTION), span), NULL, option_id, RESOLVED_DECL);
    add_and_register_segment(L, segments, span, second_id, make_ident(SCAN_STR(L->C, "Some"), span), NULL, some_id, RESOLVED_ASSOC);
    struct HirPath path = hir_path_create(span, segments, HIR_PATH_ASSOC);
    struct HirPatList *fields = HirPatList_new(ALLOCATOR_OF(L->hir));
    struct HirPat *variant = NEW_NODE(L, variant_pat, span, next_node_id(L), path, fields, 0);
    HirPatList_push(fields, pat);
    return variant;
}

static struct HirPat *new_none_pat(struct LowerAst *L, struct SourceSpan span)
{
    NodeId const first_id = next_node_id(L);
    NodeId const second_id = next_node_id(L);
    NodeId const option_id = builtin_id(L, BUILTIN_OPTION);
    NodeId const none_id = variant_id(L, option_id, PAW_OPTION_NONE);

    struct HirSegments *segments = HirSegments_new(ALLOCATOR_OF(L->hir));
    add_and_register_segment(L, segments, span, first_id, make_ident(CSTR(L->C, CSTR_OPTION), span), NULL, option_id, RESOLVED_DECL);
    add_and_register_segment(L, segments, span, second_id, make_ident(SCAN_STR(L->C, "None"), span), NULL, none_id, RESOLVED_ASSOC);
    struct HirPath path = hir_path_create(span, segments, HIR_PATH_ASSOC);
    return NEW_NODE(L, variant_pat, span, next_node_id(L), path, HirPatList_new(ALLOCATOR_OF(L->hir)), 0);
}


// Transforms
//
//     f"abc\{123}"
//
// into
//
//     {
//         let _f = ops::__format_init();
//         let _r = None;
//         ops::__format_str(&_f, &_r, "abc");
//         ops::__format_expr(&_f, &_r, &123);
//         match _r {
//             None => Ok(_f.string()),
//             Some(e) => Err(e),
//         }
//     }
static struct HirExpr *LowerStringExpr(struct LowerAst *L, struct AstStringExpr *e)
{
    struct SourceSpan const span = SourceSpan_from_ref(
            pawSrc_create_ref(L->C, e->span), SPAN_REF_FSTRING);
    HirStmtList *block_stmts = HirStmtList_new(ALLOCATOR_OF(L->hir));

    NodeId const f_id = next_node_id(L);
    NodeId const r_id = next_node_id(L);
    struct HirIdent const f_ident = {
        .name = SCAN_STR(L->C, PRIVATE("f")),
        .span = span,
    };
    struct HirIdent const r_ident = {
        .name = SCAN_STR(L->C, PRIVATE("r")),
        .span = span,
    };

    struct AstFnDecl const *format_init_fn = AstGetFnDecl(ast_get_node(L->ast, L->format_init));
    struct AstFnDecl const *format_str_fn = AstGetFnDecl(ast_get_node(L->ast, L->format_str));
    struct AstFnDecl const *format_expr_fn = AstGetFnDecl(ast_get_node(L->ast, L->format_expr));
#define GET_FORMAT_FN(L_, Stage_) new_unary_path_expr(L_, lower_ident(format_##Stage_##_fn->ident), next_node_id(L_), HIR_PATH_ITEM, format_##Stage_##_fn->id, RESOLVED_DECL)
#define GET_LOCAL_VAR(L_, Letter_) new_unary_path_expr(L, Letter_##_ident, next_node_id(L), HIR_PATH_LOCAL, Letter_##_id, RESOLVED_LOCAL)

    // declare local variables `_f: fmt::Formatter` and `_r: Option<fmt::Error>`
    HirStmtList_push(block_stmts,
            NEW_NODE(L, let_stmt, span, next_node_id(L), binding_pat(L, span, f_ident, f_id, HIR_MUTABLE),
                NULL, NEW_NODE(L, call_expr, span, next_node_id(L), GET_FORMAT_FN(L, init),
                    HirExprList_new(ALLOCATOR_OF(L->hir)))));
    HirStmtList_push(block_stmts,
            NEW_NODE(L, let_stmt, span, next_node_id(L), binding_pat(L, span, r_ident, r_id, HIR_MUTABLE),
                NULL, new_none_expr(L, span)));

    // generate a call to `ops::__format_*(&mut _f, &mut _r, &PART)` for each part of the format string
    LIST_XFOREACH (e->parts, struct AstStringPart const, part) {
        HirExprList *format_args = HirExprList_new(ALLOCATOR_OF(L->hir));
        HirExprList_push(format_args, NEW_NODE(L, addrof_expr, span,
                    next_node_id(L), GET_LOCAL_VAR(L, f), HIR_MUTABLE));
        HirExprList_push(format_args, NEW_NODE(L, addrof_expr, span,
                    next_node_id(L), GET_LOCAL_VAR(L, r), HIR_MUTABLE));

        struct HirExpr *format_target;
        if (part->is_str) {
            HirExprList_push(format_args,
                    NEW_NODE(L, str_lit, e->span, next_node_id(L), part->str.value.s));
            format_target = GET_FORMAT_FN(L, str);
        } else {
            struct HirExpr *expr = lower_expr(L, part->expr);
            HirExprList_push(format_args,
                    NEW_NODE(L, addrof_expr, span, next_node_id(L), expr, HIR_IMMUTABLE));
            format_target = GET_FORMAT_FN(L, expr);
        }

        struct HirExpr *format_call = NEW_NODE(L, call_expr, span, next_node_id(L), format_target, format_args);
        HirStmtList_push(block_stmts, NEW_NODE(L, expr_stmt, span, next_node_id(L), format_call));
    }

    struct HirExprList *arms = HirExprList_new(ALLOCATOR_OF(L->hir));
    {
        // create the `None => Ok(_f.string())` arm
        struct HirIdent const string_ident = {
            .name = SCAN_STR(L->C, "string"),
            .span = span,
        };
        struct HirExpr *string_selector = NEW_NODE(L, name_selector, span, next_node_id(L),
                GET_LOCAL_VAR(L, f), string_ident);
        struct HirExpr *string_call = NEW_NODE(L, call_expr, span, next_node_id(L),
                string_selector, HirExprList_new(ALLOCATOR_OF(L->hir)));
        struct HirExpr *arm = NEW_NODE(L, match_arm, span, next_node_id(L),
                new_none_pat(L, span), NULL, new_ok_expr(L, string_call, span));
        HirExprList_push(arms, arm);
    }
    {
        // create the `Some(e) => Err(e)` arm
        struct HirIdent const e_ident = {
            .name = SCAN_STR(L->C, "e"),
            .span = span,
        };
        NodeId const e_id = next_node_id(L);
        struct HirPat *e_binding = NEW_NODE(L, value_binding_pat, span, e_id, e_ident, HIR_IMMUTABLE);
        struct HirExpr *e_expr = new_unary_path_expr(L, e_ident, next_node_id(L), HIR_PATH_LOCAL, e_id, RESOLVED_LOCAL);
        struct HirPat *e_pat = new_some_pat(L, e_binding, span);
        struct HirExpr *arm = NEW_NODE(L, match_arm, span, next_node_id(L), e_pat, NULL,
                new_err_expr(L, e_expr, span));
        HirExprList_push(arms, arm);
    }

    struct HirExpr *result = NEW_NODE(L, match_expr, span, next_node_id(L), GET_LOCAL_VAR(L, r), arms);
    return NEW_NODE(L, block, span, next_node_id(L), block_stmts, result);

#undef GET_LOCAL_VAR
#undef GET_FORMAT_FN
}

static struct HirDecl *LowerFnDecl(struct LowerAst *L, struct AstFnDecl *d)
{
    struct HirIdent const ident = lower_ident(d->ident);
    struct HirDeclList *generics = lower_decl_list(L, d->generics);
    struct HirDeclList *params = lower_decl_list(L, d->params);
    struct HirType *result = lower_or_create_return_type(L, d->span, d->result);
    struct HirExpr *body = d->body != NULL ? lower_expr(L, d->body) : NULL;
    return NEW_NODE(L, fn_decl, d->span, d->id, d->did, ident, d->annos, generics,
            params, result, body, d->fn_kind, d->is_pub, !d->is_method);
}

static struct HirExpr *new_boolean_match(struct LowerAst *L, struct SourceSpan span, struct HirExpr *cond, struct HirExpr *then_block, struct HirExpr *else_block)
{
    struct Hir *hir = L->hir;
    struct HirExprList *arms = HirExprList_new(ALLOCATOR_OF(hir));

    struct HirExpr *true_expr = NEW_NODE(L, bool_lit, span, next_node_id(L), PAW_TRUE);
    struct HirPat *true_pat = NEW_NODE(L, literal_pat, cond->hdr.span, next_node_id(L), true_expr);
    struct HirExpr *true_arm = NEW_NODE(L, match_arm, span, next_node_id(L), true_pat, NULL, then_block);
    HirExprList_push(arms, true_arm);

    paw_assert(else_block != NULL);
    struct HirPat *false_pat = NEW_NODE(L, wildcard_pat, cond->hdr.span, next_node_id(L));
    struct HirExpr *false_arm = NEW_NODE(L, match_arm, span, next_node_id(L), false_pat, NULL, else_block);
    HirExprList_push(arms, false_arm);

    return NEW_NODE(L, match_expr, span, next_node_id(L), cond, arms);
}

static struct HirExpr *LowerIfExpr(struct LowerAst *L, struct AstIfExpr *e)
{
    struct HirExpr *cond = lower_expr(L, e->cond);
    struct HirExpr *then_block = lower_expr(L, e->then_arm);
    struct HirExpr *else_block;
    if (e->else_arm != NULL) {
        else_block = lower_expr(L, e->else_arm);
    } else {
        else_block = NEW_NODE(L, block, then_block->hdr.span,
                next_node_id(L), HirStmtList_new(ALLOCATOR_OF(L->hir)), NULL);
    }

    return new_boolean_match(L, e->span, cond, then_block, else_block);
}


//
// Destructuring support
//
// Performs the following transformation, the result of which is passed to the pattern
// matching compiler during HIR lowering. The resulting match expression must be
// exhaustive, meaning "rhs" must have only a single variant. Note that the "x" defined
// by the final generated "let" statement must have the same node ID as the original
// "x" binding.
//
// Before:
// {
//     let Struct{x} = rhs;
//     ...
// }
//
// After:
// {
//     let mut _x;
//     match rhs {
//         Struct{x} => {
//             _x = x;
//         }
//     }
//     let x = _x;
//     ...
// }
//

struct Unpacking {
    struct SourceSpan span;
    struct UnpackingList *info;
    struct LowerAst *L;
};

struct UnpackingInfo {
    struct HirBindingPat *original; // original "x"
    struct HirBindingPat *temp; // local variable "_x"
    struct HirBindingPat *match; // "x" binding inside match
};

DEFINE_LIST(UnpackingList, struct UnpackingInfo)

static struct HirPat *new_temp_binding_for(struct LowerAst *L, struct HirBindingPat const *binding)
{
    struct HirIdent ident = binding->ident;
    ident.name = pawP_format_string(L->C, "_%s", ident.name->text);
    return binding->is_ref
        ? NEW_NODE(L, ref_binding_pat, binding->span, next_node_id(L), ident, HIR_MUTABLE, binding->ref_mut)
        : NEW_NODE(L, value_binding_pat, binding->span, next_node_id(L), ident, HIR_MUTABLE);
}

static struct HirPat *collect_binding(struct HirFolder *F, struct HirBindingPat *original)
{
    struct Unpacking *ctx = F->ud;
    struct LowerAst *L = ctx->L;

    // "original" pointer already embedded in the matched-on pattern
    struct HirPat *temp = new_temp_binding_for(L, original);
    struct HirPat *new_original = original->is_ref
        ? NEW_NODE(L, ref_binding_pat, original->span, next_node_id(L), original->ident, original->mut, original->ref_mut)
        : NEW_NODE(L, value_binding_pat, original->span, next_node_id(L), original->ident, original->mut);
    new_original->hdr.id = original->id; // assign after-the-fact to avoid duplicate checking code
    UnpackingList_push(ctx->info, (struct UnpackingInfo){
                .match = HirGetBindingPat(new_original),
                .temp = HirGetBindingPat(temp),
                .original = original,
            });
    struct HirStmt *let = NEW_NODE(L, let_stmt, original->span, next_node_id(L), temp, NULL, NULL);
    HirStmtList_push(L->stmts, let);
    return new_original;
}

static struct HirStmtList *create_unpackers(struct Unpacking *ctx)
{
    struct LowerAst *L = ctx->L;
    struct UnpackingInfo *pinfo;
    struct HirStmtList *setters = HirStmtList_new(ALLOCATOR_OF(L->hir));
    LIST_FOREACH(ctx->info, pinfo) {
        // NOTE: "lhs" refers to the temporary LetStmt binding and "rhs" to the match binding
        struct HirExpr *lhs = new_unary_path_expr(L, pinfo->temp->ident, next_node_id(L), HIR_PATH_LOCAL, pinfo->temp->id, RESOLVED_LOCAL);
        struct HirExpr *rhs = new_unary_path_expr(L, pinfo->match->ident, next_node_id(L), HIR_PATH_LOCAL, pinfo->match->id, RESOLVED_LOCAL);
        struct HirExpr *setter = NEW_NODE(L, assign_expr, ctx->span, next_node_id(L), lhs, rhs);
        HirStmtList_push(setters, NEW_NODE(L, expr_stmt, ctx->span, next_node_id(L), setter));
    }
    return setters;
}

static struct HirStmt *unpack_bindings(struct LowerAst *L, struct HirPat *lhs, struct HirExpr *rhs, struct HirType *tag, NodeId id)
{
    struct Unpacking ctx = {
        .info = UnpackingList_new(ALLOCATOR_OF(L)),
        .span = lhs->hdr.span,
        .L = L,
    };

    if (tag != NULL) // wrap in ascription expression to facilitate type checking
        rhs = NEW_NODE(L, ascription_expr, rhs->hdr.span, next_node_id(L), rhs, tag);

    // declare temporaries for each binding that appears in the pattern
    struct HirFolder collector;
    hir_folder_init(&collector, L->hir, &ctx);
    collector.FoldBindingPat = collect_binding;
    lhs = hir_fold_pat(&collector, lhs);

    // create the match expression containing an assignment to each binding
    struct HirStmtList *setters = create_unpackers(&ctx);
    struct HirExpr *block = NEW_NODE(L, block, ctx.span, next_node_id(L), setters, unit_lit(L, ctx.span));
    struct HirExprList *arms = HirExprList_new(ALLOCATOR_OF(L->hir));
    HirExprList_push(arms, NEW_NODE(L, match_arm, ctx.span, next_node_id(L), lhs, NULL, block));
    struct HirExpr *match = NEW_NODE(L, match_expr, ctx.span, next_node_id(L), rhs, arms);
    HirStmtList_push(L->stmts, NEW_NODE(L, expr_stmt, ctx.span, id, match));

    // assign to fresh bindings from temporaries
    struct UnpackingInfo *pinfo;
    LIST_FOREACH(ctx.info, pinfo) {
        struct HirBindingPat const *temp = pinfo->temp;
        struct HirPat *lhs = HIR_CAST_PAT(pinfo->original);
        struct HirExpr *rhs = new_unary_path_expr(L, temp->ident, next_node_id(L), HIR_PATH_LOCAL, temp->id, RESOLVED_LOCAL);
        HirStmtList_push(L->stmts, NEW_NODE(L, let_stmt, temp->span, next_node_id(L), lhs, NULL, rhs));
    }

    return NULL;
}

static struct HirStmt *LowerLetStmt(struct LowerAst *L, struct AstLetStmt *s)
{
    struct HirPat *pat = lower_pat(L, s->pat);
    struct HirType *tag = s->tag != NULL ? lower_type(L, s->tag) : NULL;
    struct HirExpr *init = s->init != NULL ? lower_expr(L, s->init) : NULL;

    if (HirIsBindingPat(pat)) {
        return NEW_NODE(L, let_stmt, s->span, s->id, pat, tag, init);
    } else if (s->init != NULL) {
        return unpack_bindings(L, pat, init, tag, s->id);
    } else {
        LOWERING_ERROR(L, UninitializedDestructuring, s->span);
    }
}

static struct HirStmt *LowerExprStmt(struct LowerAst *L, struct AstExprStmt *s)
{
    struct HirExpr *expr = lower_expr(L, s->expr);
    return NEW_NODE(L, expr_stmt, s->span, s->id, expr);
}

static struct HirExpr *LowerLoopExpr(struct LowerAst *L, struct AstLoopExpr *e)
{
    struct HirExpr *body = lower_expr(L, e->block);
    return NEW_NODE(L, loop_expr, e->span, e->id, body);
}

static struct HirExpr *LowerWhileExpr(struct LowerAst *L, struct AstWhileExpr *e)
{
    struct HirStmtList *stmts = HirStmtList_new(ALLOCATOR_OF(L->hir));

    {
        struct HirExpr *cond = lower_expr(L, e->cond);
        struct HirExpr *then_arm = lower_expr(L, e->block);
        struct HirStmtList *else_stmts = HirStmtList_new(ALLOCATOR_OF(L->hir));
        struct HirExpr *jump = NEW_NODE(L, jump_expr, e->span, next_node_id(L), JUMP_BREAK);
        HirStmtList_push(else_stmts, NEW_NODE(L, expr_stmt, e->span, next_node_id(L), jump));

        struct HirExpr *else_arm = NEW_NODE(L, block, e->span, next_node_id(L), else_stmts, unit_lit(L, e->span));
        struct HirExpr *check = new_boolean_match(L, e->span, cond, then_arm, else_arm);
        HirStmtList_push(stmts, NEW_NODE(L, expr_stmt, e->span, next_node_id(L), check));
    }

    struct HirExpr *result = unit_lit(L, e->span);
    struct HirExpr *body = NEW_NODE(L, block, e->span, next_node_id(L), stmts, result);
    return NEW_NODE(L, loop_expr, e->span, e->id, body);
}

// Lower a ForExpr construct
//
// Performs the following desugaring transformation:
//
//     for i in iterable {
//        ...
//     }
//              |
//              V
//     {
//         let (iter) = iterable.into_iter();
//         loop {
//             match (iter).next() {
//                 Option::Some(i) => {
//                     ...
//                 },
//                 _ => break,
//             }
//         }
//     }
//
static struct HirExpr *LowerForExpr(struct LowerAst *L, struct AstForExpr *e)
{
    struct Hir *hir = L->hir;
    struct HirStmtList *outer_stmts = HirStmtList_new(ALLOCATOR_OF(hir));
    struct SourceSpan const expr_span = SourceSpan_from_ref(
            pawSrc_create_ref(L->C, e->span), SPAN_REF_FOR_LOOP);

    struct HirIdent const iter_ident = {
        .name = SCAN_STR(L->C, "into_iter"),
        .span = expr_span,
    };
    struct HirIdent const var_ident = {
        .name = SCAN_STR(L->C, PRIVATE("iter")),
        .span = expr_span,
    };

    NodeId const var_id = next_node_id(L);
    struct HirPat *binding = binding_pat(L, expr_span, var_ident, var_id, HIR_MUTABLE);
    {
        // evaluate "iterable.into_iter()" and store the result in a local variable
        struct HirExpr *iterable = lower_expr(L, e->target);
        struct HirExpr *target = NEW_NODE(L, name_selector, expr_span, next_node_id(L), iterable, iter_ident);
        struct HirExpr *iterator = NEW_NODE(L, call_expr, expr_span, next_node_id(L), target, HirExprList_new(ALLOCATOR_OF(hir)));
        struct HirStmt *stmt = NEW_NODE(L, let_stmt, expr_span, next_node_id(L), binding, NULL, iterator);
        HirStmtList_push(outer_stmts, stmt);
    }

    struct HirExprList *arms = HirExprList_new(ALLOCATOR_OF(hir));
    {
        // create the "Some(i) => {...}" arm
        struct HirPat *pat = new_some_pat(L, lower_pat(L, e->pat), expr_span);
        struct HirExpr *arm = NEW_NODE(L, match_arm, expr_span, next_node_id(L),
                pat, NULL, lower_expr(L, e->block));
        HirExprList_push(arms, arm);
    }

    {
        // create the "_ => break" arm
        struct HirPat *pat = hir_new_wildcard_pat(L->hir, expr_span, next_node_id(L));
        struct HirExpr *rhs = NEW_NODE(L, jump_expr, expr_span, next_node_id(L), JUMP_BREAK);
        struct HirExpr *arm = NEW_NODE(L, match_arm, expr_span, next_node_id(L), pat, NULL, rhs);
        HirExprList_push(arms, arm);
    }

    struct HirStmtList *inner_stmts = HirStmtList_new(ALLOCATOR_OF(hir));
    struct HirExpr *body = NEW_NODE(L, block, expr_span, next_node_id(L), inner_stmts, unit_lit(L, expr_span));
    struct HirExpr *loop = NEW_NODE(L, loop_expr, expr_span, next_node_id(L), body);
    struct HirExpr *outer = NEW_NODE(L, block, expr_span, next_node_id(L), outer_stmts, loop);

    struct HirExpr *next;
    {
        // call "next" on the iterator created earlier (result of evaluating "e->target")
        struct HirExpr *iterator = new_unary_path_expr(L, var_ident, next_node_id(L), HIR_PATH_LOCAL, var_id, RESOLVED_LOCAL);
        struct HirIdent next_ident = {.span = iter_ident.span, .name = SCAN_STR(L->C, "next")};
        struct HirExpr *target = NEW_NODE(L, name_selector, expr_span, next_node_id(L), iterator, next_ident);
        next = NEW_NODE(L, call_expr, expr_span, next_node_id(L), target, HirExprList_new(ALLOCATOR_OF(hir)));
    }

    {
        // match on the "Option<T>" returned by "(iter).next()"
        struct HirExpr *match = NEW_NODE(L, match_expr, expr_span, next_node_id(L), next, arms);
        HirStmtList_push(inner_stmts, NEW_NODE(L, expr_stmt, expr_span, next_node_id(L), match));
    }

    return outer;
}

// Transform "target[index]" into "<_ as Index<_, _>>::index(target, index)"
static struct HirExpr *LowerIndex(struct LowerAst *L, struct AstIndex *e)
{
    struct HirExpr *target = lower_expr(L, e->target);
    struct HirExpr *index = lower_expr(L, e->index);
    return NEW_NODE(L, index_expr, e->span, e->id, target, index);
}

static struct HirExpr *LowerSelector(struct LowerAst *L, struct AstSelector *e)
{
    struct HirExpr *target = lower_expr(L, e->target);
    if (e->is_index)
        return NEW_NODE(L, index_selector, e->span, e->id, target, e->index);
    struct HirIdent const ident = lower_ident(e->ident);
    return NEW_NODE(L, name_selector, e->span, e->id, target, ident);
}

static struct HirExpr *LowerJumpExpr(struct LowerAst *L, struct AstJumpExpr *e)
{
    return NEW_NODE(L, jump_expr, e->span, e->id, e->jump_kind);
}

static struct HirStmt *LowerDeclStmt(struct LowerAst *L, struct AstDeclStmt *s)
{
    if (AstIsUseDecl(s->decl))
        return NULL;
    struct HirDecl *decl = lower_decl(L, s->decl);
    return NEW_NODE(L, decl_stmt, s->span, s->id, decl);
}

static struct HirDecl *LowerGenericDecl(struct LowerAst *L, struct AstGenericDecl *d)
{
    if (d->is_type) {
        struct HirIdent const ident = lower_ident(d->t.ident);
        struct HirBoundList *bounds = lower_bounds(L, d->t.bounds);
        return NEW_NODE(L, generic_type_decl, d->span, d->id, d->did, ident, bounds);
    } else {
        struct HirIdent const ident = lower_ident(d->k.ident);
        struct HirType *type = lower_type(L, d->k.type);
        return NEW_NODE(L, generic_const_decl, d->span, d->id, d->did, type, ident);
    }
}

static struct HirType *LowerRefType(struct LowerAst *L, struct AstRefType *t)
{
    return NEW_NODE(L, ref_type, t->span, t->id, lower_type(L, t->type), (enum HirMutability)t->mut);
}

static struct HirType *LowerPathType(struct LowerAst *L, struct AstPathType *t)
{
    struct HirPath const path = lower_path(L, t->path);
    return NEW_NODE(L, path_type, t->span, t->id, path);
}

static struct HirType *LowerSliceType(struct LowerAst *L, struct AstSliceType *t)
{
    struct HirType *type = lower_type(L, t->type);
    return NEW_NODE(L, slice_type, t->span, t->id, type);
}

static struct HirType *LowerArrayType(struct LowerAst *L, struct AstArrayType *t)
{
    struct HirExpr *length = lower_expr(L, t->length);
    struct HirType *type = lower_type(L, t->type);
    return NEW_NODE(L, array_type, t->span, t->id, type, length);
}

static struct HirType *LowerProjectionType(struct LowerAst *L, struct AstProjectionType *t)
{
    return NEW_NODE(L, projection_type, t->span, t->id, lower_type(L, t->type),
            lower_path(L, t->trait), t->name);
}

static struct HirType *LowerTupleType(struct LowerAst *L, struct AstTupleType *t)
{
    if (t->types->count == 0) return unit_type(L, t->span);
    struct HirTypeList *elems = lower_type_list(L, t->types);
    return NEW_NODE(L, tuple_type, t->span, t->id, elems);
}

static struct HirType *LowerFnType(struct LowerAst *L, struct AstFnType *t)
{
    struct HirTypeList *params = lower_type_list(L, t->params);
    struct HirType *result = lower_or_create_return_type(L, t->span, t->result);
    return NEW_NODE(L, fn_ptr, t->span, t->id, params, result);
}

static struct HirType *LowerNeverType(struct LowerAst *L, struct AstNeverType *t)
{
    return NEW_NODE(L, never_type, t->span, t->id);
}

static struct HirType *LowerInferType(struct LowerAst *L, struct AstInferType *t)
{
    return NEW_NODE(L, infer_type, t->span, t->id);
}

static struct HirPat *LowerOrPat(struct LowerAst *L, struct AstOrPat *p)
{
    struct HirPatList *pats = lower_pat_list(L, p->pats);
    return NEW_NODE(L, or_pat, p->span, p->id, pats);
}

static struct HirPat *LowerDerefPat(struct LowerAst *L, struct AstDerefPat *p)
{
    struct HirPat *pointee = lower_pat(L, p->pointee);
    return NEW_NODE(L, deref_pat, p->span, p->id, pointee, (enum HirMutability)p->mut);
}

static struct HirPat *LowerFieldPat(struct LowerAst *L, struct AstFieldPat *p)
{
    struct HirIdent const ident = lower_ident(p->ident);
    struct HirPat *pat = lower_pat(L, p->pat);
    return NEW_NODE(L, field_pat, p->span, p->id, ident, pat, -1);
}

static struct HirPat *LowerStructPat(struct LowerAst *L, struct AstStructPat *p)
{
    struct HirPath const path = lower_path(L, p->path);
    struct HirPatList *fields = lower_pat_list(L, p->fields);
    return NEW_NODE(L, struct_pat, p->span, p->id, path, fields);
}

static struct HirPat *LowerVariantPat(struct LowerAst *L, struct AstVariantPat *p)
{
    struct HirPath const path = lower_path(L, p->path);
    struct HirPatList *fields = lower_pat_list(L, p->fields);
    return NEW_NODE(L, variant_pat, p->span, p->id, path, fields, -1);
}

static struct HirPat *LowerTuplePat(struct LowerAst *L, struct AstTuplePat *p)
{
    struct HirPatList *elems = lower_pat_list(L, p->elems);
    return NEW_NODE(L, tuple_pat, p->span, p->id, elems);
}

static struct HirPat *LowerIdentPat(struct LowerAst *L, struct AstIdentPat *p)
{
    struct HirIdent const ident = lower_ident(p->ident);
    struct ResolvedSegment const *res = SegmentTable_get(L->segtab, p->id);
    paw_assert(res != NULL);

    switch (res->kind) {
        case RESOLVED_LOCAL: {
            // NOTE: If "p" is part of an OR pattern, then "segment.target" contains the NodeId
            //       of the binding defined in the first alternative of the OR pattern (equal
            //       to "p->id" if "p" itself is in the first alternative). This is necessary
            //       for when bindings are assigned to registers during HIR lowering, since
            //       the result part of a match arm containing an OR pattern is copied for
            //       each alternative, and paths in the result part can refer to bindings in
            //       the first alternative. The NodeID-to-register mapping is updated before
            //       each copied result part is lowered to support patterns with bindings in
            //       different positions, like "(1, v) | (v, 2)", etc.
            struct HirPat *pat = p->is_ref
                ? NEW_NODE(L, ref_binding_pat, p->span, p->id, ident, (enum HirMutability)p->mut, (enum HirMutability)p->ref_mut)
                : NEW_NODE(L, value_binding_pat, p->span, p->id, ident, (enum HirMutability)p->mut);
            pat->hdr.id = res->var.id;
            return pat;
        }
        case RESOLVED_UPVALUE:
            LOWERING_ERROR(L, Unsupported, .span = ident.span);
        default: {
            struct AstDecl *decl = ast_get_node(L->ast, res->id);
            if (AstIsParamDecl(decl))
                return p->is_ref
                    ? NEW_NODE(L, ref_binding_pat, p->span, p->id, ident, (enum HirMutability)p->mut, (enum HirMutability)p->ref_mut)
                    : NEW_NODE(L, value_binding_pat, p->span, p->id, ident, (enum HirMutability)p->mut);

            HirSegments *segments = HirSegments_new(ALLOCATOR_OF(L->hir));
            add_and_register_segment(L, segments, p->span, next_node_id(L), ident, NULL, res->id, res->kind);
            struct HirPath const path = hir_path_create(ident.span, segments, HIR_PATH_ITEM);
            if (AstIsAdtDecl(decl))
                return NEW_NODE(L, struct_pat, p->span, p->id, path, HirPatList_new(ALLOCATOR_OF(L->hir)));

            // TODO: support named constant pattern
            if (AstIsConstDecl(decl))
                LOWERING_ERROR(L, Unsupported, .span = p->span);

            int const discr = AstGetVariantDecl(ast_get_node(L->ast, res->id))->index;
            return NEW_NODE(L, variant_pat, p->span, p->id, path, HirPatList_new(ALLOCATOR_OF(L->hir)), discr);
        }
    }
}

static struct HirPat *LowerPathPat(struct LowerAst *L, struct AstPathPat *p)
{
    struct HirPath const path = lower_path(L, p->path);
    switch (path.kind) {
        case HIR_PATH_UPVALUE:
            LOWERING_ERROR(L, Unsupported, .span = p->span);
        case HIR_PATH_LOCAL: {
            struct HirSegment const segment = LIST_FIRST(path.segments);
            struct HirPat *pat = NEW_NODE(L, value_binding_pat, p->span, p->id, segment.ident, HIR_IMMUTABLE);
            pat->hdr.id = segment.target.id;
            return pat;
        }
        case HIR_PATH_ITEM: {
            struct HirSegment const segment = LIST_FIRST(path.segments);
            struct AstDecl *decl = ast_get_node(L->ast, segment.target.id);
            if (AstIsParamDecl(decl)) {
                return NEW_NODE(L, value_binding_pat, p->span, p->id, segment.ident, HIR_IMMUTABLE);
            } else if (AstIsAdtDecl(decl)) {
                return NEW_NODE(L, struct_pat, p->span, p->id, path, HirPatList_new(ALLOCATOR_OF(L->hir)));
            }
            // (fallthrough)
        }
        case HIR_PATH_ASSOC: {
            NodeId const variant_id = LIST_LAST(path.segments).target.id;
            int const discr = AstGetVariantDecl(
                    ast_get_node(L->ast, variant_id))->index;
            HirPatList *empty = HirPatList_new(ALLOCATOR_OF(L->hir));
            return NEW_NODE(L, variant_pat, p->span, p->id, path, empty, discr);
        }
    }
}

static struct HirPat *LowerLiteralPat(struct LowerAst *L, struct AstLiteralPat *p)
{
    if (AstIsLiteralExpr(p->expr)) {
        // Special case for integers: normal lowering functions assume integers are positive and
        // have type paw_Uint so they can handle overflow (UnOp(Literal(i), -) is detected and
        // converted into Literal(-i) after checking for overflow).
        struct AstLiteralExpr *e = AstGetLiteralExpr(p->expr);
        if (e->lit_kind == AST_LIT_INT) {
            struct HirExpr *expr = NEW_NODE(L, int_lit, p->span, e->id, e->i.value, e->i.suffix);
            return NEW_NODE(L, literal_pat, p->span, p->id, expr);
        }
    }
    struct HirExpr *expr = lower_expr(L, p->expr);
    return NEW_NODE(L, literal_pat, p->span, p->id, expr);
}

static struct HirPat *LowerWildcardPat(struct LowerAst *L, struct AstWildcardPat *p)
{
    return NEW_NODE(L, wildcard_pat, p->span, p->id);
}

static struct HirDecl *LowerModuleDecl(struct LowerAst *L, struct AstModuleDecl *d)
{
    L->m = d; // focus on this module
    struct HirDeclList *items = lower_decl_list(L, d->items);

    struct HirModule const m = {
        .modno = d->modno,
        .name = d->ident.name,
        .items = items,
    };
    HirModuleList_push(L->hir->modules, m);
    return NULL; // no corresponding HIR node
}

static struct HirDecl *lower_decl(struct LowerAst *L, struct AstDecl *decl)
{
    struct HirDecl *result;
    switch (AST_KINDOF(decl)) {
#define DEFINE_CASE(X)                             \
        case kAst##X:                              \
            result = Lower##X(L, AstGet##X(decl)); \
            break;
        AST_DECL_LIST(DEFINE_CASE)
#undef DEFINE_CASE
    }
    return result;
}

static struct HirStmt *lower_stmt(struct LowerAst *L, struct AstStmt *stmt)
{
    switch (AST_KINDOF(stmt)) {
#define DEFINE_CASE(X)     \
        case kAst##X:      \
            return Lower##X(L, AstGet##X(stmt));
        AST_STMT_LIST(DEFINE_CASE)
#undef DEFINE_CASE
    }
}

static struct HirExpr *lower_expr(struct LowerAst *L, struct AstExpr *expr)
{
    switch (AST_KINDOF(expr)) {
#define DEFINE_CASE(X) \
    case kAst##X:      \
        return Lower##X(L, AstGet##X(expr));
        AST_EXPR_LIST(DEFINE_CASE)
#undef DEFINE_CASE
    }
}

static struct HirPat *lower_pat(struct LowerAst *L, struct AstPat *pat)
{
    switch (AST_KINDOF(pat)) {
#define DEFINE_CASE(X)     \
        case kAst##X:      \
            return Lower##X(L, AstGet##X(pat));
        AST_PAT_LIST(DEFINE_CASE)
#undef DEFINE_CASE
    }
}

static struct HirType *lower_type(struct LowerAst *L, struct AstType *type)
{
    switch (AST_KINDOF(type)) {
#define DEFINE_CASE(X)     \
        case kAst##X:      \
            return Lower##X(L, AstGet##X(type));
        AST_TYPE_LIST(DEFINE_CASE)
#undef DEFINE_CASE
    }
}

static NodeId find_builtin_fn(struct LowerAst *L, char const *modname, char const *name)
{
    Str const *modname_str = SCAN_STR(L->C, modname);
    Str const *name_str = SCAN_STR(L->C, name);
    LIST_XFOREACH (L->ast->modules, struct AstDecl *const, pmodule) {
        struct AstModuleDecl const *m = AstGetModuleDecl(*pmodule);
        if (pawS_eq(modname_str, m->ident.name)) {
            LIST_XFOREACH (m->items, struct AstDecl *const, pdecl) {
                if (AstIsFnDecl(*pdecl)) {
                    struct AstFnDecl const *d = AstGetFnDecl(*pdecl);
                    if (pawS_eq(d->ident.name, name_str))
                        return d->id;
                }
            }
            break;
        }
    }

    LOWERING_ERROR(L, Internal,
            .message = pawP_format_string(L->C, "builtin fn `%s::%s` no longer exists", modname, name),
            .span = {0});
}

void pawP_lower_ast(struct Compiler *C)
{
    struct Pool *pool = compiler_new_pool(C, C->aux_stats);

    paw_Env *P = ENV(C);
    struct Ast *ast = C->ast;
    struct LowerAst L = {
        .pool = pool,
        .a = POOL_ALLOCATOR(pool),
        .segtab = C->segtab,
        .ast = ast,
        .P = P,
        .C = C,
    };

    L.format_init = find_builtin_fn(&L, "ops", "__format_init");
    L.format_str = find_builtin_fn(&L, "ops", "__format_str");
    L.format_expr = find_builtin_fn(&L, "ops", "__format_expr");

    L.hir = C->hir = hir_new(C);
    L.hir->node_count = ast->node_count;
    lower_decl_list(&L, C->ast->modules);

    pawP_callback(C, "paw.on_build_hir", L.hir);

    // release AST memory
    ast_free(ast);
}
