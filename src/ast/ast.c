// Copyright (c) 2024, The paw Authors. All rights reserved.
// This source code is licensed under the MIT License, which can be found in
// LICENSE.md. See AUTHORS.md for a list of contributor names.

#include "ast.h"
#include "compiler/compiler.h"

#define FIRST_ARENA_SIZE 4096
#define LARGE_ARENA_MIN 32

struct Ast *ast_new(struct Compiler *C)
{
    paw_Env *P = ENV(C);
    struct Ast *ast = compiler_alloc(C, NULL, 0, sizeof(struct Ast));
    *ast = (struct Ast){
        .pool = C->ast_pool,
        .a = POOL_ALLOCATOR(C->ast_pool),
        .C = C,
        .P = P,
    };
    ast->modules = AstDeclList_new(ALLOCATOR_OF(ast));
    ast->nodes = AstNodeMap_new(ALLOCATOR_OF(ast));
    return ast;
}

void ast_free(struct Ast *ast)
{
    struct Compiler *C = ast->C;
    compiler_free_pool(C, C->ast_pool);
    C->ast_pool = NULL;
}

#define DEFINE_NODE_CONSTRUCTOR(name, T)                   \
    struct T *ast_new_##name(struct Ast *ast)           \
    {                                                      \
        return compiler_alloc(ast->C, NULL, 0, sizeof(struct T)); \
    }
DEFINE_NODE_CONSTRUCTOR(decl, AstDecl)
DEFINE_NODE_CONSTRUCTOR(stmt, AstStmt)
DEFINE_NODE_CONSTRUCTOR(type, AstType)
DEFINE_NODE_CONSTRUCTOR(expr, AstExpr)
DEFINE_NODE_CONSTRUCTOR(pat, AstPat)


#define VISITOR_CALL(V, name, x) ((V)->Visit##name != NULL \
        ? (V)->Visit##name(V, x) : 1)
#define VISITOR_POSTCALL(V, name, x) ((V)->PostVisit##name != NULL \
        ? (V)->PostVisit##name(V, x) : (void)0)

static void AcceptType(struct AstVisitor *V, struct AstType *node);
static void AcceptExpr(struct AstVisitor *V, struct AstExpr *node);
static void AcceptDecl(struct AstVisitor *V, struct AstDecl *node);
static void AcceptStmt(struct AstVisitor *V, struct AstStmt *node);
static void AcceptPat(struct AstVisitor *V, struct AstPat *node);

#define DEFINE_LIST_ACCEPTOR(name, T)                                                 \
    static void accept_##name##_list(struct AstVisitor *V, struct Ast##T##List *list) \
    {                                                                                 \
        if (list == NULL)                                                             \
            return;                                                                   \
        struct Ast##T *const *pnode;                                                  \
        LIST_FOREACH(list, pnode) {                                                 \
            Accept##T(V, *pnode);                                                     \
        }                                                                             \
    }
DEFINE_LIST_ACCEPTOR(decl, Decl)
DEFINE_LIST_ACCEPTOR(expr, Expr)
DEFINE_LIST_ACCEPTOR(stmt, Stmt)
DEFINE_LIST_ACCEPTOR(type, Type)
DEFINE_LIST_ACCEPTOR(pat, Pat)

static void accept_generic_arg(struct AstVisitor *V, struct AstGenericArg arg)
{
    if (arg.is_type) {
        AcceptType(V, arg.t);
    } else {
        AcceptExpr(V, arg.k);
    }
}

static void accept_generic_args(struct AstVisitor *V, struct AstGenericArgs *args)
{
    LIST_XFOREACH (args, struct AstGenericArg const, p)
        accept_generic_arg(V, *p);
}

static void AcceptBlock(struct AstVisitor *V, struct AstBlock *e)
{
    accept_stmt_list(V, e->stmts);
    if (e->result != NULL) AcceptExpr(V, e->result);
}

static void AcceptParenExpr(struct AstVisitor *V, struct AstParenExpr *e)
{
    AcceptExpr(V, e->expr);
}

static void AcceptStringExpr(struct AstVisitor *V, struct AstStringExpr *e)
{
    struct AstStringPart const *part;
    LIST_FOREACH (e->parts, part) {
        if (!part->is_str) AcceptExpr(V, part->expr);
    }
}

static void AcceptRangeExpr(struct AstVisitor *V, struct AstRangeExpr *e)
{
    if (e->lhs != NULL) AcceptExpr(V, e->lhs);
    if (e->rhs != NULL) AcceptExpr(V, e->rhs);
}

static void AcceptOpAssignExpr(struct AstVisitor *V, struct AstOpAssignExpr *e)
{
    AcceptExpr(V, e->lhs);
    AcceptExpr(V, e->rhs);
}

static void AcceptIfExpr(struct AstVisitor *V, struct AstIfExpr *e)
{
    AcceptExpr(V, e->cond);
    AcceptExpr(V, e->then_arm);
    if (e->else_arm != NULL)
        AcceptExpr(V, e->else_arm);
}

static void AcceptForExpr(struct AstVisitor *V, struct AstForExpr *e)
{
    // The ForExpr target, i.e. the `y` in `for x in y {...}` must be visited before the
    // pattern (the `x`) because the pattern might introduce new local variables. There
    // will be problems if one of these variables has the same name as a variable in the
    // target.
    AcceptExpr(V, e->target);
    AcceptPat(V, e->pat);
    AcceptExpr(V, e->block);
}

static void AcceptWhileExpr(struct AstVisitor *V, struct AstWhileExpr *e)
{
    AcceptExpr(V, e->cond);
    AcceptExpr(V, e->block);
}

static void AcceptLogicalExpr(struct AstVisitor *V, struct AstLogicalExpr *e)
{
    AcceptExpr(V, e->lhs);
    AcceptExpr(V, e->rhs);
}

static void AcceptFieldExpr(struct AstVisitor *V, struct AstFieldExpr *e)
{
    if (e->fid < 0)
        AcceptExpr(V, e->key);
    AcceptExpr(V, e->value);
}

static void AcceptAssignExpr(struct AstVisitor *V, struct AstAssignExpr *e)
{
    AcceptExpr(V, e->lhs);
    AcceptExpr(V, e->rhs);
}

static void AcceptMatchArm(struct AstVisitor *V, struct AstMatchArm *e)
{
    AcceptPat(V, e->pat);
    if (e->guard != NULL)
        AcceptExpr(V, e->guard);
    AcceptExpr(V, e->result);
}

static void AcceptMatchExpr(struct AstVisitor *V, struct AstMatchExpr *e)
{
    AcceptExpr(V, e->target);
    accept_expr_list(V, e->arms);
}

static void AcceptSegment(struct AstVisitor *V, struct AstSegment *seg)
{
    if (VISITOR_CALL(V, Segment, seg)) {
        if (seg->args != NULL)
            accept_generic_args(V, seg->args);
        VISITOR_POSTCALL(V, Segment, seg);
    }
}

static void AcceptPath(struct AstVisitor *V, struct AstPath *path)
{
    if (VISITOR_CALL(V, Path, path)) {
        struct AstSegment *pseg;
        LIST_FOREACH (path->segments, pseg) {
            AcceptSegment(V, pseg);
        }
        VISITOR_POSTCALL(V, Path, path);
    }
}

static void AcceptLiteralExpr(struct AstVisitor *V, struct AstLiteralExpr *e)
{
    switch (e->lit_kind) {
        case AST_LIT_COMPOSITE:
            AcceptPath(V, &e->composite.path);
            accept_expr_list(V, e->composite.items);
            break;
        case AST_LIT_TUPLE:
            accept_expr_list(V, e->tuple.elems);
            break;
        case AST_LIT_ARRAY:
            accept_expr_list(V, e->array.elems);
            break;
        default:
            break;
    }
}

static void AcceptTryExpr(struct AstVisitor *V, struct AstTryExpr *e)
{
    AcceptExpr(V, e->target);
}

static void AcceptAddrOfExpr(struct AstVisitor *V, struct AstAddrOfExpr *e)
{
    AcceptExpr(V, e->target);
}

static void AcceptUnOpExpr(struct AstVisitor *V, struct AstUnOpExpr *e)
{
    AcceptExpr(V, e->target);
}

static void AcceptBinOpExpr(struct AstVisitor *V, struct AstBinOpExpr *e)
{
    AcceptExpr(V, e->lhs);
    AcceptExpr(V, e->rhs);
}

static void AcceptLetStmt(struct AstVisitor *V, struct AstLetStmt *s)
{
    if (s->tag != NULL)
        AcceptType(V, s->tag);
    if (s->init != NULL)
        AcceptExpr(V, s->init);
    if (s->pat != NULL)
        AcceptPat(V, s->pat);
}

static void AcceptExprStmt(struct AstVisitor *V, struct AstExprStmt *s)
{
    AcceptExpr(V, s->expr);
}

static void AcceptClosureExpr(struct AstVisitor *V, struct AstClosureExpr *e)
{
    accept_decl_list(V, e->params);
    if (e->result != NULL)
        AcceptType(V, e->result);
    AcceptExpr(V, e->expr);
}

static void AcceptModuleDecl(struct AstVisitor *V, struct AstModuleDecl *d)
{
    accept_decl_list(V, d->items);
}

static void AcceptFieldDecl(struct AstVisitor *V, struct AstFieldDecl *d)
{
    if (d->tag != NULL)
        AcceptType(V, d->tag);
}

static void AcceptParamDecl(struct AstVisitor *V, struct AstParamDecl *d)
{
    if (d->tag != NULL)
        AcceptType(V, d->tag);
}

static void AcceptTypeDecl(struct AstVisitor *V, struct AstTypeDecl *d)
{
    accept_decl_list(V, d->generics);
    if (d->bounds != NULL) {
        LIST_XFOREACH (d->bounds, struct AstGenericBound, p)
            AcceptPath(V, &p->path);
    }
    if (d->rhs != NULL)
        AcceptType(V, d->rhs);
}

static void AcceptGenericDecl(struct AstVisitor *V, struct AstGenericDecl *d)
{
    if (d->is_type) {
        if (d->t.bounds != NULL) {
            LIST_XFOREACH (d->t.bounds, struct AstGenericBound, p)
                AcceptPath(V, &p->path);
        }
    } else {
        AcceptType(V, d->k.type);
    }
}

static void AcceptVariantDecl(struct AstVisitor *V, struct AstVariantDecl *d)
{
    accept_decl_list(V, d->fields);
}

static void AcceptImplDecl(struct AstVisitor *V, struct AstImplDecl *d)
{
    accept_decl_list(V, d->generics);
    if (d->trait != NULL)
        AcceptType(V, d->trait);
    AcceptType(V, d->type);
    accept_decl_list(V, d->types);
    accept_decl_list(V, d->constants);
    accept_decl_list(V, d->methods);
}

static void AcceptAdtDecl(struct AstVisitor *V, struct AstAdtDecl *d)
{
    accept_decl_list(V, d->generics);
    accept_decl_list(V, d->variants);
}

static void AcceptTraitDecl(struct AstVisitor *V, struct AstTraitDecl *d)
{
    accept_decl_list(V, d->generics);
    if (d->supertraits != NULL) {
        LIST_XFOREACH (d->supertraits, struct AstGenericBound, p)
            AcceptPath(V, &p->path);
    }
    accept_decl_list(V, d->types);
    accept_decl_list(V, d->methods);
}

static void AcceptConstDecl(struct AstVisitor *V, struct AstConstDecl *d)
{
    AcceptType(V, d->tag);
    if (d->init != NULL)
        AcceptExpr(V, d->init);
}

static void AcceptReturnExpr(struct AstVisitor *V, struct AstReturnExpr *s)
{
    if (s->expr != NULL)
        AcceptExpr(V, s->expr);
}

static void AcceptCallExpr(struct AstVisitor *V, struct AstCallExpr *e)
{
    AcceptExpr(V, e->target);
    accept_expr_list(V, e->args);
}

static void AcceptConversionExpr(struct AstVisitor *V, struct AstConversionExpr *e)
{
    AcceptExpr(V, e->from);
    AcceptType(V, e->to);
}

static void AcceptProjectionExpr(struct AstVisitor *V, struct AstProjectionExpr *t)
{
    AcceptType(V, t->type);
    AcceptPath(V, &t->trait);
}

static void AcceptPathExpr(struct AstVisitor *V, struct AstPathExpr *e)
{
    AcceptPath(V, &e->path);
}

static void AcceptFnDecl(struct AstVisitor *V, struct AstFnDecl *d)
{
    accept_decl_list(V, d->generics);
    accept_decl_list(V, d->params);
    if (d->result != NULL) AcceptType(V, d->result);
    if (d->body != NULL) AcceptExpr(V, d->body);
}

static void AcceptUseDecl(struct AstVisitor *V, struct AstUseDecl *d)
{
    AcceptPath(V, &d->path);
}

static void AcceptLoopExpr(struct AstVisitor *V, struct AstLoopExpr *s)
{
    AcceptExpr(V, s->block);
}

static void AcceptJumpExpr(struct AstVisitor *V, struct AstJumpExpr *s)
{
    PAW_UNUSED(V);
    PAW_UNUSED(s);
}

static void AcceptIndex(struct AstVisitor *V, struct AstIndex *e)
{
    AcceptExpr(V, e->target);
    AcceptExpr(V, e->index);
}

static void AcceptSelector(struct AstVisitor *V, struct AstSelector *e)
{
    AcceptExpr(V, e->target);
}

static void AcceptDeclStmt(struct AstVisitor *V, struct AstDeclStmt *s)
{
    AcceptDecl(V, s->decl);
}

static void AcceptFnType(struct AstVisitor *V, struct AstFnType *t)
{
    accept_type_list(V, t->params);
    if (t->result != NULL) AcceptType(V, t->result);
}

static void AcceptSliceType(struct AstVisitor *V, struct AstSliceType *t)
{
    AcceptType(V, t->type);
}

static void AcceptArrayType(struct AstVisitor *V, struct AstArrayType *t)
{
    AcceptExpr(V, t->length);
    AcceptType(V, t->type);
}

static void AcceptTupleType(struct AstVisitor *V, struct AstTupleType *t)
{
    accept_type_list(V, t->types);
}

static void AcceptProjectionType(struct AstVisitor *V, struct AstProjectionType *t)
{
    AcceptType(V, t->type);
    AcceptPath(V, &t->trait);
}

static void AcceptNeverType(struct AstVisitor *V, struct AstNeverType *t)
{
    PAW_UNUSED(V);
    PAW_UNUSED(t);
}

static void AcceptInferType(struct AstVisitor *V, struct AstInferType *t)
{
    PAW_UNUSED(V);
    PAW_UNUSED(t);
}

static void AcceptRefType(struct AstVisitor *V, struct AstRefType *t)
{
    AcceptType(V, t->type);
}

static void AcceptPathType(struct AstVisitor *V, struct AstPathType *t)
{
    LIST_XFOREACH (t->path.segments, struct AstSegment const, p) {
        if (p->args != NULL)
            accept_generic_args(V, p->args);
    }
}

static void AcceptOrPat(struct AstVisitor *V, struct AstOrPat *e)
{
    accept_pat_list(V, e->pats);
}

static void AcceptDerefPat(struct AstVisitor *V, struct AstDerefPat *e)
{
    AcceptPat(V, e->pointee);
}

static void AcceptFieldPat(struct AstVisitor *V, struct AstFieldPat *p)
{
    AcceptPat(V, p->pat);
}

static void AcceptStructPat(struct AstVisitor *V, struct AstStructPat *p)
{
    AcceptPath(V, &p->path);
    accept_pat_list(V, p->fields);
}

static void AcceptVariantPat(struct AstVisitor *V, struct AstVariantPat *p)
{
    AcceptPath(V, &p->path);
    accept_pat_list(V, p->fields);
}

static void AcceptTuplePat(struct AstVisitor *V, struct AstTuplePat *p)
{
    accept_pat_list(V, p->elems);
}

static void AcceptIdentPat(struct AstVisitor *V, struct AstIdentPat *p)
{
    PAW_UNUSED(V);
    PAW_UNUSED(p);
}

static void AcceptPathPat(struct AstVisitor *V, struct AstPathPat *p)
{
    AcceptPath(V, &p->path);
}

static void AcceptLiteralPat(struct AstVisitor *V, struct AstLiteralPat *p)
{
    AcceptExpr(V, p->expr);
}

static void AcceptWildcardPat(struct AstVisitor *V, struct AstWildcardPat *p)
{
    PAW_UNUSED(V);
    PAW_UNUSED(p);
}

#define DEFINE_VISITOR_CASES(X)             \
    case kAst##X: {                         \
        struct Ast##X *x = AstGet##X(node); \
        if (VISITOR_CALL(V, X, x)) {        \
            Accept##X(V, x);                \
            VISITOR_POSTCALL(V, X, x);      \
        }                                   \
        break;                              \
    }

static void AcceptExpr(struct AstVisitor *V, struct AstExpr *node)
{
    paw_assert(node != NULL);
    if (!V->VisitExpr(V, node))
        return;

    switch (AST_KINDOF(node)) {
        AST_EXPR_LIST(DEFINE_VISITOR_CASES)
    }

    V->PostVisitExpr(V, node);
}

static void AcceptDecl(struct AstVisitor *V, struct AstDecl *node)
{
    paw_assert(node != NULL);
    if (!V->VisitDecl(V, node))
        return;

    switch (AST_KINDOF(node)) {
        AST_DECL_LIST(DEFINE_VISITOR_CASES)
    }

    V->PostVisitDecl(V, node);
}

static void AcceptStmt(struct AstVisitor *V, struct AstStmt *node)
{
    paw_assert(node != NULL);
    if (!V->VisitStmt(V, node))
        return;

    switch (AST_KINDOF(node)) {
        AST_STMT_LIST(DEFINE_VISITOR_CASES)
    }

    V->PostVisitStmt(V, node);
}

static void AcceptType(struct AstVisitor *V, struct AstType *node)
{
    paw_assert(node != NULL);
    if (!V->VisitType(V, node))
        return;

    switch (AST_KINDOF(node)) {
        AST_TYPE_LIST(DEFINE_VISITOR_CASES)
    }

    V->PostVisitType(V, node);
}

static void AcceptPat(struct AstVisitor *V, struct AstPat *node)
{
    paw_assert(node != NULL);
    if (!V->VisitPat(V, node))
        return;

    switch (AST_KINDOF(node)) {
        AST_PAT_LIST(DEFINE_VISITOR_CASES)
    }

    V->PostVisitPat(V, node);
}

#undef DEFINE_VISITOR_CASES
#undef VISITOR_POSTCALL
#undef VISITOR_CALL

static paw_Bool default_visit_path(struct AstVisitor *V, struct AstPath *node)
{
    (PAW_UNUSED(V), PAW_UNUSED(node));
    return PAW_TRUE;
}

static paw_Bool default_visit_segment(struct AstVisitor *V, struct AstSegment *node)
{
    (PAW_UNUSED(V), PAW_UNUSED(node));
    return PAW_TRUE;
}

static paw_Bool default_visit_expr(struct AstVisitor *V, struct AstExpr *node)
{
    (PAW_UNUSED(V), PAW_UNUSED(node));
    return PAW_TRUE;
}

static paw_Bool default_visit_decl(struct AstVisitor *V, struct AstDecl *node)
{
    (PAW_UNUSED(V), PAW_UNUSED(node));
    return PAW_TRUE;
}

static paw_Bool default_visit_stmt(struct AstVisitor *V, struct AstStmt *node)
{
    (PAW_UNUSED(V), PAW_UNUSED(node));
    return PAW_TRUE;
}

static paw_Bool default_visit_type(struct AstVisitor *V, struct AstType *node)
{
    (PAW_UNUSED(V), PAW_UNUSED(node));
    return PAW_TRUE;
}

static paw_Bool default_visit_pat(struct AstVisitor *V, struct AstPat *node)
{
    (PAW_UNUSED(V), PAW_UNUSED(node));
    return PAW_TRUE;
}

static void default_post_visit_path(struct AstVisitor *V, struct AstPath *node)
{
    (PAW_UNUSED(V), PAW_UNUSED(node));
}

static void default_post_visit_segment(struct AstVisitor *V, struct AstSegment *node)
{
    (PAW_UNUSED(V), PAW_UNUSED(node));
}

static void default_post_visit_expr(struct AstVisitor *V, struct AstExpr *node)
{
    (PAW_UNUSED(V), PAW_UNUSED(node));
}

static void default_post_visit_decl(struct AstVisitor *V, struct AstDecl *node)
{
    (PAW_UNUSED(V), PAW_UNUSED(node));
}

static void default_post_visit_stmt(struct AstVisitor *V, struct AstStmt *node)
{
    (PAW_UNUSED(V), PAW_UNUSED(node));
}

static void default_post_visit_type(struct AstVisitor *V, struct AstType *node)
{
    (PAW_UNUSED(V), PAW_UNUSED(node));
}

static void default_post_visit_pat(struct AstVisitor *V, struct AstPat *node)
{
    (PAW_UNUSED(V), PAW_UNUSED(node));
}

void ast_visitor_init(struct AstVisitor *V, struct Ast *ast, void *ud)
{
    *V = (struct AstVisitor){
        .ast = ast,
        .ud = ud,

        .VisitPath = default_visit_path,
        .VisitSegment = default_visit_segment,
        .VisitExpr = default_visit_expr,
        .VisitDecl = default_visit_decl,
        .VisitStmt = default_visit_stmt,
        .VisitType = default_visit_type,
        .VisitPat = default_visit_pat,

        .PostVisitPath = default_post_visit_path,
        .PostVisitSegment = default_post_visit_segment,
        .PostVisitExpr = default_post_visit_expr,
        .PostVisitDecl = default_post_visit_decl,
        .PostVisitStmt = default_post_visit_stmt,
        .PostVisitType = default_post_visit_type,
        .PostVisitPat = default_post_visit_pat,
    };
}

void ast_visit_generic_arg(struct AstVisitor *V, struct AstGenericArg arg)
{
    accept_generic_arg(V, arg);
}

void ast_visit_generic_args(struct AstVisitor *V, struct AstGenericArgs *args)
{
    accept_generic_args(V, args);
}

#define DEFINE_VISITORS(name, T)                                                     \
    void ast_visit_##name(struct AstVisitor *V, struct Ast##T *node)              \
    {                                                                                \
        if (node != NULL) Accept##T(V, node);                                        \
    }                                                                                \
    void ast_visit_##name##_list(struct AstVisitor *V, struct Ast##T##List *list) \
    {                                                                                \
        if (list == NULL)                                                            \
            return;                                                                  \
        struct Ast##T *const *pt;                                                    \
        LIST_FOREACH (list, pt) {                                                  \
            ast_visit_##name(V, *pt);                                             \
        }                                                                            \
    }
DEFINE_VISITORS(expr, Expr)
DEFINE_VISITORS(decl, Decl)
DEFINE_VISITORS(stmt, Stmt)
DEFINE_VISITORS(type, Type)
DEFINE_VISITORS(pat, Pat)
#undef DEFINE_VISITORS


static char const *kAstTypeNames[] = {
#define X(Name_) "Ast" #Name_,
    AST_TYPE_LIST(X)
#undef X
};

static char const *kAstExprNames[] = {
#define X(Name_) "Ast" #Name_,
    AST_EXPR_LIST(X)
#undef X
};

static char const *kAstPatNames[] = {
#define X(Name_) "Ast" #Name_,
    AST_PAT_LIST(X)
#undef X
};

static char const *kAstStmtNames[] = {
#define X(Name_) "Ast" #Name_,
    AST_STMT_LIST(X)
#undef X
};

static char const *kAstDeclNames[] = {
#define X(Name_) "Ast" #Name_,
    AST_DECL_LIST(X)
#undef X
};


typedef struct Printer {
    struct Ast *ast;
    Buffer *buf;
    paw_Env *P;
    int indent;
} Printer;

#define DUMP_LITERAL(P, lit) L_ADD_LITERAL(ENV(P), (P)->buf, lit)
#define DUMP_STRING(P, str) lib_add_string(ENV(P), (P)->buf, str)
#define DUMP_FSTRING(P, ...) lib_add_fstring(ENV(P), (P)->buf, __VA_ARGS__)

static void indent_line(Printer *P)
{
    for (int i = 0; i < P->indent; ++i) {
        DUMP_LITERAL(P, "  ");
    }
}

#define DUMP_FMT(P, ...) (indent_line(P), lib_add_fstring(ENV(P), (P)->buf, __VA_ARGS__))
#define DUMP_CSTR(P, msg) (indent_line(P), lib_add_string(ENV(P), (P)->buf, msg))
#define DUMP_BLOCK(P, b) CHECK_EXP(AstIsBlock(AST_CAST_EXPR(b)), dump_expr(P, AST_CAST_EXPR(b)))
#define DUMP_NAME(P, s) DUMP_FMT(P, "name: %s\n", s ? s->text : "(null)")

static void dump_type(Printer *P, struct AstType *t);
static void dump_expr(Printer *P, struct AstExpr *e);
static void dump_decl(Printer *P, struct AstDecl *d);
static void dump_stmt(Printer *P, struct AstStmt *s);

#define DEFINE_LIST_PRINTER(name, T)                                 \
    static void dump_##name##_list(Printer *P, struct T##List *list, \
                                   const char *name)                 \
    {                                                                \
        DUMP_FMT(P, "%s: ", name);                                   \
        if (list != NULL) {                                          \
            DUMP_LITERAL(P, "{\n");                                  \
            ++P->indent;                                             \
            if (list != NULL) {                                      \
                DUMP_CSTR(P, "" /* indent */);                       \
                for (int i = 0; i < list->count; ++i) {              \
                    dump_##name(P, list->data[i]);                   \
                }                                                    \
            }                                                        \
            --P->indent;                                             \
            DUMP_LITERAL(P, "}\n");                                  \
        } else {                                                     \
            DUMP_LITERAL(P, " NULL\n");                              \
        }                                                            \
    }
DEFINE_LIST_PRINTER(expr, AstExpr)
DEFINE_LIST_PRINTER(type, AstType)
DEFINE_LIST_PRINTER(decl, AstDecl)
DEFINE_LIST_PRINTER(stmt, AstStmt)

#define DEFINE_KIND_PRINTER(name, T)                                   \
    static int print_##name##_kind(Printer *P, void *node)             \
    {                                                                  \
        if (node != NULL) {                                            \
            struct T *typed = node;                                    \
            DUMP_FSTRING(P, "%s {\n", k##T##Names[AST_KINDOF(typed)]); \
            return 0;                                                  \
        }                                                              \
        return -1;                                                     \
    }
DEFINE_KIND_PRINTER(expr, AstExpr)
DEFINE_KIND_PRINTER(type, AstType)
DEFINE_KIND_PRINTER(decl, AstDecl)
DEFINE_KIND_PRINTER(stmt, AstStmt)

static void add_span(Printer *P, struct SourceSpan span)
{
}

static void dump_generic_args(struct Printer *P, struct AstGenericArgs *args)
{
    if (args != NULL) {
        DUMP_CSTR(P, "<");

        int index;
        struct AstGenericArg const *p;
        LIST_ENUMERATE (args, index, p) {
            if (index > 0) DUMP_CSTR(P, ", ");
            if (p->is_type) {
                dump_type(P, p->t);
            } else {
                dump_expr(P, p->k);
            }
        }

        DUMP_CSTR(P, "<");
    }
}
static void dump_path(Printer *P, struct AstPath *p)
{
    struct AstSegment *pseg;
    LIST_FOREACH(p->segments, pseg) {
        DUMP_NAME(P, pseg->ident.name);
        dump_generic_args(P, pseg->args);
    }
}

static void dump_decl(Printer *P, struct AstDecl *decl)
{
    if (print_decl_kind(P, decl)) {
        DUMP_LITERAL(P, "(null)\n");
        return;
    }
    ++P->indent;
    add_span(P, decl->hdr.span);
    switch (AST_KINDOF(decl)) {
        case kAstModuleDecl: {
            struct AstModuleDecl *d = AstGetModuleDecl(decl);
            dump_decl_list(P, d->items, "items");
            break;
        }
        case kAstTraitDecl: {
            struct AstTraitDecl *d = AstGetTraitDecl(decl);
            DUMP_FMT(P, "name: %s\n", d->ident.name->text);
            DUMP_FMT(P, "is_pub: %d\n", d->is_pub);
            dump_decl_list(P, d->generics, "generics");
            dump_decl_list(P, d->types, "types");
            dump_decl_list(P, d->methods, "methods");
            break;
        }
        case kAstUseDecl: {
            struct AstUseDecl *d = AstGetUseDecl(decl);
            DUMP_FMT(P, "path: %s\n", ast_print_path(P->ast, d->path));
            if (d->use_kind == AST_USE_GLOB) {
                DUMP_LITERAL(P, "kind: GLOB");
            } else if (d->use_kind == AST_USE_ALIAS) {
                DUMP_LITERAL(P, "kind: ALIAS");
                DUMP_FMT(P, "as: %s\n", d->as.name->text);
            } else {
                DUMP_LITERAL(P, "kind: NORMAL");
            }
            break;
        }
        case kAstFnDecl: {
            struct AstFnDecl *d = AstGetFnDecl(decl);
            DUMP_FMT(P, "name: %s\n", d->ident.name->text);
            DUMP_FMT(P, "is_pub: %d\n", d->is_pub);
            DUMP_FMT(P, "is_method: %d\n", d->is_method);
            dump_decl_list(P, d->generics, "generics");
            dump_decl_list(P, d->params, "params");
            DUMP_CSTR(P, "result: ");
            dump_type(P, d->result);
            DUMP_CSTR(P, "body: ");
            dump_expr(P, d->body);
            break;
        }
        case kAstFieldDecl: {
            struct AstFieldDecl *d = AstGetFieldDecl(decl);
            DUMP_NAME(P, d->ident.name);
            DUMP_CSTR(P, "tag: ");
            dump_type(P, d->tag);
            DUMP_FMT(P, "is_pub: %d\n", d->is_pub);
            break;
        }
        case kAstParamDecl: {
            struct AstParamDecl *d = AstGetParamDecl(decl);
            DUMP_NAME(P, d->ident.name);
            DUMP_CSTR(P, "tag: ");
            dump_type(P, d->tag);
            break;
        }
        case kAstConstDecl: {
            struct AstConstDecl *d = AstGetConstDecl(decl);
            DUMP_NAME(P, d->ident.name);
            DUMP_CSTR(P, "tag: ");
            dump_type(P, d->tag);
            DUMP_CSTR(P, "init: ");
            dump_expr(P, d->init);
            DUMP_FMT(P, "is_pub: %d\n", d->is_pub);
            break;
        }
        case kAstVariantDecl: {
            struct AstVariantDecl *d = AstGetVariantDecl(decl);
            DUMP_NAME(P, d->ident.name);
            dump_decl_list(P, d->fields, "fields");
            break;
        }
        case kAstImplDecl: {
            struct AstImplDecl *d = AstGetImplDecl(decl);
            if (d->trait != NULL) {
                DUMP_CSTR(P, "trait: ");
                dump_type(P, d->trait);
            }
            DUMP_CSTR(P, "type: ");
            dump_type(P, d->type);
            dump_decl_list(P, d->generics, "generics");
            dump_decl_list(P, d->types, "types");
            dump_decl_list(P, d->constants, "constants");
            dump_decl_list(P, d->methods, "methods");
            break;
        }
        case kAstAdtDecl: {
            struct AstAdtDecl *d = AstGetAdtDecl(decl);
            DUMP_NAME(P, d->ident.name);
            DUMP_FMT(P, "is_struct: %d\n", d->is_struct);
            DUMP_FMT(P, "is_pub: %d\n", d->is_pub);
            dump_decl_list(P, d->generics, "generics");
            dump_decl_list(P, d->variants, "variants");
            break;
        }
        case kAstGenericDecl: {
            struct AstGenericDecl *d = AstGetGenericDecl(decl);
            if (d->is_type) {
                DUMP_NAME(P, d->t.ident.name);
            } else {
                DUMP_CSTR(P, "const ");
                DUMP_NAME(P, d->k.ident.name);
                DUMP_CSTR(P, ": ");
                dump_type(P, d->k.type);
            }
            break;
        }
        case kAstTypeDecl: {
            struct AstTypeDecl *d = AstGetTypeDecl(decl);
            DUMP_NAME(P, d->ident.name);
            dump_decl_list(P, d->generics, "generics");
            DUMP_FMT(P, "is_pub: %d\n", d->is_pub);
            if (d->rhs != NULL) {
                DUMP_CSTR(P, "rhs: ");
                dump_type(P, d->rhs);
            }
            break;
        }
    }
    --P->indent;
    DUMP_CSTR(P, "}\n");
}

static void dump_stmt(Printer *P, struct AstStmt *stmt)
{
    if (print_stmt_kind(P, stmt)) {
        DUMP_LITERAL(P, "(null)\n");
        return;
    }
    ++P->indent;
    add_span(P, stmt->hdr.span);
    switch (AST_KINDOF(stmt)) {
        case kAstLetStmt: {
            struct AstLetStmt *s = AstGetLetStmt(stmt);
            DUMP_CSTR(P, "pat: ");
//            dump_pat(P, s->pat);
            DUMP_CSTR(P, "tag: ");
            dump_type(P, s->tag);
            DUMP_CSTR(P, "init: ");
            dump_expr(P, s->init);
            break;
        }
        case kAstExprStmt: {
            struct AstExprStmt *s = AstGetExprStmt(stmt);
            DUMP_CSTR(P, "expr: ");
            dump_expr(P, s->expr);
            break;
        }
        case kAstDeclStmt: {
            struct AstDeclStmt *s = AstGetDeclStmt(stmt);
            DUMP_CSTR(P, "decl: ");
            dump_decl(P, s->decl);
            break;
        }
    }
    --P->indent;
    DUMP_CSTR(P, "}\n");
}

static void dump_type(Printer *P, struct AstType *type)
{
    if (print_type_kind(P, type)) {
        DUMP_LITERAL(P, "(null)\n");
        return;
    }
    ++P->indent;
    add_span(P, type->hdr.span);
    switch (AST_KINDOF(type)) {
        case kAstProjectionType: {
            struct AstProjectionType *t = AstGetProjectionType(type);
            DUMP_CSTR(P, "type: ");
            dump_type(P, t->type);
            DUMP_CSTR(P, "trait: ");
            dump_path(P, &t->trait);
            DUMP_FMT(P, "name: \"%s\"", t->name->text);
            break;
        }
        case kAstRefType: {
            struct AstRefType *t = AstGetRefType(type);
            DUMP_CSTR(P, "type: ");
            dump_type(P, t->type);
            DUMP_FMT(P, "mut: %s", t->mut == AST_MUTABLE ? "true" : "false");
            break;
        }
        case kAstPathType: {
            struct AstPathType *t = AstGetPathType(type);
            DUMP_CSTR(P, "path: ");
            dump_path(P, &t->path);
            break;
        }
        case kAstSliceType: {
            struct AstSliceType *t = AstGetSliceType(type);
            DUMP_CSTR(P, "type: ");
            dump_type(P, t->type);
            break;
        }
        case kAstArrayType: {
            struct AstArrayType *t = AstGetArrayType(type);
            DUMP_CSTR(P, "type: ");
            dump_type(P, t->type);
            DUMP_CSTR(P, "length: ");
            dump_expr(P, t->length);
            break;
        }
        case kAstTupleType: {
            struct AstTupleType *t = AstGetTupleType(type);
            dump_type_list(P, t->types, "elems");
            break;
        }
        case kAstNeverType:
        case kAstInferType:
            break;
        case kAstFnType: {
            struct AstFnType *t = AstGetFnType(type);
            dump_type_list(P, t->params, "params");
            DUMP_CSTR(P, "result: ");
            dump_type(P, t->result);
            break;
        }
    }
    --P->indent;
    DUMP_CSTR(P, "}\n");
}

static void dump_expr(Printer *P, struct AstExpr *expr)
{
    if (print_expr_kind(P, expr)) {
        DUMP_LITERAL(P, "(null)\n");
        return;
    }
    ++P->indent;
    add_span(P, expr->hdr.span);
    switch (AST_KINDOF(expr)) {
        case kAstParenExpr: {
            struct AstParenExpr *e = AstGetParenExpr(expr);
            PAW_UNUSED(e);
            break;
        }
        case kAstLogicalExpr: {
            struct AstLogicalExpr *e = AstGetLogicalExpr(expr);
            PAW_UNUSED(e);
            break;
        }
        case kAstPathExpr: {
            struct AstPathExpr *e = AstGetPathExpr(expr);
            PAW_UNUSED(e);
            break;
        }
        case kAstTryExpr: {
            struct AstTryExpr *e = AstGetTryExpr(expr);
            PAW_UNUSED(e);
            break;
        }
        case kAstMatchExpr: {
            struct AstMatchExpr *e = AstGetMatchExpr(expr);
            PAW_UNUSED(e);
            break;
        }
        case kAstMatchArm: {
            struct AstMatchArm *e = AstGetMatchArm(expr);
            PAW_UNUSED(e);
            break;
        }
        case kAstClosureExpr: {
            struct AstClosureExpr *e = AstGetClosureExpr(expr);
            PAW_UNUSED(e);
            break;
        }
        case kAstProjectionExpr: {
            struct AstProjectionExpr *e = AstGetProjectionExpr(expr);
            PAW_UNUSED(e);
            break;
        }
        case kAstConversionExpr: {
            struct AstConversionExpr *e = AstGetConversionExpr(expr);
            PAW_UNUSED(e);
            break;
        }
        case kAstFieldExpr: {
            struct AstFieldExpr *e = AstGetFieldExpr(expr);
            PAW_UNUSED(e);
            break;
        }
        case kAstJumpExpr: {
            struct AstJumpExpr *e = AstGetJumpExpr(expr);
            PAW_UNUSED(e);
            break;
        }
        case kAstLiteralExpr: {
            struct AstLiteralExpr *e = AstGetLiteralExpr(expr);
            switch (e->lit_kind) {
                case AST_LIT_BOOL:
                    DUMP_CSTR(P, "lit_kind: BOOL\n");
                    DUMP_FMT(P, "value: %s\n", e->b ? "true" : "false");
                    break;
                case AST_LIT_CHAR:
                    DUMP_CSTR(P, "lit_kind: CHAR\n");
                    DUMP_FMT(P, "value: '%c'\n", e->c);
                    break;
                case AST_LIT_INT:
                    DUMP_CSTR(P, "lit_kind: INT\n");
                    DUMP_FMT(P, "value: %I\n", e->i.value);
                    DUMP_FMT(P, "suffix: %s\n", e->i.suffix);
                    break;
                case AST_LIT_FLOAT:
                    DUMP_CSTR(P, "lit_kind: FLOAT\n");
                    DUMP_FMT(P, "value: %f\n", e->f.value);
                    DUMP_FMT(P, "suffix: %s\n", e->f.suffix);
                    break;
                case AST_LIT_STR:
                    DUMP_CSTR(P, "lit_kind: STR\n");
                    DUMP_FMT(P, "value: \"%s\"\n", e->s->text);
                    break;
                case AST_LIT_ARRAY:
                    DUMP_CSTR(P, "lit_kind: ARRAY\n");
                    dump_expr_list(P, e->array.elems, "elems");
                    break;
                case AST_LIT_TUPLE:
                    DUMP_CSTR(P, "lit_kind: TUPLE\n");
                    dump_expr_list(P, e->tuple.elems, "fields");
                    break;
                case AST_LIT_COMPOSITE:
                    DUMP_CSTR(P, "lit_kind: COMPOSITE\n");
                    DUMP_CSTR(P, "target: ");
                    dump_path(P, &e->composite.path);
                    dump_expr_list(P, e->composite.items, "items");
                    break;
            }
            break;
        }
        case kAstStringExpr: {
            struct AstStringExpr *e = AstGetStringExpr(expr);
            PAW_UNUSED(e);
            // TODO
            break;
        }
        case kAstAddrOfExpr: {
            struct AstAddrOfExpr *e = AstGetAddrOfExpr(expr);
            DUMP_CSTR(P, "target: ");
            DUMP_FMT(P, "mut: %d\n", e->mut == AST_MUTABLE ? "true" : "false");
            dump_expr(P, e->target);
            break;
        }
        case kAstUnOpExpr: {
            struct AstUnOpExpr *e = AstGetUnOpExpr(expr);
            DUMP_FMT(P, "op: %d\n", e->op);
            DUMP_CSTR(P, "target: ");
            dump_expr(P, e->target);
            break;
        }
        case kAstAssignExpr: {
            struct AstAssignExpr *e = AstGetAssignExpr(expr);
            DUMP_CSTR(P, "lhs: ");
            dump_expr(P, e->lhs);
            DUMP_CSTR(P, "rhs: ");
            dump_expr(P, e->rhs);
            break;
        }
        case kAstOpAssignExpr: {
            struct AstOpAssignExpr *e = AstGetOpAssignExpr(expr);
            DUMP_FMT(P, "op: %d\n", e->op);
            DUMP_CSTR(P, "lhs: ");
            dump_expr(P, e->lhs);
            DUMP_CSTR(P, "rhs: ");
            dump_expr(P, e->rhs);
            break;
        }
        case kAstBinOpExpr: {
            struct AstBinOpExpr *e = AstGetBinOpExpr(expr);
            DUMP_FMT(P, "op: %d\n", e->op);
            DUMP_CSTR(P, "lhs: ");
            dump_expr(P, e->lhs);
            DUMP_CSTR(P, "rhs: ");
            dump_expr(P, e->rhs);
            break;
        }
        case kAstRangeExpr: {
            struct AstRangeExpr *e = AstGetRangeExpr(expr);
            DUMP_FMT(P, "is_inclusive: %d\n", e->is_inclusive);
            DUMP_CSTR(P, "lhs: ");
            dump_expr(P, e->lhs);
            DUMP_CSTR(P, "rhs: ");
            dump_expr(P, e->rhs);
            break;
        }
        case kAstCallExpr: {
            struct AstCallExpr *e = AstGetCallExpr(expr);
            DUMP_CSTR(P, "target: ");
            dump_expr(P, e->target);
            dump_expr_list(P, e->args, "args");
            break;
        }
        case kAstIndex: {
            struct AstIndex *e = AstGetIndex(expr);
            DUMP_CSTR(P, "target: ");
            dump_expr(P, e->target);
            DUMP_CSTR(P, "index: ");
            dump_expr(P, e->index);
            break;
        }
        case kAstSelector: {
            struct AstSelector *e = AstGetSelector(expr);
            DUMP_CSTR(P, "target: ");
            dump_expr(P, e->target);
            if (e->is_index) {
                DUMP_FMT(P, "index: %I\n", e->index);
            } else {
                DUMP_NAME(P, e->ident.name);
            }
            break;
        }
        case kAstBlock: {
            struct AstBlock *e = AstGetBlock(expr);
            dump_stmt_list(P, e->stmts, "stmts");
            if (e->result != NULL) dump_expr(P, e->result);
            break;
        }
        case kAstIfExpr: {
            struct AstIfExpr *e = AstGetIfExpr(expr);
            DUMP_CSTR(P, "cond: ");
            dump_expr(P, e->cond);
            DUMP_CSTR(P, "then_arm: ");
            dump_expr(P, e->then_arm);
            DUMP_CSTR(P, "else_arm: ");
            dump_expr(P, e->else_arm);
            break;
        }
        case kAstForExpr: {
            struct AstForExpr *e = AstGetForExpr(expr);
            DUMP_CSTR(P, "pat: ");
//            dump_pat(P, e->pat);
            DUMP_CSTR(P, "target: ");
            dump_expr(P, e->target);
            DUMP_CSTR(P, "block: ");
            dump_expr(P, e->block);
            break;
        }
        case kAstLoopExpr: {
            struct AstLoopExpr *e = AstGetLoopExpr(expr);
            DUMP_CSTR(P, "block: ");
            dump_expr(P, e->block);
            break;
        }
        case kAstWhileExpr: {
            struct AstWhileExpr *e = AstGetWhileExpr(expr);
            DUMP_CSTR(P, "cond: ");
            dump_expr(P, e->cond);
            DUMP_CSTR(P, "block: ");
            dump_expr(P, e->block);
            break;
        }
        case kAstReturnExpr: {
            struct AstReturnExpr *e = AstGetReturnExpr(expr);
            DUMP_CSTR(P, "expr: ");
            dump_expr(P, e->expr);
            break;
        }
    }
    --P->indent;
    DUMP_CSTR(P, "}\n");
}

char const *ast_dump(struct Ast *ast)
{
    Buffer buf;
    paw_Env *P = ENV(ast);
    lib_init_buffer(P, &buf);
    Printer print = {
        .ast = ast,
        .buf = &buf,
        .P = P,
    };
    struct AstDecl *const *pdecl;
    LIST_FOREACH (ast->modules, pdecl) {
        dump_decl(&print, *pdecl);
    }

    Str const *result = lib_buffer_finish(P, &buf);
    return result->text;
}

char const *ast_print_path(struct Ast *ast, struct AstPath path)
{
    Buffer buf;
    paw_Env *P = ENV(ast);
    lib_init_buffer(P, &buf);

    int index;
    struct AstSegment const *psegment;
    LIST_ENUMERATE (path.segments, index, psegment) {
        if (index > 0) L_ADD_LITERAL(P, &buf, "::");
        Str const *name = psegment->ident.name;
        lib_add_nstring(P, &buf, name->text, name->length);
    }

    Str const *result = lib_buffer_finish(P, &buf);
    return result->text;
}

static void print_type(paw_Env *P, Buffer *buf, struct AstType *type);
static void print_expr(paw_Env *P, Buffer *buf, struct AstExpr *expr);

static void print_generic_arg(paw_Env *P, Buffer *buf, struct AstGenericArg arg)
{
    if (arg.is_type && arg.item != NULL) {
        lib_add_fstring(P, buf, "%s = ", arg.item->text);
        print_type(P, buf, arg.t);
    } else if (arg.is_type) {
        print_type(P, buf, arg.t);
    } else {
        print_expr(P, buf, arg.k);
    }
}

static void print_generic_args(paw_Env *P, Buffer *buf, struct AstGenericArgs const *args)
{
    lib_add_char(P, buf, '<');

    int index = 0;
    LIST_XFOREACH (args, struct AstGenericArg const, parg) {
        if (index++ > 0) L_ADD_LITERAL(P, buf, ", ");
        print_generic_arg(P, buf, *parg);
    }

    lib_add_char(P, buf, '>');
}

static void print_path(paw_Env *P, Buffer *buf, struct AstPath path, paw_Bool is_type)
{
    int index = 0;
    LIST_XFOREACH (path.segments, struct AstSegment const, psegment) {
        if (index++ > 0) L_ADD_LITERAL(P, buf, "::");
        L_ADD_STRING(P, buf, psegment->ident.name);
        if (psegment->args != NULL) {
            if (!is_type) L_ADD_LITERAL(P, buf, "::");
            print_generic_args(P, buf, psegment->args);
        }
    }
}

static void print_types(paw_Env *P, Buffer *buf, struct AstTypeList *types, char const *separator)
{
    int index = 0;
    LIST_XFOREACH (types, struct AstType *const, p) {
        if (index++ > 0) lib_add_string(P, buf, separator);
        print_type(P, buf, *p);
    }
}

static void print_type(paw_Env *P, Buffer *buf, struct AstType *type)
{
    switch (AST_KINDOF(type)) {
        case kAstRefType: {
            struct AstRefType *t = AstGetRefType(type);
            lib_add_char(P, buf, '*');
            if (t->mut == AST_MUTABLE)
                L_ADD_LITERAL(P, buf, "mut ");
            print_type(P, buf, t->type);
            break;
        }
        case kAstPathType: {
            struct AstPathType const *t = AstGetPathType(type);
            print_path(P, buf, t->path, PAW_TRUE);
            break;
        }
        case kAstSliceType: {
            struct AstSliceType const *t = AstGetSliceType(type);
            lib_add_char(P, buf, '[');
            print_type(P, buf, t->type);
            lib_add_char(P, buf, ']');
            break;
        }
        case kAstArrayType: {
            struct AstArrayType const *t = AstGetArrayType(type);
            lib_add_char(P, buf, '[');
            print_type(P, buf, t->type);
            L_ADD_LITERAL(P, buf, "; ");
            print_expr(P, buf, t->length);
            lib_add_char(P, buf, ']');
            break;
        }
        case kAstTupleType: {
            struct AstTupleType const *t = AstGetTupleType(type);
            lib_add_char(P, buf, '(');
            if (t->types->count > 0) {
                print_types(P, buf, t->types, ", ");
                if (t->types->count == 1)
                    // type in 1-tuple written with trailing comma, i.e. "(Type,)"
                    lib_add_char(P, buf, ',');
            }
            lib_add_char(P, buf, ')');
            break;
        }
        case kAstProjectionType: {
            struct AstProjectionType const *t = AstGetProjectionType(type);
            lib_add_char(P, buf, '<');
            print_type(P, buf, t->type);
            L_ADD_LITERAL(P, buf, " as ");
            print_path(P, buf, t->trait, PAW_TRUE);
            L_ADD_LITERAL(P, buf, ">::");
            L_ADD_STRING(P, buf, t->name);
            break;
        }
        case kAstNeverType:
            lib_add_char(P, buf, '!');
            break;
        case kAstInferType:
            lib_add_char(P, buf, '_');
            break;
        case kAstFnType: {
            struct AstFnType *t = AstGetFnType(type);
            print_types(P, buf, t->params, ", ");
            if (t->result != NULL) {
                L_ADD_LITERAL(P, buf, " -> ");
                print_type(P, buf, t->result);
            }
            break;
        }
    }
}

static void print_expr(paw_Env *P, Buffer *buf, struct AstExpr *expr)
{
}

Str const *ast_print_type_path(struct Ast *ast, struct AstPath path)
{
    Buffer buf;
    paw_Env *P = ENV(ast);
    lib_init_buffer(P, &buf);

    print_path(P, &buf, path, PAW_TRUE);

    return lib_buffer_finish(P, &buf);
}

Str const *ast_print_value_path(struct Ast *ast, struct AstPath path)
{
    Buffer buf;
    paw_Env *P = ENV(ast);
    lib_init_buffer(P, &buf);

    print_path(P, &buf, path, PAW_FALSE);

    return lib_buffer_finish(P, &buf);
}

