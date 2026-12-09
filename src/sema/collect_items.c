// Copyright (c) 2024, The paw Authors. All rights reserved.
// This source code is licensed under the MIT License, which can be found in
// LICENSE.md. See AUTHORS.md for a list of contributor names.
//
// collect_items.c: Collection of toplevel items
//
// This pass collects all ADT and trait definitions, as well as type aliases,
// impl blocks, and free functions. Function bodies are not checked here (that
// happens in typeck.c).
//
// A few important analyses happen in this file. Of particular note is
// constraint checking on trait impl blocks. The header of a trait impl block
// has form `impl Trait for Type`. When validating such a header we first
// instantiate `Trait` with `Self` type equal to `Type`. ...talk about adding constraints from assoc. items

#include "ir/instantiate.h"
#include "solve.h"
#include "unify.h"

#include "common/map.h"
#include "compiler/compiler.h"
#include "compiler/error.h"
#include "hir/hir.h"
#include "ir/type.h"

#define CSTR(X, i) CACHED_STRING(ENV(X), CAST_SIZE(i))
#define GET_TYPE(X, id) ir_get_type((X)->C, id)
#define SET_TYPE(X, id, t) ir_set_type((X)->C, id, t)

#define COLLECTOR_ERROR(X_, Kind_, ...) THROW_ERROR((X_)->C, \
        Kind_, .modname = (X_)->pm->name, __VA_ARGS__)

#define WITH_CONTEXT(X_, Type_, Binder_, Code_) \
    do { \
        (X_)->ctx = (Type_); \
        (X_)->binder = (Binder_); \
        Code_ \
        (X_)->binder = NULL; \
        (X_)->ctx = NULL; \
    } while (0)

struct ItemCollector {
    struct HirModule const *pm;
    struct Compiler *C;
    struct Pool *pool;
    struct Allocator a;
    struct GenericBinderMap *binders;
    IrConstraints *outer_constraints;
    TypeCollection *cache;
    IrGenericArgs *binder;
    IrType *ctx;
    struct Hir *hir;
    paw_Env *P;
    paw_Bool in_trait_decl;
};

DEFINE_MAP(GenericBinderMap, P_ID_HASH, P_ID_EQUALS, DeclId, struct IrGenericDefs *)

static enum BuiltinKind builtin_kind(struct ItemCollector *X, IrType *type)
{
    return pawP_type2code(X->C, type);
}

static IrType *collect_type(struct ItemCollector *X, struct HirType *type)
{
    return pawP_lower_type(X->C, *X->pm, type);
}

static IrType *collect_sized_type(struct ItemCollector *X, struct HirType *type)
{
    IrType *result = collect_type(X, type);
    if (!ir_is_sized(X->C, result))
        COLLECTOR_ERROR(X, UnknownTypeSize,
                .type = ir_print_type_v2(X->C, result),
                .span = type->hdr.span);
    return result;
}


static IrTypeList *collect_types(struct ItemCollector *X, struct HirTypeList *types)
{
    if (types == NULL) return NULL;
    IrTypeList *result = IrTypeList_new(ALLOCATOR_OF(X->C));

    LIST_XFOREACH (types, struct HirType *const, ptype) {
        IrType *type = collect_type(X, *ptype);
        IrTypeList_push(result, type);
    }
    return result;
}

static Str const *print_type(struct ItemCollector *X, IrType *type)
{
    return ir_print_type_v2(X->C, type);
}

static Str const *print_trait(struct ItemCollector *X, IrTrait *trait)
{
    return ir_print_trait_v2(X->C, trait);
}

static void add_predicates_from(struct ItemCollector *X, IrSolver *S, DeclId did, struct SourceSpan span)
{
    IrGenericArgs *params = ir_get_generic_args(X->C, did);
    ir_solver_add_predicates_from(S, did, params, (struct IrObligationCause){
                .kind = IR_OBLIGATION_CAUSE_PREDICATE,
                .span = span,
            });
}

static DeclId resolve_trait_segment(struct ItemCollector *X, struct HirSegment s)
{
    NodeId const id = s.target.id; //TODO SegmentTable_get(X->C, X->C->segtab, s.id)->id;
    struct HirDecl const *decl = hir_get_node(X->hir, id);
    return decl->hdr.did;
}

static void collect_trait_args(struct ItemCollector *X, HirGenericArgs *args, IrGenericArgs *result)
{
    LIST_XFOREACH (args, struct HirGenericArg const, p) {
        if (p->item == NULL) {
            IrGenericArg const arg = pawP_lower_generic_arg(X->C, *X->pm, *p);
            IrGenericArgs_push(result, arg);
        }
    }
}

static IrTrait *collect_trait_path(struct ItemCollector *X, struct HirPath path, IrType *self)
{
    struct HirSegment const last = HirSegments_last(path.segments);
    DeclId const did = resolve_trait_segment(X, last);
    if (ir_get_kind(X->C, did) != IR_TRAIT_DEF)
        COLLECTOR_ERROR(X, ExpectedTrait,
                .path = last.ident.name,
                .span = last.span);

    IrGenericArgs *args = IrGenericArgs_new(ALLOCATOR_OF(X->C));
    IrGenericArgs_push(args, IrGenericArg_from_type(self));
    if (last.args != NULL) {
        struct IrTraitDef const *def = ir_get_trait_def(X->C, did);
        collect_trait_args(X, last.args, args);
        if (def->generics->count == 1)
            COLLECTOR_ERROR(X, UnexpectedTypeArguments,
                    .what = SCAN_STR(X->C, "trait"),
                    .name = def->name,
                    .span = last.span);
        if (args->count != def->generics->count)
            COLLECTOR_ERROR(X, IncorrectTypeArity,
                    // `n - 1` to exclude implicit `Self`
                    .want = def->generics->count - 1,
                    .have = args->count - 1,
                    .span = last.span);
    }
    return ir_new_trait(X->C, did, args);
}

struct AssocItemInfo {
    DeclId did;
    paw_Bool found;
};

DEFINE_MAP(AssocItemInfoMap, P_PTR_HASH, P_PTR_EQUALS, Str const *, struct AssocItemInfo)

static AssocItemInfoMap *collect_assoc_types_from_trait(struct ItemCollector *X, DeclId did)
{
    struct IrTraitDef const *trait = ir_get_trait_def(X->C, did);
    AssocItemInfoMap *items = AssocItemInfoMap_new(ALLOCATOR_OF(X));
    LIST_XFOREACH (trait->items, struct IrAssocItem *const, p) {
        AssocItemInfoMap_insert(items, (*p)->name, (struct AssocItemInfo){
                    .did = (*p)->did,
                });
    }
    return items;
}

// Collect the type equality constraints from obligations of form "T: Trait<Type = T2>"
static void collect_equals_constraints(struct ItemCollector *X, struct HirGenericArgs *args, IrType *self, IrTrait *trait, IrConstraints *result)
{
    AssocItemInfoMap *items = collect_assoc_types_from_trait(X, trait->did);
    LIST_XFOREACH (args, struct HirGenericArg const, p) {
        if (p->item != NULL) {
            paw_assert(p->is_type);
            IrType *rhs = collect_type(X, p->t);
            struct HirGenericDecl const *d = hir_get_node(X->hir, p->target);
            struct AssocItemInfo const *info = AssocItemInfoMap_get(items, d->t.ident.name);
            if (info == NULL)
                COLLECTOR_ERROR(X, UnknownAssociatedItem,
                        .type = ir_print_type_v2(X->C, self),
                        .item = d->t.ident.name,
                        .span = d->span);

            IrType *lhs = ir_new_projection(X->C, info->did, trait->args);
            IrConstraints_push(result, (struct IrConstraint){
                        .kind = IR_CONSTRAINT_TYPE_EQUALS,
                        .span = p->t->hdr.span,
                        .parent = d->did,
                        .eq.lhs = lhs,
                        .eq.rhs = rhs,
                    });
        }
    }
}

static void solve_all_obligations(struct ItemCollector *X)
{
    struct IrSolverResult const result = ir_solver_solve(X->C->S);
    switch (result.status) {
        case IR_SOLVER_SOLVED:
            break;
        case IR_SOLVER_AMBIGUOUS: {
            struct IrObligation const example = ir_solver_first_obligation(X->C->S);
            COLLECTOR_ERROR(X, UnsatisfiedObligation,
                    .obligation = ir_print_obligation_(X->C, example),
                    .cause = ir_print_obligation_cause(X->C, example.cause),
                    .span = example.cause.span);
            }
        case IR_SOLVER_ERROR:
            COLLECTOR_ERROR(X, FalseObligation,
                    .obligation = ir_print_obligation_(X->C, result.error.obligation),
                    .cause = ir_print_obligation_cause(X->C, result.error.obligation.cause),
                    .span = result.error.obligation.cause.span);
    }
}

static void set_def_type(struct ItemCollector *X, DeclId did, IrType *type)
{
    DefTypeMap_insert(X->C->def_types, did, type);
}

static IrGenericDefs *collect_generic_defs(struct ItemCollector *X, DeclId did, struct HirDeclList *generics)
{
    IrGenericArgs *args = IrGenericArgs_new(ALLOCATOR_OF(X->C));
    IrGenericDefs *defs = IrGenericDefs_new(ALLOCATOR_OF(X->C));
    if (generics != NULL) {
        LIST_XFOREACH (generics, struct HirDecl *const, p) {
            IrType *type;
            IrGenericArg arg;
            struct IrGenericDef *def;

            struct HirGenericDecl const *d = HirGetGenericDecl(*p);
            if (d->is_type) {
                type = ir_new_generic(X->C, d->did);
                def = ir_new_generic_type_def(X->C, d->did, d->t.ident.name, d->span, NULL);
                arg = IrGenericArg_from_type(type);
            } else {
                type = collect_type(X, d->k.type);
                if (!IrIsBool(type) && !IrIsChar(type)
                        && !IrIsInt(type) && !IrIsFloat(type))
                    pawErr_generic_error(ENV(X), X->pm->name, d->span,
                            "const generic must be scalar");
                def = ir_new_generic_const_def(X->C, d->did, type, d->k.ident.name, d->span);
                arg = IrGenericArg_from_const(ir_new_const_decl(X->C, d->did));
            }

            GenericDefMap_insert(X->C->generic_defs, d->did, def);
            IrGenericDefs_push(defs, def);

            IrDeclArgs_insert(X->C->ir_decl_args, d->did, arg);
            IrGenericArgs_push(args, arg);

            set_def_type(X, d->did, type);
            SET_TYPE(X, d->id, type);
        }
    }
    GenericBinderMap_insert_unique(X->binders, did, defs);
    ir_set_generic_args(X->C, did, args);
    return defs;
}

static IrGenericDefs *get_generic_defs(struct ItemCollector *X, DeclId did)
{
    return *GenericBinderMap_get(X->binders, did);
}

static struct IrFieldDefs *collect_field_defs(struct ItemCollector *X, struct HirDeclList *fields)
{
    struct HirDecl *const *pdecl;
    struct IrFieldDefs *result = IrFieldDefs_new(ALLOCATOR_OF(X->C));
    if (fields == NULL) return result;

    LIST_FOREACH (fields, pdecl) {
        struct HirFieldDecl const *d = HirGetFieldDecl(*pdecl);
        IrType *type = collect_sized_type(X, d->tag);
        SET_TYPE(X, d->id, type);

        struct IrFieldDef *def = ir_new_field_def(X->C, d->did, d->ident.name, d->is_pub);
        IrFieldDefs_push(result, def);
        set_def_type(X, d->did, type);
    }
    return result;
}

static struct IrParams *collect_parameters(struct ItemCollector *X, struct HirDeclList *params)
{
    struct HirDecl *const *pdecl;
    struct IrParams *result = IrParams_new(ALLOCATOR_OF(X->C));
    LIST_FOREACH (params, pdecl) {
        struct HirParamDecl const *d = HirGetParamDecl(*pdecl);
        IrType *type = collect_type(X, d->tag);
        IrParams_push(result, (struct IrParam){
                    .name = d->ident.name,
                    .type = type,
                });
    }
    return result;
}

static void transfer_fn_annotations(struct ItemCollector *X, struct HirFnDecl *d, struct IrFnDef *def)
{
    struct Compiler *C = X->C;
    struct Annotations *annos = d->annos;
    def->annos = Annotations_new(ALLOCATOR_OF(C));

    if (annos != NULL) {
        struct Annotation *panno;
        LIST_FOREACH (annos, panno) {
            if (pawS_eq(panno->name, CSTR(C, CSTR_EXTERN))) {
                // Found "extern" annotation. Function implementation will be provided
                // by linker.
                if (d->body != NULL)
                    COLLECTOR_ERROR(X, ExternFunctionBody,
                            .fn_name = d->ident.name,
                            .span = d->span);
                def->is_extern = PAW_TRUE;
            } else {
                Annotations_push(def->annos, *panno);
            }
        }
    }
}

static struct IrVariantDefs *create_struct_variant(struct ItemCollector *X, struct HirIdent ident, struct HirDeclList *decls)
{
    paw_assert(decls->count == 1);
    struct HirVariantDecl const *v = HirGetVariantDecl(LIST_FIRST(decls));
    struct IrFieldDefs *fields = collect_field_defs(X, v->fields);
    struct IrVariantDef *r = ir_new_variant_def(X->C, v->did, INVALID_DECL_ID, v->base_did, 0, ident.name, fields);
    struct IrVariantDefs *variants = IrVariantDefs_new(ALLOCATOR_OF(X->C));
    VariantDefMap_insert(X->C->variant_defs, v->did, r);
    IrVariantDefs_push(variants, r);

    SET_TYPE(X, v->id, X->ctx);
    r->cons_did = INVALID_DECL_ID;

    return variants;
}

static struct IrVariantDefs *collect_variant_defs(struct ItemCollector *X, struct HirAdtDecl *adt)
{
    if (adt->is_struct) return create_struct_variant(X, adt->ident, adt->variants);
    struct IrVariantDefs *variants = IrVariantDefs_new(ALLOCATOR_OF(X->C));

    struct HirDecl *const *pdecl;
    LIST_FOREACH (adt->variants, pdecl) {
        struct HirVariantDecl *d = HirGetVariantDecl(*pdecl);
        struct IrFieldDefs *fields = collect_field_defs(X, d->fields);
        struct IrVariantDef *r = ir_new_variant_def(X->C, d->did, INVALID_DECL_ID, d->base_did, d->index, d->ident.name, fields);
        VariantDefMap_insert(X->C->variant_defs, d->did, r);
        IrVariantDefs_push(variants, r);

        IrType *type = ir_new_signature(X->C, d->did, X->binder);
        SET_TYPE(X, d->id, type);
        r->cons_did = d->did;
    }
    return variants;
}

static paw_Bool is_self_param(struct ItemCollector *X, struct HirDecl *decl)
{
    struct HirParamDecl const *param = HirGetParamDecl(decl);
    return pawS_eq(param->ident.name, CSTR(X, CSTR_SELF));
}

static void collect_param_types(struct ItemCollector *X, struct HirDeclList *params)
{
}

static void collect_field_types(struct ItemCollector *X, struct HirDeclList *fields)
{
    if (fields == NULL) return;
    struct HirDecl *const *pdecl;
    LIST_FOREACH (fields, pdecl) {
        struct HirFieldDecl *d = HirGetFieldDecl(*pdecl);
        SET_TYPE(X, d->id, collect_type(X, d->tag));
    }
}

static void collect_variant_type(struct ItemCollector *X, struct HirVariantDecl *d, paw_Bool is_struct)
{
    struct IrVariantDef *def = ir_get_variant_def(X->C, d->did);
    collect_field_types(X, d->fields);

    if (is_struct) {
        SET_TYPE(X, d->id, X->ctx);
        def->cons_did = INVALID_DECL_ID;
    } else {
        IrType *type = ir_new_signature(X->C, d->did, X->binder);
        SET_TYPE(X, d->id, type);
        def->cons_did = d->did;
    }

    IrGenericArgs *generics = IR_GENERIC_ARGS(X->ctx);
    if (generics != NULL)
        ir_set_generic_args(X->C, d->did, generics);
}

static void collect_variant_types(struct ItemCollector *X, struct HirDeclList *variants, paw_Bool is_struct)
{
    struct HirDecl *const *pdecl;
    LIST_FOREACH (variants, pdecl) {
        struct HirVariantDecl *d = HirGetVariantDecl(*pdecl);
        collect_variant_type(X, d, is_struct);
    }
}

static void start_module(struct ItemCollector *X, struct HirModule const *pm)
{
    X->pm = pm;
}

static void finish_module(struct ItemCollector *X)
{
    X->pm = NULL;
}

static void collect_bound_traits_(struct ItemCollector *X, struct SourceSpan span, DeclId did, HirBoundList *bounds, IrConstraints *result)
{
    IrType *generic = ir_get_def_type(X->C, did);
    IrTraitList *tbounds = IrTraitList_new(ALLOCATOR_OF(X->C));
    ir_set_trait_bounds(X->C, did, tbounds);
    if (bounds != NULL) {
        LIST_XFOREACH (bounds, struct HirGenericBound const, pbound) {
            struct HirSegment const last = HirSegments_last(pbound->path.segments);
            DeclId const did = resolve_trait_segment(X, last);

            if (!pbound->is_maybe) {
                IrGenericArgs *args = IrGenericArgs_new(ALLOCATOR_OF(X->C));
                IrGenericArgs_push(args, IrGenericArg_from_type(generic));
                IrTrait *trait = ir_new_trait(X->C, did, args);
                IrTraitList_push(tbounds, trait);
                IrConstraints_push(result, (struct IrConstraint){
                            .kind = IR_CONSTRAINT_IMPL_TRAIT,
                            .span = pbound->path.span,
                            .parent = did,
                            .impl.type = generic,
                            .impl.trait = trait,
                        });
            }
        }
    }

    struct IrGenericDef *def = ir_get_generic_def(X->C, did);
    if (def != NULL) def->type.bounds = tbounds;
}

static void collect_bound_args_(struct ItemCollector *X, DeclId did, HirBoundList *bounds, IrConstraints *result)
{
    IrType *generic = ir_get_def_type(X->C, did);
    if (bounds != NULL) {
        IrTraitList *tbounds = ir_get_trait_bounds(X->C, did);

        IrTrait *const *ptrait;
        struct HirGenericBound const *pbound;
        LIST_ZIP (bounds, pbound, tbounds, ptrait) {
            IrTrait *trait = *ptrait;
            struct HirSegment const last = HirSegments_last(pbound->path.segments);
            if (last.args != NULL) {
                collect_equals_constraints(X, last.args, generic, trait, result);
                collect_trait_args(X, last.args, trait->args);
            }
        }
    }
}

static void maybe_add_implicit_bounds(struct ItemCollector *X, struct SourceSpan span, DeclId did, HirBoundList *bounds, IrConstraints *result)
{
    paw_Bool implicitly_sized = PAW_TRUE;
    DeclId const sized_did = X->C->core_traits[CORE_TRAIT_SIZED];
    IrType *generic = ir_get_def_type(X->C, did);
    IrTraitList *tbounds = ir_get_trait_bounds(X->C, did);
    if (bounds != NULL) {
        LIST_XFOREACH (bounds, struct HirGenericBound const, pbound) {
            struct HirSegment const last = HirSegments_last(pbound->path.segments);
            DeclId const did = resolve_trait_segment(X, last);

            if (!pbound->is_maybe) {
                // normal trait bound
            } else if (!P_ID_EQUALS(did, sized_did)) {
                pawErr_generic_error(ENV(X), X->pm->name, span,
                        "\"maybe\" modifier (`?`) can only appear on `?Sized` trait bound");
            } else {
                // found `?Sized` bound
                implicitly_sized = PAW_FALSE;
            }
        }
    }

    if (implicitly_sized) {
        // add implicit `T: Sized` bound
        IrGenericArgs *args = IrGenericArgs_new(ALLOCATOR_OF(X->C));
        IrGenericArgs_push(args, IrGenericArg_from_type(generic));
        IrTrait *sized = ir_new_trait(X->C, sized_did, args);
        IrTraitList_push(tbounds, sized);
        IrConstraints_push(result, (struct IrConstraint){
                    .kind = IR_CONSTRAINT_IMPL_TRAIT,
                    .parent = did,
                    .impl.type = generic,
                    .impl.trait = sized,
                    .span = span,
                });
    }
}


static void collect_bound_traits(struct ItemCollector *X, struct HirGenericDecl const *d, IrConstraints *result)
{
    IrType *generic = ir_get_def_type(X->C, d->did);
    IrTraitList *bounds = IrTraitList_new(ALLOCATOR_OF(X->C));
    if (d->t.bounds != NULL) {
        LIST_XFOREACH (d->t.bounds, struct HirGenericBound const, pbound) {
            struct HirSegment const last = HirSegments_last(pbound->path.segments);
            DeclId const did = resolve_trait_segment(X, last);

            if (!pbound->is_maybe) {
                IrGenericArgs *args = IrGenericArgs_new(ALLOCATOR_OF(X->C));
                IrGenericArgs_push(args, IrGenericArg_from_type(generic));
                IrTrait *trait = ir_new_trait(X->C, did, args);
                IrTraitList_push(bounds, trait);
                IrConstraints_push(result, (struct IrConstraint){
                            .kind = IR_CONSTRAINT_IMPL_TRAIT,
                            .span = pbound->path.span,
                            .parent = d->did,
                            .impl.type = generic,
                            .impl.trait = trait,
                        });
            }
        }
    }
    ir_set_trait_bounds(X->C, d->did, bounds);

    struct IrGenericDef *def = ir_get_generic_def(X->C, d->did);
    if (def != NULL) def->type.bounds = bounds;
}

static void collect_bound_args(struct ItemCollector *X, struct HirGenericDecl const *d, IrConstraints *result)
{
    IrType *generic = ir_get_def_type(X->C, d->did);
    if (d->t.bounds != NULL) {
        IrTraitList *bounds = ir_get_trait_bounds(X->C, d->did);

        int index = 0;
        LIST_XFOREACH (d->t.bounds, struct HirGenericBound const, boundp) {
            if (!boundp->is_maybe) {
                IrTrait *trait = IrTraitList_get(bounds, index++);
                struct HirSegment const last = HirSegments_last(boundp->path.segments);
                if (last.args != NULL) {
                    collect_equals_constraints(X, last.args, generic, trait, result);
                    collect_trait_args(X, last.args, trait->args);
                }
            }
        }
    }
}

static void collect_assoc_type_bounds(struct ItemCollector *X, struct HirDeclList *assoc_types, IrConstraints *result)
{
    if (assoc_types != NULL) {
        LIST_XFOREACH (assoc_types, struct HirDecl *const, pdecl) {
            struct HirTypeDecl const *d = HirGetTypeDecl(*pdecl);
            collect_bound_traits_(X, d->span, d->did, d->bounds, result);
        }
        LIST_XFOREACH (assoc_types, struct HirDecl *const, pdecl) {
            struct HirTypeDecl const *d = HirGetTypeDecl(*pdecl);
            collect_bound_args_(X, d->did, d->bounds, result);
        }
        LIST_XFOREACH (assoc_types, struct HirDecl *const, pdecl) {
            struct HirTypeDecl const *d = HirGetTypeDecl(*pdecl);
            maybe_add_implicit_bounds(X, d->span, d->did, d->bounds, result);
        }
    }
}

static void collect_generic_bounds(struct ItemCollector *X, struct HirDeclList *generics, IrConstraints *result, paw_Bool has_self)
{
    if (generics != NULL) {
        // Collection of generic bounds must be performed in 2 passes since traits may have as
        // their generic arguments associated types from other generics, i.e. `T: Trait<T2::Type>`.
        // The first pass creates an `IrTrait` object for each generic type, with `Self` bound to
        // the type of the generic, allowing the second pass to look up trait bounds on other
        // generic arguments in order to to resolve the identity of the associated type.

        LIST_XFOREACH (generics, struct HirDecl *const, pdecl) {
            struct HirGenericDecl const *d = HirGetGenericDecl(*pdecl);
            if (d->is_type) collect_bound_traits(X, d, result);
        }
        LIST_XFOREACH (generics, struct HirDecl *const, pdecl) {
            struct HirGenericDecl const *d = HirGetGenericDecl(*pdecl);
            if (d->is_type) collect_bound_args(X, d, result);
        }
        int index = 0;
        LIST_XFOREACH (generics, struct HirDecl *const, pdecl) {
            struct HirGenericDecl const *d = HirGetGenericDecl(*pdecl);
            if (d->is_type && (!has_self || index++ != 0))
                maybe_add_implicit_bounds(X, d->span, d->did, d->t.bounds, result);
        }
    }
}

static paw_Bool is_builtin(struct ItemCollector *X, DeclId did)
{
    for (unsigned i = 0; i <= BUILTIN_STR; ++i) {
        if (P_ID_EQUALS(did, X->C->builtins[i].did))
            return PAW_TRUE;
    }
    return PAW_FALSE;
}

static IrType *collect_type_decl(struct ItemCollector *X, struct HirTypeDecl const *d)
{
    IrType *type = collect_type(X, d->rhs);
    set_def_type(X, d->did, type);
    SET_TYPE(X, d->id, type);
    return type;
}

static void collect_builtin_type(struct ItemCollector *X, enum BuiltinKind kind)
{
    IrType *type = pawP_builtin_type(X->C, kind);
    DeclId const did = pawP_builtin_info(X->C, kind)->did;
    struct HirDecl *decl = hir_get_decl(X->hir, did);
    SET_TYPE(X, decl->hdr.id, type);
    set_def_type(X, did, type);
}

static void collect_builtin_types(struct ItemCollector *X)
{
    collect_builtin_type(X, BUILTIN_UNIT);
    collect_builtin_type(X, BUILTIN_BOOL);
    collect_builtin_type(X, BUILTIN_CHAR);
    collect_builtin_type(X, BUILTIN_INT8);
    collect_builtin_type(X, BUILTIN_INT16);
    collect_builtin_type(X, BUILTIN_INT32);
    collect_builtin_type(X, BUILTIN_INT64);
    collect_builtin_type(X, BUILTIN_ISIZE);
    collect_builtin_type(X, BUILTIN_UINT8);
    collect_builtin_type(X, BUILTIN_UINT16);
    collect_builtin_type(X, BUILTIN_UINT32);
    collect_builtin_type(X, BUILTIN_UINT64);
    collect_builtin_type(X, BUILTIN_USIZE);
    collect_builtin_type(X, BUILTIN_FLOAT32);
    collect_builtin_type(X, BUILTIN_FLOAT64);
    collect_builtin_type(X, BUILTIN_STR);
}

static void collect_adt(struct ItemCollector *X, struct HirAdtDecl const *d)
{
    if (!is_builtin(X, d->did)) {
        collect_generic_defs(X, d->did, d->generics);
        IrGenericArgs *args = ir_get_generic_args(X->C, d->did);
        IrType *type = ir_new_adt(X->C, d->did, args);

        set_def_type(X, d->did, type);
        SET_TYPE(X, d->id, type);
    }
}

static void collect_trait(struct ItemCollector *X, struct HirTraitDecl const *d)
{
    collect_generic_defs(X, d->did, d->generics);
    IrGenericArgs *args = ir_get_generic_args(X->C, d->did);

    LIST_XFOREACH (d->types, struct HirDecl *const, p) {
        struct HirTypeDecl const *t = HirGetTypeDecl(*p);
        IrType *type = ir_new_projection(X->C, t->did, args);
        set_def_type(X, t->did, type);
        SET_TYPE(X, t->id, type);
    }
}

static void collect_adt_def(struct ItemCollector *X, struct HirAdtDecl const *d)
{
    IrType *type = ir_get_def_type(X->C, d->did);
    if (IrIsAdt(type)) {
        IrGenericDefs *generics = get_generic_defs(X, d->did);
        struct IrAdtDef *r = ir_new_adt_def(X->C, d->did, d->ident.name,
                generics, NULL, d->is_pub, d->is_struct);
        AdtDefMap_insert(X->C->adt_defs, d->did, r);
        r->is_sized = PAW_TRUE;
    }
}

static void collect_fn_def(struct ItemCollector *X, struct HirFnDecl const *d, DeclId parent)
{
    IrGenericDefs *generics = get_generic_defs(X, d->did);
    struct IrFnDef *r = ir_new_fn_def(X->C, d->did, d->ident.name,
            generics, NULL, NULL, parent, d->is_pub);
    FnDefMap_insert(X->C->fn_defs, d->did, r);
}

static void collect_trait_def(struct ItemCollector *X, struct HirTraitDecl const *d)
{
    X->in_trait_decl = PAW_TRUE;

    IrAssocItems *items = IrAssocItems_new(ALLOCATOR_OF(X->C));
    LIST_XFOREACH (d->types, struct HirDecl *const, p) {
        struct HirTypeDecl const *t = HirGetTypeDecl(*p);
        struct IrAssocItem *item = ir_new_assoc_item(X->C, t->did, t->ident.name, d->did, d->is_pub);
        IrAssocItemMap_insert(X->C->ir_assoc_items, t->did, item);
        IrAssocItems_push(items, item);
    }

    LIST_XFOREACH (d->methods, struct HirDecl *const, p) {
        struct HirFnDecl *fn = HirGetFnDecl(*p);
        collect_generic_defs(X, fn->did, fn->generics);
        collect_fn_def(X, fn, d->did);
    }

    IrGenericDefs *generics = get_generic_defs(X, d->did);
    struct IrTraitDef *r = ir_new_trait_def(X->C, d->did,
            d->ident.name, generics, NULL, items, d->is_pub);
    TraitDefMap_insert(X->C->trait_defs, d->did, r);
    X->in_trait_decl = PAW_FALSE;
}

static void collect_impl_def(struct ItemCollector *X, struct HirImplDecl const *d)
{
    IrGenericDefs *generics = get_generic_defs(X, d->did);

    IrType *type = collect_type(X, d->type);
    set_def_type(X, d->did, type);
    SET_TYPE(X, d->id, type);

    IrAssocItems *items = IrAssocItems_new(ALLOCATOR_OF(X->C));
    IrTrait *trait = NULL;
    if (d->trait != NULL) {
        struct HirPathType *t = HirGetPathType(d->trait);
        trait = collect_trait_path(X, t->path, type);

        LIST_XFOREACH (d->types, struct HirDecl *const, p) {
            struct HirTypeDecl const *t = HirGetTypeDecl(*p);
            struct IrAssocItem *item = ir_new_assoc_item(X->C, t->did, t->ident.name, d->did, t->is_pub);
            IrAssocItemMap_insert(X->C->ir_assoc_items, t->did, item);
            IrAssocItems_push(items, item);
            IrType *assoc_type = collect_type(X, t->rhs);
            SET_TYPE(X, t->id, assoc_type);
            set_def_type(X, t->did, assoc_type);
        }
    }

    struct IrImpl *impl_def = ir_new_impl(X->C, d->did, type, trait,
            generics, NULL, items);
    ImplMap_insert(X->C->impl_defs, d->did, impl_def);

    LIST_XFOREACH (d->methods, struct HirDecl *const, p)
        collect_fn_def(X, HirGetFnDecl(*p), d->did);

    if (IrIsGeneric(ir_remove_indirection(X->C, type))) {
        if (trait == NULL)
            COLLECTOR_ERROR(X, BlanketInherentImpl, d->span);
        // found blanket trait implementation
        IrDefs_push(X->C->impls.blanket, impl_def->did);
    } else if (trait == NULL) {
        // found inherent implementation
        IrDefs *defs = ir_inherent_impls_for(X->C, type);
        IrDefs_push(defs, impl_def->did);
    } else {
        // found trait implementation
        IrDefs *defs = ir_trait_impls_for(X->C, type);
        IrDefs_push(defs, impl_def->did);
    }
}

static void collect_nominal_types(struct ItemCollector *X, struct HirModule m)
{
    LIST_XFOREACH (m.items, struct HirDecl *const, p) {
        if (HirIsAdtDecl(*p)) {
            collect_adt(X, HirGetAdtDecl(*p));
        } else if (HirIsTraitDecl(*p)) {
            collect_trait(X, HirGetTraitDecl(*p));
        }
    }
}

static void collect_generics(struct ItemCollector *X, struct HirModule m)
{
    LIST_XFOREACH (m.items, struct HirDecl *const, p) {
        if (HirIsAdtDecl(*p)) {
            collect_adt_def(X, HirGetAdtDecl(*p));
        } else if (HirIsTraitDecl(*p)) {
            collect_trait_def(X, HirGetTraitDecl(*p));
        } else if (HirIsFnDecl(*p)) {
            struct HirFnDecl const *d = HirGetFnDecl(*p);
            collect_generic_defs(X, d->did, d->generics);
        } else if (HirIsTypeDecl(*p)) {
            struct HirTypeDecl const *d = HirGetTypeDecl(*p);
            collect_generic_defs(X, d->did, d->generics);
        } else if (HirIsImplDecl(*p)) {
            struct HirImplDecl const *d = HirGetImplDecl(*p);
            collect_generic_defs(X, d->did, d->generics);

            LIST_XFOREACH (d->methods, struct HirDecl *const, pmethod) {
                struct HirFnDecl const *method = HirGetFnDecl(*pmethod);
                collect_generic_defs(X, method->did, method->generics);
            }
        }
    }
}

static void collect_definitions(struct ItemCollector *X, struct HirModule m)
{
    LIST_XFOREACH (m.items, struct HirDecl *const, p) {
        if (HirIsImplDecl(*p)) {
            collect_impl_def(X, HirGetImplDecl(*p));
        } else if (HirIsFnDecl(*p)) {
            collect_fn_def(X, HirGetFnDecl(*p), INVALID_DECL_ID);
        }
    }
}

static void add_self_bound(struct ItemCollector *X, DeclId trait_did, struct HirDecl *generic)
{
    struct HirGenericDecl const *g = HirGetGenericDecl(generic);
    IrTraitList *bounds = ir_get_trait_bounds(X->C, g->did);
    if (bounds == NULL) bounds = IrTraitList_new(ALLOCATOR_OF(X->C));
    IrTraitList_insert(bounds, 0, ir_get_trait(X->C, trait_did));
    IrTraitBounds_insert(X->C->ir_trait_bounds, g->did, bounds);
}

static paw_Bool is_sized_constraint(struct ItemCollector *X, struct IrConstraint c)
{
    if (c.kind == IR_CONSTRAINT_IMPL_TRAIT) {
        DeclId const sized = X->C->core_traits[CORE_TRAIT_SIZED];
        return P_ID_EQUALS(c.impl.trait->did, sized);
    }
    return PAW_FALSE;
}

static void collect_constraints_from(struct ItemCollector *X, struct HirDecl *decl)
{
    IrConstraints *constraints = IrConstraints_new(ALLOCATOR_OF(X->C));
    if (X->outer_constraints != NULL) {
        IrConstraints_reserve(constraints, X->outer_constraints->count);
        LIST_XFOREACH (X->outer_constraints, struct IrConstraint const, c) {
            IrConstraints_push(constraints, *c);
        }
    }
    if (HirIsAdtDecl(decl)) {
        struct HirAdtDecl const *d = HirGetAdtDecl(decl);
        collect_generic_bounds(X, d->generics, constraints, PAW_FALSE);
    } else if (HirIsTraitDecl(decl)) {
        struct HirTraitDecl const *d = HirGetTraitDecl(decl);
        X->in_trait_decl = PAW_TRUE;
        collect_generic_bounds(X, d->generics, constraints, PAW_TRUE);
        add_self_bound(X, d->did, HirDeclList_first(d->generics));
        IrConstraints *predicates = IrConstraints_new(ALLOCATOR_OF(X->C));
        collect_assoc_type_bounds(X, d->types, predicates);
        IrConstraintsMap_insert(X->C->ir_predicates, d->did, predicates);
//        collect_assoc_type_bounds(X, d->types, constraints);
        paw_assert(X->outer_constraints == NULL);
        X->outer_constraints = constraints;
        LIST_XFOREACH (d->methods, struct HirDecl *const, p)
            collect_constraints_from(X, *p);
        X->in_trait_decl = PAW_FALSE;
        X->outer_constraints = NULL;
    } else if (HirIsImplDecl(decl)) {
        struct HirImplDecl const *d = HirGetImplDecl(decl);
        collect_generic_bounds(X, d->generics, constraints, PAW_FALSE);
        paw_assert(X->outer_constraints == NULL);
        X->outer_constraints = constraints;
        LIST_XFOREACH (d->methods, struct HirDecl *const, p)
            collect_constraints_from(X, *p);
        X->outer_constraints = NULL;
    } else if (HirIsTypeDecl(decl)) {
        struct HirTypeDecl const *d = HirGetTypeDecl(decl);
        collect_generic_bounds(X, d->generics, constraints, PAW_FALSE);
        if (d->generics != NULL && !(constraints->count == 1
                    && is_sized_constraint(X, IrConstraints_first(constraints))))
            COLLECTOR_ERROR(X, Unsupported, d->span);
        collect_type_decl(X, d);
    } else if (HirIsFnDecl(decl)) {
        struct HirFnDecl const *d = HirGetFnDecl(decl);
        collect_generic_bounds(X, d->generics, constraints, PAW_FALSE);
    }

    IrConstraintsMap_insert(X->C->ir_constraints, decl->hdr.did, constraints);
}

static void collect_constraints(struct ItemCollector *X, struct HirModule m)
{
    LIST_XFOREACH (m.items, struct HirDecl *const, p)
        collect_constraints_from(X, *p);
}

static void ensure_not_recursive(struct ItemCollector *X, IrType *type)
{
    void *const *p = TypeCollection_get(X->cache, type);
    if (p != NULL)
        COLLECTOR_ERROR(X, TypeContainsSelf, .span = (struct SourceSpan){0});
    TypeCollection_insert(X->cache, type, NULL);

    if (IrIsAdt(type)) {
        struct IrAdt *t = IrGetAdt(type);
        struct IrAdtDef const *def = ir_get_adt_def(X->C, t->did);
        for (int discr = 0; discr < def->variants->count; ++discr) {
            IrTypeList const *fields = instantiate_variant_fields(X->C, t, discr);
            LIST_XFOREACH (fields, IrType *const, p)
                ensure_not_recursive(X, *p);
        }
    } else if (IrIsTuple(type)) {
        struct IrTuple const *t = IrGetTuple(type);
        LIST_XFOREACH (t->elems, IrType *const, p)
            ensure_not_recursive(X, *p);
    } else if (IrIsArray(type)) {
        // NOTE: "struct T {v: [T; N]}" is considered recursive even if "N" is
        //   equal to 0. This is a compromise since we don't know the value of
        //   "N" until much later.
        struct IrArray const *t = IrGetArray(type);
        ensure_not_recursive(X, t->type);
    }

    TypeCollection_remove(X->cache, type);
}

static void ensure_type_is_well_formed(struct ItemCollector *X, struct SourceSpan span, IrType *type)
{
    if (IrIsAdt(type)) {
        IrGenericArgs *args = IR_GENERIC_ARGS(type);
        DeclId const did = IR_TYPE_DID(type);

        ir_solver_add_well_formed_obligation(X->C->S, did,
                args, (struct IrObligationCause){
                    .kind = IR_OBLIGATION_CAUSE_WF_CHECKING,
                    .span = span});
    }
}

static void ensure_trait_is_well_formed(struct ItemCollector *X, struct SourceSpan span, IrTrait *trait)
{
    ir_solver_add_well_formed_obligation(X->C->S, trait->did, trait->args,
            (struct IrObligationCause){
                .kind = IR_OBLIGATION_CAUSE_WF_CHECKING,
                .span = span});
}

static AssocItemInfoMap *collect_assoc_fns_from_trait(struct ItemCollector *X, DeclId did)
{
    struct IrTraitDef const *trait = ir_get_trait_def(X->C, did);
    AssocItemInfoMap *methods = AssocItemInfoMap_new(ALLOCATOR_OF(X));
    LIST_XFOREACH (trait->methods, IrType *const, p) {
        struct IrFnDef const *fn = ir_get_fn_def(X->C, IR_TYPE_DID(*p));
        AssocItemInfoMap_insert(methods, fn->name, (struct AssocItemInfo){
                    .did = fn->did,
                });
    }
    return methods;
}

static void solve_impl_decl(struct ItemCollector *X, struct HirImplDecl *d)
{
    add_predicates_from(X, X->C->S, d->did, d->span);

    IrType *self = collect_type(X, d->type);
    ensure_type_is_well_formed(X, d->type->hdr.span, self);

    if (d->trait == NULL)
        return;

    struct HirPathType const *trait_path = HirGetPathType(d->trait);
    IrTrait *trait = collect_trait_path(X, trait_path->path, self);
    ensure_trait_is_well_formed(X, trait_path->span, trait);

    struct IrImpl const *impl_def = ir_get_impl_def(X->C, d->did);
    AssocItemInfoMap *assoc_types = collect_assoc_types_from_trait(X, impl_def->trait->did);
    LIST_XFOREACH (d->types, struct HirDecl *const, item_ptr) {
        struct HirTypeDecl const *item = HirGetTypeDecl(*item_ptr);
        struct AssocItemInfo *info = AssocItemInfoMap_get(assoc_types, item->ident.name);
        if (info == NULL)
            // found associated type not defined in the trait
            COLLECTOR_ERROR(X, TraitImplUnknownAssocItem,
                    .trait = print_trait(X, impl_def->trait),
                    .item = item->ident.name,
                    .span = item->span);

        if (info->found)
            // found associated type defined more than once
            COLLECTOR_ERROR(X, DuplicateAssocItem,
                    .item = item->ident.name,
                    .span = item->span);

        info->found = PAW_TRUE;

        IrType *lhs = ir_new_projection(X->C, info->did, trait->args);
        IrType *rhs = ir_get_def_type(X->C, item->did);
        ir_solver_add_norm_target(X->C->S, lhs, rhs,
                (struct IrObligationCause){
                    .kind = IR_OBLIGATION_CAUSE_PREDICATE,
                    .span = item->span,
                });
    }

    struct IrTraitDef const *trait_def = ir_get_trait_def(X->C, trait->did);
    LIST_XFOREACH (trait_def->items, struct IrAssocItem *const, pitem) {
        struct IrAssocItem const *item = *pitem;
        struct AssocItemInfo const *info = AssocItemInfoMap_get(assoc_types, item->name);
        if (!info->found) {
            struct IrAssocItem const *item_def = ir_get_assoc_item(X->C, info->did);
            struct HirDecl const *missing_item = hir_get_decl(X->hir, item_def->did);
            struct Module const missing_mod = ModuleInfo_get(X->C->modinfo, (int)missing_item->hdr.did.modno);
            COLLECTOR_ERROR(X, TraitImplMissingAssocItem,
                    .trait = print_trait(X, impl_def->trait),
                    .item = item_def->name,
                    .missing_modname = missing_mod.name,
                    .missing_span = missing_item->hdr.span,
                    .impl_span = d->span);
        }
    }

    AssocItemInfoMap *assoc_fns = collect_assoc_fns_from_trait(X, impl_def->trait->did);
    LIST_XFOREACH (d->methods, struct HirDecl *const, method_decl_ptr) {
        struct HirFnDecl const *method_decl = HirGetFnDecl(*method_decl_ptr);
        // ensure that each method defined in a trait impl block can be found
        // in the corresponding trait definition
        struct IrFnDef const *fn_def = ir_get_fn_def(X->C, method_decl->did);
        struct AssocItemInfo *info = AssocItemInfoMap_get(assoc_fns, fn_def->name);
        if (info == NULL)
            COLLECTOR_ERROR(X, TraitImplUnknownAssocItem,
                    .trait = print_trait(X, impl_def->trait),
                    .item = fn_def->name,
                    .span = method_decl->span);
        paw_assert(!info->found);
        info->found = PAW_TRUE;

        struct IrFnDef const *trait_fn_def = ir_get_fn_def(X->C, info->did);
        if (trait_fn_def->generics->count != fn_def->generics->count)
            COLLECTOR_ERROR(X, IncorrectTypeArity,
                    .have = fn_def->generics->count,
                    .want = trait_fn_def->generics->count,
                    .span = method_decl->span);

        // Determine generic args for instantiating the type of the trait method. The trait
        // method requires a type for `Self`, as well as all generic parameters on the trait
        // and method declarations.
        IrGenericArgs *args = IrGenericArgs_new(ALLOCATOR_OF(X->C));
        {
            IrGenericArgs *trait_args = impl_def->trait->args;
            IrGenericArgs_reserve(args, trait_args->count + fn_def->generics->count);

            // add type arguments from instantiated trait (including `Self`)
            LIST_XFOREACH (trait_args, IrGenericArg const, t)
                IrGenericArgs_push(args, *t);

            // add inference variables for generics defined on the trait method
            LIST_XFOREACH (trait_fn_def->generics, struct IrGenericDef *const, pparam)
                IrGenericArgs_push(args, ir_instantiate(X->C, (*pparam)->did, (*pparam)->span));
        }

        // ensure that the trait method signature is compatible with the signature of the
        // impl block method
        {
            IrSolver *S = ir_push_solver(X->C);
            add_predicates_from(X, S, fn_def->did, method_decl->span);
            IrType *method = ir_new_signature(X->C, info->did, args);
            ir_solver_add_obligations_from(S, info->did, args, (struct IrObligationCause){
                    .kind = IR_OBLIGATION_CAUSE_WF_CHECKING,
                    .span = method_decl->span,
                });
            method = normalize_projections(X->C->U, method);
            IrType *type_from_impl = ir_get_def_type(X->C, method_decl->did);
            if (unify_types(X->C->U, method, type_from_impl) != 0)
                COLLECTOR_ERROR(X, TraitImplAssocItemNotCompatible,
                        .trait = print_trait(X, impl_def->trait),
                        .item = fn_def->name,
                        .span = method_decl->span);
            solve_all_obligations(X);
            ir_pop_solver(X->C);
        }

        {
            IrSolver *S = ir_push_solver(X->C);
            ir_solver_add_predicates_from(S, info->did, args, (struct IrObligationCause){
                    .kind = IR_OBLIGATION_CAUSE_PREDICATE,
                    .span = method_decl->span,
                });
            IrType *method = ir_get_def_type(X->C, method_decl->did);
            ir_solver_add_obligations_from_type(S, method, (struct IrObligationCause){
                    .kind = IR_OBLIGATION_CAUSE_WF_CHECKING,
                    .span = method_decl->span,
                });
            solve_all_obligations(X);
            ir_pop_solver(X->C);
        }
    }

    LIST_XFOREACH (trait_def->methods, IrType *const, type_ptr) {
        struct IrFnDef const *fn_def = ir_get_fn_def(X->C, IR_TYPE_DID(*type_ptr));
        struct AssocItemInfo const *info = AssocItemInfoMap_get(assoc_fns, fn_def->name);
        if (!info->found) {
            struct HirFnDecl const *missing_fn = HirGetFnDecl(hir_get_decl(X->hir, fn_def->did));
            struct Module const missing_mod = ModuleInfo_get(X->C->modinfo, (int)missing_fn->did.modno);
            COLLECTOR_ERROR(X, TraitImplMissingAssocItem,
                    .trait = print_trait(X, impl_def->trait),
                    .item = fn_def->name,
                    .missing_modname = missing_mod.name,
                    .missing_span = missing_fn->span,
                    .impl_span = d->span);
        }
    }
}

static void solve_signatures(struct ItemCollector *X, struct HirModule m)
{
    LIST_XFOREACH (m.items, struct HirDecl *const, p) {
        ir_push_solver(X->C);

        if (HirIsAdtDecl(*p)) {
            IrType *type = GET_NODE_TYPE(X->C, *p);
            if (IrIsAdt(type)) { // skip builtin types
                struct HirAdtDecl const *d = HirGetAdtDecl(*p);
                add_predicates_from(X, X->C->S, d->did, d->span);

                int discr;
                struct HirDecl *const *pv;
                LIST_ENUMERATE (d->variants, discr, pv) {
                    struct HirVariantDecl const *v = HirGetVariantDecl(*pv);
                    IrType *type = ir_get_def_type(X->C, d->did);
                    IrTypeList *fields = instantiate_variant_fields(X->C, IrGetAdt(type), discr);

                    IrType *const *ptype;
                    struct HirDecl *const *pfield;
                    LIST_ZIP (fields, ptype, v->fields, pfield) {
                        struct HirFieldDecl const *field = HirGetFieldDecl(*pfield);
                        ir_solver_add_obligations_from_type(X->C->S, *ptype, (struct IrObligationCause){
                                    .kind = IR_OBLIGATION_CAUSE_WF_CHECKING,
                                    .span = field->tag->hdr.span,
                                });
                    }
                }

                X->cache = TypeCollection_new(ALLOCATOR_OF(X->C));
                ensure_not_recursive(X, type);
            }
        } else if (HirIsTraitDecl(*p)) {
            struct HirTraitDecl const *d = HirGetTraitDecl(*p);
            add_predicates_from(X, X->C->S, d->did, d->span);
        } else if (HirIsImplDecl(*p)) {
            solve_impl_decl(X, HirGetImplDecl(*p));
        } else if (HirIsTypeDecl(*p)) {
            struct HirTypeDecl const *d = HirGetTypeDecl(*p);
            add_predicates_from(X, X->C->S, d->did, d->span);

            IrType *rhs = GET_NODE_TYPE(X->C, d->rhs);
            ensure_type_is_well_formed(X, d->span, rhs);
        } else if (HirIsFnDecl(*p)) {
            struct HirFnDecl const *d = HirGetFnDecl(*p);
            add_predicates_from(X, X->C->S, d->did, d->span);

            IrConstraints const *constraints = ir_get_constraints(X->C, d->did);
            LIST_XFOREACH (constraints, struct IrConstraint const, c) {
                switch (c->kind) {
                    case IR_CONSTRAINT_IMPL_TRAIT:
                        ensure_type_is_well_formed(X, (struct SourceSpan){0}, c->impl.type);
                        ensure_trait_is_well_formed(X, (struct SourceSpan){0}, c->impl.trait);
                        break;
                    case IR_CONSTRAINT_TYPE_EQUALS:
                        ensure_type_is_well_formed(X, (struct SourceSpan){0}, c->eq.rhs);
                        break;
                }
            }
        }

        solve_all_obligations(X);
        ir_pop_solver(X->C);
    }
}

static void collect_local_type_decl(struct HirVisitor *V, struct HirTypeDecl *d)
{
    struct ItemCollector *X = V->ud;
    IrConstraints *constraints = IrConstraints_new(ALLOCATOR_OF(X->C));

    // TODO: this should be parameterized on Self if inside a default trait method
    collect_generic_defs(X, d->did, d->generics);
    collect_generic_bounds(X, d->generics, constraints, PAW_FALSE);
    IrType *rhs = collect_type_decl(X, d);

    if (d->generics != NULL && IrConstraints_len(constraints) != HirDeclList_len(d->generics))
        COLLECTOR_ERROR(X, Unsupported, d->span);
    IrConstraintsMap_insert(X->C->ir_constraints, d->did, constraints);

    ir_push_solver(X->C);
    add_predicates_from(X, X->C->S, d->did, d->span);
    ensure_type_is_well_formed(X, d->rhs->hdr.span, rhs);
    solve_all_obligations(X);
    ir_pop_solver(X->C);
}

static void collect_local_type_aliases(struct ItemCollector *X, struct HirExpr *block)
{
    struct HirVisitor V;
    hir_visitor_init(&V, X->hir, X);
    V.PostVisitTypeDecl = collect_local_type_decl;
    hir_visit_expr(&V, block);
}

static IrType *remove_indirection(IrType *type)
{
    while (IrIsPtr(type))
        type = ir_deref(type);
    return type;
}

static void unify_with_self(struct ItemCollector *X, struct SourceSpan span, IrType *self)
{
    IrType *context = remove_indirection(X->ctx);
    self = remove_indirection(self);
    if (unify_types(X->C->U, self, context) != 0)
        COLLECTOR_ERROR(X, IncompatibleTypes,
                .lhs = print_type(X, self),
                .rhs = print_type(X, context),
                .span = span);
}

// Ensure that "main" has a signature that can be called by the
// generated driver function
static void validate_main_signature(struct ItemCollector *X, struct SourceSpan span, IrType *type)
{
    struct IrFnPtr *fn = IrGetFnPtr(
            IR_SIGNATURE_FN(X->C, type));

    if (fn->params->count > 0)
        pawErr_exceeded_limit(ENV(X), X->pm->name, span,
                "parameters for \"main\" function", 1);

    if (!IrIsUnit(fn->result))
        pawErr_generic_error(ENV(X), X->pm->name, span,
                "return type of \"main\" must have type \"()\"");
}

static void collect_fn_decl(struct ItemCollector *X, struct HirFnDecl *d)
{
    struct IrFnDef *fn_def = ir_get_fn_def(X->C, d->did);
    IrGenericArgs *generics = ir_get_generic_args(X->C, d->did);
    if (d->body != NULL)
        collect_local_type_aliases(X, d->body);

    {
        unsigned index = 0;
        LIST_XFOREACH (d->params, struct HirDecl *const, declp) {
            struct HirParamDecl *d = HirGetParamDecl(*declp);
            IrType *type = index++ != 0 || !is_self_param(X, *declp)
                ? collect_sized_type(X, d->tag)
                : collect_type(X, d->tag);
            SET_TYPE(X, d->id, type);
        }
    }

    IrGenericArgs *args = IrGenericArgs_new(ALLOCATOR_OF(X->C));
    IrTypeList *params = hir_collect_decl_types(X->C, d->params);

    IrType *result = collect_sized_type(X, d->result);
    IrType *type = ir_new_signature(X->C, d->did, args);
    SET_TYPE(X, d->id, type);

    {
        if (X->binder != NULL) {
            // add generics from parent binder
            LIST_XFOREACH (X->binder, IrGenericArg const, p)
                IrGenericArgs_push(args, *p);
        }
        if (generics != NULL) {
            // add generics from function binder
            LIST_XFOREACH (generics, IrGenericArg const, p)
                IrGenericArgs_push(args, *p);
        }
        // overwrite old "generic types" entry with full binder
        IrGenericTypes_insert(X->C->ir_generic_args, d->did, args);
    }

    {
        IrParams *params = collect_parameters(X, d->params);
        fn_def->result = result;
        fn_def->params = params;
        fn_def->parent = d->parent_id;
        transfer_fn_annotations(X, d, fn_def);
        set_def_type(X, d->did, type);
    }

    if (!X->in_trait_decl && d->body == NULL && !fn_def->is_extern)
        COLLECTOR_ERROR(X, MissingFunctionBody, d->span);

    if (X->ctx != NULL) {
        if (d->params->count > 0) {
            struct HirDecl *first = LIST_FIRST(d->params);
            if (is_self_param(X, first)) { // make sure "self: Self" is true
                unify_with_self(X, first->hdr.span, LIST_FIRST(params));
                HirGetParamDecl(first)->is_self = PAW_TRUE;
            }
        }
    } else if (pawS_eq(d->ident.name, X->C->main_name)) {
        validate_main_signature(X, d->span, type);
    }
}

static void collect_method_decls(struct ItemCollector *X, DeclId parent_id, struct HirDeclList *methods, paw_Bool force_pub)
{
    struct HirDecl *const *pdecl;
    LIST_FOREACH (methods, pdecl) {
        struct HirFnDecl *d = HirGetFnDecl(*pdecl);
        d->parent_id = parent_id;
        d->is_pub |= force_pub;
        collect_fn_decl(X, d);
    }
}

static void collect_adt_decl(struct ItemCollector *X, struct HirAdtDecl *d)
{
    IrType *type = ir_get_def_type(X->C, d->did);
    // skip basic types, e.g. `int`
    if (!IrIsAdt(type)) return;

    struct IrAdtDef *def = ir_get_adt_def(X->C, d->did);
    WITH_CONTEXT(X, type, IR_GENERIC_ARGS(type),
        def->variants = collect_variant_defs(X, d);
    );

    // TODO: store parent ID and use that instead
    IrGenericArgs *generics = IR_GENERIC_ARGS(type);
    if (generics != NULL) {
        LIST_XFOREACH (d->variants, struct HirDecl *const, pdecl)
            ir_set_generic_args(X->C, (*pdecl)->hdr.did, generics);
    }
}

static void collect_impl_decl(struct ItemCollector *X, struct HirImplDecl *d)
{
    struct IrImpl *impl = ir_get_impl_def(X->C, d->did);
    IrGenericArgs *binder = ir_get_generic_args(X->C, d->did);
    IrType *type = collect_type(X, d->type);

    paw_Bool force_pub = PAW_FALSE;
    if (d->trait != NULL) {
        struct HirPathType const *t = HirGetPathType(d->trait);
        IrTrait const *trait = collect_trait_path(X, t->path, type);

        // propagate visibility qualifier from trait
        struct HirTraitDecl const *d = HirGetTraitDecl(
                hir_get_decl(X->hir, trait->did));
        force_pub = d->is_pub;
    }

    WITH_CONTEXT(X, type, binder,
        collect_method_decls(X, d->did, d->methods, force_pub);
    );

    IrTypeList *methods = IrTypeList_new(ALLOCATOR_OF(X->C));
    LIST_XFOREACH (d->methods, struct HirDecl *const, p) {
        struct HirFnDecl const *method = HirGetFnDecl(*p);
        IrType *method_type = ir_get_def_type(X->C, method->did);
        IrTypeList_push(methods, method_type);
    }
    impl->methods = methods;
}

static void collect_trait_decl(struct ItemCollector *X, struct HirTraitDecl *d)
{
    X->in_trait_decl = PAW_TRUE;
    struct IrTraitDef *trait_def = ir_get_trait_def(X->C, d->did);

    IrGenericArgs *params = ir_get_generic_args(X->C, d->did);
    IrType *self = IrGenericArg_get_type(IrGenericArgs_first(params));

    WITH_CONTEXT(X, self, params,
        collect_method_decls(X, d->did, d->methods, d->is_pub);
    );

    IrTypeList *methods = IrTypeList_new(ALLOCATOR_OF(X->C));
    LIST_XFOREACH (d->methods, struct HirDecl *const, p) {
        struct HirFnDecl *method = HirGetFnDecl(*p);
        IrType *method_type = ir_get_def_type(X->C, method->did);
        IrTypeList_push(methods, method_type);
    }
    trait_def->methods = methods;
    X->in_trait_decl = PAW_FALSE;
}

static void collect_const_decl(struct ItemCollector *X, struct HirConstDecl *d)
{
    SET_TYPE(X, d->id, collect_type(X, d->tag));
}

static void collect_item_defs(struct ItemCollector *X, struct HirModule m)
{
    struct HirDecl *const *pitem;
    LIST_FOREACH (m.items, pitem) {
        ir_push_solver(X->C);

        switch (HIR_KINDOF(*pitem)) {
            case kHirAdtDecl:
                collect_adt_decl(X, HirGetAdtDecl(*pitem));
                break;
            case kHirImplDecl:
                collect_impl_decl(X, HirGetImplDecl(*pitem));
                break;
            case kHirTraitDecl:
                collect_trait_decl(X, HirGetTraitDecl(*pitem));
                break;
            case kHirFnDecl:
                collect_fn_decl(X, HirGetFnDecl(*pitem));
                break;
            case kHirConstDecl:
                collect_const_decl(X, HirGetConstDecl(*pitem));
                break;
            default:
                paw_assert(HirIsTypeDecl(*pitem));
                break;
        }

        ir_pop_solver(X->C);
    }
}

static void run_collection_phases(struct ItemCollector *X, struct Hir *hir)
{
#define MAP_MODULES(X_, Modules_, Action_) \
        LIST_XFOREACH (Modules_, struct HirModule const, p_) { \
            start_module(X_, p_); \
            Action_(X_, *(p_)); \
            finish_module(X_); \
        }

    // TODO: should only need a few passes
    collect_builtin_types(X);
    MAP_MODULES(X, hir->modules, collect_nominal_types);
    MAP_MODULES(X, hir->modules, collect_generics);
    MAP_MODULES(X, hir->modules, collect_constraints);
    MAP_MODULES(X, hir->modules, collect_definitions);
    MAP_MODULES(X, hir->modules, collect_item_defs);
    MAP_MODULES(X, hir->modules, solve_signatures);

    ir_solver_solve_all_or_error(X->C->S);

#undef MAP_MODULES
}

// Entrypoint to item collection
void pawP_collect_items(struct Compiler *C, struct Pool *pool)
{
    struct ItemCollector X = {
        .a = POOL_ALLOCATOR(pool),
        .hir = C->hir,
        .pool = pool,
        .P = ENV(C),
        .C = C,
    };
    X.binders = GenericBinderMap_new(ALLOCATOR_OF(&X));

    DLOG(&X, "collecting %d module(s)", C->modules->count);

    enter_unification_ctx(C->U, SCAN_STR(C, "<module>"));

    run_collection_phases(&X, C->hir);

    assign_default_literal_types(C->U);
    check_unification_ctx(C->U);
    leave_unification_ctx(C->U);
}

