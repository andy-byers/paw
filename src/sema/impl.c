// Copyright (c) 2024, The paw Authors. All rights reserved.
// This source code is licensed under the MIT License, which can be found in
// LICENSE.md. See AUTHORS.md for a list of contributor names.
//
// TODO: should support specifying the trait, basically a projection where the assoc item is a function
//       necessary to distinguish between methods with the same name from different traits

#include "coerce.h"
#include "impl.h"
#include "solve.h"
#include "trait.h"
#include "unify.h"

#include "ir/instantiate.h"
#include "ir/type.h"

#define LOOKUP_ERROR(C_, Kind_, ...) THROW_ERROR(C_, \
        Kind_, __VA_ARGS__)

#define TODO (struct SourceSpan){0}

struct QueryState {
    struct UnifierState save_point;
    IrSolver *S;
};

struct LookupState {
    struct Compiler *C;
    IrType *self;
    IrTrait *trait;
    IrType *raw_self;
    Str const *name;
    IrTypeList *call_args;
    struct QueryState q;
    struct IrObligationCause cause;
    struct Candidates *candidates;
    struct IrAdjustments *adjustments;
};

static paw_Bool self_is_concrete(struct LookupState *L)
{
    return !IrIsGeneric(L->raw_self) && !IrIsProjection(L->raw_self);
}

static struct QueryState start_query(struct Compiler *C)
{
    struct UnifierState const save_point = unifier_state(C->U);
    IrSolver *S = ir_push_solver(C);
    return (struct QueryState){
        .save_point = save_point,
        .S = S,
    };
}

void finish_query(struct Compiler *C, struct QueryState q)
{
    undo_unifications(C->U, q.save_point);
    ir_pop_solver(C);
}

enum CandidateKind {
    CK_INHERENT_IMPL,
    CK_TRAIT_IMPL,
    CK_TRAIT_BOUND,
};

struct Candidate {
    enum CandidateKind kind;
    DeclId target;
    struct IrAdjustments ads;
    union {
        IrTrait *trait;
        DeclId impl;
    };
};

DEFINE_LIST(Candidates, struct Candidate)

struct Candidate_ {
    DeclId target;
    IrGenericArgs *impl_args;
    DeclId impl_did;
};

DEFINE_LIST(Candidates_, struct Candidate_)

static Str const *name_of_method(struct Compiler *C, IrType *type)
{
    struct IrSignature const *t = IrGetSignature(type);
    struct IrFnDef const *def = ir_get_fn_def(C, t->did);
    return def->name;
}

static IrGenericArgs *clone_args(struct Compiler *C, IrGenericArgs const *args)
{
    IrGenericArgs *rewrite = IrGenericArgs_new(ALLOCATOR_OF(C));
    IrGenericArgs_reserve(rewrite, args->count);
    LIST_XFOREACH (args, IrGenericArg const, p)
        IrGenericArgs_push(rewrite, *p);
    return rewrite;
}

static paw_Bool match_types(struct Compiler *C, IrType *arg, IrType *param)
{
    struct UnifierState const state = unifier_state(C->U);
    if (unify_types(C->U, param, arg) == 0)
        return PAW_TRUE;
    undo_unifications(C->U, state);
    return PAW_FALSE;
}

static paw_Bool match_arg(struct Compiler *C, IrType *arg, IrType *param)
{
    struct UnifierState const state = unifier_state(C->U);
    arg = coerce_type_to(C, arg, param);
    if (arg == NULL)
        return PAW_FALSE;
    return match_types(C, arg, param);
}

// recv.method()
//
//  recv   | Self   | self      | selected
// --------|--------|-----------|----------
//  T      | T      | Self      | yes
//  T      | T      | *Self     | yes
//  T      | T      | *mut Self | yes
//  T      | *T     | Self      | no
//  T      | *T     | *Self     | no
//  T      | *T     | *mut Self | no
//  T      | *mut T | Self      | yes
//  T      | *mut T | *Self     | yes
//  T      | *mut T | *mut Self | yes
//  *T     | T      | Self      | no
//  *T     | T      | *Self     | no
//  *T     | T      | *mut Self | no
//  *T     | *T     | Self      | no
//  *T     | *T     | *Self     | no
//  *T     | *T     | *mut Self | no
//  *T     | *mut T | Self      | no
//  *T     | *mut T | *Self     | no
//  *T     | *mut T | *mut Self | no
//  *mut T | T      | Self      | no
//  *mut T | T      | *Self     | no
//  *mut T | T      | *mut Self | no
//  *mut T | *T     | Self      | no
//  *mut T | *T     | *Self     | no
//  *mut T | *T     | *mut Self | no
//  *mut T | *mut T | Self      | no
//  *mut T | *mut T | *Self     | no
//  *mut T | *mut T | *mut Self | no
//
static paw_Bool match_self(struct Compiler *C, IrType *arg, IrType *param, struct IrAdjustments *ads)
{
    struct UnifierState const state = unifier_state(C->U);
    if (match_types(C, arg, param))
        return PAW_TRUE;

    if (ads != NULL && !ads->has_ref) {
        // attempt to match the receiver parameter by referencing 'Self'
        enum IrMutability const M[] = {IR_IMMUTABLE, IR_MUTABLE};
        for (size_t i = 0; i < PAW_COUNTOF(M); ++i) {
            if (match_types(C, ir_new_ptr(C, arg, M[i]), param)) {
                ads->has_ref = PAW_TRUE;
                ads->ref_mut = M[i];
                return PAW_TRUE;
            }
        }
    }

    return PAW_FALSE;
}

static paw_Bool call_args_match(struct LookupState *L, IrType *method, IrType *self, IrGenericArgs *generic_args, IrTypeList *call_args, struct IrAdjustments *ads)
{
    struct Compiler *C = L->C;
    DeclId const did = IR_TYPE_DID(method);
    {
        IrGenericArgs *rewrite = clone_args(C, generic_args);
        IrGenericArgs const *rest = ir_get_generic_args(C, did);
        while (rewrite->count < rest->count) {
            paw_Bool is_type_var = IrGenericArg_is_type(IrGenericArgs_get(rest, rewrite->count));
            IrGenericArg const type_arg = is_type_var
                ? IrGenericArg_from_type(create_type_var(C->U, IR_INFER_TYPE, (struct SourceSpan){0}))
                : IrGenericArg_from_const(create_const_var(C->U, (struct SourceSpan){0}));
            IrGenericArgs_push(rewrite, type_arg);
        }
        generic_args = rewrite;
    }

    method = ir_solver_instantiate_type_with(C->S, did, generic_args);
    if (call_args == NULL) {
        IrType *context = ir_get_context(C, method);
        return unify_types(C->U, context, self) == 0;
    }

    struct IrFnPtr const *fn = IrGetFnPtr(IR_SIGNATURE_FN(C, method));
    if (fn->params->count != call_args->count)
        return PAW_FALSE;

    if (fn->params->count > 0) {
        struct IrFnDef const *def = ir_get_fn_def(C, IR_TYPE_DID(method));
        struct IrParam const first = IrParams_first(def->params);
        paw_Bool const has_self = pawS_eq(first.name, SCAN_STR(C, "self"));

        int index;
        IrType *const *paramp;
        LIST_ENUMERATE (fn->params, index, paramp) {
            IrType *arg = IrTypeList_get(call_args, index);
            // skip checking the receiver here since the `Self` type passed
            // by the user is already known to match that of the impl block
            // containing `method`
            if (index == 0 && has_self) {
                if (!match_self(C, arg, *paramp, ads))
                    return PAW_FALSE;
            } else if (!match_arg(C, arg, *paramp)) {
                return PAW_FALSE;
            }
        }
    }

    return PAW_TRUE;
}

static paw_Bool find_method_in_list_(struct Compiler *C, IrTypeList *methods, Str const *name, struct Candidate *out)
{
    IrType *const *p;
    LIST_FOREACH (methods, p) {
        if (pawS_eq(name, name_of_method(C, *p))) {
            out->target = IR_TYPE_DID(*p);
            return PAW_TRUE;
        }
    }
    return PAW_FALSE;
}

static paw_Bool solve_query_obligations(struct QueryState q)
{
    // only exclude an impl block from search if there is a trait obligation that
    // is known to be unsatisfiable (ambiguous obligations might be solved later,
    // once more types have been inferred)
    return ir_solver_solve(q.S).status != IR_SOLVER_ERROR;
}

static paw_Bool find_method_in_list(struct LookupState *L, IrTypeList *methods, IrGenericArgs *generic_args, enum CandidateKind kind, struct Candidate *out)
{
    IrType *const *p;
    LIST_FOREACH (methods, p) {
        if (pawS_eq(L->name, name_of_method(L->C, *p))) {
            struct IrAdjustments ads = {0};
            if (call_args_match(L, *p, L->self, generic_args, L->call_args, &ads)
                    && solve_query_obligations(L->q)) {
                out->kind = kind;
                out->target = IR_TYPE_DID(*p);
                out->ads = ads;
                return PAW_TRUE;
            }
        }
    }
    return PAW_FALSE;
}

static paw_Bool types_are_compatible(struct Compiler *C, struct QueryState q, IrType *self, IrType *context)
{
    return unify_types(C->U, self, context) == 0
        && solve_query_obligations(q);
}

static paw_Bool traits_are_compatible(struct Compiler *C, struct QueryState q, IrTrait *a, IrTrait *b)
{
    return ir_unify_traits(C, a, b) == 0
        && solve_query_obligations(q);
}

static paw_Bool impls_are_compatible(struct Compiler *C, struct QueryState q, IrType *self, IrTrait *trait, struct IrImplInstance impl)
{
    return unify_types(C->U, self, impl.type) == 0
        && ir_unify_traits(C, trait, impl.trait) == 0
        && solve_query_obligations(q);
}

#define SELECT_CANDIDATES_FROM(Kind_, Impls_, Candidates_, Cause_) \
        LIST_XFOREACH (Impls_, DeclId const, p) { \
            L->q = start_query(L->C); \
            struct IrImplInstance const inst = ir_solver_instantiate_impl(L->q.S, *p, (Cause_).span); \
            ir_solver_add_obligations_from(L->q.S, *p, inst.args, Cause_); \
            struct Candidate c = {.impl = *p}; \
            struct IrImpl const *impl_def = ir_get_impl_def(L->C, *p); \
            /* NOTE: If `L->trait` is nonnull then only trait impls are searched. */ \
            paw_assert(L->trait == NULL || inst.trait != NULL); \
            if ((L->trait == NULL || ir_unify_traits(L->C, L->trait, inst.trait) == 0) \
                    && find_method_in_list(L, impl_def->methods, inst.args, Kind_, &c)) \
                Candidates_push(Candidates_, c); \
            finish_query(L->C, L->q); \
        }

static void select_inherent_candidates(struct LookupState *L)
{
    // search inherent implementations
    IrDefs const *inherent_impls = ir_inherent_impls_for(L->C, L->self);
    SELECT_CANDIDATES_FROM(CK_INHERENT_IMPL, inherent_impls, L->candidates, L->cause);
}

static IrTraitList *elaborate_trait_bounds(struct LookupState *L, IrTraitList const *bounds)
{
    IrTraitList *result = IrTraitList_new(ALLOCATOR_OF(L->C));
    IrTraitList_reserve(result, bounds->count);
    LIST_XFOREACH (bounds, IrTrait *const, ptrait) {
        IrTraitList_push(result, *ptrait);
        IrTraitList const *supertraits = ir_supertraits_of(L->C, (*ptrait)->did);
        LIST_XFOREACH (supertraits, IrTrait *const, psupertrait) {
            struct UnifierState const state = unifier_state(L->C->U);
            paw_Bool already_exists = PAW_FALSE;
            LIST_XFOREACH (result, IrTrait *const, t) {
                if (P_ID_EQUALS((*t)->did, (*psupertrait)->did)) {
                    already_exists = PAW_TRUE;
                    break;
                }
            }
            if (!already_exists)
                IrTraitList_push(result, *psupertrait);
            undo_unifications(L->C->U, state);
        }
    }
    return result;
}

static void select_trait_candidates(struct LookupState *L)
{
    struct Compiler *C = L->C;
    IrType *raw_self = L->raw_self;

    if (!self_is_concrete(L)) {
        IrTraitList const *bounds = ir_get_trait_bounds(C, IR_TYPE_DID(raw_self));
        if (bounds != NULL) {
            bounds = elaborate_trait_bounds(L, bounds);
            // search through bounds on the generic parameter or associated type declaration
            LIST_XFOREACH (bounds, IrTrait *const, ptrait) {
                IrTrait *trait = *ptrait;
                IrGenericArgs *trait_args = clone_args(C, trait->args);
                IrGenericArgs_set(trait_args, 0, IrGenericArg_from_type(raw_self));
                L->q = start_query(C);
                ir_solver_add_obligations_from(L->q.S, trait->did, trait_args, L->cause);
                struct Candidate c = {.trait = ir_new_trait(L->C, trait->did, trait_args)};
                struct IrTraitDef const *trait_def = ir_get_trait_def(C, trait->did);
                if ((L->trait == NULL || ir_unify_traits(C, trait, L->trait) == 0)
                        && find_method_in_list(L, trait_def->methods, trait_args, CK_TRAIT_BOUND, &c))
                    Candidates_push(L->candidates, c);
                finish_query(C, L->q);
            }
        }
    } else {
        // search trait implementations
        IrDefs const *trait_impls = ir_trait_impls_for(C, L->self);
        SELECT_CANDIDATES_FROM(CK_TRAIT_IMPL, trait_impls, L->candidates, L->cause);
    }

    // search blanket implementations
    SELECT_CANDIDATES_FROM(CK_TRAIT_IMPL, C->impls.blanket, L->candidates, L->cause);
}

#undef SELECT_CANDIDATES_FROM

static DeclId get_target_decl_id(struct Compiler *C, DeclId did)
{
    struct IrFnDef const *fn_def = ir_get_fn_def(C, did);
    enum IrDefKind const parent_kind = ir_get_kind(C, fn_def->parent);
    if (parent_kind == IR_TRAIT_DEF) return did;

    paw_assert(parent_kind == IR_IMPL_DEF);
    struct IrImpl const *impl_def = ir_get_impl_def(C, fn_def->parent);
    if (impl_def->trait == NULL) return did;

    return ir_get_method_from_parent(C, impl_def->trait->did, fn_def->name);
}

static struct Instantiation *finalize_selection(struct LookupState *L, struct IrObligationCause cause)
{
    Candidates const *candidates = L->candidates;
    IrTypeList *call_args = L->call_args;
    struct Compiler *C = L->C;

    if (candidates->count == 0)
        return NULL;

    struct Candidate result = Candidates_first(candidates);
    if (candidates->count > 1) {
       int index, count;
       struct Candidate const *c;
       int min_adjustments = INT_MAX;
//         LIST_ENUMERATE (candidates, index, c) {
//             if (c->ads->count == min_adjustments) {
//                 paw_assert(index > 0);
//                 ++count;
//             } else if (c->ads->count < min_adjustments) {
//                 min_adjustments = c->ads->count;
//                 result = *c;
//                 count = 1;
//             }
//         }
//         paw_assert(count > 0);
//         if (count > 1)
//             LOOKUP_ERROR(C, MultipleApplicableItems,
//                     .modname = SCAN_STR(C, ""),
//                     .span = TODO);
     }

     DeclId const target = get_target_decl_id(C, result.target);
     IrType *method = ir_solver_instantiate_type(C->S, target, cause.span);

     struct IrFnDef const *fn_def = ir_get_fn_def(C, IR_TYPE_DID(method));
     if (call_args != NULL && fn_def->params->count > 0) {
         struct IrParam const first = IrParams_first(fn_def->params);
         paw_Bool const has_self = pawS_eq(first.name, SCAN_STR(C, "self"));
         struct IrFnPtr const *fn = IrGetFnPtr(IR_SIGNATURE_FN(C, method));
         paw_assert(fn->params->count == call_args->count);

         IrTypeList *adjusted = call_args;
         if (L->adjustments != NULL) {
             adjusted = IrTypeList_new(ALLOCATOR_OF(C));
             IrTypeList_reserve(adjusted, IrTypeList_len(call_args));
             struct IrAdjustments const self_ads = result.ads;
             for (int i = 0; i < fn->params->count; ++i) {
                 IrType *param = IrTypeList_get(fn->params, i);
                 IrType *arg = IrTypeList_get(call_args, i);
                 if (has_self && i == 0 && self_ads.has_ref)
                     arg = ir_new_ptr(L->C, arg, self_ads.ref_mut);
                 arg = coerce_type_to(C, arg, param);
                 IrTypeList_push(adjusted, arg);
             }
             L->adjustments->has_ref = self_ads.has_ref;
             L->adjustments->ref_mut = self_ads.ref_mut;
         }
         for (int i = 0; i < fn->params->count; ++i) {
             IrType *param = IrTypeList_get(fn->params, i);
             IrType *arg = IrTypeList_get(adjusted, i);
             unify_types_unchecked(C->U, param, arg);
         }
     }

     if (result.kind == CK_TRAIT_IMPL) {
         struct IrImplInstance const inst = ir_solver_instantiate_impl(C->S, result.impl, cause.span);
         IrTrait *trait_context = ir_get_trait_context(C, method);
         ir_unify_traits_unchecked(C, trait_context, inst.trait);
         ir_solver_add_obligations_from(C->S, result.impl, inst.args, L->cause);
     } else if (result.kind == CK_TRAIT_BOUND) {
         IrTrait *trait_context = ir_get_trait_context(C, method);
         ir_unify_traits_unchecked(C, trait_context, result.trait);
         ir_solver_add_obligations_from(C->S, trait_context->did, trait_context->args, L->cause);
     }

     method = normalize_type(C->U, method);

     // allocate return value
     struct Instantiation *out = compiler_alloc(C, NULL, 0, sizeof(*out));
     *out = (struct Instantiation){
         .subst.params = ir_get_generic_args(C, target),
         .subst.args = IR_GENERIC_ARGS(method),
         .inst = method,
     };
     ir_solver_add_obligations_from(C->S, IR_TYPE_DID(method), IR_GENERIC_ARGS(method), L->cause);
     return out;
}

struct Instantiation *pawP_find_method(struct Compiler *C, IrType *self, IrTrait *trait, Str const *name, IrTypeList *call_args, struct IrAdjustments *adjustments_out, struct IrObligationCause cause)
{
    self = normalize_projections(C->U, self);
    IrType *raw_self = ir_remove_indirection(C, self);
    if (IrIsInfer(raw_self)) return NULL;

    struct LookupState L = {
        .C = C,
        .self = self,
        .trait = trait,
        .raw_self = raw_self,
        .name = name,
        .call_args = call_args,
        .cause = cause,
        .candidates = Candidates_new(ALLOCATOR_OF(C)),
        .adjustments = adjustments_out,
    };
    Candidates *candidates = Candidates_new(ALLOCATOR_OF(C));
    // Inherent impl blocks can only be defined on concrete types. Inherent methods
    // are given precedence over trait methods. For example, if there is both an
    // inherent method and a trait method with the given name on the given receiver,
    // then the inherent method will be chosen.
    if (self_is_concrete(&L) && trait == NULL)
        select_inherent_candidates(&L);
    if (candidates->count == 0)
        select_trait_candidates(&L);
    return finalize_selection(&L, cause);
}

static Str const *name_of_type(struct Compiler *C, IrType *type)
{
    struct IrSignature const *t = IrGetSignature(type);
    struct IrFnDef const *def = ir_get_fn_def(C, t->did);
    return def->name;
}

static paw_Bool find_type_in_list(IrAssocItems *items, Str const *name, struct Candidate_ *out)
{
    LIST_XFOREACH (items, struct IrAssocItem *const, p) {
        if (pawS_eq(name, (*p)->name)) {
            out->target = (*p)->did;
            return PAW_TRUE;
        }
    }
    return PAW_FALSE;
}

struct Instantiation *ir_find_assoc_type_generic(struct Compiler *C, IrType *self, Str const *name, struct IrObligationCause cause)
{
#define ADD_APPLICABLE_TYPE(Trait_, Methods_) do { \
            struct Candidate_ c_; \
            if (find_type_in_list(Methods_, name, &c_)) { \
                Candidates__push(candidates, c_); \
                trait = Trait_; \
            } \
        } while (0)

    IrTrait *trait;
    paw_assert(IrIsGeneric(self));
    Candidates_ *candidates = Candidates__new(ALLOCATOR_OF(C));
    {
        // The receiver is a generic type. Search in traits specified by bounds on
        // the generic type parameter.
        IrTraitList *bounds = ir_get_trait_bounds(C, IR_TYPE_DID(self));
        if (bounds != NULL) {
            LIST_XFOREACH (bounds, IrTrait *const, p) {
                struct IrTraitDef const *def = ir_get_trait_def(C, (*p)->did);
                ADD_APPLICABLE_TYPE(*p, def->items);
            }
        }
    }

    if (candidates->count == 0)
        return NULL;

    // TODO: return error indicator
    if (candidates->count > 1)
        LOOKUP_ERROR(C, MultipleApplicableItems,
                .modname = SCAN_STR(C, ""),
                .span = TODO);

    struct Candidate_ const result = Candidates__first(candidates);
    IrType *assoc = ir_get_def_type(C, result.target);

    struct IrProjection *p = IrGetProjection(assoc);
    IrTrait *trait2 = ir_solver_instantiate_trait(C->S, trait->did, cause.span);
    IrType *first = IrGenericArg_get_type(
            IrGenericArgs_first(trait->args));
    unify_types_unchecked(C->U, first, self);
    ir_unify_traits_unchecked(C, trait, trait2);
    assoc = ir_new_projection(C, p->did, trait->args);

    struct Instantiation *out = compiler_alloc(C, NULL, 0, sizeof(*out));
    *out = (struct Instantiation){
        .subst.params = ir_get_generic_args(C, result.target),
        .subst.args = IR_GENERIC_ARGS(assoc),
        .inst = assoc,
    };
    // TODO
    //TODO ir_solver_add_obligations_from(C->S, trait2->did, trait2->args, cause);
    return out;

#undef ADD_APPLICABLE_TYPE
}

struct Instantiation *ir_find_assoc_type_projection(struct Compiler *C, IrType *self, IrTrait *trait, Str const *name, struct IrObligationCause cause)
{
#define ADD_APPLICABLE_TYPE(ImplDid_, ImplArgs_, Methods_) do { \
            struct Candidate_ c_ = {.impl_did = INVALID_DECL_ID}; \
            if (find_type_in_list(Methods_, name, &c_)) { \
                c_.impl_did = ImplDid_; \
                c_.impl_args = ImplArgs_; \
                Candidates__push(candidates, c_); \
            } \
        } while (0)

    Candidates_ *candidates = Candidates__new(ALLOCATOR_OF(C));
    {
        // search trait implementations
        IrDefs const *trait_defs = ir_trait_impls_for(C, self);
        LIST_XFOREACH (trait_defs, DeclId const, p) {
            struct QueryState const q = start_query(C);
            struct IrImpl const *impl = ir_get_impl_def(C, *p);
            struct IrImplInstance const inst = ir_solver_instantiate_impl(C->S, *p, cause.span);
            ir_solver_add_obligations_from(q.S, impl->did, inst.args, cause);
            if (impls_are_compatible(C, q, self, trait, inst))
                ADD_APPLICABLE_TYPE(*p, inst.args, impl->items);
            finish_query(C, q);
        }

        // search blanket implementations
        LIST_XFOREACH (C->impls.blanket, DeclId const, p) {
            struct QueryState const q = start_query(C);
            struct IrImpl const *impl = ir_get_impl_def(C, *p);
            struct IrImplInstance const inst = ir_solver_instantiate_impl(C->S, *p, cause.span);
            ir_solver_add_obligations_from(q.S, *p, inst.args, cause);
            paw_assert(inst.trait != NULL); // blanket inherent impls are not allowed
            if (impls_are_compatible(C, q, self, trait, inst))
                ADD_APPLICABLE_TYPE(*p, inst.args, impl->items);
            finish_query(C, q);
        }
    }

    if (candidates->count != 1)
        return NULL;

    struct Candidate_ const result = Candidates__first(candidates);
    struct IrImplInstance const inst = ir_solver_instantiate_impl(C->S, result.impl_did, cause.span);

    self = ir_remove_indirection(C, self);
    IrType *impl_type = ir_remove_indirection(C, inst.type);
    unify_types_unchecked(C->U, impl_type, self);

    IrGenericArgs *params = ir_get_generic_args(C, result.impl_did);
    struct Substitution const subst = {params, inst.args};
    IrType *assoc = ir_get_def_type(C, result.target);
    assoc = substitute_type(C, assoc, subst);

    struct Instantiation *out = compiler_alloc(C, NULL, 0, sizeof(*out));
    *out = (struct Instantiation){
        .subst.params = params,
        .subst.args = inst.args,
        .inst = normalize_type(C->U, assoc),
    };

     if (DECL_ID_EXISTS(result.impl_did))
         ir_solver_add_obligations_from(C->S, result.impl_did, result.impl_args, cause);
    return out;

#undef ADD_APPLICABLE_TYPE
}

static paw_Bool find_assoc_fn_in_list(struct Compiler *C, IrTypeList *methods, Str const *name, struct Candidate_ *out)
{
    IrType *const *p;
    LIST_FOREACH (methods, p) {
        if (pawS_eq(name, name_of_method(C, *p))) {
            out->target = IR_TYPE_DID(*p);
            return PAW_TRUE;
        }
    }
    return PAW_FALSE;
}
