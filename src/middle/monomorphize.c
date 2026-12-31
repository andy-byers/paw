// Copyright (c) 2024, The paw Authors. All rights reserved.
// This source code is licensed under the MIT License, which can be found in
// LICENSE.md. See AUTHORS.md for a list of contributor names.
//
// Monomorphization routine:
//
// Monomorphization uses 2 data structures: a worklist W containing functions
// pending monomorphization and a set T of all types used in the module.
//
// Fill W with all public monomorphic toplevel functions defined in the target
// module. While the worklist is not empty, remove a function F and process
// it as follows. Monomorphize F if it is polymorphic, otherwise, do nothing.
// Iterate over the function body and add all mentioned types to T. If any of
// the types are functions not already in T, add them to W.

#include "compiler/type_folder.h"
#include "ir/type.h"
#include "mir/mir.h"
#include "sema/impl.h"
#include "ir/instantiate.h"
#include "sema/solve.h"
#include "sema/trait.h"
#include "sema/unify.h"

#define SPAN_UNUSED (struct SourceSpan){0}

struct MonoCollector {
    struct Allocator a;
    struct Pool *pool;

    // stack of types that need to be monomorphized
    IrTypeList *pending;

    // list containing a MIR node for each reachable function
    struct BodyList *globals;

    struct Substitution subst;
    struct MirTypeFolder *F;
    struct Compiler *C;
    struct Mir *base;
    struct Mir *mir;
    TypeCollection *functions;
    TypeCollection *cache;
    BodyMap *bodies;
    paw_Env *P;
};

static void log_instance(struct MonoCollector *M, char const *kind, Str const *name, IrType *type)
{
#if defined(PAW_DEBUG_LOG)
    char const *type_string = ir_print_type(M->C, type);
    pawD_debug_log(ENV(M->C), "[paw.compiler.monomorphize.%s] %s @ %p: %s", kind, name->text, (void *)type, type_string);
    --ENV(M->C)->top.p;
#else
    PAW_UNUSED(M);
    PAW_UNUSED(kind);
    PAW_UNUSED(name);
    PAW_UNUSED(type);
#endif
}

static IrType *monomorphize_inherent_method(struct MonoCollector *M, IrType *type, IrType *self, Str const *name, DeclId parent_did)
{
    return type;
}

static IrType *monomorphize_fn_type_inner(struct MonoCollector *M, IrType *type)
{
    struct IrFnDef const *fn_def = ir_get_fn_def(M->C, IR_TYPE_DID(type));
    if (!DECL_ID_EXISTS(fn_def->parent)) return type; // free function
    enum IrDefKind const parent_kind = ir_get_kind(M->C, fn_def->parent);
    if (parent_kind == IR_IMPL_DEF) return type;
    paw_assert(parent_kind == IR_TRAIT_DEF);

    IrType *self = IrGenericArg_get_type(IR_FIRST_GENERIC_ARG(type));
    IrDefs const *trait_impls = ir_trait_impls_for(M->C, self);
    LIST_XFOREACH (trait_impls, DeclId const, p) {
        struct IrImpl const *impl_def = ir_get_impl_def(M->C, *p);
        if (P_ID_EQUALS(impl_def->trait->did, fn_def->parent)) {
            DeclId const did = ir_get_method_from_parent(M->C, *p, fn_def->name);
            IrType *result_type = ir_solver_instantiate_type(M->C->S, did, SPAN_UNUSED);
            IrType *result_self = ir_get_context(M->C, result_type);
            IrTrait *trait = ir_get_trait_context(M->C, type);
            IrTrait *result_trait = ir_get_trait_context(M->C, result_type);
            if (unify_types(M->C->U, result_self, self) == 0
                    && ir_unify_traits(M->C, result_trait, trait) == 0) {
                IrType *method = ir_materialize_fn(M->C,
                        IR_TYPE_DID(result_type),
                        IR_GENERIC_ARGS(result_type));
                unify_types_unchecked(M->C->U, method, type);
                return result_type;
            }
        }
    }

    LIST_XFOREACH (M->C->impls.blanket, DeclId const, p) {
        struct IrImpl const *impl_def = ir_get_impl_def(M->C, *p);
        if (P_ID_EQUALS(impl_def->trait->did, fn_def->parent)) {
            DeclId const did = ir_get_method_from_parent(M->C, *p, fn_def->name);
            IrType *result_type = ir_solver_instantiate_type(M->C->S, did, SPAN_UNUSED);
            IrType *result_self = ir_get_context(M->C, result_type);
            IrTrait *trait = ir_get_trait_context(M->C, type);
            IrTrait *result_trait = ir_get_trait_context(M->C, result_type);
            if (unify_types(M->C->U, result_self, self) == 0
                    && ir_unify_traits(M->C, result_trait, trait) == 0) {
                IrType *method = ir_materialize_fn(M->C,
                        IR_TYPE_DID(result_type),
                        IR_GENERIC_ARGS(result_type));
                unify_types_unchecked(M->C->U, method, type);
                return result_type;
            }
        }
    }

    // indicates a programming or logic error in either the trait solver or the
    // above loop
    struct Module const m = ModuleInfo_get(M->C->modinfo, M->base->modno);
    THROW_ERROR(M->C, Internal,
            .message = SCAN_STR(M->C, "monomorphization lookup failure"),
            .modname = m.name);
}

static IrType *monomorphize_fn_type(struct MonoCollector *M, IrType *type)
{
    type = monomorphize_fn_type_inner(M, type);
    ir_solver_solve_all_or_error(M->C->S);
    type = normalize_projections(M->C->U, type);
    return normalize_type(M->C->U, type);
}

static enum BuiltinKind builtin_kind(struct MonoCollector *M, IrType *type)
{
    return pawP_type2code(M->C, type);
}

static IrType *substitute_generic(struct IrTypeFolder *F, struct IrGeneric *t)
{
    IrGenericArg const *pa, *pb;
    struct Substitution *subst = F->ud;
    LIST_ZIP (subst->params, pa, subst->args, pb) {
        if (IrGenericArg_is_type(*pa)) {
            IrType *a = IrGenericArg_get_type(*pa);
            IrType *b = IrGenericArg_get_type(*pb);
            if (!IrIsGeneric(a)) continue;
            struct IrGeneric *g = IrGetGeneric(a);
            if (g->did.value == t->did.value)
                return b;
        }
    }

    return IR_CAST_TYPE(t);
}

typedef void *(*Finalizer)(struct MonoCollector *M, void *node, struct Substitution);
static void *finalize(struct MonoCollector *M, Finalizer f, void *node)
{
    return f(M, node, M->subst);
}

static void *type_finalizer(struct MonoCollector *M, void *type, struct Substitution subst)
{
    type = normalize_projections(M->C->U, type);
    type = substitute_type(M->C, type, subst);
    return normalize_projections(M->C->U, type);
}

static void *const_finalizer(struct MonoCollector *M, void *konst, struct Substitution subst)
{
    return substitute_const(M->C, konst, subst);
}

static IrType *finalize_type(struct MonoCollector *M, IrType *type)
{
    return finalize(M, type_finalizer, type);
}

static IrConst *finalize_const(struct MonoCollector *M, IrConst *konst)
{
    return finalize(M, const_finalizer, konst);
}

static IrGenericArg finalize_arg(struct MonoCollector *M, IrGenericArg arg)
{
    if (IrGenericArg_is_type(arg)) {
        return IrGenericArg_from_type(
                finalize_type(M, IrGenericArg_get_type(arg)));
    } else {
        return arg;
    }
}

static IrTrait *finalize_trait(struct MonoCollector *M, IrTrait *trait)
{
    IrGenericArgs *args = NULL;
    if (trait->args != NULL) {
        args = IrGenericArgs_new(ALLOCATOR_OF(M->C));
        IrGenericArgs_reserve(args, trait->args->count);
        LIST_XFOREACH (trait->args, IrGenericArg const, p)
            IrGenericArgs_push(args, finalize_arg(M, *p));
    }
    return ir_new_trait(M->C, trait->did, args);
}

static IrType *copy_type(struct MonoCollector *M, IrType *type);

static MirConstant refresh_constant(struct MonoCollector *M, MirConstant k)
{
    struct MirConstantData const *kdata = mir_const_data(M->base, k);
    IrConst *konst = kdata->data->kind == IR_CONST_DECL
        ? finalize_const(M, kdata->data)
        : kdata->data;
    return mir_kcache_add_value(M->mir, M->mir->kcache,
            konst->value.value, konst->value.type);
}

static struct MirPlace finalize_place(struct MonoCollector *M, struct MirPlace place)
{
    if (place.kind == MIR_PLACE_CONSTANT)
        place.k = refresh_constant(M, place.k);
    return place;
}

static MirPlaceList *copy_places(struct MonoCollector *M, struct MirPlaceList *list)
{
    struct MirPlaceList *result = MirPlaceList_new(ALLOCATOR_OF(M->mir));
    MirPlaceList_reserve(result, list->count);
    LIST_XFOREACH (list, struct MirPlace const, p)
        MirPlaceList_push(result, *p);
    return result;
}

static void copy_array(struct MonoCollector *M, struct MirArray const *x, struct MirArray *r)
{
    r->elems = copy_places(M, x->elems);
}

static void copy_aggregate(struct MonoCollector *M, struct MirAggregate const *x, struct MirAggregate *r)
{
    r->fields = copy_places(M, x->fields);
}

static void copy_call(struct MonoCollector *M, struct MirCall const *x, struct MirCall *r)
{
    r->args = copy_places(M, x->args);
}

static void copy_getconstant(struct MonoCollector *M, struct MirGetConstant const *x, struct MirGetConstant *r)
{
    r->k = refresh_constant(M, x->k);
}

static void copy_switch(struct MonoCollector *M, struct MirSwitch const *x, struct MirSwitch *r)
{
    r->arms = MirSwitchArmList_new(ALLOCATOR_OF(M->mir));
    MirSwitchArmList_reserve(r->arms, x->arms->count);

    LIST_XFOREACH (x->arms, struct MirSwitchArm const, parm)
        MirSwitchArmList_push(r->arms, (struct MirSwitchArm){
                    .k = refresh_constant(M, parm->k),
                });
}

static void finalize_places(struct MonoCollector *M, struct MirPlacePtrList *src, struct MirPlacePtrList *dst)
{
    struct MirPlace *const *pa, *const *pb;
    LIST_ZIP (src, pa, dst, pb)
        **pb = finalize_place(M, **pa);
}

static IrType *collect_type(struct IrTypeFolder *F, IrType *type);
static void materialize_field_dropper(struct MonoCollector *M, IrType *type);

static void collect_drop_for(struct MonoCollector *M, IrType *type)
{
    if (ir_needs_drop(M->C, type)) {
        IrType *drop_type = ir_get_custom_drop_type(M->C, type);
        if (drop_type != NULL) {
            collect_type(&M->F->F, drop_type);
        } else {
            materialize_field_dropper(M, type);
        }
    }
}

static void collect_drops_for(struct MonoCollector *M, IrTypeList *types)
{
    LIST_XFOREACH (types, IrType *const, p)
        collect_drop_for(M, *p);
}

static struct MirPlace add_local(struct Mir *mir, char const *name, IrType *type)
{
    int const num_locals = mir->registers->count;
    MirRegisterDataList_push(mir->registers, (struct MirRegisterData){
            .is_captured = PAW_FALSE,
            .type = ir_new_ptr(mir->C, type, IR_MUTABLE),
            .name = SCAN_STR(mir->C, name),
            .span = {0}, // TODO: span ref kind for "generated from drop"
            });
    return mir_get_register(mir, MIR_REG(num_locals));
}

static struct IrFnPtr const *get_fn_type(struct MonoCollector *M, IrType *type)
{
    if (!IrIsFnPtr(type))
        type = IR_GET_FN(M->C, type);
    type = normalize_projections(M->C->U, type);
    return IrGetFnPtr(type);
}

static struct Mir *allocate_drop_template(struct MonoCollector *M, IrType *type, IrType *self)
{
    IrTypeList *params = IrTypeList_new(ALLOCATOR_OF(M->C));
    IrTypeList_push(params, ir_new_ptr(M->C, self, PAW_TRUE));
    IrType *result = ir_new_unit(M->C);

    // TODO: use the location of the definition of the type for which this drop is being generated for?
    struct SpanRef const ref = pawSrc_create_ref(M->C, SPAN_UNUSED);
    struct SourceSpan const span = SourceSpan_from_ref(ref, SPAN_REF_GENERATED_DROP);

    struct IrFnDef const *def = ir_get_fn_def(M->C, IR_TYPE_DID(type));
    struct Mir *mir = mir_new(M->C, 0, span, def->name, IR_TYPE_DID(type),
            IR_GENERIC_ARGS(type), params, result, Annotations_new(ALLOCATOR_OF(M->C)), type, self,
            def->parent, FUNC_METHOD, PAW_TRUE, PAW_FALSE);
    struct MirPlace const result_local = add_local(mir, "(result)", ir_new_unit(M->C));
    struct MirPlace const self_local = add_local(mir, "self", ir_new_ptr(M->C, self, PAW_TRUE));

    struct MirBlockData *data = mir_new_block(mir);
    MirBlockDataList_push(mir->blocks, data);
    MirConstant const k = mir_kcache_add_value(mir, mir->kcache, I2V(0), ir_new_unit(M->C));
    struct MirPlace const value = {.kind = MIR_PLACE_CONSTANT, .k = k};
    MirInstructionList_push(data->instructions, mir_new_alloc_local(mir, span, SCAN_STR(M->C, "(result)"), result_local));
    MirInstructionList_push(data->instructions, mir_new_alloc_local(mir, span, SCAN_STR(M->C, "self"), self_local));
    MirInstructionList_push(data->instructions, mir_new_move(mir, span, result_local, value));
    MirInstructionList_push(data->instructions, mir_new_return(mir, span));
    return mir;
}

static void materialize_field_dropper(struct MonoCollector *M, IrType *type)
{
    IrType *drop = ir_materialize_drop_type(M->C, type);
    collect_type(&M->F->F, drop);

    struct Mir *mir = allocate_drop_template(M, drop, type);
    BodyMap_insert(M->bodies, IR_TYPE_DID(mir->type), mir);

    if (IrIsTuple(type)) {
        struct IrTuple const *t = IrGetTuple(type);
        collect_drops_for(M, t->elems);
    } else if (IrIsArray(type)) {
        struct IrArray const *t = IrGetArray(type);
        collect_drop_for(M, t->type);
    } else if (IrIsAdt(type)) {
        struct IrAdt *t = IrGetAdt(type);
        struct IrAdtDef const *def = ir_get_adt_def(M->C, t->did);
        // TODO: just use pawP_instantiate_variant_fields, struct is ADT with 1 variant anyway
        if (def->is_struct) {
            IrTypeList *fields = instantiate_struct_fields(M->C, t);
            collect_drops_for(M, fields);
        } else {
            LIST_XFOREACH (def->variants, struct IrVariantDef *const, v) {
                IrTypeList *fields = instantiate_variant_fields(M->C, t, (*v)->discr);
                collect_drops_for(M, fields);
            }
        }
    }
}

static void maybe_remove_drop(struct MonoCollector *M, struct MirDrop const *drop, struct MirInstruction *out)
{
    IrType *drop_target = mir_place_type(M->mir, drop->target);
    if (!ir_needs_drop(M->C, drop_target))
        out->Noop_.kind = kMirNoop;
}

static struct MirInstruction *copy_instruction(struct MonoCollector *M, struct MirInstruction *instr)
{
    struct MirInstruction *r = mir_new_instruction(M->mir);
    *r = *instr; // copy trivial fields

    switch (MIR_KINDOF(instr)) {
        case kMirArray:
            copy_array(M, MirGetArray(instr), MirGetArray(r));
            break;
        case kMirAggregate:
            copy_aggregate(M, MirGetAggregate(instr), MirGetAggregate(r));
            break;
        case kMirCall:
            copy_call(M, MirGetCall(instr), MirGetCall(r));
            break;
        case kMirGetConstant:
            copy_getconstant(M, MirGetGetConstant(instr), MirGetGetConstant(r));
            break;
        case kMirSwitch:
            copy_switch(M, MirGetSwitch(instr), MirGetSwitch(r));
            break;
        case kMirDrop:
            maybe_remove_drop(M, MirGetDrop(instr), r);
            break;
        default:
            break;
    }
    struct MirPlacePtrList *src_loads = mir_get_loads(M->mir, instr);
    struct MirPlacePtrList *dst_loads = mir_get_loads(M->mir, r);
    finalize_places(M, src_loads, dst_loads);

    struct MirPlacePtrList *src_stores = mir_get_stores(M->mir, instr);
    struct MirPlacePtrList *dst_stores = mir_get_stores(M->mir, r);
    finalize_places(M, src_stores, dst_stores);
    return r;
}

static struct MirBlockData *copy_basic_block(struct MonoCollector *M, struct MirBlockData *block)
{
    struct MirBlockData *result = mir_new_block(M->mir);
    MirBlockList_reserve(result->predecessors, block->predecessors->count);
    MirBlockList_reserve(result->successors, block->successors->count);
    MirInstructionList_reserve(result->instructions, block->instructions->count);
    result->mid = block->mid;

    MirBlock const *pb;
    LIST_FOREACH (block->predecessors, pb) {
        MirBlockList_push(result->predecessors, *pb);
    }
    LIST_FOREACH (block->successors, pb) {
        MirBlockList_push(result->successors, *pb);
    }

    struct MirInstruction **pinstr;
    LIST_FOREACH (block->instructions, pinstr) {
        struct MirInstruction *r = copy_instruction(M, *pinstr);
        MirInstructionList_push(result->instructions, r);
    }
    return result;
}

static struct Mir *new_mir(struct MonoCollector *M, struct Mir *base, IrType *type, IrType *self)
{
    IrGenericArgs *args = IrGenericArgs_new(ALLOCATOR_OF(M->C));
    LIST_XFOREACH (base->args, IrGenericArg const, p)
        IrGenericArgs_push(args, finalize_arg(M, *p));

    struct IrFnPtr const *fptr = get_fn_type(M, type);
    M->mir = mir_new(M->C, base->modno, base->span, base->name, base->did, args,
            fptr->params, fptr->result, base->annotations, type, self,
            base->parent_id, base->fn_kind, base->is_pub, PAW_FALSE);
    return M->mir;
}

static IrType *copy_type(struct MonoCollector *M, IrType *type)
{
    type = finalize_type(M, type);
    if (IrIsSignature(type))
        type = monomorphize_fn_type(M, type);
    return type;
}

static struct MirRegisterData copy_register(struct MonoCollector *M, struct MirRegisterData reg)
{
    reg.type = copy_type(M, reg.type);
    return reg;
}

static struct MirLocalData copy_local(struct MonoCollector *M, struct MirLocalData local)
{
    local.type = copy_type(M, local.type);
    return local;
}

static void do_monomorphize(struct MonoCollector *M, struct Mir *base, struct Mir *inst)
{
    MirRegisterDataList_reserve(inst->registers, base->registers->count);
    MirLocalDataList_reserve(inst->locals, base->locals->count);
    MirBlockDataList_reserve(inst->blocks, base->blocks->count);
    MirCaptureList_reserve(inst->captured, base->captured->count);
    MirUpvalueList_reserve(inst->upvalues, base->upvalues->count);

    {
        struct MirRegisterData *pfrom;
        LIST_FOREACH (base->registers, pfrom) {
            struct MirRegisterData const to = copy_register(M, *pfrom);
            MirRegisterDataList_push(inst->registers, to);
        }
    }

    {
        struct MirLocalData *pfrom;
        LIST_FOREACH (base->locals, pfrom) {
            struct MirLocalData const to = copy_local(M, *pfrom);
            MirLocalDataList_push(inst->locals, to);
        }
    }

    {
        struct MirBlockData *const *pfrom;
        LIST_FOREACH (base->blocks, pfrom) {
            struct MirBlockData *to = copy_basic_block(M, *pfrom);
            MirBlockDataList_push(inst->blocks, to);
        }
    }

    {
        struct MirCaptureInfo const *pci;
        LIST_FOREACH (base->captured, pci) {
            MirCaptureList_push(inst->captured, *pci);
        }
    }

    {
        if (base->env_type != NULL)
            inst->env_type = finalize_type(M, base->env_type);

        struct MirUpvalueInfo const *pup;
        LIST_FOREACH (base->upvalues, pup) {
            struct MirUpvalueInfo up = *pup;
            up.type = finalize_type(M, up.type);
            MirUpvalueList_push(inst->upvalues, up);
        }
    }
}

static struct Mir *monomorphize_fn_body_inner(struct MonoCollector *M, struct Mir *base, IrType *type)
{
    M->subst.params = IR_GENERIC_ARGS(base->type);
    M->subst.args = IR_GENERIC_ARGS(type);
    M->base = base;

    IrType *self = ir_get_context(M->C, type);
    struct Mir *inst = new_mir(M, base, type, self);
    do_monomorphize(M, base, inst);
    log_instance(M, "fn", base->name, type);

    M->subst.params = NULL;
    M->subst.args = NULL;
    return inst;
}

static struct Mir *monomorphize(struct MonoCollector *M, IrType *type)
{
    type = monomorphize_fn_type(M, type);

    struct Mir *mir = *BodyMap_get(M->bodies, IR_TYPE_DID(type)); // must exist
    if (!IR_TYPE_IS_POLYMORPHIC(mir->type)) return mir;

    return monomorphize_fn_body_inner(M, mir, type);
}

static IrType *collect_type(struct IrTypeFolder *F, IrType *type)
{
    struct MirTypeFolder *outer = F->ud;
    struct MonoCollector *M = outer->ud;
    paw_assert(!IrIsGeneric(type) && !IrIsInfer(type));

    if (IrIsSignature(type))
        type = monomorphize_fn_type(M, type);
    type = normalize_projections(F->C->U, type);

    void *const *p = TypeCollection_get(M->cache, type);
    if (p != NULL) return type;
    TypeCollection_insert(M->cache, type, type);

    collect_drop_for(M, type);

    if (IrIsSignature(type) || IrIsClosure(type))
        IrTypeList_push(M->pending, type);

    return type;
}

static void run_collector(struct MonoCollector *M, struct Mir *mir)
{
    M->mir = M->F->V.mir = mir;
    mir_fold(M->F, mir);
}

struct MonoResult pawP_monomorphize(struct Compiler *C, BodyMap *bodies)
{
    struct Pool *pool = compiler_new_pool(C, C->aux_stats);
    struct MirTypeFolder F;
    struct MonoCollector M = {
        .a = POOL_ALLOCATOR(pool),
        .pool = pool,
        .pending = IrTypeList_new(ALLOCATOR_OF(C)),
        .globals = BodyList_new(ALLOCATOR_OF(C)),
        .cache = TypeCollection_new(ALLOCATOR_OF(C)),
        .functions = TypeCollection_new(ALLOCATOR_OF(C)),
        .bodies = bodies,
        .P = ENV(C),
        .F = &F,
        .C = C,
    };

    enter_unification_ctx(C->U, NULL);

    mir_type_folder_init(&F, C, NULL, &M);
    F.F.FoldType = collect_type;

    // discover functions reachable from the toplevel
    BodyMapIterator iter;
    BodyMapIterator_init(bodies, &iter);
    while (BodyMapIterator_is_valid(&iter)) {
        struct Mir *mir = *BodyMapIterator_valuep(&iter);
        if (mir->is_pub && !IR_TYPE_IS_POLYMORPHIC(mir->type))
            collect_type(&M.F->F, mir->type);
        BodyMapIterator_next(&iter);
    }

    // iterate until monomorphization is complete (every function signature has
    // an MIR body in M.globals)
    while (M.pending->count > 0) {
        IrType *type = LIST_LAST(M.pending);
        IrTypeList_pop(M.pending);

        struct Mir *body = monomorphize(&M, type);
        TypeCollection_insert(M.functions, type, body);
        BodyList_push(M.globals, body);
        run_collector(&M, body);
    }

    discard_type_vars(C->U);
    leave_unification_ctx(C->U);

//    // TODO: do this at the end of lower_hir.c. find methods a diferent way. already
//    //       know they exist, just need to find and substitute types.
//    // free memory used for HIR
//    compiler_free(C, C->hir_pool);
//    C->hir_pool = NULL;

    compiler_free_pool(C, M.pool);
    return (struct MonoResult){
        .bodies = M.globals,
        .bodies2 = M.functions,
    };
}
