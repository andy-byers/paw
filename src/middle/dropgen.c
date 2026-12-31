// Copyright (c) 2024, The paw Authors. All rights reserved.
// This source code is licensed under the MIT License, which can be found in
// LICENSE.md. See AUTHORS.md for a list of contributor names.

#include "ir/type.h"
#include "mir/mir.h"
#include "ir/instantiate.h"

#define TODO (struct SourceSpan){0}

struct DropGenerator {
    struct Compiler *C;
};

static struct MirPlace new_register(struct Mir *mir, IrType *type)
{
    MirRegisterDataList_push(mir->registers,
            (struct MirRegisterData){
                .type = type,
            });
    return (struct MirPlace){
        .r.value = mir->registers->count - 1,
        .kind = MIR_PLACE_REGISTER,
    };
}

static IrType *new_ptr(struct DropGenerator *G, IrType *pointee, enum IrMutability mut)
{
    return ir_new_ptr(G->C, pointee, mut);
}

static struct MirInstruction *select_field(struct Mir *mir, struct MirPlace object, int discr, int field, struct MirPlace output)
{
    return mir_new_struct_gep(mir, TODO, output, object, field, discr);
}

static struct MirInstruction *get_discriminant(struct Mir *mir, struct MirPlace object, struct MirPlace output)
{
    return mir_new_get_discriminant(mir, TODO, object, output);
}

static struct MirInstruction *select_element(struct Mir *mir, struct MirPlace object, paw_Uint64 index, struct MirPlace output)
{
    IrType *usize = ir_new_int(mir->C, IR_USIZE);
    MirConstant const k = mir_kcache_add_value(mir, mir->kcache, (union IrValue){.usize = index}, usize);
    struct MirPlace const place = { .kind = MIR_PLACE_CONSTANT, .k = k };
    return mir_new_array_gep(mir, TODO, output, object, place);
}

static void pushi(struct Mir *mir, struct MirBlockData const *data, struct MirInstruction *instr)
{
    MirInstructionList_push(data->instructions, instr);
}

static void drop_fields_in_reverse(struct DropGenerator *G, struct Mir *mir, struct MirBlockData const *data, struct MirPlace place, int discr, IrTypeList *field_types)
{
    for (int i = field_types->count - 1; i >= 0; --i) {
        IrType *field_type = IrTypeList_get(field_types, i);
        if (ir_needs_drop(G->C, field_type)) {
            struct MirPlace const field = new_register(mir, new_ptr(G, field_type, IR_MUTABLE));
            pushi(mir, data, select_field(mir, place, discr, i, field));
            pushi(mir, data, mir_new_drop(mir, TODO, field));
        }
    }
}

static void drop_elements_in_reverse(struct DropGenerator *G, struct Mir *mir, struct MirBlockData const *data, struct MirPlace place, IrType *element_type, paw_Uint64 length)
{
    if (ir_needs_drop(G->C, element_type)) {
        for (paw_Uint64 ri = 0; ri < length; ++ri) {
            struct MirPlace const element = new_register(mir, new_ptr(G, element_type, IR_MUTABLE));
            pushi(mir, data, select_element(mir, place, length - ri - 1, element));
            pushi(mir, data, mir_new_drop(mir, TODO, element));
        }
    }
}

static struct MirInstruction *popi(struct MirBlockData const *data)
{
    struct MirInstruction *last = MirInstructionList_last(data->instructions);
    MirInstructionList_pop(data->instructions);
    return last;
}

static struct MirPlace push_deref(struct Mir *mir, struct MirBlockData const *data, struct MirPlace pointer)
{
    IrType *type = mir_place_type(mir, pointer);
    struct MirPlace const pointee = new_register(mir, ir_deref(type));
    struct MirInstruction *deref = mir_new_load(mir, TODO, pointer, pointee);
    MirInstructionList_push(data->instructions, deref);
    return pointee;
}

static void drop_tuple_fields(struct DropGenerator *G, struct Mir *mir, struct MirPlace local)
{
    struct MirBlockData const *data = MirBlockDataList_last(mir->blocks);
    struct MirInstruction *terminator = popi(data);

    struct MirPlace const self = push_deref(mir, data, local);
    struct IrTuple *t = IrGetTuple(ir_deref(mir_place_type(mir, self)));
    drop_fields_in_reverse(G, mir, data, self, 0, t->elems);

    MirInstructionList_push(data->instructions, terminator);
}

static void drop_array_elements(struct DropGenerator *G, struct Mir *mir, struct MirPlace local)
{
    struct MirBlockData const *data = MirBlockDataList_last(mir->blocks);
    struct MirInstruction *terminator = popi(data);

    struct MirPlace const self = push_deref(mir, data, local);
    struct IrArray const *t = IrGetArray(ir_deref(mir_place_type(mir, self)));

    paw_assert(t->length->kind == IR_CONST_VALUE);
    struct IrConstValue const len = t->length->value;
    paw_assert(IrIsInt(len.type) && IR_INT_KIND(len.type) == IR_USIZE);
    drop_elements_in_reverse(G, mir, data, self, t->type, len.value.usize);

    MirInstructionList_push(data->instructions, terminator);
}

static void drop_struct_fields(struct DropGenerator *G, struct Mir *mir, struct MirPlace local)
{
    struct MirBlockData const *data = MirBlockDataList_last(mir->blocks);
    struct MirInstruction *terminator = popi(data);

    struct MirPlace const self = push_deref(mir, data, local);
    struct IrAdt *t = IrGetAdt(ir_deref(mir_place_type(mir, self)));
    IrTypeList *fields = instantiate_struct_fields(G->C, t);
    drop_fields_in_reverse(G, mir, data, self, 0, fields);

    MirInstructionList_push(data->instructions, terminator);
}

static MirBlock push_basic_block(struct Mir *mir, struct MirBlockData const **data_ptr)
{
    struct MirBlockData *data = mir_new_block(mir);
    MirBlockDataList_push(mir->blocks, data);
    if (data_ptr != NULL) *data_ptr = data;
    return MIR_BB(mir->blocks->count - 1);
}

static void push_return(struct Mir *mir, struct MirBlockData const *data)
{
    pushi(mir, data, mir_new_return(mir, TODO));
}

static void push_goto(struct Mir *mir, struct MirBlockData const *data)
{
    pushi(mir, data, mir_new_goto(mir, TODO));
}

static void drop_enum_variants(struct DropGenerator *G, struct Mir *mir, struct MirPlace local)
{
    MirBlock const last = MIR_BB(mir->blocks->count - 1);
    struct MirBlockData const *last_data = MirBlockDataList_last(mir->blocks);
    struct MirInstruction *terminator = popi(last_data);
    struct MirInstruction *store_ret = popi(last_data);

    struct MirPlace const self = push_deref(mir, last_data, local);
    MirSwitchArmList *arms = MirSwitchArmList_new(ALLOCATOR_OF(mir));
    {
        // transform the return into a switch on the discriminant
        struct MirPlace const discr_value = new_register(mir, ir_new_int(G->C, IR_INT64));
        pushi(mir, last_data, get_discriminant(mir, self, discr_value));
        terminator->Switch_ = (struct MirSwitch){
            .kind = kMirSwitch,
            .discr = discr_value,
            .has_otherwise = PAW_FALSE,
            .arms = arms,
        };
        pushi(mir, last_data, terminator);
    }

    struct MirBlockData const *exit_data;
    MirBlock const exit = push_basic_block(mir, &exit_data);
    pushi(mir, exit_data, store_ret);
    push_return(mir, exit_data);

    struct IrAdt *t = IrGetAdt(ir_deref(mir_place_type(mir, self)));
    struct IrAdtDef const *def = ir_get_adt_def(G->C, t->did);
    LIST_XFOREACH (def->variants, struct IrVariantDef *const, v) {
        int const discr = (*v)->discr;

        struct MirBlockData const *block_data;
        MirBlock const block = push_basic_block(mir, &block_data);

        MirSwitchArmList_push(arms, (struct MirSwitchArm){
                .k = mir_kcache_add_value(mir, mir->kcache, I2V(discr), ir_new_int(mir->C, IR_INT64)),
            });

        MirBlockList_push(last_data->successors, block);
        MirBlockList_push(block_data->predecessors, last);
        MirBlockList_push(block_data->successors, exit);
        MirBlockList_push(exit_data->predecessors, block);

        // drop fields from this particular variant (indicated by "discr")
        IrTypeList *fields = instantiate_variant_fields(G->C, t, discr);
        drop_fields_in_reverse(G, mir, block_data, self, discr, fields);

        push_goto(mir, block_data);
    }
}

// A type needs to be dropped if
// (a) there exists an implementation of Drop for the type, or
// (b) a subcomponent (field or element) of type needs to be dropped
//
// At this phase of compilation, there exists a MIR object representing
// the "drop" routine for each type that needs to be dropped. Add code
// to each "drop" routine that drops each field of the object in reverse.
static void generate_drops_for_fields(struct DropGenerator *G, BodyList *bodies)
{
    DeclId const drop_did = G->C->core_traits[CORE_TRAIT_DROP];
    LIST_XFOREACH (bodies, struct Mir *, p) {
        if (IrIsSignature((*p)->type)) {
            struct IrSignature const *t = IrGetSignature((*p)->type);
            struct IrFnDef const *def = ir_get_fn_def(G->C, t->did);
            if ((*p)->blocks->count > 0 && DECL_ID_EXISTS(def->parent)) {
                struct IrImpl const *impl = ir_get_impl_def(G->C, def->parent);
                if (impl->trait != NULL && MIR_ID_EQUALS(impl->trait->did, drop_did)) {
                    struct MirPlace const local = mir_get_register(*p, MIR_REG(1));
                    if (IrIsTuple((*p)->self)) {
                        drop_tuple_fields(G, *p, local);
                    } else if (IrIsArray((*p)->self)) {
                        drop_array_elements(G, *p, local);
                    } else if (IrIsAdt((*p)->self)) {
                        struct IrAdt const *t = IrGetAdt((*p)->self);
                        struct IrAdtDef const *def = ir_get_adt_def(G->C, t->did);
                        if (def->is_struct) {
                            drop_struct_fields(G, *p, local);
                        } else {
                            drop_enum_variants(G, *p, local);
                        }
                    }
                }
            }
        }
    }
}

void ir_generate_drops(struct Compiler *C, BodyList *bodies)
{
    struct DropGenerator G = {
        .C = C,
    };

    generate_drops_for_fields(&G, bodies);
}

