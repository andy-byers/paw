// Copyright (c) 2024, The paw Authors. All rights reserved.
// This source code is licensed under the MIT License, which can be found in
// LICENSE.md. See AUTHORS.md for a list of contributor names.
//
// lower_hir.c: Translation from the high-level intermediate representation
//     (HIR) to the mid-level IR (MIR)
//
// MIR is a control-flow graph (CFG) of basic blocks.

#include "analysis.h"
#include "eval.h"
#include "match.h"

#include "compiler/error.h"
#include "hir/hir.h"
#include "ir/type.h"
#include "mir/mir.h"
#include "sema/impl.h"
#include "sema/resolver.h"
#include "sema/solve.h"
#include "sema/unify.h"

#include <math.h>

#define LOWERING_ERROR(L_, Kind_, ...) THROW_ERROR((L_)->C, \
        Kind_, .modname = (L_)->pm->name, __VA_ARGS__)
#define NODE_SPAN(Node_) ((Node_)->hdr.span)

#define TODO (struct SourceSpan){0}

struct GlobalInfo {
    struct Str const *name;
    struct IrConst *value;
    struct IrType *type;
    int modno;
    int index;
};

struct MatchResult {
    BindingList *bindings;
    MirBlock b;
};

struct MatchState {
    struct VarPlaces *places;
    struct MatchResults *results;
    struct MatchState *outer;
    struct MatchVars *vars;
    paw_Bool needs_deref;
};

struct FunctionState {
    struct FunctionState *outer;
    struct MirConstantDataList *constants;
    struct MirRegisterDataList *registers;
    struct MirUpvalueList *upvalues;
    struct LocalMap *mapping;
    struct LabelList *labels;
    struct VarStack *stack;
    struct MatchState *ms;
    struct BlockState *bs;
    struct LowerHir *L;
    struct Compiler *C;
    struct Mir *mir;
    IrTypeList *params;
    IrType *result;
    MirBlock current;
    MirBlock exit;
    struct MirPlace ret;
    int nlocals;
    int level;
};

struct ConstantContext {
    struct ConstantContext *outer;
    DeclId did;
};

struct LocalVar {
    struct FunctionState *fs;
    struct MirPlace r;
    struct Str const *name;
    int depth;
    int index;
};

struct BlockState {
    struct BlockState *outer;
    struct SourceSpan span;
    int depth;
    int label0;
    int nvars;
    paw_Bool has_upvalue : 1;
    paw_Bool is_loop : 1;
};

struct Label {
    int nvars;
    MirBlock from;
    enum JumpKind kind : 7;
};

struct LowerHir {
    struct Allocator a;
    struct HirVisitor *V;
    struct Compiler *C;
    struct Pool *pool;
    struct Hir *hir;
    paw_Env *P;

    struct HirModule *pm;
    struct ConstantContext *cctx;
    struct FunctionState *fs;
    struct LabelList *labels;
    struct VarStack *stack;
    struct {
        struct GlobalMap *mapping;
        struct GlobalList *values;
    } globals;
};

static paw_Uint var_hash(struct MatchVar v)
{
    return (paw_Uint)v.id;
}

static paw_Bool var_equals(struct MatchVar a, struct MatchVar b)
{
    return a.id == b.id;
}

static paw_Uint type_hash(IrType *t)
{
    return ir_type_hash(t);
}

static paw_Bool type_equals(IrType *a, IrType *b)
{
    return ir_type_equals(a, b);
}

struct PlaceInfo {
    struct MirPlace place;
    paw_Bool needs_deref;
};

DEFINE_LIST(VarStack, struct LocalVar)
DEFINE_LIST(LabelList, struct Label)
DEFINE_MAP(LocalMap, P_ID_HASH, P_ID_EQUALS, NodeId, MirRegister)
DEFINE_MAP(GlobalMap, P_ID_HASH, P_ID_EQUALS, DeclId, int)
DEFINE_MAP(VarPlaces, var_hash, var_equals, struct MatchVar, struct PlaceInfo)
DEFINE_MAP(MatchResults, P_ID_HASH, P_ID_EQUALS, NodeId, struct MatchResult)
DEFINE_LIST(GlobalList, struct GlobalInfo)

static struct Str const *get_modname(struct FunctionState *fs)
{
    return ModuleInfo_get(fs->C->modinfo, fs->mir->modno).name;
}

static enum BuiltinKind builtin_kind(struct LowerHir *L, IrType *type)
{
    return pawP_type2code(L->C, type);
}

static void postprocess(struct Mir *mir)
{
    // put basic blocks in reverse postorder
    mir_renumber_basic_blocks(mir);

    // make sure all locals are initialized before they are used
    pawA_validate(mir);
}

static void enter_constant_ctx(struct LowerHir *L, struct ConstantContext *cctx, struct HirConstDecl *d)
{
    struct ConstantContext *cursor = L->cctx;
    while (cursor != NULL) {
        if (d->did.value == cursor->did.value)
            LOWERING_ERROR(L, GlobalConstantCycle,
                    .name = d->ident.name,
                    .span = d->span);
        cursor = cursor->outer;
    }
    *cctx = (struct ConstantContext){
        .outer = L->cctx,
        .did = d->did,
    };
    L->cctx = cctx;
}

static void leave_constant_ctx(struct LowerHir *L)
{
    paw_assert(L->cctx != NULL);
    L->cctx = L->cctx->outer;
}

static void enter_match(struct FunctionState *fs, struct MatchState *ms)
{
    *ms = (struct MatchState){
        .results = MatchResults_new(ALLOCATOR_OF(fs->L)),
        .places = VarPlaces_new(ALLOCATOR_OF(fs->L)),
        .vars = MatchVars_new(ALLOCATOR_OF(fs->L)),
        .needs_deref = PAW_FALSE,
        .outer = fs->ms,
    };
    fs->ms = ms;
}

static void leave_match(struct FunctionState *fs)
{
    VarPlaces_delete(fs->ms->places);
    fs->ms = fs->ms->outer;
}

static IrType *get_builtin_type(struct LowerHir *L, enum BuiltinKind kind)
{
    return pawP_builtin_type(L->C, kind);
}

static IrType *get_type(struct LowerHir *L, NodeId id)
{
    return ir_get_type(L->C, id);
}

static IrType *type_of(struct LowerHir *L, struct HirType *type)
{
    return get_type(L, type->hdr.id);
}

static paw_Bool is_scalar_type(struct FunctionState *fs, IrType *type)
{
    return IS_SCALAR_TYPE(builtin_kind(fs->L, type));
}

static struct MirPlace alloc_local(struct FunctionState *fs, struct HirIdent ident, NodeId id, IrType *type);
static struct MirPlace lower_rvalue(struct HirVisitor *V, struct HirExpr *expr);
static struct MirPlace lower_lvalue(struct HirVisitor *V, struct HirExpr *expr);
static struct MirPlace lower_path_expr(struct HirVisitor *V, struct HirPathExpr *e);

static struct MirPlace addr_of(struct FunctionState *fs, struct SourceSpan span, struct MirPlace place, enum IrMutability mut);
static struct MirPlace new_register(struct FunctionState *fs, IrType *type);
static struct MirInstruction *add_instruction(struct FunctionState *fs, struct MirInstruction *instr);

#define NEW_INSTR(Fs_, Kind_, ...) add_instruction(Fs_, mir_new_##Kind_((Fs_)->mir, __VA_ARGS__))

static struct MirPlace load_from(struct FunctionState *fs, struct SourceSpan span, struct MirPlace pointer)
{
    IrType *pointer_type = mir_place_type(fs->mir, pointer);
    paw_assert(IrIsPtr(pointer_type));

    struct MirPlace const output = new_register(fs, ir_deref(pointer_type));
    NEW_INSTR(fs, load, span, pointer, output);
    return output;
}

static void store_to(struct FunctionState *fs, struct SourceSpan span, struct MirPlace value, struct MirPlace pointer)
{
    IrType *pointer_type = mir_place_type(fs->mir, pointer);
    paw_assert(IrIsPtr(pointer_type));

    NEW_INSTR(fs, store, span, value, pointer);
}

static void move_to(struct FunctionState *fs, struct SourceSpan span, struct MirPlace from, struct MirPlace to)
{
    NEW_INSTR(fs, move, span, to, from);
}

static paw_Bool is_lvalue_expr(struct FunctionState *fs, struct HirExpr *expr)
{
    if (HirIsSelector(expr) || HirIsIndex(expr))
        return PAW_TRUE;
    if (!HirIsPathExpr(expr))
        return PAW_FALSE;
    struct HirPath const path = HirGetPathExpr(expr)->path;
    return path.kind == HIR_PATH_LOCAL
        || path.kind == HIR_PATH_UPVALUE;
}

static struct MirPlace discharge_to_local(struct FunctionState *fs, struct MirPlace place, IrType *type);

static struct MirPlace self_arg(struct FunctionState *fs, struct HirExpr *expr, IrType *param_type)
{
    struct HirVisitor *V = fs->L->V;
    struct IrAdjustments ads = ir_adjustments_for(fs->C, expr->hdr.id);

    struct MirPlace arg;
    if (is_lvalue_expr(fs, expr)) {
        arg = lower_lvalue(V, expr);
        ++ads.num_derefs;
    } else {
        arg = lower_rvalue(V, expr);
    }

    if (ads.num_derefs > 0 && ads.has_ref) {
        ads.has_ref = PAW_FALSE;
        --ads.num_derefs;
    }

    for (int i = 0; i < ads.num_derefs; ++i)
        arg = load_from(fs, NODE_SPAN(expr), arg);

    if (ads.has_ref)
        arg = discharge_to_local(fs, arg, NULL);
//TODO        arg = addr_of(fs, NODE_SPAN(expr), arg, ads.ref_mut);
    return arg;
}

static struct MirBlockDataList *bb_list(struct FunctionState *fs)
{
    paw_assert(fs->mir->blocks != NULL);
    return fs->mir->blocks;
}

static struct MirBlockData *get_bb(struct FunctionState *fs, MirBlock bb)
{
    return MirBlockDataList_get(bb_list(fs), bb.value);
}

static MirBlock current_bb(struct FunctionState *fs)
{
    paw_assert(bb_list(fs)->count > 0);
    return fs->current;
}

static struct MirBlockData *current_bb_data(struct FunctionState *fs)
{
    paw_assert(bb_list(fs)->count > 0);
    return MirBlockDataList_get(bb_list(fs), current_bb(fs).value);
}

static MirBlock const *get_successors(struct FunctionState *fs)
{
    return current_bb_data(fs)->successors->data;
}

static MirBlock get_last_successor(struct FunctionState *fs)
{
    return LIST_LAST(current_bb_data(fs)->successors);
}

static IrType *new_ptr(struct FunctionState *fs, IrType *type, enum IrMutability mut)
{
    return ir_new_ptr(fs->C, type, mut);
}

static MirConstant new_discriminant(struct FunctionState *fs, paw_Uint64 value)
{
    return mir_kcache_add_value(fs->mir, fs->mir->kcache, (IrValue){.u64 = value}, ir_new_int(fs->C, IR_UINT64));
}

static struct MirPlace discharge_const(struct FunctionState *fs, struct SourceSpan span, MirConstant k)
{
    IrType *type = mir_const_data(fs->mir, k)->type;
    struct MirPlace const output = new_register(fs, type);
    NEW_INSTR(fs, get_constant, span, k, output);
    return output;
}

static MirConstant new_const_value(struct FunctionState *fs, union IrValue value, IrType *type)
{
    return mir_kcache_add_value(fs->mir, fs->mir->kcache, value, type);
}

static struct MirPlace discharge_value(struct FunctionState *fs, struct SourceSpan span, IrValue value, IrType *type)
{
    return discharge_const(fs, span,
            new_const_value(fs, value, type));
}

static struct MirPlace discharge_const_bool(struct FunctionState *fs, struct SourceSpan span, paw_Bool b)
{
    return discharge_const(fs, span,
            new_const_value(fs, (union IrValue){.b = b}, ir_new_bool(fs->C)));
}

static struct MirPlace discharge_const_char(struct FunctionState *fs, struct SourceSpan span, paw_Char c)
{
    return discharge_const(fs, span,
            new_const_value(fs, (union IrValue){.c = c}, ir_new_char(fs->C)));
}

static struct MirPlace discharge_const_int(struct FunctionState *fs, struct SourceSpan span, paw_Int64 i, enum IrIntKind kind)
{
    union Bound {
        paw_Int64 i;
        paw_Uint64 u;
    };

    struct IntInfo {
        paw_Bool is_signed;
        union Bound min;
        union Bound max;
        unsigned num_bytes;
    } const INT_INFO[] = {
        [IR_INT8] = {
            .is_signed = PAW_TRUE,
            .min.i = INT8_MIN,
            .max.i = INT8_MAX,
            .num_bytes = sizeof(paw_Int8),
        },
        [IR_INT16] = {
            .is_signed = PAW_TRUE,
            .min.i = INT16_MIN,
            .max.i = INT16_MAX,
            .num_bytes = sizeof(paw_Int16),
        },
        [IR_INT32] = {
            .is_signed = PAW_TRUE,
            .min.i = INT32_MIN,
            .max.i = INT32_MAX,
            .num_bytes = sizeof(paw_Int32),
        },
        [IR_INT64] = {
            .is_signed = PAW_TRUE,
            .min.i = INT64_MIN,
            .max.i = INT64_MAX,
            .num_bytes = sizeof(paw_Int64),
        },
        [IR_ISIZE] = {
            .is_signed = PAW_TRUE,
            // TODO: query LLVM target  for target platform
            .min.i = INT64_MIN,
            .max.i = INT64_MAX,
            .num_bytes = sizeof(paw_Int64),
        },
        [IR_UINT8] = {
            .max.u = UINT8_MAX,
            .num_bytes = sizeof(paw_Uint8),
        },
        [IR_UINT16] = {
            .max.u = UINT16_MAX,
            .num_bytes = sizeof(paw_Uint16),
        },
        [IR_UINT32] = {
            .max.u = UINT32_MAX,
            .num_bytes = sizeof(paw_Uint32),
        },
        [IR_UINT64] = {
            .max.u = UINT64_MAX,
            .num_bytes = sizeof(paw_Uint64),
        },
        [IR_USIZE] = {
            .max.u = UINT64_MAX,
            .num_bytes = sizeof(paw_Uint64),
        },
    };

    struct IntInfo const info = INT_INFO[kind];
    IrValue const value = {.i64 = i};

    if (info.num_bytes < sizeof(paw_Uint64)) {
        if (info.is_signed) {
            if (value.i64 < info.min.i || info.max.i < value.i64)
                LOWERING_ERROR(fs->L, IntegerOutOfRange,
                        .uint64 = value.u64,
                        .span = span);
        } else if (info.max.u < value.u64) {
            LOWERING_ERROR(fs->L, IntegerOutOfRange,
                    .uint64 = value.u64,
                    .span = span);
        }
    }

    return discharge_const(fs, span,
            new_const_value(fs, value, ir_new_int(fs->C, kind)));
}

static struct MirPlace discharge_const_float(struct FunctionState *fs, struct SourceSpan span, paw_Float64 f, enum IrFloatKind kind)
{
    return discharge_const(fs, span,
            new_const_value(fs, (union IrValue){.f64 = f}, ir_new_float(fs->C, kind)));
}

static struct MirPlace discharge_const_str(struct FunctionState *fs, struct SourceSpan span, struct Str const *s)
{
    return discharge_const(fs, span,
            new_const_value(fs, (union IrValue){.s = s}, new_ptr(fs, ir_new_string(fs->C), IR_IMMUTABLE)));
}

static struct MirPlace new_named_register(struct FunctionState *fs, struct Str const *name, IrType *type, struct SourceSpan span)
{
    paw_assert(type != NULL);
    int const id = fs->mir->registers->count;
    MirRegisterDataList_push(fs->mir->registers,
        (struct MirRegisterData){
            .is_captured = PAW_FALSE,
            .type = type,
            .name = name,
            .span = span,
        });
    return (struct MirPlace){
        .kind = MIR_PLACE_REGISTER,
        .span = span,
        .r.value = id,
    };
}

// Allocate virtual registers for a value of the given "type"
// Populates a description of the value's memory layout, and returns the lowest-numbered
// virtual register. Registers allocated in each invocation of this function are contiguous.
static struct MirPlace new_register(struct FunctionState *fs, IrType *type)
{
    paw_assert(type != NULL);
    int const id = fs->mir->registers->count;
    MirRegisterDataList_push(fs->mir->registers,
        (struct MirRegisterData){
            .type = type,
        });
    return (struct MirPlace){
        .kind = MIR_PLACE_REGISTER,
        .r = MIR_REG(id),
    };
}

static struct MirPlace discharge_const_register(struct FunctionState *fs, enum BuiltinKind kind)
{
    return new_register(fs, get_builtin_type(fs->L, kind));
}

static void add_edge(struct FunctionState *fs, MirBlock from, MirBlock to)
{
    struct MirBlockData const *source = get_bb(fs, from);
    struct MirBlockData const *target = get_bb(fs, to);
    MirBlockList_push(source->successors, to);
    MirBlockList_push(target->predecessors, from);
}

static struct MirInstruction *add_instruction(struct FunctionState *fs, struct MirInstruction *instr)
{
    struct MirBlockData const *block = current_bb_data(fs);
    MirInstructionList_push(block->instructions, instr);
    return instr;
}

static struct MirPlace set_local(struct FunctionState *fs, struct HirIdent ident, NodeId id, struct MirPlace place)
{
    LocalMap_insert(fs->mapping, id, place.r);
    VarStack_push(fs->stack, (struct LocalVar){
        .index = fs->nlocals,
        .depth = fs->bs->depth,
        .name = ident.name,
        .r = place,
        .fs = fs,
    });
    ++fs->nlocals;
    return place;
}

static struct MirPlace alloc_local(struct FunctionState *fs, struct HirIdent ident, NodeId id, IrType *type)
{
    paw_assert(type != NULL);
    int const index = fs->mir->registers->count;
    MirLocalDataList_push(fs->mir->locals,
        (struct MirLocalData){
            .is_captured = PAW_FALSE,
            .type = type,
            .name = ident.name,
            .span = ident.span,
        });
    MirRegisterDataList_push(fs->mir->registers,
        (struct MirRegisterData){
            .is_captured = PAW_FALSE,
            .type = new_ptr(fs, type, IR_MUTABLE),
            .name = ident.name,
            .span = ident.span,
        });
    struct MirPlace const output = {
        .kind = MIR_PLACE_REGISTER,
        .span = ident.span,
        .r.value = index,
    };

    {
        // add 'AllocLocal' instruction at the end of the entry basic block (before the terminator)
        MirInstruction *alloc = mir_new_alloc_local(fs->mir, ident.span, ident.name, output);
        struct MirBlockData const *entry = MirBlockDataList_first(fs->mir->blocks);
        if (MirInstructionList_len(entry->instructions) > 0) {
            MirInstruction *term = MirInstructionList_last(entry->instructions);
            MirInstructionList_pop(entry->instructions);
            MirInstructionList_push(entry->instructions, alloc);
            MirInstructionList_push(entry->instructions, term);
        } else {
            MirInstructionList_push(entry->instructions, alloc);
        }
    }

    return set_local(fs, ident, id, output);
//TODO    struct MirPlace const output = new_named_register(fs, ident.name, new_ptr(fs, type, IR_MUTABLE), ident.span);
//TODO    return set_local(fs, ident, id, output);
}

//TODO static struct MirPlace set_anon_local(struct FunctionState *fs, struct SourceSpan span, struct MirPlace place)
//TODO {
//TODO     return set_local(fs,
//TODO             (struct HirIdent){
//TODO                 .name = pawP_format_string(fs->C, "(local%d)", fs->nlocals),
//TODO                 .span = span,
//TODO             }, INVALID_NODE_ID, place);
//TODO }

static struct MirPlace alloc_anon_local(struct FunctionState *fs, struct SourceSpan span, IrType *type)
{
    return alloc_local(fs,
            (struct HirIdent){
                .name = pawP_format_string(fs->C, "(local%d)", fs->nlocals),
                .span = span,
            }, INVALID_NODE_ID, type);
}

static struct MirPlace discharge_to_local(struct FunctionState *fs, struct MirPlace place, IrType *type)
{
    if (type == NULL) type = mir_place_type(fs->mir, place);
    struct MirPlace const local = alloc_anon_local(fs, place.span, type);
    store_to(fs, place.span, place, local);
    return local;
}

static struct MirPlace addr_of(struct FunctionState *fs, struct SourceSpan span, struct MirPlace place, enum IrMutability mut)
{
    IrType *type = mir_place_type(fs->mir, place);
    if (place.kind == MIR_PLACE_CONSTANT)
        // spill rvalues to memory so we have an address to use
        place = discharge_to_local(fs, place, type);
    struct MirPlace const addr = new_register(fs, new_ptr(fs, type, mut));
    NEW_INSTR(fs, addr_of, place.span, place, addr);
    return addr;
}

static struct MirInstruction *terminate_unreachable(struct FunctionState *fs, struct SourceSpan span)
{
    return NEW_INSTR(fs, unreachable, span);
}

static struct MirInstruction *terminate_goto(struct FunctionState *fs, struct SourceSpan span)
{
    return NEW_INSTR(fs, goto, span);
}

static void set_goto_edge(struct FunctionState *fs, struct SourceSpan span, MirBlock to)
{
    add_edge(fs, current_bb(fs), to);
    terminate_goto(fs, span);
}

static void set_current_bb(struct FunctionState *fs, MirBlock b)
{
    fs->current = b;
}

static MirBlock new_bb(struct FunctionState *fs)
{
    int const id = bb_list(fs)->count;
    struct MirBlockData *bb = mir_new_block(fs->mir);
    MirBlockDataList_push(bb_list(fs), bb);
    return MIR_BB(id);
}

static void add_label(struct FunctionState *fs, struct SourceSpan span, enum JumpKind kind)
{
    terminate_goto(fs, span);

    LabelList_push(fs->labels, (struct Label){
        .nvars = fs->nlocals,
        .from = current_bb(fs),
        .kind = kind,
    });
}

static void adjust_labels(struct FunctionState *fs, struct BlockState *bs)
{
    struct LabelList *ll = fs->labels;
    for (int i = bs->label0; i < ll->count; ++i) {
        struct Label *lb = &LIST_AT(ll, i);
        lb->nvars = bs->nvars;
    }
}

static void remove_label(struct LabelList *ll, int index)
{
    LabelList_swap_remove(ll, index);
}

static void adjust_from(struct FunctionState *fs, enum JumpKind kind)
{
    struct BlockState *bs = fs->bs;
    struct LabelList *ll = fs->labels;
    for (int i = bs->label0; i < ll->count;) {
        struct Label lb = LabelList_get(ll, i);
        if (lb.kind == kind) {
            add_edge(fs, lb.from, current_bb(fs));
            remove_label(ll, i);
        } else {
            ++i;
        }
    }
}

static void adjust_to(struct FunctionState *fs, enum JumpKind kind, MirBlock to)
{
    struct BlockState *bs = fs->bs;
    struct LabelList *ll = fs->labels;
    for (int i = bs->label0; i < ll->count;) {
        struct Label lb = LabelList_get(ll, i);
        if (lb.kind == kind) {
            add_edge(fs, lb.from, to);
            remove_label(ll, i);
        } else {
            ++i;
        }
    }
}

static enum BuiltinKind kind_of_builtin(struct LowerHir *L, struct HirExpr *expr)
{
    IrType *type = GET_NODE_TYPE(L->C, expr);
    return builtin_kind(L, type);
}

static void drop_if_necessary(struct FunctionState *fs, struct MirPlace p, IrType *type)
{
    if (ir_needs_drop(fs->C, type))
        NEW_INSTR(fs, drop, p.span, p);
}

static void drop_locals(struct FunctionState *fs, struct BlockState *bs)
{
    for (int i = fs->nlocals - 1; i >= bs->nvars; --i) {
        if (i == 0) break; // never drop return value
        struct LocalVar const var = VarStack_get(fs->stack, fs->level + i);
        paw_assert(var.depth == bs->depth);
        // TODO: if local not 'mut', move to mutable anon local first?
        struct MirLocalData const local = MirLocalDataList_get(fs->mir->locals, var.index);
        drop_if_necessary(fs, var.r, local.type);
    }
}

static void enter_block(struct FunctionState *fs, struct BlockState *bs, struct SourceSpan span, paw_Bool is_loop)
{
    *bs = (struct BlockState){
        .depth = fs->bs == NULL ? 0 : fs->bs->depth + 1,
        .label0 = fs->labels->count,
        .nvars = fs->nlocals,
        .is_loop = is_loop,
        .outer = fs->bs,
        .span = span,
    };
    fs->bs = bs;
}

static void leave_block(struct FunctionState *fs)
{
    struct BlockState *bs = fs->bs;
    drop_locals(fs, bs);
    if (bs->is_loop)
        adjust_from(fs, JUMP_BREAK);
    if (bs->outer != NULL)
        adjust_labels(fs, bs);

    fs->stack->count = fs->level + bs->nvars;
    fs->nlocals = bs->nvars;
    fs->bs = bs->outer;
}

static struct MirPlace unit_literal(struct FunctionState *fs, struct SourceSpan span)
{
    MirConstant const k = new_const_value(fs, (union IrValue){0}, ir_new_unit(fs->C));
    return discharge_const(fs, span, k);
}

static struct MirPlace never_place(struct FunctionState *fs, struct SourceSpan span)
{
    return new_register(fs, ir_new_never(fs->C));
}

struct MirInstruction *terminate_return(struct FunctionState *fs, struct SourceSpan span, struct MirPlace value)
{
    store_to(fs, span, value, fs->ret);
//TODO    move_to(fs, span, value, fs->ret);
    add_edge(fs, fs->current, fs->exit);
    return terminate_goto(fs, span);
}

struct MirInstruction *terminate_branch(struct FunctionState *fs, struct SourceSpan span, struct MirPlace cond)
{
    return NEW_INSTR(fs, branch, span, cond);
}

struct MirInstruction *terminate_switch(struct FunctionState *fs, struct SourceSpan span, struct MirPlace discr, struct MirSwitchArmList *arms, paw_Bool has_otherwise)
{
    return NEW_INSTR(fs, switch, span, discr, arms, has_otherwise);
}

static MirBlock enter_function(struct LowerHir *L, struct FunctionState *fs, struct BlockState *bs, struct Mir *mir)
{
    struct IrFnPtr const *fn = IrGetFnPtr(IR_GET_FN(L->C, mir->type));
    *fs = (struct FunctionState){
        .result = fn->result,
        .registers = mir->registers,
        .level = L->stack->count,
        .mapping = LocalMap_new(ALLOCATOR_OF(L)),
        .labels = L->labels,
        .stack = L->stack,
        .outer = L->fs,
        .mir = mir,
        .C = L->C,
        .L = L,
    };
    L->fs = fs;

    enter_block(fs, bs, mir->span, PAW_FALSE);
    MirBlock const entry = new_bb(fs);
    set_current_bb(fs, entry);
    struct MirBlockData const *bb = get_bb(fs, entry);
    MirBlockList_push(bb->predecessors, MIR_INVALID_BB);

    struct HirIdent const ident = {
        .name = SCAN_STR(L->C, PRIVATE("return")),
        .span = mir->span,
    };
    fs->ret = alloc_local(fs, ident, INVALID_NODE_ID, fn->result);
    paw_assert(fs->ret.r.value == 0);
    fs->exit = new_bb(fs);
    return entry;
}

static void leave_function(struct LowerHir *L)
{
    struct FunctionState *fs = L->fs;
    struct Mir *mir = fs->mir;

    set_current_bb(fs, fs->exit);
    drop_locals(fs, fs->bs);
    NEW_INSTR(fs, return, mir->span);

    fs->stack->count = fs->level;
    L->fs = fs->outer;
}

#define LOWER_BLOCK(L, b) lower_rvalue((L)->V, HIR_CAST_EXPR(b))

static IrType *auto_deref_full(IrType *type)
{
    while (IrIsPtr(type))
        type = ir_deref(type);
    return type;
}

static struct MirPlace auto_deref_object(struct FunctionState *fs, struct MirPlace place)
{
    if (IrIsPtr(mir_place_type(fs->mir, place))) {
        for (;;) {
            struct IrPtr const *p = IrGetPtr(
                    mir_place_type(fs->mir, place));
            if (!IrIsPtr(p->pointee)) break;
            place = load_from(fs, place.span, place);
        }
    }
    if (!IrIsPtr(mir_place_type(fs->mir, place))) {
        return discharge_to_local(fs, place, NULL);
//TODO        place = addr_of(fs, place.span, place, IR_MUTABLE); // TODO
    }
    return place;
}

static struct MirPlace select_field(struct FunctionState *fs, struct MirPlace object, int field, int discr, IrType *result)
{
    IrType *object_type = mir_place_type(fs->mir, object);
    enum IrMutability const mut = IrGetPtr(object_type)->mut;
//TODO    enum IrMutability const mut = IrIsPtr(object_type)
//TODO        ? IrGetPtr(object_type)->mut : IR_IMMUTABLE;

    struct MirPlace const output = new_register(fs, new_ptr(fs, result, mut));
    object = auto_deref_object(fs, object);
    NEW_INSTR(fs, struct_gep, object.span, output, object, field, discr);
    return output;
}

static struct MirPlace lower_selector(struct HirVisitor *V, struct HirSelector *e)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    struct MirPlace const target = lower_lvalue(V, e->target);
    return select_field(fs, target, e->index, 0, get_type(L, e->id));
}

// Lower a HIR index expression to its MIR representation
// Given a target expression "target" of type "Target", and an index expression
// "index" of type "Idx", where the result "target[index]" has type "Elem", this
// function performs the following transformation:
//     before: Index(target, index)
//     after:  Call(<Target as Index<Idx>>::index, target, index)
//
static struct MirPlace lower_index(struct HirVisitor *V, struct HirIndex *e)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    struct MirPlace target = self_arg(fs, e->target, NULL);
    struct MirPlace const index = lower_rvalue(V, e->index);
    IrType *target_type = mir_place_type(fs->mir, target);
    IrType *raw_target_type = auto_deref_full(target_type);

    // Determine the concrete type of the "Index::index" method that will
    // be used to represent this indexing operation.
    struct MethodSelection const *selection = MethodSelectionMap_get(L->C->method_selections, e->id);
    IrType *fn_type = selection->method;
    struct IrPtr const *receiver = IrGetPtr(IrTypeList_first(
            IrGetFnPtr(IR_SIGNATURE_FN(L->C, fn_type))->params));

    IrType *result_type = new_ptr(fs, get_type(L, e->id), IR_IMMUTABLE);
    struct MirPlace const result = new_register(fs, result_type);

    struct MirPlace const fn = new_register(fs, fn_type);
    NEW_INSTR(fs, global, e->span, fn);

    MirPlaceList *args = MirPlaceList_new(ALLOCATOR_OF(fs->mir));
    MirPlaceList_push(args, target);
    MirPlaceList_push(args, index);

    NEW_INSTR(fs, call, e->span, fn, args, result);
    return result;
}

static paw_Bool visit_param_decl(struct HirVisitor *V, struct HirParamDecl *d)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    IrType *type = get_type(L, d->id);
    fs->mir->is_method |= d->is_self;
    alloc_local(L->fs, d->ident, d->id, type);
    return PAW_FALSE;
}

static paw_Bool visit_let_stmt(struct HirVisitor *V, struct HirLetStmt *s)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    IrType *type = get_type(L, s->pat->hdr.id);
    struct HirBindingPat const *p = HirGetBindingPat(s->pat);

    if (s->init != NULL) {
        struct MirPlace const init = lower_rvalue(V, s->init);
        struct MirPlace const local = alloc_local(fs, p->ident, p->id, type);
        store_to(fs, p->span, init, local);
//TODO        move_to(fs, p->span, init, local);
    } else {
        // create an uninitialized virtual register to hold the variable
        alloc_local(fs, p->ident, p->id, type);
    }
    return PAW_FALSE;
}

static struct MirPlace construct_aggregate(struct HirVisitor *V, struct SourceSpan span, IrType *type, MirPlaceList *fields, int discr)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    struct MirPlace const temp = alloc_anon_local(fs, span, type);
    struct MirPlace const output = new_register(fs, type);
    NEW_INSTR(fs, aggregate, span, fields, temp, output, discr);
    return output;
}

static struct MirPlace lower_tuple_lit(struct HirVisitor *V, struct HirLiteralExpr *e)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    int index;
    struct HirExpr *const *pexpr;
    MirPlaceList *elems = MirPlaceList_new(ALLOCATOR_OF(fs->mir));
    LIST_ENUMERATE (e->tuple.elems, index, pexpr) {
        IrType *elem_type = GET_NODE_TYPE(fs->C, *pexpr);
        struct MirPlace const elem = lower_rvalue(V, *pexpr);
        MirPlaceList_push(elems, elem);
//TODO        struct MirPlace const expr = lower_rvalue(V, *pexpr);
//TODO        struct MirPlace const elem = new_register(fs, elem_type);
//TODO        move_to(fs, expr.span, expr, elem);
//TODO        MirPlaceList_push(elems, elem);
    }

//TODO    struct MirPlace const output = new_register(fs, get_type(L, e->id));
//TODO    NEW_INSTR(fs, aggregate, e->span, elems, output, 0);
//TODO
//TODO    return output;

    return construct_aggregate(V, e->span, get_type(L, e->id), elems, 0);
}

static struct MirPlace lower_composite_lit(struct HirVisitor *V, struct HirLiteralExpr *e)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    MirPlaceList *fields = MirPlaceList_new(ALLOCATOR_OF(fs->mir));
    MirPlaceList_reserve(fields, e->composite.items->count);
    {
        struct HirExpr *const *pexpr;
        LIST_FOREACH (e->composite.items, pexpr) {
            IrType *elem_type = GET_NODE_TYPE(fs->C, *pexpr);
            struct HirFieldExpr const *e = HirGetFieldExpr(*pexpr);
            struct MirPlace const field = lower_rvalue(V, e->value);
            MirPlaceList_push(fields, field);
//TODO            struct MirPlace const expr = lower_rvalue(V, e->value);
//TODO            struct MirPlace const field = new_register(fs, elem_type);
//TODO            move_to(fs, expr.span, expr, field);
//TODO            MirPlaceList_push(fields, field);
        }
    }

//TODO    struct MirPlace const output = new_register(fs, get_type(L, e->id));
//TODO    NEW_INSTR(fs, aggregate, e->span, fields, output, 0);
//TODO
//TODO    return output;

    return construct_aggregate(V, e->span, get_type(L, e->id), fields, 0);
}

static struct MirPlace lower_array_lit(struct HirVisitor *V, struct HirLiteralExpr *e)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;
    IrType *array_type = get_type(L, e->id);
    IrType *elem_type = IrGetArray(array_type)->type;

    MirPlaceList *elems = MirPlaceList_new(ALLOCATOR_OF(fs->mir));
    MirPlaceList_reserve(elems, e->array.elems->count);
    LIST_XFOREACH (e->array.elems, struct HirExpr *const, p) {
        struct MirPlace const elem = lower_rvalue(V, *p);
        MirPlaceList_push(elems, elem);
//TODO        struct MirPlace const expr = lower_rvalue(V, *p);
//TODO        struct MirPlace const elem = new_register(fs, elem_type);
//TODO        move_to(fs, expr.span, expr, elem);
//TODO        MirPlaceList_push(elems, elem);
    }

    struct MirPlace const output = new_register(fs, array_type);
    NEW_INSTR(fs, array, e->span, elems, output);
    return output;
}

static struct MirPlace lower_literal_expr(struct HirVisitor *V, struct HirLiteralExpr *e)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    switch (e->lit_kind) {
        case HIR_LIT_BOOL:
            return discharge_const_bool(fs, e->span, e->b);
        case HIR_LIT_CHAR:
            return discharge_const_char(fs, e->span, e->c);
        case HIR_LIT_INT: {
            IrType *i = ir_get_type(L->C, e->id);
            return discharge_const_int(fs, e->span, e->i.value, IR_INT_KIND(i));
        }
        case HIR_LIT_FLOAT: {
            IrType *f = ir_get_type(L->C, e->id);
            return discharge_const_float(fs, e->span, e->f.value, IR_FLOAT_KIND(f));
        }
        case HIR_LIT_STR:
            return discharge_const_str(fs, e->span, e->s);
        case HIR_LIT_TUPLE:
            return lower_tuple_lit(V, e);
        case HIR_LIT_COMPOSITE:
            return lower_composite_lit(V, e);
        case HIR_LIT_ARRAY:
            return lower_array_lit(V, e);
    }
}

static struct MirPlace lower_logical_expr(struct HirVisitor *V, struct HirLogicalExpr *e)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;
    MirBlock const before_bb = current_bb(fs);
    MirBlock const test_bb = new_bb(fs);
    MirBlock const lhs_bb = new_bb(fs);
    MirBlock const rhs_bb = new_bb(fs);
    MirBlock const after_bb = new_bb(fs);
    add_edge(fs, before_bb, test_bb);
    terminate_goto(fs, e->span);
    set_current_bb(fs, test_bb);

    struct MirPlace const result = alloc_anon_local(fs, e->span,
            get_builtin_type(L, BUILTIN_BOOL));
//TODO    struct MirPlace const result = new_register(fs,
//TODO            get_builtin_type(L, BUILTIN_BOOL));
    struct MirPlace const first = lower_rvalue(V, e->lhs);
    add_edge(fs, current_bb(fs), e->is_and ? rhs_bb : lhs_bb); // "then" block
    add_edge(fs, current_bb(fs), e->is_and ? lhs_bb : rhs_bb); // "else" block
    terminate_branch(fs, e->span, first);

    set_current_bb(fs, lhs_bb);
    store_to(fs, NODE_SPAN(e->lhs), first, result);
//TODO    move_to(fs, NODE_SPAN(e->lhs), first, result);
    set_goto_edge(fs, e->span, after_bb);

    set_current_bb(fs, rhs_bb);
    struct MirPlace const second = lower_rvalue(V, e->rhs);
    store_to(fs, NODE_SPAN(e->rhs), second, result);
//TODO    move_to(fs, NODE_SPAN(e->rhs), second, result);
    set_goto_edge(fs, e->span, after_bb);

    set_current_bb(fs, after_bb);
    return load_from(fs, e->span, result);
//TODO    return result;
}

static struct MirPlace lower_unit_struct(struct HirVisitor *V, struct HirPathExpr *e)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

//    struct MirPlace const output = new_register(fs, get_type(L, e->id));
//    NEW_INSTR(fs, aggregate, e->span, MirPlaceList_new(ALLOCATOR_OF(fs->mir)), output, 0);
//
//    return output;
    MirPlaceList *fields = MirPlaceList_new(ALLOCATOR_OF(fs->mir));
    return construct_aggregate(V, e->span, get_type(L, e->id), fields, 0);
}

static struct MirPlace lower_simple_variant(struct HirVisitor *V, struct HirPathExpr *e, int discr)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

//TODO    IrType *enum_type = get_type(L, e->id);
    MirPlaceList *fields = MirPlaceList_new(ALLOCATOR_OF(fs->mir));

//TODO    struct MirPlace const output = new_register(fs, enum_type);
//TODO    NEW_INSTR(fs, aggregate, e->span, fields, output, discr);
//TODO
//TODO    return output;

    return construct_aggregate(V, e->span, get_type(L, e->id), fields, discr);
}

// Routine for lowering a global constant
static void lower_global_constant(struct LowerHir *L, struct HirConstDecl *d);

static struct MirPlace lookup_global_constant(struct LowerHir *L, struct HirConstDecl *d)
{
    int const *pid = GlobalMap_get(L->globals.mapping, d->did);
    if (pid != NULL) {
        struct GlobalInfo const info = GlobalList_get(L->globals.values, *pid);
        return discharge_value(L->fs, d->span, info.value->value.value, info.type);
    }
    lower_global_constant(L, d);
    return lookup_global_constant(L, d);
}

static struct MirPlace lower_ascription_expr(struct HirVisitor *V, struct HirAscriptionExpr *e)
{
    return lower_rvalue(V, e->expr);
}

static struct MirPlace get_const_generic_param(struct FunctionState *fs, DeclId did)
{
    int index;
    struct MirConstantData const *k;
    IrType *type = ir_get_def_type(fs->C, did);
    MirConstantDataList *constants = fs->mir->kcache->data;
    LIST_ENUMERATE (constants, index, k) {
        if (k->data->kind == IR_CONST_DECL
                && P_ID_EQUALS(k->data->param.did, did)) {
            return (struct MirPlace){
                .kind = MIR_PLACE_CONSTANT,
                .k = MIR_CONST(index),
            };
        }
    }

    MirConstantDataList_push(constants,
            (struct MirConstantData){
                .data = ir_new_const_decl(fs->C, did),
                .type = type,
            });
    return (struct MirPlace){
        .kind = MIR_PLACE_CONSTANT,
        .k = MIR_CONST(constants->count - 1),
    };
}

static MirRegister get_local(struct FunctionState *fs, NodeId id)
{
    MirRegister const *pr = LocalMap_get(fs->mapping, id);
    paw_assert(pr != NULL);
    return *pr;
}

static struct MirPlace lower_path_expr(struct HirVisitor *V, struct HirPathExpr *e)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    struct HirSegment const last = HirSegments_last(e->path.segments);
    switch (e->path.kind) {
        case HIR_PATH_LOCAL: {
            return (struct MirPlace){
                .kind = MIR_PLACE_REGISTER,
                .r = get_local(fs, last.target.id),
                .span = e->span,
            };
        }
        case HIR_PATH_UPVALUE: {
            return (struct MirPlace){
                .kind = MIR_PLACE_UPVALUE,
                .up = last.target.index,
                .span = e->span,
            };
        }
        case HIR_PATH_ASSOC:
        case HIR_PATH_ITEM: {
            struct MirPlace const output = new_register(fs, get_type(L, e->id));
            struct HirDecl *decl = hir_get_node(L->hir, last.target.id);
            if (HirIsVariantDecl(decl)) {
                struct HirVariantDecl const *v = HirGetVariantDecl(decl);
                struct IrAdtDef const *def = ir_get_adt_def(L->C, v->base_did);
                if (def->is_struct) {
                    return lower_unit_struct(V, e);
                } else {
                    return lower_simple_variant(V, e, v->index);
                }
            } else if (HirIsConstDecl(decl)) {
                return lookup_global_constant(L, HirGetConstDecl(decl));
            } else if (HirIsAdtDecl(decl)) {
                return lower_unit_struct(V, e);
            } else if (HirIsGenericDecl(decl)) {
                return get_const_generic_param(fs, decl->hdr.did);
            } else {
                NEW_INSTR(fs, global, e->span, output);
            }
            return output;
        }
    }
}

static struct MirPlace emit_get_discr(struct FunctionState *fs, struct SourceSpan span, struct MirPlace object)
{
    // NOTE: `getdiscriminant` instruction always returns a value of type `uint64`. The code
    //   generation pass may add an instruction to perform the conversion.
    struct MirPlace const output = new_register(fs, ir_new_int(fs->C, IR_UINT64));
    object = auto_deref_object(fs, object);
    NEW_INSTR(fs, get_discriminant, span, object, output);
    return output;
}

static struct MirPlace emit_get_field(struct FunctionState *fs, struct SourceSpan span, struct MirPlace object, int index, int discr, IrType *field_type)
{
    struct MirPlace const field = select_field(fs, object, index, discr, field_type);
    return load_from(fs, span, field);
}

static struct MirSwitchArmList *allocate_switch_arms(struct FunctionState *fs, MirBlock discr_bb, int count)
{
    struct MirSwitchArmList *arms = MirSwitchArmList_new(ALLOCATOR_OF(fs->mir));
    MirSwitchArmList_reserve(arms, count);
    arms->count = count;

    for (int i = 0; i < count; ++i)
        add_edge(fs, discr_bb, new_bb(fs));

    return arms;
}

static struct MirPlace option_try_error(struct FunctionState *fs, struct SourceSpan span)
{
    MirPlaceList *fields = MirPlaceList_new(ALLOCATOR_OF(fs->mir));
//TODO    struct MirPlace const output = new_register(fs, fs->result);
//TODO    NEW_INSTR(fs, aggregate, span, fields, output, PAW_OPTION_NONE);
//TODO    return output;
    return construct_aggregate(fs->L->V, span, fs->result, fields, PAW_OPTION_NONE);
}

static struct MirPlace result_try_error(struct FunctionState *fs, struct SourceSpan span, struct MirPlace object, NodeId expr_id)
{
    struct MethodSelection const *from_error = MethodSelectionMap_get(fs->C->method_selections, expr_id);
    paw_assert(from_error != NULL);

    IrType *result_type = auto_deref_full(mir_place_type(fs->mir, object));
    IrType *error_type = IrGenericArg_get_type(IrGenericArgs_last(IrGetAdt(result_type)->args));
    IrType *error2_type = IrGenericArg_get_type(IrGenericArgs_last(IrGetAdt(fs->result)->args));
    struct MirPlace const error = select_field(fs, object, 0, PAW_RESULT_ERR, error_type);
    struct MirPlace const error2 = new_register(fs, error2_type);

    struct MirPlace from_fn = new_register(fs, from_error->method);
    NEW_INSTR(fs, global, span, from_fn);

    MirPlaceList *from_args = MirPlaceList_new(ALLOCATOR_OF(fs->mir));
    MirPlaceList_push(from_args, load_from(fs, span, error));
    NEW_INSTR(fs, call, span, from_fn, from_args, error2);

    MirPlaceList *fields = MirPlaceList_new(ALLOCATOR_OF(fs->mir));
    MirPlaceList_push(fields, error2);

//TODO    struct MirPlace const output = new_register(fs, fs->result);
//TODO    NEW_INSTR(fs, aggregate, span, fields, output, PAW_RESULT_ERR);
//TODO
//TODO    return output;

    return construct_aggregate(fs->L->V, span, fs->result, fields, PAW_RESULT_ERR);
}

// Given a try expression `x?`, this function performs the following
// transformation (depending on the type of `x`):
//   (x: Option<T>)?    => match x {Some(t) => t, None => return None}
//   (x: Result<T, E>)? => match x {Ok(t) => t, Err(e) => return From::from(e)}
static struct MirPlace lower_try_expr(struct HirVisitor *V, struct HirTryExpr *e)
{
    _Static_assert(PAW_OPTION_SOME == PAW_RESULT_OK && PAW_OPTION_NONE == PAW_RESULT_ERR,
            "Option and Result discriminants must have the same values for success and failure variants");
    int const EXISTS = PAW_OPTION_SOME;

    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    IrType *target = GET_NODE_TYPE(fs->C, e->target);
    enum BuiltinKind const kind = builtin_kind(L, target);

    struct SourceSpan const expr_span = SourceSpan_from_ref(
            pawSrc_create_ref(L->C, e->span), SPAN_REF_QUESTION_MARK);

    struct MirPlace const object = lower_lvalue(V, e->target);
    struct MirPlace const discr = emit_get_discr(fs, expr_span, object);

    MirBlock const input_bb = current_bb(fs);
    MirBlock const none_bb = new_bb(fs);
    MirBlock const after_bb = new_bb(fs);

    struct MirSwitchArmList *arms = allocate_switch_arms(fs, input_bb, 1);
    terminate_switch(fs, expr_span, discr, arms, PAW_TRUE);
    struct MirSwitchArm *arm = &LIST_FIRST(arms);
    arm->k = new_discriminant(fs, EXISTS);

    set_current_bb(fs, get_last_successor(fs));
    struct MirPlace const value = emit_get_field(fs, expr_span,
            object, 0, EXISTS, get_type(L, e->id));
    set_goto_edge(fs, expr_span, after_bb);

    set_current_bb(fs, none_bb);
    add_edge(fs, input_bb, none_bb);
    struct MirPlace const error = kind == BUILTIN_OPTION
        ? option_try_error(fs, expr_span)
        : result_try_error(fs, expr_span, object, e->id);
    terminate_return(fs, expr_span, error);

    set_current_bb(fs, after_bb);
    return value;
}

static enum MirUnaryOpKind as_mir_unop(enum UnaryOp unop)
{
    switch (unop) {
        case UNARY_NEG:
            return MIR_UNARY_NEG;
        case UNARY_NOT:
            return MIR_UNARY_NOT;
        case UNARY_BITNOT:
            return MIR_UNARY_BITNOT;
        default:
            PAW_UNREACHABLE();
    }
}

static enum MirBinaryOpKind as_mir_binop(enum BinaryOp binop)
{
    switch (binop) {
        case BINARY_EQ:
            return MIR_BINARY_EQ;
        case BINARY_NE:
            return MIR_BINARY_NE;
        case BINARY_LT:
            return MIR_BINARY_LT;
        case BINARY_LE:
            return MIR_BINARY_LE;
        case BINARY_ADD:
            return MIR_BINARY_ADD;
        case BINARY_SUB:
            return MIR_BINARY_SUB;
        case BINARY_MUL:
            return MIR_BINARY_MUL;
        case BINARY_DIV:
            return MIR_BINARY_DIV;
        case BINARY_MOD:
            return MIR_BINARY_MOD;
        case BINARY_BITAND:
            return MIR_BINARY_BITAND;
        case BINARY_BITOR:
            return MIR_BINARY_BITOR;
        case BINARY_BITXOR:
            return MIR_BINARY_BITXOR;
        case BINARY_SHL:
            return MIR_BINARY_SHL;
        case BINARY_SHR:
            return MIR_BINARY_SHR;
        default:
            PAW_UNREACHABLE();
    }
}

// TODO handle address of global/constant
static struct MirPlace lower_addrof_expr(struct HirVisitor *V, struct HirAddrOfExpr *e)
{
    return lower_lvalue(V, e->target);
//TODO    struct LowerHir *L = V->ud;
//TODO    struct FunctionState *fs = L->fs;
//TODO
//TODO    struct MirPlace const input = lower_lvalue(V, e->target);
//TODO    if (HirIsSelector(e->target) || HirIsIndex(e->target))
//TODO        return input;
//TODO    return addr_of(fs, e->span, input, (enum IrMutability)e->mut);
}

static void lower_unop_method(struct FunctionState *fs, struct MirPlace output, struct MirPlace value, IrType *method, struct SourceSpan span)
{
    struct MirPlace const fn = new_register(fs, method);
    NEW_INSTR(fs, global, span, fn);

    MirPlaceList *args = MirPlaceList_new(ALLOCATOR_OF(fs->mir));
    MirPlaceList_push(args, value);

    NEW_INSTR(fs, call, span, fn, args, output);
}

static struct MirPlace lower_unop_expr(struct HirVisitor *V, struct HirUnOpExpr *e)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    IrType *value_type = GET_NODE_TYPE(L->C, e->target);
    struct MirPlace const value = lower_rvalue(V, e->target);
    if (e->op == UNARY_DEREF)
        return load_from(fs, value.span, value);

    enum MirUnaryOpKind const op = as_mir_unop(e->op);
    if (e->op == UNARY_NEG && value.kind == MIR_PLACE_CONSTANT) {
        struct MirConstantData const *kdata = mir_const_data(fs->mir, value.k);
        // NOTE: In the case of `-K`, where `K` is a named constant, the evaluation of the `K`
        //   path should have created an instruction to place the value of the (not yet evaluated)
        //   constant K into a fresh register R, which is used in place of K. This branch is only
        //   hit when a literal is negated.
        paw_assert(kdata->data->kind == IR_CONST_VALUE);
        IrValue const kvalue = kdata->data->value.value;
        IrType *ktype = kdata->data->value.type;

        IrValue koutput;
        switch (mir_fold_unary_op(op, ktype, kvalue, &koutput)) {
            case MIR_FOLD_FOLDED:
                return discharge_value(fs, e->span, koutput, ktype);
            default:
                LOWERING_ERROR(L, ConstantOverflow, e->span);
        }
    }

    struct MirPlace const output = new_register(fs, get_type(L, e->id));
    if (IrIsNever(value_type)) return output;

    struct MethodSelection const *selection = MethodSelectionMap_get(L->C->method_selections, e->id);
    if (selection != NULL) {
        lower_unop_method(fs, output, value, selection->method, e->span);
        return output;
    }

    NEW_INSTR(fs, unary_op, e->span, op, value, output);
    return output;
}

static void new_binary_op(struct FunctionState *fs, struct SourceSpan span, enum BinaryOp op, struct MirPlace lhs, struct MirPlace rhs, struct MirPlace output)
{
    if (op == BINARY_GT || op == BINARY_GE) {
        // convert to smaller set of relational comparisons
        op = op == BINARY_GT ? BINARY_LT : BINARY_LE;
        struct MirPlace const temp = lhs;
        lhs = rhs;
        rhs = temp;
    }

    NEW_INSTR(fs, binary_op, span, as_mir_binop(op), lhs, rhs, output);
}

static void lower_comparison_method(struct FunctionState *fs, struct MirPlace output, struct MirPlace lhs, struct MirPlace rhs, IrType *method, struct SourceSpan span)
{
    struct MirPlace left = auto_deref_object(fs, lhs);
    struct MirPlace right = auto_deref_object(fs, rhs);
//TODO    if (!IrIsPtr(mir_place_type(fs->mir, left)))
//TODO        left = addr_of(fs, span, left, IR_IMMUTABLE);
//TODO    if (!IrIsPtr(mir_place_type(fs->mir, right)))
//TODO        right = addr_of(fs, span, right, IR_IMMUTABLE);

    struct MirPlace const fn = new_register(fs, method);
    NEW_INSTR(fs, global, span, fn);

    MirPlaceList *args = MirPlaceList_new(ALLOCATOR_OF(fs->mir));
    MirPlaceList_push(args, left);
    MirPlaceList_push(args, right);

    NEW_INSTR(fs, call, span, fn, args, output);
}

static void lower_relational_method(struct FunctionState *fs, struct MirPlace output, struct MirPlace lhs, struct MirPlace rhs, paw_Bool x, enum IrOrdering a, enum IrOrdering b, IrType *method, struct SourceSpan span)
{
    struct MirPlace const ordering = new_register(fs, ir_get_ordering_type(fs->C));
    lower_comparison_method(fs, ordering, lhs, rhs, method, span);
    // inject code to transform the output of `<Lhs as Ord<Rhs>>::cmp`, i.e. an instance of the
    // `Ordering` enum, into the boolean output of the desired comparison operation (less than,
    // greater than or equal, etc.)
    struct MirPlace const discr = emit_get_discr(fs, span, ordering);
    struct MirPlace const expected = discharge_const_int(fs, span, x ? a : b, IR_UINT64);
    NEW_INSTR(fs, binary_op, span, MIR_BINARY_EQ, discr, expected, output);
    if (!x) NEW_INSTR(fs, unary_op, span, MIR_UNARY_NOT, output, output);
}

static void lower_arithmetic_method(struct FunctionState *fs, struct MirPlace output, struct MirPlace lhs, struct MirPlace rhs, IrType *method, struct SourceSpan span)
{
    struct MirPlace const fn = new_register(fs, method);
    NEW_INSTR(fs, global, span, fn);

    MirPlaceList *args = MirPlaceList_new(ALLOCATOR_OF(fs->mir));
    MirPlaceList_push(args, lhs);
    MirPlaceList_push(args, rhs);

    NEW_INSTR(fs, call, span, fn, args, output);
}

static struct MirPlace lower_binop_expr(struct HirVisitor *V, struct HirBinOpExpr *e)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    struct MirPlace const output = new_register(fs, get_type(L, e->id));
    IrType *lhs_type = GET_NODE_TYPE(L->C, e->lhs);
    IrType *rhs_type = GET_NODE_TYPE(L->C, e->rhs);
    struct MirPlace const lhs = lower_rvalue(V, e->lhs);
    struct MirPlace const rhs = lower_rvalue(V, e->rhs);
    if (IrIsNever(lhs_type) || IrIsNever(rhs_type))
        return output;

    struct MethodSelection const *selection = MethodSelectionMap_get(L->C->method_selections, e->id);
    if (selection != NULL) {
        switch (e->op) {
            case BINARY_EQ:
            case BINARY_NE:
                lower_comparison_method(fs, output, lhs, rhs, selection->method, e->span);
                if (e->op == BINARY_NE)
                    // implement `a != b` by performing `!(a == b)`
                    NEW_INSTR(fs, unary_op, e->span, MIR_UNARY_NOT, output, output);
                return output;
            case BINARY_LT:
            case BINARY_LE:
                lower_relational_method(fs, output, lhs, rhs, e->op == BINARY_LT,
                        IR_ORDERING_LESS, IR_ORDERING_GREATER, selection->method, e->span);
                break;
            case BINARY_GT:
            case BINARY_GE:
                lower_relational_method(fs, output, lhs, rhs, e->op == BINARY_GT,
                        IR_ORDERING_GREATER, IR_ORDERING_LESS, selection->method, e->span);
                break;
            default:
                paw_assert(e->op != BINARY_AS);
                lower_arithmetic_method(fs, output, lhs, rhs, selection->method, e->span);
                break;
        }
        return output;
    }

    new_binary_op(fs, e->span, e->op, lhs, rhs, output);
    return output;
}

static void lower_function_block(struct LowerHir *L, struct HirExpr *block)
{
    struct FunctionState *fs = L->fs;
    struct MirPlace const result = lower_rvalue(L->V, block);
    terminate_return(fs, fs->mir->span, result);
}

static void visit_params(struct HirVisitor *V, HirDeclList *params)
{
    // allocate a local variable for each function argument
    hir_visit_decl_list(V, params);
}

static DeclId next_did(struct FunctionState *fs)
{
    return pawP_next_decl_id(fs->C, fs->mir->modno);
}

static struct IrFnPtr const *get_fn_type(struct LowerHir *L, IrType *type)
{
    if (!IrIsFnPtr(type))
        type = IR_GET_FN(L->C, type);
    type = normalize_projections(L->C->U, type);
    return IrGetFnPtr(type);
}

static struct MirPlace lower_closure_expr(struct HirVisitor *V, struct HirClosureExpr *e)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *outer = L->fs;
    IrType *type = get_type(L, e->id);

    struct IrFnPtr const *fptr = get_fn_type(L, type);
    struct Mir *result = mir_new(L->C, L->pm->modno, e->span,
            SCAN_STR(L->C, PRIVATE("closure")), e->did, IR_GENERIC_ARGS(type),
            fptr->params, fptr->result, NULL, type, NULL, INVALID_DECL_ID,
            FUNC_CLOSURE, PAW_FALSE, PAW_FALSE);
    BodyMap_insert(L->C->bodies, e->did, result);

    {
        UpvalueList *const *pupvalues = UpvalueTable_get(L->C->upvtab, e->did);
        if (pupvalues != NULL) {
            UpvalueList const *upvalues = *pupvalues;
            IrTypeList *env_fields = IrTypeList_new(ALLOCATOR_OF(L->C));
            IrTypeList_reserve(env_fields, upvalues->count);
            LIST_XFOREACH (upvalues, struct UpvalueInfo const, up) {
                IrType *type = get_type(L, up->id);
                int index = up->index;
                if (up->is_local) {
                    MirRegister const r = get_local(outer, up->id);

                    struct MirRegisterData *rdata = mir_reg_data(outer->mir, r);
                    rdata->is_captured = PAW_TRUE;

                    struct MirPlace const place = mir_get_register(outer->mir, r);
                    NEW_INSTR(outer, capture, TODO, place);

                    index = r.value;
                }
                MirUpvalueList_push(result->upvalues,
                        (struct MirUpvalueInfo){
                            .is_local = up->is_local,
                            .index = index,
                            .type = type,
                        });
                IrTypeList_push(env_fields, type);
            }
            result->env_type = ir_new_tuple(L->C, env_fields);
        }
    }

    {
        struct BlockState bs;
        struct FunctionState fs;
        MirBlock const entry = enter_function(L, &fs, &bs, result);
        MirBlock const first = new_bb(&fs);
        fs.upvalues = result->upvalues;

        visit_params(L->V, e->params);
        terminate_goto(&fs, e->span);
        add_edge(&fs, entry, first);
        set_current_bb(&fs, first);

        if (HirIsBlock(e->expr)) {
            lower_function_block(L, e->expr);
        } else {
            // evaluate and return the expression
            struct MirPlace const result = lower_rvalue(V, e->expr);
            terminate_return(&fs, e->span, result);
        }
        leave_function(L);

        postprocess(result);
    }

    struct MirPlace const output = new_register(L->fs, type);
    NEW_INSTR(outer, closure, e->span, output);
    return output;
}

static struct MirPlace lower_conversion_expr(struct HirVisitor *V, struct HirConversionExpr *e)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    struct MirPlace const target = lower_rvalue(V, e->from);
    IrType *output_type = GET_NODE_TYPE(L->C, e->to);
    struct MirPlace const output = new_register(fs, output_type);
    NEW_INSTR(fs, cast, e->span, target, output);
    return output;
}

static struct MirPlace lower_variant_constructor(struct HirVisitor *V, struct HirCallExpr *e, struct HirVariantDecl *d)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    MirPlaceList *fields = MirPlaceList_new(ALLOCATOR_OF(fs->mir));
    MirPlaceList_reserve(fields, e->args->count);

    struct HirExpr *const *pexpr;
    LIST_FOREACH (e->args, pexpr) {
        IrType *field_type = GET_NODE_TYPE(L->C, *pexpr);
        struct MirPlace const field = lower_rvalue(V, *pexpr);
        MirPlaceList_push(fields, field);
//TODO        struct MirPlace const expr = lower_rvalue(V, *pexpr);
//TODO        struct MirPlace const field = new_register(fs, field_type);
//TODO        move_to(fs, expr.span, expr, field);
//TODO        MirPlaceList_push(fields, field);
    }
//TODO    struct MirPlace const output = new_register(fs, get_type(L, e->id));
//TODO    NEW_INSTR(fs, aggregate, e->span, fields, output, d->index);
//TODO    return output;
    return construct_aggregate(V, e->span, get_type(L, e->id), fields, d->index);
}

static struct MirPlace lower_callee_and_args(struct HirVisitor *V, struct HirExpr *callee, struct HirExprList *args_in, MirPlaceList *args_out)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    paw_Bool const is_method = HirIsSelector(callee)
        && !HirGetSelector(callee)->is_index;

    struct MirPlace target;
    if (is_method) {
        IrType *fn_type = get_type(L, callee->hdr.id);

        // must be a method call since "is_index" is set to 1 for field selectors
        target = new_register(fs, fn_type);
        struct HirSelector const *select = HirGetSelector(callee);
        NEW_INSTR(fs, global, callee->hdr.span, target);

        // add context argument for method call
        IrType *self_type = IrTypeList_first(ir_fn_params(L->C, fn_type));
        struct MirPlace self = self_arg(fs, select->target, self_type);
        MirPlaceList_push(args_out, self);
    } else {
        target = lower_rvalue(V, callee);
    }

    int offset;
    struct HirExpr *const *pexpr;
    LIST_ENUMERATE (args_in, offset, pexpr) {
        IrType *arg_type = GET_NODE_TYPE(L->C, *pexpr);
        struct MirPlace const arg = lower_rvalue(L->V, *pexpr);
        MirPlaceList_push(args_out, arg);
//TODO        struct MirPlace const arg_in = lower_rvalue(L->V, *pexpr);
//TODO        struct MirPlace const arg_out = new_register(fs, arg_type);
//TODO        move_to(fs, arg_in.span, arg_in, arg_out);
//TODO        MirPlaceList_push(args_out, arg_out);
    }

    return target;
}

static struct MirPlace lower_call_expr(struct HirVisitor *V, struct HirCallExpr *e)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    IrType *target_type = GET_NODE_TYPE(L->C, e->target);
    if (IrIsSignature(target_type)) {
        struct HirDecl *decl = hir_get_decl(L->hir, IR_TYPE_DID(target_type));
        if (HirIsVariantDecl(decl))
            return lower_variant_constructor(V, e, HirGetVariantDecl(decl));
    }

    MirPlaceList *args = MirPlaceList_new(ALLOCATOR_OF(fs->mir));
    struct MirPlace const target = lower_callee_and_args(V, e->target, e->args, args);
    struct MirPlace const result = new_register(fs, get_type(L, e->id));
    NEW_INSTR(fs, call, e->span, target, args, result);

    if (IrIsNever(ir_fn_result(L->C, target_type))) {
        // this function never returns
        terminate_unreachable(fs, e->span);
        set_current_bb(fs, new_bb(fs));
    }
    return result;
}

static struct MirPlace lower_projection_expr(struct HirVisitor *V, struct HirProjectionExpr *e)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    IrType *fn_type = get_type(L, e->id);
    struct MirPlace const target = new_register(fs, fn_type);
    NEW_INSTR(fs, global, e->span, target);
    return target;
}

static struct MirPlace lower_field_expr(struct HirVisitor *V, struct HirFieldExpr *e)
{
    if (e->fid < 0) lower_rvalue(V, e->key);
    return lower_rvalue(V, e->value);
}

static enum LhsKind {
    LHS_POINTER,
    LHS_VALUE,
}
lower_lhs(struct HirVisitor *V, struct HirExpr *lhs, struct MirPlace *result)
{
    if (HIR_IS_UNOP(lhs, UNARY_DEREF)) {
        *result = lower_rvalue(V, HirGetUnOpExpr(lhs)->target);
    } else if (HirIsSelector(lhs) || HirIsIndex(lhs)) {
        *result = lower_lvalue(V, lhs);
    } else {
        *result = lower_lvalue(V, lhs);
//TODO        return LHS_VALUE;
    }
    return LHS_POINTER;
}

static void write_to_lhs(struct FunctionState *fs, struct SourceSpan span, struct MirPlace lhs, struct MirPlace rhs, enum LhsKind lhs_kind)
{
    IrType *lhs_type = mir_place_type(fs->mir, lhs);
    switch (lhs_kind) {
        case LHS_VALUE:
            if (!mir_place_equals(fs->mir, lhs, rhs))
                drop_if_necessary(fs, lhs, lhs_type);
            store_to(fs, span, rhs, lhs);
//TODO            move_to(fs, span, rhs, lhs);
            break;
        case LHS_POINTER:
            drop_if_necessary(fs, lhs, ir_deref(lhs_type));
            store_to(fs, span, rhs, lhs);
            break;
    }
}

static struct MirPlace lower_assign_expr(struct HirVisitor *V, struct HirAssignExpr *e)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    struct MirPlace lhs;
    enum LhsKind const lhs_kind = lower_lhs(V, e->lhs, &lhs);
    struct MirPlace const rhs = lower_rvalue(V, e->rhs);
    write_to_lhs(fs, e->span, lhs, rhs, lhs_kind);

    // setters are expressions that evaluate to "()"
    return unit_literal(fs, e->span);
}

static struct MirPlace lower_op_assign_expr(struct HirVisitor *V, struct HirOpAssignExpr *e)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    struct MirPlace output;
    enum LhsKind const lhs_kind = lower_lhs(V, e->lhs, &output);
    struct MirPlace const first = lhs_kind == LHS_POINTER
        ? load_from(fs, output.span, output) : output;
    struct MirPlace const second = lower_rvalue(V, e->rhs);
    struct MirPlace const temp = new_register(fs, mir_place_type(fs->mir, first));
    new_binary_op(fs, e->span, e->op, first, second, temp);
    write_to_lhs(fs, e->span, output, temp, lhs_kind);

    // setters are expressions that evaluate to "()"
    return unit_literal(fs, e->span);
}

static struct MirPlace lower_block(struct HirVisitor *V, struct HirBlock *e)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    IrType *result_type = get_type(L, e->id);
//TODO    struct MirPlace const result = new_register(fs, result_type);

    struct BlockState bs;
    enter_block(fs, &bs, e->span, PAW_FALSE);

    hir_visit_stmt_list(V, e->stmts);

    struct MirPlace temp;
    if (e->result != NULL) {
        temp = lower_rvalue(V, e->result);
    } else if (IrIsNever(result_type)) {
        temp = never_place(fs, e->span);
    } else {
        paw_assert(IrIsUnit(result_type));
        temp = unit_literal(fs, e->span);
    }
//TODO    move_to(fs, e->span, temp, result);

    leave_block(fs);
    return temp;
//TODO    return result;
}

static struct MirPlace lower_loop_expr(struct HirVisitor *V, struct HirLoopExpr *e)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    IrType *result_type = get_type(L, e->id);
    struct MirPlace const result = IrIsNever(result_type)
        ? never_place(fs, e->span)
        : unit_literal(fs, e->span);
    MirBlock const before_bb = current_bb(fs);
    MirBlock const header_bb = new_bb(fs);
    MirBlock const after_bb = new_bb(fs);
    add_edge(fs, before_bb, header_bb);
    terminate_goto(fs, e->span);

    struct BlockState bs;
    enter_block(fs, &bs, e->span, PAW_TRUE);

    set_current_bb(fs, header_bb);
    lower_rvalue(V, e->block);

    set_goto_edge(fs, e->span, header_bb);
    adjust_to(fs, JUMP_CONTINUE, header_bb);
    set_current_bb(fs, after_bb);

    leave_block(fs);
    return result;
}

static struct MirPlace lower_jump_expr(struct HirVisitor *V, struct HirJumpExpr *e)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;
    add_label(fs, e->span, e->jump_kind);
    set_current_bb(fs, new_bb(fs));
    return never_place(fs, e->span);
}

static struct MirPlace lower_return_expr(struct HirVisitor *V, struct HirReturnExpr *e)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    terminate_return(fs, e->span, e->expr != NULL
            ? lower_rvalue(V, e->expr) // "return" Expr
            : unit_literal(fs, e->span)); // "return" "()"

    MirBlock const next_bb = new_bb(fs);
    set_current_bb(fs, next_bb);
    return never_place(fs, e->span);
}

static paw_Bool visit_expr_stmt(struct HirVisitor *V, struct HirExprStmt *s)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    struct MirPlace const place = lower_rvalue(V, s->expr);
    drop_if_necessary(fs, place, GET_NODE_TYPE(L->C, s->expr));

    return PAW_FALSE;
}

static struct MirPlace get_test_reg(struct FunctionState *fs, struct MatchVar v)
{
    struct PlaceInfo const *pr = VarPlaces_get(fs->ms->places, v);
    struct MirPlace place = pr->place;
    while (IrIsPtr(mir_place_type(fs->mir, place)))
        place = load_from(fs, v.span, place);
    return place;
}

static struct MirPlace deref_n(struct FunctionState *fs, struct MirPlace place, int deref)
{
    while (deref-- > 0)
        place = load_from(fs, place.span, place);
    return place;
}

static struct MirPlace get_match_reg(struct FunctionState *fs, struct MatchVar v)
{
    struct PlaceInfo const *pr = VarPlaces_get(fs->ms->places, v);
    paw_assert(pr != NULL);
    return deref_n(fs, pr->place, v.deref);
}

static struct MirPlace get_binding_reg(struct FunctionState *fs, struct Binding b)
{
    struct PlaceInfo const *pr = VarPlaces_get(fs->ms->places, b.var);
    paw_assert(pr != NULL);
    struct MirPlace const place = deref_n(fs, pr->place, b.var.deref);
    return b.ref ? place : load_from(fs, b.var.span, place);
}

static void declare_match_bindings(struct FunctionState *fs, struct BindingList *bindings)
{
    LIST_XFOREACH(bindings, struct Binding const, bp) {
        struct MirPlace const place = get_binding_reg(fs, *bp);
        struct HirIdent const ident = {
            .span = bp->var.span,
            .name = bp->name,
        };

        IrType *type = bp->var.deref ? ir_deref(bp->var.type) : bp->var.type;
        struct MirPlace const local = alloc_local(fs, ident, bp->id, type);
        store_to(fs, ident.span, place, local);
//TODO        set_local(fs, ident, pb->id, place);
    }
}

static void lower_match_body(struct HirVisitor *V, struct MatchBody body, struct MirPlace result);
static void visit_decision(struct HirVisitor *V, struct Decision *d, struct MirPlace result);

static void visit_success(struct HirVisitor *V, struct Decision *d, struct MirPlace result)
{
    lower_match_body(V, d->success.body, result);
}

static void visit_guard(struct HirVisitor *V, struct Decision *d, struct MirPlace result)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    struct BlockState bs;
    enter_block(fs, &bs, fs->mir->span, PAW_FALSE); // TODO: necessary?

    // steal bindings from the body of the guard, since they may be referenced in
    // the conditional expression
    struct BindingList *bindings = d->guard.body.bindings;
    declare_match_bindings(fs, bindings);
    bindings->count = 0;

    struct MirPlace const cond = lower_rvalue(V, d->guard.cond);
    MirBlock const then_bb = new_bb(fs);
    MirBlock const else_bb = new_bb(fs);
    MirBlock const join_bb = new_bb(fs);

    MirBlock const before_bb = current_bb(fs);
    add_edge(fs, before_bb, then_bb);
    add_edge(fs, before_bb, else_bb);

    struct SourceSpan const span = NODE_SPAN(d->guard.cond);
    terminate_branch(fs, span, cond);
    set_current_bb(fs, then_bb);
    lower_match_body(V, d->guard.body, result);

    leave_block(fs);

    set_goto_edge(fs, span, join_bb);

    set_current_bb(fs, else_bb);
    visit_decision(V, d->guard.rest, result);
    set_goto_edge(fs, span, join_bb);

    set_current_bb(fs, join_bb);
}

static void lower_match_body(struct HirVisitor *V, struct MatchBody body, struct MirPlace result)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;
    struct MatchState const *ms = fs->ms;
    struct SourceSpan const span = NODE_SPAN(body.result);

    MirBlock const b = new_bb(fs);
    set_goto_edge(fs, span, b);
    set_current_bb(fs, b);

    declare_match_bindings(fs, body.bindings);

    struct MirPlace const r = lower_rvalue(V, body.result);
//TODO    move_to(fs, NODE_SPAN(body.result), r, result);
    store_to(fs, NODE_SPAN(body.result), r, result);
    MatchResults_insert(ms->results, body.result->hdr.id,
        (struct MatchResult){
            .bindings = body.bindings,
            .b = b,
        });
}

static void map_var_to_reg(struct FunctionState *fs, struct MatchVar var, struct MirPlace r, paw_Bool needs_deref)
{
    VarPlaces_insert(fs->ms->places, var, (struct PlaceInfo){
                .needs_deref = needs_deref,
                .place = r,
            });
}

static void allocate_match_vars(struct FunctionState *fs, struct MirPlace object, struct MatchCase mc, int discr)
{
    if (mc.vars->count == 0)
        return;

    int index;
    struct MatchVar const *pv;
    LIST_ENUMERATE (mc.vars, index, pv) {
        struct MirPlace const field_ptr = select_field(fs, object, index, discr, pv->type);
        map_var_to_reg(fs, *pv, field_ptr, pv->deref);
//TODO        struct MirPlace const local = set_anon_local(fs, object.span, field_ptr);
//TODO        map_var_to_reg(fs, *pv, local, pv->deref);
    }
}

static IrType *type_of_cons(struct LowerHir *L, struct Constructor cons)
{
    switch (cons.kind) {
        case CONS_BOOL:
            return ir_new_bool(L->C);
        case CONS_CHAR:
            return ir_new_char(L->C);
        case CONS_INT:
            return ir_new_int(L->C, cons.i.kind);
        case CONS_FLOAT:
            return ir_new_float(L->C, cons.f.kind);
        case CONS_STR:
            return ir_new_string(L->C);
        case CONS_TUPLE:
        case CONS_STRUCT:
        case CONS_VARIANT:
        case CONS_WILDCARD:
            return NULL;
    }
}

static void visit_sparse_cases(struct HirVisitor *V, struct Decision *d, struct MirPlace result)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;
    struct CaseList *cases = d->multi.cases;
    MirBlock const discr_bb = current_bb(fs);
    MirBlock const join_bb = new_bb(fs);

    struct SourceSpan const span = d->multi.test.span;
    struct MirPlace const test = get_test_reg(fs, d->multi.test);
    struct MirSwitchArmList *arms = allocate_switch_arms(fs, discr_bb, cases->count);
    paw_Bool const has_otherwise = d->multi.rest != NULL;
    terminate_switch(fs, span, test, arms, has_otherwise);

    struct MatchCase const *pmc;
    struct MirSwitchArm *parm;
    MirBlock const *psucc = get_successors(fs);
    LIST_ZIP (cases, pmc, arms, parm) {
        set_current_bb(fs, *psucc++);
        IrType *cons_type = type_of_cons(L, pmc->cons);
        paw_assert(cons_type != NULL && "invalid constructor type");
        parm->k = new_const_value(fs, pmc->cons.value, cons_type);

        visit_decision(V, pmc->dec, result);
        set_goto_edge(fs, span, join_bb);
    }

    // this implementation requires an "otherwise" case (binding or wildcard) to ensure
    // exhaustivness (expect for matches on values of type "bool")
    if (has_otherwise) {
        MirBlock const otherwise_bb = new_bb(fs);
        add_edge(fs, discr_bb, otherwise_bb);
        set_current_bb(fs, otherwise_bb);
        visit_decision(V, d->multi.rest, result);
        set_goto_edge(fs, span, join_bb);
    }

    set_current_bb(fs, join_bb);
}

static void visit_variant_cases(struct HirVisitor *V, struct Decision *d, struct MirPlace result)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;
    struct CaseList *cases = d->multi.cases;

    MirBlock const discr_bb = current_bb(fs);
    MirBlock const join_bb = new_bb(fs);
    struct SourceSpan span = d->multi.test.span;
    struct MirPlace const variant = get_match_reg(fs, d->multi.test);
    struct MirPlace const test = emit_get_discr(fs, span, variant);

    struct MirSwitchArmList *arms = allocate_switch_arms(fs, discr_bb, cases->count);
    terminate_switch(fs, span, test, arms, PAW_FALSE);

    struct MirSwitchArm *parm;
    struct MatchCase const *pmc;
    MirBlock const *psucc = get_successors(fs);
    LIST_ZIP (cases, pmc, arms, parm) {
        parm->k = new_discriminant(fs, (paw_Uint64)pmc->cons.variant.index);
        set_current_bb(fs, *psucc++);

        struct BlockState bs;
        enter_block(fs, &bs, fs->mir->span, PAW_FALSE);

        allocate_match_vars(fs, variant, *pmc, pmc->cons.variant.index);
        visit_decision(V, pmc->dec, result);

        leave_block(fs);

        set_goto_edge(fs, span, join_bb);
    }
    paw_assert(d->multi.rest == NULL);

    set_current_bb(fs, join_bb);
}

static void visit_tuple_case(struct HirVisitor *V, struct Decision *d, struct MirPlace result)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;
    struct MirPlace const discr = get_match_reg(fs, d->multi.test);

    paw_assert(d->multi.rest == NULL);
    paw_assert(d->multi.cases->count == 1);
    struct MatchCase const mc = LIST_FIRST(d->multi.cases);

    struct BlockState bs;
    enter_block(fs, &bs, fs->mir->span, PAW_FALSE);

    allocate_match_vars(fs, discr, mc, 0);
    visit_decision(V, mc.dec, result);

    leave_block(fs);
}

static void visit_struct_case(struct HirVisitor *V, struct Decision *d, struct MirPlace result)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;
    struct MirPlace const discr = get_match_reg(fs, d->multi.test);

    paw_assert(d->multi.rest == NULL);
    paw_assert(d->multi.cases->count == 1);
    struct MatchCase const mc = LIST_FIRST(d->multi.cases);

    struct BlockState bs;
    enter_block(fs, &bs, fs->mir->span, PAW_FALSE);

    allocate_match_vars(fs, discr, mc, 0);
    visit_decision(V, mc.dec, result);

    leave_block(fs);
}

static void visit_multiway(struct HirVisitor *V, struct Decision *d, struct MirPlace result)
{
    // there must exist at least 1 case; all cases have the same kind of constructor
    struct MatchCase const first_case = LIST_FIRST(d->multi.cases);
    switch (first_case.cons.kind) {
        case CONS_WILDCARD:
            break;
        case CONS_BOOL:
        case CONS_CHAR:
        case CONS_INT:
        case CONS_FLOAT:
        case CONS_STR:
            visit_sparse_cases(V, d, result);
            break;
        case CONS_VARIANT:
            visit_variant_cases(V, d, result);
            break;
        case CONS_TUPLE:
            visit_tuple_case(V, d, result);
            break;
        case CONS_STRUCT:
            visit_struct_case(V, d, result);
            break;
    }
}

static void visit_decision(struct HirVisitor *V, struct Decision *d, struct MirPlace result)
{
    switch (d->kind) {
        case DECISION_SUCCESS:
            visit_success(V, d, result);
            break;
        case DECISION_GUARD:
            visit_guard(V, d, result);
            break;
        case DECISION_MULTIWAY:
            visit_multiway(V, d, result);
            break;
        case DECISION_FAILURE:
            PAW_UNREACHABLE();
    }
}

static struct MirPlace lower_match_expr(struct HirVisitor *V, struct HirMatchExpr *e)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    struct MatchState ms;
    enter_match(fs, &ms);

    struct Decision *d = pawP_check_exhaustiveness(L->hir, L->pool, L->pm->name, e, ms.vars);
    paw_assert(ms.vars->count > 0);

    IrType *target_type = GET_NODE_TYPE(L->C, e->target);
    struct MirPlace const target = lower_rvalue(V, e->target);
    struct MirPlace const discr = alloc_anon_local(fs, NODE_SPAN(e->target), target_type);
    store_to(fs, target.span, target, discr);

    struct MirPlace const result = alloc_anon_local(fs, e->span, get_type(L, e->id));
    map_var_to_reg(fs, LIST_FIRST(ms.vars), discr, PAW_FALSE);
//TODO    map_var_to_reg(fs, LIST_FIRST(ms.vars), addr_of(fs, e->span, discr, IR_IMMUTABLE), PAW_FALSE);

    visit_decision(V, d, result);

    leave_match(fs);

    NEW_INSTR(fs, kill, discr.span, discr);
    return load_from(fs, e->span, result);
}

#define GENERATE_COMMON_CASES(V_, Expr_) \
        case kHirAscriptionExpr: \
            return lower_ascription_expr(V_, HirGetAscriptionExpr(Expr_)); \
        case kHirLiteralExpr: \
            return lower_literal_expr(V_, HirGetLiteralExpr(Expr_)); \
        case kHirLogicalExpr: \
            return lower_logical_expr(V_, HirGetLogicalExpr(Expr_)); \
        case kHirTryExpr: \
            return lower_try_expr(V_, HirGetTryExpr(Expr_)); \
        case kHirAddrOfExpr: \
            return lower_addrof_expr(V_, HirGetAddrOfExpr(Expr_)); \
        case kHirUnOpExpr: \
            return lower_unop_expr(V_, HirGetUnOpExpr(Expr_)); \
        case kHirBinOpExpr: \
            return lower_binop_expr(V_, HirGetBinOpExpr(Expr_)); \
        case kHirClosureExpr: \
            return lower_closure_expr(V_, HirGetClosureExpr(Expr_)); \
        case kHirConversionExpr: \
            return lower_conversion_expr(V_, HirGetConversionExpr(Expr_)); \
        case kHirCallExpr: \
            return lower_call_expr(V_, HirGetCallExpr(Expr_)); \
        case kHirProjectionExpr: \
            return lower_projection_expr(V_, HirGetProjectionExpr(Expr_)); \
        case kHirFieldExpr: \
            return lower_field_expr(V_, HirGetFieldExpr(Expr_)); \
        case kHirAssignExpr: \
            return lower_assign_expr(V_, HirGetAssignExpr(Expr_)); \
        case kHirOpAssignExpr: \
            return lower_op_assign_expr(V_, HirGetOpAssignExpr(Expr_)); \
        case kHirReturnExpr: \
            return lower_return_expr(V_, HirGetReturnExpr(Expr_)); \
        case kHirJumpExpr: \
            return lower_jump_expr(V_, HirGetJumpExpr(Expr_)); \
        case kHirLoopExpr: \
            return lower_loop_expr(V_, HirGetLoopExpr(Expr_)); \
        case kHirMatchExpr: \
            return lower_match_expr(V_, HirGetMatchExpr(Expr_)); \
        case kHirBlock: \
            return lower_block(V_, HirGetBlock(Expr_)); \
        default: \
            PAW_UNREACHABLE();

static struct MirPlace lower_lvalue_(struct HirVisitor *V, struct HirExpr *expr)
{
    switch (HIR_KINDOF(expr)) {
        case kHirSelector:
            return lower_selector(V, HirGetSelector(expr));
        case kHirIndex:
            return lower_index(V, HirGetIndex(expr));
        case kHirPathExpr: {
            return lower_path_expr(V, HirGetPathExpr(expr));
        }

        GENERATE_COMMON_CASES(V, expr);
    }
}

static struct MirPlace lower_lvalue(struct HirVisitor *V, struct HirExpr *expr)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    struct MirPlace const result = lower_lvalue_(V, expr);
    IrType *type = mir_place_type(fs->mir, result);
    if (IrIsPtr(type)) return result;
    return discharge_to_local(fs, result, type);

}

static struct MirPlace lower_rvalue(struct HirVisitor *V, struct HirExpr *expr)
{
    struct LowerHir *L = V->ud;
    struct FunctionState *fs = L->fs;

    switch (HIR_KINDOF(expr)) {
        case kHirSelector:
            return load_from(fs, NODE_SPAN(expr),
                    lower_selector(V, HirGetSelector(expr)));
        case kHirIndex:
            return load_from(fs, NODE_SPAN(expr),
                    lower_index(V, HirGetIndex(expr)));
        case kHirPathExpr: {
            struct HirPathExpr *e = HirGetPathExpr(expr);
            struct MirPlace const r = lower_path_expr(V, e);
            if (e->path.kind == HIR_PATH_LOCAL
                    || e->path.kind == HIR_PATH_UPVALUE)
                return load_from(fs, NODE_SPAN(expr), r);
            return r;
        }

        GENERATE_COMMON_CASES(V, expr);
    }
}

#undef GENERATE_COMMON_CASES

static void lower_hir_body_aux(struct LowerHir *L, struct HirFnDecl const *fn, struct Mir *mir)
{
    struct BlockState bs;
    struct FunctionState fs;

    MirBlock const entry = enter_function(L, &fs, &bs, mir);
    MirBlock const first = new_bb(&fs);

    visit_params(L->V, fn->params);
    terminate_goto(&fs, fn->span);
    add_edge(&fs, entry, first);
    set_current_bb(&fs, first);

    lower_function_block(L, fn->body);

    leave_function(L);
}

static void validate_fn_annotations(struct LowerHir *L, struct Mir const *mir)
{
    struct Annotation a;
    if (pawP_check_extern(L->C, mir->annotations, &a)) {
        if (a.has_value && a.kind != BUILTIN_STR)
            LOWERING_ERROR(L, InvalidAnnotationType,
                    .name = a.name,
                    .span = a.span);
    }
}

static paw_Bool is_polymorphic_fn(struct LowerHir *L, struct HirFnDecl const *fn)
{
    if (fn->generics != NULL)
        return PAW_TRUE;

    if (DECL_ID_EXISTS(fn->parent_id)) {
        // check for binder on parent impl block
        struct HirImplDecl *parent = HirGetImplDecl(
                hir_get_decl(L->hir, fn->parent_id));
        return parent->generics != NULL;
    }

    return PAW_FALSE;
}

static struct Mir *lower_hir_body(struct LowerHir *L, struct HirFnDecl const *fn)
{
    IrType *type = ir_get_def_type(L->C, fn->did);
    struct IrFnPtr const *fptr = get_fn_type(L, type);
    struct Mir *result = mir_new(L->C, L->pm->modno, fn->span, fn->ident.name,
            fn->did, IR_GENERIC_ARGS(type), fptr->params, fptr->result, fn->annos,
            type, ir_get_context(L->C, type), fn->parent_id, fn->fn_kind,
            fn->is_pub, is_polymorphic_fn(L, fn));
    if (fn->body != NULL) {
        validate_fn_annotations(L, result);
        lower_hir_body_aux(L, fn, result);
        postprocess(result);
    }
    pawP_callback(L->C, "paw.on_build_mir", result);
    return result;
}

static void register_global_constant(struct LowerHir *L, struct HirConstDecl *d, union IrValue value, IrType *type)
{
    const int global_id = L->globals.mapping->count;
    GlobalMap_insert(L->globals.mapping, d->did, global_id);
    GlobalList_push(L->globals.values, (struct GlobalInfo){
        .modno = (int)d->did.modno,
        .name = d->ident.name,
        .index = global_id,
        .value = ir_new_const_value(L->C, value, type),
        .type = type,
    });
}

static struct MirConstantData lower_constant_expression(struct LowerHir *L, struct HirExpr *expr)
{
    // artificial MIR body so that toplevel constants can be lowered normally, i.e. using
    // "lower_rvalue" routine
    IrTypeList *artificial_params = IrTypeList_new(ALLOCATOR_OF(L->C));
    IrType *artificial_result = get_type(L, expr->hdr.id);
    IrType *artificial_type = ir_new_fn_ptr(L->C, artificial_params, artificial_result);
    struct Mir *artificial = mir_new(L->C, L->pm->modno, expr->hdr.span, SCAN_STR(L->C, PRIVATE("toplevel")),
            INVALID_DECL_ID, NULL, artificial_params, artificial_result, NULL, artificial_type, NULL,
            INVALID_DECL_ID, FUNC_MODULE, PAW_FALSE, PAW_FALSE);

    struct BlockState bs;
    struct FunctionState fs;
    MirBlock const entry = enter_function(L, &fs, &bs, artificial);
    MirBlock const first = new_bb(&fs);
    terminate_goto(&fs, NODE_SPAN(expr));
    add_edge(&fs, entry, first);
    set_current_bb(&fs, first);

    IrType *result_type = GET_NODE_TYPE(L->C, expr);
    struct MirPlace const result = lower_rvalue(L->V, expr);
    terminate_return(&fs, NODE_SPAN(expr), result); // use variable to avoid DCE

    leave_function(L);

    postprocess(artificial);
    struct MirEvalResult const r = mir_eval(artificial);
    mir_free(artificial);
    switch (r.status) {
        case MES_EVALUATED:
            return (struct MirConstantData){
                .data = ir_new_const_value(L->C, r.value, result_type),
                .type = result_type,
            };
        case MES_PANICKED:
            PAW_UNREACHABLE(); // TODO
        case MES_NONCONSTANT:
            LOWERING_ERROR(L, NonprimitiveConstant,
                    .type = ir_print_type_v2(L->C, result_type),
                    .span = NODE_SPAN(expr));
        case MES_OVERFLOW:
            LOWERING_ERROR(L, ConstantOverflow,
                    .span = NODE_SPAN(expr));
        case MES_DIVIDE0:
            LOWERING_ERROR(L, ConstantDivideByZero,
                    .span = NODE_SPAN(expr));
    }
}

static void lower_global_constant(struct LowerHir *L, struct HirConstDecl *d)
{
    // Make sure this constant hasn't already been lowered. Note that this is okay to do before
    // the cycle detection logic: if a constant has been fully evaluated already, then it must
    // not be part of a cycle. Evaluating any constant participating in a cycle will cause the
    // other constants in the cycle to be evaluated immediately, which will cause the call to
    // enter_constant_ctx to fail below.
    if (GlobalMap_get(L->globals.mapping, d->did) != NULL)
        return;

    // Enter module where the constant is defined. Module context must be restored before this
    // function returns.
    struct HirModule *outer = L->pm;
    L->pm = &LIST_AT(L->hir->modules, d->did.modno);

    if (P_ID_EQUALS(d->did, L->C->std_math_PI)) {
        register_global_constant(L, d, (union IrValue){.f64 = M_PI},
                ir_new_float(L->C, IR_FLOAT64));
        return;
    }
    if (P_ID_EQUALS(d->did, L->C->std_math_NAN)) {
        register_global_constant(L, d, (union IrValue){.f64 = NAN},
                ir_new_float(L->C, IR_FLOAT64));
        return;
    }
    if (P_ID_EQUALS(d->did, L->C->std_math_INFINITY)) {
        register_global_constant(L, d, (union IrValue){.f64 = INFINITY},
                ir_new_float(L->C, IR_FLOAT64));
        return;
    }
    if (d->init == NULL)
        LOWERING_ERROR(L, UninitializedConstant,
                .name = d->ident.name,
                .span = d->span);

    // prevent cycles between global constants
    struct ConstantContext cctx;
    enter_constant_ctx(L, &cctx, d);

    struct MirConstantData const kdata = lower_constant_expression(L, d->init);
    paw_assert(kdata.data->kind == IR_CONST_VALUE);
    register_global_constant(L, d, kdata.data->value.value, kdata.data->value.type);

    leave_constant_ctx(L);
    L->pm = outer;
}

static void lower_global_constants(struct LowerHir *L)
{
    struct HirModule const *pmod;
    LIST_FOREACH (L->hir->modules, pmod) {
        struct HirDecl *const *pdecl;
        LIST_FOREACH (pmod->items, pdecl) {
            if (HirIsConstDecl(*pdecl)) {
                struct HirConstDecl *d = HirGetConstDecl(*pdecl);
                lower_global_constant(L, d);
            }
        }
    }
}

static void lower_pending_constants(struct LowerHir *L)
{
    IrPendingConstantsIterator iter;
    IrPendingConstantsIterator_init(L->C->pending_constants, &iter);
    while (IrPendingConstantsIterator_is_valid(&iter)) {
        IrPendingConstantsIterator_key(&iter);
        struct IrPendingConstant *p = IrPendingConstantsIterator_valuep(&iter);

        DeclId const key = p->konst->pending.did;
        struct MirConstantData const kdata = lower_constant_expression(L, p->payload);
        paw_assert(p->konst->kind == IR_CONST_PENDING);
        *p->konst = *kdata.data;

        IrResolvedConstants_insert(L->C->resolved_constants, key, p->konst);
        IrPendingConstantsIterator_next(&iter);
    }

    // solve the const obligations that were blocked due to being unevaluated
    IrSolver *S = ir_push_solver(L->C);
    LIST_XFOREACH (L->C->const_obligations, struct IrObligation const, o)
        ir_solver_add_const_equals_obligation(S, o->keq.lhs, o->keq.rhs, o->cause);
    ir_solver_solve_all_or_error(S);
}

static paw_Bool is_entrypoint(struct Compiler *C, DeclId did)
{
    struct IrFnDef const *def = ir_get_fn_def(C, did);
    if (!DECL_ID_EXISTS(def->parent)) return PAW_TRUE;
    return ir_get_kind(C, def->parent) != IR_TRAIT_DEF;
}

void pawP_lower_hir(struct Compiler *C)
{
    C->bodies = BodyMap_new(ALLOCATOR_OF(C));

    struct Pool *pool = compiler_new_pool(C, C->aux_stats);
    struct LowerHir L = {
        .a = POOL_ALLOCATOR(pool),
        .V = &(struct HirVisitor){0},
        .pool = pool,
        .hir = C->hir,
        .P = ENV(C),
        .C = C,
    };
    L.globals.mapping = GlobalMap_new(ALLOCATOR_OF(&L));
    L.globals.values = GlobalList_new(ALLOCATOR_OF(&L));
    L.labels = LabelList_new(ALLOCATOR_OF(&L));
    L.stack = VarStack_new(ALLOCATOR_OF(&L));

    hir_visitor_init(L.V, L.hir, &L);
    L.V->VisitParamDecl = visit_param_decl;
    L.V->VisitLetStmt = visit_let_stmt;
    L.V->VisitExprStmt = visit_expr_stmt;

    lower_global_constants(&L);

    HirDeclMapIterator iter;
    HirDeclMapIterator_init(L.hir->decls, &iter);
    while (HirDeclMapIterator_is_valid(&iter)) {
        struct HirDecl *decl = *HirDeclMapIterator_valuep(&iter);
        if (HirIsFnDecl(decl) && is_entrypoint(C, decl->hdr.did)) {
            enter_unification_ctx(C->U, SCAN_STR(C, "lower_hir"));
            struct HirFnDecl const *d = HirGetFnDecl(decl);
            L.pm = &LIST_AT(L.hir->modules, d->did.modno);
            struct Mir *r = lower_hir_body(&L, d);
            BodyMap_insert(C->bodies, d->did, r);
            ir_solver_solve_all_or_error(C->S); // FIXME: don't look up methods in this module, shouldn't need this call
            leave_unification_ctx(C->U);
        }
        HirDeclMapIterator_next(&iter);
    }

    lower_pending_constants(&L);

    compiler_free_pool(C, L.pool);
}

