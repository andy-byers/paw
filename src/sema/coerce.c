// Copyright (c) 2024, The paw Authors. All rights reserved.
// This source code is licensed under the MIT License, which can be found in
// LICENSE.md. See AUTHORS.md for a list of contributor names.

#include "coerce.h"
#include "unify.h"

#define COERCION_ERROR(C_, Kind_, ...) THROW_ERROR(C_, \
        Kind_, .modname = SCAN_STR(C_, "TODO: pass in module name or create and use sema context holding this info"), __VA_ARGS__)

static IrType *coerce_to_primitive(struct Compiler *C, IrType *from, IrType *to)
{
    return unify_types(C->U, from, to) == 0 ? to : NULL;
}

static IrType *coerce_to_ptr(struct Compiler *C, IrType *from, IrType *to)
{
    if (!IrIsPtr(from))
        return NULL;

    struct IrPtr const *a = IrGetPtr(from);
    struct IrPtr const *b = IrGetPtr(to);
    IrType *pointee = coerce_type_to(C, a->pointee, b->pointee);
    if (pointee == NULL)
        return NULL;

    if (a->mut == IR_IMMUTABLE
            && b->mut == IR_MUTABLE)
        return NULL;

    return ir_new_ptr(C, pointee, b->mut);
}

IrType *coerce_type_to(struct Compiler *C, IrType *from, IrType *to)
{
    from = normalize_type(C->U, from);
    to = normalize_type(C->U, to);

    if (IrIsNever(from)) return to;
    if (IrIsInfer(from) && IrGetInfer(from)->ikind == IR_INFER_TYPE) return from;
    if (IrIsInfer(to) && IrGetInfer(to)->ikind == IR_INFER_TYPE) return from;

    switch (IR_KINDOF(to)) {
        case kIrUnit:
        case kIrBool:
        case kIrChar:
        case kIrInt:
        case kIrFloat:
        case kIrString:
            return coerce_to_primitive(C, from, to);
        case kIrPtr:
            return coerce_to_ptr(C, from, to);
        case kIrSlice:
        case kIrAdt:
        case kIrFnPtr:
        case kIrClosure:
        case kIrSignature:
        case kIrArray:
        case kIrTuple:
        case kIrNever:
        case kIrInfer:
        case kIrProjection:
        case kIrGeneric:
            return from;
    }
}

IrType *coerce_types_common(struct Compiler *C, IrTypeList *types)
{
    return IrTypeList_first(types);
}
