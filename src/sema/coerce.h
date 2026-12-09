// Copyright (c) 2024, The paw Authors. All rights reserved.
// This source code is licensed under the MIT License, which can be found in
// LICENSE.md. See AUTHORS.md for a list of contributor names.
//
// TODO: need to return info from coerce_types_common about which types(s) could not be coerced

#ifndef PAW_SEMA_COERCE_H
#define PAW_SEMA_COERCE_H

#include "ir/type.h"

IrType *coerce_type_to(struct Compiler *C, IrType *from, IrType *to);
IrType *coerce_types_common(struct Compiler *C, IrTypeList *types);

#endif // PAW_SEMA_COERCE_H

