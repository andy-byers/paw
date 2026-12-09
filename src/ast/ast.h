// Copyright (c) 2024, The paw Authors. All rights reserved.
// This source code is licensed under the MIT License, which can be found in
// LICENSE.md. See AUTHORS.md for a list of contributor names.
//
// This module contains the abstract syntax tree (AST) for Paw. An AST is created
// for a given module during parsing, and is transformed into a HIR tree after
// name resolution.
//

#ifndef PAW_AST_H
#define PAW_AST_H

#include "compiler/compiler.h"
#include "compiler/source.h"

#define AST_DECL_LIST(X) \
    X(ModuleDecl) \
    X(FieldDecl) \
    X(ParamDecl) \
    X(FnDecl) \
    X(GenericDecl) \
    X(AdtDecl) \
    X(ImplDecl) \
    X(TypeDecl) \
    X(ConstDecl) \
    X(TraitDecl) \
    X(UseDecl) \
    X(VariantDecl)

#define AST_TYPE_LIST(X) \
    X(RefType) \
    X(PathType) \
    X(ArrayType) \
    X(TupleType) \
    X(SliceType) \
    X(FnType) \
    X(ProjectionType) \
    X(NeverType) \
    X(InferType)

#define AST_EXPR_LIST(X) \
    X(ParenExpr) \
    X(LiteralExpr) \
    X(LogicalExpr) \
    X(StringExpr) \
    X(PathExpr) \
    X(TryExpr) \
    X(AddrOfExpr) \
    X(UnOpExpr) \
    X(BinOpExpr) \
    X(RangeExpr) \
    X(ClosureExpr) \
    X(ConversionExpr) \
    X(ProjectionExpr) \
    X(CallExpr) \
    X(Index) \
    X(Selector) \
    X(FieldExpr) \
    X(AssignExpr) \
    X(OpAssignExpr) \
    X(Block) \
    X(IfExpr) \
    X(ForExpr) \
    X(LoopExpr) \
    X(WhileExpr) \
    X(JumpExpr) \
    X(ReturnExpr) \
    X(MatchArm) \
    X(MatchExpr)

#define AST_STMT_LIST(X) \
    X(LetStmt) \
    X(ExprStmt) \
    X(DeclStmt)

#define AST_PAT_LIST(X) \
    X(OrPat) \
    X(DerefPat) \
    X(FieldPat) \
    X(StructPat) \
    X(VariantPat) \
    X(TuplePat) \
    X(IdentPat) \
    X(PathPat) \
    X(WildcardPat) \
    X(LiteralPat)

struct AstGenericArg {
    paw_Bool is_type;
    NodeId id;
    NodeId target;
    struct Str const *item;
    union {
        struct AstType *t;
        struct AstExpr *k;
    };
};

struct AstPath {
    struct AstSegments *segments;
    struct SourceSpan span;
};

struct AstIdent {
    struct Str const *name;
    struct SourceSpan span;
};

struct AstSegment {
    NodeId id;
    struct SourceSpan span;
    struct AstIdent ident;
    struct AstGenericArgs *args;
};

struct AstGenericBound {
    paw_Bool is_maybe;
    struct AstPath path;
};

enum AstMutability {
    AST_IMMUTABLE,
    AST_MUTABLE,
};

static inline void ast_set_node(struct Ast *, NodeId, void *);

enum AstDeclKind {
#define X(Kind_) kAst##Kind_,
    AST_DECL_LIST(X)
#undef X
};

#define AST_DECL_HEADER \
    NodeId id; \
    DeclId did; \
    struct SourceSpan span; \
    enum AstDeclKind kind : 8

struct AstDeclHeader {
    AST_DECL_HEADER;
};

struct AstModuleDecl {
    AST_DECL_HEADER;
    paw_Bool is_pub;
    int modno;
    struct AstIdent ident;
    struct AstDeclList *items;
    struct Annotations *annos;
};

struct AstConstDecl {
    AST_DECL_HEADER;
    paw_Bool is_pub : 1;
    struct AstIdent ident;
    struct Annotations *annos;
    struct AstType *tag;
    struct AstExpr *init;
};

struct AstTypeDecl {
    AST_DECL_HEADER;
    paw_Bool is_pub : 1;
    struct AstIdent ident;
    struct AstType *rhs;
    struct AstDeclList *generics;
    struct AstBoundList *bounds;
};

struct AstFnDecl {
    AST_DECL_HEADER;
    paw_Bool is_pub : 1;
    paw_Bool is_method : 1;
    enum FnKind fn_kind : 8;
    struct AstIdent ident;
    struct Annotations *annos;
    struct AstDeclList *generics;
    struct AstDeclList *params;
    struct AstType *result;
    struct AstExpr *body;
};

struct AstImplDecl {
    AST_DECL_HEADER;
    struct AstType *trait;
    struct AstType *type;
    struct AstDeclList *generics;
    struct AstDeclList *types;
    struct AstDeclList *constants;
    struct AstDeclList *methods;
};

struct AstAdtDecl {
    AST_DECL_HEADER;
    paw_Bool is_pub : 1;
    paw_Bool is_struct : 1;
    struct AstIdent ident;
    struct AstDeclList *generics;
    struct AstDeclList *variants;
};

enum AstUseKind {
    AST_USE_NORMAL,
    AST_USE_GLOB,
    AST_USE_ALIAS,
};

struct AstUseDecl {
    AST_DECL_HEADER;
    paw_Bool is_pub : 1;
    enum AstUseKind use_kind : 8;
    struct AstPath path;
    struct AstIdent as;
};

struct AstVariantDecl {
    AST_DECL_HEADER;
    struct AstIdent ident;
    struct AstDeclList *fields;
    int index;
};

struct AstGenericDecl {
    AST_DECL_HEADER;
    paw_Bool is_type : 1;
    union {
        struct {
            struct AstIdent ident;
            struct AstBoundList *bounds;
        } t;
        struct {
            struct AstType *type;
            struct AstIdent ident;
        } k;
    };
};

struct AstFieldDecl {
    AST_DECL_HEADER;
    paw_Bool is_pub : 1;
    struct AstIdent ident;
    struct AstType *tag;
};

struct AstParamDecl {
    AST_DECL_HEADER;
    enum AstMutability mut;
    struct AstIdent ident;
    struct AstType *tag;
};

struct AstTraitDecl {
    AST_DECL_HEADER;
    paw_Bool is_pub : 1;
    struct AstIdent ident;
    struct AstBoundList *supertraits;
    struct AstDeclList *generics;
    struct AstDeclList *types;
    struct AstDeclList *methods;
};

struct AstDecl {
    union {
        struct AstDeclHeader hdr;
#define X(Kind_) struct Ast##Kind_ Kind_##_;
        AST_DECL_LIST(X)
#undef X
    };
};

#define X(Kind_) \
    static inline paw_Bool AstIs##Kind_(struct AstDecl const *node) \
    { \
        return node->hdr.kind == kAst##Kind_; \
    } \
    static inline struct Ast##Kind_ *AstGet##Kind_(struct AstDecl *node) \
    { \
        paw_assert(AstIs##Kind_(node)); \
        return &node->Kind_##_; \
    }
AST_DECL_LIST(X)
#undef X

struct AstDecl *ast_new_decl(struct Ast *ast);

static struct AstDecl *ast_new_module_decl(struct Ast *ast, struct SourceSpan span, NodeId id, DeclId did, struct AstIdent ident, int modno, struct AstDeclList *items, struct Annotations *annos, paw_Bool is_pub)
{
    struct AstDecl *d = ast_new_decl(ast);
    d->ModuleDecl_ = (struct AstModuleDecl){
        .id = id,
        .did = did,
        .span = span,
        .is_pub = is_pub,
        .kind = kAstModuleDecl,
        .items = items,
        .ident = ident,
        .modno = modno,
        .annos = annos,
    };
    ast_set_node(ast, id, d);
    return d;
}

static struct AstDecl *ast_new_field_decl(struct Ast *ast, struct SourceSpan span, NodeId id, DeclId did, struct AstIdent ident, struct AstType *tag, paw_Bool is_pub)
{
    struct AstDecl *d = ast_new_decl(ast);
    d->FieldDecl_ = (struct AstFieldDecl){
        .id = id,
        .did = did,
        .span = span,
        .kind = kAstFieldDecl,
        .is_pub = is_pub,
        .ident = ident,
        .tag = tag,
    };
    ast_set_node(ast, id, d);
    return d;
}

static struct AstDecl *ast_new_param_decl(struct Ast *ast, struct SourceSpan span, NodeId id, DeclId did, struct AstIdent ident, struct AstType *tag, enum AstMutability mut)
{
    struct AstDecl *d = ast_new_decl(ast);
    d->ParamDecl_ = (struct AstParamDecl){
        .id = id,
        .did = did,
        .span = span,
        .kind = kAstParamDecl,
        .ident = ident,
        .tag = tag,
        .mut = mut,
    };
    ast_set_node(ast, id, d);
    return d;
}

inline static struct AstDecl *ast_new_fn_decl(struct Ast *ast, struct SourceSpan span, NodeId id, DeclId did, enum FnKind fn_kind, struct AstIdent ident, struct Annotations *annos, struct AstDeclList *generics, struct AstDeclList *params, struct AstType *result, struct AstExpr *body, paw_Bool is_pub, paw_Bool is_method)
{
    struct AstDecl *d = ast_new_decl(ast);
    d->FnDecl_ = (struct AstFnDecl){
        .id = id,
        .did = did,
        .span = span,
        .kind = kAstFnDecl,
        .fn_kind = fn_kind,
        .annos = annos,
        .ident = ident,
        .is_pub = is_pub,
        .is_method = is_method,
        .generics = generics,
        .params = params,
        .result = result,
        .body = body,
    };
    ast_set_node(ast, id, d);
    return d;
}

inline static struct AstDecl *ast_new_generic_type_decl(struct Ast *ast, struct SourceSpan span, NodeId id, DeclId did, struct AstIdent ident, struct AstBoundList *bounds)
{
    struct AstDecl *d = ast_new_decl(ast);
    d->GenericDecl_ = (struct AstGenericDecl){
        .id = id,
        .did = did,
        .span = span,
        .kind = kAstGenericDecl,
        .is_type = PAW_TRUE,
        .t.ident = ident,
        .t.bounds = bounds,
    };
    ast_set_node(ast, id, d);
    return d;
}

inline static struct AstDecl *ast_new_generic_const_decl(struct Ast *ast, struct SourceSpan span, NodeId id, DeclId did, struct AstType *type, struct AstIdent ident)
{
    struct AstDecl *d = ast_new_decl(ast);
    d->GenericDecl_ = (struct AstGenericDecl){
        .id = id,
        .did = did,
        .span = span,
        .kind = kAstGenericDecl,
        .is_type = PAW_FALSE,
        .k.ident = ident,
        .k.type = type,
    };
    ast_set_node(ast, id, d);
    return d;
}

inline static struct AstDecl *ast_new_impl_decl(struct Ast *ast, struct SourceSpan span, NodeId id, DeclId did, struct AstType *type, struct AstType *trait, struct AstDeclList *generics, struct AstDeclList *types, struct AstDeclList *constants, struct AstDeclList *methods)
{
    struct AstDecl *d = ast_new_decl(ast);
    d->ImplDecl_ = (struct AstImplDecl){
        .id = id,
        .did = did,
        .span = span,
        .kind = kAstImplDecl,
        .type = type,
        .trait = trait,
        .generics = generics,
        .types = types,
        .constants = constants,
        .methods = methods,
    };
    ast_set_node(ast, id, d);
    return d;
}

inline static struct AstDecl *ast_new_adt_decl(struct Ast *ast, struct SourceSpan span, NodeId id, DeclId did, struct AstIdent ident, struct AstDeclList *generics, struct AstDeclList *variants, paw_Bool is_pub, paw_Bool is_struct)
{
    struct AstDecl *d = ast_new_decl(ast);
    d->AdtDecl_ = (struct AstAdtDecl){
        .id = id,
        .did = did,
        .span = span,
        .kind = kAstAdtDecl,
        .ident = ident,
        .generics = generics,
        .variants = variants,
        .is_pub = is_pub,
        .is_struct = is_struct,
    };
    ast_set_node(ast, id, d);
    return d;
}

inline static struct AstDecl *ast_new_type_decl(struct Ast *ast, struct SourceSpan span, NodeId id, DeclId did, struct AstIdent ident, struct AstDeclList *generics, struct AstBoundList *bounds, struct AstType *rhs, paw_Bool is_pub)
{
    struct AstDecl *d = ast_new_decl(ast);
    d->TypeDecl_ = (struct AstTypeDecl){
        .id = id,
        .did = did,
        .span = span,
        .kind = kAstTypeDecl,
        .ident = ident,
        .generics = generics,
        .bounds = bounds,
        .rhs = rhs,
        .is_pub = is_pub,
    };
    ast_set_node(ast, id, d);
    return d;
}

inline static struct AstDecl *ast_new_const_decl(struct Ast *ast, struct SourceSpan span, NodeId id, DeclId did, struct AstIdent ident, struct Annotations *annos, struct AstType *tag, struct AstExpr *init, paw_Bool is_pub)
{
    struct AstDecl *d = ast_new_decl(ast);
    d->ConstDecl_ = (struct AstConstDecl){
        .id = id,
        .did = did,
        .span = span,
        .kind = kAstConstDecl,
        .annos = annos,
        .ident = ident,
        .tag = tag,
        .init = init,
        .is_pub = is_pub,
    };
    ast_set_node(ast, id, d);
    return d;
}

inline static struct AstDecl *ast_new_trait_decl(struct Ast *ast, struct SourceSpan span, NodeId id, DeclId did, struct AstIdent ident, struct AstDeclList *generics, struct AstBoundList *supertraits, struct AstDeclList *types, struct AstDeclList *methods, paw_Bool is_pub)
{
    struct AstDecl *d = ast_new_decl(ast);
    d->TraitDecl_ = (struct AstTraitDecl){
        .id = id,
        .did = did,
        .span = span,
        .kind = kAstTraitDecl,
        .ident = ident,
        .generics = generics,
        .supertraits = supertraits,
        .types = types,
        .methods = methods,
        .is_pub = is_pub,

    };
    ast_set_node(ast, id, d);
    return d;
}

inline static struct AstDecl *ast_new_use_decl(struct Ast *ast, struct SourceSpan span, NodeId id, DeclId did, struct AstPath path, struct AstIdent as, enum AstUseKind kind, paw_Bool is_pub)
{
    struct AstDecl *d = ast_new_decl(ast);
    d->UseDecl_ = (struct AstUseDecl){
        .id = id,
        .did = did,
        .span = span,
        .kind = kAstUseDecl,
        .use_kind = kind,
        .path = path,
        .as = as,
        .is_pub = is_pub,
    };
    ast_set_node(ast, id, d);
    return d;
}

inline static struct AstDecl *ast_new_variant_decl(struct Ast *ast, struct SourceSpan span, NodeId id, DeclId did, struct AstIdent ident, struct AstDeclList *fields, int index)
{
    struct AstDecl *d = ast_new_decl(ast);
    d->VariantDecl_ = (struct AstVariantDecl){
        .id = id,
        .did = did,
        .span = span,
        .kind = kAstVariantDecl,
        .ident = ident,
        .fields = fields,
        .index = index,
    };
    ast_set_node(ast, id, d);
    return d;
}

enum AstTypeKind {
#define X(Kind_) kAst##Kind_,
    AST_TYPE_LIST(X)
#undef X
};

#define AST_TYPE_HEADER \
    NodeId id; \
    struct SourceSpan span; \
    enum AstTypeKind kind : 8

struct AstTypeHeader {
    AST_TYPE_HEADER;
};

struct AstRefType {
    AST_TYPE_HEADER;
    enum AstMutability mut;
    struct AstType *type;
};

struct AstPathType {
    AST_TYPE_HEADER;
    struct AstPath path;
};

struct AstSliceType {
    AST_TYPE_HEADER;
    struct AstType *type;
};

struct AstArrayType {
    AST_TYPE_HEADER;
    struct AstType *type;
    struct AstExpr *length;
};

struct AstTupleType {
    AST_TYPE_HEADER;
    struct AstTypeList *types;
};

struct AstFnType {
    AST_TYPE_HEADER;
    struct AstType *result;
    struct AstTypeList *params;
};

struct AstProjectionType {
    AST_TYPE_HEADER;
    struct AstType *type;
    struct AstPath trait;
    struct Str const *name;
};

struct AstNeverType {
    AST_TYPE_HEADER;
};

struct AstInferType {
    AST_TYPE_HEADER;
};

struct AstType {
    union {
        struct AstTypeHeader hdr;
#define X(Kind_) struct Ast##Kind_ Kind_##_;
        AST_TYPE_LIST(X)
#undef X
    };
};

#define X(Kind_) \
    static inline paw_Bool AstIs##Kind_(struct AstType const *node) \
    { \
        return node->hdr.kind == kAst##Kind_; \
    } \
    static inline struct Ast##Kind_ *AstGet##Kind_(struct AstType *node) \
    { \
        paw_assert(AstIs##Kind_(node)); \
        return &node->Kind_##_; \
    }
AST_TYPE_LIST(X)
#undef X

struct AstType *ast_new_type(struct Ast *ast);

inline static struct AstType *ast_new_ref_type(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstType *type, enum AstMutability mut)
{
    struct AstType *t = ast_new_type(ast);
    t->RefType_ = (struct AstRefType){
        .id = id,
        .span = span,
        .kind = kAstRefType,
        .type = type,
        .mut = mut,
    };
    ast_set_node(ast, id, t);
    return t;
}

inline static struct AstType *ast_new_path_type(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstPath path)
{
    struct AstType *t = ast_new_type(ast);
    t->PathType_ = (struct AstPathType){
        .id = id,
        .span = span,
        .kind = kAstPathType,
        .path = path,
    };
    ast_set_node(ast, id, t);
    return t;
}

inline static struct AstType *ast_new_slice_type(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstType *type)
{
    struct AstType *t = ast_new_type(ast);
    t->SliceType_ = (struct AstSliceType){
        .id = id,
        .span = span,
        .kind = kAstSliceType,
        .type = type,
    };
    ast_set_node(ast, id, t);
    return t;
}

inline static struct AstType *ast_new_array_type(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstType *type, struct AstExpr *length)
{
    struct AstType *t = ast_new_type(ast);
    t->ArrayType_ = (struct AstArrayType){
        .id = id,
        .span = span,
        .kind = kAstArrayType,
        .type = type,
        .length = length,
    };
    ast_set_node(ast, id, t);
    return t;
}

inline static struct AstType *ast_new_tuple_type(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstTypeList *types)
{
    struct AstType *t = ast_new_type(ast);
    t->TupleType_ = (struct AstTupleType){
        .id = id,
        .span = span,
        .kind = kAstTupleType,
        .types = types,
    };
    ast_set_node(ast, id, t);
    return t;
}

inline static struct AstType *ast_new_fn_type(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstTypeList *params, struct AstType *result)
{
    struct AstType *t = ast_new_type(ast);
    t->FnType_ = (struct AstFnType){
        .id = id,
        .span = span,
        .kind = kAstFnType,
        .params = params,
        .result = result,
    };
    ast_set_node(ast, id, t);
    return t;
}

inline static struct AstType *ast_new_projection_type(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstType *type, struct AstPath trait, struct Str const *name)
{
    struct AstType *t = ast_new_type(ast);
    t->ProjectionType_ = (struct AstProjectionType){
        .id = id,
        .span = span,
        .kind = kAstProjectionType,
        .type = type,
        .trait = trait,
        .name = name,
    };
    ast_set_node(ast, id, t);
    return t;
}

inline static struct AstType *ast_new_never_type(struct Ast *ast, struct SourceSpan span, NodeId id)
{
    struct AstType *t = ast_new_type(ast);
    t->NeverType_ = (struct AstNeverType){
        .id = id,
        .span = span,
        .kind = kAstNeverType,
    };
    ast_set_node(ast, id, t);
    return t;
}

inline static struct AstType *ast_new_infer_type(struct Ast *ast, struct SourceSpan span, NodeId id)
{
    struct AstType *t = ast_new_type(ast);
    t->InferType_ = (struct AstInferType){
        .id = id,
        .span = span,
        .kind = kAstInferType,
    };
    ast_set_node(ast, id, t);
    return t;
}

enum AstExprKind {
#define X(Kind_) kAst##Kind_,
    AST_EXPR_LIST(X)
#undef X
};

#define AST_EXPR_HEADER \
    NodeId id; \
    struct SourceSpan span; \
    enum AstExprKind kind : 8

struct AstExprHeader {
    AST_EXPR_HEADER;
};

struct AstPathExpr {
    AST_EXPR_HEADER;
    struct AstPath path;
};

struct AstParenExpr {
    AST_EXPR_HEADER;
    struct AstExpr *expr;
};

struct AstLiteralExpr {
    AST_EXPR_HEADER;
    enum AstLitKind {
        AST_LIT_BOOL,
        AST_LIT_CHAR,
        AST_LIT_INT,
        AST_LIT_FLOAT,
        AST_LIT_STR,
        AST_LIT_COMPOSITE,
        AST_LIT_ARRAY,
        AST_LIT_TUPLE,
    } lit_kind;

    union {
        paw_Bool b;
        paw_Char c;
        struct Str const *s;

        struct AstIntLit {
            paw_Int64 value;
            enum NumberSuffix suffix;
        } i;

        struct AstFloatLit {
            paw_Float64 value;
            enum NumberSuffix suffix;
        } f;

        struct AstCompositeLit {
            struct AstPath path;
            struct AstExprList *items;
        } composite;

        struct AstArrayLit {
            struct AstExprList *elems;
        } array;

        struct AstTupleLit {
            struct AstExprList *elems;
        } tuple;
    };
};

struct AstStringPart {
    paw_Bool is_str : 1;
    union {
        struct AstExpr *expr;
        struct {
            struct SourceSpan span;
            IrValue value;
        } str;
    };
};

struct AstStringExpr {
    AST_EXPR_HEADER;
    paw_Bool is_fstring : 1;
    struct AstStringList *parts;
};

struct AstClosureExpr {
    AST_EXPR_HEADER;
    DeclId did;
    struct AstDeclList *params;
    struct AstType *result;
    struct AstExpr *expr;
};

struct AstFieldExpr {
    AST_EXPR_HEADER;
    int fid;
    union {
        struct AstExpr *key;
        struct AstIdent ident;
    };
    struct AstExpr *value;
};

struct AstAddrOfExpr {
    AST_EXPR_HEADER;
    enum AstMutability mut;
    struct AstExpr *target;
};

struct AstUnOpExpr {
    AST_EXPR_HEADER;
    enum UnaryOp op : 8;
    struct AstExpr *target;
};

#define AST_IS_UNOP(Expr_, Kind_) (AstIsUnOpExpr(Expr_) && AstGetUnOpExpr(Expr_)->op == (Kind_))

struct AstRangeExpr {
    AST_EXPR_HEADER;
    paw_Bool is_inclusive : 1;
    struct AstExpr *lhs;
    struct AstExpr *rhs;
};

#define AST_IS_BINOP(Expr_, Kind_) (AstIsBinOpExpr(Expr_) && AstGetBinOpExpr(Expr_)->op == (Kind_))

struct AstBinOpExpr {
    AST_EXPR_HEADER;
    enum BinaryOp op : 8;
    struct AstExpr *lhs;
    struct AstExpr *rhs;
};

struct AstLogicalExpr {
    AST_EXPR_HEADER;
    paw_Bool is_and : 1;
    struct AstExpr *lhs;
    struct AstExpr *rhs;
};

struct AstSuffixedExpr {
    AST_EXPR_HEADER;
    struct AstExpr *target;
};

struct AstTryExpr {
    AST_EXPR_HEADER;
    struct AstExpr *target;
};

struct AstCallExpr {
    AST_EXPR_HEADER;
    struct AstExpr *target;
    struct AstExprList *args;
};

struct AstSelector {
    AST_EXPR_HEADER;
    paw_Bool is_index : 1;
    struct AstExpr *target;
    union {
        struct AstIdent ident;
        int index;
    };
};

struct AstIndex {
    AST_EXPR_HEADER;
    struct AstExpr *target;
    struct AstExpr *index;
};

struct AstConversionExpr {
    AST_EXPR_HEADER;
    struct AstExpr *from;
    struct AstType *to;
};

struct AstProjectionExpr {
    AST_EXPR_HEADER;
    struct AstType *type;
    struct AstPath trait;
    struct Str const *name;
};

struct AstAssignExpr {
    AST_EXPR_HEADER;
    struct AstExpr *lhs;
    struct AstExpr *rhs;
};

struct AstOpAssignExpr {
    AST_EXPR_HEADER;
    enum BinaryOp op : 8;
    struct AstExpr *lhs;
    struct AstExpr *rhs;
};

struct AstBlock {
    AST_EXPR_HEADER;
    struct AstStmtList *stmts;
    struct AstExpr *result;
};

struct AstReturnExpr {
    AST_EXPR_HEADER;
    struct AstExpr *expr;
};

struct AstIfExpr {
    AST_EXPR_HEADER;
    struct AstExpr *cond;
    struct AstExpr *then_arm;
    struct AstExpr *else_arm;
};

struct AstLoopExpr {
    AST_EXPR_HEADER;
    struct AstExpr *block;
};

struct AstWhileExpr {
    AST_EXPR_HEADER;
    struct AstExpr *cond;
    struct AstExpr *block;
};

struct AstJumpExpr {
    AST_EXPR_HEADER;
    enum JumpKind jump_kind;
};

struct AstForExpr {
    AST_EXPR_HEADER;
    struct AstPat *pat;
    struct AstExpr *target;
    struct AstExpr *block;
};

struct AstMatchArm {
    AST_EXPR_HEADER;
    struct AstPat *pat;
    struct AstExpr *guard;
    struct AstExpr *result;
};

struct AstMatchExpr {
    AST_EXPR_HEADER;
    struct AstExpr *target;
    struct AstExprList *arms;
};

struct AstExpr {
    union {
        struct AstExprHeader hdr;
#define X(Kind_) struct Ast##Kind_ Kind_##_;
        AST_EXPR_LIST(X)
#undef X
    };
};

#define X(Kind_) \
    static inline paw_Bool AstIs##Kind_(struct AstExpr const *node) \
    { \
        return node->hdr.kind == kAst##Kind_; \
    } \
    static inline struct Ast##Kind_ *AstGet##Kind_(struct AstExpr *node) \
    { \
        paw_assert(AstIs##Kind_(node)); \
        return &node->Kind_##_; \
    }
AST_EXPR_LIST(X)
#undef X

struct AstExpr *ast_new_expr(struct Ast *ast);

inline static struct AstExpr *ast_new_paren_expr(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstExpr *expr)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->ParenExpr_ = (struct AstParenExpr){
        .id = id,
        .span = span,
        .kind = kAstParenExpr,
        .expr = expr,
    };
    ast_set_node(ast, id, e);
    return e;
}

static struct AstExpr *ast_new_bool_lit(struct Ast *ast, struct SourceSpan span, NodeId id, paw_Bool value)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->LiteralExpr_ = (struct AstLiteralExpr){
        .id = id,
        .span = span,
        .kind = kAstLiteralExpr,
        .lit_kind = AST_LIT_BOOL,
        .b = value,
    };
    ast_set_node(ast, id, e);
    return e;
}

static struct AstExpr *ast_new_char_lit(struct Ast *ast, struct SourceSpan span, NodeId id, paw_Char value)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->LiteralExpr_ = (struct AstLiteralExpr){
        .id = id,
        .span = span,
        .kind = kAstLiteralExpr,
        .lit_kind = AST_LIT_CHAR,
        .c = value,
    };
    ast_set_node(ast, id, e);
    return e;
}

static struct AstExpr *ast_new_int_lit(struct Ast *ast, struct SourceSpan span, NodeId id, paw_Int value, enum NumberSuffix suffix)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->LiteralExpr_ = (struct AstLiteralExpr){
        .id = id,
        .span = span,
        .kind = kAstLiteralExpr,
        .lit_kind = AST_LIT_INT,
        .i.value = value,
        .i.suffix = suffix,
    };
    ast_set_node(ast, id, e);
    return e;
}

static struct AstExpr *ast_new_float_lit(struct Ast *ast, struct SourceSpan span, NodeId id, paw_Float value, enum NumberSuffix suffix)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->LiteralExpr_ = (struct AstLiteralExpr){
        .id = id,
        .span = span,
        .kind = kAstLiteralExpr,
        .lit_kind = AST_LIT_FLOAT,
        .f.value = value,
        .f.suffix = suffix,
    };
    ast_set_node(ast, id, e);
    return e;
}

static struct AstExpr *ast_new_str_lit(struct Ast *ast, struct SourceSpan span, NodeId id, struct Str const *value)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->LiteralExpr_ = (struct AstLiteralExpr){
        .id = id,
        .span = span,
        .kind = kAstLiteralExpr,
        .lit_kind = AST_LIT_STR,
        .s = value,
    };
    ast_set_node(ast, id, e);
    return e;
}


inline static struct AstExpr *ast_new_composite_lit(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstPath path, struct AstExprList *items)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->LiteralExpr_ = (struct AstLiteralExpr){
        .id = id,
        .span = span,
        .kind = kAstLiteralExpr,
        .lit_kind = AST_LIT_COMPOSITE,
        .composite.path = path,
        .composite.items = items,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_array_lit(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstExprList *elems)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->LiteralExpr_ = (struct AstLiteralExpr){
        .id = id,
        .span = span,
        .kind = kAstLiteralExpr,
        .lit_kind = AST_LIT_ARRAY,
        .array.elems = elems,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_tuple_lit(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstExprList *elems)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->LiteralExpr_ = (struct AstLiteralExpr){
        .id = id,
        .span = span,
        .kind = kAstLiteralExpr,
        .lit_kind = AST_LIT_TUPLE,
        .tuple.elems = elems,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_logical_expr(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstExpr *lhs, struct AstExpr *rhs, paw_Bool is_and)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->LogicalExpr_ = (struct AstLogicalExpr){
        .id = id,
        .span = span,
        .kind = kAstLogicalExpr,
        .lhs = lhs,
        .rhs = rhs,
        .is_and = is_and,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_path_expr(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstPath path)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->PathExpr_ = (struct AstPathExpr){
        .id = id,
        .span = span,
        .kind = kAstPathExpr,
        .path = path,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_try_expr(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstExpr *target)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->TryExpr_ = (struct AstTryExpr){
        .id = id,
        .span = span,
        .kind = kAstTryExpr,
        .target = target,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_addrof_expr(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstExpr *target, enum AstMutability mut)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->AddrOfExpr_ = (struct AstAddrOfExpr){
        .id = id,
        .span = span,
        .kind = kAstAddrOfExpr,
        .mut = mut,
        .target = target,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_unop_expr(struct Ast *ast, struct SourceSpan span, NodeId id, enum UnaryOp op, struct AstExpr *target)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->UnOpExpr_ = (struct AstUnOpExpr){
        .id = id,
        .span = span,
        .kind = kAstUnOpExpr,
        .op = op,
        .target = target,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_range_expr(struct Ast *ast, struct SourceSpan span, NodeId id, paw_Bool is_inclusive, struct AstExpr *lhs, struct AstExpr *rhs)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->RangeExpr_ = (struct AstRangeExpr){
        .id = id,
        .span = span,
        .kind = kAstRangeExpr,
        .is_inclusive = is_inclusive,
        .lhs = lhs,
        .rhs = rhs,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_binop_expr(struct Ast *ast, struct SourceSpan span, NodeId id, enum BinaryOp op, struct AstExpr *lhs, struct AstExpr *rhs)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->BinOpExpr_ = (struct AstBinOpExpr){
        .id = id,
        .span = span,
        .kind = kAstBinOpExpr,
        .op = op,
        .lhs = lhs,
        .rhs = rhs,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_string_expr(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstStringList *parts)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->StringExpr_ = (struct AstStringExpr){
        .id = id,
        .span = span,
        .kind = kAstStringExpr,
        .parts = parts,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_closure_expr(struct Ast *ast, struct SourceSpan span, NodeId id, DeclId did, struct AstDeclList *params, struct AstType *result, struct AstExpr *expr)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->ClosureExpr_ = (struct AstClosureExpr){
        .id = id,
        .did = did,
        .span = span,
        .kind = kAstClosureExpr,
        .params = params,
        .result = result,
        .expr = expr,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_projection_expr(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstType *type, struct AstPath trait, struct Str const *name)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->ProjectionExpr_ = (struct AstProjectionExpr){
        .id = id,
        .span = span,
        .kind = kAstProjectionExpr,
        .type = type,
        .trait = trait,
        .name = name,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_conversion_expr(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstExpr *from, struct AstType *to)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->ConversionExpr_ = (struct AstConversionExpr){
        .id = id,
        .span = span,
        .kind = kAstConversionExpr,
        .from = from,
        .to = to,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_call_expr(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstExpr *target, struct AstExprList *args)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->CallExpr_ = (struct AstCallExpr){
        .id = id,
        .span = span,
        .kind = kAstCallExpr,
        .target = target,
        .args = args,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_index(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstExpr *target, struct AstExpr *index)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->Index_ = (struct AstIndex){
        .id = id,
        .span = span,
        .kind = kAstIndex,
        .target = target,
        .index = index,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_name_selector(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstExpr *target, struct AstIdent ident)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->Selector_ = (struct AstSelector){
        .id = id,
        .span = span,
        .kind = kAstSelector,
        .is_index = PAW_FALSE,
        .target = target,
        .ident = ident,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_index_selector(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstExpr *target, int index)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->Selector_ = (struct AstSelector){
        .id = id,
        .span = span,
        .kind = kAstSelector,
        .is_index = PAW_TRUE,
        .target = target,
        .index = index,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_named_field_expr(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstIdent ident, struct AstExpr *value, int fid)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->FieldExpr_ = (struct AstFieldExpr){
        .id = id,
        .span = span,
        .kind = kAstFieldExpr,
        .ident = ident,
        .value = value,
        .fid = fid,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_keyed_field_expr(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstExpr *key, struct AstExpr *value)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->FieldExpr_ = (struct AstFieldExpr){
        .id = id,
        .span = span,
        .kind = kAstFieldExpr,
        .key = key,
        .value = value,
        .fid = -1,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_assign_expr(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstExpr *lhs, struct AstExpr *rhs)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->AssignExpr_ = (struct AstAssignExpr){
        .id = id,
        .span = span,
        .kind = kAstAssignExpr,
        .lhs = lhs,
        .rhs = rhs,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_op_assign_expr(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstExpr *lhs, struct AstExpr *rhs, enum BinaryOp op)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->OpAssignExpr_ = (struct AstOpAssignExpr){
        .id = id,
        .span = span,
        .kind = kAstOpAssignExpr,
        .op = op,
        .lhs = lhs,
        .rhs = rhs,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_block(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstStmtList *stmts, struct AstExpr *result)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->Block_ = (struct AstBlock){
        .id = id,
        .span = span,
        .kind = kAstBlock,
        .stmts = stmts,
        .result = result,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_if_expr(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstExpr *cond, struct AstExpr *then_arm, struct AstExpr *else_arm)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->IfExpr_ = (struct AstIfExpr){
        .id = id,
        .span = span,
        .kind = kAstIfExpr,
        .cond = cond,
        .then_arm = then_arm,
        .else_arm = else_arm,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_for_expr(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstPat *pat, struct AstExpr *target, struct AstExpr *block)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->ForExpr_ = (struct AstForExpr){
        .id = id,
        .span = span,
        .kind = kAstForExpr,
        .pat = pat,
        .target = target,
        .block = block,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_loop_expr(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstExpr *block)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->LoopExpr_ = (struct AstLoopExpr){
        .id = id,
        .span = span,
        .kind = kAstLoopExpr,
        .block = block,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_while_expr(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstExpr *cond, struct AstExpr *block)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->WhileExpr_ = (struct AstWhileExpr){
        .id = id,
        .span = span,
        .kind = kAstWhileExpr,
        .cond = cond,
        .block = block,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_jump_expr(struct Ast *ast, struct SourceSpan span, NodeId id, enum JumpKind jump_kind)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->JumpExpr_ = (struct AstJumpExpr){
        .id = id,
        .span = span,
        .kind = kAstJumpExpr,
        .jump_kind = jump_kind,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_return_expr(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstExpr *expr)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->ReturnExpr_ = (struct AstReturnExpr){
        .id = id,
        .span = span,
        .kind = kAstReturnExpr,
        .expr = expr,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_match_arm(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstPat *pat, struct AstExpr *guard, struct AstExpr *result)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->MatchArm_ = (struct AstMatchArm){
        .id = id,
        .span = span,
        .kind = kAstMatchArm,
        .pat = pat,
        .guard = guard,
        .result = result,
    };
    ast_set_node(ast, id, e);
    return e;
}

inline static struct AstExpr *ast_new_match_expr(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstExpr *target, struct AstExprList *arms)
{
    struct AstExpr *e = ast_new_expr(ast);
    e->MatchExpr_ = (struct AstMatchExpr){
        .id = id,
        .span = span,
        .kind = kAstMatchExpr,
        .target = target,
        .arms = arms,
    };
    ast_set_node(ast, id, e);
    return e;
}

enum AstPatKind {
#define X(Kind_) kAst##Kind_,
    AST_PAT_LIST(X)
#undef X
};

#define AST_PAT_HEADER \
    NodeId id; \
    struct SourceSpan span; \
    enum AstPatKind kind : 8

struct AstPatHeader {
    AST_PAT_HEADER;
};

struct AstOrPat {
    AST_PAT_HEADER;
    struct AstPatList *pats;
};

// TODO: call this AstPtrPat which better represents the situation of matching on a pointer
struct AstDerefPat {
    AST_PAT_HEADER;
    enum AstMutability mut;
    struct AstPat *pointee;
};

struct AstFieldPat {
    AST_PAT_HEADER;
    struct AstIdent ident;
    struct AstPat *pat;
};

struct AstStructPat {
    AST_PAT_HEADER;
    struct AstPath path;
    struct AstPatList *fields;
};

struct AstVariantPat {
    AST_PAT_HEADER;
    struct AstPath path;
    struct AstPatList *fields;
};

struct AstTuplePat {
    AST_PAT_HEADER;
    struct AstPatList *elems;
};

struct AstIdentPat {
    AST_PAT_HEADER;
    paw_Bool is_ref : 1;
    enum AstMutability ref_mut;
    enum AstMutability mut;
    struct AstIdent ident;
};

struct AstPathPat {
    AST_PAT_HEADER;
    struct AstPath path;
};

struct AstWildcardPat {
    AST_PAT_HEADER;
};

struct AstLiteralPat {
    AST_PAT_HEADER;
    struct AstExpr *expr;
};

struct AstPat {
    union {
        struct AstPatHeader hdr;
#define X(Kind_) struct Ast##Kind_ Kind_##_;
        AST_PAT_LIST(X)
#undef X
    };
};

#define X(Kind_) \
    static inline paw_Bool AstIs##Kind_(struct AstPat const *node) \
    { \
        return node->hdr.kind == kAst##Kind_; \
    } \
    static inline struct Ast##Kind_ *AstGet##Kind_(struct AstPat *node) \
    { \
        paw_assert(AstIs##Kind_(node)); \
        return &node->Kind_##_; \
    }
AST_PAT_LIST(X)
#undef X

struct AstPat *ast_new_pat(struct Ast *ast);

inline static struct AstPat *ast_new_or_pat(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstPatList *pats)
{
    struct AstPat *p = ast_new_pat(ast);
    p->OrPat_ = (struct AstOrPat){
        .id = id,
        .span = span,
        .kind = kAstOrPat,
        .pats = pats,
    };
    ast_set_node(ast, id, p);
    return p;
}

inline static struct AstPat *ast_new_deref_pat(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstPat *pointee, enum AstMutability mut)
{
    struct AstPat *p = ast_new_pat(ast);
    p->DerefPat_ = (struct AstDerefPat){
        .id = id,
        .span = span,
        .kind = kAstDerefPat,
        .mut = mut,
        .pointee = pointee,
    };
    ast_set_node(ast, id, p);
    return p;
}

inline static struct AstPat *ast_new_field_pat(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstIdent ident, struct AstPat *pat)
{
    struct AstPat *p = ast_new_pat(ast);
    p->FieldPat_ = (struct AstFieldPat){
        .id = id,
        .span = span,
        .kind = kAstFieldPat,
        .ident = ident,
        .pat = pat,
    };
    ast_set_node(ast, id, p);
    return p;
}

inline static struct AstPat *ast_new_struct_pat(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstPath path, struct AstPatList *fields)
{
    struct AstPat *p = ast_new_pat(ast);
    p->StructPat_ = (struct AstStructPat){
        .id = id,
        .span = span,
        .kind = kAstStructPat,
        .path = path,
        .fields = fields,
    };
    ast_set_node(ast, id, p);
    return p;
}

inline static struct AstPat *ast_new_variant_pat(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstPath path, struct AstPatList *fields)
{
    struct AstPat *p = ast_new_pat(ast);
    p->VariantPat_ = (struct AstVariantPat){
        .id = id,
        .span = span,
        .kind = kAstVariantPat,
        .path = path,
        .fields = fields,
    };
    ast_set_node(ast, id, p);
    return p;
}

inline static struct AstPat *ast_new_tuple_pat(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstPatList *elems)
{
    struct AstPat *p = ast_new_pat(ast);
    p->TuplePat_ = (struct AstTuplePat){
        .id = id,
        .span = span,
        .kind = kAstTuplePat,
        .elems = elems,
    };
    ast_set_node(ast, id, p);
    return p;
}

inline static struct AstPat *ast_new_binding_pat(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstIdent ident, enum AstMutability mut, paw_Bool is_ref, enum AstMutability ref_mut)
{
    struct AstPat *p = ast_new_pat(ast);
    p->IdentPat_ = (struct AstIdentPat){
        .id = id,
        .span = span,
        .kind = kAstIdentPat,
        .ident = ident,
        .is_ref = is_ref,
        .ref_mut = ref_mut,
        .mut = mut,
    };
    ast_set_node(ast, id, p);
    return p;
}

inline static struct AstPat *ast_new_ident_pat(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstIdent ident)
{
    struct AstPat *p = ast_new_pat(ast);
    p->IdentPat_ = (struct AstIdentPat){
        .id = id,
        .span = span,
        .kind = kAstIdentPat,
        .ident = ident,
    };
    ast_set_node(ast, id, p);
    return p;
}

inline static struct AstPat *ast_new_path_pat(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstPath path)
{
    struct AstPat *p = ast_new_pat(ast);
    p->PathPat_ = (struct AstPathPat){
        .id = id,
        .span = span,
        .kind = kAstPathPat,
        .path = path,
    };
    ast_set_node(ast, id, p);
    return p;
}

inline static struct AstPat *ast_new_wildcard_pat(struct Ast *ast, struct SourceSpan span, NodeId id)
{
    struct AstPat *p = ast_new_pat(ast);
    p->WildcardPat_ = (struct AstWildcardPat){
        .id = id,
        .span = span,
        .kind = kAstWildcardPat,
    };
    ast_set_node(ast, id, p);
    return p;
}

inline static struct AstPat *ast_new_literal_pat(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstExpr *expr)
{
    struct AstPat *p = ast_new_pat(ast);
    p->LiteralPat_ = (struct AstLiteralPat){
        .id = id,
        .span = span,
        .kind = kAstLiteralPat,
        .expr = expr,
    };
    ast_set_node(ast, id, p);
    return p;
}

enum AstStmtKind {
#define X(Kind_) kAst##Kind_,
    AST_STMT_LIST(X)
#undef X
};

#define AST_STMT_HEADER \
    NodeId id; \
    struct SourceSpan span; \
    enum AstStmtKind kind : 8

struct AstStmtHeader {
    AST_STMT_HEADER;
};

struct AstLetStmt {
    AST_STMT_HEADER;
    struct AstPat *pat;
    struct AstType *tag;
    struct AstExpr *init;
};

struct AstDeclStmt {
    AST_STMT_HEADER;
    struct AstDecl *decl;
};

struct AstExprStmt {
    AST_STMT_HEADER;
    paw_Bool ends_block : 1;
    struct AstExpr *expr;
};

struct AstStmt {
    union {
        struct AstStmtHeader hdr;
#define X(Kind_) struct Ast##Kind_ Kind_##_;
        AST_STMT_LIST(X)
#undef X
    };
};

#define X(Kind_) \
    static inline paw_Bool AstIs##Kind_(struct AstStmt const *node) \
    { \
        return node->hdr.kind == kAst##Kind_; \
    } \
    static inline struct Ast##Kind_ *AstGet##Kind_(struct AstStmt *node) \
    { \
        paw_assert(AstIs##Kind_(node)); \
        return &node->Kind_##_; \
    }
AST_STMT_LIST(X)
#undef X

struct AstStmt *ast_new_stmt(struct Ast *ast);

inline static struct AstStmt *ast_new_let_stmt(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstPat *pat, struct AstType *tag, struct AstExpr *init)
{
    struct AstStmt *s = ast_new_stmt(ast);
    s->LetStmt_ = (struct AstLetStmt){
        .id = id,
        .span = span,
        .kind = kAstLetStmt,
        .pat = pat,
        .tag = tag,
        .init = init,
    };
    ast_set_node(ast, id, s);
    return s;
}

static struct AstStmt *ast_new_expr_stmt(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstExpr *expr)
{
    struct AstStmt *s = ast_new_stmt(ast);
    s->ExprStmt_ = (struct AstExprStmt){
        .id = id,
        .span = span,
        .kind = kAstExprStmt,
        .expr = expr,
    };
    ast_set_node(ast, id, s);
    return s;
}

static struct AstStmt *ast_new_decl_stmt(struct Ast *ast, struct SourceSpan span, NodeId id, struct AstDecl *decl)
{
    struct AstStmt *s = ast_new_stmt(ast);
    s->DeclStmt_ = (struct AstDeclStmt){
        .id = id,
        .span = span,
        .kind = kAstDeclStmt,
        .decl = decl,
    };
    ast_set_node(ast, id, s);
    return s;
}

struct Ast {
    struct AstDeclList *modules;
    struct AstNodeMap *nodes;
    struct Compiler *C;
    struct Pool *pool;
    struct Allocator a;
    paw_Env *P;
    int node_count;
};

#define AST_CAST_DECL(x) CAST(struct AstDecl *, x)
#define AST_CAST_EXPR(x) CAST(struct AstExpr *, x)
#define AST_CAST_STMT(x) CAST(struct AstStmt *, x)
#define AST_CAST_PAT(x) CAST(struct AstPat *, x)

DEFINE_LIST(AstDeclList, struct AstDecl *)
DEFINE_LIST(AstExprList, struct AstExpr *)
DEFINE_LIST(AstTypeList, struct AstType *)
DEFINE_LIST(AstStmtList, struct AstStmt *)
DEFINE_LIST(AstPatList, struct AstPat *)
DEFINE_LIST(AstStringList, struct AstStringPart)
DEFINE_LIST(AstSegments, struct AstSegment)
DEFINE_LIST(AstBoundList, struct AstGenericBound)
DEFINE_LIST(AstGenericArgs, struct AstGenericArg)

struct Ast *ast_new(struct Compiler *C);
void ast_free(struct Ast *ast);

DEFINE_MAP(AstNodeMap, P_ID_HASH, P_ID_EQUALS, NodeId, void *)

static inline void ast_set_node(struct Ast *ast, NodeId id, void *node)
{
    paw_assert(id.value > 0);
    paw_Bool const replaced = AstNodeMap_insert(ast->nodes, id, node);
    paw_assert(!replaced); PAW_UNUSED(replaced);
}

static inline void *ast_get_node(struct Ast *ast, NodeId id)
{
    paw_assert(id.value > 0);
    return *AstNodeMap_get(ast->nodes, id);
}

static inline void ast_path_init(struct Ast *ast, struct AstPath *ppath, struct SourceSpan span)
{
    *ppath = (struct AstPath){
        .segments = AstSegments_new(ALLOCATOR_OF(ast)),
        .span = span,
    };
}

inline static struct AstSegment *ast_add_segment(struct Ast *ast, struct AstSegments *segments, struct SourceSpan span, NodeId id, struct AstIdent ident, struct AstGenericArgs *args)
{
    AstSegments_push(segments, (struct AstSegment){
                                .id = id,
                                .span = span,
                                .args = args,
                                .ident = ident,
                            });
    return &LIST_LAST(segments);
}

#define AST_KINDOF(x) ((x)->hdr.kind)


struct AstVisitor {
    struct Ast *ast;
    void *ud;

    paw_Bool (*VisitPath)(struct AstVisitor *V, struct AstPath *path);
    paw_Bool (*VisitSegment)(struct AstVisitor *V, struct AstSegment *seg);
    paw_Bool (*VisitExpr)(struct AstVisitor *V, struct AstExpr *node);
    paw_Bool (*VisitStmt)(struct AstVisitor *V, struct AstStmt *node);
    paw_Bool (*VisitDecl)(struct AstVisitor *V, struct AstDecl *node);
    paw_Bool (*VisitType)(struct AstVisitor *V, struct AstType *node);
    paw_Bool (*VisitPat)(struct AstVisitor *V, struct AstPat *node);

    void (*PostVisitPath)(struct AstVisitor *V, struct AstPath *node);
    void (*PostVisitSegment)(struct AstVisitor *V, struct AstSegment *node);
    void (*PostVisitExpr)(struct AstVisitor *V, struct AstExpr *node);
    void (*PostVisitStmt)(struct AstVisitor *V, struct AstStmt *node);
    void (*PostVisitDecl)(struct AstVisitor *V, struct AstDecl *node);
    void (*PostVisitType)(struct AstVisitor *V, struct AstType *node);
    void (*PostVisitPat)(struct AstVisitor *V, struct AstPat *node);

#define X(Kind_) \
        paw_Bool (*Visit##Kind_)(struct AstVisitor * V, struct Ast##Kind_ * node); \
        void (*PostVisit##Kind_)(struct AstVisitor * V, struct Ast##Kind_ * node);
    AST_EXPR_LIST(X)
    AST_DECL_LIST(X)
    AST_STMT_LIST(X)
    AST_TYPE_LIST(X)
    AST_PAT_LIST(X)
#undef X
};

void ast_visitor_init(struct AstVisitor *V, struct Ast *ast, void *ud);

// Visitor entrypoints for each kind of AST node:
void ast_visit_expr(struct AstVisitor *V, struct AstExpr *node);
void ast_visit_stmt(struct AstVisitor *V, struct AstStmt *node);
void ast_visit_decl(struct AstVisitor *V, struct AstDecl *node);
void ast_visit_type(struct AstVisitor *V, struct AstType *node);
void ast_visit_pat(struct AstVisitor *V, struct AstPat *node);
void ast_visit_expr_list(struct AstVisitor *V, struct AstExprList *list);
void ast_visit_stmt_list(struct AstVisitor *V, struct AstStmtList *list);
void ast_visit_decl_list(struct AstVisitor *V, struct AstDeclList *list);
void ast_visit_type_list(struct AstVisitor *V, struct AstTypeList *list);
void ast_visit_pat_list(struct AstVisitor *V, struct AstPatList *list);
void ast_visit_generic_arg(struct AstVisitor *V, struct AstGenericArg arg);
void ast_visit_generic_args(struct AstVisitor *V, struct AstGenericArgs *list);


struct Str const *ast_print_type_path(struct Ast *ast, struct AstPath path);
struct Str const *ast_print_value_path(struct Ast *ast, struct AstPath path);

char const *ast_print_path(struct Ast *ast, struct AstPath path);
char const *ast_dump(struct Ast *ast);


static inline paw_Bool ast_is_unit_struct(struct AstAdtDecl const *d)
{
    if (d->is_struct) {
        struct AstVariantDecl *v = AstGetVariantDecl(LIST_FIRST(d->variants));
        return v->fields->count == 0;
    }
    return PAW_FALSE;
}

#endif // PAW_AST_H
