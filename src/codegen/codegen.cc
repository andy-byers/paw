// Copyright (c) 2024, The paw Authors. All rights reserved.
// This source code is licensed under the MIT License, which can be found in
// LICENSE.md. See AUTHORS.md for a list of contributor names.
//
// TODO: Prevent reference arguments from being captured in closures
// TODO: For enum, use strictest alignment among all variants

#include <cstdio>
#include <cstdlib>
#include <functional>
#include <memory>
#include <string>

#include <llvm/Analysis/ConstantFolding.h>
#include <llvm/IR/BasicBlock.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/DIBuilder.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/LegacyPassManager.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/Type.h>
#include <llvm/IR/Verifier.h>
#include <llvm/MC/TargetRegistry.h>
#include <llvm/Passes/PassBuilder.h>
#include <llvm/Support/FileSystem.h>
#include <llvm/Support/TargetSelect.h>
#include <llvm/Support/raw_ostream.h>
#include <llvm/Support/raw_os_ostream.h>
#include <llvm/Target/TargetMachine.h>
#include <llvm/Target/TargetOptions.h>
#include <llvm/TargetParser/Host.h>
#include <llvm/Transforms/Instrumentation/AddressSanitizer.h>
#include <llvm/Transforms/Instrumentation/SanitizerCoverage.h>
#include <llvm/Transforms/Utils/Cloning.h>
#include <llvm/Transforms/Utils/ModuleUtils.h>

#include "codegen.h"
#include "abi.h"
#include "context.h"
#include "linker.h"
#include "state.h"
#include "type.h"

#include "compiler/glue.h"
#include "compiler/mangle.h"
#include "common/util.h"
#include "ir/instantiate.h"
#include "ir/type.h"
#include "mir/mir.h"


namespace paw::cg {

template<class Ty>
static Ty *cast(Type *type)
{
    if (std::is_same_v<Ty, UnitType>) {
        paw_assert(type->is_unit_type());
    } else if (std::is_same_v<Ty, BoolType>) {
        paw_assert(type->is_bool_type());
    } else if (std::is_same_v<Ty, CharType>) {
        paw_assert(type->is_char_type());
    } else if (std::is_same_v<Ty, IntType>) {
        paw_assert(type->is_int_type());
    } else if (std::is_same_v<Ty, FloatType>) {
        paw_assert(type->is_float_type());
    } else if (std::is_same_v<Ty, StrType>) {
        paw_assert(type->is_str_type());
    } else if (std::is_same_v<Ty, ArrayType>) {
        paw_assert(type->is_array_type());
    } else if (std::is_same_v<Ty, FnType>) {
        paw_assert(type->is_fn_type());
    } else if (std::is_same_v<Ty, ObjectType>) {
        paw_assert(type->is_object_type());
    }
    return (Ty *)type;
}

static std::string mangle_mir_name(Mir const *mir)
{
    Annotation annotation;
    if (pawP_check_extern(mir->C, mir->annotations, &annotation)) {
        if (annotation.has_value) {
            // #[extern = "function_name"]
            paw_assert(annotation.kind == BUILTIN_STR);
            return to_string((::Str const *)annotation.value.p);
        }
    }

    return to_string(mangle_type(mir->C, mir->type));
}

static std::string mangle_internal_method_name(Compiler *C, IrType *self, std::string name)
{
    return to_string(mangle_type(C, self))
            + std::to_string(name.size())
            + name;
}

static bool has_annotation(Compiler *C, Annotations const *annotations, char const *name)
{
    if (annotations != nullptr) {
        for (int i = 0; i < annotations->count; ++i) {
            Annotation const a = annotations->data[i];
            if (pawS_eq(a.name, SCAN_STR(C, name)))
                return true;
        }
    }
    return false;
}


template<class Value>
class IrTypeHashMap {
public:
    explicit IrTypeHashMap(Compiler &C)
        : C(&C)
    {
    }

    virtual ~IrTypeHashMap() = default;

    Value &operator[](IrType *key)
    {
        return types_[key];
    }

    Value *lookup(IrType *key)
    {
        auto const itr = types_.find(key);
        return itr != end(types_)
            ? &itr->second
            : nullptr;
    }

    Value const *lookup(IrType *key) const
    {
        auto const itr = types_.find(key);
        return itr != end(types_)
            ? &itr->second
            : nullptr;
    }

    template<class V>
    Value &insert(IrType *key, V &&value)
    {
        auto const [iter, inserted] = types_.insert({key, std::forward<V>(value)});
        paw_assert(inserted); // must be unique
        return iter->second;
    }

private:
    Compiler *C;

    std::function<unsigned long(IrType *)> type_hash_ = [](auto *type) {
        return ir_type_hash(type);
    };

    std::function<bool(IrType *, IrType *)> type_equals_ = [](auto *lhs, auto *rhs) {
        return ir_type_equals(lhs, rhs);
    };

    std::unordered_map<
        IrType *,
        Value,
        decltype(type_hash_),
        decltype(type_equals_)
    > types_{0, type_hash_, type_equals_};
};


class CodeGenerator;

class TypeTranslator {
public:
    explicit TypeTranslator(CodeGenerator &G, IrTypeHashMap<Type *> &types);

    Type *translate_type(IrType *irtype);
    Type *get_or_create_type(IrType *irtype);

private:
    ObjectType *create_env_type(IrType *irtype);

    Type *create_type(IrType *irtype)
    {
        switch (IR_KINDOF(irtype)) {
            case kIrNever:
            case kIrUnit:
                return X->get_unit_type();
            case kIrBool:
                return X->get_bool_type();
            case kIrChar:
                return X->get_char_type();
            case kIrInt:
                switch (IR_INT_KIND(irtype)) {
                    case IR_INT8:
                        return X->get_int_type(IntKind::INT8);
                    case IR_UINT8:
                        return X->get_int_type(IntKind::UINT8);
                    case IR_INT16:
                        return X->get_int_type(IntKind::INT16);
                    case IR_UINT16:
                        return X->get_int_type(IntKind::UINT16);
                    case IR_INT32:
                        return X->get_int_type(IntKind::INT32);
                    case IR_UINT32:
                        return X->get_int_type(IntKind::UINT32);
                    case IR_INT64:
                        return X->get_int_type(IntKind::INT64);
                    case IR_UINT64:
                        return X->get_int_type(IntKind::UINT64);
                    case IR_ISIZE:
                        return X->get_int_type(IntKind::ISIZE);
                    case IR_USIZE:
                        return X->get_int_type(IntKind::USIZE);
                }
            case kIrFloat:
                switch (IR_FLOAT_KIND(irtype)) {
                    case IR_FLOAT32:
                        return X->get_float_type(FloatKind::FLOAT32);
                    case IR_FLOAT64:
                        return X->get_float_type(FloatKind::FLOAT64);
                }
            case kIrPtr:
                return create_ptr_type(ir_deref(irtype));
            case kIrString:
                return X->get_str_type();
            case kIrSlice:
                return create_slice_type(irtype);
            case kIrTuple:
                return create_tuple_type(irtype);
            case kIrArray:
                return create_array_type(irtype);
            case kIrAdt:
                return create_adt(irtype);
            default:
                paw_assert(IR_IS_FUNC_TYPE(irtype));
                return create_fn_type(irtype);
        }
    }

    Type *create_fn_type(IrType *irtype);

    Type *create_tuple_type(IrType *irtype)
    {
        auto const field_types = get_or_create_types(IrGetTuple(irtype)->elems);
        return X->get_tuple_type(field_types);
    }

    Type *create_ptr_type(IrType *pointee)
    {
        return X->get_ptr_type(ir_is_dynsized_type(C, pointee)
                ? get_or_create_type(pointee) : NULL);
    }

    Type *create_array_type(IrType *irtype)
    {
        auto const *t = IrGetArray(irtype);
        paw_assert(t->length->kind == IR_CONST_VALUE);
        auto const length = t->length->value;
        paw_assert(IrIsInt(length.type));
        return X->get_array_type(
                    get_or_create_type(t->type),
                    uint64_t(length.value.usize));
    }

    Type *create_slice_type(IrType *irtype)
    {
        auto const elem_type = get_or_create_type(IrGetSlice(irtype)->type);
        return X->get_slice_type(elem_type);
    }

    bool is_method_type(IrType *irtype)
    {
        if (irtype->hdr.kind == kIrSignature && ir_get_context(C, irtype) != nullptr) {
            auto const *def = ir_get_fn_def(C, IR_TYPE_DID(irtype));
            if (def->params->count > 0) {
                auto const *name = def->params->data[0].name;
                return pawS_eq(name, SCAN_STR(C, "self"));
            }
        }
        return false;
    }

    Type *define_enum_type(IrType *irtype)
    {
        auto const *def = ir_get_adt_def(C, IR_TYPE_DID(irtype));
        paw_assert(def->variants->count > 0);

        std::vector<ObjectType::FieldTypes> variant_types(unsigned(def->variants->count));
        for (int i = 0; i < def->variants->count; ++i) {
            auto *field_irtypes = instantiate_variant_fields(C, &irtype->Adt_, i);
            auto field_types = get_or_create_types(field_irtypes);
            variant_types[unsigned(i)] = field_types;
        }

        return X->get_object_type(variant_types);
    }

    Type *create_adt(IrType *irtype)
    {
        auto const *def = ir_get_adt_def(C, IR_TYPE_DID(irtype));
        auto variant_types = create_adt_variants(irtype, def->variants->count);
        return X->get_object_type(variant_types);
    }

    std::vector<ObjectType::FieldTypes> create_adt_variants(IrType *irtype, int num_variants)
    {
        std::vector<ObjectType::FieldTypes> variant_types;
        for (int discr = 0; discr < num_variants; ++discr) {
            auto const *field_irtypes = instantiate_variant_fields(C, IrGetAdt(irtype), discr);
            auto field_types = get_or_create_types(field_irtypes);
            variant_types.push_back(field_types);
        }
        return variant_types;
    }

    std::vector<Type *> get_or_create_types(IrTypeList const *irtypes)
    {
        std::vector<Type *> types;
        types.reserve(size_t(irtypes->count));
        LIST_XFOREACH (irtypes, IrType *const, p)
            types.push_back(get_or_create_type(*p));
        return types;
    }

    CodeGenerator *G;
    Compiler *C;
    Context *X;

    IrTypeHashMap<Type *> *types_;
};


class CodeGenerator;

class PawState final: public State {
public:
    friend class CodeGenerator;

    explicit PawState(CodeGenerator &G, Fn *fn, Mir const *mir, PawState *outer);
    ~PawState();

    PawState(PawState const &) = delete;
    PawState &operator=(PawState const &) = delete;

    void set_raw_value(MirRegister r, llvm::Value *value)
    {
        values_.at(unsigned(r.value)) = value;
    }

    llvm::Value *get_raw_value(MirRegister r) const
    {
        return values_.at(unsigned(r.value));
    }

    llvm::Value *get_upvalue_ptr(unsigned index);

private:
    CodeGenerator *G;
    llvm::IRBuilder<> *B;

    Mir const *mir_;
    MirBlock current_;

    llvm::BasicBlock *before_block_;
    PawState *outer_;

    std::vector<llvm::BasicBlock *> blocks_;
    std::vector<llvm::Value *> values_;
    std::vector<llvm::Value *> constants_;
    std::vector<llvm::Value *> captured_;
    std::vector<llvm::Value *> upvalues_;
    llvm::Value *env_;
};

static void remove_global_if_exists(llvm::Module &M, std::string name)
{
    auto *gv = M.getNamedGlobal(name);
    if (gv != nullptr) gv->eraseFromParent();
}

static void remove_function_if_exists(llvm::Module &M, std::string name)
{
    auto *fn = M.getFunction(name);
    if (fn != nullptr) fn->eraseFromParent();
}

static void fatal_error(std::string const &message)
{
    llvm::errs() << message << '\n';
    std::exit(EXIT_FAILURE);
}

template<class IR, class Target>
static void print_ir(IR const &ir, std::ostream &os)
{
    llvm::raw_os_ostream ros(os);
    ir.print(ros);
    ros.flush();
}

template<class IR>
static void print_ir(IR const &ir, std::string const &pathname)
{
    std::error_code ec;
    llvm::raw_fd_ostream ros(pathname, ec, llvm::sys::fs::OF_Text);
    if (ec) {
        fatal_error(ec.message());
    } else {
        ir.print(ros, nullptr);
    }
    ros.flush();
}

static std::string opt_name(llvm::OptimizationLevel opt)
{
    if (opt == llvm::OptimizationLevel::O1) {
        return "O1";
    } else if (opt == llvm::OptimizationLevel::O2) {
        return "O2";
    } else if (opt == llvm::OptimizationLevel::O3) {
        return "O3";
    } else if (opt == llvm::OptimizationLevel::Os) {
        return "Os";
    } else if (opt == llvm::OptimizationLevel::Oz) {
        return "Oz";
    } else {
        paw_assert(opt == llvm::OptimizationLevel::O0);
        return "O0";
    }
}

static llvm::OptimizationLevel opt_level(char suffix)
{
    switch (suffix) {
        default:  return llvm::OptimizationLevel::O0;
        case '1': return llvm::OptimizationLevel::O1;
        case '2': return llvm::OptimizationLevel::O2;
        case '3': return llvm::OptimizationLevel::O3;
        case 's': return llvm::OptimizationLevel::Os;
        case 'z': return llvm::OptimizationLevel::Oz;
    }
}

static void compile_object(Context &X, llvm::TargetMachine &machine, std::string modname, CodegenOptions options)
{
    auto *M = X.get_module();
    auto *m = M->get_module();

    if (options.verify_module) {
        std::string error;
        llvm::raw_string_ostream os(error);
        if (llvm::verifyModule(*m, &os)) {
            fatal_error("module verification failed:\n" + error);
            print_ir(*m, modname + "_failure.ll");
        }
    }

    llvm::PassBuilder pb;
    llvm::LoopAnalysisManager lam;
    llvm::FunctionAnalysisManager fam;
    llvm::CGSCCAnalysisManager cgam;
    llvm::ModuleAnalysisManager mam;

    pb.registerModuleAnalyses(mam);
    pb.registerCGSCCAnalyses(cgam);
    pb.registerFunctionAnalyses(fam);
    pb.registerLoopAnalyses(lam);
    pb.crossRegisterProxies(lam, fam, cgam, mam);

    auto const opt = opt_level(options.opt_suffix);
    auto mpm = pb.buildPerModuleDefaultPipeline(opt);
    if (options.enable_asan)
        mpm.addPass(llvm::AddressSanitizerPass({}));
    mpm.run(*m, mam);

    if (options.print_ir)
        print_ir(*m, modname + "_" + opt_name(opt) + ".ll");

    std::error_code ec;
    auto const pathname = modname + ".o";
    llvm::raw_fd_ostream os(pathname, ec, llvm::sys::fs::OF_None);
    if (ec) {
        llvm::errs() << "could not open file: " << ec.message();
        return;
    }

    llvm::legacy::PassManager pm;
    if (machine.addPassesToEmitFile(pm, os, nullptr,
                llvm::CodeGenFileType::ObjectFile)) {
        llvm::errs() << "TargetMachine cannot emit a file of this type\n";
        return;
    }

    pm.run(*m);
    os.flush();
}

static void generate_test_driver(Context &base, llvm::TargetMachine &machine, std::string modname, std::vector<std::string> const &test_names, CodegenOptions options)
{
    auto X = base.clone();
    auto *M = X->get_module();
    auto *B = X->get_builder();
    auto *c = X->get_context();
    auto *m = M->get_module();

    m->setModuleIdentifier(modname);

    remove_function_if_exists(*m, "paw_main");
    remove_function_if_exists(*m, "main");

    llvm::Value *os_argc = m->getNamedGlobal("paw_argc");
    llvm::Value *os_argv = m->getNamedGlobal("paw_argv");

    auto *main_fn = llvm::Function::Create(
            llvm::FunctionType::get(X->get_i32_ty(),
                // int argc, char **argv
                {X->get_i32_ty(), X->get_ptr_ty()}, false),
            llvm::Function::ExternalLinkage,
            "main", m);
    {
        main_fn->setDoesNotThrow();

        auto *block = llvm::BasicBlock::Create(*c, "entry", main_fn);
        B->SetInsertPoint(block);

        if (os_argc != nullptr) {
            paw_assert(os_argv != nullptr);
            auto *argc64 = B->CreateSExt(main_fn->getArg(0), X->get_isize_ty());
            B->CreateStore(argc64, os_argc);
            B->CreateStore(main_fn->getArg(1), os_argv);
        }

        for (auto const &name: test_names) {
            auto *fn_ty = llvm::FunctionType::get(B->getInt32Ty(), B->getPtrTy(), true);
            auto callee = m->getOrInsertFunction("printf", fn_ty);
            B->CreateCall(callee, {
                        B->CreateGlobalString("TEST " + name + '\n'),
                    });
            B->CreateCall(m->getFunction(name));
        }

        B->CreateRet(X->create_i32(0));
    }

    compile_object(*X, machine, modname, options);
}


class CodeGenerator final {
public:
    friend class PawState;
    friend class TypeTranslator;

    explicit CodeGenerator(Compiler *C, std::string name, CodegenOptions options)
        : ctx_(std::make_unique<llvm::LLVMContext>())
        , X(*ctx_, *C, name, options)
        , M(X.get_module())
        , C(C)
        , B(X.get_builder())
        , modname_(name)
        , options_(options)
        , types_(*C)
        , fns_(*C)
        , mirs_(*C)
    {
        llvm::InitializeNativeTarget();
        llvm::InitializeNativeTargetAsmPrinter();

        auto *m = X.get_module()->get_module();
        llvm::Triple const target_triple(
                options_.target != NULL ? options_.target
                : llvm::sys::getDefaultTargetTriple());
        m->setTargetTriple(target_triple.getTriple());

        std::string error;
        const auto *target = llvm::TargetRegistry::lookupTarget(target_triple.getTriple(), error);
        if (target == nullptr) {
            llvm::errs() << error;
            std::exit(EXIT_FAILURE);
        }

        llvm::TargetOptions target_opts;
        machine_ = target->createTargetMachine(
                target_triple.getTriple(),
                "generic",
                "",
                target_opts,
                llvm::Reloc::PIC_);
        m->setDataLayout(machine_->createDataLayout());
    }

    ~CodeGenerator()
    {
    }

    Context *get_context() { return &X; }
    Context const *get_context() const { return &X; }

    bool has_extern_name(Mir const *mir, char const *name)
    {
        Annotation annotation;
        if (pawP_check_extern(mir->C, mir->annotations, &annotation)) {
            if (annotation.has_value) {
                // #[extern = "function_name"]
                paw_assert(annotation.kind == BUILTIN_STR);
                return to_string((::Str const *)annotation.value.p) == name;
            }
        }
        return false;
    }

    bool is_core_op(Mir const *mir, char const *module_name, char const *name)
    {
        if (mir->self == nullptr && IrIsSignature(mir->type)) {
            // TODO: could cause problems if a user module is called "ptr"
            auto const modno = (int)IR_TYPE_DID(mir->type).modno;
            auto const *modname = ModuleInfo_get(C->modinfo, modno).name;
            return pawS_eq(modname, SCAN_STR(C, module_name))
                && pawS_eq(mir->name, SCAN_STR(C, name));
        }
        return false;
    }

    bool is_builtin(Mir const *mir, char const *name)
    {
        return mir->self == nullptr && IrIsSignature(mir->type)
            && IR_TYPE_DID(mir->type).modno == PRELUDE_MODNO
            && pawS_eq(mir->name, SCAN_STR(C, name));
    }

    struct LocalArg {
        llvm::Type *type;
        llvm::Value *value;
    };

    std::vector<LocalArg> setup_builtin_args(State &state)
    {
        auto *fn = state.get_fn();
        auto *fn_type = fn->get_type();
        std::vector<llvm::Value *> values;
        values.reserve(fn_type->get_num_params());
        for (unsigned i = 0; i < fn_type->get_num_params(); ++i) {
            values.push_back(B->CreateAlloca(*fn_type->get_param_type(i)));
        }
        state.write_args_to_locals(&values[0]);
        std::vector<LocalArg> locals;
        locals.reserve(values.size());
        for (unsigned i = 0; i < fn_type->get_num_params(); ++i) {
            locals.push_back({
                    .type = *fn_type->get_param_type(i),
                    .value = values[i],
                });
        }
        return locals;
    }

#define READ_ARG_AS(Args_, Ty_, Index_) B->CreateLoad(Ty_, (Args_).at(Index_).value)
#define READ_ARG(Args_, Index_) READ_ARG_AS(Args_, (Args_).at(Index_).type, Index_)

    void generate_array_uninit(Mir const *mir, Fn *fn)
    {
        auto const *irargs = IR_GENERIC_ARGS(mir->type);
        auto const *irconst = IrGenericArg_get_const(IrGenericArgs_get(irargs, 0));
        auto *irtype = IrGenericArg_get_type(IrGenericArgs_get(irargs, 1));
        paw_assert(irconst->kind == IR_CONST_VALUE);
        paw_assert(IrIsInt(irconst->value.type));
        auto const N = irconst->value.value.usize;

        State state(X, fn);
        auto const args = setup_builtin_args(state);

        auto *array_ty = X.get_array_ty(*get_type(irtype), N);
        auto *array = llvm::PoisonValue::get(array_ty);
        state.create_return(array);
    }

    void generate_array_zeros(Mir const *mir, Fn *fn)
    {
        auto const *irargs = IR_GENERIC_ARGS(mir->type);
        auto const *irconst = IrGenericArg_get_const(IrGenericArgs_get(irargs, 0));
        auto *irtype = IrGenericArg_get_type(IrGenericArgs_get(irargs, 1));
        paw_assert(irconst->kind == IR_CONST_VALUE);
        paw_assert(IrIsInt(irconst->value.type));
        auto const N = irconst->value.value.usize;

        State state(X, fn);
        auto const args = setup_builtin_args(state);

        auto *array_ty = X.get_array_ty(*get_type(irtype), N);
        auto *array = llvm::Constant::getNullValue(array_ty);
        state.create_return(array);
    }

    // fn ops::repeat<const N: usize, T: Copy>(value: T) -> [N]T
    void generate_array_repeat(Mir const *mir, Fn *fn)
    {
        auto const *irargs = IR_GENERIC_ARGS(mir->type);
        auto const *irconst = IrGenericArg_get_const(IrGenericArgs_get(irargs, 0));
        auto *irtype = IrGenericArg_get_type(IrGenericArgs_get(irargs, 1));
        paw_assert(irconst->kind == IR_CONST_VALUE);
        paw_assert(IrIsInt(irconst->value.type));
        auto const N = irconst->value.value.u64;

        State state(X, fn);
        auto const args = setup_builtin_args(state);

        auto *element_type = get_type(irtype);
        auto *array_ty = X.get_array_ty(*element_type, N);
        llvm::Value *array;
        if (element_type->get_bitsize() != 0) {
            array = llvm::UndefValue::get(array_ty);
            auto *element = READ_ARG_AS(args, *element_type, 0);
            for (auto i = 0U; i < N; ++i) {
                array = B->CreateInsertValue(array, element, i);
            }
        } else {
            array = llvm::Constant::getNullValue(array_ty);
        }
        state.create_return(array);
    }

    void generate_mem_drop_in_place(Mir const *mir, Fn *fn)
    {
        State state(X, fn);
        auto const args = setup_builtin_args(state);
        auto *irfn = IrGetFnPtr(IR_SIGNATURE_FN(C, mir->type));
        auto *irtype = ir_deref(IrTypeList_first(irfn->params));
        // The type may not have an implementation of Drop since there is no `Drop` bound on
        // type `T` in the Paw signature.
        if (ir_needs_drop(C, irtype)) {
            auto *irdrop = ir_get_custom_drop_type(C, irtype);
            auto *arg = READ_ARG_AS(args, X.get_ptr_ty(), 0);
            B->CreateCall(get_fn(irdrop)->get_fn(), arg);
        }
        state.create_return();
    }

    llvm::Value *create_empty_struct() const
    {
        return llvm::ConstantStruct::get(
                llvm::StructType::get(*X.get_context(), {}, false),
                {});
    }

    llvm::Value *read_value(Type const &type, llvm::Value *pointer)
    {
        if (type.get_bitsize() > 0)
            return B->CreateLoad(type.get_ty(), pointer);
        return create_empty_struct();
    }

    void write_value(Type const &type, llvm::Value *value, llvm::Value *pointer)
    {
        if (type.get_bitsize() > 0)
            B->CreateStore(value, pointer);
    }

    // fn ptr::needs_drop<T>() -> bool
    void generate_ptr_needs_drop(Mir const *mir, Fn *fn)
    {
        auto *pointee_irtype = IrGenericArg_get_type(
                    IR_FIRST_GENERIC_ARG(mir->type));

        State state(X, fn);
        auto const args = setup_builtin_args(state);
        auto *result = X.create_i1(ir_needs_drop(C, pointee_irtype));
        state.create_return(result);
    }

    // fn ptr::read<T>(p: *T) -> T
    void generate_ptr_read(Mir const *mir, Fn *fn)
    {
        auto *pointee_type = get_type(IrGenericArg_get_type(
                    IR_FIRST_GENERIC_ARG(mir->type)));

        State state(X, fn);
        auto const args = setup_builtin_args(state);
        auto *pointer = READ_ARG_AS(args, X.get_ptr_ty(), 0);
        auto *result = read_value(*pointee_type, pointer);
        state.create_return(result);
    }

    // fn ptr::write<T>(p: *T, value: T)
    void generate_ptr_write(Mir const *mir, Fn *fn)
    {
        auto *pointee_type = get_type(IrGenericArg_get_type(
                    IR_FIRST_GENERIC_ARG(mir->type)));

        State state(X, fn);
        auto const args = setup_builtin_args(state);
        auto *pointer = READ_ARG_AS(args, X.get_ptr_ty(), 0);
        auto *value = READ_ARG_AS(args, *pointee_type, 1);
        write_value(*pointee_type, value, pointer);
        state.create_return();
    }

    // fn ptr::add<T>(p: *T, n: isize) -> *T
    void generate_ptr_add(Mir const *mir, Fn *fn)
    {
        auto *pointee_type = get_type(IrGenericArg_get_type(
                    IR_FIRST_GENERIC_ARG(mir->type)));

        State state(X, fn);
        auto const args = setup_builtin_args(state);

        auto *pointer = READ_ARG(args, 0);
        auto *offset = READ_ARG(args, 1);
        auto *result = B->CreateInBoundsGEP(
                *pointee_type, pointer, offset);

        state.create_return(result);
    }

    // fn mem::forget<T>(value: T)
    void generate_mem_forget(Mir const *mir, Fn *fn)
    {
        State state(X, fn);
        state.create_return();
    }

    void generate_ptr_memcmp(Mir const *mir, Fn *fn)
    {
        auto *m = M->get_module();
        auto const callee = m->getOrInsertFunction("memcmp",
                llvm::FunctionType::get(X.get_i32_ty(),
                    {X.get_ptr_ty(), X.get_ptr_ty(), X.get_isize_ty()},
                    false));

        State state(X, fn);
        auto const args = setup_builtin_args(state);
        auto *left = READ_ARG_AS(args, X.get_ptr_ty(), 0);
        auto *right = READ_ARG_AS(args, X.get_ptr_ty(), 1);
        auto *size = READ_ARG_AS(args, X.get_isize_ty(), 2);
        auto *result = B->CreateCall(callee, {left, right, size});
        state.create_return(result);
    }

    void generate_ptr_memcpy(Mir const *mir, Fn *fn)
    {
        State state(X, fn);
        auto const args = setup_builtin_args(state);
        auto *dest = READ_ARG_AS(args, X.get_ptr_ty(), 0);
        auto *src = READ_ARG_AS(args, X.get_ptr_ty(), 1);
        auto *size = READ_ARG_AS(args, X.get_isize_ty(), 2);
        X.create_memcpy(dest, src, size, false);
        state.create_return(dest);
    }

    void generate_ptr_memmove(Mir const *mir, Fn *fn)
    {
        State state(X, fn);
        auto const args = setup_builtin_args(state);
        auto *dest = READ_ARG_AS(args, X.get_ptr_ty(), 0);
        auto *src = READ_ARG_AS(args, X.get_ptr_ty(), 1);
        auto *size = READ_ARG_AS(args, X.get_isize_ty(), 2);
        X.create_memmove(dest, src, size, false);
        state.create_return(dest);
    }

    void generate_ptr_memset(Mir const *mir, Fn *fn)
    {
        State state(X, fn);
        auto const args = setup_builtin_args(state);
        auto *ptr = READ_ARG_AS(args, X.get_ptr_ty(), 0);
        auto *value = READ_ARG_AS(args, X.get_i8_ty(), 1);
        auto *size = READ_ARG_AS(args, X.get_isize_ty(), 2);
        X.create_memset(ptr, value, size);
        state.create_return(ptr);
    }


    void generate_ptr_strlen(Mir const *mir, Fn *fn)
    {
        State state(X, fn);
        auto const args = setup_builtin_args(state);
        auto *string = READ_ARG_AS(args, X.get_ptr_ty(), 0);
        auto *result = X.call_strlen(string);
        state.create_return(result);
    }

    void generate_from_raw_parts(Mir const *mir, Fn *fn)
    {
        State state(X, fn);
        auto const args = setup_builtin_args(state);
        llvm::Value *result = llvm::UndefValue::get(X.get_fatptr_ty());
        result = B->CreateInsertValue(result, READ_ARG(args, 0), 0);
        result = B->CreateInsertValue(result, READ_ARG(args, 1), 1);
        state.create_return(result);
    }

    void generate_fatptr_field_getter(Mir const *mir, Fn *fn, size_t index)
    {
        State state(X, fn);
        auto const args = setup_builtin_args(state);
        auto *struct_ty = X.get_fatptr_ty();
        auto *struct_ptr = args[0].value;
        auto *element_ty = struct_ty->getElementType(index);
        auto *element_ptr = B->CreateConstInBoundsGEP2_32(
                struct_ty, struct_ptr, 0, index);
        state.create_return(B->CreateLoad(element_ty, element_ptr));
    }

    void generate_fmt_write_float(Mir const *mir, Fn *fn)
    {
        auto *m = M->get_module();
        auto const callee = m->getOrInsertFunction("snprintf",
                llvm::FunctionType::get(X.get_i32_ty(),
                    {X.get_ptr_ty(), X.get_isize_ty(), X.get_ptr_ty()},
                    /* isVarArg= */ true));

        State state(X, fn);
        auto const args = setup_builtin_args(state);
        auto *value = READ_ARG(args, 0);
        auto *precision = READ_ARG(args, 1);
        auto *output = READ_ARG(args, 2);
        auto *output_len = READ_ARG(args, 3);
        auto *fmt = B->CreateGlobalString("%.*g");
        auto *result = B->CreateCall(callee, {output, output_len, fmt, precision, value});
        state.create_return(B->CreateZExt(result, X.get_isize_ty()));
    }

    // fn sizeof<T>() -> usize
    void generate_sizeof_intrinsic(Mir const *mir, Fn *fn)
    {
        auto *type = get_type(IrGenericArg_get_type(
                    IR_FIRST_GENERIC_ARG(mir->type)));

        State state(X, fn);
        auto *result = X.create_isize(X.size_of(*type));
        state.create_return(result);
    }

    // fn alignof<T>() -> usize
    void generate_alignof_intrinsic(Mir const *mir, Fn *fn)
    {
        auto *type = get_type(IrGenericArg_get_type(
                    IR_FIRST_GENERIC_ARG(mir->type)));

        State state(X, fn);
        auto *result = X.create_isize(X.align_of(*type).value());
        state.create_return(result);
    }

    void generate_os_args(Mir const *mir, Fn *fn)
    {
        State state(X, fn);

        auto *argc = B->CreateLoad(X.get_isize_ty(), os_argc_);
        auto *argv = B->CreateLoad(X.get_ptr_ty(), os_argv_);
        llvm::Value *args = llvm::UndefValue::get(X.get_slice_ty());
        args = B->CreateInsertValue(args, argv, 0);
        args = B->CreateInsertValue(args, argc, 1);

        state.create_return(args);
    }

    void generate_posix_open_shim(Mir const *mir, Fn *fn)
    {
        auto *m = M->get_module();
        auto const callee = m->getOrInsertFunction("open",
                llvm::FunctionType::get(X.get_i32_ty(),
                    {X.get_ptr_ty(), X.get_i32_ty()},
                    /* isVarArg= */ true));

        State state(X, fn);
        auto const args = setup_builtin_args(state);
        auto *path = READ_ARG(args, 0);
        auto *flags = READ_ARG(args, 1);
        auto *fd = B->CreateCall(callee, {path, flags});
        state.create_return(fd);
    }

    void generate_mem_MaybeUninit_new(Mir const *mir, Fn *fn)
    {
        auto *type = get_type(IrGenericArg_get_type(
                    IrGenericArgs_first(mir->args)));

        State state(X, fn);
        llvm::Value *undef = llvm::UndefValue::get(type->get_ty());
        state.create_return(undef);
    }

    void generate_builtins()
    {
        auto *c = X.get_context();
        auto *m = M->get_module();

        // TODO: Define a minimal panic handler to be shipped with the core and a more informative one to be
        //   linked in when using the standard library. Just trap or enter an infinite loop in the minimal
        //   version. Write the message to stderr and exit(1) in the stdlib version.

        // define default panic handler
        {
            static constexpr char const *const STDERR_NAME =
#if defined(PAW_OS_MACOS)
                "__stderrp"
#else
                "stderr"
#endif
                ;

            // extern FILE *stderr;
            auto *stream_ptr = new llvm::GlobalVariable(
                *m, B->getPtrTy(), false,
                llvm::GlobalValue::ExternalLinkage,
                nullptr, STDERR_NAME);

            // size_t fwrite(const void* restrict buffer, size_t size, size_t count, FILE* restrict stream);
            auto *write = llvm::cast<llvm::Function>(
                    m->getOrInsertFunction("fwrite",
                        llvm::FunctionType::get(X.get_isize_ty(),
                        {X.get_ptr_ty(), X.get_isize_ty(),
                         X.get_isize_ty(), X.get_ptr_ty()}, false))
                    .getCallee());

            auto *message_type = X.get_ptr_type(X.get_slice_type(X.get_char_type()));
            FnType fn_type(X, X.get_unit_type(), { message_type });
            Fn fn(X, "paw_panic_handler", llvm::Function::ExternalLinkage, &fn_type);
            fn.get_fn()->setDoesNotThrow();
            fn.get_fn()->setDoesNotReturn();

            State state(X, &fn);
            auto const args = setup_builtin_args(state);

            auto *stream = B->CreateLoad(
                B->getPtrTy(),
                stream_ptr,
                "stream");

            auto *message = READ_ARG_AS(args, *message_type, 0);
            auto *ptr = B->CreateExtractValue(message, 0ULL);
            auto *len = B->CreateExtractValue(message, 1ULL);
            B->CreateCall(write, {ptr, X.create_isize(1), len, stream});

            auto abort = m->getOrInsertFunction("abort",
                    llvm::FunctionType::get(B->getVoidTy(), false));
            B->CreateCall(abort);

            B->CreateUnreachable();
        }

        // generate "void @paw_bkpt(ptr)" builtin
        {
            auto *fn = llvm::Function::Create(
                    llvm::FunctionType::get(X.get_void_ty(),
                        {X.get_ptr_ty()}, false),
                    llvm::GlobalValue::ExternalLinkage,
                    get_builtin_name(BuiltinFn::PAW_BKPT),
                    *M);
            fn->setDoesNotThrow();

            auto *block = llvm::BasicBlock::Create(*c, "", fn);
            B->SetInsertPoint(block);
            B->CreateRetVoid();
        }

        // declare "void @paw_builtin_check_bounds(i64, i64)" builtin
        {
            auto *fn = llvm::Function::Create(
                    llvm::FunctionType::get(X.get_void_ty(), {
                        X.get_isize_ty(),
                        X.get_isize_ty(),
                    }, false),
                    llvm::GlobalValue::ExternalLinkage,
                    get_builtin_name(BuiltinFn::CHECK_BOUNDS),
                    *M);
            fn->setDoesNotThrow();
        }
    }

#undef READ_ARG_AS
#undef READ_ARG

    void define_fn(Mir const *mir)
    {
        auto *fn = get_fn(mir->type);
        if (mir_is_main(mir)) {
            auto const *fptr = IrGetFnPtr(IR_GET_FN(C, mir->type));
            paw_Bool const materialize_return = !IrIsInt(fptr->result);
            create_main_fn_wrapper(*fn, materialize_return);
        }

        if (is_core_op(mir, "array", "repeat"))
            return generate_array_repeat(mir, fn);

        if (is_core_op(mir, "array", "uninit"))
            return generate_array_uninit(mir, fn);

        if (is_core_op(mir, "array", "zeros"))
            return generate_array_zeros(mir, fn);

        if (is_core_op(mir, "ptr", "needs_drop"))
            return generate_ptr_needs_drop(mir, fn);

        if (is_core_op(mir, "ptr", "memcmp"))
            return generate_ptr_memcmp(mir, fn);

        if (is_core_op(mir, "ptr", "memcpy"))
            return generate_ptr_memcpy(mir, fn);

        if (is_core_op(mir, "ptr", "memmove"))
            return generate_ptr_memmove(mir, fn);

        if (is_core_op(mir, "ptr", "memset"))
            return generate_ptr_memset(mir, fn);

        if (is_core_op(mir, "ptr", "read"))
            return generate_ptr_read(mir, fn);

        if (is_core_op(mir, "ptr", "write"))
            return generate_ptr_write(mir, fn);

        if (is_core_op(mir, "ptr", "add"))
            return generate_ptr_add(mir, fn);

        if (is_core_op(mir, "ptr", "add_mut"))
            return generate_ptr_add(mir, fn);

        if (is_core_op(mir, "ptr", "strlen"))
            return generate_ptr_strlen(mir, fn);

        if (is_core_op(mir, "os", "args"))
            return generate_os_args(mir, fn);

        if (is_core_op(mir, "mem", "sizeof"))
            return generate_sizeof_intrinsic(mir, fn);

        if (is_core_op(mir, "mem", "alignof"))
            return generate_alignof_intrinsic(mir, fn);

        if (is_core_op(mir, "mem", "forget"))
            return generate_mem_forget(mir, fn);

        if (is_core_op(mir, "mem", "drop_in_place"))
            return generate_mem_drop_in_place(mir, fn);

        if (has_extern_name(mir, "paw_slice_as_ptr"))
            return generate_fatptr_field_getter(mir, fn, 0);

        if (has_extern_name(mir, "paw_slice_len"))
            return generate_fatptr_field_getter(mir, fn, 1);

        if (has_extern_name(mir, "paw_slice_from_raw_parts"))
            return generate_from_raw_parts(mir, fn);

        if (has_extern_name(mir, "paw_str_as_ptr"))
            return generate_fatptr_field_getter(mir, fn, 0);

        if (has_extern_name(mir, "paw_str_len"))
            return generate_fatptr_field_getter(mir, fn, 1);

        if (has_extern_name(mir, "paw_str_from_raw_parts"))
            return generate_from_raw_parts(mir, fn);

        if (has_extern_name(mir, "paw_fmt_write_float"))
            return generate_fmt_write_float(mir, fn);

        if (has_extern_name(mir, "paw_posix_open_shim"))
            return generate_posix_open_shim(mir, fn);

        if (has_extern_name(mir, "paw_mem_MaybeUninit_new"))
            return generate_mem_MaybeUninit_new(mir, fn);

        if (mir->blocks->count == 0)
            return;

        PawState state(*this, fn, mir, state_);
        enter_fn(state);

if(mangle_mir_name(mir) == "_PN4code8eval_num") {
puts("haiii");
}
        for (int b = 0; b < mir->blocks->count; ++b) {
            auto *block = state.blocks_[(size_t)b];
            state.current_.value = b;
            B->SetInsertPoint(block);

            auto *bb = mir->blocks->data[b];
            for (int i = 0; i < bb->instructions->count; ++i)
                create_instruction(bb->instructions->data[i]);

            if (b == 0) {
                B->SetInsertPointPastAllocas(*fn);
                state.write_args_to_locals(&state.values_[1]);
            }
        }

        leave_fn();
    }

    void startup_module(Mir *const *mirs, int mir_count)
    {
        auto *C = X.get_compiler();
        auto *c = X.get_context();
        auto *M = X.get_module();

#define FOREACH_TYPE(Types_, Name_, Code_) do { \
        TypeCollectionIterator iter_; \
        TypeCollectionIterator_init(Types_, &iter_); \
        while (TypeCollectionIterator_is_valid(&iter_)) { \
            auto *Name_ = TypeCollectionIterator_key(&iter_); \
            Code_ \
            TypeCollectionIterator_next(&iter_); \
        } \
    } while (0)
        TypeTranslator translator(*this, types_);

        // TODO: needed because `env` type must be known for closures (need access to upvalue types) since it is passed by-value to the function
        for (int i = 0; i < mir_count; ++i)
            register_mir(mirs[i]);

        FOREACH_TYPE(C->typesystem.types, irtype, {
                    translator.translate_type(irtype);
                });

#undef FOREACH_TYPE

        // declare all toplevel functions
        for (int i = 0; i < mir_count; ++i) {
            declare_fn(mirs[i]);
        }

        // declare/generate internal functions that are only called from
        // generated code
        generate_builtins();

        os_argc_ = new llvm::GlobalVariable(
                **M, X.get_isize_ty(), false,
                llvm::GlobalValue::InternalLinkage,
                X.create_i64(0), "paw_argc");
        os_argv_ = new llvm::GlobalVariable(
                **M, X.get_ptr_ty(), false,
                llvm::GlobalValue::InternalLinkage,
                X.create_null_ptr(), "paw_argv");

        FnType constructor_type(X, X.get_unit_type(), {});
        auto constructor_fn = Fn(
                X, "paw_constructor",
                llvm::GlobalValue::InternalLinkage,
                &constructor_type);
        {
            State state(X, &constructor_fn);

            StringMapIterator iter;
            StringMapIterator_init(C->strings, &iter);
            while (StringMapIterator_is_valid(&iter)) {
                auto const *s = StringMapIterator_key(&iter);
                auto *array = llvm::ConstantDataArray::getString(*c, s->text, true);

                auto *global = new llvm::GlobalVariable(
                        **M, array->getType(), false,
                        llvm::GlobalValue::PrivateLinkage,
                        array, "str");
                global->setUnnamedAddr(llvm::GlobalValue::UnnamedAddr::Global);
                global->setAlignment(llvm::Align(1));

                strings_[s] = StringDescriptor{
                    .text = llvm::ConstantExpr::getGetElementPtr(
                        global->getType(), global, X.create_i64(0)),
                    .length = X.create_isize(s->length),
                };

                StringMapIterator_next(&iter);
            }

            state.create_return();
        }

        FnType destructor_type(X, X.get_unit_type(), {});
        auto destructor_fn = Fn(X, "paw_destructor",
                llvm::GlobalValue::InternalLinkage,
                &destructor_type);
        {
            State state(X, &destructor_fn);

            state.create_return();
        }

        int static constexpr PRIORITY_USER = 65535;
        llvm::appendToGlobalCtors(**M, constructor_fn, PRIORITY_USER);
        llvm::appendToGlobalDtors(**M, destructor_fn, PRIORITY_USER);
    }

    void teardown_module()
    {
    }

    llvm::Value *create_cstr_to_str(llvm::Value *cstr)
    {
        llvm::Value *len = B->CreateCall(X.get_strlen_callee(), {cstr});
        len = B->CreateSExt(len, X.get_isize_ty());

        llvm::Value *str = llvm::UndefValue::get(X.get_str_ty());
        str = B->CreateInsertValue(str, cstr, 0);
        str = B->CreateInsertValue(str, len, 1);
        return str;
    }

    void create_main_fn_wrapper(llvm::Function *inner, bool materialize_return)
    {
        inner->setName("paw_main");
        inner->setLinkage(llvm::Function::PrivateLinkage);

        FnType main_type(X, X.get_int_type(IntKind::INT32), {
                    X.get_int_type(IntKind::INT32),
                    X.get_ptr_type(),
                });
        Fn main_fn(X, "main", llvm::Function::ExternalLinkage, &main_type);
        State state(X, &main_fn);
        auto const args = setup_builtin_args(state);

        auto *argc64 = B->CreateSExt(args[0].value, X.get_isize_ty());
        B->CreateStore(argc64, os_argc_);
        B->CreateStore(args[1].value, os_argv_);

        // TODO: sext if smaller
        auto *ret = B->CreateCall(inner);
        state.create_return(materialize_return ? X.create_i32(0)
                : B->CreateTrunc(ret, X.get_i32_ty()));
    }

    void compile_module(std::string prefix, std::string filename)
    {
        compile_object(X, *machine_, prefix + filename, options_);

        if (options_.build_tests)
            generate_test_driver(X, *machine_,
                    prefix + "test_" + filename,
                    test_names_, options_);
    }

    Type *get_type(IrType *irtype) const
    {
        if (ir_is_capturing_closure(C, irtype))
            return create_env_type(mirs_.lookup(irtype)[0]->upvalues);
        return get_raw_type(irtype);
    }

    Type *get_raw_type(IrType *irtype) const
    {
        auto *itr = types_.lookup(irtype);
        if (itr != nullptr) return *itr;
        return nullptr;
    }

    Fn *get_fn(IrType *irtype) const
    {
        auto *itr = fns_.lookup(irtype);
        paw_assert(itr != nullptr);
        return itr->get();
    }

    llvm::Constant *create_constant_int(IrValue value, IrIntKind kind)
    {
        switch (kind) {
            case IR_INT8:
            case IR_UINT8:
                return X.create_i8(value.i8);
            case IR_INT16:
            case IR_UINT16:
                return X.create_i16(value.i16);
            case IR_INT32:
            case IR_UINT32:
                return X.create_i32(value.i32);
            case IR_INT64:
            case IR_UINT64:
                return X.create_i64(value.i64);
            case IR_ISIZE:
            case IR_USIZE:
                return X.create_isize(value.usize);
        }
    }

    llvm::Constant *create_constant_float(IrValue value, IrFloatKind kind)
    {
        switch (kind) {
            case IR_FLOAT32:
                return X.create_f32(value.f32);
            case IR_FLOAT64:
                return X.create_f64(value.f64);
        }
    }

    llvm::Constant *create_constant_array(IrValue value, IrArray const *array)
    {
        std::vector<llvm::Constant *> values;
        values.reserve(value.t->num_fields);
        for (size_t i = 0; i < value.t->num_fields; ++i)
            values.push_back(create_constant(value.t->fields[i], array->type));
        return llvm::ConstantArray::get(
                llvm::ArrayType::get(*get_type(array->type), value.t->num_fields),
                values);
    }

    llvm::Constant *create_constant_tuple(IrValue value, IrTuple const *tuple)
    {
        auto *c = X.get_context();
        std::vector<llvm::Type *> types;
        std::vector<llvm::Constant *> values;
        types.reserve(value.t->num_fields);
        values.reserve(value.t->num_fields);
        for (size_t i = 0; i < value.t->num_fields; ++i) {
            auto *type = IrTypeList_get(tuple->elems, i);
            types.push_back(get_type(type)->get_ty());
            values.push_back(create_constant(value.t->fields[i], type));
        }
        return llvm::ConstantStruct::get(
                llvm::StructType::get(*c, types, false),
                values);
    }

    llvm::Constant *create_constant_adt(IrValue value, IrAdt *adt)
    {
        auto *c = X.get_context();
        std::vector<llvm::Type *> types;
        std::vector<llvm::Constant *> values;
        types.reserve(1 + value.t->num_fields);
        values.reserve(1 + value.t->num_fields);

        auto const discr = value.t->discr;
        auto *object_type = cast<ObjectType>(get_type(IR_CAST_TYPE(adt)));
        auto const *fields = instantiate_variant_fields(C, adt, discr);

        if (object_type->get_num_variants() > 1) {
            auto *discr_type = object_type->get_discriminant_type();
            values.push_back(llvm::ConstantInt::get(discr_type->get_ty(), discr));
            types.push_back(discr_type->get_ty());
        }

        for (size_t i = 0; i < value.t->num_fields; ++i) {
            auto *type = IrTypeList_get(fields, i);
            types.push_back(get_type(type)->get_ty());
            values.push_back(create_constant(value.t->fields[i], type));
        }
        return llvm::ConstantStruct::get(
                llvm::StructType::get(*c, types, false),
                values);
    }

    llvm::Constant *create_constant(IrValue value, IrType *type)
    {
        switch (IR_KINDOF(type)) {
            case kIrUnit:
                return X.create_unit();
            case kIrBool:
                return X.create_bool(value.b);
            case kIrChar:
                return X.create_char(value.c);
            case kIrInt:
                return create_constant_int(value, IR_INT_KIND(type));
            case kIrFloat:
                return create_constant_float(value, IR_FLOAT_KIND(type));
            case kIrArray:
                return create_constant_array(value, IrGetArray(type));
            case kIrTuple:
                return create_constant_tuple(value, IrGetTuple(type));
            case kIrAdt:
                return create_constant_adt(value, IrGetAdt(type));
            default:
                paw_assert(IrIsPtr(type) && IrIsString(ir_deref(type)));
                return get_constant_str(value.s);
        }
    }

    llvm::Value *create_constant(MirConstantData kdata)
    {
        paw_assert(kdata.data->kind == IR_CONST_VALUE);
        return create_constant(
                kdata.data->value.value,
                kdata.data->value.type);
    }

private:
    void enter_fn(PawState &state)
    {
        state_ = &state;
    }

    void leave_fn()
    {
        auto *before = state_->before_block_;
        state_ = state_->outer_;

        if (state_ != nullptr)
            B->SetInsertPoint(before);
    }

    void register_mir(Mir const *mir)
    {
        mirs_.insert(mir->type, mir);
    }

    llvm::Function::LinkageTypes get_linkage(Mir const *mir)
    {
        if (!mir->is_pub) {
            auto const *def = ir_get_fn_def(C, IR_TYPE_DID(mir->type));
            if (!def->is_extern)
                return llvm::Function::InternalLinkage;
        }

        return llvm::Function::ExternalLinkage;
    }

    Fn *declare_fn(Mir const *mir)
    {
        auto *type = cast<FnType>(get_raw_type(mir->type));
        auto const mangled_name = mangle_mir_name(mir);
        auto fn = std::make_unique<Fn>(X, mangled_name, get_linkage(mir), type);

        if (has_annotation(C, mir->annotations, "test")) {
            struct IrFnPtr const *fn = IrGetFnPtr(IR_GET_FN(C, mir->type));
            // TODO: perform this check much earlier? like in collect_items.c
            if (fn->params->count > 0) {
                IncorrectArityError const error = {
                    .modname = SCAN_STR(C, modname_.c_str()),
                    .span = mir->span,
                    .have = fn->params->count,
                    .want = 0,
                };
                pawErr_throw(C, kErrIncorrectArity, (void *)&error);
            }
            test_names_.push_back(mangled_name);
        }

        return fns_.insert(mir->type, std::move(fn)).get();
    }

    bool is_fat_ptr(IrType *type)
    {
        return IrIsPtr(type) && ir_is_dynsized_type(C, ir_deref(type));
    }

    bool is_thin_ptr(IrType *type)
    {
        return IrIsPtr(type) && !ir_is_dynsized_type(C, ir_deref(type));
    }

    void create_instruction(MirInstruction *instr)
    {
        switch (MIR_KINDOF(instr)) {
            case kMirAllocLocal:
                create_alloclocal(instr->AllocLocal_);
                break;
            case kMirNoop:
            case kMirKill:
                return;
            case kMirDrop:
                create_drop(instr->Drop_);
                break;
            case kMirMove:
                create_move(instr->Move_);
                break;
            case kMirAddrOf:
                create_addrof(instr->AddrOf_);
                break;
            case kMirLoad:
                create_load(instr->Load_);
                break;
            case kMirStore:
                create_store(instr->Store_);
                break;
            case kMirGlobal:
                create_global(instr->Global_);
                break;
            case kMirAggregate:
                create_aggregate(instr->Aggregate_);
                break;
            case kMirArray:
                create_array(instr->Array_);
                break;
            case kMirArrayGEP:
                create_arraygep(instr->ArrayGEP_);
                break;
            case kMirStructGEP:
                create_structgep(instr->StructGEP_);
                break;
            case kMirGetConstant:
                create_getconstant(instr->GetConstant_);
                break;
            case kMirGetDiscriminant:
                create_getdiscriminant(instr->GetDiscriminant_);
                break;
            case kMirCall:
                create_call(instr->Call_);
                break;
            case kMirCast:
                create_cast_instr(instr->Cast_);
                break;
            case kMirClosure:
                create_closure(instr->Closure_);
                break;
            case kMirUnaryOp:
                create_unaryop(instr->UnaryOp_);
                break;
            case kMirBinaryOp:
                create_binaryop(instr->BinaryOp_);
                break;
            case kMirUnreachable:
                create_unreachable(instr->Unreachable_);
                break;
            case kMirReturn:
                create_return(instr->Return_);
                break;
            case kMirBranch:
                create_branch(instr->Branch_);
                break;
            case kMirSwitch:
                create_switch(instr->Switch_);
                break;
            case kMirGoto:
                create_goto(instr->Goto_);
                break;
            case kMirCapture:
                break;
            case kMirGetRange:
            case kMirSetRange:
                PAW_UNREACHABLE();
        }
    }

    llvm::BasicBlock *get_block(int b) const
    {
        return state_->blocks_.at(unsigned(b));
    }

    llvm::BasicBlock *get_current_block() const
    {
        return get_block(state_->current_.value);
    }

    MirBlock get_predecessor(int index)
    {
        auto const *bb = MirBlockDataList_get(state_->mir_->blocks, state_->current_.value);
        return bb->predecessors->data[index];
    }

    MirBlock get_successor(int index)
    {
        auto const *bb = MirBlockDataList_get(state_->mir_->blocks, state_->current_.value);
        return bb->successors->data[index];
    }

    llvm::BasicBlock *get_predecessor_block(int index)
    {
        return get_block(get_predecessor(index).value);
    }

    llvm::BasicBlock *get_successor_block(int index)
    {
        return get_block(get_successor(index).value);
    }

    llvm::Constant *get_constant_str(::Str const *k)
    {
        auto const itr = strings_.find(k);
        paw_assert(itr != end(strings_));

        auto const [text, len] = itr->second;
        return llvm::ConstantStruct::get(
                X.get_str_ty(), {text, len});
    }

    void create_alloclocal(MirAllocLocal const &x)
    {
        auto *type = mir_place_type((Mir *)state_->mir_, x.output);
        auto *local = B->CreateAlloca(*get_type(ir_deref(type)));
        set_result(x.output, local);
    }

    // TODO: locals that became SSA registers need their drops removed, then use ir_deref instead of ir_auto_deref
    // TODO: also remove check for ir_needs_drop
    void create_drop(MirDrop const &x)
    {
        auto *target_irtype = get_place_irtype(x.target);
        llvm::Value *target;
        if (is_thin_ptr(target_irtype)) {
            // must be dropping a field
            target_irtype = ir_deref(target_irtype);
            target = operand(x.target);
        } else {
            target = state_->get_raw_value(x.target.r);
        }
        if (ir_needs_drop(C, target_irtype)) {
            auto *irtype = ir_get_custom_drop_type(C, target_irtype);
            auto *fn = get_fn(irtype)->get_fn();
            B->CreateCall(fn, target);
        }
    }

    void create_move(MirMove const &x)
    {
        set_result(x.output, operand(x.target));
    }

    void create_addrof(MirAddrOf const &x)
    {
        paw_assert(x.input.kind == MIR_PLACE_REGISTER);
        set_result(x.output, state_->get_raw_value(x.input.r));
    }

    void create_load(MirLoad const &x)
    {
        auto *pointer = operand(x.pointer);
        auto *output_type = get_place_type(x.output);
        auto *output = B->CreateLoad(*output_type, pointer);
        set_result(x.output, output);
    }

    void create_store(MirStore const &x)
    {
        auto *value = operand(x.value);
        auto *pointer = operand(x.pointer);
        B->CreateStore(value, pointer);
    }

    void create_global(MirGlobal const &x)
    {
        auto *irtype = get_place_irtype(x.output);
if (pawS_eq(ir_get_fn_def(C, IR_TYPE_DID(irtype))->name, SCAN_STR(C, "eval_num"))){
puts("haiii");
}
        auto *itr = fns_.lookup(irtype);
        paw_assert(itr != nullptr);

        auto *fn = (*itr)->get_value();
        set_result(x.output, fn);
    }

    void create_aggregate(MirAggregate const &x)
    {
        IrType *irtype = get_place_irtype(x.output);
        if (IrIsUnit(irtype)) {
            set_result(x.output, X.create_unit());
            return;
        }
        auto *object_type = cast<ObjectType>(get_type(irtype));
//TODO        auto *object_type = cast<ObjectType>(get_place_type(x.output));
        auto *variant_ty = object_type->get_variant_ty(Discriminant(x.discr));

        auto index = 0U;
        llvm::Value *init = llvm::UndefValue::get(variant_ty);
        if (object_type->get_num_variants() > 1) {
            auto *discr = llvm::ConstantInt::get(
                    *object_type->get_discriminant_type(),
                    static_cast<uint64_t>(x.discr));
            init = B->CreateInsertValue(init, discr, index++, "agg.init.discr");
        }
        for (auto i = 0; i < x.fields->count; ++i)
            init = B->CreateInsertValue(init,
                    operand(MirPlaceList_get(x.fields, i)),
                    index++, "agg.init." + std::to_string(i));
//TODO        set_result(x.output, init);
        auto *temp = operand(x.temp);
        B->CreateStore(init, temp);
        auto *output = B->CreateLoad(*object_type, temp);
        set_result(x.output, output);
    }

    IrType *get_place_irtype(MirPlace const place)
    {
        switch (place.kind) {
            case MIR_PLACE_REGISTER:
                return mir_reg_data((Mir *)state_->mir_, place.r)->type;
            case MIR_PLACE_UPVALUE:
                return MirUpvalueList_get(state_->mir_->upvalues, place.up).type;
            case MIR_PLACE_CONSTANT:
                return mir_const_data((Mir *)state_->mir_, place.k)->type;
        }
    }

    Type *get_place_type(MirPlace const place)
    {
        return get_type(get_place_irtype(place));
    }

    llvm::Value *operand(MirPlace const place)
    {
        auto *irtype = get_place_irtype(place);
        switch (place.kind) {
            case MIR_PLACE_REGISTER:
//TODO                if (ir_is_capturing_closure(C, irtype)) {
//TODO                    auto const *mir = *mirs_.lookup(irtype);
//TODO                    llvm::Type *env_ty = create_env_type(mir->upvalues)
//TODO                        ->get_variant_ty(Discriminant::base());
//TODO                    return B->CreateLoad(env_ty, state_->get_raw_value(place.r));
//TODO                }
//TODO                return B->CreateLoad(*get_type(irtype),
//TODO                        state_->get_raw_value(place.r));
                return state_->get_raw_value(place.r);
            case MIR_PLACE_UPVALUE:
                return B->CreateLoad(*get_type(irtype),
                        state_->get_upvalue_ptr(unsigned(place.up)));
            case MIR_PLACE_CONSTANT:
                return state_->constants_.at(unsigned(place.k.value));
        }
    }

    void create_array(MirArray const &x)
    {
        auto *array_type = cast<ArrayType>(get_place_type(x.output));

        llvm::Value *array;
        if (array_type->get_bitsize() != 0) {
            array = llvm::UndefValue::get(array_type->get_ty());
            for (unsigned i = 0; i < (unsigned)x.elems->count; ++i) {
                auto *elem = operand(x.elems->data[i]);
                array = B->CreateInsertValue(array, elem, i);
            }
        } else {
            array = llvm::Constant::getNullValue(*array_type);
        }
        set_result(x.output, array);
    }

    Type *get_deref_type(IrType *irtype)
    {
        return get_type(ir_remove_indirection(C, irtype));
    }

    std::pair<llvm::Value *, Type *> autoderef_operand(MirPlace place)
    {
        llvm::Value *pointer;
        auto *irtype = get_place_irtype(place);
        if (is_thin_ptr(irtype)) {
            pointer = operand(place);
            for (;;) {
                paw_assert(is_thin_ptr(irtype));
                irtype = ir_deref(irtype);
                if (!is_thin_ptr(irtype))
                    break;
                pointer = B->CreateLoad(*get_type(irtype), pointer);
            }
        } else {
            pointer = state_->get_raw_value(place.r);
        }
        return std::make_pair(pointer, get_type(irtype));
    }

    void create_structgep(struct MirStructGEP const &x)
    {
        auto const [value, type] = autoderef_operand(x.object);
        Object obj(*state_, value, (ObjectType *)type);

        Discriminant const discr(x.discr);
        auto *field_ptr = obj.get_field_ptr(discr, unsigned(x.field));
        set_result(x.output, field_ptr);
    }

    void create_arraygep(MirArrayGEP const &x)
    {
        auto const [array, array_type] = autoderef_operand(x.array);
        auto *output_irtype = get_place_irtype(x.output);
        auto *index = operand(x.index);

        {
            auto const length = ((ArrayType *)array_type)->get_length();
            X.create_check_bounds(index, X.create_isize(length));
        }

        auto *element_type = get_type(ir_deref(output_irtype));
        auto *element_ptr = B->CreateInBoundsGEP(*element_type, array, index);
        set_result(x.output, element_ptr);
    }

    void create_getconstant(struct MirGetConstant const &x)
    {
        auto *value = state_->constants_.at(unsigned(x.k.value));
        set_result(x.output, value);
    }

    void create_getdiscriminant(struct MirGetDiscriminant const &x)
    {
        auto *enum_irtype = get_place_irtype(x.object);
        auto *object_type = (ObjectType *)get_deref_type(enum_irtype);
        auto *object_value = !is_thin_ptr(enum_irtype)
            ? state_->get_raw_value(x.object.r)
            : operand(x.object);
        Object object(*state_, object_value, object_type);

        auto *discr_type = object_type->get_discriminant_type();
        auto *discr_value = object.get_discriminant();
        if (discr_type->get_bitsize() < 64)
            discr_value = B->CreateZExt(discr_value, X.get_i64_ty());
        set_result(x.output, discr_value);
    }

    BuiltinKind builtin_kind(IrType *type)
    {
        return pawP_type2code(C, type);
    }

    // Generate code for performing a function call
    void create_call(MirCall const &x)
    {
        auto *irtype = get_place_irtype(x.target);
        auto *value = operand(x.target);

        std::vector<llvm::Value *> args;
        args.reserve((size_t)x.args->count);
        LIST_XFOREACH (x.args, MirPlace const, p)
            args.push_back(operand(*p));

        auto *fn = value;
        llvm::Value *env = nullptr;
        if (ir_is_capturing_closure(C, irtype)) {
            fn = get_fn(irtype)->get_value();
            env = value;
        }

        auto *fn_type = cast<FnType>(get_raw_type(irtype));
        Callable callable(*state_, fn, fn_type);

        auto *result = state_->create_call(callable, env, args);
        set_result(x.output, result);
    }

    llvm::Value *create_cast(llvm::Value *target, IrType *from, IrType *to)
    {
        auto const from_type = get_type(from);
        auto const to_type = get_type(to);
        switch (IR_KINDOF(from)) {
            case kIrPtr:
                if (IrIsInt(to)) {
                    return B->CreatePtrToInt(target, *to_type);
                } else {
                    paw_assert(IrIsPtr(to));
                    return target;
                }
            case kIrBool:
                if (IrIsChar(to)) {
                    return B->CreateZExt(target, X.get_i8_ty());
                } else if (IrIsInt(to)) {
                    return B->CreateZExt(target, *to_type);
                } else if (IrIsFloat(to)) {
                    return B->CreateUIToFP(target, *to_type);
                } else {
                    paw_assert(IrIsBool(to));
                    return target;
                }
            case kIrChar:
                if (IrIsBool(to)) {
                    return B->CreateCmp(llvm::CmpInst::ICMP_NE, target, X.create_i8(0));
                } else if (IrIsInt(to)) {
                    if (X.size_of(*to_type) == 1) return target;
                    return B->CreateZExt(target, *to_type);
                } else if (IrIsFloat(to)) {
                    return B->CreateSIToFP(target, *to_type);
                } else {
                    paw_assert(IrIsChar(to));
                    return target;
                }
            case kIrInt:
                if (IrIsBool(to)) {
                    return B->CreateCmp(llvm::CmpInst::ICMP_NE, target,
                            create_constant_int(IrValue{.i64 = 0}, IR_INT_KIND(from)));
                } else if (IrIsChar(to)) {
                    if (X.size_of(*from_type) == 1) return target;
                    return B->CreateTrunc(target, X.get_i8_ty());
                } else if (IrIsPtr(to)) {
                    return B->CreateIntToPtr(target, X.get_ptr_ty());
                } else if (IrIsFloat(to)) {
                    return ((IntType *)from_type)->is_signed()
                        ? B->CreateSIToFP(target, *to_type)
                        : B->CreateUIToFP(target, *to_type);
                } else {
                    paw_assert(IrIsInt(to));
                    auto const from_size = X.size_of(*from_type);
                    auto const to_size = X.size_of(*to_type);
                    if (from_size < to_size) {
                        return cast<IntType>(to_type)->is_signed()
                            ? B->CreateSExt(target, *to_type)
                            : B->CreateZExt(target, *to_type);
                    } else if (from_size > to_size) {
                        return B->CreateTrunc(target, *to_type);
                    } else {
                        return target;
                    }
                }
            default:
                paw_assert(IrIsFloat(from));
                if (IrIsBool(to)) {
                    return B->CreateCmp(llvm::CmpInst::FCMP_ONE, target,
                            create_constant_float(IrValue{.i64 = 0}, IR_FLOAT_KIND(from)));
                } else if (IrIsInt(to)) {
                    return B->CreateFPToSI(target, *to_type);
                } else {
                    paw_assert(IrIsFloat(to));
                    if (IR_FLOAT_KIND(from) == IR_FLOAT32 && IR_FLOAT_KIND(to) == IR_FLOAT64) {
                        return B->CreateFPExt(target, to_type->get_ty());
                    } else if (IR_FLOAT_KIND(from) == IR_FLOAT64 && IR_FLOAT_KIND(to) == IR_FLOAT32) {
                        return B->CreateFPTrunc(target, to_type->get_ty());
                    }
                    return target;
                }
        }
    }

    void create_cast_instr(MirCast const &x)
    {
        auto *from = operand(x.target);
        auto *to = create_cast(from,
                get_place_irtype(x.target),
                get_place_irtype(x.output));
        set_result(x.output, to);
    }

    ObjectType *create_env_type(MirUpvalueList const *upvalues) const
    {
        std::vector<Type *> fields;
        fields.reserve(unsigned(upvalues->count));
        LIST_XFOREACH (upvalues, MirUpvalueInfo const, up)
            fields.push_back(get_type(up->type));
        return X.get_tuple_type(fields);
    }

    void create_closure(MirClosure const &x)
    {
        auto *irtype = get_place_irtype(x.output);
        auto *fn = get_fn(irtype);
        if (!fn->has_env()) {
            set_result(x.output, fn->get_value());
        } else {
            auto *child = *mirs_.lookup(irtype); // must exist
            llvm::Type *env_ty = create_env_type(child->upvalues)
                ->get_variant_ty(Discriminant::base());
            llvm::Value *env = llvm::UndefValue::get(env_ty);

            // initialize upvalues from parent locals or environment
            for (int i = 0; i < child->upvalues->count; ++i) {
                auto const up = MirUpvalueList_get(child->upvalues, i);
                // If "up.is_local", then "up.index" refers to a local variable in the current function.
                // Otherwise, it refers to an upvalue in the current function (value originally supplied
                // by a local in one of the callers).
                auto *source = up.is_local
                    ? state_->values_.at(up.index)
                    : state_->get_upvalue_ptr(up.index);
                auto *value = B->CreateLoad(*get_type(up.type), source);
                env = B->CreateInsertValue(env, value, unsigned(i));
            }
            set_result(x.output, env);
        }
    }

    llvm::Value *new_unary_op(MirUnaryOpKind op, llvm::Value *value)
    {
        paw_assert(value != nullptr);

        switch (op) {
            case MIR_UNARY_BITNOT:
                return B->CreateNot(value);
            case MIR_UNARY_NEG:
                return value->getType()->isIntegerTy()
                    ? B->CreateNeg(value)
                    : B->CreateFNeg(value);
            case MIR_UNARY_NOT:
                return B->CreateCmp(llvm::CmpInst::ICMP_EQ, value, X.create_i1(0));
        }
    }

    void create_unaryop(MirUnaryOp const &x)
    {
        auto *value = operand(x.val);
        auto *result = new_unary_op(x.op, value);
        set_result(x.output, result);
    }

    // NOTE: "strcmp" C stdlib function will not work here, since "str" might
    //       contain embedded null characters.
    llvm::Value *create_strcmp(llvm::Value *lhs, llvm::Value *rhs)
    {
        Str a(*state_, lhs);
        Str b(*state_, rhs);
        return B->CreateCall(X.get_rawcmp_callee(), {
                a.get_text(), a.get_length(),
                b.get_text(), b.get_length()});
    }

    llvm::Value *new_int_binary_op(MirBinaryOpKind op, llvm::Value *lhs, llvm::Value *rhs, bool is_signed)
    {
        switch (op) {
            case MIR_BINARY_EQ:
                return B->CreateCmp(llvm::CmpInst::ICMP_EQ, lhs, rhs);
            case MIR_BINARY_NE:
                return B->CreateCmp(llvm::CmpInst::ICMP_NE, lhs, rhs);
            case MIR_BINARY_LT:
                return B->CreateCmp(is_signed
                        ? llvm::CmpInst::ICMP_SLT
                        : llvm::CmpInst::ICMP_ULT, lhs, rhs);
            case MIR_BINARY_LE:
                return B->CreateCmp(is_signed
                        ? llvm::CmpInst::ICMP_SLE
                        : llvm::CmpInst::ICMP_ULE, lhs, rhs);
            case MIR_BINARY_ADD:
                return B->CreateAdd(lhs, rhs);
            case MIR_BINARY_SUB:
                return B->CreateSub(lhs, rhs);
            case MIR_BINARY_MUL:
                return B->CreateMul(lhs, rhs);
            case MIR_BINARY_DIV:
                return is_signed
                    ? B->CreateSDiv(lhs, rhs)
                    : B->CreateUDiv(lhs, rhs);
            case MIR_BINARY_MOD:
                return is_signed
                    ? B->CreateSRem(lhs, rhs)
                    : B->CreateURem(lhs, rhs);
            case MIR_BINARY_BITAND:
                return B->CreateAnd(lhs, rhs);
            case MIR_BINARY_BITOR:
                return B->CreateOr(lhs, rhs);
            case MIR_BINARY_BITXOR:
                return B->CreateXor(lhs, rhs);
            case MIR_BINARY_SHL:
                return B->CreateShl(lhs, rhs);
            case MIR_BINARY_SHR:
                return B->CreateLShr(lhs, rhs);
            default:
                PAW_UNREACHABLE();
        }
    }

    llvm::Value *new_float_binary_op(MirBinaryOpKind op, llvm::Value *lhs, llvm::Value *rhs)
    {
        switch (op) {
            case MIR_BINARY_EQ:
                return B->CreateCmp(llvm::CmpInst::FCMP_OEQ, lhs, rhs);
            case MIR_BINARY_NE:
                return B->CreateCmp(llvm::CmpInst::FCMP_ONE, lhs, rhs);
            case MIR_BINARY_LT:
                return B->CreateCmp(llvm::CmpInst::FCMP_OLT, lhs, rhs);
            case MIR_BINARY_LE:
                return B->CreateCmp(llvm::CmpInst::FCMP_OLE, lhs, rhs);
            case MIR_BINARY_ADD:
                return B->CreateFAdd(lhs, rhs);
            case MIR_BINARY_SUB:
                return B->CreateFSub(lhs, rhs);
            case MIR_BINARY_MUL:
                return B->CreateFMul(lhs, rhs);
            case MIR_BINARY_DIV:
                return B->CreateFDiv(lhs, rhs);
            case MIR_BINARY_MOD:
                return B->CreateFRem(lhs, rhs);
            default:
                PAW_UNREACHABLE();
        }
    }

    llvm::Value *new_str_binary_op(MirBinaryOpKind op, llvm::Value *lhs, llvm::Value *rhs)
    {
        switch (op) {
            case MIR_BINARY_EQ:
                return B->CreateCmp(llvm::CmpInst::ICMP_EQ,
                        create_strcmp(lhs, rhs), X.create_i64(0));
            case MIR_BINARY_NE:
                return B->CreateCmp(llvm::CmpInst::ICMP_NE,
                        create_strcmp(lhs, rhs), X.create_i64(0));
            case MIR_BINARY_LT:
                return B->CreateCmp(llvm::CmpInst::ICMP_SLT,
                        create_strcmp(lhs, rhs), X.create_i64(0));
            case MIR_BINARY_LE:
                return B->CreateCmp(llvm::CmpInst::ICMP_SLE,
                        create_strcmp(lhs, rhs), X.create_i64(0));
            default:
                PAW_UNREACHABLE();
        }
    }

    llvm::Value *new_binary_op(MirBinaryOpKind op, llvm::Value *lhs, llvm::Value *rhs, IrType *irtype)
    {
        paw_assert(lhs != nullptr && rhs != nullptr);

        Type *type = get_type(irtype);
        switch (IR_KINDOF(irtype)) {
            case kIrBool:
            case kIrChar:
                return new_int_binary_op(op, lhs, rhs, false);
            case kIrInt:
                return new_int_binary_op(op, lhs, rhs, type->is_signed_int());
            case kIrFloat:
                return new_float_binary_op(op, lhs, rhs);
            default:
                paw_assert(IrIsString(irtype));
                return new_str_binary_op(op, lhs, rhs);
        }
    }

    static bool is_signed_int(IrType *type)
    {
        if (IrIsInt(type)) {
            switch (IR_INT_KIND(type)) {
                case IR_INT8:
                case IR_INT16:
                case IR_INT32:
                case IR_INT64:
                case IR_ISIZE:
                    return true;
                default:
                    break;
            }
        }
        return false;
    }

    void create_binaryop(MirBinaryOp const &x)
    {
        auto *lhs = operand(x.lhs);
        auto *rhs = operand(x.rhs);
        auto *result = new_binary_op(x.op, lhs, rhs, get_place_irtype(x.lhs));
        set_result(x.output, result);
    }

    void create_unreachable(MirUnreachable const &x)
    {
        B->CreateUnreachable();
    }

    void create_return(MirReturn const &)
    {
        auto *irtype = state_->mir_->result_type;
        if (IrIsUnit(irtype)) {
            state_->create_return(nullptr);
            return;
        }
        auto const ret = mir_get_register(state_->mir_, MirRegister{0});
        auto *result = B->CreateLoad(*get_type(irtype), operand(ret));
        state_->create_return(result);
    }

    void create_branch(MirBranch const &x)
    {
        auto *condition = operand(x.cond);
        auto *then_block = get_successor_block(0);
        auto *else_block = get_successor_block(1);
        B->CreateCondBr(condition, then_block, else_block);
    }

    llvm::ConstantInt *into_constant_integral(MirConstant k)
    {
        auto const kdata = state_->mir_
            ->kcache->data->data[k.value];
        paw_assert(kdata.data->kind == IR_CONST_VALUE);
        switch (IR_KINDOF(kdata.data->value.type)) {
            case kIrBool:
                return X.create_bool(kdata.data->value.value.b);
            case kIrChar:
                return X.create_char(kdata.data->value.value.c);
            case kIrInt:
                switch (IR_INT_KIND(kdata.data->value.type)) {
                    case IR_INT8:
                    case IR_UINT8:
                        return X.create_i8(kdata.data->value.value.i8);
                    case IR_INT16:
                    case IR_UINT16:
                        return X.create_i16(kdata.data->value.value.i16);
                    case IR_INT32:
                    case IR_UINT32:
                        return X.create_i32(kdata.data->value.value.i32);
                    case IR_INT64:
                    case IR_UINT64:
                        return X.create_i64(kdata.data->value.value.i64);
                    case IR_ISIZE:
                    case IR_USIZE:
                        return X.create_isize((paw_Usize)kdata.data->value.value.isize);
                }
            default:
                paw_assert(IrIsFloat(kdata.data->value.type));
                switch (IR_FLOAT_KIND(kdata.data->value.type)) {
                    case IR_FLOAT32:
                        return llvm::cast<llvm::ConstantInt>(
                                llvm::ConstantExpr::getBitCast(
                                    X.create_f32(kdata.data->value.value.f32),
                                    X.get_i32_ty()));
                    case IR_FLOAT64:
                        return llvm::cast<llvm::ConstantInt>(
                                llvm::ConstantExpr::getBitCast(
                                    X.create_f64(kdata.data->value.value.f64),
                                    X.get_i64_ty()));
                }
        }
    }

    llvm::BasicBlock *create_unreachable_block() const
    {
        auto *c = X.get_context();
        auto *before = B->GetInsertBlock();
        auto *block = llvm::BasicBlock::Create(*c, "unreachable", *state_->get_fn());
        B->SetInsertPoint(block);
        B->CreateUnreachable();
        B->SetInsertPoint(before);
        return block;
    }

    void create_direct_switch(MirSwitch const &x)
    {
        auto *irtype = get_place_irtype(x.discr);
        auto *discr = operand(x.discr);
        if (IrIsFloat(irtype))
            discr = B->CreateBitCast(discr, X.get_i64_ty());
        auto *node = B->CreateSwitch(discr, x.has_otherwise
                    ? get_successor_block(x.arms->count)
                    : create_unreachable_block(),
                unsigned(x.arms->count));
        for (int i = 0; i < x.arms->count; ++i) {
            auto *k = into_constant_integral(x.arms->data[i].k);
            node->addCase(k, get_successor_block(i));
        }
    }

    void create_indirect_switch(MirSwitch const &x)
    {
        auto *c = X.get_context();
        auto *fn = state_->get_fn();
        paw_assert(x.has_otherwise);

        auto *discr = operand(x.discr);
        for (int i = 0; i < x.arms->count; ++i) {
            auto const kdata = *mir_const_data((Mir *)state_->mir_, x.arms->data[i].k);
            paw_assert(IrIsString(kdata.data->value.type));

            auto *target = get_constant_str((::Str const *)kdata.data->value.value.usize);
            auto *cond = B->CreateICmpEQ(create_strcmp(discr, target), X.create_i64(0));

            auto *false_block = llvm::BasicBlock::Create(*c, "", *fn);
            B->CreateCondBr(cond, get_successor_block(i), false_block);
            B->SetInsertPoint(false_block);
        }

        B->CreateBr(get_successor_block(x.arms->count));
    }

    bool can_switch_directly(IrType *irtype)
    {
        irtype = ir_remove_indirection(C, irtype);
        switch (IR_KINDOF(irtype)) {
            case kIrBool:
            case kIrChar:
            case kIrInt:
            case kIrFloat:
                return true;
            default:
                return false;
        }
    }

    void create_switch(MirSwitch const &x)
    {
        auto *irtype = get_place_irtype(x.discr);
        if (can_switch_directly(irtype))
            return create_direct_switch(x);
        return create_indirect_switch(x);
    }

    void create_goto(MirGoto const &)
    {
        auto *target_block = get_successor_block(0);
        B->CreateBr(target_block);
    }

    void set_result(MirPlace place, llvm::Value *value)
    {
        if (place.kind == MIR_PLACE_REGISTER) {
            state_->values_[(size_t)place.r.value] = value;
//TODO            B->CreateStore(value, state_->get_raw_value(place.r));
        } else {
            paw_assert(place.kind == MIR_PLACE_UPVALUE);
            B->CreateStore(value, state_->get_upvalue_ptr(unsigned(place.up)));
        }
    }


    std::unique_ptr<llvm::LLVMContext> ctx_;

    mutable Context X;
    Module *M;
    Compiler *C;
    llvm::IRBuilder<> *B;
    std::string modname_;
    llvm::TargetMachine *machine_;
    CodegenOptions options_;
    PawState *state_;

    llvm::GlobalValue *os_argc_;
    llvm::GlobalValue *os_argv_;

    // mapping from IR strings to runtime global variables
    struct StringDescriptor { llvm::Constant *text; llvm::Constant *length; };
    std::unordered_map<::Str const *, StringDescriptor> strings_;

    // List of mangled names referring to functions marked with the "test" annotation.
    // When the "CodegenOptions::build_tests" flag is set, an executable is generated
    // that runs each test function in sequence.
    std::vector<std::string> test_names_;

    // translation from IR types to cg module types
    IrTypeHashMap<Type *> types_;

    IrTypeHashMap<std::unique_ptr<Fn>> fns_;
    IrTypeHashMap<Mir const *> mirs_;

    std::unique_ptr<Str::Type> str_type_;
};


TypeTranslator::TypeTranslator(CodeGenerator &G, IrTypeHashMap<Type *> &types)
    : G(&G)
    , C(G.X.get_compiler())
    , X(&G.X)
    , types_(&types)
{
}

ObjectType *TypeTranslator::create_env_type(IrType *irtype)
{
    auto const *upvalues = G->mirs_.lookup(irtype)[0]->upvalues;
    std::vector<Type *> fields;
    fields.reserve(unsigned(upvalues->count));
    LIST_XFOREACH (upvalues, MirUpvalueInfo const, up)
        fields.push_back(get_or_create_type(up->type));
    return X->get_tuple_type(fields);
}

Type *TypeTranslator::translate_type(IrType *irtype)
{
    auto *const *type_ptr = types_->lookup(irtype);
    if (type_ptr != nullptr) return *type_ptr;
    auto *type = create_type(irtype);
    types_->insert(irtype, type);
    return type;
}

Type *TypeTranslator::get_or_create_type(IrType *irtype)
{
    if (ir_is_capturing_closure(G->C, irtype))
        return create_env_type(irtype);
    return translate_type(irtype);
}

Type *TypeTranslator::create_fn_type(IrType *irtype)
{
    Type *env_type = NULL;
    if (ir_is_capturing_closure(C, irtype))
        env_type = create_env_type(irtype);
    if (IrIsFnPtr(irtype)) {
        struct IrFnPtr const *t = IrGetFnPtr(irtype);
        return X->get_fn_type(
                get_or_create_type(t->result),
                get_or_create_types(t->params),
                env_type, IrIsNever(t->result));
    }
    auto const *mir = G->mirs_.lookup(irtype)[0];
    return X->get_fn_type(
            get_or_create_type(mir->result_type),
            get_or_create_types(mir->param_types),
            env_type, IrIsNever(mir->result_type));
}

PawState::PawState(CodeGenerator &G, Fn *fn, Mir const *mir, PawState *outer)
    : State(*G.get_context(), fn)
    , G(&G)
    , B(X->get_builder())
    , mir_(mir)
    , before_block_(B->GetInsertBlock())
    , outer_(outer)
    , blocks_(unsigned(mir->blocks->count))
    , values_(unsigned(mir->registers->count))
    , constants_(unsigned(mir->kcache->data->count))
    , captured_(unsigned(mir->captured->count))
    , upvalues_(unsigned(mir->upvalues->count))
{
    auto *X = G.get_context();
    auto *B = X->get_builder();
    auto *c = X->get_context();

    auto const is_capturing_closure = ir_is_capturing_closure(G.C, mir->type);
    auto const *fptr = IrGetFnPtr(IR_GET_FN(G.C, mir->type));

    // create debug information for the function
    {
//        auto const mod = ModuleInfo_get(G.C->modinfo, mir->modno);
//        auto const dirname = to_string(mod.dirname);
//        auto const modname = to_string(mod.name);
//        auto *DI = X->get_dibuilder();
//        auto const start = mir->span.start;
//        auto *type = fn->get_type();
//        auto *func = fn->get_fn();
//
//        disub_ = DI->createFunction(
//            X->get_compile_unit(),
//            modname,
//            modname,
//            X->get_difile(mir->modno),
//            unsigned(start.line),
//            (llvm::DISubroutineType *)type->get_dity(),
//            unsigned(start.line),
//            llvm::DINode::FlagZero,
//            llvm::DISubprogram::SPFlagDefinition);
//        func->setSubprogram(disub_);
    }

    paw_assert(!blocks_.empty());
    if (values_.empty())
        values_.resize(1 + fn->get_num_args());
    B->SetInsertPointPastAllocas(*fn);

    {
//TODO        // allocate memory for local variables
//TODO        auto *type = fn->get_type();
//TODO        auto const num_args = unsigned(fptr->params->count);
//TODO        // first local is the return value
//TODO        values_.front() = X->create_alloca(type->get_return_type());
//TODO        // copy arguments from base class
//TODO        auto const num_args = unsigned(fptr->params->count);
//TODO        for (auto i = 0U; i < num_args; ++i)
//TODO            values_[1 + i] = get_arg(i);
//TODO        // allocate stack memory for the rest of the locals
//TODO        for (auto i = 1 + num_args; i < unsigned(mir->locals->count); ++i) {
//TODO            auto const data = MirLocalDataList_get(mir->locals, int(i));
//TODO            auto *type = G.get_type(data.type);
//TODO            values_[i] = X->create_alloca(type);
//TODO        }
//TODO        for (auto i = 1 + num_args; i < unsigned(mir->registers->count); ++i) {
//TODO            auto const data = MirRegisterDataList_get(mir->registers, int(i));
//TODO            auto *type = G.get_type(data.type);
//TODO            values_[i] = X->create_alloca(type);
//TODO        }
    }

    if (is_capturing_closure) {
        auto *env_type = G.create_env_type(mir->upvalues);
        env_ = X->create_alloca(env_type);

        B->CreateStore(fn->load_env(), env_);
        for (auto i = 0U; i < upvalues_.size(); ++i) {
            auto *p = env_type->get_variant_ty(Discriminant::base());
            upvalues_[i] = B->CreateStructGEP(p, env_, i);
        }
    }

//TODO    // There should be no alloca instructions after this point. alloca can
//TODO    // only appear at the start of the entry block. Note that the entry
//TODO    // block is not contained in the "blocks_" list. It is a special basic
//TODO    // blocks not represented in the MIR.
//TODO    B->SetInsertPoint(get_entry());
//TODO
//TODO    for (int i = 0; i < mir->blocks->count; ++i) {
//TODO        auto const name = "bb" + std::to_string(i);
//TODO        blocks_[unsigned(i)] = llvm::BasicBlock::Create(*c, name, *fn);
//TODO    }

    if (blocks_.empty())
        blocks_.resize(1);

    blocks_[0] = get_entry();
    for (int i = 1; i < mir->blocks->count; ++i) {
        auto const name = "bb" + std::to_string(i);
        blocks_[unsigned(i)] = llvm::BasicBlock::Create(*c, name, *fn);
    }

    for (int i = 0; i < mir->kcache->data->count; ++i)
        constants_[unsigned(i)] = G.create_constant(mir->kcache->data->data[i]);

//TODO    B->CreateBr(blocks_.front());
    G.state_ = this;
}

PawState::~PawState()
{
    std::string error;
    llvm::raw_string_ostream os(error);
    if (llvm::verifyFunction(*fn_->get_fn(), &os)) {
        llvm::errs() << "\nfunction verification failed for "
            << fn_->get_fn()->getName() << ":\n" << error << "\n";
        auto const log_name = fn_->get_name() + "_failure.log";
        llvm::errs() << "IR dump located in `" << log_name << "`\n";
        print_ir(*fn_->get_fn(), log_name);
    }

    G->state_ = outer_;
}

llvm::Value *PawState::get_upvalue_ptr(unsigned index)
{
    return upvalues_.at(index);
}

static void link_compilation_artifact(paw_Env *P, std::string prefix)
{
    std::string const root_dir = PAW_BINARY_DIR;

    auto linker = Linker(P)
        .with_object(prefix + ".o")
        .with_arg("-L" + root_dir + "/std")
        .with_staticlib("paw_syscall");

    auto const o = P->options;
    for (int i = 0; i < o.num_library_dirs; ++i) {
        std::string const path(o.library_dirs[i]);
        linker.add_arg("-L" + path);
    }
    for (int i = 0; i < o.num_ld_paths; ++i) {
        std::string spec(o.ld_paths[i]);

        bool is_static = true;
        auto const pos = spec.find('=');
        if (pos != std::string::npos) {
            is_static = spec.starts_with("static");
            spec = spec.substr(pos + 1);
        }

        if (is_static) {
            linker.link_staticlib(spec);
        } else {
            linker.link_dylib(spec);
        }
    }

#if defined(PAW_OS_LINUX)
    // TODO: only link if `math` module imported
    linker.link_dylib("m");
#endif // defined(PAW_OS_LINUX)

    // invoke the linker
    std::move(linker)
        .finalize(prefix);
}

} // namespace paw::cg

void pawCodegen_generate(Compiler *C, TranslationUnit const *tu)
{
    using namespace paw::cg;
    auto *P = ENV(C);

    CodegenOptions const cgopt = {
        .target = P->options.target,
        .verify_module = P->options.verify_ir,
        .print_ir = P->options.dump_ir,
        .enable_asan = P->options.enable_asan,
        .build_tests = P->options.build_tests,
        .compile_only = P->options.compile_only,
        .add_debug_info = false,
        .opt_suffix = P->options.opt_suffix,
    };
    std::string prefix, filename;
    if (P->options.output_filename != nullptr) {
        if (P->options.output_dirname != nullptr) {
            std::string const dirname(P->options.output_dirname);
            prefix = dirname + PAW_FOLDER_SEPS[0];
        }
        filename = P->options.output_filename;
    } else {
        filename = tu->modname;
    }

    CodeGenerator cg(C, tu->modname, cgopt);
    cg.startup_module(tu->mirs, tu->mir_count);
    for (int i = 0; i < tu->mir_count; ++i)
        cg.define_fn(tu->mirs[i]);
    cg.compile_module(prefix, filename);
    cg.teardown_module();

    if (cgopt.build_tests) {
        link_compilation_artifact(P, prefix + "test_" + filename);
    } else if (!cgopt.compile_only) {
        link_compilation_artifact(P, prefix + filename);
    }
}

