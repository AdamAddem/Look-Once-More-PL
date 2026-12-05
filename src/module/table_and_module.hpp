#pragma once
#include "edenlib/shortened_macros.hpp"
#include "edenlib/type_flags.hpp"
#include "types.hpp"

#include "edenlib/macros.hpp"
#include "edenlib/utils.hpp"
#include "edenlib/type_aliases.hpp"
#include "edenlib/vectors/swap_vector.hpp"
#include "edenlib/flat_map.hpp"

namespace LOM {
using namespace eden::type_aliases;

namespace Symbol {

static constexpr auto name_search = [] (auto const& e, std::string_view key) { return e.nameof() == key; };
static constexpr auto id_search = [] (auto const& e, u16_t id) { return e.id == id; };
static constexpr auto get_id_of = [] (auto const& e) { return e.id; };

struct Variable {
  TypeID typeID;
  Qualifiers qualifiers;
  bool is_public;

  constexpr Variable(TypeID typeID, Qualifiers qualifiers, bool is_public) noexcept
  : typeID(typeID), qualifiers(qualifiers), is_public(is_public) { }

};

struct Function {

  eden::flat_map16<std::string_view, Variable> locals;
  TypeID return_typeID{errorID};
  char const* name;
  u32_t name_len;
  bool is_public{};
  bool is_variadic{};
  u8_t num_parameters{};

  constexpr Function(std::string_view name, bool is_public, eden::flat_map16<std::string_view, Variable>&& parameters, TypeID return_typeID)
  : locals(std::move(parameters)), return_typeID(return_typeID),
    name(name.data()), name_len(name.length()),
    is_public(is_public), num_parameters(eden::narrow<u8_t>(locals.size()))
    {}

  InlineNodiscardCXPR std::string_view nameof() const noexcept { return {name, name_len}; }

#define pre assert(not locals.contains(var_name));
  InlineCXPR void addLocal(TypeID var_typeID, Qualifiers var_qualifiers, std::string_view var_name) noexcept { pre 
    (void) locals.emplace(std::move(var_name), Variable{var_typeID, var_qualifiers, false}); 
  }
#undef pre

  // returns nullptr if non-existent. pointer invalidated if another local is added.
  NodiscardCXPR Variable const* getLocal(std::string_view variable_name) const noexcept { return locals.find(variable_name); }

  // reference invalidated if another local is added.
#define pre assert(locals.size() > local_id);
  NodiscardCXPR Variable const& getLocal(u16_t local_id) const noexcept { pre return locals.getFromIndex(local_id); }
#undef pre

};

}

class SymbolTable {
  friend class Module;
  using Function = Symbol::Function;
  using Variable = Symbol::Variable;

  static constexpr auto name_search = Symbol::name_search;
  static constexpr auto id_search = Symbol::id_search;
  static constexpr auto get_id_of = Symbol::get_id_of;

  eden::flat_map<std::string_view, Function> functions;
  eden::flat_map<std::string_view, Variable> variables;

  InlineNodiscardCXPR Function& current_scope() noexcept { assert(not functions.empty()); return functions.values().back(); }
  InlineNodiscardCXPR Function const& current_scope() const noexcept { assert(not functions.empty()); return functions.values().back(); }
public:

#define pre assert(not variables.contains(var_name));
  InlineCXPR void addVariable(TypeID var_typeID, Qualifiers var_qualifiers, std::string_view var_name, bool is_public) noexcept { pre
    (void) variables.emplace(std::move(var_name), Variable{var_typeID, var_qualifiers, is_public}); 
  }
#undef pre

  // returns nullptr if non-existent. pointer may be invalidated if another variable is added.
  InlineNodiscardCXPR Variable const* getVariable(std::string_view variable_name) const noexcept { return variables.find(variable_name); }

  // Reference may be invalidated if another variable is added.
#define pre assert(variables.size() > variable_id);
  NodiscardCXPR Variable const& getVariable(u16_t variable_id) const noexcept { pre return variables.getFromIndex(variable_id); }
#undef pre

  // returns nullptr if non-existent / not public. pointer may be invalidated if another variable is added.
  NodiscardCXPR Variable const*
  getPublicVariable(std::string_view variable_name) const noexcept {
    auto const variable = variables.find(variable_name);
    if (variable == nullptr or not variable->is_public) return nullptr;
    return variable;
  }

  // variable must be contained within this module
  InlineCXPR sz_t getVariableID(eden::UnsafeTag, Variable const* var) const noexcept { return variables.index_of(eden::unsafe, var); }

  // this is linear
  // variable must be contained within this module
  InlineCXPR std::string_view getVariableName(eden::UnsafeTag, Variable const* var) const noexcept { return variables.getKeyOf(variables.index_of(eden::unsafe, var)); }
  
  InlineNodiscardCXPR sz_t num_variables() const noexcept { return variables.size(); }

  // returns nullptr if non-existent. pointer invalidated if another function is added.
  InlineNodiscardCXPR Function const* getFunction(std::string_view function_name) const noexcept { return functions.find(function_name); }

  // Reference is stable unless another function is added or searched not using ID.
#define pre assert(functions.size() > function_id);
  NodiscardCXPR Function const& getFunction(u16_t function_id) const noexcept { pre return functions.getFromIndex(function_id); }
#undef pre

  NodiscardCXPR std::span<Function const> getFunctions() const noexcept { return functions.values(); }

  // returns nullptr if non-existent / not public. pointer is not stable and may be invalidated if another function is added or searched.
  NodiscardCXPR Function const*
  getPublicFunction(std::string_view function_name) const noexcept {
    auto const function = functions.find(function_name);
    if (function == nullptr or not function->is_public) return nullptr;
    return function;
  }

#define pre assert(not functions.contains(fn.nameof()));
  InlineCXPR void addFunction(Function&& fn) noexcept { pre functions.emplace(fn.nameof(), std::move(fn)); }
#undef pre

  // function must be contained within this module
  InlineCXPR sz_t getFunctionID(eden::UnsafeTag, Function const* fn) const noexcept { return functions.index_of(eden::unsafe, fn); }

#define pre assert(not current_scope().getLocal(local_name));
  InlineCXPR void addLocal(TypeID local_typeID, Qualifiers local_qualifiers, std::string_view local_name) noexcept { pre current_scope().addLocal(local_typeID, local_qualifiers, local_name); }
#undef pre

  InlineNodiscardCXPR bool containsLocal(std::string_view local_name) const noexcept { return current_scope().getLocal(local_name) not_eq nullptr; }

};

class Module final : public SymbolTable {
  static constexpr auto search_pred = [] (auto const& type, auto const& other_type) { return type.sameAs(other_type); };
  static constexpr auto named_search_pred = [] (auto const& type, std::string_view name) { return type.nameof() == name; };

  eden::swap_vector<ArrayType> array_types; // using a swap vector here is bad, we should only ever use search_noswap. TODO: Change
  eden::flat_map16<std::string_view, CustomType> custom_types;
  u16_t id;
//byte_t _pad[6];

public:
  InlineCXPR explicit Module(u16_t module_id) noexcept : id(module_id) {}

  InlineNodiscardCXPR u16_t getID()         const noexcept { return id; }
  InlineNodiscardCXPR sz_t numArrayTypes()  const noexcept { return array_types.size(); }
  InlineNodiscardCXPR sz_t numCustomTypes() const noexcept { return custom_types.size(); }

  InlineNodiscardCXPR TypeID 
  addArrayType(TypeID sub_typeID, u64_t array_size) noexcept {
    ArrayType tmp{sub_typeID, array_size};
    auto const arr = array_types.search_noswap(search_pred, tmp);

    TypeID res{.derived = TypeID::ARRAY, .module_id = id, .id = 0};
    if(arr)
      res.id = eden::narrow<u16_t>(array_types.index_of(eden::unsafe, arr));
    else
      array_types.emplace_back(std::move(tmp)),
      res.id = eden::narrow<u16_t>(array_types.size() - 1);
    
    return res;
  }

  // returns errorID if type already exists
  InlineNodiscardCXPR TypeID
  addCustomType(std::string_view type_name, eden::flat_map<std::string_view, Variable>&& members) noexcept {
    auto const [idx, success] = custom_types.emplace(std::move(type_name), CustomType{});
    if(not success) return errorID;
    
    custom_types.getFromIndex(idx).member_table().variables = std::move(members);
    return TypeID{ .derived = TypeID::CUSTOM, .module_id = id, .id = eden::narrow<u16_t>(idx) };
  }

#define pre assert(array_typeID.module_id == id); assert(array_typeID.derived == TypeID::ARRAY); assert(not array_typeID.isPointer());
  InlineNodiscardCXPR ArrayType const& getArrayType(TypeID array_typeID) const noexcept { pre return array_types[array_typeID.id]; }
#undef pre

#define pre assert(custom_typeID.module_id == id); assert(custom_typeID.isCustom());
  InlineNodiscardCXPR CustomType const& getCustomType(TypeID custom_typeID) const noexcept { pre return custom_types.getFromIndex(custom_typeID.id); }
#undef pre

#define pre assert(custom_typeID.module_id == id); assert(custom_typeID.isCustom());
  InlineNodiscardCXPR std::string_view 
  getCustomTypeName(TypeID custom_typeID) const noexcept { pre return custom_types.getKeyOf(custom_typeID.id); }
#undef pre

  // returns errorID if not found
  InlineNodiscardCXPR TypeID
  getCustomTypeID(std::string_view name) noexcept {
    auto const custom = custom_types.find(name);
    if(custom)
      return {.derived = TypeID::CUSTOM, .module_id = id, .id = eden::narrow<u16_t>(custom_types.index_of(eden::unsafe, custom))};
    else
      return errorID;
  }

};

#include "table_and_module_sync.hpp"
static_assert(sizeof(SymbolTable) == SYMBOL_TABLE_SIZE);
static_assert(alignof(SymbolTable) == SYMBOL_TABLE_ALIGNMENT);
static_assert(sizeof(Module) == MODULE_SIZE);
static_assert(alignof(Module) == MODULE_ALIGNMENT);

}