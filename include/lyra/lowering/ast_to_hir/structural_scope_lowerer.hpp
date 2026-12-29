#pragma once

#include <optional>
#include <span>
#include <string>
#include <unordered_map>
#include <vector>

#include <slang/ast/Expression.h>
#include <slang/ast/Scope.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/TimingControl.h>
#include <slang/ast/symbols/BlockSymbols.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/MemberSymbols.h>
#include <slang/ast/symbols/ParameterSymbols.h>
#include <slang/ast/symbols/PortSymbols.h>
#include <slang/ast/symbols/SubroutineSymbols.h>
#include <slang/ast/symbols/VariableSymbols.h>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/continuous_assign.hpp"
#include "lyra/hir/delay3.hpp"
#include "lyra/hir/described_data_object.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/gate_instance.hpp"
#include "lyra/hir/lowering_ref.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/scope_construction.hpp"
#include "lyra/hir/structural_data_object.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/ast_to_hir/evaluator_answer.hpp"
#include "lyra/lowering/ast_to_hir/part_positions.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/data_object.hpp"
#include "lyra/support/strength_level.hpp"

namespace lyra::lowering::ast_to_hir {

// A scope as it is lowered, and how the object it is lowered from builds its
// children.
struct BuiltScope {
  hir::StructuralScope scope;
  hir::ScopeConstruction construction;
};

// A generate construct as its scope holds it, and the block the object being
// lowered builds at each of its places.
struct BuiltGenerate {
  hir::Generate generate;
  std::vector<hir::BlockConstruction> blocks;
};

// An instance member as its scope holds it, and the specialization the object
// being lowered makes at each object it stands for, in row-major order.
struct BuiltInstanceMember {
  hir::InstanceMemberDecl member;
  std::vector<hir::LoweringRef> made;
};

// The ports a scope declares, by the net or variable each connects inside it,
// several ports connecting one being listed each in its own position.
using DescribedPorts = std::unordered_map<
    const slang::ast::Symbol*, std::vector<support::DescribedPort>>;

// Per-structural-scope lowerer: produces one hir::StructuralScope populated
// with the members of a slang scope (variables, subroutines, processes,
// continuous assigns, generates), and how the object it is lowered from builds
// each block those generates hold. Constructed once per elaborated structural
// scope -- the unit root, and each block instance of a generate, which is
// lowered from its own elaboration (LRM 27.4, 27.5); runs once via Run(frame).
//
// Run stack-allocates the output scope, threads `&scope` through the WalkFrame
// so per-member handlers write to it via `frame.current_structural_scope`, and
// returns the scope by value when the walk completes.
class StructuralScopeLowerer {
 public:
  StructuralScopeLowerer(
      UnitLowerer& unit_lowerer, const slang::ast::Scope& scope)
      : owner_(&unit_lowerer),
        slang_scope_(&scope),
        frame_(unit_lowerer.LookupScopeFrame(scope)) {
  }

  // Stack-allocates the output `hir::StructuralScope`, walks every member of
  // the elaboration it is lowered from into it, and returns it beside how that
  // object builds its children. `parent_frame` is the caller's walk frame; this
  // scope's own ScopeFrameId and `&scope` are pushed by Run before dispatching
  // to per-member helpers. A member or a connection holding what is not yet
  // supported is reported and the walk goes on to the next, so every such one
  // is named; then nothing comes back. Every declaration of the scope that
  // cannot be lowered is reported too, and then the walk stops before any
  // member, since every member may name one. A refused body of a class or a
  // covergroup the scope replicates is that class's, and leaves the scope
  // whole.
  auto Run(WalkFrame parent_frame) -> std::optional<BuiltScope>;

  // Reports what a member of this scope, or a connection it makes, holds that
  // is not yet supported.
  void Refuse(diag::Diagnostic refused);

  [[nodiscard]] auto LoweredFrom() const -> const slang::ast::Scope& {
    return *slang_scope_;
  }

  // This scope's identity on the walk, which a declaration added to it is
  // bound against.
  [[nodiscard]] auto Frame() const -> ScopeFrameId {
    return frame_;
  }

  [[nodiscard]] auto Owner() -> UnitLowerer& {
    return *owner_;
  }
  [[nodiscard]] auto Owner() const -> const UnitLowerer& {
    return *owner_;
  }

  // Walker entry for structural-context expression lowering (continuous
  // assigns, structural var initializers).
  auto LowerExpr(const slang::ast::Expression& expr, WalkFrame frame)
      -> diag::Result<hir::Expr>;

  // What this scope has built of the numbers of parts its code names that
  // differ between its objects.
  [[nodiscard]] auto Derived() -> DerivedNumbers& {
    return derived_;
  }

 private:
  void DeclareDifferingParameters(hir::StructuralScope& scope, WalkFrame frame);
  auto SuppliedDeclarationOf(
      const slang::ast::ParameterSymbol& parameter, WalkFrame frame)
      -> diag::Result<hir::StructuralDataObjectKind>;
  auto DeclareSettledValue(
      hir::StructuralScope& scope, const slang::ast::ValueSymbol& value,
      hir::StructuralDataObjectKind kind) -> diag::Result<void>;
  auto BuildInstanceMember(
      const slang::ast::Symbol& declared,
      std::span<const slang::ast::InstanceSymbol* const> elements,
      std::vector<hir::UnpackedRange> dims, WalkFrame frame)
      -> diag::Result<BuiltInstanceMember>;
  auto PopulateMember(const slang::ast::Symbol& member, WalkFrame frame)
      -> diag::Result<void>;
  // Populates what a construct that opens no scope of its own declares, as
  // members of this scope.
  auto PopulateTransparentScopeMembers(
      const slang::ast::Scope& transparent, WalkFrame frame)
      -> diag::Result<void>;
  auto PopulateInterfacePortMember(
      const slang::ast::InterfacePortSymbol& port, WalkFrame frame)
      -> diag::Result<void>;
  auto RecordExternDefinition(
      const slang::ast::SubroutineSymbol& definition, WalkFrame frame)
      -> diag::Result<void>;
  auto PopulateVariableMember(
      const slang::ast::VariableSymbol& var, WalkFrame frame)
      -> diag::Result<void>;
  auto PopulateNetMember(const slang::ast::NetSymbol& net, WalkFrame frame)
      -> diag::Result<void>;
  auto PopulateSubroutineMember(
      const slang::ast::SubroutineSymbol& sym, WalkFrame frame)
      -> diag::Result<void>;
  auto PopulateArgumentDefaults(
      const slang::ast::SubroutineSymbol& sym, WalkFrame frame)
      -> diag::Result<void>;
  auto PopulateForeignImportMember(
      const slang::ast::SubroutineSymbol& sym, WalkFrame frame)
      -> diag::Result<void>;
  auto DefineEvaluator(
      const slang::ast::Symbol& holder, std::string name,
      const slang::ast::Expression& expr, EvaluatorAnswer answer,
      hir::TypeId result_type, hir::ParamDirection result_direction,
      std::span<const slang::ast::FormalArgumentSymbol* const> parameters,
      WalkFrame frame) -> diag::Result<void>;
  auto PopulateModportMember(
      const slang::ast::ModportSymbol& modport, WalkFrame frame)
      -> diag::Result<void>;
  auto PopulateClockingMember(
      const slang::ast::ClockingBlockSymbol& block, WalkFrame frame)
      -> diag::Result<void>;
  auto PopulateClockingEvaluators(
      const slang::ast::ClockingBlockSymbol& block, WalkFrame frame)
      -> diag::Result<void>;
  auto PopulatePortMember(const slang::ast::PortSymbol& port, WalkFrame frame)
      -> diag::Result<void>;
  auto PopulateProceduralBlockMember(
      const slang::ast::ProceduralBlockSymbol& proc, WalkFrame frame)
      -> diag::Result<void>;
  auto PopulateContinuousAssignMember(
      const slang::ast::ContinuousAssignSymbol& sym, WalkFrame frame)
      -> diag::Result<void>;
  auto PopulateGenerateArrayMember(
      const slang::ast::GenerateBlockArraySymbol& array, WalkFrame frame)
      -> diag::Result<void>;
  auto PopulateGenerateBlockMember(
      const slang::ast::GenerateBlockSymbol& block, WalkFrame frame)
      -> diag::Result<void>;
  auto PopulateInstanceMember(
      const slang::ast::InstanceSymbol& inst, WalkFrame frame)
      -> diag::Result<void>;
  auto PopulateInstanceArrayMember(
      const slang::ast::InstanceArraySymbol& array, WalkFrame frame)
      -> diag::Result<void>;
  // A primitive instance -- a gate, a switch or a user-defined primitive -- and
  // an array of them, each element of which is a primitive instance of its own
  // (LRM 28.3.6).
  auto PopulatePrimitiveMember(
      const slang::ast::PrimitiveInstanceSymbol& primitive, WalkFrame frame)
      -> diag::Result<void>;
  auto PopulatePrimitiveArrayMember(
      const slang::ast::InstanceArraySymbol& array, WalkFrame frame)
      -> diag::Result<void>;
  void PopulatePortConnections(
      const slang::ast::Scope& slang_scope, WalkFrame frame);
  auto PopulateNetAliasMember(
      const slang::ast::NetAliasSymbol& alias, WalkFrame frame)
      -> diag::Result<void>;
  // What a reader reaching the design by name finds of one data object of this
  // scope (LRM 21.7.1.2) that each object holds: its cell as the scope's own
  // code reaches it, and, where `ports` connects it, each port connecting it
  // (LRM 21.7.4.2); nothing where such a reader describes no value of its kind.
  auto DescribedEntryOf(
      const slang::ast::ValueSymbol& value, const DescribedPorts& ports,
      WalkFrame frame) -> diag::Result<std::optional<hir::DescribedDataObject>>;
  // What such a reader finds of a parameter or a specparam every object of the
  // scope holds alike, written in `lexical_scope` (LRM 37.28): the value
  // `settled` elaboration gave it.
  auto DescribedConstantOf(
      const slang::ast::ValueSymbol& value, const slang::ConstantValue& settled,
      std::optional<hir::ProceduralScopeId> lexical_scope, WalkFrame frame)
      -> diag::Result<std::optional<hir::DescribedDataObject>>;
  // What such a reader finds of a type parameter written in `lexical_scope`
  // (LRM 37.28).
  auto DescribedTypeParameterOf(
      const slang::ast::TypeParameterSymbol& parameter,
      std::optional<hir::ProceduralScopeId> lexical_scope)
      -> diag::Result<hir::DescribedTypeParameter>;
  // What such a reader finds of a defparam of this scope (LRM 23.10.1).
  [[nodiscard]] auto DescribedDefParamOf(
      const slang::ast::DefParamSymbol& def_param) const
      -> hir::DescribedDefParam;
  // Adds to `scope` each parameter the instantiation declaring `instance`
  // assigns (LRM 23.10.2, 37.28).
  auto DescribeParamAssigns(
      const slang::ast::Symbol& instance, hir::StructuralScope& scope)
      -> diag::Result<void>;
  // Adds to `scope` what a reader by name finds of `member`, a declaration of
  // the scope or of its block or subroutine `lexical_scope`.
  auto DescribeMember(
      const slang::ast::Symbol& member,
      std::optional<hir::ProceduralScopeId> lexical_scope,
      const DescribedPorts& ports, hir::StructuralScope& scope, WalkFrame frame)
      -> diag::Result<void>;
  // Adds to `scope` what a reader by name finds of what the scope declares
  // itself, and of the constants `written` its blocks and subroutines declare.
  void DescribeScope(
      hir::StructuralScope& scope, const DescribedPorts& ports,
      std::span<const WrittenConstant> written, WalkFrame frame);
  // Defines each static variable, and each constant differing per object, that
  // a body of this scope writes (LRM 6.21): a data object of the scope written
  // in the block or subroutine the source puts it in, whose initializer is an
  // expression of the scope run once before any procedure starts (LRM 10.5).
  // What a reader by name finds of each is stated beside its definition.
  auto DefineWrittenStatics(
      std::span<const WrittenStatic> statics, WalkFrame frame)
      -> std::vector<hir::DescribedDataObject>;
  auto DefineWrittenStatic(const WrittenStatic& written, WalkFrame frame)
      -> diag::Result<std::optional<hir::DescribedDataObject>>;
  auto LowerContinuousAssign(
      const slang::ast::ContinuousAssignSymbol& sym, WalkFrame frame)
      -> diag::Result<hir::ContinuousAssign>;
  // A continuous assignment to `lhs`, already lowered, writing `writes` each
  // time it runs, of what `driving` gives.
  auto BuildContinuousAssign(
      source::SpanId span, hir::ExprId lhs,
      std::vector<hir::StaticPrefix> writes, hir::Expr rhs,
      const slang::ast::Expression& driving,
      const slang::ast::Symbol& containing, support::DriveStrength strength,
      const slang::ast::TimingControl* delay, WalkFrame frame)
      -> diag::Result<hir::ContinuousAssign>;
  // The delays a continuous assignment, a net declaration or a gate instance is
  // written with (LRM 10.3.3, 28.16), as many as the source gave.
  auto LowerDelay3(const slang::ast::TimingControl& delay, WalkFrame frame)
      -> diag::Result<hir::Delay3>;
  auto LowerGateInstance(
      const slang::ast::PrimitiveInstanceSymbol& gate, WalkFrame frame)
      -> diag::Result<hir::GateInstance>;
  auto BuildGenerateFromArray(
      const slang::ast::GenerateBlockArraySymbol& array, WalkFrame frame)
      -> diag::Result<BuiltGenerate>;
  auto BuildGenerateFromBlock(
      const slang::ast::GenerateBlockSymbol& block, WalkFrame frame)
      -> diag::Result<BuiltGenerate>;

  UnitLowerer* owner_;
  const slang::ast::Scope* slang_scope_;
  ScopeFrameId frame_;
  hir::ScopeConstruction construction_;
  DerivedNumbers derived_;
  // Whether a member of this scope was refused, which may leave one of its
  // declarations undefined.
  bool refused_ = false;
};

}  // namespace lyra::lowering::ast_to_hir
