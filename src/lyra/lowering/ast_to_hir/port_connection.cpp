#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/EvalContext.h>
#include <slang/ast/Expression.h>
#include <slang/ast/HierarchicalReference.h>
#include <slang/ast/Scope.h>
#include <slang/ast/SemanticFacts.h>
#include <slang/ast/ValuePath.h>
#include <slang/ast/expressions/MiscExpressions.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/PortSymbols.h>
#include <slang/ast/symbols/ValueSymbol.h>
#include <slang/ast/types/Type.h>
#include <slang/numeric/ConstantValue.h>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/owned_child_step.hpp"
#include "lyra/hir/published_callable.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_target.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/structural_data_object.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/unit_signature.hpp"
#include "lyra/lowering/ast_to_hir/accesses.hpp"
#include "lyra/lowering/ast_to_hir/climb.hpp"
#include "lyra/lowering/ast_to_hir/connected_interface.hpp"
#include "lyra/lowering/ast_to_hir/expression/slang_atoms.hpp"
#include "lyra/lowering/ast_to_hir/instance_array_shape.hpp"
#include "lyra/lowering/ast_to_hir/net_overlay.hpp"
#include "lyra/lowering/ast_to_hir/published_projection.hpp"
#include "lyra/lowering/ast_to_hir/sensitivity.hpp"
#include "lyra/lowering/ast_to_hir/structural_scope_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/unconnected_input.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/data_object.hpp"
#include "lyra/support/port_direction.hpp"
#include "lyra/support/scope_kind.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

auto PortConnectionUnsupported(source::SpanId span, base::DiagFormat<> message)
    -> std::unexpected<diag::Diagnostic> {
  return diag::Fail(
      span, diag::DiagCode::kUnsupportedPortConnectionForm,
      base::DiagMessage(message));
}

// The child instance one set of connections reaches, and how this scope reaches
// it: the typed step onto the instance, the instance array it is an element of,
// and the frame the step is taken from. Every port of the instance is connected
// against this one record.
struct ConnectedChild {
  const slang::ast::InstanceSymbol* instance = nullptr;
  const hir::UnitSignature* signature = nullptr;
  // The step's selects are the instance's position in each dimension of the
  // instance array it is an element of, counted from the lower end of the
  // range that dimension declares.
  hir::OwnedChildStep step;
  // The ranges of that instance array, outermost first; none for an instance
  // standing alone.
  std::vector<hir::UnpackedRange> instance_dims;
  ScopeFrameId home_frame;
  source::Span span;
};

// Whether the instantiation left the input `port` to its declared default
// (LRM 23.2.2.4). The front end keeps that fact to itself and answers
// `conn`'s expression with the port's own initializer, the very object, so the
// two being one object is the answer.
auto TakesTheDefault(
    const slang::ast::PortConnection& conn, const slang::ast::PortSymbol& port)
    -> bool {
  return port.hasInitializer() && conn.getExpression() == port.getInitializer();
}

// Where the source writes `conn`, a connection of a port of `child`: where the
// expression it connects is, and where the instance is when it writes none --
// the port left unconnected, or to its default.
auto ConnectionPlace(
    const ConnectedChild& child, const slang::ast::PortConnection& conn)
    -> source::Span {
  const slang::ast::Expression* expr = conn.getExpression();
  const auto* port = conn.port.as_if<slang::ast::PortSymbol>();
  if (expr == nullptr || (port != nullptr && TakesTheDefault(conn, *port))) {
    return child.span;
  }
  return frontend::PointSpanOf(expr->sourceRange.start());
}

// The route from this scope to a member the child published: one typed step
// onto the instance, then the position that member sits at in the class its
// signature describes (LRM 23.3.3). Every connection reaches the child's side
// this way, whichever kind of port it is.
auto PublishedMemberRoute(
    const ConnectedChild& child, hir::PublishedMemberLeaf member)
    -> hir::ValueRoute {
  return hir::ValueRoute{
      .base = hir::InUnitBase{.hops = {}},
      .steps = {hir::AsPathStep(child.step)},
      .leaf = std::move(member)};
}

// The default an input of `child` the instantiation omits takes, asked of the
// child object (LRM 23.2.2.4).
auto ChildPortDefault(
    UnitLowerer& unit_lowerer, const ConnectedChild& child,
    hir::PublishedCallableId evaluate, source::SpanId span) -> hir::Expr {
  const hir::ScopeClassId scope_class =
      unit_lowerer.ScopeClassOf(child.signature->unit_name);
  const ScopeRoute onto_child{
      .base = hir::InUnitBase{.hops = {}},
      .steps = {hir::AsPathStep(child.step)},
      .place = InPublishedScope{.scope_class = scope_class, .within = {}},
      .open = {}};
  return PortDefault(
      unit_lowerer.Unit().scope_classes.Signature(scope_class), scope_class,
      evaluate,
      unit_lowerer.MakeRoutedObjectRef(
          child.home_frame, onto_child,
          unit_lowerer.ScopeClassTypeOf(scope_class)),
      span);
}

// The correspondence LRM 23.3.3.5 fixes between the positions a port stands for
// and the objects an actual supplies. One side is what the child published and
// where the child stands in its instance array, and the other is what this
// unit worked out from its own declarations, and a value of this type exists
// only where the two stated the same shape -- so how many objects there are and
// which one stands at a position are both answered out of that agreement. A
// count read off one side alone agrees with itself whatever the other says,
// which is how a connection comes to pair positions that do not correspond
// with nothing able to report it.
class PairedPositions {
 public:
  // Each side arrives as the thing it already is -- a shape read off a
  // signature and the place the child stands in its instance array, a reach
  // built by a walk -- so neither can be passed where the other belongs. The
  // front end refuses an actual whose shape is neither the port's nor the
  // array's followed by the port's (LRM 23.3.3.5), so the two always meet.
  [[nodiscard]] static auto Meet(
      const hir::UnitObjectsType& published, const ConnectedChild& child,
      const ScopeRoute& reach) -> PairedPositions {
    // A port binds every object it stands for, so every position of every
    // dimension it declares is in play: the same statement the actual makes
    // about what it kept, at its own width.
    std::vector<OpenDimension> port = WholeDimensions(published.ranges);
    const auto kept_count = [](const OpenDimension& dim) {
      return dim.kept.count;
    };
    // An actual of the shape the port stands for goes whole to the instance,
    // and so to every element of the instance array it may be one of.
    if (std::ranges::equal(port, reach.open, {}, kept_count, kept_count)) {
      return PairedPositions{{}, std::move(port), reach.open};
    }
    // Otherwise its slowest-varying dimensions are the instance array's, and
    // the element takes the part standing where it stands, matched left index
    // to left index; what is left over is the element's port.
    std::vector<OpenDimension> whole = WholeDimensions(child.instance_dims);
    const std::size_t array_dims = whole.size();
    whole.insert(whole.end(), port.begin(), port.end());
    if (!std::ranges::equal(whole, reach.open, {}, kept_count, kept_count)) {
      throw InternalError(
          "PairedPositions::Meet: the front end refuses an actual whose "
          "dimensions are neither the port's nor the instance array's followed "
          "by the port's (LRM 23.3.3.5)");
    }
    std::vector<std::uint32_t> element_coordinate(array_dims);
    for (std::size_t dim = 0; dim < array_dims; ++dim) {
      element_coordinate[dim] = reach.open[dim].PositionFromLeft(
          whole[dim].OffsetFromLeft(child.step.selects[dim]));
    }
    return PairedPositions{
        std::move(element_coordinate),
        std::move(port),
        {reach.open.begin() + static_cast<std::ptrdiff_t>(array_dims),
         reach.open.end()}};
  }

  // How many objects the connection binds.
  [[nodiscard]] auto Count() const -> std::uint64_t {
    std::uint64_t count = 1;
    for (const OpenDimension& dim : port_) {
      count *= dim.kept.count;
    }
    return count;
  }

  // The coordinate of the object paired with the port's `position`, outermost
  // first: where the element stands, then where the position stands. Both
  // sides count their own positions from the lower end of the range each
  // declared, so the pairing runs through the offset from the left end, which
  // is what the standard matches: the port's leftmost element is the actual's
  // leftmost, whichever way either was declared.
  [[nodiscard]] auto CoordinateAt(std::uint64_t position) const
      -> std::vector<std::uint32_t> {
    std::vector<std::uint32_t> coordinate = element_coordinate_;
    coordinate.resize(element_coordinate_.size() + port_.size());
    std::uint64_t remaining = position;
    for (std::size_t dim = port_.size(); dim-- > 0;) {
      const std::uint32_t width = port_[dim].kept.count;
      const auto within = static_cast<std::uint32_t>(remaining % width);
      remaining /= width;
      coordinate[element_coordinate_.size() + dim] =
          actual_[dim].PositionFromLeft(port_[dim].OffsetFromLeft(within));
    }
    return coordinate;
  }

 private:
  PairedPositions(
      std::vector<std::uint32_t> element_coordinate,
      std::vector<OpenDimension> port, std::vector<OpenDimension> actual)
      : element_coordinate_(std::move(element_coordinate)),
        port_(std::move(port)),
        actual_(std::move(actual)) {
  }

  // The coordinate, in the actual's dimensions the instance array took, of
  // the part the element is given.
  std::vector<std::uint32_t> element_coordinate_;
  std::vector<OpenDimension> port_;
  std::vector<OpenDimension> actual_;
};

// What a route to the object bound at a position of the port ends at: one
// object, of the class of `bound`, the interface instance the front end bound
// there.
auto PeerLeafOf(
    UnitLowerer& unit_lowerer, const slang::ast::InstanceSymbol& bound)
    -> hir::ScopeLeaf {
  return hir::ScopeLeaf{
      .type = unit_lowerer.ScopeClassTypeOf(
          unit_lowerer.ScopeClassOfInstance(bound))};
}

// One route per object the port stands for, pairing each of its positions with
// one the actual left open (LRM 23.3.3.4, 23.3.3.5), and ending at the
// instance `bound` holds for that position. A port standing for one instance
// has no open coordinate and no position to pair, which is the same walk over
// nothing rather than a case of its own.
auto RoutesToPairedObjects(
    UnitLowerer& unit_lowerer, const ScopeRoute& reach,
    const hir::UnitObjectsType& behind, const ConnectedChild& child,
    std::span<const slang::ast::InstanceSymbol* const> bound)
    -> std::vector<hir::ObjectRoute> {
  if (reach.steps.empty()) {
    throw InternalError(
        "RoutesToPairedObjects: a reach through an interface port starts at "
        "that port's own step, so there is always a step to pick an object out "
        "of");
  }
  const PairedPositions paired = PairedPositions::Meet(behind, child, reach);
  const std::uint64_t objects = paired.Count();
  std::vector<hir::ObjectRoute> peers;
  peers.reserve(objects);
  for (std::uint64_t position = 0; position < objects; ++position) {
    // Every position reaches the same member and differs only in which object
    // of it the last step picks, so the route is the walk's with that one
    // coordinate written onto its end. A port standing for one instance and
    // given the actual whole writes an empty coordinate, which leaves the
    // walk's own route as it stands.
    const std::vector<std::uint32_t> coordinate = paired.CoordinateAt(position);
    std::vector<hir::PathStep> steps = reach.steps;
    std::vector<std::uint32_t>& selects = steps.back().selects;
    selects.insert(selects.end(), coordinate.begin(), coordinate.end());
    peers.push_back(
        hir::ObjectRoute{
            .base = reach.base,
            .steps = std::move(steps),
            .leaf = PeerLeafOf(unit_lowerer, *bound[position])});
  }
  return peers;
}

// The routes to the interface instances a connection names (LRM 25.3). An
// actual written as an interface port of a scope enclosing the connection is
// the port's own route; every other actual names instances somewhere on the
// object tree, reached by the same walk every reference across an instance
// boundary uses.
//
// What comes back has met what the child published about how many objects
// belong there: however the actual is written, the instances the front end
// bound to the port are counted against that here.
auto InterfaceActualRoutes(
    UnitLowerer& unit_lowerer, const ConnectedChild& child,
    const slang::ast::PortConnection& conn, const hir::UnitObjectsType& behind,
    WalkFrame frame) -> diag::Result<std::vector<hir::ObjectRoute>> {
  const source::SpanId span = frame.InternSpan(ConnectionPlace(child, conn));
  const slang::ast::Expression* actual = conn.getExpression();
  const auto* named =
      actual == nullptr
          ? nullptr
          : actual->as_if<slang::ast::ArbitrarySymbolExpression>();
  // Which instance is bound at each of the port's positions is what the front
  // end settled for this elaboration, in the port's own order.
  const std::vector<const slang::ast::InstanceSymbol*> instances =
      ConnectedInterfaceOf(conn.getIfaceConn()).instances;
  if (instances.empty()) {
    throw InternalError(
        "InterfaceActualRoutes: the front end leaves no interface port "
        "unconnected (LRM 23.3.3.4) -- please report this as a bug");
  }
  // How many objects the member stands for is what the child published; how
  // many this connection supplies is what the parent worked out from the
  // frontend. Each side counted its own and they meet here -- a count taken
  // from the other would agree with it whatever it said, and the two would then
  // build different layouts with nothing able to report it.
  if (instances.size() != behind.ElementCount()) {
    throw InternalError(
        "InterfaceActualRoutes: a connection supplies as many interface "
        "instances as the port stands for (LRM 23.3.3.5) -- please report this "
        "as a bug");
  }

  if (named != nullptr && named->hierRef.isViaIfacePort()) {
    // The actual is the port itself, a part of it, or an instance the interface
    // it carries published (LRM 25.10) -- one walk reaches all three, since
    // continuing past a published member is a step of the same descent and
    // naming part of a member settles fewer of its coordinates.
    auto reached =
        unit_lowerer.ReachThroughInterfacePort(frame, named->hierRef);
    if (!reached) return std::unexpected(std::move(reached.error()));
    std::optional<ScopeRoute> through = *std::move(reached);
    if (!through.has_value()) {
      return NotReachedFromHere(span, named->symbol->name);
    }
    return RoutesToPairedObjects(
        unit_lowerer, *through, behind, child, instances);
  }

  // An actual naming instances rather than a port is the same text in every
  // object of this body, so which of them an element of an instance array is
  // given (LRM 23.3.3.5) is the one the front end settled for this
  // elaboration, and the connection states it; the actual's own expression
  // names the whole array the elements were cut from. The actual is a name
  // like any other, so where it starts -- here, or where its search landed
  // above this instance (LRM 23.8) -- is the name's own.
  const RouteOrigin origin =
      named == nullptr
          ? RouteOrigin{.start = FromReader{}, .written = {}}
          : unit_lowerer.StartOf(frame, *named->symbol, named->hierRef);
  std::vector<hir::ObjectRoute> peers;
  peers.reserve(instances.size());
  for (const slang::ast::InstanceSymbol* instance : instances) {
    auto route = unit_lowerer.RouteToScopeOrRefuse(
        frame, instance->body, origin, instance->getArrayName(),
        ConnectionPlace(child, conn));
    if (!route) return std::unexpected(std::move(route.error()));
    peers.push_back(
        hir::ObjectRoute{
            .base = std::move(route->base),
            .steps = std::move(route->steps),
            .leaf = PeerLeafOf(unit_lowerer, *instance)});
  }
  return peers;
}

// Binds one interface port of a child instance to the interface instances the
// connection names (LRM 25.3). Both sides are routes: the child's port member,
// reached through the step onto the instance, and one route per interface
// object the actual names. Nothing crosses the boundary as a value, so the
// connection installs no driver and waits on nothing.
auto ConnectInterfacePort(
    UnitLowerer& unit_lowerer, const ConnectedChild& child,
    const hir::InterfacePortPart& published,
    const slang::ast::PortConnection& conn, WalkFrame frame)
    -> diag::Result<void> {
  // How many instances are bound is the child's own statement, taken into this
  // unit's pool, so the parent's record of the connection counts its side
  // against what the child published.
  hir::PublishedMemberLeaf member = unit_lowerer.PublishedMemberLeafOf(
      unit_lowerer.ScopeClassOf(child.signature->unit_name), published.member);
  const auto* published_objects =
      unit_lowerer.Unit().types.Get(member.type).As<hir::UnitObjectsType>();
  if (published_objects == nullptr) {
    throw InternalError(
        "ConnectInterfacePort: an interface port's published type names the "
        "instances that belong there, which is what makes it one");
  }
  auto peers = InterfaceActualRoutes(
      unit_lowerer, child, conn, *published_objects, frame);
  if (!peers) return std::unexpected(std::move(peers.error()));
  frame.current_structural_scope->port_connections.Add(
      hir::PortConnection{
          .span = frame.InternSpan(ConnectionPlace(child, conn)),
          .instance = child.step,
          .kind = hir::InterfacePortConnection{
              .endpoint = PublishedMemberRoute(child, std::move(member)),
              .peers = *std::move(peers)}});
  return {};
}

// The join a port connection merging nets states (LRM 23.3.3, 23.3.3.7). The
// actual may name a concatenation of nets, and so may the child's port, each
// part of one of its own declarations reached by the path that unit published.
// The two are laid over each other from the most significant end, exactly as
// LRM 10.11's bit overlay rules put the members of an alias over one another.
auto MergedPortJoin(
    StructuralScopeLowerer& scope, const slang::ast::Symbol& eval_scope,
    const slang::ast::Expression& actual, hir::NetSide inside,
    source::Span span, WalkFrame frame) -> diag::Result<hir::NetJoin> {
  auto outside = NetSideOfLvalue(
      scope, eval_scope, actual, span,
      diag::DiagCode::kUnsupportedPortConnectionForm, frame);
  if (!outside) return std::unexpected(std::move(outside.error()));
  return hir::NetJoin{
      .span = frame.InternSpan(span),
      .sides = {*std::move(outside), std::move(inside)}};
}

// Whether an input or an output port and `far`, what its connection names, are
// one simulated net (LRM 23.3.3.7): the parts `inside` the port stands for are
// of nets alone, `far` is a net lvalue, the two cover equally many positions,
// and every net on both sides resolves its drivers and states the same net
// type. Where they are not, the connection is the continuous assignment of LRM
// 23.3.3, and where nets stand on both sides and one of them is a `uwire`, that
// is warned of (LRM 23.3.3.6). Every unit declaring one of these nets is one
// whose signature the connection reads, so a parent is built again whenever any
// of them changes.
auto PortMerges(
    UnitLowerer& unit_lowerer, const slang::ast::PortSymbol& port,
    std::span<const PortMemberPart> inside,
    const slang::ast::Symbol& eval_scope, const slang::ast::Expression& far,
    source::SpanId span) -> diag::Result<bool> {
  auto outside = NetsOfOperands(unit_lowerer, eval_scope, far);
  if (!outside) return std::unexpected(std::move(outside.error()));
  std::vector<hir::StructuralNetDecl> nets;
  for (const PortMemberPart& part : inside) {
    const hir::DataCell member = hir::CellOf(part.route.leaf);
    if (const auto* net = std::get_if<hir::NetStorage>(&member.storage)) {
      nets.push_back(net->declaration);
    }
  }
  const std::size_t nets_inside = nets.size();
  for (const std::optional<hir::StructuralNetDecl>& net : *outside) {
    if (net.has_value()) nets.push_back(*net);
  }
  if (nets_inside == 0 || nets.size() == nets_inside) return false;
  const bool merges =
      nets.size() == inside.size() + outside->size() &&
      far.type->getBitstreamWidth() == port.getType().getBitstreamWidth() &&
      std::ranges::all_of(nets, [&](const hir::StructuralNetDecl& net) {
        return net.resolved && hir::SameNetType(net, nets.front());
      });
  if (merges) return true;
  if (std::ranges::any_of(nets, [](const hir::StructuralNetDecl& net) {
        return support::IsSingleDriver(net.net_type);
      })) {
    unit_lowerer.Report(
        diag::Make(
            span, diag::DiagCode::kWarningUwirePortNotMerged,
            "port '{}' connects a 'uwire' net to a net it is not merged with",
            port.name));
  }
  return false;
}

// Connects one data-carrying part of a port (LRM 23.3.3). The child's port is
// held as one cross-unit reference and the connection verbatim with its
// direction; HIR-to-MIR realizes it. `declared` is the port the part belongs
// to, which carries its default.
auto ConnectDataPort(
    StructuralScopeLowerer& scope, UnitLowerer& unit_lowerer,
    const ConnectedChild& child, const hir::PortDecl& declared,
    const hir::DataPortPart& data, const slang::ast::PortConnection& conn,
    WalkFrame frame) -> diag::Result<void> {
  const source::SpanId span = frame.InternSpan(ConnectionPlace(child, conn));
  const auto* port = conn.port.as_if<slang::ast::PortSymbol>();
  const auto* expr = conn.getExpression();
  if (port == nullptr) {
    throw InternalError(
        "ConnectDataPort: the front end states the connection of each part of "
        "a port, and every part carrying data is a port of its own -- please "
        "report this as a bug");
  }
  // A port may be defined to connect to nothing inside its module (LRM
  // 23.2.2.1), and then no value crosses it.
  if (data.target.empty()) return {};
  // The storage behind each part the port joins, as the child states it, so the
  // parent never reads the child's declarations to find out. Each route ends at
  // the member, whose type is wider than the part's whenever the child named
  // only a piece of it (LRM 23.2.2.2), and the descent between the two is
  // published alongside.
  std::vector<PortMemberPart> parts;
  parts.reserve(data.target.size());
  for (const hir::MemberProjection& joined : data.target) {
    parts.push_back(
        PortMemberPart{
            .route = PublishedMemberRoute(
                child,
                unit_lowerer.PublishedMemberLeafOf(
                    unit_lowerer.ScopeClassOf(child.signature->unit_name),
                    joined.member)),
            .path = ImportPublishedPath(
                unit_lowerer, *child.signature, joined.path)});
  }
  // What crosses is the type the child published, taken into this unit's own
  // pool -- so the parent's record of the connection rests on the child's
  // statement of its port and not on a second reading of the frontend.
  const hir::TypeId type_id =
      unit_lowerer.ImportSignatureType(*child.signature, data.type);
  // An input left unconnected where its definition pulls such inputs holds
  // what the pull places on each bit (LRM 22.9), which leaves a part that is no
  // bit with nothing, whatever else Lyra does with a port of its type.
  const support::UnconnectedDrive pull =
      hir::DesignElementOf(*child.signature).unconnected_drive;
  if (expr == nullptr && data.direction == support::PortDirection::kInput) {
    if (const slang::ast::Type* missed =
            PartThePullMisses(pull, port->getType())) {
      return std::unexpected(PullOfAValueWithoutBits(span, *port, *missed)
                                 .WithNote(
                                     "connect '{}', or define '{}' after "
                                     "'nounconnected_drive'",
                                     port->name,
                                     child.instance->getDefinition().name));
    }
  }
  if (!unit_lowerer.Unit().types.Get(type_id).IsValueChangeObservable()) {
    return PortConnectionUnsupported(
        span, "connecting a port of type 'event' is not yet supported");
  }

  // A part of a child's member the port stands for. An input or an output
  // connected by a continuous assignment reads it during simulation, so it
  // holds a value reference to it; one merged with its connection joins it; a
  // `ref` port is bound once, so it keeps only the reach.
  const auto part_ref = [&](const PortMemberPart& part) {
    return frame.Exprs().Add(ProjectPublishedPath(
        frame.Exprs(), unit_lowerer.Unit().builtins.int_type, part.path,
        unit_lowerer.MakeRoutedMemberRef(child.home_frame, part.route, span),
        span));
  };
  const auto part_refs = [&] {
    std::vector<hir::ExprId> refs;
    refs.reserve(parts.size());
    for (const PortMemberPart& part : parts) refs.push_back(part_ref(part));
    return refs;
  };
  const auto member_cell = [&](const PortMemberPart& part) {
    return unit_lowerer.RoutedMemberCell(child.home_frame, part.route);
  };
  // Where an input lands is numbered by the member's type.
  unit_lowerer.ReadTypeDefinitions();
  const ConnectedInput input{
      .unit = &unit_lowerer.Unit(),
      .exprs = &frame.Exprs(),
      .type = type_id,
      .parts = parts,
      .cell = member_cell,
      .part = part_ref,
      .span = span};
  // A merged connection is not a directional edge: it states that positions of
  // the nets on both sides are one physical net, resolving over the
  // contributions of all of them (LRM 23.3.3, 23.3.3.7), so it reads nothing,
  // drives nothing, and waits on nothing. It is therefore not a data port
  // connection at all, and is recorded as the join it is.
  const auto join =
      [&](const slang::ast::Expression& nets) -> diag::Result<void> {
    auto joined = MergedPortJoin(
        scope, *child.instance, nets, part_refs(), ConnectionPlace(child, conn),
        frame);
    if (!joined) return std::unexpected(std::move(joined.error()));
    frame.current_structural_scope->net_joins.push_back(*std::move(joined));
    return {};
  };

  if (expr == nullptr) {
    // Unconnected: an explicit empty connection (`.port()`) or an omitted port
    // with no default. Only an input receives anything in its place.
    if (data.direction != support::PortDirection::kInput) return {};
    frame.current_structural_scope->port_connections.Add(
        hir::PortConnection{
            .span = span,
            .instance = child.step,
            .kind = UnconnectedInputConnection(pull, input)});
    return {};
  }

  const support::PortDirection direction = data.direction;
  hir::PortEndpoint endpoint;
  hir::ExprId peer{};
  std::vector<hir::StaticPrefix> sensitivity;
  std::vector<hir::StaticPrefix> writes;
  const auto land_input = [&] {
    InputLanding landing = InputPortLanding(input);
    endpoint = std::move(landing.endpoint);
    writes = std::move(landing.writes);
  };

  switch (direction) {
    case support::PortDirection::kInput: {
      // An omitted input port takes its declared default, which is driven
      // once, with no sensitivity.
      if (TakesTheDefault(conn, *port)) {
        if (!declared.default_value.has_value()) {
          throw InternalError(
              "ConnectDataPort: a port the front end filled from its default "
              "publishes the subroutine evaluating it");
        }
        land_input();
        peer = frame.Exprs().Add(ChildPortDefault(
            unit_lowerer, child, *declared.default_value, span));
        break;
      }
      // What the connection names, inside the conversions the front end added
      // to reach the port's type. A cast the source wrote is an expression of
      // its own, and so names no net.
      const slang::ast::Expression& operand = expr->unwrapImplicitConversions();
      auto merges = PortMerges(
          unit_lowerer, *port, parts, *child.instance, operand, span);
      if (!merges) return std::unexpected(std::move(merges.error()));
      if (*merges) return join(operand);
      land_input();
      auto peer_or = scope.LowerExpr(*expr, frame);
      if (!peer_or) return std::unexpected(std::move(peer_or.error()));
      peer = frame.Exprs().Add(*std::move(peer_or));
      auto static_prefixes = unit_lowerer.StaticPrefixesOf(
          scope,
          unit_lowerer.Sensitivity().AnalyzeReads(*expr, *child.instance),
          frame);
      if (!static_prefixes)
        return std::unexpected(std::move(static_prefixes.error()));
      sensitivity = *std::move(static_prefixes);
      break;
    }
    case support::PortDirection::kOutput: {
      const slang::ast::Expression* target = ArgLValue(*expr);
      if (target == nullptr) {
        throw InternalError(
            "ConnectDataPort: an output port connection is stated as an "
            "assignment to the parent-side target");
      }
      auto merges = PortMerges(
          unit_lowerer, *port, parts, *child.instance, *target, span);
      if (!merges) return std::unexpected(std::move(merges.error()));
      if (*merges) return join(*target);
      // The connection observes each of the child's internal signals whole on
      // any change, and writes the parent-side target.
      endpoint = hir::PortCellEndpoint{
          .cell =
              JoinPublishedParts(frame.Exprs(), type_id, part_refs(), span)};
      auto peer_or = scope.LowerExpr(*target, frame);
      if (!peer_or) return std::unexpected(std::move(peer_or.error()));
      peer = frame.Exprs().Add(*std::move(peer_or));
      for (const PortMemberPart& part : parts) {
        sensitivity.push_back(
            hir::StaticPrefix{
                .cell = member_cell(part), .part = hir::WholeCell{}});
      }
      auto written =
          CellsOfDrivenTarget(scope, frame, *target, *child.instance, peer);
      if (!written) return std::unexpected(std::move(written.error()));
      writes = *std::move(written);
      break;
    }
    case support::PortDirection::kRef: {
      // A `ref` port seals to the connected variable's own cell (LRM
      // 23.3.3.2), so what the route reaches has to be the whole of the child's
      // declaration rather than a part of it.
      if (parts.size() != 1 || !parts.front().path.empty()) {
        return PortConnectionUnsupported(
            span,
            "a 'ref' port naming part of an internal name is not yet "
            "supported");
      }
      endpoint = parts.front().route;
      auto peer_or = scope.LowerExpr(*expr, frame);
      if (!peer_or) return std::unexpected(std::move(peer_or.error()));
      peer = frame.Exprs().Add(*std::move(peer_or));
      break;
    }
    case support::PortDirection::kInOut: {
      // An inout port is a non-strength-reducing connection (LRM 23.3.3),
      // which is the nets on its two sides merged into one (LRM 23.3.3.7).
      if (!std::ranges::all_of(parts, [](const PortMemberPart& part) {
            return std::holds_alternative<hir::NetStorage>(
                hir::CellOf(part.route.leaf).storage);
          })) {
        throw InternalError(
            "ConnectDataPort: a variable data type is not permitted on either "
            "side of an inout port, so the front end rejects one");
      }
      const slang::ast::Expression* target = ArgLValue(*expr);
      if (target == nullptr) {
        throw InternalError(
            "ConnectDataPort: an inout port connection is stated as an "
            "assignment to the parent-side target");
      }
      return join(*target);
    }
  }

  frame.current_structural_scope->port_connections.Add(
      hir::PortConnection{
          .span = span,
          .instance = child.step,
          .kind = hir::DataPortConnection{
              .direction = direction,
              .endpoint = std::move(endpoint),
              .peer = peer,
              .sensitivity = std::move(sensitivity),
              .writes = std::move(writes)}});
  return {};
}

// Records one instance's port connections as HIR. The instance is reached
// from its owning scope by `step`, whose selects pick the element where it
// sits in the instance array of `instance_dims`; each port is a member the
// child published, reached past that step, so a connection is recorded the
// same way whether the instance stands alone or sits at `c[i][j]` in an array.
// A connection holding what is not yet supported is reported, and the others
// are still recorded.
void ConnectElementPorts(
    StructuralScopeLowerer& scope, UnitLowerer& unit_lowerer,
    const slang::ast::InstanceSymbol& inst,
    const hir::UnitSignature& child_signature, hir::OwnedChildStep step,
    std::vector<hir::UnpackedRange> instance_dims, ScopeFrameId home_frame,
    WalkFrame frame) {
  const ConnectedChild child{
      .instance = &inst,
      .signature = &child_signature,
      .step = std::move(step),
      .instance_dims = std::move(instance_dims),
      .home_frame = home_frame,
      .span = frontend::PointSpanOf(inst.location)};

  // A connection reaches one part of one port, and the child states its parts
  // in the order connections arrive at them, so the two are walked in step
  // rather than searched: the direction each connection runs in is then the
  // child's own statement of it, at the granularity data actually flows.
  const auto connections = inst.getPortConnections();
  const std::vector<hir::PortDecl>& ports =
      hir::DesignElementOf(child_signature).ports;
  std::size_t parts = 0;
  for (const hir::PortDecl& declared : ports) {
    parts += declared.parts.size();
  }
  if (parts != connections.size()) {
    throw InternalError(
        "ConnectElementPorts: a unit publishes one part per connection its "
        "instances make, so the two are the same sequence");
  }

  std::size_t index = 0;
  for (const hir::PortDecl& declared : ports) {
    for (const hir::PortPart& published : declared.parts) {
      const slang::ast::PortConnection& conn = *connections[index++];
      auto connected = std::visit(
          Overloaded{
              [&](const hir::DataPortPart& data) {
                return ConnectDataPort(
                    scope, unit_lowerer, child, declared, data, conn, frame);
              },
              [&](const hir::InterfacePortPart& part) {
                return ConnectInterfacePort(
                    unit_lowerer, child, part, conn, frame);
              }},
          published);
      if (!connected) scope.Refuse(std::move(connected.error()));
    }
  }
}

// Walks an instance array's elements, extending `step` by one select per
// dimension of `instance_dims`, and records each leaf element's port
// connections against the signature of the unit that element is -- one for
// every element, unless something written elsewhere reached one of them (LRM
// 23.10.1, 33.4). The front end's elements are counted from the lower end of
// each range, which is how a select counts a position.
void ConnectArrayElements(
    StructuralScopeLowerer& scope, UnitLowerer& unit_lowerer,
    const slang::ast::InstanceArraySymbol& array,
    const hir::OwnedChildStep& step,
    const std::vector<hir::UnpackedRange>& instance_dims,
    ScopeFrameId home_frame, WalkFrame frame) {
  for (std::uint32_t i = 0; i < array.elements.size(); ++i) {
    hir::OwnedChildStep element_step = step;
    element_step.selects.push_back(i);
    const auto* element = array.elements[i];
    if (element->kind == slang::ast::SymbolKind::InstanceArray) {
      ConnectArrayElements(
          scope, unit_lowerer, element->as<slang::ast::InstanceArraySymbol>(),
          element_step, instance_dims, home_frame, frame);
      continue;
    }
    const auto& inst = element->as<slang::ast::InstanceSymbol>();
    ConnectElementPorts(
        scope, unit_lowerer, inst,
        unit_lowerer.Signatures().Instantiated(
            unit_lowerer.Names().NameOf(inst)),
        std::move(element_step), instance_dims, home_frame, frame);
  }
}

}  // namespace

void StructuralScopeLowerer::PopulatePortConnections(
    const slang::ast::Scope& slang_scope, WalkFrame frame) {
  // A connection is made to an instance, or to an element of an array of
  // them, so it starts from the member the instance was declared as.
  const auto member_step = [&](const slang::ast::Symbol& member) {
    return hir::OwnedChildStep{
        .names = Owner().InstanceMemberIdOf(member), .selects = {}};
  };
  for (const auto& member : Owner().OwnMembersOf(slang_scope)) {
    if (member.kind == slang::ast::SymbolKind::Instance) {
      // The instance member is bound in the pre-pass; a downward port reach
      // cannot miss it, so absence is a compiler-bug invariant.
      const auto binding = Owner().LookupOwnedChildBinding(member);
      if (!binding.has_value()) {
        throw InternalError(
            "PopulatePortConnections: instance member has no binding");
      }
      const auto& inst = member.as<slang::ast::InstanceSymbol>();
      ConnectElementPorts(
          *this, Owner(), inst,
          Owner().Signatures().Instantiated(Owner().Names().NameOf(inst)),
          member_step(member), {}, binding->home_frame,
          Owner().MemberFrame(member, frame));
    } else if (member.kind == slang::ast::SymbolKind::InstanceArray) {
      // A zero-element array (`Child c[0]`, LRM 23.3.2) constructs no element
      // and binds no member, so there is nothing to connect; nor does an array
      // of primitive instances, whose terminals are no ports (LRM 28.3.6).
      const auto& array = member.as<slang::ast::InstanceArraySymbol>();
      const auto shape = ResolveInstanceArrayShape(array);
      if (!shape.has_value()) {
        continue;
      }
      const auto binding = Owner().LookupOwnedChildBinding(member);
      if (!binding.has_value()) {
        throw InternalError(
            "PopulatePortConnections: instance array member has no binding");
      }
      ConnectArrayElements(
          *this, Owner(), array, member_step(member),
          DeclaredRanges(shape->ranges), binding->home_frame,
          Owner().MemberFrame(member, frame));
    }
  }
}

}  // namespace lyra::lowering::ast_to_hir
