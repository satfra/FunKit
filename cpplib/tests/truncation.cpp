#include <catch2/catch_test_macros.hpp>

#include <algorithm>
#include <filesystem>
#include <fstream>
#include <set>

#include "funkit.hpp"

namespace
{
  std::string write_tmp(const std::string &name, const std::string &content)
  {
    const auto path = (std::filesystem::temp_directory_path() / name).string();
    std::ofstream file(path);
    file << content;
    return path;
  }

  bool contains_type(const FunKit::FTerm &term, FunKit::KeyT type)
  {
    return std::any_of(term.begin(), term.end(), [&](const FunKit::Object &o) { return o.type == type; });
  }

  // Fields of the first object of the given type in the term, in leg order
  std::vector<FunKit::FieldIdx> fields_of(const FunKit::FTerm &term, FunKit::KeyT type)
  {
    for (const auto &obj : term) {
      if (obj.type != type) continue;
      std::vector<FunKit::FieldIdx> fields;
      for (const auto &leg : obj.legs)
        fields.push_back(leg.first);
      return fields;
    }
    return {};
  }

  // Fields of the first object of the given type, ordered by abs leg index. Stable against
  // normalize(), which reorders the legs within an object but keeps the index assignment.
  std::vector<FunKit::FieldIdx> fields_by_index(const FunKit::FTerm &term, FunKit::KeyT type)
  {
    for (const auto &obj : term) {
      if (obj.type != type) continue;
      std::vector<FunKit::LegT> legs(obj.legs.begin(), obj.legs.end());
      std::sort(legs.begin(), legs.end(),
                [](const FunKit::LegT &a, const FunKit::LegT &b) { return std::abs(a.second) < std::abs(b.second); });
      std::vector<FunKit::FieldIdx> fields;
      for (const auto &leg : legs)
        fields.push_back(leg.first);
      return fields;
    }
    return {};
  }
} // namespace

TEST_CASE("Source fields are excluded from AnyField expansion", "[truncation][sources]")
{
  // Unrestricted types expand AnyField over all fields -- but never sources
  auto [setup, feq] = FunKit::parse(write_tmp("funkit_trunc_sources.toml", R"(
    equation = [
      [ { type = "GammaN", legs = [ [ "AnyField", 1 ] ] } ],
      [ { type = "Propagator", legs = [ [ "AnyField", 2 ], [ "AnyField", 3 ] ] } ]
    ]
    [setup]
    do_simplify = false
    [[setup.cFields]]
    phi = [ ]
    [[setup.cSources]]
    Q = [ ]
  )"));
  const FunKit::FieldIdx phi = setup.field_to_idx("phi");
  const FunKit::FieldIdx q = setup.field_to_idx("Q");

  FunKit::truncate(setup, feq);

  // Only phi assignments survive: one 1pt child and one 2pt child
  REQUIRE(feq.size() == 2);
  for (const auto &term : feq)
    for (const auto &obj : term)
      for (const auto &leg : obj.legs) {
        REQUIRE(leg.first == phi);
        REQUIRE(leg.first != q);
      }

  // Explicit source legs pass through truncation untouched
  auto [setup2, feq2] = FunKit::parse(write_tmp("funkit_trunc_sources2.toml", R"(
    equation = [
      [ { type = "GammaN", legs = [ [ "Q", -1 ], [ "phi", -2 ] ] } ]
    ]
    [setup]
    do_simplify = false
    [[setup.cFields]]
    phi = [ ]
    [[setup.cSources]]
    Q = [ ]
    [setup.truncation]
    GammaN = [ [ "Q", "phi" ] ]
  )"));
  FunKit::truncate(setup2, feq2);
  REQUIRE(feq2.size() == 1);
  REQUIRE(std::find(feq2[0][0].legs.begin(), feq2[0][0].legs.end(),
                    FunKit::LegT{setup2.field_to_idx("Q"), -1}) != feq2[0][0].legs.end());
}

TEST_CASE("Prune resolves FMinus factors", "[truncation][prune]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");
  const FunKit::FieldIdx phi = setup.field_to_idx("phi");
  const FunKit::FieldIdx psi = setup.field_to_idx("psi");
  const FunKit::FieldIdx psibar = setup.field_to_idx("psibar");

  // Commuting fields: factor removed, no sign
  FunKit::FTerm cterm;
  cterm.push_back({FunKit::ObjectType::FMinus, {{phi, 1}, {psi, 2}}});
  cterm.push_back({FunKit::ObjectType::Propagator, {{phi, 3}, {phi, 4}}});
  FunKit::prune(setup, cterm);
  REQUIRE(cterm.size() == 1);
  REQUIRE(cterm[0].type == FunKit::ObjectType::Propagator);
  REQUIRE(cterm.value == 1.);

  // Two Grassmann fields: factor removed with a sign flip
  FunKit::FTerm gterm;
  gterm.push_back({FunKit::ObjectType::FMinus, {{psi, 1}, {psibar, 2}}});
  gterm.push_back({FunKit::ObjectType::Propagator, {{phi, 3}, {phi, 4}}});
  FunKit::prune(setup, gterm);
  REQUIRE(gterm.size() == 1);
  REQUIRE(gterm.value == -1.);

  // (-1)^{dd} with a single Grassmann field
  FunKit::FTerm dterm;
  dterm.push_back({FunKit::ObjectType::FMinus, {{psi, 1}, {psi, 1}}});
  FunKit::prune(setup, dterm);
  REQUIRE(dterm.value == -1.);

  // FMinus with an AnyField leg must stay symbolic
  FunKit::FTerm aterm;
  aterm.push_back({FunKit::ObjectType::FMinus, {{FunKit::AnyField, 1}, {psi, 2}}});
  aterm.push_back({FunKit::ObjectType::Propagator, {{phi, 3}, {phi, 4}}});
  FunKit::prune(setup, aterm);
  REQUIRE(aterm.size() == 2);
  REQUIRE(aterm[0].type == FunKit::ObjectType::FMinus);
  REQUIRE(aterm.value == 1.);
}

TEST_CASE("Prune resolves gamma factors", "[truncation][prune]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");
  const FunKit::FieldIdx phi = setup.field_to_idx("phi");
  const FunKit::FieldIdx psi = setup.field_to_idx("psi");
  const FunKit::FieldIdx psibar = setup.field_to_idx("psibar");

  // gamma_a^b with the same field contracts to 1 and renames the closed index
  FunKit::FTerm term;
  term.push_back({FunKit::ObjectType::gamma, {{phi, -1}, {phi, 2}}});
  term.push_back({FunKit::ObjectType::GammaN, {{phi, -2}, {phi, -3}}});
  FunKit::prune(setup, term);
  REQUIRE(term.size() == 1);
  REQUIRE(term[0].type == FunKit::ObjectType::GammaN);
  REQUIRE(term.value == 1.);
  REQUIRE(term[0].legs[0] == FunKit::LegT{phi, -1});
  REQUIRE(term[0].legs[1] == FunKit::LegT{phi, -3});

  // Same Grassmann field: also a plain delta, no sign. The GammaN must be inside the yukawa
  // truncation, since prune drops terms with out-of-truncation correlation functions.
  FunKit::FTerm gsame;
  gsame.push_back({FunKit::ObjectType::gamma, {{psi, -1}, {psi, 2}}});
  gsame.push_back({FunKit::ObjectType::GammaN, {{psibar, -2}, {psi, -3}}});
  FunKit::prune(setup, gsame);
  REQUIRE(gsame.size() == 1);
  REQUIRE(gsame.value == 1.);
  REQUIRE(gsame[0].legs[0] == FunKit::LegT{psibar, -1});

  // Mixed positions with different fields (even partners) vanish and kill the term
  FunKit::FTerm gpart;
  gpart.push_back({FunKit::ObjectType::gamma, {{psibar, -1}, {psi, 2}}});
  gpart.push_back({FunKit::ObjectType::GammaN, {{phi, -2}, {phi, -3}}});
  FunKit::prune(setup, gpart);
  REQUIRE(gpart.empty());

  // gamma with an AnyField leg must stay symbolic
  FunKit::FTerm gany;
  gany.push_back({FunKit::ObjectType::gamma, {{FunKit::AnyField, -1}, {phi, 2}}});
  FunKit::prune(setup, gany);
  REQUIRE(gany.size() == 1);
  REQUIRE(gany[0].type == FunKit::ObjectType::gamma);
}

TEST_CASE("Prune contracts metrics with each other", "[truncation][prune]")
{
  // gamma(f1, f) gamma(f, f2), summed over the index of f, for all fields, index positions and leg orders:
  // the value of the term is the product of the components
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");
  const auto fields = setup.all_fields();
  int n_nonzero = 0;
  for (const auto f1 : fields)
    for (const auto f : fields)
      for (const auto f2 : fields)
        for (const int s1 : {1, -1})
          for (const int s : {1, -1})
            for (const int s2 : {1, -1})
              for (const bool swap1 : {false, true})
                for (const bool swap2 : {false, true}) {
                  FunKit::Object first{FunKit::ObjectType::gamma, {{f1, s1 * 2}, {f, s * 1}}};
                  FunKit::Object second{FunKit::ObjectType::gamma, {{f, -s * 1}, {f2, s2 * 3}}};
                  if (swap1) std::swap(first.legs[0], first.legs[1]);
                  if (swap2) std::swap(second.legs[0], second.legs[1]);
                  const auto expected =
                      setup.gamma(first.legs[0], first.legs[1]) * setup.gamma(second.legs[0], second.legs[1]);

                  FunKit::FTerm term;
                  term.push_back(first);
                  term.push_back(second);
                  FunKit::prune(setup, term);
                  REQUIRE(term.value == double(expected));
                  if (expected != 0) ++n_nonzero;
                }
  REQUIRE(n_nonzero > 0);
}

TEST_CASE("Prune resolves SymmetryFactor objects", "[truncation][prune]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");
  const FunKit::FieldIdx phi = setup.field_to_idx("phi");
  const FunKit::FieldIdx psi = setup.field_to_idx("psi");

  // 1/n! for each group of identical fields, cf. SymmetryFactorFromList (FEDeriK/Metric.m):
  // (phi, phi, psi) -> 1/2!
  FunKit::FTerm term;
  term.push_back({FunKit::ObjectType::SymmFactor, {{phi, 1}, {phi, 2}, {psi, 3}}});
  term.push_back({FunKit::ObjectType::Propagator, {{phi, 4}, {phi, 5}}});
  FunKit::prune(setup, term);
  REQUIRE(term.size() == 1);
  REQUIRE(term[0].type == FunKit::ObjectType::Propagator);
  REQUIRE(term.value == 0.5);

  // (phi, phi, phi) -> 1/3!
  FunKit::FTerm t3;
  t3.push_back({FunKit::ObjectType::SymmFactor, {{phi, 1}, {phi, 2}, {phi, 3}}});
  FunKit::prune(setup, t3);
  REQUIRE(t3.value == 1. / 6.);

  // SymmetryFactor with an AnyField leg must stay symbolic
  FunKit::FTerm aterm;
  aterm.push_back({FunKit::ObjectType::SymmFactor, {{FunKit::AnyField, 1}, {phi, 2}}});
  FunKit::prune(setup, aterm);
  REQUIRE(aterm.size() == 1);
  REQUIRE(aterm[0].type == FunKit::ObjectType::SymmFactor);
}

TEST_CASE("Truncate resolves SymmetryFactor objects after field assignment", "[truncation]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");
  const FunKit::FieldIdx phi = setup.field_to_idx("phi");
  const FunKit::FieldIdx psi = setup.field_to_idx("psi");

  // The SymmetryFactor legs share the propagator's indices
  FunKit::FTerm term;
  term.push_back({FunKit::ObjectType::SymmFactor, {{FunKit::AnyField, 1}, {FunKit::AnyField, 2}}});
  term.push_back({FunKit::ObjectType::Propagator, {{FunKit::AnyField, 1}, {FunKit::AnyField, 2}}});

  const FunKit::FEq out = FunKit::truncate(setup, term);
  REQUIRE(out.size() == 3);
  for (const auto &t : out) {
    REQUIRE(t.size() == 1); // SymmetryFactor resolved into the prefactor
    REQUIRE(t[0].type == FunKit::ObjectType::Propagator);
    // (phi, phi) gives 1/2!; the Grassmann channels have distinct fields, so factor 1, with a
    // -1 from normalize when it sorts a (psibar, psi) propagator into canonical (descending) order
    const FunKit::FieldIdx f1 = fields_by_index(t, FunKit::ObjectType::Propagator)[0];
    const double expected = f1 == phi ? 0.5 : (f1 == psi ? 1. : -1.);
    REQUIRE(t.value == expected);
  }
}

TEST_CASE("Prune erases vanished terms from an FEq", "[truncation][prune]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");
  const FunKit::FieldIdx phi = setup.field_to_idx("phi");
  const FunKit::FieldIdx psi = setup.field_to_idx("psi");
  const FunKit::FieldIdx psibar = setup.field_to_idx("psibar");

  FunKit::FTerm kept;
  kept.push_back({FunKit::ObjectType::Propagator, {{phi, 1}, {phi, 2}}});
  FunKit::FTerm dropped;
  dropped.push_back({FunKit::ObjectType::gamma, {{psibar, -1}, {psi, 2}}});

  FunKit::FEq eq = {kept, dropped};
  FunKit::prune(setup, eq);
  REQUIRE(eq.size() == 1);
  REQUIRE(eq[0][0].type == FunKit::ObjectType::Propagator);
}

TEST_CASE("Prune and truncate keep constant terms", "[truncation][prune]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");
  const FunKit::FieldIdx phi = setup.field_to_idx("phi");
  const FunKit::FieldIdx psi = setup.field_to_idx("psi");

  // Sign factors that resolve completely leave a term without objects: a constant, not a zero
  FunKit::FTerm bosonic;
  bosonic.value = 1. / 2.;
  bosonic.push_back({FunKit::ObjectType::FMinus, {{phi, 1}, {phi, 1}}});
  FunKit::FTerm fermionic;
  fermionic.value = 1. / 2.;
  fermionic.push_back({FunKit::ObjectType::FMinus, {{psi, 1}, {psi, 1}}});

  FunKit::FEq eq = {bosonic, fermionic};
  FunKit::prune(setup, eq);
  REQUIRE(eq.size() == 2);
  REQUIRE(eq[0].empty());
  REQUIRE(eq[0].value == 1. / 2.);
  REQUIRE(eq[1].empty());
  REQUIRE(eq[1].value == -1. / 2.);

  const FunKit::FEq out = FunKit::truncate(setup, fermionic);
  REQUIRE(out.size() == 1);
  REQUIRE(out[0].empty());
  REQUIRE(out[0].value == -1. / 2.);
}

TEST_CASE("Truncate keeps terms without AnyField unchanged", "[truncation]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "scalar.toml");
  REQUIRE(feq.size() == 1);

  // truncate normalizes its output, so the term is unchanged up to the canonical leg order
  FunKit::FTerm expected = feq[0];
  FunKit::normalize(setup, expected);

  const FunKit::FEq out = FunKit::truncate(setup, feq[0]);
  REQUIRE(out.size() == 1);
  REQUIRE(out[0].size() == expected.size());
  REQUIRE(out[0].value == expected.value);
  for (FunKit::Idx i = 0; i < out[0].size(); ++i) {
    REQUIRE(out[0][i].type == expected[i].type);
    REQUIRE(out[0][i].legs == expected[i].legs);
  }
}

TEST_CASE("Truncate prunes terms without open correlation functions", "[truncation]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");
  const FunKit::FieldIdx phi = setup.field_to_idx("phi");
  const FunKit::FieldIdx psibar = setup.field_to_idx("psibar");

  // A concrete gamma factor is resolved even though nothing needs to be expanded
  FunKit::FTerm term;
  term.push_back({FunKit::ObjectType::gamma, {{phi, -1}, {phi, 2}}});
  term.push_back({FunKit::ObjectType::GammaN, {{phi, -2}, {phi, -3}}});

  const FunKit::FEq out = FunKit::truncate(setup, term);
  REQUIRE(out.size() == 1);
  REQUIRE(out[0].size() == 1);
  REQUIRE(out[0][0].type == FunKit::ObjectType::GammaN);

  // A concrete correlation function outside the truncation drops the term
  FunKit::FTerm bad;
  bad.push_back({FunKit::ObjectType::GammaN, {{psibar, -1}, {phi, -2}}});
  REQUIRE(FunKit::truncate(setup, bad).empty());
}

TEST_CASE("Truncate expands open Field objects", "[truncation]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");
  const FunKit::FieldIdx phi = setup.field_to_idx("phi");

  FunKit::FTerm term;
  term.push_back({FunKit::ObjectType::Field, {{FunKit::AnyField, 1}}});

  // No Field truncation rules: expand over all fields
  const FunKit::FEq out = FunKit::truncate(setup, term);
  REQUIRE(out.size() == 3);
  for (const auto &t : out)
    REQUIRE_FALSE(FunKit::has_AnyField(t));

  // With Field rules, only the listed fields are kept
  FunKit::Setup restricted = setup;
  restricted.truncation.initialize(restricted);
  restricted.truncation.add_rule(FunKit::ObjectType::Field, {phi});
  restricted.truncation.finalize();

  const FunKit::FEq rout = FunKit::truncate(restricted, term);
  REQUIRE(rout.size() == 1);
  REQUIRE(rout[0][0].legs[0].first == phi);
}

TEST_CASE("Truncate expands an AnyField propagator over the truncation rules", "[truncation]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");
  const FunKit::FieldIdx phi = setup.field_to_idx("phi");
  const FunKit::FieldIdx psi = setup.field_to_idx("psi");
  const FunKit::FieldIdx psibar = setup.field_to_idx("psibar");
  const FunKit::KeyT rdot = setup.type_to_idx("Rdot");

  // The master term is 1/2 G^{AB} Rdot_{BA} with all legs AnyField
  const FunKit::FEq out = FunKit::truncate(setup, feq[0]);
  REQUIRE(out.size() == 3);

  std::set<std::vector<FunKit::FieldIdx>> prop_legs;
  for (const auto &term : out) {
    REQUIRE_FALSE(FunKit::has_AnyField(term));
    // The bosonic channel keeps the bare 1/2; the fermionic channels pick up the
    // fermion-loop -1 from normalize (Propagator legs descending, Rdot ascending:
    // exactly one of the two Grassmann objects gets its legs swapped per channel).
    const FunKit::FieldIdx f1 = fields_by_index(term, FunKit::ObjectType::Propagator)[0];
    REQUIRE(term.value == (f1 == phi ? 0.5 : -0.5));
    // The contracted Rdot legs must carry the same fields as the propagator
    REQUIRE(fields_by_index(term, FunKit::ObjectType::Propagator) == fields_by_index(term, rdot));
    prop_legs.insert(fields_by_index(term, FunKit::ObjectType::Propagator));
  }
  const std::set<std::vector<FunKit::FieldIdx>> expected = {{phi, phi}, {psibar, psi}, {psi, psibar}};
  REQUIRE(prop_legs == expected);
}

TEST_CASE("Truncate filters rules by concrete legs", "[truncation]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");
  const FunKit::FieldIdx psi = setup.field_to_idx("psi");
  const FunKit::FieldIdx psibar = setup.field_to_idx("psibar");

  FunKit::FTerm term;
  term.push_back({FunKit::ObjectType::Propagator, {{psibar, 1}, {FunKit::AnyField, 2}}});

  const FunKit::FEq out = FunKit::truncate(setup, term);
  REQUIRE(out.size() == 1);
  // The assigned (psibar, psi) propagator is normalized into descending leg
  // order, swapping the two Grassmann legs and picking up a -1.
  REQUIRE(out[0][0].legs[0].first == psi);
  REQUIRE(out[0][0].legs[1].first == psibar);
  REQUIRE(out[0].value == -1.);
}

TEST_CASE("Truncate drops terms with no matching rule", "[truncation]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");
  const FunKit::FieldIdx phi = setup.field_to_idx("phi");
  const FunKit::FieldIdx psibar = setup.field_to_idx("psibar");

  // Restrict the propagator truncation to (phi, phi) only
  FunKit::Setup restricted = setup;
  restricted.truncation.initialize(restricted);
  restricted.truncation.add_rule(FunKit::ObjectType::Propagator, {phi, phi});
  restricted.truncation.finalize();

  FunKit::FTerm term;
  term.push_back({FunKit::ObjectType::Propagator, {{psibar, 1}, {FunKit::AnyField, 2}}});

  const FunKit::FEq out = FunKit::truncate(restricted, term);
  REQUIRE(out.empty());
}

TEST_CASE("Truncate of a type with only higher-order rules drops the term", "[truncation]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");
  const FunKit::FieldIdx phi = setup.field_to_idx("phi");

  FunKit::Setup restricted = setup;
  restricted.truncation.initialize(restricted);
  restricted.truncation.add_rule(FunKit::ObjectType::GammaN, {phi, phi, phi});
  restricted.truncation.finalize();

  FunKit::FTerm term;
  term.push_back({FunKit::ObjectType::GammaN, {{FunKit::AnyField, -1}, {FunKit::AnyField, -2}}});

  const FunKit::FEq out = FunKit::truncate(restricted, term);
  REQUIRE(out.empty());
}

TEST_CASE("Truncate drops 2pt functions of a type with only order-1 rules", "[truncation]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");
  const FunKit::FieldIdx phi = setup.field_to_idx("phi");

  // GammaN truncated to order 1 only: a 2-leg GammaN accepts nothing
  FunKit::Setup restricted = setup;
  restricted.truncation.initialize(restricted);
  restricted.truncation.add_rule(FunKit::ObjectType::GammaN, {phi});
  restricted.truncation.finalize();

  FunKit::FTerm term;
  term.push_back({FunKit::ObjectType::GammaN, {{FunKit::AnyField, -1}, {FunKit::AnyField, -2}}});

  const FunKit::FEq out = FunKit::truncate(restricted, term);
  REQUIRE(out.empty());
}

TEST_CASE("Truncate drops 2pt functions of a fully truncated type", "[truncation]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");

  // A single empty rule means nothing is accepted for this type
  FunKit::Setup full = setup;
  full.truncation.initialize(full);
  full.truncation.add_rule(FunKit::ObjectType::Propagator, {});
  full.truncation.finalize();

  FunKit::FTerm term;
  term.push_back({FunKit::ObjectType::Propagator, {{FunKit::AnyField, 1}, {FunKit::AnyField, 2}}});

  const FunKit::FEq out = FunKit::truncate(full, term);
  REQUIRE(out.empty());
}

TEST_CASE("Truncate without any rules expands over all fields", "[truncation]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");

  // Wipe the truncation entirely: no rules for any type means everything is allowed
  FunKit::Setup open = setup;
  open.truncation.initialize(open);
  open.truncation.finalize();

  const FunKit::FEq out = FunKit::truncate(open, feq[0]);
  // All ordered pairs of {phi, psibar, psi}
  REQUIRE(out.size() == 9);
  for (const auto &term : out)
    REQUIRE_FALSE(FunKit::has_AnyField(term));
}

TEST_CASE("Truncate resolves FMinus factors after field assignment", "[truncation]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");
  const FunKit::FieldIdx psibar = setup.field_to_idx("psibar");

  // (-1)^{aa} G^{ab}: the FMinus legs share the propagator's first index
  FunKit::FTerm term;
  term.push_back({FunKit::ObjectType::FMinus, {{FunKit::AnyField, 1}, {FunKit::AnyField, 1}}});
  term.push_back({FunKit::ObjectType::Propagator, {{FunKit::AnyField, 1}, {FunKit::AnyField, 2}}});

  const FunKit::FEq out = FunKit::truncate(setup, term);
  REQUIRE(out.size() == 3);
  for (const auto &t : out) {
    REQUIRE(t.size() == 1); // FMinus resolved into the prefactor
    REQUIRE(t[0].type == FunKit::ObjectType::Propagator);
    // The FMinus contributes -1 for a Grassmann field on index 1; normalize contributes another
    // -1 when it sorts a (psibar, psi) propagator into canonical (descending) order
    const FunKit::FieldIdx f1 = fields_by_index(t, FunKit::ObjectType::Propagator)[0];
    const double fminus = setup.is_gField(f1) ? -1. : 1.;
    const double norm = f1 == psibar ? -1. : 1.;
    REQUIRE(t.value == fminus * norm);
  }
}

TEST_CASE("Truncate an FEq merges expansions and is idempotent", "[truncation]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");

  FunKit::truncate(setup, feq);
  REQUIRE(feq.size() == 3);

  const FunKit::FEq snapshot = feq;
  FunKit::truncate(setup, feq);
  REQUIRE(feq.size() == snapshot.size());
  for (FunKit::Idx i = 0; i < feq.size(); ++i) {
    REQUIRE(feq[i].value == snapshot[i].value);
    REQUIRE(feq[i].size() == snapshot[i].size());
  }
}

TEST_CASE("Derivatives followed by truncation close the scalar flow", "[truncation][integration]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "scalar.toml");
  const FunKit::FieldIdx phi = setup.field_to_idx("phi");

  // Two-point flow: d/dphi d/dphi of 1/2 G^{ab} Rdot_{ba}
  FunKit::FTerm master = feq[0];
  master.insert(master.begin(), {FunKit::ObjectType::FDOp, {{phi, 4}}});
  master.insert(master.begin(), {FunKit::ObjectType::FDOp, {{phi, 3}}});
  FunKit::FEq eq = {master};

  FunKit::resolve_derivatives(setup, eq);
  FunKit::truncate(setup, eq);

  REQUIRE_FALSE(eq.empty());
  for (const auto &term : eq) {
    REQUIRE_FALSE(FunKit::has_AnyField(term));
    REQUIRE_FALSE(contains_type(term, FunKit::ObjectType::FMinus));
    REQUIRE_FALSE(contains_type(term, FunKit::ObjectType::gamma));
    REQUIRE_FALSE(contains_type(term, FunKit::ObjectType::FDOp));
    // Every correlation function must be inside the truncation
    for (const auto &obj : term) {
      if (!setup.is_correlationFunction(obj.type)) continue;
      REQUIRE(setup.truncation.in_truncation(obj));
    }
  }
}

TEST_CASE("Truncate without 2pt functions", "[truncation]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");
  const FunKit::FieldIdx phi = setup.field_to_idx("phi");

  // GammaN restricted to the single order-3 rule (phi, phi, phi)
  FunKit::Setup restricted = setup;
  restricted.truncation.initialize(restricted);
  restricted.truncation.add_rule(FunKit::ObjectType::GammaN, {phi, phi, phi});
  restricted.truncation.finalize();

  // Two 3-leg vertices contracted on two legs; no 2pt function anywhere in the term
  FunKit::FTerm term;
  term.push_back(
      {FunKit::ObjectType::GammaN, {{FunKit::AnyField, -1}, {FunKit::AnyField, -2}, {FunKit::AnyField, -3}}});
  term.push_back({FunKit::ObjectType::GammaN, {{FunKit::AnyField, 1}, {FunKit::AnyField, 2}, {FunKit::AnyField, -4}}});

  const FunKit::FEq out = FunKit::truncate(restricted, term);

  REQUIRE(out.size() == 1);
  REQUIRE_FALSE(FunKit::has_AnyField(out[0]));
  REQUIRE(out[0].value == 1.);
  REQUIRE(out[0].size() == 2);
  for (const auto &obj : out[0]) {
    REQUIRE(obj.type == FunKit::ObjectType::GammaN);
    for (const auto &leg : obj.legs)
      REQUIRE(leg.first == phi);
  }
}

TEST_CASE("Truncate expands 1pt functions over the order-1 rules", "[truncation]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");
  const FunKit::FieldIdx phi = setup.field_to_idx("phi");

  // The yukawa truncation contains the single order-1 rule GammaN = (phi)
  FunKit::FTerm term;
  term.push_back({FunKit::ObjectType::GammaN, {{FunKit::AnyField, -1}}});

  const FunKit::FEq out = FunKit::truncate(setup, term);
  REQUIRE(out.size() == 1);
  REQUIRE(out[0].size() == 1);
  REQUIRE(out[0][0].legs.size() == 1);
  REQUIRE(out[0][0].legs[0].first == phi);
}

TEST_CASE("Truncate drops 1pt functions of a type without order-1 rules", "[truncation]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");
  const FunKit::FieldIdx phi = setup.field_to_idx("phi");

  // GammaN only has an order-2 rule: a 1-leg GammaN accepts nothing
  FunKit::Setup restricted = setup;
  restricted.truncation.initialize(restricted);
  restricted.truncation.add_rule(FunKit::ObjectType::GammaN, {phi, phi});
  restricted.truncation.finalize();

  FunKit::FTerm term;
  term.push_back({FunKit::ObjectType::GammaN, {{FunKit::AnyField, -1}}});

  const FunKit::FEq out = FunKit::truncate(restricted, term);
  REQUIRE(out.empty());
}

TEST_CASE("Truncate filters npt permutations by concrete legs", "[truncation]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");
  const FunKit::FieldIdx phi = setup.field_to_idx("phi");
  const FunKit::FieldIdx psi = setup.field_to_idx("psi");
  const FunKit::FieldIdx psibar = setup.field_to_idx("psibar");

  // The yukawa order-3 rule is (psibar, psi, phi); with the first leg fixed to psibar,
  // only the permutations starting with psibar survive
  FunKit::FTerm term;
  term.push_back({FunKit::ObjectType::GammaN, {{psibar, -1}, {FunKit::AnyField, -2}, {FunKit::AnyField, -3}}});

  const FunKit::FEq out = FunKit::truncate(setup, term);
  REQUIRE(out.size() == 2);

  std::set<std::vector<FunKit::FieldIdx>> legs;
  for (const auto &t : out) {
    REQUIRE_FALSE(FunKit::has_AnyField(t));
    legs.insert(fields_by_index(t, FunKit::ObjectType::GammaN));
  }
  const std::set<std::vector<FunKit::FieldIdx>> expected = {{psibar, psi, phi}, {psibar, phi, psi}};
  REQUIRE(legs == expected);
}

TEST_CASE("Truncate npt functions without any rules expands over all fields", "[truncation]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");

  // Wipe the truncation entirely: no rules for any type means everything is allowed
  FunKit::Setup open = setup;
  open.truncation.initialize(open);
  open.truncation.finalize();

  FunKit::FTerm term;
  term.push_back(
      {FunKit::ObjectType::GammaN, {{FunKit::AnyField, -1}, {FunKit::AnyField, -2}, {FunKit::AnyField, -3}}});

  const FunKit::FEq out = FunKit::truncate(open, term);
  // All ordered triples of {phi, psibar, psi}
  REQUIRE(out.size() == 27);
  std::set<std::vector<FunKit::FieldIdx>> legs;
  for (const auto &t : out) {
    REQUIRE_FALSE(FunKit::has_AnyField(t));
    legs.insert(fields_by_index(t, FunKit::ObjectType::GammaN));
  }
  REQUIRE(legs.size() == 27);
}

TEST_CASE("Truncate expands 2pt functions before npt functions", "[truncation]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");

  // A propagator contracted with two legs of a 3-leg vertex: the 2pt expansion runs first
  // and its fields propagate into the vertex, filtering the order-3 permutations
  FunKit::FTerm term;
  term.push_back({FunKit::ObjectType::Propagator, {{FunKit::AnyField, 1}, {FunKit::AnyField, 2}}});
  term.push_back(
      {FunKit::ObjectType::GammaN, {{FunKit::AnyField, -1}, {FunKit::AnyField, -2}, {FunKit::AnyField, -3}}});

  const FunKit::FEq out = FunKit::truncate(setup, term);
  REQUIRE_FALSE(out.empty());
  for (const auto &t : out) {
    REQUIRE_FALSE(FunKit::has_AnyField(t));
    const auto prop = fields_by_index(t, FunKit::ObjectType::Propagator);
    const auto vertex = fields_by_index(t, FunKit::ObjectType::GammaN);
    REQUIRE(vertex.size() == 3);
    // The contracted vertex legs (indices 1, 2) must carry the propagator's fields
    REQUIRE(prop == std::vector<FunKit::FieldIdx>{vertex[0], vertex[1]});
    for (const auto &obj : t) {
      if (!setup.is_correlationFunction(obj.type)) continue;
      REQUIRE(setup.truncation.in_truncation(obj));
    }
  }
}

TEST_CASE("Derivatives followed by truncation close the yukawa flow", "[truncation][integration]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yukawa.toml");
  const FunKit::FieldIdx psi = setup.field_to_idx("psi");
  const FunKit::FieldIdx psibar = setup.field_to_idx("psibar");

  // Quark two-point flow: d/dpsibar d/dpsi of 1/2 G^{ab} Rdot_{ba}
  FunKit::FTerm master = feq[0];
  master.insert(master.begin(), {FunKit::ObjectType::FDOp, {{psi, 4}}});
  master.insert(master.begin(), {FunKit::ObjectType::FDOp, {{psibar, 3}}});
  FunKit::FEq eq = {master};

  FunKit::resolve_derivatives(setup, eq);
  FunKit::truncate(setup, eq);

  REQUIRE_FALSE(eq.empty());
  for (const auto &term : eq) {
    REQUIRE_FALSE(FunKit::has_AnyField(term));
    REQUIRE_FALSE(contains_type(term, FunKit::ObjectType::FMinus));
    REQUIRE_FALSE(contains_type(term, FunKit::ObjectType::gamma));
    REQUIRE_FALSE(contains_type(term, FunKit::ObjectType::FDOp));
    for (const auto &obj : term) {
      if (!setup.is_correlationFunction(obj.type)) continue;
      REQUIRE(setup.truncation.in_truncation(obj));
    }
  }
}

// Regression: an ordered object that is not a correlation function (R, Rdot, S, and anything added
// with FAddOrderedObject) used to be excluded from the expansion entirely. Its legs were only ever
// filled in by emit_child's propagation from an expanded neighbour, which suffices whenever every
// leg contracts with a correlator that is itself expanded -- R between two propagators, the ordinary
// Wetterich/DSE case. It does NOT suffice when a leg contracts with one that is concrete in the
// input and so never expanded, which is exactly the source leg of an mSTI vertex: the opposite R leg
// stayed AnyField, which then also blocked FMinus/gamma resolution (wrong overall sign) and finally
// tripped the no-AnyField guard in simplify.
TEST_CASE("Truncate expands ordered non-correlator objects against a source leg", "[truncation][sources]")
{
  const auto tpath = write_tmp("funkit_ordered_source.toml", R"(
    equation = [ ]
    [setup]
    ordered = [ "R" ]
    gSources = [ { QA = [ ] } ]
    [[setup.cFields]]
    A = [ ]
    [[setup.gFields]]
    cb = [ ]
    c = [ ]
    [setup.truncation]
    GammaN = [ [ "A", "A" ], [ "cb", "c" ], [ "c", "QA" ] ]
    Propagator = [ [ "A", "A" ], [ "cb", "c" ] ]
    R = [ [ "A", "A" ], [ "cb", "c" ] ]
  )");
  auto [setup, feq] = FunKit::parse(tpath);

  const FunKit::FieldIdx cb = setup.field_to_idx("cb");
  const FunKit::FieldIdx c = setup.field_to_idx("c");
  const FunKit::FieldIdx qa = setup.field_to_idx("QA");
  const FunKit::KeyT rType = setup.type_to_idx("R");

  // R_{ab} G^{bc} Gamma_{c}{}^{QA}: the R leg carrying index a meets the concrete QA leg, so only
  // R's own rules can fix it. The GammaN rules admit only (c, QA), which forces the ghost channel,
  // and the R rule (cb, c) then fixes the remaining leg.
  FunKit::FTerm term;
  term.push_back({rType, {{FunKit::AnyField, -1}, {FunKit::AnyField, -2}}});
  term.push_back({FunKit::ObjectType::Propagator, {{FunKit::AnyField, 2}, {FunKit::AnyField, 3}}});
  term.push_back({FunKit::ObjectType::GammaN, {{FunKit::AnyField, -3}, {qa, 1}}});

  const FunKit::FEq out = FunKit::truncate(setup, term);
  REQUIRE(out.size() == 1);
  REQUIRE_FALSE(FunKit::has_AnyField(out[0]));
  REQUIRE(fields_of(out[0], rType) == std::vector<FunKit::FieldIdx>{cb, c});
  // The unresolved leg also used to leave FMinus unresolved, flipping the sign to -1
  REQUIRE(FunKit::is_close(out[0].value, 1.));
}

// normalize() sorts legs by field index, which reproduces FunKit's FieldOrderLess for ordinary
// fields but not for sources: sources are appended at the end of cFields/gFields and so carry LOW
// raw indices relative to the Grassmann block, while FieldOrderLess ranks them lowest of all, i.e.
// last. A commuting source among Grassmann fields used to come out first, e.g. GammaN[{Qc, c, c}]
// where the Mathematica OrderFields gives GammaN[{c, c, Qc}].
TEST_CASE("Normalize sorts source legs last, as FieldOrderLess does", "[truncation][sources]")
{
  const auto tpath = write_tmp("funkit_source_order.toml", R"(
    equation = [ ]
    [setup]
    cSources = [ { Qc = [ ] } ]
    [[setup.cFields]]
    A = [ ]
    [[setup.gFields]]
    cb = [ ]
    c = [ ]
  )");
  auto [setup, feq] = FunKit::parse(tpath);

  const FunKit::FieldIdx c = setup.field_to_idx("c");
  const FunKit::FieldIdx qc = setup.field_to_idx("Qc");
  REQUIRE(qc < c); // the raw index order that used to drive the sort puts the source first

  FunKit::FTerm term;
  term.push_back({FunKit::ObjectType::GammaN, {{qc, 1}, {c, -2}, {c, -3}}});
  FunKit::normalize(setup, term);

  REQUIRE(fields_of(term, FunKit::ObjectType::GammaN) == std::vector<FunKit::FieldIdx>{c, c, qc});
}

// Regression: external index labels must survive truncation. contract_gamma eliminated whichever
// of the metric's two labels also occurred elsewhere in the term, with no notion of which labels
// name the equation's external legs. An external label is carried both by the FDOp and by the
// object the derivative produced, so it looks "closed" at that point and was renamed away -- the
// Yang-Mills gluon DSE lost its i1 leg on 8 of 34 terms, which then failed to merge and left the
// result fragmented (the QMeS and DoFun cross-checks caught it as leftover 1/24 pieces).
TEST_CASE("Truncation preserves the declared external legs", "[truncation][externals]")
{
  auto [setup, feq] = FunKit::parse(BOILERPLATE_DIR + "yang-mills-dse.toml");
  REQUIRE(setup.external_labels.size() == 2);

  FunKit::resolve_derivatives(setup, feq);
  FunKit::truncate(setup, feq);
  REQUIRE_FALSE(feq.empty());

  for (const auto &term : feq) {
    // Every external label must occur exactly once, i.e. still be an open leg of the term
    for (const auto label : setup.external_labels) {
      FunKit::Idx count = 0;
      for (const auto &obj : term)
        for (const auto &leg : obj.legs)
          if (std::abs(leg.second) == label) ++count;
      INFO("external label " << label << " occurs " << count << " times");
      REQUIRE(count == 1);
    }
  }
}
