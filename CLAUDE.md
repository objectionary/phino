<!--
SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
SPDX-License-Identifier: MIT
-->

# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working
with code in this repository.

## Repository

A single `origin` remote points at `objectionary/phino`.
Never commit directly to `master`. Always branch from an up-to-date `master`.

## Commands

```bash
make test          # cabal test --ghc-options=-Werror
make compiled      # phino compile + the whole suite on the compiled rules
make hlint         # HLint 3.10 (as in CI): src app test benchmark compiled/stub
make fourmolu      # --mode check src app test benchmark compiled/stub
                   # 2-space indent, leading commas
make ruff          # ruff check + ruff format --check over the whole tree
make coverage      # cabal test --enable-coverage + hpc-codecov (threshold 80%)
make bench         # prepare resources + cabal bench --enable-benchmarks
make binary        # build stripped release binary into dist-release/phino[.exe]
make all           # test + hlint + fourmolu + ruff
```

Run a single test by matching against describe/it text or the module name
prefix:

```bash
cabal v2-run spec -- --match "parse bytes"
cabal v2-run spec -- --match "Rewriter"
```

Never run `phino morph` or `phino dataize` by hand, to test, time or
profile it, without `--max-memory`, such as `--max-memory=2G`, the limit
the EO lowering runs within. The limit is `4G` unless given (#2588), and a
symbolic run given a larger one may grow until it takes all the memory and
swap of the machine.

Benchmarks run 3 warmup iterations, auto-calibrate batch size to hit a
~20ms measurement window per batch, then run 10 batches and print total,
avg, min, max, and std dev per operation. Batch size scales automatically
so the same benchmark works for both tiny and large inputs; a case whose
single run outlasts the wall-clock budget of `benchmark/Main.hs` gets fewer
warmups and fewer batches instead, never fewer than one batch, so the whole
suite still fits the job the workflow runs it in. Resource files
(`benchmark/tmp/`) are generated on first run and cached by Make; removed
by `make clean`. Requires Java and curl; Maven is fetched automatically
via `benchmark/mvnw`.

Besides parsing, printing and rewriting, the suite morphs symbolically:
`benchmark/demo.phi` is a small world whose entries name the λ functions of
`benchmark/atoms.yaml`, one case per entry, and the smallest of them is timed
twice — over the demo world alone and over the same world merged into
`native.phi` — so the cost of the world around an entry is a number too
(#1291). Both files are checked in, unlike the generated ones under
`benchmark/tmp/`.

The loop of #1453 is timed too: `benchmark/accum.phi` over the table
`benchmark/accum.yaml`, cut by `--acyclic`, once as written and once
with 400 methods the loop never calls added to `number` at runtime, as
`morph/symbolic/accum/0` and `morph/symbolic/accum/400`. A step should cost the
redex and not the objects around it, so the two should stay close; the
regression check reports every case ending in a number as a ratio to its `/0`
sibling, on both sides, under "Scaling".

The recursion through a fork of #2503 is timed as well: `benchmark/fork.phi`
over `benchmark/fork.yaml`, dataized under `--acyclic` with
`--max-loops` at 0 and 12, as `dataize/symbolic/fork/0` and
`dataize/symbolic/fork/12`, so a walk over shared parts as a tree shows up
as a growing ratio under "Scaling" (#2554). `rewrite/normalize` normalizes a
formation nested 200 levels deep with as many dispatches off it, built in
`benchmark/Main.hs`, since `native.phi` holds nothing to normalize.

`make bench`, the `benchmark` workflow and the regression check run
`phino compile` first, so the suite times both engines: every case of the
symbolic world and `rewrite/normalize` run once with the interpreted rules,
named as above, and once with the compiled ones, which the release binary
runs, named with `compiled` after the first part, such as
`morph/compiled/accum/0` and `rewrite/compiled/normalize` (#2554).

## Architecture

`phino` is a CLI tool for manipulating phi-calculus (𝜑-calculus) expressions
— the formal foundation of the EO programming language. Four Cabal
components: `library` (`src/`), executable `phino` (`app/`), test suite
`spec` (`test/`), benchmark suite `bench` (`benchmark/`).

### Eight CLI commands

`rewrite` | `dataize` | `morph` | `explain` | `merge` | `match` | `sodg` |
`compile` — all wired in `src/CLI/Runners.hs`, parsed in
`src/CLI/Parsers.hs`.

`sodg` (`Sodg.hs`, #2447) walks the term as written, normalizing nothing, and
prints the commands `F`, `D`, `A`, `P`, `Δ`, `λ` and `T` that build its
graph, naming cells `η0`, `η1` and so on: a formation takes its name before
its bindings, a dispatch or an application after its operands, `Φ` is `η0`,
`ξ` the nearest formation around, and every ⊥ a fresh cell `T` makes a
terminator (#2455). A term holding a meta or a ξ outside every formation is
refused.
Given `--drop-tests`, it first drops the unit tests of every object, each
attribute named `p🌵…`, `n🌵…`, `+…` or `-…` with all it holds
(`untested`, #2487).

### Two-phase rendering pipeline

`AST -> CST -> Text`. `AST.hs` holds the semantic tree (`Expression`,
`Binding`, `Attribute`, `Bytes`). `CST.hs` holds the formatting
tree (every token is a typed constructor). The `Render` typeclass converts
CST to `Text`. This keeps layout concerns out of the semantic layer.
`flattened` of `Lining.hs` puts a term on one line with the given padding inside
its brackets: a space for `SINGLELINE`, nothing for `COMPACT`, which only the
text of `--terse` is printed with (#2661).
The printer hands out the `pieces` of a text one by one, and `withMargin'` tells
whether a part fits a line by the part before its margins were set, so nothing
but the text being kept takes memory (#2733).

`abridged` of `Abridge.hs` asks whether a part fits the `--abridged` width
with `lengthAtMost` of `Render.hs`, which stops once the text grows wider, so a
long term holding a part twice is never spelled out in full (#2503).

### Sugar/Salty duality

`SWEET` (default) uses compact syntax sugar; `SALTY` expands to canonical
phi-calculus. The `ToSalty` typeclass in `Sugar.hs` transforms CST nodes
between these representations before rendering.

### Named arguments only

An argument of an application is always given by the name of the attribute
it goes to, `ArTau` of `AST.hs`, and nothing is given by its position
(#2478). The parser refuses `α0 ↦ …`, `~0 -> …` and the sugar `f( a, b )`,
and the XMIR reader refuses an `@as` spelling `αN` and an argument with no
`@as`. No rule counts the voids of a formation to find where an argument
goes, and no meta captures an index. A number or a string is
`Φ.number( φ ↦ Φ.bytes( φ ↦ ⟦ Δ ⤍ … ⟧ ) )`, and `matchDataObject` of
`AST.hs` finds its bytes by a name alone: φ, or `as-bytes` and `data`, the
voids EO declares there.

### Pattern-based rewriting

Each run asks `builder` of `Engine.hs` for a term builder once, with the
whole input document. It captures the action that `seedTaus` of `Tau.hs`
returns. Its private supply reserves the input labels and keeps the next
index. Both `random-tau` and `join` draw from it, including calls made by a
symbolic rewrite. Starting another run leaves that supply intact (#2771).

YAML rule files (`resources/<judgment>/<rule>.yaml`, plus user-supplied via
`--rule`) each define a `pattern`, `result`, optional `when`/`having`
conditions, and `where` extensions. Every judgment keeps its rules in its own
directory — `normalize/`, `morphing/`, `dataization/`, `contextualization/` —
one rule per file, named after the rule, and the whole directory is compiled in
via `embedDir` of `file-embed`.
`Contextualize.hs` runs the rules of `contextualization/` as 𝒞, the way the
engines run the other three sets, and fails on a term no rule or more than one
rule matches (#1618). One call keeps what it concluded for every pair of a term
and its context, so a term holding a part twice contextualizes that part once
(#2503).
Matching (`Matcher.hs`) produces `[Subst]` — a list of
`Map Text MetaValue` — and conditions filter that list. `Builder.hs` then
applies a substitution to a result template.

The bindings of a formation have no order: a formation is a set (#2504).
`matchBindings` of `Matcher.hs` finds every binding of a pattern anywhere
among those of the term, trying each in turn (`picks`), and hands the rest to
the one binding meta the formation may hold, so `⟦ 𝐵1, 𝜏1 ↦ ∅ ⟧` matches a
void wherever it stands, and the result may put the bindings in another
order. Two binding metas in one formation of a pattern have no single meaning
then, so `crowded` refuses them in a rule of `--rule`, in a `rewrite` line of
`--symbolic` and in the `--pattern` of `match`. Only the `rewrite` command
given `--preserve-order` matches the rules of `--rule` by position, as before,
with two binding metas allowed, since hone-maven-plugin fuses neighbours that
way; it is refused with `--normalize`, since the built-in rules match as sets.
The `match` command given `--preserve-order` matches its `--pattern` by
position the same way, so hone-maven-plugin checks what such a rule made with
a pattern of the same kind (#2567).
Every comparison pairs bindings by attribute and not by place: `==`,
`compare` and `hashExpression` of `Expression`, `alike`
and `bijection` of `AST.hs`, `pathOf` of `Builder.hs`, `joined` of
`Forks.hs` and `copied` of `draftEvalXml`. `aligned` of `AST.hs` keeps two
lists as they are where they spell the same attributes in the same order and
sorts both by attribute (`arranged`) otherwise, so the common case costs
nothing. Equality ignores order under `--preserve-order` too, so a rule that
only reorders bindings changes nothing. An interpreted step reports a redex
as the term spells it, the first site equal to the pattern it built, as the
compiled one does, found by `spot` of `Matcher.hs`, which never searches a
part it searched before in the same call (#2552). `ASTSpec.hs` shuffles the
bindings of random terms and expects every comparison to answer the same,
and the packs of 𝕄, 𝔻 and 𝔼 run again over terms with the bindings of every
formation reversed.

### Compiled rules

`phino compile` (#1617) writes `compiled/generated/Compiled.hs`, which git
ignores: `Emit.hs` turns every rule of normalization, the built-in ones and
those of `--rule`, into a list comprehension over the term it may match as a
whole, 𝒞 into one function per rule, run by `tabled` of `Contextualize.hs`, as
the interpreted 𝒞 is, so both keep what they concluded for every pair of a term
and its context in one call and a part held twice comes out as one object
(#2555), and every rule of 𝕄 and 𝔻 into a list comprehension over the term and
the universe (#1628). What runs the rules is an `Engine`
(`Engine.hs`): the steps of normalization, the test of which of them match a
term, a step per compiled rule keyed by the `show` text of the rule, the
normal-form test, 𝒞, and the rules of 𝕄 and 𝔻. `yaml` interprets the rules;
the module `Compiled` holds the other one, and the Cabal flag `compiled` picks
its source folder, `compiled/stub` (where `compiled = Nothing`) or
`compiled/generated`. Only the CLI (`engine` in `CLI/Helpers.hs`) and the
specs reach for `Compiled`; the library gets the engine through `_engine` of
`ReduceContext`, `_normal` and `_matching` of `RewriteContext`, `_normal` of
`RuleContext`, and `building`, which routes `contextualize` to the engine.

Where a compiled rule puts back the very binding it took out of a formation, as
`stay` and `dot` do, the result is that formation with the binding moved to the
end (`relocated` of `AST.hs`), keeping its `Facts`, since none of them depends on
the order of the bindings (#2629). `matching` of `Emit.hs` retains such a
formation of the pattern and `built` looks it up; a formation that gets another
binding, as in `copy`, or loses one is built anew by `formed`.

A rewriting step is a `Step` of `Rule.hs`, a name and a function. `interpreted`
of `Rewriter.hs` wraps the matcher and the replacer; `direct` wraps a compiled
function, finds the places it matches at with `sites` of `Matcher.hs` in the
order the deep matcher finds them, and hands them to the same
`replaceEverywhere`, so the chain of steps is the same with either engine.
A step finds every distinct redex once, however many places the term holds
it in (`matchRedexes` of `Rule.hs`, `matchExpressionOnce` and `sites` of
`Matcher.hs`), builds its result once, and `replaceEverywhere` of
`Replacer.hs` puts that one result at every place the redex stands, never
walking into a site it replaced. A value a call hands to two arguments at
every level is one object held twice per level, and a step that matched and
rewrote it once per place took twice as long every level (#2612).
`reachable'` and `hits` visit every distinct part once too. The walk keeps
for one call what it made of every part, so a part the term holds twice is
walked once and stays one object, and it hands back as it was every node it
replaced nothing under (#2561).
Only `--preserve-order` matches once per place (`matchExpressionInOrder`) and
replaces with `replaceExpression`, which consumes one pattern per place and
drops the sites a replaced one held (`swallowed`), as the `match` command
and the LaTeX printer need too.
Every walk looking for a rule that is a redex, as every built-in rule of
normalization is, skips a part `inert` of `AST.hs` takes for one no such
rule matches inside, in either engine: `hits`, `sites`, `spot` and the deep
matcher. A name is inert, since no redex matches a name and normalization
never opens one (#2553).
`rewrite'` tries only the steps `_matching` names, asked again only once a step
changed the term. The compiled engine finds them all in one walk over the term
(`hits` of `Matcher.hs`) and builds its normal-form test on the same walk; the
interpreted engine and the `rewrite` command name every step (`every` of
`Rewriter.hs`), so each rule is tried as before (#1643). A rule the generated
code could not run that way is refused with the reason: `having`, a `where`
function other than `contextualize` and `named`, `matches`, `part-of`, a
pattern holding two binding metas in one formation, and a pattern applying Φ to
a ρ. The fast replacing of `fast` of `Rewriter.hs` needs two such metas, so
only `--preserve-order` takes it. A
compiled engine carries the texts of the built-in rules it was made from and
the CLI refuses it once they changed (`fresh`). `CompiledSpec.hs` runs both
engines over random terms and compares the chains, the normal-form test and 𝒞,
and the chains 𝕄 and 𝔻 make of an object of random programs; it also checks
that the compiled test of which rules match never misses one.

The normal-form test of either engine (`normal` of `Rule.hs`, `nf` of the
generated module) takes for a normal form every meta a rule asks about: the meta
holds a part of the term, and a part that is no normal form holds a match the
walk meets anyway. Asking it again ran the whole test on every part, which
doubled the work per level of a chain of nested copies (#2409). So a generated
rule takes the test as an argument, the steps and `matching` hand it `nf`, and
`nf` hands it `const True` (`matchingBy`). This holds while no rule of
normalization asks for a normal form under `not` and every 𝑛 or 𝑘 meta binds a
proper part of the term the rule matches; `nested` of `CompiledSpec.hs` compares
the test with the one asking every meta the whole test again.
The interpreted test matches every distinct part once, as an interpreted step
does (`matchedOnce` of `Rule.hs`), since both `finished` and a rule asking it of
a meta may hand it a term with its names spelled back, which may hold one part
three times per level (#2726).

A rule of 𝕄 or 𝔻 is an `Inference` of `Inference.hs`: matched against a term
and a universe it answers the `Premises` it runs beside its spine, in order —
`Morphs`, `Evaluates` or `Contextualizes`, each a function of the answer it is
handed — ending in a `Conclusion`: `Answered`, or `Onward` in a `Way`
(`Taken`, `Normalized`, `Named`, `Staged`) the judgment is asked again in.
`morphingSpine` and `dataizationSpine` read the spine off a rule for both
engines; `morphingOf` and `dataizationOf` interpret a rule, `direct` wraps a
compiled one, and `inferred` and `onward` of `Morph.hs` run either, so the
chain is the same with either engine. A rule running anything else beside its
spine, or concluding with no `morph` or `dataize` premise, is refused.

The `dot` rule belongs to 𝕄. Standalone normalization and preparation of the
world leave dispatches of bound attributes in place, even when the binding
holds a literal formation. This keeps unused self-applications from
running. During evaluation, `resolving` in `Morph.hs`
alternates dispatch and normalization on the active term. `dispatch` in
`Engine.hs` runs the same morphing inference on nested dispatches, including
those in symbolic arguments, and records the replacements for voids and
loop detection. `ready` checks whether an argument can be copied without
carrying a pending dispatch into the copy.

### λ functions live outside the binary

`phino` implements no λ function. `Lambdas.hs` reads them from the YAML file
the `--symbolic` option names, one entry per function: a `λ` key, a regular
expression over λ names; the operands brought down to data through 𝔻 under
`dataize`, each binding a bytes meta `𝛿1`; the operands reduced to a normal
form through 𝕄 under `morph`, each binding an expression meta `𝑛1`; the lines
under `evaluate`, each firing through 𝔼 the term a `morph` meta or an earlier
line is bound to and binding a meta of its own to the answer (`evaluated` of
`Evaluate.hs`, #1874); and the answer under `𝑛`. An `evaluate` line leaves a
formation with no λ, a bare symbol `⟦ λ ⤍ 𝜎1 ⟧`, which no entry answers
(#2036), and ⊥ as they are, and never fires its answer again, so
another call takes another line. It leaves as it is a formation binding an
attribute other than ρ, a name ending with 🌵 or a void of the first object
the facts lead it back to (`voided` of `Morph.hs`), such as the `tag` of a
copy of `box(v) ↦ ⟦ tag ↦ ξ.v, λ ⤍ L_box ⟧`, since its λ stands for its φ
alone and a later dispatch on `tag` must find it (`owned` of
`Evaluate.hs`, #2265). When the facts know a call, `attributed` records its
answer against that call in both `worked` and `adopting`, provided the
answer is a formation other than a bare λ. This lets `owned` trace an atom
inside a renamed answer through the new call, so an `evaluate` line
leaves it alone when it owns an attribute (#2792).

A formation no fact holds, such as one written in place
as `⟦ v ↦ ∅, λ ⤍ L_box ⟧( v ↦ 𝜎2 )`, holds no attribute of its own, so the line
fires it (#2267). One formation may hold several facts, so `voided` reads them
all: one saying it is an application comes first, since it leads to the object
that declares the voids, while a newer one may say only where the formation was
taken from. A fact taking it off a void of the copy it was handed to, as
`𝑛·0·4.x`, is passed over, since it says where an argument travelled and
nothing of what it declares, so a formation handed over as an argument fires as
one written in place does (#2582). A fact taking it off a formation no fact
leads to the world from, such as the `right🌵` of one a join fabricated, says
nothing of what it declares either, so a formation taken off a copy known only
that way holds no attribute of its own (#2585). Any
other term, such as one `--partial` parked, gets the line stuck, unless the
entry joins, where `kindled` of `Evaluate.hs` passes it on as it is, since a
join compares any two terms (#1999). A `stay` line binds its meta to the term
another meta is bound to with every `( ρ ↦ … )` applied to a dispatch dropped
(`stayed` of `Lambdas.hs`, #1967), which `stay` or `skip` of normalization
drops anyway. A `symbolize` line binds its meta to the term another meta is
bound to with every datum it holds in a φ, an argument, a dispatch or any
binding of an atom turned into a fresh symbol, leaving alone the ρ and the
methods of a formation holding no λ, since they hold the code of a library
object, not its value (`symbolized` of `Lambdas.hs`, #1968, #2008, #2131).
It leaves alone the φ of such a formation too where the facts lead it back to
an object that binds φ and leaves no void there (`declaring` of `Morph.hs`,
pure, reading the facts as `voided` does), since that φ is the code of the
call, such as the step of a loop, and a symbol in it would make the copy
another call that no memo takes for the first one (#2591). It
writes `symbolized 𝜎4 ≔ …` (`EvSymbolized`) per symbol it minted with the
datum it stands for, commented with the data line of the firing holding the
same bytes, if any, as `# 𝛿1·1` (`_spelt` of `Protocol`, #2360). A line of
either that changed its term writes `# stay(𝑛1)` or `# symbolize(𝑛1)` to
the text protocol (`EvReshaped`), and the markup binds it as any other. A
`rewrite` line holds `of`, the meta it reads, and `rules`, spelled as in a
rule file and read as `Rule` of `Yaml.hs`, and binds its meta to that term
with the rules applied (`rewritten` of `Lambdas.hs`, #2005): every position
is tried, the outermost first, the first rule matching it rewrites it, what
a rule made is not walked into again, and nothing is normalized. A position
no rule changed is handed back as the very term it was, so a term sharing its
parts, as the formation a join fabricates does, stays shared (#2196). A rule
writing a symbol such as `𝜎4` into its result is refused, and a line that
changed its term writes `# rewrite(𝑛1)` (`EvReshaped`) as `stay` does. An
operand of `morph` naming a meta alone, such as `𝑛4: 𝑛3`, is a line too
(`Morphed` of `Line`, `reduced` of `Evaluate.hs`, #2016): it morphs the term
the meta is bound to through `morphing`, as it stands and not read against the
formation fired, and writes `# 𝕄(𝑛3)`, while `_morphed` keeps the operands
reading `$` alone, which run before every line. An operand of `dataize`
naming a meta alone, such as `𝛿2: 𝑛1`, is a line the same way (`Dataized` of
`Line`, `lowered` of `Evaluate.hs`, #2139): it brings the term down through
`_reduce`, as it stands, and writes `# 𝔻(𝑛1)`, while `_dataized` keeps the
operands reading `$`, which alone make the `on` of a join and the data of
`<minted>`. An operand of `undress`, a path from `$` or a meta alone
(`_undressed` of `Lambda`, `Undressed` of `Line`, `peeled` of `Evaluate.hs`),
is morphed as one of `morph` is, and then, while the term is a formation
binding φ alone beside its ρ, gets φ dispatched off it and morphed again,
never its body taken out, so ξ keeps its meaning (#2174). Every pass spends a
step of `deeper` and writes `undressed 𝑛·1·5 ≔ 𝑛·1·4.φ` (`EvUndressed`),
counted and named as `boxed` is, so the 𝕄 after it is named after that meta,
and an operand a pass changed writes `# undress(…)` (`EvReshaped`). The
operands reading `$` join the key of the memo as those of `morph` do. A
`cast` block holds exactly two lines, read as one line binding both metas
(`Cast` of `Line`, #2187). Where one of its two terms is a bare
`⟦ λ ⤍ 𝜎1 ⟧` and the other is a formation binding φ, whatever else it
holds, `cast` of `Lambdas.hs` copies the other with `𝜎1` in place of the
term its φ chain ends in, the first one down the chain that is no formation
binding φ, such as another fork (#2223), and `casting` of `Evaluate.hs`
binds the meta of the bare symbol to that copy and the other meta to its
term as it is, so a join sees a branch that reached its data and one a
decorator short of it differ only where that chain ends, and joins them or,
under `otherwise`, fabricates a formation of them. The cast mints no
symbol: it writes the meta it bound
as `cast 𝑛20·1 ≔ …  # 𝑛14·1 up to 𝑛13·1` (`EvCast`), naming the meta it
read and the meta whose shape it took, and the markup as `<cast>`. A line
of `evaluate`, `defer`, `stay`, `rewrite`, `symbolize`, `cast` or `undress`
reading a meta that leaves its term as it was writes nothing (`EvBound`), in
the text and the markup alike, and a later record naming that meta, in a site,
a comment, a cast or a side of a join, names the term the meta holds instead
(`_unwritten` of `Protocol`, `_unmarked` of `Nesting`, #2192). The
lines of `dataize`, `morph`, `undress`,
`evaluate`, `defer`, `stay`, `rewrite`, `symbolize` and `cast` are one list,
`_lines` of `Lambda`, which `ordered` of `Lambdas.hs` sorts by the metas each
line reads, keeping the order of the blocks where no meta decides, and refuses
a line reading what nothing binds or what it binds itself (#1903). No
two keys may match one λ name, whether or not either
spells it: `Language.hs` reads each key as an automaton and looks for a name
both accept, refusing a key beyond a regular language, such as a back
reference (#1440). Firing an entry is 𝔼's business and lives in `Evaluate.hs`,
which reaches the judgments an operand is reduced with through `Morph.hs`,
using the same `insideUniverse` trick the `--inside` option exposes.

An entry may name under `site` a path of one attribute from `$`, such as
`$.site🌵`, the binding by which a fork tells the `if` it comes from
(`sited` of `Lambdas.hs`, #2495), since the facts lead every fork of EO back
to one object. Under `--acyclic`, `echoed` of `Morph.hs` takes a formation
binding that site for a repeat of one above with the same λ and the same
site, all others aside, unless `shrunk` lets it through, or the formation in
its ρ is held inside a part of the formation in the ρ of the one above
(`descended`), since then it walks down a chain of fabricated formations
that already exists. Nor does it repeat one above that is lent, unless it is
that very fork again (`alike'`), so a loop through an argument is still cut
early. A fork is lent where 𝕄 or 𝔻 starts on an operand of an entry
(`lending` of `Morph.hs`, called by `morphing` and by `reduction` of
`Dataize.hs`): the operand is a dispatch off the formation fired, such as
`⟦ λ ⤍ L_and, x ↦ T ⟧.x`, and every open fork holding `T`, a ρ applied on
top of it aside, in a binding its entry never reads (`unread` of
`Lambdas.hs`) joins `_lent` of `ReduceContext` for that judgment and all
under it, since what comes out of `T` comes from an argument and not from a
side. The term is taken before it is reduced, so an atom standing between
the argument and its fork, as in `Φ.atom.not`, hides nothing (#2539, #2565).
A binding counts as read where the entry reads it, where a
read binding names it as `ξ.x`, and where a read binding passes it as
`x ↦ ξ.x` in an application that also passes the site, such as the
`v🌵left` and `v🌵right` a branch fabricated for `if` hands on to its sides
with `site🌵 ↦ ξ.site🌵`, since they are the sides of that `if` and not
arguments. `forked` of `Forks.hs` gives every
branch the site binding of the formation fired, unless a side binds the
attribute of the branch to a formation leaving the site void, a fork of its
own place: then the branch leaves it void too and hands it on to the sides,
as `ρ.left🌵.k( site🌵 ↦ ξ.site🌵 )` (#2497). `symbolized` leaves the
site of a formation as it is, and so an argument of an application to the
site attribute of any entry, as `Φ.g( site🌵 ↦ 0B-:Δ )`, since a fork gets
its site where it is applied (#2499). An entry with no `site`, or a
formation not binding it, is checked by the places of its copies, as any
other formation is.

An entry may list under `terminators` the λ functions that only raise, such
as the `L_throw` of EO, which no key of the file may match (#2263). A line
reading a meta bound to a formation holding one of them, or to an application
of one (`thrown` of `Lambdas.hs`), binds its own meta to that term as it is,
never firing or walking it, and `merged` of `Evaluate.hs` hands such a side
to `joined` as ⊥ when the other side does not raise, so the `joined` record
names it under `raised`. A name listed by one entry only raises in every
firing of the run, whichever entry fires (#2678): a firing hands the
terminators of the whole file to every judgment it runs (`_raising` of
`ReduceContext`), so a firing inside a side of a fork knows them too, and one
firing answers the same wherever the memo recalls it. There 𝕄 answers a
dispatch off a formation holding one of them with that formation, never
firing it, so a side such as `Φ.throw( m ↦ 𝜎2:λ ).q` raises the way
`Φ.throw( m ↦ 𝜎2:λ )` does (#2308), and `onward` of `Morph.hs` answers the
same way an application of such a formation to an argument it has no void for,
as `Φ.throw( m ↦ 𝜎2:λ ).eq( b ↦ 𝜎3:λ )`, which `miss` would make ⊥.
An operand of `dataize`, a path from `$` or a meta alone, that holds one of
them, or that 𝔻 brings down to one, makes the firing answer ⊥ (`raising` and
`symbol` of `Evaluate.hs`, `Raised` of `Answer`),
never firing the terminator, since data that comes from a raise is the same
raise, so a join takes such a side for one that raises (#2330).

An entry ends in an `𝑛` or in a `join` block (`Ending` of `Lambdas.hs`),
never both (#1938), and a joining entry may hold every other block, `evaluate`
among them (#1999). The block names the condition under `on`, a bytes meta of
`dataize` or a path from `$`, and the two sides under `left` and `right`, each
a path from `$` or a meta `morph`, `undress`, `evaluate`, `stay`, `rewrite`,
`symbolize`, `cast` or `defer` binds.
`merged` of `Evaluate.hs` first takes the condition (`weighed`), its bytes or
the symbol they were manufactured for: a meta as its `dataize` operand came
down, and a path off the formation fired, walking its bindings with no 𝔻, so
a firing of the `L_join` below brings no condition down again; a path leading
to neither a datum nor a symbol gets the firing stuck. It then brings
both sides down (`reached`): it morphs
a path where it stands in the universe through `insideUniverse`, which moves
the locator alone, so the protocol sites it as the side, such as `ξ.left`
(#2145), and takes a meta as it is bound. The join
defers nothing by itself: an entry that wants a side deferred says so with a
`defer` line, which works as in an entry that computes (#1982). Two sides
that are the same, or differ only in the symbols at their leaves, are one
term: `joined` of `Forks.hs` mints a fresh symbol per pair of symbols, the
firing writes `joined …` (`EvJoined`) per fresh symbol, naming a condition read
off a path by that path, as `ξ.on🌵`, and answers the joined term (`Joined`
of `Answer`, written by `EvTaken`) with no decision (#1954).
Where one side is ⊥ and the other holds a symbol, `joined` keeps the shape of
the other side, mints one symbol to stand for ⊥ and a fresh symbol per symbol
the other side holds, paired with it, so the firing writes
`joined 𝜎4 ≔ 𝛿1·1 ? 𝜎2 : 𝜎3  # where 𝜎3 is ⊥` and the markup
`right="𝜎3" terminator="𝜎3"`, naming the side that raises (#2195). Where
one whole side is ⊥ and the other holds no symbol, `joined` answers the other
side as it is, since a fork whose branch raises is the other branch under the
condition, and the firing writes `guarded 𝛿1·1 ? 𝑛1·1 : 𝑛2·1  # where 𝑛2·1
is ⊥` (`EvGuarded`) and the markup
`<guarded on="𝛿1·1" left="𝑛1·1" right="𝑛2·1" terminator="right"/>` (#2370).
A ⊥ deeper inside a side still joins only with a symbol facing it.
Where one whole side is a bare symbol, `⟦ λ ⤍ 𝜎2 ⟧`, and the other is
neither a bare symbol nor ⊥, `joined` answers the other side as it is, taking
the symbol, a value nobody worked out, for that side (`bared` of `Forks.hs`),
and the firing writes `assumed 𝜎2:λ ≡ 𝑛1·1` (`EvAssumed`) and the markup
`<assumed symbol="𝜎2" as="𝑛1·1"/>`, the symbol and the side taken for it, so
a cut that came to one side of a join no longer gets the firing stuck (#2469).
In an entry that joins, an operand of `morph` or `undress` or a line whose
term gets stuck on a symbol, such as a firing of a formation whose λ is a
symbol, binds its meta to ⊥ rather than getting the firing stuck,
so that side ends as a raise does and the join keeps the other one
(`blanked` of `Evaluate.hs`, #2427). The failure is told by its name, a
symbol, which no λ name spells, so a stall the memo replays is caught too.
An operand of `dataize`, the condition among them, and an entry that
computes still get stuck.
A fork inside a side of another fork keeps both of its sides even where both
test one symbol, since a symbol names an input and not one reading of it, and
an input is lazy, so the second test may read another value than the first
one, as from a file that changed (#2637). Nothing says today that two tests
share one computed boolean, so no side is dropped for being out of reach.
Two formations of other shapes, neither holding a datum nor a λ (#2041), are
joined attribute by attribute when the block names a λ function under
`otherwise` (#2024):
`forked` of `Forks.hs` builds a formation leaving void every attribute either
side leaves void and holding under `left🌵` and `right🌵` each side applied to
its own voids, as `𝑛1( x ↦ ξ.x )`, so an argument handed to the formation
reaches the side while the side keeps the ρ it binds (#2029). It binds every
other attribute of both sides but ρ, λ and a name ending with 🌵 to a copy of
that function, whose `on🌵` holds `⟦ Δ ⤍ 𝛿1 ⟧`, the bytes of the condition, or
`⟦ λ ⤍ 𝜎k ⟧`, the symbol it came down to (#2026), and whose `left🌵` and
`right🌵` ask the copies of the sides for the attribute through its void ρ,
as `ρ.left🌵.a`. The 🌵 mark keeps
these names apart from any attribute of a side, such as the `left` and
`right` voids of the `if` of a bool in EO, since no program spells it
(#2027). These three are only the defaults: `otherwise` may be a mapping
holding the λ name under `λ` and the names of the parts under `on`, `left`
and `right`, each optional and ending with 🌵, which `forked` takes from
`Fabric` of `Forks.hs`, so a copy fires the same entry and finds its
operands where the first firing found them (#2483). A copy leaves void
every void of the formations the attribute comes to on the sides, the left
side's first, and asks a side for it applied to the voids of its own formation
alone, as `ρ.left🌵.a( x ↦ ξ.x )`, and a side where nobody knows that formation
for it applied to every void, so a method of the fabricated formation takes its
arguments (#2031). An attribute both sides bind to one path of `Φ`, such as
`Φ.one`, gets no copy: the fabricated formation binds it to that path. Any other
term gets one, even where both sides hold the same call or name, since the
result would spell that term as a tree. A recursion using its argument twice
doubles that tree every round, while a copy costs the same. `ground` does not
tell such terms apart, since it never looks inside a formation, where a call may
hold a name (#2790). Before
that, `inlined` binds an attribute a side binds to `ξ.f`, where `f` is
another attribute of that side, to what `f` binds, following a chain of
such aliases and leaving a circle of them as it is, so `if ↦ ξ.fork` gets
the voids of `fork` whether the other side binds `if` or not (#2368). The
firing writes
`fabricated 𝑛·2·8 ≔ 𝑛1·1 and 𝑛2·1  # ⟦ … ⟧` (`EvFabricated`), naming the
sides as `diverged` does and spelling the formation out in the comment, and
answers that formation as `Joined` of `Answer`. A side a line of the entry
wrote, such as `𝑛3·1 ≔ ⟦ … ⟧  # symbolize(𝑛1)`, is named by that line in
both places, even read through a meta no line writes (`inscribed`, #2364).
The entry of `L_join` reads `on: $.on🌵`, so the copy it fires decides by
that condition.
A join compares the terms names stand for and not the names (#2752).
Where two names of arguments differ, `joined'` of `Forks.hs` looks through them,
and `compared` of `Evaluate.hs` forces those still late, but only once nothing
else keeps the sides apart. A name whose term has no normal form, or outgrows
`--max-nodes`, stays a name (`barren`), so the run ends as it did, after an
`exceeded` or `oversized` line naming the argument, as `exceeded 25  # 𝕄(𝑛·4)`.
A name still late after `--max-cycles` such rounds, each opening one level of
names, stays a name too (`shelved`), but writes no line. Names of sides, which a
join fabricated, stay closed, and so do names beside a symbol in a side facing
⊥, since a new term there would miss the memo. `veiled` of `Sides.hs` names the
parts the join made of named terms again, so an answer never doubles per level.
A symbol such a join minted may stand behind a name alone, so the memo looks
behind every name when it asks which symbols a firing answered or renames
(`symbols'` of `AST.hs`), or two joins would share one symbol. It never looks
there for the symbols a firing read (`minting`): a symbol nobody owns yet, such
as one of an `opaque` line, would count as read and stay with no owner, and the
memo would hand it to a call that reads another value. A name it renames
keeps its kind (`redubbed` of `Sides.hs`): the name of an argument stays one, so
the result spells it back, and a late one stays late. A fabricated
formation keeps the names, while `leading` reads the voids of the terms behind
them, without a record and without normalizing a late one.
Any other two sides make the firing write `diverged … vs …` (`EvDiverged`),
naming each side by the line that bound it. Its comment tells the two steps
apart (#2043, #2204): `cannot join:` says what each side binds where they
differ, as in `at .λ the left side has λ ⤍ 𝜎2 and the right side has no λ`,
or what each side is where they differ at the top, and `cannot fabricate:`
says why nothing was fabricated of them, as in `the left side is an atom`.
`lodged` of `Deps.hs` walks a side down the path to what it binds there, and
the markup writes that inside `<diverged>` as `<left λ="𝜎2"/><right/>`, the
way `<formed>` writes a binding, or each whole side as `<left>Φ.k</left>`
where the path is empty. `joined` answers the
path of attributes through the formations both sides share down to the first
one they bind differently, cut short at an application or a dispatch, and
`forked` answers a `Refusal`, `Unformed` or `Holding` a Δ or a λ, the left
side first, while `merged` of `Evaluate.hs` hands over `Unnamed` for a block
with no `otherwise`. `forked` answers `Unripe` too, the left side first, where
one side leaves void an attribute the other one binds, since that side is
applied further and a formation leaving the attribute void would hand a void
to whoever takes it there; the firing writes it as
`unripe 𝑛1·2 vs 𝑛2·2  # k is void on the left and attached on the right`
(`EvUnripe`) in place of `diverged`, and the markup as
`<unripe left="𝑛·2·1" right="𝑛·2·2" at="k"/>` (#2202). It answers the same,
with the path `p.n`, where both sides bind `p` to a formation, one leaves `n`
void there and the other one binds it, even if nobody reads `p` (#2779). No
branch of `p` is right then: one leaving `n` void makes `p.n` ⊥, and one without
that void makes `p( n ↦ … )` ⊥, both before the fork fires.
A side may not hold the formation in place, so `forked` asks `leading` of
`Evaluate.hs` what `p` of that side comes to (#2790). It walks the term as 𝕄
does, through paths of the normalized world, calls, `ξ`, ρ, names and φ, but
fires nothing, normalizes nothing, mints nothing and writes no record but the
`starved` one below, so it costs no firing and shifts no name. An argument
nobody reads is never looked at. A term met again on its own path uses the
formations found for that term in the previous round, starting with none.
Each round walks a term at most once and keeps newly found formations.
Terms whose results did not depend on a cycle are reused in later rounds.
The search converges when the terms that closed a cycle stop gaining
formations. A join can therefore see a bound attribute reached on a later
pass around a cycle (#2811).
Every search may take as many steps as `--max-steps` allows, however many the
frames above have spent, and counts dispatches across all its rounds. The
step limit in 𝕄 counts depth. Where the search runs out of steps, nobody
knows whether `n` is void, and a branch made
without knowing it may answer ⊥, so the run writes `starved` and stops, as
`deeper` does, even if nobody reads `p`. The record names the term the search
started from, as `starved 17  # 𝕄(𝑛·1·1.p)`. So an object with an endless φ
stops a join where the other side leaves void what that φ may bind. Only behind
a name `barren` marked, whose normalization failed, does the walk give up in
silence, or an argument nobody reads would stop the run (#2752). A fork
retains the voids the search found and marks its λ binding when the search
encountered a cycle or exhausted its steps behind a barren name (#2809).
Applying a known void or reading a sibling still works. If the caller supplies
an undeclared argument to the marked branch, the run stops and records
`incomplete q  # void search for argument n` in the minutes and
`<incomplete fork="q" argument="n"/>` in the XML protocol.
A name `shelved` marked, since the rounds of a join ran out, may well have a
normal form, so there the walk writes `starved` as anywhere else. A walk whose
steps ran out keeps nothing of the terms it was still inside, so another
attribute never takes such an answer for a real one. `attached`
looks for `n` behind the φ of `p` too, and the same check holds for a void of a
side itself and an attribute the other side has only through its φ. Where the
walk meets a fork a join fabricated, it goes into both sides that fork asks, so
`p` may come to several formations. `asked` tells such a fork by what `forked`
builds and not by the entry firing now: a formation holding a λ and binding a
name ending with 🌵 to that name taken off its ρ with an attribute on top, as
`a🌵 ↦ ξ.ρ.a🌵.p`. So it sees a fork any entry of the table made, whatever
names `otherwise` gives its parts, and takes no object without such a binding
for one. It leaves alone a fork whose voids are filled, such as the `if` of a
fabricated bool, since following both of its arguments would unroll every loop.
Where one side alone comes to a formation leaving `n` void and to another one
binding it, `forked` answers `Torn`, and the firing writes `diverged`. An atom
under `p` still hides an `n`, and so does a path through one or through a void
nobody has filled, since only a firing or a call tells what they come to
(#2794). An attribute the atom binds is read with no firing, as `dot` of 𝕄 does.
The firing then throws `Diverged`, which the
firing rethrows as `Stuck`, so `--partial` parks it and the firings around
it write `stuck` as for a λ function no entry answers. A side or an operand
whose morph throws fails the firing with what it threw, so a run never
splits and prints one result (#1996), unless an entry that joins meets a
firing stuck on a symbol there, which ends that side alone, as said above.
It does so under `--partial` too: `morphing` of `Morph.hs` runs the operand
through `morph'` and parks nothing, so no later block runs on a term that
was never morphed, and `--partial` parks the firing as a whole (#2014).

A `defer` line, `𝑛3: 𝑛1` (`Deferred` of `Lambdas.hs`, `deferred` of
`Evaluate.hs`, #1933), looks at a copy, a formation with no λ, no void and
code in φ, whatever its φ reads: it reduces every argument other than φ and ρ
with no entry of the file, an attribute void in the object the facts lead the
copy back to (`voided` of `Morph.hs`), never a method, so a copy costs its
arguments and not its size; a copy no fact leads anywhere gets every binding
reduced (#2379). The reduction writes nothing but the `shared` record of a
name it gives an argument, at the depth of the firing, since the name stays in
the store and a later line may use it (`sharing` of `Evaluate.hs`, #2571).
Once one comes to `⟦ λ ⤍ 𝜎k ⟧` it binds a
fresh symbol and writes `deferred …` (`EvDeferred`), naming the call the copy
stands for by the path of the world the facts lead it back to (`declared` and
`called` of `Morph.hs`), the way the record of 0.0.153 did (#1892); any other
term is bound as it is. So is, under `--acyclic`, a copy whose φ comes to a
formation holding a λ that repeats one the run is inside, such as the copy
`down( i ↦ 𝜎2 )` the fork in the φ of `down` holds as a side (`recursive` of
`Evaluate.hs`): it is a round of a recursion, which the cut of `--acyclic`
ends as `looped`, and a symbol standing for the call would hide it from that
cut (#2206). Before the line is
written, `argued` of `Morph.hs` works out every argument of the call that
is no bare symbol: it morphs the argument in the copy, at a site such as
`𝑛2.index`, fires what that comes to through 𝔼 the way an `evaluate` line
does, and writes every step to the protocol, so the markup names the argument
by the object an application made of it, such as `𝑛·77·3`. An argument whose
morph or firing gets stuck, is cut or runs out of steps gets the firing stuck
at once, as an operand does (#2014), but for a firing stuck on a symbol in
an entry that joins, which binds the meta of the `defer` line to ⊥.

An entry answers, it never computes: the answer carries a symbol `𝜎` standing
for a value nobody worked out, minted fresh per firing and counted by `_minted`
of `ReduceContext`. The count is an `IORef`, as the tally of `--max-firings`
is, since a parked frame hands back the state it started from, and a count kept
there would hand out again the symbols its protocol records already spell
(#1738). `started` of `CLI/Helpers.hs` sets it past the symbols the program
carries. For an answer template, `minted` of `Lambdas.hs` checks the entire
batch against the remaining `Supply` before adding any offsets. Only the
initial supply stands for zero. Each `SymbolId` is positive. If even one slot
would exceed the largest `Int`, the firing reports `Exhausted`. The counter,
protocol and memo receive the new symbols only after all slots are bound
and the answer is built (#2774). Dataizing a symbol answers a fixed 42, so a
`𝛿` always holds data. A λ name no entry answers gets stuck, and so does a λ naming
a symbol, since nothing answers that either; that is what `--partial`
parks on. A dispatch off a formation whose λ is a symbol, such as
`⟦ λ ⤍ 𝜎1 ⟧.foo`, fires nothing: an attribute of an object nobody knows is
another object nobody knows, so `morph''` of `Morph.hs` answers it with a
fresh symbol before any rule and writes `opaque 𝜎2:λ ≔ 𝜎1:λ.foo`
(`EvOpaqued`), and the markup `<opaque symbol="𝜎2" of="𝜎1.foo"/>`, the way
`fed` does for an argument (#2479). The protocol records a λ name no entry
answers as `unanswered L_none` (`EvStuck`) and a firing of a λ naming a
symbol as `opaque 𝜎1` (`EvOpaque`, `<opaque symbol="𝜎1">` in the
markup), since no entry of the file may answer a symbol, and both comment
with the whole term the judgment worked on, as `𝕄(𝜎1:λ)`: `premised` of
`Morph.hs` hands it to the firing in `_working` of `ReduceContext` (#2404). What
fired is written as a tree by `--protocol` and `--minutes`
(`Evaluation` and `Protocol` in `Deps.hs`), which spells the three judgments
the way the calculus does: `𝕄(…)` or `𝔻(…)` opens the run, `𝔼(…)` names a
firing and `𝔻(𝜎1)` is the datum manufactured for a symbol. Every comment of a
line is a judgment applied to a term — the intent the value beside it came
from: the judgment that asked for a firing and the site it was fired at
(`_site` of `ReduceContext`), and the one that reduced an operand and the term
it was reduced from. A comment naming a meta of an entry alone, such as `𝑛`,
`stay(𝑛1)` or `𝔼(𝑛3)`, writes after it the λ name of the firing it belongs to,
as `𝔼(𝑛3 of L_fork)` (`_lambdas` of `Protocol`, #2402), since the heading of
that firing may stand far above. The option picks the format, whatever the
file is named: `--protocol` gets markup (`Nesting` and `draftEvalXml`) and
`--minutes` the indented text, and one run given both writes both files
(`withEvalFunc'` of `CLI/Helpers.hs`, #2335). Both carry the same facts and
both stream, so a run that fails still leaves a complete file; the markup
references a value by the symbol it denotes and spells it `𝜎1` as everywhere
else, where the text names a line by counting. Given `--profile`, which needs
`--minutes`, the text closes the last line of every record but the header with
a comment, as `# +3 ms, at 512 ms, depth 4, firings 80, heap 9.8 MB, peak 14.1
MB`: the time since the record above and since the start, the depth of the
record, the firings so far, and the live heap and peak memory of `getRTSStats`
(`Profile` and `stamped` of `Deps.hs`, issue #2434).

Given `--terse`, which needs `--minutes` and refuses `--profile`, `draftTerse`
of `Terse.hs` writes the text instead (#2648): no header, no totals and one line
per symbol a record introduces (`EvMinted`, `EvSymbolized`, `EvJoined`,
`EvLooped` with an answer, `EvDeferred`, `EvFed` and `EvOpaqued`), as
`𝜎4 ≔ L_times(𝜎2, 𝜎3)`. A fresh symbol only the pairs of an `EvRenamed` hold,
such as one standing for a symbol of `symbolize`, repeats the line of the
symbol it was renamed from. Symbols are numbered from one in the order they
appear, those of the program too, which no line defines. `distilled` spells back
the names `EvShared` gave and prints a term whose φ chain ends in a symbol or a
datum as that value. A record of a join carries the value of its condition
beside its spelling for these lines alone. What a line looks like is up to
a `Dialect`: `plainly` writes text, and `tersely` of `LaTeX.hs`, which
`--output=latex` picks, writes one `equation`, or `equation*` given
`--nonumber`, holding a `split`, not `phiquation`, since the protocol is no
𝜑-expression and its brackets, commas and colons must not be highlighted as
such; only a 𝜑-term inside a line goes through `\phiq`. There the name of a λ
function is kept as it is, as the text keeps it, with each `_` escaped as
`\char95{}`: `L_number_times` is written as
`\texttt{L\char95{}number\char95{}times}`. A cut is written as
`\phinoLooped{…}` and a deferred call as
`\phinoDeferred{…}`, and a `\providecommand` before the `equation` defines each
unless the document did.
Where the locator points at a call of an object of the world, read off the
`EvHeader` record by `invoked`, the first line is that call, as
`power(𝜎1, 𝜎2):`, and its arguments take the first numbers (#2659): the φ the
call stands in, the attributes taken off it and its ρ are dropped. LaTeX puts it
above the others with `\MoveEqLeft`. A path, a literal or a call whose head is
no path off `Φ` gets no such line.

The markup alone closes with `<statistics>` (`Statistics`, `tallied` and
`endEvalXml` of `Deps.hs`, #2638), counted from the records as they arrive.
Two of them, `EvDispatched` and `EvParented`, write nothing in either format
and exist to be counted: `normalized` of `Morph.hs` makes one for every
dispatch `dot` resolved and one for every void ρ `copy` filled, telling both
from the redex and its result, so both engines count alike.

An application writes a line too, `𝑛·1·1 ≔ …` (`EvApplied`, #1745). A `Step`
answers the term it made and the pairs of redex and result it replaced, and
`rewrite'` hands every pair to `_saveMade` of `RewriteContext`. `normalized` of
`Morph.hs` writes a line for an application that became a formation other than
its head, which of the built-in rules only `copy` does, other than one filling
ρ, which a dispatch makes, with the judgment and the site, spelling the call as
the head, named by `nameIn` of `Builder.hs`, applied to its argument. Where
the facts hold one source for the head and following them back spells the
same call with its arguments in another order, the order they were applied
in, that spelling is the head instead, since `pathOf` rebuilds a copy in
the order of the bindings of the object it copies and a call no line made
holds its ⊥ bare (`calling` and `permuted` of `Morph.hs`, #2710); the
`rewrite` command saves nothing (`dontSaveMade`). One normalization copies one
call once: `normalized` keeps every copy it made by the call, and a place
holding the same call again writes `recalled 𝑛·0·1 ⇒ 𝑛·0·2` (`EvRecalled`), the
call and its copy, instead of copying it again (#2343). The line names the call,
and the line right after it, `𝑛·1·2 ≔ ⟦ … ⟧`, names the object the call made,
abridged as any formation is, each by a name of its own counted with `built` and
`answer` of the innermost open firing, which both writers keep as a stack every
record prunes by its depth (`tier`), and from then on `lettered` writes each
by its name wherever a later line holds it whole (#2165). The markup writes the
object as a `<formed>` record with that name right after the `<applied>` one
(`made` of `draftEvalXml`), so both formats count the same names.
Either line goes through `letteredInside`, which names the head and each
argument of a call, or each binding of an object, and never the term as a
whole, so an application made again is spelled out again, and so is the object
it made (#1756). Both writers name the formation an answer binds
the same way (`namedFormation`), even when a line named it before, unless it
holds λ or Δ, so the box step after a firing writes `boxed 𝑛·0·2 ≔ 𝑛·1·2.φ`
with the meta of the answer rather than the whole answer again (#2151, #2158).
The markup writes the head in `of` and the argument by name in an element named
after the kind of its value, `<symbol>`, `<datum>`, `<meta>`, `<ref>` for a
path or an empty `<bottom>` for ⊥ (`attributed` of `draftEvalXml`), and so does
every binding of `<formed>` and `<with>` (#1961). Under `--inside` the
universe is normalized before the heading, so `aimed` of `CLI/Helpers.hs`
holds those records back and writes them after it. Before the heading, `aimed`
writes `EvHeader`, which `headerOf` builds: the phino that wrote the protocol,
the time, the command, the size of the world, the λ functions, the locator and
the term it points at. The text writes it as `# …` lines and an empty line, and
the markup as elements of `<protocol>`, leaving the term out (#2163).

The markup is read by programs and never writes a term (#1924): every value is
a symbol, a datum, a meta, a path off `Φ`, `ξ`, `ρ` or a meta, a name, or `⊥`.
`leaf` of `draftEvalXml` names any other term before the record that holds it
and by that name from then on: an application by an `<applied>` record with no
`by` and `at`, a formation by a `<formed>` one, and anything else by an
expression meta, `𝑒1`, which nothing defines. The first two are named
`𝑒·1·1` (`recorded`), counted per firing apart from the `𝑛` of the steps, so
the markup and the text of one run give every step the same `𝑛` (#2152). A
`<formed>` record names in `of` the object of the world the formation copies
and holds only the voids it fills (`copied`). An application only fills voids,
so a formation binding an attribute to another term than the object does is no
copy of it and is spelled out in full with no `of`, even one a line such as
`symbolize` made of a real copy (#2679). The world is the normalized universe,
which `universed` of `Morph.hs` hands to the writers as `EvWorld` and the text
writer ignores.
When a fact first gives a step number to an object already spelled out as
an expression, `testified` writes the new number in `meta` and the expression
name in `of`. Later records and recalls use the number. A fact takes no new
number for a step, for `Φ` or for a plain formation already named by a
binding (#2746). For this the markup keeps in `_inscribed` the first name a
line gave to a plain formation or to a term ending in a symbol. It keeps the
name by the term, so a formation equal to an object of the world has one too.
Only a fact about a plain formation writes that name, and any other record
writes the `𝑒` name or the path, as before. But `echoed` takes every term kept
there for an old one and writes no `<normalized>` for it, as the text writes no
line, or the numbers of the two would part (#2748). An `EvHeld` record drops
such a name together with those of `_objects`.

A ⊥ a void came to is named too (#2686). Where `null` fires, `shading` of
`normalized` writes `emptied 𝑛·0·4 ≔ 𝑛·0·2.cant( x ↦ 0D-:Δ )  # ⊥`
(`EvEmptied`), and the markup `<emptied meta="𝑛·0·4" of="𝑛·0·2" attr="cant">`,
with the arguments `dc` is about to drop. A named ⊥ applied to an argument
later, as `fail` handed over and called as `ξ.fail( x ↦ … )`, comes to a ⊥ with
a name of its own, so `vacated` of `Voids.hs` names that call too and the run
writes `emptied 𝑛·0·7 ≔ 𝑛·0·4( x ↦ 03-:Δ )  # ⊥`, with no `attr` in the markup
(#2690). The term stays as it is, since every ⊥ is the same term. From there on
`normalized` runs every step over a shadow of the term as well, where a name of
`Voids.hs`, such as `n·⊥4`, stands in place of the ⊥, so it knows which ⊥ ended
up where. `holders` reads off the shadow every call and formation holding such
a name, and `EvHeld`, which writes nothing, hands them to the writers, which
print the name wherever they print that call or formation (`versioned` of
`Deps.hs`). `inheriting` of `Morph.hs` carries the name on when 𝕄 replaces the
head of a call, and `unveiled` does so when a firing reads an operand, since 𝔼
reads it off the formation fired without its λ, which is another term (#2689).
`inherited` of `Morph.hs` does so for the answer `adopted` renames, giving
every ⊥ of the new answer the name the kept one holds at the same place, but
only where both calls hold the same named ⊥ at the same places, since the
memo takes every ⊥ for the same term and the later call may have got its own
from another void (#2699).
A line of `symbolize`, a line of `cast`, a line of `rewrite` and a join make
a new term, which holds no name either. For `symbolize`, `cast` and a join,
`overlaid` of `Voids.hs` walks it beside the terms it was made of (for a cast,
the term whose shape it took) and gives every ⊥ the name they hold at the same
place, and none where they disagree (#2695, #2698). Both walks start
only where `novel` finds a ⊥ in a part none of those terms holds at the same
place, since most terms these lines make hold none. A rule may move a ⊥ into
the place of another and make a term equal to the one it read, so neither a
place nor an equal term says anything after a `rewrite` line (#2709).
`rewritten` of `Lambdas.hs` hands back with the term a `Trace` of every part a
rule fired at, an equal result too, or none where no rule fired, which keeps
every name. Where the new term holds a ⊥, `retracing` of `Morph.hs` takes the
shadow of the term read and `retraced` walks it beside the term down to every
part a rule fired at, keeping the shadow of every part nothing fired in. There
a rule that cannot tell a name from a ⊥ runs again over the shadow: it spells
no ⊥ and no meta twice in its pattern and has no `when`, `having` or `where`,
which may fail on a name or spend a number of `random-tau`. The second run
matches a copy of the shadow listing the bindings of every formation in the
order of the term (`goOrdered`), since a meta such as `𝜏1` would pick another
binding in another order, and takes only its first match, and only where that
match picks the same attributes the first run did, since searching further
costs some n^k matches over n bindings and k such metas. Any other rule, or
one whose first match picks other attributes or makes another term, is built
again with every meta its
pattern binds bound to the shadow of its value, where the redex, the part the
rule matched, holds that value only with one shadow, and to the bare value
otherwise. The walk and the redex pair the bindings of a formation with those
of its shadow by attribute, never by place. A meta a `where` function
computes, such as one `contextualize` binds to ⊥, takes nothing out of the
redex and goes in bare too. So a ⊥ the rule wrote stays bare and so do two ⊥
it swapped. The store then takes the names of the whole new shadow. A `stay`
line, which only drops a ρ, runs `stayed` again over the shadow where `novel`
finds a new part (`rewriting` of `Morph.hs`), and where that makes another term
than the line made, the term joins the store as a term made with no shadow
does.
The call `argued` works out for a loop cut or a `defer` line is a new term too,
since an argument such as `f` may differ from every call the run made:
`vouched` of `Morph.hs` gives an argument that came to ⊥ the name the formation
cut or deferred, as the run made it, holds under the same attribute, if any
(#2694).
The store keys every name by a term, and two equal terms may hold ⊥ of two
voids, so it only ever weakens what it knows of a term (#2706): a second
shape of the same term keeps the names both agree on and leaves bare every ⊥
they name apart (`meet` of `Voids.hs`), and the writers then drop every line
naming a term that holds it. A term made with no shadow, such as the answer
of an entry, a kept answer a firing recalls or renames, or a ⊥ written in
the program, joins the store holding bare every ⊥ outside the terms it was
made of (`faceless`, `doubtful` and `seeded`), so an equal term never takes
names it does not hold. One void, the same attribute of an equal object,
keeps one name for the whole run, and the first line that prints it writes
its `emptied` record. The object is the whole one, before `dot` took an
attribute off it, and it keeps every named ⊥ it holds, so two copies filled
from two voids stay apart (#2750). Nothing in the term tells a whole object from
an equal one that lost an attribute, so the shadow does (#2759): `marked` of
`Voids.hs` runs 𝒞 again for every dispatch `dot` resolved, over the object
without the attribute but with one more binding, such as `n·∅ ↦ n·∅3`. Every ξ
the body handed on then leads to an object holding that mark, and `Marks`, made
anew for each normalization, knows the whole object the mark stands for. Only a
dispatch `shedding` tells of leaves one: the body holds a ξ and the object has
a void. An object already marked keeps its mark, so an object that lost two
attributes is still known by its first shape. `owned` reads the mark at a void
and `restored` puts the lost attributes back, unless the object bound something
else since, as when a step reduced its inside or filled a void of it: then the
void stays bare. An object with no mark is the very one its void is read off, so
nothing is ever guessed from two equal terms. `bottomed`, `unmarked` and
`holders` drop the marks, so no name, record or store holds one.
Marks live as long as their normalization. What an object handed over later was
before is lost, as where an entry answers what is left of one or `--cheat`
postpones an argument holding it. So `discarded` of `Morph.hs` files every
marked object the final shadow holds, and every one in an argument that got a
name (`swapped`), in `_shed` of the store (`shed`). An object standing only in a
ρ that `stay` or `skip` is about to drop (`parented`) isn't filed, since nobody
can read it any more.
The store files an object by the attributes it binds and nothing else, with the
voids it had, leaving out the mark, its λ, which a firing drops, and its Δ, which
a `symbolize` line turns into a λ. From then on, a void of any object binding
the same attributes stays bare (`handed`), unless the object has a void the
filed one had filled, since a filled void never opens again. What makes a
new object of a filed one, such as a line of an entry, a join, a renamed answer
of the memo or a later step, may change what an attribute binds but not which
attributes there are, so none of them has to file anything. The price is that a
whole object binding the attributes of a filed one gets no name, whatever they
are bound to.
Two places file an object that no mark would tell of. `dot` spells an object
equal to one of the world by its path, as `Φ.g`, so the term doesn't show it any
more: `doored` files it at once where its attributes are what some dispatch of
the same normalization left. And a rule of a `rewrite` line may build an object
with other attributes: `rebuilt` of `Lambdas.hs` builds every formation the rule
spells in its result and in the arguments of its `where`, and `remade` keeps
those that aren't covered by a formation of the pattern.
Most normalizations read no void, so the shadow is a `Shade`, which a step only
composes and never runs until a void is read. It runs at the end, or where an
argument is postponed, only if the term may hold what is left of an object: a
formation binding the attributes some dispatch left (`surviving`). It starts at
the first dispatch that leaves a mark, and a `Shade` that has read a void is a
live one, whose names the writers are told.
A rule that swaps two ⊥ into a term equal to the one it read leaves bare the ⊥
of both terms, wherever they stand (#2709).
`revived` finds the shadow of a term by walking it down through the bindings
of every formation, so a ⊥ of the program gets the mark of no name wherever it
stands, as in `l ↦ Φ.pair( v ↦ ξ.d, w ↦ ⊥ )`. It must get the mark before
`ξ.d` is known, since the call may then equal one that holds the ⊥ of a void
(#2719). `universed` files every ⊥ of the program before it normalizes the
world, since `revived` marks nothing while the store is empty.
The ⊥ of the normalized world are marked once, by `imprinted`:
`revived` takes the shadow of every part of the world from there, and
`vacated` and `unprinted`, which lists the `holders` of a shadow outside the
world, never enter such a part, since the store holds it bare from the start.
Without that, every normalization would walk every ⊥ of the world.
They remember the parts met during the run too, since every step hands them the
whole shadow again: `unprinted` those it has told of (`_filed`), and `vacated`
those it left as they were (`_settled`). The two tables are apart, and
`vacated` reads its own only where no void was read, since a part told of
before may still hold the redex of a later step.
A part is filed only once the writers know all the store knows of it, but some
work drops its records and still uses the store: the reduction a `defer` line
makes and `salvaged`. Such work gets its context from `silenced` of `Morph.hs`,
the one way to drop records during a run, which hands it the store as `silent`.
Once `kept` learned anything there, `_stale` tells the next `unprinted` that is
not silent to forget `_filed`. A name first read in silence stays in `_veiled`
until the run reads the void directly or opens a cached argument that carries
its ⊥. A silent force keeps the shadow of its result under the argument's name.
At the first visible use, `forced` writes the surviving voids in their original
order before the result refers to them, and `_filed` is forgotten again.
A discarded read or an unused argument contributes no record. Restoring
`_filed` after the silent work is not enough, since that work may also take a
name away from a term told of before. The table `_settled` needs none of this,
since what it keeps depends on the term alone.
Under `--cheat` the shadow has to follow the term where `postponing` gives an
argument a name, or the two become different terms and the store learns nothing
of the ⊥ beside that argument. So `shading` first runs a step over the shadow,
which files every ⊥ held inside the argument, and only then `lazily` names the
argument, and `dubbed` of `Voids.hs` puts the name into the shadow, only where
the argument there is the very term that got the name. Where a name is opened,
in place of the head of a call or a dispatch or by `spelledBy` in `finished`,
the shadow takes the shadow of the term it stands for, by `revealed`, and never
the bare term (#2719). It does so even where it holds no ⊥ any more, or it
stays on the name for good and no later step fits it.
A ⊥ made by another rule, such as `stop`, is followed the same way under one
name with no number and printed bare, so an equal call never keeps the name of
an older ⊥, and neither does a ⊥ that a formation holds with no name
(`revived`). So is the ⊥ of two equal calls of one term that got theirs from
two voids, and a ⊥ standing alone, such as in `𝔻(⊥)`.

A join tells which empty void raised the ⊥ it takes for a symbol, or the ⊥
a whole side is under `guarded` (#2696). The name of a whole side comes from
the run that brought the side down, never from a search of the formation fired
(#2731). Where `normalized` of `Morph.hs` comes to ⊥, it answers the name its
shadow came to beside the term, and `_raiser` of `State` carries that name out
of 𝕄. So a side reading its argument as `ξ.z`, through a chain of attributes or
through a call names the same void as one holding the ⊥ itself. Where a premise
of 𝕄 came to ⊥ and the rule goes on with `⊥.a` or `⊥( ρ ↦ … )`, the name stays
(`dead` of `onward`). In `Evaluate.hs`, `hold` binds a meta to a term and files
the name of its ⊥ in `_raisers`, which belongs to one firing, and a line
reading a meta starts from the name filed for it (`blaming`). So `morph`,
`undress`, `stay`, `evaluate`, `rewrite`, `symbolize`, `defer` and `cast` hand
on the name of a ⊥ they leave as it is. There is no name where a line got stuck
on a symbol and bound its meta to ⊥, where a rule of a `rewrite` line fired,
even one that made the same ⊥, and where a firing answered the ⊥.
`culprit` of `Morph.hs` takes the shadow of every side that isn't ⊥ as a whole,
and `blamed` of `Voids.hs` walks both side by side. Where every ⊥ facing
something other than ⊥ holds one name, the record writes it as for a
terminator, as `# where 𝜎3 is ⊥ raised by 𝑛·0·4` and `raised="𝑛·0·4"`. Two
names, or a ⊥ with none, give none. The record knows no more than the store
does: the store leaves bare a ⊥ two equal terms got from two voids, a ⊥ an
answer holds beside an equal copy (#2706), a ⊥ a `rewrite` line put in the
place of another one (#2709) and a ⊥ the program writes (#2719), so the record
names none of them, while a wrong name in the store would be a wrong name in
the record too. A firing the memo renames drops such a name, since the ⊥ of its
kin may come from another void. A writer prints only a name its protocol
defined, since a side may hold the ⊥ of a void the run read in silence alone,
which has no `emptied` line (`founded` of `Deps.hs`).

### Cheating

By default normalization does what the rules say, step by step, so a run
printed with `--sequence` or as LaTeX shows every step the rules prescribe.
Given `--cheat`, the `rewrite`, `morph` and `dataize` commands let it take
shortcuts no rule spells (`cheat` of `Engine.hs`, `cheating` and `cheated` of
`Rewriter.hs`, `_cheat` of `RuleContext`). The first one drops a ρ a
step applies to a term already ending with one, so `dot` makes
`𝑒1(ρ ↦ 𝑒2)` and not `𝑒1(ρ ↦ 𝑒2)(ρ ↦ 𝑒3)`, since the inner ρ always wins
through `copy`, `stay` or `skip`. Without it a body such as `Φ.outer(ρ ↦ X)`
taken out of a fabricated formation gains a ρ holding that formation every
time, and the tree doubles per `dot` (#2415). It drops a ρ applied to a
dispatch or a call of one too, as `Φ.r( ρ ↦ 𝑒 )` or
`Φ.num( φ ↦ 𝑒1 )( ρ ↦ 𝑒2 )`, since the dispatch already holds the ρ `dot`
gave it. Without it, an attribute read directly and through a sibling makes
two copies of one call that differ only in that dead ρ, and the memo of
firings fires the call once per path (#2593). It drops a ρ applied to a
formation that binds ρ already, wherever the binding stands, as `stay` would
one step later, and keeps one applied to a formation leaving ρ void, which
`copy` fills (#2630). It works on what a step built, in `interpreted` and
`direct` alike, so both engines cheat the same.

The second one, taken by `morph` and `dataize` alone, postpones an argument
the φ of the object called never reads, such as `left` of
`pick(left, right) ↦ ⟦ φ ↦ right ⟧` (#2644). After every step `postponing` of
`Morph.hs` looks for such arguments along the spine of the term and gives each
one still a dispatch off a formation a name of `Sides.hs` (`postponed`), so
the run writes `shared 𝑛·1 ≔ ⟦ … ⟧.a320` and never works it out unless asked.
Such a name is `late`: it stands for a term that is no normal form yet.
`forced` normalizes that term once, where 𝕄 opens the name or something is
dispatched off it, and keeps what it came to (`ripe`). `primed` forces every
late name a formation holding a λ holds, and `morphing` those of an operand,
so the memo and the cut compare the terms they always did, and a join opens the
late names inside its sides on its own.
`finished` normalizes what is printed. An argument the φ does read is
normalized at once, as the rules say: postponing it too made the lowering of
EO fire some 10% more, since the memo met terms spelled by other names. An
argument already dotted is left alone, since the facts of its copy are kept
for one normalization only. The world is never postponed (`eager`).
One call of `postponing` walks every distinct part once, so a value a call uses
twice at every level costs its parts and not its tree, and it hands back a part
it changed nothing under as the very term it was (#2726).

An application of `Φ` or `ξ`, such as `Φ(ρ ↦ 𝑒)`, is a term like any other:
the parser and the XMIR reader accept it and the builder keeps it
(#2417, #2418).

### Dependency inversion for circular imports

`Deps.hs` exists solely to break the cycle
`Dataize -> Functions -> Rewriter -> Dataize` via the `BuildTermFunc`
type alias.

### Morphing, dataization and evaluation

IMPORTANT: 𝕄 and 𝔻 work only with normal forms. Any other term handed to
them is broken input and must be refused, never normalized first: `vetted` of
`Morph.hs` throws `Abnormal` from the wrappers `morph` and `dataize` when the
term at the locator fails the normal-form test of the engine, such as
`⟦ a ↦ ⟦ x ↦ ∅ ⟧( x ↦ ⟦⟧ ) ⟧`, whose call can still be copied (#2343).
In the same way, a meta `𝑛` of an entry of `--symbolic`, such as `𝑛2`, may
hold only a normal form: `bind` of `Evaluate.hs` refuses to bind one to any
other term, such as what a `rewrite` line made that `dot` would still take.

One module per judgment: `Morph.hs` implements the formal Morphing (M)
function, `Dataize.hs` the Dataization (D) one and `Evaluate.hs` the
Evaluation (E) one, with named rules: PRIM, NMZ, LAMBDA, PHI (morphing) and
DELTA, BOX, NORM (dataization). `Morph.hs` also holds what all three judgments
share — the context, the step budget, the signals and the premise plumbing —
so `Dataize.hs` and `Evaluate.hs` import it and nothing points back. Nothing
but two edges, each injected into the context rather than imported, the way
`Deps.hs` injects `_buildTerm`: an atom asking phino to reduce an operand of
its own is a whole run of D, so it goes in as `_reduce` (a `ReductionFunc`),
and E is reached as `_evaluate` (an `EvaluationFunc`, what an `evaluate`
premise fires and what answers a normal form).
All configuration is threaded through
`ReduceContext` and `RewriteContext` records — no global state. Each
function has a top-level wrapper that locates the subterm and starts the
chain (`morph`, `dataize`) and a recursive worker the rules drive
(`morph'`, `dataize'`); the `morph` and `dataize` commands enter through
the wrappers.

The step budget `--max-steps` is what ends that recursion, and the only thing
that does unless `morph` or `dataize` is given `--acyclic`: the option
has every 𝕄 and every 𝔻 frame remember the formations its ancestors have
entered (`severing` and `enter` in `Morph.hs`, one store for both judgments,
since only `box` and `fire` of 𝔻, `ml` and `mphi` of 𝕄 and an `evaluate`
line, `fired` of `Morph.hs`, enter one, and the line spends a step of
`deeper` as a frame does, #1882) and park the site the moment a frame is
about to enter one of them again (`echoed`), the way `--partial` parks a λ that
cannot fire. Where `box` of 𝔻 or an `evaluate` line is about to enter a
formation binding φ and holding no λ, `sever` answers it with a fresh symbol,
and the run goes on (#2226). Where 𝔻 or an `evaluate` line is about to enter a
formation holding a λ, such as a copy of an atom whose operand dataizes the
call again, or the φ of a formation a join fabricated, `sever` answers it the
same way (#2272, #2275, #2278). Where 𝕄 is about to dispatch off a formation
holding a λ, or off one binding φ and holding no λ, which `mphi` takes the
attribute off through its φ the way `box` of 𝔻 goes into it (#2422), and the
formation repeats one above, `sever` answers the whole dispatch with a fresh
symbol and names it after the call the facts trace with the attribute on top,
as `looped 𝜎1 ≔ 𝑛·2·1.q`, leaving the
arguments as they are, since working them out runs into the same loop again
(#2307). The cut is
named only by the facts the run wrote down (#2287): in every run, each
dispatch normalization turns into a copy of an object of the world, every
application of a copy it knows, and every firing of one, writes `remembered
𝑛·0·1 ≡ Φ.p` (`EvRemembered`, `noted` of `Morph.hs`), keeping the pair in
`_facts` of `ReduceContext`, a mapping of a term to the term it came from.
The answer a firing came to is a fact too, `remembered 𝑛·1·5 ≡ 𝑛·0·3`, the
answer and the formation fired. `traced` of
`Morph.hs` looks for a fact whose term holds the formation cut, never the one
it repeats, whose call may take another receiver (#2574), follows the facts
back to a path or a call of `Φ`, and writes one
`recalled 𝑛·0·3 ⇒ 𝑛·0·1( x ↦ ⟦⟧ )` (`EvRecalled`, `recited` of `Morph.hs`)
per fact it followed before the cut, so the cut is named after that
call, as `looped 𝜎1 ≔ Φ.cyc( x ↦ 𝑛·0·9 )`. A formation no fact leads to the
world from, such as a fork written in place or a copy of an object whose φ is
void, is named after itself, as `looped 𝜎2 ≔ 𝑛·1·5  # …`, with the attribute
taken off it on top, as `𝑛·1·7.q`, since nothing guesses which object it
stands for (`severed` of `Morph.hs`, issue #2528). The markup names it in
`object` too, after a `<formed>` record spelling it out where no line named
it, so a `<looped>` holding a symbol always holds an `object`, and holds no
`<with>` where the call takes no argument.
`traced` never walks a fact: `noted` files every formation inside the term
of a new fact once, by its bindings without ρ, with the formations holding
it (`Lodgings` of `Morph.hs`), and `traced` climbs from the formation cut to
the terms of facts, the nearest first, so naming a cut costs the same however
many facts and however wide (#2351). It follows no fact twice on one path,
since an answer holding a formation with the bindings of the copy it came
from leads back to that copy, so a circle of facts is left after one lap
(#2353). It climbs through no formation holding a λ, since firing an atom
answers its value and not its bindings, so a copy a fork holds as a side and
no fact leads anywhere is named after itself, never as
`fork( v🌵left ↦ … ).v🌵left` (#2602).
It files formations without ρ, so the methods of two receivers look the
same, and among those as near as each other it takes first a fact whose
term is the formation itself, ρ and all, so a cut of `or` on one receiver
is never named after the `or` of another (#2604).
A dispatch off a copy the facts hold leaves that copy without the attribute
it took, and `normalized` keeps that copy as an alias of the one it came
from (`peeled`), so a copy made of it later is traced back all the same.
A dispatch off a path of the world that comes to a formation binding
neither φ nor λ, such as `Φ.o`, writes no fact, but keeps the formation by
that path for the whole run (`located`, the third store of `Facts`), so a
dispatch off it, as `.f`, is traced to `Φ.o.f` and the copies of `f` are
facts all the same (#2464).
Every `recalled` line repeats both sides of a `remembered` or `memoized`
line above it:
both writers keep the text they wrote for every fact (`_stated` of
`Protocol`, `_attested` of `Nesting`) and recall a fact by that text, though
a later line names the term anew, and `EvaluateSpec.hs` checks it on every
pack.
The text kept for a fact (`Stated` of `Deps.hs`) is the name of the term,
the spelling of the call or answer it came from, and, where that spelling
is a call, the name of its head. When a bottom
inside it loses the name of the void it came from, because an equal term
got the same bottom from another void (#2713), the spelling is dropped
(`statedWithout` of `Deps.hs`), unless it is the name of a formation, as
the answer of a `memoized` line is; a call always loses its spelling,
even where that is only a name, since that name leads to the void the
call was given. The head name
stands, since it leads from one recalled line to the next. At the recalled
line both writers write the argument anew from the names as they then
stand: the minutes print the kept head with the argument by `lettered`,
which spells a composite argument inside by `letteredInside` once its own
name has faded and keeps a name still valid, as a valid `g` beside a faded
`f`, or a newer name of an equal argument, and the markup writes a new
`<applied>` record of the kept head holding the argument as it is then
titled. So a recalled line never repeats a name that belongs to another
void, nor the name of an argument that faded. A name fades when an equal
term meets it, not when a void is emptied. `EvaluateSpec.hs` checks that a
recalled side repeats a fact remembered above exactly, except the exact
remembered and recalled pairs it lists by hand for the few packs with a
faded name, whose whole protocol is compared anyway.
The morphing of an operand of an entry (`morphing` of `Morph.hs`) never cuts
a copy the operand comes to, even one that repeats the formations above it
more often than `--max-loops` lets through, since an entry may only hand it
back and the program take a plain attribute off it, and a symbol in its place
has no attribute to take (#2401). It hands the copy back as it is and writes
`passed 𝑛·1·2 ≔ Φ.down  # repeats 𝑛·1·1` (`EvPassed`, `passing`
of `Morph.hs`), naming the copy anew and after the call the facts trace, as
`looped` does but working out no argument, and the markup as `<passed>`; the
frame that enters the copy cuts it, if anything does. A recursion through a
fork reaches the copy of every round only as a side of the fork, morphed in
a context of its own and gone once the firing answers (#2228), so `morphing`
hands every copy that repeats one above back in `_copies` of `State`, and
the next frame of the 𝔻 chain that fired the entry adds it to the formations
it remembers (`carried` of `Morph.hs`), which `--max-loops` counts.
What "again" means is up to `rounds` of `Chains.hs` (#2645), for any formation
but a fork binding its site. A formation repeats one above it that is equal
to it, and a copy of an object repeats a copy of the same object above it
made at the same place by another call, if that call stands in its own chain
of makers. A place is a path in the program, such as `Q.f.φ^/x`: the body
the term was written in and the way down to it, where `^` goes to the head of
an application, `/x` to its argument and `<` to the target of a dispatch. The
maker is the copy whose body it was written in, so the makers of a copy lead
back, call by call, to the term the run started from. A recursion makes the
next copy at the same place every round, whatever its arguments, while calls
nested by hand stand at places of their own, so nothing compares arguments,
and a call written in the world itself, such as `Φ.f( x ↦ Φ.a2 )`, has no
maker, so a ring of such calls is cut once a copy comes back after a lap.
Copies of one maker count as none, since the forks one join fabricates
inside each other are no rounds, and neither does a copy of a neighbour, a
call that shares an ancestor with this one but isnt one of its makers.
`Chains` keeps the origins of every term, pairs of a maker and a place, and the
`Code` of every copy, the place its object was written at and the attributes
filled since. `Morph.hs` and `Evaluate.hs` tell it what they make: `started`
the term at the locator, `dotted` and `copying` every dispatch and application
normalization resolved, `planted` the answer of a firing, under the λ name of
the entry or, for a formation a join fabricated, that name after `*`, `renamed`
an answer the memo renamed, and `follow` a term another one was turned into,
part by part. A copy with several origins repeats only where every one of them
does. `seed` gives a part a place every time it reaches it but goes inside it
only once per part of the body it came from, since a value a join answered may
hold a part twice at every level, and a place per path took twice the memory
every level, past `--max-memory` and `--max-seconds` (#2702). All this is kept
only under `--acyclic`.
`--max-loops=<n>`
(`_maxLoops` of `ReduceContext`) softens the cut: `enter` cuts a frame only
once more than `n` of the formations above it are equal to its own, or `n` of
them, and at least one, were made at its place. The first call of a recursion
comes from another place, so both count the same rounds, but `0` and `1` are
the same for the places. A
recursion stopping within `n` rounds, such as the `or` inside `abs` of EO
reaching `or` once more, gets through (#1889). A judgment started at a site
opens a block of the protocol, `𝔻(…):` or `𝕄(…):` with the site (`EvStarted`,
written by `opening` of `Morph.hs`), and what it does stands under it, unless
the block it stands in is the same judgment at the same site (`_opened` of
`ReduceContext`). Both writers print a block only once a line stands in it,
merge two sibling blocks of one heading, and drop the comment of a line that
repeats the innermost block; a firing is a block with no heading, so a line in
it keeps its comment. The `box` rule of 𝔻 binds the term it goes on with to a
meta of its own, `boxed 𝑛·1·2 ≔ 𝑛·1·1.φ` (`EvBoxed`, #2134), counted with the
metas of the firing, and the rest of that 𝔻 is sited at that term (`resited` in
`dataize'`, #2144): the morphing that follows is named after the meta, as
`𝕄(𝑛·1·2):`, and opens a block of its own, and a firing or a cut the 𝔻 makes
there names the meta in its comment, as `# 𝔻(𝑛·1·2)`. The markup names the
formation such a step leads to by the path from its receiver, as `𝑛·1·1.φ`, and
never by the number of the step (#2749). The text writer names
the world `EvWorld` hands it `Φ`, as the markup does. The morphing of an answer
is named after the answer (`resited`), as `𝕄(𝑛·1·5):`. The datum `delta` finds
closes a `𝔻` block as `𝛿·1·1 ≔ …` (`EvDelta`), commented with the double
eight bytes hold (`ieee`, the `number` of `<dataized>` in the markup), and the
operand line right after names it. The symbol a `𝔻` comes down to closes the
block the same way, as `𝛿·1·2 ≔ 𝔻(𝜎1:λ)` (`EvManufactured`, #2150), and as
`<manufactured>` in the markup (#1962), counted with the data. The term a `𝕄`
came to closes its block too, as `morphed 𝑛·1·2 ≔ 𝑛·1·1`
(`EvMorphed`, #2153), and as `<morphed>` in the markup (#1984), counted with
the metas of the firing, and both writers name that term by the meta from then
on (`namedFormation`), even when a line named it before, unless it holds λ or
Δ, so the box step after it writes `boxed 𝑛·1·3 ≔ 𝑛·1·2.φ` (#2158). Only the
chain that opened the block writes it: `detached` runs a premise of a rule of 𝕄
through `morph''` told it owns nothing, since it stands in the block of the
rule. A `normalize` premise of a rule, run by `onward` of `Morph.hs`, writes
the term it came to the same way, as `normalized 𝑛·1·5 ≔ …  # 𝑛·1·4.a`
(`EvNormalized`, issue #2362), with the term it came from in the comment and
in `of` of `<normalized>` in the markup, the universe spelled `Φ` (#2366). It
writes nothing where the term is the one it came from, with or without the
arguments the normalization dropped, and nothing where the term is one an
earlier line named, since the line would only repeat that name.
Where the term is a bare symbol applied to an argument other than ρ, such as
`⟦ λ ⤍ 𝜎1 ⟧( k ↦ 01-:Δ )`, the premise normalizes nothing, since `miss`
would make it ⊥, while an object nobody knows fed an argument is another
object nobody knows: it mints a fresh symbol and writes
`fed 𝜎2:λ ≔ 𝜎1:λ( k ↦ 01-:Δ )` (`EvFed`), and the markup `<fed symbol="𝜎2"
of="𝑒·0·1"/>` (#2476).
A firing that answered, made, recalled from the memo or renamed, closes its
block the same way, as `evaluated 𝑛·1·5 ≔ 𝜎1:λ  # 𝑛·0·7` (`EvEvaluated`,
`closed` of `symbol` in `Evaluate.hs`, issue #2406), with the formation fired
in the comment and in `of` of `<evaluated>` in the markup, so a line after the
block is plainly not part of the firing; a firing with no answer writes none.
A cut is a line too,
`looped …` (`EvLooped`), written by `enter` where the refused frame would have
opened, carrying the formation its ancestor entered (#1434). A copy
`severed` answered writes the symbol and the call the copy stands for,
`looped 𝜎1 ≔ Φ.down( i ↦ 𝑛·1·6 )  # …, repeats 𝑛·0·3`, with
every argument worked out by `argued` as for `defer`, and the markup writes
`<looped symbol="𝜎1" … object="Φ.down">` holding a `<with>` (#2226).
An argument `argued` works out may come to a copy that repeats one above
too, which is cut in turn; that inner cut, told by `_reckoning` of
`ReduceContext`, writes the call the facts trace as it is, with no argument
worked out, since working it out runs into the same loop again (#2313).
An argument that comes to a copy of a terminator of any entry of the file, as
`Φ.throw( m ↦ 𝜎1:λ )`, is written as that copy and never fired (#2316), even
where the cut stands outside of every firing (`terminators` of `Lambdas.hs`,
issue #2664).
An argument that comes to a bare symbol is written as that symbol and never
fired either, since it holds nothing left to work out (#2670).
A call ending with attributes over its last application, such as
`Φ.fork( … )( … ).φ`, keeps them on top: `argued` and the markup step over
them (`dispatched` of `Deps.hs`), so the object stays a path of the world,
and the markup writes them as `dispatch="φ"` beside `object` (#2305).
Three records say why a firing gave no answer (#1524): `stuck …` closes a
firing that got stuck, other than a join that could not join, which
`diverged …` or `unripe …` closes, `stall …` stands under one the memo
answered with a kept stall, and `starved …` is written by `deeper` where the
step budget runs out, with the site it stood at rather than its term (#1531).
`exceeded …` (`EvExceeded`) is written by `normalized` of `Morph.hs` where
normalization reaches `--max-cycles`, with the site the same way (#2309).
`oversized …` (`EvOversized`) is written by `measured` of `Morph.hs` where the
term `normalized` starts from, or any step of it, holds more nodes than
`--max-nodes` (`_maxNodes` of `ReduceContext`, off unless given), since a term
may grow until it takes all memory long before any other limit runs out
(#2320). It counts only the term at the locator, never the program around it,
and never the world `universed` normalizes, so attributes the run never
touches cannot push it over the limit (#2324). The count spells a part shared
in memory again every time it appears. Its cached `NodeCount` in `AST.hs`
uses unbounded natural numbers, so even an exponentially shared term cannot
wrap below the limit (#2773). The separate `blown …` (`EvBlown`) is written by
`measured` at the same places where the live bytes of the last collection of
the garbage collector pass `--max-memory` (`_maxMemory` of `ReduceContext`),
read by `getRTSStats`, which both the binary and the specs enable with
`-with-rtsopts=-T` (#2323).
Work that takes no step is watched too (#2563): `watched` of `Watch.hs` runs
one action beside a thread which reads the clock and `getRTSStats` every 50 ms
(#2733). It throws `Overrun` at the action only once a limit has passed and the
action itself has not looked at that gauge (`glanced`, told by `clocked` and
`roomed`) since the tick before. So work made of short steps is still cut by its
own checks, never by chance (#2196), and a join, a line of an entry, the facts
of a cut, a record of a protocol or the places of `Chains` is cut wherever it
stands. `overseen` of `Morph.hs` catches the throw in the innermost frame,
writes `timeout` or `blown` there, and goes on as `clocked` and `measured` do.
The watch throws again every tick until `halted` closes it (`relieved`), so a
handler that swallows a throw cannot switch it off, and one cut still writes one
record.

A command is watched in stretches, one after another and never one inside
another: the reading of every input, the normalization of `--inside`, the header
with the heading, the run, the finishing of its residue and the printing.
`watched` kills its thread before it returns, and `supervised` of `Morph.hs`
catches `Overrun` around it, so nothing is ever thrown between two stretches,
whatever ended the first one. What a stretch failed with is turned into a
residue only outside of it: `parked` answers where the run stood, and `salvaged`
finishes the term there in a stretch of its own, which writes no record. A limit
that cuts the finishing leaves the term as it was, with its names spelled back,
which no watch looks at: `spelled` makes at most one node per distinct part of a
term already in memory. An operand 𝔻 brings down inside a run (`reduction`)
starts no stretch and finishes no residue, since the run goes on and nobody
reads that residue.

`Overrun` is an asynchronous exception, and a condition of a rule never takes
such one for "not met": `attempted` of `Rule.hs` throws it on with `throwTo`,
since a plain `throwIO` inside `unsafePerformIO` would stay in the thunk
forever. Before it throws for the memory, the watch collects garbage and looks
again. The heap is known only as of the last collection, so a run cut by
`--max-memory` may stop at another place every time. A loop that allocates
nothing cannot be stopped.

`morph` and `dataize` read their inputs under the same limits and by the same
clock, which starts before the first of them is read (#2745). `bounded` of
`CLI/Helpers.hs` gives each its own stretch of a watch: the table of
`--symbolic`, the program, from a file or stdin, in either format, and the term
of `--inside`. There is no term to print yet, so a cut there fails the command
even under `--partial`, and the program is read before a protocol is opened, so
the cut leaves the files of `--minutes` and `--protocol` as they were. `loaded`
works out the `Facts` of the program before its stretch ends, since a parser
hands back thunks, and keeps the source packed, as the parser reads a `Text`,
since a `String` takes some 24 bytes a character. Nothing that reads an input
may catch `SomeException`: it would take the throw of the watch for a broken
input. The other options, such as `--locator`, are parsed with no watch, since
the system bounds their length. On Windows a run waiting for stdin may be cut
only once some input arrives.

A limit may pass even before the first step, in a large program, so `embarked`
of `CLI/Helpers.hs` runs the header, the heading and `started`, and answers a
cut there with the site as it was given under `--partial`. A cut in the term of
`--inside` is thrown there again by `aimed`, which holds its record back and has
`halted` write it after the heading.

A cut must never leave half a record, so a writer of a protocol is a
`DraftEvalFunc`: it spells the whole record first, which a cut may stop, and
answers the action that writes it and keeps the new state, which `committed`
runs masked, after the drafts of both protocols are ready. In the same way
`printed` of `CLI/Runners.hs` spells the whole output before it prints any of
it, so a result cut by a limit prints nothing and fails the command. It keeps
the output as packed chunks and stays within `--max-memory`, as the run does. No
clock limits the printing of a residue, `Residual` of `dataize` or `Unfinished`
of `morph`, whatever limit parked it, and it may take a quarter of
`--max-memory` over what the run left alive (`roomy`). A finished result has
neither, even under `--partial`. The process takes more than the limit, since
the limit counts live bytes, while the collector copies them.

`--max-steps` bounds the depth of one branch, so a recursion that widens the
term instead of nesting it fires forever inside it. `--max-firings` bounds the
firings of the whole run (`Tally` and `charged` in `Morph.hs`, charged by
`symbol` in `Evaluate.hs`), off unless given. Its count is an `IORef` in the
context rather than a field of `State`, since a parked frame hands back the
state it started from and would refund the firings made inside it (#1472).
`--max-seconds` bounds the time of the whole run the same way (`Deadline` and
`clocked` in `Morph.hs`, off unless given), read by `deeper` at every step and
by `charged` at every firing, since a run may spend its time rewriting terms
that fire nothing (#1619), by `normalized` at every step of normalization
(#2409), by `adopt` at every adoption and by `renamedTerm` at every part
it copies, since renaming one kept answer may adopt thousands of firings
and walk a wide graph of shared sides (#2622), and by `enter` while it
looks for a repeat, so a
timer cuts that search where it stands (#1622). The thread of `Watch.hs` cuts
any longer work that looks at no clock, such as the walk of a `rewrite` line
(#2196), the search of the facts `severed` makes to name a cut (#2349), or a
record (#2733). The first step, firing, comparison or walk after the deadline
writes
`timeout …` (`EvTimeout`) and throws `OutOfSteps (Seconds …)`, so the run
fails, or under `--partial` prints the residue the way it does for the other
limits (#2355), and a caller that cannot wait gets a closed protocol ending in
the timeout instead of killing the process (#1607). The limit may be a
fraction, such as `0.01`, kept as a `Duration` of `Deps.hs` with the text the
user gave, so the error and the `timeout` record print `1` as `1` (#2473).

Every use of a binding copies the term bound to it, so one formation is fired as
many times as the program reads it, and every firing mints symbols of its own. A
run under `--acyclic` keeps what every firing answered, by the formation it
fired (`Memo`, `recalled` and `retained` in `Morph.hs`, made by `memoized` for
that option alone and asked and told by `symbol` in `Evaluate.hs`), and a later
firing of the same formation, ρ and all, takes the answer with the symbols the
first one minted: it reduces nothing, but is charged to `--max-firings` and
reads the clock of `--max-seconds` as one made, so a run of memo hits still
stops on its limits (#2328). A firing that
answers writes `memoized 𝑛·1·3 ⇛ 𝜎1:λ` (`EvMemoized`), the formation fired
and its answer, and a later one taking the answer is written to the protocol
as a firing at its own site carrying `recalled 𝑛·1·3 ⇒ 𝜎1:λ`, and no operand
line (#1476, #2287). The memo keeps the answer by the firing too, the
λ name with the data, the symbols and the normal forms its operands reading `$`
came down to (`Firing`, `remembered` and `remember` in `Morph.hs`, asked before
any line, a `morph` one among them, runs). A firing of another formation,
such as one whose operand reads another object holding the same datum,
brings its operands down, finds the
firing answered and takes that answer, minting nothing, so one value never gets
two names (#1661); it recalls the entry of the formation the memo first
fired, `recalled 𝑛·1·3 ⇒ 𝜎1:λ`, and then writes `memoized 𝑛·1·6 ⇛ 𝜎1:λ`
for its own. If an entry mints a fresh symbol from its answer template, its
key also carries the bindings it leaves unread. Calls with different lazy
arguments keep distinct symbols without reducing those arguments (#2619).
A join answers from its sides too, so its key carries both
sides as its formation places them (`sides` of `Evaluate.hs`), and a second join
on a condition the first one read answers its own sides, not the first
one's (#1940). A symbol is kept as the symbol it is, not as the datum every symbol
manufactures, so two firings over two symbols stay two, but for a symbol a
`symbolize` line minted, which stands for the very bytes it was minted for:
the memo keeps those bytes (`spell`, and `respell` for a fresh symbol an
adoption renames one to) and reads such a symbol as them in the key, so a
firing over it meets the firing over the datum (#2591). It reads it so in the
normal forms of the operands too, `⟦ λ ⤍ 𝜎4 ⟧` as `⟦ Δ ⤍ 01- ⟧` (`plain`),
walking every distinct part once, so a method a fork side calls on the answer
of a loop meets the same call made outside the side, and the loop is cut once
(#2596). The memo keeps every firing beside its own key (`Ledger`), and a
firing that meets another only through such a reading takes its answer only
where the answer holds none of the bytes read so, as a datum or as such a
symbol, names opened: an entry may answer a morphed operand, and the side
would get `01-` back where it holds `𝜎4`, so a join would diverge. An answer an
entry spelled under `𝑛` is searched as spelled, before it is normalized, since
the bytes a method of `Φ.number` holds come from the world and not from the
call (#2631). Otherwise it fires anew. Such a firing is charged
to `--max-firings` like one made, since the tally charges a firing as it starts
bringing its operands down, the only place a recursion widening inside its
operands can be cut, and a recalled answer counts as nothing new to a stall. The
store is an `IORef` in the context for the reason the tally is. A firing a cut
stopped on its way to an answer keeps the cut (`Looped` of `Kept`), and a later
firing of the same formation is cut at its own site without reducing
anything (#1480). A firing that got stuck keeps the λ function it got stuck on (`Stalled`
of `Kept`), and a later firing of the same formation gets stuck at its own site
the same way (#1493), but only while the memo has answered nothing since the
stuck firing began, as the count of answers kept beside the stall tells: an
operand that could not be brought down may come down once something new was
answered, inside the stuck firing or after it (#1495, #1507). A firing inside
which the step budget ran out keeps its stall beside the steps it had spent
(`starved` in `Morph.hs`), and the memo tells it only to a firing that has
spent at least as many, since the same formation fired at a shallower site may
bring the operand down (#1514, #1521).

The memo also names a position by the symbol 𝔻 brought it down to (`placed`
of `Morph.hs`), as the term and as its `stayed` spelling, since one value
reached through two histories is one input to an entry. Each firing that
answers is kept beside its formation with every known position replaced by
its symbol (`kindle`), and a later firing the memo of formations misses is
looked up the same way and matched up to a renaming of symbols (`kindred`,
`bijection` of `AST.hs`). A firing is kept under two keys: the one built once
it answered, and the one `kindred` built before it fired, when it missed, so a
later call at a fresh symbol, whose position is still a term, meets a firing
that started knowing as little (#2587). A term that came down to two symbols,
such as one a cut answered inside a fork and that later came down to the
symbol of that fork, stands for no single value, so `placed` keeps the first symbol
but marks the term (`contested`), and a formation holding it is neither
kept by `kindle` nor looked up by `kindred`: its kin would read the first
symbol where the firing read the second (#2537). A term holding a ξ, such as
the `ξ.c` a copy binds to its operand, is another value in every copy, so
`placed` never keeps it (#2651). Neither does it keep a formation with a void ρ,
such as `⟦ ρ ↦ ∅, φ ↦ ξ.ρ.c ⟧`, since every copy fills that ρ with itself
(#2653). A match fires nothing:
`adopted` takes the kept answer with every symbol renamed, a paired symbol
to its partner and a
symbol the kept firing minted (`minting`) to a fresh one, renaming in turn
the firing that minted a symbol the answer holds, and writes `renamed
𝑛·1·10 ⇛ 𝜎5:λ  # from 𝑛·1·3, 𝜎1 as 𝜎2, 𝜎3 as 𝜎5` (`EvRenamed`), and the
markup `<renamed … from="…">` holding an `<as symbol by/>` per symbol,
after a `<minted>` with the operands of the firing renamed per fresh symbol
standing for one the kept firing minted from its `𝑛`, as the memo keeps them
(`struck`), and none for one a line such as `symbolize` made (#2520). A
fresh symbol standing for one the kept firing joined gets a `joined` record
of its own, the sides and the condition renamed, a condition read off a meta
spelled by the symbol or the datum it came down to, as
`joined 𝜎6 ≔ 𝜎4 ? 𝜎1 : 𝜎2` (`Joint` of `Coin`, #2522). A firing renamed in
turn writes its records inside a firing of its own λ, as `𝔼(L_s):` and
`<evaluate λ="L_s">`, at the judgment and the site of the firing that took
the kin, opened only once one of its records is written (`framed` of
`renamedSymbol`), so the firing around a `<minted>` is the λ that minted it
(#2600). The memo keeps the answer of a firing renamed in turn by the firing
alone and never by its formation, since the renaming only guesses the
formation: the call it stands for may spell an operand another way, and the
guess may be a call that has another answer (#2663). So its record names no
formation either, as `renamed 𝜎7:λ  # from 𝑛·1·3, 𝜎4 as 𝜎7`, and
`<renamed as="𝜎7" from="𝑛·1·3">` in the markup, with no `from` where the
firing it renames has no known formation itself. The first call that meets such
a firing gives the memo its formation (`claim`), and writes `memoized` with no
`recalled` before it, since no line above holds that fact (#2666). A kin keeps
the positions the memo knew when its answer was kept (`Spots` of `Kindred`).
Once the keys match, `placewise` of `AST.hs` walks the form the kin fired beside
the form of the later firing and pairs them place by place: where the kept
positions name a term of the first form by a symbol, the current ones a term
of the later form, or either holds a bare symbol, the two terms standing there
make a pair, and `adopted` hands the pairs to `renamedTerm`, which swaps a
term of the kept answer for its partner before it renames anything inside.
Where a term of the first form would pair with two terms of the later one, the
firing takes no kin, since two terms may come down to one symbol, and neither
where a bare symbol faces any other term: a bare symbol of a kept answer may be
the operand itself or the symbol it came down to, such as the `on🌵` a join
writes, and an entry may answer a bare operand in another shape, as `joined`
and `bared` do. Such a firing fires anew and is kept in turn, so it costs one
firing per shape (#2545). Neither does it take a kin where the pairing renames
a symbol the world spells in an object both calls lead to, such as the `𝜎3` of
`Φ.m` in a fork of `Φ.m` on `𝜎3` and one of `Φ.m` on `𝜎4`, since the answer
holds the `𝜎3` of `Φ.m` whoever reads it, and nothing tells it from the `𝜎3`
the first call was handed. `spells` of `World.hs` finds such symbols, following
the paths of a call, of the objects they name and of the entries that fire
there through the normalized world, and `minting` never takes a symbol the
world spells for one a firing minted, even where no operand of the firing shows
it (#2640). Any other term is renamed inside, so a `Φ.bits( φ ↦ 𝜎2 )` brought
down after the answer was kept, or one an entry put around a bare `𝜎2`, becomes
`Φ.bits( φ ↦ 𝜎3 )` and a copy of an atom taken off it still fires (#2544). So a
mutual recursion whose rounds hold the same terms up to symbols costs firings
linear in its depth, while the cut still counts every round that is running
(#2374).
A pair the kept firing may have read says how its symbols are renamed, and a
pair of two equal terms says that its symbols stay. Where such a pair doesnt
fit the renaming, since its terms differ in more than symbols or another pair
renames a symbol another way, the firing takes no kin: the answer may hold what
𝕄 made of the first term, and no renaming turns that into the second one. A
pair counts as read (`learned` of `Morph.hs`, `readings` of `Lambdas.hs`) only
where an operand of the entry reads the attribute it stands in, and everywhere
once an operand reads something other than an argument, such as a method. An
argument no operand names doesnt count, and neither does a whole operand of
`dataize` that came down to a symbol. An operand with no `$` reads nothing of
the formation (#2781).
A pair of two terms may rename a symbol the keys dont pair, such as the `𝜎1` of
`Φ.mul( x ↦ 𝜎1 )` where both keys hold the symbol that call came down to. The
kept answer may hold the same `𝜎1` because the memo recalled it for a call of
its own, such as `Φ.new( x ↦ 01- )`, and nothing tells one from the other. So
`kindred` takes no kin where the kept firing leads to such a symbol, whether a
firing made it or an `opaque` or a `fed` line did, which no firing owns. Only a
symbol the world spells is left to `spells`. It looks for one in all that a
renaming rewrites (`touched`): the operands of `dataize`, `morph` and `undress`
the firing came down to, its two sides if it joins, the attributes it leaves
unread, and its answer. From there it goes on to the firings and the joins that
made the symbols found, looks at the same parts of those, and at the condition
and the sides of a join too (`reached` and `sources`). Names are opened, and it
stops at every symbol the renaming already knows, as the renaming itself does.
An operand the answer drops counts too: the protocol writes the ones of
`dataize`, and the memo finds a later call by all of them. So a call whose entry
morphs an argument holding such a symbol always fires anew. Two symbols that
`symbolize` lines minted for the same bytes stand for one value, so such a
renaming harms nothing (`same`). A changed pair of data symbols can leave a
recalled firing that read the old bytes directly, without naming the symbol
that spelled them. If a reachable firing, before a paired symbol stops the
walk, read those old bytes as a literal data operand, `kindred` takes no kin
and the call fires anew (#2803).
A symbol the keys pair themselves isnt checked
(#2797), and neither is a whole argument the kept answer holds for a reason of
its own (#2810).
The price is that a recursion whose rounds spell one argument in different ways
fires anew every round again, as the program of #2374 does, and its firings grow
some 2.4 times per level (#2802).
`abstracted` of `Morph.hs`,
which makes the key of both, walks every distinct term once, keeping what
it made of it by `hashExpression`, and a node keeps its `hashShape` beside
its hash once asked, since a term reaching the value below it twice through
ρ is a tree doubling per level that is small in memory (#2453). So does
`spelled` of `Sides.hs`, which walks nothing where no name is spelt back, so
a run `--partial` parks spells its residue at once (#2456). So does
`renamedTerm` of `Morph.hs`, keeping what it made in the `Renaming` that
`adopted` starts, so the firings an adoption renames in turn share it, and
`symbols` of `AST.hs`, which names every symbol once, in the order it first
stands (#2458). So does `stayed` of `Lambdas.hs`, within one call, so a
`stay` line over an argument an object holds twice costs its parts (#2518).
So do `rewritten` of `Lambdas.hs`, so a `rewrite` line tries its rules once
per distinct part, and `abbreviated` of `Deps.hs`, which the markup names
parts with, so a record naming a term holding a part twice costs its parts
(#2552). A changed part equal to one met earlier in the call, its bindings
in another order, is spelled as that earlier part came out.
The text of `--minutes` names parts with `lettered` and `letteredInside` of
`Deps.hs` instead, which build the named term lazily, as the printer reads
it, so an abridged line costs what it prints and no digest of a rebuilt part
is ever asked, and each part is spelled in its own order; only the names of
lines that left their term as it was go through `abbreviated` first, since a
name the writer gave may hold one (#2564).
So does `matching` of `AST.hs`, behind `alike`, `bijection` and `placewise`:
it keeps every pair of parts it matched, so two terms holding a part twice
per level cost their parts. A node keeps in its `Facts` whether it is `mute`,
holding neither a symbol nor a name, and `alike` and `bijection` pass over
two equal mute parts at once, while `symbols` and `plain` never enter one.
A lookup of a kin compares a call with every kept firing of its shape, and
most of a term is code with no symbol in it (#2634).
`joined` of `Forks.hs` passes over two equal parts at once, keeps for one
call every pair of parts it joined, and keeps every part of a side facing ⊥
it walked, so the sides of a fork holding a part twice cost their parts and
not their trees (#2562).
The walk and every other cache of terms rest on the pointer shortcut of
`Eq Expression`, which `identical` of `Pointer.hs` takes; that module is
built with `-fno-hpc`, since a coverage build wraps every use of a variable
in a fresh thunk and two uses of one term would never be the same pointer.
`Ord Expression` takes it too, so the memo of firings, keyed by their normal
forms, finds a firing without walking its forms as trees. Two formations,
applications or dispatches that are not one pointer are equal where both
digests of their `Facts` are: `hashExpression`, an FNV sum that orders
formations, and `hashSeal`, a second word that passes every node, binding
and text through the `fmix64` finalizer of MurmurHash3 and ends every text
and list with its length (`sturdy` of `AST.hs`). So `==` never walks a
formation, an application or a dispatch, and a cache finding an equal term
built apart pays nothing for its size (#2551).

A formation a join fabricates binds `left🌵` and `right🌵` to names of its
sides, `𝑛·1` and `𝑛·2`, not to the sides themselves (`Sides.hs`, `_sides` of
`ReduceContext`, #2377). The store keeps what every name stands for for the
whole run and gives an equal term the name it already has, so a repeat stays
visible. A name counts as a normal form, 𝕄 opens it only where something is
dispatched off it or applied to it, and the comparisons of the cut and of the
memo (`alike'` and `bijection'` of `AST.hs`) look through it,
as `abstracted` and `renamedTerm` of `Morph.hs` do. A walk stops at a name, so
no walk copies a side out again and terms stay as small as the graph they
are. The `fabricated` record spells the sides back (`unnamed` of `Deps.hs`);
any other record and the result print the names. So the first time a
formation a join fabricated, or an answer the memo renamed, holds a name, the
run writes `shared 𝑛·1 ≔ …` for it, and the markup `<shared>`, naming the
side by a record that named it before, if any (`announced` of `Morph.hs`,
`told` of `Sides.hs`), so the protocol defines every name it prints (#2610).
A join that fabricates nothing writes none.

The same store names the arguments of a call a rule normalizes (`shared` of
`Morph.hs`, #2397): before a `normalize` premise of a rule of 𝕄, every argument
of an application along the spine of the term, other than a name alone, that
holds no ξ, ρ or other meta, and holds a name or a dispatch off something other
than a path of `Φ`, gets a name (`minted` of `Sides.hs`), so an accumulator a
recursion wraps every round, as `Φ.more( acc ↦ Φ.state( at ↦ Φ.plus( x ↦
ξ.acc.at ), groups ↦ ξ.acc.groups ) )`, is spelled once and not again in every
round that copies it.
A number, a path or a formation stays as it is. An argument applying ρ to a
dispatch, or to a name standing for one, as `𝑛·2( ρ ↦ … )` that `dot` makes of
`ξ.i`, is named without that ρ, which `stayed` drops too, so one value never
gets a second name every round (#2413). The first time a term gets its
name the run writes `shared 𝑛·1 ≔ …` (`EvShared`), and the markup `<shared
meta="𝑛·1">`. The store also keeps the shadow of the term as that line shows
it, where a ⊥ of a void read in silence alone is bare (`legible` of `Voids.hs`).
Once an equal term gets the name while a void the line names has faded
(`faded`), the run writes the `shared` line again with that ⊥ bare (#2756).
A name is thus read by its latest line above, even inside the term of another
name, whose own line isn't written again. An answer the memo hands over may
hold a name leading to the void of the first call, so `doubting` and `inherited`
of `Morph.hs` look behind every name of the answer and of the call (`unfolded`,
over `behind` of `Sides.hs`), at the term its line shows and at the one it came
to, and `announcing` writes the `shared` lines that no longer hold before the
record of the answer (#2761). They walk every distinct term once and look behind
no name until the run read a void (`witnessed` of `Voids.hs`). A name only a
renamed answer brings gets its line once the names of its ⊥ are settled, and
none where the answer doesn't hold it.
Unlike the name of a side, the name of an argument is spelled back
in what `morph` and `dataize` print, the result and the residue of `--partial`
alike (`spelled` of `Sides.hs`), so the output parses again. The firings stay as
many as before: the memo still sees the same terms. One call walks every
distinct argument once and asks once per distinct term whether it holds no ξ
and something to name, keeping both answers in tables of its own, so an
argument holding the level below it twice costs its objects and not its tree
(#2506).

The walks that copy a term to change it, `renamedTerm` and `abstracted` of
`Morph.hs` and `stayed` and `symbolized` of `Lambdas.hs`, hand back every
node, binding and argument nothing changed under (`intact` of `AST.hs`), so a
copy of a wide object stays shared with the world and the memo keeps no
private copy of it (#2392). For the same reason every field of `Facts` of
`AST.hs` but the `hashShape`, which only the memo asks for, is
strict, so a node carries no other thunk, the writers keep the texts
of `_stated` and `_attested` packed, since a `String` costs some forty
bytes a character, and `forked` builds the `on🌵` binding and the paths
`ρ.left🌵` and `ρ.right🌵` once for all the branches of a formation.
`renamedTerm` walks the bindings of a formation with `suffixed` of `AST.hs`,
which hands back the tail of the list no binding changed in, so a copy
renamed in its first binding keeps the cells of all the others. A node keeps
in its `Facts` whether it holds no ξ, which the condition `absolute` of a rule
asks, worked out from the facts of its parts as it is made, so `xiFree` of
`AST.hs` answers at once however often a part repeats (#2507). It keeps beside
it whether the node holds no meta either, not even a name, which `pathOf` of
`Builder.hs` asks of an argument before it names a copy after its call, so
`ground` of `AST.hs` answers at once too (#2514).

### Test pattern: YAML packs

Most spec files load test cases from `test-resources/*-packs/*.yaml` at
runtime via `runIO`. Each pack defines `input`/`output`/`rules`/`skip`, and a
pack of `rewriter-packs` may say `preserve-order: true` to match as
`--preserve-order` does, or `cheat: true` to rewrite as `--cheat` does. A
pack of `morph-packs` may say `cheat: true` too, and `megabytes: 400` to fail
once the run allocates more, so a walk that costs a tree fails at once (`frugal`
of `Fixtures.hs`, #2726). A
pack of `evaluate-packs` may hold under `markup` the whole XML protocol it
expects beside the text one under `protocol`, since
some records, such as `<minted>`, have no line in the text (#2520), and under
`terse` the lines `--terse` writes.

IMPORTANT: Always cover a bug with a YAML pack that reproduces it, whenever
a pack format can express it. Shrink the example of the issue until a pack
holds it, and see the pack fail before the fix and pass after it. A test
written in Haskell alone is only for what no pack can hold.

Test files map 1:1 with source modules (`RewriterSpec.hs` ↔ `Rewriter.hs`).

`PrinterSpec.hs` also states the round trip of the printer and the parser as
a QuickCheck property over `Grown` of `test/Grown.hs`, a term grown at random
and shrunk to the smallest one still failing (#2002). The generator grows only
what the sweet syntax spells back: it closes a formation with its λ and Δ,
since neither takes a position (#1411), and applies no ρ straight to a number
or string literal, since the sweet syntax drops such a ρ (#451).

### Style

When introducing new function, put it under 'where' scope if it's possible.
Always declare an explicit type signature for every function, including
helpers under 'where'.
Don't use single char variables like 'a', 'b'; use more meaningful names.
If two functions does the same but have different amount of arguments - name
them with apostrophe: foo, foo':
Name an internal, 'where'-bound recursive worker 'go' (or 'goThing' when
several coexist in one scope); reserve the apostrophe variant for genuine
sibling functions, not hidden loops.
