tests = {};

(**********************************************************************************
    Statement bounds: no emitted C++ statement nests brackets deeper than
    $codeMaxStatementDepth or is longer than $codeMaxStatementLength.

    A statement beyond a bound is emitted as `const auto` partial results. The tests check
    the bounds on the emitted lines, that statements within the bounds are emitted
    unchanged, that substituting the partial results back reproduces the statement
    character for character, and that the compiled results are bitwise identical.
**********************************************************************************)

Needs["CCompilerDriver`"];

splitStmt = FunKit`Private`splitStatement;

(* deepest bracket nesting of one line *)
lineDepth[ln_String] :=
    Max[0, Accumulate[Replace[Characters[ln], {"(" | "{" -> 1, ")" | "}" -> -1, _ -> 0}, {1}]]];

boundsHold[code_String, depth_, len_] :=
    AllTrue[StringSplit[code, "\n"], lineDepth[#] <= depth && StringLength[#] <= len&];

(* substitute the partial results back, last first *)
reinline[{defs_, residual_}] :=
    Fold[StringReplace[#1, RegularExpression["\\b" <> #2[[1]] <> "\\b"] -> #2[[2]]]&, residual, Reverse[defs]];

unbounded[body_] :=
    Block[{FunKit`Private`$codeMaxStatementDepth = Infinity, FunKit`Private`$codeMaxStatementLength = Infinity},
        body
    ];

SetAttributes[unbounded, HoldAll];

(* a sum of distinct monomials: one fma level per term *)
boundsSum[nT_] :=
    Sum[N[(i^2 + 1) / (7 i + 3)] a^Mod[i, 5] b^Mod[Floor[i / 5], 7] c^Floor[i / 35], {i, 1, nT}];

boundsParams = {"a", "b", "c"};

(**********************************************************************************
    Statements within the bounds are emitted unchanged
**********************************************************************************)

AppendTo[tests, VerificationTest[
    Module[{exprs = {a b + c Sqrt[a + b] + Exp[a c] Log[b], {a + b c, a c + b}, boundsSum[60]}},
        Map[
            Function[e,
                With[{opts = Sequence["Name" -> "f", "Parameters" -> boundsParams,
                        "MultiReturn" -> If[ListQ[e], "Pair", None]]},
                    MakeCppFunction[e, opts] === unbounded[MakeCppFunction[e, opts]]
                ]
            ],
            exprs
        ]
    ],
    {True, True, True},
    TestID -> "COEN-Bounds-SmallStatementsUnchanged"]
];

(**********************************************************************************
    A long fma chain is cut to the bounds
**********************************************************************************)

boundsChain = Block[{$RecursionLimit = 2^20, FunKit`Private`$codeMaxKernelTerms = 10^6,
        FunKit`Private`$codeMaxStatementDepth = 40, FunKit`Private`$codeMaxStatementLength = 4000},
    MakeCppFunction[boundsSum[600], "Name" -> "fbounded", "Parameters" -> boundsParams]];

boundsChainRef = Block[{$RecursionLimit = 2^20, FunKit`Private`$codeMaxKernelTerms = 10^6},
    unbounded[MakeCppFunction[boundsSum[600], "Name" -> "funbounded", "Parameters" -> boundsParams]]];

AppendTo[tests, VerificationTest[
    {boundsHold[boundsChain, 40, 4000], boundsHold[boundsChainRef, 40, 4000]},
    {True, False},
    TestID -> "COEN-Bounds-ChainWithinBounds"]
];

(* the partial sums are pieces of the chain, innermost first: each ends in the one before *)
AppendTo[tests, VerificationTest[
    Module[{lines, m},
        lines = Select[StringSplit[boundsChain, "\n"], StringStartsQ[StringTrim[#], "const auto _ret_p"]&];
        m = Length[lines];
        {m > 10, StringCount[First[lines], "_ret_p"] === 1, StringEndsQ[First[lines], ", 0.)" ~~ ")" ... ~~ ";"],
            AllTrue[Range[2, m], StringEndsQ[lines[[#]], ", _ret_p" <> ToString[# - 1] <> ")" ~~ ")" ... ~~ ";"]&],
            StringContainsQ[boundsChain, "return fma(" ~~ __ ~~ ", _ret_p" <> ToString[m] <> ")"]}
    ],
    {True, True, True, True, True},
    TestID -> "COEN-Bounds-ChainPartialSumsTailFirst"]
];

(**********************************************************************************
    Substituting the partial results back reproduces the statement exactly
**********************************************************************************)

AppendTo[tests, VerificationTest[
    Module[{line, rhs, parts},
        line = SelectFirst[StringSplit[boundsChainRef, "\n"], StringStartsQ[StringTrim[#], "return "]&];
        rhs = StringDrop[StringDrop[StringTrim[line], 7], -1];
        parts = splitStmt[rhs, "_ret", 1000, 25];
        {Length[parts[[1]]] > 10, AllTrue[Append[parts[[1, All, 2]], parts[[2]]], StringLength[#] <= 1000 && lineDepth[#] <= 25&],
            reinline[parts] === rhs}
    ],
    {True, True, True},
    TestID -> "COEN-Bounds-ReinliningReproducesStatement"]
];

(* brackets, commas and operators inside string literals are text *)
AppendTo[tests, VerificationTest[
    Module[{rhs = "ntRe(\"ns::tr(a, b + c)\") * fma(x, y, fma(p, q, fma(r, s, t))) + \"((\" + f(g(h(k(1.))))", parts},
        parts = splitStmt[rhs, "_s", 1000, 3];
        {reinline[parts] === rhs, StringContainsQ[parts[[2]], "ntRe(\"ns::tr(a, b + c)\")"],
            AllTrue[Append[parts[[1, All, 2]], parts[[2]]], lineDepth[StringReplace[#, "\"" ~~ Shortest[___] ~~ "\"" -> "\"\""]] <= 3&]}
    ],
    {True, True, True},
    TestID -> "COEN-Bounds-StringLiteralsAreText"]
];

(* a comma in a call head's template arguments separates no call arguments *)
AppendTo[tests, VerificationTest[
    Flatten @ Table[
        With[{parts = splitStmt[rhs, "_s", target, 200]},
            {reinline[parts] === rhs,
                AllTrue[Append[parts[[1, All, 2]], parts[[2]]], StringCount[#, "<"] === StringCount[#, ">"]&]}
        ],
        {rhs, {"g(f<a, b>(x) + w*v + u*q, h(z))", "g(2*f<a, b>(x)*w, 3*h(z))"}}, {target, {6, 10, 14}}
    ],
    ConstantArray[True, 12],
    TestID -> "COEN-Bounds-TemplateArgumentCommas"]
];

(**********************************************************************************
    A plain sum is cut into leading runs of terms; nested calls are cut by depth
**********************************************************************************)

AppendTo[tests, VerificationTest[
    Module[{code},
        code = Block[{FunKit`Private`$codeFMARestructure = False, FunKit`Private`$codeMaxKernelTerms = 10^6,
                FunKit`Private`$codeMaxStatementLength = 2000},
            MakeCppFunction[boundsSum[400], "Name" -> "fsum", "Parameters" -> boundsParams]];
        {boundsHold[code, 200, 2000], StringContainsQ[code, "return _ret_p"]}
    ],
    {True, True},
    TestID -> "COEN-Bounds-PlainSumWithinLength"]
];

AppendTo[tests, VerificationTest[
    Module[{code},
        code = Block[{$RecursionLimit = 2^20, FunKit`Private`$codeMaxStatementDepth = 30},
            MakeCppFunction[Nest[Sqrt[1 + a #]&, b, 150], "Name" -> "fnest", "Parameters" -> boundsParams]];
        boundsHold[code, 30, Infinity]
    ],
    True,
    TestID -> "COEN-Bounds-NestedCallsWithinDepth"]
];

(**********************************************************************************
    Compiled results are bitwise identical to the unbounded statements
**********************************************************************************)

boundsCompiler =
    If[Quiet[RunProcess[{"g++", "--version"}]] =!= $Failed,
        "g++"
        ,
        If[Quiet[RunProcess[{"clang++", "--version"}]] =!= $Failed,
            "clang++"
            ,
            ""
        ]
    ];

(* the chains above, a split kernel whose `_acc +=` lines are cut, and two outputs *)
boundsSplit = Block[{FunKit`Private`$codeMaxStatementDepth = 12},
    MakeCppFunction[boundsSum[600], "Name" -> "fsplitb", "Parameters" -> boundsParams]];

boundsSplitRef = unbounded[MakeCppFunction[boundsSum[600], "Name" -> "fsplitu", "Parameters" -> boundsParams]];

boundsMulti = Block[{$RecursionLimit = 2^20, FunKit`Private`$codeMaxKernelTerms = 10^6,
        FunKit`Private`$codeMaxStatementDepth = 40, FunKit`Private`$codeMaxStatementLength = 4000},
    MakeCppFunction[{boundsSum[300], 2 boundsSum[200]}, "Name" -> "fmultib", "Parameters" -> boundsParams,
        "MultiReturn" -> "Pair", "ReturnTransform" -> (Global`ntRe[#]&)]];

boundsMultiRef = Block[{$RecursionLimit = 2^20, FunKit`Private`$codeMaxKernelTerms = 10^6},
    unbounded[MakeCppFunction[{boundsSum[300], 2 boundsSum[200]}, "Name" -> "fmultiu", "Parameters" -> boundsParams,
        "MultiReturn" -> "Pair", "ReturnTransform" -> (Global`ntRe[#]&)]]];

If[boundsCompiler =!= "",
    Module[{exec, out, pts = {{0.71, 1.13, 0.93}, {1.27, 0.64, 1.08}, {0.88, 0.97, 1.21}}},
        exec = CreateExecutable["
#include <cmath>
#include <cstdio>
using std::fma;
template <int n, typename T> constexpr T powr(const T x)
{
  if constexpr (n == 0) return T(1.);
  else if constexpr (n < 0) return T(1.) / powr<-n>(x);
  else if constexpr (n > 1) return x * powr<n - 1>(x);
  else return x;
}
struct Pair { double x, y; Pair(double a, double b) : x(a), y(b) {} };
inline double ntRe(double x) { return x; }
" <> StringRiffle[{boundsChain, boundsChainRef, boundsSplit, boundsSplitRef, boundsMulti, boundsMultiRef}, "\n"] <> "
int main () {
" <> StringJoin[Map[
    With[{args = StringRiffle[ToString[CForm[#]]& /@ #, ", "]},
        "  { const Pair m = fmultib(" <> args <> "), mu = fmultiu(" <> args <> ");\n" <>
        "    std::printf(\"%a %a %a %a %a %a %a %a\\n\", fbounded(" <> args <> "), funbounded(" <> args <> "), fsplitb(" <> args <>
        "), fsplitu(" <> args <> "), m.x, mu.x, m.y, mu.y); }\n"
    ]&, pts]] <> "}
", "FunKitBoundsTest", "CompilerName" -> boundsCompiler, "SystemCompileOptions" -> "-std=c++20"];
        AppendTo[tests, VerificationTest[exec =!= $Failed, True, TestID -> "COEN-Bounds-BoundedCodeCompiles"]];
        out = If[exec === $Failed, {}, StringSplit /@ StringSplit[Import["!" <> QuoteFile[exec], "Text"], "\n"]];
        AppendTo[tests, VerificationTest[
            {Length[out], AllTrue[out, Length[#] == 8 && #[[1]] === #[[2]] && #[[3]] === #[[4]] && #[[5]] === #[[6]] && #[[7]] === #[[8]]&]},
            {3, True},
            TestID -> "COEN-Bounds-BitwiseIdentical"]
        ];
    ]
];
