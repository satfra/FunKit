(* ::Package:: *)

(* ::Title:: *)

(*TRACY -  Tracing Representations And Contractions Yourself*)

(* ::Section:: *)

(*Exports*)

(* ::Input::Initialization:: *)

FFormSimplify::usage = "FFormSimplify[expr]
FFormSimplify[expr, preReplRules, postReplRules]
Simplifies expressions using FORM's output optimization (O4) algorithms.
The first form uses default replacement rules for momentum expansion.
The second form allows specifying custom FORM preRepl and postRepl rules.
Integrates with FormTrace for powerful symbolic manipulation and optimization.
Essential for handling large expressions that benefit from FORM's optimization capabilities.";

FSetAlwaysExpandLorentzTensors::usage = "FSetAlwaysExpandLorentzTensors[bool]
When True (default), Lorentz tensor structures are automatically expanded.
Uses both FormTracer's DisentangleLorentzStructures[bool] and manually inserts combined Lorentz tensors.
Accepts True or False.";

FIterativelySum::usage = "FIterativelySum[list]
FIterativelySum[list, finalSize]
Efficiently sums large lists of expressions by breaking them into subsets.
The first form repeatedly sums and simplifies until only a single expression remains.
The second form returns a list of specified finalSize with equally-sized terms.
Uses parallel processing and incremental simplification for optimal performance.
Crucial for managing memory and computation time in large symbolic calculations.";

FMakeFormMomentumExpansion::usage = "FMakeFormMomentumExpansion[]
FMakeFormMomentumExpansion[momenta...]
Creates a FORM rule to expand out any scalar products in expressions.
The optional momenta arguments specify which momenta to expand.
Can be passed as a postRepl or preRepl rule to FormTrace or FFormSimplify.
Essential for converting momentum-space expressions into expanded form for integration.";

FMakeFiniteTFormMomentumExpansion::usage = "FMakeFiniteTFormMomentumExpansion[]
FMakeFiniteTFormMomentumExpansion[momenta...]
Creates a FORM rule to expand scalar products into spatial and temporal parts.
The optional momenta arguments specify which momenta to expand.
Separates d-dimensional momenta into (d-1)-dimensional spatial parts and time components.
Can be passed as a postRepl or preRepl rule to FormTrace or FFormSimplify.
Useful for finite-temperature field theory calculations.";

FMakeP0Rule::usage = "FMakeP0Rule[{p1, p2, ...}, {proj1, proj2, ...}]
Creates a replacement rule to project temporal components of momentum expressions.
The first argument is a list of momenta {p1, p2, ...}.
The second argument is a list of projections {proj1, proj2, ...} for the temporal components.
Sets vec[pi,0] to the value of proji for finite-temperature field theory calculations.
Essential for evaluating expressions at specific temporal momentum projections.";

FMakeP0FormRule::usage = "FMakeP0FormRule[{p1, p2, ...}, {proj1, proj2, ...}]
Creates a FORM rule to project temporal components of momentum expressions.
The first argument is a list of momenta {p1, p2, ...}.
The second argument is a list of projections {proj1, proj2, ...} for the temporal components.
Sets vec[pi,0] to the value of proji for finite-temperature field theory calculations.
Essential for evaluating expressions at specific temporal momentum projections.";

FMakeSPFormRule::usage = "FMakeSPFormRule[{l1, l2, ...}, p, {p1, p2, ...}]
Creates a FORM rule for symmetric point momentum configuration.
The first argument is a list of loop momenta {l1, l2, ...}.
The second argument p is the average momentum scale.
The third argument is a list of external leg momenta {p1, p2, ...}.
Projects all momenta to a symmetric configuration with average momentum p.
Crucial for evaluating loop integrals at the symmetric point for RG calculations.";

FMakeSPFiniteTFormRule::usage = "FMakeSPFiniteTFormRule[{l1, l2, ...}, p, {p1, p2, ...}]
Creates a FORM rule for (d-1)-dimensional symmetric point configuration.
The first argument is a list of loop momenta {l1, l2, ...}.
The second argument p is the average spatial momentum scale.
The third argument is a list of external leg momenta {p1, p2, ...}.
Projects momenta to spatial symmetric point configuration for finite-temperature calculations.
Separates temporal and spatial components for thermal field theory applications.";

FClearTraceCache::usage = "FClearTraceCache[]
FClearTraceCache[subdirectory]
Removes cached trace files from the trace cache directory.
The first form removes all files in the main trace cache (usually /tmp/TraceCache/).
The second form removes files from a specific subdirectory within the cache.
Use this to free up disk space or force recomputation of previously traced expressions.
Essential for cache management in long-running calculations.";

FSetCacheDirectory::usage = "FSetCacheDirectory[folder]
FSetCacheDirectory[]
Changes the directory where traced expressions are cached.
The first form sets the cache directory to the specified folder path.
The second form resets the cache directory to the default /tmp/TraceCache/.
The cache directory stores intermediate results to avoid recomputation.
Per default, the cache directory is set to /tmp/TraceCache/.";

FDiagramSimplify::usage = "FDiagramSimplify[expr]
Simplifies diagrammatic expressions by collecting terms and optimizing their structure.
Uses advanced algorithms to identify common subexpressions and factor them efficiently.
Particularly effective for expressions with many coupling constants and similar terms.
Integrates with FORM's optimization capabilities when available for maximum efficiency.
Essential for making large diagrammatic calculations computationally manageable.";

Global`cos::usage = "cos[x,y]
Defines a symbolic cosine function (orderless, i.e. cos[x,y] == cos[y,x]).
Used in FORM rules for projecting to symmetric point configurations where the angle between momenta is relevant.";

(* ::Section:: *)

(*Begin Private*)

(* ::Input::Initialization:: *)

Begin["`Private`"]

ModuleLoaded::dependency = "The module `1` requires `2`, which has not been loaded.";

If[ModuleLoaded[FunKit] =!= True,
    Message[ModuleLoaded::dependency, "TRACY", "FunKit"];
    Abort[];
];

If[ModuleLoaded[FEDeriK] =!= True,
    Message[ModuleLoaded::dependency, "TRACY", "FEDeriK"];
    Abort[];
];

Get[$FunKitDirectory <> "modules/TRACY/FormTracerVersion.m"];

checkFormTracerVersion[];

ModuleLoaded[TRACY] = True;

(* ::Section:: *)

(*Loading Components*)

(* ::Input::Initialization:: *)

(* Global setup *)

Get[$FunKitDirectory <> "modules/TRACY/Global.m"];

(* Cache *)

Get[$FunKitDirectory <> "modules/TRACY/Cache.m"];

(* FORM *)

Get[$FunKitDirectory <> "modules/TRACY/FORM.m"];

(* form.set *)

Get[$FunKitDirectory <> "modules/TRACY/FormSet.m"];

(* Tools *)

Get[$FunKitDirectory <> "modules/TRACY/Tools.m"];

(* Tracing *)

Get[$FunKitDirectory <> "modules/TRACY/Tracing.m"];

(* ::Section:: *)

(*End Private*)

(* ::Input::Initialization:: *)

End[]
