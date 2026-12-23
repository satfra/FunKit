(* ::Package:: *)

(* ::Title:: *)

(*COEN - COde ENgine*)

(* ::Section:: *)

(*Exports*)

(* ::Input::Initialization:: *)

JuliaCode::usage = "JuliaCode[expr]
Generates Julia code for the given mathematical expression.
Returns optimized Julia code that evaluates the expression efficiently.
Handles complex numbers, mathematical functions, and variable substitutions.
Useful for numerical evaluation of symbolic expressions in Julia.";

CppCode::usage = "CppCode[expr]
Generates C++ code for the given mathematical expression.
Returns optimized C++ code using complex<double> for complex numbers.
Handles mathematical functions, operators, and variable substitutions.
Output is suitable for compilation in C++ numerical libraries.";

FUseCppPowr::usage = "FUseCppPowr[True/False]
Controls whether to use the 'powr' function for power operations in C++ code generation.
FUseCppPowr[True] enables the use of powr for better performance.
FUseCppPowr[False] uses standard power operations.
Default behavior depends on the target C++ compiler and optimization needs.";

CppCodeFORM::usage = "CppCodeFORM[expr]
Generates FORM computer algebra system code for the given expression.
Returns code suitable for input to FORM for symbolic manipulation.
Handles polynomials, rational functions, and symbolic expressions.
Useful for interfacing with FORM for large-scale symbolic calculations.";

FortranCode::usage = "FortranCode[expr]
Generates Fortran code for the given mathematical expression.
Returns optimized Fortran code suitable for numerical computation.
Handles complex numbers, mathematical functions, and array operations.
Output follows modern Fortran standards for numerical libraries.";

MakeCppClass::usage = "MakeCppClass[\"Name\"->className, \"MembersPublic\"->{...}, \"MembersPrivate\"->{...}, ...]
Generates a complete C++ class definition for evaluating mathematical expressions.
Creates class structure with optional template types, base classes, and access specifiers.
See Options[MakeCppClass] for available settings.";

MakeCppHeader::usage = "MakeCppHeader[\"Includes\"->{...}, \"Body\"->{...}]
Generates a C++ header file with pragma-once guard, include directives, and body content.
See Options[MakeCppHeader] for available settings.";

MakeCppBlock::usage = "MakeCppBlock[\"Includes\"->{...}, \"Body\"->{...}, \"Namespace\"->name]
Generates a C++ source code block with optional namespace wrapping, includes, and body content.
Produces formatted C++ code suitable for compilation.";

MakeCppFunction::usage = "MakeCppFunction[\"Name\"->name, \"Return\"->returnType, \"Parameters\"->paramList, \"Body\"->body, ...]
Generates a C++ function definition based on specified options. See Options[MakeCppFunction] for available settings.";

MakeCppFunctionSplit::usage = "MakeCppFunctionSplit[expr, \"Name\"->name, \"Parameters\"->paramList, ...]
Like MakeCppFunction[expr, ...], but when the integrand splits into sub-kernels it emits each sub-kernel
as a separate device sub-function (decorated via the \"Decorator\" option, default \"static KOKKOS_FUNCTION\")
and a main function that sums the sub-function calls. This keeps each sub-function's working set in its own
register frame, drastically reducing register pressure / spilling for large GPU kernels. Returns the
sub-function definitions followed by the main function, as sibling class methods (one string).
If the expression does not split, falls back to MakeCppFunction[expr, ...].
Options: all Options[MakeCppFunction] plus \"Decorator\" (sub-function prefix), and the mutually-exclusive
\"Interpolators\"->{...} / \"NotInterpolators\"->{...} (see Options).";

CppMemberCall::usage = "CppMemberCall[obj, \"method\", args...]
Prints as the C++ member function call obj.method(args...). Used for the shared coordinate
transforms of interpolator lookups (see the \"SharedGrids\" option of MakeCppFunction).";

MakeJuliaFunction::usage = "MakeJuliaFunction[\"Name\"->name, \"Return\"->returnType, \"Parameters\"->paramList, \"Body\"->body, ...]
Generates a Julia function definition based on specified options. See Options[MakeJuliaFunction] for available settings.";

MakeFortranFunction::usage = "MakeFortranFunction[\"Name\"->name, \"Parameters\"->paramList, \"Body\"->body, ...]
MakeFortranFunction[expr, \"Name\"->name, \"Parameters\"->paramList, \"Body\"->body, ...]
Generates a Fortran function definition based on specified options.
The second form additionally generates Fortran code for the given expression.
Parameters are double precision numbers. Those which are used as functions, e.g. dressings, are declared as double precision, external.
See Options[MakeFortranFunction] for available settings.";

CppForm::usage = "CppForm[expr, opts]
Converts a Mathematica expression into its C++ code representation.
Options:
  \"Format\" -> False (default) — if True, run clang-format on the result via FormatCppCode.";

JuliaForm::usage = "JuliaForm[expr]
Converts a Mathematica expression into its Julia code representation.";

FortranCodeForm::usage = "FortranCodeForm[expr]
Converts a Mathematica expression into its Fortran code representation.
Named FortranCodeForm to avoid shadowing the built-in System`FortranForm.";

FormatCppCode::usage = "FormatCppCode[codeString, opts]
Formats a given string of C++ code. By default uses a fast in-process pretty-printer
(brace-depth indentation, no external process). Call FSetUseClangFormat[True] to format
via clang-format instead (slower, requires clang-format on PATH).
Options:
  \"Format\" -> True (default) — if False, return the string unchanged.";

FSetUseClangFormat::usage = "FSetUseClangFormat[True/False]
Selects the C++ formatter used by FormatCppCode (and hence all C++ codegen).
False (default) uses a fast in-process pretty-printer; True uses clang-format if it is
available on PATH. clang-format is much slower (spawns a process per fragment and scales
poorly on large kernels) but matches the LLVM/.clang-format style exactly.";

MakeParameterString::usage = "MakeParameterString[param]
Generates the parameter string for a single parameter, either specified by an Association with keys 'Name', 'Type', 'Const', 'Reference' or by a string giving its name.";

FSetRegisterSize::usage = "FSetRegisterSize[n]
Sets the number of available registers for optimization in C++ code generation.
This is in particular important for calculations on the GPU, where the number of registers is very limited.
The default value is 32, but varying $availableRegisters can help optimize performance."

FSetCodeOptimization::usage = "FSetCodeOptimization[b]
Enables (True, default) or disables (False) the C++ code optimization pipeline."

FSetFastMath::usage = "FSetFastMath[True/False]
Enables CUDA fast-math intrinsics (__expf, __logf, etc.). Single precision only."

FSetMaxKernelTerms::usage = "FSetMaxKernelTerms[n]
Sets max terms per sub-kernel before splitting. Default 500."

FSetCSECostFilter::usage = "FSetCSECostFilter[b]
Enables (True, default) or disables (False) register-pressure-aware CSE: when on, a
subexpression is promoted to a CSE temporary only if its recompute cost exceeds
$cseCostThreshold; cheaper ones (small positive powers, a single add/multiply) are left
inline. Reduces generated-source size; note backend GVN may re-materialize them, so it is
not by itself a register-spill remedy on GPU."

FSetCSECostThreshold::usage = "FSetCSECostThreshold[n]
Sets the recompute-cost cutoff (in ~arithmetic ops) below or equal to which a CSE
candidate is left inline rather than hoisted to a temporary. Default 2."

FSetCodePrecision::usage = "FSetCodePrecision[p]
Sets code precision. Accepts \"single\" or \"double\". Default \"double\"."

FSetFullSimplifyLimit::usage = "FSetFullSimplifyLimit[n]
Sets the LeafCount above which code generation uses Simplify instead of FullSimplify
during simplification of definitions. Larger limit = more aggressive (slower)
simplification. Default 100."

FSetSimplifyTimeLimit::usage = "FSetSimplifyTimeLimit[t]
Sets the wall-clock time in seconds allowed for simplifying one definition during code
generation; a definition that is not simplified within it is emitted unsimplified, with a
FunKit::unsimplified message. Such a definition has the same value but may keep removable
singularities (e.g. 0/0 at p = 0) that Simplify under $Assumptions would cancel. Infinity
removes the bound. Default 10."

FSetSimplifyMaxLeafCount::usage = "FSetSimplifyMaxLeafCount[n]
Sets the LeafCount above which code generation does not attempt to simplify a definition
and emits it unsimplified, with a FunKit::unsimplified message. Guards against single simplification steps the time limit
cannot interrupt. Infinity removes the bound. Default 10000."

FSetAdditiveHeads::usage = "FSetAdditiveHeads[{h1, h2, ...}]
Sets the heads h with h[a + b] == h[a] + h[b]. A flow expression wrapped in one of them,
e.g. Re[sum], is split into sub-kernels term by term, h[a] + h[b] + ...; any other head
around the sum prevents splitting. Register inert stand-ins such as real[...] here.
Default {Re, Im, Conjugate}."

(* ::Section:: *)

(*Begin Private*)

Begin["`Private`"]

ModuleLoaded::dependency = "The module `1` requires `2`, which has not been loaded.";

If[ModuleLoaded[FunKit] =!= True,
	Message[ModuleLoaded::dependency, "COEN", "FunKit"];
	Abort[];
];

If[ModuleLoaded[FEDeriK] =!= True,
	Message[ModuleLoaded::dependency, "COEN", "FEDeriK"];
	Abort[];
];

ModuleLoaded[COEN] = True;

(* ::Section:: *)

(*Loading Components*)

(* ::Input::Initialization:: *)

(* Tools *)

Get[$FunKitDirectory <> "modules/COEN/Tools.m"];

(* C++ Optimization Pipeline *)

Get[$FunKitDirectory <> "modules/COEN/CppOptimize.m"];

(* C++ *)

Get[$FunKitDirectory <> "modules/COEN/Cpp.m"];

(* Julia *)

Get[$FunKitDirectory <> "modules/COEN/Julia.m"];

(* Fortran *)

Get[$FunKitDirectory <> "modules/COEN/Fortran.m"];

(* ::Section:: *)

(*End Private*)

End[]
