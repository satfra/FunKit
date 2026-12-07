(**********************************************************************************
    FormSet.m -- form.set with FORM buffer sizes suited to the machine

    Internal:
      CreateFormSet              -- Writes form.set into Directory[] unless one exists
                                    (used by Tracing)
      FormSetContents            -- Text of form.set for given system parameters
      FormSetSystemInfo          -- Physical cores, NUMA nodes and memory of the machine

    Port of formset 1.0.0 (https://github.com/tueda/formset), restricted to
    "formset -p PERCENTAGE [-n THREADS]" for FORM >= 4.2.1. Apart from the header comment,
    the output is identical to formset's. formset is distributed under the MIT License:

    Copyright (c) 2021 Takahiro Ueda

    Permission is hereby granted, free of charge, to any person obtaining a copy
    of this software and associated documentation files (the "Software"), to deal
    in the Software without restriction, including without limitation the rights
    to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
    copies of the Software, and to permit persons to whom the Software is
    furnished to do so, subject to the following conditions:

    The above copyright notice and this permission notice shall be included in all
    copies or substantial portions of the Software.

    THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
    IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
    FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
    AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
    LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
    OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
    SOFTWARE.
**********************************************************************************)

FunKit::formSet = "No form.set was written to `1`: `2` FORM uses its default buffer sizes.";

(* Sizes in bytes of a FORM word, a pointer and a file position on 64-bit systems *)

$formSetWordSize = 4;

$formSetPtrSize = 8;

$formSetPosSize = 8;

(* Setup parameters of 64-bit TFORM >= 4.2.1, sorted by name as in the output *)

$formSetDefaults = <|
    "bracketindexsize" -> 200000,
    "compresssize" -> 90000,
    "constindex" -> 128,
    "continuationlines" -> 15,
    "filepatches" -> 256,
    "functionlevels" -> 30,
    "hidesize" -> 0,
    "largepatches" -> 256,
    "largesize" -> 1500000000,
    "maxnumbersize" -> 200,
    "maxtermsize" -> 40000,
    "maxwildcards" -> 100,
    "numstorecaches" -> 4,
    "parentheses" -> 100,
    "processbucketsize" -> 1000,
    "scratchsize" -> 500000000,
    "sizestorecache" -> 32768,
    "smallextension" -> 600000000,
    "smallsize" -> 300000000,
    "sortiosize" -> 200000,
    "subfilepatches" -> 64,
    "sublargepatches" -> 64,
    "sublargesize" -> 4000000,
    "subsmallextension" -> 800000,
    "subsmallsize" -> 500000,
    "subsortiosize" -> 32768,
    "subtermsinsmall" -> 10000,
    "termsinsmall" -> 3000000,
    "threadbucketsize" -> 500,
    "threads" -> -1,
    "threadscratchoutsize" -> 2500000,
    "threadscratchsize" -> 100000,
    "workspace" -> 40000000
|>;

(* Setup parameters of a sort buffer *)

$formSetSortKeys = {"largesize", "smallsize", "smallextension", "filepatches", "sortiosize"};

(* The sort buffer parameters, in the order of $formSetSortKeys, as adjusted by FORM's AllocSort() *)

formSetAllocSort[maxTermSize_Integer, {largeSize0_, smallSize0_, smallExtension0_, filePatches0_, sortIOSize0_}] :=
    Module[{largeSize = largeSize0, smallSize, smallExtension, filePatches, sortIOSize, minBufSize, compInc = 2, w = $formSetWordSize},
        filePatches = Max[filePatches0, 4];
        smallSize = Max[smallSize0, 16 maxTermSize w];
        smallExtension = Max[smallExtension0, Quotient[3 smallSize, 2]];
        If[largeSize > 0,
            largeSize = Max[largeSize, 2 smallSize]
        ];
        minBufSize = filePatches (sortIOSize0 + (compInc + 2 maxTermSize) w);
        If[largeSize + smallExtension < minBufSize,
            If[largeSize == 0,
                smallExtension = minBufSize
                ,
                largeSize = minBufSize - smallExtension
            ]
        ];
        sortIOSize = Max[sortIOSize0, Quotient[Quotient[largeSize + smallExtension, filePatches], w] - 2 maxTermSize - compInc];
        {largeSize, smallSize, smallExtension, filePatches, sortIOSize}
    ];

(* Estimated initial memory use of FORM with setup s, and s with FORM's own adjustments
   (RecalcSetups(), AllocSort()) applied *)

formSetCalc[s0_Association] :=
    Module[{s = s0, w = $formSetWordSize, threads = s0["threads"], minBufSize, mem, storeCacheSize, threadSort, bucketSize},
        s["maxtermsize"] = Max[s["maxtermsize"], 200];
        s["compresssize"] = Max[s["compresssize"], 2 s["maxtermsize"] w];
        s["sortiosize"] = Max[s["sortiosize"], s["maxtermsize"] w];
        (* FORM's source has the factor WordSize^2 here *)
        s["scratchsize"] = Max[s["scratchsize"], 4 s["maxtermsize"] w^2];
        If[s["hidesize"] > 0,
            s["hidesize"] = Max[s["hidesize"], 4 s["maxtermsize"] w^2]
        ];
        s["threadscratchsize"] = Max[s["threadscratchsize"], 4 s["maxtermsize"] w^2];
        s["threadscratchoutsize"] = Max[s["threadscratchoutsize"], 4 s["maxtermsize"] w^2];
        (* RecalcSetups() *)
        s["filepatches"] = Max[s["filepatches"], threads];
        s["termsinsmall"] = 16 Quotient[s["termsinsmall"] + 15, 16];
        If[threads >= 0,
            (* 10 sort blocks of at least 10 terms per thread *)
            minBufSize = threads (1 + 10 * 10) s["maxtermsize"] w;
            If[s["largesize"] + s["smallextension"] < minBufSize,
                s["largesize"] = minBufSize - s["smallextension"]
            ]
        ];
        s = Join[s, AssociationThread[$formSetSortKeys, formSetAllocSort[s["maxtermsize"], Lookup[s, $formSetSortKeys]]]];
        mem = 2 s["scratchsize"] + If[s["hidesize"] > 0, s["hidesize"], s["scratchsize"]];
        mem += s["workspace"] w;
        mem += (s["compresssize"] + 10) w;
        mem += s["largesize"] + s["smallextension"] + 3 s["termsinsmall"] $formSetPtrSize + s["sortiosize"];
        (* padding ignored *)
        storeCacheSize = 2 $formSetPosSize $formSetPtrSize + w + s["sizestorecache"];
        mem += storeCacheSize s["numstorecaches"];
        If[threads >= 1,
            mem += (s["threadscratchoutsize"] + 2 s["threadscratchsize"]) threads;
            mem += s["workspace"] w threads;
            mem += (s["compresssize"] + 10) w threads;
            threadSort = formSetAllocSort[s["maxtermsize"], {Quotient[s["largesize"], threads], Quotient[s["smallsize"], threads], Quotient[s["smallextension"], threads], Quotient[s["filepatches"], threads], s["sortiosize"]}];
            mem += (threadSort[[1]] + threadSort[[3]] + 3 s["termsinsmall"] $formSetPtrSize + threadSort[[5]]) threads;
            mem += storeCacheSize s["numstorecaches"] threads;
            bucketSize = ((s["threadbucketsize"] + 1) s["maxtermsize"] + 2) w;
            bucketSize = Quotient[bucketSize, Which[s["threadbucketsize"] >= 250, 4, s["threadbucketsize"] >= 90, 3, s["threadbucketsize"] >= 40, 2, True, 1]];
            bucketSize = Quotient[bucketSize, w];
            mem += (2 bucketSize w + (s["threadbucketsize"] + 1) $formSetPosSize) 2 threads;
            If[threads >= 3,
                mem += (Quotient[s["workspace"] w, 8] + 2 s["maxtermsize"] w) (threads - 2)
            ]
        ];
        {mem, s}
    ];

(* Setup s with smallsize, largesize, termsinsmall and scratchsize scaled by a common factor,
   found by bisection, such that FORM's memory use is just below totalMemory. Machine-real
   arithmetic in the same order as formset's, so that the result agrees to the byte. *)

formSetScale[s_Association, totalMemory_Integer] :=
    Module[{s0 = s, excess, minExcess, minSetup, x, y, x1, x2, y1, y2},
        (* a larger maxtermsize presumably needs a larger workspace *)
        s0["workspace"] = Max[s0["workspace"], 250 s0["maxtermsize"]];
        excess[factor_Real] :=
            Module[{scaled = s0, mem},
                scaled["smallsize"] = IntegerPart[scaled["smallsize"] factor];
                scaled["largesize"] = IntegerPart[scaled["largesize"] factor];
                scaled["termsinsmall"] = IntegerPart[scaled["termsinsmall"] factor];
                scaled["scratchsize"] = IntegerPart[scaled["scratchsize"] factor];
                {mem, scaled} = formSetCalc[scaled];
                {mem - totalMemory, scaled}
            ];
        (* buffers scaled to zero do not fit either: the caller reports the shortage *)
        {minExcess, minSetup} = excess[0.];
        If[minExcess >= 0,
            Return[minSetup]
        ];
        x1 = 1.;
        y1 = First @ excess[x1];
        x2 = None;
        y2 = None;
        Do[
            Which[
                x2 === None && y1 < 0,
                    x = x1 * 2.;
                    y = First @ excess[x];
                    If[y > 0,
                        x2 = x;
                        y2 = y
                        ,
                        x1 = x;
                        y1 = y
                    ]
                ,
                x2 === None,
                    x = x1 * 0.5;
                    y = First @ excess[x];
                    If[y < 0,
                        x2 = x1;
                        y2 = y1;
                        x1 = x;
                        y1 = y
                        ,
                        x1 = x;
                        y1 = y
                    ]
                ,
                True,
                    x = (x1 + x2) * 0.5;
                    y = First @ excess[x];
                    If[y < 0,
                        x1 = x;
                        y1 = y
                        ,
                        x2 = x;
                        y2 = y
                    ]
            ];
            (* x2 - x1 > 0 rather than x1 < x2, which treats nearly equal machine reals as equal *)
            If[x2 =!= None && !(y2 =!= None && x2 - x1 > 0 && y1 < y2),
                Throw[formSetError["the search for buffer sizes did not converge."], formSetError]
            ]
            ,
            {50}
        ];
        Last @ excess[x1]
    ];

(* Text of form.set for a share of percentage of the memory and the given number of TFORM
   threads (Automatic: the cores of one NUMA node), on a machine with system =
   <|"TotalCPUs" -> physical cores, "NUMANodes" -> n, "TotalMemory" -> bytes|>.
   Throws formSetError[reason] if no setup fits. *)

FormSetContents[percentage_?(NumericQ[#] && Positive[#]&), threads : (Automatic | _Integer?Positive), system_Association] /; MatchQ[Lookup[system, {"TotalCPUs", "NUMANodes", "TotalMemory"}], {_Integer?Positive ..}] :=
    Module[{totalCPUs, nodes, totalMemory, nCPUs, setup, cpus, memory, usage, header},
        {totalCPUs, nodes, totalMemory} = Lookup[system, {"TotalCPUs", "NUMANodes", "TotalMemory"}];
        nCPUs =
            If[threads === Automatic,
                Quotient[totalCPUs, nodes]
                ,
                threads
            ];
        nCPUs = Min[Max[nCPUs, 1], totalCPUs];
        setup = $formSetDefaults;
        setup["threads"] =
            If[nCPUs >= 2,
                nCPUs
                ,
                -1
            ];
        cpus = Max[setup["threads"], 1];
        (* the job's share of the memory, cpus / totalCPUs of the requested percentage *)
        memory = IntegerPart[Divide[Divide[N[totalMemory] * N[percentage], 100.] * N[cpus], N[totalCPUs]]];
        {usage, setup} = formSetCalc[formSetScale[setup, memory]];
        If[usage > memory,
            Throw[formSetError["FORM's buffers need " <> ToString[usage - memory] <> " bytes more than the " <> ToString[memory] <> " bytes available."], formSetError]
        ];
        header = "# formset 1.0.0 (FunKit port) -p " <> ToString[percentage] <> If[threads === Automatic, "", " -n " <> ToString[threads]] <> " (cpu: " <> ToString[cpus] <> ", mem: " <> ToString[memory] <> "; total cpu: " <> ToString[totalCPUs] <> ", total mem: " <> ToString[totalMemory] <> "; " <> ToString[Quotient[totalCPUs, cpus]] <> "x" <> ToString[cpus] <> ")";
        (* threads cannot be set in form.set, only with tform -w *)
        StringJoin[
            header <> "\n"
            ,
            Map[# <> " " <> ToString[setup[#]] <> "\n"&, Select[Keys[$formSetDefaults], # =!= "threads" && setup[#] != $formSetDefaults[#]&]]
        ]
    ];

FormSetContents[___] :=
    Throw[formSetError["invalid percentage, thread count or system information."], formSetError];

(* Physical cores and NUMA nodes from lscpu, total memory from /proc/meminfo, as formset reads
   them; $ProcessorCount, one NUMA node and $SystemMemory where these are not available *)

FormSetSystemInfo[] :=
    Module[{lscpu, cpuInfo, count, cores, nodes, meminfo, memory},
        lscpu =
            If[$OperatingSystem === "Unix",
                Quiet @ RunProcess[{"lscpu"}, ProcessEnvironment -> <|"LANG" -> "C", "LC_ALL" -> "C"|>]
                ,
                $Failed
            ];
        cpuInfo =
            If[AssociationQ[lscpu] && lscpu["ExitCode"] === 0,
                Association @ Cases[StringSplit[StringSplit[StringTrim @ lscpu["StandardOutput"], "\n"], ":", All], {key_, value_, ___} :> (StringTrim[key] -> StringTrim[value])]
                ,
                <||>
            ];
        count[key_] :=
            Replace[Lookup[cpuInfo, key, ""], {n_String /; StringMatchQ[n, DigitCharacter ..] :> FromDigits[n], _ -> None}];
        cores =
            If[IntegerQ[count["Socket(s)"]] && IntegerQ[count["Core(s) per socket"]] && count["Socket(s)"] count["Core(s) per socket"] > 0,
                count["Socket(s)"] count["Core(s) per socket"]
                ,
                $ProcessorCount
            ];
        nodes =
            If[IntegerQ[count["NUMA node(s)"]] && count["NUMA node(s)"] > 0,
                count["NUMA node(s)"]
                ,
                1
            ];
        meminfo =
            If[$OperatingSystem === "Unix",
                Quiet @ ReadString["/proc/meminfo"]
                ,
                $Failed
            ];
        memory =
            Replace[
                If[StringQ[meminfo],
                    StringCases[meminfo, StartOfLine ~~ "MemTotal:" ~~ Whitespace ~~ kB : DigitCharacter .. ~~ Whitespace ~~ "kB" :> 1024 FromDigits[kB]]
                    ,
                    {}
                ],
                {{m_, ___} :> m, _ :> $SystemMemory}
            ];
        <|"TotalCPUs" -> cores, "NUMANodes" -> nodes, "TotalMemory" -> memory|>
    ];

(* Directories in which writing form.set failed in this session; each failure is reported once *)

$formSetFailedDirectories = {};

formSetFailed[dir_String, reason_String] :=
    (
        AppendTo[$formSetFailedDirectories, dir];
        Message[FunKit::formSet, dir, reason]
    );

(* Writes form.set for 100% of the machine's memory into Directory[], as formset -p 100 would.
   Does nothing if form.set exists; on failure, issues FunKit::formSet and writes nothing. The file
   is written under a temporary name and then renamed, so that concurrent kernels neither read a
   partial file nor overwrite each other's. *)

CreateFormSet[] :=
    Module[{dir = Directory[], file, tmpFile, contents, stream},
        file = FileNameJoin[{dir, "form.set"}];
        If[FileExistsQ[file] || MemberQ[$formSetFailedDirectories, dir],
            Return[]
        ];
        contents = Catch[FormSetContents[100, Automatic, FormSetSystemInfo[]], formSetError];
        If[!StringQ[contents],
            formSetFailed[dir, Replace[contents, {formSetError[reason_] :> reason, _ -> "unexpected failure."}]];
            Return[]
        ];
        tmpFile = file <> ".tmp" <> ToString[$ProcessID];
        stream = Quiet @ OpenWrite[tmpFile];
        If[Head[stream] =!= OutputStream,
            formSetFailed[dir, "the directory is not writable."];
            Return[]
        ];
        WriteString[stream, contents];
        Close[stream];
        If[Quiet @ RenameFile[tmpFile, file] === $Failed,
            Quiet @ DeleteFile[tmpFile];
            If[!FileExistsQ[file],
                formSetFailed[dir, "renaming " <> tmpFile <> " failed."]
            ]
        ];
    ];
