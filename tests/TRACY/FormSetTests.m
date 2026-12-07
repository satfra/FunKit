(* ::Package:: *)

(**********************************************************************************
    Tests for form.set generation (TRACY/FormSet.m)
    Covers: FormSetContents (against the output of formset 1.0.0 for the same system
            parameters), FormSetSystemInfo, CreateFormSet
**********************************************************************************)

tests = {};

$formSetTestSystem = <|"TotalCPUs" -> 16, "NUMANodes" -> 1, "TotalMemory" -> 32771112960|>;

formSetTestContents[percentage_, threads_, system_] :=
    Catch[FunKit`Private`FormSetContents[percentage, threads, system], FunKit`Private`formSetError];

(* Runs f in a fresh temporary directory; returns f's result and the files left there *)

inFreshDirectory[f_] :=
    Module[{dir = CreateDirectory[], result, files},
        SetDirectory[dir];
        result = f[];
        files = FileNameTake /@ FileNames["*"];
        ResetDirectory[];
        DeleteDirectory[dir, DeleteContents -> True];
        {result, files}
    ];

(**********************************************************************************
    FormSetContents: identical to formset 1.0.0 (python formset.py, system information
    replaced by the values given here), apart from the generator name in the header
**********************************************************************************)

AppendTo[
    tests
    ,
    VerificationTest[
        formSetTestContents[100, Automatic, $formSetTestSystem]
        ,
        "# formset 1.0.0 (FunKit port) -p 100 (cpu: 16, mem: 32771112960; total cpu: 16, total mem: 32771112960; 1x16)
compresssize 320000
largesize 6386005935
scratchsize 2128668645
smallextension 1915801780
smallsize 1277201187
sortiosize 8027232
termsinsmall 12772016
threadscratchoutsize 2560000
threadscratchsize 2560000
"
        ,
        TestID -> "FormSetContents: matches formset -p 100 (16 cores, 1 NUMA node)"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        formSetTestContents[50, 4, $formSetTestSystem]
        ,
        "# formset 1.0.0 (FunKit port) -p 50 -n 4 (cpu: 4, mem: 4096389120; total cpu: 16, total mem: 32771112960; 4x4)
compresssize 320000
largesize 522289301
scratchsize 174096433
smallsize 104457860
sortiosize 1015983
termsinsmall 1044592
threadscratchoutsize 2560000
threadscratchsize 2560000
"
        ,
        TestID -> "FormSetContents: matches formset -p 50 -n 4"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        formSetTestContents[100, 1, $formSetTestSystem]
        ,
        "# formset 1.0.0 (FunKit port) -p 100 -n 1 (cpu: 1, mem: 2048194560; total cpu: 16, total mem: 32771112960; 16x1)
compresssize 320000
largesize 627765534
scratchsize 209255178
smallsize 125553106
sortiosize 1118987
termsinsmall 1255536
threadscratchoutsize 2560000
threadscratchsize 2560000
"
        ,
        TestID -> "FormSetContents: matches formset -p 100 -n 1 (no threads)"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        formSetTestContents[75, Automatic, <|"TotalCPUs" -> 64, "NUMANodes" -> 2, "TotalMemory" -> 540431955968|>]
        ,
        "# formset 1.0.0 (FunKit port) -p 75 (cpu: 32, mem: 202661983488; total cpu: 64, total mem: 540431955968; 2x32)
compresssize 320000
largesize 37107006019
scratchsize 12369002006
smallextension 11132101804
smallsize 7421401203
sortiosize 47028501
termsinsmall 74214016
threadscratchoutsize 2560000
threadscratchsize 2560000
"
        ,
        TestID -> "FormSetContents: matches formset -p 75 (64 cores, 2 NUMA nodes: threads of one node)"
    ]
];

(* formset fails here with "2373215735 bytes shortage" *)

AppendTo[
    tests
    ,
    VerificationTest[
        formSetTestContents[10, Automatic, $formSetTestSystem]
        ,
        FunKit`Private`formSetError["FORM's buffers need 2373215735 bytes more than the 3277111296 bytes available."]
        ,
        TestID -> "FormSetContents: too little memory throws formSetError with formset's shortage"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        {formSetTestContents[-5, Automatic, $formSetTestSystem], formSetTestContents[100, 0, $formSetTestSystem], formSetTestContents[100, Automatic, <|"TotalCPUs" -> 16|>]}
        ,
        ConstantArray[FunKit`Private`formSetError["invalid percentage, thread count or system information."], 3]
        ,
        TestID -> "FormSetContents: invalid arguments throw formSetError"
    ]
];

(**********************************************************************************
    FormSetSystemInfo
**********************************************************************************)

AppendTo[
    tests
    ,
    VerificationTest[
        MatchQ[FunKit`Private`FormSetSystemInfo[], KeyValuePattern[{"TotalCPUs" -> _Integer?Positive, "NUMANodes" -> _Integer?Positive, "TotalMemory" -> _Integer?Positive}]]
        ,
        True
        ,
        TestID -> "FormSetSystemInfo: positive core, NUMA node and memory counts"
    ]
];

(**********************************************************************************
    CreateFormSet
**********************************************************************************)

AppendTo[
    tests
    ,
    VerificationTest[
        inFreshDirectory[
            (
                FunKit`Private`CreateFormSet[];
                ReadString["form.set"] === FunKit`Private`FormSetContents[100, Automatic, FunKit`Private`FormSetSystemInfo[]]
            )&
        ]
        ,
        {True, {"form.set"}}
        ,
        TestID -> "CreateFormSet: writes the formset -p 100 setup of this machine into Directory[]"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        inFreshDirectory[
            (
                Export["form.set", "maxtermsize 10000\n", "String"];
                FunKit`Private`CreateFormSet[];
                ReadString["form.set"]
            )&
        ]
        ,
        {"maxtermsize 10000\n", {"form.set"}}
        ,
        TestID -> "CreateFormSet: keeps an existing form.set"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        inFreshDirectory[
            Block[{FunKit`Private`FormSetSystemInfo = <|"TotalCPUs" -> 16, "NUMANodes" -> 1, "TotalMemory" -> 10^8|>&},
                FunKit`Private`CreateFormSet[];
                FunKit`Private`CreateFormSet[]
            ]&
        ]
        ,
        {Null, {}}
        ,
        {FunKit::formSet}
        ,
        TestID -> "CreateFormSet: issues FunKit::formSet once and writes nothing if no setup fits"
    ]
];
