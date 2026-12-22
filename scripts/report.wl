(* Test runner for ArnoudBuzing/Calc4D *)

PacletDirectoryLoad[FileNameJoin[{Directory[], "Calc4D"}]];
Needs["ArnoudBuzing`Calc4D`"];

format[outcome_String] := Switch[
  outcome,
  "Success", "\:2705",
  "Failure", "\:274c",
  _, "\:26a0"
];

files = If[
  Length[$CommandLine] > 3,
  {Last[$CommandLine]},
  Sort[FileNames["*.wlt", "tests", Infinity]]
];

If[files === {},
  Print["No test files found."];
  Exit[1]
];

report = TestReport[
  files,
  HandlerFunctions -> <|
    "ReportStarted" -> Function[r, Print["Starting test report: " <> r["EventID"]]],
    "ReportCompleted" -> Function[r, Print["Test report completed: " <> r["EventID"]]],
    "FileStarted" -> Function[tf, Print["Starting test file: " <> tf["TestFileName"]]],
    "FileCompleted" -> Function[tf, Print["Test file completed: " <> tf["EventID"]]],
    "TestEvaluated" -> Function[test,
      Module[{obj = test["TestObject"]},
        Print["[" <> format[obj["Outcome"]] <> "] " <> ToString[obj["TestID"]]];
        If[obj["Outcome"] =!= "Success",
          Print["    Outcome: ", obj["Outcome"]];
          Print["    Actual:  ", Short[obj["ActualOutput"], 2]];
          Print["    Expect:  ", Short[obj["ExpectedOutput"], 2]];
          If[obj["ActualMessages"] =!= {},
            Print["    Msgs:    ", obj["ActualMessages"]]
          ];
        ]
      ]
    ]
  |>
];

Print[""];
Print["Summary: ",
  report["TestsSucceededCount"], " succeeded, ",
  report["TestsFailedCount"], " failed, ",
  report["TestsFailedWrongResultsCount"], " wrong results, ",
  report["TestsFailedWithMessagesCount"], " message failures, ",
  report["TestsFailedWithErrorsCount"], " errors"
];

If[report["TestsFailedCount"] > 0, Exit[1], Exit[0]];
