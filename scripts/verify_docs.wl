(* Audit all source and built documentation notebooks for Input GraphicsBox, number marks, and bad Outputs *)

dirs = {
  FileNameJoin[{Directory[], "Calc4D", "Documentation", "English"}],
  FileNameJoin[{Directory[], "build", "ArnoudBuzing__Calc4D", "Documentation", "English"}]
};

badTotal = 0;

Do[
  If[!DirectoryQ[dir],
    Print["ERROR: Missing directory ", dir];
    Exit[1]
  ];
  Print["=== Auditing ", dir, " ==="];
  files = Sort[FileNames["*.nb", dir, Infinity]];
  Print["  Checking ", Length[files], " notebooks"];
  Do[
    Module[{nb = Import[f, "NB"], ins, outs, badInG, badInBt, badOut},
      ins = Cases[nb, Cell[BoxData[b_], "Input", ___] :> b, Infinity];
      outs = Cases[nb, Cell[BoxData[b_], "Output", ___] :> b, Infinity];
      badInG = Count[ins, _?(!FreeQ[#, Graphics3DBox | GraphicsBox] &)];
      badInBt = Count[ins, _?(!FreeQ[#, s_String /; StringEndsQ[s, "`"] && StringMatchQ[s, NumberString ~~ "`"]] &)];
      badOut = Count[
        outs,
        _?(!FreeQ[#, $Failed | Indeterminate | ComplexInfinity | RowBox[{"Axes4D", ___}] | RowBox[{"ComplexFunctionPlot", ___}] | RowBox[{"ComplexParametricFunctionPlot", ___}] | RowBox[{"SolidPlot3D", ___}] | RowBox[{"SolidPlot4D", ___}]] &)
      ];
      If[badInG > 0 || badInBt > 0 || badOut > 0,
        Print["  FAIL ", FileNameTake[f], ": badInGraphics=", badInG, ", badInBackticks=", badInBt, ", badOut=", badOut];
        badTotal += badInG + badInBt + badOut
      ]
    ],
    {f, files}
  ],
  {dir, dirs}
];

Print[""];
If[badTotal > 0,
  Print["Doc audit FAILED with ", badTotal, " issue(s)."];
  Exit[1],
  Print["Doc audit PASSED: 0 bad Input GraphicsBoxes, 0 Input backtick number marks, 0 bad Outputs across all 28 notebooks."]
];
