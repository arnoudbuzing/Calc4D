(* Build ArnoudBuzing/Calc4D .paclet archive with documentation *)

Needs["PacletTools`"];
Needs["DocumentationBuild`"];

pacletDir = FileNameJoin[{Directory[], "Calc4D"}];
buildDir = FileNameJoin[{Directory[], "build"}];
staleBuild = FileNameJoin[{buildDir, "ArnoudBuzing__Calc4D"}];
innerBuild = FileNameJoin[{pacletDir, "build"}];

Do[
  If[DirectoryQ[d], DeleteDirectory[d, DeleteContents -> True]],
  {d, {staleBuild, innerBuild}}
];
If[!DirectoryQ[buildDir], CreateDirectory[buildDir, CreateIntermediateDirectories -> True]];

Print["Building paclet from ", pacletDir, " into ", buildDir];
res = Block[
  {DocumentationBuild`Internal`InternalAssetsDirectory = Function[None]},
  PacletBuild[pacletDir, buildDir]
];

Print["PacletBuild result:"];
Print[InputForm[res]];

archives = FileNames["*.paclet", buildDir];
Print["Built archives: ", archives];

If[archives === {},
  Print["ERROR: No .paclet archive produced!"];
  Exit[1]
];

(* Smoke test loading the built paclet *)
builtPacletDir = FileNameJoin[{buildDir, "ArnoudBuzing__Calc4D"}];
If[DirectoryQ[builtPacletDir],
  Print["Smoke-testing built paclet directory: ", builtPacletDir];
  PacletDirectoryUnload[pacletDir];
  PacletDirectoryLoad[builtPacletDir];
  Needs["ArnoudBuzing`Calc4D`"];
  detVal = Det[ArnoudBuzing`Calc4D`RotationMatrix4D[{0.2, 0.3, 0.4, 0.5, 0.1, 0.6}]];
  projVal = ArnoudBuzing`Calc4D`Project4D[{1, 0, 0, 0}, "Orthographic"];
  cfpHead = Head[
    ArnoudBuzing`Calc4D`ComplexFunctionPlot[
      z^2, {z, -1 - I, 1 + I},
      PlotPoints -> {4, 4},
      "RotationAngles" -> {0, 0, 0, 0, 0, 0}
    ]
  ];
  Print["  RotationMatrix4D det = ", detVal];
  Print["  Project4D[{1,0,0,0}, \"Orthographic\"] = ", projVal];
  Print["  CFP static head = ", cfpHead];
  If[Chop[detVal - 1.] =!= 0 || projVal =!= {1, 0, 0} || cfpHead =!= Graphics3D,
    Print["ERROR: Smoke test assertion failed!"];
    Exit[1]
  ];
  Print["Smoke test OK."];
];
