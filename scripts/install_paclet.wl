(* Install ArnoudBuzing/Calc4D locally from build/ and verify loading *)

archive = FileNameJoin[{Directory[], "build", "ArnoudBuzing__Calc4D-1.0.0.paclet"}];
If[!FileExistsQ[archive],
  Print["ERROR: Archive not found at ", archive];
  Exit[1]
];

installed = PacletInstall[archive, ForceVersionInstall -> True];
Print["Installed: ", InputForm[installed]];

found = PacletFind["ArnoudBuzing/Calc4D"];
Print["PacletFind: ", InputForm[found]];
If[found === {},
  Print["ERROR: PacletFind returned empty list after install!"];
  Exit[1]
];

(* Verify loading without PacletDirectoryLoad *)
Needs["ArnoudBuzing`Calc4D`"];
projVal = ArnoudBuzing`Calc4D`Project4D[{1, 0, 0, 0}, "Orthographic"];
detVal = Det[ArnoudBuzing`Calc4D`RotationMatrix4D[{0.2, 0.3, 0.4, 0.5, 0.1, 0.6}]];
Print["Project4D check: ", projVal];
Print["RotationMatrix4D det check: ", detVal];

If[projVal =!= {1, 0, 0} || Chop[detVal - 1.] =!= 0,
  Print["ERROR: Post-install verification failed!"];
  Exit[1]
];

Print["Local paclet install verified successfully."];
