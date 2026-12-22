(* CodeInspector check + ResourceDefinition.nb generation/patching + CheckPaclet *)

Needs["CodeInspector`"];

pacletDir = FileNameJoin[{Directory[], "Calc4D"}];
kernelDir = FileNameJoin[{pacletDir, "Kernel"}];
defNBFile = FileNameJoin[{pacletDir, "ResourceDefinition.nb"}];
heroPath = FileNameJoin[{Directory[], "images", "hero.png"}];

(* ── 1. CodeInspector across Calc4D/Kernel/*.wl ── *)

Print["=== CodeInspector ==="];
wlFiles = Sort[FileNames["*.wl", kernelDir]];
totalIssues = 0;
Do[
  Module[{issues, filtered},
    issues = CodeInspect[File[f]];
    filtered = DeleteCases[issues, InspectionObject[_, _, "Formatting", _]];
    If[filtered =!= {},
      Print["Issues in ", FileNameTake[f], " (", Length[filtered], "):"];
      Do[Print["  - ", i], {i, filtered}];
      totalIssues += Length[filtered],
      Print["  OK: ", FileNameTake[f], " (0 issues)"]
    ]
  ],
  {f, wlFiles}
];
Print["Total CodeInspector issues (excluding Formatting): ", totalIssues];

(* ── 2. Generate & patch ResourceDefinition.nb ── *)

Print[""];
Print["=== Generating ResourceDefinition.nb ==="];

Needs["DocumentationBuild`"];
Needs["PacletResource`"];
Needs["PacletResource`DefinitionNotebook`"];
Needs["DefinitionNotebookClient`"];
Needs["Wolfram`PacletCICD`"];

$cid = 50000;
nextCID[] := ($cid += 1);

heroImg = Import[heroPath, "PNG"];
If[!ImageQ[heroImg],
  Print["ERROR: could not load ", heroPath];
  Exit[1]
];
If[Max[ImageDimensions[heroImg]] >= 1500,
  heroImg = ImageResize[heroImg, 1200]
];
Print["Loaded hero image: ", ImageDimensions[heroImg]];

Quiet[
  UsingFrontEnd[
    Block[{DocumentationBuild`Internal`InternalAssetsDirectory = Function[None]},
      Module[{nbo, nb},
        nbo = PacletResource`DefinitionNotebook`GeneratePacletDefinitionNotebook[
          PacletObject[File[pacletDir]],
          <||>
        ];
        nb = Which[
          MatchQ[nbo, _Notebook], nbo,
          MatchQ[nbo, _NotebookObject], Module[{got = NotebookGet[nbo]}, NotebookClose[nbo]; got],
          True, Print["Unexpected GeneratePacletDefinitionNotebook result: ", Head[nbo]]; Exit[1]
        ];
        Export[defNBFile, nb, "NB"];
      ]
    ]
  ],
  {General::shdw}
];

nb = Import[defNBFile, "NB"];

(* Helper to patch cells inside a TemplateGroupName group *)
patchGroup[notebook_, groupName_String, newBodyCells_List] :=
  notebook /. Cell[CellGroupData[{hdr : Cell[___, TaggingRules -> tr_ /; MemberQ[tr, "TemplateGroupName" -> groupName], ___], ___}, st_]] :>
    Cell[CellGroupData[Prepend[newBodyCells, hdr], st]];

(* Patch HeroImage (must be Input cell) *)
nb = patchGroup[nb, "HeroImage", {
  Cell[BoxData[ToBoxes[heroImg, StandardForm]], "Input", CellID -> nextCID[]]
}];

(* Patch MainGuidePage *)
nb = nb /. Cell[body_, "MainGuideChooser", opts___] :>
  Cell[
    body,
    "MainGuideChooser",
    Sequence @@ Replace[
      {opts},
      (TaggingRules -> tr_List) :>
        (TaggingRules -> Append[
          DeleteCases[tr, "MainGuidePageString" -> _],
          "MainGuidePageString" -> "Documentation/English/Guides/Calc4D.nb"
        ]),
      {1}
    ]
  ];

(* Toggle Categories checkboxes *)
targetCats = {"Higher Mathematical Computation", "Visualization & Graphics"};
Do[
  nb = nb /. CheckboxBox[False, {False, cat}] :> CheckboxBox[cat, {False, cat}],
  {cat, targetCats}
];

(* Patch LongDescription — avoid capitalized System symbol names in prose *)
nb = patchGroup[nb, "LongDescription", {
  Cell[
    "Calc4D provides tools for visualizing limits, derivatives, integrals, complex surfaces, and parametric solids in 3D and 4D space. It combines six-plane SO(4) rotations with configurable 4D-to-3D projections (axonometric, tetrahedral, orthographic, or custom matrices), shared-vertex exterior solid meshes, automatic singularity filtering, and both interactive and static composable outputs.",
    "Text",
    CellID -> nextCID[]
  ]
}];

(* Patch Details *)
nb = patchGroup[nb, "Details", {
  Cell[
    "Supports complex functions mapping C to C, parametric mappings from C to C^2, and parametric solids from R^3 to R^3 and R^3 to R^4.",
    "Notes",
    CellID -> nextCID[]
  ],
  Cell[
    "Provides 4D curve and ruled-surface overlays inside epilog specifications with user option precedence over built-in defaults.",
    "Notes",
    CellID -> nextCID[]
  ],
  Cell[
    "Default solid meshing emits only exterior boundary faces using shared vertex arrays for cleaner translucent rendering.",
    "Notes",
    CellID -> nextCID[]
  ],
  Cell[
    "Based on the original Calc4D Mathematica notebook by Robert Ipanaqu\[EAcute]-Chero, Ricardo Velezmoro-Le\[OAcute]n, and Segundo B. Correa-Erazo (Universidad Nacional de Piura, MIT License).",
    "Notes",
    CellID -> nextCID[]
  ]
}];

(* Patch Keywords *)
nb = patchGroup[nb, "Keywords", Map[
  Cell[#, "Item", CellID -> nextCID[]] &,
  {
    "4D visualization",
    "SO(4) rotation",
    "complex functions",
    "parametric surfaces",
    "parametric solids",
    "Riemann surface",
    "isometric projection",
    "calculus visualization"
  }
]];

(* Patch Source/Reference Citation *)
nb = patchGroup[nb, "Source/Reference Citation", {
  Cell[
    "Ipanaqu\[EAcute]-Chero, R., Velezmoro-Le\[OAcute]n, R., Correa-Erazo, S. B., Jim\[EAcute]nez-Vilcherrez, J. K., Navarro-Garrido, A. F. (2026). Calc4D: A Mathematica package for interactive 4D visualization of limits, derivatives and integrals for mappings. SoftwareX.",
    "Item",
    CellID -> nextCID[]
  ],
  Cell[
    TextData[{
      "Original Calc4D-Mathematica repository: ",
      ButtonBox[
        "https://github.com/robertipanaque/Calc4D-Mathematica",
        BaseStyle -> "Hyperlink",
        ButtonData -> {URL["https://github.com/robertipanaque/Calc4D-Mathematica"], None},
        ButtonNote -> "https://github.com/robertipanaque/Calc4D-Mathematica"
      ]
    }],
    "Item",
    CellID -> nextCID[]
  ]
}];

(* Patch Links *)
nb = patchGroup[nb, "Links", {
  Cell[
    TextData[ButtonBox[
      "Original Calc4D-Mathematica repository (Robert Ipanaqu\[EAcute]-Chero)",
      BaseStyle -> "Hyperlink",
      ButtonData -> {URL["https://github.com/robertipanaque/Calc4D-Mathematica"], None},
      ButtonNote -> "https://github.com/robertipanaque/Calc4D-Mathematica"
    ]],
    "Item",
    CellID -> nextCID[]
  ],
  Cell[
    TextData[ButtonBox[
      "Calc4D paclet repository (Arnoud Buzing fork)",
      BaseStyle -> "Hyperlink",
      ButtonData -> {URL["https://github.com/arnoudbuzing/Calc4D"], None},
      ButtonNote -> "https://github.com/arnoudbuzing/Calc4D"
    ]],
    "Item",
    CellID -> nextCID[]
  ]
}];

(* Patch ExampleNotebook with static outputs *)
PacletDirectoryLoad[pacletDir];
Needs["ArnoudBuzing`Calc4D`"];

ex1Code = "Needs[\"ArnoudBuzing`Calc4D`\"]";
ex2Out = ComplexFunctionPlot[
  {Sqrt[z], -Sqrt[z]},
  {z, -1 - I, 1 + I},
  PlotPoints -> {12, 12},
  PlotStyle -> {Directive[RGBColor[0.18, 0.45, 0.78], Opacity[0.72]], Directive[RGBColor[0.92, 0.50, 0.16], Opacity[0.72]]},
  "ShowAxes" -> True,
  "AxesLength" -> 2,
  "RotationAngles" -> {0.55, 0.35, 0.65, 0.25, -0.35, 0.15}
];
ex3Out = SolidPlot4D[
  {u, v, w, u^2 + v^2 + w^2},
  {u, -1, 1}, {v, -1, 1}, {w, -1, 1},
  PlotPoints -> 6,
  PlotStyle -> Directive[RGBColor[0.32, 0.56, 0.78], Opacity[0.55]],
  "ShowAxes" -> True,
  "AxesLength" -> {2, 2, 2.2, 3.8},
  "RotationAngles" -> {0.3, 0.2, 0.45, 0.15, 0, 0}
];

cleanInputBoxes[held_] := Module[{boxes},
  boxes = Block[
    {Graphics3D, Graphics, Labeled, Row, RGBColor, GrayLevel, Hue, CMYKColor},
    Replace[held, HoldComplete[e_] :> MakeBoxes[e, StandardForm]]
  ];
  boxes /. s_String /; StringEndsQ[s, "`"] && StringMatchQ[s, NumberString ~~ "`"] :> StringDrop[s, -1]
];

nb = patchGroup[nb, "ExampleNotebook", {
  Cell["Load the Calc4D paclet:", "Text", CellID -> nextCID[]],
  Cell[BoxData[RowBox[{"Needs", "[", "\"ArnoudBuzing`Calc4D`\"", "]"}]], "Input", CellID -> nextCID[]],
  Cell["Visualize both branches of the complex square root in 4D at a fixed rotation:", "Text", CellID -> nextCID[]],
  Cell[BoxData[cleanInputBoxes[HoldComplete[ComplexFunctionPlot[{Sqrt[z], -Sqrt[z]}, {z, -1 - I, 1 + I}, PlotPoints -> {12, 12}, "ShowAxes" -> True, "AxesLength" -> 2, "RotationAngles" -> {0.55, 0.35, 0.65, 0.25, -0.35, 0.15}]]]], "Input", CellID -> nextCID[]],
  Cell[BoxData[ToBoxes[ex2Out, StandardForm]], "Output", CellID -> nextCID[]],
  Cell["Visualize a 4D paraboloid solid using exterior boundary faces:", "Text", CellID -> nextCID[]],
  Cell[BoxData[cleanInputBoxes[HoldComplete[SolidPlot4D[{u, v, w, u^2 + v^2 + w^2}, {u, -1, 1}, {v, -1, 1}, {w, -1, 1}, PlotPoints -> 6, "ShowAxes" -> True, "AxesLength" -> {2, 2, 2.2, 3.8}, "RotationAngles" -> {0.3, 0.2, 0.45, 0.15, 0, 0}]]]], "Input", CellID -> nextCID[]],
  Cell[BoxData[ToBoxes[ex3Out, StandardForm]], "Output", CellID -> nextCID[]]
}];

Export[defNBFile, nb, "NB"];
Print["Patched ", defNBFile];

(* ── 3. Verify ScrapeResourceInformation ── *)

Print[""];
Print["=== ScrapeResourceInformation ==="];
scraped = Quiet[
  UsingFrontEnd[
    Block[{DocumentationBuild`Internal`InternalAssetsDirectory = Function[None]},
      Module[{nbo, res},
        nbo = DefinitionNotebookClient`OpenTemporaryNotebook[File[defNBFile]];
        res = DefinitionNotebookClient`ScrapeResourceInformation[
          "Paclet", nbo,
          DefinitionNotebookClient`Interactive -> False
        ];
        DefinitionNotebookClient`CloseTemporaryNotebook[nbo];
        res
      ]
    ]
  ],
  {General::shdw}
];

If[AssociationQ[scraped],
  Do[
    Print["  ", k, " -> ", Short[scraped[k], 1]],
    {k, {"Name", "Version", "Description", "MainGuidePage", "Categories", "Keywords", "LongDescription", "Details", "ExternalLinks", "HeroImage"}}
  ];
  Module[{extraKeys = Select[Keys[scraped], StringMatchQ[#, "*Citation*" | "*Reference*" | "*Source*", IgnoreCase -> True] &]},
    If[extraKeys =!= {},
      Print["  -- Citation/Source/Reference keys --"];
      Do[Print["  ", k, " -> ", Short[scraped[k], 2]], {k, extraKeys}]
    ]
  ],
  Print["Scraped result: ", Short[scraped, 2]]
];

(* ── 4. Run CheckPaclet ── *)

Print[""];
Print["=== CheckPaclet ==="];
checkRes = Quiet[
  UsingFrontEnd[
    Block[{DocumentationBuild`Internal`InternalAssetsDirectory = Function[None]},
      Wolfram`PacletCICD`CheckPaclet[File[defNBFile], "FailureCondition" -> None]
    ]
  ],
  {General::shdw}
];
Print[ExportString[checkRes, "RawJSON", "Compact" -> False]];

(* Clean up any stray .paclet file written to Directory[] by CheckPaclet/ScrapeResource *)
Do[DeleteFile[f], {f, FileNames["ArnoudBuzing__Calc4D-*.paclet", Directory[]]}];
