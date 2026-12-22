(* Generate canonical source Reference & Guide documentation notebooks for ArnoudBuzing/Calc4D *)

PacletDirectoryLoad[FileNameJoin[{Directory[], "Calc4D"}]];
Needs["ArnoudBuzing`Calc4D`"];

pacletDir = FileNameJoin[{Directory[], "Calc4D"}];
symDir = FileNameJoin[{pacletDir, "Documentation", "English", "ReferencePages", "Symbols"}];
guideDir = FileNameJoin[{pacletDir, "Documentation", "English", "Guides"}];

Do[
  If[!DirectoryQ[d], CreateDirectory[d, CreateIntermediateDirectories -> True]],
  {d, {symDir, guideDir}}
];

$idCounter = 10000;
nextID[] := ($idCounter += 1);

(* ── Inline formatting helpers ── *)

sysLink[name_String] := ButtonBox[name, BaseStyle -> "Link"];
pacLink[name_String] := ButtonBox[name, BaseStyle -> "Link", ButtonData -> "paclet:ArnoudBuzing/Calc4D/ref/" <> name];
ti[name_String] := StyleBox[name, "TI"];
inlineF[box_] := Cell[BoxData[box], "InlineFormula"];
commaJoin[args_List] := If[args === {}, {}, Drop[Flatten[Map[{#, ",", " "} &, args], 1], -2]];
fnArgs[args_List] := If[Length[args] === 1, First[args], RowBox[commaJoin[args]]];
fnCall[name_String, args_List] := RowBox[{name, "[", fnArgs[args], "]"}];
pacCall[name_String, args_List] := RowBox[{pacLink[name], "[", fnArgs[args], "]"}];
sysCall[name_String, args_List] := RowBox[{sysLink[name], "[", fnArgs[args], "]"}];
strBox[s_String] := "\"" <> s <> "\"";

asParts[s_String] := {s};
asParts[l_List] := l;
prependPrefix[pref_String, parts_List] :=
  If[Length[parts] > 0 && StringQ[First[parts]], Prepend[Rest[parts], pref <> First[parts]], Prepend[parts, pref]];
appendSuffix[parts_List, ""] := parts;
appendSuffix[parts_List, suf_String] :=
  If[Length[parts] > 0 && StringQ[Last[parts]], Append[Most[parts], Last[parts] <> suf], Append[parts, suf]];

makeUsageCell[entries_List] := Module[{n = Length[entries], parts},
  parts = Flatten[
    MapIndexed[
      Function[{e, idx},
        With[{i = First[idx]},
          Join[
            {Cell["   ", "ModInfo"], Cell[BoxData[e[[1]]], "InlineFormula"]},
            appendSuffix[prependPrefix[If[i == 1, " ", ""] <> "\[LineSeparator]", asParts[e[[2]]]], If[i < n, "\n", ""]]
          ]
        ]
      ],
      entries
    ],
    1
  ];
  Cell[TextData[parts], "Usage", CellID -> nextID[]]
];

makeCategorization[entityType_String, uri_String] := Cell[
  CellGroupData[{
    Cell["Metadata", "CategorizationSection", CellID -> nextID[]],
    Cell[entityType, "Categorization", CellLabel -> "Entity Type", CellID -> nextID[]],
    Cell["ArnoudBuzing/Calc4D", "Categorization", CellLabel -> "Paclet Name", CellID -> nextID[]],
    Cell["ArnoudBuzing`Calc4D`", "Categorization", CellLabel -> "Context", CellID -> nextID[]],
    Cell[uri, "Categorization", CellLabel -> "URI", CellID -> nextID[]]
  }, Closed]
];

makeNotesCell[parts_] := Cell[TextData[asParts[parts]], "Notes", CellID -> nextID[]];

makeOptionsTable[rows_List] := Cell[
  BoxData[
    GridBox[
      Map[
        Function[row,
          {
            "",
            Cell[BoxData[row[[1]]], "InlineFormula"],
            Cell[BoxData[row[[2]]], "InlineFormula"],
            Cell[TextData[asParts[row[[3]]]], "TableText"]
          }
        ],
        rows
      ],
      GridBoxDividers -> {"Rows" -> {False, {True}, False}}
    ]
  ],
  "3ColumnTableMod",
  CellID -> nextID[]
];

evalExamplePair[code_String] := Module[{heldExpr, heldList, lineBoxes, inBoxes, res, outBoxes},
  heldExpr = ToExpression[code, InputForm, HoldComplete];
  heldList = List @@ Map[HoldComplete, heldExpr];
  lineBoxes = Map[Replace[#, HoldComplete[e_] :> MakeBoxes[e, StandardForm]] &, heldList];
  inBoxes = If[Length[lineBoxes] === 1, First[lineBoxes], RowBox[Riffle[lineBoxes, "\n"]]];
  res = Quiet[Last[Map[ReleaseHold, heldList]]];
  outBoxes = ToBoxes[res, StandardForm];
  Cell[
    CellGroupData[{
      Cell[BoxData[inBoxes], "Input", CellLabel -> "In[1]:=", CellID -> nextID[]],
      Cell[BoxData[outBoxes], "Output", CellLabel -> "Out[1]=", CellID -> nextID[]]
    }, Open]
  ]
];

makeDelimiter[] := Cell[
  BoxData[InterpretationBox[Cell["\t", "ExampleDelimiter"], $Line = 0; Null]],
  "ExampleDelimiter",
  CellID -> nextID[]
];

makeExamplesSection[examples_List] := Module[{cells},
  cells = Flatten[
    MapIndexed[
      Function[{ex, idx},
        Module[{body = {Cell[TextData[asParts[ex[[1]]]], "ExampleText", CellID -> nextID[]], evalExamplePair[ex[[2]]]}},
          If[First[idx] === 1,
            body,
            {Cell[CellGroupData[Prepend[body, makeDelimiter[]], Open]]}
          ]
        ]
      ],
      examples
    ],
    1
  ];
  Cell[
    CellGroupData[
      Prepend[cells, Cell["Basic Examples", "PrimaryExamplesSection", CellID -> nextID[]]],
      Open
    ]
  ]
];

makeSeeAlso[syms_List] := Cell[
  CellGroupData[{
    Cell["See Also", "SeeAlsoSection", CellID -> nextID[]],
    Cell[
      TextData[
        Riffle[
          Map[Cell[BoxData[pacLink[#]], "InlineFormula"] &, syms],
          StyleBox[" \[FilledVerySmallSquare] ", "InlineSeparator"]
        ]
      ],
      "SeeAlso",
      CellID -> nextID[]
    ]
  }, Open]
];

makeMoreAbout[] := Cell[
  CellGroupData[{
    Cell["More About", "MoreAboutSection", CellID -> nextID[]],
    Cell[
      TextData[
        ButtonBox["Calc4D: 4D Visualization of Mappings", BaseStyle -> "Link", ButtonData -> "paclet:ArnoudBuzing/Calc4D/guide/Calc4D"]
      ],
      "MoreAbout",
      CellID -> nextID[]
    ]
  }, Open]
];

writeSymbolPage[spec_Association] := Module[
  {sym, usage, notes, optRows, examples, seeAlso, objectGroup, cells, nb, path},
  sym = spec["Name"];
  usage = spec["Usage"];
  notes = spec["Notes"];
  optRows = spec["Options"];
  examples = spec["Examples"];
  seeAlso = spec["SeeAlso"];
  objectGroup = Cell[
    CellGroupData[
      Join[
        {Cell[sym, "ObjectName", CellID -> nextID[]], makeUsageCell[usage]},
        Map[makeNotesCell, notes],
        If[optRows === {},
          {},
          {
            makeNotesCell[{"The following options can be given:"}],
            makeOptionsTable[optRows]
          }
        ]
      ],
      Open
    ]
  ];
  cells = {
    makeCategorization["Symbol", "ArnoudBuzing/Calc4D/ref/" <> sym],
    Cell[
      CellGroupData[{
        objectGroup,
        makeExamplesSection[examples],
        makeSeeAlso[seeAlso],
        makeMoreAbout[]
      }, Open]
    ]
  };
  nb = Notebook[
    cells,
    StyleDefinitions -> FrontEnd`FileName[{"Wolfram"}, "FunctionPageStylesExt.nb", CharacterEncoding -> "UTF-8"],
    WindowTitle -> sym,
    TaggingRules -> <|
      "Metadata" -> <|
        "title" -> sym,
        "uri" -> "ArnoudBuzing/Calc4D/ref/" <> sym,
        "context" -> "ArnoudBuzing`Calc4D`",
        "paclet" -> "ArnoudBuzing/Calc4D",
        "type" -> "Symbol"
      |>
    |>
  ];
  path = FileNameJoin[{symDir, sym <> ".nb"}];
  Export[path, nb, "NB"];
  Print["Wrote ", path];
];

(* ── Symbol Reference Specifications (all 12 exported symbols) ── *)

symbolSpecs = {
  <|
    "Name" -> "RotationMatrix4D",
    "Usage" -> {
      {
        fnCall["RotationMatrix4D", {RowBox[{"{", RowBox[commaJoin[Map[ti, {"t1", "t2", "t3", "t4", "t5", "t6"}]]], "}"}]}],
        {"returns the 4\[Times]4 SO(4) rotation matrix formed by plane rotations in the xy, xz, xw, yz, yw, and zw planes."}
      },
      {
        fnCall["RotationMatrix4D", Map[ti, {"t1", "t2", "t3", "t4", "t5", "t6"}]],
        {"accepts the six rotation angles as separate arguments."}
      }
    },
    "Notes" -> {
      {"The six angles correspond to the elementary rotations in the coordinate planes (1,2), (1,3), (1,4), (2,3), (2,4), and (3,4) in that order."},
      {"Exact symbolic angles yield exact orthogonal matrices; machine-precision angles yield machine-precision matrices."},
      {"Use ", inlineF[pacLink["Project4D"]], " to project rotated 4D coordinates into 3D."}
    },
    "Options" -> {},
    "Examples" -> {
      {
        {"Verify that the zero-angle rotation is the 4\[Times]4 identity matrix:"},
        "RotationMatrix4D[{0, 0, 0, 0, 0, 0}]"
      },
      {
        {"Check orthogonality and determinant of an arbitrary SO(4) rotation:"},
        "r = RotationMatrix4D[Pi/4, Pi/3, Pi/6, 0, 0, 0];\n{Chop[N[Transpose[r] . r - IdentityMatrix[4]]], Chop[N[Det[r]]]}"
      }
    },
    "SeeAlso" -> {"Project4D", "Axes4D", "ComplexFunctionPlot", "SolidPlot4D"}
  |>,

  <|
    "Name" -> "Project4D",
    "Usage" -> {
      {
        fnCall["Project4D", {ti["pts"]}],
        {"projects a 4D real vector, complex pair ", inlineF[RowBox[{"{", RowBox[{ti["z"], ",", " ", ti["w"]}], "}"}]], ", or array of 4D points to 3D using the default \"Axonometric\" projection."}
      },
      {
        fnCall["Project4D", {ti["pts"], ti["method"]}],
        {"projects using ", ti["method"], " (\"Axonometric\", \"Tetrahedral\", \"Orthographic\", or a custom 4\[Times]3 numeric matrix)."}
      }
    },
    "Notes" -> {
      {"\"Axonometric\" uses the unit-axis matrix with rows ", inlineF[RowBox[{"{", RowBox[{RowBox[{"-", "1"}], ",", " ", RowBox[{"-", "1"}], ",", " ", RowBox[{"-", "1"}]}], "}"}]], "/", inlineF[sysCall["Sqrt", {"3"}]], " and the three standard 3D basis vectors. Its Gram matrix satisfies ", inlineF[RowBox[{SuperscriptBox["M", "T"], "M", " ", "==", " ", RowBox[{FractionBox["1", "3"], RowBox[{"(", RowBox[{"3", "I", " ", "+", " ", "J"}], ")"}]}]}]], " (singular values ", inlineF[RowBox[{sysCall["Sqrt", {"2"}], ",", " ", "1", ",", " ", "1"}]], ")."},
      {"\"Tetrahedral\" is a true scaled orthogonal projection with equal pairwise axis angles ", inlineF[sysCall["ArcCos", {RowBox[{"-", FractionBox["1", "3"]}]}]], " and Gram matrix ", inlineF[RowBox[{FractionBox["4", "3"], "I"}]], "."},
      {"\"Orthographic\" drops the fourth coordinate."}
    },
    "Options" -> {},
    "Examples" -> {
      {
        {"Project a 4D point with the default axonometric projection:"},
        "Project4D[{1., 0., 0., 0.}]"
      },
      {
        {"Compare \"Tetrahedral\" and \"Orthographic\" projections of a complex pair:"},
        "{Project4D[{1 + 2 I, 3 + 4 I}, \"Orthographic\"], N[Project4D[{1, 0, 0, 0}, \"Tetrahedral\"]]}"
      }
    },
    "SeeAlso" -> {"RotationMatrix4D", "Axes4D", "ComplexFunctionPlot", "SolidPlot4D"}
  |>,

  <|
    "Name" -> "Axes4D",
    "Usage" -> {
      {
        fnCall["Axes4D", {ti["len"]}],
        {"returns ", inlineF[sysLink["Graphics3D"]], " primitives for four labeled coordinate axes of length ", ti["len"], " projected from 4D."}
      },
      {
        fnCall["Axes4D", {ti["len"], ti["rMat"]}],
        {"applies the 4\[Times]4 rotation matrix ", ti["rMat"], " before projecting."}
      },
      {
        fnCall["Axes4D", {RowBox[{"{", RowBox[commaJoin[Map[ti, {"a1", "a2", "a3", "a4"}]]], "}"}], ti["rMat"], ti["opts"]}],
        {"draws axes of individual lengths with specified options."}
      }
    },
    "Notes" -> {
      {"Axis line styles are grouped inside a local ", inlineF[sysLink["Directive"]], " block so styles such as ", inlineF[sysLink["Dashed"]], " never leak onto subsequent graphics primitives."},
      {inlineF[sysLink["AxesOrigin"]], " accepts either a 4-element real vector or a 2-element complex pair."}
    },
    "Options" -> {
      {sysLink["AxesLabel"], RowBox[{"{", RowBox[{strBox["x"], ",", " ", strBox["y"], ",", " ", strBox["z"], ",", " ", strBox["\[Xi]"]}], "}"}], {"labels for the four projected axes, or ", inlineF[sysLink["None"]], "."}},
      {sysLink["AxesStyle"], sysCall["Directive", {sysLink["Black"]}], {"graphics style applied to the axis lines."}},
      {sysLink["LabelStyle"], sysCall["Directive", {"14", sysLink["Italic"], RowBox[{sysLink["FontFamily"], "->", strBox["Times"]}]}], {"style applied to the axis labels."}},
      {sysLink["AxesOrigin"], RowBox[{"{", RowBox[{"0", ",", " ", "0", ",", " ", "0", ",", " ", "0"}], "}"}], {"origin in 4D real or 2D complex coordinates."}},
      {strBox["ProjectionMethod"], strBox["Axonometric"], {"4D-to-3D projection method passed to ", inlineF[pacLink["Project4D"]], "."}}
    },
    "Examples" -> {
      {
        {"Display rotated 4D axes inside Graphics3D:"},
        "Graphics3D[Axes4D[1.5, RotationMatrix4D[{0.3, 0.2, 0.5, 0, 0, 0}]], Boxed -> False]"
      },
      {
        {"Use custom labels, dashed style, and a tetrahedral projection:"},
        "Graphics3D[Axes4D[{1, 1.5, 1.5, 2}, IdentityMatrix[4], AxesLabel -> {\"u\", \"v\", \"w\", \"t\"}, AxesStyle -> Directive[Red, Dashed], \"ProjectionMethod\" -> \"Tetrahedral\"], Boxed -> False]"
      }
    },
    "SeeAlso" -> {"Project4D", "RotationMatrix4D", "ComplexFunctionPlot", "SolidPlot4D"}
  |>,

  <|
    "Name" -> "MakeMesh",
    "Usage" -> {
      {
        fnCall["MakeMesh", {ti["vl"]}],
        {"converts a 2D array of 3D points ", ti["vl"], " into a list of finite quadrilateral vertex lists."}
      }
    },
    "Notes" -> {
      {"Quadrilaterals containing any non-real or non-finite vertex (such as ", inlineF[sysLink["Indeterminate"]], " or ", inlineF[sysLink["ComplexInfinity"]], ") are automatically skipped."},
      {"Returns ", inlineF[RowBox[{"{", "}"}]], " when the grid has fewer than 2 rows or 2 columns."}
    },
    "Options" -> {},
    "Examples" -> {
      {
        {"Build quadrilateral vertex lists from a 3\[Times]4 point grid:"},
        "grid = Table[{i, j, 0.2 * i * j}, {i, 3}, {j, 4}];\nLength[MakeMesh[grid]]"
      },
      {
        {"Verify that non-finite vertices are omitted cleanly:"},
        "grid = Table[{i, j, If[i == 2 && j == 2, Indeterminate, 0]}, {i, 3}, {j, 3}];\nLength[MakeMesh[grid]]"
      }
    },
    "SeeAlso" -> {"MakePolygons", "MakePolyhedrons"}
  |>,

  <|
    "Name" -> "MakePolygons",
    "Usage" -> {
      {
        fnCall["MakePolygons", {ti["vl"]}],
        {"converts a 2D array of 3D points ", ti["vl"], " into a list of ", inlineF[sysLink["Polygon"]], " primitives."}
      }
    },
    "Notes" -> {
      {"Delegates directly to ", inlineF[pacLink["MakeMesh"]], " and wraps each finite quadrilateral in ", inlineF[sysLink["Polygon"]], "."}
    },
    "Options" -> {},
    "Examples" -> {
      {
        {"Render a saddle surface grid with MakePolygons:"},
        "grid = Table[{x, y, x * y}, {x, -1, 1, 0.25}, {y, -1, 1, 0.25}];\nGraphics3D[{LightBlue, MakePolygons[grid]}, Lighting -> \"Neutral\"]"
      }
    },
    "SeeAlso" -> {"MakeMesh", "MakePolyhedrons"}
  |>,

  <|
    "Name" -> "MakePolyhedrons",
    "Usage" -> {
      {
        fnCall["MakePolyhedrons", {ti["vl"]}],
        {"converts a 3D array of 3D points ", ti["vl"], " into a ", inlineF[sysLink["GraphicsComplex"]], " solid mesh using shared vertices."}
      },
      {
        fnCall["MakePolyhedrons", {ti["vl"], ti["opts"]}],
        {"supports the ", inlineF[strBox["IncludeInteriorFaces"]], " option."}
      }
    },
    "Notes" -> {
      {"By default, only exterior boundary faces are emitted, eliminating hidden interior polygons and improving translucent rendering quality and speed. For a 10\[Times]10\[Times]10 grid, this yields 1000 shared vertices and 486 boundary quads instead of 5832 vertices and 4374 quads."},
      {"Setting ", inlineF[RowBox[{strBox["IncludeInteriorFaces"], "->", sysLink["True"]}]], " emits each unique interior slice face exactly once."}
    },
    "Options" -> {
      {strBox["IncludeInteriorFaces"], sysLink["False"], {"whether to include internal slice faces in addition to exterior boundary faces."}}
    },
    "Examples" -> {
      {
        {"Construct a boundary-only solid mesh on a 10\[Times]10\[Times]10 grid:"},
        "grid = Table[{u, v, w}, {u, 10}, {v, 10}, {w, 10}];\ngc = MakePolyhedrons[grid];\n{Length[First[gc]], Length[gc[[2, 1]]]}"
      },
      {
        {"Compare with interior slice faces included:"},
        "grid = Table[{u, v, w}, {u, 10}, {v, 10}, {w, 10}];\ngc = MakePolyhedrons[grid, \"IncludeInteriorFaces\" -> True];\n{Length[First[gc]], Length[gc[[2, 1]]]}"
      }
    },
    "SeeAlso" -> {"SolidPlot3D", "SolidPlot4D", "MakeMesh", "MakePolygons"}
  |>,

  <|
    "Name" -> "Curve4D",
    "Usage" -> {
      {
        fnCall["Curve4D", {ti["expr"], RowBox[{"{", RowBox[{ti["t"], ",", " ", ti["tmin"], ",", " ", ti["tmax"]}], "}"}], ti["opts"]}],
        {"represents a parametric curve in 4D inside the ", inlineF[sysLink["Epilog"]], " option of ", inlineF[pacLink["ComplexFunctionPlot"]], " and ", inlineF[pacLink["ComplexParametricFunctionPlot"]], "."}
      }
    },
    "Notes" -> {
      {ti["expr"], " may evaluate to either a 2-element complex pair ", inlineF[RowBox[{"{", RowBox[{ti["z"], ",", " ", ti["w"]}], "}"}]], " or a 4-element real vector."},
      {"User-supplied ", inlineF[sysLink["ParametricPlot3D"]], " options take precedence over built-in defaults."}
    },
    "Options" -> {},
    "Examples" -> {
      {
        {"Overlay the unit-circle image curve on ", inlineF[RowBox[{SuperscriptBox["z", "2"]}]], ":"},
        "ComplexFunctionPlot[z^2, {z, -1 - I, 1 + I}, PlotPoints -> {10, 10}, \"RotationAngles\" -> {0.3, -0.2, 0.4, 0, 0, 0}, Epilog -> {Curve4D[{Exp[I * t], Exp[2 * I * t]}, {t, 0, 2 * Pi}, PlotStyle -> Directive[Red, Thick]]}]"
      }
    },
    "SeeAlso" -> {"RuledSurface4D", "ComplexFunctionPlot", "ComplexParametricFunctionPlot"}
  |>,

  <|
    "Name" -> "RuledSurface4D",
    "Usage" -> {
      {
        fnCall["RuledSurface4D", {ti["expr"], RowBox[{"{", RowBox[{ti["t"], ",", " ", ti["tmin"], ",", " ", ti["tmax"]}], "}"}], RowBox[{"{", RowBox[{ti["s"], ",", " ", ti["smin"], ",", " ", ti["smax"]}], "}"}], ti["opts"]}],
        {"represents a parametric surface in 4D inside the ", inlineF[sysLink["Epilog"]], " option of ", inlineF[pacLink["ComplexFunctionPlot"]], " and ", inlineF[pacLink["ComplexParametricFunctionPlot"]], "."}
      }
    },
    "Notes" -> {
      {ti["expr"], " may evaluate to either a 2-element complex pair or a 4-element real vector."},
      {"User options such as ", inlineF[sysLink["PlotStyle"]], ", ", inlineF[sysLink["Mesh"]], ", and ", inlineF[sysLink["MaxRecursion"]], " override the defaults."}
    },
    "Options" -> {},
    "Examples" -> {
      {
        {"Add a translucent tangent plane patch in 4D:"},
        "alpha[z_] := {Cos[z], Sin[z]};\nz0 = 0.5 - 0.5 I;\nComplexParametricFunctionPlot[alpha[z], {z, -1 - I, 1 + I}, PlotPoints -> {12, 12}, \"RotationAngles\" -> {0.4, 0.2, 0.5, 0.1, 0, 0}, Epilog -> {RuledSurface4D[alpha[z0] + (t + I * s) * alpha'[z0], {t, -0.8, 0.8}, {s, -0.8, 0.8}, PlotStyle -> Directive[Orange, Opacity[0.65]], Mesh -> 4]}]"
      }
    },
    "SeeAlso" -> {"Curve4D", "ComplexFunctionPlot", "ComplexParametricFunctionPlot"}
  |>,

  <|
    "Name" -> "ComplexFunctionPlot",
    "Usage" -> {
      {
        fnCall["ComplexFunctionPlot", {ti["f"], RowBox[{"{", RowBox[{ti["z"], ",", " ", ti["zmin"], ",", " ", ti["zmax"]}], "}"}]}],
        {"plots the complex function ", ti["f"], " as a surface ", inlineF[RowBox[{"{", RowBox[{sysCall["Re", {ti["z"]}], ",", " ", sysCall["Im", {ti["z"]}], ",", " ", sysCall["Re", {ti["f"]}], ",", " ", sysCall["Im", {ti["f"]}]}], "}"}]], " in 4D projected to 3D."}
      },
      {
        fnCall["ComplexFunctionPlot", {RowBox[{"{", RowBox[{SubscriptBox[ti["f"], "1"], ",", " ", SubscriptBox[ti["f"], "2"], ",", " ", "\[Ellipsis]"}], "}"}], RowBox[{"{", RowBox[{ti["z"], ",", " ", ti["zmin"], ",", " ", ti["zmax"]}], "}"}], ti["opts"]}],
        {"plots several complex functions simultaneously with specified options."}
      }
    },
    "Notes" -> {
      {"Has attribute ", inlineF[sysLink["HoldAll"]], " so pre-assigned values of the variable ", ti["z"], " do not interfere with evaluation."},
      {inlineF[sysLink["PlotPoints"]], " accepts an integer ", ti["n"], ", a pair ", inlineF[RowBox[{"{", RowBox[{ti["nx"], ",", " ", ti["ny"]}], "}"}]], ", or legacy complex notation ", inlineF[RowBox[{ti["nx"], " + ", "I", " ", ti["ny"]}]], "."},
      {"Singularities such as ", inlineF[RowBox[{"1/", "z"}]], " at ", inlineF[RowBox[{"z", "==", "0"}]], " are filtered automatically without injecting ", inlineF[sysLink["ComplexInfinity"]], " into polygons."},
      {"Set ", inlineF[RowBox[{strBox["RotationAngles"], "->", RowBox[{"{", RowBox[{SubscriptBox["\[Theta]", "1"], ",", " ", "\[Ellipsis]", ",", " ", SubscriptBox["\[Theta]", "6"]}], "}"}]}]], " to return a static composable ", inlineF[sysLink["Graphics3D"]], " instead of an interactive ", inlineF[sysLink["Manipulate"]], "."}
    },
    "Options" -> {
      {sysLink["PlotPoints"], RowBox[{"{", RowBox[{"15", ",", " ", "15"}], "}"}], {"grid subdivisions in the real and imaginary directions."}},
      {sysLink["PlotStyle"], sysLink["Automatic"], {"style or list of styles for the plotted surfaces."}},
      {sysLink["Mesh"], sysLink["All"], {"whether to draw polygon edge mesh lines (", inlineF[sysLink["All"]], " or ", inlineF[sysLink["None"]], ")."}},
      {sysLink["MeshStyle"], sysLink["Gray"], {"style for mesh edges."}},
      {strBox["ShowAxes"], sysLink["False"], {"whether to display projected 4D coordinate axes."}},
      {strBox["AxesLength"], "1", {"scalar or 4-element list of axis lengths."}},
      {strBox["RotationAngles"], sysLink["Automatic"], {"6 real SO(4) rotation angles for static output, or ", inlineF[sysLink["Automatic"]], " for an interactive ", inlineF[sysLink["Manipulate"]], "."}},
      {strBox["ProjectionMethod"], strBox["Axonometric"], {"projection method passed to ", inlineF[pacLink["Project4D"]], "."}},
      {sysLink["Epilog"], sysLink["None"], {"list of 4D graphics primitives, ", inlineF[pacLink["Curve4D"]], ", or ", inlineF[pacLink["RuledSurface4D"]], " objects."}}
    },
    "Examples" -> {
      {
        {"Plot ", inlineF[SuperscriptBox["z", "2"]], " at a fixed 4D rotation angle with labeled axes:"},
        "ComplexFunctionPlot[z^2, {z, -1 - I, 1 + I}, PlotPoints -> {12, 12}, \"ShowAxes\" -> True, \"AxesLength\" -> 2, \"RotationAngles\" -> {0.35, -0.25, 0.4, 0, 0, 0}]"
      },
      {
        {"Plot both branches of ", inlineF[sysCall["Sqrt", {"z"}]], " with translucent styles:"},
        "ComplexFunctionPlot[{Sqrt[z], -Sqrt[z]}, {z, -1 - I, 1 + I}, PlotPoints -> {14, 14}, PlotStyle -> {Directive[RGBColor[0.18, 0.45, 0.78], Opacity[0.72]], Directive[RGBColor[0.92, 0.50, 0.16], Opacity[0.72]]}, \"ShowAxes\" -> True, \"AxesLength\" -> 2, \"RotationAngles\" -> {0.55, 0.35, 0.65, 0.25, -0.35, 0.15}]"
      },
      {
        {"Handle the pole of ", inlineF[RowBox[{"1/", "z"}]], " cleanly even on an even grid:"},
        "ComplexFunctionPlot[1/z, {z, -1.5 - 1.5 I, 1.5 + 1.5 I}, PlotPoints -> {16, 16}, PlotRange -> {{-3, 3}, {-3, 3}, {-3, 3}}, \"ShowAxes\" -> True, \"AxesLength\" -> 2, \"RotationAngles\" -> {0.3, 0.35, 0.2, 0, 0, 0}]"
      }
    },
    "SeeAlso" -> {"ComplexParametricFunctionPlot", "Curve4D", "RuledSurface4D", "Axes4D", "Project4D"}
  |>,

  <|
    "Name" -> "ComplexParametricFunctionPlot",
    "Usage" -> {
      {
        fnCall["ComplexParametricFunctionPlot", {RowBox[{"{", RowBox[{SubscriptBox[ti["f"], "1"], ",", " ", SubscriptBox[ti["f"], "2"]}], "}"}], RowBox[{"{", RowBox[{ti["z"], ",", " ", ti["zmin"], ",", " ", ti["zmax"]}], "}"}]}],
        {"plots a parametric complex mapping from \[DoubleStruckCapitalC] to \[DoubleStruckCapitalC]^2 in 4D projected to 3D."}
      },
      {
        fnCall["ComplexParametricFunctionPlot", {RowBox[{"{", RowBox[{RowBox[{"{", RowBox[{SubscriptBox[ti["f"], "1"], ",", " ", SubscriptBox[ti["f"], "2"]}], "}"}], ",", " ", "\[Ellipsis]"}], "}"}], RowBox[{"{", RowBox[{ti["z"], ",", " ", ti["zmin"], ",", " ", ti["zmax"]}], "}"}], ti["opts"]}],
        {"plots multiple complex parametric surfaces simultaneously."}
      }
    },
    "Notes" -> {
      {"Shares the same ", inlineF[sysLink["HoldAll"]], " behavior, ", inlineF[sysLink["PlotPoints"]], " formats, singularity filtering, ", inlineF[sysLink["Epilog"]], " DSL, and ", inlineF[strBox["RotationAngles"]], " static/interactive control as ", inlineF[pacLink["ComplexFunctionPlot"]], "."}
    },
    "Options" -> {
      {sysLink["PlotPoints"], RowBox[{"{", RowBox[{"15", ",", " ", "15"}], "}"}], {"grid subdivisions in the real and imaginary directions."}},
      {sysLink["PlotStyle"], sysLink["Automatic"], {"style or list of styles for the plotted surfaces."}},
      {strBox["ShowAxes"], sysLink["False"], {"whether to display projected 4D coordinate axes."}},
      {strBox["AxesLength"], "1", {"scalar or 4-element list of axis lengths."}},
      {strBox["RotationAngles"], sysLink["Automatic"], {"6 real SO(4) rotation angles for static output, or ", inlineF[sysLink["Automatic"]], " for an interactive ", inlineF[sysLink["Manipulate"]], "."}},
      {strBox["ProjectionMethod"], strBox["Axonometric"], {"projection method passed to ", inlineF[pacLink["Project4D"]], "."}},
      {sysLink["Epilog"], sysLink["None"], {"list of 4D graphics primitives, ", inlineF[pacLink["Curve4D"]], ", or ", inlineF[pacLink["RuledSurface4D"]], " objects."}}
    },
    "Examples" -> {
      {
        {"Visualize the complex circle ", inlineF[RowBox[{"{", RowBox[{sysCall["Cos", {"z"}], ",", " ", sysCall["Sin", {"z"}]}], "}"}]], ":"},
        "ComplexParametricFunctionPlot[{Cos[z], Sin[z]}, {z, -Pi - (Pi/2)*I, Pi + (Pi/2)*I}, PlotPoints -> {24, 12}, \"ShowAxes\" -> True, \"AxesLength\" -> 3, \"RotationAngles\" -> {0.4, 0.2, 0.45, 0.1, 0, 0}]"
      },
      {
        {"Visualize two parametric complex surfaces together:"},
        "ComplexParametricFunctionPlot[{{Cos[z], Sin[z]}, {z, z^2}}, {z, -1 - I, 1 + I}, PlotPoints -> {12, 12}, \"RotationAngles\" -> {0.3, 0.25, 0.35, 0, 0, 0}]"
      }
    },
    "SeeAlso" -> {"ComplexFunctionPlot", "Curve4D", "RuledSurface4D", "Axes4D", "RotationMatrix4D"}
  |>,

  <|
    "Name" -> "SolidPlot3D",
    "Usage" -> {
      {
        fnCall["SolidPlot3D", {ti["f"], RowBox[{"{", RowBox[{ti["u"], ",", " ", SubscriptBox[ti["u"], "0"], ",", " ", SubscriptBox[ti["u"], "1"]}], "}"}], RowBox[{"{", RowBox[{ti["v"], ",", " ", SubscriptBox[ti["v"], "0"], ",", " ", SubscriptBox[ti["v"], "1"]}], "}"}], RowBox[{"{", RowBox[{ti["w"], ",", " ", SubscriptBox[ti["w"], "0"], ",", " ", SubscriptBox[ti["w"], "1"]}], "}"}], ti["opts"]}],
        {"plots one or more parametric solids ", inlineF[RowBox[{"F", ":", " ", "\[DoubleStruckCapitalR]^3", " -> ", "\[DoubleStruckCapitalR]^3"}]], "."}
      }
    },
    "Notes" -> {
      {"Has attribute ", inlineF[sysLink["HoldAll"]], " so pre-assigned values of ", ti["u"], ", ", ti["v"], ", or ", ti["w"], " do not interfere."},
      {"Uses ", inlineF[pacLink["MakePolyhedrons"]], " to emit only exterior boundary faces by default, producing clean translucent solids."}
    },
    "Options" -> {
      {sysLink["PlotPoints"], RowBox[{"{", RowBox[{"10", ",", " ", "10", ",", " ", "10"}], "}"}], {"integer >= 2, triple ", inlineF[RowBox[{"{", RowBox[{SubscriptBox[ti["d"], "1"], ",", " ", SubscriptBox[ti["d"], "2"], ",", " ", SubscriptBox[ti["d"], "3"]}], "}"}]], ", or list of triples."}},
      {sysLink["PlotStyle"], sysLink["Automatic"], {"style or list of styles for the plotted solids."}},
      {strBox["IncludeInteriorFaces"], sysLink["False"], {"whether to include internal slice faces."}}
    },
    "Examples" -> {
      {
        {"Plot two translucent 3D parametric solids:"},
        "SolidPlot3D[{{u, v, w}, {u * v + 1.5, u + w, v + w}}, {u, -1, 1}, {v, -1, 1}, {w, -1, 1}, PlotPoints -> {{8, 8, 8}, {6, 6, 6}}, PlotStyle -> {Directive[Red, Opacity[0.5]], Directive[Blue, Opacity[0.5]]}, Boxed -> False]"
      }
    },
    "SeeAlso" -> {"SolidPlot4D", "MakePolyhedrons"}
  |>,

  <|
    "Name" -> "SolidPlot4D",
    "Usage" -> {
      {
        fnCall["SolidPlot4D", {ti["f"], RowBox[{"{", RowBox[{ti["u"], ",", " ", SubscriptBox[ti["u"], "0"], ",", " ", SubscriptBox[ti["u"], "1"]}], "}"}], RowBox[{"{", RowBox[{ti["v"], ",", " ", SubscriptBox[ti["v"], "0"], ",", " ", SubscriptBox[ti["v"], "1"]}], "}"}], RowBox[{"{", RowBox[{ti["w"], ",", " ", SubscriptBox[ti["w"], "0"], ",", " ", SubscriptBox[ti["w"], "1"]}], "}"}], ti["opts"]}],
        {"plots one or more parametric solids ", inlineF[RowBox[{"F", ":", " ", "\[DoubleStruckCapitalR]^3", " -> ", "\[DoubleStruckCapitalR]^4"}]], " projected into 3D."}
      }
    },
    "Notes" -> {
      {"Precomputes 4D vertex grids and face topology once so interactive rotation multiplies only a single matrix per frame."},
      {"Has attribute ", inlineF[sysLink["HoldAll"]], " and does not leak global symbols during rotation."},
      {"Set ", inlineF[RowBox[{strBox["RotationAngles"], "->", RowBox[{"{", RowBox[{SubscriptBox["\[Theta]", "1"], ",", " ", "\[Ellipsis]", ",", " ", SubscriptBox["\[Theta]", "6"]}], "}"}]}]], " for a static composable ", inlineF[sysLink["Graphics3D"]], " output."}
    },
    "Options" -> {
      {sysLink["PlotPoints"], RowBox[{"{", RowBox[{"10", ",", " ", "10", ",", " ", "10"}], "}"}], {"integer >= 2, triple ", inlineF[RowBox[{"{", RowBox[{SubscriptBox[ti["d"], "1"], ",", " ", SubscriptBox[ti["d"], "2"], ",", " ", SubscriptBox[ti["d"], "3"]}], "}"}]], ", or list of triples."}},
      {sysLink["PlotStyle"], sysLink["Automatic"], {"style or list of styles for the plotted solids."}},
      {strBox["IncludeInteriorFaces"], sysLink["False"], {"whether to include internal slice faces."}},
      {strBox["ShowAxes"], sysLink["False"], {"whether to display projected 4D coordinate axes."}},
      {strBox["AxesLength"], "1", {"scalar or 4-element list of axis lengths."}},
      {strBox["RotationAngles"], sysLink["Automatic"], {"6 real SO(4) rotation angles for static output, or ", inlineF[sysLink["Automatic"]], " for an interactive ", inlineF[sysLink["Manipulate"]], "."}},
      {strBox["ProjectionMethod"], strBox["Axonometric"], {"projection method passed to ", inlineF[pacLink["Project4D"]], "."}}
    },
    "Examples" -> {
      {
        {"Plot a 4D paraboloid solid at a fixed rotation angle:"},
        "SolidPlot4D[{u, v, w, u^2 + v^2 + w^2}, {u, -1, 1}, {v, -1, 1}, {w, -1, 1}, PlotPoints -> 7, PlotStyle -> Directive[RGBColor[0.32, 0.56, 0.78], Opacity[0.55]], \"ShowAxes\" -> True, \"AxesLength\" -> {2, 2, 2.2, 3.8}, \"RotationAngles\" -> {0.3, 0.2, 0.45, 0.15, 0, 0}]"
      }
    },
    "SeeAlso" -> {"SolidPlot3D", "MakePolyhedrons", "Axes4D", "RotationMatrix4D", "Project4D"}
  |>
};

Do[writeSymbolPage[spec], {spec, symbolSpecs}];

(* ── Guide Page ── *)

guideEntry[sym_String, desc_String] := Cell[
  TextData[{
    Cell[TextData[pacLink[sym]], "InlineFunctionSans"],
    " \[LongDash] ",
    desc
  }],
  "GuideText",
  CellID -> nextID[]
];

guideNB = Notebook[
  {
    makeCategorization["Guide", "ArnoudBuzing/Calc4D/guide/Calc4D"],
    Cell[
      CellGroupData[{
        Cell["Calc4D: 4D Visualization of Mappings", "GuideTitle", CellID -> nextID[]],
        Cell["Interactive geometric visualization of complex functions, parametric surfaces, and solids in 3D and 4D via SO(4) rotations and configurable 4D-to-3D projections.", "GuideAbstract", CellID -> nextID[]],

        Cell[CellGroupData[{
          Cell["Complex Surface Plots", "GuideFunctionsSection", CellID -> nextID[]],
          guideEntry["ComplexFunctionPlot", "visualize complex functions f: \[DoubleStruckCapitalC] -> \[DoubleStruckCapitalC] in 4D"],
          guideEntry["ComplexParametricFunctionPlot", "visualize parametric mappings \[Alpha]: \[DoubleStruckCapitalC] -> \[DoubleStruckCapitalC]^2 in 4D"],
          guideEntry["Curve4D", "overlay parametric 4D curves inside Epilog"],
          guideEntry["RuledSurface4D", "overlay parametric 4D surfaces inside Epilog"]
        }, Open]],

        Cell[CellGroupData[{
          Cell["Parametric Solid Plots", "GuideFunctionsSection", CellID -> nextID[]],
          guideEntry["SolidPlot3D", "visualize parametric solids F: \[DoubleStruckCapitalR]^3 -> \[DoubleStruckCapitalR]^3"],
          guideEntry["SolidPlot4D", "visualize parametric solids F: \[DoubleStruckCapitalR]^3 -> \[DoubleStruckCapitalR]^4 projected to 3D"]
        }, Open]],

        Cell[CellGroupData[{
          Cell["4D Rotations, Projections & Axes", "GuideFunctionsSection", CellID -> nextID[]],
          guideEntry["RotationMatrix4D", "construct 4\[Times]4 SO(4) rotation matrices from six plane angles"],
          guideEntry["Project4D", "project 4D real or complex coordinates to 3D"],
          guideEntry["Axes4D", "draw projected 4D coordinate axes with scoped styles"]
        }, Open]],

        Cell[CellGroupData[{
          Cell["Mesh Construction Utilities", "GuideFunctionsSection", CellID -> nextID[]],
          guideEntry["MakeMesh", "convert a 2D point grid into finite quadrilateral lists"],
          guideEntry["MakePolygons", "convert a 2D point grid into Polygon primitives"],
          guideEntry["MakePolyhedrons", "convert a 3D point grid into a shared-vertex GraphicsComplex solid mesh"]
        }, Open]],

        Cell[CellGroupData[{
          Cell["Citation", "GuideFunctionsSection", CellID -> nextID[]],
          Cell[
            "If you use this package, please cite: Ipanaqu\[EAcute]-Chero, R., Velezmoro-Le\[OAcute]n, R., Correa-Erazo, S. B., Jim\[EAcute]nez-Vilcherrez, J. K., Navarro-Garrido, A. F. (2026). Calc4D: A Mathematica package for interactive 4D visualization of limits, derivatives and integrals for mappings. SoftwareX.",
            "GuideText",
            CellID -> nextID[]
          ]
        }, Open]],

        Cell[CellGroupData[{
          Cell["Related Links", "GuideRelatedLinksSection", CellID -> nextID[]],
          Cell[
            TextData[ButtonBox[
              "Original Calc4D-Mathematica Repository (GitHub)",
              BaseStyle -> "Hyperlink",
              ButtonData -> {URL["https://github.com/robertipanaque/Calc4D-Mathematica"], None},
              ButtonNote -> "https://github.com/robertipanaque/Calc4D-Mathematica"
            ]],
            "GuideRelatedLinks",
            CellID -> nextID[]
          ],
          Cell[
            TextData[ButtonBox[
              "Calc4D Paclet Fork (GitHub)",
              BaseStyle -> "Hyperlink",
              ButtonData -> {URL["https://github.com/arnoudbuzing/Calc4D"], None},
              ButtonNote -> "https://github.com/arnoudbuzing/Calc4D"
            ]],
            "GuideRelatedLinks",
            CellID -> nextID[]
          ]
        }, Open]]
      }, Open]
    ]
  },
  StyleDefinitions -> FrontEnd`FileName[{"Wolfram"}, "GuidePageStylesExt.nb", CharacterEncoding -> "UTF-8"],
  WindowTitle -> "Calc4D",
  TaggingRules -> <|
    "Metadata" -> <|
      "title" -> "Calc4D",
      "uri" -> "ArnoudBuzing/Calc4D/guide/Calc4D",
      "context" -> "ArnoudBuzing`Calc4D`",
      "paclet" -> "ArnoudBuzing/Calc4D",
      "type" -> "Guide"
    |>
  |>
];

guidePath = FileNameJoin[{guideDir, "Calc4D.nb"}];
Export[guidePath, guideNB, "NB"];
Print["Wrote ", guidePath];
Print["Documentation generation complete: ", Length[symbolSpecs], " symbol pages + 1 guide page."];
