(* ::Package:: *)

Begin["`Private`"];

(* -- Surface Mesh Helpers -- *)

surfaceFaceIndices[{nx_Integer, ny_Integer}] /; nx >= 2 && ny >= 2 :=
  Flatten[
    Table[
      With[{base = (i - 1) * ny + j},
        {base, base + ny, base + ny + 1, base + 1}
      ],
      {i, nx - 1},
      {j, ny - 1}
    ],
    1
  ];

surfaceFaceIndices[_] := {};

filterValidFaces[flatPts_List, allFaces_List, pred_] := Module[{goodMask, badPos, validFaces, cleanPts},
  If[allFaces === {}, Return[{flatPts, {}}]];
  goodMask = Map[pred, flatPts];
  badPos = Flatten[Position[goodMask, False, {1}, Heads -> False]];
  If[badPos === {},
    {flatPts, allFaces},
    validFaces = With[{ok = goodMask},
      Select[
        allFaces,
        ok[[#[[1]]]] && ok[[#[[2]]]] && ok[[#[[3]]]] && ok[[#[[4]]]] &
      ]
    ];
    cleanPts = flatPts;
    cleanPts[[badPos]] = ConstantArray[
      ConstantArray[0., Length[First[flatPts]]],
      Length[badPos]
    ];
    {cleanPts, validFaces}
  ]
];

MakeMesh[vl_List] := Module[{dims, r1, r2, quads},
  dims = Dimensions[vl];
  If[Length[dims] < 2 || dims[[1]] < 2 || dims[[2]] < 2,
    Return[{}]
  ];
  r1 = Map[RotateLeft, vl];
  r2 = RotateLeft[r1];
  quads = {vl, r1, r2, RotateLeft[vl]};
  quads = Map[Drop[#, -1] &, quads, {1}];
  quads = Map[Drop[#, -1] &, quads, {2}];
  Select[
    Transpose[Map[Flatten[#, 1] &, quads]],
    AllTrue[#, realFinite3DQ] &
  ]
];

MakePolygons[vl_List] := Polygon /@ MakeMesh[vl];

(* -- Solid Polyhedron Mesh Helpers -- *)

solidFaceIndices[{d1_Integer, d2_Integer, d3_Integer}, includeInterior_] /; d1 >= 2 && d2 >= 2 && d3 >= 2 :=
  Module[{idx, iSlices, jSlices, kSlices, iFaces, jFaces, kFaces},
    idx[i_, j_, k_] := (i - 1) * d2 * d3 + (j - 1) * d3 + k;
    If[TrueQ[includeInterior],
      iSlices = Range[d1];
      jSlices = Range[d2];
      kSlices = Range[d3],
      iSlices = {1, d1};
      jSlices = {1, d2};
      kSlices = {1, d3}
    ];
    iFaces = Flatten[
      Table[
        {idx[i, j, k], idx[i, j + 1, k], idx[i, j + 1, k + 1], idx[i, j, k + 1]},
        {i, iSlices}, {j, d2 - 1}, {k, d3 - 1}
      ],
      2
    ];
    jFaces = Flatten[
      Table[
        {idx[i, j, k], idx[i + 1, j, k], idx[i + 1, j, k + 1], idx[i, j, k + 1]},
        {j, jSlices}, {i, d1 - 1}, {k, d3 - 1}
      ],
      2
    ];
    kFaces = Flatten[
      Table[
        {idx[i, j, k], idx[i + 1, j, k], idx[i + 1, j + 1, k], idx[i, j + 1, k]},
        {k, kSlices}, {i, d1 - 1}, {j, d2 - 1}
      ],
      2
    ];
    Join[iFaces, jFaces, kFaces]
  ];

solidFaceIndices[_, _] := {};

Options[MakePolyhedrons] = {
  "IncludeInteriorFaces" -> False
};

SyntaxInformation[MakePolyhedrons] = {
  "ArgumentsPattern" -> {_, OptionsPattern[]}
};

MakePolyhedrons[vl_List, opts : OptionsPattern[]] :=
  Module[{normOpts, includeInterior, dims, verts, faces, cleanVerts, validFaces},
    normOpts = normalizeOptions[{opts}];
    includeInterior = OptionValue[MakePolyhedrons, normOpts, "IncludeInteriorFaces"];
    dims = Dimensions[vl];
    If[Length[dims] < 3 || dims[[1]] < 2 || dims[[2]] < 2 || dims[[3]] < 2,
      Return[GraphicsComplex[{}, {}]]
    ];
    verts = Flatten[vl, 2];
    faces = solidFaceIndices[dims[[1 ;; 3]], includeInterior];
    {cleanVerts, validFaces} = filterValidFaces[verts, faces, realFinite3DQ];
    GraphicsComplex[cleanVerts, Polygon[validFaces]]
  ];

End[];
