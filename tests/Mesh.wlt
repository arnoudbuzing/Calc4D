(* Regression tests for MakeMesh, MakePolygons, and MakePolyhedrons *)

VerificationTest[
  Module[{grid = Table[{i, j, 0}, {i, 4}, {j, 5}], mesh},
    mesh = MakeMesh[grid];
    {Length[mesh], Dimensions[mesh[[1]]]}
  ],
  {12, {4, 3}},
  TestID -> "make-mesh-dimensions"
]

VerificationTest[
  Module[{grid = Table[{i, j, 0}, {i, 3}, {j, 3}], polys},
    polys = MakePolygons[grid];
    {Length[polys], AllTrue[polys, Head[#] === Polygon &]}
  ],
  {4, True},
  TestID -> "make-polygons-count"
]

VerificationTest[
  Module[{grid = Table[{i, j, If[i == 2 && j == 2, Indeterminate, 0]}, {i, 3}, {j, 3}]},
    Length[MakeMesh[grid]]
  ],
  0,
  TestID -> "make-mesh-filters-nonfinite"
]

VerificationTest[
  MakeMesh[{{1, 2, 3}}],
  {},
  TestID -> "make-mesh-degenerate-input"
]

VerificationTest[
  Module[{grid = Table[{u, v, w}, {u, 10}, {v, 10}, {w, 10}], gc, verts, faceCount},
    gc = MakePolyhedrons[grid];
    verts = First[gc];
    faceCount = Length[gc[[2, 1]]];
    {Head[gc], Length[verts], faceCount}
  ],
  {GraphicsComplex, 1000, 486},
  TestID -> "make-polyhedrons-exterior-10x10x10"
]

VerificationTest[
  Module[{grid = Table[{u, v, w}, {u, 10}, {v, 10}, {w, 10}], gc, verts, faceCount},
    gc = MakePolyhedrons[grid, "IncludeInteriorFaces" -> True];
    verts = First[gc];
    faceCount = Length[gc[[2, 1]]];
    {Head[gc], Length[verts], faceCount}
  ],
  {GraphicsComplex, 1000, 2430},
  TestID -> "make-polyhedrons-interior-10x10x10"
]

VerificationTest[
  Module[{grid = Table[{u, v, If[u == 1 && v == 1 && w == 1, Indeterminate, w]}, {u, 3}, {v, 3}, {w, 3}], gc},
    gc = MakePolyhedrons[grid];
    FreeQ[gc, Indeterminate] && Length[gc[[2, 1]]] === 21
  ],
  True,
  TestID -> "make-polyhedrons-filters-nonfinite"
]

VerificationTest[
  MakePolyhedrons[{{{0, 0, 0}}}],
  GraphicsComplex[{}, {}],
  TestID -> "make-polyhedrons-degenerate-input"
]
