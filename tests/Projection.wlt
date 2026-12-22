(* Regression tests for RotationMatrix4D, Project4D, and Axes4D *)

VerificationTest[
  RotationMatrix4D[{0, 0, 0, 0, 0, 0}],
  IdentityMatrix[4],
  TestID -> "rotation-matrix-4d-identity-list"
]

VerificationTest[
  RotationMatrix4D[0, 0, 0, 0, 0, 0],
  IdentityMatrix[4],
  TestID -> "rotation-matrix-4d-identity-varargs"
]

VerificationTest[
  Module[{r = RotationMatrix4D[{Pi/4, Pi/3, Pi/6, Pi/5, Pi/7, Pi/9}]},
    Chop[N[Transpose[r] . r - IdentityMatrix[4]]]
  ],
  ConstantArray[0, {4, 4}],
  TestID -> "rotation-matrix-4d-orthogonal"
]

VerificationTest[
  Module[{r = RotationMatrix4D[{0.3, 0.7, 1.1, 0.2, 1.5, 2.3}]},
    Chop[Det[r] - 1.]
  ],
  0,
  TestID -> "rotation-matrix-4d-det-one"
]

VerificationTest[
  Module[{m = Project4D[IdentityMatrix[4], "Axonometric"]},
    Chop[N[Transpose[m] . m - (1/3) {{4, 1, 1}, {1, 4, 1}, {1, 1, 4}}]]
  ],
  ConstantArray[0, {3, 3}],
  TestID -> "project-4d-axonometric-gram"
]

VerificationTest[
  Module[{m = Project4D[IdentityMatrix[4], "Tetrahedral"]},
    Chop[N[Transpose[m] . m - (4/3) IdentityMatrix[3]]]
  ],
  ConstantArray[0, {3, 3}],
  TestID -> "project-4d-tetrahedral-orthogonal"
]

VerificationTest[
  Project4D[{1, 2, 3, 4}, "Orthographic"],
  {1, 2, 3},
  TestID -> "project-4d-orthographic"
]

VerificationTest[
  Project4D[{1 + 2 I, 3 + 4 I}, "Orthographic"],
  {1, 2, 3},
  TestID -> "project-4d-complex-pair"
]

VerificationTest[
  Project4D[{{1, 0, 0, 0}, {0, 1, 0, 0}}, "Orthographic"],
  {{1, 0, 0}, {0, 1, 0}},
  TestID -> "project-4d-array"
]

VerificationTest[
  Module[{custom = {{1, 0, 0}, {0, 1, 0}, {0, 0, 1}, {1, 1, 1}}},
    Project4D[{1, 0, 0, 2}, custom]
  ],
  {3, 2, 2},
  TestID -> "project-4d-custom-matrix"
]

VerificationTest[
  Project4D[{1, 2, 3, 4}, "UnknownMethod"],
  $Failed,
  {Project4D::badmethod},
  TestID -> "project-4d-invalid-method-message"
]

VerificationTest[
  RotationMatrix4D[{1, 2, 3}],
  $Failed,
  {RotationMatrix4D::badangles},
  TestID -> "rotation-matrix-4d-bad-angles-message"
]

VerificationTest[
  Length[Options[Axes4D]] > 0,
  True,
  TestID -> "axes-4d-options-declared"
]

VerificationTest[
  Module[{ax = Axes4D[2, IdentityMatrix[4], AxesOrigin -> {1, 2, 3, 4}]},
    FreeQ[ax, $Failed] && Count[ax, _Line, Infinity] === 4 && Count[ax, _Text, Infinity] === 4
  ],
  True,
  TestID -> "axes-4d-real-4d-origin"
]

VerificationTest[
  Module[{ax = Axes4D[{1, 2, 3, 4}, IdentityMatrix[4], AxesOrigin -> {1 + I, 2 - I}]},
    FreeQ[ax, $Failed] && Count[ax, _Line, Infinity] === 4
  ],
  True,
  TestID -> "axes-4d-complex-origin"
]

VerificationTest[
  Module[{ax = Axes4D[1, IdentityMatrix[4], AxesStyle -> Directive[Red, Dashed]]},
    (* Directive must be scoped inside a sublist with Lines, never flat at top level *)
    MatchQ[ax, {{Directive[___], {_Line ..}}, ___}]
  ],
  True,
  TestID -> "axes-4d-style-scoped"
]

VerificationTest[
  Module[{ax = Axes4D[1, IdentityMatrix[4], AxesLabel -> None]},
    Count[ax, _Text, Infinity] === 0 && Count[ax, _Line, Infinity] === 4
  ],
  True,
  TestID -> "axes-4d-no-labels"
]

VerificationTest[
  Module[{ax = Axes4D[2]},
    Count[ax, _Line, Infinity] === 4 && Count[ax, _Text, Infinity] === 4
  ],
  True,
  TestID -> "axes-4d-default-rotation"
]
