PackageExported[{TierList}]

TierList::invitems = "The first argument `1` should be a non-empty list of items to rank.";
TierList::invtiers = "The second argument `1` should be a non-empty list of tier labels or label -> color rules.";
TierList::invcols = "The value of the option \"Columns\" should be a positive integer, but `1` was given.";
TierList::invsize = "The value of the option \"ItemSize\" should be a positive number, but `1` was given.";

Options[TierList] = {"Columns" -> 8, "ItemSize" -> 80};
$tierListDefaultTiers = {"S", "A", "B", "C", "D"};
$tierListColors =
Map[
	RGBColor,
	{
		"#FF7F7F", "#FFBF7F", "#FFDF7F", "#FFFF7F", "#BFFF7F", "#7FFF7F",
		"#7FFFFF", "#7FBFFF", "#7F7FFF", "#FF7FFF", "#BF7FBF"
	}
];
$tierListBoardColor = RGBColor["#1A1A17"];
$tierListSeparator = 2;
$tierListPoolGap = 16;

tierListTierQ[(_ -> _?ColorQ) | Except[_Rule | _RuleDelayed]] := True;
tierListTierQ[_] := False;

(* Cycle through the default colors for labels given without a color *)
tierListNormalizeTiers[tiers_List] :=
MapIndexed[
	Replace[
		#1,
		{
			(label_ -> color_?ColorQ) :> {label, color},
			label_ :>
				{
					label,
					$tierListColors[[
						Mod[
							First[#2] - 1,
							Length[$tierListColors]
						] + 1
					]]
				}
		}
	] &,
	tiers
];

(* Rasterize non-images and shrink anything larger than its slot *)
tierListThumbnail[item_, size_] :=
With[
	{
		image =
			If[
				ImageQ[item],
				item,
				Rasterize[item, "Image", Background -> White]
			],
		fit = size - 6
	},
	If[
		Max[ImageDimensions[image]] > fit,
		ImageResize[image, {{fit}, {fit}}],
		image
	]
];

(* Constructs the tier layout; counts is the number of thumbnails per tier *)
tierListGeometry[counts_List, cols_Integer, size_, labelWidth_] :=
Module[
	{width, poolCols, tierHeights, tierTops, poolTop, poolHeight},
	width = labelWidth + cols*size;
	poolCols = Floor[width/size];
	tierHeights =
		Map[
			size*Max[1, Ceiling[#/cols]] &,
			Most[counts]
		];
	tierTops =
		Most[
			FoldList[
				Plus,
				0,
				tierHeights + $tierListSeparator
			]
		];
	poolTop = Last[tierTops] + Last[tierHeights] + $tierListPoolGap;
	poolHeight = size*Max[1, Ceiling[Last[counts]/poolCols]];
	<|
		"Width" -> width,
		"Height" -> poolTop + poolHeight,
		"Size" -> size,
		"Containers" ->
			Append[
				MapThread[
					<|
						"Left" -> labelWidth,
						"Top" -> #1,
						"Columns" -> cols,
						"Height" -> #2
					|> &,
					{tierTops, tierHeights}
				],
				<|
					"Left" -> 0,
					"Top" -> poolTop,
					"Columns" -> poolCols,
					"Height" -> poolHeight
				|>
			]
	|>
];

(* Takes one container from tierListGeometry, the slot size and a slot index, and computes the slot's center *)
tierListSlotCenter[container_Association, size_, j_Integer] :=
{
	container["Left"] + (Mod[j - 1, container["Columns"]] + 1/2)*size,
	container["Top"] + (Quotient[j - 1, container["Columns"]] + 1/2)*size
};

(* Finds the item clicked by the mouse *)
tierListPickItem[state_List, geometry_Association, {x_, y_}] :=
Module[
	{size = geometry["Size"]},
	FirstCase[
		Transpose[
			{
				Range[Length[state]],
				geometry["Containers"],
				Map[Length, state]
			}
		],
		{c_, container_, n_} /;
			container["Top"] <= y < container["Top"] + container["Height"] &&
			container["Left"] <= x < container["Left"] + container["Columns"]*size :>
			With[
				{
					j =
						Floor[(y - container["Top"])/size]*container["Columns"] +
						Floor[(x - container["Left"])/size] + 1
				},
				If[
					j <= n,
					{c, j},
					None
				]
			],
		None
	]
];

(* Takes a point and gives the drop target {c, b}: container c, after item b *)
tierListDropTarget[state_List, geometry_Association, {x_, y_}] :=
Module[
	{size = geometry["Size"], containers = geometry["Containers"], c, container, n, row, col},
	c =
		Ordering[
			Map[
				Abs[Clip[y, {#["Top"], #["Top"] + #["Height"]}] - y] &,
				containers
			]
		][[1]];
	container = containers[[c]];
	n = Length[state[[c]]];
	row =
		Clip[
			Floor[(y - container["Top"])/size],
			{0, Max[0, Ceiling[n/container["Columns"]] - 1]}
		];
	col =
		Clip[
			Round[(x - container["Left"])/size],
			{0, container["Columns"]}
		];
	{c, Clip[row*container["Columns"] + col, {0, n}]}
];

(* Moves the item at slot {c1, j} to boundary {c2, b} and returns the new state *)
tierListMoveItem[state_List, {c1_Integer, j_Integer}, {c2_Integer, b_Integer}] :=
Module[
	{id = state[[c1, j]], new},
	new = ReplacePart[state, c1 -> Delete[state[[c1]], j]];
	ReplacePart[
		new,
		c2 ->
			Insert[
				new[[c2]],
				id,
				If[c1 === c2 && j <= b, b, b + 1]
			]
	]
];

tierListPoint[{x_, y_}] := {x, -y};

(* Draws the static tier list board *)
tierListBoardPrimitives[state_List, geometry_Association, tiers_List, thumbs_List, labelWidth_, drag_] :=
Module[
	{size = geometry["Size"], containers = geometry["Containers"]},
	{
		{
			Black,
			Rectangle[
				{0, -geometry["Height"]},
				{geometry["Width"], 0}
			]
		},
		MapThread[
			Function[
				{tier, container},
				{
					{
						Last[tier],
						Rectangle[
							{0, -(container["Top"] + container["Height"])},
							{labelWidth, -container["Top"]}
						]
					},
					{
						$tierListBoardColor,
						Rectangle[
							{labelWidth + $tierListSeparator, -(container["Top"] + container["Height"])},
							{geometry["Width"], -container["Top"]}
						]
					},
					Inset[
						Pane[
							Style[
								First[tier],
								Black,
								FontSize -> 18,
								FontFamily -> "Arial"
							],
							labelWidth - 8,
							Alignment -> Center
						],
						{labelWidth/2, -(container["Top"] + container["Height"]/2)}
					]
				}
			],
			{tiers, Most[containers]}
		],
		With[
			{pool = Last[containers]},
			{
				$tierListBoardColor,
				Rectangle[
					{0, -(pool["Top"] + pool["Height"])},
					{geometry["Width"], -pool["Top"]}
				]
			}
		],
		MapThread[
			Function[
				{ids, container, c},
				MapIndexed[
					With[
						{
							center =
								tierListPoint[
									tierListSlotCenter[container, size, First[#2]]
								]
						},
						{
							Inset[
								thumbs[[#1]],
								center,
								Center,
								First[ImageDimensions[thumbs[[#1]]]]
							],
							If[
								drag === {c, First[#2]},
								{
									Opacity[0.7],
									$tierListBoardColor,
									Rectangle[center - size/2, center + size/2]
								},
								{}
							]
						}
					] &,
					ids
				]
			],
			{state, containers, Range[Length[state]]}
		]
	}
];

(* Draws the drag overlay: the insertion bar and the ghost of the dragged item *)
tierListDragPrimitives[state_List, geometry_Association, thumbs_List, drag_, mouse_, target_] :=
If[
	drag === None || mouse === None,
	{},
	Module[
		{size = geometry["Size"], container, n, b, row, col},
		{
			If[
				target === None,
				{},
				container = geometry["Containers"][[First[target]]];
				n = Length[state[[First[target]]]];
				b = Last[target];
				{row, col} =
					If[
						b == n && n > 0 && Mod[n, container["Columns"]] == 0,
						{Quotient[b - 1, container["Columns"]], container["Columns"]},
						{Quotient[b, container["Columns"]], Mod[b, container["Columns"]]}
					];
				{
					White,
					AbsoluteThickness[3],
					Line[
						{
							tierListPoint[
								{container["Left"] + col*size, container["Top"] + row*size + 4}
							],
							tierListPoint[
								{container["Left"] + col*size, container["Top"] + (row + 1)*size - 4}
							]
						}
					]
				}
			],
			With[
				{thumb = thumbs[[Extract[state, drag]]]},
				{
					Opacity[0.85],
					Inset[
						thumb,
						mouse,
						Center,
						First[ImageDimensions[thumb]]
					]
				}
			]
		}
	]
];

(* A Hold list of every helper and constant the live interface calls while it's displayed *)
$tierListDisplaySymbols =
Hold[
	tierListThumbnail, tierListGeometry, tierListPickItem, tierListDropTarget,
	tierListMoveItem, tierListPoint, tierListBoardPrimitives, tierListDragPrimitives,
	tierListSlotCenter, $tierListBoardColor, $tierListSeparator, $tierListPoolGap
];

(* Turns $tierListDisplaySymbols into a held block of assignments *)
tierListSavedDefinitions[symbols_Hold] :=
Apply[
	Join,
	Apply[
		List,
		Map[
			Function[
				symbol,
				With[
					{own = OwnValues[symbol], down = DownValues[symbol]},
					Hold[OwnValues[symbol] = own; DownValues[symbol] = down;]
				],
				HoldAll
			],
			symbols
		]
	]
];

(* Options are matched as a plain sequence of rules, so that a list of label -> color rules is read as tiers *)
TierList[items_List, opts : (_Rule | _RuleDelayed) ...] :=
TierList[items, $tierListDefaultTiers, opts];

TierList[items_, ___] :=
(
	ResourceFunction["ResourceFunctionMessage"][TierList::invitems, items];
	$Failed
) /; ! MatchQ[items, {__}];

TierList[items_List, tiers_, ___] :=
(
	ResourceFunction["ResourceFunctionMessage"][TierList::invtiers, tiers];
	$Failed
) /; ! MatchQ[tiers, {__?tierListTierQ}];

TierList[items : {__}, tiers : {__?tierListTierQ}, opts : OptionsPattern[]] :=
Module[
	{cols, size},
	cols = OptionValue["Columns"];
	size = OptionValue["ItemSize"];
	Which[
		! (IntegerQ[cols] && cols > 0),
		ResourceFunction["ResourceFunctionMessage"][TierList::invcols, cols];
		$Failed,
		! (NumericQ[size] && size > 0),
		ResourceFunction["ResourceFunctionMessage"][TierList::invsize, size];
		$Failed,
		True,
		tierListInterface[
			items,
			tierListNormalizeTiers[tiers],
			cols,
			N[size]
		]
	]
];

tierListInterface[items_List, tiers_List, cols_Integer, size_] :=
With[
	{
		initial =
			Append[
				ConstantArray[{}, Length[tiers]],
				Range[Length[items]]
			],
		keys = Append[Map[First, tiers], "Unranked"],
		labelWidth = 1.25*size,
		definitions = tierListSavedDefinitions[$tierListDisplaySymbols]
	},
	Interpretation[
		{state = initial, drag = None, mouse = None, target = None, original = items},
		(* The thumbnails are recomputed when the interface is displayed rather than stored with it *)
		DynamicModule[
			{thumbs},
			Column[
				{
					EventHandler[
						Dynamic[
							With[
								{geometry = tierListGeometry[Map[Length, state], cols, size, labelWidth]},
								Graphics[
									{
										tierListBoardPrimitives[state, geometry, tiers, thumbs, labelWidth, drag],
										Dynamic[
											tierListDragPrimitives[state, geometry, thumbs, drag, mouse, target]
										]
									},
									PlotRange -> {{0, geometry["Width"]}, {-geometry["Height"], 0}},
									PlotRangePadding -> None,
									ImagePadding -> None,
									ImageSize -> geometry["Width"],
									AspectRatio -> geometry["Height"]/geometry["Width"]
								]
							],
							TrackedSymbols :> {state, drag}
						],
						{
							"MouseDown" :>
								With[
									{p = MousePosition["Graphics"]},
									If[
										p =!= None,
										With[
											{
												geometry = tierListGeometry[Map[Length, state], cols, size, labelWidth],
												point = tierListPoint[p]
											},
											drag = tierListPickItem[state, geometry, point];
											If[
												drag =!= None,
												mouse = p;
												target = tierListDropTarget[state, geometry, point]
											]
										]
									]
								],
							"MouseDragged" :>
								If[
									drag =!= None,
									With[
										{p = MousePosition["Graphics"]},
										If[
											p =!= None,
											mouse = p;
											target =
												tierListDropTarget[
													state,
													tierListGeometry[Map[Length, state], cols, size, labelWidth],
													tierListPoint[p]
												]
										]
									]
								],
							"MouseUp" :>
								(
									If[
										drag =!= None && target =!= None,
										state = tierListMoveItem[state, drag, target]
									];
									drag = None;
									mouse = None;
									target = None
								)
						}
					],
					Button[
						"Reset",
						state = initial;
						drag = None;
						mouse = None;
						target = None,
						ImageSize -> Automatic
					]
				},
				Alignment -> Center
			],
			Initialization :>
				(
					ReleaseHold[definitions];
					thumbs = Map[tierListThumbnail[#, size] &, original]
				),
			UnsavedVariables :> {thumbs}
		],
		AssociationThread[
			keys -> Map[original[[#]] &, state]
		]
	]
];

(*
items =
EntityValue[
	RandomSample[
		EntityList[
			EntityClass["Pokemon", "Generation" -> Entity["PokemonGeneration", "GenerationI"]]
		],
		10
	],
	"Image"
];
state = {{1, 2, 3}, {}, {4}, {}, {}, {5, 6, 7}};
tiers = tierListNormalizeTiers[{"S", "A", "B", "C", "D"}];
thumbs = Map[tierListThumbnail[#, 80] &, items];
geometry = tierListGeometry[Map[Length, state], 8, 80, 100];

tierListPickItem[state, geometry, {230, 40}]

tierListDropTarget[state, geometry, {230, 40}]
tierListDropTarget[state, geometry, {600, 120}]
tierListDropTarget[state, geometry, {300, 415}]
*)
