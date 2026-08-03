SetDirectory[ParentDirectory @ DirectoryName @ $InputFileName];

Get[#]& /@ {
    "ResourceFunctions`ScrabbleScore`",
    "ResourceFunctions`BestPokerhand`",
    "ResourceFunctions`MakeChainmail`",
	"ResourceFunctions`ParticleDecayChain`",
	"ResourceFunctions`GooglePolylineDecode`",
	"ResourceFunctions`GooglePolylineEncode`"
  (* .wl File Names. *)
};