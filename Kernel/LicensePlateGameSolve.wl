PackageExported[LicensePlateGameSolve]

ClearAll[licensePlateNormalize, licensePlateLetters, \
licensePlateWords, LicensePlateGameSolve]
LicensePlateGameSolve::invplate = 
  "`1` is not a supported license plate format.";
licensePlateNormalize[plate_String] :=
  StringDelete[
   ToUpperCase[plate],
   Except[LetterCharacter | DigitCharacter]
   ];
licensePlateLetters[plate_String] :=
  With[
   {norm = licensePlateNormalize[plate]},
   Which[
    StringMatchQ[norm, RegularExpression["[A-Z]{3}[0-9]{3,4}"]],
    StringTake[norm, 3],
    StringMatchQ[norm, RegularExpression["[A-Z]{2}[0-9]{2}[A-Z]{3}"]],
    StringTake[norm, -3],
    True,
    $Failed
    ]
   ];
licensePlateWords[] :=
  licensePlateWords[] =
   Select[
    ToUpperCase[WordList[]],
    StringMatchQ[#, RegularExpression["[A-Z]+"]]
     &
    ];
LicensePlateGameSolve[plate_String] :=
  Module[
   {letters, matches},
   letters = licensePlateLetters[plate];
   If[
    FailureQ[letters],
    ResourceFunction["ResourceFunctionMessage"][
     LicensePlateGameSolve::invplate, plate];
    Return[$Failed]
    ];
   matches =
    Select[
     licensePlateWords[],
     StringContainsQ[#, 
       RegularExpression[StringRiffle[Characters[letters], ".*"]]]
      &
     ];
   If[
    matches === {},
    Missing["NotFound"],
    First[SortBy[matches, {StringLength, Identity}]
     ]
    ]
   ];