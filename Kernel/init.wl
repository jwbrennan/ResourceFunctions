(* Loader file for the Structured Package Format (SPF).
   PackageInitialize reads every other .wl file in this directory into the
   ResourceFunctions` package. Each source file declares its public function
   with PackageExported; all other symbols stay private to their own file. *)

PackageInitialize["ResourceFunctions`"]
