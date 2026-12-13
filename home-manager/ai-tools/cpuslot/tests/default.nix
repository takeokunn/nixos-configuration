{
  callPackage,
  runCommand,
  python3,
  bash,
}:
let
  cpuslot = callPackage ../package.nix { };
in
runCommand "cpuslot-tests"
  {
    nativeBuildInputs = [
      python3
      bash
    ];
  }
  ''
    CPUSLOT=${cpuslot}/bin/cpuslot python3 -I ${./test.py}
    touch $out
  ''
