{
  pkgs,
}:
let
  pythonWithZ3 = pkgs.python3.withPackages (p: [ p.z3-solver ]);
in
pkgs.runCommand "open-design-tests" { } ''
  OPEN_DESIGN_REQUIRE_Z3=1 ${pythonWithZ3}/bin/python -I -B -m unittest discover -v \
    -s ${../.}/tests -p 'test_*.py'
  touch $out
''
