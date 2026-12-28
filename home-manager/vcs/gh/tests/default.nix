# The command-line policy of gh-secret-guard.sh: which gh commands an agent may run, with ALLOW_GH_MERGE unset, 0 and 1.
{ runCommand, bash }:
runCommand "gh-secret-guard-tests" { nativeBuildInputs = [ bash ]; } ''
  bash ${./run.sh} ${../gh-secret-guard.sh} >actual.txt
  diff ${./expected.txt} actual.txt
  touch $out
''
