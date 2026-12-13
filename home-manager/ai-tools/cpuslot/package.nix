{ runCommand, python3 }:
runCommand "cpuslot" { meta.mainProgram = "cpuslot"; } ''
  install -Dm755 ${./cpuslot} $out/bin/cpuslot
  substituteInPlace $out/bin/cpuslot \
    --replace-fail '#!/usr/bin/env -S python3 -I' '#!${python3.interpreter} -I'
''
