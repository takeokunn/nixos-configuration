{
  runCommand,
  nshell,
  jujutsu,
  git,
  ghq,
  fzf,
  coreutils,
  gnugrep,
  gnused,
  gawk,
  findutils,
  jq,
  which,
}:
runCommand "nshell-ghq-jj-tests"
  {
    nativeBuildInputs = [
      nshell
      jujutsu
      git
      ghq
      fzf
      coreutils
      gnugrep
      gnused
      gawk
      findutils
      jq
      which
    ];
  }
  ''
    NSHELL_FUNCTIONS=${../functions} bash ${./test.sh}
    touch "$out"
  ''
