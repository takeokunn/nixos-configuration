{
  pkgs,
}:
let
  pythonWithZ3 = pkgs.python3.withPackages (p: [ p.z3-solver ]);
in
pkgs.runCommand "open-design-tests"
  {
    nativeBuildInputs = [ pkgs.tlaplus ];
  }
  ''
    work=$(mktemp -d)
    cp ${../.}/models/UIMutationFlow.tla ${../.}/models/UIMutationFlow.cfg "$work/"

    ${pythonWithZ3}/bin/python -I - "$work" <<'PY'
    import sys
    from pathlib import Path

    work = Path(sys.argv[1])
    src = (work / "UIMutationFlow.tla").read_text()

    reach_else = (
        src.replace("MODULE UIMutationFlow", "MODULE ElseReachProbe", 1)
        .replace(
            "ELSE UNCHANGED <<tag, inFlight, activeReqId, draft, submittedDraft, committed, prevCommitted>>",
            'ELSE /\\ tag\' = "ELSE_REACHED" /\\ UNCHANGED <<inFlight, activeReqId, draft, submittedDraft, committed, prevCommitted>>',
            1,
        )
    )
    assert reach_else != src
    (work / "ElseReachProbe.tla").write_text(reach_else)

    dup = (
        src.replace("MODULE UIMutationFlow", "MODULE BrokenDup", 1)
        .replace(
            'tag \\in {"Idle", "Failed", "PartialFailure", "Conflict"}',
            'tag \\in {"Idle", "Pending", "Failed", "PartialFailure", "Conflict"}',
            1,
        )
        .replace("inFlight' = 1", "inFlight' = inFlight + 1", 1)
    )
    assert dup != src
    (work / "BrokenDup.tla").write_text(dup)

    clr = (
        src.replace("MODULE UIMutationFlow", "MODULE BrokenClear", 1)
        .replace(
            'THEN /\\ tag\' = "Failed"\n          /\\ inFlight\' = 0\n          /\\ activeReqId\' = 0\n          /\\ draft\' = submittedDraft',
            'THEN /\\ tag\' = "Failed"\n          /\\ inFlight\' = 0\n          /\\ activeReqId\' = 0\n          /\\ draft\' = 1',
            1,
        )
    )
    assert clr != src
    (work / "BrokenClear.tla").write_text(clr)

    stale = (
        src.replace("MODULE UIMutationFlow", "MODULE BrokenStale", 1)
        .replace('IF tag = "Pending" /\\ req.id = activeReqId', 'IF tag = "Pending"')
    )
    assert stale != src
    (work / "BrokenStale.tla").write_text(stale)
    PY

    mkdir -p "$work/tmp-ok"
    JAVA_TOOL_OPTIONS="-Xmx256m -XX:TieredStopAtLevel=1 -Djava.io.tmpdir=$work/tmp-ok" TMPDIR="$work/tmp-ok" \
      tlc -workers 1 -cleanup -metadir "$work/meta-ok" -config "$work/UIMutationFlow.cfg" "$work/UIMutationFlow.tla" >"$work/ok.log" 2>&1 &
    pid_ok=$!

    expect_tlc_violation() {
      local mod="$1"
      local inv="$2"
      local log="$work/$mod.log"
      local jtmp="$work/tmp-$mod"
      mkdir -p "$jtmp"
      if JAVA_TOOL_OPTIONS="-Xmx256m -XX:TieredStopAtLevel=1 -Djava.io.tmpdir=$jtmp" TMPDIR="$jtmp" \
        tlc -workers 1 -cleanup -metadir "$work/meta-$mod" -config "$work/UIMutationFlow.cfg" "$work/$mod.tla" >"$log" 2>&1; then
        echo "TLC failed to reject $mod (expected violation of $inv)" >&2
        cat "$log" >&2
        return 1
      fi
      grep -q "Invariant $inv is violated" "$log" || {
        echo "TLC rejected $mod, but did not report 'Invariant $inv is violated':" >&2
        cat "$log" >&2
        return 1
      }
      echo "TLC verified mutant $mod violated $inv"
    }

    expect_tlc_violation ElseReachProbe TypeOK &
    p1=$!
    expect_tlc_violation BrokenDup NoDuplicateInFlight &
    p2=$!
    expect_tlc_violation BrokenClear PreserveInputOnFailure &
    p3=$!
    expect_tlc_violation BrokenStale StaleResponseNeverMutatesActive &
    p4=$!

    wait "$pid_ok" || { cat "$work/ok.log" >&2; exit 1; }
    cat "$work/ok.log"
    wait "$p1" "$p2" "$p3" "$p4"

    OPEN_DESIGN_REQUIRE_Z3=1 ${pythonWithZ3}/bin/python -I -B -m unittest discover -v \
      -s ${../.}/tests -p 'test_*.py'
    touch $out
  ''
