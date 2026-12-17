import sys

sys.dont_write_bytecode = True

import itertools  # noqa: E402
import json  # noqa: E402
import math  # noqa: E402
import os  # noqa: E402
import random  # noqa: E402
import shutil  # noqa: E402
import tempfile  # noqa: E402
import types  # noqa: E402
import unittest  # noqa: E402
from pathlib import Path  # noqa: E402

THIS_DIR = Path(__file__).resolve().parent
PARENT_DIR = THIS_DIR.parent
sys.path.insert(0, str(PARENT_DIR))

import design_system  # noqa: E402
import formal_ui  # noqa: E402
import measure  # noqa: E402


def tearDownModule() -> None:
    shutil.rmtree(THIS_DIR / "__pycache__", ignore_errors=True)
    shutil.rmtree(PARENT_DIR / "__pycache__", ignore_errors=True)


def reference_target_violations(controls: list[dict]) -> list[dict]:
    """Independent reference oracle for WCAG 2.2 SC 2.5.8 Target Size (Minimum)."""
    valid = [c for c in controls if float(c["width"]) > 0 and float(c["height"]) > 0]
    out = []
    for idx, a in enumerate(valid):
        aw, ah = float(a["width"]), float(a["height"])
        if aw >= 23.5 and ah >= 23.5:
            continue
        acx = float(a["left"]) + aw / 2.0
        acy = float(a["top"]) + ah / 2.0
        violates = False
        for jdx, b in enumerate(valid):
            if idx == jdx:
                continue
            bl, bt = float(b["left"]), float(b["top"])
            bw, bh = float(b["width"]), float(b["height"])
            br, bb = bl + bw, bt + bh
            dx = 0.0 if bl <= acx <= br else min(abs(acx - bl), abs(acx - br))
            dy = 0.0 if bt <= acy <= bb else min(abs(acy - bt), abs(acy - bb))
            if math.hypot(dx, dy) < 12.0 - 1e-6:
                violates = True
                break
            if (bw < 23.5 or bh < 23.5) and math.hypot(acx - (bl + bw / 2.0), acy - (bt + bh / 2.0)) < 24.0 - 1e-6:
                violates = True
                break
        if violates:
            out.append({"label": str(a.get("label", "control")), "width": round(aw, 1), "height": round(ah, 1)})
    return out


def check_summary_property(summarize_fn) -> dict[str, int]:
    """Bounded exhaustive enumeration (bound: 5^3 * 2 * 2 = 500 states) over viewport & theme cleanliness."""
    reach = {
        "all_clean_light_only": 0,
        "all_clean_with_dark": 0,
        "narrow_only_dirty": 0,
        "dark_only_dirty": 0,
        "moderate_axe_allowed": 0,
        "serious_axe_blocked": 0,
        "conformance_blocked": 0,
        "target_size_blocked": 0,
    }

    def make_vp(dirty_kind: str) -> dict:
        base = {
            "overlaps": 0,
            "pairs": [],
            "clipped": 0,
            "hOverflow": False,
            "axe": [{"id": "landmark", "impact": "moderate", "nodes": 1}],
            "consoleErrors": 0,
            "targetSizeViolations": [],
            "conformance": {"offPalette": [], "offFonts": [], "conformant": True},
        }
        if dirty_kind == "overflow":
            base["hOverflow"] = True
        elif dirty_kind == "serious_axe":
            base["axe"] = [{"id": "color-contrast", "impact": "serious", "nodes": 2}]
        elif dirty_kind == "target_size":
            base["targetSizeViolations"] = [{"label": "x", "width": 16.0, "height": 16.0}]
        elif dirty_kind == "off_palette":
            base["conformance"] = {
                "offPalette": [{"value": "rgb(9,9,9)", "count": 1}],
                "offFonts": [],
                "conformant": False,
            }
        return base

    kinds = ["clean", "overflow", "serious_axe", "target_size", "off_palette"]
    for d_kind, n_kind, dk_kind, dark_det, req_conf in itertools.product(
        kinds, kinds, kinds, [False, True], [False, True]
    ):
        vps = {"desktop": make_vp(d_kind), "narrow": make_vp(n_kind)}
        if dark_det:
            vps["dark"] = make_vp(dk_kind)
        res = summarize_fn(vps, dark_det, req_conf)

        def expected_ok(k: str) -> bool:
            if k == "clean":
                return True
            if k == "off_palette":
                return not req_conf
            return False

        exp_clean = expected_ok(d_kind) and expected_ok(n_kind) and (not dark_det or expected_ok(dk_kind))
        if res["clean"] != exp_clean:
            raise AssertionError(
                f"clean mismatch for {(d_kind, n_kind, dk_kind, dark_det, req_conf)}: {res['clean']} != {exp_clean}"
            )
        if res["hOverflow"] != vps["desktop"]["hOverflow"]:
            raise AssertionError("top-level hOverflow diverged from desktop")

        if exp_clean and not dark_det:
            reach["all_clean_light_only"] += 1
            reach["moderate_axe_allowed"] += 1
        if exp_clean and dark_det:
            reach["all_clean_with_dark"] += 1
        if d_kind == "clean" and n_kind == "overflow" and not dark_det:
            reach["narrow_only_dirty"] += 1
        if d_kind == "clean" and n_kind == "clean" and dark_det and dk_kind == "overflow":
            reach["dark_only_dirty"] += 1
        if d_kind == "serious_axe":
            reach["serious_axe_blocked"] += 1
        if d_kind == "off_palette" and req_conf:
            reach["conformance_blocked"] += 1
        if d_kind == "target_size":
            reach["target_size_blocked"] += 1
    return reach


def check_target_size_property(target_fn) -> dict[str, int]:
    """Randomized geometric property (bound: 200 seeds, 0..5 controls) against reference oracle."""
    rng = random.Random(20261217)
    reach = {
        "empty": 0,
        "single_undersized_exempt": 0,
        "undersized_spaced_exempt": 0,
        "undersized_crowded_by_large": 0,
        "two_undersized_circles_overlap": 0,
        "all_full_size": 0,
    }
    for step in range(200):
        n = step if step <= 1 else rng.randint(2, 5)
        controls = [
            {
                "label": f"c{i}",
                "left": rng.randint(0, 70),
                "top": rng.randint(0, 70),
                "width": rng.choice([14, 16, 20, 24, 32, 44]),
                "height": rng.choice([14, 16, 20, 24, 32, 44]),
            }
            for i in range(n)
        ]

        got = target_fn(controls)
        exp = reference_target_violations(controls)
        if got != exp:
            raise AssertionError(f"seed step {step}: got {got} != expected {exp} for {controls}")

        if not controls:
            reach["empty"] += 1
        elif len(controls) == 1 and (controls[0]["width"] < 24 or controls[0]["height"] < 24) and not got:
            reach["single_undersized_exempt"] += 1
        elif all(c["width"] >= 24 and c["height"] >= 24 for c in controls):
            reach["all_full_size"] += 1
        elif any(c["width"] < 24 or c["height"] < 24 for c in controls) and not got:
            reach["undersized_spaced_exempt"] += 1

        for idx, a in enumerate(controls):
            if a["width"] >= 23.5 and a["height"] >= 23.5:
                continue
            acx, acy = a["left"] + a["width"] / 2.0, a["top"] + a["height"] / 2.0
            for jdx, b in enumerate(controls):
                if idx == jdx:
                    continue
                qx = min(max(acx, b["left"]), b["left"] + b["width"])
                qy = min(max(acy, b["top"]), b["top"] + b["height"])
                box_dist = math.hypot(acx - qx, acy - qy)
                if b["width"] >= 24 and b["height"] >= 24 and box_dist < 12.0 - 1e-6:
                    reach["undersized_crowded_by_large"] += 1
                if (
                    (b["width"] < 23.5 or b["height"] < 23.5)
                    and box_dist >= 12.0 - 1e-6
                    and math.hypot(acx - (b["left"] + b["width"] / 2.0), acy - (b["top"] + b["height"] / 2.0)) < 24.0 - 1e-6
                ):
                    reach["two_undersized_circles_overlap"] += 1
    return reach


def check_theme_merge_property(merge_fn) -> dict[str, int]:
    """Bounded exhaustive enumeration (bound: 3 * 3 * 2 * 2 = 36 states) for light/dark token theme merging."""
    reach = {
        "light_only": 0,
        "prefers_dark_separated": 0,
        "named_themes_preserved": 0,
        "fonts_unioned": 0,
    }
    light_cases = [
        {"themes": {"": {"--bg": "255,255,255"}}, "fonts": ["inter"]},
        {"themes": {"": {"--bg": "255,255,255"}, "dark": {"--bg": "10,10,10"}}, "fonts": ["inter"]},
        {"themes": {"": {"--bg": "250,250,250"}, "class-dark": {"--bg": "20,20,20"}}, "fonts": []},
    ]
    dark_cases = [
        {"themes": {"": {"--bg": "255,255,255"}}, "fonts": ["inter"]},
        {"themes": {"": {"--bg": "15,23,42"}, "@(prefers-color-scheme: dark)": {"--bg": "15,23,42"}}, "fonts": ["jetbrains mono"]},
        {"themes": {"": {}}, "fonts": []},
    ]
    for lc, dc, extra_light, extra_dark in itertools.product(light_cases, dark_cases, [False, True], [False, True]):
        la = json.loads(json.dumps(lc))
        da = json.loads(json.dumps(dc))
        if extra_light:
            la["themes"][""]["--fg"] = "17,17,17"
        if extra_dark and da["themes"][""]:
            da["themes"][""]["--fg"] = "248,250,252"
        merged = merge_fn(la, da)
        if merged["themes"].get("") != la["themes"][""]:
            raise AssertionError("light root palette was overwritten by dark evaluation")
        if da["themes"].get(""):
            pref = merged["themes"].get("@prefers-dark", {})
            for token, color in da["themes"][""].items():
                if pref.get(token) != color:
                    raise AssertionError(f"dark root token {token} lost from @prefers-dark: {merged}")
            if da["themes"][""] != la["themes"][""]:
                reach["prefers_dark_separated"] += 1
        else:
            reach["light_only"] += 1
        for named in ("dark", "class-dark"):
            if named in la["themes"] and merged["themes"].get(named) != la["themes"][named]:
                raise AssertionError(f"named theme {named} altered")
            if named in la["themes"]:
                reach["named_themes_preserved"] += 1
        exp_fonts = sorted(set(la["fonts"]) | set(da["fonts"]))
        if merged["fonts"] != exp_fonts:
            raise AssertionError(f"fonts mismatch: {merged['fonts']} != {exp_fonts}")
        if la["fonts"] and da["fonts"] and set(la["fonts"]) != set(da["fonts"]):
            reach["fonts_unioned"] += 1
    return reach


def check_register_state_machine(reg_fn) -> dict[str, int]:
    """Stateful exploration of design_system.register over absent, foreign, and registered states (bound: 40 steps)."""
    rng = random.Random(20261217)
    reach = {"fresh_register": 0, "idempotent_overwrite": 0, "foreign_dir_refused": 0, "invalid_id_refused": 0}
    with tempfile.TemporaryDirectory() as tmp:
        od_dir = Path(tmp) / "od"
        tokens_file = Path(tmp) / "tokens.css"
        comp_file = Path(tmp) / "comp.css"
        tokens_file.write_text("/* comment */ :root { --color-bg: #112233; --font-sans: 'Inter', sans-serif; }")
        comp_file.write_text(".btn-primary { background: url(foo.png); color: var(--color-bg); }")

        old_env = os.environ.get("OD_DATA_DIR")
        os.environ["OD_DATA_DIR"] = str(od_dir)
        try:
            model_state = "absent"
            for step in range(40):
                if step == 0:
                    action = "invalid_id"
                elif step == 1:
                    action = "make_foreign"
                elif step == 2:
                    action = "register_valid"
                elif step == 3:
                    action = "clear"
                elif step in (4, 5):
                    action = "register_valid"
                else:
                    action = rng.choice(["register_valid", "make_foreign", "clear", "invalid_id"])

                dest = od_dir / "design-systems" / "demo-app"
                if action == "invalid_id":
                    try:
                        reg_fn(types.SimpleNamespace(id="Bad_ID", tokens=tokens_file, components=comp_file, name="Demo"))
                    except SystemExit:
                        reach["invalid_id_refused"] += 1
                    else:
                        raise AssertionError("invalid id was not refused")
                elif action == "make_foreign":
                    if dest.exists():
                        shutil.rmtree(dest)
                    dest.mkdir(parents=True)
                    (dest / "custom.txt").write_text("user-owned")
                    model_state = "foreign"
                elif action == "clear":
                    if dest.exists():
                        shutil.rmtree(dest)
                    model_state = "absent"
                elif action == "register_valid":
                    if model_state == "foreign":
                        try:
                            reg_fn(types.SimpleNamespace(id="demo-app", tokens=tokens_file, components=comp_file, name="Demo"))
                        except SystemExit:
                            reach["foreign_dir_refused"] += 1
                            assert (dest / "custom.txt").read_text() == "user-owned"
                        else:
                            raise AssertionError("foreign directory overwritten!")
                    else:
                        prev = model_state
                        reg_fn(types.SimpleNamespace(id="demo-app", tokens=tokens_file, components=comp_file, name="Demo"))
                        meta = json.loads((dest / "metadata.json").read_text())
                        md = (dest / "DESIGN.md").read_text()
                        assert meta["status"] == "published"
                        assert "`--color-bg`" in md and "`.btn-primary`" in md and "`.png`" not in md
                        if prev == "absent":
                            reach["fresh_register"] += 1
                        else:
                            reach["idempotent_overwrite"] += 1
                        model_state = "registered"
        finally:
            if old_env is None:
                os.environ.pop("OD_DATA_DIR", None)
            else:
                os.environ["OD_DATA_DIR"] = old_env
    return reach


def reference_responsive_oracle(spec: formal_ui.ResponsiveLayoutSpec) -> tuple[bool, str | None]:
    """Independent half-pixel + analytical reference oracle over continuous [min_viewport, max_viewport]."""
    w_min2 = int(round(spec.min_viewport * 2))
    w_max2 = int(round(spec.max_viewport * 2))
    for w2 in range(w_min2, w_max2 + 1):
        w = w2 / 2.0
        matching = [b for b in spec.bands if b.min_width <= w <= b.max_width]
        if not matching:
            return (False, "uncovered_viewport")
    for b in spec.bands:
        lo = max(spec.min_viewport, b.min_width)
        hi = min(spec.max_viewport, b.max_width)
        if lo > hi:
            continue
        req = 2.0 * b.outer_margin + b.columns * b.min_item_width * max(1.0, spec.max_zoom) + max(0, b.columns - 1) * b.external_gap
        if req > lo + 1e-9:
            return (False, "horizontal_overflow")
        if b.internal_gap < 0 or b.internal_gap >= b.external_gap:
            return (False, "law_of_proximity")
        if (b.target_width < 24.0 or b.target_height < 24.0) and b.target_center_distance < 24.0:
            return (False, "target_size_sc258")
    return (True, None)


def check_layout_smt_property(verify_fn) -> dict[str, int]:
    """Property over 150 generated continuous responsive breakpoint specs against independent oracle."""
    rng = random.Random(20261217)
    reach = {
        "all_bands_valid": 0,
        "intermediate_only_overflow": 0,
        "subpixel_media_query_gap": 0,
        "proximity_violation": 0,
        "target_sc258_violation": 0,
    }
    for step in range(150):
        bp1 = rng.choice([700, 768])
        bp2 = rng.choice([1024, 1100, 1200])
        band0_hi = float(bp1 - 1) if step % 15 == 1 else float(bp1)
        mid_item_w = 260.0 if step % 7 == 2 else float(rng.choice([180, 200]))
        int_gap = float(rng.choice([8, 12]))
        ext_gap = float(rng.choice([16, 24, 32]))
        if step % 9 == 3:
            int_gap = ext_gap
        tw = 18.0 if step % 11 == 4 else 28.0
        td = 18.0 if (step % 11 == 4 and step % 2 == 0) else 28.0

        spec = formal_ui.ResponsiveLayoutSpec(
            bands=(
                formal_ui.BreakpointBand(320.0, band0_hi, 1, 260.0, 16.0, 8.0, 16.0, 28.0, 28.0, 28.0),
                formal_ui.BreakpointBand(float(bp1), float(bp2), 3, mid_item_w, 16.0, int_gap, ext_gap, tw, tw, td),
                formal_ui.BreakpointBand(float(bp2), 2560.0, 3, 280.0, 24.0, 12.0, 24.0, 32.0, 32.0, 32.0),
            ),
            min_viewport=320.0,
            max_viewport=2560.0,
            max_zoom=1.0,
        )
        verdict = verify_fn(spec)
        exp_ok, exp_rule = reference_responsive_oracle(spec)
        got_ok = isinstance(verdict, formal_ui.LayoutVerified)
        if got_ok != exp_ok:
            raise AssertionError(f"step {step}: verdict {verdict} != expected {(exp_ok, exp_rule)} for {spec}")
        if not got_ok:
            assert isinstance(verdict, formal_ui.LayoutCounterexample)
            if verdict.rule != exp_rule:
                raise AssertionError(f"step {step}: rule {verdict.rule} != expected {exp_rule}")

        if formal_ui.has_z3() and verify_fn is formal_ui.verify_responsive_layout:
            v_z3 = formal_ui.verify_responsive_layout(spec, backend="z3")
            v_ex = formal_ui.verify_responsive_layout(spec, backend="exact")
            if isinstance(v_z3, formal_ui.LayoutVerified) != isinstance(v_ex, formal_ui.LayoutVerified):
                raise AssertionError(f"Z3 vs exact disagreement: {v_z3} vs {v_ex}")

        if got_ok:
            reach["all_bands_valid"] += 1
        else:
            assert isinstance(verdict, formal_ui.LayoutCounterexample)
            if verdict.rule == "horizontal_overflow" and 390 < verdict.width < 1440:
                reach["intermediate_only_overflow"] += 1
            elif verdict.rule == "uncovered_viewport":
                reach["subpixel_media_query_gap"] += 1
            elif verdict.rule == "law_of_proximity":
                reach["proximity_violation"] += 1
            elif verdict.rule == "target_size_sc258":
                reach["target_sc258_violation"] += 1
    return reach


def check_token_contrast_property(verify_fn) -> dict[str, int]:
    """Bounded exhaustive enumeration (bound: 5 * 4 * 3 * 2 + 1 = 121 sheets) across naming, alpha, and dark syntaxes."""
    reach = {
        "both_themes_valid": 0,
        "compound_card_tokens_valid": 0,
        "background_foreground_naming": 0,
        "alpha_foreground_rejected": 0,
        "vacuous_empty_rejected": 0,
        "light_low_contrast": 0,
        "dark_low_contrast": 0,
        "alias_var_resolved": 0,
    }

    # Empty / unrelated token sheet must fail closed (never pass vacuously with 0 pairs)
    empty_verdict = verify_fn(":root { --spacing-md: 16px; --radius-sm: 4px; }")
    if isinstance(empty_verdict, formal_ui.ContrastVerified):
        raise AssertionError(f"vacuous stylesheet passed: {empty_verdict}")
    reach["vacuous_empty_rejected"] += 1

    light_fgs = ["#111827", "#cbd5e1", "var(--palette-slate-900)", "rgba(17, 24, 39, 0.12)", "rgba(17, 24, 39, 0.95)"]
    dark_fgs = ["#f8fafc", "#334155", "rgba(248, 250, 252, 0.08)", "#e2e8f0"]
    dark_syntaxes = ["media", "data-theme", "bare-dark"]
    naming_schemes = ["compound-card", "background-foreground"]

    for l_fg, d_fg, syntax, naming in itertools.product(light_fgs, dark_fgs, dark_syntaxes, naming_schemes):
        if naming == "compound-card":
            bg_name, fg_name, bd_name = "--card-bg", "--card-fg", "--surface-border"
        else:
            bg_name, fg_name, bd_name = "--background", "--foreground", "--control-ring"

        dark_props = f"{bg_name}: #0f172a; {fg_name}: {d_fg}; {bd_name}: #94a3b8;"
        dark_block = (
            f"@media (prefers-color-scheme: dark) {{ :root {{ {dark_props} }} }}"
            if syntax == "media"
            else (
                f'[data-theme="dark"] {{ {dark_props} }}'
                if syntax == "data-theme"
                else f".dark {{ {dark_props} }}"
            )
        )
        css = f":root {{ --palette-slate-900: #0f172a; {bg_name}: #ffffff; {fg_name}: {l_fg}; {bd_name}: #475569; }}\n{dark_block}\n"
        verdict = verify_fn(css)

        l_ok = l_fg not in ("#cbd5e1", "rgba(17, 24, 39, 0.12)")
        d_ok = d_fg not in ("#334155", "rgba(248, 250, 252, 0.08)")
        exp_ok = l_ok and d_ok
        got_ok = isinstance(verdict, formal_ui.ContrastVerified)
        if got_ok != exp_ok:
            raise AssertionError(f"contrast mismatch for {(l_fg, d_fg, syntax, naming)}: {verdict} != {exp_ok}")

        if got_ok:
            reach["both_themes_valid"] += 1
            if naming == "compound-card":
                reach["compound_card_tokens_valid"] += 1
            else:
                reach["background_foreground_naming"] += 1
            if l_fg == "var(--palette-slate-900)":
                reach["alias_var_resolved"] += 1
        else:
            assert isinstance(verdict, formal_ui.ContrastCounterexample)
            if "0.12" in l_fg or "0.08" in d_fg:
                reach["alpha_foreground_rejected"] += 1
            if not l_ok and verdict.theme == "light":
                reach["light_low_contrast"] += 1
            if l_ok and not d_ok and verdict.theme == "dark":
                reach["dark_low_contrast"] += 1
    return reach


def is_valid_tla_step(a: dict, b: dict) -> bool:
    """Exact step-refinement relation checking (a, b) \\in [Next]_vars of models/UIMutationFlow.tla."""
    if a == b:
        return True  # Stuttering step [Next]_vars

    modal_unchanged = (
        a["modalOpen"] == b["modalOpen"]
        and a["focusTarget"] == b["focusTarget"]
        and a["savedFocus"] == b["savedFocus"]
    )
    mut_unchanged = all(
        a[k] == b[k]
        for k in ("tag", "inFlight", "activeReqId", "nextReqId", "draft", "submittedDraft", "lastSubmitted", "committed", "prevCommitted")
    )

    # OpenModal(trig)
    if mut_unchanged and not a["modalOpen"] and b["modalOpen"] and b["focusTarget"] == "modal" and b["savedFocus"] in {"trigger", "row"}:
        return True
    # EscapeModal
    if mut_unchanged and a["modalOpen"] and not b["modalOpen"] and b["savedFocus"] == a["savedFocus"] and b["focusTarget"] == a["savedFocus"]:
        return True
    if not modal_unchanged:
        return False

    # EditDraft(v): permitted ONLY in Idle, Failed, PartialFailure, Conflict, Succeeded (NEVER Pending!)
    if (
        a["tag"] in {"Idle", "Failed", "PartialFailure", "Conflict", "Succeeded"}
        and b["tag"] == "Idle"
        and b["inFlight"] == 0
        and b["activeReqId"] == 0
        and b["nextReqId"] == a["nextReqId"]
        and b["lastSubmitted"] == a["lastSubmitted"]
        and b["committed"] == a["committed"]
        and b["prevCommitted"] == a["committed"]
        and b["submittedDraft"] == b["draft"]
    ):
        return True

    # Submit: permitted ONLY in Idle, Failed, PartialFailure, Conflict
    if (
        a["tag"] in {"Idle", "Failed", "PartialFailure", "Conflict"}
        and b["tag"] == "Pending"
        and b["inFlight"] == 1
        and b["activeReqId"] == a["nextReqId"]
        and b["nextReqId"] == a["nextReqId"] + 1
        and b["draft"] == a["draft"]
        and b["submittedDraft"] == a["draft"]
        and b["lastSubmitted"] == a["draft"]
        and b["committed"] == a["committed"]
        and b["prevCommitted"] == a["committed"]
    ):
        return True

    # CancelPending: Pending -> Idle keeping submittedDraft
    if (
        a["tag"] == "Pending"
        and b["tag"] == "Idle"
        and b["inFlight"] == 0
        and b["activeReqId"] == 0
        and b["nextReqId"] == a["nextReqId"]
        and b["draft"] == a["submittedDraft"]
        and b["submittedDraft"] == a["submittedDraft"]
        and b["lastSubmitted"] == a["lastSubmitted"]
        and b["committed"] == a["committed"]
    ):
        return True

    # ServerOk on activeReqId: Pending -> Succeeded
    if (
        a["tag"] == "Pending"
        and b["tag"] == "Succeeded"
        and b["inFlight"] == 0
        and b["activeReqId"] == 0
        and b["nextReqId"] == a["nextReqId"]
        and b["committed"] == a["submittedDraft"]
        and b["draft"] == a["submittedDraft"]
        and b["prevCommitted"] == a["committed"]
        and b["lastSubmitted"] == a["lastSubmitted"]
    ):
        return True

    # ServerFail, ServerPartialFail, or ServerConflict on activeReqId: Pending -> Failed | PartialFailure | Conflict keeping submittedDraft
    if (
        a["tag"] == "Pending"
        and b["tag"] in {"Failed", "PartialFailure", "Conflict"}
        and b["inFlight"] == 0
        and b["activeReqId"] == 0
        and b["nextReqId"] == a["nextReqId"]
        and b["draft"] == a["submittedDraft"]
        and b["submittedDraft"] == a["submittedDraft"]
        and b["committed"] == a["committed"]
        and b["lastSubmitted"] == a["lastSubmitted"]
    ):
        return True

    # UndoCommit: Succeeded -> Idle restoring prevCommitted
    if (
        a["tag"] == "Succeeded"
        and b["tag"] == "Idle"
        and b["inFlight"] == 0
        and b["activeReqId"] == 0
        and b["nextReqId"] == a["nextReqId"]
        and b["committed"] == a["prevCommitted"]
        and b["draft"] == a["prevCommitted"]
    ):
        return True

    # DismissSucceeded: Succeeded -> Idle keeping committed
    if (
        a["tag"] == "Succeeded"
        and b["tag"] == "Idle"
        and b["inFlight"] == 0
        and b["activeReqId"] == 0
        and b["nextReqId"] == a["nextReqId"]
        and b["committed"] == a["committed"]
        and b["draft"] == a["committed"]
    ):
        return True

    return False


def check_ui_mutation_refinement_property(step_fn) -> dict[str, int]:
    """Stateful exploration (bound: 140 steps) checking TLA+ safety invariants AND [Next]_vars step simulation."""
    rng = random.Random(20261217)
    reach = {
        "duplicate_submit_blocked": 0,
        "cancel_then_stale_ignored": 0,
        "edit_during_pending_blocked": 0,
        "failed_preserves_input": 0,
        "partial_failure_preserves_input": 0,
        "conflict_preserves_input": 0,
        "undo_restores_previous": 0,
        "modal_focus_restored": 0,
    }
    state = formal_ui.UIInteractionState(mutation=formal_ui.Idle(draft=1, committed=1))
    stale_ids: list[int] = []

    for step in range(140):
        m = state.mutation
        if step == 0:
            ev: formal_ui.UIEvent = formal_ui.EditDraft(2)
        elif step == 1:
            ev = formal_ui.Submit()
        elif step == 2:
            ev = formal_ui.Submit()  # duplicate submit while Pending
        elif step == 3:
            ev = formal_ui.EditDraft(3)  # edit attempt while Pending (must not cancel Pending)
        elif step == 4 and isinstance(m, formal_ui.Pending):
            stale_ids.append(m.req_id)
            ev = formal_ui.CancelPending()
        elif step == 5:
            ev = formal_ui.EditDraft(3)
        elif step == 6:
            ev = formal_ui.Submit()
        elif step == 7 and stale_ids:
            ev = formal_ui.ServerOk(req_id=stale_ids[0])  # stale response against newer active req_id
        elif step == 8 and isinstance(m, formal_ui.Pending):
            ev = formal_ui.ServerOk(req_id=m.req_id, reversible=True)
        elif step == 9:
            ev = formal_ui.Undo()
        elif step == 10:
            ev = formal_ui.OpenModal("row")
        elif step == 11:
            ev = formal_ui.EscapeModal()
        else:
            choices: list[formal_ui.UIEvent] = [
                formal_ui.EditDraft(rng.choice([1, 2, 3])),
                formal_ui.Submit(),
                formal_ui.CancelPending(),
                formal_ui.Undo(),
                formal_ui.DismissSuccess(),
                formal_ui.OpenModal(rng.choice(["trigger", "row"])),
                formal_ui.EscapeModal(),
            ]
            if isinstance(m, formal_ui.Pending):
                stale_ids.append(m.req_id)
                choices.extend(
                    [
                        formal_ui.ServerOk(req_id=m.req_id, reversible=True),
                        formal_ui.ServerErr(req_id=m.req_id),
                        formal_ui.ServerPartialErr(req_id=m.req_id),
                        formal_ui.ServerConflict(req_id=m.req_id, remote_value=9),
                    ]
                )
            if stale_ids:
                old_id = rng.choice(stale_ids)
                choices.append(formal_ui.ServerOk(req_id=old_id))
            ev = rng.choice(choices)

        prev = state
        state = step_fn(state, ev)
        abs_prev = formal_ui.refinement_mapping(prev)
        abs_now = formal_ui.refinement_mapping(state)

        # 1. Step simulation obligation: (abs_prev, abs_now) \in [Next]_vars
        if not is_valid_tla_step(abs_prev, abs_now):
            raise AssertionError(f"illegal TLA+ transition on {ev}: {abs_prev} -> {abs_now}")

        # 2. State invariants
        if abs_now["tag"] not in {"Idle", "Pending", "Succeeded", "Failed", "PartialFailure", "Conflict"}:
            raise AssertionError(f"TypeOK tag violated: {abs_now}")
        if (abs_now["tag"] == "Pending") != (abs_now["inFlight"] == 1 and abs_now["activeReqId"] > 0):
            raise AssertionError(f"TypeOK Pending/inFlight violated: {abs_now}")
        if abs_now["inFlight"] > 1:
            raise AssertionError(f"NoDuplicateInFlight violated: {abs_now}")
        if abs_now["tag"] in {"Failed", "PartialFailure", "Conflict"} and abs_now["draft"] != abs_prev["submittedDraft"]:
            raise AssertionError(f"PreserveInputOnFailure violated: {abs_prev} -> {abs_now}")
        if abs_now["tag"] == "Succeeded" and abs_now["committed"] != abs_now["lastSubmitted"]:
            raise AssertionError(f"StaleResponseNeverMutatesActive violated: {abs_now}")
        if not abs_now["modalOpen"] and abs_now["focusTarget"] != abs_now["savedFocus"]:
            raise AssertionError(f"FocusRestoredWhenClosed violated: {abs_now}")
        if abs_now["modalOpen"] and abs_now["focusTarget"] != "modal":
            raise AssertionError(f"Modal focus target violated: {abs_now}")

        if isinstance(prev.mutation, formal_ui.Pending) and isinstance(ev, formal_ui.Submit):
            if state != prev:
                raise AssertionError("duplicate Submit mutated Pending state")
            reach["duplicate_submit_blocked"] += 1
        if isinstance(prev.mutation, formal_ui.Pending) and isinstance(ev, formal_ui.EditDraft):
            if state != prev:
                raise AssertionError("EditDraft during Pending illegally mutated state")
            reach["edit_during_pending_blocked"] += 1
        if (
            isinstance(prev.mutation, formal_ui.Pending)
            and isinstance(ev, (formal_ui.ServerOk, formal_ui.ServerErr, formal_ui.ServerPartialErr, formal_ui.ServerConflict))
            and ev.req_id != prev.mutation.req_id
        ):
            if state != prev:
                raise AssertionError(f"stale response {ev} mutated active Pending state {prev}")
            reach["cancel_then_stale_ignored"] += 1
        if isinstance(prev.mutation, formal_ui.Pending) and isinstance(ev, formal_ui.ServerErr) and ev.req_id == prev.mutation.req_id:
            reach["failed_preserves_input"] += 1
        if isinstance(prev.mutation, formal_ui.Pending) and isinstance(ev, formal_ui.ServerPartialErr) and ev.req_id == prev.mutation.req_id:
            reach["partial_failure_preserves_input"] += 1
        if isinstance(prev.mutation, formal_ui.Pending) and isinstance(ev, formal_ui.ServerConflict) and ev.req_id == prev.mutation.req_id:
            reach["conflict_preserves_input"] += 1
        if isinstance(prev.mutation, formal_ui.Succeeded) and prev.mutation.reversible and isinstance(ev, formal_ui.Undo):
            if abs_now["committed"] != prev.mutation.previous_committed:
                raise AssertionError("Undo did not restore previous_committed")
            reach["undo_restores_previous"] += 1
        if prev.modal_open and isinstance(ev, formal_ui.EscapeModal):
            reach["modal_focus_restored"] += 1
    return reach


class OpenDesignPropertiesTest(unittest.TestCase):
    def test_summary_property_and_broken_variants(self):
        reach = check_summary_property(measure.summarize_viewports)
        for state, count in reach.items():
            self.assertGreater(count, 0, f"unchecked state {state}")

        def bv_ignore_narrow(vps, dark_det, req_conf):
            out = measure.summarize_viewports(vps, dark_det, req_conf)
            keys = ["desktop"] + (["dark"] if dark_det else [])
            out["clean"] = all(measure.viewport_is_clean(vps[k], req_conf) for k in keys)
            return out

        def bv_ignore_dark(vps, dark_det, req_conf):
            out = measure.summarize_viewports(vps, dark_det, req_conf)
            out["clean"] = all(measure.viewport_is_clean(vps[k], req_conf) for k in ("desktop", "narrow"))
            return out

        def bv_ignore_target_size(vps, dark_det, req_conf):
            stripped = {k: {**v, "targetSizeViolations": []} for k, v in vps.items()}
            return measure.summarize_viewports(stripped, dark_det, req_conf)

        for name, variant in [
            ("bv_ignore_narrow", bv_ignore_narrow),
            ("bv_ignore_dark", bv_ignore_dark),
            ("bv_ignore_target_size", bv_ignore_target_size),
        ]:
            with self.assertRaises(AssertionError, msg=f"broken variant {name} survived"):
                check_summary_property(variant)

    def test_target_size_property_and_broken_variants(self):
        reach = check_target_size_property(measure.find_target_size_violations)
        for state, count in reach.items():
            self.assertGreater(count, 0, f"unchecked state {state}")

        def bv_no_circle_pair(controls):
            out = []
            valid = [c for c in controls if c["width"] > 0 and c["height"] > 0]
            for i, a in enumerate(valid):
                if a["width"] >= 23.5 and a["height"] >= 23.5:
                    continue
                cx, cy = a["left"] + a["width"] / 2.0, a["top"] + a["height"] / 2.0
                if any(
                    i != j
                    and math.hypot(
                        cx - min(max(cx, b["left"]), b["left"] + b["width"]),
                        cy - min(max(cy, b["top"]), b["top"] + b["height"]),
                    )
                    < 12.0 - 1e-6
                    for j, b in enumerate(valid)
                ):
                    out.append({"label": a["label"], "width": float(a["width"]), "height": float(a["height"])})
            return out

        def bv_no_spacing_exception(controls):
            return [
                {"label": c["label"], "width": float(c["width"]), "height": float(c["height"])}
                for c in controls
                if 0 < c["width"] < 23.5 or 0 < c["height"] < 23.5
            ]

        for name, variant in [
            ("bv_no_circle_pair", bv_no_circle_pair),
            ("bv_no_spacing_exception", bv_no_spacing_exception),
        ]:
            with self.assertRaises(AssertionError, msg=f"broken variant {name} survived"):
                check_target_size_property(variant)

    def test_theme_merge_property_and_broken_variants(self):
        reach = check_theme_merge_property(measure.merge_allowed_themes)
        for state, count in reach.items():
            self.assertGreater(count, 0, f"unchecked state {state}")
        self.assertFalse(measure.has_dark_theme_rules(["/* @media (prefers-color-scheme: dark) {} .dark {} */"]))
        self.assertTrue(measure.has_dark_theme_rules([".dark { --bg: #111; }"]))

        def bv_drop_dark_themes(la, da):
            return {"themes": dict(la.get("themes", {})), "fonts": sorted(set(la.get("fonts", [])))}

        def bv_clobber_light_root(la, da):
            out = measure.merge_allowed_themes(la, da)
            if da.get("themes", {}).get(""):
                out["themes"][""] = dict(da["themes"][""])
            return out

        for name, variant in [
            ("bv_drop_dark_themes", bv_drop_dark_themes),
            ("bv_clobber_light_root", bv_clobber_light_root),
        ]:
            with self.assertRaises(AssertionError, msg=f"broken variant {name} survived"):
                check_theme_merge_property(variant)

    def test_register_state_machine_and_broken_variant(self):
        reach = check_register_state_machine(design_system.register)
        for state, count in reach.items():
            self.assertGreater(count, 0, f"unchecked state {state}")

        def bv_overwrite_foreign(args):
            root = Path(os.environ["OD_DATA_DIR"]) / "design-systems" / args.id
            if root.exists():
                (root / design_system.MARKER).write_text("")
            return design_system.register(args)

        with self.assertRaises(AssertionError, msg="bv_overwrite_foreign survived"):
            check_register_state_machine(bv_overwrite_foreign)

    def test_formal_layout_smt_property_and_broken_variants(self):
        if os.environ.get("OPEN_DESIGN_REQUIRE_Z3") == "1":
            self.assertTrue(formal_ui.has_z3(), "z3-solver must be active when OPEN_DESIGN_REQUIRE_Z3=1")

        # Boundary validation fail-closed checks (S-01)
        for bad_kwargs in [
            {"columns": -1},
            {"columns": 0},
            {"min_item_width": 0.0},
            {"min_item_width": float("nan")},
            {"outer_margin": -4.0},
            {"min_width": 800.0, "max_width": 400.0},
        ]:
            base_kw = {
                "min_width": 320.0,
                "max_width": 2560.0,
                "columns": 2,
                "min_item_width": 120.0,
                "outer_margin": 16.0,
                "internal_gap": 8.0,
                "external_gap": 16.0,
            }
            base_kw.update(bad_kwargs)
            with self.assertRaises(ValueError):
                formal_ui.BreakpointBand(**base_kw)  # type: ignore[arg-type]
        valid_band = formal_ui.BreakpointBand(320.0, 2560.0, 1, 200.0, 16.0, 8.0, 16.0)
        with self.assertRaises(ValueError):
            formal_ui.ResponsiveLayoutSpec(bands=(valid_band,), min_viewport=1440.0, max_viewport=320.0)
        with self.assertRaises(ValueError):
            formal_ui.ContrastPairRule("--bg", "--fg", float("nan"))

        reach = check_layout_smt_property(formal_ui.verify_responsive_layout)
        for state, count in reach.items():
            self.assertGreater(count, 0, f"unchecked layout SMT state {state}")

        def bv_two_point_sampling_only(spec: formal_ui.ResponsiveLayoutSpec):
            for sample_w in (390.0, 1440.0):
                matched = [b for b in spec.bands if b.min_width <= sample_w <= b.max_width]
                if not matched:
                    return formal_ui.LayoutCounterexample("sample2", "uncovered_viewport", sample_w, 1.0, "missing")
                for b in matched:
                    req = 2 * b.outer_margin + b.columns * b.min_item_width + max(0, b.columns - 1) * b.external_gap
                    if req > sample_w:
                        return formal_ui.LayoutCounterexample("sample2", "horizontal_overflow", sample_w, 1.0, "overflow")
                    if b.internal_gap >= b.external_gap:
                        return formal_ui.LayoutCounterexample("sample2", "law_of_proximity", sample_w, 1.0, "prox")
                    if (b.target_width < 24 or b.target_height < 24) and b.target_center_distance < 24:
                        return formal_ui.LayoutCounterexample("sample2", "target_size_sc258", sample_w, 1.0, "sc258")
            return formal_ui.LayoutVerified("sample2", spec.min_viewport, spec.max_viewport, len(spec.bands))

        def bv_allow_equal_internal_external_gap(spec: formal_ui.ResponsiveLayoutSpec):
            relaxed = formal_ui.ResponsiveLayoutSpec(
                bands=tuple(
                    formal_ui.BreakpointBand(
                        b.min_width,
                        b.max_width,
                        b.columns,
                        b.min_item_width,
                        b.outer_margin,
                        b.internal_gap - 1.0 if b.internal_gap == b.external_gap else b.internal_gap,
                        b.external_gap,
                        b.target_width,
                        b.target_height,
                        b.target_center_distance,
                    )
                    for b in spec.bands
                ),
                min_viewport=spec.min_viewport,
                max_viewport=spec.max_viewport,
                max_zoom=spec.max_zoom,
            )
            return formal_ui.verify_responsive_layout(relaxed)

        def bv_integer_pixel_grid_only(spec: formal_ui.ResponsiveLayoutSpec):
            for w in range(int(spec.min_viewport), int(spec.max_viewport) + 1):
                if not any(b.min_width <= w <= b.max_width for b in spec.bands):
                    return formal_ui.LayoutCounterexample("intgrid", "uncovered_viewport", float(w), 1.0, "gap")
            for b in spec.bands:
                lo = max(spec.min_viewport, b.min_width)
                hi = min(spec.max_viewport, b.max_width)
                if lo > hi:
                    continue
                req = 2 * b.outer_margin + b.columns * b.min_item_width + max(0, b.columns - 1) * b.external_gap
                if req > lo:
                    return formal_ui.LayoutCounterexample("intgrid", "horizontal_overflow", lo, 1.0, "overflow")
                if b.internal_gap >= b.external_gap:
                    return formal_ui.LayoutCounterexample("intgrid", "law_of_proximity", lo, 1.0, "prox")
                if (b.target_width < 24 or b.target_height < 24) and b.target_center_distance < 24:
                    return formal_ui.LayoutCounterexample("intgrid", "target_size_sc258", lo, 1.0, "sc258")
            return formal_ui.LayoutVerified("intgrid", spec.min_viewport, spec.max_viewport, len(spec.bands))

        for name, variant in [
            ("bv_two_point_sampling_only", bv_two_point_sampling_only),
            ("bv_allow_equal_internal_external_gap", bv_allow_equal_internal_external_gap),
            ("bv_integer_pixel_grid_only", bv_integer_pixel_grid_only),
        ]:
            with self.assertRaises(AssertionError, msg=f"broken variant {name} survived"):
                check_layout_smt_property(variant)

    def test_formal_token_contrast_property_and_broken_variant(self):
        reach = check_token_contrast_property(formal_ui.verify_token_contrast_css)
        for state, count in reach.items():
            self.assertGreater(count, 0, f"unchecked token contrast state {state}")

        # Verify multi-file CLI and --pair surface:fg:ratio parsing (C-02.4)
        with tempfile.TemporaryDirectory() as tmp:
            f1 = Path(tmp) / "base.css"
            f2 = Path(tmp) / "dark.css"
            f1.write_text(":root { --card-bg: #ffffff; --card-fg: #111827; }")
            f2.write_text(".dark { --card-bg: #0f172a; --card-fg: #f8fafc; }")
            formal_ui.main(["contrast", str(f1), str(f2), "--pair", "card-bg:card-fg:4.5"])

        # Verify mixed dimension/typography tokens and standalone --card / --card-foreground family isolation (C-03)
        mixed_shadcn_sheet = """
        :root {
          --border-radius: 8px;
          --text-sm: 0.875rem;
          --card-padding: 16px;
          --ring-offset-width: 2px;
          --font-sans: 'Inter', sans-serif;
          --background: #ffffff;
          --foreground: #0f172a;
          --card: #1e293b;
          --card-foreground: #f8fafc;
          --border: #475569;
        }
        .dark {
          --background: #0f172a;
          --foreground: #f8fafc;
          --card: #f8fafc;
          --card-foreground: #0f172a;
          --border: #94a3b8;
        }
        """
        mixed_verdict = formal_ui.verify_token_contrast_css(mixed_shadcn_sheet)
        self.assertIsInstance(mixed_verdict, formal_ui.ContrastVerified, f"mixed token sheet failed: {mixed_verdict}")
        broken_dark_override = mixed_shadcn_sheet.replace("--foreground: #f8fafc;", "--foreground: var(--missing-token);")
        self.assertIsInstance(formal_ui.verify_token_contrast_css(broken_dark_override), formal_ui.ContrastCounterexample)

        hsl_fallback_sheet = """
        :root { --bg: hsl(0, 0%, 100%); --fg: var(--custom-ink, hsl(222, 47%, 11%)); }
        [data-theme="dark"] { --bg: hsl(222 47% 11%); --fg: hsla(210, 40%, 98%, 0.95); }
        """
        self.assertIsInstance(formal_ui.verify_token_contrast_css(hsl_fallback_sheet), formal_ui.ContrastVerified)

        def bv_skip_dark_token_contrast(css: str):
            light_only = css.split("@media", 1)[0].split('[data-theme="dark"]', 1)[0].split(".dark", 1)[0]
            return formal_ui.verify_token_contrast_css(light_only)

        def bv_ignore_alpha_channel(css: str):
            stripped_alpha = css.replace("0.12)", "1.0)").replace("0.08)", "1.0)")
            return formal_ui.verify_token_contrast_css(stripped_alpha)

        def bv_allow_vacuous_zero_pairs(css: str):
            res = formal_ui.verify_token_contrast_css(css)
            if isinstance(res, formal_ui.ContrastCounterexample) and res.surface_token == "<no-surface-token>":
                return formal_ui.ContrastVerified(res.backend, ("light",), 0)
            return res

        for name, variant in [
            ("bv_skip_dark_token_contrast", bv_skip_dark_token_contrast),
            ("bv_ignore_alpha_channel", bv_ignore_alpha_channel),
            ("bv_allow_vacuous_zero_pairs", bv_allow_vacuous_zero_pairs),
        ]:
            with self.assertRaises(AssertionError, msg=f"{name} survived"):
                check_token_contrast_property(variant)

    def test_ui_mutation_refinement_property_and_broken_variants(self):
        reach = check_ui_mutation_refinement_property(formal_ui.step_ui_interaction)
        for state, count in reach.items():
            self.assertGreater(count, 0, f"unchecked UI mutation state {state}")

        def bv_accept_stale_response(state: formal_ui.UIInteractionState, event: formal_ui.UIEvent):
            if isinstance(state.mutation, formal_ui.Pending) and isinstance(event, formal_ui.ServerOk):
                forged = formal_ui.ServerOk(req_id=state.mutation.req_id, reversible=event.reversible)
                return formal_ui.step_ui_interaction(state, forged)
            return formal_ui.step_ui_interaction(state, event)

        def bv_clear_draft_on_error(state: formal_ui.UIInteractionState, event: formal_ui.UIEvent):
            nxt = formal_ui.step_ui_interaction(state, event)
            if isinstance(nxt.mutation, formal_ui.Failed):
                return formal_ui.UIInteractionState(
                    formal_ui.Failed(draft=0, committed=nxt.mutation.committed),
                    nxt.next_req_id,
                    nxt.last_submitted,
                    nxt.modal_open,
                    nxt.focus_target,
                    nxt.saved_focus,
                )
            return nxt

        def bv_edit_cancels_pending(state: formal_ui.UIInteractionState, event: formal_ui.UIEvent):
            if isinstance(event, formal_ui.EditDraft) and isinstance(state.mutation, formal_ui.Pending):
                return formal_ui.UIInteractionState(
                    formal_ui.Idle(draft=event.value, committed=state.mutation.committed),
                    state.next_req_id,
                    state.last_submitted,
                    state.modal_open,
                    state.focus_target,
                    state.saved_focus,
                )
            return formal_ui.step_ui_interaction(state, event)

        for name, variant in [
            ("bv_accept_stale_response", bv_accept_stale_response),
            ("bv_clear_draft_on_error", bv_clear_draft_on_error),
            ("bv_edit_cancels_pending", bv_edit_cancels_pending),
        ]:
            with self.assertRaises(AssertionError, msg=f"broken variant {name} survived"):
                check_ui_mutation_refinement_property(variant)


if __name__ == "__main__":
    unittest.main()
