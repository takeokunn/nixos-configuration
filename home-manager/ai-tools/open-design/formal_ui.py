"""Formal UI/UX verification: disjoint sum-type UI state reducer with TLA+ refinement mapping,
and Z3 / exact-rational constraint verification for continuous responsive widths, Gestalt proximity
spacing, WCAG 2.2 SC 2.5.8 target spacing, and light/dark token contrast matrices.
"""
import argparse
import colorsys
from dataclasses import dataclass
from fractions import Fraction
import json
import math
import os
import re
import sys
from pathlib import Path
from typing import Union

try:
    import z3  # type: ignore
except ImportError:
    z3 = None

COMMENT_RE = re.compile(r"/\*.*?\*/", re.S)
MEDIA_DARK_RE = re.compile(r"@media[^{]*\(\s*prefers-color-scheme\s*:\s*dark\s*\)\s*\{", re.I)
BLOCK_RE = re.compile(r"([^{};]+)\{([^{}]*)\}")
PROP_RE = re.compile(r"(--[\w-]+)\s*:\s*([^;}]+)")
VAR_REF_RE = re.compile(r"^var\(\s*(--[\w-]+)(?:\s*,\s*(.+))?\s*\)$")
HEX_COLOR_RE = re.compile(r"^#([0-9a-fA-F]{3}|[0-9a-fA-F]{4}|[0-9a-fA-F]{6}|[0-9a-fA-F]{8})$")
RGB_COMMA_RE = re.compile(
    r"^rgba?\(\s*(\d{1,3})\s*,\s*(\d{1,3})\s*,\s*(\d{1,3})(?:\s*,\s*([+-]?(?:\d+\.?\d*|\.\d+)%?))?\s*\)$",
    re.I,
)
RGB_SPACE_RE = re.compile(
    r"^rgba?\(\s*(\d{1,3})\s+(\d{1,3})\s+(\d{1,3})(?:\s*/\s*([+-]?(?:\d+\.?\d*|\.\d+)%?))?\s*\)$",
    re.I,
)
HSL_COMMA_RE = re.compile(
    r"^hsla?\(\s*([+-]?(?:\d+\.?\d*|\.\d+))(?:deg)?\s*,\s*([+-]?(?:\d+\.?\d*|\.\d+))%\s*,\s*([+-]?(?:\d+\.?\d*|\.\d+))%(?:\s*,\s*([+-]?(?:\d+\.?\d*|\.\d+)%?))?\s*\)$",
    re.I,
)
HSL_SPACE_RE = re.compile(
    r"^hsla?\(\s*([+-]?(?:\d+\.?\d*|\.\d+))(?:deg)?\s+([+-]?(?:\d+\.?\d*|\.\d+))%\s+([+-]?(?:\d+\.?\d*|\.\d+))%(?:\s*/\s*([+-]?(?:\d+\.?\d*|\.\d+)%?))?\s*\)$",
    re.I,
)
NAMED_COLORS: dict[str, tuple[int, int, int, float]] = {
    "white": (255, 255, 255, 1.0),
    "black": (0, 0, 0, 1.0),
    "transparent": (0, 0, 0, 0.0),
}


def has_z3() -> bool:
    return z3 is not None


def _require_finite(name: str, val: float) -> float:
    f = float(val)
    if not math.isfinite(f):
        raise ValueError(f"{name} must be finite, got {val!r}")
    return f


def _select_backend(backend: str) -> str:
    require_z3 = os.environ.get("OPEN_DESIGN_REQUIRE_Z3") == "1"
    if backend == "z3":
        if z3 is None:
            raise RuntimeError("z3-solver is required for backend='z3' (or OPEN_DESIGN_REQUIRE_Z3=1)")
        return "z3"
    if backend == "exact":
        return "exact"
    if backend == "auto":
        if require_z3 and z3 is None:
            raise RuntimeError("OPEN_DESIGN_REQUIRE_Z3=1 set, but z3-solver is not importable")
        return "z3" if z3 is not None else "exact"
    raise ValueError(f"unknown solver backend: {backend!r}")


# --- 1. Disjoint Sum Types for UI Mutation & Focus State (Make illegal states unrepresentable) ---


@dataclass(frozen=True)
class Idle:
    draft: int
    committed: int


@dataclass(frozen=True)
class Pending:
    req_id: int
    submitted_draft: int
    committed: int


@dataclass(frozen=True)
class Succeeded:
    committed: int
    previous_committed: int
    reversible: bool


@dataclass(frozen=True)
class Failed:
    draft: int
    committed: int


@dataclass(frozen=True)
class PartialFailure:
    draft: int
    committed: int


@dataclass(frozen=True)
class Conflict:
    draft: int
    committed: int
    remote_value: int


UIMutationState = Union[Idle, Pending, Succeeded, Failed, PartialFailure, Conflict]


@dataclass(frozen=True)
class UIInteractionState:
    mutation: UIMutationState
    next_req_id: int = 1
    last_submitted: int = 1
    modal_open: bool = False
    focus_target: str = "trigger"
    saved_focus: str = "trigger"


@dataclass(frozen=True)
class EditDraft:
    value: int


@dataclass(frozen=True)
class Submit:
    reversible: bool = True


@dataclass(frozen=True)
class CancelPending:
    pass


@dataclass(frozen=True)
class ServerOk:
    req_id: int
    reversible: bool = True


@dataclass(frozen=True)
class ServerErr:
    req_id: int


@dataclass(frozen=True)
class ServerPartialErr:
    req_id: int


@dataclass(frozen=True)
class ServerConflict:
    req_id: int
    remote_value: int


@dataclass(frozen=True)
class Undo:
    pass


@dataclass(frozen=True)
class DismissSuccess:
    pass


@dataclass(frozen=True)
class OpenModal:
    trigger_id: str = "trigger"


@dataclass(frozen=True)
class EscapeModal:
    pass


UIEvent = Union[
    EditDraft,
    Submit,
    CancelPending,
    ServerOk,
    ServerErr,
    ServerPartialErr,
    ServerConflict,
    Undo,
    DismissSuccess,
    OpenModal,
    EscapeModal,
]


def step_ui_interaction(state: UIInteractionState, event: UIEvent) -> UIInteractionState:
    """Pure total transition function over disjoint UI states, refined against models/UIMutationFlow.tla."""
    m = state.mutation

    if isinstance(event, OpenModal):
        if state.modal_open:
            return state
        return UIInteractionState(
            mutation=m,
            next_req_id=state.next_req_id,
            last_submitted=state.last_submitted,
            modal_open=True,
            focus_target="modal",
            saved_focus=event.trigger_id,
        )

    if isinstance(event, EscapeModal):
        if not state.modal_open:
            return state
        return UIInteractionState(
            mutation=m,
            next_req_id=state.next_req_id,
            last_submitted=state.last_submitted,
            modal_open=False,
            focus_target=state.saved_focus,
            saved_focus=state.saved_focus,
        )

    if isinstance(event, EditDraft):
        if isinstance(m, (Idle, Failed, PartialFailure, Conflict, Succeeded)):
            return UIInteractionState(
                Idle(draft=event.value, committed=m.committed),
                state.next_req_id,
                state.last_submitted,
                state.modal_open,
                state.focus_target,
                state.saved_focus,
            )
        return state

    if isinstance(event, Submit):
        if isinstance(m, Pending):
            return state
        if isinstance(m, (Idle, Failed, PartialFailure, Conflict)):
            req_id = state.next_req_id
            return UIInteractionState(
                mutation=Pending(req_id=req_id, submitted_draft=m.draft, committed=m.committed),
                next_req_id=req_id + 1,
                last_submitted=m.draft,
                modal_open=state.modal_open,
                focus_target=state.focus_target,
                saved_focus=state.saved_focus,
            )
        return state

    if isinstance(event, CancelPending):
        if not isinstance(m, Pending):
            return state
        return UIInteractionState(
            mutation=Idle(draft=m.submitted_draft, committed=m.committed),
            next_req_id=state.next_req_id,
            last_submitted=state.last_submitted,
            modal_open=state.modal_open,
            focus_target=state.focus_target,
            saved_focus=state.saved_focus,
        )

    if isinstance(event, ServerOk):
        if not isinstance(m, Pending) or event.req_id != m.req_id:
            return state
        return UIInteractionState(
            mutation=Succeeded(committed=m.submitted_draft, previous_committed=m.committed, reversible=event.reversible),
            next_req_id=state.next_req_id,
            last_submitted=state.last_submitted,
            modal_open=state.modal_open,
            focus_target=state.focus_target,
            saved_focus=state.saved_focus,
        )

    if isinstance(event, ServerErr):
        if not isinstance(m, Pending) or event.req_id != m.req_id:
            return state
        return UIInteractionState(
            mutation=Failed(draft=m.submitted_draft, committed=m.committed),
            next_req_id=state.next_req_id,
            last_submitted=state.last_submitted,
            modal_open=state.modal_open,
            focus_target=state.focus_target,
            saved_focus=state.saved_focus,
        )

    if isinstance(event, ServerPartialErr):
        if not isinstance(m, Pending) or event.req_id != m.req_id:
            return state
        return UIInteractionState(
            mutation=PartialFailure(draft=m.submitted_draft, committed=m.committed),
            next_req_id=state.next_req_id,
            last_submitted=state.last_submitted,
            modal_open=state.modal_open,
            focus_target=state.focus_target,
            saved_focus=state.saved_focus,
        )

    if isinstance(event, ServerConflict):
        if not isinstance(m, Pending) or event.req_id != m.req_id:
            return state
        return UIInteractionState(
            mutation=Conflict(draft=m.submitted_draft, committed=m.committed, remote_value=event.remote_value),
            next_req_id=state.next_req_id,
            last_submitted=state.last_submitted,
            modal_open=state.modal_open,
            focus_target=state.focus_target,
            saved_focus=state.saved_focus,
        )

    if isinstance(event, Undo):
        if isinstance(m, Succeeded) and m.reversible:
            return UIInteractionState(
                mutation=Idle(draft=m.previous_committed, committed=m.previous_committed),
                next_req_id=state.next_req_id,
                last_submitted=state.last_submitted,
                modal_open=state.modal_open,
                focus_target=state.focus_target,
                saved_focus=state.saved_focus,
            )
        return state

    if isinstance(event, DismissSuccess):
        if isinstance(m, Succeeded):
            return UIInteractionState(
                mutation=Idle(draft=m.committed, committed=m.committed),
                next_req_id=state.next_req_id,
                last_submitted=state.last_submitted,
                modal_open=state.modal_open,
                focus_target=state.focus_target,
                saved_focus=state.saved_focus,
            )
        return state

    raise TypeError(f"unhandled UIEvent variant: {event!r}")


def refinement_mapping(state: UIInteractionState) -> dict:
    """Concrete-to-abstract Refinement mapping from UIInteractionState to models/UIMutationFlow.tla variables."""
    m = state.mutation
    base = {
        "nextReqId": state.next_req_id,
        "lastSubmitted": state.last_submitted,
        "modalOpen": state.modal_open,
        "focusTarget": state.focus_target,
        "savedFocus": state.saved_focus,
    }
    if isinstance(m, Idle):
        return {
            **base,
            "tag": "Idle",
            "inFlight": 0,
            "activeReqId": 0,
            "draft": m.draft,
            "submittedDraft": m.draft,
            "committed": m.committed,
            "prevCommitted": m.committed,
        }
    if isinstance(m, Pending):
        return {
            **base,
            "tag": "Pending",
            "inFlight": 1,
            "activeReqId": m.req_id,
            "draft": m.submitted_draft,
            "submittedDraft": m.submitted_draft,
            "committed": m.committed,
            "prevCommitted": m.committed,
        }
    if isinstance(m, Succeeded):
        return {
            **base,
            "tag": "Succeeded",
            "inFlight": 0,
            "activeReqId": 0,
            "draft": m.committed,
            "submittedDraft": m.committed,
            "committed": m.committed,
            "prevCommitted": m.previous_committed,
        }
    if isinstance(m, Failed):
        return {
            **base,
            "tag": "Failed",
            "inFlight": 0,
            "activeReqId": 0,
            "draft": m.draft,
            "submittedDraft": m.draft,
            "committed": m.committed,
            "prevCommitted": m.committed,
        }
    if isinstance(m, PartialFailure):
        return {
            **base,
            "tag": "PartialFailure",
            "inFlight": 0,
            "activeReqId": 0,
            "draft": m.draft,
            "submittedDraft": m.draft,
            "committed": m.committed,
            "prevCommitted": m.committed,
        }
    if isinstance(m, Conflict):
        return {
            **base,
            "tag": "Conflict",
            "inFlight": 0,
            "activeReqId": 0,
            "draft": m.draft,
            "submittedDraft": m.draft,
            "committed": m.committed,
            "prevCommitted": m.committed,
        }
    raise TypeError(f"unknown UIMutationState variant: {m!r}")


# --- 2. Z3 / Exact-Interval Responsive Layout, Proximity, and Target-Size Verification ---


@dataclass(frozen=True)
class BreakpointBand:
    min_width: float
    max_width: float
    columns: int
    min_item_width: float
    outer_margin: float
    internal_gap: float
    external_gap: float
    target_width: float = 24.0
    target_height: float = 24.0
    target_center_distance: float = 24.0

    def __post_init__(self) -> None:
        mn = _require_finite("min_width", self.min_width)
        mx = _require_finite("max_width", self.max_width)
        if mn <= 0 or mn > mx:
            raise ValueError(f"invalid band width range [{mn}, {mx}]")
        if not isinstance(self.columns, int) or isinstance(self.columns, bool) or self.columns < 1:
            raise ValueError(f"columns must be an integer >= 1, got {self.columns!r}")
        if _require_finite("min_item_width", self.min_item_width) <= 0:
            raise ValueError(f"min_item_width must be > 0, got {self.min_item_width!r}")
        if _require_finite("outer_margin", self.outer_margin) < 0:
            raise ValueError(f"outer_margin must be >= 0, got {self.outer_margin!r}")
        _require_finite("internal_gap", self.internal_gap)
        if _require_finite("external_gap", self.external_gap) < 0:
            raise ValueError(f"external_gap must be >= 0, got {self.external_gap!r}")
        if _require_finite("target_width", self.target_width) <= 0 or _require_finite("target_height", self.target_height) <= 0:
            raise ValueError("target_width and target_height must be > 0")
        if _require_finite("target_center_distance", self.target_center_distance) < 0:
            raise ValueError("target_center_distance must be >= 0")


@dataclass(frozen=True)
class ResponsiveLayoutSpec:
    bands: tuple[BreakpointBand, ...]
    min_viewport: float = 320.0
    max_viewport: float = 2560.0
    max_zoom: float = 1.0

    def __post_init__(self) -> None:
        mn = _require_finite("min_viewport", self.min_viewport)
        mx = _require_finite("max_viewport", self.max_viewport)
        zm = _require_finite("max_zoom", self.max_zoom)
        if mn <= 0 or mn > mx:
            raise ValueError(f"invalid viewport range [{mn}, {mx}]")
        if zm < 1.0:
            raise ValueError(f"max_zoom must be >= 1.0, got {zm}")
        if not self.bands:
            raise ValueError("bands must be non-empty")


@dataclass(frozen=True)
class LayoutVerified:
    backend: str
    min_viewport: float
    max_viewport: float
    bands_checked: int


@dataclass(frozen=True)
class LayoutCounterexample:
    backend: str
    rule: str
    width: float
    zoom: float
    details: str


LayoutVerdict = Union[LayoutVerified, LayoutCounterexample]


def _frac(x: float) -> Fraction:
    return Fraction(str(x))


def _z3_real_to_float(val) -> float:
    s = str(val)
    if s.endswith("?"):
        s = s[:-1]
    return float(Fraction(s))


def _verify_layout_z3(spec: ResponsiveLayoutSpec) -> LayoutVerdict:
    assert z3 is not None
    w_min = _frac(spec.min_viewport)
    w_max = _frac(spec.max_viewport)
    z_max = _frac(spec.max_zoom)

    W = z3.Real("W")
    Z = z3.Real("Z")

    s_cov = z3.Solver()
    s_cov.add(W >= z3.RealVal(str(w_min)), W <= z3.RealVal(str(w_max)))
    band_clauses = [
        z3.And(W >= z3.RealVal(str(_frac(b.min_width))), W <= z3.RealVal(str(_frac(b.max_width))))
        for b in spec.bands
    ]
    s_cov.add(z3.Not(z3.Or(*band_clauses)))
    if s_cov.check() == z3.sat:
        w_val = round(_z3_real_to_float(s_cov.model()[W]), 2)
        return LayoutCounterexample("z3", "uncovered_viewport", w_val, 1.0, f"viewport width {w_val}px matches no breakpoint band")

    for idx, b in enumerate(spec.bands):
        lo = max(w_min, _frac(b.min_width))
        hi = min(w_max, _frac(b.max_width))
        if lo > hi:
            continue

        s_ref = z3.Solver()
        s_ref.add(W >= z3.RealVal(str(lo)), W <= z3.RealVal(str(hi)))
        s_ref.add(Z >= z3.RealVal("1"), Z <= z3.RealVal(str(z_max)))
        req_width = (
            2 * z3.RealVal(str(_frac(b.outer_margin)))
            + b.columns * z3.RealVal(str(_frac(b.min_item_width))) * Z
            + max(0, b.columns - 1) * z3.RealVal(str(_frac(b.external_gap)))
        )
        s_ref.add(req_width > W)
        if s_ref.check() == z3.sat:
            mdl = s_ref.model()
            w_val = round(_z3_real_to_float(mdl[W]), 2)
            z_val = round(_z3_real_to_float(mdl[Z]), 2)
            return LayoutCounterexample(
                "z3",
                "horizontal_overflow",
                w_val,
                z_val,
                f"band {idx} ({b.columns} cols) overflows at W={w_val}px, zoom={z_val}",
            )

        s_prox = z3.Solver()
        s_prox.add(W >= z3.RealVal(str(lo)), W <= z3.RealVal(str(hi)))
        ig = z3.RealVal(str(_frac(b.internal_gap)))
        eg = z3.RealVal(str(_frac(b.external_gap)))
        s_prox.add(z3.Or(ig < 0, ig >= eg))
        if s_prox.check() == z3.sat:
            w_val = round(_z3_real_to_float(s_prox.model()[W]), 2)
            return LayoutCounterexample(
                "z3",
                "law_of_proximity",
                w_val,
                1.0,
                f"band {idx} internal_gap ({b.internal_gap}px) must be >= 0 and strictly less than external_gap ({b.external_gap}px)",
            )

        s_tgt = z3.Solver()
        s_tgt.add(W >= z3.RealVal(str(lo)), W <= z3.RealVal(str(hi)))
        tw = z3.RealVal(str(_frac(b.target_width)))
        th = z3.RealVal(str(_frac(b.target_height)))
        td = z3.RealVal(str(_frac(b.target_center_distance)))
        s_tgt.add(z3.And(z3.Or(tw < 24, th < 24), td < 24))
        if s_tgt.check() == z3.sat:
            w_val = round(_z3_real_to_float(s_tgt.model()[W]), 2)
            return LayoutCounterexample(
                "z3",
                "target_size_sc258",
                w_val,
                1.0,
                f"band {idx} target {b.target_width}x{b.target_height}px with center distance {b.target_center_distance}px violates SC 2.5.8",
            )

    return LayoutVerified("z3", float(w_min), float(w_max), len(spec.bands))


def _verify_layout_exact(spec: ResponsiveLayoutSpec) -> LayoutVerdict:
    w_min = _frac(spec.min_viewport)
    w_max = _frac(spec.max_viewport)
    z_max = _frac(spec.max_zoom)

    clipped = sorted(
        (max(w_min, _frac(b.min_width)), min(w_max, _frac(b.max_width)))
        for b in spec.bands
        if max(w_min, _frac(b.min_width)) <= min(w_max, _frac(b.max_width))
    )
    if not clipped or clipped[0][0] > w_min:
        return LayoutCounterexample("exact", "uncovered_viewport", round(float(w_min), 2), 1.0, "min_viewport uncovered")
    covered_hi = clipped[0][1]
    for lo, hi in clipped[1:]:
        if lo > covered_hi:
            gap_w = round(float((covered_hi + lo) / 2), 2)
            return LayoutCounterexample("exact", "uncovered_viewport", gap_w, 1.0, f"gap above {float(covered_hi)}px")
        if hi > covered_hi:
            covered_hi = hi
    if covered_hi < w_max:
        return LayoutCounterexample("exact", "uncovered_viewport", round(float(w_max), 2), 1.0, "max_viewport uncovered")

    for idx, b in enumerate(spec.bands):
        lo = max(w_min, _frac(b.min_width))
        hi = min(w_max, _frac(b.max_width))
        if lo > hi:
            continue
        max_req = (
            2 * _frac(b.outer_margin)
            + b.columns * _frac(b.min_item_width) * z_max
            + max(0, b.columns - 1) * _frac(b.external_gap)
        )
        if max_req > lo:
            return LayoutCounterexample(
                "exact",
                "horizontal_overflow",
                round(float(lo), 2),
                round(float(z_max), 2),
                f"band {idx} requires {float(max_req)}px > {float(lo)}px",
            )
        if _frac(b.internal_gap) < 0 or _frac(b.internal_gap) >= _frac(b.external_gap):
            return LayoutCounterexample(
                "exact",
                "law_of_proximity",
                round(float(lo), 2),
                1.0,
                f"band {idx} internal_gap ({b.internal_gap}px) >= external_gap ({b.external_gap}px)",
            )
        if (_frac(b.target_width) < 24 or _frac(b.target_height) < 24) and _frac(b.target_center_distance) < 24:
            return LayoutCounterexample(
                "exact",
                "target_size_sc258",
                round(float(lo), 2),
                1.0,
                f"band {idx} undersized target without 24px spacing",
            )

    return LayoutVerified("exact", float(w_min), float(w_max), len(spec.bands))


def verify_responsive_layout(spec: ResponsiveLayoutSpec, backend: str = "auto") -> LayoutVerdict:
    chosen = _select_backend(backend)
    if chosen == "z3":
        return _verify_layout_z3(spec)
    return _verify_layout_exact(spec)


# --- 3. Light / Dark Design-Token WCAG 2.2 Contrast Matrix Verification ---


@dataclass(frozen=True)
class ContrastPairRule:
    surface_token: str
    foreground_token: str
    min_ratio: float = 4.5

    def __post_init__(self) -> None:
        r = _require_finite("min_ratio", self.min_ratio)
        if r < 1.0 or r > 21.0:
            raise ValueError(f"min_ratio must be in [1.0, 21.0], got {r}")
        if not self.surface_token.startswith("--") or not self.foreground_token.startswith("--"):
            raise ValueError("token names must start with '--'")


@dataclass(frozen=True)
class ContrastVerified:
    backend: str
    themes_checked: tuple[str, ...]
    pairs_checked: int


@dataclass(frozen=True)
class ContrastCounterexample:
    backend: str
    theme: str
    surface_token: str
    foreground_token: str
    ratio: float
    required: float


ContrastVerdict = Union[ContrastVerified, ContrastCounterexample]


def _parse_alpha(raw: str | None) -> float | None:
    if raw is None:
        return 1.0
    s = raw.strip()
    try:
        val = float(s[:-1]) / 100.0 if s.endswith("%") else float(s)
    except ValueError:
        return None
    if not math.isfinite(val) or val < 0.0 or val > 1.0:
        return None
    return val


def parse_css_rgba(raw: str) -> tuple[int, int, int, float] | None:
    s = raw.strip()
    named = NAMED_COLORS.get(s.lower())
    if named is not None:
        return named
    m_hex = HEX_COLOR_RE.match(s)
    if m_hex:
        h = m_hex.group(1)
        if len(h) == 3:
            return (int(h[0] * 2, 16), int(h[1] * 2, 16), int(h[2] * 2, 16), 1.0)
        if len(h) == 4:
            return (int(h[0] * 2, 16), int(h[1] * 2, 16), int(h[2] * 2, 16), int(h[3] * 2, 16) / 255.0)
        if len(h) == 6:
            return (int(h[0:2], 16), int(h[2:4], 16), int(h[4:6], 16), 1.0)
        return (int(h[0:2], 16), int(h[2:4], 16), int(h[4:6], 16), int(h[6:8], 16) / 255.0)
    m_rgb = RGB_COMMA_RE.match(s) or RGB_SPACE_RE.match(s)
    if m_rgb:
        vals = tuple(int(m_rgb.group(i)) for i in (1, 2, 3))
        alpha = _parse_alpha(m_rgb.group(4))
        if all(0 <= v <= 255 for v in vals) and alpha is not None:
            return (vals[0], vals[1], vals[2], alpha)
    m_hsl = HSL_COMMA_RE.match(s) or HSL_SPACE_RE.match(s)
    if m_hsl:
        hue = (float(m_hsl.group(1)) % 360.0) / 360.0
        sat = float(m_hsl.group(2)) / 100.0
        lig = float(m_hsl.group(3)) / 100.0
        alpha = _parse_alpha(m_hsl.group(4))
        if 0.0 <= sat <= 1.0 and 0.0 <= lig <= 1.0 and alpha is not None:
            rf, gf, bf = colorsys.hls_to_rgb(hue, lig, sat)
            return (int(round(rf * 255)), int(round(gf * 255)), int(round(bf * 255)), alpha)
    return None


def composite_over_opaque(fg: tuple[int, int, int, float], bg_rgb: tuple[float, float, float]) -> tuple[float, float, float]:
    fr, fg_g, fb, alpha = fg
    br, bg_g, bb = bg_rgb
    return (
        fr * alpha + br * (1.0 - alpha),
        fg_g * alpha + bg_g * (1.0 - alpha),
        fb * alpha + bb * (1.0 - alpha),
    )


def relative_luminance(rgb: tuple[float, float, float]) -> float:
    def chan(c: float) -> float:
        x = max(0.0, min(255.0, float(c))) / 255.0
        return x / 12.92 if x <= 0.04045 else ((x + 0.055) / 1.055) ** 2.4

    r, g, b = rgb
    return 0.2126 * chan(r) + 0.7152 * chan(g) + 0.0722 * chan(b)


def extract_theme_token_maps(css: str) -> dict[str, dict[str, str]]:
    """Extract raw CSS custom property maps for 'light' and any declared dark theme blocks."""
    cleaned = COMMENT_RE.sub("", css)
    light_raw: dict[str, str] = {}
    dark_raw: dict[str, str] = {}
    has_dark = False

    pos = 0
    non_media_parts: list[str] = []
    while pos < len(cleaned):
        m = MEDIA_DARK_RE.search(cleaned, pos)
        if not m:
            non_media_parts.append(cleaned[pos:])
            break
        non_media_parts.append(cleaned[pos : m.start()])
        depth = 1
        cur = m.end()
        while cur < len(cleaned) and depth > 0:
            if cleaned[cur] == "{":
                depth += 1
            elif cleaned[cur] == "}":
                depth -= 1
            cur += 1
        media_body = cleaned[m.end() : max(m.end(), cur - 1)]
        for _, body in BLOCK_RE.findall(media_body):
            for k, v in PROP_RE.findall(body):
                dark_raw[k] = " ".join(v.split())
                has_dark = True
        pos = cur

    outside = "".join(non_media_parts)
    for selector, body in BLOCK_RE.findall(outside):
        sel = " ".join(selector.split())
        props = [(k, " ".join(v.split())) for k, v in PROP_RE.findall(body)]
        if not props:
            continue
        if re.search(r'data-theme\s*=\s*["\']?dark["\']?|(?:^|[\s,{};]|:root|html|body)\.dark(?![-\w])', sel, re.I):
            has_dark = True
            for k, v in props:
                dark_raw[k] = v
        else:
            for k, v in props:
                light_raw[k] = v

    themes = {"light": dict(light_raw)}
    if has_dark:
        merged_dark = dict(light_raw)
        merged_dark.update(dark_raw)
        themes["dark"] = merged_dark
    return themes


def _resolve_token_rgba(theme_map: dict[str, str], token: str) -> tuple[int, int, int, float] | None:
    cur = token
    fallback: str | None = None
    for _ in range(16):
        val = theme_map.get(cur)
        if val is None:
            return parse_css_rgba(fallback) if fallback is not None else None
        m_var = VAR_REF_RE.match(val)
        if m_var:
            cur = m_var.group(1)
            fallback = m_var.group(2)
            continue
        return parse_css_rgba(val)
    return None


TEXT_SEGMENTS = frozenset({"fg", "foreground", "text", "ink"})
CONTROL_SEGMENTS = frozenset({"border", "focus", "control", "ring", "outline"})
GENERIC_SURFACE_SEGMENTS = frozenset({"bg", "background", "surface", "canvas"})
COMPONENT_SURFACE_SEGMENTS = frozenset({"card", "popover", "modal", "dialog", "sidebar", "muted", "panel"})
SURFACE_SEGMENTS = GENERIC_SURFACE_SEGMENTS | COMPONENT_SURFACE_SEGMENTS
NON_COLOR_SEGMENTS = frozenset(
    {
        "radius",
        "width",
        "height",
        "size",
        "padding",
        "margin",
        "gap",
        "space",
        "spacing",
        "offset",
        "shadow",
        "font",
        "family",
        "weight",
        "leading",
        "tracking",
        "duration",
        "delay",
        "z",
        "index",
        "opacity",
        "scale",
        "px",
        "rem",
    }
)
GENERIC_FAMILIES = frozenset({"", "color", "theme", "ui", "app"})
COLOR_INTENT_RE = re.compile(r"var\s*\(|#|rgba?\s*\(|hsla?\s*\(", re.I)


def _classify_token(token: str) -> tuple[str | None, str]:
    """Return disjoint (role, family) where role is 'surface' | 'text' | 'control' | None."""
    parts = [p.lower() for p in token[2:].split("-") if p]
    if any(p in NON_COLOR_SEGMENTS for p in parts):
        return (None, "")
    role: str | None = None
    role_idx = -1
    # Check foreground/control markers with rightmost precedence so --card-fg -> ('text', 'card') and --surface-border -> ('control', 'surface')
    for idx, seg in enumerate(parts):
        if seg in TEXT_SEGMENTS:
            role, role_idx = "text", idx
        elif seg in CONTROL_SEGMENTS:
            role, role_idx = "control", idx
        elif seg in SURFACE_SEGMENTS and role not in ("text", "control"):
            role, role_idx = "surface", idx
    if role is None:
        return (None, "")
    if role == "surface" and parts[role_idx] in COMPONENT_SURFACE_SEGMENTS:
        raw_prefix = "-".join(parts[: role_idx + 1])
        stripped = [p for p in parts[: role_idx + 1] if p not in GENERIC_FAMILIES]
        family = "-".join(stripped) if stripped else raw_prefix
    else:
        prefix = "-".join(parts[:role_idx])
        family = "" if prefix in GENERIC_FAMILIES else prefix
    return (role, family)


def _token_participates_as_color(themes: dict[str, dict[str, str]], token: str) -> bool:
    for tmap in themes.values():
        if _resolve_token_rgba(tmap, token) is not None:
            return True
        raw = tmap.get(token, "")
        if COLOR_INTENT_RE.search(raw):
            return True
    return False


def discover_default_contrast_rules(
    theme_map: dict[str, str],
    all_themes: dict[str, dict[str, str]] | None = None,
) -> list[ContrastPairRule]:
    themes = all_themes if all_themes is not None else {"light": theme_map}
    surfaces_by_fam: dict[str, list[str]] = {}
    all_surfaces: list[str] = []
    texts: list[tuple[str, str]] = []
    controls: list[tuple[str, str]] = []

    for tok in sorted(theme_map):
        role, fam = _classify_token(tok)
        if role is None or not _token_participates_as_color(themes, tok):
            continue
        if role == "surface":
            surfaces_by_fam.setdefault(fam, []).append(tok)
            all_surfaces.append(tok)
        elif role == "text":
            texts.append((tok, fam))
        elif role == "control":
            controls.append((tok, fam))

    rules: list[ContrastPairRule] = []
    global_surfaces = surfaces_by_fam.get("", []) or all_surfaces
    for fg_tok, fam in texts:
        target_surfaces = surfaces_by_fam.get(fam) or global_surfaces
        for s_tok in target_surfaces:
            rules.append(ContrastPairRule(s_tok, fg_tok, 4.5))
    for ctrl_tok, fam in controls:
        target_surfaces = surfaces_by_fam.get(fam) or global_surfaces
        for s_tok in target_surfaces:
            rules.append(ContrastPairRule(s_tok, ctrl_tok, 3.0))
    return rules


def verify_token_contrast_css(
    css: str,
    rules: list[ContrastPairRule] | None = None,
    backend: str = "auto",
) -> ContrastVerdict:
    chosen = _select_backend(backend)
    themes = extract_theme_token_maps(css)
    active_rules = rules if rules is not None else discover_default_contrast_rules(themes.get("light", {}), themes)
    if not active_rules:
        return ContrastCounterexample(chosen, "light", "<no-surface-token>", "<no-foreground-token>", 0.0, 4.5)

    checked = 0
    for theme_name, tmap in themes.items():
        for rule in active_rules:
            s_rgba = _resolve_token_rgba(tmap, rule.surface_token)
            f_rgba = _resolve_token_rgba(tmap, rule.foreground_token)
            if s_rgba is None or f_rgba is None or s_rgba[3] < 1.0 - 1e-6:
                return ContrastCounterexample(
                    chosen,
                    theme_name,
                    rule.surface_token,
                    rule.foreground_token,
                    0.0,
                    rule.min_ratio,
                )
            s_rgb = (float(s_rgba[0]), float(s_rgba[1]), float(s_rgba[2]))
            f_comp = composite_over_opaque(f_rgba, s_rgb)
            ls = relative_luminance(s_rgb)
            lf = relative_luminance(f_comp)
            hi, lo = (ls, lf) if ls >= lf else (lf, ls)
            ratio = (hi + 0.05) / (lo + 0.05)
            checked += 1

            if chosen == "z3":
                assert z3 is not None
                solver = z3.Solver()
                R = z3.Real("R")
                solver.add(
                    R * (z3.RealVal(str(_frac(round(lo, 8)))) + z3.RealVal("0.05"))
                    == (z3.RealVal(str(_frac(round(hi, 8)))) + z3.RealVal("0.05"))
                )
                solver.add(R < z3.RealVal(str(_frac(rule.min_ratio))))
                if solver.check() == z3.sat:
                    return ContrastCounterexample(
                        "z3",
                        theme_name,
                        rule.surface_token,
                        rule.foreground_token,
                        round(ratio, 2),
                        rule.min_ratio,
                    )
            else:
                if ratio + 1e-9 < rule.min_ratio:
                    return ContrastCounterexample(
                        "exact",
                        theme_name,
                        rule.surface_token,
                        rule.foreground_token,
                        round(ratio, 2),
                        rule.min_ratio,
                    )

    return ContrastVerified(chosen, tuple(themes.keys()), checked)


def _spec_from_dict(data: dict) -> ResponsiveLayoutSpec:
    if not isinstance(data, dict) or "bands" not in data or not isinstance(data["bands"], list):
        raise ValueError("layout spec must be a JSON object with a 'bands' list")
    bands = tuple(
        BreakpointBand(
            min_width=float(b["min_width"]),
            max_width=float(b["max_width"]),
            columns=int(b["columns"]),
            min_item_width=float(b["min_item_width"]),
            outer_margin=float(b.get("outer_margin", 16.0)),
            internal_gap=float(b["internal_gap"]),
            external_gap=float(b["external_gap"]),
            target_width=float(b.get("target_width", 24.0)),
            target_height=float(b.get("target_height", 24.0)),
            target_center_distance=float(b.get("target_center_distance", 24.0)),
        )
        for b in data["bands"]
    )
    return ResponsiveLayoutSpec(
        bands=bands,
        min_viewport=float(data.get("min_viewport", 320.0)),
        max_viewport=float(data.get("max_viewport", 2560.0)),
        max_zoom=float(data.get("max_zoom", 1.0)),
    )


def _norm_tok(name: str) -> str:
    s = name.strip()
    return s if s.startswith("--") else f"--{s}"


def main(argv=None) -> None:
    parser = argparse.ArgumentParser(
        description="Verify responsive UI layout inequalities and light/dark token contrast matrices with Z3."
    )
    sub = parser.add_subparsers(dest="cmd", required=True)

    p_lay = sub.add_parser("layout", help="verify continuous responsive layout, proximity, and target-size constraints")
    p_lay.add_argument("spec", type=Path, help="JSON file specifying responsive breakpoint bands")
    p_lay.add_argument("--backend", choices=("auto", "z3", "exact"), default="auto")

    p_con = sub.add_parser("contrast", help="verify light/dark CSS token contrast ratios")
    p_con.add_argument("tokens", type=Path, nargs="+", help="CSS stylesheet(s) defining custom property tokens")
    p_con.add_argument(
        "--pair",
        action="append",
        default=[],
        help="explicit token pair 'surface:fg:4.5' or '--surface:--fg:4.5' (repeatable)",
    )
    p_con.add_argument("--backend", choices=("auto", "z3", "exact"), default="auto")

    args = parser.parse_args(argv)
    try:
        if args.cmd == "layout":
            spec = _spec_from_dict(json.loads(args.spec.read_text()))
            verdict = verify_responsive_layout(spec, backend=args.backend)
            if isinstance(verdict, LayoutVerified):
                print(
                    json.dumps(
                        {
                            "verified": True,
                            "backend": verdict.backend,
                            "minViewport": verdict.min_viewport,
                            "maxViewport": verdict.max_viewport,
                            "bandsChecked": verdict.bands_checked,
                        },
                        indent=2,
                    )
                )
                return
            print(
                json.dumps(
                    {
                        "verified": False,
                        "backend": verdict.backend,
                        "rule": verdict.rule,
                        "width": verdict.width,
                        "zoom": verdict.zoom,
                        "details": verdict.details,
                    },
                    indent=2,
                )
            )
            sys.exit(1)

        css = "\n".join(p.read_text() for p in args.tokens)
        parsed_rules: list[ContrastPairRule] | None = None
        if args.pair:
            parsed_rules = []
            for raw in args.pair:
                parts = raw.split(":")
                if len(parts) != 3:
                    raise ValueError(f"invalid --pair {raw!r}; expected surface:fg:ratio")
                parsed_rules.append(ContrastPairRule(_norm_tok(parts[0]), _norm_tok(parts[1]), float(parts[2])))
        c_verdict = verify_token_contrast_css(css, rules=parsed_rules, backend=args.backend)
    except (ValueError, KeyError, json.JSONDecodeError, OSError) as exc:
        print(json.dumps({"verified": False, "error": str(exc)}, indent=2), file=sys.stderr)
        sys.exit(2)

    if isinstance(c_verdict, ContrastVerified):
        print(
            json.dumps(
                {
                    "verified": True,
                    "backend": c_verdict.backend,
                    "themesChecked": list(c_verdict.themes_checked),
                    "pairsChecked": c_verdict.pairs_checked,
                },
                indent=2,
            )
        )
        return
    print(
        json.dumps(
            {
                "verified": False,
                "backend": c_verdict.backend,
                "theme": c_verdict.theme,
                "surfaceToken": c_verdict.surface_token,
                "foregroundToken": c_verdict.foreground_token,
                "ratio": c_verdict.ratio,
                "required": c_verdict.required,
            },
            indent=2,
        )
    )
    sys.exit(1)


if __name__ == "__main__":
    main()
