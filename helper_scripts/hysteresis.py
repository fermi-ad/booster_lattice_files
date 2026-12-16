"""CFM hysteresis: the field, gradient and sextupole of the F and D combined-function magnets at the GMPS current,
from measured hysteresis tables, as MAD-X inputs for the modified lattice (lattice_mod, 2026-12-10; hysteresis=True,
off by default for now, see ISSUES.md).

Tables (user 2026-12-10, data_Booster/BGMF_15Hz.csv, BGMD_15Hz.csv, BGMF_20Hz.csv, BGMD_20Hz.csv; 15 Hz for MEV400,
20 Hz for PIP-II): first column the nominal current [A], the rows one cycle from Bmin to Bmax and back; the other
columns the integrated field B L [T m] at x = -50..50 mm, x radial (+ outward), following the magnet's curve, so
along the beam path. End fields are not in the model (out of scope, user).

Per row a polynomial B L(x) = b0 + b1 x + b2 x^2 + ... (x [m], |x| <= fit_mm, order ORDER) gives the field b0 and
the shape b1/b0 [1/m], 2 b2/b0 [1/m^2]. At a GMPS current I (up branch while the GMPS sine rises, down branch while
it falls) the MAD-X strengths of a magnet of bend angle theta and length L are

    K0 = f theta / L,   K1 = f (b1/b0) theta / L,   K2 = f (2 b2/b0) theta / L

with the field factor f = B L(I) / B L_linear(I): the measured field over the field the model's GMPS energy KE assumes
(proportional to the current, anchored at B:VIMAX = KEMAX, ramp_timing), so f = 1 at the extraction anchor and KE
keeps its meaning (the energy from the GMPS current). f differs between F and D (up to ~1.5e-3), which K0 != angle/L
turns into a dipole field error. Two parameters for later fits (user): a current scale (table current = scale x
GMPS current; the machine's currents differ from the measurement's) and a constant field offset per magnet type
[T m] added to b0 (residual magnetization the probes miss); defaults 1 and 0.

The modified lattice reads the values from INPUT_FILE (written per run by run_madx): HYS_FF, HYS_FD (field factors),
HYS_K1F, HYS_K1D (b1/b0 [1/m]), HYS_K2F, HYS_K2D (2 b2/b0 [1/m^2]). Its header line (header_line, parse_header) names
the tables and the parameters.

    import hysteresis as hy
    curves = hy.load_curves(15)
    vals = hy.values_at(curves, current=500.0, rising=True, i_anchor=967.26)
"""
from __future__ import annotations

import re
from math import comb
from pathlib import Path

import numpy as np

import ramp_timing as rt

ROOT = Path(__file__).resolve().parents[1]
DATA = ROOT / "data_Booster"
TABLES = {15: ("BGMF_15Hz.csv", "BGMD_15Hz.csv"), 20: ("BGMF_20Hz.csv", "BGMD_20Hz.csv")}
DEFAULT_HZ = {"MEV400_Booster_lattice": 15, "PIP_II_Booster_lattice": 20}
INPUT_FILE = "CFM_hysteresis.dat"
FIT_MM = 40.0                       # [mm] fit range in x
ORDER = 4                           # polynomial order of the fit in x
NAMES = ("HYS_FF", "HYS_FD", "HYS_K1F", "HYS_K1D", "HYS_K2F", "HYS_K2D")
_HEADER = re.compile(r"^!\s*CFM hysteresis:(.*)$", re.M)


def read_table(path: str | Path) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
    """(nominal current [A] per row, x [mm] per column, B L [T m] rows x columns) of one hysteresis table."""
    with open(path) as f:
        head = f.readline().lstrip("#").split(",")
    x = np.array([float(h.split("=")[1]) for h in head[1:]])
    a = np.loadtxt(path, delimiter=",", skiprows=1)
    return a[:, 0], x, a[:, 1:]


def fit_rows(x_mm: np.ndarray, bl: np.ndarray, fit_mm: float = FIT_MM, order: int = ORDER) -> np.ndarray:
    """Polynomial coefficients b0..b_order [T m / m^n] of B L(x) per row (x in m, |x| <= fit_mm [mm])."""
    ok = np.abs(x_mm) <= fit_mm
    xm = 1e-3 * x_mm[ok]
    return np.array([np.polynomial.polynomial.polyfit(xm, row[ok], order) for row in bl])


def shift_coeffs(c: np.ndarray, x0: float) -> np.ndarray:
    """Coefficients b0..b_n [T m / m^n] (rows) of the same polynomial about x = x0 [m] instead of x = 0."""
    n = c.shape[1]
    out = np.zeros_like(c)
    for k in range(n):                      # b_k(x0) = sum_j C(j, k) b_j x0^(j - k)
        for j in range(k, n):
            out[:, k] += comb(j, k) * c[:, j] * x0 ** (j - k)
    return out


def load_curves(hz: int, fit_mm: float = FIT_MM, tables: tuple[str, str] | None = None,
                x0_mm: dict[str, float] | None = None) -> dict[str, dict]:
    """{"F", "D": {"up", "down": {"I" [A] increasing, "b0" [T m], "k1" = b1/b0 [1/m], "k2" = 2 b2/b0 [1/m^2]},
    "table"}} from the tables of hz (TABLES) or the given (F, D) file names in data_Booster. x0_mm {"F", "D": [mm]}:
    the beam's radial position in the tables' x (default 0): the multipoles are taken about it."""
    files = tables or TABLES[hz]
    x0_mm = x0_mm or {}
    out = {}
    for kind, name in zip(("F", "D"), files):
        I, x, bl = read_table(DATA / name)
        c = shift_coeffs(fit_rows(x, bl, fit_mm), 1e-3 * float(x0_mm.get(kind, 0.0)))
        top = int(np.argmax(I))
        br = {}
        for branch, idx in (("up", np.arange(0, top + 1)), ("down", np.arange(len(I) - 1, top - 1, -1))):
            ii = idx[np.argsort(I[idx], kind="stable")]
            if np.any(np.diff(I[ii]) <= 0):
                raise ValueError(f"{name}: currents of the {branch} branch are not strictly monotonic")
            br[branch] = {"I": I[ii], "b0": c[ii, 0], "k1": c[ii, 1] / c[ii, 0], "k2": 2 * c[ii, 2] / c[ii, 0]}
        out[kind] = {**br, "table": name}
    return out


def _at(br: dict, key: str, i: float, offset: float = 0.0) -> float:
    """Branch value at table current i (held at the ends); b0-based values with the field offset [T m]."""
    b0 = np.interp(i, br["I"], br["b0"])
    if key == "b0":
        return float(b0 + offset)
    # the shape is b_n / b0: the offset changes only b0
    return float(np.interp(i, br["I"], br[key]) * b0 / (b0 + offset))


def values_at(curves: dict[str, dict], current: float, rising: bool, i_anchor: float, scale: float = 1.0,
              offsets: dict[str, float] | None = None) -> dict[str, float]:
    """{HYS_FF, HYS_FD, HYS_K1F, HYS_K1D, HYS_K2F, HYS_K2D} at GMPS current [A] on the up (rising) or down branch.
    i_anchor: the GMPS current [A] at which the model's KE is anchored (B:VIMAX, = KEMAX); the field factor is
    f = B L(scale I) / B L(scale i_anchor, up branch) x i_anchor / I. scale: table current / GMPS current; offsets
    {"F", "D": [T m]} added to b0. Currents outside a table hold its end values."""
    offsets = offsets or {}
    out = {}
    for kind in ("F", "D"):
        c = curves[kind]
        br = c["up" if rising else "down"]
        o = float(offsets.get(kind, 0.0))
        b0 = _at(br, "b0", scale * current, o)
        b0_anchor = _at(c["up"], "b0", scale * i_anchor, o)
        out[f"HYS_F{kind}"] = b0 / b0_anchor * i_anchor / current
        out[f"HYS_K1{kind}"] = _at(br, "k1", scale * current, o)
        out[f"HYS_K2{kind}"] = _at(br, "k2", scale * current, o)
    return out


def gmps_current(settings: dict, t: float) -> tuple[float, bool]:
    """(GMPS current [A], rising) at time t [us] from a ramp_settings() dict: current = amps_per_pc x pc(KE of the
    GMPS sine, rt.ke_gmps_at); rising while the sine goes from its trough (t_offset) to its top (half a period)."""
    i = float(settings["amps_per_pc"] * rt.ke_to_pc(rt.ke_gmps_at(settings, t)))
    period = 1e6 / settings["freq_pulse"]
    return i, bool(((t - settings["t_offset"]) % period) < period / 2)


def anchor_current(settings: dict) -> float:
    """GMPS current [A] of the model's KE anchor (KEMAX, = B:VIMAX)."""
    return float(settings["amps_per_pc"] * rt.ke_to_pc(settings["ke_max"]))


def header_line(hz: int, scale: float = 1.0, offsets: dict[str, float] | None = None, fit_mm: float = FIT_MM,
                tables: tuple[str, str] | None = None, x0_mm: dict[str, float] | None = None) -> str:
    """The modified lattice's header line naming the tables and the parameters (parse_header reads it back)."""
    f, d = tables or TABLES[hz]
    o = offsets or {}
    return (f"! CFM hysteresis: F={f} D={d} hz={hz} scale={float(scale)!r} offset_F={float(o.get('F', 0.0))!r} "
            f"offset_D={float(o.get('D', 0.0))!r} fit_mm={float(fit_mm)!r} x0_F={float((x0_mm or {}).get('F', 0.0))!r} "
            f"x0_D={float((x0_mm or {}).get('D', 0.0))!r} (data_Booster; x0 [mm] = the beam's x in the tables; current scale = table / "
            f"GMPS current, offsets [T m] on b0; K0, K1 = qsf/qsd, K2 = ssf/ssd of the CFMs from the tables, dK1 "
            f"dropped; per-run values in {INPUT_FILE})")


def parse_header(text: str) -> dict | None:
    """{tables (F, D), hz, scale, offsets {F, D}, fit_mm, x0_mm {F, D}} from a lattice's CFM hysteresis header line; None without
    one or with "none"."""
    m = _HEADER.search(text)
    if not m:
        return None
    kv = dict(re.findall(r"(\w+)=(\S+)", m.group(1).split("(")[0]))
    if "F" not in kv:                                    # "! CFM hysteresis: none"
        return None
    return {"tables": (kv["F"], kv["D"]), "hz": int(kv["hz"]), "scale": float(kv["scale"]),
            "offsets": {"F": float(kv["offset_F"]), "D": float(kv["offset_D"])}, "fit_mm": float(kv["fit_mm"]),
            "x0_mm": {"F": float(kv.get("x0_F", 0.0)), "D": float(kv.get("x0_D", 0.0))}}


def write_input(path: str | Path, vals: dict[str, float], note: str | None = None) -> Path:
    """Write INPUT_FILE: HYS_FF .. HYS_K2D (plain floats), with an optional note line."""
    lines = ["! CFM hysteresis inputs (helper_scripts/hysteresis.py)"]
    if note:
        lines.append(f"! {note}")
    lines += [f"{n} = {float(vals[n])!r};" for n in NAMES] + ["RETURN;", ""]
    path = Path(path)
    path.write_text("\n".join(lines))
    return path
