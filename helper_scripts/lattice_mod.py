"""Write the modified Booster lattice, madx_files/<stem>_modified.madx: the lattice plus the elements it does not have yet
(unsurveyed extraction elements), the survey misalignments (on by default) and other edits. It runs with run_madx like
the lattice itself (same input and output files).

Not called "copy" since it is not an exact copy (user 2026-11-02); the module was lattice_copy until 2026-11-13.

Edits:
    elements   from a table (default madx_files/extra_elements.csv, made from the archived lattice by
               studies/archived_lattice/make_extra_elements.py): name, class, ref, offset_m, length_m, source.
               Each becomes <name>_UP (MARKER), <name>_CT (the class, e.g. MKS_KICKER, BEX2), <name>_DN (MARKER)
               at AT(ref) + offset_m and -/+ length_m / 2, like the surveyed L12 kickers; length_m 0 (thin, e.g. the
               old-style BPM MONITORs OLDSTYLE_BPM_*) gives one element <name> at AT(ref) + offset_m.
               Class DOGLEG (2026-12-10, user): the L3 vertical dogleg BDL006, BDLA004, BDL007, BDL003 (DC), thin
               vertical kicks on the straight reference with archived multipoles and edge lenses (edit_dogleg),
               <name>_UP = <name>_EIN, <name>_CT = <name>_KICK, <name>_MT = <name>_MULT, <name>_DN = <name>_EOUT.
               Class ORBUMP (2026-12-11, user): the old L1 ORBUMP ORBD004, ORBD005, ORBD001 (MEV400 only, column
               lattice), the same way in x, bump height X_ORBUMP (fixed setting in the MEV400 MISC file,
               0 = off), or from the supply current I_ORBUMP with make_modified(orbump_current=True).
    classes    element class changes of existing sequence elements (CLASS_CHANGES: the empty L12 extraction
               kicker becomes an MKS_KICKER, user 2026-11-02).
    factors    kick calibration factors {element definition: factor}: the modified lattice defines
               <NAME>_CAL = factor and multiplies the definition's KICK by it (KICK_FACTORS, none now: since
               2026-11-02 the lattices give BEX2..4 their own currents I_BEX<n> and the calibration is in the
               B:BEX<n>S scale devices of the MISC files).
    rmatrix    TWISS with RMATRIX and RE11..RE44 in the twiss columns (pa.model_modes needs them).
    misalign   survey misalignments (2026-11-13): DX, DY, DS, DTHETA, DPHI, DPSI (MAD-X permanent misalignments)
               appended to the sequence lines of the misaligned elements, from a misalignment device file
               (helper_scripts/misalign.py, data_Booster/<date>_MISALIGN_<lattice>.json) and overrides
               ("BMAL3": 0, "BMAS12.dy": 0, "BMAS12.S": 0.5, "BMAS12.dx.O": 1e-3, misalign.batch(...)). Applied
               after the new elements (they are not surveyed, so not misaligned). Also writes the record file
               <out stem>_misalign.json (selection, applied offsets, element offsets), named in the header;
               run_madx reads it for the BPM offsets.
    hysteresis CFM hysteresis (2026-12-10, helper_scripts/hysteresis.py; off by default for now: with the measured K1
               and no dK1 the bare tunes move ~+0.2 / -0.15 and TWISS fails near Q1 = 7, ISSUES.md): K0, K1 (qsf, qsd) and K2
               (ssf, ssd) of the F and D magnets (FMAG, DMAG, BGDS, BGDW) from the measured hysteresis tables at the
               GMPS current, per run from hysteresis.INPUT_FILE (run_madx writes it); the constant dK1 of the
               lattice is dropped here (user: corrections from beam data go into the corrected lattice). Tables by
               the lattice (15 Hz MEV400, 20 Hz PIP-II), a current scale and field offsets as parameters, all named
               in the header line run_madx reads.
    outputs    the output files of WRITE / SURVEY / TRACK get "modified" in their names (MEV400_Booster_modified_twiss.outx,
               ...; 2026-11-14, user), so runs of the plain and the modified lattice keep their own tables.
    perm survey a second SURVEY with PERM_ALIGN_SURVEY=TRUE writing <survey file>_perm.outx (MAD-X's own misaligned
               survey; it applies the rotations about the global axes, see studies/survey_misalignments; kept to
               quantify the rotation effect, user 2026-11-13). On by default.
    track      keep the lattice's TRACK block (default) or remove it; track_start: an element to start the
               tracking at (SEQEDIT FLATTEN / CYCLE / USE just before TRACK, after TWISS and SURVEY, so their tables
               keep the lattice's start), e.g. TREATYPOINT (PIP-II) or L1_START (MEV400, from extra_elements.csv).

One modified lattice at a time (user 2026-11-13): make it with the chosen misalignments, then runs only change the
input files.

    import lattice_mod as lm
    path = lm.make_modified("madx_files/MEV400_Booster_lattice.madx")   # -> madx_files/MEV400_Booster_lattice_modified.madx
                                                                     #    (with the default misalignments)
    path = lm.make_modified("madx_files/MEV400_Booster_lattice.madx", misalign=None)   # without
    path = lm.make_modified("madx_files/MEV400_Booster_lattice.madx", rmatrix=True)
    path = lm.make_modified("madx_files/MEV400_Booster_lattice.madx",
                            misalign="data_Booster/11_13_26_MISALIGN_MEV400.json",
                            misalign_overrides={"BMAS12.dy": 0.0}, track_start="L1_START")

    python helper_scripts/lattice_mod.py madx_files/MEV400_Booster_lattice.madx [--out OUT] [--elements CSV]
        [--rmatrix] [--no-factors] [--misalign FILE | --no-misalign] [--mis-override NAME=V ..] [--mis-batch KIND[.COMP][.S|.O]=V ..]]
        [--no-perm-survey] [--same-output-names] [--no-track | --track-start ELEMENT]
"""
import argparse
import csv
import math
import re
from pathlib import Path

import hysteresis as hy
import misalign as ma

ROOT = Path(__file__).resolve().parents[1]
ELEMENTS_FILE = ROOT / "madx_files/extra_elements.csv"
CLASS_CHANGES = {"EXTRACTION_KICKER_L12_D_CT": "MKS_KICKER"}
# per lattice file stem {definition: factor}; empty since the lattices have I_BEX3/I_BEX4 (2026-11-02; the
# bare-lattice closing ratios were BEX3 0.478403, BEX4 0.944484 x BEX2 for
# MEV400 and 0.522390, 0.923550 for PIP-II)
KICK_FACTORS: dict[str, dict[str, float]] = {}
SUFFIX = "_modified"
# default misalignment device file per lattice file stem (user 2026-11-13: the modified lattice has the calculated
# misalignments by default); a lattice not listed gets none
DEFAULT_MISALIGN = {"MEV400_Booster_lattice": ROOT / "data_Booster/11_13_26_MISALIGN_MEV400.json",
                    "PIP_II_Booster_lattice": ROOT / "data_Booster/11_13_26_MISALIGN_PIP_II.json"}
# DOGLEG elements: kick sign, + = +y (down, away from the septum above), upstream to downstream (user 2026-12-10:
# devices BDL006, BDLA004, BDL007, BDL003, DC; the survey puts BDLA004 25.5 mm low, with the beam)
DOGLEG_SIGNS = {"BDL006": 1, "BDLA004": -1, "BDL007": -1, "BDL003": 1}
# Multipoles of the dogleg magnets (archived pip_lattice booster.ele, DOG03_1..4 = BDL006, BDLA004, BDL007, BDL003):
# integrated K1, K2, K3 (SBEND K1..K3 x the magnet length) and KNL(4..6) (MULDG03_n), all per the archive's unit
# I_DOG / 180 x Brho_INJ / Brho, in which the dipole is DOG_C0 (THETA_DOG = DOG_C0 x the unit). Taken in each magnet's
# own frame: x' = against its kick (the main field bends toward -x').
DOG_C0 = 0.02344
DOGLEG_MULTIPOLES = {
    "BDL006":  (-0.00007091, 0.045547, 0.19956, -8.1984, -1506.3, -354750.0),
    "BDLA004": (-0.000078369, 0.047016, 0.13622, -30.061, 1264.2, 1074800.0),
    "BDL007":  (0.000057844, 0.04848, 0.05206, 8.1984, -2151.8, -561250.0),
    "BDL003":  (-0.00000093, 0.042608, -0.0538, 4.0992, 14794.0, -317690.0),
}
# Magnet axis y [m] (+ down) in the ideal lattice frame at the magnet centre, for the multipole feed-down (2026-12-11,
# user): the beamsheet BDLA-006 / BDLA-004 CT points in the lattice frame (as misalign.py measures BMAL3: 12.02 mm);
# BDL007 and BDL003 are not surveyed: assumed the mirror image (user 2026-12-11), written with a note in the lattice.
DOGLEG_AXIS_DY = {"BDL006": (0.00525, "surveyed (beamsheet BDLA-006)"),
                  "BDLA004": (0.03004, "surveyed (beamsheet BDLA-004)"),
                  "BDL007": (0.03004, "ASSUMED = BDLA004 (mirror image), not surveyed"),
                  "BDL003": (0.00525, "ASSUMED = BDL006 (mirror image), not surveyed")}
# Old L1 ORBUMP, MEV400 only (2026-12-11, user): ORBD004, ORBD005, ORBD001 (beamsheet names), horizontal, a closed
# 3-bump on the straight with height X_ORBUMP [m] (+ out) at the ORBD005 kick point: kicks X/d1, -X/d1 - X/d2, X/d2
# (d1, d2 the kick spacings). X_ORBUMP is a fixed setting (MEV400 MISC file, 0 = off; madx_input KICKERS);
# option orbump_current: from I_ORBUMP (B:ORBMP) with ORBUMP_BL instead.
# Multipoles from the archived pip_lattice (ORBUMP_1/_4 = the outer magnets, ORBUMP_2 = the middle one; K1..K3 x
# the magnet length, MULBUMP KNL4..6), per the archive's kick (outer +0.022, middle -0.044 rad at korbump = 1,
# the +x bump), scaled with the kick. Axes: beamsheet CT points in the ideal lattice frame (x + out).
ORB_L = 0.5585            # magnet length [m] (archive L_ORB, 2014)
ORBUMP_ARCHIVE_KICK = {"ORBD004": 0.022, "ORBD005": -0.044, "ORBD001": 0.022}
_ORB_OUTER = (-0.0023173, 0.10077, -11.625, 1049.5, -46803000.0, 1625200.0)
ORBUMP_MULTIPOLES = {"ORBD004": _ORB_OUTER, "ORBD005": (0.0031418, 0.02218, 3.3586, 135.01, -10305000.0, -3250500.0),
                     "ORBD001": _ORB_OUTER}
ORBUMP_AXIS_DX = {"ORBD004": (-0.0174, "surveyed (beamsheet ORBD004)"),
                  "ORBD005": (0.0461, "surveyed (beamsheet ORBD005)"),
                  "ORBD001": (0.0108, "surveyed (beamsheet ORBD001)")}
ORBUMP_BL = 0.045 * 3.1830783875933606 / 2.2984   # [T m] default orbump_bl (user 2026-12-13): ~45 mm bump at ORBD005
#   on the flat top at 400 MeV (Brho 3.18308 T m; 2.2984 m = ORBD004 -> ORBD005), = 0.06232 T m
ORBUMP_I_REF = 13172.0   # [A] B:ORBMPI at 400 MeV (reading of 2026-12-11, user 2026-12-13): orbump_bl is given at it
ORBUMP_MAX_ORDER = 2     # keep the archived ORBUMP multipoles up to sextupole (K1, K2; user 2026-12-11)
CHICANE_CLASSES = ("DOGLEG", "ORBUMP")
DOGLEG_AFTER = re.compile(r"^\s*DOG_KICK\s*:", re.I)    # the dogleg definitions go after this lattice line
RE_COLUMNS = [f"RE{i}{j}" for i in range(1, 5) for j in range(1, 5)]   # = ping_analysis.RE_COLUMNS
SEQ_LINE = re.compile(r"^(\s*)(\w+)\s*:\s*(\w+)\s*,\s*AT\s*=\s*([-\d.eE+]+)(.*)$")
SEQ_LINE_END = re.compile(r"^(\s*)(\w+)\s*:\s*(\w+)\s*,\s*AT\s*=\s*([-\d.eE+]+)(.*?);(.*)$")
MIS_ATTRS = ("DX", "DY", "DS", "DTHETA", "DPHI", "DPSI")
RECORD_SUFFIX = "_misalign.json"


def read_elements(path: str | Path = ELEMENTS_FILE) -> list[dict]:
    """The element table: dicts with name, class, ref, offset_m [m], length_m [m] (floats), source, lattice (the
    lattice file stem prefix the row is for, e.g. MEV400; "" = all lattices)."""
    with open(path, newline="") as f:
        rows = list(csv.DictReader(f))
    for r in rows:
        r["offset_m"], r["length_m"] = float(r["offset_m"]), float(r["length_m"])
        r["lattice"] = r.get("lattice") or ""
    return rows


def sequence_span(lines: list[str]) -> tuple[int, int]:
    """Line indices of the (only) SEQUENCE statement and its ENDSEQUENCE."""
    start = [i for i, l in enumerate(lines) if re.search(r":\s*SEQUENCE\b", l, re.I)]
    end = [i for i, l in enumerate(lines) if re.match(r"\s*ENDSEQUENCE\s*;", l, re.I)]
    if len(start) != 1 or len(end) != 1:
        raise ValueError(f"expected one SEQUENCE ... ENDSEQUENCE, found {len(start)} / {len(end)}")
    return start[0], end[0]


def edit_lines(lines: list[str], elements: list[dict], class_changes: dict[str, str]) -> list[str]:
    """The lattice lines with the elements inserted in AT order and the class changes applied (inside the
    sequence). Raises ValueError for a ref or a class-change element not in the sequence, or a name that is
    already there."""
    i0, i1 = sequence_span(lines)
    body = lines[i0 + 1:i1]
    at = {}
    for k, l in enumerate(body):
        m = SEQ_LINE.match(l)
        if m:
            at[m.group(2)] = float(m.group(4))
            if m.group(2) in class_changes:
                body[k] = f"{m.group(1)}{m.group(2)}: {class_changes[m.group(2)]}, AT={m.group(4)}{m.group(5)}"
    if missing := [n for n in class_changes if n not in at]:
        raise ValueError(f"class change for elements not in the sequence: {missing}")
    indent = next((SEQ_LINE.match(l).group(1) for l in body if SEQ_LINE.match(l)), "\t")
    new = []
    for e in elements:
        if e["ref"] not in at:
            raise ValueError(f"{e['name']}: ref {e['ref']} not in the sequence")
        s = at[e["ref"]] + e["offset_m"]
        if e["class"] in CHICANE_CLASSES:
            parts = (("UP", f"{e['name']}_EIN", -0.5), ("CT", f"{e['name']}_KICK", 0.0), ("MT", f"{e['name']}_MULT", 0.0),
                     ("DN", f"{e['name']}_EOUT", 0.5))
        elif e["length_m"]:
            parts = (("UP", "MARKER", -0.5), ("CT", e["class"], 0.0), ("DN", "MARKER", 0.5))
        else:
            parts = ((None, e["class"], 0.0),)
        for part, cls, ds in parts:
            name = f"{e['name']}_{part}" if part else e["name"]
            if name in at:
                raise ValueError(f"{name} is already in the sequence")
            note = f" ! {e['source']}" if part in ("CT", None) else ""
            new.append((s + ds * e["length_m"], f"{indent}{name}: {cls}, AT={s + ds * e['length_m']!r};{note}"))
    out = []
    pending = sorted(new)
    for l in body:
        m = SEQ_LINE.match(l)
        while m and pending and pending[0][0] < float(m.group(4)):
            out.append(pending.pop(0)[1])
        out.append(l)
    out += [p[1] for p in pending]
    return lines[:i0 + 1] + out + lines[i1:]


def _thin_bends(n: str, plane: str, d: int, kick: str, length: str, pin: str, unit: str, coeffs: tuple,
                offset: float, src: str, axis_var: str) -> list[str]:
    """Definitions of one thin bend magnet n on the straight reference (see edit_dogleg): plane "x" or "y" (the bend
    plane), d = +-1: the magnet's frame x' = d x (the bend-plane axis; x' against the kick in operation), kick: the
    main kick expression [rad] (signed, along the plane axis), length: face-to-face length expression, pin: the
    design slope before the magnet (expression), unit: the multipole scale (expression; 1 = the archive's field),
    coeffs: integrated K1..K6 per unit (magnet frame), offset: magnet axis along the plane axis [m] (global sign),
    axis_var: its MAD-X name."""
    lens = "RM21" if plane == "y" else "RM43"              # edge lens in the plane not bent
    kicker = "VKICKER" if plane == "y" else "HKICKER"
    tilt = (f"{d}*PI/2" if plane == "y" else ("0" if d == 1 else "PI"))
    out = []
    if src.startswith("ASSUMED"):
        out.append(f"! NOTE: {axis_var} is an ASSUMED number, not a measurement: {src}")
    out += [f"{axis_var} = {offset!r};   ! {src}",
            f"{n}_KM := {kick};   ! main kick [rad]",
            f"{n}_PIN := {pin};",
            f"{n}_POUT := {n}_PIN + {n}_KM;",
            f"{n}_U := {unit};",
            f"{n}_A := {d}*({axis_var} - {n}_KM*{length}/6);   ! axis in x' from the kick point (sagitta incl.) [m]"]
    out += [f"{n}_K{j} := {c!r}*{n}_U;" for j, c in enumerate(coeffs, start=1)]

    def reexp(m: int) -> str:
        terms = []
        for j in range(max(m, 1), 7):
            p = j - m
            terms.append(f"{n}_K{j}" if p == 0 else f"{n}_K{j}*(-{n}_A)^{p}/{math.factorial(p)}")
        return " + ".join(terms)

    out += [f"{n}_M{m} := {reexp(m)};" for m in range(7)]
    knl = ", ".join(f"{n}_M{m}" for m in range(1, 7))
    out += [f"{n}_EIN  : MATRIX, {lens} := {n}_KM/{length}*{n}_PIN/SQRT(1 - {n}_PIN^2);",
            f"{n}_KICK : {kicker}, L = 0, KICK := {n}_KM {'+' if d < 0 else '-'} {n}_M0;",
            f"{n}_MULT : MULTIPOLE, TILT = {tilt}, KNL := {{0, {knl}}};",
            f"{n}_EOUT : MATRIX, {lens} := -{n}_KM/{length}*{n}_POUT/SQRT(1 - {n}_POUT^2);"]
    return out


def edit_dogleg(lines: list[str], elements: list[dict], orbump_bl: float | None = None,
                orbump_i_ref: float | None = None) -> list[str]:
    """The lines with the definitions of the DOGLEG and ORBUMP elements (after the lattice's DOG_KICK definition;
    call after edit_lines). Each magnet (_thin_bends): a thin kicker at its centre (VKICKER for the dogleg, HKICKER
    for the ORBUMP), KICK = the main kick + the feed-down dipole; a MULTIPOLE at the centre in the magnet's frame
    (x' against its kick in operation: TILT -sign x pi/2 for the dogleg, pi / 0 for the outer / middle ORBUMP) with
    the archived multipoles re-expanded about the straight reference from the magnet axis (*_AXIS_*), the kick point
    moved by the sagitta KICK x L / 6 so the field is the one at the mean orbit in the magnet, as in
    studies/thin_magnets/dogleg_thin.madx; and a MATRIX edge lens at each face in the plane not bent (RM21 for the
    dogleg, RM43 for the ORBUMP): with b = -KICK / L and the design slope p at the face, -b p / sqrt(1 - p^2) at the
    entry and +b p / sqrt(1 - p^2) at the exit (main dipole field only). Design slopes chained from 0 before the
    first magnet of each system.
    Dogleg: KICK = sign x DOG_K, DOG_K = SIN(THETA_DOG) (the lattice's angle at I_DOG; Z_DOG the face-to-face
    length), multipoles per DOG_U = THETA_DOG / DOG_C0. ORBUMP (MEV400 rows only): KICK from X_ORBUMP (common file),
    ORB_L, multipoles per kick / ORBUMP_ARCHIVE_KICK. With orbump_bl [T m] (option, 2026-12-13, user: the integrated
    field of a chicane edge (outer) magnet at the 400 MeV operating current orbump_i_ref, default ORBUMP_I_REF) the
    bump comes from the supply current instead: X_ORBUMP_I := ORBUMP_BL * I_ORBUMP / ORBUMP_IREF / Brho * d1, i.e.
    the first outer magnet kicks ORBUMP_BL * I_ORBUMP / ORBUMP_IREF / Brho (+ = + out bump) and the others close
    the bump; X_ORBUMP is then not used.
    Raises ValueError for a magnet missing from the tables, a
    dogleg that does not close, or no DOG_KICK line."""
    rows = [e for e in elements if e["class"] in CHICANE_CLASSES]
    if not rows:
        return lines
    at = {}
    for l in lines:
        m = SEQ_LINE.match(l)
        if m:
            at[m.group(2)] = float(m.group(4))
    rows.sort(key=lambda e: at[f"{e['name']}_CT"])
    dog = [e["name"] for e in rows if e["class"] == "DOGLEG"]
    orb = [e["name"] for e in rows if e["class"] == "ORBUMP"]
    for names, tables in ((dog, ((DOGLEG_SIGNS, "DOGLEG_SIGNS"), (DOGLEG_MULTIPOLES, "DOGLEG_MULTIPOLES"),
                                 (DOGLEG_AXIS_DY, "DOGLEG_AXIS_DY"))),
                          (orb, ((ORBUMP_ARCHIVE_KICK, "ORBUMP_ARCHIVE_KICK"), (ORBUMP_MULTIPOLES, "ORBUMP_MULTIPOLES"),
                                 (ORBUMP_AXIS_DX, "ORBUMP_AXIS_DX")))):
        for table, what in tables:
            if bad := [n for n in names if n not in table]:
                raise ValueError(f"elements not in {what}: {bad}")
    if sum(DOGLEG_SIGNS[n] for n in dog):
        raise ValueError(f"the dogleg does not close: signs {[DOGLEG_SIGNS[n] for n in dog]}")
    if orb and [ORBUMP_ARCHIVE_KICK[n] > 0 for n in orb] != [True, False, True]:
        raise ValueError(f"expected the ORBUMP as outer, middle, outer magnets, got {orb}")
    k = next((i for i, l in enumerate(lines) if DOGLEG_AFTER.match(l)), None)
    if k is None:
        raise ValueError("no DOG_KICK definition in the lattice to put the dogleg after")
    block = []
    if dog:
        block += ["", "! ---- L3 dogleg (helper_scripts/lattice_mod.py, DOGLEG): thin vertical kicks on the straight reference,",
                  "! archived multipoles about each magnet's axis, MATRIX edge lenses in x at the faces (dipole field only)",
                  "DOG_K := SIN(THETA_DOG);   ! py after one magnet entered parallel to its axis [rad]",
                  f"DOG_U := THETA_DOG/{DOG_C0};   ! the archive's unit I_DOG/180 x Brho_INJ/Brho (dipole = {DOG_C0} x DOG_U)",
                  "! NOTE: the magnet axis offsets <magnet>_DY [m] (+ down, ideal lattice frame) are a misalignment-like input,",
                  "! put here only for the multipole feed-down; normally they would not be in this file (user 2026-12-11)."]
        pin = "0"
        for n in dog:
            sg = DOGLEG_SIGNS[n]
            dy, src = DOGLEG_AXIS_DY[n]
            block += _thin_bends(n, "y", -sg, f"{sg}*DOG_K", "Z_DOG", pin, "DOG_U", DOGLEG_MULTIPOLES[n], dy, src,
                                 f"{n}_DY")
            pin = f"{n}_POUT"
    if orb:
        s1, s2, s3 = (at[f"{n}_CT"] for n in orb)
        d1, d2 = s2 - s1, s3 - s2
        xv = "X_ORBUMP" if orbump_bl is None else "X_ORBUMP_I"
        kicks = {orb[0]: f"{xv}/{d1!r}", orb[1]: f"-{xv}/{d1!r} - {xv}/{d2!r}", orb[2]: f"{xv}/{d2!r}"}
        if orbump_bl is None:
            src_txt = ["! reference, a closed bump of height X_ORBUMP [m] (+ out; common file, fixed setting, 0 = off) at the"]
        else:
            src_txt = ["! reference, a closed bump from the supply current I_ORBUMP [A] (common file: B:ORBMPI x the pulse) at the",
                       f"ORBUMP_BL = {float(orbump_bl)!r};   ! chicane edge (outer) magnet integrated field [T m] at ORBUMP_IREF (user)",
                       f"ORBUMP_IREF = {float(orbump_i_ref or ORBUMP_I_REF)!r};   ! the 400 MeV operating current [A] (B:ORBMPI)",
                       f"X_ORBUMP_I := ORBUMP_BL*I_ORBUMP/ORBUMP_IREF/Brho*{d1!r};   ! bump height [m] (+ out); X_ORBUMP not used"]
        block += ["", "! ---- old L1 ORBUMP, MEV400 (helper_scripts/lattice_mod.py, ORBUMP): thin horizontal kicks on the straight",
                  *src_txt,
                  f"! middle kick; archived multipoles to order {ORBUMP_MAX_ORDER} (K1, K2: up to sextupole) about each magnet's surveyed axis,",
                  "! MATRIX edge lenses in y (dipole field only)",
                  f"ORB_L = {ORB_L!r};   ! magnet length [m] (archive)",
                  "! NOTE: the magnet axis offsets <magnet>_DX [m] (+ out, ideal lattice frame) are a misalignment-like input,",
                  "! put here only for the multipole feed-down; normally they would not be in this file (user 2026-12-11)."]
        pin = "0"
        for n in orb:
            ka = ORBUMP_ARCHIVE_KICK[n]
            dx, src = ORBUMP_AXIS_DX[n]
            block += _thin_bends(n, "x", -1 if ka > 0 else 1, kicks[n], "ORB_L", pin, f"{n}_KM/({ka!r})",
                                 tuple(c if j <= ORBUMP_MAX_ORDER else 0.0
                                       for j, c in enumerate(ORBUMP_MULTIPOLES[n], start=1)), dx, src, f"{n}_DX")
            pin = f"{n}_POUT"
    return lines[:k + 1] + block + lines[k + 1:]


def edit_factors(lines: list[str], factors: dict[str, float]) -> list[str]:
    """The lines with <NAME>_CAL = factor; before each element definition NAME (outside the sequence) and its KICK
    multiplied by <NAME>_CAL. Raises ValueError unless each NAME has exactly one definition with a KICK."""
    i0, i1 = sequence_span(lines)
    out = list(lines)
    for name, f in factors.items():
        hits = [i for i, l in enumerate(lines) if (i < i0 or i > i1) and re.match(rf"\s*{name}\s*:", l, re.I)]
        if len(hits) != 1 or not re.search(r"KICK\s*:?=", lines[hits[0]], re.I):
            raise ValueError(f"{name}: expected one definition with a KICK, found {len(hits)}")
        i = hits[0]
        out[i] = re.sub(r"(KICK\s*:?=\s*)", rf"\g<1>{name}_CAL*", out[i], count=1, flags=re.I)
        out[i] = f"{name}_CAL = {float(f)!r}; ! lattice_mod factor\n{out[i]}"
    return out


def edit_rmatrix(lines: list[str]) -> list[str]:
    """The lines with RMATRIX on every TWISS command and RE11..RE44 added to the twiss SELECT columns."""
    out = []
    for l in lines:
        if re.match(r"\s*select\s*,\s*flag\s*=\s*twiss\s*,.*column\s*=", l, re.I):
            l = re.sub(r"\s*;", "," + ",".join(c.lower() for c in RE_COLUMNS) + ";", l, count=1)
        elif re.match(r"\s*TWISS\s*,", l, re.I) and not re.search(r"\bRMATRIX\b", l, re.I):
            l = re.sub(r"(\s*TWISS)\s*,", r"\1,RMATRIX,", l, count=1, flags=re.I)
        out.append(l)
    if sum("RMATRIX" in l for l in out) == 0 or sum("re11" in l for l in out) == 0:
        raise ValueError("no TWISS / twiss SELECT line found for RMATRIX")
    return out


def edit_misalign(lines: list[str], offsets: dict[str, dict[str, float]]) -> list[str]:
    """The lines with DX..DPSI [m, rad] (offsets {element: {dx..dpsi}}, zeros left out) appended to the sequence
    lines of those elements. Raises ValueError for an element not in the sequence or already misaligned."""
    i0, i1 = sequence_span(lines)
    out, done = list(lines), set()
    for i in range(i0 + 1, i1):
        m = SEQ_LINE_END.match(lines[i])
        if not m or m.group(2) not in offsets:
            continue
        name, rest = m.group(2), m.group(5)
        if re.search(r",\s*D(X|Y|S|THETA|PHI|PSI)\s*=", rest, re.I):
            raise ValueError(f"{name} already has a misalignment attribute")
        off = offsets[name]
        attrs = "".join(f", {a}={float(off[a.lower()])!r}" for a in MIS_ATTRS if off.get(a.lower(), 0.0) != 0.0)
        out[i] = f"{m.group(1)}{name}: {m.group(3)}, AT={m.group(4)}{rest}{attrs};{m.group(6)}"
        done.add(name)
    if missing := sorted(set(offsets) - done):
        raise ValueError(f"misaligned elements not in the sequence: {missing[:10]}{' ...' if len(missing) > 10 else ''}")
    return out


_HYS_VARS = {"qsf": "HYS_FF*HYS_K1F*FMAG_ANG/blengthf", "qsd": "HYS_FD*HYS_K1D*DMAG_ANG/blengthd",
             "ssf": "HYS_FF*HYS_K2F*FMAG_ANG/blengthf", "ssd": "HYS_FD*HYS_K2D*DMAG_ANG/blengthd"}


def edit_hysteresis(lines: list[str]) -> list[str]:
    """The lines with the CFM hysteresis (hysteresis.py): CALL of hysteresis.INPUT_FILE after the common input file,
    qsf, qsd, ssf, ssd from its values (dK1 dropped; the original kept in a comment), and K0 = HYS_F<F|D> x ANGLE / L
    on the FMAG, DMAG, BGDS, BGDW definitions. Raises ValueError if the lattice does not have one of them."""
    out, done = [], set()
    for l in lines:
        m = re.match(r"^\s*(qsf|qsd|ssf|ssd)\s*:?=\s*([^;]*);", l, re.I)
        if m and m.group(1).lower() in _HYS_VARS:
            v = m.group(1).lower()
            out.append(f"{v} := {_HYS_VARS[v]};\t! CFM hysteresis (lattice_mod); was {m.group(2).strip()}")
            done.add(v)
            continue
        m = re.match(r"^(\s*(FMAG|DMAG|BGDS|BGDW)\s*:\s*RBEND\s*,.*?L\s*=\s*)(\w+)(.*?ANGLE\s*=\s*)([^,;]+)(.*)$", l, re.I)
        if m:
            kind = "F" if "FMAG_ANG" in m.group(5).upper() else "D"
            l = f"{m.group(1)}{m.group(3)}{m.group(4)}{m.group(5).strip()}, K0 = HYS_F{kind}*{m.group(5).strip()}/{m.group(3)}{m.group(6)}"
            done.add(m.group(2).upper())
        out.append(l)
        if re.match(r"^\s*call\s*,\s*file\s*=\s*['\"]Common_Booster_input\.dat['\"]", l, re.I):
            out.append(f"call, file = '{hy.INPUT_FILE}';\t! CFM hysteresis values per run (run_madx)")
            done.add("call")
    missing = {"call", "qsf", "qsd", "ssf", "ssd", "FMAG", "DMAG"} - done
    if missing:
        raise ValueError(f"CFM hysteresis: the lattice has no {sorted(missing)}")
    return out


def edit_outputs(lines: list[str], tag: str = "modified") -> list[str]:
    """The lines with the output files of WRITE, SURVEY and TRACK renamed, so the modified lattice does not overwrite
    the lattice's: <X>_Booster_<what> -> <X>_Booster_<tag>_<what> (e.g. MEV400_Booster_modified_twiss.outx), any other
    name -> <tag>_<name>. Input files (CALL) are not touched."""
    def rename(m: re.Match) -> str:
        name = m.group(2)
        new = name.replace("_Booster_", f"_Booster_{tag}_", 1) if "_Booster_" in name else f"{tag}_{name}"
        return f"{m.group(1)}{new}{m.group(3)}"
    out = []
    for l in lines:
        if re.match(r"\s*(WRITE|SURVEY|TRACK)\s*,", l, re.I):
            l = re.sub(r"(FILE\s*=\s*['\"])([^'\"]+)(['\"])", rename, l, count=1, flags=re.I)
        out.append(l)
    return out


def edit_perm_survey(lines: list[str]) -> list[str]:
    """The lines with a second SURVEY after each SURVEY: PERM_ALIGN_SURVEY=TRUE, FILE <name>_perm.outx."""
    out = []
    for l in lines:
        out.append(l)
        if re.match(r"\s*SURVEY\s*,", l, re.I):
            perm = re.sub(r"PERM_ALIGN_SURVEY\s*=\s*\w+", "PERM_ALIGN_SURVEY=TRUE", l, flags=re.I)
            if "PERM_ALIGN_SURVEY" not in perm.upper():
                perm = re.sub(r"\s*;", ", PERM_ALIGN_SURVEY=TRUE;", perm, count=1)
            perm = re.sub(r"(FILE\s*=\s*['\"])([^'\"]*?)(\.outx['\"])", r"\1\2_perm\3", perm, flags=re.I)
            out.append(perm)
    return out


def edit_track(lines: list[str], track: bool = True, start: str | None = None) -> list[str]:
    """The lines without the TRACK ... ENDTRACK block (track False), or with SEQEDIT (FLATTEN, CYCLE to start,
    FLATTEN) and USE just before TRACK (start given), so only the tracking starts there."""
    i_tr = [i for i, l in enumerate(lines) if re.match(r"\s*TRACK\s*,", l, re.I)]
    i_end = [i for i, l in enumerate(lines) if re.match(r"\s*ENDTRACK\s*;", l, re.I)]
    if not track:
        if len(i_tr) != len(i_end):
            raise ValueError("TRACK and ENDTRACK do not pair up")
        drop = {k for a, b in zip(i_tr, i_end) for k in range(a, b + 1)}
        return [l for k, l in enumerate(lines) if k not in drop]
    if start is None:
        return lines
    if len(i_tr) != 1:
        raise ValueError(f"track_start needs exactly one TRACK command, found {len(i_tr)}")
    i0, i1 = sequence_span(lines)
    if not any((m := SEQ_LINE.match(l)) and m.group(2) == start for l in lines[i0 + 1:i1]):
        raise ValueError(f"track_start {start} not in the sequence")
    seq = re.search(r"^\s*(\w+)\s*:\s*SEQUENCE\b", lines[i0], re.I).group(1)
    block = [f"! tracking from {start} (lattice_mod): TWISS and SURVEY above keep the lattice's start",
             f"SEQEDIT, SEQUENCE={seq};", "FLATTEN;", f"CYCLE, START={start};", "FLATTEN;", "ENDEDIT;",
             f"USE, SEQUENCE={seq};"]
    return lines[:i_tr[0]] + block + lines[i_tr[0]:]


def make_modified(lattice: str | Path, out: str | Path | None = None, elements: str | Path | None = ELEMENTS_FILE,
              class_changes: dict[str, str] | None = None, factors: dict[str, float] | None = None,
              rmatrix: bool = False, misalign: str | Path | None | bool = True,
              misalign_overrides: dict[str, float] | None = None, perm_survey: bool = True, track: bool = True,
              track_start: str | None = None, outputs_tag: str | None = "modified", hysteresis: bool = False,
              hyst_scale: float = 1.0, hyst_offsets: dict[str, float] | None = None,
              hyst_fit_mm: float = hy.FIT_MM, hyst_x0_mm: dict[str, float] | None = None,
              orbump_current: bool = False, orbump_bl: float | None = None,
              orbump_i_ref: float | None = None) -> Path:
    """Write the modified lattice (default <lattice stem>_modified.madx next to the lattice); returns its path.
    elements: table file (None = no new elements); class_changes default CLASS_CHANGES; factors default
    KICK_FACTORS of the lattice ({} = none); rmatrix: TWISS with RMATRIX and RE11..RE44 columns; misalign: a
    misalignment device file, True (default) = DEFAULT_MISALIGN of the lattice (none if not listed), None or False
    = none; with misalign_overrides (misalign.applied), which also writes the
    record <out stem>_misalign.json (an old record is removed when misalign is None); perm_survey: the second
    SURVEY with PERM_ALIGN_SURVEY=TRUE; track: keep the TRACK block; track_start: element to start tracking at;
    outputs_tag: the output files get it in their names (edit_outputs, default "modified": MEV400_Booster_modified_
    twiss.outx, ...), so plain and modified runs keep their own tables; None = the lattice's names; hysteresis: the
    CFM hysteresis (edit_hysteresis; tables hysteresis.DEFAULT_HZ of the lattice), hyst_scale (table / GMPS
    current), hyst_offsets {"F", "D": [T m]} on b0, hyst_fit_mm (fit range in x [mm]), hyst_x0_mm {"F", "D": [mm]}
    (the beam's x in the tables, default 0); orbump_current (MEV400, off by default): the old L1 ORBUMP bump from
    the supply current I_ORBUMP (B:ORBMP in the MISC file) with orbump_bl [T m] of an edge magnet at the
    400 MeV operating current orbump_i_ref [A] (defaults ORBUMP_BL, ORBUMP_I_REF; edit_dogleg) instead of
    X_ORBUMP."""
    lattice = Path(lattice)
    out = Path(out) if out else lattice.with_name(f"{lattice.stem}{SUFFIX}.madx")
    if out.resolve() == lattice.resolve():
        raise ValueError("the modified lattice would overwrite the lattice")
    rows = [r for r in (read_elements(elements) if elements else []) if lattice.stem.startswith(r["lattice"])]
    changes = CLASS_CHANGES if class_changes is None else class_changes
    facs = KICK_FACTORS.get(lattice.stem, {}) if factors is None else factors
    lines = edit_lines(lattice.read_text().splitlines(), rows, changes)
    if orbump_current and orbump_bl is None:
        orbump_bl = ORBUMP_BL
    if orbump_current and not any(r["class"] == "ORBUMP" for r in rows):
        raise ValueError(f"orbump_current: no ORBUMP elements for {lattice.stem}")
    lines = edit_dogleg(lines, rows, orbump_bl if orbump_current else None, orbump_i_ref)
    lines = edit_factors(lines, facs)
    if rmatrix:
        lines = edit_rmatrix(lines)
    hz = hy.DEFAULT_HZ.get(lattice.stem) if hysteresis else None
    if hysteresis:
        if hz is None:
            raise ValueError(f"no hysteresis tables for {lattice.stem} (hysteresis.DEFAULT_HZ); use hysteresis=False")
        lines = edit_hysteresis(lines)
    record = out.with_name(out.stem + RECORD_SUFFIX)
    if misalign is True:
        misalign = DEFAULT_MISALIGN.get(lattice.stem)
    elif misalign is False:
        misalign = None
    elem = {}
    if misalign:
        devs = ma.load(misalign)
        elem = ma.element_offsets(devs, misalign_overrides)
        lines = edit_misalign(lines, elem)
        ma.write_record(record, devs, misalign_overrides, Path(misalign).name, out)
    elif record.exists():
        record.unlink()
    if outputs_tag:
        lines = edit_outputs(lines, outputs_tag)
    if perm_survey:
        lines = edit_perm_survey(lines)
    if track_start and not track:
        raise ValueError("track_start needs track=True")
    lines = edit_track(lines, track, track_start)
    mis_txt = "none"
    if misalign:
        rolled = [n for n, d in devs.items() if d.get("roll_mrad") and d["S"] != 0]
        no_roll = [n for n, d in devs.items() if "no_roll" in d.get("flags", [])]
        mis_txt = (f"{Path(misalign).name}, {len(elem)} elements, overrides {len(misalign_overrides or {})}; "
                   f"CFM rolls (DPSI, compareHandZ.csv roll column): {len(rolled)} devices"
                   f"{f', no roll data: ' + ', '.join(no_roll) if no_roll else ''}; record: {record.name}")
    head = (f"! {lattice.name} modified by helper_scripts/lattice_mod.py: do not edit, re-make it.\n"
            f"! New elements: {', '.join(r['name'] for r in rows) or 'none'}"
            f"{f' (from {Path(elements).name})' if rows else ''}\n"
            f"! Class changes: {', '.join(f'{k} -> {v}' for k, v in changes.items()) or 'none'}\n"
            f"! Kick factors: {', '.join(f'{k} x {v:.6g}' for k, v in facs.items()) or 'none'}; "
            f"RMATRIX: {'yes' if rmatrix else 'no'}\n"
            f"! Misalignments: {mis_txt}\n"
            + (hy.header_line(hz, hyst_scale, hyst_offsets, hyst_fit_mm, x0_mm=hyst_x0_mm) if hysteresis else "! CFM hysteresis: none")
            + "\n"
            + (f"! ORBUMP: {f'from I_ORBUMP, ORBUMP_BL = {float(orbump_bl)!r} T m at ORBUMP_IREF = {float(orbump_i_ref or ORBUMP_I_REF)!r} A' if orbump_current else 'from X_ORBUMP'}\n"
               if any(r["class"] == "ORBUMP" for r in rows) else "")
            + f"! Output files: {'<lattice>_Booster_' + outputs_tag + '_*' if outputs_tag else 'as in the lattice'}; "
            f"PERM_ALIGN_SURVEY survey: {'yes' if perm_survey else 'no'}; TRACK: "
            f"{'removed' if not track else ('from ' + track_start) if track_start else 'as in the lattice'}\n")
    out.write_text(head + "\n".join(lines) + "\n")
    return out


def main() -> None:
    p = argparse.ArgumentParser(description="Write a modified Booster lattice (extra elements, RMATRIX, ...).")
    p.add_argument("lattice")
    p.add_argument("--out")
    p.add_argument("--elements", default=str(ELEMENTS_FILE))
    p.add_argument("--rmatrix", action="store_true", help="TWISS with RMATRIX, RE11..RE44 columns")
    p.add_argument("--no-factors", action="store_true", help="no kick calibration factors")
    mg = p.add_mutually_exclusive_group()
    mg.add_argument("--misalign", help="misalignment device file (default: DEFAULT_MISALIGN of the lattice)")
    mg.add_argument("--no-misalign", action="store_true", help="no misalignments")
    p.add_argument("--mis-override", nargs="*", default=[], metavar="NAME[.COMP][.S|.O]=V",
                   help="misalignment overrides, e.g. BMAL3=0 BMAS12.dy=0 BMAS12.S=0.5 BMAS12.dx.O=0.001")
    p.add_argument("--mis-batch", nargs="*", default=[], metavar="KIND[.COMP][.S|.O]=V",
                   help="family overrides, e.g. CFM.ds=0 BMA=0 BMA.S=0.5 (KIND = CFM, BMA, OTHER or ALL)")
    p.add_argument("--hysteresis", action="store_true", help="CFM hysteresis (K0, K1, K2 of the CFMs from the tables)")
    p.add_argument("--hyst-scale", type=float, default=1.0, help="hysteresis table current / GMPS current")
    p.add_argument("--hyst-offset", nargs=2, type=float, default=[0.0, 0.0], metavar=("F", "D"),
                   help="field offsets [T m] added to b0 of the F and D tables")
    p.add_argument("--hyst-x0", nargs=2, type=float, default=[0.0, 0.0], metavar=("F", "D"),
                   help="beam x [mm] in the hysteresis tables' x for F and D (default 0)")
    p.add_argument("--orbump-current", action="store_true",
                   help=f"old L1 ORBUMP from the supply current I_ORBUMP (MEV400; BL default {ORBUMP_BL:.5f} T m)")
    p.add_argument("--orbump-bl", type=float, metavar="TM",
                   help="old L1 ORBUMP from the supply current I_ORBUMP: edge magnet integrated field [T m] at the "
                        "400 MeV operating current (MEV400)")
    p.add_argument("--orbump-iref", type=float, metavar="A", help=f"that current [A] (default {ORBUMP_I_REF})")
    p.add_argument("--no-perm-survey", action="store_true", help="no second SURVEY with PERM_ALIGN_SURVEY")
    p.add_argument("--same-output-names", action="store_true",
                   help="keep the lattice's output file names (default: <X>_Booster_modified_*)")
    tr = p.add_mutually_exclusive_group()
    tr.add_argument("--no-track", action="store_true", help="remove the TRACK block")
    tr.add_argument("--track-start", help="start the tracking at this element (SEQEDIT CYCLE before TRACK)")
    a = p.parse_args()
    overrides = {}
    mis = None if a.no_misalign else (a.misalign or DEFAULT_MISALIGN.get(Path(a.lattice).stem))
    if a.mis_override or a.mis_batch:
        if not mis:
            p.error("--mis-override / --mis-batch need a misalignment file (--misalign, or a lattice in DEFAULT_MISALIGN)")
        devs = ma.load(mis)
        for item in a.mis_batch:
            key, v = item.split("=")
            parts = key.split(".")
            kind = None if parts[0].upper() == "ALL" else parts[0]
            comp = next((x for x in parts[1:] if x in ma.KEYS), None)
            part = next((x for x in parts[1:] if x in ("S", "O")), None)
            overrides.update(ma.batch(devs, float(v), kind=kind, component=comp, part=part))
        for item in a.mis_override:
            key, v = item.split("=")
            overrides[key] = float(v)
    path = make_modified(a.lattice, a.out, a.elements, factors={} if a.no_factors else None, rmatrix=a.rmatrix,
                         misalign=mis, misalign_overrides=overrides, perm_survey=not a.no_perm_survey,
                         track=not a.no_track, track_start=a.track_start,
                         outputs_tag=None if a.same_output_names else "modified", hysteresis=a.hysteresis,
                         hyst_scale=a.hyst_scale, hyst_offsets={"F": a.hyst_offset[0], "D": a.hyst_offset[1]},
                         hyst_x0_mm={"F": a.hyst_x0[0], "D": a.hyst_x0[1]},
                         orbump_current=a.orbump_current or a.orbump_bl is not None, orbump_bl=a.orbump_bl,
                         orbump_i_ref=a.orbump_iref)
    print(f"wrote {path}")


if __name__ == "__main__":
    main()
