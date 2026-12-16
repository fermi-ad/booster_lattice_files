"""Write a corrected Booster lattice: a modified lattice (lattice_mod) plus corrections fitted to beam data, each
documented in the lattice's ! header by i. the data used, ii. what was corrected and iii. notes (how the analysis
was done, anything interesting).

Three lattice types (user 2026-12-10): the lattice as it is (base); the modified lattice (lattice_mod: what is known
about the hardware: new elements, survey misalignments and rolls, ...); the corrected lattice (this module: the
modified lattice corrected to the measured response of the machine). A corrected lattice is always made from a
modified one; for corrections on the bare lattice make a modified lattice with no changes first:

    lm.make_modified(lattice, out="madx_files/MEV400_Booster_lattice_nochange.madx", elements=None,
                     class_changes={}, factors={}, misalign=None, perm_survey=False, outputs_tag=None)

A correction (Correction) comes from a correction module (none yet; they are added later). It sets MAD-X variables
(values: a number, or a MAD-X expression as a string, e.g. one in Brho for a correction that varies along the ramp)
and may add MAD-X statements (madx). A variable the lattice assigns is replaced where the lattice assigns it (the
original kept in a comment on that line). New variables and the madx statements go into a block right after the
lattice's input CALLs (the last CALL before the first SEQUENCE), before the lattice's own definitions: the lattices
define the magnets with K1 = qsf (=, evaluated at the definition), so a variable must be set before the element
definitions to reach them, and a madx statement cannot redefine a lattice variable (the lattice's line comes later):
give that as a value. A correction that needs per-run inputs other than the lattice's own variables would need
run_madx to write them (not yet).

The corrected lattice runs with run_madx like the modified one: its output files get "corrected" in their names
(<X>_Booster_corrected_twiss.outx, ...), and the modified lattice's header (with its misalignment record, which
run_madx reads for the BPM offsets) is kept below the corrections. Re-make the corrected lattice after re-making the
modified one.

    import lattice_correct as lc
    k1 = lc.Correction(name="constant K1", data=["data_Booster/10_20_26_BPM_TBT_hping.json", ...],
                       corrects="dK1/K1 of the F and D magnets (tunes)", notes="...",
                       values={"dK1F": -8.06e-3, "dK1D": -6.97e-3}, source="studies/optics_correction/oc_constant.py")
    path = lc.make_corrected("madx_files/MEV400_Booster_lattice_modified.madx", [k1])
    # -> madx_files/MEV400_Booster_lattice_corrected.madx
"""
from __future__ import annotations

import os
import re
import textwrap
from dataclasses import dataclass, field
from datetime import date
from pathlib import Path

import lattice_mod as lm

SUFFIX = "_corrected"
MODIFIED_MARK = "modified by helper_scripts/lattice_mod.py"
WIDTH = 116                       # header line width
_RECORD = re.compile(r"^(!\s*Misalignments:.*record:\s*)(\S+)", re.M)


@dataclass
class Correction:
    """One correction of the lattice from beam data, with what the header says about it.

    name: short name; data: i. the data used (files, with cycle and date where it helps); corrects: ii. what was
    corrected with it; notes: iii. how the analysis was done, anything interesting; values: {MAD-X variable: value}
    the correction sets (a number, written as a plain float, or a MAD-X expression string); madx: extra MAD-X
    statements (e.g. a CALL of a values file), put right after the lattice's input CALLs; source: the module or script that made it; made: date (ISO, default today)."""
    name: str
    data: list[str]
    corrects: str
    notes: str = ""
    values: dict[str, float | str] = field(default_factory=dict)
    madx: str = ""
    source: str = ""
    made: str = field(default_factory=lambda: date.today().isoformat())


def _assignment(var: str) -> re.Pattern:
    """Pattern of an assignment VAR = / := ... ; at the start of a line (case ignored)."""
    return re.compile(rf"^(\s*{re.escape(var)}\s*(:?=)\s*)([^;]*);(.*)$", re.I)


def edit_values(lines: list[str], corrections: list[Correction]) -> tuple[list[str], list[str], dict[str, str]]:
    """(the lines with every assigned variable of the corrections replaced in place, the new assignments for the
    variables the lattice does not assign, {variable: the lattice's original expression}). Raises ValueError if two
    corrections set the same variable or the lattice assigns one more than once."""
    seen: dict[str, str] = {}
    out = list(lines)
    new, was = [], {}
    for c in corrections:
        for var, v in c.values.items():
            key = var.upper()
            if key in seen:
                raise ValueError(f"{var} is set by both {seen[key]!r} and {c.name!r}")
            seen[key] = c.name
            val = v.strip() if isinstance(v, str) else repr(float(v))
            pat = _assignment(var)
            hits = [i for i, l in enumerate(out) if pat.match(l)]
            if len(hits) > 1:
                raise ValueError(f"{var} is assigned {len(hits)} times in the lattice (lines {[h + 1 for h in hits]})")
            if hits:
                m = pat.match(out[hits[0]])
                was[var] = m.group(3).strip()
                out[hits[0]] = f"{m.group(1)}{val};\t! correction: {c.name} (was {was[var]}){m.group(4)}"
            else:
                new.append(f"{var} := {val};\t! correction: {c.name}")
    return out, new, was


def header(modified: Path, corrections: list[Correction], was: dict[str, str], outputs_tag: str = "corrected") -> list[str]:
    """The ! header lines of the corrected lattice (above the modified lattice's own header); was: the lattice's
    original expressions of the replaced variables (edit_values)."""
    def wrap(label: str, text: str) -> list[str]:
        pre = f"!    {label} "
        return textwrap.wrap(text or "-", WIDTH, initial_indent=pre, subsequent_indent="!" + " " * (len(pre) - 1))
    head = [f"! {modified.name} corrected by helper_scripts/lattice_correct.py on {date.today().isoformat()}: "
            "do not edit, re-make it.",
            f"! Corrections: {len(corrections) or 'none'}"]
    for n, c in enumerate(corrections, 1):
        head.append(f"! {n}. {c.name}" + (f" ({c.source}, {c.made})" if c.source else f" ({c.made})"))
        head += wrap("i.   Data:", "; ".join(c.data))
        head += wrap("ii.  Corrects:", c.corrects)
        head += wrap("iii. Notes:", c.notes)
        vals = ", ".join(f"{k} = {v.strip() if isinstance(v, str) else repr(float(v))}" + (f" (was {was[k]})" if k in was else " (new)")
                         for k, v in c.values.items())
        if vals:
            head += wrap("Values:", vals)
        if c.madx.strip():
            head += wrap("MAD-X:", " ".join(c.madx.split()))
    head.append(f"! Output files: <lattice>_Booster_{outputs_tag}_* (the modified lattice's header below says otherwise)")
    head.append("! ---- the modified lattice's header:")
    return head


def make_corrected(modified: str | Path, corrections: list[Correction], out: str | Path | None = None,
                   outputs_tag: str = "corrected") -> Path:
    """Write the corrected lattice (default <lattice stem>_corrected.madx next to the modified lattice, e.g.
    MEV400_Booster_lattice_corrected.madx); returns its path. modified: a lattice written by lattice_mod (ValueError
    otherwise); corrections: Correction list (may be empty); outputs_tag: the output files of WRITE / SURVEY / TRACK
    get it in place of "modified" (or added, if the modified lattice kept the lattice's names)."""
    modified = Path(modified)
    text = modified.read_text()
    if MODIFIED_MARK not in text.splitlines()[0]:
        raise ValueError(f"{modified.name} is not a modified lattice (lattice_mod.make_modified); make one first "
                         "(with no changes for the base lattice, see the module docstring)")
    stem = modified.stem[:-len(lm.SUFFIX)] if modified.stem.endswith(lm.SUFFIX) else modified.stem
    out = Path(out) if out else modified.with_name(f"{stem}{SUFFIX}.madx")
    if out.resolve() == modified.resolve():
        raise ValueError("the corrected lattice would overwrite the modified lattice")
    # the misalignment record stays where lattice_mod wrote it: point to it from the new place
    if m := _RECORD.search(text):
        rec = os.path.relpath(modified.parent / m.group(2), out.parent)
        text = text[:m.start(2)] + rec + text[m.end(2):]
    lines = text.splitlines()
    lines, new, was = edit_values(lines, corrections)
    extra = [l for c in corrections for l in c.madx.strip().splitlines() if l.strip()]
    if new or extra:
        seq = next((k for k, l in enumerate(lines) if re.search(r":\s*SEQUENCE\b", l, re.I)), len(lines))
        calls = [k for k, l in enumerate(lines[:seq]) if re.match(r"\s*call\s*,\s*file\s*=", l, re.I)]
        if not calls:
            raise ValueError(f"no input CALL before the sequence in {modified.name}")
        i = calls[-1] + 1
        lines[i:i] = ["! ---- corrections (lattice_correct.py)"] + new + extra + ["! ---- end of corrections"]
    tagged = []
    for l in lines:
        if re.match(r"\s*(WRITE|SURVEY|TRACK)\s*,", l, re.I):
            if "_Booster_modified_" in l:
                l = l.replace("_Booster_modified_", f"_Booster_{outputs_tag}_")
            else:
                l = lm.edit_outputs([l], outputs_tag)[0]
        tagged.append(l)
    out.write_text("\n".join(header(modified, corrections, was, outputs_tag) + tagged) + "\n")
    return out
