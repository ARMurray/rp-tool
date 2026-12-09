"""
Build app-format crosswalks for states from the national crosswalk.

Usage (from the repository root):
    python other/build_state_crosswalks.py [STATE ...]

With no arguments it builds the Region 10 states (AK, ID, OR, WA).

Inputs
  other/national_crosswalk/national_crosswalk.csv  criteria tied to ICIS codes
  data/crosswalk_v2.csv                            Puerto Rico crosswalk, used
                                                   for pollutant names, RP
                                                   method profiles and units
Outputs
  data/crosswalks/<STATE>.csv          one crosswalk per state, same columns
                                       as data/crosswalk_v2.csv
  data/crosswalks/build_summary.csv    criteria kept and left out, by reason

How a national criterion becomes a crosswalk row
  - Criteria with no ICIS parameter code, a non-numeric value ("see
    equation", "see notes", ranges other than pH) or a unit that a DMR value
    cannot be compared with (%, mg/kg, lbs/year, ...) are left out and
    counted in build_summary.csv. Their parameters show on the app's Needs
    Attention tab, where the permit writer can enter a criterion.
  - pH ranges ("6.5-8.5") become a minimum row and a maximum row.
  - USE_CLASS_NAME_LOCATION_ETC is set to a criteria group the Water Type
    menu can select: "Aquatic life, freshwater", "Aquatic life, marine",
    "Human health, water + organism", "Human health, organism only", and so
    on. The state's own use class is kept in use_class_detail, and the
    acute/chronic split goes in sub_class so both criteria show separately.
    Use-specific criteria (recreation, spawning, a named river) keep their
    use class as the group, so each can be added on its own.
  - RP method, operator and statistic follow the Puerto Rico crosswalk for
    the same parameter where it is a plain numeric comparison. pH, dissolved
    oxygen, temperature, turbidity, color and bacteria are compared directly.
    For bacteria the database does not say which statistic a value is, so
    the lowest value for a use is treated as the geometric mean and higher
    values as single-sample maximums; those rows are marked DEPENDS with a
    note to confirm against the state rule.
"""

import csv
import collections
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
NATIONAL = ROOT / "other" / "national_crosswalk" / "national_crosswalk.csv"
PR = ROOT / "data" / "crosswalk_v2.csv"
OUT_DIR = ROOT / "data" / "crosswalks"

DEFAULT_STATES = ["AK", "ID", "OR", "WA"]

COLUMNS = [
    "NPDES_Pollutant", "CRITERION_ID", "POLLUTANT_NAME", "CRITERION_VALUE",
    "UNIT_NAME", "Method", "Formula", "CRITERIATYPEAQUAHUMHLTH.x",
    "CRITERIATYPEFRESHSALTWATER.x", "USE_CLASS_NAME_LOCATION_ETC",
    "NPDES_WQS_Join", "parameter_code", "CRITERIATYPEAQUAHUMHLTH.y",
    "CRITERIATYPEFRESHSALTWATER.y", "USE_CLASS_NAME_LOCATION_ETC_ID",
    "sub_class", "rp_method", "rp_operator", "statistic", "criterion_form",
    "criterion_label", "no_exceed_rp", "rp_note",
    # Added for state crosswalks; the app ignores columns it does not use.
    "CRITERIATYPE_ACUTECHRONIC", "CRITERIATYPE_WATERORG", "use_class_detail",
    "EFFECTIVE_DATE", "ENTITY_ABBR",
]

# ── Criteria groups (Water Type menu) ─────────────────────────────────────────
# Use classes that are a state's general criteria table rather than a
# specific designated use. Rows under these are grouped by criterion type.
GENERAL_TABLES = {
    "human health", "aquatic life", "aquatic life use",
    "waters designated for aquatic life, recreation, or domestic water supply",
}
GENERAL_PREFIXES = (
    "human health criteria for non-carcinogens",
    "aquatic life criteria for fresh waters",
    "aquatic life criteria for marine waters",
    "drinking water mcl",
)

AL_FRESH = "Aquatic life, freshwater"
AL_MARINE = "Aquatic life, marine"
AL_ANY = "Aquatic life"
HH_WO = "Human health, water + organism"
HH_O = "Human health, organism only"
HH_ANY = "Human health"
DW_MCL = "Drinking water (MCL)"
ALL_WATERS = "All waters"


def criteria_group(r):
    """Return (group, sub_class) for one national criterion row."""
    # The database export lost its en dashes ("Crow Creek � Downstream").
    use = r["USE_CLASS_NAME_LOCATION_ETC"].strip().replace("�", "–")
    use_l = use.lower()
    aq = r["CRITERIATYPEAQUAHUMHLTH"]
    fs = r["CRITERIATYPEFRESHSALTWATER"]
    ac = {"A": "acute", "C": "chronic"}.get(r["CRITERIATYPE_ACUTECHRONIC"], "")
    wo = r["CRITERIATYPE_WATERORG"]

    general = use_l in GENERAL_TABLES or use_l.startswith(GENERAL_PREFIXES)
    if general:
        if use_l.startswith("drinking water mcl"):
            return DW_MCL, ""
        if aq == "A" or (not aq and ac):
            if fs == "F" or "fresh waters" in use_l:
                return AL_FRESH, ac
            if fs == "S" or "marine waters" in use_l:
                return AL_MARINE, ac
            # Idaho has no marine waters, so its unflagged aquatic life
            # criteria are freshwater.
            if r["ENTITY_ABBR"] == "ID":
                return AL_FRESH, ac
            return AL_ANY, ac
        if aq == "H":
            if wo == "W":
                return HH_WO, ""
            if wo == "O":
                return HH_O, ""
            return HH_ANY, ""
        return ALL_WATERS, ac

    # A designated use or a named water body: keep it as its own group.
    group = use[:1].upper() + use[1:]
    if r["ENTITY_ABBR"] == "AK" and fs in ("F", "S"):
        group += " (fresh water)" if fs == "F" else " (marine)"
    return group, ac


# ── Units ─────────────────────────────────────────────────────────────────────
def norm_unit(u):
    """Map a national unit to the app's unit string, or None if a DMR value
    cannot be compared with it."""
    u0 = u.strip()
    ul = u0.lower()
    if re.match(r"^[µμ�]g/l$", ul) or ul == "ug/l":
        return "ug/L"
    if ul in ("mg/l", "mg/l as n"):
        return "mg/L"
    if ul == "ng/l":
        return "ng/L"
    if re.match(r"^[°�]?c$", ul):
        return "deg C"
    if ul in ("count/100ml", "organisms/100 ml", "cfu/100 ml or mpn/100 ml",
              "mpn/100 ml"):
        return "#/100mL"
    if ul in ("standard units", "ph units"):
        return "SU"
    if ul in ("ntu", "color units", "pci/l"):
        return ul
    if ul == "fibers/l":
        return "fibers/l"  # converted to million fibers/l below
    return None


TO_UG = {"ug/L": 1.0, "mg/L": 1000.0, "ng/L": 0.001}


def convert(value, unit, target):
    if unit == target:
        return value
    if unit in TO_UG and target in TO_UG:
        return value * TO_UG[unit] / TO_UG[target]
    raise ValueError(f"cannot convert {unit} to {target}")


def num(v):
    try:
        return float(v)
    except (TypeError, ValueError):
        return None


def fmt(x):
    return f"{x:.6g}"


# ── RP method profiles ────────────────────────────────────────────────────────
BACTERIA = {
    # national code -> codes the same measurement is reported under in ICIS
    "51040": ["51040", "51041", "31633", "31648"],                  # E. coli
    "74055": ["74055", "74057", "31613", "31615", "31616", "31625",
              "31641", "48201"],                                   # fecal coliform
    "61211": ["61211", "31639"],                                   # enterococci
}
BACTERIA_NAMES = {"51040": "E. coli", "74055": "Fecal coliform",
                  "61211": "Enterococci"}

NOTE_BACTERIA = (
    "The criteria database does not record whether a bacteria value is a "
    "geometric mean or a single-sample maximum. This crosswalk treats the "
    "lowest value for a use as the geometric mean and higher values as "
    "single-sample maximums, and compares reported values directly with no "
    "dilution. Confirm the statistic and averaging period against the state "
    "rule before concluding on reasonable potential."
)
NOTE_TEMPERATURE = (
    "Compared directly against the daily maximum. Many of this state's "
    "temperature criteria are 7-day average daily maximums or limits on the "
    "rise above ambient, which a daily DMR value does not measure. Confirm "
    "the criterion's averaging period before concluding on reasonable "
    "potential."
)
NOTE_DO = (
    "Compared directly against the reported minimum (or maximum, for a "
    "saturation cap). Some dissolved oxygen criteria are averages or apply "
    "only in certain seasons or to intergravel water. Confirm against the "
    "state rule."
)
NOTE_TURBIDITY = (
    "Compared directly against the daily maximum. Turbidity and color "
    "criteria are often stated as an increase over natural background, which "
    "a DMR value alone cannot test. Confirm against the state rule."
)


def load_pr():
    rows = list(csv.DictReader(open(PR, encoding="utf-8")))
    names = {}
    units = {}
    profiles = collections.defaultdict(set)
    none_rows = []
    for r in rows:
        code = r["parameter_code"]
        if code in ("", "NA"):
            none_rows.append(r)
            continue
        code = code.zfill(5)
        n = r["NPDES_Pollutant"]
        if n not in ("", "NA") and code not in names:
            names[code] = n
        u = norm_unit(r["UNIT_NAME"]) if r["UNIT_NAME"] not in ("", "NA") else None
        if u and code not in units:
            units[code] = u
        profiles[code].add((r["rp_method"], r["rp_operator"], r["statistic"],
                            r["criterion_form"], r["Method"]))
    return names, units, profiles, none_rows


def build_state(state, national, pr_names, pr_units, pr_profiles, pr_none_rows):
    src = [r for r in national if r["ENTITY_ABBR"] == state]
    dropped = collections.Counter()
    kept_ids = set()
    rows = []

    for r in src:
        code = r["parameter_code"].zfill(5) if r["parameter_code"] else ""
        cid = r["CRITERION_ID"]
        if not code:
            dropped[(cid, "No ICIS parameter code")] += 1
            continue
        unit = norm_unit(r["UNIT_NAME"])
        raw = r["CRITERION_VALUE"].strip()
        value = num(raw)

        if code == "00400":
            m = re.match(r"^\s*([\d.]+)\s*-\s*([\d.]+)\s*$", raw)
            if not m:
                dropped[(cid, "Value is not a number")] += 1
                continue
            lo, hi = float(m.group(1)), float(m.group(2))
            if lo >= hi:
                dropped[(cid, "Value is not a number")] += 1
                continue
            for bound, op, stat, meth, label in (
                (lo, "<", "DAILY_MIN", "Min", "pH (minimum)"),
                (hi, ">", "DAILY_MAX", "Max", "pH (maximum)"),
            ):
                rows.append(make_row(r, code, label, bound, "SU", meth,
                                     "direct", op, stat, "NO", ""))
            kept_ids.add(cid)
            continue

        if value is None:
            reason = ("Equation or see-notes value"
                      if re.match(r"^see\s+(equation|notes|table)", raw, re.I)
                      else "Value is not a number")
            dropped[(cid, reason)] += 1
            continue
        if unit is None:
            dropped[(cid, "Unit not comparable with DMR data")] += 1
            continue
        if unit == "fibers/l":
            value, unit = value / 1e6, "million fibers/l"

        name = pr_names.get(code) or r["parameter_desc"] or r["POLLUTANT_NAME"]

        if code in BACTERIA:
            # Statistic assigned after all rows are in (needs the group).
            for alias in BACTERIA[code]:
                rows.append(make_row(r, alias, BACTERIA_NAMES[code], value,
                                     "#/100mL", "Concentration", "direct", ">",
                                     "", "DEPENDS", NOTE_BACTERIA,
                                     bacteria_key=code))
            kept_ids.add(cid)
            continue

        if code in ("00010",):
            rows.append(make_row(r, code, "Temperature", value, "deg C", "Max",
                                 "direct", ">", "DAILY_MAX", "DEPENDS",
                                 NOTE_TEMPERATURE))
        elif code == "00300":
            if unit != "mg/L":
                dropped[(cid, "Unit not comparable with DMR data")] += 1
                continue
            # Values above 15 mg/L are saturation caps, not floors.
            if value > 15:
                op, stat, meth = ">", "DAILY_MAX", "Max"
            else:
                op, stat, meth = "<", "DAILY_MIN", "Min"
            rows.append(make_row(r, code, "Dissolved oxygen", value, "mg/L",
                                 meth, "direct", op, stat, "DEPENDS", NOTE_DO))
        elif code in ("00070", "00080"):
            rows.append(make_row(r, code, name, value, unit, "Max", "direct",
                                 ">", "DAILY_MAX", "DEPENDS", NOTE_TURBIDITY))
        else:
            prof = pr_profiles.get(code, set())
            method, rp_method, op, stat = "Concentration", "projected", ">", "DAILY_MAX"
            if len(prof) == 1:
                p = next(iter(prof))
                # Follow Puerto Rico only for plain numeric comparisons; its
                # formula and binary (detection) rows are PR-specific.
                if p[3] == "numeric":
                    rp_method, op, stat = p[0], p[1], p[2]
                    method = p[4] if p[4] not in ("", "NA") else method
            rows.append(make_row(r, code, name, value, unit, method, rp_method,
                                 op, stat, "NO", ""))
        kept_ids.add(cid)

    # ── Bacteria statistics: lowest value per (group, code) = geometric mean ──
    by_group = collections.defaultdict(set)
    for row in rows:
        if row.get("_bacteria"):
            by_group[(row["USE_CLASS_NAME_LOCATION_ETC"], row["_bacteria"])].add(
                float(row["CRITERION_VALUE"]))
    for row in rows:
        if row.get("_bacteria"):
            lowest = min(by_group[(row["USE_CLASS_NAME_LOCATION_ETC"], row["_bacteria"])])
            geo = float(row["CRITERION_VALUE"]) == lowest
            row["statistic"] = "GEOMEAN" if geo else "DAILY_MAX"
            row["criterion_label"] = (
                f"{row['NPDES_Pollutant']} (geometric mean)" if geo
                else f"{row['NPDES_Pollutant']} (single sample)"
            )

    # ── One unit per parameter code (the app joins DMR units on code) ─────────
    by_code = collections.defaultdict(list)
    for row in rows:
        by_code[row["parameter_code"]].append(row)
    for code, rs in by_code.items():
        units = collections.Counter(x["UNIT_NAME"] for x in rs)
        if len(units) == 1:
            continue
        target = pr_units.get(code)
        if target not in units:
            target = units.most_common(1)[0][0]
        for x in rs:
            x["CRITERION_VALUE"] = fmt(convert(float(x["CRITERION_VALUE"]),
                                               x["UNIT_NAME"], target))
            x["UNIT_NAME"] = target

    # Exact duplicates (same criterion under the same code and group) add
    # nothing; national rows can repeat when two match rules hit one code.
    seen = set()
    out = []
    for row in rows:
        key = (row["parameter_code"], row["CRITERION_ID"], row["NPDES_Pollutant"],
               row["USE_CLASS_NAME_LOCATION_ETC"], row["sub_class"],
               row["CRITERION_VALUE"], row["statistic"])
        if key in seen:
            continue
        seen.add(key)
        row.pop("_bacteria", None)
        out.append(row)

    # Form pollutants with no criterion (same rows as Puerto Rico's crosswalk)
    # so the coverage table can still list them.
    # Only the pollutant name is carried over: some of those Puerto Rico rows
    # hold a PR criterion that has no ICIS code, which must not leak in.
    for name in sorted({r["NPDES_Pollutant"] for r in pr_none_rows}):
        row = {c: "NA" for c in COLUMNS}
        row.update({"NPDES_Pollutant": name, "criterion_form": "none",
                    "sub_class": "", "rp_method": "", "rp_operator": "",
                    "statistic": "", "no_exceed_rp": "", "rp_note": "",
                    "criterion_label": "", "ENTITY_ABBR": state})
        out.append(row)

    out.sort(key=lambda x: (x["NPDES_Pollutant"].lower(), x["USE_CLASS_NAME_LOCATION_ETC"],
                            x["sub_class"], x["CRITERION_ID"]))

    # Criteria counted once each (a criterion can match several codes).
    n_crit = len({r["CRITERION_ID"] for r in src})
    drop_by_crit = {}
    for (cid, reason), _ in dropped.items():
        if cid not in kept_ids:
            drop_by_crit.setdefault(cid, reason)
    summary = collections.Counter(drop_by_crit.values())
    return out, n_crit, len(kept_ids), summary


def make_row(r, code, name, value, unit, method, rp_method, op, stat,
             no_exceed, note, bacteria_key=None):
    group, sub = criteria_group(r)
    row = {c: "" for c in COLUMNS}
    row.update({
        "NPDES_Pollutant": name,
        "CRITERION_ID": r["CRITERION_ID"],
        "POLLUTANT_NAME": r["POLLUTANT_NAME"],
        "CRITERION_VALUE": fmt(value),
        "UNIT_NAME": unit,
        "Method": method,
        "Formula": "NA",
        "CRITERIATYPEAQUAHUMHLTH.x": r["CRITERIATYPEAQUAHUMHLTH"] or "NA",
        "CRITERIATYPEFRESHSALTWATER.x": r["CRITERIATYPEFRESHSALTWATER"] or "NA",
        "USE_CLASS_NAME_LOCATION_ETC": group,
        "NPDES_WQS_Join": r["match_type"],
        "parameter_code": code,
        "CRITERIATYPEAQUAHUMHLTH.y": r["CRITERIATYPEAQUAHUMHLTH"] or "NA",
        "CRITERIATYPEFRESHSALTWATER.y": r["CRITERIATYPEFRESHSALTWATER"] or "NA",
        "USE_CLASS_NAME_LOCATION_ETC_ID": r["USE_CLASS_NAME_LOCATION_ETC_ID"],
        "sub_class": sub,
        "rp_method": rp_method,
        "rp_operator": op,
        "statistic": stat,
        "criterion_form": "numeric",
        "criterion_label": "",
        "no_exceed_rp": no_exceed,
        "rp_note": note,
        "CRITERIATYPE_ACUTECHRONIC": r["CRITERIATYPE_ACUTECHRONIC"],
        "CRITERIATYPE_WATERORG": r["CRITERIATYPE_WATERORG"],
        "use_class_detail": r["USE_CLASS_NAME_LOCATION_ETC"],
        "EFFECTIVE_DATE": r["EFFECTIVE_DATE"],
        "ENTITY_ABBR": r["ENTITY_ABBR"],
    })
    if bacteria_key:
        row["_bacteria"] = bacteria_key
    return row


def main(states):
    national = list(csv.DictReader(open(NATIONAL, encoding="utf-8")))
    pr_names, pr_units, pr_profiles, pr_none_rows = load_pr()
    OUT_DIR.mkdir(parents=True, exist_ok=True)

    summary_rows = []
    for st in states:
        rows, n_crit, n_kept, dropped = build_state(
            st, national, pr_names, pr_units, pr_profiles, pr_none_rows)
        path = OUT_DIR / f"{st}.csv"
        with path.open("w", newline="", encoding="utf-8") as fh:
            w = csv.DictWriter(fh, fieldnames=COLUMNS)
            w.writeheader()
            w.writerows(rows)

        # Sanity checks the app relies on.
        units = collections.defaultdict(set)
        for r in rows:
            if r["parameter_code"] not in ("", "NA"):
                units[r["parameter_code"]].add(r["UNIT_NAME"])
        multi = {k: v for k, v in units.items() if len(v) > 1}
        assert not multi, f"{st}: codes with more than one unit: {multi}"

        groups = collections.Counter(r["USE_CLASS_NAME_LOCATION_ETC"] for r in rows
                                     if r["parameter_code"] not in ("", "NA"))
        print(f"\n{st}: {n_kept} of {n_crit} criteria kept -> {path.relative_to(ROOT)} "
              f"({len(rows)} rows)")
        for reason, n in dropped.most_common():
            print(f"   left out: {n:4d}  {reason}")
        print(f"   {len(groups)} criteria groups; largest: "
              + "; ".join(f"{g} ({n})" for g, n in groups.most_common(6)))

        summary_rows.append({"state": st, "criteria": n_crit, "kept": n_kept,
                             "reason": "", "n": ""})
        for reason, n in dropped.most_common():
            summary_rows.append({"state": st, "criteria": "", "kept": "",
                                 "reason": reason, "n": n})

    with (OUT_DIR / "build_summary.csv").open("w", newline="", encoding="utf-8") as fh:
        w = csv.DictWriter(fh, fieldnames=["state", "criteria", "kept", "reason", "n"])
        w.writeheader()
        w.writerows(summary_rows)


if __name__ == "__main__":
    main([s.upper() for s in sys.argv[1:]] or DEFAULT_STATES)
