"""Compare the emulated profiles of SB's and Turbo FAST's parsers and report where SB's cycles go.

Usage: python compare-profiles.py <runs dir> <mapped dir> <maps dir> <runtime-map.json> [SB parse s]

<runs dir> holds one Profile-Parser.fsx run per timed parser (summary.json), <mapped dir> the
runs of sb-header and turbo-fast-header made with code maps (owners.csv, ir-records.csv,
pc-counts.csv), and <maps dir> their maps (sb-header.segments.json and .records.tsv, and the
same for turbo-fast-header). Cycles are the profiler's 68000 estimate. Seconds use the measured
GoldCard rate the nine timed parsers give (estimated cycles over measured parse seconds).
[SB parse s] is the mapped SB build's measured parse time, 73.46 s by default.
"""
import bisect, collections, csv, json, pathlib, re, statistics, sys

runs, mapped, maps = (pathlib.Path(a) for a in sys.argv[1:4])
templates = {str(t["Number"]): t["Name"] for t in json.loads(pathlib.Path(sys.argv[4]).read_text())["Templates"]}
M = 1e6

# Measured parse seconds (25 and 26 November Q-emuLator runs, GoldCard speed).
measured = {"turbo-brief": 107.975, "sb-threaded": 94.601, "turbo-fast": 88.615, "sb-full": 87.274,
            "sb-ii-jj": 82.659, "turbo-brief-header": 74.821, "parser-task": 74.734,
            "sb-header": 73.46, "turbo-fast-header": 56.781}
print("Estimated cycles against measured parse time")
print(f"  {'parser':20s} {'instructions':>12s} {'cycles':>14s} {'measured s':>10s} {'cycles/s':>10s}")
rates = []
for name, seconds in measured.items():
    summary = json.loads((runs / name / "summary.json").read_text())
    rate = summary["EstimatedCycles"] / seconds
    rates.append(rate)
    print(f"  {name:20s} {summary['Instructions']:12,d} {summary['EstimatedCycles']:14,d} {seconds:10.2f} {rate / M:9.2f}M")
rate = statistics.median(rates)
print(f"  median {rate / M:.2f}M cycles per second, range {min(rates) / M:.2f}-{max(rates) / M:.2f}M\n")


def load_records(name):
    rows = list(csv.DictReader(open(maps / f"{name}.segments.records.tsv", encoding="utf-8"), delimiter="\t"))
    return [(int(r["irOffset"]), r["routine"], r["record"]) for r in rows]


def owners(name):
    table = collections.defaultdict(lambda: [0, 0])
    regions = collections.Counter()
    for r in csv.DictReader(open(mapped / name / "owners.csv")):
        key = r["owner"]
        table[key][0] += int(r["cycles"])
        table[key][1] += int(r["entries"])
        regions[r["region"]] += int(r["cycles"])
    return table, regions


sb, sb_regions = owners("sb-header")
fast, fast_regions = owners("turbo-fast-header")
sb_total, fast_total = sum(sb_regions.values()), sum(fast_regions.values())
gap = sb_total - fast_total
sb_seconds = float(sys.argv[5]) if len(sys.argv) > 5 else measured["sb-header"]
print(f"SB {sb_total / M:.1f}M cycles, Turbo FAST {fast_total / M:.1f}M: gap {gap / M:.1f}M, "
      f"{gap / rate:.1f} s at the measured rate (measured gap {sb_seconds - measured['turbo-fast-header']:.1f} s)\n")
print("Where the cycles run (M cycles)")
for region in sorted(set(sb_regions) | set(fast_regions), key=lambda r: -sb_regions[r]):
    if sb_regions[region] or fast_regions[region]:
        print(f"  {region:18s} {sb_regions[region] / M:8.1f} {fast_regions[region] / M:8.1f} {(sb_regions[region] - fast_regions[region]) / M:+8.1f}")
print("  Runtime library, ROM and Toolkit time is charged below to the template that called it.\n")

# SB's SELect selector copies: LOCal declarations, and their unwinding at RETurn.
sb_records = load_records("sb-header")
sb_dynamic = {int(r["irOffset"]): (int(r["cycles"]), int(r["entries"])) for r in csv.DictReader(open(mapped / "sb-header" / "ir-records.csv"))}
select_declarations = [(o, t) for o, _, t in sb_records if "__SB_SELECT" in t and t.split()[0] in ("110", "142", "102", "134")]
select_cycles = sum(sb_dynamic.get(o, (0, 0))[0] for o, _ in select_declarations)
select_runs = sum(sb_dynamic.get(o, (0, 0))[1] for o, _ in select_declarations)
# A declaration's IR record includes the dispatch that ends its template, which the dispatch row
# already counts.
dispatch = next(r for r in csv.DictReader(open(mapped / "sb-header" / "owners.csv"))
                if r["owner"] == "threaded dispatch" and r["region"] == "own code")
select_cycles -= select_runs * int(dispatch["cycles"]) / int(dispatch["entries"])
# return's forget_local1 loop, per local unwound, from the per-instruction counts.
segments = json.loads((maps / "sb-header.segments.json").read_text())
ret = next(s for s in segments if s["Kind"] == "shared-P:244")
pcs = {int(r["pc"]): r for r in csv.DictReader(open(mapped / "sb-header" / "pc-counts.csv"))}
base = 0x400068
loop = [pcs[a] for a in range(base + ret["First"], base + ret["End"], 2) if a in pcs]
returns = int(loop[0]["instructions"])
head = max(int(r["instructions"]) for r in loop)  # move.l (a3)+,d0 / beq.s, once more per return
unwound = head - returns
# The loop body runs once per local; each local also takes the head's MOVE.L (12) and an
# untaken BEQ.S (8).
per_local = sum(int(r["cycles"]) for r in loop if int(r["instructions"]) == unwound) / unwound + 12 + 8
unwind_cycles = select_runs * per_local


def base_name(owner):
    owner = owner.replace("threaded ", "")
    return owner[:-2] if owner.endswith("_p") else owner


def group(name):
    if name in ("slow", "fast"): return "switching between native and threaded code"
    if name == "dispatch": return "threaded dispatch after each template"
    if re.match(r"^(gosub|return|local_|loc_for|global_|rom_fn|rom_proc|vec_par|pass_)", name): return "calls, returns, LOCal and resident routines"
    if re.match(r"^(if_|jump|exit|next_|eq_|mosteq|neq_|less_|gt_|leq_|geq_|range_|l_and|l_or|l_not|done_for|for_range)", name): return "conditions and branches"
    # SB's native blocks do work that Turbo does in variable, array and arithmetic templates.
    if re.match(r"^(fch_|store_|st_|constant|quick_|extract|insert|array|inc_|qinc|dec_|qdec|long_|short_float|peek|poke|glob_arr|loc_arr|gl_arr|hide_|recover|duplicate|move_mem|read_"
                r"|add_|sub_|times_|divide_|increment|int_to_float|make_int|minus_|b_|power|native-|\d+$)", name):
        return "straight-line work (variables, arrays, arithmetic)"
    if "str" in name or name in ("chrs", "upstring", "downstring", "code", "len", "concat_string"): return "strings"
    return "startup and other"


rows = collections.defaultdict(lambda: [0.0, 0.0])
for table, column in ((sb, 0), (fast, 1)):
    for owner, (cycles, _) in table.items():
        rows[group(base_name(owner))][column] += cycles
calls = "calls, returns, LOCal and resident routines"
rows[calls][0] -= select_cycles + unwind_cycles
rows["SELect selector copies declared LOCal (SB only)"][0] = select_cycles + unwind_cycles
print("The gap by kind of work (M cycles; seconds at the measured rate)")
print(f"  {'':50s} {'SB':>7s} {'FAST':>7s} {'gap':>7s} {'s':>6s}")
for name, (a, b) in sorted(rows.items(), key=lambda kv: -(kv[1][0] - kv[1][1])):
    print(f"  {name:50s} {a / M:7.1f} {b / M:7.1f} {(a - b) / M:+7.1f} {(a - b) / rate:+6.2f}")
print(f"  {'total':50s} {sb_total / M:7.1f} {fast_total / M:7.1f} {gap / M:+7.1f} {gap / rate:+6.2f}\n")
print(f"SELect copies: {len(select_declarations)} declarations, run {select_runs:,d} times: "
      f"{select_cycles / M:.1f}M cycles declaring and {unwind_cycles / M:.1f}M unwinding at "
      f"{per_local:.0f} cycles a local.\n")

# What ends SB's native regions: the threaded record after each switch to threaded code.
after = collections.Counter()
exits = 0
for i, (o, _, t) in enumerate(sb_records):
    if t.split()[0] == "255":
        n = sb_dynamic.get(o, (0, 0))[1]
        exits += n
        j = i + 1
        while j < len(sb_records) and sb_records[j][2].split()[0].endswith(":"):
            j += 1
        op = sb_records[j][2].split()[0]
        after[templates.get(op, op)] += n
print(f"SB leaves native code {exits:,d} times; the threaded record that follows:")
for name, n in after.most_common(10):
    print(f"  {name:16s} {n:9,d} {100 * n / exits:5.1f}%")
print()

print("Largest differences by template (M cycles, inclusive; executions)")
merged = collections.defaultdict(lambda: [0, 0, 0, 0])
for table, column in ((sb, 0), (fast, 2)):
    for owner, (cycles, entries) in table.items():
        merged[base_name(owner)][column] += cycles
        merged[base_name(owner)][column + 1] += entries
for name, (a, ea, b, eb) in sorted(merged.items(), key=lambda kv: -abs(kv[1][0] - kv[1][2]))[:24]:
    print(f"  {name:20s} SB {a / M:7.1f} ({ea:9,d})  FAST {b / M:7.1f} ({eb:9,d})  {(a - b) / M:+7.1f}")
print()

# Routines: Turbo's IR has no names, but both IRs call the same 255 routines in the same order.
turbo_records = load_records("turbo-fast-header")
def called(records):
    targets = {t.split()[1] for _, _, t in records if t.split()[:1] in (["236"], ["356"]) and len(t.split()) > 1}
    return [o for o, _, t in records if re.match(r"^\d+:", t) and t.split(":")[0] in targets]
names = {t.split(":")[0]: r for _, r, t in sb_records if "DEFine" in t}
sb_starts = called(sb_records)
order = [names[t.split(":")[0]] for o, _, t in sb_records if o in set(sb_starts)]
turbo_starts = called(turbo_records)
if len(sb_starts) != len(turbo_starts):
    raise SystemExit("the IRs call different numbers of routines")
def per_routine(path, starts):
    totals = collections.Counter()
    for r in csv.DictReader(open(path)):
        i = bisect.bisect_right(starts, int(r["irOffset"])) - 1
        totals[order[i] if i >= 0 else "<main>"] += int(r["cycles"])
    return totals
a = per_routine(mapped / "sb-header" / "ir-records.csv", sb_starts)
b = per_routine(mapped / "turbo-fast-header" / "ir-records.csv", turbo_starts)
print(f"Routines with the largest gap (M cycles), of {len(order)} called routines")
for name in sorted(set(a) | set(b), key=lambda k: -(a[k] - b[k]))[:12]:
    print(f"  {name:24s} SB {a[name] / M:7.1f}  FAST {b[name] / M:7.1f}  {(a[name] - b[name]) / M:+7.1f}")
