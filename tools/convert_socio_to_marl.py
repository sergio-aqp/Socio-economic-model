"""Convert the socio-economic model output (years_dwsize.csv, written by
demo_eco_model.R) into the MARL input (final_soc_mod.csv, read by marl_local.py).

Replaces the manual conversion. The mapping was verified on 17 Dec 2026 to
reproduce the manually prepared final_soc_mod.csv exactly (1200/1200 rows):

    Agents = ID - 1          (R dwelling IDs 1..48  -> MARL agents 0..47)
    Year   = year - 1        (R year 0 = starter dwelling, all 2 bedrooms, is
                              dropped: MARL builds the starter geometry itself
                              (2 bedrooms + 4 non-bedroom rooms) as year -1,
                              so MARL year 0 = R year 1, ..., MARL 24 = R 25)
    Size   = dw_size         (number of bedrooms; MARL adds initial_nondorm = 4)

Checks performed before writing:
  - every dwelling has a row for every year
  - year 0 is the expected starter size for every dwelling
  - sizes never decrease, and never grow by more than max_step per year
    (the MARL post-processing assumes one action per agent per year)

Usage:
    python convert_socio_to_marl.py years_dwsize.csv final_soc_mod.csv [--seed 229]
The optional seed is only recorded in a sidecar .meta file, so every MARL input
can be traced back to the socio-economic run that produced it.
"""

import argparse
import csv
import sys


def convert(in_path, out_path, starter_size=2, max_step=1, seed=None):
    with open(in_path, newline="") as f:
        rows = [(int(r["ID"]), int(r["year"]), int(r["dw_size"])) for r in csv.DictReader(f)]

    sizes = {(i, y): s for i, y, s in rows}
    ids = sorted({i for i, _, _ in rows})
    years = sorted({y for _, y, _ in rows})

    # completeness
    missing = [(i, y) for i in ids for y in years if (i, y) not in sizes]
    if missing:
        sys.exit("Missing (ID, year) rows, e.g. {}".format(missing[:5]))

    # starter size
    bad_start = [i for i in ids if sizes[(i, years[0])] != starter_size]
    if bad_start:
        sys.exit("Year {} size != {} for IDs {}".format(years[0], starter_size, bad_start))

    # monotone, bounded growth
    for i in ids:
        for y0, y1 in zip(years, years[1:]):
            step = sizes[(i, y1)] - sizes[(i, y0)]
            if step < 0:
                sys.exit("Dwelling {} shrinks between years {} and {}".format(i, y0, y1))
            if step > max_step:
                sys.exit("Dwelling {} grows by {} between years {} and {} (max {})".format(
                    i, step, y0, y1, max_step))

    # write in the same order as the manual file: by year, then by agent
    with open(out_path, "w", newline="") as f:
        w = csv.writer(f)
        w.writerow(["Agents", "Year", "Size"])
        for y in years[1:]:
            for i in ids:
                w.writerow([i - 1, y - 1, sizes[(i, y)]])

    with open(out_path + ".meta", "w") as f:
        f.write("source={}\nsocio_seed={}\nagents={}\nmarl_years={}..{}\n".format(
            in_path, seed, len(ids), years[1] - 1, years[-1] - 1))

    growth = sum(1 for i in ids for y0, y1 in zip(years, years[1:]) if sizes[(i, y1)] > sizes[(i, y0)])
    print("Wrote {} rows for {} agents, MARL years {}..{}; {} growth events.".format(
        len(ids) * (len(years) - 1), len(ids), years[1] - 1, years[-1] - 1, growth))


if __name__ == "__main__":
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("years_dwsize")
    p.add_argument("final_soc_mod")
    p.add_argument("--seed", default=None, help="socio-economic model seed, recorded in a .meta file")
    a = p.parse_args()
    convert(a.years_dwsize, a.final_soc_mod, seed=a.seed)
