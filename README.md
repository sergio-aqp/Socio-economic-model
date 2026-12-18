# Socio-economic model of incremental housing growth

Agent-based demographic and economic micro-simulation of 48 low-income households in an intermediate Peruvian city over 25 years (2015–2040). For each household it produces the number of bedrooms per year. That bedroom series is the input to the multi-agent reinforcement-learning (MARL) and building-energy pipeline in the companion repository `sergio-aqp/marl_release`.

Used in the manuscript *Agent-based modelling of emergent neighbourhood morphology in incremental housing: a multi-agent reinforcement learning approach to energy performance optimisation* (Environment and Planning B, manuscript EPB-2026-0765, under revision).

> **Branch status.** `main` / tag `paper-v1-as-found` is the model as it stood before the journal revision. Branch `v2-revision` collects corrections. Each one is a separate commit with an ID (D2, D3, …) explained in `CHANGELOG.md`. Results produced from `main` and from `v2-revision` are not interchangeable.

## Contents

| Path | What it is |
|---|---|
| `DataFiltering.R` | Filters the original INEI microdata (ENAHO) and builds the birth and death probability tables. Needs the original `.sav` files, which are **not** included (see Data sources). Its outputs are already in `FILTERED/`. |
| `demo_eco_model.R` | The model: estimates income/expense categories and transition probabilities, simulates demography (ageing, births, deaths, move-outs, household replacement) and household finances (savings, loans, construction), and writes the outputs. |
| `graphs_thesis.R` | Figures used in the thesis. |
| `tools/convert_socio_to_marl.py` | Converts the model output `years_dwsize.csv` into the MARL input `final_soc_mod.csv` (see below). |
| `FILTERED/` | Filtered survey data (`.Rds`), derived probability tables (`PROBS/INDV/*.csv`), projected birth and death probabilities, and the construction-cost workbooks (`BUILDINGCOSTS/`). |
| `NOT ENAHO/` | Raw non-ENAHO inputs: ENDES fertility tables, SINADEF death records, INEI population projections. |

## How to run

Requirements: R with `foreign`, `dplyr`, `stringr`, `ggplot2`, `tidyr`; Python ≥ 3.8 for the conversion step. Reproducibility check (18 Dec 2026): running `main` unchanged with R 4.3.3 (with `options(warn = 1)` instead of `2`, so that a dplyr deprecation warning does not stop the run, and a UTF-8 locale) reproduces the paper's `years_dwsize.csv` exactly (1,248/1,248 rows). `sample()` results for a given seed differ before R 3.6.0.

1. **Data filtering (optional).** `Rscript DataFiltering.R` regenerates `FILTERED/` from the original INEI files, which are not included. Skip it to use the filtered files provided. (This script still uses the original `setwd` paths.)
2. **Model (branch `v2-revision`).** From the repository root, with a UTF-8 locale:
   ```
   Rscript demo_eco_model.R [seed] [room_cost_2015]
   ```
   The seed defaults to 229 and the per-room cost to 7,468.95 PEN (2015). Outputs go to `OUTPUTDATA/seed_<seed>[_cost_<cost>]/`. The main ones, in `POST TABLES/`:
   - `years_dwsize.csv`: bedrooms per dwelling per year (the MARL input after conversion)
   - `fulltable_loans.csv`: the full household financial table
   - `mems_savs.csv`: members and savings per dwelling per year

   On `main` (the paper version), the script instead uses `setwd("U:/THESIS SCRIPTING/R/")`, an `INPUT DATA/` prefix and `set.seed(229)`, and writes to `OUTPUTDATA/`.
3. **Seeds and sensitivity.** For example, `for s in 1 2 3 4 5; do Rscript demo_eco_model.R $s; done`, or `Rscript demo_eco_model.R 229 5345.48` for the coast unit-value cost.
4. **Conversion to the MARL input.**
   ```
   python tools/convert_socio_to_marl.py "OUTPUTDATA/seed_229/POST TABLES/years_dwsize.csv" final_soc_mod.csv --seed 229
   ```
   Copy `final_soc_mod.csv` into the MARL pipeline's root folder (see `marl_release/INSTRUCTIONS.txt`).

## Conventions linking the two models

- **IDs:** socio dwelling `ID` 1–48 → MARL agent `Agents` 0–47 (`Agents = ID − 1`).
- **Years:** socio year 0 is the starter dwelling (2 bedrooms for every household) and is not passed to MARL, which builds the starter itself as its year −1. Hence **MARL year t = socio year t + 1** (MARL years 0–24 = socio years 1–25).
- **Size:** `Size = dw_size`, the number of bedrooms. MARL adds 4 non-bedroom rooms, so the starter dwelling is 6 modules of 2.7 × 2.7 m (≈ 44 m²).
- The model adds at most one bedroom per household per year. The conversion script checks this, because the MARL post-processing assumes one action per agent per year.

The conversion script was verified on 17 Dec 2026 to reproduce, row for row, the hand-made `final_soc_mod.csv` supplied by the author from the `years_dwsize.csv` behind the submitted paper.

## Construction cost

`demo_eco_model.R` charges `bld_cst_0 = 10120` PEN (2015), inflated at 2.8 %/year, **for each bedroom added**. The value is derived in `FILTERED/BUILDINGCOSTS/Cardenas_adapted.xlsx`, sheet `mis_parties_CV`:

- Unit prices are taken from the budget of a 40 m² social-housing unit in Cárdenas (2009) (`presupuesto_CARDENAS_VANESSA.xlsx`).
- From those prices, the cost of **one 2.7 × 2.7 m room** is computed for seven configurations: 1–3 walls on the ground floor, and 1–4 walls above ground. Each configuration includes walls, ceiling, floor finishes, general expenses, ground works (ground floor only), access and bathroom items.
- The **average of the seven** (8,574 PEN in 2009) is inflated at 2.8 %/year to 2015, giving 10,119 PEN.

An alternative per-room cost based on official unit values (`UNITVALUESDIRECTCOST2015-2019.xlsx`; 9.477 m² per room = 7.29 m² + 30 %) gives 5,345 (coast), 5,272 (highlands) and 6,149 (jungle) PEN in 2015. These appear, commented out, in `demo_eco_model.R`. Open points on the cost derivation are tracked in `CHANGELOG.md`.

## Data sources

- **ENAHO** (Encuesta Nacional de Hogares), INEI, 2015–2019, non-panel and panel 2015–2019 modules: SUMARIA, 200 (members), 500 (employment/income). Original microdata: https://proyectos.inei.gob.pe/microdatos/ . Filtered to socio-economic levels B, C and D in intermediate-sized cities.
- **ENDES** (Encuesta Demográfica y de Salud Familiar), INEI: women by age group and number of children born alive. INEI digital library: https://www.inei.gob.pe/biblioteca-virtual/publicaciones-digitales/
- **SINADEF** death certificates, Ministerio de Salud, Peruvian open data portal: https://www.datosabiertos.gob.pe/dataset/sinadef-certificado-defunciones (with thanks to https://github.com/jmcastagnetto/sinadef-peru-fallecimientos).
- **Population estimates and projections** by sex and five-year age group, INEI (`estimated_projected_pop_30jun_5year_agecat_gender.csv`, `proy_03_1.xlsx`).
- **Construction costs:** Cárdenas (2009) social-housing budget; official unit values of direct construction cost 2015–2019.

The code is released under the MIT licence (see `LICENSE`). The data files are derived from the public sources above and remain subject to their providers' terms.
