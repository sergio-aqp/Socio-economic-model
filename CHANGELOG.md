# Changelog: `v2-revision` branch

Corrections made during the major revision of EPB-2026-0765. Each item is (or will be) a separate commit whose message starts with its ID, so every change can be traced from the response to reviewers back to the code. `main` / tag `paper-v1-as-found` keeps the original model unchanged.

Status: **done** = committed on this branch; **planned** = agreed, not yet committed; **decision** = waiting for the author.

## Added
- **done**: `tools/convert_socio_to_marl.py` replaces the manual conversion of `years_dwsize.csv` into the MARL input `final_soc_mod.csv`, with completeness and growth checks and a `.meta` file recording the seed.
- **done**: `README.md` (run order, data sources, ID/year conventions linking to the MARL model, construction-cost derivation) and this changelog.

## Fixes to `demo_eco_model.R`
| ID | Status | Issue | Fix |
|---|---|---|---|
| P1, S1 | **done** | Hard-coded `setwd("U:/…")` and `INPUT DATA/` paths; one fixed seed; probability tables written back into the input folder; deprecated dplyr `across()` form stopped current dplyr under `warn = 2`. | Run from the repo root as `Rscript demo_eco_model.R [seed] [cost_2015]`; inputs from `FILTERED/`; all outputs to `OUTPUTDATA/seed_<seed>[_cost_<cost>]/`. **Verified: with seed 229 this commit reproduces the paper's outputs exactly.** |
| D4 | **done** | Move-out draw used `stay_prob <- 1 - my_pr_die`. | `1 - my_pr_mout`. |
| D5 | **done** | `inc_cuts.csv` written from `cats_exp`. Output only. | Written from `cats_inc`. |
| D6 | **done** | Income per earner = income / 0 for households with no earner (Inf/NaN); Inf fell into the top income category. Affected: 1 + 12 non-panel rows (2016, 2019); 1 panel household (SEL D, 2016), which entered the 2015→2016 income transitions. | Set to NA. |
| D2 | **done** | Debt repayment made 40 % of savings disappear every year a household was in debt. | `repay = min(debt, 0.6 × savings)`; both savings and debt fall by `repay`. |
| D3 | **done** | Loan-financed construction did not deduct the household's own contribution (0.6 × savings). | Deducted. |
| C4 | **done** | A new household in an emptied dwelling inherited the previous household's savings and debt. | The newcomer starts with no debt and its own savings for that year. The dwelling keeps its size. The dwelling's income-category trajectory still continues (documented limitation). |
| C1 | **done** | Per-room cost counted the access charge twice and a full bathroom per room. | 7,468.95 PEN (2015) per room; derivation in `FILTERED/BUILDINGCOSTS/ROOM_COST_v2.md`. |
| — | **done** | Two robustness fixes exposed by D6: income categories compared as character in the transition step; categories stacked as character in the final graph. | No behaviour change. |

## Decisions (author, 18 Dec 2026)
| ID | Decision |
|---|---|
| C1 | Correct the bathroom/access composition to a 15 % share (done, see above). |
| C2 | Keep the Cárdenas-based cost; report the official unit values (5,345.48 / 5,271.58 / 6,148.75 PEN, 2015) as a sensitivity. |
| C3 | Keep one average cost per room regardless of floor; state it (ground-floor 7,862.63 vs upper-floor 7,173.69 PEN under the v2 definition, for reference). |
| C4 | Reset finances on household turnover (done). |
| C5 | The "no need" rule (`savings × 0.01 > cost`, ≈ l. 1870) is left in the code but documented as effectively inactive. |

## Results of the corrected model (18 Dec 2026, R 4.3.3)
Bedroom growth over 25 years, 48 households:

| Run | Growth events | Events in years 1–10 | Never grow | Mean final bedrooms | Max |
|---|---|---|---|---|---|
| Paper (`main`, seed 229, 10,120) | 94 | 68 | 7 | 3.96 | 8 |
| v2, seed 229, cost 10,120 | 80 | 68 | 8 | 3.67 | 6 |
| **v2, seed 229 (7,468.95)** | **83** | **69** | **7** | **3.73** | **6** |
| v2, seed 229, 6,148.75 (jungle) | 83 | 69 | 7 | 3.73 | 6 |
| v2, seed 229, 5,345.48 (coast) | 83 | 69 | 7 | 3.73 | 6 |
| v2, seeds 1–5 (7,468.95) | 79–117 | 60–86 | 2–11 | 3.65–4.44 | 6–7 |

Observations:
- **Seed variation dominates.** Across seeds 1–5, growth events range from 79 to 117 and non-growing households from 2 to 11. This supports replicated household histories (R2.5).
- **The cost level barely matters** between 5,345 and 10,120 PEN. Construction is gated mainly by whether accumulated savings are positive: about 27 % of household-years have negative accumulated savings, and those households can never build at any cost in that range. Worth discussing for R2.3/R2.7.
- At most one bedroom is added per household per year in every run (as the MARL pipeline assumes).
- The differences between the paper's run and v2 combine the corrections with different random draws (D4 and D6 change the probabilities that are sampled), so they cannot be attributed fix by fix from one seed.
