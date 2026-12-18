# Changelog: `v2-revision` branch

Corrections made during the major revision of EPB-2026-0765. Each item is (or will be) a separate commit whose message starts with its ID, so every change can be traced from the response to reviewers back to the code. `main` / tag `paper-v1-as-found` keeps the original model unchanged.

Status: **done** = committed on this branch; **planned** = agreed, not yet committed; **decision** = waiting for the author.

## Added
- **done**: `tools/convert_socio_to_marl.py` replaces the manual conversion of `years_dwsize.csv` into the MARL input `final_soc_mod.csv`, with completeness and growth checks and a `.meta` file recording the seed.
- **done**: `README.md` (run order, data sources, ID/year conventions linking to the MARL model, construction-cost derivation) and this changelog.

## Fixes to `demo_eco_model.R`
| ID | Status | Issue | Fix |
|---|---|---|---|
| D2 | planned | Debt repayment (≈ l. 1782–1786): when a household with debt has positive savings, the new savings become `0.6 × savings − debt` (or 0), but the debt falls by at most `0.6 × savings`. 40 % of savings disappears every year a household is in debt. | Deduct exactly what is repaid: savings − repayment, where repayment = min(debt, 0.6 × savings). |
| D3 | planned | Loan-financed construction (≈ l. 1849–1868): the loan covers `cost − 0.6 × savings`, but that `0.6 × savings` is never deducted from savings. | Deduct the household's own contribution from savings when it builds with a loan. |
| D4 | planned | Move-out draw (l. 1086): `stay_prob <- 1 - my_pr_die` should be `1 - my_pr_mout`. | Use the move-out probability. |
| D5 | planned | `inc_cuts.csv` is written from `cats_exp` (expense cuts) instead of `cats_inc` (l. 367–376). Output file only; does not affect the simulation. | Write `cats_inc`. |
| D6 | planned (check) | Households with zero income earners get income per earner = income / 0 = Inf, which `cut()` places in the top income category. | Count affected rows; exclude or treat explicitly. |
| P1 | planned | Hard-coded `setwd("U:/…")` and `INPUT DATA/` paths. | Paths relative to the repository root. |
| S1 | planned | One fixed seed (229) and a single realisation. | Seed as a parameter, recorded in all outputs, to produce K independent household histories (R2.5). |

## Open decisions (author)
| ID | Question |
|---|---|
| C1 | **Bathroom/access items in the per-room cost.** In `Cardenas_adapted.xlsx` / `mis_parties_CV`, each room configuration's "Bathroom" line is `= Access + bathroom extras (I73) + shared bathroom/kitchen (I85)`. Every added room therefore carries the 15 % access charge twice plus a complete bathroom (≈ 30–38 % of the room cost). The unused 0.15 factor beside it suggests a 15 % share may have been intended. Keep, or correct? |
| C2 | **Cost source.** Cárdenas-based 10,119 PEN/room (2015) vs official unit values ≈ 5,300–6,150 PEN/room by region (2015). Choose one, justify it, and report a sensitivity run (R2.7). |
| C3 | **Floor position.** The workbook distinguishes ground-floor rooms (with ground works) from upper-floor rooms (cheaper), but the model charges one average. Keep the average (and say so), or use separate costs? |
| C4 | **Household turnover.** A new household moving into an empty dwelling inherits the previous household's accumulated savings and debt. Reset them, or justify inheriting them? |
| C5 | **"No need" construction rule.** Building when `savings × 0.01 > cost` (≈ l. 1837) can effectively never trigger. Remove it, or document it as disabled? |
