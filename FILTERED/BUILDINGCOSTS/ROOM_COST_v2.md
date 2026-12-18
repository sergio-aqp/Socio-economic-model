# Per-room construction cost used from v2-revision (decision C1)

Source workbook: `Cardenas_adapted.xlsx`, sheet `mis_parties_CV` (unit prices from Cárdenas 2009, 40 m² social-housing budget).

A room is one 2.7 × 2.7 m module. For each of seven configurations, the workbook computes a **partial total** (walls + ceiling + floor finish + general expenses, plus ground works for ground-floor rooms), in PEN, 2009:

| Configuration | Cell | Partial total P |
|---|---|---|
| Ground, 1 wall | R21 | 3,944.75 |
| Ground, 2 walls | R31 | 5,124.67 |
| Ground, 3 walls | R41 | 6,304.58 |
| Above ground, 1 wall | Y21 | 2,905.76 |
| Above ground, 2 walls | Y31 | 4,085.68 |
| Above ground, 3 walls | Y41 | 5,265.59 |
| Above ground, 4 walls | Y51 | 6,445.50 |

**Paper version (`main`):** room total = P + access + "bathroom", where access = 0.15 P and "bathroom" = access + 1,505.24 (one full bathroom's extras, I73) + 740.13 (shared bathroom/kitchen plumbing, I85). The 15 % access charge is therefore counted twice, and every added room carries a complete bathroom. Average of the seven totals: 8,573.87 (2009) → **10,118.96 PEN (2015)** at 2.8 %/yr (the code used 10,120).

**v2 (C1):** room total = P × (1 + 0.15 access + 0.15 bathroom share), using the 0.15 factor written beside "Bathroom" in the workbook (column M), which the formula never used. Average: 6,328.50 (2009) → **7,468.95 PEN (2015)**.

Inflation: 2.8 %/yr, 2009 → 2015 = ×1.028⁶ = 1.1802; the same rate is applied in the model from 2015 onwards.

For reference (C3, floor position; not used in the model, which keeps one average): ground-floor average 7,862.63 and upper-floor average 7,173.69 PEN (2015, v2 definition).

Alternative source for the sensitivity analysis (C2): official unit values (`UNITVALUESDIRECTCOST2015-2019.xlsx`, 9.477 m² per room) give 5,345.48 (coast), 5,271.58 (highlands) and 6,148.75 (jungle) PEN in 2015.
