# Africa’s nitrogen fertilizer resilience

Numerical replication package for *Diversifying local nitrogen sources strengthens Africa’s resilience to global fertilizer supply shocks*. The analysis covers 44 countries in 2023. It uses the final zero-proxy variable cost specification and installed solar capacity in 2025.

## Run offline

Extract the archive and open a terminal in the directory containing this README.

```sh
Rscript --vanilla run.R
```

Alternatively, open a clean R session in that directory and run `source("run.R", encoding="UTF-8")`. Tested with base R 4.6.1 on macOS using UTF-8. No contributed R packages, Python interpreter, downloads, credentials or path changes are required. A normal run takes a few seconds. Files under `output/` are regenerated on each run.

1. Open **output/summary.csv** for continental results.
2. Open **output/checks.csv** for 42 comparisons against archived study outputs. The run stops on a failed check. Output differences below documented tolerances reflect input precision and floating-point arithmetic.
3. Inspect individual CSVs using the table below. **output/session.txt** records the local R environment.

| Analysis | Output under output/ |
|---|---|
| Fig. 1, network and exposure | fig1_all_links, fig1_edges, fig1_backbone, fig1_exposure |
| Fig. 2, net supply gap and cropland loss | fig2_shock, fig2_crop_loss, fig2d_country, fig2d_grouped |
| Fig. 3a, each intervention alone | fig3a_single_t, fig3a_africa, fig3_unit_cost_usd_t |
| Fig. 3b, least-cost portfolio | fig3b_country, fig3b_africa, fig3b_draws |
| Fig. 3c, food, value and output | fig3c_crop, fig3c_deterministic, fig3c_intervals |
| Fig. 4 and Extended Data Fig. 5 | fig4_ed5_sufficiency, with AFR denoting all 44 countries |
| Extended Data Figs. 2–4 | ed2_single, ed2_combined, ed3_baseline with fig2d_country, ed4_categories, ed4_shares |
| Supplementary Figs. 1–5 | si1_suppliers, si2_external, si3_curves, si3_water_weights, si4_losses, si5_budget |
| Supplementary Figs. 6–9 | si6_pathway, si6_peak_and_full, si6_local, si7_potential_t, si8_resource_sensitivity_t, si9_water |

The package regenerates numerical results and figure data. The conceptual diagrams and final artwork are outside its scope. No precomputed model outcome is read from `reference/` during estimation. These files are used only by `verify.R`. To run the model without reference files, use `Rscript --vanilla run.R --no-checks`. Changes to study parameters should be made in a separate copy. The checks describe the archived specification only.

## What is being replicated?

- `data/` contains selected source observations and harmonised inputs. `parameters/` contains fitted coefficients, mappings, calibrations and fixed simulation inputs. See [DATA.md](DATA.md) for provenance and limits. This is an analysis-ready snapshot, including selected data extracts. It starts after extraction from supplier databases, upstream crop-curve fitting and PV grid processing.
- `R/00_settings.R` specifies the main assumptions. The remaining R modules are loaded in filename order. The 33 supply scenarios cover each of ten suppliers separately and all ten jointly at 25%, 50% and 75%. Production, interventions and portfolios use the joint 50% shock.
- The central scenario gives a national supply gap of 993.727 Gg N and a capped cropland loss of 977.810 Gg N (20.67%). Estimated crop losses are 19.108 Mt and USD 7.993 billion. Least-cost deployment recovers 35.659% of the cropland loss at USD 1.188 per kg N. The maximum on the separate economic pathway occurs at step 795 of 830, with a cumulative net benefit of USD 4.467 billion.
- Positive recovery means an improvement relative to the shock. Negative recovery means a further loss expressed as a share of the initial loss. Food and worker equivalents are scale comparisons. They cannot be added or interpreted as observed hunger, income or employment losses.
- Fig. 3c reports simulation medians for mass, energy and protein, and a deterministic central estimate for value. The value simulation median is also exported. Immediate and following-crop effects use the same initial shock denominator. Fig. 4 allows unused effective N in affected countries to narrow existing deficits, capped by the deterministic optimum. Its plotted denominator is the median optimum across 1,000 draws.

## Version reconciliation

The crop classification in Supplementary Dataset 2 contains 137 item codes across 1,914 country–crop pairs. All are retained. The 13 display categories in Extended Data Fig. 4 place karite nuts (263) in other oilseeds while preserving the fitted response assignment.

The historical backbone can be reproduced with 757 inbound links having a physical quantity unit and valid weight. Its 164 selected links carry 88.272% of that flow. The shock network admits usable net weights even with missing quantity units and falls back to quantities, giving 760 links. Reapplying the same filter gives 165 links. See `backbone_audit.csv` and the two scores in `si1_suppliers.csv`. The top ten suppliers are unchanged. The historical balance includes self-reports and ten-significant-digit trade totals. The shock edges exclude self-reports. `balance_audit.csv` shows the differences. For South Africa, the legacy LSE includes a self-report in the share denominator. Both LSE definitions are exported.

Please preserve the source acknowledgements and identify the release used when citing results. The original data providers retain their respective rights.
