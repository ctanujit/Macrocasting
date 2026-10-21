# Supplementary analyses

These modules reproduce the additional analyses reported in Section 4.5 and Section 5 of the paper and in Sections S9–S12 of its online supplement. They read only the country datasets in `dataset/`, the SZBVARx code in `code/Algorithms/SZBVARx/`, and the RMSEs of the main-text Tables 5–11 in `inputs/`.

For every horizon, all estimation, scaling and hyperparameter selection use only data up to that horizon's forecast origin (March 2023 for h = 12, March 2022 for h = 24). The evaluation months enter only the final RMSEs.

## Folder layout

```
code/Supplementary_Analyses/
├── README.md
├── requirements_supplementary_analyses.txt       Python 3.12 environment (step 3)
├── ordering_and_pseudo_real_time_analysis.R      step 1  (R)
├── grid_search_only_hyperparameters.R            step 2a (R)
├── summarise_grid_only_comparison.py             step 2b (Python)
├── regularised_ml_dl_benchmarks.py               step 3a (Python)
├── summarise_regularised_benchmarks.py           step 3b (Python)
├── inputs/
│   └── paper_rmse_all_models.csv                 RMSEs of all 15 models in main-text Tables 5–11
└── results/
    ├── ordering_and_pseudo_real_time/            outputs of step 1
    ├── grid_search_only_hyperparameters/         outputs of steps 2a and 2b
    └── regularised_ml_dl_benchmarks/             outputs of steps 3a and 3b
```

The data dictionary for all series (Table S3) is in [`dataset/data_dictionary.csv`](../../dataset/data_dictionary.csv).

## Which script reproduces which table

| Paper table or result | Script | Output file(s) |
|---|---|---|
| Table S3: data dictionary | none (a data file) | `dataset/data_dictionary.csv` |
| Table S4: release lags | step 1 (`publag()` in the script) | none |
| Table S5: pseudo-real-time RMSEs by cell | step 1 | `results/ordering_and_pseudo_real_time/pseudo_real_time_rmse.csv`, `tab_prt.tex` |
| Table S6: pseudo-real-time summary | step 1 | `results/ordering_and_pseudo_real_time/ordering_and_pseudo_real_time_log.txt` (lines starting `PRT:`) |
| Table S7 and main §4.5: ordering of the endogenous variables | step 1 | `results/ordering_and_pseudo_real_time/order_invariance_summary.csv`, `order_invariance_cells.csv`, `tab_order.tex`, and the log (lines starting `ORDER:`) |
| Table S8: benchmark configurations | none (documents the settings in `regularised_ml_dl_benchmarks.py`) | none |
| Table S9 and the average ranks in Section S11 | steps 3a and 3b | `results/regularised_ml_dl_benchmarks/ml_regularised_rmse.csv`, `regularised_vs_original_summary.csv`, `regularised_average_ranks.csv` |
| Table S10: grid-search-only hyperparameters | step 2a | `results/grid_search_only_hyperparameters/grid_only_hyperparameters_rmse.csv` |
| Table S11: comparison with the grid-search-only hyperparameters | step 2b | `results/grid_search_only_hyperparameters/grid_only_comparison_ranks.csv`, `grid_only_comparison_wins.csv` |

## Environment

- **R (steps 1 and 2a):** R 4.x with the `tsDyn` package. The SZBVARx routines are loaded from `code/Algorithms/SZBVARx/szbvarx_orchestrator_utils_G7_paper.R`, which contains the `szbvar` code of the archived `MSBVAR` package, so `MSBVAR` itself is not needed. Step 2a uses `parallel::mclapply`; on Windows set the cores argument to 1.
- **Python 3.12 (steps 2b, 3a and 3b):** install `requirements_supplementary_analyses.txt`. This is the repository's `code/Algorithms/requirements.txt` plus `scipy==1.16.3`, `setuptools<81` and `pyarrow==17.0.0`, which recent macOS and Python 3.12 need. Steps 2b and 3b only need `pandas`.

## How to run (from the repository root)

```bash
SA=code/Supplementary_Analyses

# Step 1 (R, a few minutes): ordering diagnostics and pseudo-real-time evaluation -> Tables S5-S7
Rscript $SA/ordering_and_pseudo_real_time_analysis.R . $SA/results/ordering_and_pseudo_real_time \
  | tee $SA/results/ordering_and_pseudo_real_time/ordering_and_pseudo_real_time_log.txt

# Step 2a (R, about two minutes on 7 cores): SZBVARx with grid-search-only hyperparameters -> Table S10
Rscript $SA/grid_search_only_hyperparameters.R . $SA/results/grid_search_only_hyperparameters
#   quick check instead of the full run:  SMOKE_TEST=1 Rscript $SA/grid_search_only_hyperparameters.R . /tmp/grid_check canada 2

# Python environment for steps 2b, 3a and 3b
python3.12 -m venv .venv && source .venv/bin/activate
pip install -r $SA/requirements_supplementary_analyses.txt

# Step 2b (seconds): comparison with the main-text hyperparameters -> Table S11
python $SA/summarise_grid_only_comparison.py $SA/inputs/paper_rmse_all_models.csv \
  $SA/results/grid_search_only_hyperparameters/grid_only_hyperparameters_rmse.csv \
  $SA/results/grid_search_only_hyperparameters

# Step 3a (about 35 minutes on a laptop CPU): regularised ML/DL benchmarks
python $SA/regularised_ml_dl_benchmarks.py . canada,usa,france,germany,japan,uk,italy \
  $SA/results/regularised_ml_dl_benchmarks/ml_regularised_rmse.csv

# Step 3b (seconds): summary against SZBVARx -> Table S9
python $SA/summarise_regularised_benchmarks.py \
  $SA/results/regularised_ml_dl_benchmarks/ml_regularised_rmse.csv \
  $SA/inputs/paper_rmse_all_models.csv $SA/results/regularised_ml_dl_benchmarks
```

Steps 1, 2 and 3 are independent and can run in any order; each summary step (2b, 3b) needs its own estimation step first. Steps 2b and 3b also run directly on the stored results, so Tables S9 and S11 can be checked without re-estimating anything.

## Notes

- `ordering_and_pseudo_real_time_analysis.R` uses the main-text Table 4 hyperparameters and the VARx lag orders of `code/Algorithms/VAR_G7_12M_24M_paper.R`. Re-running it reproduces every file in `results/ordering_and_pseudo_real_time/` exactly.
- In Table S11 ties in RMSE are broken by column order in `inputs/paper_rmse_all_models.csv`, where SZBVARx is the last column, so a tie always counts against SZBVARx.
- The neural benchmarks in step 3a are averaged over five random seeds; results can differ slightly across hardware and library versions.
