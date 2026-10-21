"""Numbers for online supplement Table S11: all 15 models compared with the main-text
SZBVARx hyperparameters (Table 4) and with the grid-search-only hyperparameters (Table S10).

Usage (from the repository root):
  python code/Supplementary_Analyses/summarise_grid_only_comparison.py \
      code/Supplementary_Analyses/inputs/paper_rmse_all_models.csv \
      code/Supplementary_Analyses/results/grid_search_only_hyperparameters/grid_only_hyperparameters_rmse.csv \
      code/Supplementary_Analyses/results/grid_search_only_hyperparameters

Panel (a): average RMSE rank over the 70 country-variable-horizon cells (1 = best). Ties are
broken by column order in paper_rmse_all_models.csv, where SZBVARx is the last column, so a tie
always counts against SZBVARx. Panel (b): cells in which SZBVARx has a lower RMSE than each benchmark.
Output: grid_only_comparison_ranks.csv, grid_only_comparison_wins.csv
"""
import os
import sys
import pandas as pd

paper = pd.read_csv(sys.argv[1]); grid = pd.read_csv(sys.argv[2])
OUT = sys.argv[3] if len(sys.argv) > 3 else "."
os.makedirs(OUT, exist_ok=True)
cmap = {"can": "canada", "usa": "usa", "fra": "france", "ger": "germany", "jap": "japan", "uk": "uk", "ita": "italy"}
vmap = {"Unemployment Rate": "Unemp", "REER": "REER", "SIR": "SIR", "Oil Price (WTI)": "Oil", "CPI Inflation": "CPI"}
models = [c for c in paper.columns if c not in ("country", "H", "variable")]
paper["country"] = paper["country"].map(cmap); paper["H"] = paper["H"].str.replace("M", "").astype(int)
paper["variable"] = paper["variable"].map(vmap)
g = grid.rename(columns={"cty": "country"}).melt(id_vars=["country", "H"], value_vars=list(vmap.values()),
                                                  var_name="variable", value_name="SZBVARx_grid_only")
m = paper.merge(g, on=["country", "H", "variable"])
assert len(m) == 70, len(m)

table4 = m[models]
grid_only = m[models].assign(SZBVARx=m["SZBVARx_grid_only"])
ranks = pd.DataFrame({"table4": table4.rank(axis=1, method="first").mean(),
                      "grid_only": grid_only.rank(axis=1, method="first").mean()}).sort_values("table4")
wins = pd.DataFrame({b: {"table4": int((m["SZBVARx"] < m[b]).sum()),
                         "grid_only": int((m["SZBVARx_grid_only"] < m[b]).sum())}
                     for b in models if b != "SZBVARx"}).T
ranks.round(2).to_csv(os.path.join(OUT, "grid_only_comparison_ranks.csv"), index_label="model")
wins.to_csv(os.path.join(OUT, "grid_only_comparison_wins.csv"), index_label="benchmark")
print("(a) Average RMSE rank (1 = best)\n", ranks.round(2).head(5).to_string(), sep="")
print("\n(b) Cells in which SZBVARx beats the benchmark (of 70)\n", wins.to_string(), sep="")
