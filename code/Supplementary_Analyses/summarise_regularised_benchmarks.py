"""Numbers for online supplement Table S9 (original versus regularised machine-learning and
deep-learning benchmarks) and the average ranks quoted in Section S11.

Usage (from the repository root):
  python code/Supplementary_Analyses/summarise_regularised_benchmarks.py \
      code/Supplementary_Analyses/results/regularised_ml_dl_benchmarks/ml_regularised_rmse.csv \
      code/Supplementary_Analyses/inputs/paper_rmse_all_models.csv \
      code/Supplementary_Analyses/results/regularised_ml_dl_benchmarks

Output: regularised_vs_original_summary.csv (Table S9), regularised_average_ranks.csv
"""
import os
import sys
import pandas as pd

ml = pd.read_csv(sys.argv[1]); paper = pd.read_csv(sys.argv[2])
OUT = sys.argv[3] if len(sys.argv) > 3 else "."
os.makedirs(OUT, exist_ok=True)
cmap = {"can": "canada", "usa": "usa", "fra": "france", "ger": "germany", "jap": "japan", "uk": "uk", "ita": "italy"}
vmap = {"Unemployment Rate": "Unemploymentrate", "REER": "RealbroadEER", "SIR": "ShorttermIR",
        "Oil Price (WTI)": "OilpriceGlobalWTI", "CPI Inflation": "CPIinflationrate"}
paper["country"] = paper["country"].map(cmap); paper["H"] = paper["H"].str.replace("M", "").astype(int)
paper["variable"] = paper["variable"].map(vmap)
keys = ["country", "H", "variable"]

long = paper.melt(id_vars=keys + ["SZBVARx"], var_name="model", value_name="orig")
m = ml.merge(long, on=keys + ["model"])
m = m.assign(orig_beats=m.orig < m.SZBVARx, orig_ratio=m.orig / m.SZBVARx,
             reg_beats=m.rmse < m.SZBVARx, reg_ratio=m.rmse / m.SZBVARx,
             improved=m.rmse < m.orig, reg_vs_orig=m.rmse / m.orig)
order = ["NBEATSx", "NHITSx", "TSMIXERx", "TiDEx", "TFTx", "BRNNx", "CatBoostx", "LGBMx", "XGBx"]
s9 = m.groupby("model").agg(original_cells_beating_SZBVARx=("orig_beats", "sum"),
                            original_median_rmse_ratio=("orig_ratio", "median"),
                            regularised_cells_beating_SZBVARx=("reg_beats", "sum"),
                            regularised_median_rmse_ratio=("reg_ratio", "median"),
                            cells_improved=("improved", "sum"),
                            median_regularised_to_original=("reg_vs_orig", "median"),
                            n=("improved", "size")).reindex(order)
# Average rank of all 15 models with the regularised runs replacing the original ones
allm = paper.set_index(keys)
for c, v in ml.pivot_table(index=keys, columns="model", values="rmse").items():
    allm[c] = v
ranks = allm.rank(axis=1).mean().sort_values().rename("average_rank")
s9.round(2).to_csv(os.path.join(OUT, "regularised_vs_original_summary.csv"))
ranks.round(2).to_csv(os.path.join(OUT, "regularised_average_ranks.csv"), index_label="model")
print(s9.round(2).to_string())
print("\nAverage RMSE rank, regularised benchmarks (1 = best)\n", ranks.round(2).head(5).to_string(), sep="")
