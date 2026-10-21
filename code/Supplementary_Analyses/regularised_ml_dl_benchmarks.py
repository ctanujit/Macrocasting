"""
Supplementary analysis for "Uncertainty-Augmented Bayesian VARs for Macroeconomic Forecasting:
Evidence from the G7": regularised re-estimation of the machine-learning and deep-learning
benchmarks (online supplement Section S11, Table S9).

Usage (from the repository root, Python 3.12, see requirements_supplementary_analyses.txt):
  python code/Supplementary_Analyses/regularised_ml_dl_benchmarks.py . canada,usa,france,germany,japan,uk,italy \
      code/Supplementary_Analyses/results/regularised_ml_dl_benchmarks/ml_regularised_rmse.csv

Protocol (identical for every model, country and horizon H in {12, 24}):
  * Forecast origin T0 = 2023:M3 (H=12) or 2022:M3 (H=24); test window = T0+1..T0+H
    (identical to the paper and to the public notebooks).
  * Inner validation block = the H months immediately preceding T0 (T0-H+1..T0);
    inner training sample = 1995:M1..T0-H.  Nothing after T0 is ever used.
  * Scalers are fitted on the inner training sample only.
  * Gradient-boosting models (CatBoost, LightGBM, XGBoost): small grid over capacity and
    explicit L2 regularisation, one model per target variable shared across forecast
    steps (multi_models=False, far fewer trees than one model per step), scored by rolling-origin (expanding-window) evaluation
    inside the training sample (darts `gridsearch` with forecast_horizon=H, rolling origins from 70% of the sample, stride=12).
  * Neural models (N-BEATS, N-HiTS, TSMixer, TiDE, TFT, BlockRNN): capacity capped,
    dropout 0.1, Adam with L2 weight decay 1e-4, early stopping on the validation block
    (patience 20 epochs, max 500); the selected number of epochs is then used to refit
    on the full training sample 1..T0.
  * Five random seeds per neural model; the reported forecast is the seed average
    (reduces initialisation variance, which is large in short samples).
Output: ml_regularised_rmse.csv (country, H, model, variable, RMSE); summarised for Table S9 by
summarise_regularised_benchmarks.py.
"""
import sys
import itertools
import time
import numpy as np
import pandas as pd
import torch
from pytorch_lightning.callbacks import EarlyStopping
from darts import TimeSeries
from darts.dataprocessing.transformers import Scaler
from darts.metrics import rmse as d_rmse
from darts.models import (CatBoostModel, LightGBMModel, XGBModel, NBEATSModel, NHiTSModel,
                          TSMixerModel, TiDEModel, TFTModel, BlockRNNModel)

REPO = sys.argv[1] if len(sys.argv) > 1 else "Macrocasting"
ENDO = ["Unemploymentrate", "RealbroadEER", "ShorttermIR", "OilpriceGlobalWTI", "CPIinflationrate"]
EXO = ["logEPU", "GPRC", "USEMV", "USMPU"]
COUNTRIES = ["canada", "usa", "france", "germany", "japan", "uk", "italy"]
if len(sys.argv) > 2:                      # optional: comma-separated subset, e.g. "canada"
    COUNTRIES = [c.strip() for c in sys.argv[2].split(",")]
OUTFILE = sys.argv[3] if len(sys.argv) > 3 else "ml_regularised_rmse.csv"
ORIGIN = {12: 339, 24: 327}          # number of in-sample rows (1-based end row)
SEEDS = [0, 1, 2, 3, 4]
INPUT_LEN = 12                       # input window of the neural networks
torch.set_num_threads(4)


def load(cty):
    d = pd.read_csv(f"{REPO}/dataset/{cty}/all_mulvar_data_{cty}_v2.csv", encoding="utf-8-sig")
    d["Date"] = pd.to_datetime(d["Date"])
    return d


def ts(df, cols):
    return TimeSeries.from_dataframe(df, time_col="Date", value_cols=cols, freq="MS").astype(np.float32)


def torch_model(name, H, n_epochs, seed, callbacks=None):
    common = dict(output_chunk_length=H, n_epochs=n_epochs, random_state=seed,
                  optimizer_kwargs={"lr": 1e-3, "weight_decay": 1e-4},
                  pl_trainer_kwargs={"accelerator": "cpu", "callbacks": callbacks or [],
                                     "enable_progress_bar": False, "logger": False,
                                     "enable_checkpointing": False})
    if name == "NBEATSx":
        return NBEATSModel(input_chunk_length=INPUT_LEN, num_stacks=4, num_blocks=1, num_layers=2,
                           layer_widths=16, dropout=0.1, **common)
    if name == "NHITSx":
        return NHiTSModel(input_chunk_length=INPUT_LEN, num_stacks=2, num_blocks=1, num_layers=2,
                          layer_widths=16, dropout=0.1, **common)
    if name == "TSMIXERx":
        return TSMixerModel(input_chunk_length=INPUT_LEN, hidden_size=16, ff_size=16, num_blocks=2,
                            dropout=0.1, **common)
    if name == "TiDEx":
        return TiDEModel(input_chunk_length=INPUT_LEN, hidden_size=16, decoder_output_dim=4,
                         num_encoder_layers=1, num_decoder_layers=1, dropout=0.1, **common)
    if name == "TFTx":
        return TFTModel(input_chunk_length=INPUT_LEN, hidden_size=8, lstm_layers=1, num_attention_heads=2,
                        dropout=0.1, add_relative_index=True, **common)
    if name == "BRNNx":
        return BlockRNNModel(input_chunk_length=INPUT_LEN, model="LSTM", hidden_dim=8, n_rnn_layers=1,
                             dropout=0.1, **common)
    raise ValueError(name)


GBM_GRIDS = {
    "CatBoostx": (CatBoostModel, {"lags": [3, 6], "lags_past_covariates": [3, 6], "depth": [2, 4],
                                  "l2_leaf_reg": [3, 10], "iterations": [200], "learning_rate": [0.05],
                                  "multi_models": [False], "random_state": [0], "verbose": [False]}),
    "LGBMx": (LightGBMModel, {"lags": [3, 6], "lags_past_covariates": [3, 6], "num_leaves": [4, 8],
                              "reg_lambda": [1.0, 10.0], "min_child_samples": [20], "n_estimators": [300],
                              "learning_rate": [0.05], "multi_models": [False], "random_state": [0], "verbose": [-1]}),
    "XGBx": (XGBModel, {"lags": [3, 6], "lags_past_covariates": [3, 6], "max_depth": [2, 4],
                        "reg_lambda": [1.0, 10.0], "n_estimators": [300], "learning_rate": [0.05],
                        "multi_models": [False], "random_state": [0]}),
}


def log(*a):
    print(time.strftime("%H:%M:%S"), *a, flush=True)


def run(cty, H):
    log(f"=== {cty} H={H}: start")
    d = load(cty)
    T0 = ORIGIN[H]
    full = d.iloc[:T0]
    test = d.iloc[T0:T0 + H]
    inner = d.iloc[:T0 - H]
    y_full, x_full = ts(full, ENDO), ts(full, EXO)
    y_inner = ts(inner, ENDO)
    sy, sx = Scaler().fit(y_inner), Scaler().fit(ts(inner, EXO))   # fitted on inner training sample only
    Y_full, X_full = sy.transform(y_full), sx.transform(x_full)
    Y_inner = sy.transform(y_inner)
    # validation series = the H validation months preceded by one input window (12 months) of context;
    # the loss is computed only on the H validation months, which all lie before the forecast origin T0
    Y_val = sy.transform(ts(d.iloc[T0 - H - INPUT_LEN:T0], ENDO))
    act = test[ENDO].to_numpy()
    out = []

    def record(model_name, pred_scaled):
        pred = sy.inverse_transform(pred_scaled).values()
        for j, v in enumerate(ENDO):
            out.append(dict(country=cty, H=H, model=model_name, variable=v,
                            rmse=float(np.sqrt(np.mean((act[:, j] - pred[:, j]) ** 2)))))

    # Gradient boosting: rolling-origin CV grid search inside the training sample
    for name, (cls, grid) in GBM_GRIDS.items():
        log(cty, H, name, "grid search started")
        grid = {k: v for k, v in grid.items()}
        grid["output_chunk_length"] = [H]
        best, best_params, _ = cls.gridsearch(parameters=grid, series=Y_inner, past_covariates=X_full,
                                              forecast_horizon=H, start=0.7, stride=12,
                                              last_points_only=False, metric=d_rmse, n_jobs=1,
                                              show_warnings=False)
        model = cls(**best_params)
        model.fit(Y_full, past_covariates=X_full)
        record(name, model.predict(n=H, series=Y_full, past_covariates=X_full))
        log(cty, H, name, "done", best_params)

    # Neural models: early stopping on the validation block, refit, seed averaging
    for name in ["NBEATSx", "NHITSx", "TSMIXERx", "TiDEx", "TFTx", "BRNNx"]:
        preds = []
        for seed in SEEDS:
            log(cty, H, name, "seed", seed, "of", len(SEEDS))
            es = EarlyStopping(monitor="val_loss", patience=20, min_delta=1e-4, mode="min")
            m = torch_model(name, H, 500, seed, callbacks=[es])
            m.fit(Y_inner, past_covariates=X_full, val_series=Y_val, val_past_covariates=X_full,
                  verbose=False)
            n_ep = max(5, int(m.epochs_trained) - es.patience)
            log(cty, H, name, "  early stopping chose", n_ep, "epochs")
            m2 = torch_model(name, H, n_ep, seed)
            m2.fit(Y_full, past_covariates=X_full, verbose=False)
            preds.append(m2.predict(n=H, series=Y_full, past_covariates=X_full).values())
        avg = TimeSeries.from_times_and_values(
            pd.date_range(start=Y_full.end_time() + pd.offsets.MonthBegin(1), periods=H, freq="MS"),
            np.mean(preds, axis=0), columns=Y_full.components)
        record(name, avg)
        log(cty, H, name, "done, epochs~", n_ep)
    return out


if __name__ == "__main__":
    rows = []
    for cty, H in itertools.product(COUNTRIES, [12, 24]):
        rows += run(cty, H)
        pd.DataFrame(rows).to_csv(OUTFILE, index=False)
    print("Saved", OUTFILE)
