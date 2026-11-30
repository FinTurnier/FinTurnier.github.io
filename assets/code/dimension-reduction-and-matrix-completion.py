#!/usr/bin/env python3
"""Reference pipeline for sparse matrix completion, conditional-mode rating
prediction, and unsupervised factor diagnostics.

Reproduces the executed workflow in Netflix_Dimension_Reduction_Clean.ipynb
using numpy, pandas, scipy, scikit-learn, matplotlib, and seaborn.
Requires XY_Netflix.csv and movies.csv in DATA_DIR (default: current directory).
"""

import os
import time
import numpy as np
import pandas as pd
import scipy.sparse as sp
import matplotlib.pyplot as plt
import seaborn as sns

from scipy.sparse.linalg import svds
from sklearn.preprocessing import StandardScaler
from sklearn.decomposition import PCA, IncrementalPCA, KernelPCA
from sklearn.cluster import KMeans, MiniBatchKMeans
from sklearn.mixture import GaussianMixture
from sklearn.linear_model import LogisticRegression
from sklearn.ensemble import HistGradientBoostingClassifier
from sklearn.pipeline import make_pipeline
from sklearn.model_selection import StratifiedKFold, cross_val_score
from sklearn.metrics import accuracy_score, confusion_matrix, mean_squared_error, silhouette_score

SEED = 42
DATA_DIR = os.environ.get("NETFLIX_DATA_DIR", ".")
LEVELS = np.arange(1, 6)
K_LIST = [3, 5, 10, 20]
N_ITER = 20
QCUT_EDGES = [0.0, 0.01, 0.04, 0.43, 0.83, 1.0]


def hard_impute(X, init, k, n_iter=20, track=None):
    """Iterative rank-k SVD matrix completion (ISLR Algorithm 12.1).

    For tall matrices (n >> p), computing top-k eigenvectors V_k of X^T X
    and forming (X V_k) V_k^T matches truncated SVD U_k Sigma_k V_k^T.
    """
    mask = ~np.isnan(X)
    W = np.where(mask, X, init).astype(np.float32)
    obs_vals = X[mask]
    hist = {"train": [], "holdout": []}
    for _ in range(n_iter):
        _, evecs = np.linalg.eigh((W.T @ W).astype(np.float64))
        Vk = evecs[:, -k:].astype(np.float32)
        A = (W @ Vk) @ Vk.T
        if track is not None:
            hist["train"].append(float(np.sqrt(np.mean((A[mask] - obs_vals) ** 2))))
            rr, cc, yy = track
            hist["holdout"].append(float(np.sqrt(np.mean((A[rr, cc] - yy) ** 2))))
        W = np.where(mask, X, A)
    return A, Vk, hist


def fit_biases(uu, mm, rr, n_users, n_movies, reg_i=10.0, reg_u=5.0, sweeps=3):
    """Fit global mean plus L2-shrunk user and movie offsets."""
    mu = float(rr.mean())
    n_u = np.bincount(uu, minlength=n_users)
    n_i = np.bincount(mm, minlength=n_movies)
    b_u = np.zeros(n_users)
    b_i = np.zeros(n_movies)
    for _ in range(sweeps):
        b_i = np.bincount(mm, rr - mu - b_u[uu], n_movies) / (n_i + reg_i)
        b_u = np.bincount(uu, rr - mu - b_i[mm], n_users) / (n_u + reg_u)
    return mu, b_u.astype(np.float32), b_i.astype(np.float32)


def fit_als(uu, mm, e, n_users, n_movies, k=20, lam=0.1, n_iter=12, seed=SEED, chunk=16384):
    """Weighted-lambda alternating least squares on observed rating residuals."""
    g = np.random.default_rng(seed)
    R = sp.csr_matrix((e.astype(np.float32), (uu, mm)), shape=(n_users, n_movies))
    M = R.copy()
    M.data[:] = 1.0
    RT, MT = R.T.tocsr(), M.T.tocsr()
    n_u = np.maximum(np.asarray(M.sum(1)).ravel(), 1)
    n_i = np.maximum(np.asarray(M.sum(0)).ravel(), 1)
    P = (0.1 * g.standard_normal((n_users, k))).astype(np.float32)
    Q = (0.1 * g.standard_normal((n_movies, k))).astype(np.float32)
    I = np.eye(k, dtype=np.float32)

    for _ in range(n_iter):
        QQ = (Q[:, :, None] * Q[:, None, :]).reshape(n_movies, k * k)
        for s in range(0, n_users, chunk):
            sl = slice(s, min(s + chunk, n_users))
            G = (M[sl] @ QQ).reshape(-1, k, k) + lam * n_u[sl, None, None] * I
            P[sl] = np.linalg.solve(G, (R[sl] @ Q)[:, :, None])[:, :, 0]
        G = np.zeros((n_movies, k * k), np.float32)
        for s in range(0, n_users, chunk):
            sl = slice(s, min(s + chunk, n_users))
            G += MT[:, sl] @ (P[sl, :, None] * P[sl, None, :]).reshape(-1, k * k)
        G = G.reshape(-1, k, k) + lam * n_i[:, None, None] * I
        Q = np.linalg.solve(G, (RT @ P)[:, :, None])[:, :, 0]
    return P, Q


def rating_histograms(uu, mm, rr, n_users, n_movies, alpha=5.0):
    """Dirichlet-smoothed per-user and per-movie rating distributions."""
    prior = np.bincount(rr, minlength=6)[1:] / len(rr)
    out = []
    for idx, n in [(uu, n_users), (mm, n_movies)]:
        h = np.stack([np.bincount(idx[rr == c], minlength=n) for c in LEVELS], 1).astype(np.float32)
        cnt = h.sum(1, keepdims=True)
        out += [(h + alpha * prior) / (cnt + alpha), cnt[:, 0]]
    return out


def mode_features(uu, mm, hi_scores, als_scores, hists):
    """Assemble out-of-sample matrix scores and smoothed rating habits."""
    uh, un, mh, mn = hists
    return np.column_stack([
        np.column_stack(hi_scores),
        np.mean(hi_scores, axis=0),
        als_scores,
        uh[uu],
        mh[mm],
        uh[uu] @ LEVELS,
        np.log1p(un[uu]),
        mh[mm] @ LEVELS,
        np.log1p(mn[mm]),
    ])


def round_clip(x):
    return np.clip(np.rint(x), 1, 5).astype(int)


def qcut(scores, edges=QCUT_EDGES):
    return pd.qcut(pd.Series(scores), edges, labels=[1, 2, 3, 4, 5]).astype(int).to_numpy()


def main():
    np.random.seed(SEED)
    rng = np.random.default_rng(SEED)

    df = pd.read_csv(os.path.join(DATA_DIR, "XY_Netflix.csv"), dtype={"uid": np.int32, "mid": np.int16, "rtg": np.float32})
    df_mov = pd.read_csv(os.path.join(DATA_DIR, "movies.csv"))
    df_obs = df[df["rtg"].notna()].reset_index(drop=True)
    df_obs["rtg"] = df_obs["rtg"].astype(np.int8)
    df_test = df[df["rtg"].isna()][["uid", "mid"]].reset_index(drop=True)

    n_users, n_movies = int(df["uid"].max()), int(df["mid"].max())
    target_uids = np.sort(df_test["uid"].unique())
    user_n = df_obs.groupby("uid").size()

    # Leak-free split: 20k holdout H, 40k calibration C, remaining ~7.32M train
    u_all = df_obs["uid"].to_numpy() - 1
    m_all = df_obs["mid"].to_numpy() - 1
    r_all = df_obs["rtg"].to_numpy().astype(np.int64)

    is_target = np.isin(df_obs["uid"].to_numpy(), target_uids)
    eligible = np.flatnonzero(is_target & (user_n.reindex(df_obs["uid"]).to_numpy() >= 10))
    pick = rng.choice(eligible, 60_000, replace=False)
    idx_H, idx_C = pick[:20_000], pick[20_000:]
    train_mask = np.ones(len(df_obs), bool)
    train_mask[pick] = False
    y_H, y_C = r_all[idx_H], r_all[idx_C]

    target_row = np.full(n_users, -1)
    target_row[target_uids - 1] = np.arange(len(target_uids))

    def dense_target_matrix(rows):
        keep = rows[is_target[rows]]
        X = np.full((len(target_uids), n_movies), np.nan, np.float32)
        X[target_row[u_all[keep]], m_all[keep]] = r_all[keep]
        return X

    X_tr = dense_target_matrix(np.flatnonzero(train_mask))
    movie_mean_tr = np.nanmean(X_tr, axis=0)
    rows_H, cols_H = target_row[u_all[idx_H]], m_all[idx_H]
    rows_C, cols_C = target_row[u_all[idx_C]], m_all[idx_C]

    # 1. Baseline SVD
    A_base, _, _ = hard_impute(X_tr, movie_mean_tr, k=3, n_iter=3)
    print(f"Baseline SVD accuracy: {accuracy_score(y_H, round_clip(A_base[rows_H, cols_H])):.4f}")

    # 2. Multi-rank Hard-Impute ensemble
    hi_H, hi_C = {}, {}
    for k in K_LIST:
        A_k, _, _ = hard_impute(X_tr, movie_mean_tr, k=k, n_iter=N_ITER)
        hi_H[k], hi_C[k] = A_k[rows_H, cols_H], A_k[rows_C, cols_C]
    ens_H = np.mean([hi_H[k] for k in K_LIST], axis=0)
    print(f"Hard-Impute ensemble + qcut accuracy: {accuracy_score(y_H, qcut(ens_H)):.4f}")

    # 3. Biases + weighted-lambda ALS
    u_tr, m_tr, r_tr = u_all[train_mask], m_all[train_mask], r_all[train_mask].astype(np.float64)
    mu, b_u, b_i = fit_biases(u_tr, m_tr, r_tr, n_users, n_movies)
    base = lambda uu, mm: mu + b_u[uu] + b_i[mm]
    uH, mH, uC, mC = u_all[idx_H], m_all[idx_H], u_all[idx_C], m_all[idx_C]

    resid_tr = (r_tr - base(u_tr, m_tr)).astype(np.float32)
    als_runs, rmse_C = {}, {}
    for lam in [0.05, 0.10, 0.15]:
        P, Q = fit_als(u_tr, m_tr, resid_tr, n_users, n_movies, k=20, lam=lam)
        als_runs[lam] = (P, Q)
        rmse_C[lam] = float(np.sqrt(np.mean((base(uC, mC) + np.sum(P[uC] * Q[mC], 1) - y_C) ** 2)))
    best_lam = min(rmse_C, key=rmse_C.get)
    P_als, Q_als = als_runs[best_lam]
    als_H = base(uH, mH) + np.sum(P_als[uH] * Q_als[mH], 1)
    als_C = base(uC, mC) + np.sum(P_als[uC] * Q_als[mC], 1)
    print(f"Biases + ALS (lambda={best_lam}) + qcut accuracy: {accuracy_score(y_H, qcut(als_H)):.4f}")

    # 4. Conditional-mode classification (chosen via 5-fold CV on C)
    hists_tr = rating_histograms(u_tr, m_tr, r_all[train_mask], n_users, n_movies)
    F_C = mode_features(uC, mC, [hi_C[k] for k in K_LIST], als_C, hists_tr)
    F_H = mode_features(uH, mH, [hi_H[k] for k in K_LIST], als_H, hists_tr)

    make_logit = lambda: make_pipeline(StandardScaler(), LogisticRegression(max_iter=3000))
    make_gb = lambda: HistGradientBoostingClassifier(
        learning_rate=0.05, max_iter=400, max_leaf_nodes=15,
        min_samples_leaf=80, l2_regularization=1.0, early_stopping=True,
        validation_fraction=0.15, random_state=SEED,
    )
    models = {"logistic": make_logit, "boosted": make_gb}
    cv = StratifiedKFold(5, shuffle=True, random_state=SEED)
    cv_acc = {name: cross_val_score(fn(), F_C, y_C, cv=cv, scoring="accuracy").mean() for name, fn in models.items()}
    best_name = max(cv_acc, key=cv_acc.get)
    pred_H = models[best_name]().fit(F_C, y_C).predict(F_H)
    print(f"Conditional-mode classifier ({best_name}) accuracy: {accuracy_score(y_H, pred_H):.4f}")


if __name__ == "__main__":
    main()
