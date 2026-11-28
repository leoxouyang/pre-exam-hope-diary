"""Daily trajectory figure: daily means of the five core variables on a common
POMP scale (percent of maximum possible; Cohen, Cohen, Aiken, & West, 1999), primary sample.
POMP = 100 * (score - scale minimum) / (scale maximum - scale minimum).
Points: daily means; bands: descriptive t-based 95% CIs of available participant-day scores.
Days 4-5 (Sat/Sun) are shaded. Diaries were completed at school on all seven days.
Use r2r3_figure3_pomp.R to draw the manuscript figure from the frozen aggregate table.
Input : output/final/data/final_analysis_long.csv (locked; eligible_primary_ge3 == TRUE)
Output: output/r2r3/figures/figure2_pomp.(png|pdf), output/r2r3/tables/figure2_pomp_daily_means.csv
Outputs are aggregate summaries.
"""
import os
import numpy as np, pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt


def t975(df):
    """Two-sided 95% t quantile (Cornish-Fisher expansion; error < 1e-4 for df > 30)."""
    z = 1.959963985
    return z + (z**3 + z) / (4 * df) + (5 * z**5 + 16 * z**3 + 3 * z) / (96 * df**2)

root = os.environ["R2R3_WORK_ROOT"]
for subdir in ("tables", "figures"):
    os.makedirs(os.path.join(root, "output", "r2r3", subdir), exist_ok=True)
long = pd.read_csv(os.path.join(root, "output/final/data/final_analysis_long.csv"))
d = long[long["eligible_primary_ge3"].astype(str).str.upper() == "TRUE"]
assert d["id"].nunique() == 311, d["id"].nunique()

vars_ = [("pa_mean", "Positive affect", 1, 6), ("na_mean", "Negative affect", 1, 6),
         ("hope_mean", "Hope", 1, 8), ("stress", "Academic stress", 1, 10),
         ("need_mean", "Need satisfaction", 1, 6)]
rows = []
for v, label, lo, hi in vars_:
    for day, g in d.groupby("day"):
        x = pd.to_numeric(g[v], errors="coerce").dropna()
        pomp = 100 * (x - lo) / (hi - lo)
        n = len(pomp); m = pomp.mean(); se = pomp.std(ddof=1) / np.sqrt(n)
        t = t975(n - 1)
        rows.append(dict(variable=label, day=int(day), n=n, mean_raw=x.mean(),
                         mean_pomp=m, ci_low=m - t * se, ci_high=m + t * se))
tab = pd.DataFrame(rows)
tab.to_csv(os.path.join(root, "output/r2r3/tables/figure2_pomp_daily_means.csv"), index=False)

colors = {"Positive affect": "#1f4e9a", "Negative affect": "#b2182b", "Hope": "#1b7837",
          "Academic stress": "#8c510a", "Need satisfaction": "#542788"}
fig, axgrid = plt.subplots(2, 3, figsize=(7.5, 5.6), sharey=True)
axes = axgrid.ravel()[:5]
axgrid.ravel()[5].axis("off")
ymin = 5 * np.floor(tab["ci_low"].min() / 5) - 5
ymax = 5 * np.ceil(tab["ci_high"].max() / 5) + 5
daylabels = ["1\nWed", "2\nThu", "3\nFri", "4\nSat", "5\nSun", "6\nMon", "7\nTue"]
for ax, (v, label, lo, hi) in zip(axes, vars_):
    s = tab[tab["variable"] == label].sort_values("day")
    ax.axvspan(3.5, 5.5, color="0.92", zorder=0)
    ax.fill_between(s["day"], s["ci_low"], s["ci_high"], color=colors[label], alpha=.18, lw=0)
    ax.plot(s["day"], s["mean_pomp"], color=colors[label], lw=2, marker="o", ms=4.5,
            mfc="white", mec=colors[label])
    ax.set_title(f"{label} ({lo}–{hi})", fontsize=9.5, fontweight="bold", loc="left")
    ax.set_xticks(range(1, 8)); ax.set_xticklabels(daylabels, fontsize=7)
    ax.set_ylim(ymin, ymax)
    for sp in ("top", "right"): ax.spines[sp].set_visible(False)
    ax.tick_params(labelsize=8)
for a in (axgrid[0, 0], axgrid[1, 0]):
    a.set_ylabel("Mean (POMP, 0–100)", fontsize=9)
axgrid[1, 2].text(0.0, 0.5, "Shaded: Days 4–5 (Sat/Sun),\nalso school days.\nBands: 95% CIs.\nPOMP = 100 × (score − min) /\n(max − min) of each raw scale.", fontsize=8.5, va="center", transform=axgrid[1, 2].transAxes)
fig.supxlabel("Diary day", fontsize=10)
fig.tight_layout()
for ext in ("png", "pdf"):
    fig.savefig(os.path.join(root, f"output/r2r3/figures/figure2_pomp.{ext}"), dpi=300)
print(tab.round(2).to_string(index=False))
print("y-limits", ymin, ymax)
