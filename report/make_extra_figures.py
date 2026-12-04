# -*- coding: utf-8 -*-
"""生成报告中使用的 v2 补充图：主体校准与频率分层。"""
import csv
from pathlib import Path
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np

ROOT = Path(__file__).resolve().parents[1]
RES = ROOT / "results"
FIG = ROOT / "figures"

with (RES / "v2_calibration_body.csv").open("r", encoding="utf-8-sig") as f:
    rows = [r for r in csv.DictReader(f) if r["set"] == "OOF"]

x = [float(r["pred_pp"]) for r in rows]
y = [float(r["obs_cost"]) for r in rows]
fig, ax = plt.subplots(figsize=(8.2, 5.4), dpi=150)
ax.plot([0, max(x + y) * 1.08], [0, max(x + y) * 1.08], "--", color="#999999", lw=1, label="Ideal")
ax.plot(x, y, "o-", color="#1F5D7A", lw=2, ms=5, label="OOF deciles")
for i, (a, b) in enumerate(zip(x, y), 1):
    ax.annotate(str(i), (a, b), textcoords="offset points", xytext=(4, 4), fontsize=8, color="#555555")
ax.set_xlabel("Predicted body pure premium (CNY / policy year)")
ax.set_ylabel("Observed body loss (CNY / policy year)")
ax.set_title("Body pure premium calibration: OOF deciles (total ratio 1.006)")
ax.grid(alpha=0.25)
ax.legend(frameon=False)
fig.tight_layout()
fig.savefig(FIG / "13_body_calibration.png")
plt.close(fig)

with (RES / "v2_tier_frequency.csv").open("r", encoding="utf-8-sig") as f:
    tiers = [r for r in csv.DictReader(f) if r["set"] == "OOF"]
labels = [r["tier"].split()[0] for r in tiers]
obs = [float(r["obs_cost"]) for r in tiers]
pred = [float(r["pred_pp"]) for r in tiers]
xpos = np.arange(len(labels))
fig, ax = plt.subplots(figsize=(8.4, 5.0), dpi=150)
ax.bar(xpos - 0.2, pred, width=0.38, color="#8FB8C9", label="Predicted pure premium")
ax.bar(xpos + 0.2, obs, width=0.38, color="#1F5D7A", label="Observed body loss")
for i, v in enumerate(obs):
    ax.text(i + 0.2, v + 8, f"{v:.0f}", ha="center", va="bottom", fontsize=8, color="#1F3A4B")
ax.set_xticks(xpos); ax.set_xticklabels([f"{l} tier" for l in labels])
ax.set_ylabel("CNY / policy year")
ax.set_title("Frequency tiers: predicted vs observed body loss (OOF)")
ax.grid(axis="y", alpha=0.25)
ax.legend(frameon=False)
fig.tight_layout()
fig.savefig(FIG / "14_tier_v2.png")
plt.close(fig)
print("figures updated")
