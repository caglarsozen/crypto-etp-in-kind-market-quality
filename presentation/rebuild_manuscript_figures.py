"""Recreate Figures 1, 3 and 4 from the archived output tables. Requires matplotlib."""
import csv
from pathlib import Path
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.ticker import MaxNLocator

base = Path(__file__).resolve().parent.parent
figures = base / "presentation" / "figures"
figures.mkdir(exist_ok=True)

def rows(name):
    with (base / "tables" / (name + ".csv")).open(encoding="utf-8-sig", newline="") as source:
        return list(csv.DictReader(source))

NAV = rows("nav_july_comparison")
ar = "ar_spread_5_bps"

plt.rcParams.update({"font.family":"DejaVu Sans", "font.size":10, "axes.spines.top":False,
                     "axes.spines.right":False, "axes.labelcolor":"#20262c", "xtick.color":"#20262c",
                     "ytick.color":"#20262c"})
navy, rust, gray = "#204f79", "#ad451f", "#5b6470"
def savefig(fig, name):
    fig.savefig(figures / f"{name}.png", dpi=250, facecolor="white", bbox_inches="tight", pad_inches=0.13)
    plt.close(fig)

fig, ax = plt.subplots(figsize=(9, 2.2))
stages = [
    ("11 Jan 2024", "Spot Bitcoin\nETPs begin"), ("23 Jul 2024", "Spot Ether\nETPs begin"),
    ("29 Jul 2025", "SEC orders permit\nin-kind processing"),
    ("31 Jul 2025", "Early availability\nmarkers for six funds"),
    ("20 Nov 2025", "VanEck agreement\nchanges for two funds"),
]
ax.axhline(0, xmin=.06, xmax=.94, color="#aab2bb", lw=1.6)
for i, (stamp, desc) in enumerate(stages):
    ax.scatter(i, 0, s=52, color=navy if i < 3 else rust, zorder=3)
    ax.text(i, 0.34, stamp, ha="center", va="bottom", weight="bold", fontsize=10)
    ax.text(i, -0.28, desc, ha="center", va="top", fontsize=9.4, linespacing=1.35)
ax.set(xlim=(-.48, 4.48), ylim=(-.95, .89))
ax.axis("off")
fig.subplots_adjust(left=.02, right=.98, bottom=.03, top=.98)
savefig(fig, "institutional_timeline")

gaps = rows("review_operational_event_time")
fig, axs = plt.subplots(2, 1, figsize=(8.6, 5.1), sharex=True, sharey=True)
for ax, asset, color in zip(axs, ("BTC","ETH"), (navy,rust)):
    q = sorted((int(r["event_day"]),float(r["centered_gap"])) for r in gaps
               if r["asset"] == asset and r["outcome"] == "abs_premium_bps")
    assert len(q)==80
    mean_post = sum(v for d,v in q if d>0)/40
    check = next(r for r in NAV if r["asset"] == asset and r["outcome"] == "abs_premium_bps")
    assert abs(mean_post-float(check["mean_post_centered_gap_bps"])) < 1e-10
    ax.axvspan(-10.5, -.5, color="#e5ebf0", zorder=0)
    ax.axhline(0, color="#78838f", linewidth=.7)
    ax.axvline(0, color="#686868", linestyle=":", linewidth=1.1)
    for segment in (q[:40], q[40:]):
        ax.plot([x for x,y in segment], [y for x,y in segment], color=color, alpha=.83, linewidth=.98, marker=".", markersize=2.8)
    ax.hlines(mean_post, 1, 40, color=color, linestyles="--", linewidth=1.4)
    ax.set_title(("Bitcoin" if asset=="BTC" else "Ether") + f"   |   Post-period mean gap {mean_post:+.2f} bp", loc="left", fontsize=10.8)
    ax.yaxis.set_major_locator(MaxNLocator(nbins=5))
    ax.grid(axis="y", color="#e1e5ea", linewidth=.6)
axs[-1].set_xlabel("Trading sessions from 31 July 2025")
axs[-1].set_xticks([-40,-30,-20,-10,0,10,20,30,40])
fig.supylabel("Centered absolute deviation gap (basis points)", fontsize=10)
fig.subplots_adjust(left=.12, hspace=.40, bottom=.13)
savefig(fig, "july_nav_event")
ev = [(5*int(r["event_week"]),float(r["estimate"])) for r in rows("table4_dynamic_event_study") if r["model"] == "event_" + ar]
fig, ax = plt.subplots(figsize=(8.7,3.54))
ax.axvline(0,color="#676767",linestyle=":",linewidth=1)
ax.axhline(0,color="#78838f",linewidth=.7)
for segment in [[(x,y) for x,y in ev if x<-5],[(x,y) for x,y in ev if x>=0]]:
    ax.plot([x for x,y in segment], [y for x,y in segment], color=navy, marker="o", linewidth=.85, markersize=3.7)
ax.scatter([-5],[0],s=24,edgecolors=navy,facecolors="white",zorder=5)
ax.set(xlabel="Trading sessions from 29 July 2025 (five-session bins)",
       ylabel="AR spread-proxy difference (bp)", xlim=(-124,124))
ax.grid(axis="y",color="#e1e5ea",linewidth=.6)
savefig(fig, "regulatory_ar_event")
