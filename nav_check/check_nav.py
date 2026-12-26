"""Recalculate the July contrasts and the six-fund NAV regressions.

Run without arguments to verify published aggregates. Supply --panel to
re-estimate from the original joined CSV or a NAV-only extract. This program
never downloads, exports or modifies raw provider data.
"""
from pathlib import Path
import argparse
import hashlib
from itertools import product

import numpy as np
import pandas as pd
from scipy.stats import t

HERE = Path(__file__).resolve().parent
TABLES = HERE.parent / "tables"
PANEL_HASH = "23a84431e5481057cfe0c7c56c23e62822b6fda84d8c084a05515b31d56616a2"
EVENT = "2025-07-31"
LATE = "2025-11-20"
FIRST = "2025-01-02"
LAST = "2026-09-18"
GROUPS = {"BTC": ["IBIT", "BITB", "HODL"], "ETH": ["ETHA", "ETHW", "ETHV"]}
FUNDS = ["IBIT", "BITB", "ETHA", "ETHW", "HODL", "ETHV"]
EARLY = np.array([1., 1., 1., 1., 0., 0.])
OUTCOMES = ["abs_premium_bps", "abs_tracking_gap_bps"]
POST_START = dict(zip(OUTCOMES, ["2025-08-01", "2025-08-04"]))
SAMPLES = ["full_markers", "july_to_september", "july_window"]


def require(condition, message):
    if not condition:
        raise ValueError(message)


def equal(a, b):
    np.testing.assert_allclose(a, b, rtol=1e-9, atol=1e-8)


def extract(path):
    original = hashlib.sha256(path.read_bytes()).hexdigest() == PANEL_HASH
    print("Original joined panel SHA-256 match:", original)
    data = pd.read_csv(path).rename(columns={"ticker": "symbol"})
    require(set(data.symbol) == set(FUNDS), "Expected the six NAV funds")
    p = data.pivot(index="date", columns="symbol", values="signed_premium_bps")
    p = p.sort_index()[FUNDS]
    require(p.shape == (429, 6) and list(p.index[[0, -1]]) == [FIRST, LAST],
            "Calendar mismatch")
    dates = pd.to_datetime(p.index, format="%Y-%m-%d")
    require((dates.dayofweek < 5).all(), "Unexpected weekend")
    require(np.isfinite(p).all().all() and (p > -10000).all().all(), "Bad ratios")
    grid = (p - p.round()).abs().le(1e-9).sum()
    require(grid.to_list() == [0, 429, 0, 429, 429, 429], "Precision mismatch")
    # Difference on the complete common calendar, before any window selection.
    return {OUTCOMES[0]: p.abs(), OUTCOMES[1]: np.log1p(p / 10000).diff().abs().iloc[1:] * 10000}


def windows(p, outcome):
    post = p.loc[POST_START[outcome]:"2025-09-26"]
    require(len(post) == (40 if outcome == OUTCOMES[0] else 39), "Post window")
    for end in ["2025-07-30", "2025-07-28"]:
        for length in [10, 20, 40]:
            pre = p.loc[:end].tail(length)
            require(len(pre) == length and pre.index[-1] == end, "Missing reference sessions")
            yield pre, post


def build_summary(panel):
    means, scores, variation = [], [], []
    for outcome, p in panel.items():
        for pre, post in windows(p, outcome):
            for fund in FUNDS:
                means.append(dict(outcome=outcome, fund=fund, first=pre.index[0],
                                  cutoff=pre.index[-1], n_pre=len(pre), n_post=len(post),
                                  pre=pre[fund].mean(), post=post[fund].mean()))
        for asset, funds in GROUPS.items():
            gap = p[funds[:2]].mean(axis=1) - p[funds[-1]]
            post = gap.loc[POST_START[outcome]:"2025-09-26"]
            variation.append(dict(outcome=outcome, asset=asset, sessions=len(post),
                                  mean=post.mean(), sd=post.std(), low=post.min(), high=post.max()))
        for sample in SAMPLES:
            y = p
            if sample != "full_markers":
                start, end = (FIRST, "2025-09-30") if sample == "july_to_september" else (
                    "2025-06-03", "2025-09-26")
                y = p.loc[start:end]
                y = y[(y.index < EVENT) | (y.index >= POST_START[outcome])]
            # In the balanced full panel the two-way residual of the
            # marker is identical to early x [July 31, November 20).
            inside = (y.index >= EVENT) & (y.index < LATE)
            v = EARLY - EARLY.mean()
            x = np.outer(inside.astype(float) - inside.mean(), v)
            ym = y.to_numpy()
            yt = ym - ym.mean(axis=0) - ym.mean(axis=1, keepdims=True) + ym.mean()
            b = (x * yt).sum() / (x*x).sum()
            influence = x * (yt - b*x) / (x*x).sum()
            row = dict(sample=sample, outcome=outcome, start=y.index[0], end=y.index[-1],
                       inside=int(inside.sum()), outside=int((~inside).sum()),
                       date_ss=(influence.sum(axis=1)**2).sum(), cell_ss=(influence**2).sum())
            z = ym[inside].mean(axis=0) - ym[~inside].mean(axis=0)
            equal(b, v @ z / (v @ v))
            equal(influence.sum(axis=0), v * (z - z.mean() - b*v) / (v@v))
            row.update(dict(zip(FUNDS, z)))
            scores.append(row)
    return {"fund_means": pd.DataFrame(means), "model_inputs": pd.DataFrame(scores),
            "post_variation": pd.DataFrame(variation)}


def contrasts(means):
    results = []
    keys = ["outcome", "cutoff", "n_pre"]
    for (outcome, cutoff, n_pre), part in means.groupby(keys, sort=False):
        for asset, funds in GROUPS.items():
            levels = part.set_index("fund").loc[funds, ["pre", "post"]]
            early = levels.iloc[:2].mean()
            cash = levels.iloc[-1]
            difference = early - cash
            results.append(dict(asset=asset, outcome=outcome, first=part["first"].iloc[0],
                                cutoff=cutoff, n_pre=n_pre, n_post=part.n_post.iloc[0],
                                early_pre=early.pre, early_post=early.post,
                                comparison_pre=cash.pre, comparison_post=cash.post,
                                gap_pre=difference.pre, gap_post=difference.post,
                                contrast=difference.post - difference.pre))
    return pd.DataFrame(results)


def webb(z):
    # For this balanced single-regressor design each fund contributes the
    # inside-minus-outside mean. Multiplying restricted two-way residuals
    # by fund is equivalent to weighting the centered fund differences.
    v = EARLY - EARLY.mean()
    n = len(v)
    weights = np.sqrt([0.5, 1., 1.5])
    grid = np.array(list(product(np.r_[-weights, weights], repeat=n)))
    def studentized(rows):
        centered = rows - rows.mean(axis=1, keepdims=True)
        slopes = (centered @ v) / (v @ v)
        residual = centered - slopes[:, None] * v
        influence = residual * v / (v @ v)
        se = np.sqrt(n / (n-1) * (influence**2).sum(axis=1))
        require(np.all(se > 1e-12), "Degenerate fund-only studentization")
        return slopes / se
    observed = studentized(z[None, :])[0]
    simulated = studentized(grid * (z - z.mean()))
    hits = np.count_nonzero(np.abs(simulated) >= abs(observed) - 1e-10)
    return observed, hits, len(grid), hits / len(grid)


def estimates(inputs):
    v = EARLY - EARLY.mean()
    rows = []
    for _, r in inputs.iterrows():
        z = r[FUNDS].to_numpy(float)
        b = (v @ z) / (v @ v)
        influence = v * (z - z.mean() - b*v) / (v @ v)
        days = int(r.inside + r.outside)
        n = 6 * days
        # Match the archived two-way small-sample convention with K=2.
        var = (6/5) * (n-1)/(n-2) * (influence @ influence + r.date_ss - r.cell_ss)
        # Retain any negative raw variance and leave its interval undefined.
        se = np.sqrt(var) if var > 0 else np.nan
        half = t.ppf(0.975, 5) * se
        stat, hits, count, prob = webb(z)
        rows.append(dict(sample=r["sample"], outcome=r.outcome, days=days, n=n,
                         estimate=b, two_way_var=var, two_way_se=se, lower=b-half, upper=b+half,
                         fund_t=stat, extreme=hits, weight_vectors=count, webb_p=prob))
    return pd.DataFrame(rows)


def crosscheck(results):
    event = pd.read_csv(TABLES / "nav_july_event_days.csv")
    for r in results["contrasts"].itertuples():
        d = event[(event.asset == r.asset) & (event.outcome == r.outcome)].sort_values("date")
        baseline = d[d.date <= r.cutoff].tail(r.n_pre)
        if len(baseline) == r.n_pre:
            equal(r.gap_pre, baseline.raw_gap_bps.mean())
        post = d[d.event_day > 0]
        require(post.date.iloc[0] == POST_START[r.outcome] and len(post) == r.n_post, "Timing")
        equal(r.gap_post, post.raw_gap_bps.mean())
    for r in results["post_variation"].itertuples():
        post = event[(event.asset == r.asset) & (event.outcome == r.outcome) & (event.event_day > 0)]
        equal([r.mean, r.sd, r.low, r.high], post.raw_gap_bps.agg(["mean","std","min","max"]))
    prior = pd.read_csv(TABLES / "table_nav_fund_specific_implementation.csv").set_index("model")
    full = results["estimates"].query("sample == 'full_markers'").set_index("outcome")
    for name, model in zip(OUTCOMES, ["nav_abs_premium", "nav_abs_tracking"]):
        equal(full.loc[name, ["estimate", "two_way_se", "lower", "upper"]].astype(float),
              prior.loc[model, ["estimate", "std_error", "conf_low", "conf_high"]].astype(float)*10000)
        window = results["estimates"].query("sample == 'july_window' and outcome == @name")
        check = results["contrasts"].query("cutoff == '2025-07-30' and n_pre == 40 and outcome == @name")
        equal(window.estimate.iloc[0], check.contrast.mean())


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--panel", type=Path, help="Original joined CSV or issuer NAV daily CSV")
    parser.add_argument("--write", type=Path, help="Fresh output folder for aggregate results")
    args = parser.parse_args()
    if args.panel:
        result = build_summary(extract(args.panel))
    else:
        result = {k: pd.read_csv(HERE / (k+".csv")) for k in
                  ["fund_means", "model_inputs", "post_variation"]}
    result["contrasts"] = contrasts(result["fund_means"])
    result["estimates"] = estimates(result["model_inputs"])
    crosscheck(result)
    if args.write:
        args.write.mkdir(exist_ok=False)
        for key, frame in result.items():
            frame.to_csv(args.write / (key+".csv"), index=False)
    else:
        for key, frame in result.items():
            pd.testing.assert_frame_equal(frame, pd.read_csv(HERE / (key+".csv")),
                                          atol=1e-8, rtol=1e-9, check_exact=False)
    print(result["contrasts"][["asset","outcome","cutoff","n_pre","n_post","contrast"]].to_string(index=False))
    print(result["estimates"].to_string(index=False))
    print("Checks passed.", "Fund-day re-estimation." if args.panel else "Aggregate verification only.")


if __name__ == "__main__":
    main()
