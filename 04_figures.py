"""
EST5507 - Regression Models (course paper)
04_figures.py - Figures 1 to 5 of the paper.

Reads the results/*.csv files written by 01_main_analysis.R and 02_additional_analyses.R
and saves each figure as PDF (vector, used in LaTeX) and PNG (300 dpi).

Usage: python 04_figures.py [--palette {blue_orange,original}]      (from the repository root)
       blue_orange (default) writes to figures/;
       original writes to figures/original_palette/.
Requires pandas, numpy and matplotlib.
"""
import argparse
import os

import matplotlib as mpl
import matplotlib.dates as mdates
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from matplotlib.ticker import FixedLocator, FuncFormatter, MultipleLocator, NullFormatter

parser = argparse.ArgumentParser(description="Draw the figures of the paper from results/*.csv.")
parser.add_argument("--palette", choices=["blue_orange", "original"], default="blue_orange",
                    help="colour palette (default: blue_orange)")
PALETTE = parser.parse_args().palette
RES = "results"
FIG = "figures" if PALETTE == "blue_orange" else os.path.join("figures", "original_palette")
os.makedirs(FIG, exist_ok=True)
WIDTH = 6.3                                  # text width of the paper (16 cm), in inches

# ---- style --------------------------------------------------------------------------
mpl.rcParams.update({
    "font.family": "sans-serif", "font.size": 9, "axes.labelsize": 9, "axes.titlesize": 9,
    "legend.fontsize": 8, "xtick.labelsize": 7.5, "ytick.labelsize": 7.5, "axes.linewidth": 0.6,
    "xtick.direction": "out", "ytick.direction": "out", "xtick.major.size": 3, "ytick.major.size": 3,
    "xtick.major.width": 0.6, "ytick.major.width": 0.6, "axes.spines.top": False, "axes.spines.right": False,
    "legend.frameon": False, "figure.dpi": 150, "savefig.dpi": 300, "savefig.bbox": "tight",
    "axes.titlelocation": "left", "lines.linewidth": 1.2, "patch.linewidth": 0.6,
    "pdf.fonttype": 42, "ps.fonttype": 42})
BLACK = "#222222"
if PALETTE == "blue_orange":
    # palette #203888, #518DDD, #A7D2E4, #F5D7A3, #E19C66; window bands are light tints of these colours
    MAIN, ACCENT, THIRD, STEM = "#203888", "#E19C66", "#518DDD", "#A7D2E4"
    TINTS = ["#FBEFDA", "#F3D7C2", "#DCEDF4", "#CBDDF5"]            # pre, strike, post 1, post 2
    label_colour = lambda colour: BLACK                            # light orange has too little contrast for text
    # Figure 4: strike marker, placebo markers, interval stems, stem opacity and width, strike label
    PL_ACCENT, PL_POINTS, PL_STEM, PL_ALPHA, PL_STEM_LW, PL_TEXT = "#E19C66", "#518DDD", "#A7D2E4", 1.0, 0.9, BLACK
else:
    MAIN, ACCENT, THIRD, STEM = "#1F4E79", "#C0702B", "#8C8C8C", "#C9D6E3"
    TINTS = ["#E6E6E6", "#F5C6B4", "#CFE0F1", "#E0D8EE"]            # pre, strike, post 1, post 2
    label_colour = lambda colour: colour                           # direct labels in the colour of the series
    PL_ACCENT, PL_POINTS, PL_STEM, PL_ALPHA, PL_STEM_LW, PL_TEXT = "#C0702B", "#8C8C8C", "#8C8C8C", 0.8, 0.7, "#C0702B"
WINDOWS = [("2026-08-21", "2026-09-09", TINTS[0], "pre"), ("2026-09-10", "2026-09-29", TINTS[1], "strike"),
           ("2026-09-30", "2026-10-06", TINTS[2], "post 1"), ("2026-10-07", "2026-10-20", TINTS[3], "post 2")]
MONTHS = ["Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"]


def num(x, decimals=1):
    """Number with thousands separator and a typographic minus sign."""
    return f"{x:,.{decimals}f}".replace("-", "\u2212")


def month_day(d):
    return f"{MONTHS[d.month - 1]} {d.day}"


fmt_num = lambda decimals: FuncFormatter(lambda v, _: num(v, decimals))
fmt_month_day = FuncFormatter(lambda v, _: month_day(mdates.num2date(v)))
fmt_month = FuncFormatter(lambda v, _: MONTHS[mdates.num2date(v).month - 1]
                          + (f" {mdates.num2date(v).year}" if mdates.num2date(v).month == 1 else ""))


def title(ax, letter, text):
    ax.set_title(r"$\bf{" + letter + "}$   " + text)


def shade(ax, labels=False, y_label=0.98, skip=(), stagger=False):
    """Shade the pre-strike, strike and post-strike windows; stagger=True lowers the "post 2" label
    by one line, so that it does not collide with the "post 1" label on long time axes."""
    for a, z, colour, name in WINDOWS:
        if name in skip:
            continue
        x0, x1 = pd.Timestamp(a) - pd.Timedelta(hours=12), pd.Timestamp(z) + pd.Timedelta(hours=12)
        ax.axvspan(x0, x1, color=colour, lw=0, zorder=0)
        if labels:
            y = y_label - (0.075 if stagger and name == "post 2" else 0)
            ax.text(x0 + (x1 - x0) / 2, y, name, transform=ax.get_xaxis_transform(), ha="center", va="top",
                    fontsize=7.5, color=BLACK)


def read(name, **kw):
    return pd.read_csv(os.path.join(RES, name), **kw)


def save(fig, name):
    fig.savefig(os.path.join(FIG, name + ".pdf"))
    fig.savefig(os.path.join(FIG, name + ".png"))
    plt.close(fig)


# ---- Figure 1: registrations and pending contracts over the calendar --------------
s = read("daily_series.csv", parse_dates=["date"])
s = s[s.date >= "2026-08-03"]
fig, (a1, a2) = plt.subplots(2, 1, figsize=(WIDTH, 4.1), sharex=True, gridspec_kw={"hspace": 0.38})
shade(a1, labels=True); shade(a2)
a1.bar(s.date, s.registrations, width=0.8, color=MAIN, zorder=2)
a1.set_ylabel("Registrations\nper business day")
a1.set_ylim(0, s.registrations.max() * 1.22)
title(a1, "a", "Registrations fell during the strike, jumped the following week and then fell again")
a2.plot(s.date, s.pending_established, color=MAIN, zorder=3)
a2.plot(s.date, s.pending_new, color=ACCENT, zorder=3)
last = s.iloc[-1]
a2.text(last.date + pd.Timedelta(days=1.5), last.pending_established, "established\ndevelopments",
        color=label_colour(MAIN), fontsize=8, va="center")
a2.text(last.date + pd.Timedelta(days=1.5), last.pending_new, "launched in\nJul-Aug 2026",
        color=label_colour(ACCENT), fontsize=8, va="center")
a2.set_ylabel("Pending contracts")
a2.set_ylim(0, max(s.pending_established.max(), s.pending_new.max()) * 1.08)
title(a2, "b", "Close to the strike, most pending contracts were in new developments")
a2.xaxis.set_major_locator(mdates.WeekdayLocator(byweekday=mdates.MO, interval=2))
a2.xaxis.set_major_formatter(fmt_month_day)
a2.set_xlim(pd.Timestamp("2026-08-01"), pd.Timestamp("2026-10-21"))
a2.set_xlabel("Date (2026)")
for ax in (a1, a2):
    ax.yaxis.set_major_formatter(fmt_num(0))
save(fig, "fig1_calendar")

# ---- Figure 2: Kaplan-Meier curves by group and medians by development ------------
km = read("km_groups.csv"); gs = read("group_summary.csv").set_index("group"); md = read("development_medians.csv")
fig, (b1, b2) = plt.subplots(1, 2, figsize=(WIDTH, 2.7), gridspec_kw={"wspace": 0.32, "width_ratios": [1.35, 1]})
NEW = "New (Jul-Aug 2026)"
colours = {"Other contracts": MAIN, "Launch batch": ACCENT, NEW: THIRD}
for g, colour in colours.items():
    d = km[km.group == g].sort_values("time")
    t = np.r_[0, d.time.values]; sv = np.r_[1, d.surv.values]
    lo = np.r_[1, d.lcl.ffill().values]; hi = np.r_[1, d.ucl.ffill().values]
    if g == NEW:                                  # no registration yet: survival stays at 1 up to the longest follow-up
        t = np.r_[0, gs.loc[g, "max_follow_up"]]; sv = np.r_[1, 1]; lo = hi = sv
    b1.step(t, sv, where="post", color=colour, lw=1.3)
    b1.fill_between(t, lo, hi, step="post", color=colour, alpha=0.18, lw=0)
b1.text(72, 0.64, "launch batch", color=label_colour(ACCENT), fontsize=8)
b1.text(6, 0.22, "other\ncontracts", color=label_colour(MAIN), fontsize=8, va="top")
b1.text(gs.loc[NEW, "max_follow_up"] + 4, 0.93, "developments launched\nin Jul-Aug 2026", color=label_colour(THIRD),
        fontsize=8, va="top")
b1.set_xlim(0, 240); b1.set_ylim(-0.02, 1.03)
b1.set_xlabel("Days since signing"); b1.set_ylabel("Proportion not yet registered")
b1.yaxis.set_major_formatter(fmt_num(1))
title(b1, "a", "Launch batch: slower registration")
md = md.dropna(subset=["median"]).sort_values("median").reset_index(drop=True)
b2.hlines(md.index, 0, md["median"], color=STEM, lw=0.8)
b2.plot(md["median"], md.index, "o", color=MAIN, ms=3.2)
top = len(md) - 1                                 # label the extremes; the lowest label goes below its point
b2.annotate(f"{md['median'][top]:.0f} days", (md["median"][top], top), xytext=(4, 0), textcoords="offset points",
            va="center", fontsize=8, color=BLACK)
b2.annotate(f"{md['median'][0]:.0f} days", (md["median"][0], 0), xytext=(3, -3), textcoords="offset points",
            va="top", fontsize=8, color=BLACK)
b2.set_yticks([]); b2.spines["left"].set_visible(False)
b2.set_xlim(0, md["median"].max() * 1.35); b2.set_ylim(-4.5, len(md) + 0.5)
b2.set_xlabel("Median time to registration (days)")
title(b2, "b", f"Median by development ({len(md)}):\nfrom {md['median'].min():.0f} to {md['median'].max():.0f} days")
save(fig, "fig2_batches_developments")

# ---- Figure 3: diagnostics of model M2 ----------------------------------------------
sp = read("schoenfeld_points.csv"); ss = read("schoenfeld_smooth.csv"); zph = read("zph_main.csv").set_index("term")
mdc = read("martingale_deciles.csv"); cs = read("coxsnell.csv")
loo = read("influence_by_development.csv"); est = read("model_estimates.csv")
fig, ax = plt.subplots(2, 3, figsize=(WIDTH, 5.0), gridspec_kw={"hspace": 0.75, "wspace": 0.62})
outside = {}
pfmt = lambda p: f"{p:.2f}" if p >= 0.1 else f"{p:.3f}"
for k, (v, ttl, lim) in enumerate([("G", "Strike:\nproportionality", (-6, 6)),
                                   ("lfin", "Financed amount:\nproportionality", (-30, 40))]):
    a = ax[0, k]; d = sp[["time", v]].dropna(); sm = ss[ss.term == v]
    inside = d[(d[v] >= lim[0]) & (d[v] <= lim[1])]; outside[v] = (len(d) - len(inside), len(d))
    a.plot(inside.time, inside[v], ".", ms=1.2, color=THIRD, alpha=0.35, rasterized=True)
    a.fill_between(sm.time, sm.lcl, sm.ucl, color=MAIN, alpha=0.18, lw=0)
    a.plot(sm.time, sm.beta_t, color=MAIN, lw=1.4)
    a.axhline(sm.beta.iloc[0], color=ACCENT, lw=1, ls="--")
    a.axhline(0, color=BLACK, lw=0.5)
    a.set_xscale("log"); a.xaxis.set_major_locator(FixedLocator([10, 30, 100, 300]))
    a.xaxis.set_major_formatter(FuncFormatter(lambda x, _: f"{x:.0f}")); a.xaxis.set_minor_formatter(NullFormatter())
    a.set_ylim(*lim); a.set_xlabel("Days since signing"); a.yaxis.set_major_formatter(fmt_num(0))
    title(a, "ab"[k], ttl)
    a.text(0.97, 0.96, f"p = {pfmt(zph.loc[v, 'p'])}", transform=a.transAxes, ha="right", va="top", fontsize=8, color=BLACK,
           bbox=dict(facecolor="white", edgecolor="none", alpha=0.85, pad=1.5))
ax[0, 0].set_ylabel(r"Coefficient over time, $\hat\beta(t)$")
a = ax[0, 2]
a.plot([0, 6], [0, 6], color=ACCENT, lw=1, ls="--")
a.step(cs.r, cs.H, where="post", color=MAIN, lw=1.3)
a.set_xlabel(r"Cox-Snell residual, $r_i$"); a.set_ylabel(r"Cumulative hazard of $r_i$")
a.set_xlim(0, 6); a.set_ylim(0, 6.2)
a.xaxis.set_major_formatter(fmt_num(0)); a.yaxis.set_major_formatter(fmt_num(0))
title(a, "c", "Overall fit:\nCox-Snell residuals")
for k, (v, xl, ttl, step) in enumerate([("lfin", "Log of financed amount", "Financed amount:\nfunctional form", 0.2),
                                        ("ltv", "Financed / appraisal", "Financed/appraisal:\nfunctional form", 0.1)]):
    a = ax[1, k]; d = mdc[mdc["var"] == v]
    a.axhline(0, color=BLACK, lw=0.5)
    a.errorbar(d["x_median"], d["mean"], yerr=1.96 * d["se"], fmt="o", ms=3, color=MAIN, ecolor=MAIN, elinewidth=0.8, capsize=0)
    a.set_xlabel(xl); a.set_ylim(-0.25, 0.2)
    a.xaxis.set_major_locator(MultipleLocator(step))      # ticks exactly representable with one decimal
    a.xaxis.set_major_formatter(fmt_num(1)); a.yaxis.set_major_formatter(fmt_num(1))
    a.margins(x=0.08)
    title(a, "de"[k], ttl)
ax[1, 0].set_ylabel("Mean martingale residual")
a = ax[1, 2]
m2 = est[est.model == "M2"].set_index("term")
for j, v in enumerate(["P2", "P1", "G"]):
    hr = np.exp(loo[v].values)                                # M2 refitted without each development
    a.plot(hr, np.full(len(hr), j - 0.14), "|", ms=6, color=THIRD, alpha=0.7)
    a.plot([m2.loc[v, "lcl"], m2.loc[v, "ucl"]], [j + 0.16] * 2, color=MAIN, lw=1.2)
    a.plot(m2.loc[v, "HR"], j + 0.16, "D", color=MAIN, ms=3.5)
a.axvline(1, color=BLACK, lw=0.5)
a.set_xscale("log"); a.xaxis.set_major_locator(FixedLocator([0.125, 0.25, 0.5, 1, 2, 4]))
a.xaxis.set_major_formatter(FuncFormatter(lambda x, _: f"{x:.3f}".rstrip("0").rstrip(".")))
a.xaxis.set_minor_formatter(NullFormatter())
a.set_yticks([0, 1, 2]); a.set_yticklabels(["Post 2", "Post 1", "Strike"]); a.set_ylim(-0.5, 2.5)
a.set_xlabel("Hazard ratio")
title(a, "f", "Influence: leaving out\none development")
save(fig, "fig3_diagnostics")
pd.DataFrame([(k, v[0], v[1]) for k, v in outside.items()], columns=["term", "outside_axis", "total"]).to_csv(
    os.path.join(RES, "fig3_points_outside_axis.csv"), index=False)

# ---- Figure 4: placebo windows -----------------------------------------------------
pl = read("placebo_windows.csv", parse_dates=["window_start", "window_end"])
g = est[(est.model == "M2") & (est.term == "G")].iloc[0]
pl["mid"] = pl.window_start + (pl.window_end - pl.window_start) / 2
mid_g = pd.Timestamp("2026-09-10") + (pd.Timestamp("2026-09-29") - pd.Timestamp("2026-09-10")) / 2
n_below = int((pl.HR <= g.HR).sum())
fig, a = plt.subplots(figsize=(WIDTH, 2.55))
a.axhline(1, color=BLACK, lw=0.6, zorder=1)
sig = pl.p < 0.05
a.vlines(pl.mid, pl.lcl, pl.ucl, color=PL_STEM, lw=PL_STEM_LW, alpha=PL_ALPHA, zorder=2)
a.plot(pl.mid[~sig], pl.HR[~sig], "o", ms=3.6, mfc="white", mec=PL_POINTS, mew=0.9, zorder=3,
       label="window without strike")
a.plot(pl.mid[sig], pl.HR[sig], "o", ms=3.6, mfc=PL_POINTS, mec=PL_POINTS, mew=0.9, zorder=3,
       label="window without strike, $p<0.05$")
a.vlines([mid_g], [g.lcl], [g.ucl], color=PL_ACCENT, lw=1.4, zorder=4)
a.plot([mid_g], [g.HR], "D", ms=5, color=PL_ACCENT, zorder=5)
a.annotate(f"strike: {g.HR:.2f}", (mid_g, g.lcl), xytext=(0, -4), textcoords="offset points",
           ha="center", va="top", color=PL_TEXT, fontsize=8)
a.set_yscale("log")
a.yaxis.set_major_locator(FixedLocator([0.02, 0.05, 0.1, 0.2, 0.5, 1, 2, 5]))
a.yaxis.set_major_formatter(FuncFormatter(lambda v, _: f"{v:g}"))
a.yaxis.set_minor_formatter(NullFormatter())
a.set_ylim(0.017, 6)
a.set_xlim(pd.Timestamp("2024-03-10"), pd.Timestamp("2026-10-25"))
a.xaxis.set_major_locator(mdates.MonthLocator(bymonth=[1, 4, 7, 10]))
a.xaxis.set_major_formatter(mdates.DateFormatter("%m/%y"))
a.set_xlabel("14-business-day window (month/year)")
a.set_ylabel("Hazard ratio")
a.set_title(f"In {n_below} of {len(pl)} windows without a strike, the hazard ratio was at or below the strike's")
a.legend(loc="upper right", ncol=2, handletextpad=0.3, columnspacing=1.2, borderaxespad=0.1)
save(fig, "fig4_placebo")

# ---- Figure 5: potential retention R(d) ---------------------------------------------
rv = read("retained_value.csv", parse_dates=["date"])
rv = rv[(rv.date >= "2026-09-01") & (rv.date <= "2027-01-31")]
fig, a = plt.subplots(figsize=(WIDTH, 2.6))
shade(a, labels=True, skip=("pre",), stagger=True)
CUTOFF = pd.Timestamp("2026-10-20")                         # ECN extraction date
obs, proj = rv[rv.date <= CUTOFF], rv[rv.date >= CUTOFF]    # up to the extraction; afterwards, model projection
a.fill_between(obs.date, obs.lcl / 1e6, obs.ucl / 1e6, color=MAIN, alpha=0.20, lw=0, step="post")
a.fill_between(proj.date, proj.lcl / 1e6, proj.ucl / 1e6, color=MAIN, alpha=0.09, lw=0, step="post")
a.step(obs.date, obs.R / 1e6, where="post", color=MAIN, lw=1.4)
a.step(proj.date, proj.R / 1e6, where="post", color=MAIN, lw=1.1, ls=(0, (3, 1.5)))
a.axvline(CUTOFF, color=BLACK, lw=0.7, ls=":")
a.axhline(0, color=BLACK, lw=0.5)
peak = rv.loc[rv.R.idxmax()]
a.annotate(f"R$ {num(peak.R / 1e6, 1)} million\non {month_day(peak.date)}", xy=(peak.date, peak.R / 1e6),
           xytext=(peak.date + pd.Timedelta(days=24), peak.R / 1e6 + 1.0), fontsize=8,
           arrowprops=dict(arrowstyle="-", color=BLACK, lw=0.6))
a.set_ylabel("Potential retention (R$ million)")
a.text(CUTOFF + pd.Timedelta(days=3), -2.45, "ECN extraction (Oct 20); to the right, model projection",
       fontsize=8, color=BLACK, va="center")
a.yaxis.set_major_formatter(fmt_num(0))
a.xaxis.set_major_locator(mdates.MonthLocator()); a.xaxis.set_major_formatter(fmt_month)
a.set_xlim(pd.Timestamp("2026-09-01"), pd.Timestamp("2027-01-31"))
a.set_title("Potential retention rose in the strike, fell to zero the next week and rose again")
save(fig, "fig5_retained_value")
print("figures saved in", FIG)
