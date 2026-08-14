#!/usr/bin/env python3
"""Generate performance charts for PERFORMANCE.org.

Reads profiling data from profile-results/ and produces PNG charts
in docs/charts/.
"""

import os
import re
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import matplotlib.ticker as mticker
import numpy as np

CHART_DIR = os.path.join(os.path.dirname(__file__), "..", "docs", "charts")
os.makedirs(CHART_DIR, exist_ok=True)

# ── Color palette ──
COLORS = {
    "baseline": "#e74c3c",
    "round1":   "#f39c12",
    "round2":   "#27ae60",
    "query":    "#2980b9",
    "write":    "#8e44ad",
    "btree":    "#1abc9c",
    "executor": "#e67e22",
    "other":    "#95a5a6",
}

# ── Data ──

# Benchmark wall-clock times (seconds)
BENCH_DATA = {
    "labels": ["Baseline", "Round 1", "Round 2"],
    "query":  [0.704, 0.102, 0.093],
    "write":  [0.074, 0.051, 0.048],
}

# Round 1 profile hotspots (self %) — before optimizations
R1_QUERY = [
    ("%MEMBER-TEST",          10.9, "executor"),
    ("KEY-LESS-P",             9.9, "btree"),
    ("LENGTH",                 6.9, "btree"),
    ("EQUALP",                 6.4, "btree"),
    ("PCL dispatch",           6.4, "btree"),
    ("BINDINGS-EQUAL",         6.1, "executor"),
    ("VECTOR-HAIRY-REF",       5.2, "btree"),
    ("OPTIMIZED-VEC-REF",      5.2, "btree"),
    ("NODE-MAY-CONTAIN-P",     3.4, "btree"),
    ("%MAP-FOR-EFFECT",        3.0, "btree"),
    ("NODE-RANGE",             2.7, "btree"),
    ("STRING-LESSP*",          2.6, "btree"),
    ("KEY-LESS-P-OR-EQUAL",    2.5, "btree"),
]

R1_WRITE = [
    ("KEY-LESS-P",            16.2, "btree"),
    ("PCL dispatch",          11.2, "btree"),
    ("LENGTH",                10.5, "btree"),
    ("OPTIMIZED-VEC-REF",      5.6, "btree"),
    ("VECTOR-HAIRY-REF",       5.1, "btree"),
    ("REPLACE",                5.0, "btree"),
    ("pthread_sigmask",        3.8, "other"),
    ("EQUALP",                 3.6, "btree"),
    ("STRING-GREATERP*",       3.0, "btree"),
    ("NODE-MAY-CONTAIN-P",     2.9, "btree"),
    ("STRING-LESSP*",          2.8, "btree"),
]

# Round 2 profile hotspots (self %) — after all optimizations
R2_QUERY = [
    ("Inlined key-less-p",    19.5, "btree"),
    ("KEY-LESS-P-OR-EQUAL",    5.7, "btree"),
    ("FIND-CHILD-POSITION",    5.2, "btree"),
    ("NODE-RANGE",             4.1, "btree"),
    ("%SP-STRING-COMPARE",     3.3, "btree"),
    ("SXHASH-RECURSE",         3.3, "executor"),
    ("pthread_sigmask",        3.2, "other"),
    ("FIND-INSERT-POSITION",   2.7, "btree"),
    ("LIST-NREVERSE",          2.7, "btree"),
    ("GENERIC-<",              2.7, "btree"),
    ("GETHASH/EQUAL",          2.6, "executor"),
    ("LEAF-RANGE",             2.5, "btree"),
    ("DATOM-IN-VIEW-P",        2.1, "executor"),
]

R2_WRITE = [
    ("Inlined key-less-p",   15.8, "btree"),
    ("pthread_sigmask",      13.2, "other"),
    ("INSERT-AT",             9.8, "btree"),
    ("REPLACE-AT",            5.3, "btree"),
    ("%MAKE-BTREE-NODE",      3.9, "btree"),
    ("FIND-CHILD-POSITION",   3.2, "btree"),
    ("INTERNAL-INSERT",       3.2, "btree"),
    ("LEAF-INSERT",           2.7, "btree"),
    ("KEY-LESS-P-OR-EQUAL",   2.1, "btree"),
    ("FPR-RESTORE",           1.8, "other"),
    ("FIND-INSERT-POSITION",  1.6, "btree"),
    ("GENERIC-<",             1.5, "btree"),
    ("try_allocate_small",    1.5, "other"),
]

# Functions eliminated by optimizations (self % before → 0 after)
ELIMINATED_QUERY = [
    ("%MEMBER-TEST",         10.9),
    ("LENGTH",                6.9),
    ("PCL dispatch",          6.4),
    ("BINDINGS-EQUAL",        6.1),
    ("VECTOR-HAIRY-REF",      5.2),
    ("OPTIMIZED-VEC-REF",     5.2),
    ("NODE-MAY-CONTAIN-P",    3.4),
    ("%MAP-FOR-EFFECT",       3.0),
    ("STRING-LESSP*",         2.6),
]

ELIMINATED_WRITE = [
    ("PCL dispatch",         11.2),
    ("LENGTH",               10.5),
    ("OPTIMIZED-VEC-REF",     5.6),
    ("VECTOR-HAIRY-REF",      5.1),
    ("EQUALP",                3.6),
    ("STRING-GREATERP*",      3.0),
    ("NODE-MAY-CONTAIN-P",    2.9),
    ("STRING-LESSP*",         2.8),
]

# ── Chart helpers ──

def shorten(name, maxlen=28):
    return name if len(name) <= maxlen else name[:maxlen-1] + "…"

def cat_color(cat):
    return {"btree": COLORS["btree"], "executor": COLORS["executor"], "other": COLORS["other"]}[cat]

# ── Chart 1: Benchmark speedup (grouped bar) ──

def chart_benchmark_speedup():
    fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(12, 5))

    x = np.arange(len(BENCH_DATA["labels"]))
    w = 0.35

    # Query
    bars1 = ax1.bar(x - w/2, BENCH_DATA["query"], w, label="Query (50 iterations)",
                     color=COLORS["query"], edgecolor="white", linewidth=0.5)
    ax1.set_ylabel("Wall-clock time (seconds)")
    ax1.set_title("Query Workload", fontweight="bold", fontsize=13)
    ax1.set_xticks(x)
    ax1.set_xticklabels(BENCH_DATA["labels"])
    ax1.legend()
    for bar, val in zip(bars1, BENCH_DATA["query"]):
        ax1.text(bar.get_x() + bar.get_width()/2, bar.get_height() + 0.01,
                 f"{val:.3f}s", ha="center", va="bottom", fontsize=10, fontweight="bold")
    ax1.set_ylim(0, max(BENCH_DATA["query"]) * 1.15)

    # Write
    bars2 = ax2.bar(x - w/2, BENCH_DATA["write"], w, label="Write (4000 txns)",
                     color=COLORS["write"], edgecolor="white", linewidth=0.5)
    ax2.set_ylabel("Wall-clock time (seconds)")
    ax2.set_title("Write Workload", fontweight="bold", fontsize=13)
    ax2.set_xticks(x)
    ax2.set_xticklabels(BENCH_DATA["labels"])
    ax2.legend()
    for bar, val in zip(bars2, BENCH_DATA["write"]):
        ax2.text(bar.get_x() + bar.get_width()/2, bar.get_height() + 0.002,
                 f"{val:.3f}s", ha="center", va="bottom", fontsize=10, fontweight="bold")
    ax2.set_ylim(0, max(BENCH_DATA["write"]) * 1.15)

    fig.suptitle("Kairos Performance: Wall-Clock Time by Optimization Round",
                 fontsize=15, fontweight="bold", y=1.02)
    fig.tight_layout()
    path = os.path.join(CHART_DIR, "benchmark-speedup.png")
    fig.savefig(path, dpi=150, bbox_inches="tight")
    plt.close(fig)
    print(f"  {path}")

# ── Chart 2: Speedup multiplier ──

def chart_speedup_multiplier():
    fig, ax = plt.subplots(figsize=(8, 5))

    categories = ["Query\n(50 iterations)", "Write\n(4000 txns)"]
    round1_mult = [0.704/0.102, 0.074/0.051]
    round2_mult = [0.704/0.093, 0.074/0.048]

    x = np.arange(len(categories))
    w = 0.35
    bars1 = ax.bar(x - w/2, round1_mult, w, label="After Round 1",
                    color=COLORS["round1"], edgecolor="white", linewidth=0.5)
    bars2 = ax.bar(x + w/2, round2_mult, w, label="After Round 2 (total)",
                    color=COLORS["round2"], edgecolor="white", linewidth=0.5)

    for bar, val in zip(bars1, round1_mult):
        ax.text(bar.get_x() + bar.get_width()/2, bar.get_height() + 0.1,
                f"{val:.1f}x", ha="center", va="bottom", fontsize=12, fontweight="bold")
    for bar, val in zip(bars2, round2_mult):
        ax.text(bar.get_x() + bar.get_width()/2, bar.get_height() + 0.1,
                f"{val:.1f}x", ha="center", va="bottom", fontsize=12, fontweight="bold")

    ax.set_ylabel("Speedup (× baseline)")
    ax.set_title("Total Speedup vs. Baseline", fontweight="bold", fontsize=14)
    ax.set_xticks(x)
    ax.set_xticklabels(categories, fontsize=11)
    ax.legend(loc="upper right")
    ax.set_ylim(0, max(round2_mult) * 1.25)
    ax.axhline(y=1, color="gray", linestyle="--", alpha=0.5)

    fig.tight_layout()
    path = os.path.join(CHART_DIR, "speedup-multiplier.png")
    fig.savefig(path, dpi=150, bbox_inches="tight")
    plt.close(fig)
    print(f"  {path}")

# ── Chart 3: Before/After hotspot comparison (horizontal bar) ──

def chart_hotspot_comparison(data_before, data_after, title, filename):
    fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(16, 7), sharey=False)

    for ax, data, subtitle in [(ax1, data_before, "Before (Baseline)"),
                                (ax2, data_after, "After (Round 2)")]:
        names = [shorten(d[0]) for d in data]
        pcts = [d[1] for d in data]
        colors = [cat_color(d[2]) for d in data]

        y = np.arange(len(names))
        bars = ax.barh(y, pcts, color=colors, edgecolor="white", linewidth=0.5)
        ax.set_yticks(y)
        ax.set_yticklabels(names, fontsize=9)
        ax.invert_yaxis()
        ax.set_xlabel("Self % (CPU samples)")
        ax.set_title(subtitle, fontweight="bold", fontsize=12)
        ax.set_xlim(0, max(pcts) * 1.2)
        for bar, val in zip(bars, pcts):
            ax.text(bar.get_width() + 0.3, bar.get_y() + bar.get_height()/2,
                    f"{val:.1f}%", va="center", fontsize=8)

    # Legend
    from matplotlib.patches import Patch
    legend_elements = [
        Patch(facecolor=COLORS["btree"], label="B-tree / storage"),
        Patch(facecolor=COLORS["executor"], label="Query executor"),
        Patch(facecolor=COLORS["other"], label="Runtime / other"),
    ]
    fig.legend(handles=legend_elements, loc="lower center", ncol=3,
               fontsize=10, bbox_to_anchor=(0.5, -0.02))

    fig.suptitle(title, fontsize=14, fontweight="bold", y=1.01)
    fig.tight_layout()
    path = os.path.join(CHART_DIR, filename)
    fig.savefig(path, dpi=150, bbox_inches="tight")
    plt.close(fig)
    print(f"  {path}")

# ── Chart 4: Eliminated functions ──

def chart_eliminated(data, title, filename):
    fig, ax = plt.subplots(figsize=(10, 5))

    names = [d[0] for d in data]
    pcts = [d[1] for d in data]

    y = np.arange(len(names))
    bars = ax.barh(y, pcts, color=COLORS["round1"], edgecolor="white", linewidth=0.5)
    ax.set_yticks(y)
    ax.set_yticklabels(names, fontsize=10)
    ax.invert_yaxis()
    ax.set_xlabel("Self % (eliminated)")
    ax.set_title(title, fontweight="bold", fontsize=13)
    ax.set_xlim(0, max(pcts) * 1.25)
    for bar, val in zip(bars, pcts):
        ax.text(bar.get_width() + 0.2, bar.get_y() + bar.get_height()/2,
                f"{val:.1f}% → 0%", va="center", fontsize=9, fontweight="bold")

    fig.tight_layout()
    path = os.path.join(CHART_DIR, filename)
    fig.savefig(path, dpi=150, bbox_inches="tight")
    plt.close(fig)
    print(f"  {path}")

# ── Chart 5: Category breakdown (pie) ──

def chart_category_breakdown(data, title, filename):
    cats = {"btree": 0, "executor": 0, "other": 0}
    for _, pct, cat in data:
        cats[cat] += pct

    labels = ["B-tree / storage", "Query executor", "Runtime / other"]
    sizes = [cats["btree"], cats["executor"], cats["other"]]
    colors = [COLORS["btree"], COLORS["executor"], COLORS["other"]]

    fig, ax = plt.subplots(figsize=(7, 7))
    wedges, texts, autotexts = ax.pie(
        sizes, labels=labels, colors=colors, autopct="%1.1f%%",
        startangle=90, textprops={"fontsize": 11})
    for at in autotexts:
        at.set_fontweight("bold")
    ax.set_title(title, fontweight="bold", fontsize=14)

    fig.tight_layout()
    path = os.path.join(CHART_DIR, filename)
    fig.savefig(path, dpi=150, bbox_inches="tight")
    plt.close(fig)
    print(f"  {path}")

# ── Generate all charts ──

if __name__ == "__main__":
    print("Generating charts:")
    chart_benchmark_speedup()
    chart_speedup_multiplier()
    chart_hotspot_comparison(R1_QUERY, R2_QUERY,
                             "Query Path: CPU Hotspots Before vs. After",
                             "query-hotspots.png")
    chart_hotspot_comparison(R1_WRITE, R2_WRITE,
                             "Write Path: CPU Hotspots Before vs. After",
                             "write-hotspots.png")
    chart_eliminated(ELIMINATED_QUERY,
                     "Query: Functions Eliminated by Optimizations",
                     "query-eliminated.png")
    chart_eliminated(ELIMINATED_WRITE,
                     "Write: Functions Eliminated by Optimizations",
                     "write-eliminated.png")
    chart_category_breakdown(R1_QUERY,
                             "Query Before: CPU by Category",
                             "query-cat-before.png")
    chart_category_breakdown(R2_QUERY,
                             "Query After: CPU by Category",
                             "query-cat-after.png")
    print("Done.")
