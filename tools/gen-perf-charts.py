#!/usr/bin/env python3
"""Generate performance charts from benchmark data for PERFORMANCE.org."""

import os
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np

CHART_DIR = os.path.join(os.path.dirname(__file__), "..", "docs", "charts")
os.makedirs(CHART_DIR, exist_ok=True)

# ── Colors ──
C_QUERY = "#2980b9"
C_WRITE = "#8e44ad"
C_READ  = "#27ae60"
C_LAT   = "#e67e22"

# ── Data from benchmark run (SBCL 2.6.7 on umbra) ──

# Query pattern latency (10K entities), microseconds
PATTERN_DATA = [
    ("Entity by ID\n(EAVT index)",    3,    3,    4),
    ("Value lookup\n(AVET index)",    2,    3,    3),
    ("Attribute scan\n(AEVT, 10K)",   7700, 7800, 11600),
    ("Datalog\n2-clause join",        16000, 20100, 24100),
    ("Datalog\n3-clause join",        19300, 27100, 27100),
]

# Scaling data
SCALE_DATA = {
    "entities":   [100,    1000,   10000,  50000],
    "write_dps":  [600000, 381704, 222240, 177963],  # datoms/sec (single tx)
    "bulk_dps":   [155239, 508949, 232023, 165145],  # datoms/sec (bulk)
    "read_ops":   [1200000, 436221, 364606, 332501], # ops/sec
    "lat_p50":    [1,      2,      3,      5],       # µs
    "lat_p95":    [2,      2,      4,      5],       # µs
    "lat_p99":    [2,      3,      4,      6],       # µs
}

# ── Chart 1: Query pattern latency (log scale bar chart) ──

def chart_pattern_latency():
    fig, ax = plt.subplots(figsize=(10, 6))

    labels = [d[0] for d in PATTERN_DATA]
    p50 = [d[1] for d in PATTERN_DATA]
    p95 = [d[2] for d in PATTERN_DATA]
    p99 = [d[3] for d in PATTERN_DATA]

    x = np.arange(len(labels))
    w = 0.25

    ax.bar(x - w, p50, w, label="p50", color="#3498db", edgecolor="white")
    ax.bar(x,     p95, w, label="p95", color="#e67e22", edgecolor="white")
    ax.bar(x + w, p99, w, label="p99", color="#e74c3c", edgecolor="white")

    ax.set_yscale("log")
    ax.set_ylabel("Latency (µs, log scale)")
    ax.set_title("Query Latency by Pattern (10,000 entities)",
                 fontweight="bold", fontsize=14)
    ax.set_xticks(x)
    ax.set_xticklabels(labels, fontsize=9)
    ax.legend()
    ax.axhline(y=1000, color="gray", linestyle="--", alpha=0.3)
    ax.text(len(labels)-0.5, 1100, "1 ms", fontsize=8, color="gray")

    # Add value labels for small bars
    for i, (v50, v95, v99) in enumerate(zip(p50, p95, p99)):
        if v50 < 100:
            ax.text(i - w, v50 * 1.3, f"{v50}µs", ha="center", fontsize=8, fontweight="bold")

    fig.tight_layout()
    path = os.path.join(CHART_DIR, "pattern-latency.png")
    fig.savefig(path, dpi=150, bbox_inches="tight")
    plt.close(fig)
    print(f"  {path}")

# ── Chart 2: Write throughput scaling ──

def chart_write_scaling():
    fig, ax = plt.subplots(figsize=(10, 5))

    x = SCALE_DATA["entities"]
    ax.plot(x, SCALE_DATA["write_dps"], "o-", color=C_WRITE, linewidth=2,
            markersize=8, label="Single-txn writes")
    ax.plot(x, SCALE_DATA["bulk_dps"], "s--", color="#9b59b6", linewidth=2,
            markersize=8, label="Bulk write (1 txn)")

    ax.set_xscale("log")
    ax.set_xlabel("Database size (entities)")
    ax.set_ylabel("Throughput (datoms/second)")
    ax.set_title("Write Throughput vs. Database Size",
                 fontweight="bold", fontsize=14)
    ax.legend()
    ax.grid(True, alpha=0.3)

    for xi, yi in zip(x, SCALE_DATA["write_dps"]):
        ax.annotate(f"{yi:,.0f}", (xi, yi), textcoords="offset points",
                    xytext=(0, 12), ha="center", fontsize=9)

    fig.tight_layout()
    path = os.path.join(CHART_DIR, "write-scaling.png")
    fig.savefig(path, dpi=150, bbox_inches="tight")
    plt.close(fig)
    print(f"  {path}")

# ── Chart 3: Read throughput scaling ──

def chart_read_scaling():
    fig, ax = plt.subplots(figsize=(10, 5))

    x = SCALE_DATA["entities"]
    ax.plot(x, SCALE_DATA["read_ops"], "o-", color=C_READ, linewidth=2,
            markersize=8, label="Entity lookups")

    ax.set_xscale("log")
    ax.set_xlabel("Database size (entities)")
    ax.set_ylabel("Throughput (operations/second)")
    ax.set_title("Read Throughput vs. Database Size",
                 fontweight="bold", fontsize=14)
    ax.legend()
    ax.grid(True, alpha=0.3)

    for xi, yi in zip(x, SCALE_DATA["read_ops"]):
        ax.annotate(f"{yi:,.0f}", (xi, yi), textcoords="offset points",
                    xytext=(0, 12), ha="center", fontsize=9)

    fig.tight_layout()
    path = os.path.join(CHART_DIR, "read-scaling.png")
    fig.savefig(path, dpi=150, bbox_inches="tight")
    plt.close(fig)
    print(f"  {path}")

# ── Chart 4: Latency scaling (p50/p95/p99) ──

def chart_latency_scaling():
    fig, ax = plt.subplots(figsize=(10, 5))

    x = SCALE_DATA["entities"]
    ax.plot(x, SCALE_DATA["lat_p50"], "o-", color="#3498db", linewidth=2,
            markersize=8, label="p50")
    ax.plot(x, SCALE_DATA["lat_p95"], "s--", color="#e67e22", linewidth=2,
            markersize=8, label="p95")
    ax.plot(x, SCALE_DATA["lat_p99"], "^:", color="#e74c3c", linewidth=2,
            markersize=8, label="p99")

    ax.set_xscale("log")
    ax.set_xlabel("Database size (entities)")
    ax.set_ylabel("Latency (µs)")
    ax.set_title("Entity Lookup Latency vs. Database Size\n(B-tree depth = O(log₆₄(n)))",
                 fontweight="bold", fontsize=14)
    ax.legend()
    ax.grid(True, alpha=0.3)

    for xi, yi in zip(x, SCALE_DATA["lat_p50"]):
        ax.annotate(f"{yi}µs", (xi, yi), textcoords="offset points",
                    xytext=(0, 12), ha="center", fontsize=9)

    fig.tight_layout()
    path = os.path.join(CHART_DIR, "latency-scaling.png")
    fig.savefig(path, dpi=150, bbox_inches="tight")
    plt.close(fig)
    print(f"  {path}")

# ── Chart 5: Combined throughput overview ──

def chart_throughput_overview():
    fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(14, 5))

    x = SCALE_DATA["entities"]
    x_pos = np.arange(len(x))
    w = 0.35

    # Write throughput
    ax1_twin = ax1
    bars1 = ax1.bar(x_pos - w/2, SCALE_DATA["write_dps"], w,
                     color=C_WRITE, edgecolor="white", label="Single-txn")
    bars2 = ax1.bar(x_pos + w/2, SCALE_DATA["bulk_dps"], w,
                     color="#9b59b6", edgecolor="white", label="Bulk")
    ax1.set_xticks(x_pos)
    ax1.set_xticklabels([f"{n:,}" for n in x])
    ax1.set_xlabel("Entities")
    ax1.set_ylabel("Datoms / second")
    ax1.set_title("Write Throughput", fontweight="bold", fontsize=13)
    ax1.legend()
    ax1.set_ylim(0, max(SCALE_DATA["write_dps"]) * 1.2)

    # Read throughput
    bars3 = ax2.bar(x_pos, SCALE_DATA["read_ops"], w*1.5,
                     color=C_READ, edgecolor="white")
    ax2.set_xticks(x_pos)
    ax2.set_xticklabels([f"{n:,}" for n in x])
    ax2.set_xlabel("Entities")
    ax2.set_ylabel("Operations / second")
    ax2.set_title("Read Throughput", fontweight="bold", fontsize=13)
    ax2.set_ylim(0, max(SCALE_DATA["read_ops"]) * 1.2)
    for bar, val in zip(bars3, SCALE_DATA["read_ops"]):
        ax2.text(bar.get_x() + bar.get_width()/2, bar.get_height() + 10000,
                 f"{val:,.0f}", ha="center", fontsize=9, fontweight="bold")

    fig.suptitle("Kairos Throughput by Database Size",
                 fontsize=15, fontweight="bold", y=1.02)
    fig.tight_layout()
    path = os.path.join(CHART_DIR, "throughput-overview.png")
    fig.savefig(path, dpi=150, bbox_inches="tight")
    plt.close(fig)
    print(f"  {path}")

# ── Generate all ──

if __name__ == "__main__":
    print("Generating performance charts:")
    chart_pattern_latency()
    chart_write_scaling()
    chart_read_scaling()
    chart_latency_scaling()
    chart_throughput_overview()
    print("Done.")
