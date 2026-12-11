"""fig_study_design.py -- main-text Figure 5: study design and implementation timeline.
Moved 2026-11-02 from presentations/generate_presentation_figures.py (flowchart part) into the replication
package; display labels follow the naming convention (baseline / endline / one-year follow-up survey, renamed from "twelve-month" 2026-11-02;
pre-contract / contract / post-contract period; restaurants). The baseline count is read from
results/estimates/sample_waterfall_counts.csv (2026-12-01; was hard-coded 427 = consented incl. 11 recruited sellers
never interviewed, now 416 interviewed as in the text and Figure S12). Other amounts (n = 2,131 donors, EUR 53 poster,
EUR 76 = 50,000 CFA per week, 6 new contracts) are design facts, not estimates. The number of current sellers
who completed the price list (58) is read from results/estimates/wta_participation.csv (2026-12-10; was hard-coded 57).
Output: results/figures/fig_study_design.png (600 dpi).
"""
import csv
from pathlib import Path
ROOT = Path(__file__).resolve().parents[1]
OUT = str(ROOT / "results" / "figures" / "fig_study_design.png")
with open(ROOT / "results" / "estimates" / "sample_waterfall_counts.csv", encoding="utf-8") as f:
    N_BASE = [int(round(float(r["value"]))) for r in csv.DictReader(f)
              if r["metric"] == "baseline interviewed" and r["group"] == "all"]
assert len(N_BASE) == 1, N_BASE
N_BASE = N_BASE[0]
# Current sellers who completed the price list (2026-12-10; was hard-coded 57, text and SI say 58):
# participants + non-participants at the first price-list row, from 02_analysis_wta_participation.do.
with open(ROOT / "results" / "estimates" / "wta_participation.csv", encoding="utf-8") as f:
    N_MPL = sum(int(r["n"]) for r in csv.DictReader(f) if r["analysis"] == "accept_10000")
assert N_MPL == 58, N_MPL

import matplotlib.pyplot as plt
import matplotlib.patches as mpatches
from matplotlib.patches import FancyBboxPatch
import matplotlib.image as mpimg
from matplotlib.offsetbox import OffsetImage, AnnotationBbox
import numpy as np
import os

# ── Color scheme (Okabe-Ito colorblind-safe, matching paper figures) ──
# Group colors
COL_CONTROL   = "#56B4E9"   # sky blue
COL_TREATMENT = "#D55E00"   # vermilion
COL_NEUTRAL   = "#999999"   # grey

# Derived fills (lighter tints for box backgrounds).
#
# REALIGNED 2026-08-03. These were a teal / purple / pastel set unrelated to
# anything else in the paper, which made this the only figure a reader could not
# decode from the conventions established in Figures 2-5. Arm-bearing nodes now
# use Scale A (control sky blue, treatment vermilion) and everything else is
# neutral grey, so the timeline reads without a legend once the reader has seen
# any other figure. See analysis/scripts/r/theme_maquis.R for the scales.
TEAL_DARK = "#333333"       # dark neutral for text, arrows, borders
TEAL_LIGHT = "#F2F2F2"      # very light neutral fill (survey stages)
TEAL_MED = "#E4E4E4"        # medium neutral fill
TEAL_STRONG = "#D2D2D2"     # stronger neutral fill
ORANGE = COL_TREATMENT      # treatment accent (vermilion)
ORANGE_LIGHT = "#FBE6DA"    # light vermilion tint
BLUE_LIGHT = "#DDEFFB"      # light sky-blue tint
BLUE_MED = COL_CONTROL      # control accent (sky blue)
GRAY = "#767676"            # timeline text
WHITE = "#FFFFFF"
TEXT_DARK = "#333333"
MONEY_GREEN = "#009E73"      # Okabe-Ito teal (Scale C, contract payments)
MONEY_GREEN_DARK = "#00755A"


# =====================================================================
# FIGURE 1: RESEARCH DESIGN FLOWCHART
# =====================================================================

def draw_rounded_box(ax, x, y, w, h, text, facecolor, edgecolor=TEAL_DARK,
                     fontsize=13.75, fontweight='normal', linewidth=1.5,
                     text_color=TEXT_DARK):
    """Draw a rounded rectangle with centered text."""
    box = FancyBboxPatch(
        (x - w/2, y - h/2), w, h,
        boxstyle="round,pad=0.08",
        facecolor=facecolor,
        edgecolor=edgecolor,
        linewidth=linewidth,
        zorder=2
    )
    ax.add_patch(box)
    ax.text(x, y, text, ha='center', va='center',
            fontsize=fontsize, fontweight=fontweight,
            color=text_color, zorder=3)


def draw_arrow(ax, x1, y1, x2, y2, label=None, label_side='left'):
    """Draw an arrow with optional label."""
    ax.annotate('', xy=(x2, y2), xytext=(x1, y1),
                arrowprops=dict(arrowstyle='->', color=TEAL_DARK,
                                lw=1.8, connectionstyle='arc3,rad=0'))
    if label:
        mid_x = (x1 + x2) / 2
        mid_y = (y1 + y2) / 2
        offset = -0.4 if label_side == 'left' else 0.4
        ax.text(mid_x + offset, mid_y, label, ha='center', va='center',
                fontsize=11.25, style='italic', color=GRAY)


fig, ax = plt.subplots(1, 1, figsize=(10, 12))
ax.set_xlim(-7.0, 11.8)
ax.set_ylim(-14.5, 1.0)
ax.set_aspect('equal')
ax.axis('off')

pad = 0.08
bw, bh = 4.0, 0.95

# ── Row 1: Baseline Survey (N=427 only; sample details on slide 11) ──
draw_rounded_box(ax, 0, 0, bw + 0.7, bh,
                 f"Baseline survey\nN = {N_BASE} restaurants",
                 facecolor=TEAL_LIGHT, fontsize=13.75, fontweight='bold')

# ── Row 2: Screening ──
draw_rounded_box(ax, 0, -1.8, bw, bh,
                 # 2026-08-13: "Bushmeat" -> "Wild meat". The manuscript uses "wild meat"
                 # 138 times against 7 "bushmeat" after Esther's reframe, and this is a
                 # main-text figure, so the old term was the only place a reader met it.
                 "Wild meat sellers\nidentified",
                 facecolor=TEAL_MED, fontsize=13.75)

# ── Side branch: Prolific Donor Study ──
PURPLE_LIGHT = "#EDEDED"
PURPLE_MED = "#8C8C8C"

draw_rounded_box(ax, -4.5, -2.7, 3.6, 1.5,
                 "Donor study\n(Prolific, n=2,131)\nacross Europe",
                 facecolor=PURPLE_LIGHT, edgecolor=PURPLE_MED,
                 fontsize=11.25, fontweight='bold', linewidth=1.5)

# Dashed connector: start at box visual right edge (-4.5 + 3.6/2 + 0.08 = -2.62)
ax.plot([-1.2, -2.62], [-2.7, -2.7],
        color=PURPLE_MED, linewidth=1.2, linestyle='--', alpha=0.7, zorder=3)
ax.text(-4.5, -3.72, "Apr 2025",
        ha='center', va='center', fontsize=10.62, fontweight='bold',
        color=PURPLE_MED)

# ── Row 3: Workshop & Randomization ──
draw_rounded_box(ax, 0, -3.6, bw + 0.9, bh,
                 "Accounting workshops,\ncontracts offered",
                 facecolor=TEAL_STRONG, fontsize=13.75, fontweight='bold')

# ── Row 4: Treatment and Control (payments integrated into boxes) ──
tc_w, tc_h = 4.9, 1.6

# Control box — title bold, payment details normal
box_ctrl = FancyBboxPatch(
    (-2.8 - tc_w/2, -5.5 - tc_h/2), tc_w, tc_h,
    boxstyle="round,pad=0.08", facecolor=BLUE_LIGHT,
    edgecolor=BLUE_MED, linewidth=2, zorder=2)
ax.add_patch(box_ctrl)
ax.text(-2.8, -5.3, "Poster", ha='center', va='center',
        fontsize=11.5, fontweight='bold', color=TEXT_DARK, zorder=3)
ax.text(-2.8, -5.75, "Poster EUR 53", ha='center', va='center',
        fontsize=11.5, fontweight='normal', color=TEXT_DARK, zorder=3)

# Treatment box — title bold, payment details normal
box_treat = FancyBboxPatch(
    (2.8 - tc_w/2, -5.5 - tc_h/2), tc_w, tc_h,
    boxstyle="round,pad=0.08", facecolor=ORANGE_LIGHT,
    edgecolor=ORANGE, linewidth=2, zorder=2)
ax.add_patch(box_treat)
ax.text(2.8, -5.1, "Poster + compensation", ha='center', va='center',
        fontsize=11.5, fontweight='bold', color=TEXT_DARK, zorder=3)
ax.text(2.8, -5.55, "Compensation EUR 76/week", ha='center', va='center',
        fontsize=11.5, fontweight='normal', color=TEXT_DARK, zorder=3)
ax.text(2.8, -5.95, "Poster EUR 53", ha='center', va='center',
        fontsize=11.5, fontweight='normal', color=TEXT_DARK, zorder=3)

# ── Downstream surveys: Endline (Jul 2025) + 2026 Follow-up (WTA) ──
GOLD_EDGE = "#C8901E"
sw, sh = 7.2, 1.4          # endline box width / height (widened+taller 2026-09-14 for text breathing room)
fu_h = 1.5                 # 2026 follow-up box height (taller 2026-09-14)
endline_y = -9.2
fu_y = -12.2

# Direct arrows from T/C boxes to Endline Survey (no merge point)
ax.annotate('', xy=(-1.5, endline_y + sh/2 + pad), xytext=(-2.8, -5.5 - tc_h/2 - pad),
            arrowprops=dict(arrowstyle='->', color=TEAL_DARK, lw=1.5))
ax.annotate('', xy=(1.5, endline_y + sh/2 + pad), xytext=(2.8, -5.5 - tc_h/2 - pad),
            arrowprops=dict(arrowstyle='->', color=TEAL_DARK, lw=1.5))

# Endline survey box
draw_rounded_box(ax, 0, endline_y, sw, sh,
                 "Endline survey\nSelf-reported sales + attitudes\n(both arms & non-participants)",
                 facecolor=TEAL_MED, fontsize=11.88, fontweight='bold')

# Gap arrow marking the ~10-month break, then the 2026 follow-up box
gap_top = endline_y - sh/2 - pad
gap_bot = fu_y + fu_h/2 + pad
gap_mid = (gap_top + gap_bot) / 2
ax.annotate('', xy=(0, gap_mid + 0.12), xytext=(0, gap_top),
            arrowprops=dict(arrowstyle='-', color=TEAL_DARK, lw=1.8))
ax.annotate('', xy=(0, gap_bot), xytext=(0, gap_mid - 0.12),
            arrowprops=dict(arrowstyle='->', color=TEAL_DARK, lw=1.8))
ax.plot([-0.12, 0.04], [gap_mid - 0.04, gap_mid + 0.10], color=TEAL_DARK, lw=1.2)
ax.plot([-0.04, 0.12], [gap_mid - 0.10, gap_mid + 0.04], color=TEAL_DARK, lw=1.2)
ax.text(0.30, gap_mid, "≈ 10 months later", ha='left', va='center',
        fontsize=10, style='italic', color=GRAY)

# 2026 follow-up survey box (WTA elicitation, distinct gold accent)
draw_rounded_box(ax, 0, fu_y, sw, fu_h,
                 f"One-year follow-up survey\nWTA elicitation (MPL) → demand curve\n{N_MPL} current sellers; 6 new contracts",
                 facecolor=ORANGE_LIGHT, edgecolor=GOLD_EDGE,
                 fontsize=11.88, fontweight='bold', linewidth=2)

# ── Main arrows (clearance from box edges) ──
ax.annotate('', xy=(0, -1.8 + bh/2 + pad), xytext=(0, -bh/2 - pad),
            arrowprops=dict(arrowstyle='->', color=TEAL_DARK, lw=1.8))
ax.annotate('', xy=(0, -3.6 + bh/2 + pad), xytext=(0, -1.8 - bh/2 - pad),
            arrowprops=dict(arrowstyle='->', color=TEAL_DARK, lw=1.8))

# Branching arrows to T/C boxes (targets at box centers)
ax.annotate('', xy=(-2.8, -5.5 + tc_h/2 + pad), xytext=(-0.8, -3.6 - bh/2 - pad),
            arrowprops=dict(arrowstyle='->', color=TEAL_DARK, lw=1.5))
ax.annotate('', xy=(2.8, -5.5 + tc_h/2 + pad), xytext=(0.8, -3.6 - bh/2 - pad),
            arrowprops=dict(arrowstyle='->', color=TEAL_DARK, lw=1.5))

# Randomization label — between the diverging arrows, no bbox
ax.text(0, -4.4, "coin flip",
        ha='center', va='center', fontsize=11.25, style='italic', color=GRAY,
        zorder=4)

# ── Timeline (right side, clean vertical line with markers) ──
tl_x = 5.8  # x position of timeline

# Vertical timeline line
ax.plot([tl_x, tl_x], [0.3, -12.2], color=GRAY, linewidth=1.5,
        linestyle='-', alpha=0.4, zorder=1)

# Timeline markers and labels
timeline_events = [
    (0, "Feb 2025", "Baseline survey"),
    (-1.8, "Mar-Apr 2025", "Screening"),
    (-3.6, "Apr-May 2025", "Workshop &\nrandomization"),
    (-5.5, "May-Jul 2025", "Accounting data: pre-contract,\ncontract and post-contract\nperiods (2 + 4 + 2 weeks)"),
]

for y_pos, date, desc in timeline_events:
    # Dot
    ax.plot(tl_x, y_pos, 'o', color=TEAL_DARK, markersize=8, zorder=3)
    # Connecting line to flow — start past the rightmost box at this y-level
    # Bottom row (y=-5.5): Treatment box right edge is at 3.0 + 4.9/2 + pad = 5.53
    line_start_x = 5.6 if y_pos <= -5.0 else 2.65
    ax.plot([line_start_x, tl_x - 0.15], [y_pos, y_pos],
            color=GRAY, linewidth=0.8, linestyle=':', alpha=0.5)
    # Date (bold)
    ax.text(tl_x + 0.3, y_pos + 0.2, date,
            fontsize=11.88, fontweight='bold', color=TEXT_DARK, va='bottom')
    # Description
    ax.text(tl_x + 0.3, y_pos - 0.15, desc,
            fontsize=10.62, color=GRAY, va='top')

# Downstream survey markers (endline + 2026 follow-up)
for y_pos, date, desc in [(-9.2, "Jul 2025", "Endline survey"),
                          (-12.2, "May 2026", "One-year follow-up survey\n(WTA, demand curve)")]:
    ax.plot(tl_x, y_pos, 'o', color=TEAL_DARK, markersize=8, zorder=3)
    # Start dotted line past box visual right edge (sw/2 + pad = 3.68)
    ax.plot([3.75, tl_x - 0.15], [y_pos, y_pos],
            color=GRAY, linewidth=0.8, linestyle=':', alpha=0.5, zorder=3)
    ax.text(tl_x + 0.3, y_pos + 0.2, date,
            fontsize=11.88, fontweight='bold', color=TEXT_DARK, va='bottom')
    ax.text(tl_x + 0.3, y_pos - 0.15, desc,
            fontsize=10.62, color=GRAY, va='top')

# Timeline break marking the ~10-month gap between endline and follow-up
br_y = -10.75
ax.plot([tl_x - 0.12, tl_x + 0.04], [br_y - 0.05, br_y + 0.13],
        color=GRAY, lw=1.2, alpha=0.7)
ax.plot([tl_x - 0.04, tl_x + 0.12], [br_y - 0.13, br_y + 0.05],
        color=GRAY, lw=1.2, alpha=0.7)

# ── Data collection phases (right of timeline) ──
# REMOVED 2026-08-12 (IS comment 95): the orange "Contract (4 weeks)" and blue
# "Follow-up (2 weeks)" brace annotations on the right of the timeline. The
# phase durations are already stated in the timeline entries and in the caption,
# so the braces added a second, competing reading of the same structure.

# ── Title removed — provided by the slide itself ──

# ── Footer note ──
# Footer removed 2026-09-14: pre-registration and IRB info is in the Methods text

plt.tight_layout()
plt.savefig(OUT,
            dpi=600, bbox_inches='tight', facecolor='white', pad_inches=0.3)
# PDF export removed 2026-10-28 (PNG-only figure rule)
print("Saved:", OUT)
plt.close()
