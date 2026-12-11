# theme_maquis.R -- shared ggplot2 theme, palette, and save helper for the
# Yopougon field-study figures.
#
# Colours and point sizes match the Stata `swift_red`/grstyle scheme defined in
# run.do, so R-rendered figures are visually indistinguishable from the existing
# Stata output. Source this at the top of every fig_*.R script:
#     source(file.path(dirname(sys.frame(1)$ofile), "theme_maquis.R"))
# or simply: source("theme_maquis.R") when run from scripts/r/.
#
# ===========================================================================
# DESIGN SYSTEM (2026-08-03). Read this before editing any figure.
# ===========================================================================
#
# The figures were built one at a time and, taken as a set, encoded the same
# visual channel with different meanings in different figures. This file is now
# the single source of truth. Set sizes, colours and shapes HERE, never inline
# in a fig_*.R script.
#
# THREE DISJOINT COLOUR SCALES. Never mix two of them inside one panel.
#
#   Scale A  randomized arm      Control #56B4E9 / Treatment #D55E00 /
#                                Non-participant #999999
#   Scale B  study phase         Baseline #BBBBBB / Contract #CC79A7 /
#                                Follow-up #E69F00
#   Scale C  everything else     teal #009E73 / black #000000 / yellow #F0E442
#            (series that are neither an arm nor a phase, e.g. prominent vs
#             any poster in Fig 4b, or highlight vs rest in Fig 6)
#
# Baseline is deliberately NEUTRAL GREY. It is a reference period, not a
# result, and rendering it in a saturated hue alongside the two DiD phases
# implied it was one.
#
# A note on blue. An earlier draft of this system proposed #0072B2 for the
# Contract phase. Rejected: #0072B2 is already `col_donor_accent` (Fig 6 focal
# bars, Fig 5b at-scale marker) and Scale A's Control is #56B4E9, so adopting it
# would have put three blues in the paper carrying three different meanings,
# which is the failure this system exists to remove.
#
# REDUNDANT ENCODING IS A RULE, NOT A PREFERENCE. Never separate categories by
# hue alone; every figure must survive greyscale conversion.
#
#   arm     -> hue + marker shape + line type   (see arm_shapes / arm_linetypes)
#   phase   -> hue + position or facet
#   Scale C -> hue + direct end-of-series label
#
# MARKER SHAPES for arms are Control square, Treatment circle, Non-participant
# triangle. An earlier draft assigned Treatment a diamond; rejected because the
# raincloud panels in Figs 2 and 3 already use a diamond to mean "group mean",
# so a diamond arm marker would have put two meanings on one glyph in the same
# panel.
#
# FILLED VS OPEN MARKERS mean exactly one thing across the whole paper:
#
#   filled = the confidence interval excludes zero
#   open   = the confidence interval includes zero
#
# Nothing else may use fill state. Figure 5b previously used an open marker to
# mean "projected rather than observed", colliding with Figure 3b-c's
# inferential meaning; projection is now encoded as a dashed interval line plus
# a direct label.
#
# TYPE SIZE. ggplot's `size` argument for geom_text/annotate is in MILLIMETRES,
# not points: pt = size * 2.845. Use SZ_* below rather than typing numbers, and
# never go under SZ_MIN (7 pt at final print width). Audited 2026-08-03: in-plot
# text then ranged from 5.4 pt to 9.7 pt, and several figures breached the floor.
#
# LEGENDS. Prefer direct end-of-series labels for three or fewer series. Where a
# legend is unavoidable, place it below the panel, horizontal. Never box one
# inside the plot area.
#
# PANEL HEADERS are controlled by DECLARATIVE_PANEL_HEADERS below; build every
# figure with panel_title() so the whole set can be switched at once.

suppressPackageStartupMessages({
  library(ggplot2)
  library(patchwork)
})

# Force English month/day names on date axes (session locale may be de/fr).
invisible(try(Sys.setlocale("LC_TIME", "C"), silent = TRUE))

# --- Palette -----------------------------------------------------------------
# Okabe-Ito colorblind-safe palette (Okabe & Ito 2008). Guaranteed
# distinguishable under deuteranopia, protanopia, and tritanopia.
# Recommended by Nature/Science figure guidelines.
#
# Groups and phases use SEPARATE hue families so there is zero ambiguity
# about what a colour encodes.
okabe_ito <- c(
  sky_blue   = "#56B4E9",
  vermilion  = "#D55E00",
  teal       = "#009E73",
  orange     = "#E69F00",
  purple     = "#CC79A7",
  blue       = "#0072B2",
  yellow     = "#F0E442",
  black      = "#000000"
)

# -- Group colours (arm comparisons) --
col_control        <- unname(okabe_ito["sky_blue"])
col_treatment      <- unname(okabe_ito["vermilion"])
col_nonparticipant <- "#999999"
arm_palette <- c("Control"              = col_control,
                 "No Bushmeat"          = col_treatment,
                 "Treatment"            = col_treatment,
                 "Poster"               = col_control,
                 "Poster+Compensation"  = col_treatment)
group_palette <- c("Control"         = col_control,
                   "Treatment"       = col_treatment,
                   "Non-participant" = col_nonparticipant,
                   "Poster"               = col_control,
                   "Poster+Compensation"  = col_treatment)

# -- SCALE B: phase colours (temporal periods) --
# Baseline changed from teal to neutral grey 2026-08-03. It is the reference
# period, not a result, and a saturated hue put it on equal footing with the two
# DiD phases. Freeing teal also gave Scale C an unambiguous first colour.
col_baseline  <- "#BBBBBB"
col_contract  <- unname(okabe_ito["purple"])
col_followup  <- unname(okabe_ito["orange"])
phase_palette <- c("Baseline"  = col_baseline,
                   "Contract"  = col_contract,
                   "Follow-up" = col_followup)

# -- Display labels: defined ONCE here (naming convention IS 2026-11-02) --
# Accounting periods: pre-contract / contract / post-contract period. Surveys: baseline / endline /
# one-year follow-up survey (renamed from "twelve-month", IS 2026-11-02). Arms: poster / poster + compensation. Units: restaurants (never
# "maquis" on a figure). Figure scripts take display text from these vectors; data keys
# ("Baseline", "Follow-up", "Contract period" in CSVs written by Stata) are matched with
# period_code(), so renaming a Stata value label cannot silently break a filter.
PERIOD_LAB      <- c(`1` = "Pre-contract", `2` = "Contract", `3` = "Post-contract")
PERIOD_LAB_LONG <- c(`1` = "Pre-contract period", `2` = "Contract period", `3` = "Post-contract period")
SURVEY_LAB      <- c(baseline = "Baseline survey", endline = "Endline survey",
                     followup = "One-year follow-up survey")
ARM_LAB         <- c(control = "Poster", treatment = "Poster + compensation")
period_code <- function(x) {
  if (is.numeric(x)) return(as.integer(x))
  k <- tolower(trimws(sub(" period$", "", as.character(x))))
  out <- ifelse(k %in% c("baseline", "pre-contract", "pre-intervention"), 1L,
         ifelse(k %in% c("contract"), 2L,
         ifelse(k %in% c("follow-up", "followup", "post-contract"), 3L, NA_integer_)))
  bad <- unique(x[is.na(out) & !is.na(x)])
  if (length(bad)) stop("period_code(): unknown period label(s): ", paste(bad, collapse = ", "))
  out
}

# -- SCALE C: series that are neither an arm nor a phase --
# Reserved. Never use these in a panel that also encodes arm or phase, and
# always pair them with a direct label so the distinction survives greyscale.
col_seriesC1 <- unname(okabe_ito["teal"])     # e.g. Fig 4b "Prominent"
col_seriesC2 <- unname(okabe_ito["black"])    # e.g. Fig 4b "Any poster"
col_seriesC3 <- unname(okabe_ito["yellow"])   # third only; needs a dark outline
seriesC_palette <- c(col_seriesC1, col_seriesC2, col_seriesC3)

# -- Other --
col_donor_accent <- unname(okabe_ito["blue"])
col_pooled       <- unname(okabe_ito["black"])

# -- SCALE A: redundant channels for arm --
# Hue alone is never sufficient. Any figure separating arms must map shape and
# linetype from these, so the arms remain readable in greyscale.
arm_shapes    <- c(Control = 15, Treatment = 16, `Non-participant` = 17)
arm_shapes_fillable <- c(Control = 22, Treatment = 21, `Non-participant` = 24)
arm_linetypes <- c(Control = "22", Treatment = "solid", `Non-participant` = "12")

# Fill state carries ONE meaning paper-wide: whether the interval excludes zero.
# `excl` is a logical vector.
sig_shape <- function(excl, fillable = FALSE) {
  ifelse(excl, if (fillable) 21 else 16, 21)
}
SIG_FILL <- c(`TRUE` = NA, `FALSE` = "white")

# Legacy IBM palette (retained for reference; do NOT use in new figures).
maquis_pal_ibm <- c(
  blue    = "#648FFF",
  purple  = "#785EF0",
  magenta = "#DC267F",
  orange  = "#FE6100",
  amber   = "#FFB000"
)

# Stata daily dates are integer days since 1960-01-01. Phase dividers:
#   23886 = 2025-05-24 (contract start), 23914 = 2025-06-21 (contract end).
stata_date       <- function(x) as.Date(x, origin = "1960-01-01")
divider_contract <- stata_date(23886)
divider_endcont  <- stata_date(23914)

# --- Theme -------------------------------------------------------------------
# Sizes raised 2026-07-30 (IS: "overall font too small", repeated across figures).
# Was base_size 8 with every element at 8pt and the title at 10pt, which mirrored
# grstyle in run.do. At 600 dpi on a 6.5in double-column canvas that renders small
# once a figure carries three or more panels, and several scripts then overrode it
# DOWNWARD to 6.5-7pt, which is where the complaint really came from. Those local
# overrides were removed at the same time; set sizes here, not per script.
#
# NOTE: raising type on a fixed canvas costs panel room. Journal column widths are
# fixed at 3.5/6.5in, so where a layout got tight the fix is a taller canvas via
# save_fig(height = ), not a smaller font. Every figure was re-rendered and looked
# at after this change, following the 2026-07-28 lesson that reflowing a canvas
# introduced two real defects that dimension checks did not catch.
# --- Size ladder -------------------------------------------------------------
# ggplot's geom_text/annotate `size` is in millimetres; element_text(size=) is in
# points. The two are NOT interchangeable, which is how in-plot text drifted to
# 5.4 pt while the theme claimed 9 pt. Convert explicitly.
pt_to_size <- function(pt) pt / 2.845          # points -> ggplot mm
size_to_pt <- function(size) size * 2.845      # ggplot mm -> points

PT_HEADER  <- 9      # panel header, bold (10.5 when headers are short; see below)
PT_AXIS    <- 9      # axis titles
PT_TICK    <- 9      # tick labels
PT_ANNOT   <- 8      # in-plot annotations
PT_MIN     <- 7      # hard floor at final print width. Nothing may go under.

SZ_LABEL <- pt_to_size(PT_ANNOT)   # 2.81, direct series labels and annotations
SZ_ANNOT <- pt_to_size(PT_ANNOT)   # 2.81
SZ_MIN   <- pt_to_size(PT_MIN)     # 2.46, floor

# --- Panel headers -----------------------------------------------------------
# TRUE  : interpretive headers stating the finding ("a  Sales fall in both arms")
# FALSE : short descriptive headers ("a  Wild meat sales"), the Nature/Science
#         convention, with the finding moved into the bold caption lead.
#
# Flip this one constant to switch the whole set. Build every figure by calling
# panel_title() with BOTH forms so the switch is lossless.
#
# Note the interaction with type size: an interpretive header wraps to three
# lines at 6.5 in across three panels, so it is set at 9 pt. A short header fits
# on one line and is set at 10.5 pt.
DECLARATIVE_PANEL_HEADERS <- FALSE

panel_title <- function(letter, short, declarative = NULL) {
  txt <- if (DECLARATIVE_PANEL_HEADERS && !is.null(declarative)) declarative else short
  paste0(letter, "  ", txt)
}

header_pt <- function() if (DECLARATIVE_PANEL_HEADERS) 9 else 10.5

# --- Number formatting -------------------------------------------------------
# One convention paper-wide. Typographic minus (U+2212), never a hyphen.
# `%` for levels and `pp` for differences. Intervals in square brackets, with
# "95% CI" stated once in the caption rather than repeated in every annotation.
MINUS <- "−"

fmt_num <- function(x, digits = 0, plus = FALSE) {
  s <- formatC(abs(x), format = "f", digits = digits, big.mark = "")
  ifelse(x < 0, paste0(MINUS, s), if (plus) paste0("+", s) else s)
}
fmt_ci <- function(est, lo, hi, digits = 1, unit = "", plus = FALSE) {
  sprintf("%s%s [%s, %s]", fmt_num(est, digits, plus),
          if (nzchar(unit)) paste0(" ", unit) else "",
          fmt_num(lo, digits), fmt_num(hi, digits))
}
fmt_delta <- function(est, lo, hi, digits = 1, unit = "") {
  paste0("Δ = ", fmt_ci(est, lo, hi, digits, unit, plus = FALSE))
}
fmt_pct <- function(x, digits = 0) paste0(fmt_num(x, digits), "%")
fmt_pp  <- function(x, digits = 0) paste0(fmt_num(x, digits), " pp")

# The CFA is pegged at a fixed parity, so EUR is a pure rescale and needs no
# date or rate lookup. General-interest readers have no intuition for CFA
# magnitudes, so monetary outcomes are reported in EUR throughout. CFA
# survives only where the manuscript states the contract terms as offered
# (the weekly payment, the poster payment and the WTA price ladder), so
# the design stays replicable in the currency vendors were paid in.
CFA_PER_EUR <- 655.957
cfa_to_eur  <- function(cfa) cfa / CFA_PER_EUR
eur_lab     <- function(eur, digits = 0) paste0("€", fmt_num(eur, digits))

theme_maquis <- function(base_size = 10, base_family = "sans") {
  theme_minimal(base_size = base_size, base_family = base_family) +
    theme(
      plot.title       = element_text(size = header_pt(), face = "bold",
                                      hjust = 0, lineheight = 1.15,
                                      margin = margin(b = 6)),
      plot.subtitle    = element_text(size = 9),
      axis.title       = element_text(size = PT_AXIS),
      axis.text        = element_text(size = PT_TICK, colour = "black"),
      legend.title     = element_text(size = PT_AXIS),
      legend.text      = element_text(size = PT_AXIS),
      legend.position  = "bottom",
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(linewidth = 0.25, colour = "grey90"),
      panel.spacing    = unit(0.9, "lines"),
      plot.background  = element_rect(fill = "white", colour = NA),
      panel.background = element_rect(fill = "white", colour = NA)
    )
}

# --- Shared raincloud helper -------------------------------------------------
# Right-side half-violin density polygon anchored at x = p. Used by
# fig_treatment_effects.R and fig_ate.R so the two figures share one visual
# language (half-violin + per-maquis dots + diamond mean + CI + Δ bracket).
# `v` is the vector of per-maquis phase means (the plotted unit of observation).
half_violin <- function(v, p, wscale = 0.30) {
  v <- v[is.finite(v)]
  if (length(v) < 3 || diff(range(v)) == 0)
    return(data.frame(x = numeric(0), y = numeric(0)))
  den <- density(v, from = min(v), to = max(v), n = 128)
  data.frame(x = c(p, p + (den$y / max(den$y)) * wscale, p),
             y = c(den$x[1], den$x, den$x[length(den$x)]))
}

# --- Paths -------------------------------------------------------------------
# Locate the analysis/ root by walking up from `start` until run.do is found.
# Mirrors run.do's c(filename) auto-detect so figure scripts are cwd-independent.
maquis_analysis_root <- function(start = getwd()) {
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  for (i in 1:8) {
    if (file.exists(file.path(d, "run.do"))) return(d)
    parent <- dirname(d)
    if (parent == d) break
    d <- parent
  }
  stop("Could not locate analysis root (run.do) walking up from: ", start)
}

# --- Save helper -------------------------------------------------------------
# Enforces project figure conventions: 600 DPI PNG, fig_ prefix, single (3.5in)
# or double (6.5in) column width. Writes to <analysis>/results/figures.
# (Docstring said 300 until 2026-08-03; the call has been 600 since 2026-07-28.)
# PNG only. No PDF: the manuscript injection tool derives column width from
# px/dpi, and the project convention is to delete stale figure PDFs on sight.
save_fig <- function(plot, stem,
                     width = c("single", "double"),
                     height = 3.2,
                     dir = NULL) {
  width <- match.arg(width)
  w_in  <- if (width == "single") 3.5 else 6.5
  if (!grepl("^fig_", stem)) stem <- paste0("fig_", stem)
  if (is.null(dir)) dir <- file.path(maquis_analysis_root(), "results", "figures")
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  path <- file.path(dir, paste0(stem, ".png"))
  # 600 dpi (print/line-art standard). Layout widths stay 3.5 in single column
  # and 6.5 in double column; pixel width follows from the dpi, so a double
  # column figure is 3900 px. The manuscript injection tool derives column
  # width from px / dpi, so both must stay on the convention.
  ggsave(path, plot = plot, width = w_in, height = height,
         units = "in", dpi = 600, bg = "white")
  message("wrote ", path)
  invisible(path)
}

# Read one estimate CSV exported by the Stata analysis scripts (see README).
read_estimates <- function(name, root = maquis_analysis_root()) {
  path <- file.path(root, "results", "estimates", name)
  if (!file.exists(path)) stop("estimate file not found: ", path,
                               "\nRun the Stata pipeline (run.do) first.")
  read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
}
