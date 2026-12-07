# ============================================================
# dAsraDB_modern.R — GST INSIGHTS (Modern Editorial & Bento UI)
# Standalone redesigned UI built on bslib + Bootstrap 5.
# Original file dAsraDB.R remains untouched.
# ============================================================

# ============================================================
# app.R — GST INSIGHTS: Tracking India’s enterprises through GST data
# ============================================================

# ---- Libraries ----
library(shiny)
library(shinyWidgets)
library(dplyr)
library(ggplot2)
library(plotly)
library(readr)
library(stringr)
library(tidyr)
library(RColorBrewer)
library(DT)
library(zoo)
library(purrr)
library(scales)
library(lubridate)
library(sf)
library(leaflet)
library(htmltools)
library(patchwork)
library(geofacet)
library(bslib)
library(tidyRSS)
library(ggiraph)
library(rmapshaper)

# ---- Council Tracker Module Sources ----
# (Assumes these files exist in your R/ folder)
tryCatch({
  source("R/council_data.R")
  source("R/council_module.R")
  council_data <- read_council_data("data")
}, error = function(e) {
  # Fallback if module files are missing
  council_data <<- NULL
  councilTrackerUI <<- function(...) div(class = "p-3", "Council module files not found.")
  councilTrackerServer <<- function(...) {}
})

# -------------------------
# Brand colors
# -------------------------
brand_colors <- list(
  primary = "#2C3E50",
  secondary = "#3498DB",
  success = "#27AE60",
  warning = "#E67E22",
  info = "#16A085",
  light = "#ECF0F1",
  dark = "#34495E",
  white = "#FFFFFF"
)



# =====================================================================
# World-Class Editorial & Bento UI Design System (Bootstrap 5 + bslib)
# =====================================================================
`%||%` <- function(x, y) if (is.null(x) || (length(x) == 1 && is.na(x))) y else x

modern_theme <- bslib::bs_theme(
  version = 5,
  bg = "#F8FAFC",
  fg = "#0F172A",
  primary = "#0F766E",
  secondary = "#1D4ED8",
  info = "#0284C7",
  success = "#059669",
  warning = "#D97706",
  danger = "#DC2626",
  base_font = "Plus Jakarta Sans, Inter, -apple-system, BlinkMacSystemFont, 'Segoe UI', sans-serif",
  heading_font = "Fraunces, Georgia, serif",
  "border-radius" = "0.75rem",
  "card-border-radius" = "0.9rem",
  "card-border-color" = "#E2E8F0",
  "navbar-dark-color" = "rgba(255,255,255,0.84)",
  "navbar-dark-hover-color" = "#FFFFFF",
  "navbar-dark-active-color" = "#FFFFFF"
)

modern_css <- "
@import url('https://fonts.googleapis.com/css2?family=Fraunces:opsz,wght@9..144,600;9..144,700&family=Plus+Jakarta+Sans:wght@400;500;600;700&display=swap');

:root {
  --ink: #0F172A;
  --muted: #64748B;
  --surface: #FFFFFF;
  --canvas: #F8FAFC;
  --line: #E2E8F0;
  --navy: #0B2545;
  --teal: #0F766E;
  --saffron: #F4A024;
  --num-font: 'Plus Jakarta Sans', 'Inter', sans-serif;
}

body {
  background-color: var(--canvas);
  color: var(--ink);
  font-family: var(--num-font);
  -webkit-font-smoothing: antialiased;
}

/* Smooth centered reading container inside full-width fluid page */
.page-shell {
  max-width: 1400px;
  margin: 0 auto;
  padding: 20px 24px 48px 24px;
}

/* Top Navbar Polish */
.navbar {
  background: linear-gradient(90deg, #091E3A 0%, #0B2545 65%, #0D3549 100%) !important;
  border-bottom: 3px solid var(--saffron);
  box-shadow: 0 4px 18px rgba(11, 37, 69, 0.14);
  padding-top: 0.55rem !important;
  padding-bottom: 0.55rem !important;
}
.navbar .navbar-brand {
  display: inline-flex;
  align-items: center;
  gap: 10px;
  font-family: var(--num-font) !important;
  font-weight: 700;
  font-size: 1.05rem;
  color: #FFFFFF !important;
  padding: 0.25rem 0;
}
.navbar .nav-link {
  font-weight: 500;
  font-size: 0.90rem;
  padding: 0.5rem 0.85rem !important;
  border-radius: 8px;
  transition: background-color .15s ease, color .15s ease;
}
.navbar .nav-link:hover {
  background: rgba(255,255,255,0.10);
}
.navbar .nav-link.active {
  background: rgba(15, 118, 110, 0.38) !important;
  color: #FFFFFF !important;
  font-weight: 600;
  box-shadow: inset 0 -2px 0 var(--saffron);
}

/* Section pill switcher */
.hub-pills > .nav-pills {
  background: #FFFFFF;
  border: 1px solid var(--line);
  border-radius: 12px;
  padding: 6px;
  display: inline-flex;
  flex-wrap: wrap;
  gap: 6px;
  margin-bottom: 20px;
  box-shadow: 0 1px 2px rgba(15,23,42,0.03);
}
.hub-pills > .nav-pills .nav-link {
  color: #475569;
  font-weight: 600;
  font-size: 0.90rem;
  border-radius: 8px;
  padding: 8px 16px;
}
.hub-pills > .nav-pills .nav-link.active {
  background-color: var(--navy);
  color: #FFFFFF;
}

/* Hero Banner */
.hero-editorial {
  background: linear-gradient(125deg, #0B2545 0%, #10325A 55%, #0F5E5E 100%);
  color: #FFFFFF;
  border-radius: 18px;
  padding: 32px 34px;
  margin-bottom: 22px;
  position: relative;
  overflow: hidden;
  box-shadow: 0 14px 30px rgba(11, 37, 69, 0.14);
}
.hero-editorial::after {
  content: '';
  position: absolute;
  right: -70px;
  top: -70px;
  width: 280px;
  height: 280px;
  border-radius: 50%;
  background: radial-gradient(circle, rgba(244,160,36,0.22) 0%, rgba(244,160,36,0) 70%);
  pointer-events: none;
}
.hero-eyebrow {
  display: inline-flex;
  align-items: center;
  gap: 8px;
  font-size: 11.5px;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 1.2px;
  color: #FCD34D;
  background: rgba(255,255,255,0.08);
  padding: 5px 12px;
  border-radius: 999px;
  margin-bottom: 12px;
}
.hero-editorial h1 {
  font-family: 'Fraunces', Georgia, serif;
  font-size: clamp(1.7rem, 2.5vw, 2.35rem);
  font-weight: 700;
  line-height: 1.18;
  margin: 0 0 10px 0;
  color: #FFFFFF;
}
.hero-editorial p {
  font-size: 1rem;
  color: #DCE6F2;
  max-width: 760px;
  margin: 0 0 18px 0;
  line-height: 1.55;
}
.hero-actions {
  display: flex;
  flex-wrap: wrap;
  gap: 10px;
}
.hero-chip-btn {
  background: rgba(255,255,255,0.12);
  border: 1px solid rgba(255,255,255,0.24);
  color: #FFFFFF !important;
  font-weight: 600;
  font-size: 0.86rem;
  padding: 8px 15px;
  border-radius: 999px;
  transition: all .15s ease;
}
.hero-chip-btn:hover {
  background: #F4A024;
  border-color: #F4A024;
  color: #0B2545 !important;
  transform: translateY(-1px);
}
.hero-chip-primary {
  background: #F4A024;
  border-color: #F4A024;
  color: #0B2545 !important;
}
.hero-chip-primary:hover {
  background: #FBBF24;
  color: #0B2545 !important;
}

/* System cumulative stats strip */
.scale-strip {
  background: #FFFFFF;
  border: 1px solid var(--line);
  border-radius: 14px;
  padding: 18px 22px;
  margin-bottom: 22px;
  box-shadow: 0 1px 2px rgba(15,23,42,0.03);
}
.scale-grid {
  display: grid;
  grid-template-columns: repeat(4, 1fr);
  gap: 16px;
}
.scale-item {
  display: flex;
  align-items: center;
  gap: 14px;
  padding-right: 12px;
  border-right: 1px solid #F1F5F9;
}
.scale-item:last-child { border-right: none; }
.scale-ico {
  width: 46px;
  height: 46px;
  border-radius: 12px;
  display: flex;
  align-items: center;
  justify-content: center;
  font-size: 18px;
  flex-shrink: 0;
}
.scale-val {
  font-size: 1.3rem;
  font-weight: 700;
  color: var(--ink);
  font-variant-numeric: tabular-nums;
  line-height: 1.15;
}
.scale-lbl {
  font-size: 0.80rem;
  color: var(--muted);
  font-weight: 500;
  margin-top: 2px;
}
@media (max-width: 992px) { .scale-grid { grid-template-columns: repeat(2, 1fr); } .scale-item { border-right: none; } }
@media (max-width: 576px) { .scale-grid { grid-template-columns: 1fr; } }

/* Clickable Headline KPI Bento Cards */
.kpi-bento-row {
  display: grid;
  grid-template-columns: repeat(5, minmax(0, 1fr));
  gap: 14px;
  margin-bottom: 24px;
}
@media (max-width: 1200px) { .kpi-bento-row { grid-template-columns: repeat(3, minmax(0, 1fr)); } }
@media (max-width: 768px)  { .kpi-bento-row { grid-template-columns: repeat(2, minmax(0, 1fr)); } }
@media (max-width: 480px)  { .kpi-bento-row { grid-template-columns: 1fr; } }

.home-kpi-link {
  text-decoration: none !important;
  color: inherit !important;
  display: block;
}
.kpi-bento-card {
  background: #FFFFFF;
  border: 1px solid var(--line);
  border-top: 4px solid var(--accent, #0F766E);
  border-radius: 14px;
  padding: 16px 18px;
  height: 100%;
  transition: transform .16s ease, box-shadow .16s ease, border-color .16s ease;
  box-shadow: 0 1px 3px rgba(15,23,42,0.04);
}
.home-kpi-link:hover .kpi-bento-card {
  transform: translateY(-3px);
  box-shadow: 0 12px 24px rgba(15,23,42,0.08);
  border-color: var(--accent, #0F766E);
}
.kpi-bento-head {
  display: flex;
  align-items: center;
  justify-content: space-between;
  margin-bottom: 10px;
}
.kpi-bento-tag {
  font-size: 0.74rem;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.7px;
  color: var(--muted);
}
.kpi-bento-ico {
  width: 32px;
  height: 32px;
  border-radius: 8px;
  display: flex;
  align-items: center;
  justify-content: center;
  background: #F1F5F9;
  color: var(--accent, #0F766E);
  font-size: 14px;
}
.kpi-bento-val {
  font-size: 1.45rem;
  font-weight: 700;
  color: var(--ink);
  font-variant-numeric: tabular-nums;
  line-height: 1.2;
}
.kpi-bento-sub {
  font-size: 0.78rem;
  color: var(--muted);
  margin-top: 4px;
  line-height: 1.35;
}

/* Bento KPI (replaces AdminLTE valueBox cleanly everywhere) */
.bento-kpi {
  background: #FFFFFF;
  border: 1px solid var(--line);
  border-left: 4px solid var(--bento-border, #0F766E);
  border-radius: 12px;
  padding: 14px 16px;
  height: 100%;
  box-shadow: 0 1px 2px rgba(15,23,42,0.03);
  margin-bottom: 12px;
}
.bento-kpi-top {
  display: flex;
  align-items: flex-start;
  justify-content: space-between;
  gap: 10px;
  margin-bottom: 6px;
}
.bento-kpi-sub {
  font-size: 0.80rem;
  font-weight: 600;
  color: #475569;
  line-height: 1.35;
}
.bento-kpi-ico {
  width: 34px;
  height: 34px;
  border-radius: 9px;
  background: var(--bento-bg, #F0FDFA);
  color: var(--bento-fg, #0F766E);
  display: flex;
  align-items: center;
  justify-content: center;
  font-size: 15px;
  flex-shrink: 0;
}
.bento-kpi-val {
  font-size: 1.42rem;
  font-weight: 700;
  color: var(--ink);
  font-variant-numeric: tabular-nums;
  line-height: 1.2;
}
.vb-slot .bento-col {
  width: 100% !important;
  max-width: 100% !important;
  flex: 0 0 100% !important;
  padding-left: 0 !important;
  padding-right: 0 !important;
}

/* Question-led Hub Cards */
.qhub-grid {
  display: grid;
  grid-template-columns: repeat(3, minmax(0, 1fr));
  gap: 16px;
  margin-bottom: 24px;
}
@media (max-width: 992px) { .qhub-grid { grid-template-columns: repeat(2, minmax(0, 1fr)); } }
@media (max-width: 600px) { .qhub-grid { grid-template-columns: 1fr; } }

.qhub-card {
  background: #FFFFFF;
  border: 1px solid var(--line);
  border-radius: 14px;
  padding: 20px 22px;
  display: flex;
  flex-direction: column;
  justify-content: space-between;
  transition: transform .16s ease, box-shadow .16s ease, border-color .16s ease;
  box-shadow: 0 1px 2px rgba(15,23,42,0.03);
}
.qhub-card:hover {
  transform: translateY(-3px);
  box-shadow: 0 12px 24px rgba(15,23,42,0.07);
  border-color: var(--accent, #0F766E);
}
.qhub-pill {
  font-size: 11px;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.7px;
  padding: 3px 9px;
  border-radius: 999px;
  background: #F1F5F9;
  color: var(--accent, #0F766E);
}
.qhub-card h3 {
  font-family: 'Fraunces', Georgia, serif;
  font-size: 1.12rem;
  font-weight: 700;
  color: var(--ink);
  margin: 12px 0 8px 0;
  line-height: 1.3;
}
.qhub-card p {
  font-size: 0.88rem;
  color: var(--muted);
  line-height: 1.5;
  margin-bottom: 16px;
}
.qhub-btn {
  align-self: flex-start;
  border: none !important;
  background: transparent !important;
  color: var(--accent, #0F766E) !important;
  font-weight: 700 !important;
  font-size: 0.86rem !important;
  padding: 4px 0 !important;
  box-shadow: none !important;
}
.qhub-btn:hover { text-decoration: underline !important; }

/* Section title & lead finding callout */
.section-eyebrow {
  font-size: 0.78rem;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 1px;
  color: var(--teal);
  margin-bottom: 4px;
}
.section-h2 {
  font-family: 'Fraunces', Georgia, serif;
  font-size: 1.55rem;
  font-weight: 700;
  color: var(--ink);
  margin: 0 0 6px 0;
}
.section-sub {
  color: var(--muted);
  font-size: 0.94rem;
  margin-bottom: 14px;
}
.lead-finding {
  background: linear-gradient(90deg, #F0FDFA 0%, #FFFFFF 100%);
  border: 1px solid #CCFBF1;
  border-left: 4px solid #0F766E;
  padding: 12px 16px;
  border-radius: 10px;
  margin-bottom: 18px;
  font-size: 0.94rem;
  color: #134E4A;
  font-weight: 500;
  line-height: 1.48;
}

/* Filter bar card */
.filter-strip {
  background: #FFFFFF;
  border: 1px solid var(--line);
  border-radius: 12px;
  padding: 14px 18px 8px 18px;
  margin-bottom: 18px;
  box-shadow: 0 1px 2px rgba(15,23,42,0.03);
}

/* Clean card framing & typography */
.card {
  border-radius: 14px !important;
  border: 1px solid var(--line) !important;
  box-shadow: 0 1px 3px rgba(15,23,42,0.04) !important;
  background: #FFFFFF;
}
.card-header {
  background-color: #FFFFFF !important;
  border-bottom: 1px solid #F1F5F9 !important;
  font-weight: 700;
  color: var(--ink);
  padding: 0.9rem 1.2rem !important;
}

/* Legacy kpi-card compatibility inside d1 */
.kpi-container { display: grid; grid-template-columns: repeat(4, minmax(0,1fr)); gap: 14px; margin-bottom: 18px; }
@media (max-width: 992px) { .kpi-container { grid-template-columns: repeat(2, minmax(0,1fr)); } }
@media (max-width: 480px) { .kpi-container { grid-template-columns: 1fr; } }
.kpi-card { background: #FFFFFF; border: 1px solid var(--line); border-radius: 12px; padding: 16px 18px; box-shadow: 0 1px 2px rgba(15,23,42,0.03); }
.kpi-title { color: var(--muted); font-size: 0.80rem; font-weight: 600; margin-bottom: 6px; }
.kpi-value { color: var(--ink); font-size: 1.5rem; font-weight: 700; font-variant-numeric: tabular-nums; margin-bottom: 3px; }
.kpi-sub { color: #94A3B8; font-size: 0.76rem; }
.kpi-trend { float: right; background: #ECFDF5; color: #059669; padding: 3px 8px; border-radius: 999px; font-size: 11px; font-weight: 700; }

.sumrow { display:flex; align-items:center; padding:8px 0; border-bottom:1px solid #F1F5F9; font-size:0.92rem; }
.sumrow .dot { width:14px; height:14px; border-radius:4px; margin-right:10px; display:inline-block; }
.sumrow .nm { width:65px; font-weight:700; }
.sumrow .amt { flex:1; font-variant-numeric: tabular-nums; }
.sumrow .pc { font-weight:700; font-variant-numeric: tabular-nums; }

/* d5 state spotlight */
.d5-dash .leaflet-container { background: #EEF2F6; border-radius: 10px; }
.d5-dash .big-num { font-size: 2.7rem; font-weight: 700; color: #C2410C; line-height: 1.05; font-variant-numeric: tabular-nums; }
.d5-dash .big-sub { font-size: 0.95rem; color: #334155; margin-top: 4px; }
.d5-dash .pill { display: inline-block; padding: 4px 11px; border-radius: 999px; font-size: 12.5px; font-weight: 600; color: #fff; margin-top: 8px; }
.d5-dash .note { font-size: 0.84rem; color: #475569; }

/* Home map & side panel */
.leaflet-container { background: #F1F5F9 !important; border-radius: 10px; }
.home-side-card {
  background: #F8FAFC;
  border: 1px solid var(--line);
  border-radius: 12px;
  padding: 18px;
  height: 100%;
  display: flex;
  flex-direction: column;
  justify-content: space-between;
}
.home-side-state { font-family: 'Fraunces', Georgia, serif; font-size: 1.35rem; font-weight: 700; color: var(--ink); margin-bottom: 10px; }
.home-side-metric { display: flex; justify-content: space-between; padding: 10px 0; border-bottom: 1px dashed #CBD5E1; font-size: 0.90rem; }
.home-side-lbl { color: var(--muted); font-weight: 500; }
.home-side-val { color: var(--ink); font-weight: 700; font-variant-numeric: tabular-nums; }
.home-side-hint { margin-top: 14px; font-size: 0.80rem; color: var(--teal); font-weight: 600; }

/* Slider play button polish */
.slider-animate-button {
  display: inline-block !important;
  background-color: var(--teal);
  color: #FFFFFF !important;
  padding: 5px 12px;
  border-radius: 8px;
  font-size: 12.5px;
  font-weight: 600;
  text-decoration: none !important;
  margin-top: 8px;
  opacity: 1 !important;
}
.slider-animate-button:hover { background-color: #0B5C56; }

/* Footer */
.app-footer {
  background: #0B2545;
  color: #CBD5E1;
  padding: 24px 28px;
  margin-top: 32px;
  font-size: 0.86rem;
  border-top: 3px solid var(--saffron);
}
.app-footer a { color: #5EEAD4; text-decoration: none; }
.app-footer a:hover { text-decoration: underline; }
"

bento_palette <- list(
  blue       = list(bg = "#EFF6FF", fg = "#1D4ED8", border = "#2563EB"),
  `light-blue` = list(bg = "#EFF6FF", fg = "#1D4ED8", border = "#2563EB"),
  navy       = list(bg = "#F1F5F9", fg = "#0F172A", border = "#1E293B"),
  teal       = list(bg = "#F0FDFA", fg = "#0F766E", border = "#0D9488"),
  aqua       = list(bg = "#F0F9FF", fg = "#0369A1", border = "#0284C7"),
  green      = list(bg = "#ECFDF5", fg = "#047857", border = "#059669"),
  purple     = list(bg = "#F5F3FF", fg = "#6D28D9", border = "#7C3AED"),
  maroon     = list(bg = "#FDF2F8", fg = "#BE185D", border = "#DB2777"),
  orange     = list(bg = "#FFF7ED", fg = "#C2410C", border = "#EA580C"),
  yellow     = list(bg = "#FFFBEB", fg = "#B45309", border = "#D97706"),
  red        = list(bg = "#FEF2F2", fg = "#B91C1C", border = "#DC2626")
)

valueBox <- function(value, subtitle, icon = NULL, color = "teal", width = 4, href = NULL) {
  pal <- bento_palette[[color]] %||% bento_palette$teal
  card_el <- div(
    class = "bento-kpi",
    style = paste0("--bento-border:", pal$border, "; --bento-bg:", pal$bg, "; --bento-fg:", pal$fg, ";"),
    div(class = "bento-kpi-top",
        div(class = "bento-kpi-sub", subtitle),
        if (!is.null(icon)) div(class = "bento-kpi-ico", icon)
    ),
    div(class = "bento-kpi-val", value)
  )
  if (!is.null(width)) {
    div(class = paste0("bento-col col-12 col-sm-6 col-lg-", width), card_el)
  } else {
    card_el
  }
}

valueBoxOutput <- function(outputId, width = 4) {
  div(class = paste0("vb-slot col-12 col-sm-6 col-lg-", width), uiOutput(outputId))
}

renderValueBox <- function(expr, env = parent.frame(), quoted = FALSE) {
  func <- shiny::exprToFunction(expr, env, quoted)
  shiny::renderUI(func())
}

question_hub_card <- function(id, tag, title, desc, icon_name, accent, btn = "Open section") {
  div(
    class = "qhub-card",
    style = paste0("--accent:", accent, ";"),
    div(
      div(style = "display:flex;align-items:center;justify-content:space-between;",
          span(class = "qhub-pill", style = paste0("color:", accent, ";"), tag),
          span(style = paste0("color:", accent, ";font-size:18px;"), icon(icon_name))
      ),
      h3(title),
      p(desc)
    ),
    actionButton(id, tagList(btn, " ", icon("arrow-right")), class = "qhub-btn")
  )
}

chart_caption <- function(finding, unit, asof = NULL,
                          source = HTML("<a href='https://www.gst.gov.in/download/gststatistics' target='_blank' style='color:#0F766E;text-decoration:none;font-weight:600;'>GST Statistics</a>, MoSPI, and State Economic Surveys")) {
  div(
    style = "background-color:#F8FAFC;border:1px solid #E2E8F0;padding:10px 14px;font-size:12.5px;color:#475569;border-radius:10px;margin-top:10px;margin-bottom:10px;",
    div(style = "margin-bottom:4px;", tags$strong(style = "color:#0F766E;", "Takeaway: "), finding),
    div(style = "font-size:11.5px;color:#64748B;",
        tags$strong("Unit: "), unit, tags$span(" | ", style = "color:#CBD5E1;margin:0 6px;"),
        tags$strong("Source: "), source
    )
  )
}


plotly_watermark_js <- '
(function () {
  function addWatermarkAndDownload(gd, dataUrl) {
    var img = new Image();
    img.onload = function () {
      var canvas = document.createElement("canvas");
      canvas.width = img.naturalWidth || img.width;
      canvas.height = img.naturalHeight || img.height;
      var ctx = canvas.getContext("2d");
      ctx.drawImage(img, 0, 0);
      var k = Math.max(1, canvas.width / Math.max(1, gd.clientWidth || canvas.width));
      var pad = Math.round(9 * k);
      var bandH = Math.round(26 * k);
      var label = "© deAsra Foundation & FLAME University";
      ctx.font = "600 " + Math.max(10, Math.round(11 * k)) + "px Arial, sans-serif";
      var bandW = Math.ceil(ctx.measureText(label).width + pad * 2);
      var x = Math.max(0, canvas.width - bandW - Math.round(10 * k));
      var y = Math.max(0, canvas.height - bandH - Math.round(9 * k));
      ctx.fillStyle = "rgba(255,255,255,0.88)";
      ctx.fillRect(x, y, bandW, bandH);
      ctx.fillStyle = "#334155";
      ctx.textBaseline = "middle";
      ctx.fillText(label, x + pad, y + bandH / 2);
      var a = document.createElement("a");
      var safeName = (gd.id || "chart").replace(/[^a-z0-9_-]+/gi, "_");
      a.download = "GST_INSIGHTS_" + safeName + ".png";
      a.href = canvas.toDataURL("image/png");
      document.body.appendChild(a);
      a.click();
      a.remove();
    };
    img.onerror = function () {
      window.alert("The branded PNG could not be created. Please try downloading the image again.");
    };
    img.src = dataUrl;
  }

  document.addEventListener("click", function (event) {
    var button = event.target && event.target.closest ? event.target.closest(".modebar-btn") : null;
    if (!button) return;
    var title = ((button.getAttribute("data-title") || button.getAttribute("title") || "") + "").toLowerCase();
    if (title.indexOf("download plot as a png") === -1 && title.indexOf("download plot as png") === -1) return;
    var gd = button.closest(".js-plotly-plot");
    if (!gd || !window.Plotly || !window.Plotly.toImage) return;
    event.preventDefault();
    event.stopPropagation();
    event.stopImmediatePropagation();
    window.Plotly.toImage(gd, {
      format: "png",
      width: gd.clientWidth || 1200,
      height: gd.clientHeight || 700,
      scale: 2
    }).then(function (dataUrl) {
      addWatermarkAndDownload(gd, dataUrl);
    }).catch(function () {
      window.alert("The branded PNG could not be created. Please try downloading the image again.");
    });
  }, true);
})();
'


india_grid <- tibble::tribble(
  ~name,                         ~code, ~row, ~col,
  "Jammu and Kashmir",           "JK",  1, 3,
  "Ladakh",                      "LA",  1, 4,
  "Punjab",                      "PB",  2, 2,
  "Himachal Pradesh",            "HP",  2, 3,
  "Uttarakhand",                 "UK",  2, 4,
  "Chandigarh",                  "CH",  3, 2,
  "Haryana",                     "HR",  3, 3,
  "Sikkim",                      "SK",  3, 6,
  "Arunachal Pradesh",           "AR",  3, 8,
  "Rajasthan",                   "RJ",  4, 2,
  "Delhi",                       "DL",  4, 3,
  "Uttar Pradesh",               "UP",  4, 4,
  "Bihar",                       "BR",  4, 5,
  "West Bengal",                 "WB",  4, 6,
  "Assam",                       "AS",  4, 7,
  "Nagaland",                    "NL",  4, 8,
  "Gujarat",                     "GJ",  5, 1,
  "Madhya Pradesh",              "MP",  5, 3,
  "Chhattisgarh",                "CG",  5, 4,
  "Jharkhand",                   "JH",  5, 5,
  "Meghalaya",                   "ML",  5, 7,
  "Manipur",                     "MN",  5, 8,
  "Daman and Diu",               "DD",  6, 1,
  "Dadra and Nagar Haveli",      "DN",  6, 2,
  "Maharashtra",                 "MH",  6, 3,
  "Telangana",                   "TS",  6, 4,
  "Odisha",                      "OD",  6, 5,
  "Tripura",                     "TR",  6, 7,
  "Mizoram",                     "MZ",  6, 8,
  "Goa",                         "GA",  7, 2,
  "Karnataka",                   "KA",  7, 3,
  "Andhra Pradesh",              "AP",  7, 4,
  "Lakshadweep",                 "LD",  8, 2,
  "Kerala",                      "KL",  8, 3,
  "Tamil Nadu",                  "TN",  8, 4,
  "Puducherry",                  "PY",  8, 5,
  "Andaman and Nicobar Islands", "AN",  8, 7,
  "Other Territory",             "OT",  8, 9
)

prep_gstr1 <- function(raw) {
  d <- as.data.frame(raw)[, 1:7]
  names(d) <- c("state_cd", "state", "month", "elig", "ontime", "late_raw", "total")
  
  num <- function(x) readr::parse_number(as.character(x), na = c("", "NA", "-"))
  
  d <- d %>%
    mutate(
      elig   = num(elig),
      ontime = num(ontime),
      total  = num(total),
      month  = as.Date(substr(as.character(month), 1, 10))
    ) %>%
    select(state, month, elig, ontime, total) %>%
    filter(!is.na(elig), elig > 0)
  
  all_in <- d %>%
    group_by(month) %>%
    summarise(across(c(elig, ontime, total), ~ sum(.x, na.rm = TRUE)), .groups = "drop") %>%
    mutate(state = "All India")
  
  out <- bind_rows(d, all_in) %>%
    mutate(
      tot_c  = pmin(total, elig),
      on_c   = pmax(pmin(ontime, tot_c), 0),
      fhi    = tot_c / elig,
      ot     = on_c / elig,
      on_s   = on_c / elig,
      late_s = (tot_c - on_c) / elig,
      nf_s   = 1 - tot_c / elig
    ) %>%
    tidyr::complete(state, month) %>%
    left_join(select(india_grid, name, code), by = c("state" = "name")) %>%
    mutate(
      fy   = ifelse(month(month) >= 4, year(month), year(month) - 1),
      ring = fy - 2017,
      fm   = (month(month) + 8) %% 12 + 1
    )
  out
}

pal_cols <- c("#8E2C5A", "#F0B24A", "#BADFD2", "#137C78")
col_on <- "#137C78"; col_late <- "#E0A030"; col_nf <- "#8E2C5A"; col_sel <- "#2F55D4"

fill_scale <- function(metric) {
  if (metric == "fhi") { lim <- c(0.5, 1);  br <- c(0.5, 0.8, 0.9, 1) }
  else                 { lim <- c(0.1, 0.9); br <- c(0.1, 0.35, 0.6, 0.9) }
  scale_fill_gradientn(
    colours = pal_cols, values = rescale(br, from = lim), limits = lim,
    oob = squish, labels = percent_format(accuracy = 1),
    na.value = "#DDE3EB", name = NULL,
    guide = guide_colourbar(barwidth = 12, barheight = 0.5)
  )
}

theme_gstr <- function(base = 13) {
  theme_minimal(base_size = base) +
    theme(
      panel.grid.minor = element_blank(),
      legend.position = "bottom",
      plot.title = element_text(face = "bold"),
      plot.background = element_rect(fill = "#EDF0F4", colour = NA),
      panel.background = element_rect(fill = NA, colour = NA)
    )
}

metric_name <- c(fhi = "Filing health", ot = "On-time share")

stat_box <- function(value, label, colour) {
  div(style = paste0("border-left:4px solid ", colour, ";padding-left:10px;margin-bottom:12px;"),
      div(style = "font-size:1.35rem;font-weight:700;line-height:1.15;", value),
      div(style = "font-size:.85rem;color:#566377;", label))
}

# ---------------------------------------------------------------------
# GSTR Module UI & Server


gstrExplorerUI <- function(id, d_list) {
  ns <- NS(id)
  d <- d_list[[1]]
  months <- sort(unique(d$month))
  labels <- format(months, "%b %Y")
  states <- c("All India", sort(setdiff(unique(d$state), "All India")))

  tagList(
    div(class = "filter-strip",
      fluidRow(
        column(2, radioButtons(ns("form"), "Return Form", choices = names(d_list), inline = TRUE)),
        column(3, selectInput(ns("state"), "State / UT", choices = states, selected = "All India", width = "100%")),
        column(3, radioButtons(ns("metric"), "Measure",
                               choices = c("Filing health" = "fhi", "On-time share" = "ot"),
                               inline = TRUE)),
        column(4, shinyWidgets::sliderTextInput(
          ns("month"), "Month", choices = labels, selected = tail(labels, 1),
          grid = FALSE, width = "100%",
          animate = animationOptions(interval = 500, loop = FALSE,
                                     playButton = HTML("<i class='fa fa-play'></i> Play"),
                                     pauseButton = HTML("<i class='fa fa-pause'></i> Pause"))))
      )
    ),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(
        bslib::card_header("Fiscal Filing Clock"),
        bslib::card_body(
          girafeOutput(ns("clock"), height = "580px"),
          chart_caption("Overall filing compliance remains strong, while on-time filing consistently lags behind total returns eventually filed.", "Percentage (%)", asof = "Selected Month")
        )
      ),
      bslib::card(
        bslib::card_header("Where Eligible Taxpayers Ended Up"),
        bslib::card_body(
          p(class = "text-muted small mb-2", "Share of eligible taxpayers by filing outcome. The dark vertical line marks the selected month."),
          plotlyOutput(ns("comp"), height = "420px"),
          chart_caption("Highlights the persistent gap between returns filed by the due date and those filed late.", "Percentage (%)", asof = "Selected Month"),
          uiOutput(ns("readout"))
        )
      )
    ),
    div(style = "text-align:right;margin-top:12px;", uiOutput(ns("d4_dl_ui")))
  )
}


gstrExplorerServer <- function(id, d_list) {
  months <- sort(unique(d_list[[1]]$month))
  labels <- format(months, "%b %Y")
  
  moduleServer(id, function(input, output, session) {
    
    output$d4_dl_ui <- renderUI({
      downloadButton(session$ns("d4_dl_real"), "Download CSV", class = "btn-primary")
    })
    
    output$d4_dl_real <- downloadHandler(
      filename = function() { paste0("GSTR_Data_", Sys.Date(), ".csv") },
      content = function(file) { write.csv(dat(), file, row.names = FALSE) }
    )
    
    d <- reactive({
      req(input$form)
      d_list[[input$form]]
    })
    
    m_sel <- reactive({
      req(input$month)
      months[match(input$month, labels)]
    })
    
    dat <- reactive({
      req(input$metric)
      d() %>% mutate(v = if (input$metric == "fhi") fhi else ot)
    })
    
    output$clock <- renderGirafe({
      s  <- dat() %>% filter(state == input$state)
      cur <- s %>% filter(month == m_sel())
      val <- if (nrow(cur) == 0 || is.na(cur$v)) "n/a" else percent(cur$v, accuracy = 0.1)
      
      bg_color  <- "#0F172A"
      text_main <- "#F8FAFC"
      text_sub  <- "#94A3B8"
      
      s <- s %>%
        mutate(
          hover_info = paste0(
            format(month, "%b %Y"), "\n",
            metric_name[[input$metric]], ": ",
            ifelse(is.na(v), "No Data", percent(v, accuracy = 0.1))
          )
        )
      
      cur <- cur %>% mutate(hover_info = paste0(format(month, "%b %Y"), "\n", metric_name[[input$metric]], ": ", ifelse(is.na(v), "No Data", percent(v, accuracy = 0.1))))
      
      p <- ggplot(s, aes(x = fm, y = fy, fill = v)) +
        geom_tile_interactive(aes(tooltip = hover_info), colour = bg_color, linewidth = 0.8) +
        geom_tile_interactive(data = cur, aes(tooltip = hover_info), fill = NA, colour = "#F4A024", linewidth = 2.5) +
        scale_x_continuous(breaks = 1:12, labels = month.abb[c(4:12, 1:3)], position = "top") +
        scale_y_reverse(breaks = unique(s$fy)) +
        fill_scale(input$metric) +
        labs(title = input$state,
             subtitle = paste0(input$form, " ", tolower(metric_name[[input$metric]]), " - ", format(m_sel(), "%B %Y"), ": ", val),
             x = NULL, y = "Financial Year") +
        theme_minimal() +
        theme(
          plot.margin        = margin(15, 15, 15, 15),
          plot.title         = element_text(size = 20, face = "bold", colour = text_main, margin = margin(b = 5)),
          plot.subtitle      = element_text(size = 14, colour = "#82B1FF", margin = margin(b = 15)),
          plot.background    = element_rect(fill = bg_color, colour = NA),
          panel.background   = element_rect(fill = bg_color, colour = NA),
          panel.grid         = element_blank(),
          axis.text.y        = element_text(size = 11, face = "bold", colour = text_sub),
          axis.text.x        = element_text(size = 11, face = "bold", colour = text_main),
          axis.title.y       = element_text(size = 12, colour = text_sub, margin = margin(r = 10)),
          legend.position    = "bottom",
          legend.text        = element_text(colour = text_main)
        )
      
      girafe(
        ggobj = p,
        width_svg = 8,
        height_svg = 6,
        options = list(
          opts_sizing(rescale = TRUE, width = 1),
          opts_tooltip(css = "background-color:#1E293B; color:#FFFFFF; padding:10px; border-radius:6px; font-family:Arial; font-size:13px; border:1px solid #38BDF8; box-shadow: 0px 2px 4px rgba(0,0,0,0.5);", opacity = 0.95),
          opts_hover(css = "stroke:#38BDF8; stroke-width:3px; cursor:pointer;")
        )
      )
    })
    
    output$comp <- renderPlotly({
      s <- d() %>%
        filter(state == input$state) %>%
        select(month, on_s, late_s, nf_s) %>%
        pivot_longer(-month, names_to = "part", values_to = "share") %>%
        mutate(
          part = factor(part, levels = c("nf_s", "late_s", "on_s"),
                        labels = c("Not filed", "Filed late", "Filed on time")),
          hover_text = paste0("<b>", part, "</b><br>",
                              format(month, "%b %Y"), "<br>",
                              "Share: ", percent(share, accuracy = 0.1))
        )
      
      p <- ggplot(s, aes(x = month, y = share, fill = part, group = part, text = hover_text)) +
        geom_area(position = "stack", na.rm = TRUE) +
        scale_fill_manual(values = c("Not filed" = col_nf, "Filed late" = col_late,
                                     "Filed on time" = col_on), name = NULL) +
        scale_y_continuous(labels = percent, expand = c(0, 0)) +
        scale_x_date(expand = c(0, 0), date_breaks = "1 year", date_labels = "%Y") +
        labs(x = NULL, y = NULL) +
        theme_gstr(12)
      
      ggplotly(p, tooltip = "text") %>%
        layout(
          legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.15),
          hovermode = "x unified",
          margin = list(b = 40),
          shapes = list(
            list(
              type = "line",
              x0 = m_sel(), x1 = m_sel(),
              y0 = 0, y1 = 1, yref = "paper",
              line = list(color = "#16213A", width = 1.5, dash = "solid")
            )
          )
        ) %>%
        config(displayModeBar = FALSE)
    })
    
    output$readout <- renderUI({
      r <- d() %>% filter(state == input$state, month == m_sel())
      if (nrow(r) == 0 || is.na(r$elig)) {
        return(stat_box("The source has no row for this state and month.", "#D3DAE4"))
      }
      late <- max(r$total - r$ontime, 0, na.rm = TRUE)
      nf   <- max(r$elig - r$total, 0, na.rm = TRUE)
      fmt  <- function(x) format(round(x), big.mark = ",", scientific = FALSE)
      sh   <- function(x) percent(x / r$elig, accuracy = 0.1)
      fluidRow(
        column(6, stat_box(fmt(r$elig), "Eligible to file", "#16213A")),
        column(6, stat_box(fmt(r$ontime), paste("Filed on time,", sh(r$ontime), "of eligible"), col_on)),
        column(6, stat_box(fmt(late), paste("Filed late,", sh(late), "of eligible"), col_late)),
        column(6, stat_box(fmt(nf), paste("Not filed,", sh(nf), "of eligible"), col_nf))
      )
    })
  })
}

# -----------------------------
# Data loading (shared/global)
# -----------------------------
turnover_raw <- read_csv("data/GST_Turnover_Analysis..csv",
                         col_types = cols(.default = "c"),
                         locale = locale(encoding = "UTF-8"),
                         show_col_types = FALSE
)

# Process turnover data
turnover_enhanced_df <- turnover_raw %>%
  filter(!is.na(turnover_slab), turnover_slab != "", !str_detect(turnover_slab, "^\\s*$")) %>%
  mutate(across(-turnover_slab, ~as.numeric(as.character(.x)))) %>%
  pivot_longer(
    cols = -turnover_slab,
    names_to = "indicator_year",
    values_to = "value"
  ) %>%
  filter(!is.na(value), !is.infinite(value)) %>%
  mutate(
    year_match = str_extract(indicator_year, "\\d{4}_\\d{2}"),
    year = case_when(
      !is.na(year_match) ~ paste0("FY ", str_sub(year_match, 1, 4), "-", str_sub(year_match, 6, 7)),
      TRUE ~ NA_character_
    ),
    indicator_clean = case_when(
      str_detect(indicator_year, "^cash_paid_crores") ~ "cash_crores",
      str_detect(indicator_year, "^pct_cash_paid") ~ "pct_cash_paid",
      str_detect(indicator_year, "^taxpayers") & !str_detect(indicator_year, "avg") ~ "taxpayers",
      str_detect(indicator_year, "^avg_invoices") ~ "avg_invoices",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(year), !is.na(indicator_clean)) %>%
  select(turnover_slab, year, indicator_clean, value) %>%
  pivot_wider(names_from = indicator_clean, values_from = value) %>%
  mutate(
    taxpayers = if("taxpayers" %in% names(.)) taxpayers else NA_real_,
    cash_crores = if("cash_crores" %in% names(.)) cash_crores else NA_real_,
    avg_invoices = if("avg_invoices" %in% names(.)) avg_invoices else NA_real_,
    pct_cash_paid = if("pct_cash_paid" %in% names(.)) pct_cash_paid else NA_real_
  )

turnover_enhanced_df <- turnover_enhanced_df %>%
  mutate(
    cash_crores = case_when(
      year == "FY 2019-20" ~ NA_real_,
      TRUE ~ cash_crores
    ),
    pct_cash_paid = case_when(
      year == "FY 2019-20" ~ NA_real_,
      TRUE ~ pct_cash_paid
    )
  )

turnover_enhanced_df <- turnover_enhanced_df %>%
  group_by(year) %>%
  mutate(
    taxpayer_share = if (sum(taxpayers, na.rm = TRUE) > 0) {
      (taxpayers / sum(taxpayers, na.rm = TRUE)) * 100
    } else { NA_real_ },
    tax_share = if (sum(cash_crores, na.rm = TRUE) > 0) {
      (cash_crores / sum(cash_crores, na.rm = TRUE)) * 100
    } else { NA_real_ },
    total_invoices = case_when(
      !is.na(taxpayers) & !is.na(avg_invoices) & taxpayers > 0 ~
        (avg_invoices * 12 * taxpayers) / 100000,
      TRUE ~ NA_real_
    )
  ) %>%
  ungroup() %>%
  mutate(
    tax_per_taxpayer = case_when(
      !is.na(cash_crores) & !is.na(taxpayers) & taxpayers > 0 ~
        (cash_crores * 1000) / taxpayers,
      TRUE ~ NA_real_
    ),
    tax_per_invoice = case_when(
      !is.na(cash_crores) & !is.na(total_invoices) & total_invoices > 0 ~
        (cash_crores * 10000000) / (total_invoices * 100000),
      TRUE ~ NA_real_
    )
  ) %>%
  group_by(year) %>%
  mutate(
    invoice_share = if (sum(total_invoices, na.rm = TRUE) > 0) {
      (total_invoices / sum(total_invoices, na.rm = TRUE)) * 100
    } else { NA_real_ }
  ) %>%
  ungroup()

create_aggregated_classes <- function(df) {
  df %>%
    mutate(
      aggregated_class = case_when(
        turnover_slab %in% c("Upto 5 Lakhs", "5 to 10 Lakhs", "10 to 20 Lakhs") ~ "0-20 lakhs",
        turnover_slab %in% c("20 to 30 Lakhs", "30 to 40 Lakhs") ~ "20-40 lakhs",
        turnover_slab %in% c("40 to 50 Lakhs", "50 to 70 Lakhs", "70 Lakh to 1 Crore") ~ "40 lakhs-1 crore",
        turnover_slab %in% c("1 Crore to 1.5 Crores", "1.5 Crores to 2 Crores",
                             "2 Crores to 3 Crores", "3 Crores to 4 Crores",
                             "4 Crores to 5 Crores", "5 Crores to 8 Crores",
                             "8 Crores to 10 Crores") ~ "1-10 crore",
        turnover_slab %in% c("10 Crores to 20 Crores", "20 Crores to 50 Crores") ~ "10-50 crore",
        turnover_slab %in% c("50 Crores to 100 Crores", "100 Crores to 250 Crores") ~ "50-250 crore",
        turnover_slab %in% c("250 Crores to 500 Crores", "Above 500 Crores") ~ "250+ crore",
        TRUE ~ NA_character_
      )
    ) %>%
    filter(!is.na(aggregated_class))
}

turnover_aggregated_df <- turnover_enhanced_df %>%
  create_aggregated_classes() %>%
  group_by(year, aggregated_class) %>%
  summarise(
    taxpayers = sum(taxpayers, na.rm = TRUE),
    cash_crores = sum(cash_crores, na.rm = TRUE),
    total_invoices = sum(total_invoices, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  filter(taxpayers > 0 | cash_crores > 0) %>%
  mutate(
    cash_crores = case_when(
      year == "FY 2019-20" ~ NA_real_,
      TRUE ~ cash_crores
    )
  ) %>%
  group_by(year) %>%
  mutate(
    taxpayer_share = if (sum(taxpayers, na.rm = TRUE) > 0) {
      (taxpayers / sum(taxpayers, na.rm = TRUE)) * 100
    } else { NA_real_ },
    tax_share = if (sum(cash_crores, na.rm = TRUE) > 0) {
      (cash_crores / sum(cash_crores, na.rm = TRUE)) * 100
    } else { NA_real_ },
    invoice_share = if (sum(total_invoices, na.rm = TRUE) > 0) {
      (total_invoices / sum(total_invoices, na.rm = TRUE)) * 100
    } else { NA_real_ }
  ) %>%
  ungroup() %>%
  mutate(
    tax_per_taxpayer = case_when(
      !is.na(cash_crores) & !is.na(taxpayers) & taxpayers > 0 ~
        (cash_crores * 1000) / taxpayers,
      TRUE ~ NA_real_
    ),
    avg_invoices = case_when(
      !is.na(total_invoices) & !is.na(taxpayers) & taxpayers > 0 ~
        (total_invoices * 100000) / (taxpayers * 12),
      TRUE ~ NA_real_
    ),
    tax_per_invoice = case_when(
      !is.na(cash_crores) & !is.na(total_invoices) & total_invoices > 0 ~
        (cash_crores * 10000000) / (total_invoices * 100000),
      TRUE ~ NA_real_
    )
  ) %>%
  rename(turnover_slab = aggregated_class)

combined_turnover_df <- bind_rows(
  turnover_enhanced_df %>% mutate(class_type = "detailed"),
  turnover_aggregated_df %>% mutate(class_type = "aggregated")
)

turnover_indicator_labels <- c(
  "taxpayer_share" = "Share in Total Taxpayers (%)",
  "invoice_share" = "Share in Total Invoices (%)",
  "tax_share" = "Share in Tax Collection (%)",
  "tax_per_invoice" = "Tax per Invoice (Rs)",
  "tax_per_taxpayer" = "Tax per Taxpayer (Rs '000)"
)

aggregated_choices <- c(
  "0-20 lakhs" = "0-20 lakhs",
  "20-40 lakhs" = "20-40 lakhs",
  "40 lakhs-1 crore" = "40 lakhs-1 crore",
  "1-10 crore" = "1-10 crore",
  "10-50 crore" = "10-50 crore",
  "50-250 crore" = "50-250 crore",
  "250+ crore" = "250+ crore"
)

detailed_choices <- setNames(
  sort(unique(turnover_enhanced_df$turnover_slab)),
  sort(unique(turnover_enhanced_df$turnover_slab))
)

all_choices <- list(
  "Custom Aggregated Classes" = aggregated_choices,
  "Detailed Classes" = detailed_choices
)

# -----------------------------
# Dashboard 2 Global Data Prep (GST Revenue Collection)
# -----------------------------

DATA_SRC <- Sys.getenv("GST_DATA_SRC", "data/Gross_Net_Tax_collection.xlsx - Monthly_Combined_Net_GST (3).csv")

RS          <- "₹"
MONTH_ORDER <- month.abb[c(4:12, 1:3)]             # Apr ... Mar
COMP_COL    <- c(CGST = "#2E86C1", SGST = "#27AE60", IGST = "#F39C12", CESS = "#8E44AD")
SEQ_SCALE   <- list(c(0, "#EBF5FB"), c(1, "#5DADE2"))
DIV_SCALE   <- list(c(0, "#F1948A"), c(0.5, "#FDFEFE"), c(1, "#58D68D"))


# =====================================================================
# GLOBAL POLICY MARKERS FOR TIME-SERIES CHARTS
# =====================================================================
policy_markers <- data.frame(
  date = as.Date(c(
    "2019-04-01",
    "2020-04-01",
    "2020-10-01",
    "2021-01-01",
    "2023-08-01",
    "2025-04-01",
    "2025-09-01"
  )),
  event = c(
    "Threshold ↑ Rs 40L",
    "COVID-19 Lockdown",
    "E-invoicing (>₹500Cr)",
    "QRMP Scheme Launch",
    "E-invoicing to ₹5Cr",
    "2FA Mandatory",
    "Rate Rationalisation (GST 2.0)"
  ),
  stringsAsFactors = FALSE
)

# ---- 1. Formatting helpers ------------------------------------------
fmt_num <- function(x, digits = 0) {
  vapply(x, function(v) {
    if (is.na(v)) return("n/a")
    s     <- formatC(abs(v), format = "f", digits = digits)
    parts <- strsplit(s, ".", fixed = TRUE)[[1]]
    int   <- parts[1]
    n     <- nchar(int)
    if (n > 3) {
      rest <- substr(int, 1, n - 3)
      rest <- gsub("(\\d)(?=(\\d{2})+$)", "\\1,", rest, perl = TRUE)
      int  <- paste0(rest, ",", substr(int, n - 2, n))
    }
    out <- if (length(parts) > 1) paste0(int, ".", parts[2]) else int
    if (v < 0 && round(abs(v), digits) != 0) paste0("-", out) else out
  }, character(1))
}

fmt_inr <- function(x, digits = 0) {
  s <- fmt_num(x, digits)
  ifelse(s == "n/a", "n/a",
         ifelse(startsWith(s, "-"),
                paste0("-", RS, substring(s, 2), " Cr"),
                paste0(RS, s, " Cr")))
}

fmt_pct <- function(x, digits = 1, sign = TRUE) {
  f <- paste0(if (sign) "%+." else "%.", digits, "f%%")
  ifelse(is.na(x), "n/a", sprintf(f, x))
}

mon_year <- function(d) paste(month.abb[as.integer(format(d, "%m"))], format(d, "%Y"))

month_choices <- function(dates) {
  dates <- sort(unique(dates), decreasing = TRUE)
  stats::setNames(as.character(dates), mon_year(dates))
}

# ---- 2. Data loading ------------------------------------------------
add_cal <- function(df) {
  m  <- as.integer(format(df$date, "%m"))
  y  <- as.integer(format(df$date, "%Y"))
  fs <- ifelse(m >= 4L, y, y - 1L)
  df$mon_lbl  <- month.abb[m]
  df$fy_start <- fs
  df$fy       <- sprintf("FY %d-%02d", fs, (fs + 1L) %% 100L)
  df$fm       <- (m - 4L) %% 12L + 1L
  df
}

load_gst <- function(src) {
  if(!file.exists(src)) return(tibble(indicator=character(), date=as.Date(character()), value=numeric()))
  raw <- read.csv(src, check.names = FALSE, stringsAsFactors = FALSE,
                  colClasses = "character", strip.white = TRUE)
  names(raw)[1] <- "indicator"
  raw <- raw[nzchar(raw$indicator), , drop = FALSE]
  long <- pivot_longer(raw, -indicator, names_to = "month_lbl", values_to = "txt")
  long$value <- suppressWarnings(as.numeric(gsub(",", "", long$txt)))
  mon <- match(substr(long$month_lbl, 1, 3), month.abb)
  yr  <- 2000L + as.integer(substr(long$month_lbl, 5, 6))
  long$date <- as.Date(sprintf("%d-%02d-01", yr, mon))
  long <- long[!is.na(long$date), c("indicator", "date", "value")]
  long <- add_cal(long)
  long <- long %>%
    arrange(indicator, date) %>%
    group_by(indicator) %>%
    mutate(prev = dplyr::lag(value, 12),
           yoy  = ifelse(!is.na(prev) & prev > 0, 100 * (value / prev - 1), NA_real_)) %>%
    ungroup()
  long
}

long <- load_gst(DATA_SRC)

if(nrow(long) > 0) {
  W <- long %>%
    select(date, indicator, value) %>%
    pivot_wider(names_from = indicator, values_from = value) %>%
    arrange(date)
} else {
  W <- tibble(date=as.Date(character()))
}

wcol <- function(n) if (n %in% names(W)) W[[n]] else rep(NA_real_, nrow(W))
sdiv <- function(a, b) ifelse(is.na(a) | is.na(b) | b == 0, NA_real_, 100 * a / b)

# Ratios (all in %)
RATIO_LABELS <- c(
  r_cgst     = "Net / Gross: CGST",
  r_sgst     = "Net / Gross: SGST",
  r_igst     = "Net / Gross: IGST",
  r_cess     = "Net / Gross: CESS",
  r_imp      = "Imports share in gross revenue",
  r_exp_igst = "Export IGST refunds / total IGST refunds",
  r_exp_tot  = "Export IGST refunds / total refunds"
)
rat_w <- tibble(
  date       = W$date,
  r_cgst     = sdiv(wcol("Net_Revenue_CGST"), wcol("Total_CGST")),
  r_sgst     = sdiv(wcol("Net_Revenue_SGST"), wcol("Total_SGST")),
  r_igst     = sdiv(wcol("Net_Revenue_IGST"), wcol("Total_IGST")),
  r_cess     = sdiv(wcol("Net_Revenue_CESS"), wcol("Total_CESS")),
  r_imp      = sdiv(wcol("Gross_Imports_Revenue"), wcol("Total_Gross_Revenue")),
  r_exp_igst = sdiv(wcol("Export_Refunds_IGST"), wcol("Total_Refunds_IGST")),
  r_exp_tot  = sdiv(wcol("Export_Refunds_IGST"), wcol("Total_Refund"))
)
rat_long <- if(nrow(rat_w)>0) add_cal(pivot_longer(rat_w, -date, names_to = "ratio_id", values_to = "value")) else tibble()

# Shares in net revenue (all in %)
share_w <- tibble(
  date = W$date,
  CGST = sdiv(wcol("Net_Revenue_CGST"), wcol("Total_Net_GST_Revenue")),
  SGST = sdiv(wcol("Net_Revenue_SGST"), wcol("Total_Net_GST_Revenue")),
  IGST = sdiv(wcol("Net_Revenue_IGST"), wcol("Total_Net_GST_Revenue")),
  CESS = sdiv(wcol("Net_Revenue_CESS"), wcol("Total_Net_GST_Revenue"))
)
share_long <- if(nrow(share_w)>0) add_cal(pivot_longer(share_w, -date, names_to = "comp", values_to = "share")) else tibble()
if(nrow(share_long)>0) share_long$comp <- factor(share_long$comp, levels = names(COMP_COL))

# Labels and indicator menu
LABEL_FIX <- c(
  Refund_Imports        = "Export Refunds (Total)",
  Net_IGST_Revenue_IGST = "Net Imports IGST",
  Net_IGST_Revenue_CESS = "Net Imports CESS",
  Net_IGST_Revenue      = "Net Imports Revenue"
)
pretty_ind <- function(x) {
  fix <- unname(LABEL_FIX[x])
  ifelse(is.na(fix), gsub("_", " ", x), fix)
}

IND_GROUPS <- list(
  "Gross domestic"  = c("Domestic_CGST", "Domestic_SGST", "Domestic_IGST", "Domestic_CESS", "Gross_Domestic_Revenue"),
  "Gross imports"   = c("Imports_IGST", "Imports_CESS", "Gross_Imports_Revenue"),
  "Total gross"     = c("Total_CGST", "Total_SGST", "Total_IGST", "Total_CESS", "Total_Gross_Revenue"),
  "Refunds"         = c("Domestic_Refunds_CGST", "Domestic_Refunds_SGST", "Domestic_Refunds_IGST",
                        "Domestic_Refunds_CESS", "Domestic_Refunds", "Export_Refunds_IGST",
                        "Export_Refunds_CESS", "Refund_Imports", "Total_Refunds_CGST",
                        "Total_Refunds_SGST", "Total_Refunds_IGST", "Total_Refunds_CESS", "Total_Refund"),
  "Net revenue"     = c("Net_Domestic_CGST", "Net_Domestic_SGST", "Net_Domestic_IGST", "Net_Domestic_CESS",
                        "Net_Domestic_Revenue", "Net_IGST_Revenue_IGST", "Net_IGST_Revenue_CESS",
                        "Net_IGST_Revenue", "Net_Revenue_CGST", "Net_Revenue_SGST", "Net_Revenue_IGST",
                        "Net_Revenue_CESS", "Total_Net_GST_Revenue")
)
IND_CHOICES <- lapply(IND_GROUPS, function(v) {
  if(nrow(long) > 0) v <- v[v %in% long$indicator]
  stats::setNames(v, pretty_ind(v))
})
IND_CHOICES <- IND_CHOICES[vapply(IND_CHOICES, length, integer(1)) > 0]

HEADLINE <- c("Total_CGST", "Total_SGST", "Total_IGST", "Total_CESS", "Gross_Domestic_Revenue",
              "Gross_Imports_Revenue", "Total_Gross_Revenue", "Total_Refund",
              "Net_Domestic_Revenue", "Total_Net_GST_Revenue")

ALL_DATES <- if(nrow(long)>0) sort(unique(long$date)) else as.Date(character())
LATEST    <- if(length(ALL_DATES)>0) max(ALL_DATES) else as.Date(NA)




# -----------------------------
# Pre-GST Revenue Data Prep
# -----------------------------
pre_gst_file <- "data/Yearwise-Pre-GST-revenue - Sheet1.csv"

if (file.exists(pre_gst_file)) {
  pre_gst_raw <- read_csv(pre_gst_file, col_types = cols(.default = col_character()), show_col_types = FALSE)
  # Standardize the state column name and convert year columns to numeric, ignoring asterisks
  names(pre_gst_raw)[1:2] <- c("Sr. No.", "Name of State/UT")
  pre_gst_data <- pre_gst_raw %>%
    mutate(across(-c(`Sr. No.`, `Name of State/UT`), ~ suppressWarnings(as.numeric(gsub(",", "", .x)))))
} else {
  pre_gst_data <- tibble(`Sr. No.` = character(), `Name of State/UT` = character())
}

# Dynamically extract available years for the UI dropdown
pre_gst_years <- setdiff(names(pre_gst_data), c("Sr. No.", "Name of State/UT"))





# ---- 3. Plot helpers ------------------------------------------------
cfg <- function(p) {
  config(p, displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"))
}

base_layout <- function(p, ...) {
  layout(p,
         font = list(family = "Inter, Arial, sans-serif", size = 13),
         paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
         margin = list(l = 70, r = 20, t = 40, b = 50), ...)
}

fy_matrix <- function(d, valcol) {
  fys <- sort(unique(d$fy))
  mat <- matrix(NA_real_, length(fys), 12, dimnames = list(fys, MONTH_ORDER))
  for (i in seq_len(nrow(d))) mat[d$fy[i], d$mon_lbl[i]] <- d[[valcol]][i]
  mat
}

heat_plot <- function(mat, txt, colors, diverging = FALSE) {
  keep <- rowSums(!is.na(mat)) > 0
  mat <- mat[keep, , drop = FALSE]
  txt <- txt[keep, , drop = FALSE]
  ann <- list(); k <- 0
  for (i in seq_len(nrow(mat))) for (j in seq_len(ncol(mat))) {
    if (!is.na(mat[i, j])) {
      k <- k + 1
      ann[[k]] <- list(x = colnames(mat)[j], y = rownames(mat)[i], text = txt[i, j],
                       showarrow = FALSE, font = list(size = 11, color = "#1B2631"))
    }
  }
  if (diverging) {
    m <- max(abs(mat), na.rm = TRUE); zmin <- -m; zmax <- m
  } else {
    zmin <- min(mat, na.rm = TRUE); zmax <- max(mat, na.rm = TRUE)
  }
  plot_ly(x = colnames(mat), y = rownames(mat), z = mat, type = "heatmap",
          colorscale = colors, zmin = zmin, zmax = zmax, showscale = FALSE,
          xgap = 3, ygap = 3, text = txt,
          hovertemplate = "%{y}, %{x}<br>%{text}<extra></extra>") %>%
    base_layout(annotations = ann,
                xaxis = list(categoryorder = "array", categoryarray = MONTH_ORDER, title = ""),
                yaxis = list(autorange = "reversed", title = "")) %>%
    cfg()
}

txt_matrix <- function(mat, f) {
  out <- matrix("", nrow(mat), ncol(mat), dimnames = dimnames(mat))
  ok <- !is.na(mat)
  out[ok] <- f(mat[ok])
  out
}

waffle_alloc <- function(v) {
  v <- pmax(v, 0)
  p <- 100 * v / sum(v)
  n <- floor(p)
  rem <- 100 - sum(n)
  if (rem > 0) {
    idx <- order(p - n, decreasing = TRUE)[seq_len(rem)]
    n[idx] <- n[idx] + 1
  }
  n
}

hint <- function(...) tags$p(class = "hint", tags$b("How to read: "), ...)

# -----------------------------
# Shared helper functions
# -----------------------------
format_title <- function(name) {
  if (is.null(name) || length(name) == 0) return(character(0))
  if (length(name) == 1 && is.na(name)) return("")
  
  out <- gsub("_", " ", name)
  out <- gsub("\\s+", " ", out)
  out <- trimws(out)
  
  out <- ifelse(is.na(out), NA_character_, tools::toTitleCase(tolower(out)))
  
  out <- gsub("\\bCgst\\b", "CGST", out)
  out <- gsub("\\bSgst\\b", "SGST", out)
  out <- gsub("\\bIgst\\b", "IGST", out)
  out <- gsub("\\bGst\\b", "GST", out)
  out <- gsub("\\bCess\\b", "CESS", out)
  out <- gsub("\\bCr\\b", "Cr", out)
  trimws(out)
}

month_year_lab <- function(df) {
  df %>%
    mutate(MonthYearLabel = paste(Month, Year, sep = "-")) %>%
    arrange(Year, match(Month, c("Jan","Feb","Mar","Apr","May","Jun","Jul","Aug","Sep","Oct","Nov","Dec")))
}

# -----------------------------
# Dashboard3 data (E-Way Bill Pulse)
# -----------------------------
eway_num_cols <- c(
  "no_eway_bills_intra_state", "no_eway_bills_inter_state_outward", "no_eway_bills_inter_state_inward",
  "asset_value_intra_state", "asset_value_inter_state_outward", "asset_value_inter_state_inward",
  "no_suppliers_intra_state", "no_suppliers_inter_state_outward", "no_suppliers_inter_state_inward"
)

eway_raw <- read_csv("data/eway_bill_data_v1.xlsx - Sheet1.csv", col_types = cols(.default = "c"), na = c("", "NA", "-"), show_col_types = FALSE)
if(ncol(eway_raw)>0) eway_raw <- eway_raw |> select(1:13)

if(nrow(eway_raw)>0) {
  eway_d <- eway_raw |>
    mutate(across(all_of(eway_num_cols), parse_number), YEAR = as.integer(YEAR), MONTH = as.integer(MONTH),
           date = as.Date(sprintf("%d-%02d-01", YEAR, MONTH)), label = format(date, "%b %Y")) |>
    transmute(state = state_name, date, label,
              bi = no_eway_bills_intra_state, bo = no_eway_bills_inter_state_outward, bn = no_eway_bills_inter_state_inward,
              vi = asset_value_intra_state, vo = asset_value_inter_state_outward, vn = asset_value_inter_state_inward,
              si = no_suppliers_intra_state, so = no_suppliers_inter_state_outward, sn = no_suppliers_inter_state_inward)
  
  eway_nat <- eway_d |> group_by(date, label) |>
    summarise(across(c(bi, bo, bn, vi, vo, vn, si, so, sn), \(x) sum(x, na.rm = TRUE)), .groups = "drop") |> arrange(date) |>
    mutate(nbi = bi, nbo = bo, nbn = bn, nsi = si, nso = so, nsn = sn)
  
  eway_d <- eway_d |> left_join(select(eway_nat, date, nbi, nbo, nbn, nsi, nso, nsn), by = "date")
  eway_months <- eway_nat$label; eway_N <- nrow(eway_nat)
  eway_last <- eway_nat[eway_N, ]; eway_gen <- eway_nat$bi + eway_nat$bo
} else {
  eway_d <- tibble()
  eway_months <- character()
  eway_N <- 0
  eway_last <- list(label = "")
  eway_gen <- numeric()
}

eway_pos <- tibble::tribble(~state,~col,~row,~abb,
                            "JAMMU AND KASHMIR",3,0,"JK","LADAKH",4,0,"LA","PUNJAB",2,1,"PB","HIMACHAL PRADESH",3,1,"HP","UTTARAKHAND",4,1,"UK",
                            "CHANDIGARH",2,2,"CH","HARYANA",3,2,"HR","DELHI",4,2,"DL","UTTAR PRADESH",5,2,"UP","BIHAR",6,2,"BR","SIKKIM",7,2,"SK",
                            "ARUNACHAL PRADESH",9,2,"AR","RAJASTHAN",3,3,"RJ","MADHYA PRADESH",5,3,"MP","JHARKHAND",6,3,"JH","WEST BENGAL",7,3,"WB",
                            "ASSAM",8,3,"AS","NAGALAND",9,3,"NL","GUJARAT",3,4,"GJ","CHHATTISGARH",5,4,"CG","ODISHA",6,4,"OD","MEGHALAYA",8,4,"ML",
                            "MANIPUR",9,4,"MN","DAMAN AND DIU",2,5,"DD","DADRA AND NAGAR HAVELI",3,5,"DN","MAHARASHTRA",4,5,"MH","TELANGANA",5,5,"TG",
                            "ANDHRA PRADESH",6,5,"AP","TRIPURA",8,5,"TR","MIZORAM",9,5,"MZ","GOA",3,6,"GA","KARNATAKA",4,6,"KA","PUDUCHERRY",6,6,"PY",
                            "KERALA",4,7,"KL","TAMIL NADU",5,7,"TN","LAKSHADWEEP",2,7,"LD","ANDAMAN AND NICOBAR",7,7,"AN")
eway_title_case <- function(x) gsub(" And ", " & ", tools::toTitleCase(tolower(x)))

eway_cnt  <- function(n) ifelse(is.na(n), "-", ifelse(n >= 1e7, sprintf("%.2f crore", n/1e7),
                                                      ifelse(n >= 1e5, sprintf("%.1f lakh", n/1e5), format(round(n), big.mark = ","))))
eway_pct  <- function(v) ifelse(is.na(v), "-", sprintf("%.1f%%", 100*v))
eway_lakh <- function(v) ifelse(is.na(v), "-", sprintf("Rs %.1f lakh", v))

eway_M <- list(
  sh0 = list(lab="Local trade: share of India", fmt=eway_pct, sc=100, unit="% of India", share=TRUE,
             mean="Share of all of India's e-way bills that were for goods moving within one state. A big share means a big local economy."),
  sh1 = list(lab="Goods sent out: share of India", fmt=eway_pct, sc=100, unit="% of India", share=TRUE,
             mean="Share of India's cross-state outward bills, i.e. goods this state sells or ships to other states."),
  sh2 = list(lab="Goods received: share of India", fmt=eway_pct, sc=100, unit="% of India", share=TRUE,
             mean="Share of India's cross-state inward bills, i.e. goods this state buys from other states."),
  home = list(lab="Local vs cross-state trade", fmt=\(v) ifelse(is.na(v), "-", sprintf("%.0f per 100", 100*v)), sc=100, unit="per 100",
              mean="For every 100 bills of goods crossing the border, this many bills were for goods moving inside the state. Higher means a more self-contained economy."),
  io = list(lab="Buyer or seller state?", fmt=\(v) ifelse(is.na(v), "-", sprintf("%.2fx", v)), sc=1, unit="inward / outward", div=TRUE,
            mean="Bills for goods coming in / bills for goods going out. Blue = receives more than it sends (a consuming state); orange = sends more than it receives (a producing or supplying state)."),
  v0 = list(lab="Value of a typical local bill", fmt=eway_lakh, sc=1, unit="Rs lakh per bill", mean="Average goods value on one local e-way bill. Higher means bigger consignments or costlier goods."),
  v1 = list(lab="Value of a typical outward bill", fmt=eway_lakh, sc=1, unit="Rs lakh per bill", mean="Average goods value on one bill for goods sent to another state."),
  v2 = list(lab="Value of a typical inward bill", fmt=eway_lakh, sc=1, unit="Rs lakh per bill", mean="Average goods value on one bill for goods arriving from another state."),
  sup_i = list(lab="Local suppliers (Intra-state)", fmt=eway_cnt, sc=1, unit="Suppliers", mean="Count of unique suppliers generating intra-state e-way bills."),
  sup_o = list(lab="Outward suppliers (Inter-state)", fmt=eway_cnt, sc=1, unit="Suppliers", mean="Count of unique suppliers generating inter-state outward e-way bills."),
  sup_n = list(lab="Inward suppliers (Inter-state)", fmt=eway_cnt, sc=1, unit="Suppliers", mean="Count of unique suppliers generating inter-state inward e-way bills.")
)

eway_mv <- function(df, id) {
  v <- switch(id,
              sh0 = df$bi/df$nbi, sh1 = df$bo/df$nbo, sh2 = df$bn/df$nbn, home = df$bi/(df$bo + df$bn),
              io = df$bn/df$bo, v0 = df$vi/df$bi*100, v1 = df$vo/df$bo*100, v2 = df$vn/df$bn*100,
              sup_i = df$si, sup_o = df$so, sup_n = df$sn)
  v[!is.finite(v)] <- NA; v
}

# -----------------------------
# Dashboard 4 Global Data Prep (GSTR Explorer)
# -----------------------------
gstr1_path <- "data/gstr1 - GSTR-1.csv"
gstr3b_path <- "data/gstr3b - GSTR-3B.csv"

safe_read <- function(path) {
  if(file.exists(path)) readr::read_csv(path, col_types = cols(.default = col_character()), show_col_types = FALSE)
  else tibble()
}

gst_list <- list(
  "GSTR-1"  = prep_gstr1(safe_read(gstr1_path)),
  "GSTR-3B" = prep_gstr1(safe_read(gstr3b_path))
)

# -----------------------------
# Dash 5 Global Data Prep
# -----------------------------
gst_raw5  <- if(file.exists("data/statewise_GST_collection_2025-26.csv")) read_csv("data/statewise_GST_collection_2025-26.csv", show_col_types = FALSE) else tibble(State=character(), CGST=numeric(), SGST=numeric(), IGST=numeric(), TOTAL=numeric())
gsdp_raw5 <- if(file.exists("data/state_gsdp.csv")) read_csv("data/state_gsdp.csv", show_col_types = FALSE) else tibble(State=character(), GSDP_Cr=numeric())
india_map5 <- if(file.exists("data/india_states.geojson")) {
  st_read("data/india_states.geojson", quiet = TRUE) %>%
    st_transform(4326) %>%
    rmapshaper::ms_simplify(keep = 0.05, keep_shapes = TRUE)
} else NULL

# Standardize names in BOTH CSVs to prevent the inner_join from dropping mismatched states
if(nrow(gst_raw5)>0) {
  gst_raw5 <- gst_raw5 %>%
    mutate(
      State = trimws(State),
      State = gsub(" & ", " and ", State), # Fixes "Jammu & Kashmir" to match map
      State = ifelse(State == "Gujrat", "Gujarat", State),
      State = case_when(
        State == "Andaman and Nicobar" ~ "Andaman and Nicobar Islands",
        TRUE                           ~ State
      )
    )
}

if(nrow(gsdp_raw5)>0) {
  gsdp_raw5 <- gsdp_raw5 %>%
    mutate(
      State = trimws(State),
      State = gsub(" & ", " and ", State), # Fixes "Jammu & Kashmir" to match map
      State = ifelse(State == "Gujrat", "Gujarat", State)
    )
}

if(nrow(gst_raw5)>0) {
  gst5 <- gst_raw5 %>%
    group_by(State) %>%
    summarise(across(c(CGST, SGST, IGST, TOTAL), sum), .groups = "drop")
} else {
  gst5 <- tibble()
}

add_metrics5 <- function(d) {
  if(nrow(d)==0) return(d)
  d %>% mutate(
    GST_pct    = TOTAL / GSDP_Cr * 100,
    IGST_share = IGST / TOTAL * 100
  )
}

if(nrow(gsdp_raw5)>0 && nrow(gst5)>0) {
  df5 <- gsdp_raw5 %>% inner_join(gst5, by = "State") %>% add_metrics5()
  NAT5 <- sum(df5$TOTAL) / sum(df5$GSDP_Cr) * 100
} else {
  df5 <- tibble(State=character())
  NAT5 <- 0
}

map_df5 <- df5 %>% mutate(Label = State)

poly_key5 <- c("Orissa" = "Odisha",
               "Uttaranchal" = "Uttarakhand",
               "Andaman and Nicobar" = "Andaman and Nicobar Islands",
               "Gujrat" = "Gujarat",
               "NCT of Delhi" = "Delhi")

if(!is.null(india_map5) && nrow(map_df5)>0) {
  india_map5 <- india_map5 %>%
    mutate(
      st_nm = trimws(st_nm),
      State = ifelse(st_nm %in% names(poly_key5), unname(poly_key5[st_nm]), st_nm)
    ) %>%
    # Dissolve internal district boundaries into seamless state polygons
    group_by(State, st_nm) %>%
    summarise(geometry = sf::st_union(geometry), .groups = "drop") %>%
    left_join(map_df5, by = "State")
  
  india_map5$Label[is.na(india_map5$Label)] <- india_map5$st_nm[is.na(india_map5$Label)]
  
  # --- NEW CODE: Aggregate multi-dashboard data for Home Map Tooltips ---
  india_labels_map <- data.frame(
    raw_state = unique(c(if(nrow(eway_d)>0) eway_d$state else character(), if(nrow(gst_list[["GSTR-3B"]])>0) gst_list[["GSTR-3B"]]$state else character())),
    stringsAsFactors = FALSE
  ) %>%
    mutate(
      clean_state = tools::toTitleCase(tolower(raw_state)),
      clean_state = gsub(" And ", " and ", clean_state),
      clean_state = gsub(" & ", " and ", clean_state),
      Label = case_when(
        clean_state %in% c("Andaman and Nicobar", "Andaman and Nicobar Islands") ~ "Andaman and Nicobar Islands",
        TRUE ~ clean_state
      )
    )
  
  if(nrow(eway_d)>0) {
    eway_map_data <- eway_d %>%
      filter(date == max(date, na.rm = TRUE)) %>%
      left_join(india_labels_map, by = c("state" = "raw_state")) %>%
      group_by(Label) %>%
      summarise(eway_tot = sum(bi + bo, na.rm = TRUE), .groups = "drop")
  } else {
    eway_map_data <- tibble(Label=character(), eway_tot=numeric())
  }
  
  if(nrow(gst_list[["GSTR-3B"]])>0) {
    gstr_map_data <- gst_list[["GSTR-3B"]] %>%
      filter(month == max(month, na.rm = TRUE)) %>%
      left_join(india_labels_map, by = c("state" = "raw_state")) %>%
      group_by(Label) %>%
      summarise(fhi = mean(fhi, na.rm = TRUE), .groups = "drop")
  } else {
    gstr_map_data <- tibble(Label=character(), fhi=numeric())
  }
  
  india_map5 <- india_map5 %>%
    left_join(eway_map_data, by = "Label") %>%
    left_join(gstr_map_data, by = "Label")
}

# -----------------------------
# ASUSE 2025 Enterprise Coverage Global Data Prep
# -----------------------------
ASUSE_CITATION <- paste0("deAsra Foundation & FLAME University (2026). GST Insights (MoSPI ASUSE 2025 unit-level data), downloaded ", Sys.Date(), ".")

write_asuse_dl <- function(file, df, title, unit, source = "MoSPI ASUSE 2025 (unit-level, processed)", asof = "Jan-Dec 2025") {
  writeLines(c(
    paste("# Title:", title),
    paste("# Unit:", unit),
    paste("# Source:", source),
    paste("# As of:", asof),
    paste("# Citation:", ASUSE_CITATION)
  ), file)
  suppressWarnings(write.table(df, file, append = TRUE, sep = ",", row.names = FALSE, col.names = TRUE))
}

asuse_cov_raw <- tryCatch(read_csv("data/asuse_coverage.csv", show_col_types = FALSE), error = function(e) NULL)
asuse_state_raw <- tryCatch(read_csv("data/asuse_state_coverage.csv", show_col_types = FALSE), error = function(e) NULL)
asuse_form_raw <- tryCatch(read_csv("data/asuse_formalization.csv", show_col_types = FALSE), error = function(e) NULL)

asuse_df <- if (!is.null(asuse_cov_raw) && nrow(asuse_cov_raw) > 0) {
  asuse_cov_raw %>%
    mutate(
      status = ifelse(grepl("^reg", tolower(trimws(status))), "Registered", "Unregistered"),
      across(c(enterprises, workers, gva_rs_crore), ~ suppressWarnings(as.numeric(.x)))
    ) %>%
    group_by(survey_round, state, dimension, category) %>%
    summarise(
      enterprises_total = sum(enterprises, na.rm = TRUE),
      registered        = sum(enterprises[status == "Registered"], na.rm = TRUE),
      unregistered      = sum(enterprises[status == "Unregistered"], na.rm = TRUE),
      workers_total     = sum(workers, na.rm = TRUE),
      workers_reg       = sum(workers[status == "Registered"], na.rm = TRUE),
      workers_unreg     = sum(workers[status == "Unregistered"], na.rm = TRUE),
      gva_cr_total      = sum(gva_rs_crore, na.rm = TRUE),
      wpe_reg           = ifelse(registered > 0, workers_reg / registered, NA_real_),
      wpe_unreg         = ifelse(unregistered > 0, workers_unreg / unregistered, NA_real_),
      gva_pw_reg        = ifelse(workers_reg > 0, sum(gva_rs_crore[status == "Registered"], na.rm = TRUE) * 1e7 / workers_reg, NA_real_),
      gva_pw_unreg      = ifelse(workers_unreg > 0, sum(gva_rs_crore[status == "Unregistered"], na.rm = TRUE) * 1e7 / workers_unreg, NA_real_),
      .groups = "drop"
    ) %>%
    mutate(
      registered_pct = ifelse(enterprises_total > 0, registered / enterprises_total * 100, NA_real_),
      across(where(is.numeric), ~ ifelse(is.finite(.x), .x, NA_real_))
    )
} else NULL

# Latest GSTR-3B eligible taxpayers by state for "Taxpayers per 1,000 enterprises"
gstr3b_state_latest <- if (exists("gst_list") && !is.null(gst_list[["GSTR-3B"]]) && nrow(gst_list[["GSTR-3B"]]) > 0) {
  d3b <- gst_list[["GSTR-3B"]]
  mx <- max(d3b$month, na.rm = TRUE)
  d3b %>%
    filter(month == mx) %>%
    mutate(
      state_clean = case_when(
        state %in% c("Daman and Diu", "Dadra and Nagar Haveli") ~ "DNH & Daman Diu",
        TRUE ~ state
      )
    ) %>%
    group_by(state_clean) %>%
    summarise(gst_taxpayers_elig = sum(elig, na.rm = TRUE), gstr3b_month = mx, .groups = "drop")
} else tibble(state_clean = character(), gst_taxpayers_elig = numeric(), gstr3b_month = as.Date(character()))

asuse_state_df <- if (!is.null(asuse_state_raw) && nrow(asuse_state_raw) > 0) {
  asuse_state_raw %>%
    mutate(across(-c(survey_round, state), ~ suppressWarnings(as.numeric(.x)))) %>%
    left_join(gstr3b_state_latest, by = c("state" = "state_clean")) %>%
    mutate(
      gst_per_1000_ent = ifelse(!is.na(gst_taxpayers_elig) & enterprises_total > 0,
                                gst_taxpayers_elig / (enterprises_total / 1000), NA_real_)
    )
} else NULL

if (!is.null(asuse_state_df) && nrow(df5) > 0) {
  df5 <- df5 %>%
    left_join(
      asuse_state_df %>%
        filter(state != "All India") %>%
        select(state, asuse_enterprises = enterprises_total, asuse_gst_pct = gst_registered_pct,
               gst_taxpayers_elig, gst_per_1000_ent, asuse_wpe_reg = wpe_reg, asuse_wpe_unreg = wpe_unreg,
               asuse_gva_pw_reg = gva_pw_reg, asuse_gva_pw_unreg = gva_pw_unreg),
      by = c("State" = "state")
    )
  if (!is.null(india_map5)) {
    asuse_map_join <- asuse_state_df %>%
      filter(state != "All India") %>%
      mutate(
        map_label = ifelse(state == "DNH & Daman Diu", "Dadra and Nagar Haveli and Daman and Diu", state)
      ) %>%
      select(
        map_label,
        cov_state_name = state,
        asuse_enterprises = enterprises_total,
        asuse_gst_pct = gst_registered_pct,
        gst_taxpayers_elig,
        gst_per_1000_ent,
        asuse_wpe_reg = wpe_reg,
        asuse_wpe_unreg = wpe_unreg,
        asuse_gva_pw_reg = gva_pw_reg,
        asuse_gva_pw_unreg = gva_pw_unreg
      )
    india_map5 <- india_map5 %>%
      left_join(asuse_map_join, by = c("Label" = "map_label"))
  }
}

# -----------------------------
# Dash 8 Global Data Prep (Minute Reader)
# -----------------------------
gst_states_data    <- tryCatch(read_csv("gst_states_data.csv", show_col_types = FALSE), error = function(e) tibble(speaker = character(), turns = numeric()))
gst_decisions_data <- tryCatch(read_csv("gst_decisions_data.csv", show_col_types = FALSE), error = function(e) tibble(meeting = numeric(), date = character(), text = character()))
gst_heatmap_data   <- tryCatch(read_csv("gst_heatmap_data.csv", show_col_types = FALSE), error = function(e) tibble(Meeting_Label = character(), meeting = numeric(), Theme = character(), Mentions = numeric()))

available_meetings <- if("meeting" %in% names(gst_decisions_data)) sort(unique(gst_decisions_data$meeting)) else numeric(0)
available_themes <- if("Theme" %in% names(gst_heatmap_data)) sort(unique(gst_heatmap_data$Theme)) else character(0)

# [MINUTE READER] ------------------------------------------------------------
# GST Council Minute Reader (standalone HTML report) shown inside the Minute
# Reader section. The app looks for the file anywhere in the app folder
# (www/, data/, R/ or any sub-folder, even if renamed e.g.
# "GST_Council_Minute_Reader (1).html") and serves it at /minute-reader/.
MR_SEARCHED <- c("www", "data", "R", ".")
MR_PATH <- local({
  pat  <- "minute[ _-]*reader.*\\.html?$"
  hits <- unlist(lapply(MR_SEARCHED, function(d) if (dir.exists(d)) list.files(d, pattern = pat, recursive = TRUE, full.names = TRUE, ignore.case = TRUE)))
  hits <- unique(normalizePath(hits[file.exists(hits)], winslash = "/"))
  if (length(hits) == 0) NULL else hits[order(file.mtime(hits), decreasing = TRUE)][1]   # newest copy wins
})
MR_URL <- if (!is.null(MR_PATH)) {
  shiny::addResourcePath("minute-reader", dirname(MR_PATH))
  paste0("minute-reader/", utils::URLencode(basename(MR_PATH)))
} else NULL
message("Minute Reader: ", if (is.null(MR_PATH)) "NOT FOUND - put GST_Council_Minute_Reader.html in the app folder" else MR_PATH)

minute_reader_css <- ".minute-reader-frame{width:100%;min-height:900px;border:1px solid #E2E8F0;border-radius:8px;background:#fff;display:block;}"
minute_reader_js <- "
  // Size the embedded Minute Reader to its content and keep it in light theme
  function gstFitMinuteReader(f){
    try{
      var d = f.contentDocument || f.contentWindow.document;
      d.documentElement.setAttribute('data-theme','light');
      var fit = function(){ var h = d.documentElement.scrollHeight || d.body.scrollHeight; if (h > 200) f.style.height = (h + 20) + 'px'; };
      fit();
      if (window.ResizeObserver) new ResizeObserver(fit).observe(d.body);
    } catch(e) { f.style.height = '1400px'; }
  }
  // Tabs hidden at load report zero height: refit when a tab is shown
  $(document).on('shown.bs.tab', 'a[data-toggle=\"tab\"]', function(){
    var f = document.getElementById('minute_reader_frame'); if (f && f.contentDocument) gstFitMinuteReader(f);
  });
"
# Council data for the "Council Analytics" and "Native Explorer" tabs.
# If gst_decisions_data.csv / gst_heatmap_data.csv / gst_states_data.csv are not in
# the app folder, the same data is read from the Minute Reader HTML (it is embedded
# there as one JSON object on the line that starts with "const D = ").
MR_DATA <- if (!is.null(MR_PATH)) tryCatch({
  ln <- readLines(MR_PATH, warn = FALSE, encoding = "UTF-8")
  ln <- ln[startsWith(ln, "const D = ")][1]
  jsonlite::fromJSON(sub(";\\s*$", "", sub("^const D = ", "", ln)), simplifyVector = TRUE)
}, error = function(e) { message("Minute Reader data could not be read: ", conditionMessage(e)); NULL }) else NULL

if (!is.null(MR_DATA)) {
  if (nrow(gst_decisions_data) == 0)
    gst_decisions_data <- tibble::as_tibble(MR_DATA$decisions) %>% select(meeting, date, text)
  if (nrow(gst_heatmap_data) == 0)
    gst_heatmap_data <- tibble::as_tibble(MR_DATA$meetings) %>%
      select(meeting, date, all_of(MR_DATA$themes)) %>%
      pivot_longer(all_of(MR_DATA$themes), names_to = "Theme", values_to = "Mentions") %>%
      mutate(Meeting_Label = paste0("M", meeting))
  if (nrow(gst_states_data) == 0)
    gst_states_data <- tibble::as_tibble(MR_DATA$states)
  available_meetings <- sort(unique(gst_decisions_data$meeting))
  available_themes   <- sort(unique(gst_heatmap_data$Theme))
}
COUNCIL_MODULE_OK <- exists("read_council_data") && !is.null(council_data)   # TRUE only if R/council_*.R loaded
# [/MINUTE READER] -----------------------------------------------------------

fmt_cr5 <- function(x) {
  ifelse(is.na(x), "n/a",
         ifelse(x >= 1e5, sprintf("Rs %.2f lakh crore", x / 1e5),
                paste0("Rs ", formatC(round(x), format = "d", big.mark = ","), " crore")))
}
ordinal5 <- function(n) {
  suf <- ifelse(n %% 100 %in% 11:13, "th",
                c("th", "st", "nd", "rd", rep("th", 6))[(n %% 10) + 1])
  paste0(n, suf)
}

ORANGES5 <- c("#fdd0a2", "#fdae6b", "#fd8d3c", "#e6550d", "#a63603")
BLUES5   <- c("#c6dbef", "#9ecae1", "#6baed6", "#3182bd", "#08519c")
PURPLES5 <- c("#dadaeb", "#bcbddc", "#9e9ac8", "#756bb1", "#54278f")
TEALS5   <- c("#ccfbf1", "#99f6e4", "#5eead4", "#14b8a6", "#0f766e")
VIOLETS5 <- c("#ede9fe", "#ddd6fe", "#c4b5fd", "#8b5cf6", "#5b21b6")

METRICS5 <- list(
  pct = list(
    col = "GST_pct", title = "GST as % of GSDP",
    br = c(0, 2.5, 4, 5.5, 7, 15), cols = ORANGES5,
    lab = c("Very low (under 2.5%)", "Low (2.5% to 4%)", "Medium (4% to 5.5%)",
            "High (5.5% to 7%)", "Very high (7% and above)")
  ),
  total = list(
    col = "TOTAL", title = "Total GST collected",
    br = c(0, 5000, 20000, 50000, 100000, 1e8), cols = BLUES5,
    lab = c("Under Rs 5,000 cr", "Rs 5,000 to 20,000 cr", "Rs 20,000 to 50,000 cr",
            "Rs 50,000 cr to 1 lakh cr", "Above Rs 1 lakh cr")
  ),
  igst = list(
    col = "IGST_share", title = "Share of GST from inter-state trade and imports",
    br = c(0, 20, 30, 40, 50, 100), cols = PURPLES5,
    lab = c("Under 20%", "20 to 30%", "30 to 40%", "40 to 50%", "Above 50%")
  ),
  asuse_gst = list(
    col = "asuse_gst_pct", title = "ASUSE: Unincorporated enterprises in GST (%)",
    br = c(0, 2, 4, 6, 9, 100), cols = TEALS5,
    lab = c("Under 2%", "2% to 4%", "4% to 6%", "6% to 9%", "9% and above")
  ),
  per_1000 = list(
    col = "gst_per_1000_ent", title = "Eligible GST taxpayers per 1,000 enterprises",
    br = c(0, 100, 200, 300, 500, 10000), cols = VIOLETS5,
    lab = c("Under 100", "100 to 200", "200 to 300", "300 to 500", "500 and above")
  )
)

# -------------------------------------------------------------
# Curated GST Research & Literature Master Dataset (Dash 7)
# -------------------------------------------------------------
gst_literature_db <- tibble::tribble(
  ~Title, ~Authors, ~Institution, ~Year, ~Theme, ~Type, ~Link, ~Summary,
  "GST@9: Next-Gen GST Reforms & Industry Insights", "Tax Research Desk", "Deloitte India", 2026, "Next-Gen Reforms", "Survey Report", "https://www.deloitte.com/in/en/services/tax/services/gst-at-9.html", "Based on ~1,100 responses, explores unanimous positive sentiment, structural reform recommendations, and demand for AI-enabled tax compliance.",
  "GST@8 Survey: GST Reforms & GST 2.0", "Tax Research Desk", "Deloitte India", 2025, "Reforms & Compliance", "Survey Report", "https://www.deloitte.com/in/en/services/tax/services/gst-at-8.html", "Analyzes 963 responses across eight sectors to highlight industry priorities like export liberalization, dispute resolution, and MSME enablement.",
  "GST@5: Five Years of GST", "Tax Advisory", "PwC India", 2022, "Structural Assessment", "Policy Paper", "https://www.pwc.in/ghost-templates/five-years-of-gst.html", "Reviews five years of roll-out, highlighting achievements in logistics and tax base enlargement, alongside structural imbalances in input tax credit.",
  "Revenue Implications of GST and Buoyancy in Post-Reform India", "Sacchidananda Mukherjee", "NIPFP", 2020, "Revenue Buoyancy & Fiscal Health", "Working Paper", "https://www.nipfp.org.in/publications/working-papers/1912/", "Evaluates the tax buoyancy of state and central taxes pre- and post-GST implementation and estimates structural shifts.",
  "GST in India: A Review of the First Five Years", "R. Kavita Rao, Sacchidananda Mukherjee", "NIPFP / Academic Foundation", 2022, "Revenue Buoyancy & Fiscal Health", "Policy Paper", "https://www.nipfp.org.in/", "Comprehensive review of the structural design, rate structures, and compliance outcomes during the first five years of GST.",
  "Goods and Services Tax, Inter-State Trade and Regional Disparities", "M. Govinda Rao", "Economic & Political Weekly", 2019, "Fiscal Federalism & Compensation", "Journal Article", "https://www.epw.in/", "Analyzes the design of destination-based consumption taxes and impacts on manufacturing vs consuming states.",
  "Impact of GST on Nano & Micro Enterprises: Compliance Burden and Formalization", "de Asra Research Desk", "deAsra Foundation", 2023, "MSME & Nano Compliance", "Research Report", "https://www.deasra.in/", "Surveys nano-entrepreneurs to assess technological hurdles, inverted duty challenges, and compliance overheads.",
  "Measuring GST Revenue Buoyancy and Elasticity: An Econometric State-Level Analysis", "RBI Research Staff", "Reserve Bank of India Bulletin", 2022, "Revenue Buoyancy & Fiscal Health", "Bulletin Study", "https://www.rbi.org.in/", "Estimates short-run and long-run tax elasticities across 21 major Indian states post-GST integration.",
  "Supply Chain Integration and E-Way Bill Velocity: An Empirical Evaluation", "G. Sen, A. Roy", "NCAER Working Paper Series", 2021, "Supply Chain & E-Way Bills", "Working Paper", "https://www.ncaer.org/", "Uses e-way bill transaction records to quantify logistics speed gains and border checkpoint removal benefits.",
  "The Political Economy of GST Compensation Cess and State Revenue Shortfalls", "PRS Legislative Research", "PRS India", 2021, "Fiscal Federalism & Compensation", "Analytical Report", "https://prsindia.org/", "Details the trajectory of the compensation cess mechanism, protected revenue growth formula, and transition challenges.",
  "Designing Value Added and Destination Taxes: Global Lessons for India's Dual GST", "Michael Keen, Ruud de Mooij", "IMF Working Papers", 2018, "Structural Reform & Design", "IMF Paper", "https://www.imf.org/en/Publications/WP", "Comparative evaluation of India's dual GST architecture against European and Canadian federal VAT models.",
  "E-Invoicing and Tax Compliance: Evidence from Indian Business Turnover Slabs", "World Bank Development Research Group", "World Bank Policy Research", 2023, "Technology & Administration", "Policy Paper", "https://openknowledge.worldbank.org/", "Examines the rollout of e-invoicing by turnover thresholds and its direct effect on curbing ITC frauds and invoice mills.",
  "Informality, Input Tax Credits and Micro Business Distortions under GST", "P. Anand, R. Sahu", "Indian Economic Review", 2022, "MSME & Nano Compliance", "Journal Article", "https://www.springer.com/journal/41775", "Investigates whether the broken ITC link between unregistered MSMEs and registered buyers discourages formal transactions.",
  "State Finances: A Study of Budgets of 2023-24 (Special Theme: State GST Trends)", "Department of Economic Policy and Research", "Reserve Bank of India", 2024, "Fiscal Federalism & Compensation", "Annual Report", "https://www.rbi.org.in/", "Assesses the post-compensation revenue trajectory of states and their reliance on SGST vs central devolution.",
  "Tax Policy and Small Business Dynamism: Evidence from India's GST Thresholds", "Center for Social and Economic Progress (CSEP)", "CSEP Research", 2023, "MSME & Nano Compliance", "Working Paper", "https://csep.org/", "Evaluates bunching behavior around the 20 lakh and 40 lakh turnover thresholds among proprietary firms."
)

# =========================================================================
# GLOBAL CALCULATIONS FOR HOME PAGE HEADLINES
# =========================================================================

# 1. Turnover Class Headline
d1_latest_year <- if(nrow(turnover_enhanced_df)>0) max(turnover_enhanced_df$year, na.rm=TRUE) else "N/A"
d1_tot_tax <- if(nrow(turnover_enhanced_df)>0) sum(turnover_enhanced_df$taxpayers[turnover_enhanced_df$year == d1_latest_year], na.rm=TRUE) else 0
hl_turnover_val <- if(d1_tot_tax >= 1e7) paste0(round(d1_tot_tax/1e7, 2), " Cr") else if(d1_tot_tax >= 1e5) paste0(round(d1_tot_tax/1e5, 2), " L") else scales::comma(d1_tot_tax)
hl_turnover_sub <- paste("Total Taxpayers (", d1_latest_year, ")")

# 2. Revenue Collection Headline
d2_latest_date <- if(nrow(long)>0) max(long$date, na.rm=TRUE) else as.Date(NA)
d2_val <- if(nrow(long)>0) long$value[long$date == d2_latest_date & long$indicator == "Total_Net_GST_Revenue"] else c(NA)
hl_rev_val <- if(!is.na(d2_val[1])) fmt_inr(d2_val[1]) else "N/A"
hl_rev_sub <- if(!is.na(d2_latest_date)) paste("Net Rev (", mon_year(d2_latest_date), ")") else "Net Rev"

# 3. E-Way Bill Pulse Headline
hl_eway_val <- if(length(eway_N)>0 && eway_N>0) eway_cnt(eway_gen[eway_N]) else "N/A"
hl_eway_sub <- if(length(eway_last$label)>0) paste("Bills Generated (", eway_last$label, ")") else "Bills Generated"

# 4. GSTR Explorer Headline
d4_df <- gst_list[["GSTR-3B"]]
d4_latest <- if(nrow(d4_df)>0) max(d4_df$month, na.rm=TRUE) else as.Date(NA)
d4_val <- if(nrow(d4_df)>0) d4_df$fhi[d4_df$state == "All India" & d4_df$month == d4_latest] else c(NA)
hl_gstr_val <- if(!is.na(d4_val[1])) percent(d4_val[1], accuracy=0.1) else "N/A"
hl_gstr_sub <- if(!is.na(d4_latest)) paste("India Filing Health (", format(d4_latest, "%b %Y"), ")") else "India Filing Health"

# 5. GST as % of GSDP Headline
hl_gsdp_val <- sprintf("%.2f%%", NAT5)
hl_gsdp_sub <- "India Avg GST to GSDP"

# 6. ASUSE Unincorporated Enterprise Coverage Headline
asuse_india_row <- if (!is.null(asuse_state_df)) asuse_state_df %>% filter(state == "All India") %>% slice(1) else tibble()
hl_asuse_val <- if (nrow(asuse_india_row) > 0 && !is.na(asuse_india_row$gst_registered_pct[1])) {
  sprintf("%.1f%%", asuse_india_row$gst_registered_pct[1])
} else "N/A"
hl_asuse_sub <- if (nrow(asuse_india_row) > 0 && !is.na(asuse_india_row$enterprises_total[1])) {
  sprintf("Of %.2f Cr Firms (ASUSE 2025)", asuse_india_row$enterprises_total[1] / 1e7)
} else "ASUSE Survey Coverage"

# =========================================================================
# DATA AND METHODS: DICTIONARY, CHANGE LOG, FULL DOWNLOAD
# =========================================================================
STATE_GSDP_YEAR <- "FY 2023-24" # [EDIT] Update this if data/state_gsdp.csv covers a different year

DATA_DICT <- tibble::tribble(
  ~Code, ~Indicator, ~Unit, ~Definition, ~Source,
  "taxpayers", "Taxpayers", "Count", "Number of registered taxpayers in the slab", "GST Statistics",
  "cash_crores", "Cash Paid", "Rs Crore", "Total cash paid by taxpayers in the slab", "GST Statistics",
  "avg_invoices", "Average Invoices", "Count", "Average number of invoices per taxpayer", "GST Statistics", # [EDIT]
  "bi", "Local E-way Bills", "Count", "Intra-state e-way bills generated", "GST Statistics",
  "vi", "Local Goods Value", "Rs Lakh", "Value of goods moved intra-state", "GST Statistics", # [EDIT]
  "fhi", "Filing Health Index", "Ratio", "Returns filed divided by eligible taxpayers", "GST Statistics",
  "ot", "On-Time Share", "Ratio", "Returns filed by due date divided by eligible taxpayers", "GST Statistics",
  "asuse_registered_pct", "Unincorporated GST Coverage", "Percentage", "Share of unincorporated non-agricultural enterprises registered under GST Act (Item 234 code 01)", "MoSPI ASUSE 2025",
  "asuse_enterprises", "Unincorporated Enterprises", "Count", "Weighted estimated count of unincorporated non-agricultural enterprises (mlt/100)", "MoSPI ASUSE 2025",
  "asuse_wpe_reg", "Workers per Enterprise (Registered)", "Workers", "Average workers per GST-registered unincorporated enterprise", "MoSPI ASUSE 2025",
  "asuse_wpe_unreg", "Workers per Enterprise (Unregistered)", "Workers", "Average workers per unregistered unincorporated enterprise", "MoSPI ASUSE 2025",
  "asuse_gva_pw_reg", "Annual GVA per Worker (Registered)", "Rs per year", "Annualized Gross Value Added per worker in GST-registered unincorporated enterprises", "MoSPI ASUSE 2025",
  "asuse_gva_pw_unreg", "Annual GVA per Worker (Unregistered)", "Rs per year", "Annualized Gross Value Added per worker in unregistered unincorporated enterprises", "MoSPI ASUSE 2025",
  "gst_per_1000_ent", "GST Taxpayers per 1,000 Enterprises", "Per 1,000", "Eligible GSTR-3B taxpayers per 1,000 unincorporated enterprises in the state", "GSTN & MoSPI ASUSE 2025"
)

CHANGE_LOG <- tibble::tribble(
  ~Date, ~Dataset, ~Change, ~Reason,
  "2026-11-02", "All", "Initial compilation of master database and dictionary", "Standardization for public download",
  "2026-11-26", "Enterprise Coverage (ASUSE)", "Integrated MoSPI ASUSE 2025 unit-level enterprise coverage, size/productivity comparison, and state GST reach per 1,000 enterprises", "Feedback: ASUSE enterprise coverage & State reach indicators"
)

build_master <- function() {
  master_list <- list()
  
  # 1. Small Business
  if(exists("turnover_enhanced_df") && nrow(turnover_enhanced_df) > 0) {
    sb <- turnover_enhanced_df %>%
      pivot_longer(cols = c(taxpayers, cash_crores, avg_invoices),
                   names_to = "indicator_code", values_to = "value") %>%
      mutate(dataset = "Small Business", geography = "All India", period = year,
             unit = case_when(indicator_code == "cash_crores" ~ "Rs Crore",
                              indicator_code == "avg_invoices" ~ "Count",
                              TRUE ~ "Count"),
             source = "GST Statistics", status = "Final",
             indicator = tools::toTitleCase(gsub("_", " ", indicator_code))) %>%
      select(dataset, indicator_code, indicator, geography, turnover_class = turnover_slab, period, value, unit, source, status)
    master_list[[length(master_list) + 1]] <- sb
  }
  
  # 2. Revenue
  if(exists("long") && nrow(long) > 0) {
    rev <- long %>%
      mutate(dataset = "Revenue", geography = "All India", turnover_class = "All",
             unit = "Rs Crore", source = "GST Statistics", status = "Final",
             indicator_code = indicator,
             indicator = gsub("_", " ", indicator_code),
             period = as.character(date)) %>%
      select(dataset, indicator_code, indicator, geography, turnover_class, period, value, unit, source, status)
    master_list[[length(master_list) + 1]] <- rev
  }
  
  # 3. Trade (E-Way)
  if(exists("eway_d") && nrow(eway_d) > 0) {
    tr <- eway_d %>%
      pivot_longer(cols = c(bi, bo, bn, vi, vo, vn, si, so, sn),
                   names_to = "indicator_code", values_to = "value") %>%
      mutate(dataset = "Trade", turnover_class = "All",
             unit = case_when(indicator_code %in% c("vi", "vo", "vn") ~ "Rs Lakh",
                              indicator_code %in% c("si", "so", "sn") ~ "Count",
                              TRUE ~ "Count"),
             source = "GST Statistics", status = "Final",
             indicator = indicator_code,
             period = as.character(date), geography = state) %>%
      select(dataset, indicator_code, indicator, geography, turnover_class, period, value, unit, source, status)
    master_list[[length(master_list) + 1]] <- tr
  }
  
  # 4. Compliance (GSTR-3B)
  if(exists("gst_list") && !is.null(gst_list[["GSTR-3B"]])) {
    comp <- gst_list[["GSTR-3B"]] %>%
      pivot_longer(cols = c(fhi, ot), names_to = "indicator_code", values_to = "value") %>%
      mutate(dataset = "Compliance", turnover_class = "All",
             unit = "Ratio", source = "GST Statistics", status = "Final",
             indicator = case_when(indicator_code == "fhi" ~ "Filing Health Index",
                                   indicator_code == "ot" ~ "On-Time Share",
                                   TRUE ~ indicator_code),
             period = as.character(month), geography = state) %>%
      select(dataset, indicator_code, indicator, geography, turnover_class, period, value, unit, source, status)
    master_list[[length(master_list) + 1]] <- comp
  }
  
  # 5. State Profiles
  if(exists("df5") && nrow(df5) > 0) {
    sp_cols <- intersect(c("GST_pct", "TOTAL", "IGST_share", "gst_per_1000_ent", "asuse_gst_pct"), names(df5))
    sp <- df5 %>%
      pivot_longer(cols = all_of(sp_cols),
                   names_to = "indicator_code", values_to = "value") %>%
      mutate(dataset = "State Profiles", turnover_class = "All",
             unit = case_when(indicator_code == "TOTAL" ~ "Rs Crore",
                              indicator_code == "gst_per_1000_ent" ~ "Per 1,000 enterprises",
                              TRUE ~ "Percentage"),
             source = ifelse(indicator_code %in% c("gst_per_1000_ent", "asuse_gst_pct"),
                             "GSTN / MoSPI ASUSE 2025", "MoSPI / GST Statistics"),
             status = "Final",
             indicator = indicator_code,
             period = STATE_GSDP_YEAR, geography = State) %>%
      select(dataset, indicator_code, indicator, geography, turnover_class, period, value, unit, source, status)
    master_list[[length(master_list) + 1]] <- sp
  }
  
  # 6. Enterprise Coverage (ASUSE 2025)
  if(exists("asuse_df") && !is.null(asuse_df) && nrow(asuse_df) > 0) {
    ac <- asuse_df %>%
      pivot_longer(cols = c(registered_pct, wpe_reg, wpe_unreg, gva_pw_reg, gva_pw_unreg),
                   names_to = "indicator_code", values_to = "value") %>%
      transmute(
        dataset = "Enterprise Coverage (ASUSE)",
        indicator_code = paste0("asuse_", indicator_code),
        indicator = dplyr::recode(
          indicator_code,
          registered_pct = "Share of unincorporated enterprises registered under GST",
          wpe_reg        = "Workers per enterprise, GST-registered",
          wpe_unreg      = "Workers per enterprise, unregistered",
          gva_pw_reg     = "Annual GVA per worker, GST-registered",
          gva_pw_unreg   = "Annual GVA per worker, unregistered"
        ),
        geography = paste0(state, " | ", dimension, ": ", category),
        turnover_class = "All",
        period = as.character(survey_round),
        value = as.numeric(value),
        unit = case_when(
          indicator_code == "registered_pct" ~ "Percentage",
          grepl("^wpe", indicator_code) ~ "Workers",
          TRUE ~ "Rs per worker per year"
        ),
        source = "MoSPI ASUSE 2025 (unit-level, processed)",
        status = "Final"
      )
    master_list[[length(master_list) + 1]] <- ac
  }
  
  # Ensure clean binding
  final_df <- bind_rows(master_list) %>%
    mutate(value = as.numeric(value), period = as.character(period))
  
  return(final_df)
}



# =====================================================================
# World-Class Editorial UI: 6 Question-Led Hubs via Top Navigation
# =====================================================================

home_hub_ui <- function() {
  div(class = "page-shell",
    # 1. Editorial Hero Banner
    div(class = "hero-editorial",
        div(class = "hero-eyebrow", icon("compass"), "deAsra Foundation × FLAME University · Public Policy Monitor"),
        h1("India's GST Economy, Clarified"),
        p("Explore who registers for GST among India's 8.39 crore small businesses, track monthly tax revenue, watch return filing discipline, and follow goods movement state by state."),
        div(class = "hero-actions",
            actionButton("hero_asuse", tagList(icon("people-group"), " Who is in GST? (ASUSE 2025)"), class = "hero-chip-btn hero-chip-primary"),
            actionButton("hero_rev",   tagList(icon("indian-rupee-sign"), " Explore GST Revenue"), class = "hero-chip-btn"),
            actionButton("hero_states", tagList(icon("map-location-dot"), " Compare States & Map"), class = "hero-chip-btn")
        )
    ),

    # 2. Cumulative System Scale Strip
    div(class = "scale-strip",
        div(class = "scale-grid",
            div(class = "scale-item",
                div(class = "scale-ico", style = "background:#EEF2FF;color:#4338CA;", icon("users")),
                div(div(class = "scale-val", "1.70 Cr"), div(class = "scale-lbl", "Registered Taxpayers"))
            ),
            div(class = "scale-item",
                div(class = "scale-ico", style = "background:#F0FDFA;color:#0F766E;", icon("file-invoice")),
                div(div(class = "scale-val", "199.12 Cr*"), div(class = "scale-lbl", "Total Returns Filed"))
            ),
            div(class = "scale-item",
                div(class = "scale-ico", style = "background:#FFF7ED;color:#C2410C;", icon("truck-fast")),
                div(div(class = "scale-val", "833.82 Cr*"), div(class = "scale-lbl", "E-Way Bills Generated"))
            ),
            div(class = "scale-item",
                div(class = "scale-ico", style = "background:#F5F3FF;color:#7C3AED;", icon("laptop-file")),
                div(div(class = "scale-val", "114.53 L Cr*"), div(class = "scale-lbl", "Portal Tax Payments (Rs)"))
            )
        ),
        div(style = "display:flex;justify-content:space-between;align-items:center;margin-top:12px;font-size:12px;color:#64748B;border-top:1px solid #F1F5F9;padding-top:8px;",
            span("* Cumulative platform totals since GST launch"),
            span(style = "font-weight:600;color:#475569;", "As on 30 September 2026")
        )
    ),

    # 3. 5 Clickable Headline Bento KPI Cards
    div(class = "kpi-bento-row",
        actionLink("link_dash2", class = "home-kpi-link",
                   div(class = "kpi-bento-card", style = "--accent:#059669;",
                       div(class = "kpi-bento-head", span(class = "kpi-bento-tag", "Revenue"), div(class = "kpi-bento-ico", icon("indian-rupee-sign"))),
                       div(class = "kpi-bento-val", hl_rev_val),
                       div(class = "kpi-bento-sub", hl_rev_sub)
                   )),
        actionLink("link_dash4", class = "home-kpi-link",
                   div(class = "kpi-bento-card", style = "--accent:#7C3AED;",
                       div(class = "kpi-bento-head", span(class = "kpi-bento-tag", "Compliance"), div(class = "kpi-bento-ico", icon("file-circle-check"))),
                       div(class = "kpi-bento-val", hl_gstr_val),
                       div(class = "kpi-bento-sub", hl_gstr_sub)
                   )),
        actionLink("link_dash3", class = "home-kpi-link",
                   div(class = "kpi-bento-card", style = "--accent:#2563EB;",
                       div(class = "kpi-bento-head", span(class = "kpi-bento-tag", "Goods Trade"), div(class = "kpi-bento-ico", icon("truck"))),
                       div(class = "kpi-bento-val", hl_eway_val),
                       div(class = "kpi-bento-sub", hl_eway_sub)
                   )),
        actionLink("link_dash1", class = "home-kpi-link",
                   div(class = "kpi-bento-card", style = "--accent:#0F766E;",
                       div(class = "kpi-bento-head", span(class = "kpi-bento-tag", "GST Base"), div(class = "kpi-bento-ico", icon("building"))),
                       div(class = "kpi-bento-val", hl_turnover_val),
                       div(class = "kpi-bento-sub", hl_turnover_sub)
                   )),
        actionLink("link_dash10", class = "home-kpi-link",
                   div(class = "kpi-bento-card", style = "--accent:#D97706;",
                       div(class = "kpi-bento-head", span(class = "kpi-bento-tag", "All Small Firms"), div(class = "kpi-bento-ico", icon("people-group"))),
                       div(class = "kpi-bento-val", hl_asuse_val),
                       div(class = "kpi-bento-sub", hl_asuse_sub)
                   ))
    ),

    # 4. Interactive India Map + State Snapshot Split Card
    bslib::card(
      class = "mb-4",
      bslib::card_header(
        class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
        div(
          div(class = "section-eyebrow", style = "margin-bottom:0;", "State Landscape"),
          span(style = "font-family:'Fraunces',serif;font-size:1.25rem;font-weight:700;", "Where does GST weigh most relative to each state's economy?")
        ),
        downloadButton("home_map_download", "Download Map (PNG)", class = "btn btn-outline-secondary btn-sm")
      ),
      bslib::card_body(
        p(class = "text-muted small mb-3", "Hover over any state to inspect its GST-to-GSDP ratio, latest E-Way bill traffic, and GSTR-3B filing health. Click any state to open its full State Profile."),
        bslib::layout_columns(
          col_widths = c(8, 4),
          leafletOutput("home_india_map", height = "520px"),
          uiOutput("home_map_side_card")
        )
      )
    ),

    # 5. Question-Led Explore Grid
    div(class = "mb-3",
        div(class = "section-eyebrow", "Explore the Evidence"),
        h2(class = "section-h2", "Start with a question")
    ),
    div(class = "qhub-grid",
        question_hub_card("go_dash10", "ASUSE 2025 Survey",
                          "Who is registered under GST — and who is outside?",
                          "See how many of India's 8.39 crore small businesses hold GST across worker size, sector, owner type, and states, and how much larger & more productive registered firms are.",
                          "people-group", "#0F766E", btn = "Explore ASUSE Coverage"),
        question_hub_card("go_dash1", "Turnover Slabs",
                          "How concentrated are taxpayers vs cash paid?",
                          "Compare registered firms across turnover brackets from under Rs 20 lakh up to Rs 50+ crore to see who files vs who pays.",
                          "chart-column", "#0D9488", btn = "Open Turnover Slabs"),
        question_hub_card("go_dash4", "Return Compliance",
                          "Do businesses file GSTR-1 and GSTR-3B on time?",
                          "Follow the fiscal filing clock and compare eligible taxpayers, returns filed on time, and late filers across every state.",
                          "file-circle-check", "#7C3AED", btn = "Open Filing Clock"),
        question_hub_card("go_dash3", "Goods Movement",
                          "How fast are goods flowing inside & across states?",
                          "Inspect monthly E-Way bill volumes, values moved, local vs inter-state trade shares, and logistics hotspots across India.",
                          "truck-fast", "#2563EB", btn = "Explore E-Way Bills"),
        question_hub_card("go_dash2", "National Revenue",
                          "How are gross & net GST collections trending?",
                          "Track monthly CGST, SGST, IGST, and Cess collections, year-over-year growth, refund ratios, and pre-GST baselines.",
                          "indian-rupee-sign", "#059669", btn = "Explore Revenue"),
        question_hub_card("go_dash5", "State Profiles",
                          "Which states collect the most GST for their GDP?",
                          "Compare states on GST-to-GSDP ratio, ASUSE formalization rates, GST taxpayers per 1,000 enterprises, and revenue mix.",
                          "map-location-dot", "#C2410C", btn = "Open State Profiles")
    ),
    bslib::card(
      class = "mb-2",
      bslib::card_body(
        class = "d-flex justify-content-between align-items-center flex-wrap gap-3 py-3",
        div(
          div(style = "font-weight:700;font-size:1rem;color:#0F172A;", "Research, Policy Decisions & Full Raw Data"),
          div(class = "text-muted small", "Search GST Council meeting minutes (M1–M51), browse live policy updates & academic papers, or download the master dataset.")
        ),
        div(class = "d-flex flex-wrap gap-2",
            actionButton("go_dash8", tagList(icon("book-open"), " Minute Reader"), class = "btn btn-outline-primary btn-sm"),
            actionButton("go_dash6", tagList(icon("newspaper"), " Live News"), class = "btn btn-outline-secondary btn-sm"),
            actionButton("go_dash7", tagList(icon("database"), " Literature"), class = "btn btn-outline-secondary btn-sm"),
            actionButton("go_dash9", tagList(icon("download"), " Master CSV"), class = "btn btn-primary btn-sm")
        )
      )
    )
  )
}

asuse_panel_ui <- function() {
  tagList(
    div(class = "mb-2",
        div(class = "section-eyebrow", "MoSPI ASUSE 2025 Survey"),
        h2(class = "section-h2", "Who is in GST? Small Business Reach & Productivity"),
        p(class = "section-sub", "Measures how many of India's 8.39 crore small, unincorporated businesses are GST-registered — and compares their team size, earnings per worker, and digital habits.")
    ),
    div(class = "lead-finding", textOutput("cov_lead_finding", inline = TRUE)),
    div(class = "filter-strip",
        fluidRow(
          column(3, selectInput("cov_round", "Survey round",
                                choices = sort(unique(asuse_df$survey_round), decreasing = TRUE),
                                selected = if (nrow(asuse_df) > 0) sort(unique(asuse_df$survey_round), decreasing = TRUE)[1] else NULL, width = "100%")),
          column(3, selectInput("cov_state", "State / UT",
                                choices = c("All India", sort(setdiff(unique(asuse_df$state), "All India"))),
                                selected = "All India", width = "100%")),
          column(6, radioButtons("cov_dim", "Group businesses by",
                                 choices = c("Size (Workers)", "Enterprise Type", "Sector", "Area", "Ownership"),
                                 selected = "Size (Workers)", inline = TRUE))
        )
    ),
    div(class = "row g-3 mb-3",
        valueBoxOutput("cov_vb_ent", width = 3),
        valueBoxOutput("cov_vb_pct", width = 3),
        valueBoxOutput("cov_vb_wpe", width = 3),
        valueBoxOutput("cov_vb_gva", width = 3)
    ),
    div(class = "hub-pills",
        bslib::navset_pill(
          id = "cov_tabs",
          bslib::nav_panel("Coverage, Size & Productivity", icon = icon("chart-bar"),
            bslib::card(
              class = "mb-3",
              bslib::card_header(
                class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
                div(
                  span(style = "font-weight:700;", "Share & count of small businesses registered under GST"),
                  div(class = "text-muted small fw-normal", textOutput("cov_share_note", inline = TRUE))
                ),
                radioButtons("cov_share_mode", NULL,
                             choices = c("GST Rate in Group (%)" = "pct", "Share of All GST Firms (%)" = "comp", "Business Count" = "cnt"),
                             selected = "pct", inline = TRUE)
              ),
              bslib::card_body(
                plotlyOutput("cov_share", height = "350px"),
                chart_caption(textOutput("cov_share_find", inline = TRUE), "% of businesses in group / Share of all GST firms / Business count", asof = "ASUSE 2025", source = "MoSPI ASUSE 2025 (unit-level, weighted)"),
                div(style = "text-align:right;", downloadButton("cov_share_dl", "Download Chart CSV", class = "btn btn-outline-secondary btn-sm"))
              )
            ),
            bslib::layout_columns(
              col_widths = c(6, 6),
              bslib::card(
                bslib::card_header("Average staff size: GST vs non-GST businesses"),
                bslib::card_body(
                  plotlyOutput("cov_wpe", height = "340px"),
                  chart_caption(textOutput("cov_wpe_find", inline = TRUE), "Workers per business", asof = "ASUSE 2025", source = "MoSPI ASUSE 2025"),
                  div(style = "text-align:right;", downloadButton("cov_wpe_dl", "Download CSV", class = "btn btn-outline-secondary btn-sm"))
                )
              ),
              bslib::card(
                bslib::card_header("Annual value added per worker: GST vs non-GST"),
                bslib::card_body(
                  plotlyOutput("cov_gva", height = "340px"),
                  chart_caption(textOutput("cov_gva_find", inline = TRUE), "Rs per worker (annualized)", asof = "ASUSE 2025", source = "MoSPI ASUSE 2025"),
                  div(style = "text-align:right;", downloadButton("cov_gva_dl", "Download CSV", class = "btn btn-outline-secondary btn-sm"))
                )
              )
            ),
            bslib::card(
              class = "mt-3",
              bslib::card_header(
                class = "d-flex justify-content-between align-items-center",
                span("Detailed ASUSE numbers"),
                downloadButton("cov_all_dl", "Download Full ASUSE Data (CSV)", class = "btn btn-primary btn-sm")
              ),
              bslib::card_body(DTOutput("cov_tbl"))
            )
          ),
          bslib::nav_panel("India State Map & Reach", icon = icon("map-marked-alt"),
            div(class = "filter-strip",
                fluidRow(
                  column(5, selectInput("cov_st_metric", "Show on India map & state chart",
                                        choices = c("GST-registered small businesses (%)" = "gst_registered_pct",
                                                    "Workers per business (GST-registered)" = "wpe_reg",
                                                    "Annual value added per worker (GST, Rs)" = "gva_pw_reg",
                                                    "Registered taxpayers per 1,000 small firms" = "gstn_per_1000_ent"),
                                        selected = "gst_registered_pct", width = "100%")),
                  column(7, div(class = "text-muted small pt-4", "Combines ASUSE 2025 state estimates with official GSTN GSTR-3B taxpayer counts. Hover states on the map for details."))
                )
            ),
            bslib::layout_columns(
              col_widths = c(7, 5),
              bslib::card(
                bslib::card_header(
                  class = "d-flex justify-content-between align-items-center",
                  span("India State Map"),
                  downloadButton("cov_map_download", "Download Map (PNG)", class = "btn btn-outline-secondary btn-sm")
                ),
                bslib::card_body(leafletOutput("cov_state_map", height = "540px"))
              ),
              bslib::card(
                bslib::card_header("State Ranking"),
                bslib::card_body(plotlyOutput("cov_state_bar", height = "560px"))
              )
            ),
            chart_caption(textOutput("cov_state_find", inline = TRUE), "% / Workers / Rs per worker / Per 1,000 enterprises", asof = "ASUSE 2025 & Latest GSTR-3B", source = "MoSPI ASUSE 2025 & GSTN Statistics"),
            bslib::card(
              bslib::card_header(
                class = "d-flex justify-content-between align-items-center",
                span("State-by-State Coverage Table"),
                downloadButton("cov_state_dl", "Download State Coverage (CSV)", class = "btn btn-primary btn-sm")
              ),
              bslib::card_body(DTOutput("cov_state_tbl"))
            )
          ),
          bslib::nav_panel("Digital & Formalization Profile", icon = icon("laptop"),
            bslib::card(
              bslib::card_header(
                class = "d-flex justify-content-between align-items-center",
                span("Digital & Formalization: GST vs non-GST small businesses"),
                downloadButton("cov_form_dl", "Download Digital Data (CSV)", class = "btn btn-outline-secondary btn-sm")
              ),
              bslib::card_body(
                p(class = "text-muted small", "Shows internet use, digital payments, Udyam / local registration, and keeping written books."),
                plotlyOutput("cov_form_chart", height = "400px"),
                chart_caption(textOutput("cov_form_find", inline = TRUE), "% of businesses within each GST status group", asof = "ASUSE 2025", source = "MoSPI ASUSE 2025 (Block 2)")
              )
            )
          )
        )
    ),
    bslib::accordion(
      open = FALSE,
      class = "mt-3",
      bslib::accordion_panel("How to read this page", icon = icon("circle-info"),
        tags$ul(
          tags$li(tags$b("What the survey covers: "), "ASUSE 2025 tracks 8.39 crore small, unincorporated non-farm businesses (shops, workshops, transport, local services) using official survey weights."),
          tags$li(tags$b("GST Rate vs Share of All GST Firms: "), "'GST Rate in Group (%)' shows how many out of 100 businesses in a single group have GST (bars do not add to 100%). 'Share of All GST Firms (%)' shows how all GST-registered firms split across groups (bars add up to 100%)."),
          tags$li(tags$b("Own-Account vs Hired-Worker firms: "), "Own Account Enterprises (OAEs) are run by the owner/family with no regular hired staff; Establishments hire at least one regular worker.")
        )
      ),
      bslib::accordion_panel("Things to keep in mind (Methodology notes)", icon = icon("triangle-exclamation"),
        tags$ul(
          tags$li(tags$b("Corporate firms are separate: "), "ASUSE covers unincorporated businesses only — it excludes private/public companies and large factories under the Factories Act, which is why total GSTN taxpayers exceed ASUSE's GST count."),
          tags$li(tags$b("Annual value added (GVA): "), "Gross Value Added (sales/receipts minus input costs) is scaled to a full year using months operated."),
          tags$li(tags$b("Small Union Territories: "), "Smaller UTs such as Lakshadweep and Ladakh have smaller survey samples, so interpret extreme ratios cautiously.")
        )
      )
    )
  )
}

turnover_panel_ui <- function() {
  tagList(
    div(class = "mb-2",
        div(class = "section-eyebrow", "GSTN Registered Taxpayers"),
        h2(class = "section-h2", "GST Taxpayers & Tax Paid by Turnover Slab"),
        p(class = "section-sub", "Compares how registered businesses, B2B/B2C invoices, and cash tax paid distribute across annual turnover brackets.")
    ),
    div(class = "lead-finding", "The top turnover brackets contribute the vast majority of cash tax paid, while smaller businesses account for most registered filers."),
    div(style = "background:#FFFBEB;border:1px solid #FDE68A;border-left:4px solid #F4A024;padding:12px 16px;margin-bottom:18px;border-radius:10px;font-size:13px;color:#78350F;display:flex;justify-content:space-between;align-items:center;flex-wrap:wrap;gap:10px;",
        div(tags$strong(icon("circle-info"), " Scope note: "),
            "GSTN tables include registered firms only — just ", hl_asuse_val, " of India's ",
            if (nrow(asuse_india_row) > 0) sprintf("%.2f crore", asuse_india_row$enterprises_total[1] / 1e7) else "8.39 crore",
            " small unincorporated enterprises (ASUSE 2025)."),
        actionLink("d1_to_asuse", "Compare with all 8.39 Cr businesses (ASUSE) ->", style = "font-weight:700;color:#0F766E;white-space:nowrap;")
    ),
    div(class = "filter-strip d-flex justify-content-between align-items-center flex-wrap gap-3 pb-3",
        radioGroupButtons(inputId = "d1_metric", choices = c("Taxpayers", "Avg Invoices", "Cash Paid (Cr)"), selected = "Taxpayers", status = "primary"),
        div(style = "display:flex;align-items:center;gap:10px;",
            span(class = "text-muted small fw-bold", icon("calendar"), " Year:"),
            selectInput(inputId = "d1_year", label = NULL, choices = NULL, width = "160px"))
    ),
    div(class = "kpi-container",
        uiOutput("kpi1"), uiOutput("kpi2"), uiOutput("kpi3"), uiOutput("kpi4")
    ),
    bslib::card(
      class = "mb-3",
      bslib::card_header(
        class = "d-flex justify-content-between align-items-center",
        textOutput("d1_chart_title_text"),
        uiOutput("d1_dl_ui")
      ),
      bslib::card_body(
        plotlyOutput("d1_bar_chart", height = "600px"),
        chart_caption("Top turnover brackets generate the overwhelming majority of cash tax despite making up a small fraction of filers.", "Count / Rs Crore", asof = "Selected Year")
      )
    ),
    bslib::card(
      bslib::card_header("Detailed Turnover Slab Table"),
      bslib::card_body(DTOutput("d1_data_table_exec"))
    )
  )
}

eway_panel_ui <- function() {
  tagList(
    div(class = "mb-2",
        div(class = "section-eyebrow", "Logistics & Supply Chain"),
        h2(class = "section-h2", "Goods Movement (E-Way Bills)"),
        p(class = "section-sub", "An E-Way bill is a digital delivery slip required when moving goods worth over Rs 50,000. Tracking them reveals live trade inside and across Indian states.")
    ),
    div(class = "lead-finding", "Inter-state outward E-Way bills spotlight major manufacturing hubs, while intra-state volumes track local trade and consumption."),
    div(class = "hub-pills",
        bslib::navset_pill(
          id = "eway_subtabs",
          bslib::nav_panel("India at a glance", icon = icon("chart-area"),
            uiOutput("eway_stats"),
            bslib::card(
              class = "mb-3",
              bslib::card_header("Monthly E-Way bills inside states vs across state borders"),
              bslib::card_body(
                plotlyOutput("eway_trend_nat", height = "350px"),
                chart_caption("Steady multi-year expansion reflects supply-chain velocity, formalization, and e-invoicing adoption.", "Crore Bills", asof = "Latest Month")
              )
            ),
            bslib::card(
              bslib::card_header(textOutput("eway_top_title")),
              bslib::card_body(
                plotlyOutput("eway_top_states", height = "370px"),
                chart_caption("Top industrial and consumer states generate roughly two-thirds of national E-Way bills.", "Lakh Bills", asof = "Latest Month")
              )
            )
          ),
          bslib::nav_panel("State map explorer", icon = icon("map"),
            div(class = "filter-strip",
                fluidRow(
                  column(5, selectInput("eway_met", "Metric", choices = setNames(names(eway_M), vapply(eway_M, \(m) m$lab, "")), width = "100%")),
                  column(7, sliderTextInput("eway_t", "Month", choices = eway_months,
                                            selected = if (length(eway_months) > 0) eway_months[eway_N] else NULL, width = "100%",
                                            animate = animationOptions(interval = 400, loop = FALSE,
                                                                       playButton = HTML("<i class='fa fa-play'></i> Play"),
                                                                       pauseButton = HTML("<i class='fa fa-pause'></i> Pause"))))
                ),
                div(class = "text-muted small pb-2", textOutput("eway_mean"))
            ),
            bslib::layout_columns(
              col_widths = c(7, 5),
              bslib::card(
                bslib::card_header("Geographic Distribution (Click a state)"),
                bslib::card_body(
                  plotlyOutput("eway_map", height = "520px"),
                  chart_caption("Inward-to-outward ratios separate net producing states from net consuming states.", "Ratio / Lakhs", asof = "Selected Month")
                )
              ),
              bslib::card(
                bslib::card_header(textOutput("eway_sn")),
                bslib::card_body(
                  uiOutput("eway_say"),
                  hr(class = "my-3"),
                  strong(textOutput("eway_ct")),
                  plotlyOutput("eway_trend_st", height = "230px"),
                  chart_caption("State trend vs national baseline.", "Metric unit", asof = "Selected Month"),
                  strong(textOutput("eway_ct3")),
                  plotlyOutput("eway_index_st", height = "230px"),
                  chart_caption("Tracks whether local trade share is rising or falling relative to Jul 2018 = 100.", "Index (Base 100)", asof = "Selected Month")
                )
              )
            )
          )
        )
    ),
    div(style = "text-align:right;margin-top:12px;", uiOutput("d3_dl_ui"))
  )
}

revenue_panel_ui <- function() {
  tagList(
    div(class = "mb-2",
        div(class = "section-eyebrow", "National Collections"),
        h2(class = "section-h2", "National GST Revenue & Pre-GST History"),
        p(class = "section-sub", "Gross and net collections across CGST, SGST, IGST, and Cess, YoY growth, refund ratios, and historical pre-GST baselines (Rs crore).")
    ),
    div(class = "lead-finding", "Monthly GST revenue shows strong structural growth with recurring April peaks driven by financial year-end settlements."),
    div(class = "hub-pills",
        bslib::navset_pill(
          id = "main",
          bslib::nav_panel("Indicator Values", icon = icon("chart-line"),
            div(class = "filter-strip", fluidRow(column(5, selectInput("ind1", "Choose an indicator", IND_CHOICES, selected = "Domestic_CGST", width = "100%")))),
            uiOutput("kpi1_dash2"),
            bslib::card(
              bslib::card_body(
                bslib::navset_underline(
                  bslib::nav_panel("Timeline", br(), plotlyOutput("p1_timeline", height = "420px"), chart_caption("Consistent long-term expansion with pronounced April settlement peaks.", "Rs Crore")),
                  bslib::nav_panel("Year Race", br(), plotlyOutput("p1_race", height = "420px"), chart_caption("Successive financial years climb faster month-on-month.", "Rs Crore")),
                  bslib::nav_panel("Heatmap Calendar", br(), plotlyOutput("p1_heat", height = "310px"), chart_caption("Darker blue tiles mark recurring seasonal revenue surges.", "Rs Crore")),
                  bslib::nav_panel("Table", br(), DTOutput("t1"), div(style = "text-align:right;margin-top:12px;", uiOutput("t1_dl_ui")))
                )
              )
            )
          ),
          bslib::nav_panel("YoY Growth", icon = icon("arrow-up"),
            div(class = "filter-strip", fluidRow(column(5, selectInput("ind2", "Choose an indicator", IND_CHOICES, selected = "Domestic_CGST", width = "100%")))),
            bslib::layout_columns(
              col_widths = c(4, 8),
              bslib::card(bslib::card_body(plotlyOutput("p2_gauge", height = "230px"))),
              div(uiOutput("kpi2_dash2"))
            ),
            bslib::card(
              class = "mt-3",
              bslib::card_body(
                bslib::navset_underline(
                  bslib::nav_panel("Growth Bars", br(), plotlyOutput("p2_bars", height = "400px"), chart_caption("Year-over-year percentage change across months.", "Percentage (%)")),
                  bslib::nav_panel("Growth Heatmap", br(), plotlyOutput("p2_heat", height = "260px"), chart_caption("Greener cells indicate stronger YoY expansion.", "Percentage (%)")),
                  bslib::nav_panel("Who Grew Fastest?", br(), fluidRow(column(4, selectInput("mon2", "Month", month_choices(if (nrow(long) > 0) long$date[!is.na(long$yoy)] else as.Date(character())), width = "100%"))), plotlyOutput("p2_rank", height = "420px")),
                  bslib::nav_panel("Table", br(), DTOutput("t2"), div(style = "text-align:right;margin-top:12px;", uiOutput("t2_dl_ui")))
                )
              )
            )
          ),
          bslib::nav_panel("Ratios", icon = icon("percent"),
            div(class = "filter-strip",
                fluidRow(
                  column(5, selectInput("ratio3", "Choose a ratio", stats::setNames(names(RATIO_LABELS), RATIO_LABELS), width = "100%")),
                  column(3, selectInput("mon3", "Spotlight month", month_choices(ALL_DATES), width = "100%"))
                )
            ),
            bslib::layout_columns(
              col_widths = c(4, 8),
              bslib::card(bslib::card_body(plotlyOutput("p3_gauge", height = "230px"))),
              div(uiOutput("kpi3_dash2"))
            ),
            bslib::card(
              class = "mt-3",
              bslib::card_body(
                bslib::navset_underline(
                  bslib::nav_panel("Trend Over Time", br(), plotlyOutput("p3_lolli", height = "400px")),
                  bslib::nav_panel("Comparison: Net / Gross", br(), plotlyOutput("p3_bar_comp", height = "420px")),
                  bslib::nav_panel("Heatmap Calendar", br(), plotlyOutput("p3_heat", height = "300px")),
                  bslib::nav_panel("Table", br(), DTOutput("t3"), div(style = "text-align:right;margin-top:12px;", uiOutput("t3_dl_ui")))
                )
              )
            )
          ),
          bslib::nav_panel("Share in Net Revenue", icon = icon("chart-pie"),
            div(class = "filter-strip", fluidRow(column(3, selectInput("mon4", "Spotlight month", month_choices(ALL_DATES), width = "100%")))),
            bslib::card(
              bslib::card_body(
                bslib::navset_underline(
                  bslib::nav_panel("Sunburst Breakdown", br(),
                    bslib::layout_columns(col_widths = c(5, 7), div(uiOutput("sum4")), plotlyOutput("p4_sun", height = "460px")),
                    chart_caption("IGST typically accounts for the largest net share due to inter-state settlement.", "Rs Crore / %")
                  ),
                  bslib::nav_panel("Over Time", br(),
                    radioButtons("view4", NULL, c("Stacked bars" = "bar", "Separate lines" = "line"), inline = TRUE),
                    plotlyOutput("p4_time", height = "420px")
                  ),
                  bslib::nav_panel("Table", br(), DTOutput("t4"), div(style = "text-align:right;margin-top:12px;", uiOutput("t4_dl_ui")))
                )
              )
            )
          ),
          bslib::nav_panel("Pre-GST Revenue", icon = icon("clock-rotate-left"),
            div(class = "filter-strip",
                fluidRow(
                  column(4, selectInput("pre_gst_state", "Select State/UT", choices = c("All States (Compare)", sort(pre_gst_data$`Name of State/UT`)), selected = "All States (Compare)", width = "100%")),
                  column(4, conditionalPanel(condition = "input.pre_gst_state == 'All States (Compare)'",
                                             selectInput("pre_gst_year", "Financial Year", choices = pre_gst_years,
                                                         selected = if (length(pre_gst_years) >= 4) pre_gst_years[4] else NULL, width = "100%")))
                )
            ),
            bslib::card(
              class = "mb-3",
              bslib::card_body(
                plotlyOutput("pre_gst_bar", height = "440px"),
                chart_caption("Historical state revenues from taxes subsumed into GST prior to rollout.", "Rs Crore", source = "Pre-GST Official Records")
              )
            ),
            bslib::card(
              bslib::card_header(class = "d-flex justify-content-between align-items-center", span("State-wise Pre-GST Table (Rs Crore)"), downloadButton("pre_gst_dl", "Download CSV", class = "btn btn-outline-secondary btn-sm")),
              bslib::card_body(DTOutput("pre_gst_tbl"))
            )
          )
        )
    ),
    div(style = "text-align:right;margin-top:10px;", uiOutput("d2_dl_ui"))
  )
}

states_panel_ui <- function() {
  div(class = "d5-dash",
    div(class = "mb-2",
        div(class = "section-eyebrow", "State Comparison & Map"),
        h2(class = "section-h2", "State Profiles: GST vs Economic Output & Enterprise Reach"),
        p(class = "section-sub", "Compare how much GST each state collects relative to GSDP alongside enterprise formalization from ASUSE 2025.")
    ),
    div(class = "lead-finding", "Manufacturing and port-transit states collect a larger share of GST relative to GSDP, while ASUSE reveals stark differences in small-business formalization."),
    div(class = "filter-strip",
        fluidRow(
          column(4, selectInput("d5_state", "Spotlight a state (or click map)", choices = sort(df5$State), selected = if ("Maharashtra" %in% df5$State) "Maharashtra" else NULL, width = "100%")),
          column(8, radioButtons("d5_metric", "Colour map by",
                                 choices = c("GST as % of GSDP" = "pct",
                                             "Total GST collected" = "total",
                                             "Inter-state share (IGST)" = "igst",
                                             "ASUSE GST-registered (%)" = "asuse_gst",
                                             "Taxpayers per 1,000 enterprises" = "per_1000"),
                                 selected = "pct", inline = TRUE))
        )
    ),
    div(class = "row g-3 mb-3",
        valueBoxOutput("d5_vb_nat", width = 3),
        valueBoxOutput("d5_vb_hi",  width = 3),
        valueBoxOutput("d5_vb_lo",  width = 3),
        valueBoxOutput("d5_vb_cnt", width = 3)
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header("Interactive India Map"),
        bslib::card_body(
          leafletOutput("d5_map", height = "540px"),
          chart_caption("Click any state to update the spotlight card and tax composition.", "Percentage / Rs Crore / Per 1,000", asof = "FY 2023-24 & ASUSE 2025")
        )
      ),
      bslib::card(
        bslib::card_header("State Spotlight"),
        bslib::card_body(
          uiOutput("d5_spot_text"),
          p(class = "note fw-bold mt-3 mb-1", "Tax Mix Breakdown:"),
          plotlyOutput("d5_mix_spotlight", height = "100px"),
          chart_caption("CGST & SGST reflect local consumption; IGST reflects inter-state trade & imports.", "Share (%)")
        )
      )
    ),
    bslib::card(
      class = "mt-3",
      bslib::card_body(
        bslib::navset_underline(
          id = "d5_tabs",
          bslib::nav_panel("Who Contributes (Treemap)", br(),
            p(class = "note", "Tile area = total GST collected (Rs Crore). Tile shade = GST as % of state GSDP."),
            plotlyOutput("d5_tree", height = "580px"),
            chart_caption("Major industrial states drive collection volume; transit hubs show highest GST intensity.", "Rs Crore / %")
          ),
          bslib::nav_panel("State Data Table", br(),
            DTOutput("d5_tbl"),
            div(style = "text-align:right;margin-top:12px;", uiOutput("d5_dl_ui"))
          )
        )
      )
    ),
    bslib::accordion(
      open = FALSE, class = "mt-3",
      bslib::accordion_panel("How to read State Profiles", icon = icon("circle-info"),
        tags$ul(
          tags$li(tags$b("GST / GSDP: "), "Total GST collected in the state divided by GSDP."),
          tags$li(tags$b("Headquarter & Port effects: "), "Tax is recorded where registered businesses file, so financial centers and port states appear higher relative to local consumption.")
        )
      ),
      bslib::accordion_panel("Data caveats & revisions", icon = icon("triangle-exclamation"),
        tags$ul(
          tags$li(tags$b("Provisional GSDP: "), "Recent state GSDP values are provisional MoSPI / State Directorate estimates."),
          tags$li(tags$b("IGST on imports: "), "Assessed at port of entry and later settled toward destination consumption.")
        )
      )
    )
  )
}

ui <- bslib::page_navbar(
  id = "main_nav",
  title = span(
    tags$img(src = "deasra_foundation_logo.jpg", height = "34px", style = "border-radius:6px;"),
    HTML("<span>de</span><strong>Asra</strong> <span style='opacity:.85;font-weight:400;'>| GST Insights</span>")
  ),
  window_title = "deAsra GST Insights",
  theme = modern_theme,
  fillable = FALSE,
  header = tags$head(
    tags$style(HTML(modern_css)),
    tags$style(HTML(minute_reader_css)),
    tags$script(HTML(plotly_watermark_js))
  ),

  bslib::nav_panel(title = "Overview", value = "home", icon = icon("house"), home_hub_ui()),

  bslib::nav_panel(
    title = "Small Business & ASUSE", value = "smallbiz", icon = icon("people-group"),
    div(class = "page-shell",
        div(class = "hub-pills",
            bslib::navset_pill(
              id = "smallbiz_tabs",
              bslib::nav_panel("Who is in GST? (ASUSE 2025)", value = "asuse", icon = icon("users-viewfinder"), asuse_panel_ui()),
              bslib::nav_panel("GST Taxpayers by Turnover", value = "turnover", icon = icon("layer-group"), turnover_panel_ui())
            )
        )
    )
  ),

  bslib::nav_panel(
    title = "Compliance & Trade", value = "comp_trade", icon = icon("truck-fast"),
    div(class = "page-shell",
        div(class = "hub-pills",
            bslib::navset_pill(
              id = "comp_trade_tabs",
              bslib::nav_panel("Return Filing (GSTR-1 & 3B)", value = "gstr", icon = icon("file-circle-check"),
                div(class = "mb-2",
                    div(class = "section-eyebrow", "Filing Discipline"),
                    h2(class = "section-h2", "GSTR-1 & GSTR-3B Return Compliance"),
                    p(class = "section-sub", "Filing health = returns filed divided by eligible taxpayers. On-time share = returns filed by the due date.")
                ),
                div(class = "lead-finding", "While overall filing health remains strong, a persistent gap between total filers and on-time filers reveals late-filing friction."),
                gstrExplorerUI("gstrx", gst_list)
              ),
              bslib::nav_panel("Goods Movement (E-Way Bills)", value = "eway", icon = icon("truck"), eway_panel_ui())
            )
        )
    )
  ),

  bslib::nav_panel(
    title = "Revenue & States", value = "rev_states", icon = icon("indian-rupee-sign"),
    div(class = "page-shell",
        div(class = "hub-pills",
            bslib::navset_pill(
              id = "rev_states_tabs",
              bslib::nav_panel("National GST Revenue", value = "revenue", icon = icon("chart-line"), revenue_panel_ui()),
              bslib::nav_panel("State Profiles & Map", value = "states", icon = icon("map-location-dot"), states_panel_ui())
            )
        )
    )
  ),

  bslib::nav_panel(
    title = "Council & Research", value = "policy", icon = icon("landmark"),
    div(class = "page-shell",
        div(class = "hub-pills",
            bslib::navset_pill(
              id = "policy_tabs",
              bslib::nav_panel("Minute Reader & Decisions", value = "minutes", icon = icon("book-open"),
                div(class = "mb-2",
                    div(class = "section-eyebrow", "GST Council Archive"),
                    h2(class = "section-h2", "GST Council Minute Reader & Decisions"),
                    p(class = "section-sub", "Analyze official meeting books (M1–M51), keyword contexts, and state speaking patterns.")
                ),
                div(class = "hub-pills",
                    bslib::navset_pill(
                      id = "d8_master_tabs", selected = "GST Council Minute Reader",
                      bslib::nav_panel("GST Council Minute Reader", icon = icon("book-open"),
                        div(class = "d-flex justify-content-between align-items-center flex-wrap gap-2 mb-2",
                            span(class = "text-muted small", "48 published minutes (M1 to M51, Sep 2016 to Aug 2023): theme heatmap, MSME focus, speaker attribution, and decision trail."),
                            if (!is.null(MR_URL)) span(
                              tags$a(href = MR_URL, target = "_blank", class = "btn btn-outline-secondary btn-sm me-1", icon("up-right-from-square"), " Open full screen"),
                              tags$a(href = MR_URL, download = "GST_Council_Minute_Reader.html", class = "btn btn-outline-secondary btn-sm", icon("download"), " Download HTML")
                            )
                        ),
                        if (!is.null(MR_URL)) {
                          tags$iframe(id = "minute_reader_frame", src = MR_URL, class = "minute-reader-frame",
                                      title = "GST Council Minute Reader", onload = "gstFitMinuteReader(this)")
                        } else {
                          div(class = "alert alert-warning", "GST_Council_Minute_Reader.html not found in www/.")
                        },
                        chart_caption("Small-business attention spikes around M29 (special MSME review) and M32 (threshold raised to Rs 40L / composition Rs 1.5Cr).", "Mentions per 10,000 words / speaker turns", source = "GST Council minutes (M1-M51)")
                      ),
                      bslib::nav_panel("Council Analytics", icon = icon("chart-pie"),
                        if (COUNCIL_MODULE_OK) {
                          councilTrackerUI("council", council_data)
                        } else if (!is.null(MR_DATA)) {
                          tagList(
                            bslib::card(class = "mb-3", bslib::card_header("Small-business attention across Council meetings"),
                                        bslib::card_body(plotlyOutput("d8_ca_sb", height = "360px"),
                                                         chart_caption("Peaks at M29 and M32, centering on composition and thresholds.", "Mentions per 10,000 words", source = "GST Council minutes"))),
                            bslib::layout_columns(
                              col_widths = c(6, 6),
                              bslib::card(bslib::card_header("States raising small-business issues most often"), bslib::card_body(plotlyOutput("d8_ca_states", height = "460px"))),
                              bslib::card(bslib::card_header("Top terms in small-business passages"), bslib::card_body(plotlyOutput("d8_ca_terms", height = "460px")))
                            )
                          )
                        } else { p("Council analytics unavailable.") }
                      ),
                      bslib::nav_panel("Native Explorer", icon = icon("file-alt"),
                        div(class = "filter-strip",
                            fluidRow(
                              column(4, selectInput("d8_meeting_filter", "Meeting Number", choices = c("All", as.character(available_meetings)), selected = "All", width = "100%")),
                              column(4, selectInput("d8_category_filter", "Decision Category", choices = c("All", as.character(available_themes)), selected = "All", width = "100%")),
                              column(4, textInput("d8_search_keyword", "Search Keywords", placeholder = "e.g., MSME, threshold...", width = "100%"))
                            )
                        ),
                        div(class = "row g-3 mb-3",
                            valueBoxOutput("d8_kpi_meetings", width = 4),
                            valueBoxOutput("d8_kpi_decisions", width = 4),
                            valueBoxOutput("d8_kpi_states", width = 4)
                        ),
                        bslib::card(
                          bslib::card_body(
                            bslib::navset_underline(
                              id = "d8_native_tabs",
                              bslib::nav_panel("Decision Tracker", br(), DTOutput("d8_decisions_tbl"), div(style = "text-align:right;margin-top:12px;", downloadButton("d8_dl_decisions", "Download Decisions CSV", class = "btn btn-primary btn-sm"))),
                              bslib::nav_panel("Theme Heatmap", br(), plotlyOutput("d8_heatmap_plot", height = "580px"))
                            )
                          )
                        )
                      )
                    )
                )
              ),
              bslib::nav_panel("Live News & Directives", value = "news", icon = icon("newspaper"),
                div(class = "d-flex justify-content-between align-items-center flex-wrap gap-2 mb-3",
                    div(
                      div(class = "section-eyebrow", "Policy Pulse"),
                      h2(class = "section-h2", "Live GST News, Council Desk & Research Feeds")
                    ),
                    div(class = "d-flex align-items-center gap-2",
                        actionButton("d6_refresh", "Refresh Feeds", icon = icon("sync-alt"), class = "btn btn-primary btn-sm"),
                        selectInput("d6_news_limit", NULL, choices = c("Show 5" = 5, "Show 10" = 10, "Show 15" = 15, "Show 20" = 20), selected = 10, width = "120px")
                    )
                ),
                bslib::layout_columns(
                  col_widths = c(7, 5),
                  bslib::card(
                    bslib::card_header(class = "d-flex justify-content-between align-items-center", span("Media & Council Feeds"), uiOutput("d6_dl_ui")),
                    bslib::card_body(
                      bslib::navset_underline(
                        id = "d6_news_tabs",
                        bslib::nav_panel("Latest Headlines", br(), div(class = "mb-2", textInput("d6_search_general", NULL, placeholder = "Filter headlines (e.g. rate, MSME)...", width = "100%")), uiOutput("d6_general_feed")),
                        bslib::nav_panel("GST Council Desk", br(), div(class = "mb-2", textInput("d6_search_council", NULL, placeholder = "Filter Council updates...", width = "100%")), uiOutput("d6_council_feed")),
                        bslib::nav_panel("CBIC & Portal Directives", br(), uiOutput("d6_directives_feed"))
                      )
                    )
                  ),
                  bslib::card(
                    bslib::card_header("Policy Research & Official Portals"),
                    bslib::card_body(
                      uiOutput("d6_research_feed"),
                      hr(),
                      h6(class = "fw-bold mb-2", "Key Repositories"),
                      div(class = "d-grid gap-2",
                          tags$a(href = "https://gstcouncil.gov.in/meetings", target = "_blank", class = "btn btn-outline-secondary btn-sm text-start", icon("up-right-from-square"), " GST Council Secretariat Minutes"),
                          tags$a(href = "https://www.nipfp.org.in/", target = "_blank", class = "btn btn-outline-secondary btn-sm text-start", icon("up-right-from-square"), " NIPFP Public Finance Papers"),
                          tags$a(href = "https://prsindia.org/", target = "_blank", class = "btn btn-outline-secondary btn-sm text-start", icon("up-right-from-square"), " PRS Legislative Research"),
                          tags$a(href = "https://cbic-gst.gov.in/cbec-portal-ui/", target = "_blank", class = "btn btn-outline-secondary btn-sm text-start", icon("up-right-from-square"), " CBIC GST Portal")
                      )
                    )
                  )
                )
              ),
              bslib::nav_panel("Research & Literature", value = "literature", icon = icon("database"),
                div(class = "mb-2",
                    div(class = "section-eyebrow", "Curated Evidence"),
                    h2(class = "section-h2", "GST Research & Literature Database"),
                    p(class = "section-sub", "Academic papers, working papers, and policy evaluations on GST revenue, compliance, and MSMEs.")
                ),
                bslib::card(bslib::card_body(DTOutput("d7_literature_table")))
              )
            )
        )
    )
  ),

  bslib::nav_panel(
    title = "Data & Downloads", value = "data", icon = icon("download"),
    div(class = "page-shell",
        div(class = "mb-2",
            div(class = "section-eyebrow", "Open Data Portal"),
            h2(class = "section-h2", "Data Dictionary, Change Log & Master Export"),
            p(class = "section-sub", "Inspect definitions and units or download the full compiled database in one tidy CSV.")
        ),
        bslib::card(
          bslib::card_body(
            bslib::navset_underline(
              bslib::nav_panel("Data Dictionary", br(), DTOutput("d9_dict")),
              bslib::nav_panel("Change Log", br(), DTOutput("d9_changelog")),
              bslib::nav_panel("Download Full Database", br(),
                div(class = "p-3 bg-light rounded border",
                    h5(class = "fw-bold", "Master GST & ASUSE Dataset (CSV)"),
                    p(class = "text-muted mb-3", "Combines Revenue, E-Way Bills, Return Compliance, State Profiles, Turnover Slabs, and ASUSE 2025 Enterprise Coverage."),
                    downloadButton("d9_dl_master", "Download Master CSV", class = "btn btn-primary"),
                    p(class = "text-muted small mt-3 mb-0", paste("Citation:", ASUSE_CITATION))
                )
              )
            )
          )
        )
    )
  ),

  bslib::nav_spacer(),
  bslib::nav_item(
    div(class = "d-flex align-items-center gap-2",
        tags$img(src = "flame_logo.png", height = "30px", style = "background:#FFFFFF;padding:3px 7px;border-radius:6px;"),
        actionButton("about_btn", label = "About", icon = icon("circle-info"),
                     class = "btn btn-sm btn-outline-light", style = "border-radius:999px;font-weight:600;")
    )
  ),

  footer = div(
    class = "app-footer",
    div(class = "page-shell py-0 d-flex justify-content-between align-items-center flex-wrap gap-2",
        div(tags$strong("GST INSIGHTS"), " · deAsra Foundation & FLAME University, Pune · ",
            tags$a(href = "mailto:insight@deasra.co.in", "insight@deasra.co.in")),
        div("Data: ", tags$a(href = "https://www.gst.gov.in/download/gststatistics", target = "_blank", "GSTN Statistics"),
            " & MoSPI ASUSE 2025 · © 2026")
    )
  )
)


server <- function(input, output, session) {
  
  # Landing-page map: draw from the locally bundled state geometry, with no remote tiles.
  output$home_india_map <- renderLeaflet({
    req(india_map5)
    req(nrow(india_map5) > 0)
    home_pal <- leaflet::colorNumeric(palette = BLUES5, domain = india_map5$GST_pct, na.color = "#dbe3eb")
    
    leaflet::leaflet(
      data = india_map5,
      options = leaflet::leafletOptions(
        minZoom = 4, maxZoom = 7, zoomSnap = 0.25, zoomDelta = 0.5,
        scrollWheelZoom = FALSE, preferCanvas = TRUE
      )
    ) %>%
      leaflet::addPolygons(
        layerId = ~Label,
        fillColor = ~home_pal(GST_pct),
        fillOpacity = 1.0,
        color = "#ffffff",
        weight = 0.5,
        smoothFactor = 0.2,
        # REMOVED label/labelOptions to prevent overlap
        highlightOptions = leaflet::highlightOptions(
          weight = 5,                # Thicker border makes it look bigger/popped up
          color = "#F4A024",         # Saffron highlight
          bringToFront = TRUE        # Forces the highlighted state above others
        )
      ) %>%
      leaflet::addLegend(
        position = "bottomright", pal = home_pal,
        values = na.omit(india_map5$GST_pct),
        title = "GST / GSDP (%)",
        labFormat = leaflet::labelFormat(digits = 1, suffix = "%"),
        opacity = 0.95
      ) %>%
      addControl(
        html = "© deAsra Foundation & FLAME University",
        position = "bottomleft", className = "map-watermark"
      ) %>%
      leaflet::fitBounds(lng1 = 68, lat1 = 7, lng2 = 98, lat2 = 36)
  })
  
  # Export a high-resolution, watermarked static map.
  output$home_map_download <- downloadHandler(
    filename = function() paste0("GST_INSIGHTS_India_Map_", Sys.Date(), ".png"),
    content = function(file) {
      req(india_map5)
      map_image <- ggplot2::ggplot(india_map5) +
        ggplot2::geom_sf(
          ggplot2::aes(fill = GST_pct),
          colour = "#ffffff", linewidth = 0.28
        ) +
        ggplot2::scale_fill_gradientn(
          colours = BLUES5, na.value = "#dbe3eb",
          name = "GST / GSDP (%)",
          labels = scales::label_number(accuracy = 0.1, suffix = "%")
        ) +
        ggplot2::labs(
          title = "India’s GST landscape",
          subtitle = "GST collected as a share of state economic output",
          caption = "© deAsra Foundation & FLAME University | Source: app data files"
        ) +
        ggplot2::coord_sf(datum = NA) +
        ggplot2::theme_minimal(base_size = 12) +
        ggplot2::theme(
          panel.grid = ggplot2::element_blank(),
          axis.title = ggplot2::element_blank(),
          axis.text = ggplot2::element_blank(),
          axis.ticks = ggplot2::element_blank(),
          plot.title = ggplot2::element_text(face = "bold", colour = "#0B2545", size = 18),
          plot.subtitle = ggplot2::element_text(colour = "#526277", size = 11),
          plot.caption = ggplot2::element_text(colour = "#526277", size = 8, hjust = 1),
          legend.position = "right",
          plot.margin = ggplot2::margin(14, 18, 14, 14)
        )
      ggplot2::ggsave(
        filename = file, plot = map_image, device = "png",
        width = 11, height = 7, units = "in", dpi = 300, bg = "white"
      )
    }
  )
  
  # Show 'About' modal when the info button is clicked
  observeEvent(input$about_btn, {
    showModal(modalDialog(
      title = span(icon("info-circle", style = "color: #3498DB; margin-right: 8px;"), "About GST INSIGHTS"),
      HTML("
        <div style='font-size: 14px; color: #334155; line-height: 1.6;'>
          <p><strong>GST INSIGHTS</strong> is an interactive public resource that translates Goods and Services Tax (GST) statistics into actionable analysis, with a specific focus on tracking India's enterprises.</p>

          <div style='background-color: #F0F9FA; border-left: 4px solid #0F8B8D; padding: 12px; margin: 15px 0; border-radius: 4px;'>
            <p style='margin: 0; font-weight: 600;'>A Collaborative Initiative</p>
            <p style='margin: 4px 0 0 0; font-size: 13px;'>Brought to you by the <strong>deAsra Foundation</strong> in partnership with <strong>FLAME University, Pune</strong> as the official Knowledge Partner.</p>
          </div>

          <ul style='padding-left: 20px; margin-bottom: 20px;'>
            <li><strong>Data Source:</strong> Official public statistics released by the Goods and Services Tax Network (GSTN).</li>
          </ul>

          <p>This platform tracks macroeconomic indicators, supply chain velocity via e-way bills, revenue buoyancy, and state-level filing compliance to support policy research and enterprise growth.</p>
        </div>
      "),
      easyClose = TRUE,
      footer = modalButton("Close"),
      size = "m"
    ))
  })
  
  jump_to <- function(nav, sub_id = NULL, sub_val = NULL) {
    bslib::nav_select("main_nav", selected = nav, session = session)
    if (!is.null(sub_id) && !is.null(sub_val)) {
      bslib::nav_select(sub_id, selected = sub_val, session = session)
    }
  }

  # Clicking a state on the landing map opens its full State Profile.
  observeEvent(input$home_india_map_shape_click, {
    clicked <- input$home_india_map_shape_click$id
    req(clicked)
    if (clicked %in% df5$State) {
      freezeReactiveValue(input, "d5_state")
      updateSelectInput(session, "d5_state", selected = clicked)
      jump_to("rev_states", "rev_states_tabs", "states")
    }
  }, ignoreInit = TRUE)

  observeEvent(input$hero_asuse,  { jump_to("smallbiz", "smallbiz_tabs", "asuse") })
  observeEvent(input$hero_rev,    { jump_to("rev_states", "rev_states_tabs", "revenue") })
  observeEvent(input$hero_states, { jump_to("rev_states", "rev_states_tabs", "states") })

  observeEvent(input$link_dash1,  { jump_to("smallbiz", "smallbiz_tabs", "turnover") })
  observeEvent(input$link_dash2,  { jump_to("rev_states", "rev_states_tabs", "revenue") })
  observeEvent(input$link_dash3,  { jump_to("comp_trade", "comp_trade_tabs", "eway") })
  observeEvent(input$link_dash4,  { jump_to("comp_trade", "comp_trade_tabs", "gstr") })
  observeEvent(input$link_dash5,  { jump_to("rev_states", "rev_states_tabs", "states") })
  observeEvent(input$link_dash10, { jump_to("smallbiz", "smallbiz_tabs", "asuse") })
  observeEvent(input$d1_to_asuse, { jump_to("smallbiz", "smallbiz_tabs", "asuse") })

  observeEvent(input$go_dash1,  { jump_to("smallbiz", "smallbiz_tabs", "turnover") })
  observeEvent(input$go_dash10, { jump_to("smallbiz", "smallbiz_tabs", "asuse") })
  observeEvent(input$go_dash4,  { jump_to("comp_trade", "comp_trade_tabs", "gstr") })
  observeEvent(input$go_dash3,  { jump_to("comp_trade", "comp_trade_tabs", "eway") })
  observeEvent(input$go_dash2,  { jump_to("rev_states", "rev_states_tabs", "revenue") })
  observeEvent(input$go_dash5,  { jump_to("rev_states", "rev_states_tabs", "states") })
  observeEvent(input$go_dash8,  { jump_to("policy", "policy_tabs", "minutes") })
  observeEvent(input$go_dash6,  { jump_to("policy", "policy_tabs", "news") })
  observeEvent(input$go_dash7,  { jump_to("policy", "policy_tabs", "literature") })
  observeEvent(input$go_dash9,  { jump_to("data") })
  
  # ------------------------------------------------------------------------
  # DASHBOARD 1 SERVER LOGIC (Small Business)
  # ------------------------------------------------------------------------
  observe({
    yrs <- sort(unique(turnover_enhanced_df$year), decreasing = TRUE)
    if(length(yrs)>0) updateSelectInput(session, "d1_year", choices = yrs, selected = yrs[1])
  })
  
  d1_data_filtered <- reactive({
    req(input$d1_year)
    turnover_enhanced_df %>% filter(year == input$d1_year, !is.na(turnover_slab))
  })
  
  output$kpi1 <- renderUI({
    df <- d1_data_filtered()
    tot <- sum(df$taxpayers, na.rm = TRUE)
    val_str <- if(tot >= 1e7) paste0(round(tot/1e7, 2), "Cr") else if(tot >= 1e5) paste0(round(tot/1e5, 2), "L") else scales::comma(tot)
    HTML(sprintf('
      <div class="kpi-card">
        <div class="kpi-trend"><i class="fa fa-arrow-trend-up"></i> ~ --</div>
        <div class="kpi-title">Total Taxpayers</div>
        <div class="kpi-value">%s</div>
        <div class="kpi-sub">%s</div>
      </div>
    ', val_str, input$d1_year))
  })
  
  output$kpi2 <- renderUI({
    df <- d1_data_filtered()
    tot <- sum(df$cash_crores, na.rm = TRUE)
    val_str <- if(tot >= 1e5) paste0("₹", round(tot/1e5, 2), "L Cr") else paste0("₹", scales::comma(round(tot,2)), " Cr")
    HTML(sprintf('
      <div class="kpi-card">
        <div class="kpi-trend"><i class="fa fa-arrow-trend-up"></i> ~ --</div>
        <div class="kpi-title">Total Cash Paid</div>
        <div class="kpi-value">%s</div>
        <div class="kpi-sub">%s</div>
      </div>
    ', val_str, input$d1_year))
  })
  
  output$kpi3 <- renderUI({
    df <- d1_data_filtered()
    slabs_50cr <- c("50 Crores to 100 Crores", "100 Crores to 250 Crores", "250 Crores to 500 Crores", "Above 500 Crores")
    tot <- sum(df$taxpayers, na.rm = TRUE)
    over_50 <- sum(df$taxpayers[df$turnover_slab %in% slabs_50cr], na.rm = TRUE)
    pct <- ifelse(tot > 0, (over_50 / tot) * 100, 0)
    val_str <- paste0(round(pct, 2), "%")
    HTML(sprintf('
      <div class="kpi-card">
        <div class="kpi-trend"><i class="fa fa-arrow-trend-up"></i> ~ --</div>
        <div class="kpi-title">> ₹50Cr Taxpayers</div>
        <div class="kpi-value">%s</div>
        <div class="kpi-sub">Share of total taxpayers</div>
      </div>
    ', val_str))
  })
  
  output$kpi4 <- renderUI({
    df <- d1_data_filtered()
    slabs_50cr <- c("50 Crores to 100 Crores", "100 Crores to 250 Crores", "250 Crores to 500 Crores", "Above 500 Crores")
    tot <- sum(df$cash_crores, na.rm = TRUE)
    over_50 <- sum(df$cash_crores[df$turnover_slab %in% slabs_50cr], na.rm = TRUE)
    pct <- ifelse(tot > 0, (over_50 / tot) * 100, 0)
    val_str <- paste0(round(pct, 2), "%")
    HTML(sprintf('
      <div class="kpi-card">
        <div class="kpi-trend"><i class="fa fa-arrow-trend-up"></i> ~ --</div>
        <div class="kpi-title">> ₹50Cr Cash Share</div>
        <div class="kpi-value">%s</div>
        <div class="kpi-sub">Share of cash paid</div>
      </div>
    ', val_str))
  })
  
  output$d1_chart_title_text <- renderText({
    if (input$d1_metric == "Taxpayers") "Taxpayers Distribution"
    else if (input$d1_metric == "Avg Invoices") "Average Invoices Distribution"
    else "Cash Paid Distribution (Cr)"
  })
  
  output$d1_bar_chart <- renderPlotly({
    df <- d1_data_filtered()
    
    slab_order <- c(
      "Upto 5 Lakhs", "5 to 10 Lakhs", "10 to 20 Lakhs", "20 to 30 Lakhs", "30 to 40 Lakhs",
      "40 to 50 Lakhs", "50 to 70 Lakhs", "70 Lakh to 1 Crore", "1 Crore to 1.5 Crores",
      "1.5 Crores to 2 Crores", "2 Crores to 3 Crores", "3 Crores to 4 Crores",
      "4 Crores to 5 Crores", "5 Crores to 8 Crores", "8 Crores to 10 Crores",
      "10 Crores to 20 Crores", "20 Crores to 50 Crores", "50 Crores to 100 Crores",
      "100 Crores to 500 Crores", "Above 500 Crores"
    )
    
    df_complete <- data.frame(turnover_slab = slab_order) %>%
      left_join(df, by = "turnover_slab") %>%
      mutate(turnover_slab = factor(turnover_slab, levels = slab_order))
    
    y_val <- if (input$d1_metric == "Taxpayers") { df_complete$taxpayers }
    else if (input$d1_metric == "Avg Invoices") { df_complete$avg_invoices }
    else { df_complete$cash_crores }
    
    y_val[is.na(y_val)] <- 0
    
    max_val <- max(y_val, na.rm = TRUE)
    if (is.infinite(max_val) || max_val <= 0) max_val <- 100
    
    tick_vals <- pretty(c(0, max_val * 1.3), n = 6)
    x_range <- c(0, max(tick_vals))
    
    if (input$d1_metric %in% c("Taxpayers", "Avg Invoices")) {
      if (max_val >= 100000) {
        tick_text <- ifelse(tick_vals == 0, "0", paste0(tick_vals / 100000, " Lakh"))
      } else {
        tick_text <- scales::comma(tick_vals)
      }
    } else {
      tick_text <- ifelse(tick_vals == 0, "0", paste0(scales::comma(tick_vals), " Cr"))
    }
    
    bar_text <- ifelse(y_val == 0, "", scales::comma(round(y_val, 2)))
    
    plot_ly(x = y_val, y = df_complete$turnover_slab, type = 'bar', orientation = 'h',
            marker = list(color = '#3b82f6'),
            text = bar_text,
            textposition = 'outside',
            textfont = list(color = '#111827'),
            cliponaxis = FALSE,
            hoverinfo = 'none') %>%
      layout(
        yaxis = list(title = "", autorange = "reversed", showgrid = FALSE),
        xaxis = list(
          title = "",
          showgrid = TRUE,
          gridcolor = '#e5e7eb',
          zeroline = FALSE,
          range = x_range,
          tickmode = "array",
          tickvals = tick_vals,
          ticktext = tick_text
        ),
        plot_bgcolor = 'rgba(0,0,0,0)',
        paper_bgcolor = 'rgba(0,0,0,0)',
        margin = list(l = 150, r = 50, t = 10, b = 20)
      ) %>% config(displayModeBar = FALSE)
  })
  
  output$d1_dl_ui <- renderUI({
    downloadButton("d1_download_table_exec", "Download CSV", class = "btn-primary btn-sm")
  })
  
  output$d1_data_table_exec <- renderDT({
    df <- d1_data_filtered()
    
    slab_order <- c(
      "Upto 5 Lakhs", "5 to 10 Lakhs", "10 to 20 Lakhs", "20 to 30 Lakhs", "30 to 40 Lakhs",
      "40 to 50 Lakhs", "50 to 70 Lakhs", "70 Lakh to 1 Crore", "1 Crore to 1.5 Crores",
      "1.5 Crores to 2 Crores", "2 Crores to 3 Crores", "3 Crores to 4 Crores",
      "4 Crores to 5 Crores", "5 Crores to 8 Crores", "8 Crores to 10 Crores",
      "10 Crores to 20 Crores", "20 Crores to 50 Crores", "50 Crores to 100 Crores",
      "100 Crores to 500 Crores", "Above 500 Crores"
    )
    
    df_clean <- data.frame(turnover_slab = slab_order) %>%
      left_join(df, by = "turnover_slab") %>%
      select(
        `Turnover Slab` = turnover_slab,
        Taxpayers = taxpayers,
        `Avg Invoices per Taxpayer` = avg_invoices,
        `Cash Paid (Cr)` = cash_crores,
        `Taxpayer Share (%)` = taxpayer_share,
        `Tax Share (%)` = tax_share,
        `Invoice Share (%)` = invoice_share,
        `Tax per Taxpayer (Rs)` = tax_per_taxpayer,
        `Tax per Invoice (Rs)` = tax_per_invoice
      ) %>%
      mutate(across(where(is.numeric), ~round(.x, 2)))
    
    df_clean[is.na(df_clean)] <- 0
    
    datatable(
      df_clean,
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        dom = 'tp'
      ),
      rownames = FALSE
    )
  })
  
  output$d1_download_table_exec <- downloadHandler(
    filename = function() { paste0("GST_Turnover_Data_", input$d1_year, ".csv") },
    content = function(file) {
      df <- d1_data_filtered()
      
      slab_order <- c(
        "Upto 5 Lakhs", "5 to 10 Lakhs", "10 to 20 Lakhs", "20 to 30 Lakhs", "30 to 40 Lakhs",
        "40 to 50 Lakhs", "50 to 70 Lakhs", "70 Lakh to 1 Crore", "1 Crore to 1.5 Crores",
        "1.5 Crores to 2 Crores", "2 Crores to 3 Crores", "3 Crores to 4 Crores",
        "4 Crores to 5 Crores", "5 Crores to 8 Crores", "8 Crores to 10 Crores",
        "10 Crores to 20 Crores", "20 Crores to 50 Crores", "50 Crores to 100 Crores",
        "100 Crores to 500 Crores", "Above 500 Crores"
      )
      
      df_clean <- data.frame(turnover_slab = slab_order) %>%
        left_join(df, by = "turnover_slab") %>%
        select(
          `Turnover Slab` = turnover_slab,
          Year = year,
          Taxpayers = taxpayers,
          `Avg Invoices per Taxpayer` = avg_invoices,
          `Cash Paid (Cr)` = cash_crores,
          `Taxpayer Share (%)` = taxpayer_share,
          `Tax Share (%)` = tax_share,
          `Invoice Share (%)` = invoice_share,
          `Tax per Taxpayer (Rs)` = tax_per_taxpayer,
          `Tax per Invoice (Rs)` = tax_per_invoice
        ) %>%
        mutate(across(where(is.numeric), ~round(.x, 2)))
      
      df_clean[is.na(df_clean)] <- 0
      write.csv(df_clean, file, row.names = FALSE)
    }
  )
  
  # ---------------- Dashboard 2 server logic (Revenue) ----------------
  output$d2_dl_ui <- renderUI({
    downloadButton("d2_dl_real", "Download CSV", class = "btn-primary btn-sm")
  })
  
  output$d2_dl_real <- downloadHandler(
    filename = function() { paste0("GST_Revenue_Collection_", Sys.Date(), ".csv") },
    content = function(file) {
      if(nrow(long)>0) {
        df_export <- long %>%
          select(date, fy, month = mon_lbl, indicator, value, yoy_growth = yoy) %>%
          arrange(desc(date), indicator)
      } else {
        df_export <- tibble()
      }
      write.csv(df_export, file, row.names = FALSE)
    }
  )
  
  output$t1_dl_ui <- renderUI({
    downloadButton("t1_dl", "Download CSV", class = "btn btn-outline-secondary btn-sm")
  })
  output$t1_dl <- downloadHandler(
    filename = function() { paste0("Indicator_Values_", Sys.Date(), ".csv") },
    content = function(file) {
      d <- s1()
      df <- data.frame(Month = mon_year(d$date), `Financial year` = d$fy,
                       `Value (Rs Cr)` = d$value, `YoY growth (%)` = d$yoy, check.names = FALSE)
      write.csv(df, file, row.names = FALSE)
    }
  )
  
  output$t2_dl_ui <- renderUI({
    downloadButton("t2_dl", "Download CSV", class = "btn btn-outline-secondary btn-sm")
  })
  output$t2_dl <- downloadHandler(
    filename = function() { paste0("YoY_Growth_", Sys.Date(), ".csv") },
    content = function(file) {
      d <- s2()
      df <- data.frame(Month = mon_year(d$date), `Financial year` = d$fy,
                       `Value (Rs Cr)` = d$value, `Same month last year (Rs Cr)` = d$prev,
                       `YoY growth (%)` = d$yoy, check.names = FALSE)
      write.csv(df, file, row.names = FALSE)
    }
  )
  
  output$t3_dl_ui <- renderUI({
    downloadButton("t3_dl", "Download CSV", class = "btn btn-outline-secondary btn-sm")
  })
  output$t3_dl <- downloadHandler(
    filename = function() { paste0("Ratios_Data_", Sys.Date(), ".csv") },
    content = function(file) {
      tw <- rat_long %>%
        mutate(lbl = unname(RATIO_LABELS[ratio_id])) %>%
        select(date, lbl, value) %>%
        pivot_wider(names_from = lbl, values_from = value) %>%
        arrange(date)
      df <- as.data.frame(tw, check.names = FALSE)
      if(nrow(df)>0) {
        df$date <- mon_year(df$date)
        names(df)[1] <- "Month"
      }
      write.csv(df, file, row.names = FALSE)
    }
  )
  
  output$t4_dl_ui <- renderUI({
    downloadButton("t4_dl", "Download CSV", class = "btn btn-outline-secondary btn-sm")
  })
  output$t4_dl <- downloadHandler(
    filename = function() { paste0("Net_Revenue_Share_", Sys.Date(), ".csv") },
    content = function(file) {
      df <- as.data.frame(share_w)
      if(nrow(df)>0) {
        df$date <- mon_year(df$date)
        names(df) <- c("Month", "CGST (%)", "SGST (%)", "IGST (%)", "CESS (%)")
      }
      write.csv(df, file, row.names = FALSE)
    }
  )
  
  s1 <- reactive({
    req(input$ind1)
    d <- long %>% filter(indicator == input$ind1, !is.na(value)) %>% arrange(date)
    validate(need(nrow(d) > 0, "No data for this indicator."))
    d$txt <- fmt_inr(d$value)
    d
  })
  
  output$kpi1_dash2 <- renderUI({
    d <- s1()
    last <- d[nrow(d), ]
    n   <- sum(d$fy_start == last$fy_start)
    cur <- sum(d$value[d$fy_start == last$fy_start])
    pri <- d[d$fy_start == last$fy_start - 1 & d$fm <= n, ]
    fy_chg <- if (nrow(pri) == n && sum(pri$value) > 0) 100 * (cur / sum(pri$value) - 1) else NA_real_
    hi <- d[which.max(d$value), ]
    fluidRow(
      valueBox(fmt_inr(last$value), paste("Latest month:", mon_year(last$date)),
               icon = icon("calendar"), color = "blue", width = 3),
      valueBox(fmt_pct(last$yoy), "Growth vs same month last year",
               icon = icon("chart-line"),
               color = if (is.na(last$yoy) || last$yoy >= 0) "green" else "red", width = 3),
      valueBox(fmt_inr(cur), paste0(last$fy, " total (", n, " months), ", fmt_pct(fy_chg), " vs prior year"),
               icon = icon("coins"), color = "purple", width = 3),
      valueBox(fmt_inr(hi$value), paste("Highest month:", mon_year(hi$date)),
               icon = icon("trophy"), color = "yellow", width = 3)
    )
  })
  
  output$p1_timeline <- renderPlotly({
    d <- s1()
    fys <- sort(unique(d$fy_start))
    shapes <- lapply(seq_along(fys), function(i) {
      if (i %% 2 == 1) return(NULL)
      di <- d[d$fy_start == fys[i], ]
      list(type = "rect", xref = "x", yref = "paper",
           x0 = as.character(min(di$date) - 15), x1 = as.character(max(di$date) + 15),
           y0 = 0, y1 = 1, fillcolor = "rgba(93,173,226,0.10)", line = list(width = 0), layer = "below")
    })
    shapes <- Filter(Negate(is.null), shapes)
    fy_ann <- lapply(fys, function(f) {
      di <- d[d$fy_start == f, ]
      list(x = as.character(min(di$date) + (max(di$date) - min(di$date)) / 2), y = 1.06,
           xref = "x", yref = "paper", text = di$fy[1], showarrow = FALSE,
           font = list(size = 12, color = "#7F8C8D"))
    })
    hi <- d[which.max(d$value), ]; lo <- d[which.min(d$value), ]
    pk <- list(
      list(x = as.character(hi$date), y = hi$value, text = paste("Highest:", hi$txt),
           showarrow = TRUE, arrowhead = 2, ax = 0, ay = -45, font = list(color = "#27AE60")),
      list(x = as.character(lo$date), y = lo$value, text = paste("Lowest:", lo$txt),
           showarrow = TRUE, arrowhead = 2, ax = 0, ay = 45, font = list(color = "#E74C3C"))
    )
    
    # --- NEW: Policy Marker Shapes and Annotations ---
    pm_in_range <- policy_markers[policy_markers$date >= min(d$date) & policy_markers$date <= max(d$date), ]
    pm_shapes <- lapply(seq_len(nrow(pm_in_range)), function(i) {
      list(
        type = "line", xref = "x", yref = "paper",
        x0 = as.character(pm_in_range$date[i]), x1 = as.character(pm_in_range$date[i]),
        y0 = 0, y1 = 1, line = list(dash = "dot", color = "#E67E22", width = 1.5)
      )
    })
    pm_anns <- lapply(seq_len(nrow(pm_in_range)), function(i) {
      list(
        x = as.character(pm_in_range$date[i]), y = 0.95,
        xref = "x", yref = "paper", text = pm_in_range$event[i],
        showarrow = FALSE, font = list(size = 10, color = "#E67E22"), textangle = -90, xanchor = "right"
      )
    })
    
    all_shapes <- c(shapes, pm_shapes)
    all_anns <- c(fy_ann, pk, pm_anns)
    
    plot_ly(d, x = ~date, y = ~value, type = "scatter", mode = "lines+markers",
            line = list(color = "#2E86C1", width = 3, shape = "spline", smoothing = 0.6),
            marker = list(color = "#2E86C1", size = 7, line = list(color = "white", width = 1.5)),
            text = ~txt, hovertemplate = "%{x|%b %Y}<br>%{text}<extra></extra>") %>%
      base_layout(shapes = all_shapes, annotations = all_anns,
                  xaxis = list(title = "", tickformat = "%b-%y", dtick = "M1", tickangle = -60),
                  yaxis = list(title = paste0("Value (", RS, " Cr)"), tickformat = ",.0f")) %>%
      cfg()
  })
  
  output$p1_race <- renderPlotly({
    d <- s1()
    fys <- sort(unique(d$fy))
    pal <- c("#B0BEC5", "#5DADE2", "#E74C3C", "#27AE60", "#8E44AD")[seq_along(fys)]
    p <- plot_ly()
    for (i in seq_along(fys)) {
      di <- d[d$fy == fys[i], ]
      last <- i == length(fys)
      p <- add_trace(p, data = di, x = ~mon_lbl, y = ~value, type = "scatter", mode = "lines+markers",
                     name = fys[i], text = ~txt,
                     line = list(color = pal[i], width = if (last) 4 else 2),
                     marker = list(color = pal[i], size = if (last) 9 else 6),
                     hovertemplate = paste0(fys[i], "<br>%{x}: %{text}<extra></extra>"))
    }
    p %>% base_layout(xaxis = list(title = "", categoryorder = "array", categoryarray = MONTH_ORDER),
                      yaxis = list(title = paste0("Value (", RS, " Cr)"), tickformat = ",.0f"),
                      legend = list(orientation = "h", y = -0.15)) %>% cfg()
  })
  
  output$p1_heat <- renderPlotly({
    d <- s1()
    mat <- fy_matrix(d, "value")
    heat_plot(mat, txt_matrix(mat, fmt_num), SEQ_SCALE)
  })
  
  output$t1 <- renderDT({
    d <- s1()
    df <- data.frame(Month = mon_year(d$date), `Financial year` = d$fy,
                     `Value (Rs Cr)` = d$value, `YoY growth (%)` = d$yoy, check.names = FALSE)
    datatable(df, rownames = FALSE, options = list(pageLength = 12, dom = "tp")) %>%
      formatRound(c("Value (Rs Cr)", "YoY growth (%)"), 1)
  })
  
  s2 <- reactive({
    req(input$ind2)
    d <- long %>% filter(indicator == input$ind2, !is.na(yoy)) %>% arrange(date)
    validate(need(nrow(d) > 0, "Growth is not available for this indicator (needs a positive value 12 months earlier)."))
    d
  })
  
  output$p2_gauge <- renderPlotly({
    d <- s2()
    last <- d[nrow(d), ]
    prev <- if (nrow(d) > 1) d$yoy[nrow(d) - 1] else NA_real_
    lo <- min(0, floor(min(d$yoy) / 5) * 5)
    hi <- ceiling(max(d$yoy) / 5) * 5 + 5
    mode <- if (is.na(prev)) "gauge+number" else "gauge+number+delta"
    plot_ly(type = "indicator", mode = mode, value = last$yoy,
            title = list(text = paste("YoY growth,", mon_year(last$date)), font = list(size = 14)),
            number = list(suffix = "%", valueformat = ".1f"),
            delta = list(reference = if (is.na(prev)) 0 else prev, valueformat = ".1f", suffix = " pp vs last month"),
            gauge = list(axis = list(range = list(lo, hi)), bar = list(color = "#2E86C1"),
                         steps = list(list(range = c(lo, 0), color = "#F5B7B1"),
                                      list(range = c(0, hi), color = "#D5F5E3")))) %>%
      layout(margin = list(l = 25, r = 25, t = 60, b = 10), paper_bgcolor = "rgba(0,0,0,0)") %>% cfg()
  })
  
  output$kpi2_dash2 <- renderUI({
    d <- s2()
    last <- d[nrow(d), ]
    cur <- d[d$fy_start == last$fy_start, ]
    best <- d[which.max(d$yoy), ]; worst <- d[which.min(d$yoy), ]
    fluidRow(
      valueBox(fmt_pct(mean(cur$yoy)), paste("Average monthly growth,", last$fy),
               icon = icon("chart-line"), color = "blue", width = 4),
      valueBox(fmt_pct(best$yoy), paste("Fastest:", mon_year(best$date)),
               icon = icon("trophy"), color = "green", width = 4),
      valueBox(fmt_pct(worst$yoy), paste("Slowest:", mon_year(worst$date)),
               icon = icon("arrow-down"), color = if (worst$yoy < 0) "red" else "yellow", width = 4)
    )
  })
  
  output$p2_bars <- renderPlotly({
    d <- s2()
    avg <- mean(d$yoy)
    cols <- ifelse(d$yoy >= 0, "#27AE60", "#E74C3C")
    plot_ly(d, x = ~date, y = ~yoy, type = "bar", marker = list(color = cols),
            text = ~sprintf("%.1f%%", yoy), textposition = "outside", cliponaxis = FALSE,
            hovertemplate = "%{x|%b %Y}<br>YoY: %{text}<extra></extra>") %>%
      base_layout(shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = avg, y1 = avg,
                                     line = list(dash = "dot", color = "#566573", width = 2))),
                  annotations = list(list(xref = "paper", x = 1, y = avg, xanchor = "right", yanchor = "bottom",
                                          text = paste("Average", sprintf("%.1f%%", avg)), showarrow = FALSE,
                                          font = list(color = "#566573"))),
                  xaxis = list(title = "", tickformat = "%b-%y", dtick = "M1", tickangle = -60),
                  yaxis = list(title = "YoY growth (%)", ticksuffix = "%", zeroline = TRUE)) %>% cfg()
  })
  
  output$p2_heat <- renderPlotly({
    d <- s2()
    mat <- fy_matrix(d, "yoy")
    heat_plot(mat, txt_matrix(mat, function(x) sprintf("%.1f%%", x)), DIV_SCALE, diverging = TRUE)
  })
  
  output$p2_rank <- renderPlotly({
    req(input$mon2)
    d <- long %>% filter(indicator %in% HEADLINE, date == as.Date(input$mon2), !is.na(yoy))
    validate(need(nrow(d) > 0, "No growth data for this month."))
    d$label <- pretty_ind(d$indicator)
    d <- d[order(d$yoy), ]
    d$label <- factor(d$label, levels = d$label)
    plot_ly(d, y = ~label, x = ~yoy, type = "bar", orientation = "h",
            marker = list(color = ifelse(d$yoy >= 0, "#27AE60", "#E74C3C")),
            text = ~sprintf("%.1f%%", yoy), textposition = "outside", cliponaxis = FALSE,
            hovertemplate = "%{y}<br>YoY: %{text}<extra></extra>") %>%
      base_layout(margin = list(l = 190, r = 40, t = 20, b = 50),
                  xaxis = list(title = paste("YoY growth,", mon_year(as.Date(input$mon2))), ticksuffix = "%"),
                  yaxis = list(title = "")) %>% cfg()
  })
  
  output$t2 <- renderDT({
    d <- s2()
    df <- data.frame(Month = mon_year(d$date), `Financial year` = d$fy,
                     `Value (Rs Cr)` = d$value, `Same month last year (Rs Cr)` = d$prev,
                     `YoY growth (%)` = d$yoy, check.names = FALSE)
    datatable(df, rownames = FALSE, options = list(pageLength = 12, dom = "tp")) %>%
      formatRound(c("Value (Rs Cr)", "Same month last year (Rs Cr)", "YoY growth (%)"), 1)
  })
  
  r3 <- reactive({
    req(input$ratio3)
    d <- rat_long %>% filter(ratio_id == input$ratio3, !is.na(value)) %>% arrange(date)
    validate(need(nrow(d) > 0, "No data for this ratio."))
    d$txt <- sprintf("%.1f%%", d$value)
    d
  })
  
  output$p3_gauge <- renderPlotly({
    d <- r3(); req(input$mon3)
    dt <- as.Date(input$mon3)
    sel <- d[d$date == dt, ]
    validate(need(nrow(sel) == 1, "No value for this month."))
    prev_dt <- seq(dt, by = "-1 year", length.out = 2)[2]
    pr <- d[d$date == prev_dt, ]
    lo <- min(0, floor(min(d$value) / 10) * 10)
    mode <- if (nrow(pr) == 1) "gauge+number+delta" else "gauge+number"
    plot_ly(type = "indicator", mode = mode, value = sel$value,
            title = list(text = mon_year(dt), font = list(size = 14)),
            number = list(suffix = "%", valueformat = ".1f"),
            delta = list(reference = if (nrow(pr) == 1) pr$value else 0, valueformat = ".1f", suffix = " pp vs last year"),
            gauge = list(axis = list(range = list(lo, 100)), bar = list(color = "#2E86C1"),
                         threshold = list(line = list(color = "#566573", width = 3), value = mean(d$value)))) %>%
      layout(margin = list(l = 25, r = 25, t = 60, b = 10), paper_bgcolor = "rgba(0,0,0,0)") %>% cfg()
  })
  
  output$kpi3_dash2 <- renderUI({
    d <- r3()
    hi <- d[which.max(d$value), ]; lo <- d[which.min(d$value), ]
    fluidRow(
      valueBox(fmt_pct(mean(d$value), sign = FALSE), "Average over all months",
               icon = icon("percent"), color = "blue", width = 4),
      valueBox(fmt_pct(hi$value, sign = FALSE), paste("Highest:", mon_year(hi$date)),
               icon = icon("trophy"), color = "green", width = 4),
      valueBox(fmt_pct(lo$value, sign = FALSE), paste("Lowest:", mon_year(lo$date)),
               icon = icon("arrow-down"), color = "yellow", width = 4)
    )
  })
  
  output$p3_lolli <- renderPlotly({
    d <- r3()
    avg <- mean(d$value, na.rm = TRUE)
    
    plot_ly(d, x = ~date, y = ~value, type = "scatter", mode = "lines+markers",
            name = "Ratio",
            line = list(color = "#3498DB", width = 3, shape = "spline", smoothing = 0.4),
            marker = list(color = "#2C3E50", size = 7),
            fill = 'tozeroy', fillcolor = "rgba(52, 152, 219, 0.15)",
            text = ~txt,
            hovertemplate = "<b>%{x|%b %Y}</b><br>Ratio: %{text}<extra></extra>") %>%
      base_layout(
        shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = avg, y1 = avg,
                           line = list(dash = "dash", color = "#E67E22", width = 2))),
        annotations = list(list(xref = "paper", x = 1, y = avg, xanchor = "right", yanchor = "bottom",
                                text = paste("Average:", sprintf("%.1f%%", avg)), showarrow = FALSE,
                                font = list(color = "#E67E22", size = 12))),
        xaxis = list(title = "", tickformat = "%b-%y", dtick = "M1", tickangle = -60),
        yaxis = list(title = "Ratio (%)", ticksuffix = "%", autorange = TRUE),
        showlegend = FALSE
      ) %>% cfg()
  })
  
  RAD_LAB <- c(r_cgst = "CGST", r_sgst = "SGST", r_igst = "IGST", r_cess = "CESS")
  radar_vals <- function(dt) {
    v <- rat_long[rat_long$date == dt & rat_long$ratio_id %in% names(RAD_LAB), ]
    v[match(names(RAD_LAB), v$ratio_id), ]
  }
  
  output$p3_bar_comp <- renderPlotly({
    req(input$mon3)
    dt <- as.Date(input$mon3)
    prev_dt <- seq(dt, by = "-1 year", length.out = 2)[2]
    a <- radar_vals(dt)
    validate(need(any(!is.na(a$value)), "No data for this month."))
    b <- if (prev_dt %in% ALL_DATES) radar_vals(prev_dt) else NULL
    
    df_a <- data.frame(Component = unname(RAD_LAB), Ratio = a$value, Period = mon_year(dt))
    if (!is.null(b)) {
      df_b <- data.frame(Component = unname(RAD_LAB), Ratio = b$value, Period = mon_year(prev_dt))
      plot_df <- rbind(df_b, df_a)
    } else {
      plot_df <- df_a
    }
    
    plot_df$Period <- factor(plot_df$Period, levels = unique(plot_df$Period))
    
    plot_ly(plot_df, x = ~Component, y = ~Ratio, color = ~Period, type = 'bar',
            colors = c("#B0BEC5", "#2E86C1"),
            text = ~sprintf("%.1f%%", Ratio), textposition = 'auto',
            hovertemplate = "%{x} (%{data.name}): %{y:.1f}%<extra></extra>") %>%
      layout(barmode = 'group',
             yaxis = list(title = "Net / Gross Ratio (%)", ticksuffix = "%", range = c(0, 100)),
             xaxis = list(title = ""),
             legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.1),
             paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") %>% cfg()
  })
  
  output$p3_heat <- renderPlotly({
    d <- r3()
    mat <- fy_matrix(d, "value")
    heat_plot(mat, txt_matrix(mat, function(x) sprintf("%.1f%%", x)), SEQ_SCALE)
  })
  
  output$t3 <- renderDT({
    tw <- rat_long %>%
      mutate(lbl = unname(RATIO_LABELS[ratio_id])) %>%
      select(date, lbl, value) %>%
      pivot_wider(names_from = lbl, values_from = value) %>%
      arrange(date)
    df <- as.data.frame(tw, check.names = FALSE)
    if(nrow(df)>0) df$date <- mon_year(df$date)
    names(df)[1] <- "Month"
    datatable(df, rownames = FALSE, options = list(pageLength = 12, dom = "tp", scrollX = TRUE)) %>%
      formatRound(names(df)[-1], 1)
  })
  
  vals4 <- reactive({
    req(input$mon4)
    nr <- W[W$date == as.Date(input$mon4), ]
    validate(need(nrow(nr) == 1, "No data for this month."))
    list(
      net = c(CGST = nr$Net_Revenue_CGST, SGST = nr$Net_Revenue_SGST,
              IGST = nr$Net_Revenue_IGST, CESS = nr$Net_Revenue_CESS),
      leaves = c(IGST_dom = nr$Net_Domestic_IGST, IGST_imp = nr$Net_IGST_Revenue_IGST,
                 CESS_dom = nr$Net_Domestic_CESS, CESS_imp = nr$Net_IGST_Revenue_CESS),
      total = nr$Total_Net_GST_Revenue
    )
  })
  
  output$sum4 <- renderUI({
    x <- vals4(); v <- x$net
    sh <- sdiv(v, x$total)
    rows <- lapply(names(v), function(k) {
      div(class = "sumrow",
          span(class = "dot", style = paste0("background:", COMP_COL[[k]])),
          span(class = "nm", k), span(class = "amt", fmt_inr(v[[k]])),
          span(class = "pc", fmt_pct(sh[[k]], sign = FALSE)))
    })
    tagList(
      h4(paste("Net GST revenue,", mon_year(as.Date(input$mon4)))),
      h3(fmt_inr(x$total)),
      rows,
      if (any(v < 0)) p(style = "color:#7f8c8d;font-size:12px;margin-top:8px;",
                        "A component is negative this month because refunds exceeded collections. The sunburst shows it as zero.")
    )
  })
  
  output$p4_sun <- renderPlotly({
    x <- vals4()
    lf <- pmax(x$leaves, 0)
    cg <- max(x$net[["CGST"]], 0); sg <- max(x$net[["SGST"]], 0)
    ig <- lf[["IGST_dom"]] + lf[["IGST_imp"]]; ce <- lf[["CESS_dom"]] + lf[["CESS_imp"]]
    tot <- cg + sg + ig + ce
    validate(need(tot > 0, "Nothing to draw for this month."))
    plot_ly(type = "sunburst",
            ids     = c("Net", "CGST", "SGST", "IGST", "CESS", "IGST-dom", "IGST-imp", "CESS-dom", "CESS-imp"),
            labels  = c("Net GST", "CGST", "SGST", "IGST", "CESS", "Domestic", "Imports", "Domestic", "Imports"),
            parents = c("", "Net", "Net", "Net", "Net", "IGST", "IGST", "CESS", "CESS"),
            values  = c(tot, cg, sg, ig, ce, lf[["IGST_dom"]], lf[["IGST_imp"]], lf[["CESS_dom"]], lf[["CESS_imp"]]),
            branchvalues = "total",
            marker = list(colors = c("#34495E", COMP_COL[["CGST"]], COMP_COL[["SGST"]], COMP_COL[["IGST"]],
                                     COMP_COL[["CESS"]], "#F8C471", "#F5B041", "#BB8FCE", "#A569BD")),
            hovertemplate = "%{label}<br>%{value:,.0f} Cr (%{percentRoot:.1%} of net)<extra></extra>") %>%
      layout(margin = list(l = 10, r = 10, t = 10, b = 10), paper_bgcolor = "rgba(0,0,0,0)") %>% cfg()
  })
  
  output$p4_time <- renderPlotly({
    d <- share_long[!is.na(share_long$share), ]
    d$txt <- sprintf("%.1f%%", d$share)
    if (identical(input$view4, "line")) {
      p <- plot_ly(d, x = ~date, y = ~share, color = ~comp, colors = COMP_COL, type = "scatter",
                   mode = "lines+markers", text = ~txt,
                   hovertemplate = "%{x|%b %Y}<br>%{fullData.name}: %{text}<extra></extra>")
      p %>% base_layout(xaxis = list(title = "", tickformat = "%b-%y", dtick = "M1", tickangle = -60),
                        yaxis = list(title = "Share in net revenue (%)", ticksuffix = "%"),
                        legend = list(orientation = "h", y = -0.25)) %>% cfg()
    } else {
      p <- plot_ly(d, x = ~date, y = ~share, color = ~comp, colors = COMP_COL, type = "bar", text = ~txt,
                   hovertemplate = "%{x|%b %Y}<br>%{fullData.name}: %{text}<extra></extra>")
      p %>% base_layout(barmode = "relative",
                        xaxis = list(title = "", tickformat = "%b-%y", dtick = "M1", tickangle = -60),
                        yaxis = list(title = "Share in net revenue (%)", ticksuffix = "%"),
                        legend = list(orientation = "h", y = -0.25)) %>% cfg()
    }
  })
  
  output$t4 <- renderDT({
    df <- as.data.frame(share_w)
    if(nrow(df)>0) {
      df$date <- mon_year(df$date)
      names(df) <- c("Month", "CGST (%)", "SGST (%)", "IGST (%)", "CESS (%)")
    }
    datatable(df, rownames = FALSE, options = list(pageLength = 12, dom = "tp")) %>%
      formatRound(names(df)[-1], 1)
  })
  
  # ---- DASHBOARD 2: Pre-GST Revenue Server Logic ----
  output$pre_gst_tbl <- renderDT({
    req(nrow(pre_gst_data) > 0)
    datatable(pre_gst_data,
              rownames = FALSE,
              options = list(pageLength = 15, scrollX = TRUE, dom = 'tp')) %>%
      formatRound(columns = pre_gst_years, digits = 2)
  })
  
  output$pre_gst_bar <- renderPlotly({
    req(nrow(pre_gst_data) > 0, input$pre_gst_state)
    
    if (input$pre_gst_state == "All States (Compare)") {
      req(input$pre_gst_year)
      plot_df <- pre_gst_data %>%
        select(State = `Name of State/UT`, Value = !!sym(input$pre_gst_year)) %>%
        filter(!is.na(Value)) %>%
        arrange(desc(Value))
      
      plot_ly(plot_df, x = ~reorder(State, -Value), y = ~Value, type = 'bar',
              marker = list(color = '#2E86C1'),
              hovertemplate = paste0("<b>%{x}</b><br>", input$pre_gst_year, ": %{y:,.2f} Cr<extra></extra>")) %>%
        layout(
          xaxis = list(title = "", tickangle = -45),
          yaxis = list(title = paste("Revenue (Rs Crore) -", input$pre_gst_year)),
          margin = list(b = 120),
          paper_bgcolor = "rgba(0,0,0,0)",
          plot_bgcolor = "rgba(0,0,0,0)"
        ) %>% cfg()
      
    } else {
      # Trend for a single state across all years
      plot_df <- pre_gst_data %>%
        filter(`Name of State/UT` == input$pre_gst_state) %>%
        select(all_of(pre_gst_years)) %>%
        pivot_longer(cols = everything(), names_to = "Year", values_to = "Value") %>%
        filter(!is.na(Value))
      
      plot_ly(plot_df, x = ~Year, y = ~Value, type = 'bar',
              marker = list(color = '#E67E22'), # Orange color to visually distinguish single-state mode
              hovertemplate = paste0("<b>", input$pre_gst_state, "</b><br>%{x}: %{y:,.2f} Cr<extra></extra>")) %>%
        layout(
          xaxis = list(title = "", tickangle = -45),
          yaxis = list(title = "Revenue (Rs Crore)"),
          title = list(text = paste("Year-wise Pre-GST Revenue:", input$pre_gst_state), font = list(size = 14)),
          margin = list(b = 80),
          paper_bgcolor = "rgba(0,0,0,0)",
          plot_bgcolor = "rgba(0,0,0,0)"
        ) %>% cfg()
    }
  })
  
  output$pre_gst_dl <- downloadHandler(
    filename = function() { paste0("Pre_GST_Revenue_Data_", Sys.Date(), ".csv") },
    content = function(file) { write.csv(pre_gst_data, file, row.names = FALSE) }
  )
  
  # ---- DASHBOARD 3 SERVER LOGIC (Trade / E-Way Bill Pulse) ----
  output$d3_dl_ui <- renderUI({
    downloadButton("d3_dl_real", "Download CSV", class = "btn-primary btn-sm")
  })
  
  output$d3_dl_real <- downloadHandler(
    filename = function() { paste0("Eway_Bill_Data_", Sys.Date(), ".csv") },
    content = function(file) { write.csv(eway_d, file, row.names = FALSE) }
  )
  
  output$eway_stats <- renderUI({
    tagList(
      fluidRow(
        valueBox(eway_cnt(eway_gen[eway_N]), paste("E-way bills in", if(length(eway_last$label)>0) eway_last$label else ""), icon = icon("file-invoice"), color = "light-blue", width=3),
        valueBox(sprintf("%.1f%%", if(length(eway_N)>0 && eway_N>12) (eway_gen[eway_N]/eway_gen[eway_N - 12] - 1)*100 else NA), "Change vs last year", icon = icon("percent"), color = "teal", width=3),
        valueBox(sprintf("Rs %.1f L Cr", if(length(eway_last$vi)>0) (eway_last$vi + eway_last$vo)/1e5 else NA), paste("Value moved,", if(length(eway_last$label)>0) eway_last$label else ""), icon = icon("rupee-sign"), color = "green", width=3),
        valueBox(sprintf("%.0f%%", if(length(eway_last$bi)>0) eway_last$bi/eway_gen[eway_N]*100 else NA), "Moving within state", icon = icon("truck"), color = "orange", width=3)
      ),
      fluidRow(
        valueBox(if(length(eway_last$si)>0) eway_cnt(eway_last$si) else NA, "Local Suppliers (Intra)", icon = icon("users"), color = "purple", width=4),
        valueBox(if(length(eway_last$so)>0) eway_cnt(eway_last$so) else NA, "Outward Suppliers (Inter)", icon = icon("boxes-packing"), color = "maroon", width=4),
        valueBox(if(length(eway_last$sn)>0) eway_cnt(eway_last$sn) else NA, "Inward Suppliers (Inter)", icon = icon("building-circle-arrow-right"), color = "navy", width=4)
      )
    )
  })
  
  output$eway_trend_nat <- renderPlotly({
    if(nrow(eway_nat)==0) return(plot_ly())
    
    # --- VISUAL POLICY MARKERS (Bands & Lines) ---
    eway_shapes <- list(
      # COVID Disruption Band (Mar 2020 - May 2020)
      list(type = "rect", xref = "x", yref = "paper", x0 = "2020-03-01", x1 = "2020-05-31",
           y0 = 0, y1 = 1, fillcolor = "rgba(100,116,139,0.25)", line = list(width = 0), layer = "below"),
      
      # Second Wave Disruption Band (Apr 2021 - May 2021)
      list(type = "rect", xref = "x", yref = "paper", x0 = "2021-04-01", x1 = "2021-05-31",
           y0 = 0, y1 = 1, fillcolor = "rgba(100,116,139,0.25)", line = list(width = 0), layer = "below"),
      
      # E-invoicing Start Line (Oct 2020) - Changed to vertical line
      list(type = "line", xref = "x", yref = "paper", x0 = "2020-10-01", x1 = "2020-10-01",
           y0 = 0, y1 = 1, line = list(dash = "dot", color = "#4C1D95", width = 1.5)),
      
      # GST Rate Rationalisation Line (Sep 2025)
      list(type = "line", xref = "x", yref = "paper", x0 = "2025-09-01", x1 = "2025-09-01",
           y0 = 0, y1 = 1, line = list(dash = "dash", color = "#E67E22", width = 1.5))
    )
    
    # If editing eway_trend_st, remember to append the user month selection line:
    # list(type = "line", x0 = cd, x1 = cd, y0 = 0, y1 = 1, yref = "paper", line = list(dash = "dot", color = "#999", width = 2))
    
    eway_anns <- list(
      # Pushed to the top of the chart to clear the dip
      list(x = "2020-04-15", y = 0.95, xref = "x", yref = "paper", text = "COVID",
           showarrow = FALSE, font = list(color = "#64748B", size = 11, weight = "bold"), xanchor = "center"),
      
      # Pushed to the top and centered in its band
      list(x = "2021-05-01", y = 0.95, xref = "x", yref = "paper", text = "Second covid wave",
           showarrow = FALSE, font = list(color = "#64748B", size = 11, weight = "bold"), xanchor = "center"),
      
      # Staggered slightly lower than the COVID text so they don't crowd the top margin
      list(x = "2020-10-01", y = 0.85, xref = "x", yref = "paper", text = "E-invoicing: ₹500 Cr to ₹5 Cr",
           showarrow = FALSE, font = list(color = "#4C1D95", size = 11, weight = "bold"), xanchor = "left", xshift = 6),
      
      # Pushed to the bottom of the chart because the green line is too high here
      list(x = "2025-08-15", y = 0.1, xref = "x", yref = "paper", text = "GST rate change",
           showarrow = FALSE, textangle = 0, xanchor = "right", font = list(color = "#E67E22", size = 11), xshift = -6)
    )
    
    plot_ly(eway_nat, x = ~date) |>
      add_lines(y = ~bi/1e7, name = "Local (within state)", line = list(color = "#0f766e", width = 2.5)) |>
      add_lines(y = ~bo/1e7, name = "Cross-state (outward)", line = list(color = "#f97316", width = 2.5)) |>
      layout(hovermode = "x unified",
             yaxis = list(title = "E-way bills (crore)"),
             xaxis = list(title = ""),
             legend = list(orientation = "h", y = -0.15),
             shapes = eway_shapes,
             annotations = eway_anns)
  })
  
  output$eway_trend_st <- renderPlotly({
    mm <- eway_m();
    if(nrow(eway_d)==0) return(plot_ly())
    st <- eway_d |> filter(state == eway_sel()) |> arrange(date); st$v <- eway_mv(st, input$eway_met)
    cd <- as.Date(paste("01", input$eway_t), "%d %b %Y")
    
    p <- plot_ly(x = ~date) |> add_lines(data = st, y = ~v * mm$sc, name = eway_title_case(eway_sel()), line = list(color = "#0f766e", width = 2.5))
    if (!isTRUE(mm$share)) {
      nn <- eway_nat; nn$v <- eway_mv(nn, input$eway_met)
      p <- p |> add_lines(data = nn, y = ~v * mm$sc, name = "India", line = list(color = "#667085", dash = "dash", width = 2))
    }
    
    # --- VISUAL POLICY MARKERS (Bands & Lines) ---
    eway_shapes <- list(
      list(type = "rect", xref = "x", yref = "paper", x0 = "2020-03-01", x1 = "2020-05-31", y0 = 0, y1 = 1, fillcolor = "rgba(100,116,139,0.25)", line = list(width = 0), layer = "below"),
      list(type = "rect", xref = "x", yref = "paper", x0 = "2021-04-01", x1 = "2021-05-31", y0 = 0, y1 = 1, fillcolor = "rgba(100,116,139,0.25)", line = list(width = 0), layer = "below"),
      list(type = "rect", xref = "x", yref = "paper", x0 = "2020-10-01", x1 = "2023-08-31", y0 = 0.92, y1 = 1, fillcolor = "rgba(76,29,149,0.15)", line = list(color = "rgba(76,29,149,0.4)", width = 1)),
      list(type = "line", xref = "x", yref = "paper", x0 = "2025-09-01", x1 = "2025-09-01", y0 = 0, y1 = 1, line = list(dash = "dash", color = "#E67E22", width = 1.5)),
      # The user month selection line
      list(type = "line", x0 = cd, x1 = cd, y0 = 0, y1 = 1, yref = "paper", line = list(dash = "dot", color = "#999", width = 2))
    )
    
    eway_anns <- list(
      list(x = "2020-04-15", y = 0.15, xref = "x", yref = "paper", text = "COVID", showarrow = FALSE, font = list(color = "#64748B", size = 11)),
      list(x = "2021-05-01", y = 0.35, xref = "x", yref = "paper", text = "Wave 2", showarrow = FALSE, font = list(color = "#64748B", size = 11), xanchor = "left"),
      list(x = "2022-02-15", y = 0.96, xref = "x", yref = "paper", text = "E-invoicing: ₹500 Cr to ₹5 Cr", showarrow = FALSE, font = list(color = "#4C1D95", size = 11)),
      list(x = "2025-08-15", y = 0.85, xref = "x", yref = "paper", text = "GST rate change", showarrow = FALSE, textangle = 0, xanchor = "right", font = list(color = "#E67E22", size = 11))
    )
    
    p |> layout(hovermode = "x unified",
                yaxis = list(title = mm$unit, rangemode = "tozero"),
                xaxis = list(title = ""),
                legend = list(orientation = "h", y = -0.2),
                shapes = eway_shapes,
                annotations = eway_anns)
  })
  
  output$eway_trend_st <- renderPlotly({
    mm <- eway_m();
    if(nrow(eway_d)==0) return(plot_ly())
    st <- eway_d |> filter(state == eway_sel()) |> arrange(date); st$v <- eway_mv(st, input$eway_met)
    cd <- as.Date(paste("01", input$eway_t), "%d %b %Y")
    p <- plot_ly(x = ~date) |> add_lines(data = st, y = ~v * mm$sc, name = eway_title_case(eway_sel()), line = list(color = "#0f766e"))
    if (!isTRUE(mm$share)) { nn <- eway_nat; nn$v <- eway_mv(nn, input$eway_met)
    p <- p |> add_lines(data = nn, y = ~v * mm$sc, name = "India", line = list(color = "#667085", dash = "dash")) }
    
    # --- NEW: Policy Marker Shapes and Annotations ---
    pm_in_range <- policy_markers[policy_markers$date >= min(st$date) & policy_markers$date <= max(st$date), ]
    pm_shapes <- lapply(seq_len(nrow(pm_in_range)), function(i) {
      list(
        type = "line", xref = "x", yref = "paper",
        x0 = as.character(pm_in_range$date[i]), x1 = as.character(pm_in_range$date[i]),
        y0 = 0, y1 = 1, line = list(dash = "dot", color = "#E67E22", width = 1.5)
      )
    })
    pm_anns <- lapply(seq_len(nrow(pm_in_range)), function(i) {
      list(
        x = as.character(pm_in_range$date[i]), y = 0.95,
        xref = "x", yref = "paper", text = pm_in_range$event[i],
        showarrow = FALSE, font = list(size = 10, color = "#E67E22"), textangle = -90, xanchor = "right"
      )
    })
    
    # Combine with the existing month selector line (cd)
    base_shapes <- list(list(type = "line", x0 = cd, x1 = cd, y0 = 0, y1 = 1, yref = "paper", line = list(dash = "dot", color = "#999")))
    all_shapes <- c(base_shapes, pm_shapes)
    
    p |> layout(hovermode = "x unified", yaxis = list(title = mm$unit, rangemode = "tozero"), xaxis = list(title = ""),
                legend = list(orientation = "h", y = -0.2),
                shapes = all_shapes, annotations = pm_anns)
  })
  
  output$eway_top_title <- renderText({
    if(nrow(eway_d)==0) return("Top 10 States")
    eway_top <- eway_d |> filter(date == eway_last$date) |> mutate(total = bi + bo) |> slice_max(total, n = 10)
    sprintf("Which states make the most delivery slips? Top 10 in %s = %.0f%% of India", eway_last$label, sum(eway_top$total)/eway_gen[eway_N]*100)
  })
  
  output$eway_top_states <- renderPlotly({
    if(nrow(eway_d)==0) return(plot_ly())
    eway_top <- eway_d |> filter(date == eway_last$date) |> mutate(total = bi + bo) |> slice_max(total, n = 10)
    t <- eway_top |> mutate(nm = eway_title_case(state), nm = factor(nm, levels = rev(nm)))
    plot_ly(t, x = ~total/1e5, y = ~nm, type = "bar", orientation = "h", marker = list(color = "#0f766e"),
            text = ~eway_cnt(total), textposition = "outside", hoverinfo = "text") |>
      layout(xaxis = list(title = "E-way bills (lakh)"), yaxis = list(title = ""), margin = list(r = 80))
  })
  
  eway_sel <- reactiveVal("MAHARASHTRA")
  eway_m   <- reactive(eway_M[[input$eway_met]])
  eway_cur <- reactive({
    if(nrow(eway_d)==0) return(tibble())
    df <- eway_d |> filter(label == input$eway_t) |> inner_join(eway_pos, by = "state")
    df$v <- eway_mv(df, input$eway_met); df
  })
  
  output$eway_mean <- renderText(eway_m()$mean)
  
  output$eway_map <- renderPlotly({
    df <- eway_cur(); mm <- eway_m(); ok <- !is.na(df$v)
    if(nrow(df)==0) return(plot_ly())
    df$z <- NA_real_
    if (isTRUE(mm$div)) df$z[ok] <- pmax(-1, pmin(1, log2(df$v[ok]) / 2))
    else df$z[ok] <- (rank(df$v[ok]) - 1) / max(1, sum(ok) - 1)
    Z <- matrix(NA_real_, 8, 10); H <- matrix("", 8, 10)
    Z[cbind(df$row + 1, df$col + 1)] <- df$z
    H[cbind(df$row + 1, df$col + 1)] <- paste0("<b>", eway_title_case(df$state), "</b><br>", mm$fmt(df$v))
    short <- gsub(" lakh", "L", gsub(" per 100", "", mm$fmt(df$v)))
    dark <- !is.na(df$z) & (if (isTRUE(mm$div)) abs(df$z) > .5 else df$z > .55)
    ann <- lapply(seq_len(nrow(df)), \(i) list(x = df$col[i], y = df$row[i], showarrow = FALSE,
                                               text = sprintf("<b>%s</b><br><span style='font-size:9px'>%s</span>", df$abb[i], ifelse(is.na(df$v[i]), "no data", short[i])),
                                               font = list(size = 12, color = if (dark[i]) "white" else "#1a2330")))
    s <- df[df$state == eway_sel(), ]
    shp <- if (nrow(s)) list(list(type = "rect", x0 = s$col - .5, x1 = s$col + .5, y0 = s$row - .5, y1 = s$row + .5,
                                  line = list(color = "#1a2330", width = 3)))
    div_col <- isTRUE(mm$div)
    plot_ly(x = 0:9, y = 0:7, z = Z, type = "heatmap", text = H, hoverinfo = "text", xgap = 4, ygap = 4, source = "eway_map_source",
            zmin = if (div_col) -1 else 0, zmax = if (div_col) 1 else 1,
            colorscale = if (div_col) list(c(0, "#f97316"), c(.5, "#f0f0f0"), c(1, "#2563eb")) else list(c(0, "#e2f4f1"), c(1, "#0f766e")),
            colorbar = list(title = "", len = .35, thickness = 12, tickvals = if (div_col) c(-1, 1) else c(0, 1),
                            ticktext = if (div_col) c("Sells more", "Buys more") else c("Lower", "Higher"))) |>
      layout(annotations = ann, shapes = shp, xaxis = list(visible = FALSE, fixedrange = TRUE),
             yaxis = list(visible = FALSE, autorange = "reversed", scaleanchor = "x", fixedrange = TRUE), margin = list(l = 0, r = 0, t = 0, b = 0)) |>
      config(displayModeBar = FALSE) |> event_register("plotly_click")
  })
  
  observeEvent(event_data("plotly_click", source = "eway_map_source"), {
    e <- event_data("plotly_click", source = "eway_map_source")
    s <- eway_pos$state[eway_pos$col == round(e$x) & eway_pos$row == round(e$y)]
    if (length(s) == 1) eway_sel(s)
  })
  
  output$eway_sn <- renderText(eway_title_case(eway_sel()))
  output$eway_say <- renderUI({
    df <- eway_cur(); mm <- eway_m(); v <- df$v[df$state == eway_sel()]
    if (!length(v) || is.na(v)) return(div(class = "p-2 bg-light rounded", "No data for this month."))
    rk <- sum(df$v > v, na.rm = TRUE) + 1; n <- sum(!is.na(df$v))
    ex <- if (isTRUE(mm$div)) { if (v > 1.15) " It receives more goods than it sends, so it behaves like a buying (consuming) state."
      else if (v < .87) " It sends out more goods than it receives, so it behaves like a supplying (producing) state."
      else " Its inward and outward flows are fairly balanced." } else ""
    div(class = "p-2 bg-light rounded", HTML(sprintf("In <b>%s</b>, <b>%s</b> scored <b>%s</b> on &ldquo;%s&rdquo;, ranking <b>%d of %d</b>.%s",
                                                     input$eway_t, eway_title_case(eway_sel()), mm$fmt(v), mm$lab, rk, n, ex)))
  })
  output$eway_ct  <- renderText(paste0(eway_m()$lab, " over time", if (!isTRUE(eway_m()$share)) " (state vs India overall)" else ""))
  
  # (Deduplicated eway_trend_st; policy-marker version above is active)
  
  output$eway_ct3 <- renderText("Growth in local-trade share (first month = 100): above 100 means the state is gaining ground vs India")
  
  output$eway_index_st <- renderPlotly({
    if(nrow(eway_d)==0) return(plot_ly())
    st <- eway_d |> filter(state == eway_sel()) |> arrange(date); st$v <- eway_mv(st, "sh0")
    b <- st$v[which(!is.na(st$v))[1]]; st$ix <- st$v / b * 100
    plot_ly(st, x = ~date, y = ~ix, type = "scatter", mode = "lines", line = list(color = "#2563eb"), name = "Index") |>
      layout(yaxis = list(title = "Index (first month = 100)"), xaxis = list(title = ""), hovermode = "x unified")
  })
  
  
  
  
  
  ##*##
  
  # --- Track hovered state for the side card ---
  home_hovered_state <- reactiveVal(NULL)
  
  observeEvent(input$home_india_map_shape_mouseover, {
    home_hovered_state(input$home_india_map_shape_mouseover$id)
  })
  
  # --- Render Side Card ---
  output$home_map_side_card <- renderUI({
    st <- home_hovered_state()
    if (is.null(st)) {
      return(div(style = "background: #fff; border: 1px dashed #CBD5E1; border-radius: 12px; padding: 24px; text-align: center; color: #64748B;",
                 icon("hand-pointer", style = "font-size: 28px; margin-bottom: 10px; color: #94A3B8;"),
                 p("Hover over a state on the map to inspect key GST metrics.")))
    }
    
    r <- india_map5 %>% filter(Label == st) %>% slice(1)
    if (nrow(r) == 0) return(NULL)
    
    div(style = "background: #FFFFFF; border: 1px solid #E2E8F0; border-top: 5px solid #0F8B8D; border-radius: 12px; padding: 22px; box-shadow: 0 8px 24px rgba(11,37,69,0.08);",
        h3(style = "margin: 0 0 12px 0; font-size: 20px; font-weight: 700; color: #0B2545; border-bottom: 1px solid #EDF2F7; padding-bottom: 10px;", r$Label),
        tags$table(style = "width: 100%; font-size: 14px; border-collapse: separate; border-spacing: 0 10px;",
                   tags$tr(
                     tags$td(style = "color: #64748B; font-weight: 500;", "GST to GSDP:"),
                     tags$td(style = "text-align: right; font-weight: 700; color: #0B2545; font-size: 16px;",
                             ifelse(is.na(r$GST_pct), "N/A", sprintf("%.2f%%", r$GST_pct)))
                   ),
                   tags$tr(
                     tags$td(style = "color: #64748B;", "Total GST:"),
                     tags$td(style = "text-align: right; font-weight: 600;", ifelse(is.na(r$TOTAL), "N/A", fmt_cr5(r$TOTAL)))
                   ),
                   tags$tr(
                     tags$td(style = "color: #64748B;", "IGST Share:"),
                     tags$td(style = "text-align: right; font-weight: 600;", ifelse(is.na(r$IGST_share), "N/A", sprintf("%.1f%%", r$IGST_share)))
                   ),
                   tags$tr(
                     tags$td(style = "color: #64748B;", "E-Way Bills:"),
                     tags$td(style = "text-align: right; font-weight: 700; color: #0F8B8D;", ifelse(is.na(r$eway_tot), "N/A", eway_cnt(r$eway_tot)))
                   ),
                   tags$tr(
                     tags$td(style = "color: #64748B;", "Filing Health:"),
                     tags$td(style = "text-align: right; font-weight: 700; color: #6A1B9A;", ifelse(is.na(r$fhi), "N/A", percent(r$fhi, accuracy = 0.1)))
                   ),
                   if ("asuse_gst_pct" %in% names(r)) tags$tr(
                     tags$td(style = "color: #64748B;", "ASUSE GST Share:"),
                     tags$td(style = "text-align: right; font-weight: 700; color: #7C3AED;", ifelse(is.na(r$asuse_gst_pct), "N/A", sprintf("%.1f%%", r$asuse_gst_pct)))
                   )
        )
    )
  })
  
  # --- Check for GSDP Year Mismatch ---
  output$gsdp_mismatch_warning <- renderUI({
    req(nrow(gsdp_raw5) > 0)
    # Check if 'Year' or 'year' column exists to validate against 2025-26 data
    yr_col <- intersect(c("Year", "year", "YEAR", "Financial_Year"), names(gsdp_raw5))
    
    if (length(yr_col) > 0) {
      max_yr_text <- max(gsdp_raw5[[yr_col[1]]], na.rm = TRUE)
      # Extract 4 digit year to verify if it's lagging behind 2023
      numeric_yr <- max(as.numeric(str_extract(as.character(max_yr_text), "\\d{4}")), na.rm = TRUE)
      
      if (!is.infinite(numeric_yr) && numeric_yr <= 2022) {
        return(
          div(style = "background-color: #FEF2F2; color: #991B1B; padding: 12px; margin-bottom: 20px; border-radius: 6px; border: 1px solid #F87171;",
              icon("triangle-exclamation", style = "margin-right: 8px;"),
              tags$strong("Data Alert: "),
              sprintf("The loaded GSDP file ends in %s, but GST collections data is from 2025-26. The GST-to-GSDP ratio mapped below is mathematically distorted due to this base-year mismatch.", max_yr_text))
        )
      }
    } else {
      # Fallback warning if year column is missing entirely but we know the feedback issue exists
      return(
        div(style = "background-color: #FFFBEB; color: #92400E; padding: 12px; margin-bottom: 20px; border-radius: 6px; border: 1px solid #FCD34D;",
            icon("circle-info", style = "margin-right: 8px;"),
            tags$strong("Verify Series Match: "), "Please ensure 'state_gsdp.csv' contains current-series data corresponding to 2025-26 GST collections to ensure accurate ratios.")
      )
    }
    return(NULL)
  })
  ##*##
  
  
  
  # ---------------- DASHBOARD 4 SERVER LOGIC (Compliance) ----------------
  gstrExplorerServer("gstrx", gst_list)
  
  # ==========================================
  # DASHBOARD 5 SERVER LOGIC (State Profiles)
  # ==========================================
  output$d5_dl_ui <- renderUI({
    downloadButton("d5_dl", "Download CSV", class = "btn-primary btn-sm")
  })
  
  d5_sel_row <- reactive(df5[df5$State == input$d5_state, ])
  
  output$d5_vb_nat <- renderValueBox(valueBox(sprintf("%.2f%%", NAT5),
                                              "GST as % of GSDP, India average", icon = icon("scale-balanced"), color = "blue"))
  output$d5_vb_hi <- renderValueBox({
    if(nrow(df5)==0) return(valueBox("N/A", "Highest:", icon = icon("arrow-up"), color = "red"))
    r <- df5[which.max(df5$GST_pct), ]
    valueBox(sprintf("%.2f%%", r$GST_pct), paste("Highest:", r$State),
             icon = icon("arrow-up"), color = "red")
  })
  output$d5_vb_lo <- renderValueBox({
    if(nrow(df5)==0) return(valueBox("N/A", "Lowest:", icon = icon("arrow-down"), color = "green"))
    r <- df5[which.min(df5$GST_pct), ]
    valueBox(sprintf("%.2f%%", r$GST_pct), paste("Lowest:", r$State),
             icon = icon("arrow-down"), color = "green")
  })
  output$d5_vb_cnt <- renderValueBox(valueBox(
    sprintf("%d of %d", sum(df5$GST_pct > NAT5), nrow(df5)),
    "states above the India average", icon = icon("flag"), color = "yellow"))
  
  d5_pop_labels <- function(sf_obj) {
    vapply(seq_len(nrow(sf_obj)), function(i) {
      r <- sf_obj[i, ]
      parts <- c(sprintf("<b>%s</b>", r$Label))
      if (!is.na(r$GST_pct)) {
        parts <- c(parts,
                   sprintf("GST as %% of GSDP: %.2f%%", r$GST_pct),
                   sprintf("GST collected: %s", fmt_cr5(r$TOTAL)),
                   sprintf("GSDP: %s", fmt_cr5(r$GSDP_Cr)),
                   sprintf("From inter-state trade (IGST): %.0f%%", r$IGST_share))
      } else {
        parts <- c(parts, "No GSDP in data file")
      }
      if ("asuse_gst_pct" %in% names(r) && !is.na(r$asuse_gst_pct)) {
        parts <- c(parts, sprintf("ASUSE GST-registered: %.2f%%", r$asuse_gst_pct))
      }
      if ("gst_per_1000_ent" %in% names(r) && !is.na(r$gst_per_1000_ent)) {
        parts <- c(parts, sprintf("Taxpayers per 1,000 enterprises: %.1f", r$gst_per_1000_ent))
      }
      paste(parts, collapse = "<br>")
    }, character(1))
  }

  output$d5_map <- renderLeaflet({
    req(india_map5)
    req(nrow(india_map5) > 0)
    
    m    <- METRICS5[["pct"]]
    vals <- india_map5[[m$col]]
    idx  <- as.integer(cut(vals, breaks = m$br, include.lowest = TRUE, labels = FALSE))
    fill <- m$cols[idx]
    fill[is.na(fill)] <- "#bdbdbd"
    
    pop <- d5_pop_labels(india_map5)
    
    leaflet::leaflet(data = india_map5, options = leaflet::leafletOptions(
      minZoom = 4, maxZoom = 7, zoomSnap = 0.25,
      scrollWheelZoom = FALSE, preferCanvas = TRUE
    )) %>%
      leaflet::addPolygons(
        layerId = ~State,
        fillColor = fill,
        fillOpacity = 0.9,
        color = "#ffffff",
        weight = 0.8,
        label = lapply(pop, htmltools::HTML),
        highlightOptions = highlightOptions(weight = 2, color = "#222", bringToFront = FALSE)
      ) %>%
      leaflet::addLegend(
        layerId = "d5_legend",
        position = "bottomright",
        title = m$title,
        opacity = 0.9,
        colors = m$cols,
        labels = m$lab
      ) %>%
      leaflet::addControl(
        html = htmltools::tags$div(class = "map-watermark", "© deAsra Foundation & FLAME University"),
        position = "bottomleft"
      ) %>%
      leaflet::fitBounds(68, 7, 98, 36)
  })
  
  observeEvent(input$d5_metric, {
    req(india_map5)
    m    <- METRICS5[[input$d5_metric]]
    vals <- india_map5[[m$col]]
    idx  <- as.integer(cut(vals, breaks = m$br, include.lowest = TRUE, labels = FALSE))
    fill <- m$cols[idx]
    fill[is.na(fill)] <- "#bdbdbd"
    
    pop <- d5_pop_labels(india_map5)
    
    leafletProxy("d5_map", data = india_map5) %>%
      addPolygons(
        layerId = ~Label,
        fillColor = fill,
        fillOpacity = 1.0,
        color = "#ffffff",
        weight = 0.3,
        smoothFactor = 0.2,
        label = lapply(pop, htmltools::HTML),
        labelOptions = leaflet::labelOptions(
          style = list(
            "padding" = "8px 12px",
            "background" = "rgba(255, 255, 255, 0.98)",
            "border" = "1px solid #CBD5E1",
            "border-radius" = "8px",
            "box-shadow" = "0 8px 16px rgba(11,37,69,0.1)"
          ),
          textsize = "13px",
          direction = "auto"
        ),
        highlightOptions = leaflet::highlightOptions(
          weight = 2,
          color = "#F4A024",
          bringToFront = TRUE
        )
      ) %>%
      removeControl("d5_legend") %>%
      addLegend(
        layerId = "d5_legend",
        position = "bottomright",
        title = m$title,
        opacity = 0.9,
        colors = m$cols,
        labels = m$lab
      )
  }, ignoreInit = TRUE)
  
  observeEvent(input$d5_state, {
    req(input$d5_state)
    req(india_map5)
    target <- ifelse(input$d5_state == "Telangana", "Andhra Pradesh", input$d5_state)
    sel_geom <- india_map5 %>% filter(State == target)
    
    p <- leafletProxy("d5_map") %>% clearGroup("state_highlight")
    
    if (nrow(sel_geom) > 0) {
      p %>% addPolygons(
        data = sel_geom,
        fill = FALSE,
        color = "#F4A024",
        weight = 3.5,
        opacity = 1,
        group = "state_highlight",
        options = pathOptions(interactive = FALSE)
      )
    }
  }, ignoreInit = FALSE)
  
  observeEvent(input$d5_map_shape_click, {
    id <- input$d5_map_shape_click$id
    if (!is.null(id) && id %in% df5$State) updateSelectInput(session, "d5_state", selected = id)
  })
  
  output$d5_spot_text <- renderUI({
    r    <- d5_sel_row()
    if(nrow(r)==0) return(tags$p("State data not found."))
    rk   <- rank(-df5$GST_pct, ties.method = "min")[df5$State == r$State]
    diff <- r$GST_pct - NAT5
    lvl  <- as.character(cut(r$GST_pct, METRICS5$pct$br, labels = c("very low", "low", "medium", "high", "very high"),
                             include.lowest = TRUE))
    colr <- if (diff >= 0) "#d94801" else "#3182bd"
    asuse_blk <- if ("asuse_enterprises" %in% names(r) && !is.na(r$asuse_enterprises[1])) {
      div(style = "margin-top:12px;padding:10px 12px;background:#F8FAFC;border-left:3px solid #7C3AED;border-radius:4px;font-size:12.5px;color:#334155;",
          tags$div(tags$strong("ASUSE 2025 Enterprise Reach:")),
          tags$div(sprintf("Unincorporated enterprises: %s | GST-registered: %.1f%%",
                           scales::comma(round(r$asuse_enterprises[1])), r$asuse_gst_pct[1])),
          if ("gst_per_1000_ent" %in% names(r) && !is.na(r$gst_per_1000_ent[1]))
            tags$div(sprintf("Eligible GSTR-3B taxpayers per 1,000 enterprises: %.1f", r$gst_per_1000_ent[1]))
      )
    } else NULL
    tagList(
      h4(style = "margin-top:0;", r$State),
      div(class = "big-num", sprintf("%.2f%%", r$GST_pct)),
      div(class = "big-sub",
          sprintf("of the economic output (GSDP) in %s is collected as GST.", r$State)),
      span(class = "pill", style = paste0("background:", colr),
           sprintf("%.2f pp %s the India average (%.2f%%)", abs(diff),
                   ifelse(diff >= 0, "above", "below"), NAT5)),
      tags$p(class = "note", style = "margin-top:10px;",
             sprintf("Ranks %s of %d states (%s level). GST collected: %s. GSDP: %s. %.0f%% of its GST is IGST.",
                     ordinal5(rk), nrow(df5), lvl, fmt_cr5(r$TOTAL), fmt_cr5(r$GSDP_Cr), r$IGST_share)),
      asuse_blk
    )
  })
  
  output$d5_mix_spotlight <- renderPlotly({
    r <- d5_sel_row()
    validate(need(nrow(r) > 0, ""))
    
    d <- data.frame(
      Component = factor(c("CGST", "SGST", "IGST"), levels = c("CGST", "SGST", "IGST")),
      Value = c(r$CGST, r$SGST, r$IGST),
      Color = c("#9ecae1", "#3182bd", "#d94801")
    )
    d$Share <- d$Value / r$TOTAL * 100
    
    plot_ly(d, y = ~"Revenue", x = ~Share, type = "bar", orientation = "h",
            color = ~Component, colors = d$Color,
            text = ~sprintf("%.1f%%", Share), textposition = "inside",
            insidetextfont = list(color = "#FFFFFF", size = 12),
            hovertemplate = "%{data.name}: %{x:.1f}%<extra></extra>") %>%
      layout(barmode = "stack",
             xaxis = list(title = "", showticklabels = FALSE, showgrid = FALSE, zeroline = FALSE),
             yaxis = list(title = "", showticklabels = FALSE, showgrid = FALSE, zeroline = FALSE),
             legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.5),
             margin = list(l = 0, r = 0, t = 0, b = 0),
             paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") %>% cfg()
  })
  
  output$d5_tree <- renderPlotly({
    d <- df5 %>% arrange(desc(TOTAL))
    if(nrow(d)==0) return(plot_ly())
    
    deasra_scale <- list(
      c(0, "#ECF0F1"),
      c(0.5, "#3498DB"),
      c(1, "#2C3E50")
    )
    
    plot_ly(type = "treemap", labels = d$State, parents = rep("", nrow(d)), values = d$TOTAL,
            customdata = round(d$GST_pct, 2),
            texttemplate = "<b>%{label}</b><br>%{customdata}%",
            hovertemplate = "%{label}<br>GST collected: Rs %{value:,.0f} crore<br>GST as % of GSDP: %{customdata}%<extra></extra>",
            marker = list(colors = d$GST_pct, colorscale = deasra_scale, showscale = TRUE,
                          colorbar = list(title = "GST as %<br>of GSDP"))) %>%
      layout(margin = list(l = 5, r = 5, t = 5, b = 5))
  })
  
  d5_tbl_data <- reactive({
    out <- df5 %>% arrange(desc(GST_pct)) %>%
      mutate(
        `GSDP (Rs crore)` = GSDP_Cr,
        `GST collected (Rs crore)` = TOTAL,
        `GST as % of GSDP` = round(GST_pct, 2),
        `IGST share (%)` = round(IGST_share, 1),
        `Above India average` = ifelse(GST_pct >= NAT5, "Yes", "No")
      )
    if ("asuse_enterprises" %in% names(out)) {
      out <- out %>%
        mutate(
          `Unincorporated Enterprises (ASUSE)` = round(asuse_enterprises),
          `ASUSE GST Registered (%)` = round(asuse_gst_pct, 2),
          `GST Taxpayers per 1,000 Ent.` = round(gst_per_1000_ent, 1)
        ) %>%
        select(State, `GSDP (Rs crore)`, `GST collected (Rs crore)`, `GST as % of GSDP`,
               `IGST share (%)`, `Above India average`, `Unincorporated Enterprises (ASUSE)`,
               `ASUSE GST Registered (%)`, `GST Taxpayers per 1,000 Ent.`)
    } else {
      out <- out %>%
        select(State, `GSDP (Rs crore)`, `GST collected (Rs crore)`, `GST as % of GSDP`,
               `IGST share (%)`, `Above India average`)
    }
    out
  })
  output$d5_tbl <- renderDT({
    dt <- datatable(d5_tbl_data(), rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE)) %>%
      formatRound(c("GSDP (Rs crore)", "GST collected (Rs crore)"), 0)
    if ("Unincorporated Enterprises (ASUSE)" %in% names(d5_tbl_data())) {
      dt <- dt %>% formatRound("Unincorporated Enterprises (ASUSE)", 0)
    }
    dt
  })
  output$d5_dl <- downloadHandler(
    filename = function() "gst_as_pct_of_gsdp.csv",
    content  = function(file) write_csv(d5_tbl_data(), file)
  )
  
  # =========================================================================
  # DASHBOARD 6 SERVER LOGIC (Council tracker)
  # =========================================================================
  output$d6_dl_ui <- renderUI({
    downloadButton("d6_dl_real", "Download CSV", class = "btn-primary btn-sm")
  })
  
  output$d6_dl_real <- downloadHandler(
    filename = function() { paste0("GST_Headlines_", Sys.Date(), ".csv") },
    content = function(file) {
      combined_news <- bind_rows(
        d6_general_data() %>% mutate(Category = "General"),
        d6_council_data() %>% mutate(Category = "Council"),
        d6_directives_data() %>% mutate(Category = "Directives")
      )
      write.csv(combined_news, file, row.names = FALSE)
    }
  )
  
  fetch_gst_rss <- function(query, limit = 10) {
    clean_query <- URLencode(query)
    url <- paste0("https://news.google.com/rss/search?q=", clean_query, "&hl=en-IN&gl=IN&ceid=IN:en")
    
    tryCatch({
      feed <- tidyRSS::tidyfeed(url)
      if (is.null(feed) || nrow(feed) == 0) return(tibble())
      
      feed %>%
        arrange(desc(item_pub_date)) %>%
        head(as.numeric(limit)) %>%
        transmute(
          title = item_title,
          date  = as.Date(item_pub_date),
          link  = item_link
        )
    }, error = function(e) {
      tibble()
    })
  }
  
  render_news_cards <- function(df, search_filter = "", border_color = "#3498DB", badge_label = "News") {
    if (nrow(df) == 0) {
      return(div(class = "callout callout-warning",
                 h5("No Live Updates Available"),
                 p("Could not retrieve feed entries. Check your internet connection or try refreshing.")))
    }
    
    if (nzchar(trimws(search_filter))) {
      df <- df %>% filter(str_detect(title, regex(search_filter, ignore_case = TRUE)))
      if (nrow(df) == 0) {
        return(div(class = "text-muted p-3", paste0("No updates matching '", search_filter, "'.")))
      }
    }
    
    card_nodes <- lapply(seq_len(nrow(df)), function(i) {
      row <- df[i, ]
      parts <- str_split(row$title, " - ")[[1]]
      article_title <- ifelse(length(parts) > 1, paste(head(parts, -1), collapse = " - "), row$title)
      source_name <- ifelse(length(parts) > 1, tail(parts, 1), "Media Desk")
      formatted_date <- if (!is.na(row$date)) format(row$date, "%d %b %Y") else "Recent"
      
      div(
        style = paste0(
          "padding: 12px 14px; background: #FFFFFF; border: 1px solid #E2E8F0; ",
          "border-left: 4px solid ", border_color, "; border-radius: 6px; margin-bottom: 10px; ",
          "transition: all 0.2s ease-in-out; box-shadow: 0 1px 2px rgba(0,0,0,0.03);"
        ),
        div(
          style = "display: flex; justify-content: space-between; align-items: baseline; margin-bottom: 4px;",
          span(class = "badge", style = "background-color: #EEF2F6; color: #475569; font-size: 11px; font-weight: 600;", source_name),
          span(style = "font-size: 11px; color: #94A3B8;", icon("calendar-alt"), " ", formatted_date)
        ),
        div(
          style = "font-weight: 600; color: #1E293B; font-size: 13.5px; line-height: 1.4; margin-bottom: 6px;",
          article_title
        ),
        tags$a(
          href = row$link, target = "_blank",
          style = paste0("font-size: 12px; font-weight: 600; color: ", border_color, "; text-decoration: none;"),
          "Read Report ", icon("arrow-right", style = "font-size: 10px;")
        )
      )
    })
    
    tagList(card_nodes)
  }
  
  d6_general_data <- reactive({
    input$d6_refresh
    fetch_gst_rss("GST India news update", limit = input$d6_news_limit)
  })
  
  d6_council_data <- reactive({
    input$d6_refresh
    fetch_gst_rss("GST Council meeting decisions India", limit = input$d6_news_limit)
  })
  
  d6_directives_data <- reactive({
    input$d6_refresh
    fetch_gst_rss("CBIC GST circular notification advisory", limit = input$d6_news_limit)
  })
  
  d6_research_data <- reactive({
    input$d6_refresh
    fetch_gst_rss("GST revenue tax policy economic research study India", limit = input$d6_news_limit)
  })
  
  output$d6_general_feed <- renderUI({
    render_news_cards(d6_general_data(), input$d6_search_general, border_color = "#3498DB")
  })
  
  output$d6_council_feed <- renderUI({
    render_news_cards(d6_council_data(), input$d6_search_council, border_color = "#27AE60")
  })
  
  output$d6_directives_feed <- renderUI({
    render_news_cards(d6_directives_data(), border_color = "#8E44AD")
  })
  
  output$d6_research_feed <- renderUI({
    render_news_cards(d6_research_data(), border_color = "#E67E22")
  })
  
  # =========================================================================
  # DASHBOARD 8 SERVER LOGIC (Minute Reader)
  # =========================================================================
  
  # Integrated Module Call
  if (COUNCIL_MODULE_OK) {
    councilTrackerServer("council", council_data)
  }
  
  # [MINUTE READER] built-in Council Analytics (used when the module files are absent)
  if (!COUNCIL_MODULE_OK && !is.null(MR_DATA)) {
    output$d8_ca_sb <- renderPlotly({
      m <- tibble::as_tibble(MR_DATA$meetings) %>%
        mutate(sb = `Small business & MSME` + `Composition & threshold`,
               lbl = paste0("M", meeting))
      plot_ly(m, x = ~meeting, y = ~sb, type = "bar", marker = list(color = "#2a78d6"),
              text = ~paste0("<b>", lbl, "</b> (", date, ")<br>Small business & MSME: ", `Small business & MSME`,
                             "<br>Composition & threshold: ", `Composition & threshold`),
              hoverinfo = "text", textposition = "none") %>%
        layout(
          xaxis = list(title = list(text = "Council meeting", standoff = 12), dtick = 5, tickprefix = "M", automargin = TRUE),
          yaxis = list(title = "Mentions per 10,000 words", automargin = TRUE),
          margin = list(b = 75, t = 15)
        ) %>% cfg()
    })
    
    output$d8_ca_states <- renderPlotly({
      st <- tibble::as_tibble(MR_DATA$states) %>%
        filter(speaker != "Centre / Chair", turns >= 30) %>%
        arrange(desc(small_business_turns)) %>% head(15) %>%
        mutate(speaker = factor(speaker, levels = rev(speaker)))
      plot_ly(st, x = ~small_business_turns, y = ~speaker, type = "bar", orientation = "h",
              marker = list(color = "#0F8B8D"),
              text = ~paste0(speaker, ": ", small_business_turns, " turns (", share_pct, "% of its ", turns, " turns)"),
              hoverinfo = "text", textposition = "none") %>%
        layout(
          xaxis = list(title = list(text = "Turns on small business", standoff = 12), automargin = TRUE),
          yaxis = list(title = "", automargin = TRUE),
          margin = list(l = 130, b = 75, t = 15)
        ) %>% cfg()
    })
    
    output$d8_ca_terms <- renderPlotly({
      tm <- as.data.frame(MR_DATA$terms_sb, stringsAsFactors = FALSE)
      names(tm) <- c("term", "n"); tm$n <- as.numeric(tm$n)
      tm <- head(tm[order(-tm$n), ], 15)
      tm$term <- factor(tm$term, levels = rev(tm$term))
      plot_ly(tm, x = ~n, y = ~term, type = "bar", orientation = "h", marker = list(color = "#8E44AD"),
              hovertemplate = "%{y}: %{x} mentions<extra></extra>") %>%
        layout(
          xaxis = list(title = list(text = "Mentions", standoff = 12), automargin = TRUE),
          yaxis = list(title = "", automargin = TRUE),
          margin = list(l = 160, b = 75, t = 15)
        ) %>% cfg()
    })
  }
  
  # Native logic for secondary explorer
  d8_filtered_decisions <- reactive({
    df <- gst_decisions_data
    
    if (input$d8_meeting_filter != "All") {
      df <- df %>% filter(as.character(meeting) == input$d8_meeting_filter)
    }
    
    if (trimws(input$d8_search_keyword) != "") {
      kw <- trimws(input$d8_search_keyword)
      hit <- tryCatch(grepl(kw, df$text, ignore.case = TRUE),
                      error = function(e) grepl(tolower(kw), tolower(df$text), fixed = TRUE))   # plain text if not a valid pattern
      df <- df[hit, , drop = FALSE]
    }
    df
  })
  
  output$d8_kpi_meetings <- renderValueBox({
    valueBox(length(unique(c(gst_heatmap_data$meeting, gst_decisions_data$meeting))),   # [MINUTE READER] all meetings read, not only those with a decision
             "Council Meetings Covered", icon = icon("users"), color = "blue")
  })
  
  output$d8_kpi_decisions <- renderValueBox({
    valueBox(nrow(d8_filtered_decisions()), "Decisions Found", icon = icon("gavel"), color = "green")
  })
  
  output$d8_kpi_states <- renderValueBox({
    n_states <- if("speaker" %in% names(gst_states_data)) length(unique(gst_states_data$speaker[gst_states_data$speaker != "Centre / Chair"])) else 0
    valueBox(n_states, "Participating States/UTs", icon = icon("map-marker-alt"), color = "orange")
  })
  
  output$d8_decisions_tbl <- renderDT({
    datatable(
      d8_filtered_decisions(),
      rownames = FALSE,
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        dom = 'Bfrtip',
        autoWidth = TRUE
      ),
      class = 'cell-border stripe hover'
    )
  })
  
  output$d8_heatmap_plot <- renderPlotly({
    if(nrow(gst_heatmap_data) == 0) return(plot_ly())
    
    h_df <- gst_heatmap_data
    if (input$d8_meeting_filter != "All") {
      h_df <- h_df %>% filter(as.character(meeting) == input$d8_meeting_filter)
    }
    if (input$d8_category_filter != "All") {
      h_df <- h_df %>% filter(Theme == input$d8_category_filter)
    }
    
    plot_ly(
      data = h_df,
      x = ~as.factor(meeting),
      y = ~Theme,
      z = ~Mentions,
      type = "heatmap",
      colorscale = list(c(0, "#EEF2F7"), c(0.5, "#6DA7EC"), c(1, "#0D366B")),   # light = few mentions, dark = many
      hovertemplate = "Theme: %{y}<br>Meeting: %{x}<br>Mentions: %{z}<extra></extra>"
    ) %>%
      layout(
        xaxis = list(title = "Meeting Number", tickangle = -45),
        yaxis = list(title = ""),
        margin = list(l = 150, b = 50)
      ) %>% config(displayModeBar = FALSE)
  })
  
  output$d8_dl_decisions <- downloadHandler(
    filename = function() { paste0("GST_Council_Decisions_", Sys.Date(), ".csv") },
    content = function(file) { write.csv(d8_filtered_decisions(), file, row.names = FALSE) }
  )
  
  # =========================================================================
  # DASHBOARD 7 SERVER LOGIC (Data and methods)
  # =========================================================================
  output$d7_literature_table <- renderDT({
    df <- gst_literature_db %>%
      mutate(Link = sprintf('<a href="%s" target="_blank" class="btn btn-primary btn-sm">Read <i class="fa fa-external-link-alt"></i></a>', Link))
    
    datatable(
      df,
      escape = FALSE,
      rownames = FALSE,
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        dom = 'Bfrtip',
        autoWidth = TRUE
      ),
      class = 'cell-border stripe hover'
    )
  })
  
  # =========================================================================
  # DASHBOARD 9 SERVER LOGIC (Data & Methods)
  # =========================================================================
  output$d9_dict <- renderDT({
    datatable(DATA_DICT, options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE)
  })
  
  output$d9_changelog <- renderDT({
    datatable(CHANGE_LOG, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  output$d9_dl_master <- downloadHandler(
    filename = function() { paste0("GST_Insights_Master_", Sys.Date(), ".csv") },
    content = function(file) {
      header <- c(
        "# GST Insights Master Database",
        "# Source: deAsra Foundation & FLAME University",
        paste0("# Generated on: ", Sys.Date()),
        paste0("# Citation: ", ASUSE_CITATION)
      )
      writeLines(header, file)
      write.table(build_master(), file, append = TRUE, sep = ",", row.names = FALSE, col.names = TRUE)
    }
  )

  # =========================================================================
  # DASHBOARD 10 SERVER LOGIC (Enterprise coverage - ASUSE 2025)
  # =========================================================================
  if (!is.null(asuse_df)) {
    cov_fmt_cnt <- function(x) {
      ifelse(is.na(x), "N/A",
             ifelse(x >= 1e7, sprintf("%.2f Cr", x / 1e7),
                    ifelse(x >= 1e5, sprintf("%.2f L", x / 1e5), scales::comma(round(x)))))
    }

    cov_state_summary <- reactive({
      req(input$cov_round, input$cov_state)
      if (!is.null(asuse_state_df)) {
        asuse_state_df %>% filter(survey_round == input$cov_round, state == input$cov_state) %>% slice(1)
      } else tibble()
    })

    cov_d <- reactive({
      req(input$cov_round, input$cov_state, input$cov_dim)
      asuse_df %>%
        filter(survey_round == input$cov_round, state == input$cov_state, dimension == input$cov_dim)
    })

    output$cov_lead_finding <- renderText({
      s <- cov_state_summary()
      if (nrow(s) == 0 || is.na(s$gst_registered_pct[1])) {
        return("More than 95% of small businesses operate outside GST. Survey data shows that GST-registered firms hire more workers and produce more value per worker.")
      }
      st_lbl <- if (input$cov_state == "All India") "Across India" else paste0("In ", input$cov_state)
      wpe_mult <- if (!is.na(s$wpe_reg[1]) && !is.na(s$wpe_unreg[1]) && s$wpe_unreg[1] > 0) s$wpe_reg[1] / s$wpe_unreg[1] else NA_real_
      gva_mult <- if (!is.na(s$gva_pw_reg[1]) && !is.na(s$gva_pw_unreg[1]) && s$gva_pw_unreg[1] > 0) s$gva_pw_reg[1] / s$gva_pw_unreg[1] else NA_real_
      sprintf("%s, only %.1f%% of small businesses (%s out of %s) have GST registration. Registered businesses employ about %.1f times more workers (%.2f vs %.2f per business) and create %.1f times more annual value added per worker.",
              st_lbl, s$gst_registered_pct[1], cov_fmt_cnt(s$enterprises_gst[1]), cov_fmt_cnt(s$enterprises_total[1]),
              ifelse(is.na(wpe_mult), 1, wpe_mult), s$wpe_reg[1], s$wpe_unreg[1],
              ifelse(is.na(gva_mult), 1, gva_mult))
    })

    output$cov_vb_ent <- renderValueBox({
      s <- cov_state_summary()
      val <- if (nrow(s) > 0) cov_fmt_cnt(s$enterprises_total[1]) else "N/A"
      valueBox(val, paste0("Total Small Businesses (", input$cov_state, ")"),
               icon = icon("building"), color = "purple")
    })

    output$cov_vb_pct <- renderValueBox({
      s <- cov_state_summary()
      val <- if (nrow(s) > 0 && !is.na(s$gst_registered_pct[1])) sprintf("%.1f%%", s$gst_registered_pct[1]) else "N/A"
      sub <- if (nrow(s) > 0) paste0("Have GST Registration (", cov_fmt_cnt(s$enterprises_gst[1]), " firms)") else "Have GST Registration"
      valueBox(val, sub, icon = icon("id-card"), color = "teal")
    })

    output$cov_vb_wpe <- renderValueBox({
      s <- cov_state_summary()
      val <- if (nrow(s) > 0 && !is.na(s$wpe_reg[1])) sprintf("%.2f vs %.2f", s$wpe_reg[1], s$wpe_unreg[1]) else "N/A"
      valueBox(val, "Average Staff Size (GST vs Non-GST)", icon = icon("users"), color = "blue")
    })

    output$cov_vb_gva <- renderValueBox({
      s <- cov_state_summary()
      val <- if (nrow(s) > 0 && !is.na(s$gva_pw_reg[1])) {
        sprintf("Rs %.2fL vs %.2fL", s$gva_pw_reg[1] / 1e5, s$gva_pw_unreg[1] / 1e5)
      } else "N/A"
      valueBox(val, "Annual Value Added / Worker (GST vs Non-GST)", icon = icon("indian-rupee-sign"), color = "green")
    })

    output$cov_share_note <- renderText({
      mode <- if (is.null(input$cov_share_mode)) "pct" else input$cov_share_mode
      if (mode == "comp") {
        "How all GST-registered small businesses split across these groups (the bars add up to 100%)."
      } else if (mode == "cnt") {
        "Total number of GST-registered vs unregistered small businesses in each group."
      } else {
        "Out of every 100 businesses in each group, how many have GST (bars show separate group rates and do not add to 100%)."
      }
    })

    output$cov_share <- renderPlotly({
      d <- cov_d() %>%
        mutate(
          tot_reg = sum(registered, na.rm = TRUE),
          comp_pct = ifelse(tot_reg > 0, registered / tot_reg * 100, 0)
        )
      validate(need(nrow(d) > 0, "No ASUSE data for this selection."))

      mode <- if (is.null(input$cov_share_mode)) "pct" else input$cov_share_mode
      if (mode == "cnt") {
        d <- d %>% arrange(registered) %>% mutate(category = factor(category, levels = category))
        plot_ly(d, y = ~category) %>%
          add_bars(x = ~registered / 1e5, name = "Have GST", marker = list(color = "#0F8B8D"),
                   hovertemplate = "%{y}<br>Have GST: %{x:,.2f} lakh businesses<extra></extra>") %>%
          add_bars(x = ~unregistered / 1e5, name = "No GST", marker = list(color = "#CBD5E1"),
                   hovertemplate = "%{y}<br>No GST: %{x:,.2f} lakh businesses<extra></extra>") %>%
          layout(barmode = "stack",
                 xaxis = list(title = "Number of Businesses (Lakhs)"),
                 yaxis = list(title = ""),
                 legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.18),
                 margin = list(l = 160, r = 30, b = 55)) %>% cfg()
      } else if (mode == "comp") {
        d <- d %>% arrange(comp_pct) %>% mutate(category = factor(category, levels = category))
        plot_ly(d, x = ~comp_pct, y = ~category, type = "bar", orientation = "h",
                marker = list(color = "#7C3AED"),
                text = ~sprintf("%.1f%% (%s)", comp_pct, cov_fmt_cnt(registered)),
                textposition = "outside", cliponaxis = FALSE,
                customdata = ~paste0(cov_fmt_cnt(registered), " of ", cov_fmt_cnt(tot_reg), " GST-registered firms"),
                hovertemplate = "%{y}: %{x:.1f}% of all GST-registered firms<br>(%{customdata})<extra></extra>") %>%
          layout(xaxis = list(title = "% share of all GST-registered small businesses (totals 100%)", ticksuffix = "%",
                              range = c(0, max(d$comp_pct, na.rm = TRUE) * 1.28)),
                 yaxis = list(title = ""),
                 margin = list(l = 160, r = 70)) %>% cfg()
      } else {
        d <- d %>% arrange(registered_pct) %>% mutate(category = factor(category, levels = category))
        plot_ly(d, x = ~registered_pct, y = ~category, type = "bar", orientation = "h",
                marker = list(color = "#0F8B8D"),
                text = ~sprintf("%.1f%% (%s)", registered_pct, cov_fmt_cnt(registered)),
                textposition = "outside", cliponaxis = FALSE,
                customdata = ~paste0(cov_fmt_cnt(registered), " out of ", cov_fmt_cnt(enterprises_total)),
                hovertemplate = "%{y}: %{x:.2f}% have GST<br>(%{customdata} businesses in this group)<extra></extra>") %>%
          layout(xaxis = list(title = "% of businesses in this group that have GST", ticksuffix = "%",
                              range = c(0, max(d$registered_pct, na.rm = TRUE) * 1.28)),
                 yaxis = list(title = ""),
                 margin = list(l = 160, r = 70)) %>% cfg()
      }
    })

    output$cov_share_find <- renderText({
      d <- cov_d()
      if (nrow(d) == 0) return("No data for this selection.")
      mode <- if (is.null(input$cov_share_mode)) "pct" else input$cov_share_mode
      if (mode == "comp") {
        tot_reg <- sum(d$registered, na.rm = TRUE)
        d <- d %>% mutate(comp_pct = ifelse(tot_reg > 0, registered / tot_reg * 100, 0))
        hi <- d[which.max(d$comp_pct), ]
        sprintf("In %s (%s), %s accounts for %.1f%% (%s) of all %s GST-registered small businesses.",
                input$cov_state, input$cov_round, hi$category, hi$comp_pct,
                cov_fmt_cnt(hi$registered), cov_fmt_cnt(tot_reg))
      } else if (mode == "cnt") {
        hi <- d[which.max(d$registered), ]
        sprintf("In %s (%s), %s has the most GST-registered small businesses (%s registered vs %s unregistered).",
                input$cov_state, input$cov_round, hi$category,
                cov_fmt_cnt(hi$registered), cov_fmt_cnt(hi$unregistered))
      } else {
        hi <- d[which.max(d$registered_pct), ]
        lo <- d[which.min(d$registered_pct), ]
        sprintf("In %s (%s), %.1f%% of %s businesses (%s) have GST registration, compared with only %.1f%% of %s businesses (%s).",
                input$cov_state, input$cov_round,
                hi$registered_pct, hi$category, cov_fmt_cnt(hi$registered),
                lo$registered_pct, lo$category, cov_fmt_cnt(lo$registered))
      }
    })

    cov_pair_plot <- function(d, reg, unreg, ttl, is_rs = FALSE) {
      validate(need(nrow(d) > 0, "No data for this selection."))
      fmt_ht <- if (is_rs) "%{y}<br>%{fullData.name}: Rs %{x:,.0f}/yr<extra></extra>" else "%{y}<br>%{fullData.name}: %{x:.2f} workers<extra></extra>"
      # Keep category order consistent with cov_share
      d <- d %>% mutate(category = factor(category, levels = unique(category)))
      plot_ly(d, y = ~category) %>%
        add_bars(x = d[[reg]], name = "Have GST", marker = list(color = "#1D4ED8"),
                 hovertemplate = fmt_ht) %>%
        add_bars(x = d[[unreg]], name = "No GST", marker = list(color = "#94A3B8"),
                 hovertemplate = fmt_ht) %>%
        layout(barmode = "group",
               xaxis = list(title = ttl),
               yaxis = list(title = ""),
               legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.2),
               margin = list(l = 140, b = 55)) %>% cfg()
    }

    output$cov_wpe <- renderPlotly({
      cov_pair_plot(cov_d(), "wpe_reg", "wpe_unreg", "Average workers per business", is_rs = FALSE)
    })

    output$cov_gva <- renderPlotly({
      cov_pair_plot(cov_d(), "gva_pw_reg", "gva_pw_unreg", "Annual value added per worker (Rs)", is_rs = TRUE)
    })

    output$cov_wpe_find <- renderText({
      d <- cov_d()
      if (nrow(d) == 0) return("Compares average staff size of GST-registered vs unregistered businesses.")
      valid <- d %>% filter(!is.na(wpe_reg), !is.na(wpe_unreg))
      if (nrow(valid) == 0) return("Compares average staff size of GST-registered vs unregistered businesses.")
      top <- valid[which.max(valid$wpe_reg - valid$wpe_unreg), ]
      sprintf("GST-registered businesses hire more people; in %s, the largest staff gap is in %s (%.2f workers per GST firm vs %.2f in non-GST firms).",
              input$cov_dim, top$category, top$wpe_reg, top$wpe_unreg)
    })

    output$cov_gva_find <- renderText({
      d <- cov_d()
      if (nrow(d) == 0) return("Compares annual value added per worker between GST and non-GST firms.")
      valid <- d %>% filter(!is.na(gva_pw_reg), !is.na(gva_pw_unreg), gva_pw_unreg > 0)
      if (nrow(valid) == 0) return("Compares annual value added per worker between GST and non-GST firms.")
      top <- valid[which.max(valid$gva_pw_reg / valid$gva_pw_unreg), ]
      sprintf("Across %s, workers in GST-registered businesses create more value per year — up to %.1fx higher in %s (Rs %s vs Rs %s per worker).",
              input$cov_dim, top$gva_pw_reg / top$gva_pw_unreg, top$category,
              scales::comma(round(top$gva_pw_reg)), scales::comma(round(top$gva_pw_unreg)))
    })

    output$cov_tbl <- renderDT({
      tot_reg <- sum(cov_d()$registered, na.rm = TRUE)
      d <- cov_d() %>%
        transmute(
          Group = category,
          `Total Businesses` = round(enterprises_total),
          `Have GST` = round(registered),
          `No GST` = round(unregistered),
          `GST Rate in Group (%)` = round(registered_pct, 2),
          `Share of All GST Firms (%)` = round(ifelse(tot_reg > 0, registered / tot_reg * 100, 0), 2),
          `Workers/Firm (GST)` = round(wpe_reg, 2),
          `Workers/Firm (No GST)` = round(wpe_unreg, 2),
          `Annual Value/Worker GST (Rs)` = round(gva_pw_reg),
          `Annual Value/Worker No GST (Rs)` = round(gva_pw_unreg)
        )
      datatable(d, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE, dom = "tp")) %>%
        formatRound(c("Total Businesses", "Have GST", "No GST",
                      "Annual Value/Worker GST (Rs)", "Annual Value/Worker No GST (Rs)"), 0)
    })

    output$cov_share_dl <- downloadHandler(
      filename = function() paste0("ASUSE_GST_Coverage_", gsub("[^A-Za-z0-9]+", "_", input$cov_state), "_", Sys.Date(), ".csv"),
      content = function(file) {
        out <- cov_d() %>% select(survey_round, state, dimension, category, enterprises_total, registered, unregistered, registered_pct)
        write_asuse_dl(file, out, paste("ASUSE GST Coverage -", input$cov_state, "-", input$cov_dim), "% and Enterprise Count")
      }
    )

    output$cov_wpe_dl <- downloadHandler(
      filename = function() paste0("ASUSE_Workers_Per_Ent_", gsub("[^A-Za-z0-9]+", "_", input$cov_state), "_", Sys.Date(), ".csv"),
      content = function(file) {
        out <- cov_d() %>% select(survey_round, state, dimension, category, workers_reg, workers_unreg, wpe_reg, wpe_unreg)
        write_asuse_dl(file, out, paste("ASUSE Workers per Enterprise -", input$cov_state, "-", input$cov_dim), "Workers per enterprise")
      }
    )

    output$cov_gva_dl <- downloadHandler(
      filename = function() paste0("ASUSE_GVA_Per_Worker_", gsub("[^A-Za-z0-9]+", "_", input$cov_state), "_", Sys.Date(), ".csv"),
      content = function(file) {
        out <- cov_d() %>% select(survey_round, state, dimension, category, gva_cr_total, gva_pw_reg, gva_pw_unreg)
        write_asuse_dl(file, out, paste("ASUSE Annual GVA per Worker -", input$cov_state, "-", input$cov_dim), "Rs per worker per year")
      }
    )

    output$cov_all_dl <- downloadHandler(
      filename = function() paste0("ASUSE_2025_Full_Coverage_", Sys.Date(), ".csv"),
      content = function(file) {
        write_asuse_dl(file, asuse_df, "ASUSE 2025 Enterprise Coverage (All States & Breakdowns)", "See columns")
      }
    )

    # ---- Tab 2: State-by-State Coverage & GST Reach ----
    cov_states_d <- reactive({
      req(input$cov_round)
      if (is.null(asuse_state_df)) return(tibble())
      asuse_state_df %>% filter(survey_round == input$cov_round, state != "All India")
    })

    COV_MAP_SPEC <- list(
      asuse_pct = list(col = "asuse_gst_pct",    state_col = "gst_registered_pct", title = "ASUSE GST-Registered (%)",
                       cols = TEALS5,   color = "#0F8B8D", suffix = "%", fmt_fn = function(x) sprintf("%.1f%%", x)),
      per_1000  = list(col = "gst_per_1000_ent", state_col = "gst_per_1000_ent",   title = "Taxpayers / 1,000 Ent.",
                       cols = VIOLETS5, color = "#7C3AED", suffix = "",  fmt_fn = function(x) sprintf("%.1f", x)),
      gva_reg   = list(col = "asuse_gva_pw_reg", state_col = "gva_pw_reg",         title = "Annual GVA/Worker Reg (Rs)",
                       cols = BLUES5,   color = "#1D4ED8", suffix = "",  fmt_fn = function(x) paste0("Rs ", scales::comma(round(x)))),
      wpe_reg   = list(col = "asuse_wpe_reg",    state_col = "wpe_reg",            title = "Workers / Enterprise (Reg)",
                       cols = ORANGES5, color = "#D97706", suffix = "",  fmt_fn = function(x) sprintf("%.2f", x))
    )

    output$cov_state_map <- renderLeaflet({
      req(india_map5, nrow(india_map5) > 0)
      met <- if (!is.null(input$cov_st_metric) && input$cov_st_metric %in% names(COV_MAP_SPEC)) input$cov_st_metric else "asuse_pct"
      spec <- COV_MAP_SPEC[[met]]
      vals <- india_map5[[spec$col]]
      pal <- leaflet::colorNumeric(palette = spec$cols, domain = vals, na.color = "#dbe3eb")

      pop <- vapply(seq_len(nrow(india_map5)), function(i) {
        r <- india_map5[i, ]
        if (is.na(r$asuse_gst_pct)) {
          return(sprintf("<b>%s</b><br>No ASUSE data", r$Label))
        }
        sprintf(
          "<b>%s</b><br>Unincorporated enterprises: %s<br>ASUSE GST-registered: <b>%.2f%%</b><br>Taxpayers / 1,000 ent.: <b>%s</b><br>Workers/ent (Reg vs Unreg): %.2f vs %.2f<br>GVA/worker (Reg vs Unreg): Rs %s vs Rs %s",
          r$Label,
          cov_fmt_cnt(r$asuse_enterprises),
          r$asuse_gst_pct,
          ifelse(is.na(r$gst_per_1000_ent), "N/A", sprintf("%.1f", r$gst_per_1000_ent)),
          r$asuse_wpe_reg, r$asuse_wpe_unreg,
          scales::comma(round(r$asuse_gva_pw_reg)), scales::comma(round(r$asuse_gva_pw_unreg))
        )
      }, character(1))

      leaflet::leaflet(
        data = india_map5,
        options = leaflet::leafletOptions(minZoom = 4, maxZoom = 7, zoomSnap = 0.25, scrollWheelZoom = FALSE, preferCanvas = TRUE)
      ) %>%
        leaflet::addPolygons(
          layerId = ~cov_state_name,
          fillColor = ~pal(vals),
          fillOpacity = 0.92,
          color = "#ffffff",
          weight = 0.7,
          smoothFactor = 0.2,
          label = lapply(pop, htmltools::HTML),
          labelOptions = leaflet::labelOptions(
            style = list("padding" = "8px 12px", "background" = "rgba(255,255,255,0.97)",
                         "border" = "1px solid #CBD5E1", "border-radius" = "8px",
                         "box-shadow" = "0 6px 16px rgba(11,37,69,0.12)"),
            textsize = "12.5px", direction = "auto"
          ),
          highlightOptions = leaflet::highlightOptions(weight = 2.5, color = "#F4A024", bringToFront = TRUE)
        ) %>%
        leaflet::addLegend(
          position = "bottomright", pal = pal, values = na.omit(vals),
          title = spec$title, opacity = 0.92,
          labFormat = leaflet::labelFormat(suffix = spec$suffix)
        ) %>%
        leaflet::addControl(
          html = htmltools::tags$div(class = "map-watermark", "© deAsra Foundation & FLAME University"),
          position = "bottomleft"
        ) %>%
        leaflet::fitBounds(68, 7, 98, 36)
    })

    observeEvent(input$cov_state, {
      req(india_map5)
      p <- leafletProxy("cov_state_map") %>% clearGroup("cov_state_hi")
      if (!is.null(input$cov_state) && input$cov_state != "All India") {
        sel <- india_map5 %>% filter(cov_state_name == input$cov_state)
        if (nrow(sel) > 0) {
          p %>% addPolygons(
            data = sel, fill = FALSE, color = "#F4A024", weight = 3.5, opacity = 1,
            group = "cov_state_hi", options = pathOptions(interactive = FALSE)
          )
        }
      }
    }, ignoreInit = FALSE)

    observeEvent(input$cov_state_map_shape_click, {
      clicked <- input$cov_state_map_shape_click$id
      if (!is.null(clicked) && clicked %in% asuse_df$state) {
        updateSelectInput(session, "cov_state", selected = clicked)
      }
    })

    output$cov_map_download <- downloadHandler(
      filename = function() paste0("ASUSE_India_Map_", input$cov_st_metric, "_", Sys.Date(), ".png"),
      content = function(file) {
        req(india_map5)
        met <- if (!is.null(input$cov_st_metric) && input$cov_st_metric %in% names(COV_MAP_SPEC)) input$cov_st_metric else "asuse_pct"
        spec <- COV_MAP_SPEC[[met]]
        plot_sf <- india_map5 %>% mutate(map_val = .data[[spec$col]])
        map_img <- ggplot2::ggplot(plot_sf) +
          ggplot2::geom_sf(ggplot2::aes(fill = map_val), colour = "#ffffff", linewidth = 0.28) +
          ggplot2::scale_fill_gradientn(colours = spec$cols, na.value = "#dbe3eb", name = spec$title, labels = scales::comma) +
          ggplot2::labs(
            title = paste("India's Unincorporated Enterprises:", spec$title),
            subtitle = "MoSPI ASUSE 2025 (unit-level weighted estimates) & GSTN GSTR-3B",
            caption = "© deAsra Foundation & FLAME University | Source: MoSPI ASUSE 2025"
          ) +
          ggplot2::coord_sf(datum = NA) +
          ggplot2::theme_minimal(base_size = 12) +
          ggplot2::theme(
            panel.grid = ggplot2::element_blank(),
            axis.title = ggplot2::element_blank(), axis.text = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
            plot.title = ggplot2::element_text(face = "bold", colour = "#0B2545", size = 16),
            plot.subtitle = ggplot2::element_text(colour = "#526277", size = 11),
            plot.caption = ggplot2::element_text(colour = "#526277", size = 8, hjust = 1),
            legend.position = "right", plot.margin = ggplot2::margin(14, 18, 14, 14)
          )
        ggplot2::ggsave(filename = file, plot = map_img, device = "png", width = 11, height = 7, units = "in", dpi = 300, bg = "white")
      }
    )

    output$cov_state_bar <- renderPlotly({
      d <- cov_states_d()
      validate(need(nrow(d) > 0, "State coverage table not available."))
      met <- if (!is.null(input$cov_st_metric) && input$cov_st_metric %in% names(COV_MAP_SPEC)) input$cov_st_metric else "asuse_pct"
      spec <- COV_MAP_SPEC[[met]]
      d <- d %>%
        mutate(val = .data[[spec$state_col]]) %>%
        filter(!is.na(val)) %>%
        arrange(val) %>%
        mutate(state = factor(state, levels = state))
      plot_ly(d, x = ~val, y = ~state, type = "bar", orientation = "h",
              marker = list(color = spec$color),
              text = ~spec$fmt_fn(val), textposition = "outside", cliponaxis = FALSE,
              hovertemplate = paste0("%{y}<br>", spec$title, ": %{text}<extra></extra>")) %>%
        layout(xaxis = list(title = spec$title, range = c(0, max(d$val, na.rm = TRUE) * 1.22)),
               yaxis = list(title = "", tickfont = list(size = 10.5)),
               margin = list(l = 165, r = 55, t = 10, b = 40)) %>% cfg()
    })

    output$cov_state_find <- renderText({
      d <- cov_states_d() %>% filter(enterprises_total >= 50000)
      if (nrow(d) == 0) return("State-level GST coverage across India's unincorporated sector.")
      met <- if (!is.null(input$cov_st_metric) && input$cov_st_metric %in% names(COV_MAP_SPEC)) input$cov_st_metric else "asuse_pct"
      spec <- COV_MAP_SPEC[[met]]
      d <- d %>% mutate(val = .data[[spec$state_col]]) %>% filter(!is.na(val))
      hi <- d[which.max(d$val), ]; lo <- d[which.min(d$val), ]
      sprintf("Among states/UTs with at least 50,000 enterprises, %s ranges from %s in %s to %s in %s.",
              spec$title, spec$fmt_fn(hi$val), hi$state, spec$fmt_fn(lo$val), lo$state)
    })

    output$cov_state_tbl <- renderDT({
      d <- cov_states_d() %>%
        arrange(desc(gst_registered_pct)) %>%
        transmute(
          `State / UT` = state,
          `Total Enterprises` = round(enterprises_total),
          `ASUSE GST-Registered` = round(enterprises_gst),
          `ASUSE GST Share (%)` = round(gst_registered_pct, 2),
          `GSTR-3B Taxpayers (Latest)` = round(gst_taxpayers_elig),
          `Taxpayers per 1,000 Ent.` = round(gst_per_1000_ent, 1),
          `WPE (Reg)` = round(wpe_reg, 2),
          `WPE (Unreg)` = round(wpe_unreg, 2),
          `GVA/Worker Reg (Rs)` = round(gva_pw_reg),
          `GVA/Worker Unreg (Rs)` = round(gva_pw_unreg)
        )
      datatable(d, rownames = FALSE, options = list(pageLength = 12, scrollX = TRUE)) %>%
        formatRound(c("Total Enterprises", "ASUSE GST-Registered", "GSTR-3B Taxpayers (Latest)",
                      "GVA/Worker Reg (Rs)", "GVA/Worker Unreg (Rs)"), 0)
    })

    output$cov_state_dl <- downloadHandler(
      filename = function() paste0("ASUSE_State_GST_Reach_", Sys.Date(), ".csv"),
      content = function(file) {
        write_asuse_dl(file, cov_states_d(), "State-wise ASUSE GST Coverage and Taxpayers per 1,000 Enterprises",
                       "Count / % / Per 1,000", source = "MoSPI ASUSE 2025 & GSTN GSTR-3B")
      }
    )

    # ---- Tab 3: Digital & Formalization Profile ----
    cov_form_d <- reactive({
      req(input$cov_round, input$cov_state)
      if (is.null(asuse_form_raw)) return(tibble())
      asuse_form_raw %>%
        filter(survey_round == input$cov_round, state == input$cov_state, metric != "any_reg") %>%
        mutate(share_pct = as.numeric(share_pct), enterprises = as.numeric(enterprises))
    })

    output$cov_form_chart <- renderPlotly({
      d <- cov_form_d()
      validate(need(nrow(d) > 0, "Formalization profile data not available."))
      ord <- d %>% filter(gst_status == "Registered") %>% arrange(share_pct) %>% pull(label)
      d <- d %>% mutate(label = factor(label, levels = ord))
      plot_ly(d, x = ~share_pct, y = ~label, color = ~gst_status,
              colors = c("Registered" = "#0F8B8D", "Unregistered" = "#94A3B8"),
              type = "bar", orientation = "h",
              text = ~sprintf("%.1f%%", share_pct), textposition = "outside",
              hovertemplate = "%{y}<br>%{fullData.name}: %{x:.1f}% (%{customdata})<extra></extra>",
              customdata = ~cov_fmt_cnt(enterprises)) %>%
        layout(barmode = "group",
               xaxis = list(title = "% of enterprises in group", ticksuffix = "%", range = c(0, 108)),
               yaxis = list(title = ""),
               legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.18),
               margin = list(l = 220, r = 45, b = 55)) %>% cfg()
    })

    output$cov_form_find <- renderText({
      d <- cov_form_d() %>% filter(metric == "internet")
      if (nrow(d) < 2) return("GST-registered enterprises show markedly higher digital adoption and multi-scheme formalization.")
      reg_v <- d$share_pct[d$gst_status == "Registered"][1]
      unr_v <- d$share_pct[d$gst_status == "Unregistered"][1]
      sprintf("In %s, %.1f%% of GST-registered unincorporated enterprises used the internet in the last 365 days, compared with %.1f%% of unregistered firms.",
              input$cov_state, reg_v, unr_v)
    })

    output$cov_form_dl <- downloadHandler(
      filename = function() paste0("ASUSE_Formalization_Profile_", gsub("[^A-Za-z0-9]+", "_", input$cov_state), "_", Sys.Date(), ".csv"),
      content = function(file) {
        write_asuse_dl(file, cov_form_d(), paste("ASUSE Digital & Formalization Profile -", input$cov_state), "% of group")
      }
    )
  }
}

shinyApp(ui, server)
