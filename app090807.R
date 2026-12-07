# ============================================================
# app.R — GST INSIGHTS: Tracking India’s enterprises through GST data
# ------------------------------------------------------------
# Revision 2026-11-23 (built against "Feedback on the GST Dashboard", 12 Oct 2026)
#  * Home: five headline numbers (latest period + change), each linked to its lens
#  * Global period + state filters in the sidebar, applied on every lens page
#  * One chart template: finding, unit, source, AS-OF DATE + CSV/Excel download
#    on every chart (files carry title, unit, source, as-of, filters, citation)
#  * Policy-change markers on every time series
#  * Small business: counts AND shares AND growth, invoices per taxpayer,
#    tax per invoice, cash share of tax, trend by class, threshold cautions
#  * Compliance: rates by state, quarter-end (QRMP) toggle, state ranking
#  * State profiles: GSDP base-year warning, revenue per GSTR-3B filer
#  * Data & methods: dictionary (formula, frequency), sources, change log,
#    per-page long-format downloads, full database with citation/version
#  * "Back to Home" on every lens, phone-width CSS, council minutes caveats
# ============================================================

# ---- Libraries ----
library(shiny)
library(shinydashboard)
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

HAS_XLSX <- requireNamespace("writexl", quietly = TRUE)   # Excel downloads if installed

APP_VERSION <- "v1.1 (2026-11-23)"
CITATION    <- paste0("deAsra Foundation & FLAME University (2026). GST Insights, ", APP_VERSION,
                      ". https://gst.gov.in/download/gststatistics (source data).")

# ---- Council Tracker Module Sources ----
tryCatch({
  source("R/council_data.R")
  source("R/council_module.R")
  council_data <- read_council_data("data")
}, error = function(e) {
  council_data <<- NULL
  councilTrackerUI <<- function(...) div(class = "p-3", "Council module files not found.")
  councilTrackerServer <<- function(...) {}
})

# -------------------------
# Brand colors
# -------------------------
brand_colors <- list(
  primary = "#2C3E50", secondary = "#3498DB", success = "#27AE60", warning = "#E67E22",
  info = "#16A085", light = "#ECF0F1", dark = "#34495E", white = "#FFFFFF"
)

# =====================================================================
# Landing Page CSS & UI Helpers
# =====================================================================
gst_css <- "
@import url('https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&family=Merriweather:wght@700&display=swap');

:root{
  --navy:#0B2545;  --navy-2:#13315C;  --teal:#0F8B8D;
  --saffron:#F4A024; --ink:#1F2933;  --muted:#5F6B7A;
  --page:#F4F6F9;  --line:#E3E8EF;
}
body, .content-wrapper, .main-sidebar, .main-header .logo, .main-header .navbar{
  font-family:'Inter','Segoe UI',Arial,sans-serif !important;
}
.content-wrapper{ background:var(--page) !important; }

.main-header .logo{
  background:var(--navy) !important; color:#fff !important;
  font-weight:600; font-size:18px; letter-spacing:.2px;
  border-bottom:3px solid var(--saffron);
}
.main-header .logo img{ margin-right:10px; margin-top:-4px; border-radius:6px; }
.main-header .navbar{ background:var(--navy) !important; border-bottom:3px solid var(--saffron); }
.main-header .sidebar-toggle:hover{ background:var(--navy-2) !important; }

.main-sidebar, .left-side{ background:linear-gradient(180deg,var(--navy) 0%,#0A1D38 100%) !important; }
.sidebar-menu > li > a{
  color:#C9D3E0 !important; padding:13px 18px; font-size:14px;
  border-left:4px solid transparent; transition:all .15s ease;
}
.sidebar-menu > li > a > .fa{ width:22px; color:#8FA3BF; }
.sidebar-menu > li:hover > a{ background:var(--navy-2) !important; color:#fff !important; }
.sidebar-menu > li.active > a{ background:var(--navy-2) !important; color:#fff !important; border-left-color:var(--saffron); }
.sidebar-menu > li.active > a > .fa{ color:var(--saffron); }

.hero{
  position:relative; overflow:hidden; border-radius:14px;
  padding:38px 40px 34px; margin:8px 0 22px; color:#fff;
  background:
    radial-gradient(circle at 85% 20%, rgba(15,139,141,.55) 0, rgba(15,139,141,0) 45%),
    linear-gradient(120deg,var(--navy) 0%,var(--navy-2) 100%);
  box-shadow:0 8px 24px rgba(11,37,69,.18);
}
.hero:after{
  content:''; position:absolute; left:0; right:0; bottom:0; height:5px;
  background:linear-gradient(90deg,#F4A024 0 33.3%,#ffffff 33.3% 66.6%,#138808 66.6% 100%);
}
.hero .eyebrow{ letter-spacing:1px; font-size:12px; color:var(--saffron); font-weight:600; margin-bottom:10px; }
.hero h1{ font-family:'Merriweather',Georgia,serif; font-weight:700; font-size:34px; line-height:1.25; margin:0 0 12px; }
.hero p{ max-width:760px; font-size:15.5px; line-height:1.6; color:#D5DFEC; margin:0; }

.section-title{
  font-size:13px; font-weight:700; letter-spacing:1.5px; text-transform:uppercase;
  color:var(--muted); margin:6px 0 14px;
}

/* ---------- home KPIs: five headline numbers ---------- */
.kpi-grid { display:grid; grid-template-columns:repeat(5, 1fr); gap:15px; margin-bottom:25px; }
.home-kpi-link { text-decoration:none !important; color:inherit; display:block; }
.home-kpi-link .dcard { padding:18px 10px; text-align:center; border-top-width:4px; align-items:center; height:100%; }
.home-kpi-link:hover .dcard { transform:translateY(-4px); box-shadow:0 12px 20px rgba(0,0,0,0.1); }
.kpi-chg { font-size:11.5px; font-weight:600; margin-top:6px; }
.kpi-chg.up { color:#15803D; } .kpi-chg.down { color:#B91C1C; } .kpi-chg.flat { color:#64748B; }
@media (max-width: 1200px) { .kpi-grid { grid-template-columns:repeat(3, 1fr); } }
@media (max-width: 768px)  { .kpi-grid { grid-template-columns:repeat(2, 1fr); } }
@media (max-width: 480px)  { .kpi-grid { grid-template-columns:1fr; } }

.card-grid{ display:grid; grid-template-columns:repeat(auto-fill,minmax(300px,1fr)); gap:20px; }
.dcard{
  position:relative; background:#fff; border:1px solid var(--line); border-radius:12px;
  padding:22px 22px 20px; display:flex; flex-direction:column;
  border-top:4px solid var(--accent,var(--teal));
  box-shadow:0 1px 3px rgba(16,24,40,.06); transition:transform .15s ease, box-shadow .15s ease;
}
.dcard:hover{ transform:translateY(-3px); box-shadow:0 12px 26px rgba(16,24,40,.12); }
.dcard .icon-wrap{
  width:46px; height:46px; border-radius:11px; display:flex; align-items:center; justify-content:center;
  font-size:21px; color:var(--accent,var(--teal));
  background:color-mix(in srgb, var(--accent,var(--teal)) 12%, white); margin-bottom:14px;
}
.dcard .tag{
  position:absolute; top:18px; right:20px; font-size:11px; font-weight:600;
  color:var(--muted); background:var(--page); border-radius:999px; padding:3px 10px;
}
.dcard h3{ font-size:17px; font-weight:600; color:var(--ink); margin:0 0 8px; }
.dcard p{ font-size:13.5px; line-height:1.6; color:var(--muted); margin:0 0 18px; flex:1; }
.dcard .btn.dcard-btn{
  align-self:flex-start; background:var(--accent,var(--teal)); color:#fff; border:0;
  border-radius:8px; padding:8px 18px; font-weight:600; font-size:13.5px;
}
.dcard .btn.dcard-btn:hover{ filter:brightness(1.1); }
.dcard .btn.dcard-btn .fa{ margin-left:6px; }

.lead-finding {
  background:#F0F9FA; border-left:4px solid var(--teal); padding:14px 18px; margin-bottom:20px;
  border-radius:4px; font-size:15px; font-weight:600; color:var(--navy);
  display:flex; align-items:center; box-shadow:0 1px 2px rgba(0,0,0,0.05);
}
.lead-finding::before {
  content:'\\f0eb'; font-family:'Font Awesome 5 Free'; font-weight:900;
  margin-right:12px; color:var(--saffron); font-size:18px;
}

/* ---------- caution / caveat box ---------- */
.caveat { background:#FFFBEB; border:1px solid #FCD34D; color:#78350F; border-radius:6px;
  padding:10px 14px; font-size:12.5px; line-height:1.55; margin-bottom:16px; }
.caveat b { color:#92400E; }

/* ---------- lens header: back to home + active filters ---------- */
.lens-bar { display:flex; justify-content:space-between; align-items:center; flex-wrap:wrap; gap:8px; margin-bottom:10px; }
.lens-bar .back-home { font-size:13px; font-weight:600; color:var(--teal); }
.filter-chips .chip2 { display:inline-block; background:#E6F4F4; color:#0B4F50; border-radius:999px;
  padding:3px 10px; margin:2px 4px 2px 0; font-size:11.5px; font-weight:600; }
.filter-chips .chip2.na { background:#F1F5F9; color:#64748B; font-weight:500; }

/* ---------- chart caption + downloads ---------- */
.chart-dl { display:inline-flex; gap:6px; float:right; }
.chart-dl .btn { padding:2px 9px; font-size:11.5px; }

.gst-footer{
  margin:30px 0 8px; padding-top:16px; border-top:1px solid var(--line);
  font-size:12.5px; color:var(--muted); display:flex; justify-content:space-between; flex-wrap:wrap; gap:8px;
}
.gst-footer a{ color:var(--teal); font-weight:600; }

.home-map-card{ background:#fff; border:1px solid var(--line); border-radius:14px; padding:20px 22px; margin:0 0 26px; box-shadow:0 2px 8px rgba(16,24,40,.05); }
.home-map-heading{ margin:0 0 5px; color:var(--navy); font-size:21px; font-weight:700; }
.home-map-description{ color:var(--muted); font-size:13.5px; line-height:1.55; margin:0 0 14px; }
.home-map-wrap .leaflet-container{ background:#f7fafc; border:1px solid #e6edf4; border-radius:10px; }
.home-map-footer{ display:flex; justify-content:space-between; align-items:center; flex-wrap:wrap; gap:10px; margin-top:12px; }
.home-map-note{ color:var(--muted); font-size:11.5px; line-height:1.45; max-width:720px; }
.map-watermark{
  background:rgba(255,255,255,.9); border:1px solid rgba(203,213,225,.9); border-radius:4px; padding:4px 7px;
  color:#334155; font-size:10px; font-weight:600; box-shadow:0 1px 4px rgba(15,23,42,.10); white-space:nowrap;
}
.info.legend.leaflet-control { min-width:140px !important; padding:12px 16px !important; background:rgba(255,255,255,0.95) !important; border-radius:8px !important; }

.cumul-wrapper { background:#ffffff; border:1px solid var(--line); border-radius:12px; padding:30px; margin-bottom:25px; box-shadow:0 1px 3px rgba(16,24,40,.06); }
.cumul-grid { display:grid; grid-template-columns:repeat(4, 1fr); gap:30px 20px; text-align:center; }
.cumul-item { display:flex; flex-direction:column; align-items:center; }
.cumul-icon { width:72px; height:72px; border-radius:50%; display:flex; align-items:center; justify-content:center; font-size:32px; margin-bottom:12px; }
.cumul-val { font-size:19px; font-weight:700; color:#111827; margin-bottom:6px; }
.cumul-lbl { font-size:14px; color:#475569; line-height:1.3; font-weight:500; }
.cumul-star { color:#D32F2F; font-weight:700; margin-left:2px;}
.cumul-footer { margin-top:25px; font-size:14px; color:#111827; font-weight:500; }
@media (max-width: 992px) { .cumul-grid { grid-template-columns:repeat(2, 1fr); } }
@media (max-width: 480px) { .cumul-grid { grid-template-columns:1fr; } }

/* ---------- phone width ---------- */
@media (max-width: 768px){
  .hero{ padding:24px 18px 22px; } .hero h1{ font-size:24px; } .hero p{ font-size:14px; }
  .home-map-card{ padding:14px; } .home-map-heading{ font-size:18px; }
  .home-map-wrap .leaflet-container{ height:55vh !important; }
  .kpi-container{ flex-direction:column; }
  .dash-header{ flex-direction:column; align-items:flex-start !important; gap:10px; }
  .dash-header .btn-group{ flex-wrap:wrap; }
  .content{ padding:8px !important; }
  .nav-tabs > li > a, .nav-pills > li > a{ padding:6px 8px; font-size:12.5px; }
  .chart-dl{ float:none; display:flex; margin-top:6px; }
  .lead-finding{ font-size:13.5px; }
  .small-box h3{ font-size:20px !important; }
  .main-header .logo{ font-size:14px; }
}
"

dash_card <- function(id, title, desc, icon_name, accent, tag = NULL, btn = "Open section") {
  div(class = "dcard", style = paste0("--accent:", accent, ";"),
      if (!is.null(tag)) span(class = "tag", tag),
      div(class = "icon-wrap", icon(icon_name)),
      h3(title), p(desc),
      actionButton(id, tagList(btn, icon("arrow-right")), class = "dcard-btn"))
}

GST_SRC_LINK <- HTML("<a href='https://www.gst.gov.in/download/gststatistics' target='_blank' style='color:#3498DB;text-decoration:none;'>GST Statistics (GSTN)</a>")

# Download buttons for one chart. `id` must be registered in the server with register_dl().
chart_dl_ui <- function(id) {
  span(class = "chart-dl",
       downloadButton(paste0(id, "_csv"), "CSV", class = "btn-default btn-xs"),
       if (HAS_XLSX) downloadButton(paste0(id, "_xlsx"), "Excel", class = "btn-default btn-xs"))
}

# One chart template: finding, unit, source, as-of date, download.
# `asof` may be a string or a uiOutput id wrapped with asof_out().
chart_caption <- function(finding, unit, asof = NULL, source = NULL, dl = NULL) {
  if (is.null(source)) source <- GST_SRC_LINK
  div(style = "background-color:#F8FAFC;border:1px solid #E2E8F0;border-top:none;padding:10px 14px;font-size:12.5px;color:#475569;border-bottom-left-radius:6px;border-bottom-right-radius:6px;margin-top:-5px;margin-bottom:15px;z-index:10;position:relative;overflow:hidden;",
      if (!is.null(dl)) chart_dl_ui(dl),
      div(style = "margin-bottom:6px;", tags$strong(style = "color:#0F8B8D;", "Finding: "), finding),
      div(style = "font-size:11.5px;color:#64748B;",
          tags$strong("Unit: "), unit,
          tags$span(" | ", style = "color:#CBD5E1;margin:0 4px;"),
          tags$strong("Source: "), source,
          if (!is.null(asof)) tagList(tags$span(" | ", style = "color:#CBD5E1;margin:0 4px;"),
                                      tags$strong("As of: "), asof))
  )
}
asof_out <- function(id) textOutput(id, inline = TRUE)

back_home <- function(id) actionLink(id, tagList(icon("arrow-left"), " Back to Home"), class = "back-home")
lens_bar <- function(back_id, chips_id) {
  div(class = "lens-bar", back_home(back_id), uiOutput(chips_id, class = "filter-chips"))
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
    img.onerror = function () { window.alert("The branded PNG could not be created. Please try again."); };
    img.src = dataUrl;
  }
  document.addEventListener("click", function (event) {
    var button = event.target && event.target.closest ? event.target.closest(".modebar-btn") : null;
    if (!button) return;
    var title = ((button.getAttribute("data-title") || button.getAttribute("title") || "") + "").toLowerCase();
    if (title.indexOf("download plot as a png") === -1 && title.indexOf("download plot as png") === -1) return;
    var gd = button.closest(".js-plotly-plot");
    if (!gd || !window.Plotly || !window.Plotly.toImage) return;
    event.preventDefault(); event.stopPropagation(); event.stopImmediatePropagation();
    window.Plotly.toImage(gd, { format: "png", width: gd.clientWidth || 1200, height: gd.clientHeight || 700, scale: 2 })
      .then(function (dataUrl) { addWatermarkAndDownload(gd, dataUrl); })
      .catch(function () { window.alert("The branded PNG could not be created. Please try again."); });
  }, true);
})();
'

# =====================================================================
# State name normalisation (used to keep the global state filter in sync)
# =====================================================================
norm_state <- function(x) {
  x <- toupper(trimws(as.character(x)))
  x <- gsub("&", "AND", x, fixed = TRUE)
  x <- gsub("\\s+", " ", x)
  x <- dplyr::recode(x,
    "ANDAMAN AND NICOBAR ISLANDS" = "ANDAMAN AND NICOBAR",
    "ORISSA" = "ODISHA", "UTTARANCHAL" = "UTTARAKHAND", "NCT OF DELHI" = "DELHI",
    "GUJRAT" = "GUJARAT", "TELENGANA" = "TELANGANA", "PONDICHERRY" = "PUDUCHERRY",
    "DADRA AND NAGAR HAVELI AND DAMAN AND DIU" = "DADRA AND NAGAR HAVELI")
  x
}
# Pick the element of `pool` that matches the display name `st`
match_state <- function(st, pool) {
  if (is.null(st) || length(pool) == 0) return(character(0))
  pool[norm_state(pool) == norm_state(st)][1]
}

# =====================================================================
# Policy-change markers (shared by every time series)
# =====================================================================
policy_markers <- data.frame(
  date = as.Date(c("2018-04-01", "2019-04-01", "2020-04-01", "2020-10-01",
                   "2021-01-01", "2023-08-01", "2025-04-01", "2025-09-01")),
  event = c("E-way bill (inter-state)",
            "Threshold ↑ Rs 40L; composition ↑ Rs 1.5Cr",
            "COVID-19 Lockdown",
            "E-invoicing (>₹500Cr)",
            "QRMP Scheme Launch",
            "E-invoicing to ₹5Cr",
            "2FA Mandatory",
            "Rate Rationalisation (GST 2.0)"),
  stringsAsFactors = FALSE
)

policy_layers <- function(from, to, color = "#E67E22") {
  if (is.null(from) || is.null(to) || is.na(from) || is.na(to)) return(list(shapes = list(), annotations = list()))
  pm <- policy_markers[policy_markers$date >= as.Date(from) & policy_markers$date <= as.Date(to), ]
  list(
    shapes = lapply(seq_len(nrow(pm)), function(i) list(
      type = "line", xref = "x", yref = "paper",
      x0 = as.character(pm$date[i]), x1 = as.character(pm$date[i]), y0 = 0, y1 = 1,
      line = list(dash = "dot", color = color, width = 1.3))),
    annotations = lapply(seq_len(nrow(pm)), function(i) list(
      x = as.character(pm$date[i]), y = 0.98, xref = "x", yref = "paper", text = pm$event[i],
      showarrow = FALSE, font = list(size = 9.5, color = color), textangle = -90,
      xanchor = "right", yanchor = "top"))
  )
}

# Add markers to a plotly object, keeping any shapes/annotations passed in
with_policy <- function(p, dates, shapes = list(), annotations = list()) {
  dates <- dates[!is.na(dates)]
  if (length(dates) == 0) return(layout(p, shapes = shapes, annotations = annotations))
  pl <- policy_layers(min(dates), max(dates))
  layout(p, shapes = c(shapes, pl$shapes), annotations = c(annotations, pl$annotations))
}

# =====================================================================
# GSTR Module: Global Helper Functions & Variables
# =====================================================================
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
  if (nrow(raw) == 0 || ncol(raw) < 7) {
    return(tibble(state = character(), month = as.Date(character()), elig = numeric(), ontime = numeric(),
                  total = numeric(), tot_c = numeric(), on_c = numeric(), fhi = numeric(), ot = numeric(),
                  on_s = numeric(), late_s = numeric(), nf_s = numeric(), code = character(),
                  fy = numeric(), ring = numeric(), fm = numeric()))
  }
  d <- as.data.frame(raw)[, 1:7]
  names(d) <- c("state_cd", "state", "month", "elig", "ontime", "late_raw", "total")
  num <- function(x) readr::parse_number(as.character(x), na = c("", "NA", "-"))
  d <- d %>%
    mutate(elig = num(elig), ontime = num(ontime), total = num(total),
           month = as.Date(substr(as.character(month), 1, 10))) %>%
    select(state, month, elig, ontime, total) %>%
    filter(!is.na(elig), elig > 0)

  all_in <- d %>%
    group_by(month) %>%
    summarise(across(c(elig, ontime, total), ~ sum(.x, na.rm = TRUE)), .groups = "drop") %>%
    mutate(state = "All India")

  bind_rows(d, all_in) %>%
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
    theme(panel.grid.minor = element_blank(), legend.position = "bottom",
          plot.title = element_text(face = "bold"),
          plot.background = element_rect(fill = "#EDF0F4", colour = NA),
          panel.background = element_rect(fill = NA, colour = NA))
}

metric_name <- c(fhi = "Filing health", ot = "On-time share")

stat_box <- function(value, label, colour) {
  div(style = paste0("border-left:4px solid ", colour, ";padding-left:10px;margin-bottom:12px;"),
      div(style = "font-size:1.35rem;font-weight:700;line-height:1.15;", value),
      div(style = "font-size:.85rem;color:#566377;", label))
}

QTR_END <- c(3, 6, 9, 12)

# ---------------------------------------------------------------------
# GSTR Module UI & Server
# ---------------------------------------------------------------------
gstrExplorerUI <- function(id, d_list) {
  ns <- NS(id)
  d <- d_list[[1]]
  months <- sort(unique(d$month))
  labels <- format(months, "%b %Y")
  states <- c("All India", sort(setdiff(unique(d$state), "All India")))

  tagList(
    fluidRow(
      column(2, radioButtons(ns("form"), "Dataset", choices = names(d_list), inline = TRUE)),
      column(3, selectInput(ns("state"), "State", choices = states, selected = "All India")),
      column(3, radioButtons(ns("metric"), "Measure",
                             choices = c("Filing health" = "fhi", "On-time share" = "ot"), inline = TRUE),
             checkboxInput(ns("qend"), "Quarter-end months only (fair comparison with QRMP filers)", value = FALSE)),
      column(4, shinyWidgets::sliderTextInput(
        ns("month"), "Month", choices = if (length(labels)) labels else "n/a",
        selected = if (length(labels)) tail(labels, 1) else "n/a",
        grid = FALSE, width = "100%",
        animate = animationOptions(interval = 500, loop = FALSE,
                                   playButton = HTML("<i class='fa fa-play'></i> Play"),
                                   pauseButton = HTML("<i class='fa fa-pause'></i> Pause"))))
    ),
    div(class = "caveat",
        tags$b("Why quarter-end months? "),
        "Taxpayers under the QRMP scheme (from Jan 2021) file GSTR-3B and GSTR-1 only in the quarter-end month, ",
        "so the number due to file swings from about 0.96 crore to 1.44 crore across months. ",
        "Compare months like-for-like with the quarter-end toggle."),
    tabsetPanel(
      tabPanel("Filing Timeline",
               fluidRow(
                 column(6,
                        girafeOutput(ns("clock"), height = "620px"),
                        chart_caption("Overall filing compliance remains robust, but on-time discipline consistently trails behind.",
                                      "Percentage of eligible taxpayers (%)", asof = textOutput(ns("asof"), inline = TRUE),
                                      dl = ns("dl_clock"))),
                 column(6,
                        h4("Where eligible taxpayers ended up", style = "margin-top:20px;"),
                        p("Share of eligible taxpayers by outcome (rates, not counts). The black line marks the selected month; orange dotted lines mark policy changes."),
                        plotlyOutput(ns("comp"), height = "450px"),
                        chart_caption(textOutput(ns("comp_finding"), inline = TRUE),
                                      "Percentage of eligible taxpayers (%)", asof = textOutput(ns("asof2"), inline = TRUE),
                                      dl = ns("dl_comp")),
                        uiOutput(ns("readout")))
               )),
      tabPanel("Compare States",
               br(),
               p("On-time, late and not-filed rates by state for the selected month."),
               plotlyOutput(ns("rank"), height = "820px"),
               chart_caption(textOutput(ns("rank_finding"), inline = TRUE),
                             "Percentage of eligible taxpayers (%)", asof = textOutput(ns("asof3"), inline = TRUE),
                             dl = ns("dl_rank")))
    ),
    div(style = "text-align: right; margin-top: 20px;", uiOutput(ns("d4_dl_ui")))
  )
}

gstrExplorerServer <- function(id, d_list, g_state, g_period, reg_dl) {
  all_months <- sort(unique(d_list[[1]]$month))

  moduleServer(id, function(input, output, session) {

    d <- reactive({ req(input$form); d_list[[input$form]] })

    # months allowed by the global period filter and the quarter-end toggle
    months_ok <- reactive({
      m <- sort(unique(d()$month))
      pr <- g_period()
      if (!is.null(pr)) m <- m[m >= floor_date(pr[1], "month") & m <= pr[2]]
      if (isTRUE(input$qend)) m <- m[month(m) %in% QTR_END]
      if (length(m) == 0) m <- sort(unique(d()$month))
      m
    })

    observeEvent(months_ok(), {
      lab <- format(months_ok(), "%b %Y")
      sel <- if (!is.null(input$month) && input$month %in% lab) input$month else tail(lab, 1)
      shinyWidgets::updateSliderTextInput(session, "month", choices = lab, selected = sel)
    })

    # global state -> local selector
    observeEvent(g_state(), {
      st <- if (g_state() == "All India") "All India" else match_state(g_state(), unique(d()$state))
      if (length(st) && !is.na(st) && !identical(st, input$state)) updateSelectInput(session, "state", selected = st)
    })

    m_sel <- reactive({
      req(input$month)
      m <- months_ok()
      out <- m[match(input$month, format(m, "%b %Y"))]
      if (is.na(out)) tail(m, 1) else out
    })

    dat <- reactive({
      req(input$metric)
      x <- d() %>% filter(month %in% months_ok()) %>% mutate(v = if (input$metric == "fhi") fhi else ot)
      x
    })

    asof_txt <- reactive(paste0(format(m_sel(), "%b %Y"), " (data to ", format(max(d()$month, na.rm = TRUE), "%b %Y"), ")"))
    output$asof  <- renderText(asof_txt())
    output$asof2 <- renderText(asof_txt())
    output$asof3 <- renderText(asof_txt())

    output$d4_dl_ui <- renderUI(downloadButton(session$ns("d4_dl_real"), "Download page data (CSV)", class = "btn-primary"))
    output$d4_dl_real <- downloadHandler(
      filename = function() paste0("GSTR_Data_", Sys.Date(), ".csv"),
      content = function(file) write.csv(dat(), file, row.names = FALSE)
    )

    output$clock <- renderGirafe({
      s  <- dat() %>% filter(state == input$state)
      cur <- s %>% filter(month == m_sel())
      val <- if (nrow(cur) == 0 || is.na(cur$v[1])) "n/a" else percent(cur$v[1], accuracy = 0.1)
      bg_color <- "#0F172A"; text_main <- "#F8FAFC"; text_sub <- "#94A3B8"
      lab_fun <- function(df) paste0(format(df$month, "%b %Y"), "\n", metric_name[[input$metric]], ": ",
                                     ifelse(is.na(df$v), "No Data", percent(df$v, accuracy = 0.1)))
      s$hover_info <- lab_fun(s); cur$hover_info <- lab_fun(cur)

      p <- ggplot(s, aes(x = fm, y = fy, fill = v)) +
        geom_tile_interactive(aes(tooltip = hover_info), colour = bg_color, linewidth = 0.8) +
        geom_tile_interactive(data = cur, aes(tooltip = hover_info), fill = NA, colour = "#F4A024", linewidth = 2.5) +
        scale_x_continuous(breaks = 1:12, labels = month.abb[c(4:12, 1:3)], position = "top", limits = c(0.5, 12.5)) +
        scale_y_reverse(breaks = unique(s$fy)) +
        fill_scale(input$metric) +
        labs(title = input$state,
             subtitle = paste0(input$form, " ", tolower(metric_name[[input$metric]]), " - ", format(m_sel(), "%B %Y"), ": ", val),
             x = NULL, y = "Financial Year") +
        theme_minimal() +
        theme(plot.margin = margin(15, 15, 15, 15),
              plot.title = element_text(size = 20, face = "bold", colour = text_main, margin = margin(b = 5)),
              plot.subtitle = element_text(size = 14, colour = "#82B1FF", margin = margin(b = 15)),
              plot.background = element_rect(fill = bg_color, colour = NA),
              panel.background = element_rect(fill = bg_color, colour = NA),
              panel.grid = element_blank(),
              axis.text.y = element_text(size = 11, face = "bold", colour = text_sub),
              axis.text.x = element_text(size = 11, face = "bold", colour = text_main),
              axis.title.y = element_text(size = 12, colour = text_sub, margin = margin(r = 10)),
              legend.position = "bottom", legend.text = element_text(colour = text_main))
      girafe(ggobj = p, width_svg = 8, height_svg = 6,
             options = list(opts_sizing(rescale = TRUE, width = 1),
                            opts_tooltip(css = "background-color:#1E293B;color:#FFFFFF;padding:10px;border-radius:6px;font-family:Arial;font-size:13px;border:1px solid #38BDF8;", opacity = 0.95),
                            opts_hover(css = "stroke:#38BDF8;stroke-width:3px;cursor:pointer;")))
    })

    comp_data <- reactive({
      d() %>% filter(state == input$state, month %in% months_ok()) %>%
        select(month, elig, on_s, late_s, nf_s) %>% arrange(month)
    })

    output$comp <- renderPlotly({
      s <- comp_data() %>%
        select(month, on_s, late_s, nf_s) %>%
        pivot_longer(-month, names_to = "part", values_to = "share") %>%
        mutate(part = factor(part, levels = c("nf_s", "late_s", "on_s"),
                             labels = c("Not filed", "Filed late", "Filed on time")),
               hover_text = paste0("<b>", part, "</b><br>", format(month, "%b %Y"), "<br>Share: ", percent(share, accuracy = 0.1)))
      validate(need(nrow(s) > 0, "No data for this selection."))
      geom_fun <- if (isTRUE(input$qend)) geom_col(position = "stack", na.rm = TRUE, width = 60) else geom_area(position = "stack", na.rm = TRUE)
      p <- ggplot(s, aes(x = month, y = share, fill = part, group = part, text = hover_text)) +
        geom_fun +
        scale_fill_manual(values = c("Not filed" = col_nf, "Filed late" = col_late, "Filed on time" = col_on), name = NULL) +
        scale_y_continuous(labels = percent, expand = c(0, 0)) +
        scale_x_date(expand = c(0, 0), date_breaks = "1 year", date_labels = "%Y") +
        labs(x = NULL, y = NULL) + theme_gstr(12)
      sel_line <- list(list(type = "line", x0 = as.character(m_sel()), x1 = as.character(m_sel()),
                            y0 = 0, y1 = 1, yref = "paper", xref = "x",
                            line = list(color = "#16213A", width = 1.5, dash = "solid")))
      ggplotly(p, tooltip = "text") %>%
        layout(legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.15),
               hovermode = "x unified", margin = list(b = 40)) %>%
        with_policy(s$month, shapes = sel_line) %>%
        config(displaylogo = FALSE)
    })

    output$comp_finding <- renderText({
      x <- comp_data() %>% filter(!is.na(on_s))
      if (nrow(x) < 2) return("Visualizes the gap between eligible taxpayers and those who file by the due date.")
      a <- x[1, ]; b <- x[nrow(x), ]
      sprintf("In %s, %s of eligible %s filers in %s filed on time and %s did not file, against %s on time in %s.",
              format(b$month, "%b %Y"), percent(b$on_s, 0.1), input$form, input$state,
              percent(b$nf_s, 0.1), percent(a$on_s, 0.1), format(a$month, "%b %Y"))
    })

    rank_data <- reactive({
      d() %>% filter(month == m_sel(), state != "All India", !is.na(elig), elig > 0) %>%
        transmute(state, month, eligible = elig, on_time = on_s, late = late_s, not_filed = nf_s) %>%
        arrange(desc(on_time))
    })

    output$rank <- renderPlotly({
      r <- rank_data()
      validate(need(nrow(r) > 0, "No state data for this month."))
      r$state <- factor(r$state, levels = rev(r$state))
      nat <- d() %>% filter(state == "All India", month == m_sel())
      p <- plot_ly(r, y = ~state, x = ~on_time * 100, type = "bar", orientation = "h", name = "Filed on time",
                   marker = list(color = col_on), hovertemplate = "%{y}<br>On time: %{x:.1f}%<extra></extra>") %>%
        add_trace(x = ~late * 100, name = "Filed late", marker = list(color = col_late),
                  hovertemplate = "%{y}<br>Late: %{x:.1f}%<extra></extra>") %>%
        add_trace(x = ~not_filed * 100, name = "Not filed", marker = list(color = col_nf),
                  hovertemplate = "%{y}<br>Not filed: %{x:.1f}%<extra></extra>") %>%
        layout(barmode = "stack", xaxis = list(title = "% of eligible taxpayers", range = c(0, 100), ticksuffix = "%"),
               yaxis = list(title = ""), legend = list(orientation = "h", y = -0.06),
               margin = list(l = 170, r = 20, t = 10, b = 40))
      if (nrow(nat) == 1 && !is.na(nat$on_s)) {
        p <- layout(p, shapes = list(list(type = "line", xref = "x", yref = "paper", x0 = nat$on_s * 100, x1 = nat$on_s * 100,
                                          y0 = 0, y1 = 1, line = list(color = "#16213A", dash = "dash", width = 1.5))),
                    annotations = list(list(x = nat$on_s * 100, y = 1.01, xref = "x", yref = "paper", showarrow = FALSE,
                                            text = paste("All India on time:", percent(nat$on_s, 0.1)), font = list(size = 11))))
      }
      config(p, displaylogo = FALSE)
    })

    output$rank_finding <- renderText({
      r <- rank_data() %>% filter(!is.na(on_time))
      if (nrow(r) < 2) return("Compares on-time filing rates across states.")
      sprintf("On-time %s filing in %s ranged from %s in %s to %s in %s.",
              input$form, format(m_sel(), "%B %Y"), percent(r$on_time[1], 0.1), r$state[1],
              percent(r$on_time[nrow(r)], 0.1), r$state[nrow(r)])
    })

    output$readout <- renderUI({
      r <- d() %>% filter(state == input$state, month == m_sel())
      if (nrow(r) == 0 || is.na(r$elig)) return(stat_box("n/a", "The source has no row for this state and month.", "#D3DAE4"))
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

    # ---- per-chart downloads ----
    src <- "GSTN return-filing statistics"
    reg_dl(session$ns("dl_clock"), function() dat() %>% filter(state == input$state) %>%
             transmute(state, month, financial_year = fy, measure = metric_name[[input$metric]], value_pct = round(v * 100, 2)),
           list(title = function() paste(input$form, metric_name[[input$metric]], "-", input$state),
                unit = "% of eligible taxpayers", source = src, asof = asof_txt),
           output = output)
    reg_dl(session$ns("dl_comp"), function() comp_data() %>%
             transmute(state = input$state, return = input$form, month, eligible = elig,
                       on_time_pct = round(on_s * 100, 2), late_pct = round(late_s * 100, 2), not_filed_pct = round(nf_s * 100, 2)),
           list(title = function() paste(input$form, "filing outcomes -", input$state),
                unit = "% of eligible taxpayers", source = src, asof = asof_txt),
           output = output)
    reg_dl(session$ns("dl_rank"), function() rank_data() %>%
             mutate(return = input$form, across(c(on_time, late, not_filed), ~ round(.x * 100, 2))),
           list(title = function() paste(input$form, "filing rates by state,", format(m_sel(), "%b %Y")),
                unit = "% of eligible taxpayers", source = src, asof = asof_txt),
           output = output)

    reactive(input$state)
  })
}

# -----------------------------
# Data loading (shared/global)
# -----------------------------
turnover_raw <- read_csv("data/GST_Turnover_Analysis..csv",
                         col_types = cols(.default = "c"),
                         locale = locale(encoding = "UTF-8"), show_col_types = FALSE)

turnover_enhanced_df <- turnover_raw %>%
  filter(!is.na(turnover_slab), turnover_slab != "", !str_detect(turnover_slab, "^\\s*$")) %>%
  mutate(across(-turnover_slab, ~ as.numeric(as.character(.x)))) %>%
  pivot_longer(cols = -turnover_slab, names_to = "indicator_year", values_to = "value") %>%
  filter(!is.na(value), !is.infinite(value)) %>%
  mutate(
    year_match = str_extract(indicator_year, "\\d{4}_\\d{2}"),
    year = ifelse(!is.na(year_match), paste0("FY ", str_sub(year_match, 1, 4), "-", str_sub(year_match, 6, 7)), NA_character_),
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
  pivot_wider(names_from = indicator_clean, values_from = value, values_fn = function(x) x[1])

for (cc in c("taxpayers", "cash_crores", "avg_invoices", "pct_cash_paid")) {
  if (!cc %in% names(turnover_enhanced_df)) turnover_enhanced_df[[cc]] <- NA_real_
}

turnover_enhanced_df <- turnover_enhanced_df %>%
  mutate(cash_crores   = ifelse(year == "FY 2019-20", NA_real_, cash_crores),
         pct_cash_paid = ifelse(year == "FY 2019-20", NA_real_, pct_cash_paid))

turnover_enhanced_df <- turnover_enhanced_df %>%
  group_by(year) %>%
  mutate(
    taxpayer_share = if (sum(taxpayers, na.rm = TRUE) > 0) taxpayers / sum(taxpayers, na.rm = TRUE) * 100 else NA_real_,
    tax_share = if (sum(cash_crores, na.rm = TRUE) > 0) cash_crores / sum(cash_crores, na.rm = TRUE) * 100 else NA_real_,
    total_invoices = ifelse(!is.na(taxpayers) & !is.na(avg_invoices) & taxpayers > 0,
                            (avg_invoices * 12 * taxpayers) / 100000, NA_real_)
  ) %>%
  ungroup() %>%
  mutate(
    tax_per_taxpayer = ifelse(!is.na(cash_crores) & !is.na(taxpayers) & taxpayers > 0, (cash_crores * 1000) / taxpayers, NA_real_),
    tax_per_invoice  = ifelse(!is.na(cash_crores) & !is.na(total_invoices) & total_invoices > 0,
                              (cash_crores * 1e7) / (total_invoices * 1e5), NA_real_)
  ) %>%
  group_by(year) %>%
  mutate(invoice_share = if (sum(total_invoices, na.rm = TRUE) > 0) total_invoices / sum(total_invoices, na.rm = TRUE) * 100 else NA_real_) %>%
  ungroup()

# Order slabs by their lower bound (in lakh) so charts never depend on a hand-typed list
slab_lower_lakh <- function(x) {
  n <- suppressWarnings(as.numeric(str_extract(x, "[0-9]+(\\.[0-9]+)?")))
  u <- tolower(str_extract(x, "(?i)lakh|crore"))
  v <- n * ifelse(!is.na(u) & u == "crore", 100, 1)
  v[str_detect(tolower(x), "^\\s*up ?to")] <- 0
  v[str_detect(tolower(x), "^\\s*above")] <- v[str_detect(tolower(x), "^\\s*above")] + 0.5
  v
}
SLAB_ORDER <- {
  s <- unique(turnover_enhanced_df$turnover_slab)
  s[order(slab_lower_lakh(s))]
}
turnover_enhanced_df$slab_lakh <- slab_lower_lakh(turnover_enhanced_df$turnover_slab)

create_aggregated_classes <- function(df) {
  df %>%
    mutate(lk = slab_lower_lakh(turnover_slab),
           aggregated_class = case_when(
             lk < 20 ~ "0-20 lakhs", lk < 40 ~ "20-40 lakhs", lk < 100 ~ "40 lakhs-1 crore",
             lk < 1000 ~ "1-10 crore", lk < 5000 ~ "10-50 crore", lk < 25000 ~ "50-250 crore",
             !is.na(lk) ~ "250+ crore", TRUE ~ NA_character_)) %>%
    select(-lk) %>%
    filter(!is.na(aggregated_class))
}
AGG_ORDER <- c("0-20 lakhs", "20-40 lakhs", "40 lakhs-1 crore", "1-10 crore", "10-50 crore", "50-250 crore", "250+ crore")

turnover_aggregated_df <- turnover_enhanced_df %>%
  create_aggregated_classes() %>%
  group_by(year, aggregated_class) %>%
  summarise(taxpayers = sum(taxpayers, na.rm = TRUE),
            cash_crores = if (all(is.na(cash_crores))) NA_real_ else sum(cash_crores, na.rm = TRUE),
            total_invoices = sum(total_invoices, na.rm = TRUE), .groups = "drop") %>%
  filter(taxpayers > 0 | (!is.na(cash_crores) & cash_crores > 0)) %>%
  group_by(year) %>%
  mutate(taxpayer_share = taxpayers / sum(taxpayers, na.rm = TRUE) * 100,
         tax_share = if (sum(cash_crores, na.rm = TRUE) > 0) cash_crores / sum(cash_crores, na.rm = TRUE) * 100 else NA_real_,
         invoice_share = if (sum(total_invoices, na.rm = TRUE) > 0) total_invoices / sum(total_invoices, na.rm = TRUE) * 100 else NA_real_) %>%
  ungroup() %>%
  mutate(tax_per_taxpayer = ifelse(!is.na(cash_crores) & taxpayers > 0, cash_crores * 1000 / taxpayers, NA_real_),
         avg_invoices = ifelse(total_invoices > 0 & taxpayers > 0, total_invoices * 1e5 / (taxpayers * 12), NA_real_),
         tax_per_invoice = ifelse(!is.na(cash_crores) & total_invoices > 0, cash_crores * 1e7 / (total_invoices * 1e5), NA_real_)) %>%
  rename(turnover_slab = aggregated_class)

# Small-business metric catalogue: value column, share column (if any), unit, label
D1_METRICS <- list(
  "Taxpayers"            = list(col = "taxpayers",     share = "taxpayer_share", unit = "Number of taxpayers", fmt = function(x) scales::comma(round(x))),
  "Invoices per taxpayer"= list(col = "avg_invoices",  share = NULL,             unit = "Invoices per taxpayer per month", fmt = function(x) scales::comma(round(x, 1))),
  "Total invoices"       = list(col = "total_invoices",share = "invoice_share",  unit = "Lakh invoices per year", fmt = function(x) scales::comma(round(x, 1))),
  "Cash Paid (Cr)"       = list(col = "cash_crores",   share = "tax_share",      unit = "Rs crore", fmt = function(x) scales::comma(round(x))),
  "Tax per invoice"      = list(col = "tax_per_invoice", share = NULL,           unit = "Rs per invoice", fmt = function(x) scales::comma(round(x))),
  "Tax per taxpayer"     = list(col = "tax_per_taxpayer", share = NULL,          unit = "Rs '000 per taxpayer", fmt = function(x) scales::comma(round(x, 1))),
  "Cash share of tax (%)"= list(col = "pct_cash_paid", share = NULL,             unit = "% of tax liability paid in cash (rest via input tax credit)", fmt = function(x) sprintf("%.1f%%", x))
)

TURNOVER_YEARS <- sort(unique(turnover_enhanced_df$year))
fy_start_of <- function(fy_lbl) as.integer(str_extract(fy_lbl, "\\d{4}"))

# -----------------------------
# Dashboard 2 Global Data Prep (GST Revenue Collection)
# -----------------------------
DATA_SRC <- Sys.getenv("GST_DATA_SRC", "data/Gross_Net_Tax_collection.xlsx - Monthly_Combined_Net_GST (3).csv")

RS          <- "₹"
MONTH_ORDER <- month.abb[c(4:12, 1:3)]
COMP_COL    <- c(CGST = "#2E86C1", SGST = "#27AE60", IGST = "#F39C12", CESS = "#8E44AD")
SEQ_SCALE   <- list(c(0, "#EBF5FB"), c(1, "#5DADE2"))
DIV_SCALE   <- list(c(0, "#F1948A"), c(0.5, "#FDFEFE"), c(1, "#58D68D"))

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
  ifelse(s == "n/a", "n/a", ifelse(startsWith(s, "-"), paste0("-", RS, substring(s, 2), " Cr"), paste0(RS, s, " Cr")))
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
  if (!file.exists(src)) return(tibble(indicator = character(), date = as.Date(character()), value = numeric(),
                                       mon_lbl = character(), fy_start = integer(), fy = character(), fm = integer(),
                                       prev = numeric(), yoy = numeric()))
  raw <- read.csv(src, check.names = FALSE, stringsAsFactors = FALSE, colClasses = "character", strip.white = TRUE)
  names(raw)[1] <- "indicator"
  raw <- raw[nzchar(raw$indicator), , drop = FALSE]
  long <- pivot_longer(raw, -indicator, names_to = "month_lbl", values_to = "txt")
  long$value <- suppressWarnings(as.numeric(gsub(",", "", long$txt)))
  mon <- match(substr(long$month_lbl, 1, 3), month.abb)
  yr  <- 2000L + suppressWarnings(as.integer(substr(long$month_lbl, 5, 6)))
  long$date <- as.Date(ifelse(is.na(mon) | is.na(yr), NA, sprintf("%d-%02d-01", yr, mon)))
  long <- long[!is.na(long$date), c("indicator", "date", "value")]
  long <- add_cal(long)
  long %>%
    arrange(indicator, date) %>%
    group_by(indicator) %>%
    mutate(prev = dplyr::lag(value, 12),
           yoy  = ifelse(!is.na(prev) & prev > 0, 100 * (value / prev - 1), NA_real_)) %>%
    ungroup()
}

long <- load_gst(DATA_SRC)

W <- if (nrow(long) > 0) {
  long %>% select(date, indicator, value) %>% pivot_wider(names_from = indicator, values_from = value) %>% arrange(date)
} else tibble(date = as.Date(character()))

wcol <- function(n) if (n %in% names(W)) W[[n]] else rep(NA_real_, nrow(W))
sdiv <- function(a, b) ifelse(is.na(a) | is.na(b) | b == 0, NA_real_, 100 * a / b)

RATIO_LABELS <- c(
  r_cgst = "Net / Gross: CGST", r_sgst = "Net / Gross: SGST", r_igst = "Net / Gross: IGST",
  r_cess = "Net / Gross: CESS", r_imp = "Imports share in gross revenue",
  r_exp_igst = "Export IGST refunds / total IGST refunds", r_exp_tot = "Export IGST refunds / total refunds"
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
rat_long <- if (nrow(rat_w) > 0) add_cal(pivot_longer(rat_w, -date, names_to = "ratio_id", values_to = "value")) else
  tibble(date = as.Date(character()), ratio_id = character(), value = numeric(), mon_lbl = character(), fy_start = integer(), fy = character(), fm = integer())

share_w <- tibble(
  date = W$date,
  CGST = sdiv(wcol("Net_Revenue_CGST"), wcol("Total_Net_GST_Revenue")),
  SGST = sdiv(wcol("Net_Revenue_SGST"), wcol("Total_Net_GST_Revenue")),
  IGST = sdiv(wcol("Net_Revenue_IGST"), wcol("Total_Net_GST_Revenue")),
  CESS = sdiv(wcol("Net_Revenue_CESS"), wcol("Total_Net_GST_Revenue"))
)
share_long <- if (nrow(share_w) > 0) add_cal(pivot_longer(share_w, -date, names_to = "comp", values_to = "share")) else
  tibble(date = as.Date(character()), comp = character(), share = numeric())
if (nrow(share_long) > 0) share_long$comp <- factor(share_long$comp, levels = names(COMP_COL))

LABEL_FIX <- c(
  Refund_Imports = "Export Refunds (Total)", Net_IGST_Revenue_IGST = "Net Imports IGST",
  Net_IGST_Revenue_CESS = "Net Imports CESS", Net_IGST_Revenue = "Net Imports Revenue"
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
  if (nrow(long) > 0) v <- v[v %in% long$indicator]
  stats::setNames(v, pretty_ind(v))
})
IND_CHOICES <- IND_CHOICES[vapply(IND_CHOICES, length, integer(1)) > 0]

HEADLINE <- c("Total_CGST", "Total_SGST", "Total_IGST", "Total_CESS", "Gross_Domestic_Revenue",
              "Gross_Imports_Revenue", "Total_Gross_Revenue", "Total_Refund",
              "Net_Domestic_Revenue", "Total_Net_GST_Revenue")

ALL_DATES <- if (nrow(long) > 0) sort(unique(long$date)) else as.Date(character())
LATEST    <- if (length(ALL_DATES) > 0) max(ALL_DATES) else as.Date(NA)

# -----------------------------
# Pre-GST Revenue Data Prep
# -----------------------------
pre_gst_file <- "data/Yearwise-Pre-GST-revenue - Sheet1.csv"
if (file.exists(pre_gst_file)) {
  pre_gst_raw <- read_csv(pre_gst_file, col_types = cols(.default = col_character()), show_col_types = FALSE)
  names(pre_gst_raw)[1:2] <- c("Sr. No.", "Name of State/UT")
  pre_gst_data <- pre_gst_raw %>%
    mutate(across(-c(`Sr. No.`, `Name of State/UT`), ~ suppressWarnings(as.numeric(gsub(",", "", .x)))))
} else {
  pre_gst_data <- tibble(`Sr. No.` = character(), `Name of State/UT` = character())
}
pre_gst_years <- setdiff(names(pre_gst_data), c("Sr. No.", "Name of State/UT"))

# ---- Plot helpers ---------------------------------------------------
cfg <- function(p) config(p, displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"))

base_layout <- function(p, ...) {
  layout(p, font = list(family = "Inter, Arial, sans-serif", size = 13),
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
  mat <- mat[keep, , drop = FALSE]; txt <- txt[keep, , drop = FALSE]
  ann <- list(); k <- 0
  for (i in seq_len(nrow(mat))) for (j in seq_len(ncol(mat))) {
    if (!is.na(mat[i, j])) {
      k <- k + 1
      ann[[k]] <- list(x = colnames(mat)[j], y = rownames(mat)[i], text = txt[i, j],
                       showarrow = FALSE, font = list(size = 11, color = "#1B2631"))
    }
  }
  if (diverging) { m <- max(abs(mat), na.rm = TRUE); zmin <- -m; zmax <- m }
  else { zmin <- min(mat, na.rm = TRUE); zmax <- max(mat, na.rm = TRUE) }
  plot_ly(x = colnames(mat), y = rownames(mat), z = mat, type = "heatmap",
          colorscale = colors, zmin = zmin, zmax = zmax, showscale = FALSE,
          xgap = 3, ygap = 3, text = txt, hovertemplate = "%{y}, %{x}<br>%{text}<extra></extra>") %>%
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

hint <- function(...) tags$p(class = "hint", tags$b("How to read: "), ...)

format_title <- function(name) {
  if (is.null(name) || length(name) == 0) return(character(0))
  if (length(name) == 1 && is.na(name)) return("")
  out <- trimws(gsub("\\s+", " ", gsub("_", " ", name)))
  out <- ifelse(is.na(out), NA_character_, tools::toTitleCase(tolower(out)))
  for (k in c("CGST", "SGST", "IGST", "GST", "CESS")) out <- gsub(paste0("\\b", tools::toTitleCase(tolower(k)), "\\b"), k, out)
  trimws(out)
}

# -----------------------------
# Dashboard3 data (E-Way Bill Pulse)
# -----------------------------
eway_num_cols <- c(
  "no_eway_bills_intra_state", "no_eway_bills_inter_state_outward", "no_eway_bills_inter_state_inward",
  "asset_value_intra_state", "asset_value_inter_state_outward", "asset_value_inter_state_inward",
  "no_suppliers_intra_state", "no_suppliers_inter_state_outward", "no_suppliers_inter_state_inward"
)

eway_raw <- read_csv("data/eway_bill_data_v1.xlsx - Sheet1.csv", col_types = cols(.default = "c"),
                     na = c("", "NA", "-"), show_col_types = FALSE)
if (ncol(eway_raw) > 0) eway_raw <- eway_raw |> select(1:13)

if (nrow(eway_raw) > 0) {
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
  eway_d <- tibble(); eway_nat <- tibble(date = as.Date(character()))
  eway_months <- character(); eway_N <- 0
  eway_last <- list(label = character(0)); eway_gen <- numeric()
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

eway_cnt  <- function(n) ifelse(is.na(n), "-", ifelse(n >= 1e7, sprintf("%.2f crore", n / 1e7),
                                                      ifelse(n >= 1e5, sprintf("%.1f lakh", n / 1e5), format(round(n), big.mark = ","))))
eway_pct  <- function(v) ifelse(is.na(v), "-", sprintf("%.1f%%", 100 * v))
eway_lakh <- function(v) ifelse(is.na(v), "-", sprintf("Rs %.1f lakh", v))

eway_M <- list(
  sh0 = list(lab = "Local trade: share of India", fmt = eway_pct, sc = 100, unit = "% of India", share = TRUE,
             mean = "Share of all of India's e-way bills that were for goods moving within one state. A big share means a big local economy."),
  sh1 = list(lab = "Goods sent out: share of India", fmt = eway_pct, sc = 100, unit = "% of India", share = TRUE,
             mean = "Share of India's cross-state outward bills, i.e. goods this state sells or ships to other states."),
  sh2 = list(lab = "Goods received: share of India", fmt = eway_pct, sc = 100, unit = "% of India", share = TRUE,
             mean = "Share of India's cross-state inward bills, i.e. goods this state buys from other states."),
  home = list(lab = "Local vs cross-state trade", fmt = \(v) ifelse(is.na(v), "-", sprintf("%.0f per 100", 100 * v)), sc = 100, unit = "per 100",
              mean = "For every 100 bills of goods crossing the border, this many bills were for goods moving inside the state. Higher means a more self-contained economy."),
  io = list(lab = "Buyer or seller state?", fmt = \(v) ifelse(is.na(v), "-", sprintf("%.2fx", v)), sc = 1, unit = "inward / outward", div = TRUE,
            mean = "Bills for goods coming in / bills for goods going out. Blue = receives more than it sends (a consuming state); orange = sends more than it receives (a producing or supplying state)."),
  v0 = list(lab = "Value of a typical local bill", fmt = eway_lakh, sc = 1, unit = "Rs lakh per bill", mean = "Average goods value on one local e-way bill. Higher means bigger consignments or costlier goods; it separates small from bulk trade."),
  v1 = list(lab = "Value of a typical outward bill", fmt = eway_lakh, sc = 1, unit = "Rs lakh per bill", mean = "Average goods value on one bill for goods sent to another state."),
  v2 = list(lab = "Value of a typical inward bill", fmt = eway_lakh, sc = 1, unit = "Rs lakh per bill", mean = "Average goods value on one bill for goods arriving from another state."),
  sup_i = list(lab = "Local suppliers (Intra-state)", fmt = eway_cnt, sc = 1, unit = "Suppliers", mean = "Count of unique suppliers generating intra-state e-way bills: the nearest thing to a live count of firms moving goods."),
  sup_o = list(lab = "Outward suppliers (Inter-state)", fmt = eway_cnt, sc = 1, unit = "Suppliers", mean = "Count of unique suppliers generating inter-state outward e-way bills."),
  sup_n = list(lab = "Inward suppliers (Inter-state)", fmt = eway_cnt, sc = 1, unit = "Suppliers", mean = "Count of unique suppliers generating inter-state inward e-way bills.")
)

eway_mv <- function(df, id) {
  v <- switch(id,
              sh0 = df$bi / df$nbi, sh1 = df$bo / df$nbo, sh2 = df$bn / df$nbn, home = df$bi / (df$bo + df$bn),
              io = df$bn / df$bo, v0 = df$vi / df$bi * 100, v1 = df$vo / df$bo * 100, v2 = df$vn / df$bn * 100,
              sup_i = df$si, sup_o = df$so, sup_n = df$sn)
  v[!is.finite(v)] <- NA; v
}

# -----------------------------
# Dashboard 4 Global Data Prep (GSTR Explorer)
# -----------------------------
safe_read <- function(path) {
  if (file.exists(path)) readr::read_csv(path, col_types = cols(.default = col_character()), show_col_types = FALSE) else tibble()
}
gst_list <- list(
  "GSTR-1"  = prep_gstr1(safe_read("data/gstr1 - GSTR-1.csv")),
  "GSTR-3B" = prep_gstr1(safe_read("data/gstr3b - GSTR-3B.csv"))
)

# -----------------------------
# Dash 5 Global Data Prep (State Profiles)
# -----------------------------
gst_raw5  <- if (file.exists("data/statewise_GST_collection_2025-26.csv")) read_csv("data/statewise_GST_collection_2025-26.csv", show_col_types = FALSE) else tibble(State = character(), CGST = numeric(), SGST = numeric(), IGST = numeric(), TOTAL = numeric())
gsdp_raw5 <- if (file.exists("data/state_gsdp.csv")) read_csv("data/state_gsdp.csv", show_col_types = FALSE) else tibble(State = character(), GSDP_Cr = numeric())
GST_COLL_YEAR <- "FY 2025-26"
india_map5 <- if (file.exists("data/india_states.geojson")) {
  st_read("data/india_states.geojson", quiet = TRUE) %>% st_transform(4326) %>%
    rmapshaper::ms_simplify(keep = 0.05, keep_shapes = TRUE)
} else NULL

clean_state5 <- function(x) {
  x <- trimws(x); x <- gsub(" & ", " and ", x)
  x <- ifelse(x == "Gujrat", "Gujarat", x)
  ifelse(x == "Andaman and Nicobar", "Andaman and Nicobar Islands", x)
}
if (nrow(gst_raw5) > 0)  gst_raw5  <- gst_raw5  %>% mutate(State = clean_state5(State))
if (nrow(gsdp_raw5) > 0) gsdp_raw5 <- gsdp_raw5 %>% mutate(State = clean_state5(State))

# GSDP base year (from a Year column if present) — used for the mismatch warning everywhere
GSDP_YEAR_COL <- intersect(c("Year", "year", "YEAR", "Financial_Year"), names(gsdp_raw5))
STATE_GSDP_YEAR <- if (length(GSDP_YEAR_COL)) as.character(max(gsdp_raw5[[GSDP_YEAR_COL[1]]], na.rm = TRUE)) else "FY 2017-18 (as supplied)"
GSDP_YEAR_NUM <- suppressWarnings(as.numeric(str_extract(STATE_GSDP_YEAR, "\\d{4}")))
GSDP_MISMATCH <- is.na(GSDP_YEAR_NUM) || GSDP_YEAR_NUM < 2024
if (length(GSDP_YEAR_COL) && nrow(gsdp_raw5) > 0) {
  # keep only the latest year per state so the ratio uses one base
  gsdp_raw5 <- gsdp_raw5 %>% group_by(State) %>% filter(.data[[GSDP_YEAR_COL[1]]] == max(.data[[GSDP_YEAR_COL[1]]], na.rm = TRUE)) %>% ungroup()
}

gst5 <- if (nrow(gst_raw5) > 0) gst_raw5 %>% group_by(State) %>% summarise(across(c(CGST, SGST, IGST, TOTAL), ~ sum(.x, na.rm = TRUE)), .groups = "drop") else tibble(State = character())

# Revenue per taxpayer proxy: average monthly GSTR-3B eligible filers in the collection year
gstr3b_elig5 <- {
  g <- gst_list[["GSTR-3B"]]
  if (nrow(g) > 0) {
    fy0 <- fy_start_of(GST_COLL_YEAR)
    g %>% filter(state != "All India", fy == fy0, !is.na(elig)) %>%
      group_by(key = norm_state(state)) %>% summarise(filers = mean(elig, na.rm = TRUE), .groups = "drop")
  } else tibble(key = character(), filers = numeric())
}

add_metrics5 <- function(d) {
  if (nrow(d) == 0) return(d)
  d %>% mutate(GST_pct = TOTAL / GSDP_Cr * 100, IGST_share = IGST / TOTAL * 100,
               key = norm_state(State)) %>%
    left_join(gstr3b_elig5, by = "key") %>%
    mutate(Rev_per_filer = ifelse(!is.na(filers) & filers > 0, TOTAL * 100 / filers, NA_real_)) %>%  # Rs lakh per filer
    select(-key)
}

if (nrow(gsdp_raw5) > 0 && nrow(gst5) > 0) {
  df5 <- gsdp_raw5 %>% select(State, GSDP_Cr) %>% inner_join(gst5, by = "State") %>% add_metrics5()
  NAT5 <- sum(df5$TOTAL) / sum(df5$GSDP_Cr) * 100
} else {
  df5 <- tibble(State = character(), GSDP_Cr = numeric(), CGST = numeric(), SGST = numeric(), IGST = numeric(),
                TOTAL = numeric(), GST_pct = numeric(), IGST_share = numeric(), filers = numeric(), Rev_per_filer = numeric())
  NAT5 <- NA_real_
}

map_df5 <- df5 %>% mutate(Label = State)
poly_key5 <- c("Orissa" = "Odisha", "Uttaranchal" = "Uttarakhand", "Andaman and Nicobar" = "Andaman and Nicobar Islands",
               "Gujrat" = "Gujarat", "NCT of Delhi" = "Delhi")

if (!is.null(india_map5)) {
  india_map5 <- india_map5 %>%
    mutate(st_nm = trimws(st_nm), State = ifelse(st_nm %in% names(poly_key5), unname(poly_key5[st_nm]), st_nm)) %>%
    group_by(State, st_nm) %>%
    summarise(geometry = sf::st_union(geometry), .groups = "drop") %>%
    left_join(map_df5, by = "State")
  if (!"Label" %in% names(india_map5)) india_map5$Label <- NA_character_
  india_map5$Label[is.na(india_map5$Label)] <- india_map5$st_nm[is.na(india_map5$Label)]

  eway_map_data <- if (nrow(eway_d) > 0) {
    eway_d %>% filter(date == max(date, na.rm = TRUE)) %>% mutate(key = norm_state(state)) %>%
      group_by(key) %>% summarise(eway_tot = sum(bi + bo, na.rm = TRUE), .groups = "drop")
  } else tibble(key = character(), eway_tot = numeric())

  gstr_map_data <- if (nrow(gst_list[["GSTR-3B"]]) > 0) {
    gst_list[["GSTR-3B"]] %>% filter(month == max(month, na.rm = TRUE), state != "All India") %>%
      mutate(key = norm_state(state)) %>% group_by(key) %>% summarise(fhi = mean(fhi, na.rm = TRUE), .groups = "drop")
  } else tibble(key = character(), fhi = numeric())

  india_map5 <- india_map5 %>% mutate(key = norm_state(Label)) %>%
    left_join(eway_map_data, by = "key") %>% left_join(gstr_map_data, by = "key") %>% select(-key)
}

# -----------------------------
# Dash 8 Global Data Prep (Minute Reader)
# -----------------------------
gst_states_data    <- tryCatch(read_csv("gst_states_data.csv", show_col_types = FALSE), error = function(e) tibble(speaker = character(), turns = numeric()))
gst_decisions_data <- tryCatch(read_csv("gst_decisions_data.csv", show_col_types = FALSE), error = function(e) tibble(meeting = numeric(), date = character(), text = character()))
gst_heatmap_data   <- tryCatch(read_csv("gst_heatmap_data.csv", show_col_types = FALSE), error = function(e) tibble(Meeting_Label = character(), meeting = numeric(), Theme = character(), Mentions = numeric()))

available_meetings <- if ("meeting" %in% names(gst_decisions_data)) sort(unique(gst_decisions_data$meeting)) else numeric(0)
available_themes   <- if ("Theme" %in% names(gst_heatmap_data)) sort(unique(gst_heatmap_data$Theme)) else character(0)

fmt_cr5 <- function(x) {
  ifelse(is.na(x), "n/a", ifelse(x >= 1e5, sprintf("Rs %.2f lakh crore", x / 1e5),
                                 paste0("Rs ", formatC(round(x), format = "d", big.mark = ","), " crore")))
}
ordinal5 <- function(n) {
  suf <- ifelse(n %% 100 %in% 11:13, "th", c("th", "st", "nd", "rd", rep("th", 6))[(n %% 10) + 1])
  paste0(n, suf)
}

ORANGES5 <- c("#fdd0a2", "#fdae6b", "#fd8d3c", "#e6550d", "#a63603")
BLUES5   <- c("#c6dbef", "#9ecae1", "#6baed6", "#3182bd", "#08519c")
PURPLES5 <- c("#dadaeb", "#bcbddc", "#9e9ac8", "#756bb1", "#54278f")
GREENS5  <- c("#c7e9c0", "#a1d99b", "#74c476", "#31a354", "#006d2c")

METRICS5 <- list(
  pct = list(col = "GST_pct", title = "GST as % of GSDP", br = c(0, 2.5, 4, 5.5, 7, 1e3), cols = ORANGES5,
             lab = c("Very low (under 2.5%)", "Low (2.5% to 4%)", "Medium (4% to 5.5%)", "High (5.5% to 7%)", "Very high (7% and above)")),
  total = list(col = "TOTAL", title = "Total GST collected", br = c(0, 5000, 20000, 50000, 100000, 1e8), cols = BLUES5,
               lab = c("Under Rs 5,000 cr", "Rs 5,000 to 20,000 cr", "Rs 20,000 to 50,000 cr", "Rs 50,000 cr to 1 lakh cr", "Above Rs 1 lakh cr")),
  igst = list(col = "IGST_share", title = "Share of GST from inter-state trade and imports", br = c(0, 20, 30, 40, 50, 100), cols = PURPLES5,
              lab = c("Under 20%", "20 to 30%", "30 to 40%", "40 to 50%", "Above 50%")),
  perfiler = list(col = "Rev_per_filer", title = "GST per GSTR-3B filer (Rs lakh)", br = c(0, 5, 10, 20, 40, 1e6), cols = GREENS5,
                  lab = c("Under Rs 5 lakh", "Rs 5 to 10 lakh", "Rs 10 to 20 lakh", "Rs 20 to 40 lakh", "Above Rs 40 lakh"))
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
# COUNCIL MINUTE READER (standalone HTML report embedded in the Minute Reader page)
# Looks for the file anywhere in the app folder (any sub-folder, any copy name such as
# "GST_Council_Minute_Reader (1).html") and serves its folder under /minute-reader/.
# =========================================================================
MR_SEARCHED <- c("www", "data", "R", ".")
MR_PATH <- local({
  pat <- "minute[ _-]*reader.*\\.html?$"
  hits <- unlist(lapply(MR_SEARCHED, function(d) if (dir.exists(d)) list.files(d, pattern = pat, recursive = TRUE, full.names = TRUE, ignore.case = TRUE)))
  hits <- unique(normalizePath(hits[file.exists(hits)], winslash = "/"))
  if (length(hits) == 0) NULL else hits[order(file.mtime(hits), decreasing = TRUE)][1]   # newest copy wins
})
MR_URL <- if (!is.null(MR_PATH)) {
  shiny::addResourcePath("minute-reader", dirname(MR_PATH))
  paste0("minute-reader/", utils::URLencode(basename(MR_PATH)))
} else NULL
message("Minute Reader: ", if (is.null(MR_PATH)) "NOT FOUND - see the Minute Reader page" else MR_PATH)

# =========================================================================
# GLOBAL FILTER DOMAIN (period + state, shared by all lens pages)
# =========================================================================
ALL_PERIOD_DATES <- sort(unique(c(ALL_DATES,
                                  if (nrow(eway_nat) > 0) eway_nat$date else as.Date(character()),
                                  gst_list[["GSTR-3B"]]$month, gst_list[["GSTR-1"]]$month)))
ALL_PERIOD_DATES <- ALL_PERIOD_DATES[!is.na(ALL_PERIOD_DATES)]
if (length(ALL_PERIOD_DATES) == 0) ALL_PERIOD_DATES <- as.Date(c("2017-07-01", format(Sys.Date(), "%Y-%m-01")))
P_MIN <- min(ALL_PERIOD_DATES); P_MAX <- max(ALL_PERIOD_DATES)

GLOBAL_STATES <- {
  pool <- c(df5$State, setdiff(gst_list[["GSTR-3B"]]$state, c("All India", "Other Territory")),
            if (nrow(eway_d) > 0) eway_title_case(unique(eway_d$state)) else character())
  pool <- pool[!is.na(pool)]
  keep <- pool[!duplicated(norm_state(pool))]
  c("All India", sort(keep))
}

# =========================================================================
# HOME PAGE HEADLINES (five numbers, latest period, change vs last year)
# =========================================================================
chg_tag <- function(txt, val) {
  cls <- if (is.na(val)) "flat" else if (val > 0) "up" else if (val < 0) "down" else "flat"
  arrow <- if (is.na(val)) "" else if (val > 0) "▲ " else if (val < 0) "▼ " else ""
  div(class = paste("kpi-chg", cls), paste0(arrow, txt))
}

# 1. Revenue
d2_latest_date <- LATEST
d2_row <- if (nrow(long) > 0) long[long$date == d2_latest_date & long$indicator == "Total_Net_GST_Revenue", ] else long
hl_rev_val <- if (nrow(d2_row) && !is.na(d2_row$value[1])) fmt_inr(d2_row$value[1]) else "N/A"
hl_rev_sub <- if (!is.na(d2_latest_date)) paste0("Net revenue, ", mon_year(d2_latest_date)) else "Net revenue"
hl_rev_chg <- if (nrow(d2_row)) d2_row$yoy[1] else NA_real_

# 2. Compliance
d4_df <- gst_list[["GSTR-3B"]]
d4_latest <- if (nrow(d4_df) > 0) max(d4_df$month, na.rm = TRUE) else as.Date(NA)
d4_val <- if (nrow(d4_df) > 0) d4_df$ot[d4_df$state == "All India" & d4_df$month == d4_latest] else NA
d4_prev <- if (nrow(d4_df) > 0) d4_df$ot[d4_df$state == "All India" & d4_df$month == (d4_latest - years(1))] else NA
hl_gstr_val <- if (length(d4_val) && !is.na(d4_val[1])) percent(d4_val[1], accuracy = 0.1) else "N/A"
hl_gstr_sub <- if (!is.na(d4_latest)) paste0("GSTR-3B filed on time, ", format(d4_latest, "%b %Y")) else "GSTR-3B filed on time"
hl_gstr_chg <- if (length(d4_val) && length(d4_prev) && !is.na(d4_val[1]) && !is.na(d4_prev[1])) (d4_val[1] - d4_prev[1]) * 100 else NA_real_

# 3. Trade
hl_eway_val <- if (eway_N > 0) eway_cnt(eway_gen[eway_N]) else "N/A"
hl_eway_sub <- if (length(eway_last$label)) paste0("E-way bills generated, ", eway_last$label) else "E-way bills generated"
hl_eway_chg <- if (eway_N > 12) (eway_gen[eway_N] / eway_gen[eway_N - 12] - 1) * 100 else NA_real_

# 4. Small business
d1_latest_year <- if (length(TURNOVER_YEARS)) max(TURNOVER_YEARS) else "N/A"
d1_prev_year   <- if (length(TURNOVER_YEARS) > 1) sort(TURNOVER_YEARS)[length(TURNOVER_YEARS) - 1] else NA
d1_small <- function(yr) {
  x <- turnover_enhanced_df %>% filter(year == yr)
  if (nrow(x) == 0) return(NA_real_)
  sum(x$taxpayers[x$slab_lakh < 100], na.rm = TRUE) / sum(x$taxpayers, na.rm = TRUE) * 100
}
hl_sb_now  <- d1_small(d1_latest_year)
hl_sb_prev <- if (!is.na(d1_prev_year)) d1_small(d1_prev_year) else NA_real_
hl_turnover_val <- if (!is.na(hl_sb_now)) sprintf("%.1f%%", hl_sb_now) else "N/A"
hl_turnover_sub <- paste0("Filers with turnover under Rs 1 crore, ", d1_latest_year)
hl_turnover_chg <- hl_sb_now - hl_sb_prev

# 5. State profiles
hl_gsdp_val <- if (!is.na(NAT5)) sprintf("%.2f%%", NAT5) else "N/A"
hl_gsdp_sub <- paste0("GST as % of GSDP (GSDP base: ", STATE_GSDP_YEAR, ")")

# =========================================================================
# DATA AND METHODS: DICTIONARY, SOURCES, CHANGE LOG, FULL DOWNLOAD
# =========================================================================
DATA_DICT <- tibble::tribble(
  ~Code, ~Indicator, ~Page, ~Unit, ~Definition, ~Formula, ~Frequency, ~Source,
  "taxpayers", "Taxpayers", "Small business", "Count", "GSTR-3B filers in the turnover slab", "Count as published", "Annual", "GST statistical publication (turnover-class tables)",
  "taxpayer_share", "Share of taxpayers", "Small business", "%", "Slab's share of all filers", "taxpayers / sum(taxpayers) x 100", "Annual", "Derived",
  "avg_invoices", "Invoices per taxpayer", "Small business", "Invoices per month", "Average invoices per taxpayer per month", "As published", "Annual", "GST statistical publication",
  "total_invoices", "Total invoices", "Small business", "Lakh invoices / year", "Invoices raised in the slab", "avg_invoices x 12 x taxpayers / 1e5", "Annual", "Derived",
  "cash_crores", "Tax paid in cash", "Small business", "Rs crore", "Tax paid in cash (not via input tax credit)", "As published; FY 2019-20 withheld (not comparable)", "Annual", "GST statistical publication",
  "tax_share", "Share of cash tax", "Small business", "%", "Slab's share of cash tax", "cash_crores / sum(cash_crores) x 100", "Annual", "Derived",
  "tax_per_invoice", "Tax per invoice", "Small business", "Rs", "Typical transaction size / value added", "cash_crores x 1e7 / (total_invoices x 1e5)", "Annual", "Derived",
  "tax_per_taxpayer", "Tax per taxpayer", "Small business", "Rs '000", "Cash tax per filer", "cash_crores x 1000 / taxpayers", "Annual", "Derived",
  "pct_cash_paid", "Cash share of tax", "Small business", "%", "Share of liability paid in cash rather than input tax credit", "As published", "Annual", "GST statistical publication",
  "on_s", "Filed on time", "Compliance", "% of eligible", "Returns filed by the due date / taxpayers eligible to file", "min(ontime, filed) / eligible", "Monthly", "GSTN return-filing statistics",
  "late_s", "Filed late", "Compliance", "% of eligible", "Returns filed after the due date / eligible", "(filed - on time) / eligible", "Monthly", "GSTN return-filing statistics",
  "nf_s", "Not filed", "Compliance", "% of eligible", "Eligible taxpayers who have not filed", "1 - filed / eligible", "Monthly", "GSTN return-filing statistics",
  "fhi", "Filing health", "Compliance", "% of eligible", "All returns filed / eligible taxpayers", "min(filed, eligible) / eligible", "Monthly", "GSTN return-filing statistics",
  "bi / bo / bn", "E-way bills (intra / outward / inward)", "Trade", "Count", "E-way bills generated by movement type", "As published", "Monthly", "E-way bill portal statistics",
  "vi / vo / vn", "Value of goods moved", "Trade", "Rs lakh (as published)", "Assessable value on e-way bills", "As published", "Monthly", "E-way bill portal statistics",
  "v0 / v1 / v2", "Value per bill", "Trade", "Rs lakh per bill", "Proxy for consignment size", "value / bills", "Monthly", "Derived",
  "si / so / sn", "Suppliers generating e-way bills", "Trade", "Count", "Unique suppliers moving goods", "As published", "Monthly", "E-way bill portal statistics",
  "io", "Inward / outward ratio", "Trade", "Ratio", "Net buyer (>1) or seller (<1) state", "bn / bo", "Monthly", "Derived",
  "Total_Net_GST_Revenue", "Net GST revenue", "Revenue", "Rs crore", "Gross collections less refunds", "Gross - refunds", "Monthly", "Monthly GST revenue releases",
  "yoy", "Year-on-year growth", "Revenue", "%", "Growth over the same month last year", "(value / value 12 months earlier - 1) x 100", "Monthly", "Derived",
  "GST_pct", "GST as % of GSDP", "State profiles", "%", "Tax effort relative to size of state economy", "State GST / GSDP x 100", "Annual", "State collections + MoSPI GSDP",
  "IGST_share", "IGST share", "State profiles", "%", "Share of state GST from inter-state trade and imports", "IGST / total x 100", "Annual", "State collections",
  "Rev_per_filer", "GST per GSTR-3B filer", "State profiles", "Rs lakh", "Broad base vs few large payers", "State GST / average monthly GSTR-3B eligible filers", "Annual", "State collections + GSTN return-filing"
)

DATA_SOURCES <- tibble::tribble(
  ~Dataset, ~Publisher, ~File, ~Coverage, ~Notes,
  "Turnover-class tables", "GSTN (GST statistical publication)", "data/GST_Turnover_Analysis..csv", "All India, annual", "No state split published; FY 2019-20 cash figures withheld.",
  "Return filing (GSTR-1, GSTR-3B)", "GSTN", "data/gstr1 - GSTR-1.csv, data/gstr3b - GSTR-3B.csv", "State, monthly", "Compare at quarter-end months because of QRMP.",
  "E-way bills", "E-way bill portal / GSTN", "data/eway_bill_data_v1.xlsx - Sheet1.csv", "State, monthly", "Bills for goods above Rs 50,000.",
  "Gross & net GST collections", "Ministry of Finance / GSTN", basename(DATA_SRC), "All India, monthly", "Latest month is provisional.",
  "State-wise collections", "GSTN", "data/statewise_GST_collection_2025-26.csv", paste("State,", GST_COLL_YEAR), "Booked where the business is registered.",
  "GSDP", "MoSPI / State Economic Surveys", "data/state_gsdp.csv", paste("State,", STATE_GSDP_YEAR), "Current MoSPI series needed for a valid GST/GSDP ratio.",
  "Pre-GST revenue", "GST Council records", "data/Yearwise-Pre-GST-revenue - Sheet1.csv", "State, annual", "Taxes subsumed in GST.",
  "Council minutes", "GST Council Secretariat", "gst_*_data.csv", "M1-M51 (Sep 2016-Aug 2023)", "M25, M28, M35 missing; OCR errors possible."
)

CHANGE_LOG <- tibble::tribble(
  ~Date, ~Version, ~Dataset, ~Change, ~Reason,
  "2026-11-02", "v1.0", "All", "Initial compilation of master database and dictionary", "Standardization for public download",
  "2026-11-23", "v1.1", "All", "Every chart has a CSV/Excel download with title, unit, source, as-of, filters and citation", "Feedback section 3",
  "2026-11-23", "v1.1", "All", "Global period and state filters; policy-change markers on all time series", "Feedback sections 1, 2",
  "2026-11-23", "v1.1", "Small business", "Slabs ordered from data; counts, shares and growth; tax per invoice; cash share", "Feedback section 2",
  "2026-11-23", "v1.1", "Compliance", "Quarter-end toggle; state comparison of filing rates", "QRMP filers file only at quarter-end",
  "2026-11-23", "v1.1", "State profiles", "GSDP base-year warning; GST per GSTR-3B filer", "GSDP file in hand stops at an earlier year",
  "2026-11-23", "v1.1", "Council minutes", "GST Council Minute Reader (M1-M51) embedded in the Minute Reader section", "Feedback section 4"
)

# Long-format standard: dataset, indicator_code, indicator, geography, turnover_class, period, value, unit, source, status
build_master <- function() {
  ml <- list()
  if (nrow(turnover_enhanced_df) > 0) {
    ml$sb <- turnover_enhanced_df %>%
      pivot_longer(cols = c(taxpayers, taxpayer_share, avg_invoices, total_invoices, invoice_share, cash_crores,
                            tax_share, tax_per_invoice, tax_per_taxpayer, pct_cash_paid),
                   names_to = "indicator_code", values_to = "value") %>%
      left_join(select(DATA_DICT, Code, Indicator, Unit), by = c("indicator_code" = "Code")) %>%
      transmute(dataset = "Small business", indicator_code, indicator = Indicator, geography = "All India",
                turnover_class = turnover_slab, period = year, value, unit = Unit,
                source = "GST statistical publication", status = "Final")
  }
  if (nrow(long) > 0) {
    ml$rev <- long %>%
      transmute(dataset = "Revenue", indicator_code = indicator, indicator = pretty_ind(indicator), geography = "All India",
                turnover_class = "All", period = as.character(date), value, unit = "Rs crore",
                source = "Monthly GST revenue releases", status = ifelse(date == LATEST, "Provisional", "Final"))
  }
  if (nrow(eway_d) > 0) {
    ml$tr <- eway_d %>%
      pivot_longer(cols = c(bi, bo, bn, vi, vo, vn, si, so, sn), names_to = "indicator_code", values_to = "value") %>%
      transmute(dataset = "Trade", indicator_code,
                indicator = dplyr::recode(indicator_code, bi = "E-way bills intra-state", bo = "E-way bills inter-state outward",
                                          bn = "E-way bills inter-state inward", vi = "Value intra-state", vo = "Value outward",
                                          vn = "Value inward", si = "Suppliers intra-state", so = "Suppliers outward", sn = "Suppliers inward"),
                geography = state, turnover_class = "All", period = as.character(date), value,
                unit = ifelse(indicator_code %in% c("vi", "vo", "vn"), "Rs lakh", "Count"),
                source = "E-way bill portal statistics", status = "Final")
  }
  for (f in names(gst_list)) {
    g <- gst_list[[f]]
    if (nrow(g) == 0) next
    ml[[f]] <- g %>%
      pivot_longer(cols = c(elig, fhi, on_s, late_s, nf_s), names_to = "indicator_code", values_to = "value") %>%
      filter(!is.na(value)) %>%
      transmute(dataset = "Compliance", indicator_code = paste0(f, "_", indicator_code),
                indicator = paste(f, dplyr::recode(indicator_code, elig = "eligible to file", fhi = "filing health",
                                                   on_s = "filed on time", late_s = "filed late", nf_s = "not filed")),
                geography = state, turnover_class = "All", period = as.character(month),
                value = ifelse(indicator_code == "elig", value, value * 100),
                unit = ifelse(indicator_code == "elig", "Count", "% of eligible"),
                source = "GSTN return-filing statistics", status = "Final")
  }
  if (nrow(df5) > 0) {
    ml$sp <- df5 %>%
      pivot_longer(cols = c(GSDP_Cr, TOTAL, GST_pct, IGST_share, Rev_per_filer), names_to = "indicator_code", values_to = "value") %>%
      transmute(dataset = "State profiles", indicator_code,
                indicator = dplyr::recode(indicator_code, GSDP_Cr = "GSDP", TOTAL = "GST collected", GST_pct = "GST as % of GSDP",
                                          IGST_share = "IGST share", Rev_per_filer = "GST per GSTR-3B filer"),
                geography = State, turnover_class = "All",
                period = ifelse(indicator_code == "GSDP_Cr", STATE_GSDP_YEAR, GST_COLL_YEAR), value,
                unit = dplyr::recode(indicator_code, GSDP_Cr = "Rs crore", TOTAL = "Rs crore", GST_pct = "%", IGST_share = "%", Rev_per_filer = "Rs lakh"),
                source = "State collections / MoSPI / GSTN",
                status = ifelse(indicator_code %in% c("GSDP_Cr", "GST_pct"), "Provisional (GSDP base-year mismatch)", "Final"))
  }
  bind_rows(ml) %>% mutate(value = as.numeric(value), period = as.character(period), version = APP_VERSION)
}

# Write any data frame with a metadata header (title, unit, source, as-of, filters, citation)
write_with_meta <- function(file, df, meta, xlsx = FALSE) {
  hdr <- c(paste0("Title: ", meta$title), paste0("Unit: ", meta$unit), paste0("Source: ", meta$source),
           paste0("As of: ", meta$asof), paste0("Filters: ", meta$filters),
           paste0("Downloaded: ", Sys.Date()), paste0("Citation: ", CITATION))
  if (xlsx && HAS_XLSX) {
    writexl::write_xlsx(list(data = as.data.frame(df), about = data.frame(field = sub(":.*", "", hdr), value = sub("^[^:]*: ", "", hdr))), file)
  } else {
    writeLines(paste0("# ", hdr), file)
    suppressWarnings(write.table(as.data.frame(df), file, append = TRUE, sep = ",", row.names = FALSE, col.names = TRUE, qmethod = "double"))
  }
}

# =====================================================================
# Main UI
# =====================================================================
css2 <- "
.content-wrapper, .right-side { background:#f4f6f9; }
h2.pg { font-weight:600; margin-top:0; }
p.lead2 { color:#566573; margin-bottom:15px; }
p.hint { display:none; }
.nav-pills > li > a { padding:6px 14px; }
.sumrow { display:flex; align-items:center; padding:7px 0; border-bottom:1px solid #eee; font-size:15px; }
.sumrow .dot { width:16px; height:16px; border-radius:3px; margin-right:10px; display:inline-block; }
.sumrow .nm { width:60px; font-weight:600; }
.sumrow .amt { flex:1; }
.sumrow .pc { font-weight:600; }
.small-box h3 { font-size:26px; }
.dash-header .form-group { margin-bottom: 0 !important; }
.slider-animate-button {
  display:inline-block !important; background-color:#3498DB; color:white !important; padding:6px 14px;
  border-radius:4px; font-size:13px; font-weight:600; text-decoration:none !important; margin-top:10px;
  box-shadow:0 1px 3px rgba(0,0,0,0.15); transition:background-color 0.2s ease; opacity:1 !important;
}
.slider-animate-button:hover { background-color:#2980B9; }
.skin-blue .main-header .logo { background-color:#1A365D !important; color:white; font-weight:600; }
.skin-blue .main-header .logo:hover { background-color:#152C4A !important; }
.skin-blue .main-header .navbar { background-color:#2B6CB0 !important; }
.skin-blue .main-sidebar { background-color:#2C3E50 !important; }
.skin-blue .sidebar-menu > li.active > a, .skin-blue .sidebar-menu > li:hover > a { border-left-color:#63B3ED !important; background-color:#1A252F !important; }
.box.box-primary { border-top-color:#2B6CB0 !important; box-shadow:0 4px 6px rgba(0,0,0,0.1); }
.sidebar .irs--shiny .irs-single, .sidebar .irs--shiny .irs-from, .sidebar .irs--shiny .irs-to { font-size:10.5px; }
.sidebar .control-label { color:#CBD5E0; }
.sidebar .gf-note { color:#94A3B8; font-size:11px; line-height:1.4; padding:0 15px; }
"

kpi_link <- function(id, accent, ic, val, lab, sub, chg) {
  actionLink(id, class = "home-kpi-link",
             div(class = "dcard kpi-dcard", style = paste0("--accent:", accent, ";"),
                 div(style = paste0("color:", accent, ";font-size:24px;margin-bottom:8px;"), icon(ic)),
                 div(style = "font-size:20px;font-weight:700;color:#111827;", val),
                 div(style = "font-size:12px;font-weight:600;color:#475569;margin-top:4px;", lab),
                 div(style = "font-size:11px;color:#94A3B8;margin-top:2px;", sub),
                 chg))
}

home_tab_ui <- function() {
  tagList(
    div(class = "hero",
        div(class = "eyebrow", "deAsra Foundation | Research"),
        h1("GST INSIGHTS: Tracking India’s enterprises through GST data"),
        p("An interactive public resource that turns GST statistics into analysis of how India's enterprises, especially small ones, are doing.")),

    div(class = "section-title", "What changed: five headline numbers"),
    div(class = "kpi-grid",
        kpi_link("link_dash1", "#0F8B8D", "users", hl_turnover_val, "Small business", hl_turnover_sub,
                 chg_tag(if (is.na(hl_turnover_chg)) "change n/a" else sprintf("%+.1f pp vs %s", hl_turnover_chg, d1_prev_year), hl_turnover_chg)),
        kpi_link("link_dash4", "#6A1B9A", "file-invoice", hl_gstr_val, "Compliance", hl_gstr_sub,
                 chg_tag(if (is.na(hl_gstr_chg)) "change n/a" else sprintf("%+.1f pp vs a year earlier", hl_gstr_chg), hl_gstr_chg)),
        kpi_link("link_dash3", "#1565C0", "truck", hl_eway_val, "Trade", hl_eway_sub,
                 chg_tag(if (is.na(hl_eway_chg)) "change n/a" else sprintf("%+.1f%% vs a year earlier", hl_eway_chg), hl_eway_chg)),
        kpi_link("link_dash2", "#2E7D32", "rupee-sign", hl_rev_val, "Revenue", hl_rev_sub,
                 chg_tag(if (is.na(hl_rev_chg)) "change n/a" else sprintf("%+.1f%% vs a year earlier", hl_rev_chg), hl_rev_chg)),
        kpi_link("link_dash5", "#E65100", "chart-pie", hl_gsdp_val, "State profiles", hl_gsdp_sub,
                 if (GSDP_MISMATCH) div(class = "kpi-chg down", "⚠ GSDP base year out of date") else div(class = "kpi-chg flat", "India average"))
    ),

    div(class = "home-map-card",
        h2(class = "home-map-heading", "India’s GST landscape"),
        p(class = "home-map-description",
          "State-level GST collected as a share of economic output. Hover over a state for GST, e-way bills and filing health; click to open its state profile."),
        if (GSDP_MISMATCH) div(class = "caveat", tags$b("Caution: "),
                               sprintf("GST collections are for %s but the GSDP file in hand is for %s. The ratio is indicative only until a current MoSPI series is loaded.", GST_COLL_YEAR, STATE_GSDP_YEAR)),
        div(class = "home-map-wrap", style = "display:flex;gap:20px;align-items:stretch;flex-wrap:wrap;",
            div(style = "flex:1 1 65%;min-width:280px;", leafletOutput("home_india_map", height = "70vh")),
            div(style = "flex:1 0 280px;min-width:260px;display:flex;flex-direction:column;", uiOutput("home_map_side_card"))),
        div(class = "home-map-footer",
            span(class = "home-map-note", sprintf("Source: GSTN state collections (%s); GSDP (%s).", GST_COLL_YEAR, STATE_GSDP_YEAR)),
            span(downloadButton("home_map_csv", "Map data (CSV)", class = "btn-default btn-sm"),
                 downloadButton("home_map_download", "Map (PNG)", class = "btn-primary btn-sm")))
    ),

    div(class = "section-title", "System Statistics"),
    div(class = "cumul-wrapper",
        div(class = "cumul-grid",
            div(class = "cumul-item", div(class = "cumul-icon", style = "background-color:#E8EAF6;color:#3F51B5;", icon("users")),
                div(class = "cumul-val", "1.70 Cr."), div(class = "cumul-lbl", "Registered Tax Payer")),
            div(class = "cumul-item", div(class = "cumul-icon", style = "background-color:#E0F2F1;color:#009688;", icon("file-invoice")),
                div(class = "cumul-val", "199.12 Cr."), div(class = "cumul-lbl", "Total Returns filed", span(class = "cumul-star", "*"))),
            div(class = "cumul-item", div(class = "cumul-icon", style = "background-color:#FBE9E7;color:#D84315;", icon("truck-fast")),
                div(class = "cumul-val", "833.82 Cr."), div(class = "cumul-lbl", "E-Way Bill", span(class = "cumul-star", "*"))),
            div(class = "cumul-item", div(class = "cumul-icon", style = "background-color:#F3E5F5;color:#8E24AA;", icon("laptop-file")),
                div(class = "cumul-val", "114.53 Lakh Cr."), div(class = "cumul-lbl", "Payment through the portal", span(class = "cumul-star", "*")))
        ),
        div(class = "cumul-footer", style = "display:flex;justify-content:space-between;align-items:center;flex-wrap:wrap;margin-top:25px;",
            div(span(class = "cumul-star", "* "), "Cumulative figure. Source: GSTN system statistics"),
            div(style = "color:#94A3B8;font-weight:600;font-size:15px;", "As on 30th September, 2026"))
    ),

    div(class = "section-title", "Explore the sections"),
    div(class = "card-grid",
        dash_card("go_dash1", "Small Business", "Who is in the GST base and who pays: taxpayers, invoices and tax by turnover class, as counts, shares and growth.", "chart-line", "#0F8B8D", tag = "Annual"),
        dash_card("go_dash4", "Compliance", "GSTR-1 and GSTR-3B filed on time, late and not filed, as monthly rates by state.", "file-invoice", "#6A1B9A", tag = "Monthly", btn = "Open explorer"),
        dash_card("go_dash3", "Trade", "E-way bills by state: count, value per bill, suppliers moving goods, and inward/outward flows.", "truck", "#1565C0", tag = "Monthly"),
        dash_card("go_dash2", "Revenue", "Gross and net GST collection, growth rates and the split between CGST, SGST, IGST and Cess.", "rupee-sign", "#2E7D32", tag = "Monthly"),
        dash_card("go_dash5", "State Profiles", "GST relative to the size of each state's economy, and GST per filer.", "chart-pie", "#E65100", tag = "Annual"),
        dash_card("go_dash6", "Council tracker", "Latest GST notifications, live news updates, and policy research articles.", "newspaper", "#C2185B", tag = "Live"),
        dash_card("go_dash8", "Minute Reader", "GST Council minutes: themes by meeting, who raised what, and the decision trail.", "book-open", "#8E44AD", tag = "Interactive"),
        dash_card("go_dash7", "Research & Literature", "Research papers, policy briefs and literature on GST impacts.", "database", "#16A085", tag = "Database"),
        dash_card("go_dash9", "Data & Methods", "Definitions, sources, change log and the full database download.", "download", "#34495E", tag = "Download", btn = "Explore data")
    ),

    div(class = "gst-footer",
        span("Data Source: ", tags$a(href = "https://gst.gov.in/download/gststatistics", target = "_blank", "GST Statistics")),
        span("Knowledge Partner: FLAME University, Pune"))
  )
}

ui <- dashboardPage(
  title = "deAsra GST Insights",
  skin = "blue",
  dashboardHeader(
    title = span(tags$img(src = "deasra_foundation_logo.jpg", height = "40px",
                          style = "margin-right:11px;margin-bottom:6px;border-radius:5px;"),
                 HTML("<span style='font-weight:400;'>de</span><b>Asra</b> - GST Insights")),
    titleWidth = 320,
    tags$li(class = "dropdown",
            style = "display:flex;align-items:center;height:50px;padding-right:15px;gap:15px;float:right;",
            tags$img(src = "flame_logo.png", height = "34px",
                     style = "background-color:#FFFFFF;padding:4px 8px;border-radius:4px;box-shadow:0 1px 3px rgba(0,0,0,0.1);display:block;"),
            actionButton("about_btn", label = NULL, icon = icon("info-circle"),
                         style = "color:#3498DB;background:none;border:none;font-size:24px;padding:0;box-shadow:none;"))
  ),
  dashboardSidebar(
    width = 300,
    sidebarMenu(
      id = "main_menu",
      menuItem("Home", tabName = "home", icon = icon("home")),
      menuItem("Small Business", tabName = "dash1", icon = icon("chart-line")),
      menuItem("Compliance", tabName = "dash4", icon = icon("file-invoice")),
      menuItem("Trade", tabName = "dash3", icon = icon("truck")),
      menuItem("Revenue", tabName = "dash2", icon = icon("th")),
      menuItem("State Profiles", tabName = "dash5", icon = icon("chart-pie")),
      menuItem("Council tracker", tabName = "dash6", icon = icon("newspaper")),
      menuItem("Minute Reader", tabName = "dash8", icon = icon("book-open")),
      menuItem("Research & Literature", tabName = "dash7", icon = icon("database")),
      menuItem("Data and methods", tabName = "dash9", icon = icon("download"))
    ),
    hr(),
    # Global filters: one row of period + state that stays set across lens pages
    conditionalPanel(
      condition = "['dash1','dash2','dash3','dash4','dash5'].indexOf(input.main_menu) >= 0",
      div(style = "padding:0 15px 0 15px;",
          h4("Filters (all lenses)", style = "color:#CBD5E0;margin:5px 0 10px;"),
          sliderInput("g_period", "Period", min = P_MIN, max = P_MAX, value = c(P_MIN, P_MAX),
                      timeFormat = "%b %Y", width = "100%"),
          selectInput("g_state", "State", choices = GLOBAL_STATES, selected = "All India", width = "100%"),
          actionLink("g_reset", tagList(icon("rotate-left"), " Reset filters"), style = "color:#93C5FD;font-size:12px;")),
      p(class = "gf-note", "Filters stay set as you move between lenses. Where a dataset has no state split (Small business, Revenue), the page says so.")
    ),
    conditionalPanel(
      condition = "input.main_menu === 'dash8'",
      div(style = "padding:15px;",
          h4("Council filters", style = "color:#CBD5E0;margin-bottom:15px;"),
          pickerInput("topic_filter", "Select Agenda Topic:", choices = c("All", "Tax Slabs", "Compliance", "Compensation"),
                      selected = "All", multiple = TRUE, options = list(`actions-box` = TRUE, `live-search` = TRUE)),
          dateRangeInput("date_filter", "Council Meeting Dates:", start = "2017-07-01", end = Sys.Date(), separator = " to "))
    )
  ),
  dashboardBody(
    tags$head(tags$meta(name = "viewport", content = "width=device-width, initial-scale=1")),
    tags$head(tags$style(HTML(gst_css))),
    tags$head(tags$style(HTML(css2))),
    tags$head(tags$script(HTML(plotly_watermark_js))),
    tags$head(tags$style(HTML(".minute-reader-frame{width:100%;min-height:900px;border:1px solid #E2E8F0;border-radius:8px;background:#fff;display:block;}"))),
    tags$head(tags$script(HTML("
      // Size the embedded Minute Reader to its content, keep it in light theme to match the dashboard
      function gstFitMinuteReader(f){
        try{
          var d = f.contentDocument || f.contentWindow.document;
          d.documentElement.setAttribute('data-theme','light');
          var fit = function(){ var h = d.documentElement.scrollHeight || d.body.scrollHeight; if (h > 200) f.style.height = (h + 20) + 'px'; };
          fit();
          if (window.ResizeObserver) new ResizeObserver(fit).observe(d.body);
        } catch(e) { f.style.height = '1400px'; }
      }
      // Tabs hidden at load report zero height: refit when the tab is shown
      $(document).on('shown.bs.tab', 'a[data-toggle=\"tab\"]', function(){
        var f = document.getElementById('minute_reader_frame'); if (f && f.contentDocument) gstFitMinuteReader(f);
      });
    "))),
    tabItems(
      tabItem(tabName = "home", home_tab_ui()),

      # ----------------------------------------------------
      # DASHBOARD 1: Small Business
      # ----------------------------------------------------
      tabItem(tabName = "dash1",
              tags$head(tags$style(HTML("
                .kpi-container { display:flex; gap:20px; margin-bottom:20px; }
                .kpi-card { background:#ffffff; border:1px solid #e5e7eb; border-radius:8px; padding:20px; flex:1; box-shadow:0 1px 3px rgba(0,0,0,0.05); height:100%; }
                .kpi-title { color:#6b7280; font-size:14px; font-weight:600; margin-bottom:10px; }
                .kpi-value { color:#111827; font-size:28px; font-weight:700; margin-bottom:5px; }
                .kpi-sub { color:#9ca3af; font-size:12px; }
                .kpi-trend { float:right; padding:4px 8px; border-radius:12px; font-size:12px; font-weight:bold; }
                .kpi-trend.up { background:#ecfdf5; color:#10b981; } .kpi-trend.down { background:#FEF2F2; color:#DC2626; } .kpi-trend.flat { background:#F1F5F9; color:#64748B; }
                .dash-header { display:flex; justify-content:space-between; align-items:center; flex-wrap:wrap; gap:10px; margin-bottom:20px; background:white; padding:10px 20px; border-radius:8px; box-shadow:0 1px 3px rgba(0,0,0,0.05);}
                .chart-container { background:#ffffff; border:1px solid #e5e7eb; border-radius:8px; padding:20px; box-shadow:0 1px 3px rgba(0,0,0,0.05); }
                .chart-title { font-size:18px; font-weight:bold; color:#111827; margin-bottom:6px; }
                .chart-sub { font-size:13px; color:#64748B; margin-bottom:12px; }
              "))),
              lens_bar("back_dash1", "chips_dash1"),
              h2("Small Business", style = "color:#2C3E50;margin-bottom:20px;"),
              div(class = "lead-finding", textOutput("d1_lead", inline = TRUE)),
              div(class = "caveat",
                  tags$b("Read with care. "),
                  "Turnover-class shares move when thresholds change: from April 2019 (decided January 2019) the registration threshold for goods rose to Rs 40 lakh and the composition limit to Rs 1.5 crore. ",
                  "GST data cover registered firms only, so claims about small businesses in general need the ASUSE comparison. ",
                  "Turnover-class tables are published for All India only, so the state filter does not apply on this page."),
              div(class = "dash-header",
                  radioGroupButtons("d1_metric", choices = names(D1_METRICS), selected = "Taxpayers", status = "default", size = "sm"),
                  div(style = "display:flex;align-items:center;gap:8px;flex-wrap:wrap;",
                      radioGroupButtons("d1_view", choices = c("Count / value" = "count", "Share (%)" = "share", "Growth vs prior year (%)" = "growth"),
                                        selected = "count", size = "sm"),
                      icon("filter", style = "color:#6b7280;font-size:16px;"),
                      selectInput("d1_year", label = NULL, choices = rev(TURNOVER_YEARS), width = "160px"))
              ),
              fluidRow(
                column(3, uiOutput("kpi1")), column(3, uiOutput("kpi2")),
                column(3, uiOutput("kpi3")), column(3, uiOutput("kpi4"))
              ),
              br(),
              div(class = "chart-container",
                  div(class = "chart-title", textOutput("d1_chart_title_text")),
                  div(class = "chart-sub", textOutput("d1_chart_sub")),
                  plotlyOutput("d1_bar_chart", height = "620px"),
                  chart_caption(textOutput("d1_finding", inline = TRUE), textOutput("d1_unit", inline = TRUE),
                                asof = textOutput("d1_asof", inline = TRUE), source = "GST statistical publication (turnover-class tables)",
                                dl = "dl_d1_bar")),
              div(class = "chart-container", style = "margin-top:20px;",
                  div(class = "chart-title", "How each turnover class has changed over time"),
                  div(class = "chart-sub", "Same measure, grouped into seven classes, for every year in the selected period. Counts show the growing base that shares can hide."),
                  plotlyOutput("d1_trend", height = "420px"),
                  chart_caption(textOutput("d1_trend_finding", inline = TRUE), textOutput("d1_unit2", inline = TRUE),
                                asof = textOutput("d1_asof2", inline = TRUE), source = "GST statistical publication (turnover-class tables)",
                                dl = "dl_d1_trend")),
              div(class = "chart-container", style = "margin-top:20px;",
                  div(class = "chart-title", "Who files and who pays: shares side by side"),
                  plotlyOutput("d1_dumbbell", height = "420px"),
                  chart_caption(textOutput("d1_pay_finding", inline = TRUE), "% of all filers / % of cash tax / % of invoices",
                                asof = textOutput("d1_asof3", inline = TRUE), source = "GST statistical publication (turnover-class tables)",
                                dl = "dl_d1_share")),
              div(class = "chart-container", style = "margin-top:20px;",
                  div(class = "chart-title", "Detailed Data"),
                  DTOutput("d1_data_table_exec"),
                  div(style = "text-align:right;margin-top:15px;", uiOutput("d1_dl_ui")))
      ),

      # ----------------------------------------------------
      # DASHBOARD 2: Revenue
      # ----------------------------------------------------
      tabItem(tabName = "dash2",
              lens_bar("back_dash2", "chips_dash2"),
              div(style = "margin-bottom:10px;",
                  h2(class = "pg", style = "margin-bottom:4px;", "Revenue"),
                  p(class = "lead2", style = "margin-bottom:0;", "National picture of GST: gross and net collection, growth, ratios and the make-up of net revenue. All values in ", RS, " crore. These series are All India only; the state filter applies on State Profiles.")),
              div(class = "lead-finding", textOutput("d2_lead", inline = TRUE)),
              tabBox(
                width = 12, id = "main",
                tabPanel("Indicator Values", icon = icon("chart-line"),
                         fluidRow(column(5, selectInput("ind1", "Choose an indicator", IND_CHOICES, selected = "Total_Net_GST_Revenue", width = "100%"))),
                         uiOutput("kpi1_dash2"),
                         tabsetPanel(type = "pills",
                                     tabPanel("Timeline", plotlyOutput("p1_timeline", height = 440),
                                              chart_caption(textOutput("p1_finding", inline = TRUE), "Rs crore", asof = asof_out("asof_rev1"),
                                                            source = "Monthly GST revenue releases", dl = "dl_p1")),
                                     tabPanel("Year Race", plotlyOutput("p1_race", height = 420),
                                              chart_caption("Comparing cumulative trajectories shows successive financial years consistently outperforming previous ones.", "Rs crore",
                                                            asof = asof_out("asof_rev2"), source = "Monthly GST revenue releases", dl = "dl_p1race")),
                                     tabPanel("Heatmap Calendar", plotlyOutput("p1_heat", height = 300),
                                              chart_caption("Darker blue clusters highlight the recurring seasonal revenue surges.", "Rs crore",
                                                            asof = asof_out("asof_rev3"), source = "Monthly GST revenue releases", dl = "dl_p1heat")),
                                     tabPanel("Table", br(), DTOutput("t1"), div(style = "text-align:right;margin-top:15px;", uiOutput("t1_dl_ui"))))),
                tabPanel("YoY Growth", icon = icon("arrow-up"),
                         fluidRow(column(5, selectInput("ind2", "Choose an indicator", IND_CHOICES, selected = "Total_Net_GST_Revenue", width = "100%"))),
                         fluidRow(column(4, plotlyOutput("p2_gauge", height = 230)), column(8, uiOutput("kpi2_dash2"))),
                         tabsetPanel(type = "pills",
                                     tabPanel("Growth Bars", plotlyOutput("p2_bars", height = 420),
                                              chart_caption(textOutput("p2_finding", inline = TRUE), "% change on the same month last year",
                                                            asof = asof_out("asof_rev4"), source = "Monthly GST revenue releases", dl = "dl_p2")),
                                     tabPanel("Growth Heatmap", plotlyOutput("p2_heat", height = 260),
                                              chart_caption("Greener cells indicate periods of robust expansion relative to the prior year.", "%",
                                                            asof = asof_out("asof_rev5"), source = "Monthly GST revenue releases", dl = "dl_p2heat")),
                                     tabPanel("Who Grew Fastest?",
                                              fluidRow(column(4, selectInput("mon2", "Month", month_choices(if (nrow(long) > 0) long$date[!is.na(long$yoy)] else as.Date(character())), width = "100%"))),
                                              plotlyOutput("p2_rank", height = 420),
                                              chart_caption("Identifies which tax component drove the most significant relative growth.", "%",
                                                            asof = asof_out("asof_rev6"), source = "Monthly GST revenue releases", dl = "dl_p2rank")),
                                     tabPanel("Table", br(), DTOutput("t2"), div(style = "text-align:right;margin-top:15px;", uiOutput("t2_dl_ui"))))),
                tabPanel("Ratios", icon = icon("percent"),
                         fluidRow(
                           column(5, selectInput("ratio3", "Choose a ratio", stats::setNames(names(RATIO_LABELS), RATIO_LABELS), width = "100%")),
                           column(3, selectInput("mon3", "Spotlight month", month_choices(ALL_DATES), width = "100%"))),
                         fluidRow(column(4, plotlyOutput("p3_gauge", height = 230)), column(8, uiOutput("kpi3_dash2"))),
                         tabsetPanel(type = "pills",
                                     tabPanel("Trend Over Time", plotlyOutput("p3_lolli", height = 420),
                                              chart_caption("The trendline tracks how much of gross collection is retained after refunds.", "%",
                                                            asof = asof_out("asof_rev7"), source = "Monthly GST revenue releases", dl = "dl_p3")),
                                     tabPanel("Comparison: Net / Gross", plotlyOutput("p3_bar_comp", height = 420),
                                              chart_caption("Compares retention rates between the spotlight month and a year earlier.", "%",
                                                            asof = asof_out("asof_rev8"), source = "Monthly GST revenue releases", dl = "dl_p3comp")),
                                     tabPanel("Heatmap Calendar", plotlyOutput("p3_heat", height = 300),
                                              chart_caption("Seasonal variation in refund intensity.", "%",
                                                            asof = asof_out("asof_rev9"), source = "Monthly GST revenue releases", dl = "dl_p3heat")),
                                     tabPanel("Table", br(), DTOutput("t3"), div(style = "text-align:right;margin-top:15px;", uiOutput("t3_dl_ui"))))),
                tabPanel("Share in Net Revenue", icon = icon("chart-pie"),
                         fluidRow(column(3, selectInput("mon4", "Spotlight month", month_choices(ALL_DATES), width = "100%"))),
                         tabsetPanel(type = "pills",
                                     tabPanel("Sunburst Breakdown",
                                              fluidRow(column(5, br(), uiOutput("sum4")), column(7, plotlyOutput("p4_sun", height = 470))),
                                              chart_caption("IGST frequently dominates the net revenue pool due to inter-state trade settlements.", "Rs crore / %",
                                                            asof = asof_out("asof_rev10"), source = "Monthly GST revenue releases", dl = "dl_p4sun")),
                                     tabPanel("Over Time",
                                              radioButtons("view4", NULL, c("Stacked bars" = "bar", "Separate lines" = "line"), inline = TRUE),
                                              plotlyOutput("p4_time", height = 420),
                                              chart_caption("Tracks the composition of net GST across months.", "% of net revenue",
                                                            asof = asof_out("asof_rev11"), source = "Monthly GST revenue releases", dl = "dl_p4")),
                                     tabPanel("Table", br(), DTOutput("t4"), div(style = "text-align:right;margin-top:15px;", uiOutput("t4_dl_ui"))))),
                tabPanel("Pre-GST Revenue", icon = icon("clock-rotate-left"),
                         fluidRow(
                           column(4, selectInput("pre_gst_state", "Select State/UT:",
                                                 choices = c("All States (Compare)", sort(pre_gst_data$`Name of State/UT`)),
                                                 selected = "All States (Compare)", width = "100%")),
                           column(4, conditionalPanel(condition = "input.pre_gst_state == 'All States (Compare)'",
                                                      selectInput("pre_gst_year", "Select Financial Year:", choices = pre_gst_years,
                                                                  selected = if (length(pre_gst_years) >= 4) pre_gst_years[4] else NULL, width = "100%")))),
                         fluidRow(column(12,
                                         plotlyOutput("pre_gst_bar", height = 450),
                                         chart_caption("Pre-GST revenue collection by State/UT, showing fiscal capacity before the GST rollout.", "Rs crore",
                                                       asof = "FY 2012-13 to FY 2016-17 (as supplied)", source = "Pre-GST records (taxes subsumed in GST)", dl = "dl_pregst"),
                                         div(style = "font-size:12.5px;color:#475569;margin-top:5px;margin-bottom:20px;line-height:1.6;padding-left:14px;",
                                             tags$span(style = "font-weight:bold;font-size:14px;", "*"), " Data not provided by the concerned State for the said period. Revenue from taxes subsumed in GST."))),
                         br(),
                         h4("Detailed State-wise Pre-GST Revenue (Rs Crore)", style = "font-weight:600;margin-bottom:15px;"),
                         DTOutput("pre_gst_tbl"),
                         div(style = "text-align:right;margin-top:15px;", downloadButton("pre_gst_dl", "Download CSV", class = "btn-default btn-sm")))
              ),
              div(style = "text-align:right;margin-top:10px;", uiOutput("d2_dl_ui")),
              tags$p(style = "color:#7f8c8d;font-size:12px;margin-top:15px;", "Source: Goods and Services Tax Network; Ministry of Finance monthly releases. The latest month is provisional.")
      ),

      # ----------------------------------------------------
      # DASHBOARD 3: Trade
      # ----------------------------------------------------
      tabItem(tabName = "dash3",
              lens_bar("back_dash3", "chips_dash3"),
              h2("Trade", style = "color:#2C3E50;margin-bottom:20px;"),
              div(class = "lead-finding", "Inter-state outward e-way bills mark the manufacturing strongholds, while local bills mirror intra-state consumption and trade."),
              tabsetPanel(
                tabPanel("India at a glance",
                         br(),
                         p(class = "text-muted", "An e-way bill is a digital delivery slip, needed whenever goods worth over Rs 50,000 move. Counting these slips shows how India's trade is moving, state by state, month by month."),
                         uiOutput("eway_stats"),
                         br(),
                         fluidRow(column(12,
                                         box(width = NULL, title = "Are goods moving more over time?", status = "primary", solidHeader = TRUE,
                                             p(class = "text-muted small", "Monthly e-way bills: goods moved inside a state vs sent to another state. Grey bands mark COVID waves; dotted lines mark policy changes."),
                                             plotlyOutput("eway_trend_nat", height = 360),
                                             chart_caption("E-way bill volumes show a steady long-term increase, reflecting recovering supply chains, expanding formalisation and broader e-invoicing compliance.",
                                                           "Crore bills", asof = asof_out("asof_tr1"), source = "E-way bill portal statistics", dl = "dl_tr_nat")))),
                         fluidRow(column(12,
                                         box(width = NULL, title = textOutput("eway_top_title"), status = "primary", solidHeader = TRUE,
                                             plotlyOutput("eway_top_states", height = 360),
                                             chart_caption("A handful of heavy manufacturing and consuming states dominate national logistics.", "Lakh bills",
                                                           asof = asof_out("asof_tr2"), source = "E-way bill portal statistics", dl = "dl_tr_top")))),
                         fluidRow(column(12,
                                         box(width = NULL, title = "Count, value per bill and suppliers, by state", status = "primary", solidHeader = TRUE,
                                             DTOutput("eway_state_tbl"),
                                             chart_caption("Value per bill is a proxy for consignment size; supplier counts are the nearest thing to a live count of firms moving goods.",
                                                           "Count / Rs lakh per bill", asof = asof_out("asof_tr3"), source = "E-way bill portal statistics", dl = "dl_tr_tbl"))))
                ),
                tabPanel("State map explorer",
                         br(),
                         fluidRow(column(12,
                                         box(width = NULL,
                                             fluidRow(
                                               column(5, selectInput("eway_met", "Show me:", choices = setNames(names(eway_M), vapply(eway_M, \(m) m$lab, "")), width = "100%")),
                                               column(7, sliderTextInput("eway_t", "Month:", choices = if (length(eway_months)) eway_months else "n/a",
                                                                         selected = if (length(eway_months)) eway_months[eway_N] else "n/a", width = "100%",
                                                                         animate = animationOptions(interval = 400, loop = FALSE, playButton = HTML("<i class='fa fa-play'></i> Play"), pauseButton = HTML("<i class='fa fa-pause'></i> Pause"))))),
                                             textOutput("eway_mean")))),
                         fluidRow(
                           column(7, box(width = NULL, status = "info", solidHeader = TRUE, title = "Geographical Distribution",
                                         plotlyOutput("eway_map", height = 520),
                                         chart_caption("Inward vs outward flow ratios classify states as primarily producing or consuming economies.", textOutput("eway_unit", inline = TRUE),
                                                       asof = textOutput("asof_tr4", inline = TRUE), source = "E-way bill portal statistics", dl = "dl_tr_map"))),
                           column(5, box(width = NULL, status = "warning", solidHeader = TRUE, title = textOutput("eway_sn"),
                                         uiOutput("eway_say"), br(),
                                         strong(textOutput("eway_ct")),
                                         plotlyOutput("eway_trend_st", height = 250),
                                         chart_caption("State-level activity compared with the national line.", textOutput("eway_unit2", inline = TRUE),
                                                       asof = asof_out("asof_tr5"), source = "E-way bill portal statistics", dl = "dl_tr_st"),
                                         br(),
                                         strong(textOutput("eway_ct3")),
                                         plotlyOutput("eway_index_st", height = 230),
                                         chart_caption("Whether a state's internal trade share is gaining or losing ground against India.", "Index (first month = 100)",
                                                       asof = asof_out("asof_tr6"), source = "E-way bill portal statistics", dl = "dl_tr_idx")))
                         ))
              ),
              div(style = "text-align:right;margin-top:15px;", uiOutput("d3_dl_ui")),
              div(class = "text-muted small p-3 mt-4", style = "border-top:1px solid #ddd;",
                  "Source: GST Network public statistics (gst.gov.in/download/gststatistics). 1 lakh = 1,00,000; 1 crore = 1,00,00,000. ",
                  "'Local' = intra-state bills; 'cross-state' = inter-state outward bills. The index uses the first available month as 100.")
      ),

      # ----------------------------------------------------
      # DASHBOARD 4: Compliance
      # ----------------------------------------------------
      tabItem(tabName = "dash4",
              lens_bar("back_dash4", "chips_dash4"),
              fluidRow(column(12,
                              h2("Compliance", style = "color:#2C3E50;"),
                              div(class = "lead-finding", "While overall filing health remains strong, a persistent gap between 'eligible' and 'on-time' filers highlights ongoing challenges with timely compliance."),
                              p(tags$b("Filing health"), " = returns filed / taxpayers eligible to file. ",
                                tags$b("On-time share"), " = returns filed by the due date / taxpayers eligible to file. All shown as rates, so a growing base cannot hide falling compliance."))),
              gstrExplorerUI("gstrx", gst_list)
      ),

      # ----------------------------------------------------
      # DASHBOARD 5: State Profiles
      # ----------------------------------------------------
      tabItem(tabName = "dash5",
              tags$head(tags$style(HTML("
                .d5-dash .leaflet-container { background:#e8eef4; }
                .d5-dash .big-num { font-size:54px; font-weight:700; color:#d94801; line-height:1; }
                .d5-dash .big-sub { font-size:16px; color:#333; margin-top:4px; }
                .d5-dash .pill { display:inline-block; padding:3px 10px; border-radius:12px; font-size:13px; color:#fff; margin-top:8px; }
                .d5-dash .note { font-size:13px; color:#444; }
                @media (max-width:768px){ .d5-dash .big-num{ font-size:38px; } }
              "))),
              div(class = "d5-dash",
                  lens_bar("back_dash5", "chips_dash5"),
                  fluidRow(column(12,
                                  h2("State Profiles", style = "color:#2C3E50;margin-bottom:20px;"),
                                  div(class = "lead-finding", "States acting as major transit and manufacturing hubs collect a larger share of GST relative to their own economic size."),
                                  uiOutput("gsdp_mismatch_warning"))),
                  fluidRow(box(width = 12, status = "primary", solidHeader = FALSE,
                               fluidRow(
                                 column(4, selectInput("d5_state", "Spotlight a state (or click the map)", choices = sort(df5$State),
                                                       selected = if ("Maharashtra" %in% df5$State) "Maharashtra" else NULL)),
                                 column(8, radioButtons("d5_metric", "Colour the map by",
                                                        choices = c("GST as % of GSDP" = "pct", "Total GST collected" = "total",
                                                                    "Share from inter-state trade (IGST)" = "igst", "GST per GSTR-3B filer" = "perfiler"),
                                                        selected = "pct", inline = TRUE))))),
                  fluidRow(valueBoxOutput("d5_vb_nat", width = 3), valueBoxOutput("d5_vb_hi", width = 3),
                           valueBoxOutput("d5_vb_lo", width = 3), valueBoxOutput("d5_vb_cnt", width = 3)),
                  fluidRow(
                    box(title = "Where does GST weigh most on the economy?", width = 7, solidHeader = TRUE, status = "primary",
                        leafletOutput("d5_map", height = 560),
                        chart_caption("Transit and manufacturing hubs collect a larger share of GST relative to their GSDP.", textOutput("d5_unit", inline = TRUE),
                                      asof = paste0("GST ", GST_COLL_YEAR, "; GSDP ", STATE_GSDP_YEAR),
                                      source = "GSTN state collections, MoSPI and State Economic Surveys", dl = "dl_d5_map")),
                    box(title = "State spotlight", width = 5, solidHeader = TRUE, status = "warning",
                        uiOutput("d5_spot_text"),
                        tags$p(class = "note", style = "margin-top:20px;font-weight:600;", "Revenue Breakdown:"),
                        plotlyOutput("d5_mix_spotlight", height = "100px"),
                        chart_caption("Reliance on internal consumption (CGST/SGST) versus inter-state trade and imports (IGST).", "% of state GST",
                                      asof = GST_COLL_YEAR, source = "GSTN state collections", dl = "dl_d5_mix"),
                        tags$p(class = "note", "CGST & SGST reflect internal consumption. IGST reflects inter-state trade & imports."))),
                  fluidRow(column(12, h3("Explore the pattern", style = "font-weight:600;color:#2C3E50;margin-top:10px;margin-bottom:15px;"))),
                  fluidRow(tabBox(width = 12, id = "d5_tabs",
                                  tabPanel("Who contributes (treemap)",
                                           tags$p(class = "note", "Box size = rupees of GST the state collects. Box colour = GST as % of its own GSDP."),
                                           plotlyOutput("d5_tree", height = "600px"),
                                           chart_caption("Large economies drive absolute volume, while transit states show high GST density relative to their size.", "Rs crore / %",
                                                         asof = paste0("GST ", GST_COLL_YEAR, "; GSDP ", STATE_GSDP_YEAR),
                                                         source = "GSTN state collections, MoSPI", dl = "dl_d5_tbl")),
                                  tabPanel("Data table", br(), DTOutput("d5_tbl"), div(style = "text-align:right;margin-top:15px;", uiOutput("d5_dl_ui"))))),
                  fluidRow(
                    box(title = "How to read this section", width = 6, collapsible = TRUE, collapsed = TRUE, status = "info", solidHeader = TRUE,
                        tags$ul(
                          tags$li(tags$b("The number: "), "GST collected in the state divided by the state's GSDP, as a percentage."),
                          tags$li(tags$b("GST per filer: "), "state GST divided by the average monthly number of GSTR-3B filers due to file. A high value means a few large payers; a low value, a broad base of small ones."),
                          tags$li(tags$b("Higher is not automatically better: "), "GST is booked where a business is registered, not always where goods are consumed."))),
                    box(title = "Data Caveats & Limitations", width = 6, collapsible = TRUE, collapsed = TRUE, status = "warning", solidHeader = TRUE,
                        tags$ul(
                          tags$li(tags$b("GSDP base year: "), sprintf("the GSDP file in hand is for %s; collections are %s. A current MoSPI series is needed.", STATE_GSDP_YEAR, GST_COLL_YEAR)),
                          tags$li(tags$b("Port States Bias: "), "IGST on imports is collected at the port of entry, raising totals for coastal states."),
                          tags$li(tags$b("Headquarter Effect: "), "Large firms remit from their registered head office, skewing collections toward financial hubs."))))
              )
      ),

      # ----------------------------------------------------
      # DASHBOARD 6: Council tracker
      # ----------------------------------------------------
      tabItem(tabName = "dash6",
              back_home("back_dash6"),
              fluidRow(column(12,
                              div(style = "display:flex;justify-content:space-between;align-items:center;margin-bottom:15px;flex-wrap:wrap;gap:10px;",
                                  div(h2("Council Tracker", style = "margin:0;color:#2C3E50;font-weight:700;"),
                                      p(style = "margin:4px 0 0 0;color:#64748B;", "Real-time media feeds, GST Council resolutions, and policy research.")),
                                  div(style = "display:flex;gap:10px;align-items:center;",
                                      actionButton("d6_refresh", " Refresh Feeds", icon = icon("sync-alt"), class = "btn-primary btn-sm"),
                                      selectInput("d6_news_limit", NULL, choices = c("Show 5" = 5, "Show 10" = 10, "Show 15" = 15, "Show 20" = 20), selected = 10, width = "120px"))))),
              fluidRow(
                column(7,
                       box(width = NULL, status = "primary", solidHeader = TRUE,
                           title = span(icon("newspaper", style = "margin-right:6px;"), "Media & Council Feeds"),
                           tabsetPanel(id = "d6_news_tabs", type = "pills",
                                       tabPanel(title = span(icon("bolt", style = "color:#E67E22;"), "Latest Headlines"), br(),
                                                div(style = "margin-bottom:10px;", textInput("d6_search_general", NULL, placeholder = "Filter headlines by keyword (e.g. rate, MSME, real estate)...", width = "100%")),
                                                uiOutput("d6_general_feed")),
                                       tabPanel(title = span(icon("landmark", style = "color:#27AE60;"), "GST Council Desk"), br(),
                                                div(style = "margin-bottom:10px;", textInput("d6_search_council", NULL, placeholder = "Filter Council news (e.g. 54th meeting, rate cuts)...", width = "100%")),
                                                p(style = "font-size:12px;color:#64748B;", "Tracks Council deliberations, Fitment Committee recommendations, and ministerial consensus. Use this to cover meetings (M52 onwards) whose minutes are not yet published."),
                                                uiOutput("d6_council_feed")),
                                       tabPanel(title = span(icon("scroll", style = "color:#8E44AD;"), "CBIC & Portal Directives"), br(), uiOutput("d6_directives_feed")))),
                       div(style = "text-align:right;margin-top:15px;", uiOutput("d6_dl_ui"))),
                column(5,
                       box(width = NULL, status = "info", solidHeader = TRUE,
                           title = span(icon("book-open", style = "margin-right:6px;"), "Policy & Economic Research"),
                           p(style = "font-size:13px;color:#475569;margin-bottom:15px;", "Evaluations of GST revenue buoyancy, formalization, and state-level impacts."),
                           uiOutput("d6_research_feed"),
                           hr(style = "margin:15px 0;"),
                           h5(style = "font-weight:700;color:#1E293B;", "Key Policy Repositories"),
                           div(style = "display:flex;flex-direction:column;gap:8px;",
                               tags$a(href = "https://gstcouncil.gov.in/meetings", target = "_blank", class = "btn btn-default btn-sm text-left", icon("external-link-alt"), " GST Council Secretariat - Meeting Minutes & Agendas"),
                               tags$a(href = "https://www.nipfp.org.in/", target = "_blank", class = "btn btn-default btn-sm text-left", icon("external-link-alt"), " National Institute of Public Finance and Policy (NIPFP)"),
                               tags$a(href = "https://prsindia.org/", target = "_blank", class = "btn btn-default btn-sm text-left", icon("external-link-alt"), " PRS Legislative Research - Tax & Fiscal Policy Reports"),
                               tags$a(href = "https://cbic-gst.gov.in/cbec-portal-ui/", target = "_blank", class = "btn btn-default btn-sm text-left", icon("external-link-alt"), " CBIC GST Law & Procedure Portal")))))
      ),

      # ----------------------------------------------------
      # DASHBOARD 8: Minute Reader
      # ----------------------------------------------------
      tabItem(tabName = "dash8",
              back_home("back_dash8"),
              fluidRow(column(12,
                              h2("Minute Reader & Council Decisions", style = "color:#2C3E50;margin-bottom:20px;"),
                              div(class = "lead-finding", "Attention to small business comes in bursts (M29, M32) and centres on thresholds and filing costs, not credit or markets."),
                              div(class = "caveat",
                                  tags$b("Limits of this layer. "),
                                  "Minutes are summaries, not transcripts. OCR errors cause some missed matches. M25, M28 and M35 are missing from the set (48 published minutes, M1 to M51, Sep 2016 to Aug 2023). ",
                                  "Themes are counted from transparent keyword lists; see the Data and methods page. Council decisions also appear as markers on the indicator charts."))),
              fluidRow(tabBox(width = 12, id = "d8_master_tabs", selected = "Minute Reader",
                              tabPanel("Minute Reader", icon = icon("book-open"),
                                       div(style = "display:flex;justify-content:space-between;align-items:center;flex-wrap:wrap;gap:8px;margin:6px 0 10px;",
                                           p(style = "margin:0;color:#475569;font-size:13px;",
                                             "48 published minutes (M1 to M51, Sep 2016 to Aug 2023, about 1.17 million words): theme heatmap, small-business intensity, word clouds, state attribution, keyword-in-context search and the decision trail."),
                                           if (!is.null(MR_URL)) span(
                                             tags$a(href = MR_URL, target = "_blank", class = "btn btn-default btn-sm", icon("up-right-from-square"), " Open full screen"),
                                             tags$a(href = MR_URL, download = "GST_Council_Minute_Reader.html", class = "btn btn-default btn-sm", icon("download"), " Download report"))),
                                       if (!is.null(MR_URL)) {
                                         tags$iframe(id = "minute_reader_frame", src = MR_URL, class = "minute-reader-frame",
                                                     title = "GST Council Minute Reader", onload = "gstFitMinuteReader(this)")
                                       } else {
                                         div(class = "caveat", style = "font-size:14px;",
                                             tags$b("Minute Reader file not found. "),
                                             "Put the file GST_Council_Minute_Reader.html anywhere inside the app folder (for example in www/ or data/) and restart the app. ",
                                             "Folders searched: ", tags$code(paste(MR_SEARCHED, collapse = ", ")), ".")
                                       },
                                       chart_caption("Attention to small business comes in bursts (M29, M32) and centres on composition, thresholds and late fees; Bihar, Kerala, West Bengal, Delhi and Chhattisgarh raise it most.",
                                                     "Mentions per 10,000 words / speaker turns", asof = "M51 (Aug 2023); M25, M28, M35 missing",
                                                     source = "GST Council minutes (GST Council Secretariat)")),
                              tabPanel("Council Analytics (Module)", icon = icon("chart-pie"),
                                       if (exists("councilTrackerUI")) councilTrackerUI("council", council_data) else p("Council Tracker UI module failed to load.")),
                              tabPanel("Native Explorer", icon = icon("file-alt"),
                                       fluidRow(box(width = 12, status = "primary", solidHeader = FALSE,
                                                    fluidRow(
                                                      column(4, selectInput("d8_meeting_filter", "Select Meeting Number:", choices = c("All", as.character(available_meetings)), selected = "All")),
                                                      column(4, selectInput("d8_category_filter", "Decision Category:", choices = c("All", as.character(available_themes)), selected = "All")),
                                                      column(4, textInput("d8_search_keyword", "Search Keywords:", placeholder = "e.g., MSME, input tax..."))))),
                                       fluidRow(valueBoxOutput("d8_kpi_meetings", width = 4), valueBoxOutput("d8_kpi_decisions", width = 4), valueBoxOutput("d8_kpi_states", width = 4)),
                                       fluidRow(column(12,
                                                       tabBox(width = 12, id = "d8_native_tabs",
                                                              tabPanel(title = span(icon("table"), " Decision Tracker"), br(), DTOutput("d8_decisions_tbl"),
                                                                       div(style = "text-align:right;margin-top:15px;", downloadButton("d8_dl_decisions", "Download Decisions", class = "btn-primary btn-sm"))),
                                                              tabPanel(title = span(icon("map"), " Theme-by-meeting Heatmap"), br(),
                                                                       p(class = "text-muted", "Thematic mentions across meetings."),
                                                                       plotlyOutput("d8_heatmap_plot", height = "600px"),
                                                                       chart_caption("Theme counts peak where history says they should: e-way bills at M24, small business at M29, thresholds at M32, compensation at M41.",
                                                                                     "Mentions", asof = "M1-M51 (Aug 2023)", source = "GST Council minutes", dl = "dl_d8_heat"))))))))
      ),

      # ----------------------------------------------------
      # DASHBOARD 7: Research & Literature
      # ----------------------------------------------------
      tabItem(tabName = "dash7",
              back_home("back_dash7"),
              fluidRow(column(12,
                              h2("Research & Literature", style = "color:#2C3E50;"),
                              p("A curated repository of research papers, policy analyses, and working papers on the Goods and Services Tax in India and globally."))),
              fluidRow(column(12, box(width = NULL, status = "primary", solidHeader = TRUE, title = span(icon("book-reader"), " Research Database"),
                                      DTOutput("d7_literature_table"),
                                      div(style = "text-align:right;margin-top:10px;", downloadButton("d7_dl", "Download list (CSV)", class = "btn-default btn-sm")))))
      ),

      # ----------------------------------------------------
      # DASHBOARD 9: Data and methods
      # ----------------------------------------------------
      tabItem(tabName = "dash9",
              back_home("back_dash9"),
              h2("Data and methods", style = "color:#2C3E50;margin-bottom:20px;"),
              p(class = "text-muted", "Definitions, formulas, sources, revisions and downloads. Column names and indicator codes are kept stable between releases so your scripts keep working."),
              tabBox(width = 12,
                     tabPanel("Data Dictionary", icon = icon("book"), br(), DTOutput("d9_dict"),
                              div(style = "text-align:right;margin-top:10px;", downloadButton("d9_dl_dict", "Download dictionary (CSV)", class = "btn-default btn-sm"))),
                     tabPanel("Sources & Notes", icon = icon("link"), br(), DTOutput("d9_sources"),
                              br(),
                              tags$ul(
                                tags$li(tags$b("Revised and provisional figures "), "are marked in the 'status' column of every download, not only on screen."),
                                tags$li(tags$b("Return filing "), "should be compared at quarter-end months because QRMP filers file only then."),
                                tags$li(tags$b("Turnover-class tables "), "are All India only; shares move when thresholds change (April 2019)."),
                                tags$li(tags$b("GST as % of GSDP "), sprintf("uses GSDP for %s; treat as indicative until a current MoSPI series is loaded.", STATE_GSDP_YEAR)),
                                tags$li(tags$b("Hand-typed tables "), "should be reconciled to the published GSTN totals before charting; log each correction in the change log."))),
                     tabPanel("Change Log", icon = icon("history"), br(), DTOutput("d9_changelog")),
                     tabPanel("Download by page", icon = icon("file-csv"), br(),
                              p("One file per lens, in long format: dataset, indicator_code, indicator, geography, turnover_class, period, value, unit, source, status, version."),
                              selectInput("d9_page", "Page", choices = c("Small business", "Compliance", "Trade", "Revenue", "State profiles")),
                              downloadButton("d9_dl_page", "Download page CSV", class = "btn-primary"),
                              if (HAS_XLSX) downloadButton("d9_dl_page_xlsx", "Download page Excel", class = "btn-default")),
                     tabPanel("Download full database", icon = icon("download"), br(),
                              p("The complete compiled dataset standardizing all indicators (Revenue, E-Way bills, Compliance, State Profiles, Small Business) into a single long-format file."),
                              downloadButton("d9_dl_master", "Download Master CSV", class = "btn-primary"),
                              if (HAS_XLSX) downloadButton("d9_dl_master_xlsx", "Download Master Excel (with dictionary)", class = "btn-default"),
                              p(class = "text-muted", style = "margin-top:15px;", paste("Suggested citation:", CITATION))))
      )
    ),
    tags$footer(class = "footer",
                HTML(paste0(
                  "<div style='margin-top:30px;padding:20px;background:", brand_colors$dark, ";color:white;'>",
                  "<p><strong>INSIGHTS</strong> | deAsra Foundation</p>",
                  "<p>Enabling policy research focused on nano-entrepreneurs</p>",
                  "<p>For feedback, suggestions, or support: <a href='mailto:insight@deasra.co.in' style='color:", brand_colors$secondary, ";'>insight@deasra.co.in</a></p>",
                  "<p style='font-size:12px;margin-top:20px;'>&copy; 2026 deAsra Foundation &amp; FLAME University. ", APP_VERSION, ". All rights reserved.</p>",
                  "</div>")))
  )
)

# -----------------------------
# SERVER
# -----------------------------
server <- function(input, output, session) {

  # ===================== Global filters ==========================
  g_period <- reactive({
    p <- input$g_period
    if (is.null(p)) c(P_MIN, P_MAX) else as.Date(p)
  })
  g_state <- reactive(if (is.null(input$g_state)) "All India" else input$g_state)
  in_period <- function(d) d >= floor_date(g_period()[1], "month") & d <= g_period()[2]

  observeEvent(input$g_reset, {
    updateSliderInput(session, "g_period", value = c(P_MIN, P_MAX))
    updateSelectInput(session, "g_state", selected = "All India")
  })

  filters_txt <- reactive(paste0("Period: ", mon_year(g_period()[1]), " to ", mon_year(g_period()[2]), "; State: ", g_state()))

  chips <- function(state_applies = TRUE, period_applies = TRUE, note = NULL) {
    renderUI(tagList(
      span(class = if (period_applies) "chip2" else "chip2 na", icon("calendar"), " ",
           if (period_applies) paste(mon_year(g_period()[1]), "-", mon_year(g_period()[2])) else "Period: n/a"),
      span(class = if (state_applies) "chip2" else "chip2 na", icon("location-dot"), " ",
           if (state_applies) g_state() else paste0("State: ", if (is.null(note)) "no state split" else note))
    ))
  }
  output$chips_dash1 <- chips(state_applies = FALSE)
  output$chips_dash2 <- chips(state_applies = FALSE)
  output$chips_dash3 <- chips()
  output$chips_dash4 <- chips()
  output$chips_dash5 <- chips(period_applies = FALSE)

  # Register CSV (+ Excel) download handlers for a chart
  reg_dl <- function(id, data_fun, meta, output = parent.frame()$output) {
    get_meta <- function() {
      m <- lapply(meta, function(x) if (is.function(x)) x() else x)
      if (is.null(m$asof)) m$asof <- ""
      m$filters <- filters_txt()
      m
    }
    local_id <- sub("^.*-", "", id)   # inside modules the output name is not namespaced
    output[[paste0(local_id, "_csv")]] <- downloadHandler(
      filename = function() paste0("GST_INSIGHTS_", gsub("[^A-Za-z0-9]+", "_", get_meta()$title), "_", Sys.Date(), ".csv"),
      content = function(file) write_with_meta(file, data_fun(), get_meta()))
    if (HAS_XLSX) {
      output[[paste0(local_id, "_xlsx")]] <- downloadHandler(
        filename = function() paste0("GST_INSIGHTS_", gsub("[^A-Za-z0-9]+", "_", get_meta()$title), "_", Sys.Date(), ".xlsx"),
        content = function(file) write_with_meta(file, data_fun(), get_meta(), xlsx = TRUE))
    }
  }

  # ===================== Navigation ==========================
  for (k in c(1:9)) local({
    kk <- k
    observeEvent(input[[paste0("go_dash", kk)]], updateTabItems(session, "main_menu", selected = paste0("dash", kk)))
    observeEvent(input[[paste0("link_dash", kk)]], updateTabItems(session, "main_menu", selected = paste0("dash", kk)))
    observeEvent(input[[paste0("back_dash", kk)]], updateTabItems(session, "main_menu", selected = "home"))
  })

  # ===================== HOME ==========================
  output$home_india_map <- renderLeaflet({
    req(india_map5); req(nrow(india_map5) > 0)
    dom <- india_map5$GST_pct[!is.na(india_map5$GST_pct)]
    home_pal <- leaflet::colorNumeric(palette = BLUES5, domain = if (length(dom)) dom else c(0, 1), na.color = "#dbe3eb")
    leaflet::leaflet(data = india_map5,
                     options = leaflet::leafletOptions(minZoom = 3.5, maxZoom = 7, zoomSnap = 0.25, zoomDelta = 0.5,
                                                       scrollWheelZoom = FALSE, preferCanvas = TRUE)) %>%
      leaflet::addPolygons(layerId = ~Label, fillColor = ~home_pal(GST_pct), fillOpacity = 1.0,
                           color = "#ffffff", weight = 0.5, smoothFactor = 0.2,
                           highlightOptions = leaflet::highlightOptions(weight = 5, color = "#F4A024", bringToFront = TRUE)) %>%
      leaflet::addLegend(position = "bottomright", pal = home_pal, values = dom, title = "GST / GSDP (%)",
                         labFormat = leaflet::labelFormat(digits = 1, suffix = "%"), opacity = 0.95) %>%
      addControl(html = "© deAsra Foundation & FLAME University", position = "bottomleft", className = "map-watermark") %>%
      leaflet::fitBounds(lng1 = 68, lat1 = 7, lng2 = 98, lat2 = 36)
  })

  home_map_df <- function() {
    if (is.null(india_map5)) return(tibble())
    sf::st_drop_geometry(india_map5) %>%
      transmute(State = Label, GST_pct_of_GSDP = round(GST_pct, 2), GST_collected_Rs_cr = TOTAL, GSDP_Rs_cr = GSDP_Cr,
                IGST_share_pct = round(IGST_share, 1), eway_bills_latest_month = if ("eway_tot" %in% names(.)) eway_tot else NA,
                gstr3b_filing_health_pct = if ("fhi" %in% names(.)) round(fhi * 100, 1) else NA)
  }
  output$home_map_csv <- downloadHandler(
    filename = function() paste0("GST_INSIGHTS_India_Map_Data_", Sys.Date(), ".csv"),
    content = function(file) write_with_meta(file, home_map_df(),
                                             list(title = "India's GST landscape (state map)", unit = "% / Rs crore / count",
                                                  source = "GSTN state collections; MoSPI GSDP; e-way bill portal; GSTN return filing",
                                                  asof = paste0("GST ", GST_COLL_YEAR, "; GSDP ", STATE_GSDP_YEAR), filters = "None")))

  output$home_map_download <- downloadHandler(
    filename = function() paste0("GST_INSIGHTS_India_Map_", Sys.Date(), ".png"),
    content = function(file) {
      req(india_map5)
      map_image <- ggplot2::ggplot(india_map5) +
        ggplot2::geom_sf(ggplot2::aes(fill = GST_pct), colour = "#ffffff", linewidth = 0.28) +
        ggplot2::scale_fill_gradientn(colours = BLUES5, na.value = "#dbe3eb", name = "GST / GSDP (%)",
                                      labels = scales::label_number(accuracy = 0.1, suffix = "%")) +
        ggplot2::labs(title = "India’s GST landscape",
                      subtitle = paste0("GST collected (", GST_COLL_YEAR, ") as a share of GSDP (", STATE_GSDP_YEAR, ")"),
                      caption = paste0("© deAsra Foundation & FLAME University | Source: GSTN, MoSPI | ", APP_VERSION)) +
        ggplot2::coord_sf(datum = NA) +
        ggplot2::theme_minimal(base_size = 12) +
        ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.title = ggplot2::element_blank(),
                       axis.text = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
                       plot.title = ggplot2::element_text(face = "bold", colour = "#0B2545", size = 18),
                       plot.subtitle = ggplot2::element_text(colour = "#526277", size = 11),
                       plot.caption = ggplot2::element_text(colour = "#526277", size = 8, hjust = 1),
                       legend.position = "right", plot.margin = ggplot2::margin(14, 18, 14, 14))
      ggplot2::ggsave(filename = file, plot = map_image, device = "png", width = 11, height = 7, units = "in", dpi = 300, bg = "white")
    }
  )

  observeEvent(input$about_btn, {
    showModal(modalDialog(
      title = span(icon("info-circle", style = "color:#3498DB;margin-right:8px;"), "About GST INSIGHTS"),
      HTML(paste0("
        <div style='font-size:14px;color:#334155;line-height:1.6;'>
          <p><strong>GST INSIGHTS</strong> is an interactive public resource that translates Goods and Services Tax (GST) statistics into analysis of India's enterprises.</p>
          <div style='background-color:#F0F9FA;border-left:4px solid #0F8B8D;padding:12px;margin:15px 0;border-radius:4px;'>
            <p style='margin:0;font-weight:600;'>A Collaborative Initiative</p>
            <p style='margin:4px 0 0 0;font-size:13px;'>Brought to you by the <strong>deAsra Foundation</strong> with <strong>FLAME University, Pune</strong> as Knowledge Partner.</p>
          </div>
          <ul style='padding-left:20px;margin-bottom:20px;'>
            <li><strong>Data Source:</strong> Official public statistics released by the GST Network (GSTN), CBIC and MoSPI.</li>
            <li><strong>Version:</strong> ", APP_VERSION, "</li>
          </ul>
          <p>Use the filters in the sidebar to set a period and state; they stay set across lens pages. Every chart has a CSV download.</p>
        </div>")),
      easyClose = TRUE, footer = modalButton("Close"), size = "m"))
  })

  observeEvent(input$home_india_map_shape_click, {
    clicked <- input$home_india_map_shape_click$id
    req(clicked)
    if (clicked %in% df5$State) {
      updateSelectInput(session, "g_state", selected = match_state(clicked, GLOBAL_STATES))
      updateSelectInput(session, "d5_state", selected = clicked)
      updateTabItems(session, "main_menu", selected = "dash5")
    }
  }, ignoreInit = TRUE)

  home_hovered_state <- reactiveVal(NULL)
  observeEvent(input$home_india_map_shape_mouseover, home_hovered_state(input$home_india_map_shape_mouseover$id))

  output$home_map_side_card <- renderUI({
    st <- home_hovered_state()
    if (is.null(st)) {
      return(div(style = "background:#fff;border:1px dashed #CBD5E1;border-radius:12px;padding:24px;text-align:center;color:#64748B;",
                 icon("hand-pointer", style = "font-size:28px;margin-bottom:10px;color:#94A3B8;"),
                 p("Hover over a state on the map to inspect key GST metrics. Click it to open the state profile.")))
    }
    r <- india_map5 %>% sf::st_drop_geometry() %>% filter(Label == st) %>% slice(1)
    if (nrow(r) == 0) return(NULL)
    getv <- function(n) if (n %in% names(r)) r[[n]] else NA
    div(style = "background:#FFFFFF;border:1px solid #E2E8F0;border-top:5px solid #0F8B8D;border-radius:12px;padding:22px;box-shadow:0 8px 24px rgba(11,37,69,0.08);",
        h3(style = "margin:0 0 12px 0;font-size:20px;font-weight:700;color:#0B2545;border-bottom:1px solid #EDF2F7;padding-bottom:10px;", r$Label),
        tags$table(style = "width:100%;font-size:14px;border-collapse:separate;border-spacing:0 10px;",
                   tags$tr(tags$td(style = "color:#64748B;font-weight:500;", "GST to GSDP:"),
                           tags$td(style = "text-align:right;font-weight:700;color:#0B2545;font-size:16px;", ifelse(is.na(getv("GST_pct")), "N/A", sprintf("%.2f%%", getv("GST_pct"))))),
                   tags$tr(tags$td(style = "color:#64748B;", "Total GST:"), tags$td(style = "text-align:right;font-weight:600;", fmt_cr5(getv("TOTAL")))),
                   tags$tr(tags$td(style = "color:#64748B;", "IGST Share:"), tags$td(style = "text-align:right;font-weight:600;", ifelse(is.na(getv("IGST_share")), "N/A", sprintf("%.1f%%", getv("IGST_share"))))),
                   tags$tr(tags$td(style = "color:#64748B;", "GST per 3B filer:"), tags$td(style = "text-align:right;font-weight:600;", ifelse(is.na(getv("Rev_per_filer")), "N/A", sprintf("Rs %.1f lakh", getv("Rev_per_filer"))))),
                   tags$tr(tags$td(style = "color:#64748B;", "E-Way Bills:"), tags$td(style = "text-align:right;font-weight:700;color:#0F8B8D;", ifelse(is.na(getv("eway_tot")), "N/A", eway_cnt(getv("eway_tot"))))),
                   tags$tr(tags$td(style = "color:#64748B;", "Filing Health:"), tags$td(style = "text-align:right;font-weight:700;color:#6A1B9A;", ifelse(is.na(getv("fhi")), "N/A", percent(getv("fhi"), accuracy = 0.1))))),
        p(style = "font-size:11px;color:#94A3B8;margin:6px 0 0;", sprintf("GST %s; GSDP %s; e-way bills and filing: latest month.", GST_COLL_YEAR, STATE_GSDP_YEAR)))
  })

  # ===================== DASHBOARD 1: Small business ==========================
  # Global period end -> latest FY that starts inside the period
  observeEvent(g_period(), {
    fy_ok <- TURNOVER_YEARS[fy_start_of(TURNOVER_YEARS) >= year(g_period()[1]) - 1 & fy_start_of(TURNOVER_YEARS) <= year(g_period()[2])]
    if (length(fy_ok) && !(isolate(input$d1_year) %in% fy_ok)) updateSelectInput(session, "d1_year", selected = max(fy_ok))
  }, ignoreInit = TRUE)

  d1_years_in_period <- reactive({
    y <- TURNOVER_YEARS[fy_start_of(TURNOVER_YEARS) >= year(g_period()[1]) - 1 & fy_start_of(TURNOVER_YEARS) <= year(g_period()[2])]
    if (length(y) == 0) TURNOVER_YEARS else y
  })
  d1_prev_of <- function(yr) { i <- match(yr, TURNOVER_YEARS); if (is.na(i) || i == 1) NA else TURNOVER_YEARS[i - 1] }

  d1_m <- reactive(D1_METRICS[[input$d1_metric]])
  d1_view_ok <- reactive({
    v <- input$d1_view
    if (v == "share" && is.null(d1_m()$share)) "count" else v
  })

  d1_data_filtered <- reactive({
    req(input$d1_year)
    turnover_enhanced_df %>% filter(year == input$d1_year, !is.na(turnover_slab))
  })

  # chart-ready values for the selected year/metric/view
  d1_values <- reactive({
    m <- d1_m(); v <- d1_view_ok()
    cur <- d1_data_filtered()
    df <- tibble(turnover_slab = SLAB_ORDER) %>% left_join(cur, by = "turnover_slab")
    if (v == "count") df$y <- df[[m$col]]
    if (v == "share") df$y <- df[[m$share]]
    if (v == "growth") {
      py <- d1_prev_of(input$d1_year)
      prev <- turnover_enhanced_df %>% filter(year == py) %>% select(turnover_slab, prev = all_of(m$col))
      df <- df %>% left_join(prev, by = "turnover_slab")
      df$y <- ifelse(!is.na(df$prev) & df$prev > 0, (df[[m$col]] / df$prev - 1) * 100, NA_real_)
    }
    df$turnover_slab <- factor(df$turnover_slab, levels = SLAB_ORDER)
    df
  })

  d1_unit_txt <- reactive(switch(d1_view_ok(), count = d1_m()$unit, share = "% of all-India total",
                                 growth = paste0("% change on ", d1_prev_of(input$d1_year))))
  output$d1_unit <- renderText(d1_unit_txt()); output$d1_unit2 <- renderText(d1_unit_txt())
  output$d1_asof <- renderText(input$d1_year)
  output$d1_asof2 <- renderText(paste(range(d1_years_in_period()), collapse = " to "))
  output$d1_asof3 <- renderText(input$d1_year)

  d1_kpi_card <- function(title, val, sub, chg_val, chg_txt) {
    cls <- if (is.na(chg_val)) "flat" else if (chg_val >= 0) "up" else "down"
    icn <- if (is.na(chg_val)) "minus" else if (chg_val >= 0) "arrow-trend-up" else "arrow-trend-down"
    div(class = "kpi-card",
        div(class = paste("kpi-trend", cls), icon(icn), " ", chg_txt),
        div(class = "kpi-title", title), div(class = "kpi-value", val), div(class = "kpi-sub", sub))
  }
  d1_tot <- function(yr, col, filt = NULL) {
    x <- turnover_enhanced_df %>% filter(year == yr)
    if (!is.null(filt)) x <- x[which(filt(x)), ]
    if (all(is.na(x[[col]]))) NA_real_ else sum(x[[col]], na.rm = TRUE)
  }
  big_n <- function(tot) if (is.na(tot)) "n/a" else if (tot >= 1e7) paste0(round(tot / 1e7, 2), " Cr") else if (tot >= 1e5) paste0(round(tot / 1e5, 2), " L") else scales::comma(tot)

  output$kpi1 <- renderUI({
    y <- input$d1_year; py <- d1_prev_of(y)
    a <- d1_tot(y, "taxpayers"); b <- if (is.na(py)) NA else d1_tot(py, "taxpayers")
    g <- if (!is.na(a) && !is.na(b) && b > 0) (a / b - 1) * 100 else NA
    d1_kpi_card("Total Taxpayers", big_n(a), y, g, if (is.na(g)) "n/a" else sprintf("%+.1f%% YoY", g))
  })
  output$kpi2 <- renderUI({
    y <- input$d1_year; py <- d1_prev_of(y)
    a <- d1_tot(y, "cash_crores"); b <- if (is.na(py)) NA else d1_tot(py, "cash_crores")
    g <- if (!is.na(a) && !is.na(b) && b > 0) (a / b - 1) * 100 else NA
    val <- if (is.na(a)) "n/a (withheld)" else if (a >= 1e5) paste0("₹", round(a / 1e5, 2), "L Cr") else paste0("₹", scales::comma(round(a)), " Cr")
    d1_kpi_card("Total Cash Paid", val, y, g, if (is.na(g)) "n/a" else sprintf("%+.1f%% YoY", g))
  })
  small_share <- function(yr, col) {
    t <- d1_tot(yr, col); s <- d1_tot(yr, col, function(x) x$slab_lakh < 100)
    if (is.na(t) || t == 0) NA else s / t * 100
  }
  output$kpi3 <- renderUI({
    y <- input$d1_year; py <- d1_prev_of(y)
    a <- small_share(y, "taxpayers"); b <- if (is.na(py)) NA else small_share(py, "taxpayers")
    g <- if (!is.na(a) && !is.na(b)) a - b else NA
    d1_kpi_card("< ₹1 Cr turnover: share of filers", if (is.na(a)) "n/a" else sprintf("%.1f%%", a), "Share of all taxpayers", g,
                if (is.na(g)) "n/a" else sprintf("%+.1f pp", g))
  })
  output$kpi4 <- renderUI({
    y <- input$d1_year; py <- d1_prev_of(y)
    a <- small_share(y, "cash_crores"); b <- if (is.na(py)) NA else small_share(py, "cash_crores")
    g <- if (!is.na(a) && !is.na(b)) a - b else NA
    d1_kpi_card("< ₹1 Cr turnover: share of cash tax", if (is.na(a)) "n/a" else sprintf("%.1f%%", a), "Share of cash paid", g,
                if (is.na(g)) "n/a" else sprintf("%+.1f pp", g))
  })

  output$d1_lead <- renderText({
    y <- input$d1_year
    a <- small_share(y, "taxpayers"); b <- small_share(y, "cash_crores")
    big5_t <- { t <- d1_tot(y, "taxpayers"); s <- d1_tot(y, "taxpayers", function(x) x$slab_lakh >= 500); if (is.na(t) || t == 0) NA else s / t * 100 }
    big5_c <- { t <- d1_tot(y, "cash_crores"); s <- d1_tot(y, "cash_crores", function(x) x$slab_lakh >= 500); if (is.na(t) || t == 0) NA else s / t * 100 }
    if (!is.na(a) && !is.na(b) && !is.na(big5_t) && !is.na(big5_c)) {
      sprintf("In %s, %.1f%% of filers had turnover under Rs 1 crore and paid %.1f%% of cash tax; firms above Rs 5 crore were %.1f%% of filers but paid %.1f%%.", y, a, b, big5_t, big5_c)
    } else if (!is.na(a)) {
      sprintf("In %s, %.1f%% of filers had turnover under Rs 1 crore (cash tax by class not published for this year).", y, a)
    } else "Small businesses form the bulk of the filer base, while the top turnover brackets pay most of the cash tax."
  })

  output$d1_chart_title_text <- renderText(paste0(input$d1_metric, " by turnover class, ", input$d1_year))
  output$d1_chart_sub <- renderText(switch(d1_view_ok(),
                                           count = "Counts / values for each turnover slab.",
                                           share = "Each slab's share of the all-India total.",
                                           growth = paste("Change on", d1_prev_of(input$d1_year), "for each slab.")))

  output$d1_bar_chart <- renderPlotly({
    df <- d1_values(); m <- d1_m(); v <- d1_view_ok()
    validate(need(any(!is.na(df$y)), "No data for this measure and year (cash figures are withheld for FY 2019-20; growth needs a prior year)."))
    lab <- if (v == "count") m$fmt(df$y) else sprintf("%.1f%%", df$y)
    lab[is.na(df$y)] <- ""
    cols <- if (v == "growth") ifelse(!is.na(df$y) & df$y < 0, "#E74C3C", "#27AE60") else ifelse(slab_lower_lakh(as.character(df$turnover_slab)) < 100, "#0F8B8D", "#3b82f6")
    plot_ly(x = df$y, y = df$turnover_slab, type = "bar", orientation = "h", marker = list(color = cols),
            text = lab, textposition = "outside", textfont = list(color = "#111827"), cliponaxis = FALSE,
            hovertemplate = paste0("%{y}<br>", input$d1_metric, ": %{text}<extra></extra>")) %>%
      layout(yaxis = list(title = "", autorange = "reversed", showgrid = FALSE),
             xaxis = list(title = d1_unit_txt(), showgrid = TRUE, gridcolor = "#e5e7eb", zeroline = TRUE,
                          ticksuffix = if (v != "count") "%" else ""),
             plot_bgcolor = "rgba(0,0,0,0)", paper_bgcolor = "rgba(0,0,0,0)",
             margin = list(l = 150, r = 70, t = 10, b = 40),
             annotations = list(list(x = 1, y = 1.02, xref = "paper", yref = "paper", showarrow = FALSE, xanchor = "right",
                                     text = "<span style='color:#0F8B8D'>■</span> under Rs 1 crore  <span style='color:#3b82f6'>■</span> Rs 1 crore and above",
                                     font = list(size = 11)))) %>%
      cfg()
  })

  output$d1_finding <- renderText({
    df <- d1_values() %>% filter(!is.na(y)); v <- d1_view_ok()
    if (nrow(df) == 0) return("No data for this selection.")
    top <- df[which.max(df$y), ]
    if (v == "growth") {
      lo <- df[which.min(df$y), ]
      sprintf("%s grew fastest in %s (%+.1f%%), and %s changed least (%+.1f%%).", top$turnover_slab, input$d1_metric, top$y, lo$turnover_slab, lo$y)
    } else {
      sprintf("The largest value of %s in %s is in the %s class (%s).", tolower(input$d1_metric), input$d1_year, top$turnover_slab,
              if (v == "count") d1_m()$fmt(top$y) else sprintf("%.1f%%", top$y))
    }
  })

  d1_trend_data <- reactive({
    m <- d1_m(); v <- d1_view_ok()
    col <- if (v == "share") m$share else m$col
    x <- turnover_aggregated_df %>% filter(year %in% d1_years_in_period())
    if (!col %in% names(x)) col <- m$col
    if (!col %in% names(x)) return(tibble())
    x <- x %>% transmute(year, turnover_class = factor(turnover_slab, levels = AGG_ORDER), value = .data[[col]]) %>% arrange(turnover_class, year)
    if (v == "growth") x <- x %>% group_by(turnover_class) %>% mutate(value = (value / lag(value) - 1) * 100) %>% ungroup()
    x
  })

  output$d1_trend <- renderPlotly({
    x <- d1_trend_data()
    validate(need(nrow(x) > 0 && any(!is.na(x$value)), "This measure is not available by aggregated class (pct cash share is published per slab only)."))
    plot_ly(x, x = ~year, y = ~value, color = ~turnover_class, colors = c("#0F8B8D", "#14B8A6", "#5EEAD4", "#93C5FD", "#3B82F6", "#1D4ED8", "#1E3A8A"),
            type = "scatter", mode = "lines+markers",
            hovertemplate = "%{fullData.name}<br>%{x}: %{y:,.1f}<extra></extra>") %>%
      layout(xaxis = list(title = ""), yaxis = list(title = d1_unit_txt()), legend = list(orientation = "h", y = -0.2),
             shapes = list(list(type = "line", xref = "x", yref = "paper", x0 = "FY 2019-20", x1 = "FY 2019-20", y0 = 0, y1 = 1,
                                line = list(dash = "dot", color = "#E67E22", width = 1.3))),
             annotations = list(list(x = "FY 2019-20", y = 1, xref = "x", yref = "paper", showarrow = FALSE, xanchor = "left",
                                     text = " Threshold ↑ Rs 40L", font = list(size = 10, color = "#E67E22")))) %>%
      cfg()
  })
  output$d1_trend_finding <- renderText({
    x <- d1_trend_data() %>% filter(!is.na(value))
    if (nrow(x) == 0 || length(unique(x$year)) < 2) return("Shows each class over time.")
    yrs <- sort(unique(x$year)); a <- x %>% filter(year == yrs[1]); b <- x %>% filter(year == tail(yrs, 1))
    j <- inner_join(a, b, by = "turnover_class") %>% mutate(ch = value.y - value.x)
    if (nrow(j) == 0) return("Shows each class over time.")
    k <- j[which.max(abs(j$ch)), ]
    sprintf("Between %s and %s the %s class moved the most: from %s to %s.", yrs[1], tail(yrs, 1), k$turnover_class,
            scales::comma(round(k$value.x, 1)), scales::comma(round(k$value.y, 1)))
  })

  d1_share_data <- reactive({
    d1_data_filtered() %>% create_aggregated_classes() %>% group_by(turnover_class = aggregated_class) %>%
      summarise(taxpayers = sum(taxpayers, na.rm = TRUE), cash = sum(cash_crores, na.rm = TRUE), inv = sum(total_invoices, na.rm = TRUE), .groups = "drop") %>%
      mutate(`Share of filers (%)` = taxpayers / sum(taxpayers) * 100,
             `Share of cash tax (%)` = if (sum(cash) > 0) cash / sum(cash) * 100 else NA_real_,
             `Share of invoices (%)` = if (sum(inv) > 0) inv / sum(inv) * 100 else NA_real_,
             turnover_class = factor(turnover_class, levels = AGG_ORDER)) %>%
      arrange(turnover_class)
  })
  output$d1_dumbbell <- renderPlotly({
    x <- d1_share_data()
    validate(need(nrow(x) > 0, "No data."))
    plot_ly(x, y = ~turnover_class) %>%
      add_bars(x = ~`Share of filers (%)`, name = "Share of filers", marker = list(color = "#0F8B8D"),
               hovertemplate = "%{y}<br>Filers: %{x:.1f}%<extra></extra>") %>%
      add_bars(x = ~`Share of invoices (%)`, name = "Share of invoices", marker = list(color = "#93C5FD"),
               hovertemplate = "%{y}<br>Invoices: %{x:.1f}%<extra></extra>") %>%
      add_bars(x = ~`Share of cash tax (%)`, name = "Share of cash tax", marker = list(color = "#1E3A8A"),
               hovertemplate = "%{y}<br>Cash tax: %{x:.1f}%<extra></extra>") %>%
      layout(barmode = "group", yaxis = list(title = "", autorange = "reversed"), xaxis = list(title = "% of all-India total", ticksuffix = "%"),
             legend = list(orientation = "h", y = -0.15), margin = list(l = 120)) %>% cfg()
  })
  output$d1_pay_finding <- renderText({
    x <- d1_share_data()
    s <- x %>% filter(turnover_class %in% AGG_ORDER[1:3])
    if (nrow(s) == 0 || all(is.na(s$`Share of cash tax (%)`))) return("Compares each class's share of filers, invoices and cash tax.")
    sprintf("Firms under Rs 1 crore were %.1f%% of filers in %s but paid %.1f%% of cash tax.",
            sum(s$`Share of filers (%)`), input$d1_year, sum(s$`Share of cash tax (%)`, na.rm = TRUE))
  })

  d1_table <- reactive({
    tibble(turnover_slab = SLAB_ORDER) %>% left_join(d1_data_filtered(), by = "turnover_slab") %>%
      transmute(`Turnover Slab` = turnover_slab, Year = input$d1_year, Taxpayers = taxpayers,
                `Avg Invoices per Taxpayer` = avg_invoices, `Total invoices (lakh)` = total_invoices,
                `Cash Paid (Cr)` = cash_crores, `Cash share of tax (%)` = pct_cash_paid,
                `Taxpayer Share (%)` = taxpayer_share, `Tax Share (%)` = tax_share, `Invoice Share (%)` = invoice_share,
                `Tax per Taxpayer (Rs '000)` = tax_per_taxpayer, `Tax per Invoice (Rs)` = tax_per_invoice) %>%
      mutate(across(where(is.numeric), ~ round(.x, 2)))
  })

  output$d1_data_table_exec <- renderDT({
    datatable(d1_table(), options = list(pageLength = 10, scrollX = TRUE, dom = "tp"), rownames = FALSE)  # NA shown blank, not 0
  })
  output$d1_dl_ui <- renderUI(downloadButton("d1_download_table_exec", "Download table (CSV)", class = "btn-primary btn-sm"))
  output$d1_download_table_exec <- downloadHandler(
    filename = function() paste0("GST_Turnover_Data_", input$d1_year, ".csv"),
    content = function(file) write_with_meta(file, d1_table(), list(title = paste("Turnover-class table", input$d1_year), unit = "See column names",
                                                                    source = "GST statistical publication", asof = input$d1_year, filters = filters_txt())))

  sb_src <- "GST statistical publication (turnover-class tables)"
  reg_dl("dl_d1_bar", function() d1_values() %>% transmute(turnover_class = turnover_slab, year = input$d1_year, measure = input$d1_metric, view = d1_view_ok(), value = round(y, 3)),
         list(title = function() paste(input$d1_metric, "by turnover class", input$d1_year), unit = d1_unit_txt, source = sb_src, asof = function() input$d1_year))
  reg_dl("dl_d1_trend", function() d1_trend_data() %>% mutate(measure = input$d1_metric, view = d1_view_ok()),
         list(title = function() paste(input$d1_metric, "by turnover class over time"), unit = d1_unit_txt, source = sb_src,
              asof = function() paste(range(d1_years_in_period()), collapse = " to ")))
  reg_dl("dl_d1_share", function() d1_share_data() %>% mutate(year = input$d1_year),
         list(title = function() paste("Shares of filers, invoices and cash tax", input$d1_year), unit = "% of all-India total", source = sb_src,
              asof = function() input$d1_year))

  # ===================== DASHBOARD 2: Revenue ==========================
  rev_src <- "Monthly GST revenue releases (Ministry of Finance / GSTN)"
  rev_asof <- reactive(if (is.na(LATEST)) "n/a" else paste0(mon_year(LATEST), " (provisional)"))
  for (k in 1:11) local({ kk <- k; output[[paste0("asof_rev", kk)]] <- renderText(rev_asof()) })

  output$d2_lead <- renderText({
    d <- long %>% filter(indicator == "Total_Net_GST_Revenue", in_period(date), !is.na(value))
    if (nrow(d) < 13) return("Total GST collections show steady long-term growth with seasonal peaks driven by year-end settlements in April.")
    last <- d[nrow(d), ]
    hi <- d[which.max(d$value), ]
    sprintf("Net GST revenue was %s in %s (%s on a year earlier); the highest month in the selected period was %s (%s).",
            fmt_inr(last$value), mon_year(last$date), fmt_pct(last$yoy), mon_year(hi$date), fmt_inr(hi$value))
  })

  output$d2_dl_ui <- renderUI(downloadButton("d2_dl_real", "Download page data (CSV)", class = "btn-primary btn-sm"))
  output$d2_dl_real <- downloadHandler(
    filename = function() paste0("GST_Revenue_Collection_", Sys.Date(), ".csv"),
    content = function(file) {
      df <- if (nrow(long) > 0) long %>% filter(in_period(date)) %>% select(date, fy, month = mon_lbl, indicator, value, yoy_growth = yoy) %>% arrange(desc(date), indicator) else tibble()
      write_with_meta(file, df, list(title = "GST revenue, all indicators", unit = "Rs crore / %", source = rev_src, asof = rev_asof(), filters = filters_txt()))
    })

  s1 <- reactive({
    req(input$ind1)
    d <- long %>% filter(indicator == input$ind1, !is.na(value), in_period(date)) %>% arrange(date)
    validate(need(nrow(d) > 0, "No data for this indicator in the selected period."))
    d$txt <- fmt_inr(d$value)
    d
  })
  s1_export <- function() { d <- s1(); data.frame(month = d$date, financial_year = d$fy, indicator = pretty_ind(input$ind1), value_rs_cr = d$value, yoy_growth_pct = round(d$yoy, 2)) }
  reg_dl("dl_p1", s1_export, list(title = function() paste(pretty_ind(input$ind1), "monthly"), unit = "Rs crore", source = rev_src, asof = rev_asof))
  reg_dl("dl_p1race", s1_export, list(title = function() paste(pretty_ind(input$ind1), "by financial year"), unit = "Rs crore", source = rev_src, asof = rev_asof))
  reg_dl("dl_p1heat", s1_export, list(title = function() paste(pretty_ind(input$ind1), "calendar"), unit = "Rs crore", source = rev_src, asof = rev_asof))

  output$t1_dl_ui <- renderUI(downloadButton("t1_dl", "Download CSV", class = "btn-default btn-sm"))
  output$t1_dl <- downloadHandler(filename = function() paste0("Indicator_Values_", Sys.Date(), ".csv"),
                                  content = function(file) write_with_meta(file, s1_export(), list(title = pretty_ind(input$ind1), unit = "Rs crore", source = rev_src, asof = rev_asof(), filters = filters_txt())))

  output$kpi1_dash2 <- renderUI({
    d <- s1()
    last <- d[nrow(d), ]
    n   <- sum(d$fy_start == last$fy_start)
    cur <- sum(d$value[d$fy_start == last$fy_start])
    pri <- d[d$fy_start == last$fy_start - 1 & d$fm <= max(d$fm[d$fy_start == last$fy_start]), ]
    fy_chg <- if (nrow(pri) == n && sum(pri$value) > 0) 100 * (cur / sum(pri$value) - 1) else NA_real_
    hi <- d[which.max(d$value), ]
    fluidRow(
      valueBox(fmt_inr(last$value), paste("Latest month:", mon_year(last$date)), icon = icon("calendar"), color = "blue", width = 3),
      valueBox(fmt_pct(last$yoy), "Growth vs same month last year", icon = icon("chart-line"),
               color = if (is.na(last$yoy) || last$yoy >= 0) "green" else "red", width = 3),
      valueBox(fmt_inr(cur), paste0(last$fy, " total (", n, " months), ", fmt_pct(fy_chg), " vs prior year"), icon = icon("coins"), color = "purple", width = 3),
      valueBox(fmt_inr(hi$value), paste("Highest month:", mon_year(hi$date)), icon = icon("trophy"), color = "yellow", width = 3)
    )
  })

  output$p1_finding <- renderText({
    d <- s1()
    hi <- d[which.max(d$value), ]
    apr <- d %>% filter(mon_lbl == "Apr")
    sprintf("%s peaked at %s in %s%s.", pretty_ind(input$ind1), fmt_inr(hi$value), mon_year(hi$date),
            if (nrow(apr) > 0 && hi$mon_lbl == "Apr") ", reflecting year-end settlements every April" else "")
  })

  output$p1_timeline <- renderPlotly({
    d <- s1()
    fys <- sort(unique(d$fy_start))
    shapes <- lapply(seq_along(fys), function(i) {
      if (i %% 2 == 1) return(NULL)
      di <- d[d$fy_start == fys[i], ]
      list(type = "rect", xref = "x", yref = "paper", x0 = as.character(min(di$date) - 15), x1 = as.character(max(di$date) + 15),
           y0 = 0, y1 = 1, fillcolor = "rgba(93,173,226,0.10)", line = list(width = 0), layer = "below")
    })
    shapes <- Filter(Negate(is.null), shapes)
    fy_ann <- lapply(fys, function(f) {
      di <- d[d$fy_start == f, ]
      list(x = as.character(min(di$date) + (max(di$date) - min(di$date)) / 2), y = 1.06, xref = "x", yref = "paper",
           text = di$fy[1], showarrow = FALSE, font = list(size = 12, color = "#7F8C8D"))
    })
    hi <- d[which.max(d$value), ]; lo <- d[which.min(d$value), ]
    pk <- list(
      list(x = as.character(hi$date), y = hi$value, text = paste("Highest:", hi$txt), showarrow = TRUE, arrowhead = 2, ax = 0, ay = -45, font = list(color = "#27AE60")),
      list(x = as.character(lo$date), y = lo$value, text = paste("Lowest:", lo$txt), showarrow = TRUE, arrowhead = 2, ax = 0, ay = 45, font = list(color = "#E74C3C")))
    plot_ly(d, x = ~date, y = ~value, type = "scatter", mode = "lines+markers",
            line = list(color = "#2E86C1", width = 3, shape = "spline", smoothing = 0.6),
            marker = list(color = "#2E86C1", size = 7, line = list(color = "white", width = 1.5)),
            text = ~txt, hovertemplate = "%{x|%b %Y}<br>%{text}<extra></extra>") %>%
      base_layout(xaxis = list(title = "", tickformat = "%b-%y", tickangle = -60),
                  yaxis = list(title = paste0("Value (", RS, " Cr)"), tickformat = ",.0f")) %>%
      with_policy(d$date, shapes = shapes, annotations = c(fy_ann, pk)) %>%
      cfg()
  })

  output$p1_race <- renderPlotly({
    d <- s1()
    fys <- sort(unique(d$fy))
    pal <- grDevices::colorRampPalette(c("#B0BEC5", "#5DADE2", "#E74C3C", "#27AE60", "#8E44AD"))(max(1, length(fys)))
    p <- plot_ly()
    for (i in seq_along(fys)) {
      di <- d[d$fy == fys[i], ]
      last <- i == length(fys)
      p <- add_trace(p, data = di, x = ~mon_lbl, y = ~value, type = "scatter", mode = "lines+markers", name = fys[i], text = ~txt,
                     line = list(color = pal[i], width = if (last) 4 else 2), marker = list(color = pal[i], size = if (last) 9 else 6),
                     hovertemplate = paste0(fys[i], "<br>%{x}: %{text}<extra></extra>"))
    }
    p %>% base_layout(xaxis = list(title = "", categoryorder = "array", categoryarray = MONTH_ORDER),
                      yaxis = list(title = paste0("Value (", RS, " Cr)"), tickformat = ",.0f"),
                      legend = list(orientation = "h", y = -0.15)) %>% cfg()
  })

  output$p1_heat <- renderPlotly({
    mat <- fy_matrix(s1(), "value")
    heat_plot(mat, txt_matrix(mat, fmt_num), SEQ_SCALE)
  })

  output$t1 <- renderDT({
    datatable(s1_export(), rownames = FALSE, options = list(pageLength = 12, dom = "tp")) %>%
      formatRound(c("value_rs_cr", "yoy_growth_pct"), 1)
  })

  s2 <- reactive({
    req(input$ind2)
    d <- long %>% filter(indicator == input$ind2, !is.na(yoy), in_period(date)) %>% arrange(date)
    validate(need(nrow(d) > 0, "Growth is not available for this indicator in the selected period (needs a positive value 12 months earlier)."))
    d
  })
  s2_export <- function() { d <- s2(); data.frame(month = d$date, financial_year = d$fy, indicator = pretty_ind(input$ind2), value_rs_cr = d$value, same_month_last_year_rs_cr = d$prev, yoy_growth_pct = round(d$yoy, 2)) }
  reg_dl("dl_p2", s2_export, list(title = function() paste(pretty_ind(input$ind2), "YoY growth"), unit = "%", source = rev_src, asof = rev_asof))
  reg_dl("dl_p2heat", s2_export, list(title = function() paste(pretty_ind(input$ind2), "YoY growth calendar"), unit = "%", source = rev_src, asof = rev_asof))

  output$t2_dl_ui <- renderUI(downloadButton("t2_dl", "Download CSV", class = "btn-default btn-sm"))
  output$t2_dl <- downloadHandler(filename = function() paste0("YoY_Growth_", Sys.Date(), ".csv"),
                                  content = function(file) write_with_meta(file, s2_export(), list(title = paste(pretty_ind(input$ind2), "YoY growth"), unit = "%", source = rev_src, asof = rev_asof(), filters = filters_txt())))

  output$p2_gauge <- renderPlotly({
    d <- s2()
    last <- d[nrow(d), ]
    prev <- if (nrow(d) > 1) d$yoy[nrow(d) - 1] else NA_real_
    lo <- min(0, floor(min(d$yoy) / 5) * 5); hi <- ceiling(max(d$yoy) / 5) * 5 + 5
    plot_ly(type = "indicator", mode = if (is.na(prev)) "gauge+number" else "gauge+number+delta", value = last$yoy,
            title = list(text = paste("YoY growth,", mon_year(last$date)), font = list(size = 14)),
            number = list(suffix = "%", valueformat = ".1f"),
            delta = list(reference = if (is.na(prev)) 0 else prev, valueformat = ".1f", suffix = " pp vs last month"),
            gauge = list(axis = list(range = list(lo, hi)), bar = list(color = "#2E86C1"),
                         steps = list(list(range = c(lo, 0), color = "#F5B7B1"), list(range = c(0, hi), color = "#D5F5E3")))) %>%
      layout(margin = list(l = 25, r = 25, t = 60, b = 10), paper_bgcolor = "rgba(0,0,0,0)") %>% cfg()
  })

  output$kpi2_dash2 <- renderUI({
    d <- s2()
    last <- d[nrow(d), ]
    cur <- d[d$fy_start == last$fy_start, ]
    best <- d[which.max(d$yoy), ]; worst <- d[which.min(d$yoy), ]
    fluidRow(
      valueBox(fmt_pct(mean(cur$yoy)), paste("Average monthly growth,", last$fy), icon = icon("chart-line"), color = "blue", width = 4),
      valueBox(fmt_pct(best$yoy), paste("Fastest:", mon_year(best$date)), icon = icon("trophy"), color = "green", width = 4),
      valueBox(fmt_pct(worst$yoy), paste("Slowest:", mon_year(worst$date)), icon = icon("arrow-down"), color = if (worst$yoy < 0) "red" else "yellow", width = 4))
  })

  output$p2_finding <- renderText({
    d <- s2(); last <- d[nrow(d), ]
    sprintf("%s grew %s in %s on a year earlier, against an average of %s over the selected period.",
            pretty_ind(input$ind2), fmt_pct(last$yoy), mon_year(last$date), fmt_pct(mean(d$yoy)))
  })

  output$p2_bars <- renderPlotly({
    d <- s2()
    avg <- mean(d$yoy)
    plot_ly(d, x = ~date, y = ~yoy, type = "bar", marker = list(color = ifelse(d$yoy >= 0, "#27AE60", "#E74C3C")),
            text = ~sprintf("%.1f%%", yoy), textposition = "outside", cliponaxis = FALSE,
            hovertemplate = "%{x|%b %Y}<br>YoY: %{text}<extra></extra>") %>%
      base_layout(xaxis = list(title = "", tickformat = "%b-%y", tickangle = -60),
                  yaxis = list(title = "YoY growth (%)", ticksuffix = "%", zeroline = TRUE)) %>%
      with_policy(d$date,
                  shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = avg, y1 = avg, line = list(dash = "dot", color = "#566573", width = 2))),
                  annotations = list(list(xref = "paper", x = 1, y = avg, xanchor = "right", yanchor = "bottom",
                                          text = paste("Average", sprintf("%.1f%%", avg)), showarrow = FALSE, font = list(color = "#566573")))) %>% cfg()
  })

  output$p2_heat <- renderPlotly({
    mat <- fy_matrix(s2(), "yoy")
    heat_plot(mat, txt_matrix(mat, function(x) sprintf("%.1f%%", x)), DIV_SCALE, diverging = TRUE)
  })

  p2_rank_data <- reactive({
    req(input$mon2)
    d <- long %>% filter(indicator %in% HEADLINE, date == as.Date(input$mon2), !is.na(yoy))
    d$label <- pretty_ind(d$indicator)
    d[order(d$yoy), ]
  })
  reg_dl("dl_p2rank", function() p2_rank_data() %>% transmute(month = date, indicator = label, value_rs_cr = value, yoy_growth_pct = round(yoy, 2)),
         list(title = function() paste("YoY growth by component,", mon_year(as.Date(input$mon2))), unit = "%", source = rev_src, asof = rev_asof))

  output$p2_rank <- renderPlotly({
    d <- p2_rank_data()
    validate(need(nrow(d) > 0, "No growth data for this month."))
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
    datatable(s2_export(), rownames = FALSE, options = list(pageLength = 12, dom = "tp")) %>%
      formatRound(c("value_rs_cr", "same_month_last_year_rs_cr", "yoy_growth_pct"), 1)
  })

  r3 <- reactive({
    req(input$ratio3)
    d <- rat_long %>% filter(ratio_id == input$ratio3, !is.na(value), in_period(date)) %>% arrange(date)
    validate(need(nrow(d) > 0, "No data for this ratio in the selected period."))
    d$txt <- sprintf("%.1f%%", d$value)
    d
  })
  r3_export <- function() { d <- r3(); data.frame(month = d$date, ratio = unname(RATIO_LABELS[input$ratio3]), value_pct = round(d$value, 2)) }
  reg_dl("dl_p3", r3_export, list(title = function() unname(RATIO_LABELS[input$ratio3]), unit = "%", source = rev_src, asof = rev_asof))
  reg_dl("dl_p3heat", r3_export, list(title = function() paste(unname(RATIO_LABELS[input$ratio3]), "calendar"), unit = "%", source = rev_src, asof = rev_asof))

  output$p3_gauge <- renderPlotly({
    d <- r3(); req(input$mon3)
    dt <- as.Date(input$mon3)
    sel <- d[d$date == dt, ]
    validate(need(nrow(sel) == 1, "No value for this month in the selected period."))
    pr <- d[d$date == (dt - years(1)), ]
    lo <- min(0, floor(min(d$value) / 10) * 10)
    plot_ly(type = "indicator", mode = if (nrow(pr) == 1) "gauge+number+delta" else "gauge+number", value = sel$value,
            title = list(text = mon_year(dt), font = list(size = 14)), number = list(suffix = "%", valueformat = ".1f"),
            delta = list(reference = if (nrow(pr) == 1) pr$value else 0, valueformat = ".1f", suffix = " pp vs last year"),
            gauge = list(axis = list(range = list(lo, 100)), bar = list(color = "#2E86C1"),
                         threshold = list(line = list(color = "#566573", width = 3), value = mean(d$value)))) %>%
      layout(margin = list(l = 25, r = 25, t = 60, b = 10), paper_bgcolor = "rgba(0,0,0,0)") %>% cfg()
  })

  output$kpi3_dash2 <- renderUI({
    d <- r3()
    hi <- d[which.max(d$value), ]; lo <- d[which.min(d$value), ]
    fluidRow(
      valueBox(fmt_pct(mean(d$value), sign = FALSE), "Average over selected months", icon = icon("percent"), color = "blue", width = 4),
      valueBox(fmt_pct(hi$value, sign = FALSE), paste("Highest:", mon_year(hi$date)), icon = icon("trophy"), color = "green", width = 4),
      valueBox(fmt_pct(lo$value, sign = FALSE), paste("Lowest:", mon_year(lo$date)), icon = icon("arrow-down"), color = "yellow", width = 4))
  })

  output$p3_lolli <- renderPlotly({
    d <- r3()
    avg <- mean(d$value, na.rm = TRUE)
    plot_ly(d, x = ~date, y = ~value, type = "scatter", mode = "lines+markers", name = "Ratio",
            line = list(color = "#3498DB", width = 3, shape = "spline", smoothing = 0.4),
            marker = list(color = "#2C3E50", size = 7), fill = "tozeroy", fillcolor = "rgba(52,152,219,0.15)",
            text = ~txt, hovertemplate = "<b>%{x|%b %Y}</b><br>Ratio: %{text}<extra></extra>") %>%
      base_layout(xaxis = list(title = "", tickformat = "%b-%y", tickangle = -60),
                  yaxis = list(title = "Ratio (%)", ticksuffix = "%", autorange = TRUE), showlegend = FALSE) %>%
      with_policy(d$date,
                  shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = avg, y1 = avg, line = list(dash = "dash", color = "#E67E22", width = 2))),
                  annotations = list(list(xref = "paper", x = 1, y = avg, xanchor = "right", yanchor = "bottom",
                                          text = paste("Average:", sprintf("%.1f%%", avg)), showarrow = FALSE, font = list(color = "#E67E22", size = 12)))) %>% cfg()
  })

  RAD_LAB <- c(r_cgst = "CGST", r_sgst = "SGST", r_igst = "IGST", r_cess = "CESS")
  radar_vals <- function(dt) {
    v <- rat_long[rat_long$date == dt & rat_long$ratio_id %in% names(RAD_LAB), ]
    v[match(names(RAD_LAB), v$ratio_id), ]
  }
  p3_comp_data <- reactive({
    req(input$mon3)
    dt <- as.Date(input$mon3); prev_dt <- dt - years(1)
    a <- radar_vals(dt)
    out <- data.frame(Component = unname(RAD_LAB), Ratio = a$value, Period = mon_year(dt))
    if (prev_dt %in% ALL_DATES) out <- rbind(data.frame(Component = unname(RAD_LAB), Ratio = radar_vals(prev_dt)$value, Period = mon_year(prev_dt)), out)
    out
  })
  reg_dl("dl_p3comp", p3_comp_data, list(title = function() paste("Net / gross ratio by component,", mon_year(as.Date(input$mon3))), unit = "%", source = rev_src, asof = rev_asof))

  output$p3_bar_comp <- renderPlotly({
    plot_df <- p3_comp_data()
    validate(need(any(!is.na(plot_df$Ratio)), "No data for this month."))
    plot_df$Period <- factor(plot_df$Period, levels = unique(plot_df$Period))
    plot_ly(plot_df, x = ~Component, y = ~Ratio, color = ~Period, type = "bar", colors = c("#B0BEC5", "#2E86C1"),
            text = ~sprintf("%.1f%%", Ratio), textposition = "auto",
            hovertemplate = "%{x} (%{data.name}): %{y:.1f}%<extra></extra>") %>%
      layout(barmode = "group", yaxis = list(title = "Net / Gross Ratio (%)", ticksuffix = "%", range = c(0, 100)),
             xaxis = list(title = ""), legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.1),
             paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") %>% cfg()
  })

  output$p3_heat <- renderPlotly({
    mat <- fy_matrix(r3(), "value")
    heat_plot(mat, txt_matrix(mat, function(x) sprintf("%.1f%%", x)), SEQ_SCALE)
  })

  t3_data <- reactive({
    tw <- rat_long %>% filter(in_period(date)) %>% mutate(lbl = unname(RATIO_LABELS[ratio_id])) %>% select(date, lbl, value) %>%
      pivot_wider(names_from = lbl, values_from = value) %>% arrange(date)
    df <- as.data.frame(tw, check.names = FALSE)
    if (nrow(df) > 0) { df$date <- mon_year(df$date); names(df)[1] <- "Month" }
    df
  })
  output$t3 <- renderDT({
    df <- t3_data()
    datatable(df, rownames = FALSE, options = list(pageLength = 12, dom = "tp", scrollX = TRUE)) %>% formatRound(names(df)[-1], 1)
  })
  output$t3_dl_ui <- renderUI(downloadButton("t3_dl", "Download CSV", class = "btn-default btn-sm"))
  output$t3_dl <- downloadHandler(filename = function() paste0("Ratios_Data_", Sys.Date(), ".csv"),
                                  content = function(file) write_with_meta(file, t3_data(), list(title = "Revenue ratios", unit = "%", source = rev_src, asof = rev_asof(), filters = filters_txt())))

  vals4 <- reactive({
    req(input$mon4)
    nr <- W[W$date == as.Date(input$mon4), ]
    validate(need(nrow(nr) == 1, "No data for this month."))
    g <- function(n) if (n %in% names(nr)) nr[[n]] else NA_real_
    list(net = c(CGST = g("Net_Revenue_CGST"), SGST = g("Net_Revenue_SGST"), IGST = g("Net_Revenue_IGST"), CESS = g("Net_Revenue_CESS")),
         leaves = c(IGST_dom = g("Net_Domestic_IGST"), IGST_imp = g("Net_IGST_Revenue_IGST"), CESS_dom = g("Net_Domestic_CESS"), CESS_imp = g("Net_IGST_Revenue_CESS")),
         total = g("Total_Net_GST_Revenue"))
  })
  reg_dl("dl_p4sun", function() { x <- vals4(); data.frame(month = as.Date(input$mon4), component = c(names(x$net), names(x$leaves), "Total"),
                                                          value_rs_cr = c(unname(x$net), unname(x$leaves), x$total)) },
         list(title = function() paste("Net GST revenue composition,", mon_year(as.Date(input$mon4))), unit = "Rs crore", source = rev_src, asof = rev_asof))

  output$sum4 <- renderUI({
    x <- vals4(); v <- x$net
    sh <- sdiv(v, x$total)
    rows <- lapply(names(v), function(k) div(class = "sumrow", span(class = "dot", style = paste0("background:", COMP_COL[[k]])),
                                             span(class = "nm", k), span(class = "amt", fmt_inr(v[[k]])), span(class = "pc", fmt_pct(sh[[k]], sign = FALSE))))
    tagList(h4(paste("Net GST revenue,", mon_year(as.Date(input$mon4)))), h3(fmt_inr(x$total)), rows,
            if (any(v < 0, na.rm = TRUE)) p(style = "color:#7f8c8d;font-size:12px;margin-top:8px;", "A component is negative this month because refunds exceeded collections. The sunburst shows it as zero."))
  })

  output$p4_sun <- renderPlotly({
    x <- vals4()
    lf <- pmax(x$leaves, 0, na.rm = TRUE)
    cg <- max(x$net[["CGST"]], 0, na.rm = TRUE); sg <- max(x$net[["SGST"]], 0, na.rm = TRUE)
    ig <- lf[["IGST_dom"]] + lf[["IGST_imp"]]; ce <- lf[["CESS_dom"]] + lf[["CESS_imp"]]
    tot <- cg + sg + ig + ce
    validate(need(tot > 0, "Nothing to draw for this month."))
    plot_ly(type = "sunburst",
            ids = c("Net", "CGST", "SGST", "IGST", "CESS", "IGST-dom", "IGST-imp", "CESS-dom", "CESS-imp"),
            labels = c("Net GST", "CGST", "SGST", "IGST", "CESS", "Domestic", "Imports", "Domestic", "Imports"),
            parents = c("", "Net", "Net", "Net", "Net", "IGST", "IGST", "CESS", "CESS"),
            values = c(tot, cg, sg, ig, ce, lf[["IGST_dom"]], lf[["IGST_imp"]], lf[["CESS_dom"]], lf[["CESS_imp"]]),
            branchvalues = "total",
            marker = list(colors = c("#34495E", COMP_COL[["CGST"]], COMP_COL[["SGST"]], COMP_COL[["IGST"]], COMP_COL[["CESS"]], "#F8C471", "#F5B041", "#BB8FCE", "#A569BD")),
            hovertemplate = "%{label}<br>%{value:,.0f} Cr (%{percentRoot:.1%} of net)<extra></extra>") %>%
      layout(margin = list(l = 10, r = 10, t = 10, b = 10), paper_bgcolor = "rgba(0,0,0,0)") %>% cfg()
  })

  share_period <- reactive(share_long %>% filter(!is.na(share), in_period(date)))
  reg_dl("dl_p4", function() share_period() %>% transmute(month = date, component = comp, share_of_net_pct = round(share, 2)),
         list(title = "Share in net GST revenue", unit = "% of net revenue", source = rev_src, asof = rev_asof))

  output$p4_time <- renderPlotly({
    d <- share_period()
    validate(need(nrow(d) > 0, "No data in the selected period."))
    d$txt <- sprintf("%.1f%%", d$share)
    if (identical(input$view4, "line")) {
      p <- plot_ly(d, x = ~date, y = ~share, color = ~comp, colors = COMP_COL, type = "scatter", mode = "lines+markers", text = ~txt,
                   hovertemplate = "%{x|%b %Y}<br>%{fullData.name}: %{text}<extra></extra>")
      lay <- list(title = "", tickformat = "%b-%y", tickangle = -60)
      p <- p %>% base_layout(xaxis = lay, yaxis = list(title = "Share in net revenue (%)", ticksuffix = "%"), legend = list(orientation = "h", y = -0.25))
    } else {
      p <- plot_ly(d, x = ~date, y = ~share, color = ~comp, colors = COMP_COL, type = "bar", text = ~txt,
                   hovertemplate = "%{x|%b %Y}<br>%{fullData.name}: %{text}<extra></extra>")
      p <- p %>% base_layout(barmode = "relative", xaxis = list(title = "", tickformat = "%b-%y", tickangle = -60),
                             yaxis = list(title = "Share in net revenue (%)", ticksuffix = "%"), legend = list(orientation = "h", y = -0.25))
    }
    p %>% with_policy(d$date) %>% cfg()
  })

  t4_data <- reactive({
    df <- as.data.frame(share_w %>% filter(in_period(date)))
    if (nrow(df) > 0) { df$date <- mon_year(df$date); names(df) <- c("Month", "CGST (%)", "SGST (%)", "IGST (%)", "CESS (%)") }
    df
  })
  output$t4 <- renderDT({
    df <- t4_data()
    datatable(df, rownames = FALSE, options = list(pageLength = 12, dom = "tp")) %>% formatRound(names(df)[-1], 1)
  })
  output$t4_dl_ui <- renderUI(downloadButton("t4_dl", "Download CSV", class = "btn-default btn-sm"))
  output$t4_dl <- downloadHandler(filename = function() paste0("Net_Revenue_Share_", Sys.Date(), ".csv"),
                                  content = function(file) write_with_meta(file, t4_data(), list(title = "Share in net GST revenue", unit = "%", source = rev_src, asof = rev_asof(), filters = filters_txt())))

  # ---- Pre-GST ----
  output$pre_gst_tbl <- renderDT({
    req(nrow(pre_gst_data) > 0)
    datatable(pre_gst_data, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE, dom = "tp")) %>%
      formatRound(columns = pre_gst_years, digits = 2)
  })
  pre_gst_plot_df <- reactive({
    req(nrow(pre_gst_data) > 0, input$pre_gst_state)
    if (input$pre_gst_state == "All States (Compare)") {
      req(input$pre_gst_year)
      pre_gst_data %>% select(State = `Name of State/UT`, Value = !!sym(input$pre_gst_year)) %>% filter(!is.na(Value)) %>% arrange(desc(Value))
    } else {
      pre_gst_data %>% filter(`Name of State/UT` == input$pre_gst_state) %>% select(all_of(pre_gst_years)) %>%
        pivot_longer(cols = everything(), names_to = "Year", values_to = "Value") %>% filter(!is.na(Value))
    }
  })
  reg_dl("dl_pregst", pre_gst_plot_df, list(title = function() paste("Pre-GST revenue -", input$pre_gst_state), unit = "Rs crore",
                                             source = "Pre-GST records", asof = "FY 2016-17"))

  # sync global state -> pre-GST state
  observeEvent(g_state(), {
    if (g_state() == "All India") return()
    st <- match_state(g_state(), pre_gst_data$`Name of State/UT`)
    if (length(st) && !is.na(st)) updateSelectInput(session, "pre_gst_state", selected = st)
  }, ignoreInit = TRUE)

  output$pre_gst_bar <- renderPlotly({
    plot_df <- pre_gst_plot_df()
    if (input$pre_gst_state == "All States (Compare)") {
      plot_ly(plot_df, x = ~reorder(State, -Value), y = ~Value, type = "bar", marker = list(color = "#2E86C1"),
              hovertemplate = paste0("<b>%{x}</b><br>", input$pre_gst_year, ": %{y:,.2f} Cr<extra></extra>")) %>%
        layout(xaxis = list(title = "", tickangle = -45), yaxis = list(title = paste("Revenue (Rs Crore) -", input$pre_gst_year)),
               margin = list(b = 120), paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") %>% cfg()
    } else {
      plot_ly(plot_df, x = ~Year, y = ~Value, type = "bar", marker = list(color = "#E67E22"),
              hovertemplate = paste0("<b>", input$pre_gst_state, "</b><br>%{x}: %{y:,.2f} Cr<extra></extra>")) %>%
        layout(xaxis = list(title = "", tickangle = -45), yaxis = list(title = "Revenue (Rs Crore)"),
               title = list(text = paste("Year-wise Pre-GST Revenue:", input$pre_gst_state), font = list(size = 14)),
               margin = list(b = 80), paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") %>% cfg()
    }
  })
  output$pre_gst_dl <- downloadHandler(filename = function() paste0("Pre_GST_Revenue_Data_", Sys.Date(), ".csv"),
                                       content = function(file) write_with_meta(file, pre_gst_data, list(title = "Pre-GST revenue by state", unit = "Rs crore", source = "Pre-GST records", asof = "FY 2016-17", filters = "None")))

  # ===================== DASHBOARD 3: Trade ==========================
  tr_src <- "E-way bill portal statistics (GSTN)"
  eway_nat_p <- reactive(if (nrow(eway_nat) == 0) eway_nat else eway_nat %>% filter(in_period(date)))
  tr_asof <- reactive(if (eway_N > 0) as.character(eway_last$label) else "n/a")
  for (k in c(1, 2, 3, 5, 6)) local({ kk <- k; output[[paste0("asof_tr", kk)]] <- renderText(tr_asof()) })
  output$asof_tr4 <- renderText(paste0(input$eway_t, " (data to ", tr_asof(), ")"))

  eway_sel <- reactiveVal(if (nrow(eway_d) > 0 && "MAHARASHTRA" %in% eway_d$state) "MAHARASHTRA" else if (nrow(eway_d) > 0) eway_d$state[1] else "")
  observeEvent(g_state(), {
    if (nrow(eway_d) == 0 || g_state() == "All India") return()
    st <- match_state(g_state(), unique(eway_d$state))
    if (length(st) && !is.na(st)) eway_sel(st)
  })
  # global period end -> month slider
  observeEvent(g_period(), {
    if (eway_N == 0) return()
    ok <- eway_nat$label[in_period(eway_nat$date)]
    if (length(ok) && !(isolate(input$eway_t) %in% ok)) updateSliderTextInput(session, "eway_t", selected = tail(ok, 1))
  }, ignoreInit = TRUE)

  output$d3_dl_ui <- renderUI(downloadButton("d3_dl_real", "Download page data (CSV)", class = "btn-primary btn-sm"))
  output$d3_dl_real <- downloadHandler(
    filename = function() paste0("Eway_Bill_Data_", Sys.Date(), ".csv"),
    content = function(file) {
      df <- if (nrow(eway_d) > 0) eway_d %>% filter(in_period(date)) %>% select(state, date, bi, bo, bn, vi, vo, vn, si, so, sn) else tibble()
      if (g_state() != "All India" && nrow(df) > 0) df <- df %>% filter(norm_state(state) == norm_state(g_state()))
      write_with_meta(file, df, list(title = "E-way bills by state", unit = "Count / Rs lakh", source = tr_src, asof = tr_asof(), filters = filters_txt()))
    })

  output$eway_stats <- renderUI({
    if (eway_N == 0) return(p("E-way bill data not loaded."))
    pct_or_na <- function(x, f) if (length(x) == 0 || is.na(x)) "n/a" else sprintf(f, x)
    yoy <- if (eway_N > 12) (eway_gen[eway_N] / eway_gen[eway_N - 12] - 1) * 100 else NA
    tagList(
      fluidRow(
        valueBox(eway_cnt(eway_gen[eway_N]), paste("E-way bills in", eway_last$label), icon = icon("file-invoice"), color = "light-blue", width = 3),
        valueBox(pct_or_na(yoy, "%+.1f%%"), "Change vs same month last year", icon = icon("percent"), color = "teal", width = 3),
        valueBox(pct_or_na((eway_last$vi + eway_last$vo) / 1e5, "Rs %.1f L Cr"), paste("Value moved,", eway_last$label), icon = icon("rupee-sign"), color = "green", width = 3),
        valueBox(pct_or_na(eway_last$bi / eway_gen[eway_N] * 100, "%.0f%%"), "Moving within state", icon = icon("truck"), color = "orange", width = 3)),
      fluidRow(
        valueBox(eway_cnt(eway_last$si), "Local Suppliers (Intra)", icon = icon("users"), color = "purple", width = 4),
        valueBox(eway_cnt(eway_last$so), "Outward Suppliers (Inter)", icon = icon("boxes-packing"), color = "maroon", width = 4),
        valueBox(eway_cnt(eway_last$sn), "Inward Suppliers (Inter)", icon = icon("building-circle-arrow-right"), color = "navy", width = 4)))
  })

  covid_shapes <- list(
    list(type = "rect", xref = "x", yref = "paper", x0 = "2020-03-01", x1 = "2020-05-31", y0 = 0, y1 = 1, fillcolor = "rgba(100,116,139,0.20)", line = list(width = 0), layer = "below"),
    list(type = "rect", xref = "x", yref = "paper", x0 = "2021-04-01", x1 = "2021-05-31", y0 = 0, y1 = 1, fillcolor = "rgba(100,116,139,0.20)", line = list(width = 0), layer = "below"))

  output$eway_trend_nat <- renderPlotly({
    d <- eway_nat_p()
    validate(need(nrow(d) > 0, "No e-way bill data in the selected period."))
    plot_ly(d, x = ~date) |>
      add_lines(y = ~bi / 1e7, name = "Local (within state)", line = list(color = "#0f766e", width = 2.5)) |>
      add_lines(y = ~bo / 1e7, name = "Cross-state (outward)", line = list(color = "#f97316", width = 2.5)) |>
      layout(hovermode = "x unified", yaxis = list(title = "E-way bills (crore)"), xaxis = list(title = ""), legend = list(orientation = "h", y = -0.15)) |>
      with_policy(d$date, shapes = covid_shapes) |> cfg()
  })
  reg_dl("dl_tr_nat", function() eway_nat_p() %>% transmute(month = date, local_bills = bi, outward_bills = bo, inward_bills = bn,
                                                            local_value_rs_lakh = vi, outward_value_rs_lakh = vo, local_suppliers = si, outward_suppliers = so),
         list(title = "E-way bills, India, monthly", unit = "Count / Rs lakh", source = tr_src, asof = tr_asof))

  top_data <- reactive({
    if (nrow(eway_d) == 0) return(tibble())
    eway_d |> filter(date == eway_last$date) |> mutate(total = bi + bo) |> slice_max(total, n = 10)
  })
  output$eway_top_title <- renderText({
    t <- top_data()
    if (nrow(t) == 0) return("Top 10 States")
    sprintf("Which states make the most delivery slips? Top 10 in %s = %.0f%% of India", eway_last$label, sum(t$total) / eway_gen[eway_N] * 100)
  })
  output$eway_top_states <- renderPlotly({
    t <- top_data()
    validate(need(nrow(t) > 0, "No data."))
    t <- t |> mutate(nm = eway_title_case(state), nm = factor(nm, levels = rev(nm)))
    sel <- norm_state(t$state) == norm_state(g_state())
    plot_ly(t, x = ~total / 1e5, y = ~nm, type = "bar", orientation = "h", marker = list(color = ifelse(sel, "#F4A024", "#0f766e")),
            text = ~eway_cnt(total), textposition = "outside", hoverinfo = "text") |>
      layout(xaxis = list(title = "E-way bills (lakh)"), yaxis = list(title = ""), margin = list(r = 80)) |> cfg()
  })
  reg_dl("dl_tr_top", function() top_data() %>% transmute(state, month = date, total_bills = total, local_bills = bi, outward_bills = bo),
         list(title = "Top 10 states by e-way bills", unit = "Count", source = tr_src, asof = tr_asof))

  state_tbl <- reactive({
    if (nrow(eway_d) == 0) return(tibble())
    m <- if (!is.null(input$eway_t) && input$eway_t %in% eway_d$label) input$eway_t else eway_last$label
    eway_d %>% filter(label == m) %>%
      transmute(State = eway_title_case(state), Month = label,
                `Local bills` = bi, `Outward bills` = bo, `Inward bills` = bn,
                `Value per local bill (Rs lakh)` = round(vi / bi * 100, 2),
                `Value per outward bill (Rs lakh)` = round(vo / bo * 100, 2),
                `Local suppliers` = si, `Outward suppliers` = so, `Inward suppliers` = sn,
                `Inward / outward` = round(bn / bo, 2)) %>%
      arrange(desc(`Local bills` + `Outward bills`))
  })
  output$eway_state_tbl <- renderDT({
    datatable(state_tbl(), rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE, dom = "ftp")) %>%
      formatRound(c("Local bills", "Outward bills", "Inward bills", "Local suppliers", "Outward suppliers", "Inward suppliers"), 0)
  })
  reg_dl("dl_tr_tbl", state_tbl, list(title = function() paste("E-way bill indicators by state,", input$eway_t), unit = "Count / Rs lakh per bill", source = tr_src, asof = tr_asof))

  eway_m   <- reactive(eway_M[[input$eway_met]])
  output$eway_unit <- renderText(eway_m()$unit); output$eway_unit2 <- renderText(eway_m()$unit)
  eway_cur <- reactive({
    if (nrow(eway_d) == 0) return(tibble())
    df <- eway_d |> filter(label == input$eway_t) |> inner_join(eway_pos, by = "state")
    df$v <- eway_mv(df, input$eway_met); df
  })
  output$eway_mean <- renderText(eway_m()$mean)

  output$eway_map <- renderPlotly({
    df <- eway_cur(); mm <- eway_m()
    validate(need(nrow(df) > 0, "No data for this month."))
    ok <- !is.na(df$v)
    df$z <- NA_real_
    if (isTRUE(mm$div)) df$z[ok] <- pmax(-1, pmin(1, log2(df$v[ok]) / 2)) else df$z[ok] <- (rank(df$v[ok]) - 1) / max(1, sum(ok) - 1)
    Z <- matrix(NA_real_, 8, 10); H <- matrix("", 8, 10)
    Z[cbind(df$row + 1, df$col + 1)] <- df$z
    H[cbind(df$row + 1, df$col + 1)] <- paste0("<b>", eway_title_case(df$state), "</b><br>", mm$fmt(df$v))
    short <- gsub(" lakh", "L", gsub(" per 100", "", mm$fmt(df$v)))
    dark <- !is.na(df$z) & (if (isTRUE(mm$div)) abs(df$z) > .5 else df$z > .55)
    ann <- lapply(seq_len(nrow(df)), \(i) list(x = df$col[i], y = df$row[i], showarrow = FALSE,
                                               text = sprintf("<b>%s</b><br><span style='font-size:9px'>%s</span>", df$abb[i], ifelse(is.na(df$v[i]), "no data", short[i])),
                                               font = list(size = 12, color = if (dark[i]) "white" else "#1a2330")))
    s <- df[df$state == eway_sel(), ]
    shp <- if (nrow(s)) list(list(type = "rect", x0 = s$col - .5, x1 = s$col + .5, y0 = s$row - .5, y1 = s$row + .5, line = list(color = "#1a2330", width = 3)))
    div_col <- isTRUE(mm$div)
    plot_ly(x = 0:9, y = 0:7, z = Z, type = "heatmap", text = H, hoverinfo = "text", xgap = 4, ygap = 4, source = "eway_map_source",
            zmin = if (div_col) -1 else 0, zmax = 1,
            colorscale = if (div_col) list(c(0, "#f97316"), c(.5, "#f0f0f0"), c(1, "#2563eb")) else list(c(0, "#e2f4f1"), c(1, "#0f766e")),
            colorbar = list(title = "", len = .35, thickness = 12, tickvals = if (div_col) c(-1, 1) else c(0, 1),
                            ticktext = if (div_col) c("Sells more", "Buys more") else c("Lower", "Higher"))) |>
      layout(annotations = ann, shapes = shp, xaxis = list(visible = FALSE, fixedrange = TRUE),
             yaxis = list(visible = FALSE, autorange = "reversed", scaleanchor = "x", fixedrange = TRUE), margin = list(l = 0, r = 0, t = 0, b = 0)) |>
      config(displaylogo = FALSE) |> event_register("plotly_click")
  })
  reg_dl("dl_tr_map", function() eway_cur() %>% transmute(state, month = date, measure = eway_m()$lab, value = v * eway_m()$sc, unit = eway_m()$unit),
         list(title = function() paste(eway_m()$lab, "by state,", input$eway_t), unit = function() eway_m()$unit, source = tr_src, asof = function() input$eway_t))

  observeEvent(event_data("plotly_click", source = "eway_map_source"), {
    e <- event_data("plotly_click", source = "eway_map_source")
    s <- eway_pos$state[eway_pos$col == round(e$x) & eway_pos$row == round(e$y)]
    if (length(s) == 1) {
      eway_sel(s)
      gs <- match_state(s, GLOBAL_STATES)
      if (length(gs) && !is.na(gs)) updateSelectInput(session, "g_state", selected = gs)
    }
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
  output$eway_ct <- renderText(paste0(eway_m()$lab, " over time", if (!isTRUE(eway_m()$share)) " (state vs India overall)" else ""))

  st_series <- reactive({
    if (nrow(eway_d) == 0) return(tibble())
    st <- eway_d |> filter(state == eway_sel(), in_period(date)) |> arrange(date)
    st$v <- eway_mv(st, input$eway_met) * eway_m()$sc
    st
  })
  output$eway_trend_st <- renderPlotly({
    mm <- eway_m(); st <- st_series()
    validate(need(nrow(st) > 0, "No data for this state in the selected period."))
    cd <- as.Date(paste("01", input$eway_t), "%d %b %Y")
    p <- plot_ly(x = ~date) |> add_lines(data = st, y = ~v, name = eway_title_case(eway_sel()), line = list(color = "#0f766e", width = 2.5))
    if (!isTRUE(mm$share)) {
      nn <- eway_nat_p(); nn$v <- eway_mv(nn, input$eway_met) * mm$sc
      p <- p |> add_lines(data = nn, y = ~v, name = "India", line = list(color = "#667085", dash = "dash", width = 2))
    }
    sel_line <- list(list(type = "line", xref = "x", yref = "paper", x0 = as.character(cd), x1 = as.character(cd), y0 = 0, y1 = 1,
                          line = list(dash = "dot", color = "#999", width = 2)))
    p |> layout(hovermode = "x unified", yaxis = list(title = mm$unit, rangemode = "tozero"), xaxis = list(title = ""), legend = list(orientation = "h", y = -0.2)) |>
      with_policy(st$date, shapes = c(covid_shapes, sel_line)) |> cfg()
  })
  reg_dl("dl_tr_st", function() st_series() %>% transmute(state, month = date, measure = eway_m()$lab, value = v),
         list(title = function() paste(eway_m()$lab, "-", eway_title_case(eway_sel())), unit = function() eway_m()$unit, source = tr_src, asof = tr_asof))

  output$eway_ct3 <- renderText("Growth in local-trade share (first month = 100): above 100 means the state is gaining ground vs India")
  idx_series <- reactive({
    if (nrow(eway_d) == 0) return(tibble())
    st <- eway_d |> filter(state == eway_sel(), in_period(date)) |> arrange(date)
    st$v <- eway_mv(st, "sh0")
    b <- st$v[which(!is.na(st$v))[1]]; st$ix <- st$v / b * 100
    st
  })
  output$eway_index_st <- renderPlotly({
    st <- idx_series()
    validate(need(nrow(st) > 0, "No data."))
    plot_ly(st, x = ~date, y = ~ix, type = "scatter", mode = "lines", line = list(color = "#2563eb"), name = "Index") |>
      layout(yaxis = list(title = "Index (first month = 100)"), xaxis = list(title = ""), hovermode = "x unified") |>
      with_policy(st$date, shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = 100, y1 = 100, line = list(color = "#94A3B8", width = 1)))) |> cfg()
  })
  reg_dl("dl_tr_idx", function() idx_series() %>% transmute(state, month = date, local_share_of_india = v, index_first_month_100 = round(ix, 2)),
         list(title = function() paste("Local-trade share index -", eway_title_case(eway_sel())), unit = "Index (first month = 100)", source = tr_src, asof = tr_asof))

  # ===================== DASHBOARD 4: Compliance ==========================
  comp_state <- gstrExplorerServer("gstrx", gst_list, g_state, g_period, reg_dl)
  observeEvent(comp_state(), {
    st <- comp_state()
    gs <- if (st == "All India") "All India" else match_state(st, GLOBAL_STATES)
    if (length(gs) && !is.na(gs) && !identical(gs, isolate(input$g_state))) updateSelectInput(session, "g_state", selected = gs)
  }, ignoreInit = TRUE)

  # ===================== DASHBOARD 5: State profiles ==========================
  output$gsdp_mismatch_warning <- renderUI({
    if (!GSDP_MISMATCH) return(NULL)
    div(class = "caveat", icon("triangle-exclamation"), " ", tags$b("Data alert: "),
        sprintf("GST collections are for %s but the GSDP file in hand is for %s. Because GSDP has grown since, the GST-to-GSDP ratio below is overstated and should be read as indicative only. Load a current MoSPI GSDP series in data/state_gsdp.csv (with a Year column) to clear this warning.",
                GST_COLL_YEAR, STATE_GSDP_YEAR))
  })

  observeEvent(g_state(), {
    if (g_state() == "All India") return()
    st <- match_state(g_state(), df5$State)
    if (length(st) && !is.na(st) && !identical(st, isolate(input$d5_state))) updateSelectInput(session, "d5_state", selected = st)
  })
  observeEvent(input$d5_state, {
    gs <- match_state(input$d5_state, GLOBAL_STATES)
    if (length(gs) && !is.na(gs) && !identical(gs, isolate(input$g_state)) && isolate(input$main_menu) == "dash5")
      updateSelectInput(session, "g_state", selected = gs)
  }, ignoreInit = TRUE)

  d5_sel_row <- reactive(df5[df5$State == input$d5_state, ])
  output$d5_unit <- renderText(switch(input$d5_metric, pct = "% of GSDP", total = "Rs crore", igst = "% of state GST", perfiler = "Rs lakh per GSTR-3B filer"))

  output$d5_vb_nat <- renderValueBox(valueBox(if (is.na(NAT5)) "n/a" else sprintf("%.2f%%", NAT5), "GST as % of GSDP, India average", icon = icon("scale-balanced"), color = "blue"))
  output$d5_vb_hi <- renderValueBox({
    if (nrow(df5) == 0) return(valueBox("N/A", "Highest:", icon = icon("arrow-up"), color = "red"))
    r <- df5[which.max(df5$GST_pct), ]
    valueBox(sprintf("%.2f%%", r$GST_pct), paste("Highest:", r$State), icon = icon("arrow-up"), color = "red")
  })
  output$d5_vb_lo <- renderValueBox({
    if (nrow(df5) == 0) return(valueBox("N/A", "Lowest:", icon = icon("arrow-down"), color = "green"))
    r <- df5[which.min(df5$GST_pct), ]
    valueBox(sprintf("%.2f%%", r$GST_pct), paste("Lowest:", r$State), icon = icon("arrow-down"), color = "green")
  })
  output$d5_vb_cnt <- renderValueBox(valueBox(sprintf("%d of %d", sum(df5$GST_pct > NAT5, na.rm = TRUE), nrow(df5)), "states above the India average", icon = icon("flag"), color = "yellow"))

  d5_fill <- function(metric) {
    m <- METRICS5[[metric]]
    vals <- india_map5[[m$col]]
    idx <- as.integer(cut(vals, breaks = m$br, include.lowest = TRUE, labels = FALSE))
    fill <- m$cols[idx]; fill[is.na(fill)] <- "#bdbdbd"
    fill
  }
  d5_pop <- function() {
    ifelse(is.na(india_map5$GST_pct),
           sprintf("<b>%s</b><br>No GSDP in data file", india_map5$Label),
           sprintf("<b>%s</b><br>GST as %% of GSDP: %.2f%%<br>GST collected: %s<br>GSDP: %s<br>From inter-state trade (IGST): %.0f%%<br>GST per GSTR-3B filer: %s",
                   india_map5$Label, india_map5$GST_pct, fmt_cr5(india_map5$TOTAL), fmt_cr5(india_map5$GSDP_Cr), india_map5$IGST_share,
                   ifelse(is.na(india_map5$Rev_per_filer), "n/a", sprintf("Rs %.1f lakh", india_map5$Rev_per_filer))))
  }
  d5_add_layer <- function(map, metric) {
    m <- METRICS5[[metric]]
    map %>%
      leaflet::addPolygons(data = india_map5, layerId = ~State, fillColor = d5_fill(metric), fillOpacity = 0.9,
                           color = "#ffffff", weight = 0.8, label = lapply(d5_pop(), htmltools::HTML),
                           labelOptions = leaflet::labelOptions(textsize = "13px", direction = "auto"),
                           highlightOptions = highlightOptions(weight = 2, color = "#F4A024", bringToFront = FALSE)) %>%
      leaflet::addLegend(layerId = "d5_legend", position = "bottomright", title = m$title, opacity = 0.9, colors = m$cols, labels = m$lab)
  }

  output$d5_map <- renderLeaflet({
    req(india_map5); req(nrow(india_map5) > 0)
    leaflet::leaflet(options = leaflet::leafletOptions(minZoom = 3.5, maxZoom = 7, zoomSnap = 0.25, scrollWheelZoom = FALSE, preferCanvas = TRUE)) %>%
      d5_add_layer(isolate(if (is.null(input$d5_metric) || !nzchar(input$d5_metric)) "pct" else input$d5_metric)) %>%
      leaflet::addControl(html = htmltools::tags$div(class = "map-watermark", "© deAsra Foundation & FLAME University"), position = "bottomleft") %>%
      leaflet::fitBounds(68, 7, 98, 36)
  })

  d5_highlight <- function() {
    req(india_map5, input$d5_state)
    sel_geom <- india_map5 %>% filter(State == input$d5_state)
    p <- leafletProxy("d5_map") %>% clearGroup("state_highlight")
    if (nrow(sel_geom) > 0) p %>% addPolygons(data = sel_geom, fill = FALSE, color = "#F4A024", weight = 3.5, opacity = 1,
                                              group = "state_highlight", options = pathOptions(interactive = FALSE))
  }

  observeEvent(input$d5_metric, {
    req(india_map5)
    leafletProxy("d5_map") %>% clearShapes() %>% removeControl("d5_legend") %>% d5_add_layer(input$d5_metric)
    d5_highlight()
  }, ignoreInit = TRUE)
  observeEvent(input$d5_state, d5_highlight(), ignoreInit = FALSE)

  observeEvent(input$d5_map_shape_click, {
    id <- input$d5_map_shape_click$id
    if (!is.null(id) && id %in% df5$State) updateSelectInput(session, "d5_state", selected = id)
  })

  output$d5_spot_text <- renderUI({
    r <- d5_sel_row()
    if (nrow(r) == 0) return(tags$p("State data not found."))
    rk   <- rank(-df5$GST_pct, ties.method = "min")[df5$State == r$State]
    diff <- r$GST_pct - NAT5
    lvl  <- as.character(cut(r$GST_pct, METRICS5$pct$br, labels = c("very low", "low", "medium", "high", "very high"), include.lowest = TRUE))
    colr <- if (diff >= 0) "#d94801" else "#3182bd"
    tagList(
      h4(style = "margin-top:0;", r$State),
      div(class = "big-num", sprintf("%.2f%%", r$GST_pct)),
      div(class = "big-sub", sprintf("of the economic output (GSDP) in %s is collected as GST.", r$State)),
      span(class = "pill", style = paste0("background:", colr),
           sprintf("%.2f pp %s the India average (%.2f%%)", abs(diff), ifelse(diff >= 0, "above", "below"), NAT5)),
      tags$p(class = "note", style = "margin-top:10px;",
             sprintf("Ranks %s of %d states (%s level). GST collected: %s. GSDP: %s. %.0f%% of its GST is IGST.%s",
                     ordinal5(rk), nrow(df5), lvl, fmt_cr5(r$TOTAL), fmt_cr5(r$GSDP_Cr), r$IGST_share,
                     if (!is.na(r$Rev_per_filer)) sprintf(" GST per GSTR-3B filer: Rs %.1f lakh.", r$Rev_per_filer) else "")))
  })

  output$d5_mix_spotlight <- renderPlotly({
    r <- d5_sel_row()
    validate(need(nrow(r) > 0, ""))
    d <- data.frame(Component = factor(c("CGST", "SGST", "IGST"), levels = c("CGST", "SGST", "IGST")), Value = c(r$CGST, r$SGST, r$IGST))
    d$Share <- d$Value / r$TOTAL * 100
    plot_ly(d, y = ~"Revenue", x = ~Share, type = "bar", orientation = "h", color = ~Component, colors = c("#9ecae1", "#3182bd", "#d94801"),
            text = ~sprintf("%.1f%%", Share), textposition = "inside", insidetextfont = list(color = "#FFFFFF", size = 12),
            hovertemplate = "%{data.name}: %{x:.1f}%<extra></extra>") %>%
      layout(barmode = "stack", xaxis = list(title = "", showticklabels = FALSE, showgrid = FALSE, zeroline = FALSE),
             yaxis = list(title = "", showticklabels = FALSE, showgrid = FALSE, zeroline = FALSE),
             legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.5), margin = list(l = 0, r = 0, t = 0, b = 0),
             paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") %>% config(displayModeBar = FALSE)
  })

  output$d5_tree <- renderPlotly({
    d <- df5 %>% arrange(desc(TOTAL))
    validate(need(nrow(d) > 0, "No data."))
    plot_ly(type = "treemap", labels = d$State, parents = rep("", nrow(d)), values = d$TOTAL, customdata = round(d$GST_pct, 2),
            texttemplate = "<b>%{label}</b><br>%{customdata}%",
            hovertemplate = "%{label}<br>GST collected: Rs %{value:,.0f} crore<br>GST as % of GSDP: %{customdata}%<extra></extra>",
            marker = list(colors = d$GST_pct, colorscale = list(c(0, "#ECF0F1"), c(0.5, "#3498DB"), c(1, "#2C3E50")), showscale = TRUE,
                          colorbar = list(title = "GST as %<br>of GSDP"))) %>%
      layout(margin = list(l = 5, r = 5, t = 5, b = 5)) %>% cfg()
  })

  d5_tbl_data <- reactive({
    df5 %>% arrange(desc(GST_pct)) %>%
      transmute(State, `GSDP (Rs crore)` = GSDP_Cr, `GST collected (Rs crore)` = TOTAL,
                `GST as % of GSDP` = round(GST_pct, 2), `IGST share (%)` = round(IGST_share, 1),
                `Avg GSTR-3B filers due` = round(filers), `GST per filer (Rs lakh)` = round(Rev_per_filer, 2),
                `Above India average` = ifelse(GST_pct >= NAT5, "Yes", "No"))
  })
  output$d5_tbl <- renderDT(datatable(d5_tbl_data(), rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE)) %>%
                              formatRound(c("GSDP (Rs crore)", "GST collected (Rs crore)", "Avg GSTR-3B filers due"), 0))
  output$d5_dl_ui <- renderUI(downloadButton("d5_dl", "Download CSV", class = "btn-primary btn-sm"))
  d5_meta <- list(title = "GST as % of GSDP by state", unit = "Rs crore / %", source = "GSTN state collections; MoSPI GSDP; GSTN return filing",
                  asof = paste0("GST ", GST_COLL_YEAR, "; GSDP ", STATE_GSDP_YEAR))
  output$d5_dl <- downloadHandler(filename = function() "gst_as_pct_of_gsdp.csv",
                                  content = function(file) write_with_meta(file, d5_tbl_data(), c(d5_meta, filters = "None")))
  reg_dl("dl_d5_map", d5_tbl_data, d5_meta)
  reg_dl("dl_d5_tbl", d5_tbl_data, d5_meta)
  reg_dl("dl_d5_mix", function() { r <- d5_sel_row(); data.frame(state = r$State, component = c("CGST", "SGST", "IGST"),
                                                                  value_rs_cr = c(r$CGST, r$SGST, r$IGST), share_pct = round(c(r$CGST, r$SGST, r$IGST) / r$TOTAL * 100, 2)) },
         list(title = function() paste("GST composition -", input$d5_state), unit = "Rs crore / %", source = "GSTN state collections", asof = GST_COLL_YEAR))

  # ===================== DASHBOARD 6: Council tracker ==========================
  output$d6_dl_ui <- renderUI(downloadButton("d6_dl_real", "Download headlines (CSV)", class = "btn-primary btn-sm"))
  output$d6_dl_real <- downloadHandler(
    filename = function() paste0("GST_Headlines_", Sys.Date(), ".csv"),
    content = function(file) {
      combined_news <- bind_rows(d6_general_data() %>% mutate(Category = "General"),
                                 d6_council_data() %>% mutate(Category = "Council"),
                                 d6_directives_data() %>% mutate(Category = "Directives"))
      write_with_meta(file, combined_news, list(title = "GST headlines", unit = "n/a", source = "Google News RSS", asof = as.character(Sys.Date()), filters = "None"))
    })

  fetch_gst_rss <- function(query, limit = 10) {
    url <- paste0("https://news.google.com/rss/search?q=", URLencode(query), "&hl=en-IN&gl=IN&ceid=IN:en")
    tryCatch({
      feed <- tidyRSS::tidyfeed(url)
      if (is.null(feed) || nrow(feed) == 0) return(tibble(title = character(), date = as.Date(character()), link = character()))
      feed %>% arrange(desc(item_pub_date)) %>% head(as.numeric(limit)) %>%
        transmute(title = item_title, date = as.Date(item_pub_date), link = item_link)
    }, error = function(e) tibble(title = character(), date = as.Date(character()), link = character()))
  }

  render_news_cards <- function(df, search_filter = "", border_color = "#3498DB") {
    if (nrow(df) == 0) return(div(class = "callout callout-warning", h5("No Live Updates Available"), p("Could not retrieve feed entries. Check your internet connection or try refreshing.")))
    if (!is.null(search_filter) && nzchar(trimws(search_filter))) {
      df <- df %>% filter(str_detect(title, regex(search_filter, ignore_case = TRUE)))
      if (nrow(df) == 0) return(div(class = "text-muted p-3", paste0("No updates matching '", search_filter, "'.")))
    }
    tagList(lapply(seq_len(nrow(df)), function(i) {
      row <- df[i, ]
      parts <- str_split(row$title, " - ")[[1]]
      article_title <- ifelse(length(parts) > 1, paste(head(parts, -1), collapse = " - "), row$title)
      source_name <- ifelse(length(parts) > 1, tail(parts, 1), "Media Desk")
      formatted_date <- if (!is.na(row$date)) format(row$date, "%d %b %Y") else "Recent"
      div(style = paste0("padding:12px 14px;background:#FFFFFF;border:1px solid #E2E8F0;border-left:4px solid ", border_color,
                         ";border-radius:6px;margin-bottom:10px;box-shadow:0 1px 2px rgba(0,0,0,0.03);"),
          div(style = "display:flex;justify-content:space-between;align-items:baseline;margin-bottom:4px;",
              span(class = "badge", style = "background-color:#EEF2F6;color:#475569;font-size:11px;font-weight:600;", source_name),
              span(style = "font-size:11px;color:#94A3B8;", icon("calendar-alt"), " ", formatted_date)),
          div(style = "font-weight:600;color:#1E293B;font-size:13.5px;line-height:1.4;margin-bottom:6px;", article_title),
          tags$a(href = row$link, target = "_blank", style = paste0("font-size:12px;font-weight:600;color:", border_color, ";text-decoration:none;"),
                 "Read Report ", icon("arrow-right", style = "font-size:10px;")))
    }))
  }

  # Only fetch feeds when the Council tracker is open (saves load time on other pages)
  on_d6 <- reactive(identical(input$main_menu, "dash6"))
  d6_general_data    <- reactive({ req(on_d6()); input$d6_refresh; fetch_gst_rss("GST India news update", limit = input$d6_news_limit) })
  d6_council_data    <- reactive({ req(on_d6()); input$d6_refresh; fetch_gst_rss("GST Council meeting decisions India", limit = input$d6_news_limit) })
  d6_directives_data <- reactive({ req(on_d6()); input$d6_refresh; fetch_gst_rss("CBIC GST circular notification advisory", limit = input$d6_news_limit) })
  d6_research_data   <- reactive({ req(on_d6()); input$d6_refresh; fetch_gst_rss("GST revenue tax policy economic research study India", limit = input$d6_news_limit) })

  output$d6_general_feed    <- renderUI(render_news_cards(d6_general_data(), input$d6_search_general, border_color = "#3498DB"))
  output$d6_council_feed    <- renderUI(render_news_cards(d6_council_data(), input$d6_search_council, border_color = "#27AE60"))
  output$d6_directives_feed <- renderUI(render_news_cards(d6_directives_data(), border_color = "#8E44AD"))
  output$d6_research_feed   <- renderUI(render_news_cards(d6_research_data(), border_color = "#E67E22"))

  # ===================== DASHBOARD 8: Minute Reader ==========================
  if (exists("councilTrackerServer")) councilTrackerServer("council", council_data)

  d8_filtered_decisions <- reactive({
    df <- gst_decisions_data
    if (!is.null(input$d8_meeting_filter) && input$d8_meeting_filter != "All") df <- df %>% filter(as.character(meeting) == input$d8_meeting_filter)
    if (!is.null(input$d8_search_keyword) && trimws(input$d8_search_keyword) != "") df <- df %>% filter(grepl(input$d8_search_keyword, text, ignore.case = TRUE, fixed = FALSE))
    df
  })
  output$d8_kpi_meetings <- renderValueBox(valueBox(length(unique(gst_decisions_data$meeting)), "Total Council Meetings", icon = icon("users"), color = "blue"))
  output$d8_kpi_decisions <- renderValueBox(valueBox(nrow(d8_filtered_decisions()), "Decisions Found", icon = icon("gavel"), color = "green"))
  output$d8_kpi_states <- renderValueBox({
    n_states <- if ("speaker" %in% names(gst_states_data)) length(unique(gst_states_data$speaker[gst_states_data$speaker != "Centre / Chair"])) else 0
    valueBox(n_states, "Participating States/UTs", icon = icon("map-marker-alt"), color = "orange")
  })
  output$d8_decisions_tbl <- renderDT(datatable(d8_filtered_decisions(), rownames = FALSE,
                                                options = list(pageLength = 10, scrollX = TRUE, dom = "frtip", autoWidth = TRUE), class = "cell-border stripe hover"))

  d8_heat_df <- reactive({
    h_df <- gst_heatmap_data
    if (nrow(h_df) == 0) return(h_df)
    if (input$d8_meeting_filter != "All") h_df <- h_df %>% filter(as.character(meeting) == input$d8_meeting_filter)
    if (input$d8_category_filter != "All") h_df <- h_df %>% filter(Theme == input$d8_category_filter)
    h_df
  })
  output$d8_heatmap_plot <- renderPlotly({
    h_df <- d8_heat_df()
    validate(need(nrow(h_df) > 0, "No heatmap data loaded."))
    plot_ly(data = h_df, x = ~as.factor(meeting), y = ~Theme, z = ~Mentions, type = "heatmap", colorscale = "Blues",
            hovertemplate = "Theme: %{y}<br>Meeting: %{x}<br>Mentions: %{z}<extra></extra>") %>%
      layout(xaxis = list(title = "Meeting Number", tickangle = -45), yaxis = list(title = ""), margin = list(l = 150, b = 50)) %>% cfg()
  })
  reg_dl("dl_d8_heat", d8_heat_df, list(title = "Council minutes: theme mentions by meeting", unit = "Mentions", source = "GST Council minutes", asof = "M51 (Aug 2023)"))
  output$d8_dl_decisions <- downloadHandler(filename = function() paste0("GST_Council_Decisions_", Sys.Date(), ".csv"),
                                            content = function(file) write_with_meta(file, d8_filtered_decisions(), list(title = "GST Council decisions", unit = "n/a", source = "GST Council minutes", asof = "M51 (Aug 2023)", filters = paste("Meeting:", input$d8_meeting_filter, "; keyword:", input$d8_search_keyword))))

  # ===================== DASHBOARD 7: Literature ==========================
  output$d7_literature_table <- renderDT({
    df <- gst_literature_db %>% mutate(Link = sprintf('<a href="%s" target="_blank" class="btn btn-primary btn-sm">Read <i class="fa fa-external-link-alt"></i></a>', Link))
    datatable(df, escape = FALSE, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE, dom = "frtip", autoWidth = TRUE), class = "cell-border stripe hover")
  })
  output$d7_dl <- downloadHandler(filename = function() "GST_research_literature.csv",
                                  content = function(file) write_with_meta(file, gst_literature_db, list(title = "GST research & literature", unit = "n/a", source = "Curated by deAsra", asof = as.character(Sys.Date()), filters = "None")))

  # ===================== DASHBOARD 9: Data & methods ==========================
  output$d9_dict <- renderDT(datatable(DATA_DICT, options = list(pageLength = 25, scrollX = TRUE), rownames = FALSE, filter = "top"))
  output$d9_sources <- renderDT(datatable(DATA_SOURCES, options = list(pageLength = 10, scrollX = TRUE, dom = "t"), rownames = FALSE))
  output$d9_changelog <- renderDT(datatable(CHANGE_LOG, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE))
  output$d9_dl_dict <- downloadHandler(filename = function() "GST_Insights_Data_Dictionary.csv",
                                       content = function(file) write_with_meta(file, DATA_DICT, list(title = "Data dictionary", unit = "n/a", source = "deAsra / FLAME", asof = APP_VERSION, filters = "None")))

  master_cache <- reactiveVal(NULL)
  get_master <- function() { if (is.null(master_cache())) master_cache(build_master()); master_cache() }
  master_meta <- function(title) list(title = title, unit = "See 'unit' column", source = "See 'source' column", asof = APP_VERSION, filters = "None (full series)")

  output$d9_dl_page <- downloadHandler(
    filename = function() paste0("GST_Insights_", gsub(" ", "_", input$d9_page), "_", Sys.Date(), ".csv"),
    content = function(file) write_with_meta(file, get_master() %>% filter(dataset == input$d9_page), master_meta(paste("GST Insights -", input$d9_page))))
  output$d9_dl_master <- downloadHandler(
    filename = function() paste0("GST_Insights_Master_", Sys.Date(), ".csv"),
    content = function(file) write_with_meta(file, get_master(), master_meta("GST Insights master database")))
  if (HAS_XLSX) {
    output$d9_dl_page_xlsx <- downloadHandler(
      filename = function() paste0("GST_Insights_", gsub(" ", "_", input$d9_page), "_", Sys.Date(), ".xlsx"),
      content = function(file) write_with_meta(file, get_master() %>% filter(dataset == input$d9_page), master_meta(paste("GST Insights -", input$d9_page)), xlsx = TRUE))
    output$d9_dl_master_xlsx <- downloadHandler(
      filename = function() paste0("GST_Insights_Master_", Sys.Date(), ".xlsx"),
      content = function(file) writexl::write_xlsx(list(data = get_master(), dictionary = DATA_DICT, sources = DATA_SOURCES, change_log = CHANGE_LOG,
                                                        about = data.frame(field = c("Citation", "Version", "Downloaded"), value = c(CITATION, APP_VERSION, as.character(Sys.Date())))), file))
  }
}

shinyApp(ui, server)
