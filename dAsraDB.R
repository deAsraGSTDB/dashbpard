# ============================================================
# app.R -GST INSIGHTS: Tracking India’s enterprises through GST data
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

/* ---------- header ---------- */
.main-header .logo{
  background:var(--navy) !important; color:#fff !important;
  font-weight:600; font-size:18px; letter-spacing:.2px;
  border-bottom:3px solid var(--saffron);
}
.main-header .logo img{ margin-right:10px; margin-top:-4px; border-radius:6px; }
.main-header .navbar{
  background:var(--navy) !important; border-bottom:3px solid var(--saffron);
}
.main-header .sidebar-toggle:hover{ background:var(--navy-2) !important; }

/* ---------- sidebar ---------- */
.main-sidebar, .left-side{ background:linear-gradient(180deg,var(--navy) 0%,#0A1D38 100%) !important; }
.sidebar-menu > li > a{
  color:#C9D3E0 !important; padding:13px 18px; font-size:14px;
  border-left:4px solid transparent; transition:all .15s ease;
}
.sidebar-menu > li > a > .fa{ width:22px; color:#8FA3BF; }
.sidebar-menu > li:hover > a{ background:var(--navy-2) !important; color:#fff !important; }
.sidebar-menu > li.active > a{
  background:var(--navy-2) !important; color:#fff !important;
  border-left-color:var(--saffron);
}
.sidebar-menu > li.active > a > .fa{ color:var(--saffron); }

/* ---------- hero ---------- */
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
.hero .eyebrow{
  letter-spacing:1px; font-size:12px;
  color:var(--saffron); font-weight:600; margin-bottom:10px;
}
.hero h1{
  font-family:'Merriweather',Georgia,serif; font-weight:700;
  font-size:34px; line-height:1.25; margin:0 0 12px;
}
.hero p{ max-width:760px; font-size:15.5px; line-height:1.6; color:#D5DFEC; margin:0; }
.hero .chips{ margin-top:20px; }
.hero .chip{
  display:inline-block; padding:5px 12px; margin:0 8px 8px 0; font-size:12.5px;
  border:1px solid rgba(255,255,255,.35); border-radius:999px; color:#EAF0F8;
}

/* ---------- section title ---------- */
.section-title{
  font-size:13px; font-weight:700; letter-spacing:1.5px; text-transform:uppercase;
  color:var(--muted); margin:6px 0 14px;
}

/* ---------- home KPIs ---------- */
.kpi-grid { display:grid; grid-template-columns:repeat(5, 1fr); gap:15px; margin-bottom:25px; }
.home-kpi-link { text-decoration:none !important; color:inherit; display:block; }
.home-kpi-link .dcard { padding:18px 10px; text-align:center; border-top-width:4px; align-items:center; }
.home-kpi-link:hover .dcard { transform:translateY(-4px); box-shadow:0 12px 20px rgba(0,0,0,0.1); }
@media (max-width: 1200px) { .kpi-grid { grid-template-columns:repeat(3, 1fr); } }
@media (max-width: 768px) { .kpi-grid { grid-template-columns:repeat(2, 1fr); } }
@media (max-width: 480px) { .kpi-grid { grid-template-columns:1fr; } }

/* ---------- dashboard cards ---------- */
.card-grid{ display:grid; grid-template-columns:repeat(auto-fill,minmax(340px,1fr)); gap:20px; }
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
  background:color-mix(in srgb, var(--accent,var(--teal)) 12%, white);
  margin-bottom:14px;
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

/* ---------- lead finding template ---------- */
.lead-finding {
  background: #F0F9FA;
  border-left: 4px solid var(--teal);
  padding: 14px 18px;
  margin-bottom: 20px;
  border-radius: 4px;
  font-size: 15px;
  font-weight: 600;
  color: var(--navy);
  display: flex;
  align-items: center;
  box-shadow: 0 1px 2px rgba(0,0,0,0.05);
}
.lead-finding::before {
  content: '\f0eb';
  font-family: 'Font Awesome 5 Free';
  font-weight: 900;
  margin-right: 12px;
  color: var(--saffron);
  font-size: 18px;
}

/* ---------- footer ---------- */
.gst-footer{
  margin:30px 0 8px; padding-top:16px; border-top:1px solid var(--line);
  font-size:12.5px; color:var(--muted); display:flex; justify-content:space-between; flex-wrap:wrap; gap:8px;
}
.gst-footer a{ color:var(--teal); font-weight:600; }

/* ---------- landing-page India map ---------- */
.home-map-card{
  background:#fff; border:1px solid var(--line); border-radius:14px;
  padding:20px 22px; margin:0 0 26px;
  box-shadow:0 2px 8px rgba(16,24,40,.05);
}
.home-map-heading{ margin:0 0 5px; color:var(--navy); font-size:21px; font-weight:700; }
.home-map-description{ color:var(--muted); font-size:13.5px; line-height:1.55; margin:0 0 14px; }
.home-map-wrap .leaflet-container{
  background:#f7fafc; border:1px solid #e6edf4; border-radius:10px;
}
.home-map-footer{ display:flex; justify-content:space-between; align-items:center; flex-wrap:wrap; gap:10px; margin-top:12px; }
.home-map-note{ color:var(--muted); font-size:11.5px; line-height:1.45; max-width:720px; }
.map-watermark{
  background:rgba(255,255,255,.9); border:1px solid rgba(203,213,225,.9);
  border-radius:4px; padding:4px 7px; color:#334155; font-size:10px;
  font-weight:600; box-shadow:0 1px 4px rgba(15,23,42,.10); white-space:nowrap;
}
@media (max-width: 768px){
  .home-map-card{ padding:14px; }
  .home-map-heading{ font-size:18px; }
  .home-map-footer{ align-items:flex-start; }
}

/* ---------- Leaflet Legend Fixes ---------- */
.info.legend.leaflet-control {
  min-width: 140px !important;
  padding: 12px 16px !important;
  background: rgba(255, 255, 255, 0.95) !important;
  border-radius: 8px !important;
}


/* ---------- cumulative stats grid ---------- */
.cumul-wrapper {
  background: #ffffff; border: 1px solid var(--line); border-radius: 12px;
  padding: 30px; margin-bottom: 25px; box-shadow: 0 1px 3px rgba(16,24,40,.06);
}
.cumul-grid {
  display: grid; grid-template-columns: repeat(4, 1fr); gap: 30px 20px; text-align: center;
}
.cumul-item { display: flex; flex-direction: column; align-items: center; }
.cumul-icon {
  width: 72px; height: 72px; border-radius: 50%; display: flex; align-items: center;
  justify-content: center; font-size: 32px; margin-bottom: 12px;
}
.cumul-val { font-size: 19px; font-weight: 700; color: #111827; margin-bottom: 6px; }
.cumul-lbl { font-size: 14px; color: #475569; line-height: 1.3; font-weight: 500; }
.cumul-star { color: #D32F2F; font-weight: 700; margin-left: 2px;}
.cumul-footer { margin-top: 25px; font-size: 14px; color: #111827; font-weight: 500; }

@media (max-width: 992px) { .cumul-grid { grid-template-columns: repeat(2, 1fr); } }
@media (max-width: 480px) { .cumul-grid { grid-template-columns: 1fr; } }

/* ---------- chart caption & export toolbar ---------- */
.chart-caption-box {
  background-color: #F8FAFC;
  border: 1px solid #E2E8F0;
  border-top: none;
  padding: 10px 14px;
  font-size: 12.5px;
  color: #475569;
  border-bottom-left-radius: 6px;
  border-bottom-right-radius: 6px;
  margin-top: 4px;
  margin-bottom: 15px;
  z-index: 10;
  position: relative;
}
.chart-caption-footer {
  display: flex;
  justify-content: space-between;
  align-items: center;
  flex-wrap: wrap;
  gap: 8px;
  margin-top: 6px;
}
.chart-export-bar {
  display: inline-flex;
  align-items: center;
  gap: 6px;
  flex-shrink: 0;
}
.chart-export-bar .btn {
  font-size: 11.5px;
  padding: 3px 9px;
  border-radius: 5px;
  font-weight: 600;
}
.page-export-bar {
  display: flex;
  justify-content: flex-end;
  align-items: center;
  gap: 8px;
  flex-wrap: wrap;
  margin-top: 14px;
}
a.shiny-download-link.btn-primary,
.btn-primary {
  background-color: #1D4ED8 !important;
  border-color: #1D4ED8 !important;
  color: #FFFFFF !important;
  font-weight: 600;
}
a.shiny-download-link.btn-primary:hover,
.btn-primary:hover {
  background-color: #1E40AF !important;
  border-color: #1E40AF !important;
  color: #FFFFFF !important;
}
a.shiny-download-link.btn-success,
.btn-success {
  color: #FFFFFF !important;
  font-weight: 600;
}
a.shiny-download-link i + i {
  display: none;
}
"

GST_CITATION <- function(source_note = "GSTN / MoSPI") {
  paste0("deAsra Foundation & FLAME University (2026). GST INSIGHTS: Tracking India's Enterprises through GST Data (",
         source_note, "), accessed ", Sys.Date(), ".")
}

ASUSE_CITATION <- paste0("deAsra Foundation & FLAME University (2026). GST Insights (MoSPI ASUSE 2025 unit-level data), downloaded ", Sys.Date(), ".")

write_csv_with_meta <- function(file, df, title, unit,
                                source = "GST Statistics (gst.gov.in)",
                                asof = format(Sys.Date(), "%Y-%m-%d"),
                                page = NULL, filters = NULL,
                                citation = NULL) {
  cit <- if (is.null(citation) || !nzchar(citation)) GST_CITATION(source) else citation
  hdr <- c(
    paste("# Title:", title),
    if (!is.null(page) && nzchar(page)) paste("# Dashboard Page:", page) else NULL,
    paste("# Unit:", unit),
    paste("# As of:", asof),
    paste("# Source:", source),
    if (!is.null(filters) && nzchar(filters)) paste("# Filters / Selection:", filters) else NULL,
    paste("# Citation:", cit),
    paste("# Generated On:", format(Sys.Date(), "%Y-%m-%d"))
  )
  writeLines(hdr, file, useBytes = FALSE)
  if (is.null(df) || nrow(df) == 0) {
    if (!is.null(df) && ncol(df) > 0) {
      writeLines(paste(names(df), collapse = ","), con = file(file, open = "a"))
    }
    return(invisible(NULL))
  }
  suppressWarnings(
    utils::write.table(
      as.data.frame(df), file,
      append = TRUE, sep = ",",
      qmethod = "double",
      row.names = FALSE, col.names = TRUE, na = ""
    )
  )
}

crc32_file_c <- function(path) {
  gz <- tempfile(fileext = ".gz")
  on.exit(unlink(gz), add = TRUE)
  dat <- readBin(path, "raw", n = file.info(path)$size)
  con_gz <- gzfile(gz, "wb")
  writeBin(dat, con_gz)
  close(con_gz)
  gz_raw <- readBin(gz, "raw", n = file.info(gz)$size)
  gz_raw[(length(gz_raw) - 7L):(length(gz_raw) - 4L)]
}

write_store_zip <- function(zipfile, files) {
  files <- files[file.exists(files)]
  if (requireNamespace("zip", quietly = TRUE)) {
    ok <- tryCatch({ zip::zipr(zipfile, files); file.exists(zipfile) }, error = function(e) FALSE)
    if (ok) return(invisible(zipfile))
  }
  if (nzchar(Sys.which("zip"))) {
    ok <- tryCatch({ suppressWarnings(utils::zip(zipfile, files, flags = "-j -q")); file.exists(zipfile) }, error = function(e) FALSE)
    if (ok) return(invisible(zipfile))
  }
  con <- file(zipfile, "wb")
  on.exit(close(con), add = TRUE)
  w16 <- function(x) writeBin(as.integer(x), con, size = 2L, endian = "little")
  w32 <- function(x) writeBin(as.integer(x), con, size = 4L, endian = "little")
  cd_entries <- list()
  offset <- 0L
  for (fp in files) {
    nm <- charToRaw(basename(fp))
    dat <- readBin(fp, "raw", n = file.info(fp)$size)
    crc_raw <- crc32_file_c(fp)
    sz <- length(dat)
    w32(0x04034b50L); w16(20L); w16(0L); w16(0L); w16(0L); w16(0L)
    writeBin(crc_raw, con)
    w32(sz); w32(sz); w16(length(nm)); w16(0L)
    writeBin(nm, con)
    writeBin(dat, con)
    cd_entries[[length(cd_entries) + 1L]] <- list(nm = nm, crc = crc_raw, sz = sz, off = offset)
    offset <- offset + 30L + length(nm) + sz
  }
  cd_start <- offset
  cd_size <- 0L
  for (e in cd_entries) {
    w32(0x02014b50L); w16(20L); w16(20L); w16(0L); w16(0L); w16(0L); w16(0L)
    writeBin(e$crc, con)
    w32(e$sz); w32(e$sz); w16(length(e$nm)); w16(0L); w16(0L); w16(0L); w16(0L); w32(0L); w32(e$off)
    writeBin(e$nm, con)
    cd_size <- cd_size + 46L + length(e$nm)
  }
  w32(0x06054b50L); w16(0L); w16(0L); w16(length(cd_entries)); w16(length(cd_entries))
  w32(cd_size); w32(cd_start); w16(0L)
  invisible(zipfile)
}

dash_card <- function(id, title, desc, icon_name, accent, tag = NULL, btn = "Open section") {
  div(class = "dcard", style = paste0("--accent:", accent, ";"),
      if (!is.null(tag)) span(class = "tag", tag),
      div(class = "icon-wrap", icon(icon_name)),
      h3(title),
      p(desc),
      actionButton(id, tagList(btn, icon("arrow-right")), class = "dcard-btn")
  )
}

chart_caption <- function(finding, unit, asof = NULL,
                          source = HTML("<a href='https://www.gst.gov.in/download/gststatistics' target='_blank' style='color: #3498DB; text-decoration: none;'>GST Statistics</a>, MoSPI, and State Economic Surveys"),
                          plot_id = NULL, chart_title = NULL, csv_id = NULL, png_id = NULL,
                          citation = "deAsra Foundation & FLAME University (2026). GST INSIGHTS.") {
  export_btns <- if (!is.null(csv_id) || !is.null(png_id) || !is.null(plot_id)) {
    div(class = "chart-export-bar",
        if (!is.null(csv_id)) {
          downloadButton(csv_id, tagList(icon("file-csv"), " Chart CSV"), class = "btn btn-default btn-xs")
        },
        if (!is.null(png_id)) {
          downloadButton(png_id, tagList(icon("image"), " Map PNG"), class = "btn btn-default btn-xs")
        } else if (!is.null(plot_id)) {
          tags$button(
            type = "button",
            class = "btn btn-default btn-xs chart-png-btn",
            `data-target-plot` = plot_id,
            tagList(icon("image"), " Chart PNG")
          )
        }
    )
  } else NULL

  div(class = "chart-caption-box",
      `data-target-plot` = plot_id,
      `data-chart-title` = chart_title,
      `data-citation` = citation,
      div(style = "margin-bottom: 6px;",
          tags$strong(style = "color: #0F8B8D;", "Finding: "),
          span(class = "meta-finding-text", finding)),
      div(class = "chart-caption-footer",
          div(style = "font-size: 11.5px; color: #64748B; flex: 1 1 320px;",
              tags$strong("Unit: "), span(class = "meta-unit-text", unit),
              if (!is.null(asof)) span(class = "meta-asof-text", style = "display:none;", asof),
              tags$span(" | ", style = "color: #CBD5E1; margin: 0 4px;"),
              tags$strong("Data Source: "), span(class = "meta-source-text", source)
          ),
          export_btns
      )
  )
}

plotly_watermark_js <- '
(function () {
  function cleanText(s) {
    return (s || "").replace(/\\s+/g, " ").trim();
  }

  function wrapLines(ctx, text, maxW) {
    text = cleanText(text);
    if (!text) return [];
    var words = text.split(" ");
    var lines = [];
    var cur = "";
    for (var i = 0; i < words.length; i++) {
      var test = cur ? (cur + " " + words[i]) : words[i];
      if (ctx.measureText(test).width > maxW && cur) {
        lines.push(cur);
        cur = words[i];
      } else {
        cur = test;
      }
    }
    if (cur) lines.push(cur);
    return lines;
  }

  function findCaptionMeta(plotEl) {
    var id = plotEl && plotEl.id ? plotEl.id : "";
    var cap = null;
    if (id) {
      cap = document.querySelector(".chart-caption-box[data-target-plot=\\"" + id + "\\"]");
    }
    if (!cap && plotEl && plotEl.parentElement) {
      var sib = plotEl.nextElementSibling;
      while (sib) {
        if (sib.classList && sib.classList.contains("chart-caption-box")) { cap = sib; break; }
        sib = sib.nextElementSibling;
      }
      if (!cap) cap = plotEl.parentElement.querySelector(".chart-caption-box");
    }
    var title = cap ? cleanText(cap.getAttribute("data-chart-title")) : "";
    if (!title && plotEl && plotEl.layout && plotEl.layout.title && plotEl.layout.title.text) {
      title = cleanText(plotEl.layout.title.text.replace(/<[^>]*>/g, ""));
    }
    if (!title && plotEl) {
      var container = plotEl.closest(".box, .chart-container, .tab-pane, .col-sm-6, .col-sm-12");
      if (container) {
        var hdr = container.querySelector(".box-title, .chart-title, h4, h3");
        if (hdr) title = cleanText(hdr.innerText);
      }
    }
    if (!title) title = "GST INSIGHTS Chart";

    var finding = cap && cap.querySelector(".meta-finding-text") ? cleanText(cap.querySelector(".meta-finding-text").innerText) : "";
    var unit    = cap && cap.querySelector(".meta-unit-text")    ? cleanText(cap.querySelector(".meta-unit-text").innerText)    : "";
    var asof    = cap && cap.querySelector(".meta-asof-text")    ? cleanText(cap.querySelector(".meta-asof-text").textContent) : "";
    var source  = cap && cap.querySelector(".meta-source-text")  ? cleanText(cap.querySelector(".meta-source-text").innerText)  : "GST Statistics & MoSPI";
    var cit     = cap ? (cleanText(cap.getAttribute("data-citation")) || "deAsra Foundation & FLAME University (2026). GST INSIGHTS.") : "deAsra Foundation & FLAME University (2026). GST INSIGHTS.";
    return { title: title, finding: finding, unit: unit, asof: asof, source: source, citation: cit };
  }

  function composeAndDownload(plotEl, dataUrl) {
    var meta = findCaptionMeta(plotEl);
    var img = new Image();
    img.onload = function () {
      var imgW = img.naturalWidth || img.width || 1400;
      var imgH = img.naturalHeight || img.height || 800;
      var k = Math.max(1.5, imgW / 900);
      var padX = Math.round(28 * k);
      var maxTextW = imgW - padX * 2;

      var probe = document.createElement("canvas").getContext("2d");
      probe.font = "700 " + Math.round(18 * k) + "px Inter, Arial, sans-serif";
      var titleLines = wrapLines(probe, meta.title, maxTextW);
      probe.font = "400 " + Math.round(12 * k) + "px Inter, Arial, sans-serif";
      var findingLines = meta.finding ? wrapLines(probe, "Finding: " + meta.finding, maxTextW) : [];

      var metaParts = [];
      if (meta.unit) metaParts.push("Unit: " + meta.unit);
      if (meta.asof) metaParts.push("As of: " + meta.asof);
      if (meta.source) metaParts.push("Source: " + meta.source);
      var metaStr = metaParts.join("  |  ");
      var todayStr = new Date().toISOString().slice(0, 10);
      var citStr = "Citation: " + meta.citation + " Downloaded " + todayStr + ".";

      probe.font = "500 " + Math.round(10.5 * k) + "px Inter, Arial, sans-serif";
      var metaLines = metaStr ? wrapLines(probe, metaStr, maxTextW) : [];
      var citLines  = wrapLines(probe, citStr, maxTextW);

      var eyebrowH = Math.round(22 * k);
      var titleLH  = Math.round(24 * k);
      var findLH   = Math.round(17 * k);
      var footLH   = Math.round(15 * k);

      var headerH = Math.round(18 * k) + eyebrowH + (titleLines.length * titleLH) + (findingLines.length ? (Math.round(4 * k) + findingLines.length * findLH) : 0) + Math.round(14 * k);
      var footerH = Math.round(14 * k) + (metaLines.length * footLH) + (citLines.length * footLH) + Math.round(24 * k);

      var canvas = document.createElement("canvas");
      canvas.width = imgW;
      canvas.height = headerH + imgH + footerH;
      var ctx = canvas.getContext("2d");

      // Solid white background
      ctx.fillStyle = "#FFFFFF";
      ctx.fillRect(0, 0, canvas.width, canvas.height);

      // Header band
      ctx.fillStyle = "#F8FAFC";
      ctx.fillRect(0, 0, canvas.width, headerH);
      ctx.fillStyle = "#0F8B8D";
      ctx.fillRect(0, 0, Math.round(6 * k), headerH);
      ctx.strokeStyle = "#E2E8F0";
      ctx.lineWidth = Math.max(1, Math.round(1 * k));
      ctx.beginPath(); ctx.moveTo(0, headerH); ctx.lineTo(canvas.width, headerH); ctx.stroke();

      var y = Math.round(18 * k);
      ctx.fillStyle = "#0F8B8D";
      ctx.font = "700 " + Math.round(10.5 * k) + "px Inter, Arial, sans-serif";
      ctx.textBaseline = "top";
      ctx.fillText("GST INSIGHTS  |  deAsra Foundation & FLAME University", padX, y);
      y += eyebrowH;

      ctx.fillStyle = "#0B2545";
      ctx.font = "700 " + Math.round(18 * k) + "px Inter, Arial, sans-serif";
      for (var t = 0; t < titleLines.length; t++) {
        ctx.fillText(titleLines[t], padX, y);
        y += titleLH;
      }

      if (findingLines.length) {
        y += Math.round(4 * k);
        ctx.fillStyle = "#475569";
        ctx.font = "400 " + Math.round(12 * k) + "px Inter, Arial, sans-serif";
        for (var f = 0; f < findingLines.length; f++) {
          ctx.fillText(findingLines[f], padX, y);
          y += findLH;
        }
      }

      // Chart image
      ctx.drawImage(img, 0, headerH, imgW, imgH);

      // Footer band
      var fy = headerH + imgH;
      ctx.fillStyle = "#F8FAFC";
      ctx.fillRect(0, fy, canvas.width, footerH);
      ctx.strokeStyle = "#CBD5E1";
      ctx.beginPath(); ctx.moveTo(0, fy); ctx.lineTo(canvas.width, fy); ctx.stroke();

      var curY = fy + Math.round(12 * k);
      ctx.fillStyle = "#334155";
      ctx.font = "500 " + Math.round(10.5 * k) + "px Inter, Arial, sans-serif";
      for (var m = 0; m < metaLines.length; m++) {
        ctx.fillText(metaLines[m], padX, curY);
        curY += footLH;
      }
      ctx.fillStyle = "#64748B";
      for (var c = 0; c < citLines.length; c++) {
        ctx.fillText(citLines[c], padX, curY);
        curY += footLH;
      }

      ctx.fillStyle = "#0B2545";
      ctx.font = "600 " + Math.round(10 * k) + "px Inter, Arial, sans-serif";
      var copyLabel = "© deAsra Foundation & FLAME University";
      var copyW = ctx.measureText(copyLabel).width;
      ctx.fillText(copyLabel, canvas.width - padX - copyW, canvas.height - Math.round(18 * k));

      var a = document.createElement("a");
      var safeName = (plotEl && plotEl.id ? plotEl.id : "chart").replace(/[^a-z0-9_-]+/gi, "_");
      a.download = "GST_INSIGHTS_" + safeName + "_" + todayStr + ".png";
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

  function exportPlotElement(plotEl) {
    if (!plotEl) return;
    if (plotEl.classList && plotEl.classList.contains("js-plotly-plot") && window.Plotly && window.Plotly.toImage) {
      window.Plotly.toImage(plotEl, {
        format: "png",
        width: Math.max(960, plotEl.clientWidth || 1200),
        height: Math.max(420, plotEl.clientHeight || 650),
        scale: 2
      }).then(function (dataUrl) {
        composeAndDownload(plotEl, dataUrl);
      }).catch(function () {
        window.alert("The branded PNG could not be created. Please try downloading the image again.");
      });
      return;
    }
    var svg = plotEl.tagName && plotEl.tagName.toLowerCase() === "svg" ? plotEl : plotEl.querySelector("svg");
    if (svg) {
      var clone = svg.cloneNode(true);
      clone.setAttribute("xmlns", "http://www.w3.org/2000/svg");
      var rect = svg.getBoundingClientRect();
      var w = Math.max(1000, Math.round((rect.width || 800) * 2));
      var h = Math.max(700, Math.round((rect.height || 600) * 2));
      clone.setAttribute("width", w);
      clone.setAttribute("height", h);
      var xml = new XMLSerializer().serializeToString(clone);
      var blob = new Blob([xml], { type: "image/svg+xml;charset=utf-8" });
      var url = URL.createObjectURL(blob);
      composeAndDownload(plotEl, url);
      return;
    }
    window.alert("Chart is not ready to export yet.");
  }

  document.addEventListener("click", function (event) {
    var pngBtn = event.target && event.target.closest ? event.target.closest(".chart-png-btn") : null;
    if (pngBtn) {
      event.preventDefault();
      var targetId = pngBtn.getAttribute("data-target-plot");
      var targetEl = targetId ? document.getElementById(targetId) : null;
      if (targetEl) exportPlotElement(targetEl);
      return;
    }
    var button = event.target && event.target.closest ? event.target.closest(".modebar-btn") : null;
    if (!button) return;
    var title = ((button.getAttribute("data-title") || button.getAttribute("title") || "") + "").toLowerCase();
    if (title.indexOf("download plot as a png") === -1 && title.indexOf("download plot as png") === -1) return;
    var gd = button.closest(".js-plotly-plot");
    if (!gd) return;
    event.preventDefault();
    event.stopPropagation();
    event.stopImmediatePropagation();
    exportPlotElement(gd);
  }, true);
})();
'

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
                             choices = c("Filing health" = "fhi", "On-time share" = "ot"),
                             inline = TRUE)),
      column(4, shinyWidgets::sliderTextInput(
        ns("month"), "Month", choices = labels, selected = tail(labels, 1),
        grid = FALSE, width = "100%",
        animate = animationOptions(interval = 500, loop = FALSE,
                                   playButton = HTML("<i class='fa fa-play'></i> Play"),
                                   pauseButton = HTML("<i class='fa fa-pause'></i> Pause"))))
    ),
    tabsetPanel(
      tabPanel("Filing Timeline",
               fluidRow(
                 column(6,
                        girafeOutput(ns("clock"), height = "620px"),
                        chart_caption(
                          "Overall filing compliance remains robust, but on-time discipline consistently trails behind.",
                          "Ratio (0-1) / Percentage (%)",
                          asof = textOutput(ns("clock_asof"), inline = TRUE),
                          source = "GST Statistics (GSTR-1 & GSTR-3B)",
                          plot_id = ns("clock"),
                          chart_title = "GSTR Filing Compliance Fiscal Clock",
                          csv_id = ns("clock_csv")
                        )
                 ),
                 column(6,
                        h4("Where eligible taxpayers ended up", style="margin-top:20px;"),
                        p("Share of eligible taxpayers by outcome. The black line marks the selected month."),
                        plotlyOutput(ns("comp"), height = "450px"),
                        chart_caption(
                          "Visualizes the persistent gap between eligible taxpayers and those who file by the due date.",
                          "Share of Eligible Taxpayers (%)",
                          asof = textOutput(ns("comp_asof"), inline = TRUE),
                          source = "GST Statistics (GSTR-1 & GSTR-3B)",
                          plot_id = ns("comp"),
                          chart_title = "Eligible Taxpayer Filing Outcomes Over Time",
                          csv_id = ns("comp_csv")
                        ),
                        uiOutput(ns("readout")))
               )
      )
    ),
    div(class = "page-export-bar", uiOutput(ns("d4_dl_ui")))
  )
}

gstrExplorerServer <- function(id, d_list) {
  months <- sort(unique(d_list[[1]]$month))
  labels <- format(months, "%b %Y")
  
  moduleServer(id, function(input, output, session) {
    
    output$d4_dl_ui <- renderUI({
      downloadButton(session$ns("d4_dl_real"), tagList(icon("download"), " Download Page Long-Format CSV"), class = "btn-primary btn-sm")
    })

    output$clock_asof <- renderText({
      req(input$month)
      paste(input$form, "-", input$state, "-", input$month)
    })

    output$comp_asof <- renderText({
      req(input$month)
      paste(input$form, "-", input$state, "-", input$month)
    })

    output$clock_csv <- downloadHandler(
      filename = function() { paste0("GSTR_Clock_", gsub("[^A-Za-z0-9]+", "_", input$form), "_", gsub("[^A-Za-z0-9]+", "_", input$state), "_", Sys.Date(), ".csv") },
      content = function(file) {
        s <- dat() %>%
          filter(state == input$state) %>%
          transmute(
            form = input$form,
            state = state,
            month = as.character(month),
            financial_year = paste0("FY ", fy, "-", sprintf("%02d", (fy + 1) %% 100)),
            eligible_taxpayers = elig,
            filed_on_time = ontime,
            total_filed = total,
            metric_code = input$metric,
            metric_name = unname(metric_name[[input$metric]]),
            metric_value = round(v, 4)
          )
        write_csv_with_meta(
          file, s,
          title = paste("GSTR Compliance Fiscal Clock -", input$form, "-", input$state),
          unit = "Ratio (0-1) & Taxpayer Counts",
          source = "GST Statistics (gst.gov.in)",
          asof = input$month,
          page = "Compliance",
          filters = paste0("Dataset=", input$form, "; State=", input$state, "; Measure=", metric_name[[input$metric]])
        )
      }
    )

    output$comp_csv <- downloadHandler(
      filename = function() { paste0("GSTR_Outcomes_", gsub("[^A-Za-z0-9]+", "_", input$form), "_", gsub("[^A-Za-z0-9]+", "_", input$state), "_", Sys.Date(), ".csv") },
      content = function(file) {
        s <- d() %>%
          filter(state == input$state) %>%
          select(month, fy, on_s, late_s, nf_s) %>%
          pivot_longer(c(on_s, late_s, nf_s), names_to = "outcome_code", values_to = "share_ratio") %>%
          mutate(
            form = input$form,
            state = input$state,
            outcome = dplyr::recode(outcome_code, on_s = "Filed on time", late_s = "Filed late", nf_s = "Not filed"),
            share_pct = round(share_ratio * 100, 2)
          ) %>%
          select(form, state, month = month, financial_year = fy, outcome_code, outcome, share_pct)
        write_csv_with_meta(
          file, s,
          title = paste("GSTR Filing Outcomes Share -", input$form, "-", input$state),
          unit = "Percentage (%)",
          source = "GST Statistics (gst.gov.in)",
          asof = input$month,
          page = "Compliance",
          filters = paste0("Dataset=", input$form, "; State=", input$state)
        )
      }
    )
    
    output$d4_dl_real <- downloadHandler(
      filename = function() { paste0("GST_INSIGHTS_Compliance_Page_Long_", Sys.Date(), ".csv") },
      content = function(file) {
        out <- bind_rows(lapply(names(d_list), function(frm) {
          df_f <- d_list[[frm]]
          if (is.null(df_f) || nrow(df_f) == 0) return(tibble())
          df_f %>%
            mutate(
              late_count = pmax(tot_c - on_c, 0, na.rm = TRUE),
              not_filed_count = pmax(elig - tot_c, 0, na.rm = TRUE)
            ) %>%
            select(state, month, fy, elig, ontime, total, late_count, not_filed_count, fhi, ot, late_s, nf_s) %>%
            pivot_longer(
              cols = c(elig, ontime, total, late_count, not_filed_count, fhi, ot, late_s, nf_s),
              names_to = "indicator_code", values_to = "value"
            ) %>%
            mutate(
              dataset = "Compliance",
              sub_section = frm,
              indicator = dplyr::recode(
                indicator_code,
                elig = "Eligible Taxpayers",
                ontime = "Returns Filed On Time",
                total = "Total Returns Filed",
                late_count = "Returns Filed Late",
                not_filed_count = "Returns Not Filed",
                fhi = "Filing Health Index",
                ot = "On-Time Filing Share",
                late_s = "Late Filing Share",
                nf_s = "Non-Filing Share"
              ),
              geography = state,
              breakdown_dimension = "Return Form",
              breakdown_category = frm,
              period = as.character(month),
              unit = ifelse(indicator_code %in% c("fhi", "ot", "late_s", "nf_s"), "Ratio (0-1)", "Count"),
              source = "GST Statistics (gst.gov.in)",
              status = "Final"
            ) %>%
            select(dataset, sub_section, indicator_code, indicator, geography,
                   breakdown_dimension, breakdown_category, period, value, unit, source, status)
        }))
        write_csv_with_meta(
          file, out,
          title = "Compliance Page Long-Format Dataset (GSTR-1 & GSTR-3B)",
          unit = "Count / Ratio (0-1)",
          source = "GST Statistics (gst.gov.in)",
          asof = format(max(months, na.rm = TRUE), "%b %Y"),
          page = "Compliance",
          filters = "All Forms (GSTR-1, GSTR-3B), All States, All Months"
        )
      }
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
      
      pm_lookup <- setNames(policy_markers$event, format(policy_markers$date, "%Y-%m"))
      s <- s %>%
        mutate(
          ym_key = format(month, "%Y-%m"),
          pm_evt = unname(pm_lookup[ym_key]),
          hover_info = paste0(
            format(month, "%b %Y"), "\n",
            metric_name[[input$metric]], ": ",
            ifelse(is.na(v), "No Data", percent(v, accuracy = 0.1)),
            ifelse(!is.na(pm_evt), paste0("\nPolicy milestone: ", pm_evt), "")
          )
        )
      
      cur <- cur %>%
        mutate(
          ym_key = format(month, "%Y-%m"),
          pm_evt = unname(pm_lookup[ym_key]),
          hover_info = paste0(
            format(month, "%b %Y"), "\n",
            metric_name[[input$metric]], ": ",
            ifelse(is.na(v), "No Data", percent(v, accuracy = 0.1)),
            ifelse(!is.na(pm_evt), paste0("\nPolicy milestone: ", pm_evt), "")
          )
        )
      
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
              x0 = as.numeric(m_sel()), x1 = as.numeric(m_sel()),
              y0 = 0, y1 = 1, yref = "paper",
              line = list(color = "#16213A", width = 1.5, dash = "solid")
            )
          )
        ) %>%
        cfg()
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
# Dashboard 1 Extended Small-Business Datasets
# (Composition Taxpayers, Registration Type Mix, Constitution Split, Active Stock)
# -----------------------------
safe_read_csv_df <- function(path) {
  if (!file.exists(path)) return(tibble())
  tryCatch(readr::read_csv(path, show_col_types = FALSE), error = function(e) tibble())
}

reg_type_state_df <- safe_read_csv_df("data/gst_registration_type_state.csv")
comp_trend_df     <- safe_read_csv_df("data/gst_composition_trend.csv") %>%
  mutate(as_on_date = as.Date(as_on_date))
comp_qtr_df       <- safe_read_csv_df("data/gst_composition_quarterly.csv") %>%
  mutate(quarter_end_date = as.Date(quarter_end_date))
constitution_df   <- safe_read_csv_df("data/gst_constitution_split.csv")
active_reg_state_df <- safe_read_csv_df("data/gst_active_registrations_state.csv") %>%
  mutate(as_on_date = as.Date(as_on_date))

active_reg_net_df <- if (nrow(active_reg_state_df) > 0) {
  active_reg_state_df %>%
    select(state, as_on_date, active_taxpayers) %>%
    mutate(col_tag = format(as_on_date, "%Y_%m")) %>%
    select(-as_on_date) %>%
    pivot_wider(names_from = col_tag, values_from = active_taxpayers) %>%
    mutate(
      active_jun23 = if ("2023_06" %in% names(.)) `2023_06` else NA_real_,
      active_jun24 = if ("2024_06" %in% names(.)) `2024_06` else NA_real_,
      active_jun25 = if ("2025_06" %in% names(.)) `2025_06` else NA_real_,
      active_jul26 = if ("2026_07" %in% names(.)) `2026_07` else NA_real_,
      active_aug26 = if ("2026_08" %in% names(.)) `2026_08` else NA_real_,
      net_change_yoy = ifelse(!is.na(active_aug26) & !is.na(active_jun25) & active_jun25 > 0,
                              active_aug26 - active_jun25, NA_real_),
      net_pct_yoy = ifelse(!is.na(active_aug26) & !is.na(active_jun25) & active_jun25 > 0,
                           round((active_aug26 / active_jun25 - 1) * 100, 2), NA_real_),
      net_change_3yr = ifelse(!is.na(active_aug26) & !is.na(active_jun23) & active_jun23 > 0,
                              active_aug26 - active_jun23, NA_real_),
      net_pct_3yr = ifelse(!is.na(active_aug26) & !is.na(active_jun23) & active_jun23 > 0,
                           round((active_aug26 / active_jun23 - 1) * 100, 2), NA_real_)
    )
} else tibble()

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
  short_event = c(
    "Rs 40L Threshold",
    "COVID-19",
    "E-inv >₹500Cr",
    "QRMP Launch",
    "E-inv ₹5Cr",
    "2FA Mandatory",
    "GST 2.0 Rates"
  ),
  stringsAsFactors = FALSE
)

policy_marker_layers <- function(dates, extra_shapes = list(), extra_anns = list(),
                                 compact = FALSE, color = "#D97706", numeric_x = FALSE) {
  dates <- as.Date(dates)
  dates <- dates[!is.na(dates)]
  if (length(dates) == 0) {
    return(list(shapes = extra_shapes, annotations = extra_anns))
  }
  dmin <- min(dates)
  dmax <- max(dates)
  pm <- policy_markers[policy_markers$date >= dmin & policy_markers$date <= dmax, , drop = FALSE]
  if (nrow(pm) == 0) {
    return(list(shapes = extra_shapes, annotations = extra_anns))
  }
  y_levels <- if (compact) rep(c(0.97, 0.72), length.out = nrow(pm)) else rep(c(0.97, 0.80), length.out = nrow(pm))
  fsize <- if (compact) 9 else 10
  lbls <- if (compact) pm$short_event else pm$event
  x_vals <- if (numeric_x) as.numeric(pm$date) else as.character(pm$date)

  pm_shapes <- lapply(seq_len(nrow(pm)), function(i) {
    list(
      type = "line", xref = "x", yref = "paper",
      x0 = x_vals[i], x1 = x_vals[i],
      y0 = 0, y1 = 1,
      line = list(dash = "dot", color = color, width = if (compact) 1.2 else 1.5)
    )
  })
  pm_anns <- lapply(seq_len(nrow(pm)), function(i) {
    list(
      x = x_vals[i], y = y_levels[i],
      xref = "x", yref = "paper", text = lbls[i],
      showarrow = FALSE,
      font = list(size = fsize, color = color),
      textangle = -90, xanchor = "right", yanchor = "top",
      bgcolor = "rgba(255,255,255,0.75)"
    )
  })
  list(
    shapes = c(extra_shapes, pm_shapes),
    annotations = c(extra_anns, pm_anns)
  )
}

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
write_asuse_dl <- function(file, df, title, unit, source = "MoSPI ASUSE 2025 (unit-level, processed)", asof = "Jan-Dec 2025", page = "Enterprise Coverage (ASUSE)", filters = NULL) {
  write_csv_with_meta(
    file = file, df = df, title = title, unit = unit,
    source = source, asof = asof, page = page, filters = filters,
    citation = ASUSE_CITATION
  )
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
# DATA AND METHODS: DICTIONARY, CHANGE LOG, PAGE LONG-FORMAT & MASTER DB
# =========================================================================
STATE_GSDP_YEAR <- "FY 2023-24"

DATA_DICT <- local({
  base_dict <- tibble::tribble(
    ~Dataset, ~Code, ~Indicator, ~Unit, ~Definition, ~Source, ~Periodicity,
    # Small Business
    "Small Business", "taxpayers", "Registered Taxpayers", "Count", "Number of GST-registered taxpayers in the turnover slab", "GST Statistics", "Annual",
    "Small Business", "cash_crores", "Cash Tax Paid", "Rs Crore", "Total cash GST paid by taxpayers in the turnover slab", "GST Statistics", "Annual",
    "Small Business", "avg_invoices", "Average Monthly Invoices per Taxpayer", "Count", "Average number of invoices filed per taxpayer per month in the slab", "GST Statistics", "Annual",
    "Small Business", "total_invoices", "Estimated Annual Invoices", "Lakhs", "Estimated annual invoices across all taxpayers in the slab (avg_invoices * 12 * taxpayers / 1e5)", "GST Statistics (Derived)", "Annual",
    "Small Business", "taxpayer_share", "Share in Total Taxpayers", "Percentage (%)", "Share of the turnover slab in total registered taxpayers for that financial year", "GST Statistics (Derived)", "Annual",
    "Small Business", "tax_share", "Share in Cash Tax Paid", "Percentage (%)", "Share of the turnover slab in total cash tax paid for that financial year", "GST Statistics (Derived)", "Annual",
    "Small Business", "invoice_share", "Share in Total Invoices", "Percentage (%)", "Share of the turnover slab in total estimated annual invoices", "GST Statistics (Derived)", "Annual",
    "Small Business", "tax_per_taxpayer", "Cash Tax per Taxpayer", "Rs '000", "Average annual cash tax paid per taxpayer in thousands of rupees", "GST Statistics (Derived)", "Annual",
    "Small Business", "tax_per_invoice", "Cash Tax per Invoice", "Rs", "Average cash tax paid per invoice in rupees", "GST Statistics (Derived)", "Annual",
    # Small Business: Composition, Registration Type, Constitution & Active Stock
    "Small Business", "composition_taxpayers", "Composition Taxpayers", "Count", "Active taxpayers opted into the GST composition scheme", "GSTN Registration Statistics / 9 Years of GST", "Snapshot / Annual",
    "Small Business", "total_active_taxpayers", "Total Active GST Taxpayers", "Count", "Total active GST taxpayers across registration categories", "GSTN Registration Statistics / 9 Years of GST", "Snapshot / Annual",
    "Small Business", "composition_share_pct", "Composition Taxpayers Share (%)", "Percentage (%)", "Composition taxpayers as a percentage of total active GST taxpayers", "GSTN Registration Statistics (Derived)", "Snapshot / Annual",
    "Small Business", "comp_returns_filed", "Composition Returns Filed", "Count", "Quarterly GSTR-4/CMP-08 returns filed by composition taxpayers", "GSTN 9 Years of GST", "Quarterly",
    "Small Business", "comp_gstins_paying", "Composition GSTINs Making Payment", "Count", "Composition GSTINs filing non-nil returns with tax payment in the quarter", "GSTN 9 Years of GST", "Quarterly",
    "Small Business", "comp_nil_filers", "Composition Nil Filers", "Count", "Composition GSTINs filing nil returns in the quarter", "GSTN 9 Years of GST", "Quarterly",
    "Small Business", "comp_nil_filer_share_pct", "Composition Nil Filers Share (%)", "Percentage (%)", "Share of composition returns filed that reported nil tax liability", "GSTN 9 Years of GST (Derived)", "Quarterly",
    "Small Business", "comp_tax_paid_cr", "Composition Tax Paid in Cash", "Rs Crore", "Quarterly cash tax paid by composition taxpayers", "GSTN 9 Years of GST", "Quarterly",
    "Small Business", "comp_avg_tax_per_gstin", "Average Tax Paid per Composition GSTIN", "Rs", "Average quarterly cash tax paid per non-nil composition GSTIN", "GSTN 9 Years of GST", "Quarterly",
    "Small Business", "normal_taxpayers", "Normal Taxpayers", "Count", "Active regular GST taxpayers as on snapshot date", "GSTN Registration Statistics", "Snapshot",
    "Small Business", "input_service_distributor", "Input Service Distributors (ISD)", "Count", "Active ISD registrations as on snapshot date", "GSTN Registration Statistics", "Snapshot",
    "Small Business", "casual_taxpayers", "Casual Taxpayers", "Count", "Active casual taxable person registrations as on snapshot date", "GSTN Registration Statistics", "Snapshot",
    "Small Business", "tcs_taxpayers", "Tax Collectors at Source (TCS)", "Count", "Active e-commerce TCS registrations as on snapshot date", "GSTN Registration Statistics", "Snapshot",
    "Small Business", "tds_taxpayers", "Tax Deductors at Source (TDS)", "Count", "Active government/public TDS registrations as on snapshot date", "GSTN Registration Statistics", "Snapshot",
    "Small Business", "non_resident_taxpayers", "Non-Resident Taxpayers", "Count", "Active non-resident taxable person registrations as on snapshot date", "GSTN Registration Statistics", "Snapshot",
    "Small Business", "oidar_taxpayers", "OIDAR Service Providers", "Count", "Active Online Information Database Access and Retrieval registrations", "GSTN Registration Statistics", "Snapshot",
    "Small Business", "uin_holders", "UIN Holders", "Count", "Active Unique Identity Number registrations (embassies/UN bodies)", "GSTN Registration Statistics", "Snapshot",
    "Small Business", "active_taxpayers_stock", "Active Taxpayers Stock (Snapshot)", "Count", "State-wise active GST taxpayers at the reporting snapshot date", "GSTN Registration Statistics", "Snapshot",
    "Small Business", "active_taxpayers_net_change_pct", "Active Taxpayer Net Stock Change (%)", "Percentage (%)", "Percentage net change in active taxpayer stock between snapshots (Aug 2026 vs Jun 2025)", "GSTN Registration Statistics (Derived)", "Snapshot Change",
    "Small Business", "const_registered_taxpayers", "Registered Taxpayers by Constitution (Mar 2026)", "Count", "Registered taxpayers (excluding temporary GSTINs) by legal constitution of business", "GSTN Gender Based Analysis (REG-01)", "Snapshot",
    "Small Business", "const_registered_share_pct", "Taxpayer Share by Constitution (%)", "Percentage (%)", "Share of a legal constitution in total registered taxpayers as on 31 Mar 2026", "GSTN Gender Based Analysis (Derived)", "Snapshot",
    "Small Business", "const_female_one_plus_count", "Taxpayers with >=1 Female Member", "Count", "Taxpayers with at least one female natural-person member declared in REG-01", "GSTN Gender Based Analysis (REG-01)", "Snapshot",
    "Small Business", "const_female_one_plus_pct", "Share with >=1 Female Member (%)", "Percentage (%)", "Percentage of registered taxpayers in the constitution with at least one female member", "GSTN Gender Based Analysis (REG-01)", "Snapshot",
    "Small Business", "const_female_all_count", "Taxpayers with All Female Members", "Count", "Taxpayers whose declared natural-person members are all female", "GSTN Gender Based Analysis (REG-01)", "Snapshot",
    "Small Business", "const_female_all_pct", "Share with All Female Members (%)", "Percentage (%)", "Percentage of registered taxpayers in the constitution with all female members", "GSTN Gender Based Analysis (REG-01)", "Snapshot",
    "Small Business", "const_cum_cash_taxpayers", "Cumulative Cash-Paying Taxpayers by Constitution", "Count", "Cumulative count of GST taxpayers paying cash tax up to Mar 2026 (status as on Jun 2026)", "GSTN 9 Years of GST", "Cumulative Snapshot",
    "Small Business", "const_cum_collection_cr", "Cumulative Cash GST Collection by Constitution", "Rs Crore", "Cumulative GST revenue paid through Electronic Cash Ledger up to Mar 2026 (excludes import IGST)", "GSTN 9 Years of GST", "Cumulative Snapshot",
    "Small Business", "const_cum_collection_share_pct", "Share in Cumulative Cash Collection (%)", "Percentage (%)", "Share of the legal constitution in cumulative domestic cash GST collection", "GSTN 9 Years of GST", "Cumulative Snapshot",
    # Revenue Ratios, Shares & Pre-GST
    "Revenue", "r_cgst", "Net / Gross Ratio: CGST", "Percentage (%)", "Net CGST revenue retained after refunds as a % of total gross CGST", "GST Statistics (Derived)", "Monthly",
    "Revenue", "r_sgst", "Net / Gross Ratio: SGST", "Percentage (%)", "Net SGST revenue retained after refunds as a % of total gross SGST", "GST Statistics (Derived)", "Monthly",
    "Revenue", "r_igst", "Net / Gross Ratio: IGST", "Percentage (%)", "Net IGST revenue retained after refunds as a % of total gross IGST", "GST Statistics (Derived)", "Monthly",
    "Revenue", "r_cess", "Net / Gross Ratio: CESS", "Percentage (%)", "Net Compensation Cess retained after refunds as a % of total gross Cess", "GST Statistics (Derived)", "Monthly",
    "Revenue", "r_imp", "Imports Share in Gross Revenue", "Percentage (%)", "Gross IGST + Cess on imports as a % of total gross GST revenue", "GST Statistics (Derived)", "Monthly",
    "Revenue", "r_exp_igst", "Export IGST Refunds / Total IGST Refunds", "Percentage (%)", "IGST refunds on exports as a % of total IGST refunds", "GST Statistics (Derived)", "Monthly",
    "Revenue", "r_exp_tot", "Export IGST Refunds / Total Refunds", "Percentage (%)", "IGST refunds on exports as a % of total GST refunds", "GST Statistics (Derived)", "Monthly",
    "Revenue", "share_net_CGST", "CGST Share in Net Revenue", "Percentage (%)", "Net CGST revenue as a % of Total Net GST Revenue", "GST Statistics (Derived)", "Monthly",
    "Revenue", "share_net_SGST", "SGST Share in Net Revenue", "Percentage (%)", "Net SGST revenue as a % of Total Net GST Revenue", "GST Statistics (Derived)", "Monthly",
    "Revenue", "share_net_IGST", "IGST Share in Net Revenue", "Percentage (%)", "Net IGST revenue as a % of Total Net GST Revenue", "GST Statistics (Derived)", "Monthly",
    "Revenue", "share_net_CESS", "CESS Share in Net Revenue", "Percentage (%)", "Net Cess revenue as a % of Total Net GST Revenue", "GST Statistics (Derived)", "Monthly",
    "Revenue", "pre_gst_revenue", "Pre-GST Subsumed Tax Revenue", "Rs Crore", "State-wise annual revenue from taxes subsumed into GST prior to rollout", "Pre-GST Fiscal Records", "Annual",
    # Trade (E-Way Bills)
    "Trade", "bi", "Local E-Way Bills (Intra-state)", "Count", "Number of e-way bills generated for goods moving within the state", "GST Statistics", "Monthly",
    "Trade", "bo", "Outward E-Way Bills (Inter-state)", "Count", "Number of e-way bills generated for goods sent to other states", "GST Statistics", "Monthly",
    "Trade", "bn", "Inward E-Way Bills (Inter-state)", "Count", "Number of e-way bills for goods received from other states", "GST Statistics", "Monthly",
    "Trade", "vi", "Local Goods Value (Intra-state)", "Rs Crore", "Total declared consignment value of intra-state e-way bills", "GST Statistics", "Monthly",
    "Trade", "vo", "Outward Goods Value (Inter-state)", "Rs Crore", "Total declared consignment value of inter-state outward e-way bills", "GST Statistics", "Monthly",
    "Trade", "vn", "Inward Goods Value (Inter-state)", "Rs Crore", "Total declared consignment value of inter-state inward e-way bills", "GST Statistics", "Monthly",
    "Trade", "si", "Local Suppliers (Intra-state)", "Count", "Count of unique suppliers generating intra-state e-way bills", "GST Statistics", "Monthly",
    "Trade", "so", "Outward Suppliers (Inter-state)", "Count", "Count of unique suppliers generating inter-state outward e-way bills", "GST Statistics", "Monthly",
    "Trade", "sn", "Inward Suppliers (Inter-state)", "Count", "Count of unique suppliers generating inter-state inward e-way bills", "GST Statistics", "Monthly",
    "Trade", "sh0", "Local Trade Share of India", "Percentage (%)", "State's share in national intra-state e-way bills", "GST Statistics (Derived)", "Monthly",
    "Trade", "sh1", "Outward Trade Share of India", "Percentage (%)", "State's share in national inter-state outward e-way bills", "GST Statistics (Derived)", "Monthly",
    "Trade", "sh2", "Inward Trade Share of India", "Percentage (%)", "State's share in national inter-state inward e-way bills", "GST Statistics (Derived)", "Monthly",
    "Trade", "home", "Local vs Cross-State Trade Ratio", "Per 100 bills", "Intra-state e-way bills per 100 cross-state (outward + inward) e-way bills", "GST Statistics (Derived)", "Monthly",
    "Trade", "io", "Inward / Outward Trade Ratio", "Ratio", "Ratio of inter-state inward bills to inter-state outward bills (>1 net buyer, <1 net seller)", "GST Statistics (Derived)", "Monthly",
    "Trade", "v0", "Average Value per Local Bill", "Rs Lakh per bill", "Average declared goods value per intra-state e-way bill", "GST Statistics (Derived)", "Monthly",
    "Trade", "v1", "Average Value per Outward Bill", "Rs Lakh per bill", "Average declared goods value per inter-state outward e-way bill", "GST Statistics (Derived)", "Monthly",
    "Trade", "v2", "Average Value per Inward Bill", "Rs Lakh per bill", "Average declared goods value per inter-state inward e-way bill", "GST Statistics (Derived)", "Monthly",
    # Compliance (GSTR-1 & GSTR-3B)
    "Compliance", "elig", "Eligible Taxpayers", "Count", "Taxpayers eligible to file GSTR-1 or GSTR-3B returns for the tax period", "GST Statistics", "Monthly",
    "Compliance", "ontime", "Returns Filed On Time", "Count", "Eligible taxpayers who filed returns on or before the due date", "GST Statistics", "Monthly",
    "Compliance", "total", "Total Returns Filed", "Count", "Total eligible taxpayers who filed returns (on time + late)", "GST Statistics", "Monthly",
    "Compliance", "late_count", "Returns Filed Late", "Count", "Eligible taxpayers who filed returns after the due date (total - ontime)", "GST Statistics (Derived)", "Monthly",
    "Compliance", "not_filed_count", "Returns Not Filed", "Count", "Eligible taxpayers who had not filed returns (elig - total)", "GST Statistics (Derived)", "Monthly",
    "Compliance", "fhi", "Filing Health Index", "Ratio (0-1)", "Total returns filed divided by eligible taxpayers", "GST Statistics (Derived)", "Monthly",
    "Compliance", "ot", "On-Time Filing Share", "Ratio (0-1)", "Returns filed by due date divided by eligible taxpayers", "GST Statistics (Derived)", "Monthly",
    "Compliance", "late_s", "Late Filing Share", "Ratio (0-1)", "Returns filed after due date divided by eligible taxpayers", "GST Statistics (Derived)", "Monthly",
    "Compliance", "nf_s", "Non-Filing Share", "Ratio (0-1)", "Unfiled returns divided by eligible taxpayers", "GST Statistics (Derived)", "Monthly",
    # State Profiles
    "State Profiles", "GSDP_Cr", "Gross State Domestic Product (GSDP)", "Rs Crore", "State economic output at current prices", "MoSPI / State Economic Surveys", "Annual",
    "State Profiles", "CGST", "State CGST Collection", "Rs Crore", "Central GST collected in the state", "GST Statistics", "Annual",
    "State Profiles", "SGST", "State SGST Collection", "Rs Crore", "State GST collected in the state", "GST Statistics", "Annual",
    "State Profiles", "IGST", "State IGST Collection", "Rs Crore", "Integrated GST collected in the state (inter-state & imports)", "GST Statistics", "Annual",
    "State Profiles", "TOTAL", "Total State GST Collection", "Rs Crore", "Sum of CGST, SGST, and IGST collected in the state", "GST Statistics", "Annual",
    "State Profiles", "GST_pct", "GST as % of GSDP", "Percentage (%)", "Total GST collected divided by state GSDP expressed as a percentage", "GST Statistics & MoSPI", "Annual",
    "State Profiles", "IGST_share", "IGST Share in State GST", "Percentage (%)", "Share of IGST in total state GST collected", "GST Statistics (Derived)", "Annual",
    # Enterprise Coverage (ASUSE)
    "Enterprise Coverage (ASUSE)", "asuse_enterprises_total", "Unincorporated Enterprises (Total)", "Count", "Weighted estimated count of unincorporated non-agricultural enterprises (mlt/100)", "MoSPI ASUSE 2025", "Annual Survey",
    "Enterprise Coverage (ASUSE)", "asuse_registered", "GST-Registered Unincorporated Enterprises", "Count", "Weighted count of unincorporated enterprises registered under the GST Act (Item 234 code 01)", "MoSPI ASUSE 2025", "Annual Survey",
    "Enterprise Coverage (ASUSE)", "asuse_unregistered", "Unregistered Unincorporated Enterprises", "Count", "Weighted count of unincorporated enterprises without GST registration", "MoSPI ASUSE 2025", "Annual Survey",
    "Enterprise Coverage (ASUSE)", "asuse_registered_pct", "Unincorporated GST Coverage (%)", "Percentage (%)", "Share of unincorporated non-agricultural enterprises registered under the GST Act", "MoSPI ASUSE 2025", "Annual Survey",
    "Enterprise Coverage (ASUSE)", "asuse_workers_total", "Total Workers (Unincorporated)", "Workers", "Weighted estimated total workers across unincorporated enterprises", "MoSPI ASUSE 2025", "Annual Survey",
    "Enterprise Coverage (ASUSE)", "asuse_workers_reg", "Workers in GST-Registered Enterprises", "Workers", "Weighted total workers employed in GST-registered unincorporated enterprises", "MoSPI ASUSE 2025", "Annual Survey",
    "Enterprise Coverage (ASUSE)", "asuse_workers_unreg", "Workers in Unregistered Enterprises", "Workers", "Weighted total workers employed in unregistered unincorporated enterprises", "MoSPI ASUSE 2025", "Annual Survey",
    "Enterprise Coverage (ASUSE)", "asuse_gva_cr_total", "Total Annualized GVA", "Rs Crore", "Weighted annualized Gross Value Added of unincorporated enterprises", "MoSPI ASUSE 2025", "Annual Survey",
    "Enterprise Coverage (ASUSE)", "asuse_wpe_reg", "Workers per Enterprise (Registered)", "Workers", "Average workers per GST-registered unincorporated enterprise", "MoSPI ASUSE 2025", "Annual Survey",
    "Enterprise Coverage (ASUSE)", "asuse_wpe_unreg", "Workers per Enterprise (Unregistered)", "Workers", "Average workers per unregistered unincorporated enterprise", "MoSPI ASUSE 2025", "Annual Survey",
    "Enterprise Coverage (ASUSE)", "asuse_gva_pw_reg", "Annual GVA per Worker (Registered)", "Rs per worker per year", "Annualized Gross Value Added per worker in GST-registered unincorporated enterprises", "MoSPI ASUSE 2025", "Annual Survey",
    "Enterprise Coverage (ASUSE)", "asuse_gva_pw_unreg", "Annual GVA per Worker (Unregistered)", "Rs per worker per year", "Annualized Gross Value Added per worker in unregistered unincorporated enterprises", "MoSPI ASUSE 2025", "Annual Survey",
    "Enterprise Coverage (ASUSE)", "asuse_enterprises", "State Unincorporated Enterprises", "Count", "State-level weighted count of unincorporated enterprises (ASUSE 2025)", "MoSPI ASUSE 2025", "Annual Survey",
    "Enterprise Coverage (ASUSE)", "asuse_gst_pct", "State ASUSE GST Coverage (%)", "Percentage (%)", "Share of state unincorporated enterprises registered under GST", "MoSPI ASUSE 2025", "Annual Survey",
    "Enterprise Coverage (ASUSE)", "gst_taxpayers_elig", "Eligible GSTR-3B Taxpayers (Latest)", "Count", "Latest month eligible GSTR-3B taxpayers in the state", "GST Statistics", "Monthly Snapshot",
    "Enterprise Coverage (ASUSE)", "gst_per_1000_ent", "GST Taxpayers per 1,000 Enterprises", "Per 1,000 enterprises", "Eligible GSTR-3B taxpayers per 1,000 unincorporated enterprises in the state", "GSTN & MoSPI ASUSE 2025", "Cross-Section",
    # Council Minutes
    "Council Minutes", "council_total_turns", "Total Speaker Turns in Minutes", "Turns", "Total speaking turns attributed to the state/speaker across GST Council minutes", "GST Council Minutes", "Meeting-wise",
    "Council Minutes", "council_sb_turns", "Small-Business Speaker Turns", "Turns", "Speaking turns referencing small business, MSME, or composition thresholds", "GST Council Minutes", "Meeting-wise",
    "Council Minutes", "council_sb_share_pct", "Small-Business Share of Turns (%)", "Percentage (%)", "Share of a state's Council turns focused on small-business topics", "GST Council Minutes", "Meeting-wise"
  )

  # Dynamically document all Revenue indicators + YoY from loaded CSV
  rev_dict <- if (exists("long") && nrow(long) > 0) {
    inds <- sort(unique(long$indicator))
    bind_rows(
      tibble(
        Dataset = "Revenue",
        Code = inds,
        Indicator = pretty_ind(inds),
        Unit = "Rs Crore",
        Definition = paste0("Monthly national GST collection/refund component: ", pretty_ind(inds)),
        Source = "GST Statistics",
        Periodicity = "Monthly"
      ),
      tibble(
        Dataset = "Revenue",
        Code = paste0(inds, "_yoy"),
        Indicator = paste0(pretty_ind(inds), " (YoY Growth)"),
        Unit = "Percentage (%)",
        Definition = paste0("Year-over-year percentage change in ", pretty_ind(inds)),
        Source = "GST Statistics (Derived)",
        Periodicity = "Monthly"
      )
    )
  } else tibble()

  # Dynamically document ASUSE formalization indicators
  form_dict <- if (exists("asuse_form_raw") && !is.null(asuse_form_raw) && nrow(asuse_form_raw) > 0) {
    asuse_form_raw %>%
      distinct(metric, label) %>%
      transmute(
        Dataset = "Enterprise Coverage (ASUSE)",
        Code = paste0("asuse_form_", metric),
        Indicator = paste0("Formalization & Digital Profile: ", label),
        Unit = "Percentage (%)",
        Definition = paste0("Share of unincorporated enterprises reporting: ", label),
        Source = "MoSPI ASUSE 2025",
        Periodicity = "Annual Survey"
      )
  } else tibble()

  # Dynamically document Council Minute themes
  theme_dict <- if (exists("gst_heatmap_data") && nrow(gst_heatmap_data) > 0) {
    th <- sort(unique(gst_heatmap_data$Theme))
    tibble(
      Dataset = "Council Minutes",
      Code = paste0("council_theme_", make.names(th)),
      Indicator = paste0("Council Theme Mentions: ", th),
      Unit = "Mentions / Rate",
      Definition = paste0("Frequency/intensity of GST Council discussion on theme: ", th),
      Source = "GST Council Minutes (M1-M51)",
      Periodicity = "Meeting-wise"
    )
  } else tibble()

  bind_rows(base_dict, rev_dict, form_dict, theme_dict) %>%
    distinct(Code, .keep_all = TRUE)
})

CHANGE_LOG <- tibble::tribble(
  ~Version, ~Date, ~Dataset, ~Change, ~Reason,
  "v1.0", "2026-11-02", "All", "Initial compilation of master database and dictionary", "Standardization for public download",
  "v1.1", "2026-11-26", "Enterprise Coverage (ASUSE)", "Integrated MoSPI ASUSE 2025 unit-level enterprise coverage, size/productivity comparison, and state GST reach per 1,000 enterprises", "Feedback: ASUSE enterprise coverage & State reach indicators",
  "v1.2", "2026-11-28", "All", "Added per-chart CSV & branded PNG exports with metadata/citations across all pages; standardized page-level long-format CSV exports; expanded Master DB (GSTR-1, Revenue YoY/Ratios/Shares/Pre-GST, State Profiles, ASUSE state & formalization, Council Minutes); fixed ASUSE unit/label mapping and E-Way value units; added Dictionary & Change Log CSV + Master ZIP bundle", "Standardized reproducibility, citation traceability, and complete open-data packaging",
  "v1.3", "2026-11-28", "Small Business", "Added policy-change markers on all time-series charts; integrated Composition Taxpayers (2019-2026 trend, quarterly returns/payments 2020-2026, state-wise Aug 2026 mix), Constitution Split (Mar 2026 registrations, female member ownership, cumulative cash collection share), and State Active Taxpayer Stock Net Change; added explicit data scope notes for missing Cash-vs-ITC & gross registration/cancellation tables", "Feedback Week-4 Small Business additions using verified GSTN datasets"
)

# ---- Reusable Page Long-Format Builders ----
build_page_long_dash1 <- function() {
  base_turnover <- bind_rows(
    if (exists("turnover_enhanced_df") && nrow(turnover_enhanced_df) > 0) {
      turnover_enhanced_df %>%
        pivot_longer(
          cols = c(taxpayers, cash_crores, avg_invoices, total_invoices,
                   taxpayer_share, tax_share, invoice_share, tax_per_taxpayer, tax_per_invoice),
          names_to = "indicator_code", values_to = "value"
        ) %>%
        mutate(
          dataset = "Small Business",
          sub_section = "Detailed Turnover Slabs",
          geography = "All India",
          breakdown_dimension = "Turnover Slab (Detailed)",
          breakdown_category = turnover_slab,
          period = year
        )
    },
    if (exists("turnover_aggregated_df") && nrow(turnover_aggregated_df) > 0) {
      turnover_aggregated_df %>%
        pivot_longer(
          cols = c(taxpayers, cash_crores, avg_invoices, total_invoices,
                   taxpayer_share, tax_share, invoice_share, tax_per_taxpayer, tax_per_invoice),
          names_to = "indicator_code", values_to = "value"
        ) %>%
        mutate(
          dataset = "Small Business",
          sub_section = "Aggregated Turnover Classes",
          geography = "All India",
          breakdown_dimension = "Turnover Class (Aggregated)",
          breakdown_category = turnover_slab,
          period = year
        )
    }
  ) %>%
    mutate(
      indicator = dplyr::recode(
        indicator_code,
        taxpayers = "Registered Taxpayers",
        cash_crores = "Cash Tax Paid",
        avg_invoices = "Average Monthly Invoices per Taxpayer",
        total_invoices = "Estimated Annual Invoices",
        taxpayer_share = "Share in Total Taxpayers",
        tax_share = "Share in Cash Tax Paid",
        invoice_share = "Share in Total Invoices",
        tax_per_taxpayer = "Cash Tax per Taxpayer",
        tax_per_invoice = "Cash Tax per Invoice"
      ),
      unit = dplyr::case_when(
        indicator_code == "cash_crores" ~ "Rs Crore",
        indicator_code == "total_invoices" ~ "Lakhs",
        indicator_code %in% c("taxpayer_share", "tax_share", "invoice_share") ~ "Percentage (%)",
        indicator_code == "tax_per_taxpayer" ~ "Rs '000",
        indicator_code == "tax_per_invoice" ~ "Rs",
        TRUE ~ "Count"
      ),
      source = "GST Statistics",
      status = "Final"
    ) %>%
    select(dataset, sub_section, indicator_code, indicator, geography,
           breakdown_dimension, breakdown_category, period, value, unit, source, status)

  parts <- list(base_turnover)

  if (exists("comp_trend_df") && nrow(comp_trend_df) > 0) {
    parts[[length(parts) + 1]] <- comp_trend_df %>%
      pivot_longer(cols = c(composition_taxpayers, total_active_taxpayers, composition_share_pct),
                   names_to = "indicator_code", values_to = "value") %>%
      filter(!is.na(value)) %>%
      transmute(
        dataset = "Small Business",
        sub_section = "Composition Taxpayers Trend",
        indicator_code = indicator_code,
        indicator = dplyr::recode(
          indicator_code,
          composition_taxpayers = "Composition Taxpayers",
          total_active_taxpayers = "Total Active GST Taxpayers",
          composition_share_pct = "Composition Taxpayers Share (%)"
        ),
        geography = "All India",
        breakdown_dimension = "Taxpayer Category",
        breakdown_category = "Composition Scheme",
        period = as.character(as_on_date),
        value = as.numeric(value),
        unit = ifelse(indicator_code == "composition_share_pct", "Percentage (%)", "Count"),
        source = source,
        status = "Final"
      )
  }

  if (exists("comp_qtr_df") && nrow(comp_qtr_df) > 0) {
    parts[[length(parts) + 1]] <- comp_qtr_df %>%
      pivot_longer(cols = c(returns_filed, gstins_making_payment, nil_filers,
                            nil_filer_share_pct, tax_paid_cr, avg_tax_per_gstin_rs),
                   names_to = "raw_code", values_to = "value") %>%
      transmute(
        dataset = "Small Business",
        sub_section = "Composition Quarterly Returns & Tax",
        indicator_code = dplyr::recode(
          raw_code,
          returns_filed = "comp_returns_filed",
          gstins_making_payment = "comp_gstins_paying",
          nil_filers = "comp_nil_filers",
          nil_filer_share_pct = "comp_nil_filer_share_pct",
          tax_paid_cr = "comp_tax_paid_cr",
          avg_tax_per_gstin_rs = "comp_avg_tax_per_gstin"
        ),
        indicator = dplyr::recode(
          raw_code,
          returns_filed = "Composition Returns Filed",
          gstins_making_payment = "Composition GSTINs Making Payment",
          nil_filers = "Composition Nil Filers",
          nil_filer_share_pct = "Composition Nil Filers Share (%)",
          tax_paid_cr = "Composition Tax Paid in Cash",
          avg_tax_per_gstin_rs = "Average Tax Paid per Composition GSTIN"
        ),
        geography = "All India",
        breakdown_dimension = "Financial Year",
        breakdown_category = fy,
        period = as.character(quarter_end_date),
        value = as.numeric(value),
        unit = dplyr::case_when(
          raw_code == "nil_filer_share_pct" ~ "Percentage (%)",
          raw_code == "tax_paid_cr" ~ "Rs Crore",
          raw_code == "avg_tax_per_gstin_rs" ~ "Rs",
          TRUE ~ "Count"
        ),
        source = "GSTN 9 Years of GST (Jun 2026)",
        status = "Final"
      )
  }

  if (exists("reg_type_state_df") && nrow(reg_type_state_df) > 0) {
    parts[[length(parts) + 1]] <- reg_type_state_df %>%
      pivot_longer(cols = c(normal_taxpayers, composition_taxpayers, input_service_distributor,
                            casual_taxpayers, tcs, tds, non_resident, oidar, uin_holders,
                            total_active_taxpayers, composition_share_pct),
                   names_to = "raw_code", values_to = "value") %>%
      transmute(
        dataset = "Small Business",
        sub_section = "State Registration Type Mix (Aug 2026)",
        indicator_code = dplyr::recode(
          raw_code,
          tcs = "tcs_taxpayers",
          tds = "tds_taxpayers",
          non_resident = "non_resident_taxpayers",
          oidar = "oidar_taxpayers"
        ),
        indicator = dplyr::recode(
          raw_code,
          normal_taxpayers = "Normal Taxpayers",
          composition_taxpayers = "Composition Taxpayers",
          input_service_distributor = "Input Service Distributors (ISD)",
          casual_taxpayers = "Casual Taxpayers",
          tcs = "Tax Collectors at Source (TCS)",
          tds = "Tax Deductors at Source (TDS)",
          non_resident = "Non-Resident Taxpayers",
          oidar = "OIDAR Service Providers",
          uin_holders = "UIN Holders",
          total_active_taxpayers = "Total Active GST Taxpayers",
          composition_share_pct = "Composition Taxpayers Share (%)"
        ),
        geography = state,
        breakdown_dimension = "Registration Type",
        breakdown_category = dplyr::recode(
          raw_code,
          normal_taxpayers = "Normal Taxpayers",
          composition_taxpayers = "Composition Taxpayers",
          input_service_distributor = "ISD",
          casual_taxpayers = "Casual Taxpayers",
          tcs = "TCS",
          tds = "TDS",
          non_resident = "Non-Resident",
          oidar = "OIDAR",
          uin_holders = "UIN Holders",
          total_active_taxpayers = "All Active Taxpayers",
          composition_share_pct = "Composition Share (%)"
        ),
        period = as.character(as_on_date),
        value = as.numeric(value),
        unit = ifelse(raw_code == "composition_share_pct", "Percentage (%)", "Count"),
        source = "GSTN Registration Statistics (31 Aug 2026)",
        status = "Final"
      )
  }

  if (exists("active_reg_state_df") && nrow(active_reg_state_df) > 0) {
    parts[[length(parts) + 1]] <- active_reg_state_df %>%
      transmute(
        dataset = "Small Business",
        sub_section = "State Active Taxpayer Stock",
        indicator_code = "active_taxpayers_stock",
        indicator = "Active Taxpayers Stock (Snapshot)",
        geography = state,
        breakdown_dimension = "Period Label",
        breakdown_category = period_label,
        period = as.character(as_on_date),
        value = as.numeric(active_taxpayers),
        unit = "Count",
        source = "GSTN Registration Statistics",
        status = "Final"
      )
  }

  if (exists("active_reg_net_df") && nrow(active_reg_net_df) > 0) {
    parts[[length(parts) + 1]] <- active_reg_net_df %>%
      filter(!is.na(net_pct_yoy)) %>%
      transmute(
        dataset = "Small Business",
        sub_section = "State Active Stock Net Change",
        indicator_code = "active_taxpayers_net_change_pct",
        indicator = "Active Taxpayer Net Stock Change (%)",
        geography = state,
        breakdown_dimension = "Comparison Window",
        breakdown_category = "Jun 2025 to Aug 2026",
        period = "2026-08-31",
        value = as.numeric(net_pct_yoy),
        unit = "Percentage (%)",
        source = "GSTN Registration Statistics (Derived)",
        status = "Final"
      )
  }

  if (exists("constitution_df") && nrow(constitution_df) > 0) {
    parts[[length(parts) + 1]] <- constitution_df %>%
      pivot_longer(
        cols = c(registered_taxpayers_mar26, registered_share_pct,
                 female_one_or_more_count, female_one_or_more_pct,
                 female_all_count, female_all_pct,
                 cum_cash_taxpayers_jun26, cum_cash_collection_cr, cum_cash_collection_share_pct),
        names_to = "raw_code", values_to = "value"
      ) %>%
      transmute(
        dataset = "Small Business",
        sub_section = "Constitution of Business Split",
        indicator_code = dplyr::recode(
          raw_code,
          registered_taxpayers_mar26 = "const_registered_taxpayers",
          registered_share_pct = "const_registered_share_pct",
          female_one_or_more_count = "const_female_one_plus_count",
          female_one_or_more_pct = "const_female_one_plus_pct",
          female_all_count = "const_female_all_count",
          female_all_pct = "const_female_all_pct",
          cum_cash_taxpayers_jun26 = "const_cum_cash_taxpayers",
          cum_cash_collection_cr = "const_cum_collection_cr",
          cum_cash_collection_share_pct = "const_cum_collection_share_pct"
        ),
        indicator = dplyr::recode(
          raw_code,
          registered_taxpayers_mar26 = "Registered Taxpayers by Constitution (Mar 2026)",
          registered_share_pct = "Taxpayer Share by Constitution (%)",
          female_one_or_more_count = "Taxpayers with >=1 Female Member",
          female_one_or_more_pct = "Share with >=1 Female Member (%)",
          female_all_count = "Taxpayers with All Female Members",
          female_all_pct = "Share with All Female Members (%)",
          cum_cash_taxpayers_jun26 = "Cumulative Cash-Paying Taxpayers by Constitution",
          cum_cash_collection_cr = "Cumulative Cash GST Collection by Constitution",
          cum_cash_collection_share_pct = "Share in Cumulative Cash Collection (%)"
        ),
        geography = "All India",
        breakdown_dimension = "Constitution of Business",
        breakdown_category = constitution,
        period = ifelse(raw_code %in% c("cum_cash_taxpayers_jun26", "cum_cash_collection_cr", "cum_cash_collection_share_pct"),
                        as.character(revenue_as_on), as.character(registration_as_on)),
        value = as.numeric(value),
        unit = dplyr::case_when(
          raw_code %in% c("registered_share_pct", "female_one_or_more_pct", "female_all_pct", "cum_cash_collection_share_pct") ~ "Percentage (%)",
          raw_code == "cum_cash_collection_cr" ~ "Rs Crore",
          TRUE ~ "Count"
        ),
        source = ifelse(raw_code %in% c("cum_cash_taxpayers_jun26", "cum_cash_collection_cr", "cum_cash_collection_share_pct"),
                        "GSTN 9 Years of GST (Jun 2026)", "GSTN Gender Based Analysis (Mar 2026)"),
        status = "Final"
      )
  }

  bind_rows(parts)
}

build_page_long_dash2 <- function() {
  parts <- list()
  if (exists("long") && nrow(long) > 0) {
    parts[[length(parts) + 1]] <- long %>%
      transmute(
        dataset = "Revenue", sub_section = "Indicator Values",
        indicator_code = indicator, indicator = pretty_ind(indicator),
        geography = "All India", breakdown_dimension = "Financial Year", breakdown_category = fy,
        period = as.character(date), value = as.numeric(value),
        unit = "Rs Crore", source = "GST Statistics", status = "Final"
      )
    parts[[length(parts) + 1]] <- long %>%
      filter(!is.na(yoy)) %>%
      transmute(
        dataset = "Revenue", sub_section = "YoY Growth",
        indicator_code = paste0(indicator, "_yoy"),
        indicator = paste0(pretty_ind(indicator), " (YoY Growth)"),
        geography = "All India", breakdown_dimension = "Financial Year", breakdown_category = fy,
        period = as.character(date), value = as.numeric(yoy),
        unit = "Percentage (%)", source = "GST Statistics (Derived)", status = "Final"
      )
  }
  if (exists("rat_long") && nrow(rat_long) > 0) {
    parts[[length(parts) + 1]] <- rat_long %>%
      transmute(
        dataset = "Revenue", sub_section = "Ratios",
        indicator_code = ratio_id,
        indicator = unname(RATIO_LABELS[ratio_id]),
        geography = "All India", breakdown_dimension = "Financial Year", breakdown_category = fy,
        period = as.character(date), value = as.numeric(value),
        unit = "Percentage (%)", source = "GST Statistics (Derived)", status = "Final"
      )
  }
  if (exists("share_long") && nrow(share_long) > 0) {
    parts[[length(parts) + 1]] <- share_long %>%
      transmute(
        dataset = "Revenue", sub_section = "Share in Net Revenue",
        indicator_code = paste0("share_net_", as.character(comp)),
        indicator = paste0(as.character(comp), " Share in Net Revenue"),
        geography = "All India", breakdown_dimension = "Financial Year", breakdown_category = fy,
        period = as.character(date), value = as.numeric(share),
        unit = "Percentage (%)", source = "GST Statistics (Derived)", status = "Final"
      )
  }
  if (exists("pre_gst_data") && nrow(pre_gst_data) > 0 && length(pre_gst_years) > 0) {
    parts[[length(parts) + 1]] <- pre_gst_data %>%
      pivot_longer(cols = all_of(pre_gst_years), names_to = "period", values_to = "value") %>%
      transmute(
        dataset = "Revenue", sub_section = "Pre-GST Revenue",
        indicator_code = "pre_gst_revenue",
        indicator = "Pre-GST Subsumed Tax Revenue",
        geography = `Name of State/UT`,
        breakdown_dimension = "Pre-GST Financial Year", breakdown_category = period,
        period = as.character(period), value = as.numeric(value),
        unit = "Rs Crore", source = "Pre-GST Fiscal Records", status = "Final"
      )
  }
  bind_rows(parts)
}

build_page_long_dash3 <- function(include_derived = TRUE) {
  if (!exists("eway_d") || nrow(eway_d) == 0) return(tibble())
  raw_long <- eway_d %>%
    pivot_longer(cols = c(bi, bo, bn, vi, vo, vn, si, so, sn),
                 names_to = "indicator_code", values_to = "value") %>%
    transmute(
      dataset = "Trade",
      sub_section = "E-Way Bill Raw Metrics",
      indicator_code = indicator_code,
      indicator = dplyr::recode(
        indicator_code,
        bi = "Local E-Way Bills (Intra-state)",
        bo = "Outward E-Way Bills (Inter-state)",
        bn = "Inward E-Way Bills (Inter-state)",
        vi = "Local Goods Value (Intra-state)",
        vo = "Outward Goods Value (Inter-state)",
        vn = "Inward Goods Value (Inter-state)",
        si = "Local Suppliers (Intra-state)",
        so = "Outward Suppliers (Inter-state)",
        sn = "Inward Suppliers (Inter-state)"
      ),
      geography = eway_title_case(state),
      breakdown_dimension = "Month",
      breakdown_category = label,
      period = as.character(date),
      value = as.numeric(value),
      unit = dplyr::case_when(
        indicator_code %in% c("vi", "vo", "vn") ~ "Rs Crore",
        TRUE ~ "Count"
      ),
      source = "GST Statistics",
      status = "Final"
    )
  if (!include_derived) return(raw_long)
  derived_ids <- c("sh0", "sh1", "sh2", "home", "io", "v0", "v1", "v2")
  der_long <- bind_rows(lapply(derived_ids, function(mid) {
    mm <- eway_M[[mid]]
    tibble(
      dataset = "Trade",
      sub_section = "E-Way Derived Trade Indicators",
      indicator_code = mid,
      indicator = mm$lab,
      geography = eway_title_case(eway_d$state),
      breakdown_dimension = "Month",
      breakdown_category = eway_d$label,
      period = as.character(eway_d$date),
      value = as.numeric(eway_mv(eway_d, mid) * mm$sc),
      unit = mm$unit,
      source = "GST Statistics (Derived)",
      status = "Final"
    )
  }))
  bind_rows(raw_long, der_long)
}

build_page_long_dash5 <- function() {
  if (!exists("df5") || nrow(df5) == 0) return(tibble())
  sp_cols <- intersect(
    c("GSDP_Cr", "CGST", "SGST", "IGST", "TOTAL", "GST_pct", "IGST_share",
      "asuse_enterprises", "asuse_gst_pct", "gst_taxpayers_elig", "gst_per_1000_ent"),
    names(df5)
  )
  df5 %>%
    pivot_longer(cols = all_of(sp_cols), names_to = "indicator_code", values_to = "value") %>%
    transmute(
      dataset = "State Profiles",
      sub_section = ifelse(indicator_code %in% c("asuse_enterprises", "asuse_gst_pct", "gst_taxpayers_elig", "gst_per_1000_ent"),
                           "ASUSE & Taxpayer Reach", "GST vs GSDP"),
      indicator_code = indicator_code,
      indicator = dplyr::recode(
        indicator_code,
        GSDP_Cr = "Gross State Domestic Product (GSDP)",
        CGST = "State CGST Collection",
        SGST = "State SGST Collection",
        IGST = "State IGST Collection",
        TOTAL = "Total State GST Collection",
        GST_pct = "GST as % of GSDP",
        IGST_share = "IGST Share in State GST",
        asuse_enterprises = "State Unincorporated Enterprises",
        asuse_gst_pct = "State ASUSE GST Coverage (%)",
        gst_taxpayers_elig = "Eligible GSTR-3B Taxpayers (Latest)",
        gst_per_1000_ent = "GST Taxpayers per 1,000 Enterprises"
      ),
      geography = State,
      breakdown_dimension = "State Profile",
      breakdown_category = "All",
      period = ifelse(indicator_code %in% c("asuse_enterprises", "asuse_gst_pct"), "ASUSE 2025",
                      ifelse(indicator_code %in% c("gst_taxpayers_elig", "gst_per_1000_ent"), "Latest GSTR-3B & ASUSE 2025", STATE_GSDP_YEAR)),
      value = as.numeric(value),
      unit = dplyr::case_when(
        indicator_code %in% c("GSDP_Cr", "CGST", "SGST", "IGST", "TOTAL") ~ "Rs Crore",
        indicator_code %in% c("GST_pct", "IGST_share", "asuse_gst_pct") ~ "Percentage (%)",
        indicator_code == "gst_per_1000_ent" ~ "Per 1,000 enterprises",
        TRUE ~ "Count"
      ),
      source = dplyr::case_when(
        indicator_code %in% c("asuse_enterprises", "asuse_gst_pct") ~ "MoSPI ASUSE 2025",
        indicator_code == "gst_per_1000_ent" ~ "GSTN & MoSPI ASUSE 2025",
        indicator_code == "GSDP_Cr" ~ "MoSPI / State Economic Surveys",
        TRUE ~ "GST Statistics"
      ),
      status = "Final"
    )
}

build_page_long_dash8 <- function() {
  parts <- list()
  if (exists("gst_heatmap_data") && nrow(gst_heatmap_data) > 0) {
    parts[[length(parts) + 1]] <- gst_heatmap_data %>%
      transmute(
        dataset = "Council Minutes",
        sub_section = "Meeting Themes",
        indicator_code = paste0("council_theme_", make.names(Theme)),
        indicator = paste0("Council Theme Mentions: ", Theme),
        geography = "All India",
        breakdown_dimension = "Meeting",
        breakdown_category = Meeting_Label,
        period = paste0("M", meeting),
        value = as.numeric(Mentions),
        unit = "Mentions / Rate",
        source = "GST Council Minutes (M1-M51)",
        status = "Final"
      )
  }
  if (exists("gst_states_data") && nrow(gst_states_data) > 0) {
    st_cols <- intersect(c("turns", "small_business_turns", "share_pct"), names(gst_states_data))
    if (length(st_cols) > 0) {
      parts[[length(parts) + 1]] <- gst_states_data %>%
        pivot_longer(cols = all_of(st_cols), names_to = "raw_col", values_to = "value") %>%
        transmute(
          dataset = "Council Minutes",
          sub_section = "State Attribution",
          indicator_code = dplyr::recode(
            raw_col,
            turns = "council_total_turns",
            small_business_turns = "council_sb_turns",
            share_pct = "council_sb_share_pct"
          ),
          indicator = dplyr::recode(
            raw_col,
            turns = "Total Speaker Turns in Minutes",
            small_business_turns = "Small-Business Speaker Turns",
            share_pct = "Small-Business Share of Turns (%)"
          ),
          geography = speaker,
          breakdown_dimension = "Speaker",
          breakdown_category = speaker,
          period = "M1-M51",
          value = as.numeric(value),
          unit = ifelse(raw_col == "share_pct", "Percentage (%)", "Turns"),
          source = "GST Council Minutes (M1-M51)",
          status = "Final"
        )
    }
  }
  bind_rows(parts)
}

build_page_long_dash10 <- function() {
  parts <- list()
  if (exists("asuse_df") && !is.null(asuse_df) && nrow(asuse_df) > 0) {
    parts[[length(parts) + 1]] <- asuse_df %>%
      pivot_longer(
        cols = c(enterprises_total, registered, unregistered, registered_pct,
                 workers_total, workers_reg, workers_unreg, gva_cr_total,
                 wpe_reg, wpe_unreg, gva_pw_reg, gva_pw_unreg),
        names_to = "raw_code", values_to = "value"
      ) %>%
      transmute(
        dataset = "Enterprise Coverage (ASUSE)",
        sub_section = "Dimension Breakdown",
        indicator_code = paste0("asuse_", raw_code),
        indicator = dplyr::recode(
          paste0("asuse_", raw_code),
          asuse_enterprises_total = "Unincorporated Enterprises (Total)",
          asuse_registered = "GST-Registered Unincorporated Enterprises",
          asuse_unregistered = "Unregistered Unincorporated Enterprises",
          asuse_registered_pct = "Unincorporated GST Coverage (%)",
          asuse_workers_total = "Total Workers (Unincorporated)",
          asuse_workers_reg = "Workers in GST-Registered Enterprises",
          asuse_workers_unreg = "Workers in Unregistered Enterprises",
          asuse_gva_cr_total = "Total Annualized GVA",
          asuse_wpe_reg = "Workers per Enterprise (Registered)",
          asuse_wpe_unreg = "Workers per Enterprise (Unregistered)",
          asuse_gva_pw_reg = "Annual GVA per Worker (Registered)",
          asuse_gva_pw_unreg = "Annual GVA per Worker (Unregistered)"
        ),
        geography = state,
        breakdown_dimension = dimension,
        breakdown_category = category,
        period = as.character(survey_round),
        value = as.numeric(value),
        unit = dplyr::case_when(
          raw_code == "registered_pct" ~ "Percentage (%)",
          raw_code %in% c("enterprises_total", "registered", "unregistered") ~ "Count",
          raw_code %in% c("workers_total", "workers_reg", "workers_unreg", "wpe_reg", "wpe_unreg") ~ "Workers",
          raw_code == "gva_cr_total" ~ "Rs Crore",
          TRUE ~ "Rs per worker per year"
        ),
        source = "MoSPI ASUSE 2025 (unit-level, processed)",
        status = "Final"
      )
  }
  if (exists("asuse_state_df") && !is.null(asuse_state_df) && nrow(asuse_state_df) > 0) {
    st_cols <- intersect(c("enterprises_total", "enterprises_gst", "gst_registered_pct", "gst_taxpayers_elig", "gst_per_1000_ent"), names(asuse_state_df))
    parts[[length(parts) + 1]] <- asuse_state_df %>%
      pivot_longer(cols = all_of(st_cols), names_to = "raw_code", values_to = "value") %>%
      transmute(
        dataset = "Enterprise Coverage (ASUSE)",
        sub_section = "State Coverage & GST Reach",
        indicator_code = dplyr::recode(
          raw_code,
          enterprises_total = "asuse_enterprises",
          enterprises_gst = "asuse_registered",
          gst_registered_pct = "asuse_gst_pct",
          gst_taxpayers_elig = "gst_taxpayers_elig",
          gst_per_1000_ent = "gst_per_1000_ent"
        ),
        indicator = dplyr::recode(
          raw_code,
          enterprises_total = "State Unincorporated Enterprises",
          enterprises_gst = "GST-Registered Unincorporated Enterprises",
          gst_registered_pct = "State ASUSE GST Coverage (%)",
          gst_taxpayers_elig = "Eligible GSTR-3B Taxpayers (Latest)",
          gst_per_1000_ent = "GST Taxpayers per 1,000 Enterprises"
        ),
        geography = state,
        breakdown_dimension = "State Summary",
        breakdown_category = "All Enterprises",
        period = as.character(survey_round),
        value = as.numeric(value),
        unit = dplyr::case_when(
          raw_code == "gst_registered_pct" ~ "Percentage (%)",
          raw_code == "gst_per_1000_ent" ~ "Per 1,000 enterprises",
          TRUE ~ "Count"
        ),
        source = ifelse(raw_code %in% c("gst_taxpayers_elig", "gst_per_1000_ent"), "GSTN & MoSPI ASUSE 2025", "MoSPI ASUSE 2025"),
        status = "Final"
      )
  }
  if (exists("asuse_form_raw") && !is.null(asuse_form_raw) && nrow(asuse_form_raw) > 0) {
    parts[[length(parts) + 1]] <- asuse_form_raw %>%
      transmute(
        dataset = "Enterprise Coverage (ASUSE)",
        sub_section = "Digital & Formalization Profile",
        indicator_code = paste0("asuse_form_", metric),
        indicator = paste0("Formalization & Digital Profile: ", label),
        geography = state,
        breakdown_dimension = "GST Registration Status",
        breakdown_category = gst_status,
        period = as.character(survey_round),
        value = suppressWarnings(as.numeric(share_pct)),
        unit = "Percentage (%)",
        source = "MoSPI ASUSE 2025 (Block 2)",
        status = "Final"
      )
  }
  bind_rows(parts)
}

build_master <- function() {
  master_list <- list()

  # 1. Small Business (exclude Aggregated Turnover Classes to avoid double-counting)
  sb <- build_page_long_dash1() %>%
    filter(sub_section != "Aggregated Turnover Classes") %>%
    mutate(turnover_class = ifelse(sub_section == "Detailed Turnover Slabs", breakdown_category, "All")) %>%
    select(dataset, sub_section, indicator_code, indicator, geography, turnover_class,
           breakdown_dimension, breakdown_category, period, value, unit, source, status)
  if (nrow(sb) > 0) master_list[[length(master_list) + 1]] <- sb

  # 2. Revenue (Indicator Values, YoY Growth, Ratios, Shares, Pre-GST)
  rev <- build_page_long_dash2() %>%
    mutate(turnover_class = "All") %>%
    select(dataset, sub_section, indicator_code, indicator, geography, turnover_class,
           breakdown_dimension, breakdown_category, period, value, unit, source, status)
  if (nrow(rev) > 0) master_list[[length(master_list) + 1]] <- rev

  # 3. Trade (E-Way Bills)
  tr <- build_page_long_dash3(include_derived = FALSE) %>%
    mutate(turnover_class = "All") %>%
    select(dataset, sub_section, indicator_code, indicator, geography, turnover_class,
           breakdown_dimension, breakdown_category, period, value, unit, source, status)
  if (nrow(tr) > 0) master_list[[length(master_list) + 1]] <- tr

  # 4. Compliance (GSTR-1 & GSTR-3B)
  if (exists("gst_list") && length(gst_list) > 0) {
    comp <- bind_rows(lapply(names(gst_list), function(frm) {
      df_f <- gst_list[[frm]]
      if (is.null(df_f) || nrow(df_f) == 0) return(tibble())
      df_f %>%
        pivot_longer(cols = c(elig, ontime, total, fhi, ot, late_s, nf_s),
                     names_to = "indicator_code", values_to = "value") %>%
        transmute(
          dataset = "Compliance",
          sub_section = frm,
          indicator_code = indicator_code,
          indicator = dplyr::recode(
            indicator_code,
            elig = "Eligible Taxpayers",
            ontime = "Returns Filed On Time",
            total = "Total Returns Filed",
            fhi = "Filing Health Index",
            ot = "On-Time Filing Share",
            late_s = "Late Filing Share",
            nf_s = "Non-Filing Share"
          ),
          geography = state,
          turnover_class = "All",
          breakdown_dimension = "Return Form",
          breakdown_category = frm,
          period = as.character(month),
          value = as.numeric(value),
          unit = ifelse(indicator_code %in% c("fhi", "ot", "late_s", "nf_s"), "Ratio (0-1)", "Count"),
          source = "GST Statistics",
          status = "Final"
        )
    }))
    if (nrow(comp) > 0) master_list[[length(master_list) + 1]] <- comp
  }

  # 5. State Profiles
  sp <- build_page_long_dash5() %>%
    filter(sub_section == "GST vs GSDP") %>%
    mutate(turnover_class = "All") %>%
    select(dataset, sub_section, indicator_code, indicator, geography, turnover_class,
           breakdown_dimension, breakdown_category, period, value, unit, source, status)
  if (nrow(sp) > 0) master_list[[length(master_list) + 1]] <- sp

  # 6. Enterprise Coverage (ASUSE 2025)
  ac <- build_page_long_dash10() %>%
    mutate(turnover_class = "All") %>%
    select(dataset, sub_section, indicator_code, indicator, geography, turnover_class,
           breakdown_dimension, breakdown_category, period, value, unit, source, status)
  if (nrow(ac) > 0) master_list[[length(master_list) + 1]] <- ac

  # 7. Council Minutes
  cm <- build_page_long_dash8() %>%
    mutate(turnover_class = "All") %>%
    select(dataset, sub_section, indicator_code, indicator, geography, turnover_class,
           breakdown_dimension, breakdown_category, period, value, unit, source, status)
  if (nrow(cm) > 0) master_list[[length(master_list) + 1]] <- cm

  bind_rows(master_list) %>%
    mutate(value = as.numeric(value), period = as.character(period))
}

# =====================================================================
# Main UI
# =====================================================================
css2 <- "
.content-wrapper, .right-side { background:#f4f6f9; }
h2.pg { font-weight:600; margin-top:0; }
p.lead2 { color:#566573; margin-bottom:15px; }
p.hint { display:none; } /* Hide old hints */
.nav-pills > li > a { padding:6px 14px; }
.sumrow { display:flex; align-items:center; padding:7px 0; border-bottom:1px solid #eee; font-size:15px; }
.sumrow .dot { width:16px; height:16px; border-radius:3px; margin-right:10px; display:inline-block; }
.sumrow .nm { width:60px; font-weight:600; }
.sumrow .amt { flex:1; }
.sumrow .pc { font-weight:600; }
.small-box h3 { font-size:26px; }

/* FIX: Remove bottom margin from the filter dropdown so it aligns with the icon */
.dash-header .form-group { margin-bottom: 0 !important; }

/* FIX: Style the slider play/pause text to look like a real button */
.slider-animate-button {
  display: inline-block !important;
  background-color: #3498DB;
  color: white !important;
  padding: 6px 14px;
  border-radius: 4px;
  font-size: 13px;
  font-weight: 600;
  text-decoration: none !important;
  margin-top: 10px;
  box-shadow: 0 1px 3px rgba(0,0,0,0.15);
  transition: background-color 0.2s ease;
  opacity: 1 !important;
}
.slider-animate-button:hover {
  background-color: #2980B9;
}

/* Custom Corporate Monochromatic Blue Theme Integration */
.skin-blue .main-header .logo { background-color: #1A365D !important; color: white; font-weight: 600; }
.skin-blue .main-header .logo:hover { background-color: #152C4A !important; }
.skin-blue .main-header .navbar { background-color: #2B6CB0 !important; }
.skin-blue .main-sidebar { background-color: #2C3E50 !important; }
.skin-blue .sidebar-menu > li.active > a,
.skin-blue .sidebar-menu > li:hover > a { border-left-color: #63B3ED !important; background-color: #1A252F !important; }
.box.box-primary { border-top-color: #2B6CB0 !important; box-shadow: 0 4px 6px rgba(0,0,0,0.1); }
"

home_tab_ui <- function() {
  tagList(
    div(class = "hero",
        div(class = "eyebrow", "deAsra Foundation | Research"),
        h1("GST INSIGHTS: Tracking India’s enterprises through GST data"),
        p("An interactive public resource that turns GST statistics into analysis.")
    ),
    
    # --- MOVED UP: Map Section ---
    div(class = "home-map-card",
        h2(class = "home-map-heading", "India’s GST landscape"),
        p(class = "home-map-description",
          "Explore state-level GST collected as a share of economic output. Hover over a state to see a comprehensive dashboard of GST, e-way bills, and filing health."),
        div(class = "home-map-wrap", style = "display: flex; gap: 20px; align-items: stretch; flex-wrap: wrap;",
            div(style = "flex: 1 1 65%; min-width: 320px;",
                leafletOutput("home_india_map", height = "75vh")
            ),
            div(style = "flex: 0 0 320px; min-width: 280px; display: flex; flex-direction: column;",
                uiOutput("home_map_side_card")
            )
        ),
        div(class = "home-map-footer",
            span(class = "home-map-note",
                 "Source: GST Statistics, MoSPI, State Economic Surveys & ASUSE 2025"),
            div(class = "chart-export-bar",
                downloadButton("home_map_csv", tagList(icon("file-csv"), " Map CSV"), class = "btn-default btn-sm"),
                downloadButton("home_map_download", tagList(icon("image"), " Download India Map (PNG)"), class = "btn-primary btn-sm")
            )
        )
    ),
    
    # --- FILTERED: System Statistics (Top 4 Most Important) ---
    div(class = "section-title", "System Statistics"),
    div(class = "cumul-wrapper",
        div(class = "cumul-grid",
            # 1. Tax Base
            div(class = "cumul-item",
                div(class = "cumul-icon", style = "background-color: #E8EAF6; color: #3F51B5;", icon("users")),
                div(class = "cumul-val", "1.72 Cr."),
                div(class = "cumul-lbl", "Registered Tax Payer")
            ),
            # 2. Compliance Volume
            div(class = "cumul-item",
                div(class = "cumul-icon", style = "background-color: #E0F2F1; color: #009688;", icon("file-invoice")),
                div(class = "cumul-val", "202.18 Cr."),
                div(class = "cumul-lbl", "Total Returns filed", span(class = "cumul-star", "*"))
            ),
            # 3. Logistics / Trade Volume
            div(class = "cumul-item",
                div(class = "cumul-icon", style = "background-color: #FBE9E7; color: #D84315;", icon("truck-fast")),
                div(class = "cumul-val", "849.44 Cr."),
                div(class = "cumul-lbl", "E-Way Bill", span(class = "cumul-star", "*"))
            ),
            # 4. Monetary Value
            div(class = "cumul-item",
                div(class = "cumul-icon", style = "background-color: #F3E5F5; color: #8E24AA;", icon("laptop-file")),
                div(class = "cumul-val", "116.12 Lakh Cr."),
                div(class = "cumul-lbl", "Payment through the portal", span(class = "cumul-star", "*"))
            )
        ),
        div(class = "cumul-footer", style = "display: flex; justify-content: space-between; align-items: center; margin-top: 25px;",
            div(span(class = "cumul-star", "* "), "Cumulative figure"),
            div(style = "color: #94A3B8; font-weight: 600; font-size: 15px;", "As on 31st October, 2026")
        )
    ),
    
    # --- FILTERED: Latest Headlines (Top 4 Most Important) ---
    div(class = "section-title", "At a Glance: Latest Headlines"),
    div(class = "kpi-grid",
        # 1. Revenue
        actionLink("link_dash2", class = "home-kpi-link",
                   div(class = "dcard kpi-dcard", style = "--accent: #2E7D32;",
                       div(style = "color:#2E7D32; font-size:24px; margin-bottom:8px;", icon("rupee-sign")),
                       div(style = "font-size:20px; font-weight:700; color:#111827;", hl_rev_val),
                       div(style = "font-size:12px; font-weight:600; color:#475569; margin-top:4px;", "Revenue"),
                       div(style = "font-size:11px; color:#94A3B8; margin-top:2px;", hl_rev_sub)
                   )
        ),
        # 2. Compliance
        actionLink("link_dash4", class = "home-kpi-link",
                   div(class = "dcard kpi-dcard", style = "--accent: #6A1B9A;",
                       div(style = "color:#6A1B9A; font-size:24px; margin-bottom:8px;", icon("file-invoice")),
                       div(style = "font-size:20px; font-weight:700; color:#111827;", hl_gstr_val),
                       div(style = "font-size:12px; font-weight:600; color:#475569; margin-top:4px;", "Compliance"),
                       div(style = "font-size:11px; color:#94A3B8; margin-top:2px;", hl_gstr_sub)
                   )
        ),
        # 3. Trade
        actionLink("link_dash3", class = "home-kpi-link",
                   div(class = "dcard kpi-dcard", style = "--accent: #1565C0;",
                       div(style = "color:#1565C0; font-size:24px; margin-bottom:8px;", icon("truck")),
                       div(style = "font-size:20px; font-weight:700; color:#111827;", hl_eway_val),
                       div(style = "font-size:12px; font-weight:600; color:#475569; margin-top:4px;", "Trade"),
                       div(style = "font-size:11px; color:#94A3B8; margin-top:2px;", hl_eway_sub)
                   )
        ),
        # 4. Small Business Base
        actionLink("link_dash1", class = "home-kpi-link",
                   div(class = "dcard kpi-dcard", style = "--accent: #0F8B8D;",
                       div(style = "color:#0F8B8D; font-size:24px; margin-bottom:8px;", icon("users")),
                       div(style = "font-size:20px; font-weight:700; color:#111827;", hl_turnover_val),
                       div(style = "font-size:12px; font-weight:600; color:#475569; margin-top:4px;", "Small Business"),
                       div(style = "font-size:11px; color:#94A3B8; margin-top:2px;", hl_turnover_sub)
                   )
        ),
        # 5. Enterprise Coverage (ASUSE)
        actionLink("link_dash10", class = "home-kpi-link",
                   div(class = "dcard kpi-dcard", style = "--accent: #7C3AED;",
                       div(style = "color:#7C3AED; font-size:24px; margin-bottom:8px;", icon("people-group")),
                       div(style = "font-size:20px; font-weight:700; color:#111827;", hl_asuse_val),
                       div(style = "font-size:12px; font-weight:600; color:#475569; margin-top:4px;", "ASUSE Coverage"),
                       div(style = "font-size:11px; color:#94A3B8; margin-top:2px;", hl_asuse_sub)
                   )
        )
    ),
    
    div(class = "section-title", "Explore the sections"),
    div(class = "card-grid",
        dash_card("go_dash1", "Small Business",
                  "How taxpayers, invoices and tax paid are spread across turnover slabs, from small traders to large firms.",
                  "chart-line", "#0F8B8D", tag = "Annual"),
        dash_card("go_dash4", "Compliance",
                  "Return filing in GSTR-1 and GSTR-3B through a fiscal clock, state maps, heatmaps and trends.",
                  "file-invoice", "#6A1B9A", tag = "Monthly", btn = "Open explorer"),
        dash_card("go_dash3", "Trade",
                  "State-by-state movement of goods through e-way bill volumes, values and inter-state flows.",
                  "truck", "#1565C0", tag = "Monthly"),
        dash_card("go_dash10", "Enterprise coverage (ASUSE)",
                  "How many of India's 8.39 crore small businesses are in GST- by size, sector, area, and owner- plus staff and productivity comparisons.",
                  "people-group", "#7C3AED", tag = "Survey"),
        dash_card("go_dash2", "Revenue",
                  "Gross and net GST collection, growth rates and the split between CGST, SGST, IGST and Cess.",
                  "rupee-sign", "#2E7D32", tag = "Monthly"),
        dash_card("go_dash5", "State Profiles",
                  "How much each state collects in GST relative to the size of its economy.",
                  "chart-pie", "#E65100", tag = "Annual"),
        dash_card("go_dash6", "Council tracker",
                  "Latest GST notifications, live news updates, and policy research articles.",
                  "newspaper", "#C2185B", tag = "Live"),
        dash_card("go_dash7", "Research & Literature",
                  "Explore important research papers, policy briefs, and literature on GST impacts.",
                  "database", "#16A085", tag = "Database"),
        dash_card("go_dash8", "Minute Reader",
                  "Analyze the GST Council minute books. Search keywords in context and track decision trails over time.",
                  "book-open", "#8E44AD", tag = "Interactive"),
        dash_card("go_dash9", "Data & Methods",
                  "Data dictionary, change log, and full master database download for deep-dive analysis.",
                  "download", "#34495E", tag = "Download", btn = "Explore data")
    ),
    
    div(class = "gst-footer",
        span("Data Source: ",
             tags$a(href = "https://gst.gov.in/download/gststatistics", target = "_blank",
                    "GST Statistics"),
             " & MoSPI ASUSE 2025"),
        span("Knowledge Partner: FLAME University, Pune")
    )
  )
}

ui <- dashboardPage(
  title = "deAsra GST Insights",
  skin = "blue",
  dashboardHeader(
    title = span(
      tags$img(src = "deasra_foundation_logo.jpg",
               height = "40px",
               style = "margin-right: 11px; margin-bottom: 6px; border-radius: 5px;"),
      HTML("<span style='font-weight: 400;'>de</span><b>Asra</b> - GST Insights")
    ),
    titleWidth = 320,
    
    tags$li(
      class = "dropdown",
      style = "display: flex; align-items: center; height: 50px; padding-right: 15px; gap: 15px; float: right;",
      
      tags$img(
        src = "flame_logo.png",
        height = "34px",
        style = "background-color: #FFFFFF; padding: 4px 8px; border-radius: 4px; box-shadow: 0 1px 3px rgba(0,0,0,0.1); display: block;"
      ),
      
      actionButton(
        inputId = "about_btn",
        label = NULL,
        icon = icon("info-circle"),
        style = "color:#3498DB; background: none; border: none; font-size: 24px; padding: 0; box-shadow: none;"
      )
    )
  ),
  dashboardSidebar(
    width = 300,
    sidebarMenu(
      id = "main_menu",
      menuItem("Home", tabName = "home", icon = icon("home")),
      menuItem("Small Business", tabName = "dash1", icon = icon("chart-line")),
      menuItem("Compliance", tabName = "dash4", icon = icon("file-invoice")),
      menuItem("Trade", tabName = "dash3", icon = icon("truck")),
      menuItem("Enterprise coverage (ASUSE)", tabName = "dash10", icon = icon("people-group")),
      menuItem("Revenue", tabName = "dash2", icon = icon("th")),
      menuItem("State Profiles", tabName = "dash5", icon = icon("chart-pie")),
      menuItem("Council tracker", tabName = "dash6", icon = icon("newspaper")),
      menuItem("Minute Reader", tabName = "dash8", icon = icon("book-open")),
      menuItem("Research & Literature", tabName = "dash7", icon = icon("database")),
      menuItem("Data and methods", tabName = "dash9", icon = icon("download"))
    )
    # [REMOVED] "Global Filters" (Agenda Topic / Council Meeting Dates) were never connected to any chart.
  ),
  dashboardBody(
    tags$head(tags$style(HTML(gst_css))),
    tags$head(tags$style(HTML(css2))),
    tags$head(tags$script(HTML(plotly_watermark_js))),
    tags$head(tags$style(HTML(minute_reader_css))),    # [MINUTE READER]
    tags$head(tags$script(HTML(minute_reader_js))),    # [MINUTE READER]
    tabItems(
      tabItem(
        tabName = "home",
        home_tab_ui()
      ),
      
      # ----------------------------------------------------
      # DASHBOARD 1: Small Business (Turnover Analysis)
      # ----------------------------------------------------
      tabItem(tabName = "dash1",
              tags$head(
                tags$style(HTML("
                  .kpi-container { display: flex; gap: 20px; margin-bottom: 20px; }
                  .kpi-card { background: #ffffff; border: 1px solid #e5e7eb; border-radius: 8px; padding: 20px; flex: 1; box-shadow: 0 1px 3px rgba(0,0,0,0.05); }
                  .kpi-title { color: #6b7280; font-size: 14px; font-weight: 600; margin-bottom: 10px; }
                  .kpi-value { color: #111827; font-size: 28px; font-weight: 700; margin-bottom: 5px; }
                  .kpi-sub { color: #9ca3af; font-size: 12px; }
                  .kpi-trend { float: right; background: #ecfdf5; color: #10b981; padding: 4px 8px; border-radius: 12px; font-size: 12px; font-weight: bold; }
                  .dash-header { display: flex; justify-content: space-between; align-items: center; margin-bottom: 20px; background: white; padding: 10px 20px; border-radius: 8px; box-shadow: 0 1px 3px rgba(0,0,0,0.05);}
                  .chart-container { background: #ffffff; border: 1px solid #e5e7eb; border-radius: 8px; padding: 20px; box-shadow: 0 1px 3px rgba(0,0,0,0.05); }
                  .chart-title { font-size: 18px; font-weight: bold; color: #111827; margin-bottom: 15px; }
                "))
              ),
              div(style = "display:flex;justify-content:space-between;align-items:center;flex-wrap:wrap;gap:12px;margin-bottom:14px;",
                  h2("Small Business", style = "color: #2C3E50; margin: 0;"),
                  downloadButton("d1_page_long_dl", "Download All Small Business Data (Long CSV)", class = "btn-primary btn-sm")
              ),
              div(class = "lead-finding", "The top turnover brackets and incorporated companies account for most cash GST revenue, while proprietorships and composition dealers form the bulk of India's small-business base."),
              div(style = "background:#FFFBEB;border-left:4px solid #F4A024;padding:11px 16px;margin-bottom:16px;border-radius:6px;font-size:13px;color:#78350F;display:flex;justify-content:space-between;align-items:center;flex-wrap:wrap;gap:12px;",
                  div(style = "flex: 1 1 520px; line-height: 1.45;",
                      tags$strong(icon("circle-info"), " Scope caution: "),
                      "GST tables cover registered firms only — just ", hl_asuse_val, " of India's ",
                      if (nrow(asuse_india_row) > 0) sprintf("%.2f crore", asuse_india_row$enterprises_total[1] / 1e7) else "8.39 crore",
                      " unincorporated enterprises (ASUSE 2025). Turnover-class shares also shift when thresholds change (e.g., goods threshold raised to Rs 40 lakh in 2019)."),
                  actionLink("d1_to_asuse", "Compare with all enterprises (ASUSE) \u2192",
                             style = "font-weight:700;color:#6D28D9;white-space:nowrap;flex-shrink:0;")
              ),
              tabBox(
                width = 12, id = "d1_tabs",
                tabPanel(
                  title = tagList(icon("layer-group"), " Turnover Slabs"),
                  div(class = "dash-header",
                      radioGroupButtons(
                        inputId = "d1_metric",
                        choices = c("Taxpayers", "Avg Invoices", "Cash Paid (Cr)"),
                        selected = "Taxpayers",
                        status = "default",
                        size = "normal"
                      ),
                      div(style = "display: flex; align-items: center; gap: 8px;",
                          icon("filter", style="color: #6b7280; font-size: 16px;"),
                          selectInput(
                            inputId = "d1_year",
                            label = NULL,
                            choices = NULL,
                            width = "180px"
                          )
                      )
                  ),
                  div(class = "kpi-container",
                      uiOutput("kpi1", style="flex: 1;"),
                      uiOutput("kpi2", style="flex: 1;"),
                      uiOutput("kpi3", style="flex: 1;"),
                      uiOutput("kpi4", style="flex: 1;")
                  ),
                  div(class = "chart-container",
                      div(class = "chart-title", textOutput("d1_chart_title_text")),
                      plotlyOutput("d1_bar_chart", height = "650px"),
                      chart_caption(
                        "The vast majority of total cash paid comes from the highest turnover brackets, despite them making up a fraction of the filer base.",
                        "Count / Rs Crore",
                        asof = textOutput("d1_asof", inline = TRUE),
                        source = "GST Statistics (gst.gov.in)",
                        plot_id = "d1_bar_chart",
                        chart_title = "Small Business Distribution by Turnover Slab",
                        csv_id = "d1_chart_csv"
                      ),
                      div(class = "page-export-bar",
                          uiOutput("d1_dl_ui")
                      )
                  ),
                  div(class = "chart-container", style = "margin-top: 20px;",
                      div(style = "display: flex; justify-content: space-between; align-items: center; margin-bottom: 15px;",
                          div(class = "chart-title", style = "margin-bottom: 0;", "Detailed Data")
                      ),
                      DTOutput("d1_data_table_exec")
                  )
                ),
                tabPanel(
                  title = tagList(icon("store"), " Composition Taxpayers"),
                  div(class = "kpi-container",
                      uiOutput("d1_comp_kpi1", style = "flex: 1;"),
                      uiOutput("d1_comp_kpi2", style = "flex: 1;"),
                      uiOutput("d1_comp_kpi3", style = "flex: 1;"),
                      uiOutput("d1_comp_kpi4", style = "flex: 1;")
                  ),
                  fluidRow(
                    column(6,
                           div(class = "chart-container",
                               div(class = "chart-title", "Composition Taxpayers & Share of Active Base (2019–2026)"),
                               plotlyOutput("d1_comp_trend_plot", height = "370px"),
                               chart_caption(
                                 "Composition taxpayers declined steadily from 13.90% of active taxpayers in Jun 2020 (17.12 lakh) to 8.11% in Jun 2026 and 7.88% in Aug 2026 (13.40 lakh).",
                                 "Count (Lakh) & Percentage (%)",
                                 asof = "31 Aug 2026",
                                 source = "GSTN Years of GST, 9 Years Report & Registration Statistics",
                                 plot_id = "d1_comp_trend_plot",
                                 chart_title = "Composition Taxpayers Share Over Time",
                                 csv_id = "d1_comp_trend_csv"
                               )
                           )
                    ),
                    column(6,
                           div(class = "chart-container",
                               div(class = "chart-title", "Quarterly Composition Returns & Cash Tax Paid (FY21–FY26)"),
                               plotlyOutput("d1_comp_qtr_plot", height = "370px"),
                               chart_caption(
                                 "Quarterly returns filed fell from 13.97 lakh (Q1 FY21) to 8.73 lakh (Q4 FY26), while quarterly cash paid rose from Rs 368 Cr to Rs 802 Cr and average tax per paying GSTIN more than doubled to Rs 11,397.",
                                 "Rs Crore & Taxpayers (Lakh)",
                                 asof = "Jan–Mar 2026",
                                 source = "GSTN 9 Years of GST Statistical Report (p. 28)",
                                 plot_id = "d1_comp_qtr_plot",
                                 chart_title = "Composition Quarterly Returns & Tax Paid",
                                 csv_id = "d1_comp_qtr_csv"
                               )
                           )
                    )
                  ),
                  div(class = "chart-container", style = "margin-top: 18px;",
                      div(style = "display:flex;justify-content:space-between;align-items:center;flex-wrap:wrap;gap:10px;margin-bottom:10px;",
                          div(class = "chart-title", style = "margin-bottom:0;", "State-wise Composition Taxpayers & Active Base Mix (as on 31 Aug 2026)"),
                          radioGroupButtons(
                            inputId = "d1_comp_state_mode",
                            choices = c("Share of State Active Base (%)" = "share", "Composition Count (Lakh)" = "count"),
                            selected = "share",
                            status = "default",
                            size = "sm"
                          )
                      ),
                      plotlyOutput("d1_comp_state_plot", height = "480px"),
                      chart_caption(
                        "Andhra Pradesh (17.20%), Nagaland (14.56%), Chhattisgarh (14.09%), Uttar Pradesh (12.66%), and Uttarakhand (12.44%) have the highest composition shares; UP leads by headcount (2.84 lakh).",
                        "Percentage (%) / Count",
                        asof = "31 Aug 2026",
                        source = "GSTN State-wise Registration Statistics (REGISTRATION.xlsx)",
                        plot_id = "d1_comp_state_plot",
                        chart_title = "State-wise Composition Taxpayers (Aug 2026)",
                        csv_id = "d1_comp_state_csv"
                      ),
                      h4("State-wise Registration Type Breakdown (31 Aug 2026)", style = "margin-top:18px;font-weight:700;color:#1F2933;"),
                      DTOutput("d1_comp_state_table")
                  )
                ),
                tabPanel(
                  title = tagList(icon("building"), " Constitution Split"),
                  div(class = "kpi-container",
                      uiOutput("d1_const_kpi1", style = "flex: 1;"),
                      uiOutput("d1_const_kpi2", style = "flex: 1;"),
                      uiOutput("d1_const_kpi3", style = "flex: 1;"),
                      uiOutput("d1_const_kpi4", style = "flex: 1;")
                  ),
                  fluidRow(
                    column(6,
                           div(class = "chart-container",
                               div(class = "chart-title", "Share of Taxpayers vs. Share of Cash GST Collection"),
                               plotlyOutput("d1_const_rev_plot", height = "440px"),
                               chart_caption(
                                 "Proprietorships comprise 79.9% of cumulative cash-paying taxpayers but 13.4% of cash collections; Public & Private Limited companies account for 7.0% of taxpayers and 63.0% of collections.",
                                 "Percentage (%)",
                                 asof = "30 Jun 2026 (up to Mar 2026 returns)",
                                 source = "GSTN 9 Years of GST Statistical Report (p. 26)",
                                 plot_id = "d1_const_rev_plot",
                                 chart_title = "Taxpayers vs Cash Collection Share by Constitution",
                                 csv_id = "d1_const_csv"
                               )
                           )
                    ),
                    column(6,
                           div(class = "chart-container",
                               div(class = "chart-title", "Female Representation by Constitution of Business (Mar 2026)"),
                               plotlyOutput("d1_const_gender_plot", height = "440px"),
                               chart_caption(
                                 "As on 31 Mar 2026, 23.5% of registered taxpayers (38.45 lakh of 1.63 crore) had >=1 female member and 15.4% (25.22 lakh) were all-female; LLP and Pvt Ltd firms have >50% >=1 female director/partner rates, while Proprietorships have 18.6% all-female ownership.",
                                 "Percentage (%)",
                                 asof = "31 Mar 2026",
                                 source = "GSTN Gender Based Analysis (Form REG-01)",
                                 plot_id = "d1_const_gender_plot",
                                 chart_title = "Female Participation by Constitution of Business",
                                 csv_id = "d1_const_gender_csv"
                               )
                           )
                    )
                  ),
                  div(class = "chart-container", style = "margin-top: 18px;",
                      div(class = "chart-title", "All 16 Constitutions: Active Registrations (Mar 2026), Gender Breakdown & Cumulative Cash Collection (Jun 2026)"),
                      DTOutput("d1_const_table")
                  )
                ),
                tabPanel(
                  title = tagList(icon("database"), " Registrations & Cash/ITC Scope"),
                 # div(style = "background:#EFF6FF;border-left:4px solid #2563EB;padding:14px 18px;margin-bottom:18px;border-radius:6px;font-size:13.5px;color:#1E3A8A;",
                    #  tags$h4(icon("circle-info"), " Data Availability Note: Cash vs. ITC Share & Gross New Registrations / Cancellations",
                     #         style = "margin-top:0;font-weight:700;color:#1E3A8A;"),
                    #  tags$ul(
                     #   style = "margin-bottom:0;padding-left:20px;",
                      #  tags$li(tags$strong("Net Active Taxpayer Stock Change (Shown Below): "),
                      #          "State-wise active taxpayer snapshots are verified across Jun 2023 (1.41 Cr), Jun 2024 (1.47 Cr), Jun 2025 (1.54 Cr), Jul 2026 (1.68 Cr), and Aug 2026 (1.70 Cr). Between Jun 2025 and Aug 2026, active registrations increased in most states (+16.49 lakh nationally across state jurisdictions)."),
                      #  tags$li(tags$strong("Gross New Registrations vs. Cancellations & Revocations (Awaiting Raw GSTN Table): "),
                         #       "The GSTN 9 Years Report displays a national monthly bar chart for Apr 2024–Jun 2026 (noting Rule 14A introduction in Nov 2025) without publishing the underlying state/monthly numerical table, and REGISTRATION.xlsx reports net active stock only. Once the raw GSTN monthly new-registration and cancellation table is supplied in ", tags$code("data/"), ", gross inflows and outflows will be added without estimation."),
                      #  tags$li(tags$strong("Cash vs. Input Tax Credit (ITC) Share (Awaiting Raw GSTN Ledger Split): "),
                          #      "Available turnover-slab and monthly revenue files report ", tags$em("Electronic Cash Ledger payments only"), " (Rs 16.61 lakh crore in FY 2025-26 across slabs) and exclude liability discharged via ITC. Once the GSTN Cash-vs-ITC payment split table is provided in ", tags$code("data/"), ", it will plug directly into this view.")
                     # )
                #  ),#
                  div(class = "chart-container",
                      div(style = "display:flex;justify-content:space-between;align-items:center;flex-wrap:wrap;gap:10px;margin-bottom:10px;",
                          div(class = "chart-title", style = "margin-bottom:0;", "State-wise Net Change in Active GST Taxpayers (Jun 2025 to Aug 2026)"),
                          radioGroupButtons(
                            inputId = "d1_reg_net_mode",
                            choices = c("Net % Change (Jun 25 → Aug 26)" = "pct", "Net Taxpayer Gain (Count)" = "diff"),
                            selected = "pct",
                            status = "default",
                            size = "sm"
                          )
                      ),
                      plotlyOutput("d1_reg_net_plot", height = "480px"),
                      chart_caption(
                        "Net change in active taxpayer stock by state/UT across official GSTN snapshots (excludes gross monthly cancellations/new grants not published in spreadsheet form).",
                        "Percentage (%) / Count",
                        asof = "31 Aug 2026 vs 30 Jun 2025",
                        source = "GSTN Registration Statistics (2023–2026 Snapshots)",
                        plot_id = "d1_reg_net_plot",
                        chart_title = "State Active Taxpayer Net Stock Change (Jun 2025 to Aug 2026)",
                        csv_id = "d1_reg_net_csv"
                      ),
                      h4("State-wise Active Taxpayer Stock Across Snapshots (Jun 2023 – Aug 2026)", style = "margin-top:18px;font-weight:700;color:#1F2933;"),
                      DTOutput("d1_reg_net_table")
                  )
                )
              )
      ),
      
      # ----------------------------------------------------
      # DASHBOARD 2: Revenue
      # ----------------------------------------------------
      tabItem(tabName = "dash2",
              div(style = "display: flex; justify-content: space-between; align-items: center; margin-bottom: 10px; flex-wrap: wrap; gap: 10px;",
                  div(
                    h2(class = "pg", style = "margin-bottom: 4px;", "Revenue"),
                    p(class = "lead2", style = "margin-bottom: 0;", "National picture of GST: gross and net collection, growth, ratios and the make-up of net revenue. All values in ", RS, " crore.")
                  )
              ),
              div(class = "lead-finding", "Total GST collections exhibit steady long-term growth with pronounced seasonal peaks consistently driven by financial year-end settlements in April."),
              tabBox(
                width = 12, id = "main",
                
                # ---------------- Tab 1 ----------------
                tabPanel("Indicator Values", icon = icon("chart-line"),
                         fluidRow(column(5, selectInput("ind1", "Choose an indicator", IND_CHOICES,
                                                        selected = "Domestic_CGST", width = "100%"))),
                         uiOutput("kpi1_dash2"),
                         tabsetPanel(type = "pills",
                                     tabPanel("Timeline",
                                              plotlyOutput("p1_timeline", height = 420),
                                              chart_caption("Collections exhibit steady long-term growth with consistent, pronounced peaks every April.", "Rs Crore",
                                                            asof = textOutput("d2_latest_asof", inline = TRUE), source = "GST Statistics (gst.gov.in)",
                                                            plot_id = "p1_timeline", chart_title = "Monthly GST Revenue Timeline", csv_id = "p1_timeline_csv")),
                                     tabPanel("Year Race",
                                              plotlyOutput("p1_race", height = 420),
                                              chart_caption("Comparing cumulative trajectories shows successive financial years consistently outperforming previous ones.", "Rs Crore",
                                                            asof = textOutput("d2_latest_asof", inline = TRUE), source = "GST Statistics (gst.gov.in)",
                                                            plot_id = "p1_race", chart_title = "Financial Year-wise Revenue Trajectory (Year Race)", csv_id = "p1_race_csv")),
                                     tabPanel("Heatmap Calendar",
                                              plotlyOutput("p1_heat", height = 300),
                                              chart_caption("Darker blue clusters clearly highlight the recurring seasonal revenue surges.", "Rs Crore",
                                                            asof = textOutput("d2_latest_asof", inline = TRUE), source = "GST Statistics (gst.gov.in)",
                                                            plot_id = "p1_heat", chart_title = "Monthly GST Revenue Heatmap Calendar", csv_id = "p1_heat_csv")),
                                     tabPanel("Table",
                                              br(),
                                              DTOutput("t1"),
                                              div(style = "text-align: right; margin-top: 15px;", uiOutput("t1_dl_ui")))
                         )
                ),
                
                # ---------------- Tab 2 ----------------
                tabPanel("YoY Growth", icon = icon("arrow-up"),
                         fluidRow(column(5, selectInput("ind2", "Choose an indicator", IND_CHOICES,
                                                        selected = "Domestic_CGST", width = "100%"))),
                         fluidRow(
                           column(4,
                                  plotlyOutput("p2_gauge", height = 230),
                                  chart_caption("Latest month YoY growth rate relative to prior month.", "Percentage (%)",
                                                asof = textOutput("d2_latest_asof", inline = TRUE), source = "GST Statistics (gst.gov.in)",
                                                plot_id = "p2_gauge", chart_title = "Latest Month YoY Revenue Growth Gauge", csv_id = "p2_gauge_csv")),
                           column(8, uiOutput("kpi2_dash2"))
                         ),
                         tabsetPanel(type = "pills",
                                     tabPanel("Growth Bars",
                                              plotlyOutput("p2_bars", height = 400),
                                              chart_caption("Year-over-year growth tracks post-pandemic stabilization and recurring economic momentum.", "Percentage (%)",
                                                            asof = textOutput("d2_latest_asof", inline = TRUE), source = "GST Statistics (gst.gov.in)",
                                                            plot_id = "p2_bars", chart_title = "Monthly YoY GST Revenue Growth", csv_id = "p2_bars_csv")),
                                     tabPanel("Growth Heatmap",
                                              plotlyOutput("p2_heat", height = 260),
                                              chart_caption("Greener cells indicate periods of robust economic expansion relative to the prior year.", "Percentage (%)",
                                                            asof = textOutput("d2_latest_asof", inline = TRUE), source = "GST Statistics (gst.gov.in)",
                                                            plot_id = "p2_heat", chart_title = "YoY Growth Heatmap Calendar", csv_id = "p2_heat_csv")),
                                     tabPanel("Who Grew Fastest?",
                                              fluidRow(column(4, selectInput("mon2", "Month", month_choices(if(nrow(long)>0) long$date[!is.na(long$yoy)] else as.Date(character())), width = "100%"))),
                                              plotlyOutput("p2_rank", height = 420),
                                              chart_caption("Identifies which specific tax component drove the most significant relative growth.", "Percentage (%)",
                                                            asof = textOutput("p2_rank_asof", inline = TRUE), source = "GST Statistics (gst.gov.in)",
                                                            plot_id = "p2_rank", chart_title = "Fastest Growing GST Revenue Components (YoY %)", csv_id = "p2_rank_csv")),
                                     tabPanel("Table",
                                              br(),
                                              DTOutput("t2"),
                                              div(style = "text-align: right; margin-top: 15px;", uiOutput("t2_dl_ui")))
                         )
                ),
                
                # ---------------- Tab 3 ----------------
                tabPanel("Ratios", icon = icon("percent"),
                         fluidRow(
                           column(5, selectInput("ratio3", "Choose a ratio", stats::setNames(names(RATIO_LABELS), RATIO_LABELS), width = "100%")),
                           column(3, selectInput("mon3", "Spotlight month", month_choices(ALL_DATES), width = "100%"))
                         ),
                         fluidRow(
                           column(4,
                                  plotlyOutput("p3_gauge", height = 230),
                                  chart_caption("Spotlight month ratio value vs prior year.", "Percentage (%)",
                                                asof = textOutput("p3_asof", inline = TRUE), source = "GST Statistics (gst.gov.in)",
                                                plot_id = "p3_gauge", chart_title = "Spotlight Month GST Ratio Gauge", csv_id = "p3_gauge_csv")),
                           column(8, uiOutput("kpi3_dash2"))
                         ),
                         tabsetPanel(type = "pills",
                                     tabPanel("Trend Over Time",
                                              plotlyOutput("p3_lolli", height = 400),
                                              chart_caption("The continuous trendline tracks how effectively gross collections are retained post-refunds.", "Percentage (%)",
                                                            asof = textOutput("d2_latest_asof", inline = TRUE), source = "GST Statistics (gst.gov.in)",
                                                            plot_id = "p3_lolli", chart_title = "GST Ratio Trend Over Time", csv_id = "p3_lolli_csv")),
                                     tabPanel("Comparison: Net / Gross",
                                              plotlyOutput("p3_bar_comp", height = 420),
                                              chart_caption("Directly compares retention rates between the current and previous year.", "Percentage (%)",
                                                            asof = textOutput("p3_asof", inline = TRUE), source = "GST Statistics (gst.gov.in)",
                                                            plot_id = "p3_bar_comp", chart_title = "Net / Gross Retention Ratio Comparison", csv_id = "p3_bar_comp_csv")),
                                     tabPanel("Heatmap Calendar",
                                              plotlyOutput("p3_heat", height = 300),
                                              chart_caption("Provides a macroscopic view of seasonal variations in refund intensity.", "Percentage (%)",
                                                            asof = textOutput("d2_latest_asof", inline = TRUE), source = "GST Statistics (gst.gov.in)",
                                                            plot_id = "p3_heat", chart_title = "GST Ratios Heatmap Calendar", csv_id = "p3_heat_csv")),
                                     tabPanel("Table",
                                              br(),
                                              DTOutput("t3"),
                                              div(style = "text-align: right; margin-top: 15px;", uiOutput("t3_dl_ui")))
                         )
                ),
                
                # ---------------- Tab 4 ----------------
                tabPanel("Share in Net Revenue", icon = icon("chart-pie"),
                         fluidRow(column(3, selectInput("mon4", "Spotlight month", month_choices(ALL_DATES), width = "100%"))),
                         tabsetPanel(type = "pills",
                                     tabPanel("Sunburst Breakdown",
                                              fluidRow(
                                                column(5, br(), uiOutput("sum4")),
                                                column(7, plotlyOutput("p4_sun", height = 470))
                                              ),
                                              chart_caption("IGST frequently dominates the net revenue pool due to heavy inter-state trade settlements.", "Rs Crore / %",
                                                            asof = textOutput("p4_asof", inline = TRUE), source = "GST Statistics (gst.gov.in)",
                                                            plot_id = "p4_sun", chart_title = "Net GST Revenue Breakdown (Sunburst)", csv_id = "p4_sun_csv")),
                                     tabPanel("Over Time",
                                              radioButtons("view4", NULL, c("Stacked bars" = "bar", "Separate lines" = "line"), inline = TRUE),
                                              plotlyOutput("p4_time", height = 420),
                                              chart_caption("Tracks the evolving composition of the total GST basket across different months.", "Percentage (%)",
                                                            asof = textOutput("d2_latest_asof", inline = TRUE), source = "GST Statistics (gst.gov.in)",
                                                            plot_id = "p4_time", chart_title = "Component Share in Net GST Revenue Over Time", csv_id = "p4_time_csv")),
                                     tabPanel("Table",
                                              br(),
                                              DTOutput("t4"),
                                              div(style = "text-align: right; margin-top: 15px;", uiOutput("t4_dl_ui")))
                         )
                ),
                
                # ---------------- Tab 5: Pre-GST ----------------
                tabPanel("Pre-GST Revenue", icon = icon("clock-rotate-left"),
                         fluidRow(
                           column(4, selectInput("pre_gst_state", "Select State/UT:",
                                                 choices = c("All States (Compare)", sort(pre_gst_data$`Name of State/UT`)),
                                                 selected = "All States (Compare)",
                                                 width = "100%")),
                           column(4,
                                  conditionalPanel(
                                    condition = "input.pre_gst_state == 'All States (Compare)'",
                                    selectInput("pre_gst_year", "Select Financial Year:",
                                                choices = pre_gst_years,
                                                selected = if(length(pre_gst_years) >= 4) pre_gst_years[4] else NULL,
                                                width = "100%")
                                  )
                           )
                         ),
                         fluidRow(
                           column(12,
                                  plotlyOutput("pre_gst_bar", height = 450),
                                  chart_caption("Pre-GST revenue collection by State/UT. Highlighting the fiscal capacity of states prior to the uniform tax rollout.", "Rs Crore",
                                                asof = textOutput("pre_gst_asof", inline = TRUE), source = "Pre-GST Fiscal Records",
                                                plot_id = "pre_gst_bar", chart_title = "Pre-GST Subsumed Tax Revenue by State/UT", csv_id = "pre_gst_bar_csv"),
                                  
                                  # --- DESCRIPTION BLOCK ---
                                  div(style = "font-size: 12.5px; color: #475569; margin-top: 5px; margin-bottom: 20px; line-height: 1.6; padding-left: 14px;",
                                      tags$strong("Rs. in crore"), tags$br(),
                                      tags$span(style = "font-weight: bold; font-size: 14px;", "*"), " Data not provided by State", tags$br(),
                                      tags$span(style = "font-weight: bold; font-size: 14px;", "*"), " Data has not been provided by the concerned State for the said period. Revenue from taxes subsumed in GST."
                                  )
                           )
                         ),
                         br(),
                         h4("Detailed State-wise Pre-GST Revenue (Rs Crore)", style="font-weight:600; margin-bottom:15px;"),
                         DTOutput("pre_gst_tbl"),
                         div(style = "text-align: right; margin-top: 15px;", downloadButton("pre_gst_dl", "Download CSV", class = "btn-default btn-sm"))
                )
              ),
              div(style = "text-align: right; margin-top: 10px;", uiOutput("d2_dl_ui")),
              tags$p(style = "color:#7f8c8d;font-size:12px; margin-top: 15px;", "Source: Goods and Services Tax Network")
      ),
      
      # ----------------------------------------------------
      # DASHBOARD 3: Trade (E-Way Bill Pulse)
      # ----------------------------------------------------
      tabItem(tabName = "dash3",
              h2("Trade", style = "color: #2C3E50; margin-bottom: 20px;"),
              div(class = "lead-finding", "Inter-state outward e-way bills underscore key regional manufacturing strongholds, while local bills actively mirror robust intra-state consumption and trade."),
              tabsetPanel(
                tabPanel("India at a glance",
                         br(),
                         p(class = "text-muted", "An e-way bill is a digital delivery slip, needed whenever goods worth over Rs 50,000 move. Counting these slips shows how India's trade is moving, state by state, month by month."),
                         uiOutput("eway_stats"),
                         br(),
                         
                         fluidRow(
                           column(12,
                                  box(width = NULL, title = "Are goods moving more over time?", status = "primary", solidHeader = TRUE,
                                      p(class = "text-muted small", "Monthly e-way bills: goods moved inside a state vs sent to another state. Note the sharp dip in April-May 2020 (lockdown)."),
                                      plotlyOutput("eway_trend_nat", height = 340),
                                      
                                      # --- UPDATED FINDING TEXT ---
                                      chart_caption("E-way bill volumes show a steady long-term increase, reflecting a mix of recovering supply chain velocity, expanding formalisation, and broader e-invoicing compliance.",
                                                    "Crore Bills", asof = if(length(eway_last$label)>0) eway_last$label else "Latest Month",
                                                    source = "GST Statistics (gst.gov.in)",
                                                    plot_id = "eway_trend_nat", chart_title = "National Monthly E-Way Bill Volumes", csv_id = "eway_trend_nat_csv")
                                  )
                           )
                         ),
                         fluidRow(
                           column(12,
                                  box(width = NULL, title = textOutput("eway_top_title"), status = "primary", solidHeader = TRUE,
                                      plotlyOutput("eway_top_states", height = 360),
                                      chart_caption("A handful of heavy manufacturing and consuming states consistently dominate national logistics.",
                                                    "Lakh Bills", asof = if(length(eway_last$label)>0) eway_last$label else "Latest Month",
                                                    source = "GST Statistics (gst.gov.in)",
                                                    plot_id = "eway_top_states", chart_title = "Top 10 States by E-Way Bill Volume", csv_id = "eway_top_states_csv")
                                  )
                           )
                         )
                ),
                tabPanel("State map explorer",
                         br(),
                         fluidRow(
                           column(12,
                                  box(width = NULL,
                                      fluidRow(
                                        column(5, selectInput("eway_met", "Show me:", choices = setNames(names(eway_M), vapply(eway_M, \(m) m$lab, "")), width = "100%")),
                                        column(7, sliderTextInput("eway_t", "Month:", choices = eway_months, selected = if(length(eway_months)>0) eway_months[eway_N] else NULL, width = "100%", animate = animationOptions(interval = 400, loop = FALSE, playButton = HTML("<i class='fa fa-play'></i> Play"), pauseButton = HTML("<i class='fa fa-pause'></i> Pause"))))
                                      ),
                                      textOutput("eway_mean")
                                  )
                           )
                         ),
                         
                         
                         fluidRow(
                           column(7,
                                  box(width = NULL, status = "info", solidHeader = TRUE, title = "Geographical Distribution",
                                      plotlyOutput("eway_map", height = 520),
                                      chart_caption("Inward vs outward flow ratios classify states as primarily producing or consuming economies.",
                                                    "Ratio / Lakhs / Count", asof = textOutput("eway_asof", inline = TRUE),
                                                    source = "GST Statistics (gst.gov.in)",
                                                    plot_id = "eway_map", chart_title = "State-wise E-Way Bill Tile Map", csv_id = "eway_map_csv")
                                  )
                           ),
                           column(5,
                                  box(width = NULL, status = "warning", solidHeader = TRUE, title = textOutput("eway_sn"),
                                      uiOutput("eway_say"),
                                      br(),
                                      strong(textOutput("eway_ct")),
                                      plotlyOutput("eway_trend_st", height = 230),
                                      chart_caption("State-level supply chain activity generally mirrors the broader national baseline.",
                                                    "Metric Specific", asof = textOutput("eway_asof2", inline = TRUE),
                                                    source = "GST Statistics (gst.gov.in)",
                                                    plot_id = "eway_trend_st", chart_title = "State vs National E-Way Bill Trend", csv_id = "eway_trend_st_csv"),
                                      br(),
                                      strong(textOutput("eway_ct3")),
                                      plotlyOutput("eway_index_st", height = 230),
                                      chart_caption("Tracks whether a state's internal trade share is accelerating or decelerating compared to the national average.",
                                                    "Index (Base 100)", asof = textOutput("eway_asof3", inline = TRUE),
                                                    source = "GST Statistics (gst.gov.in)",
                                                    plot_id = "eway_index_st", chart_title = "State Local-Trade Share Index (Base 100)", csv_id = "eway_index_st_csv")
                                  )
                           )
                         )
                )
              ),
              
              
              div(class = "page-export-bar", uiOutput("d3_dl_ui")),
              div(class = "text-muted small p-3 mt-4", style="border-top: 1px solid #ddd;",
                  "Source: GST Network public statistics (gst.gov.in/download/gststatistics). Values in Rs; 1 lakh = 1,00,000; 1 crore = 1,00,00,000. ",
                  "'Local' = intra-state bills; 'cross-state' = inter-state outward bills. The index uses the first available month (Jul 2018) as 100.")
      ),
      
      # ----------------------------------------------------
      # DASHBOARD 4: Compliance (GSTR Module Integration)
      # ----------------------------------------------------
      tabItem(
        tabName = "dash4",
        fluidRow(
          column(
            12,
            h2("Compliance", style = "color: #2C3E50;"),
            div(class = "lead-finding", "While overall filing health remains strong, a persistent gap between 'eligible' and 'on-time' filers highlights ongoing challenges with early compliance."),
            
            p("Filing health is total returns filed divided by taxpayers eligible to file. On-time share is returns filed by the due date divided by taxpayers eligible to file.")
          )
        ),
        gstrExplorerUI("gstrx", gst_list)
      ),
      
      # ----------------------------------------------------
      # DASHBOARD 5: State Profiles (GST as % of GSDP)
      # ----------------------------------------------------
      tabItem(
        tabName = "dash5",
        tags$head(tags$style(HTML("
          .d5-dash .leaflet-container { background: #e8eef4; }
          .d5-dash .big-num { font-size: 54px; font-weight: 700; color: #d94801; line-height: 1; }
          .d5-dash .big-sub { font-size: 16px; color: #333; margin-top: 4px; }
          .d5-dash .pill { display: inline-block; padding: 3px 10px; border-radius: 12px;
                  font-size: 13px; color: #fff; margin-top: 8px; }
          .d5-dash .note { font-size: 13px; color: #444; }
          .d5-dash .box-title { font-weight: 600; }
        "))),
        div(class = "d5-dash",
            fluidRow(
              column(12,
                     h2("State Profiles", style = "color: #2C3E50; margin-bottom: 20px;"),
                     div(class = "lead-finding", "States acting as major transit and manufacturing hubs collect a significantly larger share of GST relative to their own economic size.")
              )
            ),
            fluidRow(
              box(width = 12, status = "primary", solidHeader = FALSE,
                  fluidRow(
                    column(4, selectInput("d5_state", "Spotlight a state (or click the map)",
                                          choices = sort(df5$State), selected = if("Maharashtra" %in% df5$State) "Maharashtra" else NULL)),
                    column(8, radioButtons("d5_metric", "Colour the map by",
                                           choices = c("GST as % of GSDP" = "pct",
                                                       "Total GST collected"      = "total",
                                                       "Share from inter-state trade (IGST)" = "igst",
                                                       "ASUSE GST-registered (%)" = "asuse_gst",
                                                       "Taxpayers per 1,000 enterprises" = "per_1000"),
                                           selected = "pct", inline = TRUE))
                  )
              )
            ),
            fluidRow(
              valueBoxOutput("d5_vb_nat", width = 3),
              valueBoxOutput("d5_vb_hi",  width = 3),
              valueBoxOutput("d5_vb_lo",  width = 3),
              valueBoxOutput("d5_vb_cnt", width = 3)
            ),
            fluidRow(
              box(title = "Where does GST weigh most on the economy?", width = 7,
                  solidHeader = TRUE, status = "primary",
                  leafletOutput("d5_map", height = 560),
                  chart_caption("States acting as major transit and manufacturing hubs collect a disproportionately larger share of GST relative to their GSDP.",
                                "Percentage (%) / Rs Crore", asof = STATE_GSDP_YEAR,
                                source = "GST Statistics, MoSPI, and State Economic Surveys",
                                png_id = "d5_map_png", csv_id = "d5_map_csv", chart_title = "State-wise GST Profile Map")),
              box(title = "State spotlight", width = 5, solidHeader = TRUE, status = "warning",
                  uiOutput("d5_spot_text"),
                  tags$p(class = "note", style = "margin-top: 20px; font-weight: 600;", "Revenue Breakdown:"),
                  plotlyOutput("d5_mix_spotlight", height = "100px"),
                  chart_caption("Breaks down state-specific revenue to show reliance on internal consumption (CGST/SGST) versus external trade (IGST).",
                                "Percentage (%)", asof = STATE_GSDP_YEAR,
                                source = "GST Statistics (gst.gov.in)",
                                plot_id = "d5_mix_spotlight", chart_title = "State GST Revenue Mix (CGST / SGST / IGST)", csv_id = "d5_mix_csv"),
                  tags$p(class = "note", "CGST & SGST reflect internal consumption. IGST reflects inter-state trade & imports."))
            ),
            fluidRow(
              column(12, h3("Explore the pattern", style = "font-weight: 600; color: #2C3E50; margin-top: 10px; margin-bottom: 15px;"))
            ),
            fluidRow(
              tabBox(width = 12, id = "d5_tabs",
                     tabPanel("Who contributes (treemap)",
                              tags$p(class = "note",
                                     "Box size = how many rupees of GST the state collects. ",
                                     "Box colour = GST as % of its own GSDP. Big and dark means big and GST-heavy."),
                              plotlyOutput("d5_tree", height = "600px"),
                              chart_caption("Large economies drive absolute volume, while transit states show high GST density relative to their size.",
                                            "Rs Crore / Percentage (%)", asof = STATE_GSDP_YEAR,
                                            source = "GST Statistics, MoSPI, and State Economic Surveys",
                                            plot_id = "d5_tree", chart_title = "State GST Collection & GSDP Share Treemap", csv_id = "d5_tree_csv")),
                     tabPanel("Data table",
                              br(), DTOutput("d5_tbl"),
                              div(class = "page-export-bar",
                                  uiOutput("d5_dl_ui"),
                                  downloadButton("d5_page_long_dl", tagList(icon("download"), " Download Page Long-Format CSV"), class = "btn-default btn-sm")))
              )
            ),
            div(class = "page-export-bar", style = "margin-bottom: 14px;",
                downloadButton("d5_page_long_dl_bottom", tagList(icon("download"), " Download Page Long-Format CSV"), class = "btn-primary btn-sm")),
            fluidRow(
              box(title = "How to read this section", width = 6, collapsible = TRUE, collapsed = TRUE,
                  status = "info", solidHeader = TRUE,
                  tags$ul(
                    tags$li(tags$b("The number: "), "GST collected in the state divided by the state's GSDP, expressed as a percentage. ",
                            "It answers: what portion of the state's total economic output is collected as GST?"),
                    tags$li(tags$b("Higher is not automatically better: "),
                            "GST is booked where a business is registered, not always where goods are consumed. ",
                            "Head offices, ports and trading hubs can look high; consuming states can look low.")
                  )),
              box(title = "Data Caveats & Limitations", width = 6, collapsible = TRUE, collapsed = TRUE,
                  status = "warning", solidHeader = TRUE,
                  tags$ul(
                    tags$li(tags$b("GSDP Estimates: "), "Gross State Domestic Product (GSDP) figures for the latest financial years are often Provisional or Quick Estimates and are subject to revision by MoSPI."),
                    tags$li(tags$b("Port States Bias: "), "IGST on imports is collected at the port of entry. Coastal states with major commercial ports (e.g., Maharashtra, Gujarat) often show disproportionately higher total GST collections."),
                    tags$li(tags$b("Headquarter Effect: "), "Many large corporate entities remit taxes from their registered head office locations, skewing collections toward financial hubs despite consumption occurring nationwide.")
                  ))
            )
        )
      ),
      
      # ----------------------------------------------------
      # DASHBOARD 6: Council tracker (Live News, GST Council Updates)
      # ----------------------------------------------------
      tabItem(
        tabName = "dash6",
        fluidRow(
          column(
            12,
            div(
              style = "display: flex; justify-content: space-between; align-items: center; margin-bottom: 15px; flex-wrap: wrap; gap: 10px;",
              div(
                h2("Council Tracker", style = "margin: 0; color: #2C3E50; font-weight: 700;"),
                p(style = "margin: 4px 0 0 0; color: #64748B;",
                  "Real-time media feeds, GST Council resolutions, and macroeconomic policy research.")
              ),
              div(
                style = "display: flex; gap: 10px; align-items: center;",
                actionButton("d6_refresh", " Refresh Feeds", icon = icon("sync-alt"), class = "btn-primary btn-sm"),
                selectInput("d6_news_limit", NULL, choices = c("Show 5" = 5, "Show 10" = 10, "Show 15" = 15, "Show 20" = 20), selected = 10, width = "120px")
              )
            )
          )
        ),
        
        fluidRow(
          # Left Column: News & Council Tabs
          column(
            7,
            box(
              width = NULL,
              status = "primary",
              solidHeader = TRUE,
              title = span(icon("newspaper", style = "margin-right: 6px;"), "Media & Council Feeds"),
              tabsetPanel(
                id = "d6_news_tabs",
                type = "pills",
                tabPanel(
                  title = span(icon("bolt", style = "color: #E67E22;"), "Latest Headlines"),
                  br(),
                  div(style = "margin-bottom: 10px;",
                      textInput("d6_search_general", NULL, placeholder = "Filter headlines by keyword (e.g. rate, MSME, real estate)...", width = "100%")),
                  uiOutput("d6_general_feed")
                ),
                tabPanel(
                  title = span(icon("landmark", style = "color: #27AE60;"), "GST Council Desk"),
                  br(),
                  div(style = "margin-bottom: 10px;",
                      textInput("d6_search_council", NULL, placeholder = "Filter Council news (e.g. 54th meeting, rate cuts)...", width = "100%")),
                  p(style = "font-size: 12px; color: #64748B;",
                    "Tracks Council deliberations, Fitment Committee recommendations, and ministerial consensus."),
                  uiOutput("d6_council_feed")
                ),
                tabPanel(
                  title = span(icon("scroll", style = "color: #8E44AD;"), "CBIC & Portal Directives"),
                  br(),
                  uiOutput("d6_directives_feed")
                )
              )
            ),
            div(style = "text-align: right; margin-top: 15px;", uiOutput("d6_dl_ui"))
          ),
          
          # Right Column: Policy Research & Working Papers
          column(
            5,
            box(
              width = NULL,
              status = "info",
              solidHeader = TRUE,
              title = span(icon("book-open", style = "margin-right: 6px;"), "Policy & Economic Research"),
              p(style = "font-size: 13px; color: #475569; margin-bottom: 15px;",
                "Empirical evaluations of GST revenue buoyancy, formalization, and state-level impacts."),
              uiOutput("d6_research_feed"),
              hr(style = "margin: 15px 0;"),
              h5(style = "font-weight: 700; color: #1E293B;", "Key Policy Repositories"),
              div(
                style = "display: flex; flex-direction: column; gap: 8px;",
                tags$a(href = "https://gstcouncil.gov.in/meetings", target = "_blank", class = "btn btn-default btn-sm text-left",
                       icon("external-link-alt"), " GST Council Secretariat - Meeting Minutes & Agendas"),
                tags$a(href = "https://www.nipfp.org.in/", target = "_blank", class = "btn btn-default btn-sm text-left",
                       icon("external-link-alt"), " National Institute of Public Finance and Policy (NIPFP)"),
                tags$a(href = "https://prsindia.org/", target = "_blank", class = "btn btn-default btn-sm text-left",
                       icon("external-link-alt"), " PRS Legislative Research - Tax & Fiscal Policy Reports"),
                tags$a(href = "https://cbic-gst.gov.in/cbec-portal-ui/", target = "_blank", class = "btn btn-default btn-sm text-left",
                       icon("external-link-alt"), " CBIC GST Law & Procedure Portal")
              )
            )
          )
        )
      ),
      
      # ----------------------------------------------------
      # DASHBOARD 8: Minute Reader (Integrated Module)
      # ----------------------------------------------------
      tabItem(
        tabName = "dash8",
        fluidRow(
          column(12,
                 h2("Minute Reader & Council Decisions", style = "color: #2C3E50; margin-bottom: 20px;"),
                 div(class = "lead-finding", "Analyze GST Council minute books, track major decisions, and visualize state-level consensus over time.")
          )
        ),
        fluidRow(
          tabBox(
            width = 12, id = "d8_master_tabs", selected = "GST Council Minute Reader",   # [MINUTE READER] opens on the report
            # [MINUTE READER] ------------------------------------------------
            tabPanel("GST Council Minute Reader", icon = icon("book-open"),
                     div(style = "display:flex;justify-content:space-between;align-items:center;flex-wrap:wrap;gap:8px;margin:6px 0 10px;",
                         p(style = "margin:0;color:#475569;font-size:13px;",
                           "48 published minutes (M1 to M51, Sep 2016 to Aug 2023): theme heatmap, small-business intensity, word clouds, state attribution, keyword-in-context search and the decision trail."),
                         if (!is.null(MR_URL)) span(
                           tags$a(href = MR_URL, target = "_blank", class = "btn btn-default btn-sm", icon("up-right-from-square"), " Open full screen"),
                           tags$a(href = MR_URL, download = "GST_Council_Minute_Reader.html", class = "btn btn-default btn-sm", icon("download"), " Download report"))),
                     if (!is.null(MR_URL)) {
                       tags$iframe(id = "minute_reader_frame", src = MR_URL, class = "minute-reader-frame",
                                   title = "GST Council Minute Reader", onload = "gstFitMinuteReader(this)")
                     } else {
                       div(style = "background:#FFFBEB;border:1px solid #FCD34D;color:#78350F;border-radius:6px;padding:12px 14px;font-size:14px;",
                           tags$b("Minute Reader file not found. "),
                           "Put GST_Council_Minute_Reader.html anywhere inside the app folder (for example in www/) and restart the app. ",
                           "Folders searched: ", tags$code(paste(MR_SEARCHED, collapse = ", ")), ".")
                     },
                     chart_caption("Attention to small business comes in bursts (M29, M32) and centres on composition, thresholds and late fees; Bihar, Kerala, West Bengal, Delhi and Chhattisgarh raise it most.",
                                   "Mentions per 10,000 words / speaker turns",
                                   source = "GST Council minutes (M1-M51; M25, M28 and M35 missing)")
            ),
            # [/MINUTE READER] -----------------------------------------------
            tabPanel("Council Analytics", icon = icon("chart-pie"),
                     if (COUNCIL_MODULE_OK) {
                       councilTrackerUI("council", council_data)
                     } else if (!is.null(MR_DATA)) {
                       # [MINUTE READER] built-in analytics from the Minute Reader data
                       tagList(
                         br(),
                         fluidRow(
                           column(12,
                                  h4("How much each meeting talked about small taxpayers", style = "font-weight:600;"),
                                  p(class = "text-muted", "Small business & MSME plus composition & threshold mentions, per 10,000 words of each meeting's minutes."),
                                  plotlyOutput("d8_ca_sb", height = "360px"),
                                  chart_caption("Attention to small business comes in bursts: it peaks at M29 (special MSME meeting) and M32 (threshold Rs 40 lakh, composition Rs 1.5 crore), then stays low.",
                                                "Mentions per 10,000 words", asof = "M1-M51 (Sep 2016 - Aug 2023)", source = "GST Council minutes (M1-M51)",
                                                plot_id = "d8_ca_sb", chart_title = "Small-Business Mentions Across GST Council Meetings", csv_id = "d8_ca_sb_csv"))
                         ),
                         fluidRow(
                           column(6,
                                  h4("Which states raised small-business issues", style = "font-weight:600;"),
                                  plotlyOutput("d8_ca_states", height = "480px"),
                                  chart_caption("Bihar, Kerala, West Bengal, Delhi and Chhattisgarh raise small-business issues most often.",
                                                "Speaker turns on small business", asof = "M1-M51 (Sep 2016 - Aug 2023)", source = "GST Council minutes (M1-M51)",
                                                plot_id = "d8_ca_states", chart_title = "States Raising Small-Business Issues in Council Minutes", csv_id = "d8_ca_states_csv")),
                           column(6,
                                  h4("Most frequent phrases in small-business passages", style = "font-weight:600;"),
                                  plotlyOutput("d8_ca_terms", height = "480px"),
                                  chart_caption("The agenda is about thresholds and filing costs: composition scheme, annual turnover, turnover threshold and late fee lead.",
                                                "Mentions", asof = "M1-M51 (Sep 2016 - Aug 2023)", source = "GST Council minutes (M1-M51)",
                                                plot_id = "d8_ca_terms", chart_title = "Top Phrases in Small-Business Council Passages", csv_id = "d8_ca_terms_csv"))
                         )
                       )
                     } else {
                       p("Council analytics need either R/council_module.R or the GST_Council_Minute_Reader.html file in the app folder.")
                     }
            ),
            tabPanel("Native Explorer", icon = icon("file-alt"),
                     fluidRow(
                       box(
                         width = 12, status = "primary", solidHeader = FALSE,
                         fluidRow(
                           column(4, selectInput("d8_meeting_filter", "Select Meeting Number:",
                                                 choices = c("All", as.character(available_meetings)), selected = "All")),
                           column(4, selectInput("d8_category_filter", "Decision Category:",
                                                 choices = c("All", as.character(available_themes)), selected = "All")),
                           column(4, textInput("d8_search_keyword", "Search Keywords:", placeholder = "e.g., MSME, input tax..."))
                         )
                       )
                     ),
                     fluidRow(
                       valueBoxOutput("d8_kpi_meetings", width = 4),
                       valueBoxOutput("d8_kpi_decisions", width = 4),
                       valueBoxOutput("d8_kpi_states", width = 4)
                     ),
                     fluidRow(
                       column(12,
                              tabBox(
                                width = 12, id = "d8_native_tabs",
                                tabPanel(
                                  title = span(icon("table"), " Decision Tracker"),
                                  br(),
                                  DTOutput("d8_decisions_tbl"),
                                  div(style = "text-align: right; margin-top: 15px;", downloadButton("d8_dl_decisions", "Download Decisions", class = "btn-primary btn-sm"))
                                ),
                                tabPanel(
                                  title = span(icon("map"), " Theme-by-Meeting Heatmap"),
                                  br(),
                                  p(class = "text-muted", "Visual representation of thematic mentions across meetings."),
                                  plotlyOutput("d8_heatmap_plot", height = "600px"),
                                  chart_caption("Tracks thematic intensity across published GST Council meeting minutes.",
                                                "Mentions / Rate", asof = "M1-M51 (Sep 2016 - Aug 2023)", source = "GST Council minutes (M1-M51)",
                                                plot_id = "d8_heatmap_plot", chart_title = "GST Council Theme-by-Meeting Heatmap", csv_id = "d8_heatmap_csv")
                                )
                              )
                       )
                     ),
                     div(class = "page-export-bar", style = "margin-top: 10px;",
                         downloadButton("d8_page_long_dl", tagList(icon("download"), " Download Page Long-Format CSV"), class = "btn-primary btn-sm"))
            )
          )
        )
      ),
      
      # ----------------------------------------------------
      # DASHBOARD 7: Data and methods (Literature & Research)
      # ----------------------------------------------------
      tabItem(
        tabName = "dash7",
        fluidRow(
          column(
            12,
            h2("Research & Literature", style = "color: #2C3E50;"),
            p("A curated repository of seminal research papers, policy analyses, and working papers regarding the Goods and Services Tax in India and globally.")
          )
        ),
        fluidRow(
          column(
            12,
            box(
              width = NULL,
              status = "primary",
              solidHeader = TRUE,
              title = span(icon("book-reader"), " Research Database"),
              DTOutput("d7_literature_table")
            )
          )
        )
      ),
      
      # ----------------------------------------------------
      # DASHBOARD 10: Enterprise coverage (ASUSE)
      # ----------------------------------------------------
      tabItem(tabName = "dash10",
              h2("Enterprise coverage (ASUSE)", style = "color: #2C3E50; margin-bottom: 16px;"),
              div(class = "lead-finding", textOutput("cov_lead_finding", inline = TRUE)),
              div(style = "background:#F0F9FA;border-left:4px solid #0F8B8D;padding:11px 15px;margin-bottom:16px;border-radius:4px;font-size:13px;color:#334155;",
                  tags$b(""),
                  "GST records only show businesses that have a GST number. To see the full picture of India's small and informal businesses- who stays outside GST, and whether registered firms have more workers and higher output-we use MoSPI's ASUSE 2025 survey (Jan–Dec 2025)."),
              if (is.null(asuse_df)) {
                div(class = "callout callout-warning",
                    h4("ASUSE Summary Data Missing"),
                    p("Run Asuse/build_asuse_summaries.py to generate data/asuse_coverage.csv."))
              } else tagList(
                box(width = 12, status = "primary", solidHeader = FALSE,
                    fluidRow(
                      column(3, selectInput("cov_round", "Survey round",
                                            choices = sort(unique(asuse_df$survey_round), decreasing = TRUE),
                                            width = "100%")),
                      column(3, selectInput("cov_state", "State / UT",
                                            choices = c("All India", sort(setdiff(unique(asuse_df$state), "All India"))),
                                            selected = "All India", width = "100%")),
                      column(6, radioButtons("cov_dim", "Group businesses by",
                                             choices = c("Size (Workers)", "Enterprise Type", "Sector", "Area", "Ownership"),
                                             selected = "Size (Workers)", inline = TRUE))
                    )
                ),
                fluidRow(
                  valueBoxOutput("cov_vb_ent", width = 3),
                  valueBoxOutput("cov_vb_pct", width = 3),
                  valueBoxOutput("cov_vb_wpe", width = 3),
                  valueBoxOutput("cov_vb_gva", width = 3)
                ),
                tabBox(width = 12, id = "cov_tabs",
                       tabPanel("Coverage, Size & Productivity", icon = icon("chart-bar"),
                                br(),
                                fluidRow(
                                  column(12,
                                         box(width = NULL, status = "primary", solidHeader = TRUE,
                                             title = "How many small businesses are registered under GST?",
                                             fluidRow(
                                               column(6, p(class = "text-muted small", textOutput("cov_share_note", inline = TRUE))),
                                               column(6, div(style = "text-align:right;",
                                                             radioButtons("cov_share_mode", NULL,
                                                                          choices = c("GST Rate in Group (%)" = "pct",
                                                                                      "Share of All GST Firms (%)" = "comp",
                                                                                      "Business Count" = "cnt"),
                                                                          selected = "pct", inline = TRUE)))
                                             ),
                                             plotlyOutput("cov_share", height = "350px"),
                                             chart_caption(textOutput("cov_share_find", inline = TRUE),
                                                           "% of businesses / Weighted business count",
                                                           asof = "ASUSE 2025 (Jan–Dec 2025)",
                                                           source = "MoSPI ASUSE 2025 (unit-level, weighted)",
                                                           plot_id = "cov_share", chart_title = "Small Business GST Registration Coverage",
                                                           csv_id = "cov_share_dl", citation = ASUSE_CITATION)
                                         )
                                  )
                                ),
                                fluidRow(
                                  column(6,
                                         box(width = NULL, status = "info", solidHeader = TRUE,
                                             title = "How many people work in each business? (GST vs Non-GST)",
                                             plotlyOutput("cov_wpe", height = "340px"),
                                             chart_caption(textOutput("cov_wpe_find", inline = TRUE),
                                                           "Average workers per business",
                                                           asof = "ASUSE 2025 (Jan–Dec 2025)",
                                                           source = "MoSPI ASUSE 2025 (Block 8, item 789)",
                                                           plot_id = "cov_wpe", chart_title = "Average Workers per Business (GST vs Non-GST)",
                                                           csv_id = "cov_wpe_dl", citation = ASUSE_CITATION)
                                         )
                                  ),
                                  column(6,
                                         box(width = NULL, status = "info", solidHeader = TRUE,
                                             title = "Annual value added per worker (GST vs Non-GST)",
                                             plotlyOutput("cov_gva", height = "340px"),
                                             chart_caption(textOutput("cov_gva_find", inline = TRUE),
                                                           "Rs per worker per year (annualized)",
                                                           asof = "ASUSE 2025 (Jan–Dec 2025)",
                                                           source = "MoSPI ASUSE 2025 (Block 7 GVA, item 769/779)",
                                                           plot_id = "cov_gva", chart_title = "Annual Value Added per Worker (GST vs Non-GST)",
                                                           csv_id = "cov_gva_dl", citation = ASUSE_CITATION)
                                         )
                                  )
                                ),
                                fluidRow(
                                  column(12,
                                         box(width = NULL, status = "primary", solidHeader = TRUE,
                                             title = "Detailed Numbers Table",
                                             DTOutput("cov_tbl"),
                                             div(class = "page-export-bar",
                                                 downloadButton("cov_all_dl", tagList(icon("download"), " Download Page Long-Format CSV"), class = "btn-primary btn-sm"))
                                         )
                                  )
                                )
                       ),
                       tabPanel("State-by-State Coverage & GST Reach", icon = icon("map-marked-alt"),
                                br(),
                                fluidRow(
                                  column(5, selectInput("cov_st_metric", "Show on India map & state chart",
                                                        choices = c("Share of Small Businesses with GST (%)" = "asuse_pct",
                                                                    "GST Taxpayers per 1,000 Small Businesses" = "per_1000",
                                                                    "Annual Value Added per Worker -GST Firms (Rs)" = "gva_reg",
                                                                    "Average Workers per Business -GST Firms" = "wpe_reg"),
                                                        selected = "asuse_pct", width = "100%")),
                                  column(7, p(class = "text-muted small", style = "margin-top: 22px;",
                                              "Click any state on the India map to filter this page by that state. Compares MoSPI ASUSE survey estimates of GST-registered small businesses with active GSTR-3B taxpayers per 1,000 small businesses."))
                                ),
                                fluidRow(
                                  column(7,
                                         box(width = NULL, status = "primary", solidHeader = TRUE,
                                             title = "India Map: Small Business GST Coverage by State",
                                             leafletOutput("cov_state_map", height = "560px"),
                                             div(style = "display:flex;justify-content:space-between;align-items:center;margin-top:10px;flex-wrap:wrap;gap:8px;",
                                                 span(class = "text-muted small", "Hover over a state for details; click a state to filter this page."),
                                                 div(class = "chart-export-bar",
                                                     downloadButton("cov_state_map_csv", tagList(icon("file-csv"), " Map CSV"), class = "btn-default btn-xs"),
                                                     downloadButton("cov_map_download", tagList(icon("image"), " Download Map (PNG)"), class = "btn-default btn-xs")))
                                         )
                                  ),
                                  column(5,
                                         box(width = NULL, status = "info", solidHeader = TRUE,
                                             title = "State Ranking",
                                             plotlyOutput("cov_state_bar", height = "600px"),
                                             chart_caption(textOutput("cov_state_find", inline = TRUE),
                                                           "% with GST / Taxpayers per 1,000 / Rs / Workers",
                                                           asof = "ASUSE 2025 & Latest GSTR-3B",
                                                           source = "MoSPI ASUSE 2025 & GSTN GSTR-3B",
                                                           plot_id = "cov_state_bar", chart_title = "State Ranking: Small Business GST Coverage & Reach",
                                                           csv_id = "cov_state_dl", citation = ASUSE_CITATION)
                                         )
                                  )
                                ),
                                br(),
                                DTOutput("cov_state_tbl"),
                                div(class = "page-export-bar",
                                    downloadButton("cov_state_page_long_dl", tagList(icon("download"), " Download Page Long-Format CSV"), class = "btn-primary btn-sm"))
                       ),
                       tabPanel("Digital & Formalization Profile", icon = icon("laptop"),
                                br(),
                                p(class = "text-muted",
                                  "Compares GST-registered and unregistered small businesses on internet use, other government registrations, and day-to-day business challenges."),
                                plotlyOutput("cov_form_chart", height = "400px"),
                                chart_caption(textOutput("cov_form_find", inline = TRUE),
                                              "% of businesses within each group",
                                              asof = "ASUSE 2025 (Jan–Dec 2025)",
                                              source = "MoSPI ASUSE 2025 (Block 2)",
                                              plot_id = "cov_form_chart", chart_title = "Digital & Formalization Profile (GST vs Non-GST)",
                                              csv_id = "cov_form_dl", citation = ASUSE_CITATION)
                       )
                ),
                fluidRow(
                  box(title = "How to read this page", width = 6, collapsible = TRUE, collapsed = TRUE,
                      status = "info", solidHeader = TRUE,
                      tags$ul(
                        tags$li(tags$b("What the survey covers: "), "ASUSE 2025 tracks 8.39 crore small, unincorporated non-farm businesses (shops, workshops, transport, and local services) using official survey weights."),
                        tags$li(tags$b("GST Rate vs Composition: "), "'GST Rate in Group (%)' shows how many out of 100 businesses in a single group have GST (bars do not add to 100%). 'Share of All GST Firms (%)' shows how all GST-registered firms split across groups (bars add up to 100%)."),
                        tags$li(tags$b("Own-Account vs Hired-Worker firms: "), "Own Account Enterprises (OAEs) are run by the owner/family with no regular hired staff; Establishments hire at least one regular worker.")
                      )),
                  box(title = "Things to keep in mind", width = 6, collapsible = TRUE, collapsed = TRUE,
                      status = "warning", solidHeader = TRUE,
                      tags$ul(
                        tags$li(tags$b("Corporate firms are separate: "), "ASUSE covers unincorporated businesses only -it excludes private/public companies and large factories under the Factories Act, which is why total GSTN taxpayers are higher than ASUSE's GST count."),
                        tags$li(tags$b("Annual value added (GVA): "), "Gross Value Added (sales/receipts minus input costs) is scaled to a full year using how many months each business operated."),
                        tags$li(tags$b("Small Union Territories: "), "Smaller UTs such as Lakshadweep and Ladakh have smaller survey samples, so treat extreme state ratios cautiously.")
                      ))
                )
              )
      ),
      
      # ----------------------------------------------------
      # DASHBOARD 9: Data and methods (Dictionary, Change Log, Full Download)
      # ----------------------------------------------------
      tabItem(tabName = "dash9",
              h2("Data and methods", style = "color: #2C3E50; margin-bottom: 12px;"),
              p(class = "text-muted", "Review standardized indicator definitions, track dataset updates, and download the compiled master database (CSV or complete ZIP package with Dictionary and Change Log)."),
              uiOutput("d9_summary_boxes"),
              tabBox(width = 12,
                     tabPanel("Data Dictionary",
                              icon = icon("book"),
                              br(),
                              DTOutput("d9_dict"),
                              div(class = "page-export-bar",
                                  downloadButton("d9_dl_dict", tagList(icon("file-csv"), " Download Data Dictionary (CSV)"), class = "btn-primary btn-sm"))),
                     tabPanel("Change Log",
                              icon = icon("history"),
                              br(),
                              DTOutput("d9_changelog"),
                              div(class = "page-export-bar",
                                  downloadButton("d9_dl_changelog", tagList(icon("file-csv"), " Download Change Log (CSV)"), class = "btn-primary btn-sm"))),
                     tabPanel("Download full database",
                              icon = icon("download"),
                              br(),
                              p("Download the complete compiled long-format dataset standardizing all indicators across Small Business, Revenue, Trade (E-Way bills), Compliance (GSTR-1 & GSTR-3B), State Profiles, ASUSE Enterprise Coverage, and GST Council Minutes."),
                              div(style = "display: flex; gap: 10px; flex-wrap: wrap; margin: 12px 0;",
                                  downloadButton("d9_dl_master", tagList(icon("file-csv"), " Download Master DB (CSV)"), class = "btn-primary"),
                                  downloadButton("d9_dl_bundle", tagList(icon("file-zipper"), " Download Master Package (.zip: DB + Dictionary + Change Log)"), class = "btn-success")
                              ),
                              p(class = "text-muted mt-3", style = "font-size: 12.5px;",
                                paste("Suggested Citation:", GST_CITATION("GSTN, MoSPI ASUSE 2025 & State Economic Surveys")))
                     )
              )
      )
    ),
    tags$footer(
      class = "footer",
      HTML(paste0(
        "<div style='margin-top: 30px; padding: 20px; background: ", brand_colors$dark, "; color: white;'>",
        "<p><strong>INSIGHTS</strong> | deAsra Foundation</p>",
        "<p>Enabling policy research focused on nano-entrepreneurs</p>",
        "<p>For feedback, suggestions, or support: <a href='mailto:insight@deasra.co.in' style='color: ", brand_colors$secondary, ";'>insight@deasra.co.in</a></p>",
        "<p style='font-size: 12px; margin-top: 20px;'>© 2026 deAsra Foundation &amp; FLAME University. All rights reserved.</p>",
        "</div>"
      ))
    )
  )
)

# -----------------------------
# SERVER
# -----------------------------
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
  output$home_map_csv <- downloadHandler(
    filename = function() paste0("GST_INSIGHTS_India_Landscape_", Sys.Date(), ".csv"),
    content = function(file) {
      req(india_map5)
      cols_keep <- intersect(c("Label", "State", "GST_pct", "TOTAL", "GSDP_Cr", "IGST_share", "eway_tot", "fhi", "asuse_gst_pct", "gst_per_1000_ent"), names(india_map5))
      df_out <- sf::st_drop_geometry(india_map5)[, cols_keep, drop = FALSE]
      write_csv_with_meta(
        file, df_out,
        title = "India's GST Landscape (State-level Summary)",
        unit = "GST/GSDP (%), GST & GSDP (Rs Crore), E-Way Bills (Count), Filing Health (Ratio), ASUSE (%)",
        source = "GST Statistics, MoSPI, State Economic Surveys & MoSPI ASUSE 2025",
        asof = STATE_GSDP_YEAR,
        page = "Home"
      )
    }
  )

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
          subtitle = paste0("GST collected as a share of state economic output (", STATE_GSDP_YEAR, ") | Unit: Percentage (%)"),
          caption = paste0("Source: GST Statistics, MoSPI & State Economic Surveys | ", GST_CITATION("GSTN & MoSPI"))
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
  
  # Clicking a state on the landing map opens the related state-analysis section.
  observeEvent(input$home_india_map_shape_click, {
    clicked <- input$home_india_map_shape_click$id
    req(clicked)
    
    if (clicked %in% df5$State) {
      freezeReactiveValue(input, "d5_state")
      updateSelectInput(session, "d5_state", selected = clicked)
      updateTabItems(session, "main_menu", selected = "dash5")
    }
  }, ignoreInit = TRUE)
  
  # Action link observers for Home Page navigation to sections
  observeEvent(input$link_dash1, { updateTabItems(session, "main_menu", selected = "dash1") })
  observeEvent(input$link_dash2, { updateTabItems(session, "main_menu", selected = "dash2") })
  observeEvent(input$link_dash3, { updateTabItems(session, "main_menu", selected = "dash3") })
  observeEvent(input$link_dash4, { updateTabItems(session, "main_menu", selected = "dash4") })
  observeEvent(input$link_dash5, { updateTabItems(session, "main_menu", selected = "dash5") })
  observeEvent(input$link_dash10, { updateTabItems(session, "main_menu", selected = "dash10") })
  observeEvent(input$d1_to_asuse, { updateTabItems(session, "main_menu", selected = "dash10") })
  
  # Main Menu Tab Switching
  observeEvent(input$go_dash1, { updateTabItems(session, "main_menu", selected = "dash1") })
  observeEvent(input$go_dash2, { updateTabItems(session, "main_menu", selected = "dash2") })
  observeEvent(input$go_dash3, { updateTabItems(session, "main_menu", selected = "dash3") })
  observeEvent(input$go_dash4, { updateTabItems(session, "main_menu", selected = "dash4") })
  observeEvent(input$go_dash5, { updateTabItems(session, "main_menu", selected = "dash5") })
  observeEvent(input$go_dash6, { updateTabItems(session, "main_menu", selected = "dash6") })
  observeEvent(input$go_dash7, { updateTabItems(session, "main_menu", selected = "dash7") })
  observeEvent(input$go_dash8, { updateTabItems(session, "main_menu", selected = "dash8") })
  observeEvent(input$go_dash9, { updateTabItems(session, "main_menu", selected = "dash9") })
  observeEvent(input$go_dash10, { updateTabItems(session, "main_menu", selected = "dash10") })
  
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
      ) %>% cfg()
  })

  output$d1_asof <- renderText({ req(input$d1_year); input$d1_year })

  output$d1_chart_csv <- downloadHandler(
    filename = function() { paste0("Small_Business_Chart_", gsub("[^A-Za-z0-9]+", "_", input$d1_metric), "_", gsub("[^A-Za-z0-9]+", "_", input$d1_year), "_", Sys.Date(), ".csv") },
    content = function(file) {
      df <- d1_data_filtered() %>%
        mutate(
          metric = input$d1_metric,
          value = dplyr::case_when(
            input$d1_metric == "Taxpayers" ~ taxpayers,
            input$d1_metric == "Avg Invoices" ~ avg_invoices,
            TRUE ~ cash_crores
          ),
          unit = ifelse(input$d1_metric == "Cash Paid (Cr)", "Rs Crore", "Count")
        ) %>%
        select(year, turnover_slab, metric, value, unit, taxpayer_share, tax_share, invoice_share)
      write_csv_with_meta(
        file, df,
        title = paste("Small Business:", input$d1_metric, "by Turnover Slab"),
        unit = ifelse(input$d1_metric == "Cash Paid (Cr)", "Rs Crore", "Count"),
        source = "GST Statistics (gst.gov.in)",
        asof = input$d1_year,
        page = "Small Business",
        filters = paste0("Year=", input$d1_year, "; Metric=", input$d1_metric)
      )
    }
  )
  
  output$d1_dl_ui <- renderUI({
    downloadButton("d1_download_table_exec", tagList(icon("table"), " Download Table CSV"), class = "btn-default btn-sm")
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
      write_csv_with_meta(
        file, df_clean,
        title = paste("Small Business Turnover Slab Summary -", input$d1_year),
        unit = "Count / Rs Crore / Percentage (%)",
        source = "GST Statistics (gst.gov.in)",
        asof = input$d1_year,
        page = "Small Business",
        filters = paste0("Year=", input$d1_year)
      )
    }
  )

  output$d1_page_long_dl <- downloadHandler(
    filename = function() { paste0("GST_INSIGHTS_Small_Business_Page_Long_", Sys.Date(), ".csv") },
    content = function(file) {
      out <- build_page_long_dash1()
      write_csv_with_meta(
        file, out,
        title = "Small Business Page Long-Format Dataset (Turnover Slabs, Composition, Constitution, State Active Stock)",
        unit = "Count / Rs Crore / Percentage (%) / Rs",
        source = "GST Statistics (gst.gov.in) & GSTN 9 Years Report",
        asof = paste(range(unique(out$period)), collapse = " to "),
        page = "Small Business",
        filters = "All Turnover Slabs, Composition, Constitutions & State Registration Snapshots"
      )
    }
  )

  # --- Dash 1: Composition Taxpayers Server ---
  output$d1_comp_kpi1 <- renderUI({
    validate(need(nrow(comp_trend_df) > 0, ""))
    lat <- comp_trend_df %>% arrange(as_on_date) %>% slice(n())
    HTML(sprintf('
      <div class="kpi-card">
        <div class="kpi-trend" style="background:#FEF3C7;color:#B45309;">Jun 2020: 13.90%%</div>
        <div class="kpi-title">Composition Share (Latest)</div>
        <div class="kpi-value">%.2f%%</div>
        <div class="kpi-sub">As on %s</div>
      </div>', lat$composition_share_pct[1], lat$period_label[1]))
  })

  output$d1_comp_kpi2 <- renderUI({
    validate(need(nrow(comp_trend_df) > 0, ""))
    lat <- comp_trend_df %>% arrange(as_on_date) %>% slice(n())
    HTML(sprintf('
      <div class="kpi-card">
        <div class="kpi-trend" style="background:#EFF6FF;color:#1D4ED8;">Active Base: %.2f Cr</div>
        <div class="kpi-title">Composition Taxpayers</div>
        <div class="kpi-value">%.2f L</div>
        <div class="kpi-sub">%s GSTN snapshot</div>
      </div>', lat$total_active_taxpayers[1] / 1e7, lat$composition_taxpayers[1] / 1e5, lat$period_label[1]))
  })

  output$d1_comp_kpi3 <- renderUI({
    validate(need(nrow(comp_qtr_df) > 0, ""))
    lat <- comp_qtr_df %>% arrange(quarter_end_date) %>% slice(n())
    HTML(sprintf('
      <div class="kpi-card">
        <div class="kpi-trend">Avg Rs %s / GSTIN</div>
        <div class="kpi-title">Quarterly Tax Paid (Cash)</div>
        <div class="kpi-value">₹%s Cr</div>
        <div class="kpi-sub">%s (%s)</div>
      </div>', scales::comma(round(lat$avg_tax_per_gstin_rs[1])), scales::comma(lat$tax_paid_cr[1]), lat$quarter_label[1], lat$fy[1]))
  })

  output$d1_comp_kpi4 <- renderUI({
    validate(need(nrow(reg_type_state_df) > 0, ""))
    top_st <- reg_type_state_df %>% filter(total_active_taxpayers >= 500) %>% arrange(desc(composition_share_pct)) %>% slice(1)
    HTML(sprintf('
      <div class="kpi-card">
        <div class="kpi-trend">%s dealers</div>
        <div class="kpi-title">Highest Composition Share</div>
        <div class="kpi-value">%.2f%%</div>
        <div class="kpi-sub">%s (Aug 2026)</div>
      </div>', scales::comma(top_st$composition_taxpayers[1]), top_st$composition_share_pct[1], top_st$state[1]))
  })

  output$d1_comp_trend_plot <- renderPlotly({
    validate(need(nrow(comp_trend_df) > 0, "Composition trend data not available."))
    d <- comp_trend_df %>% filter(!is.na(composition_taxpayers), !is.na(composition_share_pct)) %>% arrange(as_on_date)
    pm <- policy_marker_layers(d$as_on_date, compact = TRUE)
    plot_ly(d, x = ~as_on_date) %>%
      add_bars(y = ~composition_taxpayers / 1e5, name = "Composition Taxpayers (Lakh)",
               marker = list(color = "#93C5FD"),
               hovertemplate = "%{x|%b %Y}<br>Composition: %{y:.2f} lakh<extra></extra>") %>%
      add_lines(y = ~composition_share_pct, name = "Share of Active Taxpayers (%)", yaxis = "y2",
                line = list(color = "#0B2545", width = 3), marker = list(color = "#0B2545", size = 7),
                hovertemplate = "%{x|%b %Y}<br>Share: %{y:.2f}%%<extra></extra>") %>%
      layout(
        shapes = pm$shapes, annotations = pm$annotations,
        xaxis = list(title = "", tickformat = "%b %Y"),
        yaxis = list(title = "Taxpayers (Lakh)", rangemode = "tozero"),
        yaxis2 = list(title = "Share of Active (%)", overlaying = "y", side = "right", ticksuffix = "%", range = c(0, 18)),
        legend = list(orientation = "h", y = -0.22, x = 0.5, xanchor = "center"),
        margin = list(t = 28, r = 55, b = 50),
        paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
      ) %>% cfg()
  })

  output$d1_comp_trend_csv <- downloadHandler(
    filename = function() paste0("GST_Composition_Trend_", Sys.Date(), ".csv"),
    content = function(file) {
      write_csv_with_meta(file, comp_trend_df, "Composition Taxpayers & Active Base Share (2019-2026)",
                          "Count & Percentage (%)", source = "GSTN Years of GST & Registration Statistics",
                          asof = "2026-08-31", page = "Small Business")
    }
  )

  output$d1_comp_qtr_plot <- renderPlotly({
    validate(need(nrow(comp_qtr_df) > 0, "Quarterly composition data not available."))
    d <- comp_qtr_df %>% arrange(quarter_end_date)
    pm <- policy_marker_layers(d$quarter_end_date, compact = TRUE)
    plot_ly(d, x = ~quarter_end_date) %>%
      add_bars(y = ~tax_paid_cr, name = "Cash Tax Paid (Rs Cr)",
               marker = list(color = "#0F8B8D"),
               hovertemplate = "%{customdata}<br>Tax Paid: ₹%{y:,.0f} Cr<extra></extra>",
               customdata = ~quarter_label) %>%
      add_lines(y = ~gstins_making_payment / 1e5, name = "Paying GSTINs (Lakh)", yaxis = "y2",
                line = list(color = "#D97706", width = 2.5), marker = list(color = "#D97706", size = 5),
                hovertemplate = "%{customdata}<br>Paying GSTINs: %{y:.2f} lakh<extra></extra>",
                customdata = ~quarter_label) %>%
      layout(
        shapes = pm$shapes, annotations = pm$annotations,
        xaxis = list(title = "", tickformat = "%b %Y"),
        yaxis = list(title = "Cash Tax Paid (Rs Crore)", rangemode = "tozero"),
        yaxis2 = list(title = "Paying GSTINs (Lakh)", overlaying = "y", side = "right", rangemode = "tozero"),
        legend = list(orientation = "h", y = -0.22, x = 0.5, xanchor = "center"),
        margin = list(t = 28, r = 55, b = 50),
        paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
      ) %>% cfg()
  })

  output$d1_comp_qtr_csv <- downloadHandler(
    filename = function() paste0("GST_Composition_Quarterly_", Sys.Date(), ".csv"),
    content = function(file) {
      write_csv_with_meta(file, comp_qtr_df, "Quarterly Composition Returns & Cash Tax Paid (FY21-FY26)",
                          "Count / Rs Crore / Rs", source = "GSTN 9 Years of GST (p. 28)",
                          asof = "2026-03-31", page = "Small Business")
    }
  )

  output$d1_comp_state_plot <- renderPlotly({
    validate(need(nrow(reg_type_state_df) > 0, "State registration type data not available."))
    d <- reg_type_state_df %>% filter(total_active_taxpayers >= 500)
    mode <- if (is.null(input$d1_comp_state_mode)) "share" else input$d1_comp_state_mode
    if (mode == "share") {
      d <- d %>% arrange(composition_share_pct) %>% mutate(state = factor(state, levels = state))
      plot_ly(d, x = ~composition_share_pct, y = ~state, type = "bar", orientation = "h",
              marker = list(color = "#0F8B8D"),
              text = ~sprintf("%.1f%% (%s)", composition_share_pct, scales::comma(composition_taxpayers)),
              textposition = "outside",
              hovertemplate = "%{y}<br>Composition Share: %{x:.2f}%%<br>Composition Count: %{customdata:,}<extra></extra>",
              customdata = ~composition_taxpayers) %>%
        layout(xaxis = list(title = "Composition Share of Active Taxpayers (%)", ticksuffix = "%",
                            range = c(0, max(d$composition_share_pct, na.rm = TRUE) * 1.28)),
               yaxis = list(title = ""), margin = list(l = 180, r = 40, t = 10, b = 40),
               paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") %>% cfg()
    } else {
      d <- d %>% arrange(composition_taxpayers) %>% mutate(state = factor(state, levels = state))
      plot_ly(d, x = ~composition_taxpayers / 1e5, y = ~state, type = "bar", orientation = "h",
              marker = list(color = "#2E86C1"),
              text = ~sprintf("%.2f L (%.1f%%)", composition_taxpayers / 1e5, composition_share_pct),
              textposition = "outside",
              hovertemplate = "%{y}<br>Composition Count: %{customdata:,}<br>Share: %{text}<extra></extra>",
              customdata = ~composition_taxpayers) %>%
        layout(xaxis = list(title = "Composition Taxpayers (Lakh)",
                            range = c(0, max(d$composition_taxpayers / 1e5, na.rm = TRUE) * 1.28)),
               yaxis = list(title = ""), margin = list(l = 180, r = 40, t = 10, b = 40),
               paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") %>% cfg()
    }
  })

  output$d1_comp_state_csv <- downloadHandler(
    filename = function() paste0("GST_Composition_State_Aug2026_", Sys.Date(), ".csv"),
    content = function(file) {
      write_csv_with_meta(file, reg_type_state_df, "State-wise Active Taxpayers by Registration Type (as on 31 Aug 2026)",
                          "Count & Percentage (%)", source = "GSTN Registration Statistics (REGISTRATION.xlsx)",
                          asof = "2026-08-31", page = "Small Business")
    }
  )

  output$d1_comp_state_table <- renderDT({
    validate(need(nrow(reg_type_state_df) > 0, ""))
    df_t <- reg_type_state_df %>%
      arrange(desc(composition_taxpayers)) %>%
      mutate(others = non_resident + oidar + uin_holders) %>%
      select(
        State = state,
        `Composition` = composition_taxpayers,
        `Comp. Share (%)` = composition_share_pct,
        `Normal` = normal_taxpayers,
        `ISD` = input_service_distributor,
        `Casual` = casual_taxpayers,
        `TCS` = tcs,
        `TDS` = tds,
        `NR/OIDAR/UIN` = others,
        `Total Active` = total_active_taxpayers
      )
    datatable(df_t, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE)) %>%
      formatCurrency(c("Composition", "Normal", "ISD", "Casual", "TCS", "TDS", "NR/OIDAR/UIN", "Total Active"),
                     currency = "", digits = 0)
  })

  # --- Dash 1: Constitution Split Server ---
  output$d1_const_kpi1 <- renderUI({
    validate(need(nrow(constitution_df) > 0, ""))
    tot <- sum(constitution_df$registered_taxpayers_mar26, na.rm = TRUE)
    HTML(sprintf('
      <div class="kpi-card">
        <div class="kpi-trend">16 Constitutions</div>
        <div class="kpi-title">Registered Base (Mar 2026)</div>
        <div class="kpi-value">%.2f Cr</div>
        <div class="kpi-sub">Excludes temporary GSTINs</div>
      </div>', tot / 1e7))
  })

  output$d1_const_kpi2 <- renderUI({
    validate(need(nrow(constitution_df) > 0, ""))
    prop <- constitution_df %>% filter(constitution == "Proprietorship") %>% slice(1)
    HTML(sprintf('
      <div class="kpi-card">
        <div class="kpi-trend">1.26 Cr firms</div>
        <div class="kpi-title">Proprietorship Share</div>
        <div class="kpi-value">%.2f%%</div>
        <div class="kpi-sub">vs 13.42%% of cash GST collection</div>
      </div>', prop$registered_share_pct[1]))
  })

  output$d1_const_kpi3 <- renderUI({
    validate(need(nrow(constitution_df) > 0, ""))
    cos <- constitution_df %>% filter(constitution %in% c("Public Limited Company", "Private Limited Company"))
    HTML(sprintf('
      <div class="kpi-card">
        <div class="kpi-trend">Only %.2f%% of firms</div>
        <div class="kpi-title">Pvt &amp; Public Co. Cash Share</div>
        <div class="kpi-value">%.2f%%</div>
        <div class="kpi-sub">Cumulative domestic cash GST</div>
      </div>', sum(cos$cum_cash_taxpayer_share_pct, na.rm = TRUE), sum(cos$cum_cash_collection_share_pct, na.rm = TRUE)))
  })

  output$d1_const_kpi4 <- renderUI({
    validate(need(nrow(constitution_df) > 0, ""))
    tot <- sum(constitution_df$registered_taxpayers_mar26, na.rm = TRUE)
    f1  <- sum(constitution_df$female_one_or_more_count, na.rm = TRUE)
    fall <- sum(constitution_df$female_all_count, na.rm = TRUE)
    HTML(sprintf('
      <div class="kpi-card">
        <div class="kpi-trend">All-female: %.2f%%</div>
        <div class="kpi-title">&ge;1 Female Member Share</div>
        <div class="kpi-value">%.2f%%</div>
        <div class="kpi-sub">%s L firms (Mar 2026)</div>
      </div>', fall / tot * 100, f1 / tot * 100, formatC(round(f1 / 1e5, 2), format = "f", digits = 2)))
  })

  output$d1_const_rev_plot <- renderPlotly({
    validate(need(nrow(constitution_df) > 0, "Constitution split data not available."))
    d <- constitution_df %>%
      arrange(desc(cum_cash_collection_share_pct)) %>%
      slice_head(n = 8) %>%
      arrange(cum_cash_collection_share_pct) %>%
      mutate(constitution = factor(constitution, levels = constitution))
    plot_ly(d, y = ~constitution) %>%
      add_bars(x = ~cum_cash_collection_share_pct, name = "Share of Cash GST Collection (%)",
               orientation = "h", marker = list(color = "#0B2545"),
               hovertemplate = "%{y}<br>Cash GST Collection Share: %{x:.2f}%% (₹%{customdata:,.0f} Cr)<extra></extra>",
               customdata = ~cum_cash_collection_cr) %>%
      add_bars(x = ~cum_cash_taxpayer_share_pct, name = "Share of Cash-Paying Taxpayers (%)",
               orientation = "h", marker = list(color = "#F4A024"),
               hovertemplate = "%{y}<br>Taxpayer Share: %{x:.2f}%% (%{customdata:,} taxpayers)<extra></extra>",
               customdata = ~cum_cash_taxpayers_jun26) %>%
      layout(barmode = "group",
             xaxis = list(title = "Percentage Share (%)", ticksuffix = "%", range = c(0, 92)),
             yaxis = list(title = ""),
             legend = list(orientation = "h", y = -0.18, x = 0.5, xanchor = "center"),
             margin = list(l = 175, r = 20, t = 10, b = 55),
             paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") %>% cfg()
  })

  output$d1_const_csv <- downloadHandler(
    filename = function() paste0("GST_Constitution_Revenue_Split_", Sys.Date(), ".csv"),
    content = function(file) {
      write_csv_with_meta(file, constitution_df,
                          "Registered Taxpayers, Gender Representation & Cumulative Cash GST Collection by Constitution",
                          "Count / Percentage (%) / Rs Crore",
                          source = "GSTN Gender Based Analysis (Mar 2026) & 9 Years of GST (Jun 2026)",
                          asof = "2026-03-31 / 2026-06-30", page = "Small Business")
    }
  )

  output$d1_const_gender_plot <- renderPlotly({
    validate(need(nrow(constitution_df) > 0, "Gender constitution data not available."))
    d <- constitution_df %>%
      filter(registered_taxpayers_mar26 >= 1000) %>%
      arrange(female_one_or_more_pct) %>%
      mutate(constitution = factor(constitution, levels = constitution))
    plot_ly(d, y = ~constitution) %>%
      add_bars(x = ~female_one_or_more_pct, name = ">=1 Female Member (%)",
               orientation = "h", marker = list(color = "#7C3AED"),
               hovertemplate = "%{y}<br>>=1 Female Member: %{x:.2f}%% (%{customdata:,} firms)<extra></extra>",
               customdata = ~female_one_or_more_count) %>%
      add_bars(x = ~female_all_pct, name = "All Female Members (%)",
               orientation = "h", marker = list(color = "#2DD4BF"),
               hovertemplate = "%{y}<br>All Female Members: %{x:.2f}%% (%{customdata:,} firms)<extra></extra>",
               customdata = ~female_all_count) %>%
      layout(barmode = "group",
             xaxis = list(title = "Share within Constitution (%)", ticksuffix = "%", range = c(0, 62)),
             yaxis = list(title = ""),
             legend = list(orientation = "h", y = -0.18, x = 0.5, xanchor = "center"),
             margin = list(l = 195, r = 20, t = 10, b = 55),
             paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") %>% cfg()
  })

  output$d1_const_gender_csv <- downloadHandler(
    filename = function() paste0("GST_Constitution_Gender_Mar2026_", Sys.Date(), ".csv"),
    content = function(file) {
      out <- constitution_df %>%
        select(constitution, registered_taxpayers_mar26, registered_share_pct,
               female_one_or_more_count, female_one_or_more_pct,
               female_all_count, female_all_pct, registration_as_on)
      write_csv_with_meta(file, out,
                          "Female Representation Across Business Constitutions (as on 31 Mar 2026)",
                          "Count & Percentage (%)", source = "GSTN Gender Based Analysis (Form REG-01)",
                          asof = "2026-03-31", page = "Small Business")
    }
  )

  output$d1_const_table <- renderDT({
    validate(need(nrow(constitution_df) > 0, ""))
    df_t <- constitution_df %>%
      select(
        Constitution = constitution,
        `Active (Mar 26)` = registered_taxpayers_mar26,
        `Active Share (%)` = registered_share_pct,
        `>=1 Female` = female_one_or_more_count,
        `>=1 Female (%)` = female_one_or_more_pct,
        `All Female` = female_all_count,
        `All Female (%)` = female_all_pct,
        `Cum. Cash Collection (Cr)` = cum_cash_collection_cr,
        `Collection Share (%)` = cum_cash_collection_share_pct
      )
    datatable(df_t, rownames = FALSE, options = list(pageLength = 16, scrollX = TRUE)) %>%
      formatCurrency(c("Active (Mar 26)", ">=1 Female", "All Female", "Cum. Cash Collection (Cr)"),
                     currency = "", digits = 0)
  })

  # --- Dash 1: Active Stock & Net Change Server ---
  output$d1_reg_net_plot <- renderPlotly({
    validate(need(nrow(active_reg_net_df) > 0, "State registration stock data not available."))
    d <- active_reg_net_df %>%
      filter(!is.na(net_pct_yoy), active_jun25 >= 5000)
    mode <- if (is.null(input$d1_reg_net_mode)) "pct" else input$d1_reg_net_mode
    if (mode == "pct") {
      d <- d %>% arrange(net_pct_yoy) %>% mutate(state = factor(state, levels = state))
      plot_ly(d, x = ~net_pct_yoy, y = ~state, type = "bar", orientation = "h",
              marker = list(color = ~ifelse(net_pct_yoy >= 0, "#10B981", "#EF4444")),
              text = ~sprintf("%+.1f%%", net_pct_yoy), textposition = "outside",
              hovertemplate = "%{y}<br>Net Change (Jun 25 -> Aug 26): %{x:+.2f}%%<br>Aug 26 Active: %{customdata:,}<extra></extra>",
              customdata = ~active_aug26) %>%
        layout(xaxis = list(title = "Net Active Stock Change (%)", ticksuffix = "%",
                            range = c(min(0, min(d$net_pct_yoy) * 1.15), max(d$net_pct_yoy) * 1.25)),
               yaxis = list(title = ""), margin = list(l = 180, r = 40, t = 10, b = 40),
               paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") %>% cfg()
    } else {
      d <- d %>% arrange(net_change_yoy) %>% mutate(state = factor(state, levels = state))
      plot_ly(d, x = ~net_change_yoy / 1e3, y = ~state, type = "bar", orientation = "h",
              marker = list(color = ~ifelse(net_change_yoy >= 0, "#2E86C1", "#EF4444")),
              text = ~sprintf("%+s", scales::comma(net_change_yoy)), textposition = "outside",
              hovertemplate = "%{y}<br>Net Gain (Jun 25 -> Aug 26): %{text}<extra></extra>") %>%
        layout(xaxis = list(title = "Net Change in Active Taxpayers (Thousands)",
                            range = c(min(0, min(d$net_change_yoy / 1e3) * 1.15), max(d$net_change_yoy / 1e3) * 1.25)),
               yaxis = list(title = ""), margin = list(l = 180, r = 50, t = 10, b = 40),
               paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") %>% cfg()
    }
  })

  output$d1_reg_net_csv <- downloadHandler(
    filename = function() paste0("GST_State_Active_Taxpayer_Stock_Change_", Sys.Date(), ".csv"),
    content = function(file) {
      write_csv_with_meta(file, active_reg_net_df,
                          "State-wise Active Taxpayer Stock & Net Change (Jun 2023 to Aug 2026)",
                          "Count & Percentage (%)", source = "GSTN Registration Statistics",
                          asof = "2026-08-31", page = "Small Business")
    }
  )

  output$d1_reg_net_table <- renderDT({
    validate(need(nrow(active_reg_net_df) > 0, ""))
    df_t <- active_reg_net_df %>%
      arrange(desc(active_aug26)) %>%
      select(
        State = state,
        `Jun 2023` = active_jun23,
        `Jun 2024` = active_jun24,
        `Jun 2025` = active_jun25,
        `Jul 2026` = active_jul26,
        `Aug 2026` = active_aug26,
        `Net Gain (Jun 25-Aug 26)` = net_change_yoy,
        `Net % (Jun 25-Aug 26)` = net_pct_yoy
      )
    datatable(df_t, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE)) %>%
      formatCurrency(c("Jun 2023", "Jun 2024", "Jun 2025", "Jul 2026", "Aug 2026", "Net Gain (Jun 25-Aug 26)"),
                     currency = "", digits = 0)
  })
  
  # ---------------- Dashboard 2 server logic (Revenue) ----------------
  output$d2_latest_asof <- renderText({ if (!is.na(LATEST)) mon_year(LATEST) else "Latest Month" })
  output$p2_rank_asof  <- renderText({ req(input$mon2); mon_year(as.Date(input$mon2)) })
  output$p3_asof       <- renderText({ req(input$mon3); mon_year(as.Date(input$mon3)) })
  output$p4_asof       <- renderText({ req(input$mon4); mon_year(as.Date(input$mon4)) })
  output$pre_gst_asof  <- renderText({
    if (identical(input$pre_gst_state, "All States (Compare)")) input$pre_gst_year else input$pre_gst_state
  })

  output$d2_dl_ui <- renderUI({
    downloadButton("d2_dl_real", tagList(icon("download"), " Download Page Long-Format CSV"), class = "btn-primary btn-sm")
  })
  
  output$d2_dl_real <- downloadHandler(
    filename = function() { paste0("GST_INSIGHTS_Revenue_Page_Long_", Sys.Date(), ".csv") },
    content = function(file) {
      df_export <- build_page_long_dash2()
      write_csv_with_meta(
        file, df_export,
        title = "Revenue Page Long-Format Dataset (Values, YoY Growth, Ratios, Net Shares & Pre-GST)",
        unit = "Rs Crore / Percentage (%)",
        source = "GST Statistics (gst.gov.in) & Pre-GST Fiscal Records",
        asof = if (!is.na(LATEST)) mon_year(LATEST) else "Latest",
        page = "Revenue",
        filters = "All Indicators, All Months, All Sub-sections"
      )
    }
  )

  # Per-chart CSV exports for Dashboard 2
  output$p1_timeline_csv <- downloadHandler(
    filename = function() { paste0("Revenue_Timeline_", input$ind1, "_", Sys.Date(), ".csv") },
    content = function(file) {
      d <- s1() %>% transmute(date = as.character(date), month = mon_year(date), fy, indicator = pretty_ind(indicator), value_rs_cr = value, yoy_growth_pct = yoy)
      write_csv_with_meta(file, d, paste("Revenue Timeline:", pretty_ind(input$ind1)), "Rs Crore / %", "GST Statistics (gst.gov.in)", mon_year(LATEST), "Revenue", paste0("Indicator=", input$ind1))
    }
  )
  output$p1_race_csv <- downloadHandler(
    filename = function() { paste0("Revenue_Year_Race_", input$ind1, "_", Sys.Date(), ".csv") },
    content = function(file) {
      d <- s1() %>% transmute(fy, month_abbr = mon_lbl, fiscal_month = fm, indicator = pretty_ind(indicator), value_rs_cr = value)
      write_csv_with_meta(file, d, paste("Revenue Year Race:", pretty_ind(input$ind1)), "Rs Crore", "GST Statistics (gst.gov.in)", mon_year(LATEST), "Revenue", paste0("Indicator=", input$ind1))
    }
  )
  output$p1_heat_csv <- downloadHandler(
    filename = function() { paste0("Revenue_Heatmap_", input$ind1, "_", Sys.Date(), ".csv") },
    content = function(file) {
      d <- s1() %>% transmute(fy, month_abbr = mon_lbl, indicator = pretty_ind(indicator), value_rs_cr = value)
      write_csv_with_meta(file, d, paste("Revenue Heatmap:", pretty_ind(input$ind1)), "Rs Crore", "GST Statistics (gst.gov.in)", mon_year(LATEST), "Revenue", paste0("Indicator=", input$ind1))
    }
  )
  output$p2_gauge_csv <- downloadHandler(
    filename = function() { paste0("Revenue_YoY_Gauge_", input$ind2, "_", Sys.Date(), ".csv") },
    content = function(file) {
      d <- s2()
      last <- d[nrow(d), ]
      prev <- if (nrow(d) > 1) d$yoy[nrow(d) - 1] else NA_real_
      out <- tibble(month = mon_year(last$date), fy = last$fy, indicator = pretty_ind(input$ind2), value_rs_cr = last$value, yoy_growth_pct = last$yoy, prior_month_yoy_pct = prev)
      write_csv_with_meta(file, out, paste("Latest YoY Growth Gauge:", pretty_ind(input$ind2)), "Percentage (%)", "GST Statistics (gst.gov.in)", mon_year(last$date), "Revenue", paste0("Indicator=", input$ind2))
    }
  )
  output$p2_bars_csv <- downloadHandler(
    filename = function() { paste0("Revenue_YoY_Bars_", input$ind2, "_", Sys.Date(), ".csv") },
    content = function(file) {
      d <- s2() %>% transmute(date = as.character(date), month = mon_year(date), fy, indicator = pretty_ind(indicator), value_rs_cr = value, prev_year_rs_cr = prev, yoy_growth_pct = yoy)
      write_csv_with_meta(file, d, paste("YoY Growth Bars:", pretty_ind(input$ind2)), "Percentage (%)", "GST Statistics (gst.gov.in)", mon_year(LATEST), "Revenue", paste0("Indicator=", input$ind2))
    }
  )
  output$p2_heat_csv <- downloadHandler(
    filename = function() { paste0("Revenue_YoY_Heatmap_", input$ind2, "_", Sys.Date(), ".csv") },
    content = function(file) {
      d <- s2() %>% transmute(fy, month_abbr = mon_lbl, indicator = pretty_ind(indicator), yoy_growth_pct = yoy)
      write_csv_with_meta(file, d, paste("YoY Growth Heatmap:", pretty_ind(input$ind2)), "Percentage (%)", "GST Statistics (gst.gov.in)", mon_year(LATEST), "Revenue", paste0("Indicator=", input$ind2))
    }
  )
  output$p2_rank_csv <- downloadHandler(
    filename = function() { paste0("Revenue_YoY_Rank_", input$mon2, ".csv") },
    content = function(file) {
      req(input$mon2)
      d <- long %>% filter(indicator %in% HEADLINE, date == as.Date(input$mon2), !is.na(yoy)) %>%
        arrange(desc(yoy)) %>%
        transmute(month = mon_year(date), indicator_code = indicator, indicator = pretty_ind(indicator), value_rs_cr = value, prev_year_rs_cr = prev, yoy_growth_pct = yoy)
      write_csv_with_meta(file, d, paste("Component YoY Growth Ranking -", mon_year(as.Date(input$mon2))), "Percentage (%)", "GST Statistics (gst.gov.in)", mon_year(as.Date(input$mon2)), "Revenue", paste0("Month=", mon_year(as.Date(input$mon2))))
    }
  )
  output$p3_gauge_csv <- downloadHandler(
    filename = function() { paste0("Revenue_Ratio_Gauge_", input$ratio3, "_", input$mon3, ".csv") },
    content = function(file) {
      d <- r3(); req(input$mon3)
      dt <- as.Date(input$mon3)
      sel <- d[d$date == dt, ]
      prev_dt <- seq(dt, by = "-1 year", length.out = 2)[2]
      pr <- d[d$date == prev_dt, ]
      out <- tibble(ratio_id = input$ratio3, ratio = unname(RATIO_LABELS[input$ratio3]), month = mon_year(dt), value_pct = sel$value, prior_year_pct = if (nrow(pr) == 1) pr$value else NA_real_)
      write_csv_with_meta(file, out, paste("Ratio Gauge:", unname(RATIO_LABELS[input$ratio3])), "Percentage (%)", "GST Statistics (gst.gov.in)", mon_year(dt), "Revenue", paste0("Ratio=", input$ratio3, "; Month=", mon_year(dt)))
    }
  )
  output$p3_lolli_csv <- downloadHandler(
    filename = function() { paste0("Revenue_Ratio_Trend_", input$ratio3, "_", Sys.Date(), ".csv") },
    content = function(file) {
      d <- r3() %>% transmute(date = as.character(date), month = mon_year(date), fy, ratio_id, ratio = unname(RATIO_LABELS[ratio_id]), value_pct = value)
      write_csv_with_meta(file, d, paste("Ratio Trend:", unname(RATIO_LABELS[input$ratio3])), "Percentage (%)", "GST Statistics (gst.gov.in)", mon_year(LATEST), "Revenue", paste0("Ratio=", input$ratio3))
    }
  )
  output$p3_bar_comp_csv <- downloadHandler(
    filename = function() { paste0("Revenue_Retention_Comparison_", input$mon3, ".csv") },
    content = function(file) {
      req(input$mon3)
      dt <- as.Date(input$mon3)
      prev_dt <- seq(dt, by = "-1 year", length.out = 2)[2]
      a <- radar_vals(dt) %>% transmute(component = unname(RAD_LAB), period = mon_year(dt), net_to_gross_pct = value)
      b <- if (prev_dt %in% ALL_DATES) radar_vals(prev_dt) %>% transmute(component = unname(RAD_LAB), period = mon_year(prev_dt), net_to_gross_pct = value) else tibble()
      out <- bind_rows(b, a)
      write_csv_with_meta(file, out, paste("Net / Gross Retention Comparison -", mon_year(dt)), "Percentage (%)", "GST Statistics (gst.gov.in)", mon_year(dt), "Revenue", paste0("Spotlight=", mon_year(dt)))
    }
  )
  output$p3_heat_csv <- downloadHandler(
    filename = function() { paste0("Revenue_Ratio_Heatmap_", input$ratio3, "_", Sys.Date(), ".csv") },
    content = function(file) {
      d <- r3() %>% transmute(fy, month_abbr = mon_lbl, ratio_id, ratio = unname(RATIO_LABELS[ratio_id]), value_pct = value)
      write_csv_with_meta(file, d, paste("Ratio Heatmap:", unname(RATIO_LABELS[input$ratio3])), "Percentage (%)", "GST Statistics (gst.gov.in)", mon_year(LATEST), "Revenue", paste0("Ratio=", input$ratio3))
    }
  )
  output$p4_sun_csv <- downloadHandler(
    filename = function() { paste0("Revenue_Sunburst_", input$mon4, ".csv") },
    content = function(file) {
      x <- vals4()
      lf <- pmax(x$leaves, 0)
      cg <- max(x$net[["CGST"]], 0); sg <- max(x$net[["SGST"]], 0)
      ig <- lf[["IGST_dom"]] + lf[["IGST_imp"]]; ce <- lf[["CESS_dom"]] + lf[["CESS_imp"]]
      tot <- cg + sg + ig + ce
      out <- tibble(
        month = mon_year(as.Date(input$mon4)),
        component = c("Net GST Total", "CGST", "SGST", "IGST", "CESS", "IGST Domestic", "IGST Imports", "CESS Domestic", "CESS Imports"),
        parent = c("", "Net GST Total", "Net GST Total", "Net GST Total", "Net GST Total", "IGST", "IGST", "CESS", "CESS"),
        value_rs_cr = c(tot, cg, sg, ig, ce, lf[["IGST_dom"]], lf[["IGST_imp"]], lf[["CESS_dom"]], lf[["CESS_imp"]]),
        share_of_net_pct = round(ifelse(tot > 0, value_rs_cr / tot * 100, NA_real_), 2)
      )
      write_csv_with_meta(file, out, paste("Net GST Revenue Breakdown -", mon_year(as.Date(input$mon4))), "Rs Crore & %", "GST Statistics (gst.gov.in)", mon_year(as.Date(input$mon4)), "Revenue", paste0("Month=", mon_year(as.Date(input$mon4))))
    }
  )
  output$p4_time_csv <- downloadHandler(
    filename = function() { paste0("Revenue_Component_Share_Time_", Sys.Date(), ".csv") },
    content = function(file) {
      d <- share_long[!is.na(share_long$share), ] %>% transmute(date = as.character(date), month = mon_year(date), fy, component = as.character(comp), share_pct = round(share, 2))
      write_csv_with_meta(file, d, "Component Share in Net GST Revenue Over Time", "Percentage (%)", "GST Statistics (gst.gov.in)", mon_year(LATEST), "Revenue")
    }
  )
  output$pre_gst_bar_csv <- downloadHandler(
    filename = function() { paste0("Pre_GST_Revenue_Chart_", Sys.Date(), ".csv") },
    content = function(file) {
      req(nrow(pre_gst_data) > 0, input$pre_gst_state)
      if (input$pre_gst_state == "All States (Compare)") {
        out <- pre_gst_data %>% select(State = `Name of State/UT`, Value_Rs_Cr = !!sym(input$pre_gst_year)) %>% filter(!is.na(Value_Rs_Cr)) %>% arrange(desc(Value_Rs_Cr))
        flt <- paste0("Year=", input$pre_gst_year)
      } else {
        out <- pre_gst_data %>% filter(`Name of State/UT` == input$pre_gst_state) %>% select(all_of(pre_gst_years)) %>% pivot_longer(everything(), names_to = "Year", values_to = "Value_Rs_Cr") %>% mutate(State = input$pre_gst_state, .before = 1)
        flt <- paste0("State=", input$pre_gst_state)
      }
      write_csv_with_meta(file, out, "Pre-GST Subsumed Tax Revenue", "Rs Crore", "Pre-GST Fiscal Records", ifelse(input$pre_gst_state == "All States (Compare)", input$pre_gst_year, "All Pre-GST Years"), "Revenue", flt)
    }
  )
  
  output$t1_dl_ui <- renderUI({
    downloadButton("t1_dl", tagList(icon("table"), " Download Table CSV"), class = "btn-default btn-sm")
  })
  output$t1_dl <- downloadHandler(
    filename = function() { paste0("Indicator_Values_", input$ind1, "_", Sys.Date(), ".csv") },
    content = function(file) {
      d <- s1()
      df <- data.frame(Month = mon_year(d$date), `Financial year` = d$fy,
                       `Value (Rs Cr)` = d$value, `YoY growth (%)` = d$yoy, check.names = FALSE)
      write_csv_with_meta(file, df, paste("Indicator Values Table:", pretty_ind(input$ind1)), "Rs Crore / %", "GST Statistics (gst.gov.in)", mon_year(LATEST), "Revenue", paste0("Indicator=", input$ind1))
    }
  )
  
  output$t2_dl_ui <- renderUI({
    downloadButton("t2_dl", tagList(icon("table"), " Download Table CSV"), class = "btn-default btn-sm")
  })
  output$t2_dl <- downloadHandler(
    filename = function() { paste0("YoY_Growth_", input$ind2, "_", Sys.Date(), ".csv") },
    content = function(file) {
      d <- s2()
      df <- data.frame(Month = mon_year(d$date), `Financial year` = d$fy,
                       `Value (Rs Cr)` = d$value, `Same month last year (Rs Cr)` = d$prev,
                       `YoY growth (%)` = d$yoy, check.names = FALSE)
      write_csv_with_meta(file, df, paste("YoY Growth Table:", pretty_ind(input$ind2)), "Rs Crore / %", "GST Statistics (gst.gov.in)", mon_year(LATEST), "Revenue", paste0("Indicator=", input$ind2))
    }
  )
  
  output$t3_dl_ui <- renderUI({
    downloadButton("t3_dl", tagList(icon("table"), " Download Table CSV"), class = "btn-default btn-sm")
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
      write_csv_with_meta(file, df, "GST Revenue & Refund Ratios Table", "Percentage (%)", "GST Statistics (gst.gov.in)", mon_year(LATEST), "Revenue")
    }
  )
  
  output$t4_dl_ui <- renderUI({
    downloadButton("t4_dl", tagList(icon("table"), " Download Table CSV"), class = "btn-default btn-sm")
  })
  output$t4_dl <- downloadHandler(
    filename = function() { paste0("Net_Revenue_Share_", Sys.Date(), ".csv") },
    content = function(file) {
      df <- as.data.frame(share_w)
      if(nrow(df)>0) {
        df$date <- mon_year(df$date)
        names(df) <- c("Month", "CGST (%)", "SGST (%)", "IGST (%)", "CESS (%)")
      }
      write_csv_with_meta(file, df, "Component Shares in Net GST Revenue Table", "Percentage (%)", "GST Statistics (gst.gov.in)", mon_year(LATEST), "Revenue")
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
    
    pm <- policy_marker_layers(d$date, extra_shapes = shapes, extra_anns = c(fy_ann, pk))
    
    plot_ly(d, x = ~date, y = ~value, type = "scatter", mode = "lines+markers",
            line = list(color = "#2E86C1", width = 3, shape = "spline", smoothing = 0.6),
            marker = list(color = "#2E86C1", size = 7, line = list(color = "white", width = 1.5)),
            text = ~txt, hovertemplate = "%{x|%b %Y}<br>%{text}<extra></extra>") %>%
      base_layout(shapes = pm$shapes, annotations = pm$annotations,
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
    pm <- policy_marker_layers(
      d$date,
      extra_shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = avg, y1 = avg,
                               line = list(dash = "dot", color = "#566573", width = 2))),
      extra_anns = list(list(xref = "paper", x = 1, y = avg, xanchor = "right", yanchor = "bottom",
                             text = paste("Average", sprintf("%.1f%%", avg)), showarrow = FALSE,
                             font = list(color = "#566573")))
    )
    plot_ly(d, x = ~date, y = ~yoy, type = "bar", marker = list(color = cols),
            text = ~sprintf("%.1f%%", yoy), textposition = "outside", cliponaxis = FALSE,
            hovertemplate = "%{x|%b %Y}<br>YoY: %{text}<extra></extra>") %>%
      base_layout(shapes = pm$shapes,
                  annotations = pm$annotations,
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
    pm <- policy_marker_layers(
      d$date,
      extra_shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = avg, y1 = avg,
                               line = list(dash = "dash", color = "#E67E22", width = 2))),
      extra_anns = list(list(xref = "paper", x = 1, y = avg, xanchor = "right", yanchor = "bottom",
                             text = paste("Average:", sprintf("%.1f%%", avg)), showarrow = FALSE,
                             font = list(color = "#E67E22", size = 12)))
    )
    
    plot_ly(d, x = ~date, y = ~value, type = "scatter", mode = "lines+markers",
            name = "Ratio",
            line = list(color = "#3498DB", width = 3, shape = "spline", smoothing = 0.4),
            marker = list(color = "#2C3E50", size = 7),
            fill = 'tozeroy', fillcolor = "rgba(52, 152, 219, 0.15)",
            text = ~txt,
            hovertemplate = "<b>%{x|%b %Y}</b><br>Ratio: %{text}<extra></extra>") %>%
      base_layout(
        shapes = pm$shapes,
        annotations = pm$annotations,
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
    pm <- policy_marker_layers(d$date)
    if (identical(input$view4, "line")) {
      p <- plot_ly(d, x = ~date, y = ~share, color = ~comp, colors = COMP_COL, type = "scatter",
                   mode = "lines+markers", text = ~txt,
                   hovertemplate = "%{x|%b %Y}<br>%{fullData.name}: %{text}<extra></extra>")
      p %>% base_layout(shapes = pm$shapes, annotations = pm$annotations,
                        xaxis = list(title = "", tickformat = "%b-%y", dtick = "M1", tickangle = -60),
                        yaxis = list(title = "Share in net revenue (%)", ticksuffix = "%"),
                        legend = list(orientation = "h", y = -0.25)) %>% cfg()
    } else {
      p <- plot_ly(d, x = ~date, y = ~share, color = ~comp, colors = COMP_COL, type = "bar", text = ~txt,
                   hovertemplate = "%{x|%b %Y}<br>%{fullData.name}: %{text}<extra></extra>")
      p %>% base_layout(barmode = "relative",
                        shapes = pm$shapes, annotations = pm$annotations,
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
    content = function(file) {
      write_csv_with_meta(file, pre_gst_data, "Pre-GST State-wise Subsumed Tax Revenue", "Rs Crore", "Pre-GST Fiscal Records", paste(pre_gst_years, collapse = ", "), "Revenue")
    }
  )
  
  # ---- DASHBOARD 3 SERVER LOGIC (Trade / E-Way Bill Pulse) ----
  output$eway_asof  <- renderText({ req(input$eway_t); input$eway_t })
  output$eway_asof2 <- renderText({ req(input$eway_t); paste(eway_title_case(eway_sel()), "-", input$eway_t) })
  output$eway_asof3 <- renderText({ req(input$eway_t); paste(eway_title_case(eway_sel()), "-", input$eway_t) })

  output$d3_dl_ui <- renderUI({
    downloadButton("d3_dl_real", tagList(icon("download"), " Download Page Long-Format CSV"), class = "btn-primary btn-sm")
  })
  
  output$d3_dl_real <- downloadHandler(
    filename = function() { paste0("GST_INSIGHTS_Trade_Page_Long_", Sys.Date(), ".csv") },
    content = function(file) {
      out <- build_page_long_dash3(include_derived = TRUE)
      write_csv_with_meta(
        file, out,
        title = "Trade (E-Way Bill) Page Long-Format Dataset (All States, Months & Derived Indicators)",
        unit = "Count / Rs Crore / Ratio / Rs Lakh per bill / %",
        source = "GST Statistics (gst.gov.in)",
        asof = if (length(eway_last$label) > 0) eway_last$label else "Latest",
        page = "Trade",
        filters = "All States, All Months, Raw & Derived Metrics"
      )
    }
  )

  output$eway_trend_nat_csv <- downloadHandler(
    filename = function() { paste0("Eway_National_Trend_", Sys.Date(), ".csv") },
    content = function(file) {
      out <- eway_nat %>% transmute(date = as.character(date), month = label, local_bills_crore = round(bi / 1e7, 4), cross_state_outward_crore = round(bo / 1e7, 4), local_bills = bi, outward_bills = bo)
      write_csv_with_meta(file, out, "National Monthly E-Way Bill Volumes", "Crore Bills & Count", "GST Statistics (gst.gov.in)", if(length(eway_last$label)>0) eway_last$label else "Latest", "Trade")
    }
  )

  output$eway_top_states_csv <- downloadHandler(
    filename = function() { paste0("Eway_Top10_States_", Sys.Date(), ".csv") },
    content = function(file) {
      out <- eway_d |> filter(date == eway_last$date) |> mutate(total_bills = bi + bo, total_lakh = round(total_bills / 1e5, 2)) |> slice_max(total_bills, n = 10) |> transmute(month = label, state = eway_title_case(state), local_bills = bi, outward_bills = bo, total_bills, total_lakh)
      write_csv_with_meta(file, out, paste("Top 10 States by E-Way Bill Volume -", eway_last$label), "Bills & Lakh Bills", "GST Statistics (gst.gov.in)", eway_last$label, "Trade")
    }
  )

  output$eway_map_csv <- downloadHandler(
    filename = function() { paste0("Eway_State_Map_", input$eway_met, "_", gsub("[^A-Za-z0-9]+", "_", input$eway_t), ".csv") },
    content = function(file) {
      df <- eway_cur(); mm <- eway_m()
      out <- df %>% transmute(month = label, state = eway_title_case(state), state_code = abb, metric_code = input$eway_met, metric_name = mm$lab, value = round(v * mm$sc, 4), unit = mm$unit)
      write_csv_with_meta(file, out, paste("E-Way Bill State Map:", mm$lab, "-", input$eway_t), mm$unit, "GST Statistics (gst.gov.in)", input$eway_t, "Trade", paste0("Metric=", mm$lab, "; Month=", input$eway_t))
    }
  )

  output$eway_trend_st_csv <- downloadHandler(
    filename = function() { paste0("Eway_State_Trend_", gsub("[^A-Za-z0-9]+", "_", eway_sel()), "_", input$eway_met, ".csv") },
    content = function(file) {
      mm <- eway_m()
      st_raw <- eway_d |> filter(state == eway_sel()) |> arrange(date)
      st_raw$val <- eway_mv(st_raw, input$eway_met) * mm$sc
      st <- st_raw |> transmute(date = as.character(date), month = label, geography = eway_title_case(state), metric = mm$lab, value = round(val, 4), unit = mm$unit)
      if (!isTRUE(mm$share)) {
        nn_raw <- eway_nat |> arrange(date)
        nn_raw$val <- eway_mv(nn_raw, input$eway_met) * mm$sc
        nn <- nn_raw |> transmute(date = as.character(date), month = label, geography = "All India", metric = mm$lab, value = round(val, 4), unit = mm$unit)
        st <- bind_rows(st, nn)
      }
      write_csv_with_meta(file, st, paste("E-Way Bill Trend:", eway_title_case(eway_sel()), "vs India"), mm$unit, "GST Statistics (gst.gov.in)", input$eway_t, "Trade", paste0("State=", eway_title_case(eway_sel()), "; Metric=", mm$lab))
    }
  )

  output$eway_index_st_csv <- downloadHandler(
    filename = function() { paste0("Eway_Local_Share_Index_", gsub("[^A-Za-z0-9]+", "_", eway_sel()), ".csv") },
    content = function(file) {
      st <- eway_d |> filter(state == eway_sel()) |> arrange(date)
      v <- eway_mv(st, "sh0")
      b <- v[which(!is.na(v))[1]]
      out <- st %>% transmute(date = as.character(date), month = label, state = eway_title_case(state), local_share_pct = round(v * 100, 2), index_base_100 = round(v / b * 100, 2))
      write_csv_with_meta(file, out, paste("Local-Trade Share Index (Base 100) -", eway_title_case(eway_sel())), "Index (Jul 2018 = 100)", "GST Statistics (gst.gov.in)", input$eway_t, "Trade", paste0("State=", eway_title_case(eway_sel())))
    }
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
    
    # Disruption bands + unified global policy markers
    covid_bands <- list(
      list(type = "rect", xref = "x", yref = "paper", x0 = "2020-03-01", x1 = "2020-05-31",
           y0 = 0, y1 = 1, fillcolor = "rgba(100,116,139,0.20)", line = list(width = 0), layer = "below"),
      list(type = "rect", xref = "x", yref = "paper", x0 = "2021-04-01", x1 = "2021-05-31",
           y0 = 0, y1 = 1, fillcolor = "rgba(100,116,139,0.20)", line = list(width = 0), layer = "below")
    )
    covid_anns <- list(
      list(x = "2021-05-01", y = 0.97, xref = "x", yref = "paper", text = "COVID Wave 2",
           showarrow = FALSE, font = list(color = "#64748B", size = 10), textangle = -90, xanchor = "right", yanchor = "top")
    )
    pm <- policy_marker_layers(eway_nat$date, extra_shapes = covid_bands, extra_anns = covid_anns)
    
    plot_ly(eway_nat, x = ~date) |>
      add_lines(y = ~bi/1e7, name = "Local (within state)", line = list(color = "#0f766e", width = 2.5)) |>
      add_lines(y = ~bo/1e7, name = "Cross-state (outward)", line = list(color = "#f97316", width = 2.5)) |>
      layout(hovermode = "x unified",
             yaxis = list(title = "E-way bills (crore)"),
             xaxis = list(title = ""),
             legend = list(orientation = "h", y = -0.15),
             shapes = pm$shapes,
             annotations = pm$annotations) |> cfg()
  })
  
  # Clean unified state trend with policy markers (removed earlier duplicate stubs)
  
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
      layout(xaxis = list(title = "E-way bills (lakh)"), yaxis = list(title = ""), margin = list(r = 80)) |> cfg()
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
      cfg() |> event_register("plotly_click")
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
  
  output$eway_trend_st <- renderPlotly({
    mm <- eway_m();
    if(nrow(eway_d)==0) return(plot_ly())
    st <- eway_d |> filter(state == eway_sel()) |> arrange(date); st$v <- eway_mv(st, input$eway_met)
    cd <- as.Date(paste("01", input$eway_t), "%d %b %Y")
    p <- plot_ly(x = ~date) |> add_lines(data = st, y = ~v * mm$sc, name = eway_title_case(eway_sel()), line = list(color = "#0f766e"))
    if (!isTRUE(mm$share)) { nn <- eway_nat; nn$v <- eway_mv(nn, input$eway_met)
    p <- p |> add_lines(data = nn, y = ~v * mm$sc, name = "India", line = list(color = "#667085", dash = "dash")) }
    pm <- policy_marker_layers(
      st$date,
      extra_shapes = list(list(type = "line", x0 = as.character(cd), x1 = as.character(cd), y0 = 0, y1 = 1, yref = "paper",
                               line = list(dash = "solid", color = "#1F2933", width = 1.5))),
      compact = TRUE
    )
    p |> layout(hovermode = "x unified", yaxis = list(title = mm$unit, rangemode = "tozero"), xaxis = list(title = ""),
                legend = list(orientation = "h", y = -0.2),
                shapes = pm$shapes, annotations = pm$annotations) |> cfg()
  })
  
  output$eway_ct3 <- renderText("Growth in local-trade share (first month = 100): above 100 means the state is gaining ground vs India")
  
  output$eway_index_st <- renderPlotly({
    if(nrow(eway_d)==0) return(plot_ly())
    st <- eway_d |> filter(state == eway_sel()) |> arrange(date); st$v <- eway_mv(st, "sh0")
    b <- st$v[which(!is.na(st$v))[1]]; st$ix <- st$v / b * 100
    cd <- as.Date(paste("01", input$eway_t), "%d %b %Y")
    pm <- policy_marker_layers(
      st$date,
      extra_shapes = list(list(type = "line", x0 = as.character(cd), x1 = as.character(cd), y0 = 0, y1 = 1, yref = "paper",
                               line = list(dash = "solid", color = "#1F2933", width = 1.5))),
      compact = TRUE
    )
    plot_ly(st, x = ~date, y = ~ix, type = "scatter", mode = "lines", line = list(color = "#2563eb"), name = "Index") |>
      layout(yaxis = list(title = "Index (first month = 100)"), xaxis = list(title = ""),
             hovermode = "x unified", shapes = pm$shapes, annotations = pm$annotations) |> cfg()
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
    downloadButton("d5_dl", tagList(icon("table"), " Download Table CSV"), class = "btn-default btn-sm")
  })

  output$d5_map_csv <- downloadHandler(
    filename = function() paste0("State_Profiles_Map_", input$d5_metric, "_", Sys.Date(), ".csv"),
    content = function(file) {
      req(df5)
      m <- METRICS5[[input$d5_metric]]
      out <- df5 %>%
        mutate(selected_metric = m$title, selected_value = .data[[m$col]]) %>%
        select(State, selected_metric, selected_value, GSDP_Cr, CGST, SGST, IGST, TOTAL, GST_pct, IGST_share,
               any_of(c("asuse_enterprises", "asuse_gst_pct", "gst_taxpayers_elig", "gst_per_1000_ent")))
      write_csv_with_meta(file, out, paste("State Profiles Map:", m$title), "Percentage (%) / Rs Crore / Count", "GST Statistics, MoSPI & State Economic Surveys", STATE_GSDP_YEAR, "State Profiles", paste0("MapMetric=", m$title))
    }
  )

  output$d5_map_png <- downloadHandler(
    filename = function() paste0("GST_INSIGHTS_State_Profiles_", input$d5_metric, "_", Sys.Date(), ".png"),
    content = function(file) {
      req(india_map5)
      met <- if (!is.null(input$d5_metric) && input$d5_metric %in% names(METRICS5)) input$d5_metric else "pct"
      m <- METRICS5[[met]]
      plot_sf <- india_map5 %>%
        mutate(bin = cut(.data[[m$col]], breaks = m$br, labels = m$lab, include.lowest = TRUE))
      map_img <- ggplot2::ggplot(plot_sf) +
        ggplot2::geom_sf(ggplot2::aes(fill = bin), colour = "#ffffff", linewidth = 0.28) +
        ggplot2::scale_fill_manual(values = stats::setNames(m$cols, m$lab), na.value = "#bdbdbd", drop = FALSE, name = m$title) +
        ggplot2::labs(
          title = paste("State Profiles:", m$title),
          subtitle = paste0("As of ", STATE_GSDP_YEAR, " | Unit: ", ifelse(met == "total", "Rs Crore", ifelse(met == "per_1000", "Taxpayers per 1,000 enterprises", "Percentage (%)"))),
          caption = paste0("Source: GST Statistics, MoSPI & State Economic Surveys | ", GST_CITATION("GSTN & MoSPI"))
        ) +
        ggplot2::coord_sf(datum = NA) +
        ggplot2::theme_minimal(base_size = 12) +
        ggplot2::theme(
          panel.grid = ggplot2::element_blank(),
          axis.title = ggplot2::element_blank(), axis.text = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
          plot.title = ggplot2::element_text(face = "bold", colour = "#0B2545", size = 16),
          plot.subtitle = ggplot2::element_text(colour = "#526277", size = 10.5),
          plot.caption = ggplot2::element_text(colour = "#526277", size = 8, hjust = 1),
          legend.position = "right", plot.margin = ggplot2::margin(14, 18, 14, 14)
        )
      ggplot2::ggsave(filename = file, plot = map_img, device = "png", width = 11, height = 7, units = "in", dpi = 300, bg = "white")
    }
  )

  output$d5_mix_csv <- downloadHandler(
    filename = function() paste0("State_Revenue_Mix_", gsub("[^A-Za-z0-9]+", "_", input$d5_state), "_", Sys.Date(), ".csv"),
    content = function(file) {
      r <- d5_sel_row()
      req(nrow(r) > 0)
      out <- tibble(
        State = r$State,
        Component = c("CGST", "SGST", "IGST"),
        Amount_Rs_Crore = c(r$CGST, r$SGST, r$IGST),
        Share_Pct = round(c(r$CGST, r$SGST, r$IGST) / r$TOTAL * 100, 2)
      )
      write_csv_with_meta(file, out, paste("State GST Revenue Mix -", r$State), "Rs Crore & Percentage (%)", "GST Statistics (gst.gov.in)", STATE_GSDP_YEAR, "State Profiles", paste0("State=", r$State))
    }
  )

  output$d5_tree_csv <- downloadHandler(
    filename = function() paste0("State_GST_Treemap_", Sys.Date(), ".csv"),
    content = function(file) {
      out <- df5 %>% arrange(desc(TOTAL)) %>% transmute(State, GST_Collected_Rs_Crore = TOTAL, GSDP_Rs_Crore = GSDP_Cr, GST_pct_of_GSDP = round(GST_pct, 2), IGST_Share_pct = round(IGST_share, 2))
      write_csv_with_meta(file, out, "State GST Collection & GSDP Share Treemap Data", "Rs Crore & Percentage (%)", "GST Statistics, MoSPI & State Economic Surveys", STATE_GSDP_YEAR, "State Profiles")
    }
  )
  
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
      layout(margin = list(l = 5, r = 5, t = 5, b = 5)) %>% cfg()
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
    filename = function() paste0("gst_as_pct_of_gsdp_", Sys.Date(), ".csv"),
    content  = function(file) {
      write_csv_with_meta(file, d5_tbl_data(), "State Profiles Summary Table (GST as % of GSDP)", "Rs Crore / % / Per 1,000 enterprises", "GST Statistics, MoSPI & ASUSE 2025", STATE_GSDP_YEAR, "State Profiles")
    }
  )

  write_d5_page_long <- function(file) {
    out <- build_page_long_dash5()
    write_csv_with_meta(file, out, "State Profiles Page Long-Format Dataset (All States & Metrics)", "Rs Crore / % / Count / Per 1,000 enterprises", "GST Statistics, MoSPI, State Economic Surveys & ASUSE 2025", STATE_GSDP_YEAR, "State Profiles", "All States, All Profile Indicators")
  }
  output$d5_page_long_dl <- downloadHandler(
    filename = function() paste0("GST_INSIGHTS_State_Profiles_Page_Long_", Sys.Date(), ".csv"),
    content  = write_d5_page_long
  )
  output$d5_page_long_dl_bottom <- downloadHandler(
    filename = function() paste0("GST_INSIGHTS_State_Profiles_Page_Long_", Sys.Date(), ".csv"),
    content  = write_d5_page_long
  )
  
  # =========================================================================
  # DASHBOARD 6 SERVER LOGIC (Council tracker)
  # =========================================================================
  output$d6_dl_ui <- renderUI({
    downloadButton("d6_dl_real", tagList(icon("download"), " Download Page Long-Format CSV"), class = "btn-primary btn-sm")
  })
  
  output$d6_dl_real <- downloadHandler(
    filename = function() { paste0("GST_INSIGHTS_Council_Tracker_Headlines_", Sys.Date(), ".csv") },
    content = function(file) {
      combined_news <- bind_rows(
        d6_general_data() %>% mutate(Category = "General"),
        d6_council_data() %>% mutate(Category = "Council"),
        d6_directives_data() %>% mutate(Category = "Directives")
      ) %>%
        transmute(dataset = "Council Tracker", category = Category, title, date = as.character(date), link)
      write_csv_with_meta(file, combined_news, "Council Tracker Media & Directives Feed", "Headlines", "Google News RSS (CBIC / GST Council / India)", format(Sys.Date(), "%Y-%m-%d"), "Council Tracker")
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
      m_dt <- suppressWarnings(as.Date(m$date))
      if (all(is.na(m_dt))) m_dt <- suppressWarnings(as.Date(paste("01", m$date), "%d %b %Y"))
      pm_shapes <- list(); pm_anns <- list()
      if (!all(is.na(m_dt))) {
        pm_sub <- policy_markers[policy_markers$date >= min(m_dt, na.rm = TRUE) & policy_markers$date <= max(m_dt, na.rm = TRUE), , drop = FALSE]
        if (nrow(pm_sub) > 0) {
          y_lv <- rep(c(0.97, 0.78), length.out = nrow(pm_sub))
          for (i in seq_len(nrow(pm_sub))) {
            idx <- which.min(abs(m_dt - pm_sub$date[i]))
            mx <- m$meeting[idx]
            pm_shapes[[i]] <- list(type = "line", xref = "x", yref = "paper", x0 = mx, x1 = mx, y0 = 0, y1 = 1,
                                   line = list(dash = "dot", color = "#D97706", width = 1.4))
            pm_anns[[i]] <- list(x = mx, y = y_lv[i], xref = "x", yref = "paper", text = pm_sub$short_event[i],
                                 showarrow = FALSE, font = list(size = 9.5, color = "#D97706"),
                                 textangle = -90, xanchor = "right", yanchor = "top", bgcolor = "rgba(255,255,255,0.75)")
          }
        }
      }
      plot_ly(m, x = ~meeting, y = ~sb, type = "bar", marker = list(color = "#2a78d6"),
              text = ~paste0("<b>", lbl, "</b> (", date, ")<br>Small business & MSME: ", `Small business & MSME`,
                             "<br>Composition & threshold: ", `Composition & threshold`),
              hoverinfo = "text", textposition = "none") %>%
        layout(
          shapes = pm_shapes,
          annotations = pm_anns,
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
      ) %>% cfg()
  })
  
  output$d8_dl_decisions <- downloadHandler(
    filename = function() { paste0("GST_Council_Decisions_", Sys.Date(), ".csv") },
    content = function(file) {
      write_csv_with_meta(
        file, d8_filtered_decisions(),
        title = "GST Council Decisions Tracker",
        unit = "Decision Records",
        source = "GST Council Minutes (M1-M51)",
        asof = "M1-M51 (Sep 2016 - Aug 2023)",
        page = "Minute Reader",
        filters = paste0("Meeting=", input$d8_meeting_filter, "; Keyword=", ifelse(nzchar(input$d8_search_keyword), input$d8_search_keyword, "None"))
      )
    }
  )

  output$d8_ca_sb_csv <- downloadHandler(
    filename = function() { paste0("Council_Small_Business_Mentions_", Sys.Date(), ".csv") },
    content = function(file) {
      out <- if (!is.null(MR_DATA)) {
        tibble::as_tibble(MR_DATA$meetings) %>%
          transmute(meeting = paste0("M", meeting), date, small_business_msme = `Small business & MSME`, composition_threshold = `Composition & threshold`, total_sb_mentions_per_10k = `Small business & MSME` + `Composition & threshold`)
      } else tibble()
      write_csv_with_meta(file, out, "Small-Business Mentions Across GST Council Meetings", "Mentions per 10,000 words", "GST Council Minutes (M1-M51)", "M1-M51 (Sep 2016 - Aug 2023)", "Minute Reader")
    }
  )

  output$d8_ca_states_csv <- downloadHandler(
    filename = function() { paste0("Council_States_Small_Business_Turns_", Sys.Date(), ".csv") },
    content = function(file) {
      out <- if (!is.null(MR_DATA)) {
        tibble::as_tibble(MR_DATA$states) %>% filter(speaker != "Centre / Chair", turns >= 30) %>% arrange(desc(small_business_turns))
      } else gst_states_data
      write_csv_with_meta(file, out, "States Raising Small-Business Issues in Council Minutes", "Speaker Turns", "GST Council Minutes (M1-M51)", "M1-M51 (Sep 2016 - Aug 2023)", "Minute Reader")
    }
  )

  output$d8_ca_terms_csv <- downloadHandler(
    filename = function() { paste0("Council_Small_Business_Top_Phrases_", Sys.Date(), ".csv") },
    content = function(file) {
      out <- if (!is.null(MR_DATA)) {
        tm <- as.data.frame(MR_DATA$terms_sb, stringsAsFactors = FALSE)
        names(tm) <- c("phrase", "mentions")
        tm$mentions <- as.numeric(tm$mentions)
        tm[order(-tm$mentions), ]
      } else tibble()
      write_csv_with_meta(file, out, "Most Frequent Phrases in Small-Business Council Passages", "Mentions", "GST Council Minutes (M1-M51)", "M1-M51 (Sep 2016 - Aug 2023)", "Minute Reader")
    }
  )

  output$d8_heatmap_csv <- downloadHandler(
    filename = function() { paste0("Council_Theme_Heatmap_", Sys.Date(), ".csv") },
    content = function(file) {
      h_df <- gst_heatmap_data
      if (input$d8_meeting_filter != "All") h_df <- h_df %>% filter(as.character(meeting) == input$d8_meeting_filter)
      if (input$d8_category_filter != "All") h_df <- h_df %>% filter(Theme == input$d8_category_filter)
      write_csv_with_meta(file, h_df, "GST Council Theme-by-Meeting Heatmap", "Mentions / Rate", "GST Council Minutes (M1-M51)", "M1-M51 (Sep 2016 - Aug 2023)", "Minute Reader", paste0("Meeting=", input$d8_meeting_filter, "; Theme=", input$d8_category_filter))
    }
  )

  output$d8_page_long_dl <- downloadHandler(
    filename = function() { paste0("GST_INSIGHTS_Minute_Reader_Page_Long_", Sys.Date(), ".csv") },
    content = function(file) {
      out <- build_page_long_dash8()
      write_csv_with_meta(file, out, "Minute Reader Page Long-Format Dataset (Themes & State Attribution)", "Mentions / Turns / %", "GST Council Minutes (M1-M51)", "M1-M51 (Sep 2016 - Aug 2023)", "Minute Reader")
    }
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
  d9_master_cache <- reactive({ build_master() })

  output$d9_summary_boxes <- renderUI({
    mdb <- d9_master_cache()
    fluidRow(
      valueBox(scales::comma(nrow(mdb)), "Observations in Master DB", icon = icon("database"), color = "blue", width = 3),
      valueBox(length(unique(mdb$dataset)), "Standardized Datasets", icon = icon("layer-group"), color = "teal", width = 3),
      valueBox(nrow(DATA_DICT), "Documented Indicators", icon = icon("book"), color = "purple", width = 3),
      valueBox(max(CHANGE_LOG$Date), paste("Latest Release:", tail(CHANGE_LOG$Version, 1)), icon = icon("clock-rotate-left"), color = "green", width = 3)
    )
  })

  output$d9_dict <- renderDT({
    datatable(DATA_DICT, options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE)
  })
  
  output$d9_changelog <- renderDT({
    datatable(CHANGE_LOG, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })

  output$d9_dl_dict <- downloadHandler(
    filename = function() { paste0("GST_Insights_Data_Dictionary_", Sys.Date(), ".csv") },
    content = function(file) {
      write_csv_with_meta(
        file, DATA_DICT,
        title = "GST Insights Master Data Dictionary",
        unit = "Metadata Definitions",
        source = "deAsra Foundation & FLAME University",
        asof = max(CHANGE_LOG$Date),
        page = "Data and methods"
      )
    }
  )

  output$d9_dl_changelog <- downloadHandler(
    filename = function() { paste0("GST_Insights_Change_Log_", Sys.Date(), ".csv") },
    content = function(file) {
      write_csv_with_meta(
        file, CHANGE_LOG,
        title = "GST Insights Master Database Change Log",
        unit = "Version History",
        source = "deAsra Foundation & FLAME University",
        asof = max(CHANGE_LOG$Date),
        page = "Data and methods"
      )
    }
  )
  
  output$d9_dl_master <- downloadHandler(
    filename = function() { paste0("GST_Insights_Master_DB_", Sys.Date(), ".csv") },
    content = function(file) {
      mdb <- d9_master_cache()
      write_csv_with_meta(
        file, mdb,
        title = "GST Insights Master Database (Long Format, All Datasets)",
        unit = "Indicator Specific (see unit column & Data Dictionary)",
        source = "GST Statistics, MoSPI ASUSE 2025, State Economic Surveys & GST Council Minutes",
        asof = max(CHANGE_LOG$Date),
        page = "Data and methods",
        citation = GST_CITATION("GSTN, MoSPI ASUSE 2025 & State Economic Surveys")
      )
    }
  )

  output$d9_dl_bundle <- downloadHandler(
    filename = function() { paste0("GST_Insights_Master_Package_", Sys.Date(), ".zip") },
    content = function(file) {
      td <- tempfile("gst_pkg_")
      dir.create(td, recursive = TRUE)
      on.exit(unlink(td, recursive = TRUE), add = TRUE)

      mdb_f <- file.path(td, "GST_Insights_Master_DB.csv")
      dic_f <- file.path(td, "GST_Insights_Data_Dictionary.csv")
      chg_f <- file.path(td, "GST_Insights_Change_Log.csv")
      rdm_f <- file.path(td, "README_Metadata_Citations.txt")

      mdb <- d9_master_cache()
      cit <- GST_CITATION("GSTN, MoSPI ASUSE 2025 & State Economic Surveys")
      write_csv_with_meta(mdb_f, mdb, "GST Insights Master Database (Long Format, All Datasets)", "Indicator Specific", "GSTN, MoSPI ASUSE 2025, State Economic Surveys & GST Council Minutes", max(CHANGE_LOG$Date), "Data and methods", citation = cit)
      write_csv_with_meta(dic_f, DATA_DICT, "GST Insights Master Data Dictionary", "Metadata Definitions", "deAsra Foundation & FLAME University", max(CHANGE_LOG$Date), "Data and methods", citation = cit)
      write_csv_with_meta(chg_f, CHANGE_LOG, "GST Insights Master Database Change Log", "Version History", "deAsra Foundation & FLAME University", max(CHANGE_LOG$Date), "Data and methods", citation = cit)

      writeLines(c(
        "GST INSIGHTS - MASTER DATA PACKAGE",
        "==================================",
        paste("Generated:", Sys.Date()),
        paste("Version:", tail(CHANGE_LOG$Version, 1), "(", max(CHANGE_LOG$Date), ")"),
        "",
        "Files Included:",
        "1. GST_Insights_Master_DB.csv         - Tidy long-format master database across all dashboard datasets.",
        "2. GST_Insights_Data_Dictionary.csv   - Definitions, units, sources, and periodicity for every indicator code.",
        "3. GST_Insights_Change_Log.csv        - Release and schema revision history.",
        "",
        paste("Rows in Master DB:", nrow(mdb)),
        paste("Datasets Covered:", paste(unique(mdb$dataset), collapse = ", ")),
        paste("Indicators in Dictionary:", nrow(DATA_DICT)),
        "",
        paste("Citation:", cit),
        "Contact: insight@deasra.co.in | Knowledge Partner: FLAME University, Pune"
      ), rdm_f)

      write_store_zip(file, c(mdb_f, dic_f, chg_f, rdm_f))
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
      sprintf("Across %s, workers in GST-registered businesses create more value per year -up to %.1fx higher in %s (Rs %s vs Rs %s per worker).",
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
      filename = function() paste0("GST_INSIGHTS_ASUSE_Page_Long_", Sys.Date(), ".csv"),
      content = function(file) {
        write_asuse_dl(file, build_page_long_dash10(), "ASUSE 2025 Enterprise Coverage Page Long-Format Dataset (Breakdowns, State Reach & Formalization)", "Count / % / Workers / Rs / Per 1,000", source = "MoSPI ASUSE 2025 & GSTN GSTR-3B", filters = "All Rounds, All States, All Dimensions & Formalization Metrics")
      }
    )

    output$cov_state_page_long_dl <- downloadHandler(
      filename = function() paste0("GST_INSIGHTS_ASUSE_Page_Long_", Sys.Date(), ".csv"),
      content = function(file) {
        write_asuse_dl(file, build_page_long_dash10(), "ASUSE 2025 Enterprise Coverage Page Long-Format Dataset (Breakdowns, State Reach & Formalization)", "Count / % / Workers / Rs / Per 1,000", source = "MoSPI ASUSE 2025 & GSTN GSTR-3B", filters = "All Rounds, All States, All Dimensions & Formalization Metrics")
      }
    )

    output$cov_state_map_csv <- downloadHandler(
      filename = function() paste0("ASUSE_State_Map_", input$cov_st_metric, "_", Sys.Date(), ".csv"),
      content = function(file) {
        met <- if (!is.null(input$cov_st_metric) && input$cov_st_metric %in% names(COV_MAP_SPEC)) input$cov_st_metric else "asuse_pct"
        spec <- COV_MAP_SPEC[[met]]
        out <- cov_states_d() %>% transmute(survey_round, state, selected_metric = spec$title, value = .data[[spec$state_col]], enterprises_total, enterprises_gst, gst_registered_pct, gst_taxpayers_elig, gst_per_1000_ent)
        write_asuse_dl(file, out, paste("ASUSE State Map:", spec$title), spec$title, source = "MoSPI ASUSE 2025 & GSTN GSTR-3B", asof = paste(input$cov_round, "& Latest GSTR-3B"), filters = paste0("Round=", input$cov_round, "; Metric=", spec$title))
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
            subtitle = paste0("MoSPI ASUSE 2025 (unit-level weighted estimates) & GSTN GSTR-3B | Metric: ", spec$title),
            caption = paste0("Source: MoSPI ASUSE 2025 & GSTN GSTR-3B | ", ASUSE_CITATION)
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

# Run the combined app
shinyApp(ui, server)
