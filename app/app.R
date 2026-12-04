# =============================================================================
# EDGESCREENER — Bloomberg Terminal Style Dashboard
# =============================================================================
source("global.R")

# Load new quant outputs (graceful fallback if not yet generated)
# Through load_csv like everything else. These two read a bare filename, which
# resolves only when the working directory happens to be the app folder — the
# same assumption that left the whole app rendering with no data behind it on
# Connect Cloud. Both tables would have silently gone empty.
top15_data   <- load_csv("top15_sweetspot.csv")
unicorn_data <- load_csv("top15_unicorns.csv")

# =============================================================================
# CSS — Pure Bloomberg DNA
# =============================================================================
bloomberg_css <- "
@import url('https://fonts.googleapis.com/css2?family=IBM+Plex+Mono:wght@300;400;500;600&family=IBM+Plex+Sans:wght@300;400;500;600;700&display=swap');

:root {
  --bg:      #0A0A0A;
  --s1:      #111111;
  --s2:      #181818;
  --s3:      #222222;
  --border:  #2A2A2A;
  --border2: #333333;
  /* Bloomberg's amber sits warmer and lighter than the orange this used, and
     the terminal pairs it with a blue for structural chrome — headers and
     labels in blue, data in amber, so the eye separates frame from content. */
  --orange:  #FF9E1B;
  --orange2: #FFB547;
  --orange3: #FFCC80;
  --tealhdr: #1B4F72;
  --hdrtext: #7FB3D5;
  --text:    #E8E8E8;
  --text2:   #AAAAAA;
  --muted:   #666666;
  --green:   #00C853;
  --red:     #FF3D00;
  --yellow:  #FFD600;
  --cyan:    #00B8D9;
  --mono:    'IBM Plex Mono', monospace;
  --sans:    'IBM Plex Sans', sans-serif;
}

*, *::before, *::after { box-sizing: border-box; margin:0; padding:0; }
html, body { background:var(--bg); color:var(--text); font-family:var(--sans);
             font-size:13px; min-height:100vh; overflow-x:hidden; }

/* ── SCROLLBAR ── */
::-webkit-scrollbar { width:5px; height:5px; }
::-webkit-scrollbar-track { background:var(--bg); }
::-webkit-scrollbar-thumb { background:var(--border2); border-radius:2px; }

/* ── TICKER TAPE ── */
.ticker-wrap {
  background:var(--s1); border-bottom:1px solid var(--border);
  overflow:hidden; height:32px; display:flex; align-items:center;
  position:sticky; top:0; z-index:999;
}
.ticker-label {
  background:var(--orange); color:#000; font-family:var(--mono);
  font-size:11px; font-weight:600; padding:0 14px; height:100%;
  display:flex; align-items:center; white-space:nowrap; flex-shrink:0;
  letter-spacing:0.5px;
}
.ticker-scroll-wrap { overflow:hidden; flex:1; }
/* The strip says LIVE. When quotes are being served from a backed-off cache
   they can be up to five minutes old, so the strip has to stop saying it. */
.ticker-label.delayed { background:#8a6d3b !important; color:#0D0D0D !important; }
.ticker-content {
  display:flex; gap:0; white-space:nowrap;
  animation:ticker-scroll 60s linear infinite;
}
/* Pausing on hover is not decoration: the tape scrolls, and a moving target
   cannot be clicked reliably. */
.ticker-content:hover { animation-play-state:paused; }
@keyframes ticker-scroll {
  0%   { transform:translateX(0); }
  100% { transform:translateX(-50%); }
}
.ticker-item {
  display:inline-flex; align-items:center; gap:8px;
  padding:0 18px; border-right:1px solid var(--border2);
  height:32px; font-family:var(--mono); font-size:11px;
  font-variant-numeric:tabular-nums;
  /* Each entry opens that stock in Deep Dive, so it has to read as a control. */
  cursor:pointer; transition:background .14s ease;
}
.ticker-item:hover {
  background:rgba(255,158,27,0.14);
  box-shadow:inset 0 -2px 0 var(--orange);
}
.ticker-item:hover .ticker-sym { color:#FFFFFF; }
.ticker-sym  { color:var(--orange); font-weight:600; letter-spacing:0.3px; }
.ticker-price { color:var(--text); }
.ticker-up   { color:var(--green); }
.ticker-dn   { color:var(--red); }

/* ── TOPBAR ── */
.topbar {
  background:var(--s1); border-bottom:2px solid var(--orange);
  display:flex; align-items:center; justify-content:space-between;
  padding:0 20px; height:48px; position:sticky; top:32px; z-index:998;
}
.topbar-logo {
  font-family:var(--mono); font-size:18px; font-weight:600;
  color:var(--orange); letter-spacing:2px; text-transform:uppercase;
}
.topbar-logo span { color:var(--text2); font-size:11px; font-weight:300;
                    margin-left:12px; letter-spacing:1px; }
.topbar-nav { display:flex; gap:0; height:100%; min-width:0; }
/* The bar needs 1075px for the brand, seven nav items and the clock, so it
   spilled past the viewport on a 1024-wide laptop and forced the whole page
   to scroll sideways. Tighten it rather than letting it push the layout. */
@media (max-width:1200px) {
  .topbar { padding:0 12px; }
  .topbar-nav-item { padding:0 10px; font-size:10px; letter-spacing:0.2px; }
  .topbar-sub { display:none; }
  .topbar-time { font-size:10px; }
}
@media (max-width:1080px) {
  .topbar-nav-item { padding:0 7px; font-size:9px; }
  .topbar-logo { font-size:13px; }
}
.topbar-nav-item {
  display:flex; align-items:center; padding:0 18px;
  font-family:var(--mono); font-size:11px; font-weight:500;
  color:var(--muted); cursor:pointer; letter-spacing:0.5px;
  border-bottom:3px solid transparent; margin-bottom:-2px;
  text-transform:uppercase; transition:all 0.15s;
  border-right:1px solid var(--border);
  white-space:nowrap;
}
.topbar-nav-item:hover  { color:var(--orange); background:rgba(255,107,0,0.05); }
.topbar-nav-item.active { color:var(--orange); border-bottom-color:var(--orange);
                           background:rgba(255,107,0,0.08); }
.topbar-time {
  font-family:var(--mono); font-size:11px; color:var(--muted);
  text-align:right; line-height:1.6;
}

/* ── LAYOUT ── */
.terminal-body { padding:16px 20px; }
.tab-pane      { display:none; }
.tab-pane.active { display:block; }

/* ── SECTION HEADER ── */
/* ── KPI STRIP ── */
.kpi-strip {
  display:grid; grid-template-columns:repeat(6,1fr);
  gap:1px; background:var(--border); margin-bottom:16px;
  border:1px solid var(--border);
}
.kpi-cell {
  background:var(--s1); padding:12px 14px;
  transition:background 0.15s;
}
.kpi-cell:hover { background:var(--s2); }
.kpi-k { font-family:var(--mono); font-size:9px; color:var(--muted);
         text-transform:uppercase; letter-spacing:1px; margin-bottom:6px; }
.kpi-v { font-family:var(--mono); font-size:22px; font-weight:600;
         color:var(--orange); line-height:1; }
.kpi-s { font-size:10px; color:var(--muted); margin-top:3px; font-family:var(--mono); }

/* ── PANEL ── */
.panel {
  background:var(--s1); border:1px solid var(--border2);
  margin-bottom:10px;
}
/* A solid header bar rather than a tinted strip: the terminal marks every
   panel with a filled band so the screen reads as a grid of framed windows. */
.panel-head {
  background:var(--tealhdr); border-bottom:1px solid #2E6F9E;
  padding:5px 10px; display:flex; align-items:center; justify-content:space-between;
}
.panel-head-title {
  font-family:var(--mono); font-size:10px; font-weight:700;
  color:#FFFFFF; text-transform:uppercase; letter-spacing:1.2px;
}
.panel-head-meta {
  font-family:var(--mono); font-size:9px; color:var(--hdrtext); letter-spacing:0.5px;
}
.panel-body { padding:9px 10px; }

/* ── GRID LAYOUTS ── */
.g2  { display:grid; grid-template-columns:1fr 1fr;         gap:16px; }
.g3  { display:grid; grid-template-columns:1fr 1fr 1fr;     gap:16px; }
.g73 { display:grid; grid-template-columns:7fr 3fr;         gap:16px; }
.g64 { display:grid; grid-template-columns:6fr 4fr;         gap:16px; }
.g84 { display:grid; grid-template-columns:8fr 4fr;         gap:16px; }
.g55 { display:grid; grid-template-columns:5fr 5fr;         gap:16px; }
.g345 { display:grid; grid-template-columns:3fr 4fr 5fr;    gap:16px; }
.g442 { display:grid; grid-template-columns:4fr 4fr 2fr;    gap:16px; }
/* Grid items default to min-width:auto, so a column refuses to shrink below
   its content and a wide table pushes the whole grid past the viewport — the
   body measured 1778px inside a 1275px window, forcing a horizontal scroll on
   the page itself. min-width:0 lets the column shrink, which is what finally
   lets overflow-x on the inner wrapper do its job. */
.g2 > *, .g3 > *, .g73 > *, .g64 > *, .g84 > *, .g55 > *, .g345 > *, .g442 > * {
  min-width:0;
}
.panel { min-width:0; }
/* Anything that can be wider than its column scrolls inside itself. */
.panel-body { min-width:0; }
.ss-table-wrap, .panel-body .dataTables_wrapper { overflow-x:auto; max-width:100%; }
.panel-head { gap:10px; }
.panel-head-title { white-space:nowrap; }
.panel-head-meta {
  min-width:0; overflow:hidden; text-overflow:ellipsis; white-space:nowrap;
}

/* ── DATA TABLE OVERRIDES ── */
.dataTables_wrapper { font-size:11px; }
table.dataTable { background:transparent !important; color:var(--text) !important;
                  border-collapse:collapse !important; width:100% !important; }
/* Column headers get the same blue band as panel headers, so a table reads as
   a framed window rather than floating text. Terminal screens are dense: the
   row padding below is deliberately tight. */
table.dataTable thead th {
  background:var(--tealhdr) !important; color:#FFFFFF !important;
  border-bottom:1px solid #2E6F9E !important;
  font-family:var(--mono) !important; font-size:9px !important;
  text-transform:uppercase !important; letter-spacing:0.8px !important;
  font-weight:700 !important; padding:5px 9px !important;
  white-space:nowrap !important;
}
/* A rule under every cell drew a full grid across the table and made 20 rows
   read as 20 boxes. Rows are separated by alternating tone instead, which
   groups a row visually without ruling it off. */
table.dataTable tbody td {
  padding:4px 9px !important; border:0 !important;
  background:transparent !important; font-family:var(--mono) !important;
  font-size:11px !important; vertical-align:middle !important;
  /* Cells were wrapping: company names, rating labels and driver names each
     broke onto two lines, and the signal list onto four, so every row rendered
     as a ragged stack of 2-4 text lines at uneven heights. One line per cell
     keeps rows uniform and scannable; the wide tables already scroll
     horizontally, and anything too long is elided. */
  white-space:nowrap !important;
  overflow:hidden !important; text-overflow:ellipsis !important;
  max-width:230px !important;
}
/* Signal lists are the longest field and the least essential to read in full. */
table.dataTable tbody td:nth-last-child(3) { max-width:170px !important; }
table.dataTable tbody tr { background:transparent !important; }
table.dataTable tbody tr:nth-child(even) td { background:rgba(255,255,255,0.022) !important; }
/* Tabular figures so digits line up in a column, as they do on a terminal. */
table.dataTable tbody td, table.dataTable thead th {
  font-variant-numeric: tabular-nums;
}
table.dataTable tbody tr td { transition:background .15s ease; }
table.dataTable tbody tr:hover td { background:rgba(255,107,0,0.07) !important; }
/* One hairline under the header keeps the columns anchored without a grid. */
table.dataTable thead th {
  border-bottom:1px solid var(--border2) !important;
  white-space:nowrap !important;
}
/* Rating pills and badges must not break across lines inside their cell. */
table.dataTable tbody td .pill,
table.dataTable tbody td .unicorn-badge { white-space:nowrap !important; }
/* Rows in the browse tables open that stock in Deep Dive, so they need to read
   as interactive rather than as static cells. */
/* Live TV channel buttons */
.tv-btn {
  background:#141414 !important; color:var(--text2) !important;
  border:1px solid var(--border) !important; border-radius:0 !important;
  font-family:var(--mono) !important; font-size:10px !important;
  letter-spacing:1px; text-transform:uppercase; padding:8px 16px !important;
  transition:background .18s ease, border-color .18s ease, color .18s ease;
}
.tv-btn.tv-on {
  background:#1C1608 !important; border-color:var(--orange) !important;
  color:var(--orange) !important;
}
.tv-btn:hover {
  background:#1C1608 !important; border-color:var(--orange) !important;
  color:var(--orange) !important;
}
/* Live wire rows */
.wire-item {
  padding:9px 0; border-bottom:1px solid var(--border);
  transition:background .16s ease, padding-left .16s ease;
}
.wire-item:hover { background:rgba(255,107,0,0.05); padding-left:6px; }
.wire-item a { text-decoration:none; }

table.dataTable.row-clickable tbody tr { cursor:pointer; }
table.dataTable.row-clickable tbody tr:hover td {
  background:rgba(255,107,0,0.10) !important;
  box-shadow:inset 2px 0 0 var(--orange);
}
.dataTables_info, .dataTables_length, .dataTables_filter, .dataTables_paginate {
  color:var(--muted) !important; font-size:10px !important;
  font-family:var(--mono) !important; margin-top:10px !important;
}
.dataTables_filter input, .dataTables_length select {
  background:var(--s2) !important; border:1px solid var(--border2) !important;
  color:var(--text) !important; padding:4px 8px !important; font-size:11px !important;
}
.paginate_button { color:var(--muted) !important; }
.paginate_button.current, .paginate_button.current:hover {
  background:rgba(255,107,0,0.2) !important; color:var(--orange) !important;
  border:1px solid var(--orange) !important;
}

/* ── RATING PILLS ── */
.r-sb { color:#00C853; font-weight:700; }
.r-b  { color:#64DD17; }
.r-h  { color:#FFD600; }
.r-u  { color:#FF6D00; }
.r-av { color:#FF3D00; }

/* ── SCORE BAR ── */
.sbar { display:flex; align-items:center; gap:6px; }
.sbar-track { flex:1; height:4px; background:var(--border2); }
.sbar-fill  { height:100%; }
.sbar-val   { font-family:var(--mono); font-size:11px; min-width:26px; text-align:right; color:var(--text); }

/* ── FILTER ROW ── */
.filter-bar { display:flex; gap:12px; align-items:flex-end; flex-wrap:wrap; margin-bottom:16px; }
.filter-grp { display:flex; flex-direction:column; gap:4px; }
.filter-lbl { font-family:var(--mono); font-size:9px; color:var(--muted);
              text-transform:uppercase; letter-spacing:1px; }
.selectize-input  { background:var(--s2) !important; border:1px solid var(--border2) !important;
                    color:var(--text) !important; font-size:11px !important;
                    font-family:var(--mono) !important; box-shadow:none !important; }
.selectize-dropdown { background:var(--s2) !important; border:1px solid var(--border2) !important;
                      color:var(--text) !important; font-family:var(--mono) !important; font-size:11px !important; }
.selectize-dropdown .option:hover, .selectize-dropdown .active { background:var(--s3) !important; color:var(--orange) !important; }
.irs--shiny .irs-bar, .irs--shiny .irs-bar--single { background:var(--orange) !important; border-color:var(--orange) !important; }
.irs--shiny .irs-handle { background:var(--orange) !important; border-color:var(--orange2) !important; }
.irs--shiny .irs-single { background:var(--s3) !important; color:var(--orange) !important; font-family:var(--mono) !important; font-size:10px !important; }
.irs--shiny .irs-line  { background:var(--border2) !important; }
.checkbox label { color:var(--text2) !important; font-family:var(--mono) !important; font-size:11px !important; }

/* ── METRIC TABLE ── */
.mt { width:100%; border-collapse:collapse; }
.mt td { padding:6px 0; border-bottom:1px solid var(--border); font-family:var(--mono); font-size:11px; }
.mt tr:last-child td { border:none; }
.mt .mk { color:var(--muted); }
.mt .mv { text-align:right; color:var(--text); font-weight:500; }

/* ── SHORT INFO GRID ── */
.si-grid { display:grid; grid-template-columns:1fr 1fr; gap:10px; margin-bottom:12px; }
.si-cell { background:var(--s2); border:1px solid var(--border); padding:12px; }
.si-k  { font-family:var(--mono); font-size:9px; color:var(--muted); text-transform:uppercase; letter-spacing:1px; margin-bottom:5px; }
.si-v  { font-family:var(--mono); font-size:18px; font-weight:600; color:var(--text); }
.squeeze-badge { padding:12px; text-align:center; font-family:var(--mono); font-weight:600; font-size:13px; letter-spacing:1px; text-transform:uppercase; border:1px solid; }
.sq-hc  { color:var(--red);    border-color:var(--red);    background:rgba(255,61,0,0.1); }
.sq-wl  { color:var(--yellow); border-color:var(--yellow); background:rgba(255,214,0,0.1); }
.sq-ls  { color:var(--cyan);   border-color:var(--cyan);   background:rgba(0,184,217,0.1); }
.sq-ns  { color:var(--muted);  border-color:var(--border); background:var(--s2); }

/* Classes below are generated at runtime by DataTables, ionRangeSlider and
   selectize, and by the DT row callback (.comp-highlight) and the regime badge
   (.regime-*, built with paste0). They appear unused to a naive grep of this
   file — they are not. */

/* ── NEWS FEED ── */
/* ── WSB TRENDING ── */
.wsb-item { display:flex; align-items:center; gap:10px; padding:8px 12px; border-bottom:1px solid var(--border); font-family:var(--mono); font-size:11px; transition:background 0.15s; }
.wsb-item:hover { background:rgba(255,107,0,0.04); }
.wsb-item:last-child { border:none; }
.wsb-rank { color:var(--muted); min-width:24px; font-weight:600; font-size:10px; }
.wsb-sym  { color:var(--orange); font-weight:700; min-width:55px; letter-spacing:0.3px; }
.wsb-name { color:var(--text2); flex:1; font-size:10px; overflow:hidden; text-overflow:ellipsis; white-space:nowrap; }
.wsb-mentions { color:var(--text); font-weight:600; min-width:45px; text-align:right; }
.wsb-upvotes  { color:var(--muted); min-width:50px; text-align:right; font-size:10px; }
.wsb-momentum { font-size:9px; font-weight:700; min-width:65px; text-align:right; letter-spacing:0.3px; }
.wsb-surge  { color:#FF3D00; }
.wsb-rise   { color:#00C853; }
.wsb-fade   { color:#FF6B00; }
.wsb-fall   { color:#FF3D00; }
.wsb-steady { color:#666666; }

/* ── STOCKTWITS ── */
.st-item { display:flex; align-items:center; gap:10px; padding:8px 12px; border-bottom:1px solid var(--border); font-family:var(--mono); font-size:11px; transition:background 0.15s; }
.st-item:hover { background:rgba(0,184,217,0.04); }
.st-item:last-child { border:none; }
.st-rank  { color:var(--muted); min-width:20px; font-weight:600; font-size:10px; }
.st-sym   { color:var(--cyan); font-weight:700; min-width:55px; letter-spacing:0.3px; }
.st-name  { color:var(--text2); flex:1; font-size:10px; overflow:hidden; text-overflow:ellipsis; white-space:nowrap; }
.st-watch { color:var(--text); font-weight:600; min-width:50px; text-align:right; font-size:10px; }
.st-sent  { font-size:9px; font-weight:700; min-width:75px; text-align:right; letter-spacing:0.3px; }
.st-bull  { color:#00C853; }
.st-bear  { color:#FF3D00; }
.st-neut  { color:#666666; }

/* ── DISCLAIMER GATE ── */
/* Rendered as static markup so it paints before Shiny connects, and dismissed
   by plain JS — it holds no reactive state and cannot affect any output. */
#disclaimer-gate {
  position:fixed; inset:0; z-index:100000;
  background:rgba(6,6,6,0.97);
  display:flex; align-items:center; justify-content:center;
  padding:24px; overflow-y:auto;
}
#disclaimer-gate.hidden { display:none; }
.dg-card {
  background:var(--s1); border:1px solid var(--border2);
  border-top:3px solid var(--orange);
  max-width:620px; width:100%; padding:30px 32px 26px;
  box-shadow:0 24px 70px rgba(0,0,0,0.75);
}
.dg-eyebrow {
  font-family:var(--mono); font-size:9.5px; letter-spacing:2px;
  text-transform:uppercase; color:var(--orange); margin-bottom:14px;
}
.dg-title {
  font-family:var(--mono); font-size:19px; font-weight:600; color:var(--text);
  letter-spacing:0.5px; margin-bottom:16px; line-height:1.3;
}
.dg-card p {
  font-size:12.5px; line-height:1.65; color:var(--text2); margin-bottom:11px;
}
.dg-card strong { color:var(--text); font-weight:600; }
.dg-flag {
  border-left:3px solid var(--yellow); background:rgba(255,214,0,0.05);
  padding:11px 14px; margin:14px 0 16px;
}
.dg-flag p { margin:0; font-size:12px; color:var(--text2); }
.dg-btn {
  display:block; width:100%; margin-top:20px; padding:13px;
  background:var(--orange); color:#000; border:none; cursor:pointer;
  font-family:var(--mono); font-size:12px; font-weight:600;
  letter-spacing:1.5px; text-transform:uppercase; transition:background 0.15s;
}
.dg-btn:hover { background:var(--orange2); }
.dg-btn:focus-visible { outline:2px solid var(--cyan); outline-offset:2px; }
.dg-foot {
  margin-top:14px; font-family:var(--mono); font-size:10px;
  color:var(--muted); text-align:center; line-height:1.5;
}
@media (max-width:600px) {
  .dg-card { padding:22px 20px 20px; }
  .dg-title { font-size:16px; }
}

/* ── METHODOLOGY PAGE ── */
.doc { max-width:1100px; }
.doc h2 { font-family:var(--mono); font-size:13px; color:var(--orange); letter-spacing:1.5px;
          text-transform:uppercase; margin:26px 0 10px; padding-bottom:6px;
          border-bottom:1px solid var(--border); }
.doc h2:first-child { margin-top:0; }
.doc p  { font-size:12.5px; line-height:1.65; color:var(--text2); margin-bottom:10px; }
.doc strong { color:var(--text); font-weight:600; }
.doc code { font-family:var(--mono); font-size:11px; background:var(--s2);
            border:1px solid var(--border); padding:1px 5px; color:var(--orange3); }
.doc pre  { font-family:var(--mono); font-size:11px; background:var(--s2);
            border:1px solid var(--border); border-left:3px solid var(--orange);
            padding:12px 14px; margin:10px 0 14px; overflow-x:auto;
            color:var(--text2); line-height:1.6; }
.doc ul { margin:0 0 12px 18px; }
.doc li { font-size:12.5px; line-height:1.6; color:var(--text2); margin-bottom:6px; }
.dtable { width:100%; border-collapse:collapse; margin:8px 0 16px; font-size:11.5px; }
.dtable th { font-family:var(--mono); font-size:9.5px; text-transform:uppercase;
             letter-spacing:1px; color:var(--muted); text-align:left;
             padding:7px 10px; border-bottom:1px solid var(--border2); }
.dtable td { padding:7px 10px; border-bottom:1px solid var(--border);
             color:var(--text2); vertical-align:top; }
.dtable td.num { font-family:var(--mono); text-align:right;
                 font-variant-numeric:tabular-nums; color:var(--text); }
.dtable tr:last-child td { border-bottom:none; }
.callout { border:1px solid var(--border2); border-left:3px solid var(--yellow);
           background:rgba(255,214,0,0.04); padding:12px 14px; margin:12px 0 16px; }
.callout .ct { font-family:var(--mono); font-size:9.5px; color:var(--yellow);
               text-transform:uppercase; letter-spacing:1px; margin-bottom:6px; }
.callout p { margin-bottom:6px; font-size:12px; }
.callout p:last-child { margin-bottom:0; }
.statrow { display:grid; grid-template-columns:repeat(4,1fr); gap:1px;
           background:var(--border); margin:6px 0 16px; }
.statcell { background:var(--s2); padding:14px; }
.statcell .k { font-family:var(--mono); font-size:9px; color:var(--muted);
               text-transform:uppercase; letter-spacing:1px; margin-bottom:6px; }
.statcell .v { font-family:var(--mono); font-size:20px; font-weight:600; color:var(--orange); }
.statcell .s { font-size:10px; color:var(--muted); margin-top:3px; }
@media (max-width:860px){ .statrow { grid-template-columns:repeat(2,1fr); } }

/* ── EARNINGS ROW ── */
.earn-item { display:flex; align-items:center; gap:10px; padding:7px 0; border-bottom:1px solid var(--border); font-family:var(--mono); font-size:11px; }
.earn-item:last-child { border:none; }
.earn-clickable { cursor:pointer; transition:background .14s ease, padding-left .14s ease; }
.earn-clickable:hover {
  background:rgba(255,158,27,0.10);
  padding-left:6px;
  box-shadow:inset 2px 0 0 var(--orange);
}
.earn-date   { color:var(--muted); min-width:80px; }
.earn-time   { color:var(--text2); font-size:10px; }
.earn-eps    { margin-left:auto; color:var(--text); }

/* ── MACRO PANEL ── */
.macro-grid { display:grid; grid-template-columns:repeat(3,1fr); gap:10px; margin-bottom:14px; }
.macro-cell { background:var(--s2); border:1px solid var(--border); padding:12px; }
.macro-k    { font-family:var(--mono); font-size:9px; color:var(--muted); text-transform:uppercase; letter-spacing:1px; margin-bottom:6px; }
.macro-v    { font-family:var(--mono); font-size:20px; font-weight:600; color:var(--orange); }
.macro-sub  { font-family:var(--mono); font-size:9px; color:var(--muted); margin-top:3px; }

/* ── DCF TABLE ── */
.dcf-row { display:flex; justify-content:space-between; padding:6px 0; border-bottom:1px solid var(--border); font-family:var(--mono); font-size:11px; }
.dcf-row:last-child { border:none; }
.dcf-lbl { color:var(--muted); }
.dcf-val { color:var(--text); font-weight:500; }
.dcf-upside-pos { color:var(--green); font-size:15px; font-weight:700; }
.dcf-upside-neg { color:var(--red);   font-size:15px; font-weight:700; }

/* ── VBOX ROW ── */
.vbox-row { display:grid; grid-template-columns:repeat(4,1fr); gap:1px; background:var(--border); margin-bottom:16px; }
.vbox { background:var(--s1); padding:12px 14px; }
.vbox-v { font-family:var(--mono); font-size:26px; font-weight:600; color:var(--orange); }
.vbox-k { font-family:var(--mono); font-size:9px; color:var(--muted); text-transform:uppercase; letter-spacing:1px; margin-top:4px; }

/* ── PEER COMPS ── */
.comp-highlight td { background:rgba(255,107,0,0.08) !important; }

/* ── SWEET SPOT / UNICORN TABLES ── */
.ss-table-wrap  { overflow-x:auto; }
.conf-bar       { display:flex; align-items:center; gap:6px; }
.conf-track     { flex:1; height:4px; background:var(--s3); border-radius:2px; }
.conf-fill      { height:4px; border-radius:2px; }
.conf-val       { font-family:var(--mono); font-size:10px; color:var(--text2); min-width:28px; }
.exp-ret        { font-family:var(--mono); font-size:11px; font-weight:600; }
.exp-ret.pos    { color:var(--green); }
.exp-ret.neg    { color:var(--red); }
.regime-badge   { display:inline-block; font-family:var(--mono); font-size:9px;
                  font-weight:600; padding:2px 6px; border-radius:2px; letter-spacing:0.5px; }
.regime-NEUTRAL  { background:rgba(0,184,217,0.15); color:var(--cyan); border:1px solid rgba(0,184,217,0.3); }
.regime-HIGH_RATE{ background:rgba(255,61,0,0.15);  color:var(--red);  border:1px solid rgba(255,61,0,0.3); }
.regime-LOW_RATE { background:rgba(0,200,83,0.15);  color:var(--green);border:1px solid rgba(0,200,83,0.3); }
.regime-RISK_OFF { background:rgba(255,214,0,0.15); color:var(--yellow);border:1px solid rgba(255,214,0,0.3); }
.regime-INVERTED { background:rgba(255,61,0,0.15);  color:var(--red);  border:1px solid rgba(255,61,0,0.3); }
.unicorn-badge  { display:inline-block; font-family:var(--mono); font-size:9px;
                  font-weight:700; padding:2px 7px; border-radius:2px;
                  background:rgba(255,107,0,0.18); color:var(--orange);
                  border:1px solid rgba(255,107,0,0.4); letter-spacing:0.5px; }
.panel-head-regime { display:flex; align-items:center; gap:10px; }
.ss-rank        { font-family:var(--mono); font-size:13px; font-weight:700;
                  color:var(--orange); min-width:22px; }
"

# =============================================================================
# MOBILE CSS — injected separately so it's easy to update
# =============================================================================
mobile_css <- "

/* ═══════════════════════════════════════════════════════════════
   MOBILE-FIRST RESPONSIVE OVERRIDES
   Breakpoints: 480px (phone), 768px (tablet), 1024px (desktop)
═══════════════════════════════════════════════════════════════ */

/* ── HAMBURGER BUTTON ── */
.hamburger {
  display: none;
  flex-direction: column;
  justify-content: space-between;
  width: 28px;
  height: 20px;
  cursor: pointer;
  padding: 2px 0;
  flex-shrink: 0;
  margin-left: 12px;
}
.hamburger span {
  display: block;
  width: 100%;
  height: 2px;
  background: var(--orange);
  border-radius: 2px;
  transition: all 0.25s ease;
  transform-origin: center;
}
.hamburger.open span:nth-child(1) { transform: translateY(9px) rotate(45deg); }
.hamburger.open span:nth-child(2) { opacity: 0; transform: scaleX(0); }
.hamburger.open span:nth-child(3) { transform: translateY(-9px) rotate(-45deg); }

/* ── TOPBAR RIGHT GROUPING ── */
.topbar-right {
  display: flex;
  align-items: center;
  gap: 8px;
  flex-shrink: 0;
}

/* ── MOBILE DROPDOWN NAV ── */
.mobile-nav {
  display: none;
  position: fixed;
  top: 80px;
  left: 0;
  right: 0;
  background: var(--s1);
  border-bottom: 2px solid var(--orange);
  z-index: 997;
  max-height: 0;
  overflow: hidden;
  transition: max-height 0.3s ease;
  box-shadow: 0 8px 24px rgba(0,0,0,0.6);
}
.mobile-nav.open {
  max-height: 400px;
}
.mobile-nav-item {
  display: block;
  padding: 14px 20px;
  font-family: var(--mono);
  font-size: 13px;
  font-weight: 500;
  color: var(--muted);
  text-transform: uppercase;
  letter-spacing: 1px;
  border-bottom: 1px solid var(--border);
  cursor: pointer;
  transition: all 0.15s;
  -webkit-tap-highlight-color: transparent;
}
.mobile-nav-item:hover,
.mobile-nav-item.active {
  color: var(--orange);
  background: rgba(255,107,0,0.08);
  padding-left: 28px;
}
.mobile-nav-item:last-child { border-bottom: none; }

/* ════════════════════════════════
   TABLET  (max-width: 1024px)
════════════════════════════════ */
@media (max-width: 1024px) {
  .g73  { grid-template-columns: 1fr; }
  .g84  { grid-template-columns: 1fr; }
  .g64  { grid-template-columns: 1fr; }
  .g442 { grid-template-columns: 1fr 1fr; }
  .kpi-strip { grid-template-columns: repeat(3, 1fr); }
}

/* ════════════════════════════════
   MOBILE  (max-width: 768px)
════════════════════════════════ */
@media (max-width: 768px) {

  /* Base font larger for readability */
  html, body { font-size: 14px; }

  /* Show hamburger, hide desktop nav */
  .hamburger { display: flex; }
  .mobile-nav { display: block; }
  #topbar-nav-desktop { display: none !important; }

  /* Topbar compact */
  .topbar {
    padding: 0 14px;
    height: 48px;
    top: 28px;
  }
  .topbar-logo {
    font-size: 14px;
    letter-spacing: 1px;
  }
  .topbar-logo span { display: none; }
  .topbar-time { display: none; }

  /* Ticker smaller */
  .ticker-wrap { height: 28px; }
  .ticker-item { padding: 0 14px; font-size: 10px; }
  .ticker-label { font-size: 10px; padding: 0 10px; }

  /* Body padding */
  .terminal-body { padding: 10px 12px; }

  /* KPI strip — 2 columns on phone */
  .kpi-strip { grid-template-columns: repeat(2, 1fr); }
  .kpi-v { font-size: 18px; }
  .kpi-k { font-size: 8px; }
  .kpi-cell { padding: 10px 12px; }

  /* All grids stack */
  .g2   { grid-template-columns: 1fr; }
  .g3   { grid-template-columns: 1fr; }
  .g55  { grid-template-columns: 1fr; }
  .g345 { grid-template-columns: 1fr; }
  .g73  { grid-template-columns: 1fr; }
  .g84  { grid-template-columns: 1fr; }
  .g64  { grid-template-columns: 1fr; }
  .g442 { grid-template-columns: 1fr; }

  /* Panels */
  .panel { margin-bottom: 12px; }
  .panel-body { padding: 10px; }
  .panel-head { padding: 8px 10px; }
  .panel-head-title { font-size: 9px; }

  /* Tables — horizontal scroll, bigger tap targets */
  .dataTables_wrapper { overflow-x: auto; -webkit-overflow-scrolling: touch; }
  table.dataTable tbody td {
    padding: 10px 8px !important;
    font-size: 11px !important;
    white-space: nowrap !important;
  }
  table.dataTable thead th {
    padding: 10px 8px !important;
    font-size: 9px !important;
    white-space: nowrap !important;
  }
  .dataTables_filter input {
    width: 120px !important;
    font-size: 12px !important;
    padding: 6px 8px !important;
  }
  .dataTables_length select { font-size: 12px !important; }

  /* Inputs & dropdowns — bigger touch targets */
  .selectize-input {
    font-size: 13px !important;
    padding: 8px 10px !important;
    min-height: 40px !important;
  }
  .checkbox label {
    font-size: 12px !important;
    padding: 6px 0 !important;
  }
  .irs--shiny .irs-handle {
    width: 24px !important;
    height: 24px !important;
  }

  /* Filter bar stacks vertically */
  .filter-bar {
    flex-direction: column;
    align-items: stretch;
    gap: 10px;
  }
  .filter-grp { width: 100%; }
  .selectize-input { width: 100% !important; }

  /* Deep Dive score boxes */
  .vbox-row { grid-template-columns: repeat(2, 1fr); }
  .vbox-v   { font-size: 20px; }
  .vbox-k   { font-size: 8px; }
  .vbox     { padding: 10px 12px; }

  /* Deep Dive stock selector */
  div[style*=\"min-width:180px\"] { min-width: 100% !important; width: 100% !important; }
  div[style*=\"display:flex;align-items:center;gap:20px\"] {
    flex-direction: column !important;
    align-items: stretch !important;
    gap: 10px !important;
  }

  /* Charts — let them be full width */
  .plotly { width: 100% !important; }
  .js-plotly-plot { width: 100% !important; }

  /* Macro grid */
  .macro-grid { grid-template-columns: repeat(2, 1fr) !important; }
  .macro-v { font-size: 16px; }

  /* News feed */
  div[style*=\"max-height:650px\"] { max-height: 400px !important; }
  div[style*=\"max-height:320px\"] { max-height: 250px !important; }

  /* Score bar */
  .sbar-val { font-size: 10px; min-width: 22px; }

  /* Buttons */
  .btn, button {
    min-height: 36px;
    font-size: 12px !important;
  }
  .shiny-action-button {
    padding: 6px 12px !important;
    font-size: 11px !important;
  }

  /* Short info grid */
  .si-grid { grid-template-columns: 1fr 1fr; gap: 8px; }
  .si-v { font-size: 15px; }
}

/* ════════════════════════════════
   SMALL PHONE  (max-width: 480px)
════════════════════════════════ */
@media (max-width: 480px) {
  .kpi-strip { grid-template-columns: repeat(2, 1fr); }
  .kpi-v { font-size: 16px; }
  .terminal-body { padding: 8px; }

  /* Single column everything */
  .vbox-row { grid-template-columns: 1fr 1fr; }
  .macro-grid { grid-template-columns: 1fr 1fr !important; }

  /* Ticker tape more compact */
  .ticker-item { padding: 0 10px; font-size: 10px; gap: 5px; }
}

/* ════════════════════════════════
   TOUCH DEVICE OVERRIDES
════════════════════════════════ */
@media (hover: none) and (pointer: coarse) {
  /* Remove hover effects that don't work on touch */
  .topbar-nav-item:hover { background: transparent; color: var(--muted); }
  .kpi-cell:hover { background: var(--s1); }
  table.dataTable tbody tr:hover td { background: transparent !important; }

  /* Bigger tap targets */
  .mobile-nav-item { padding: 16px 20px; }
  .topbar-nav-item { padding: 0 14px; min-height: 44px; }

  /* Prevent text selection on tap */
  .topbar-nav-item, .mobile-nav-item, .hamburger {
    -webkit-user-select: none;
    user-select: none;
    -webkit-tap-highlight-color: transparent;
  }
}
"

# =============================================================================
# UI
# =============================================================================
ui <- fluidPage(
  tags$head(
    # The app shipped with no title at all, so the browser tab showed the raw
    # URL and nothing could build a link preview — LinkedIn, Slack and Twitter
    # all got a blank card, which is what made the URL look invalid when pasted.
    tags$title("EdgeScreener — Quantitative Equity Terminal"),
    tags$meta(name="description", content=PAGE_DESC),
    tags$meta(property="og:type",        content="website"),
    tags$meta(property="og:site_name",   content="EdgeScreener"),
    tags$meta(property="og:title",       content="EdgeScreener — Quantitative Equity Terminal"),
    tags$meta(property="og:description", content=PAGE_DESC),
    tags$meta(property="og:url",         content=PAGE_URL),
    tags$meta(name="twitter:card",        content="summary"),
    tags$meta(name="twitter:title",       content="EdgeScreener — Quantitative Equity Terminal"),
    tags$meta(name="twitter:description", content=PAGE_DESC),
    tags$meta(name="viewport", content="width=device-width, initial-scale=1.0, maximum-scale=1.0, user-scalable=no"),
    tags$link(rel="stylesheet", href="https://fonts.googleapis.com/css2?family=IBM+Plex+Mono:wght@300;400;500;600&family=IBM+Plex+Sans:wght@300;400;500;600;700&display=swap"),
    tags$style(HTML(bloomberg_css)),
    tags$style(HTML(mobile_css)),

    # Motion One (motion.dev) — loaded as an ES module from a CDN.
    #
    # Deliberately additive: nothing starts hidden in CSS. Elements are animated
    # FROM opacity 0 in JS only once the library has actually loaded, so a
    # blocked CDN, an offline user or a failed import costs the animation and
    # nothing else. Starting them hidden in CSS would leave the page blank in
    # exactly those cases.
    #
    # Restrained on purpose: a terminal that bounces reads as a toy. Short
    # durations, small distances, no easing overshoot.
    tags$script(HTML("
      window.__motionReady = false;
      window.__reduceMotion =
        window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches;
    ")),
    tags$script(type = "module", HTML("
      if (!window.__reduceMotion) {
        try {
          const m = await import('https://cdn.jsdelivr.net/npm/motion@11.11.13/+esm');
          window.__motion = m;
          window.__motionReady = true;

          // Panels enter on tab switch, staggered so the eye follows the page
          window.animatePane = function (pane) {
            if (!window.__motionReady || !pane) return;
            const items = pane.querySelectorAll('.panel, .kpi-cell, .statcell');
            if (!items.length) return;
            m.animate(items,
              { opacity: [0, 1], transform: ['translateY(6px)', 'translateY(0px)'] },
              { duration: 0.28, delay: m.stagger(0.025), easing: 'ease-out' });
          };

          // Count numeric KPI values up rather than snapping to them
          window.animateCounters = function (root) {
            if (!window.__motionReady) return;
            (root || document).querySelectorAll('.kpi-v, .statcell .v').forEach(function (el) {
              const txt = (el.textContent || '').trim();
              const match = txt.match(/^([+-]?)(\\d[\\d,]*\\.?\\d*)(.*)$/);
              if (!match) return;
              const sign = match[1], suffix = match[3];
              const target = parseFloat(match[2].replace(/,/g, ''));
              if (!isFinite(target)) return;
              const decimals = (match[2].split('.')[1] || '').length;
              m.animate(function (p) {
                el.textContent = sign + (target * p).toFixed(decimals) + suffix;
              }, { duration: 0.5, easing: 'ease-out' });
            });
          };

          window.animatePane(document.querySelector('.tab-pane.active'));
          window.animateCounters(document.querySelector('.tab-pane.active'));
        } catch (e) {
          // CDN unreachable or import failed — leave the page exactly as-is
          window.__motionReady = false;
        }
      }
    "))
  ),

  # ── DISCLAIMER GATE ──────────────────────────────────────────────────────
  # Static markup, shown once per browser session. Deliberately states the
  # model's own null result: the dashboard ranks stocks into score bands while the
  # Methodology tab documents an information coefficient of ~0, and a visitor
  # should meet that contradiction before the rankings, not after.
  div(id="disclaimer-gate",
    div(class="dg-card",
      div(class="dg-eyebrow", "Before you continue"),
      div(class="dg-title", "Model output is not a prediction, and not investment advice."),
      tags$p("EdgeScreener is a personal portfolio project demonstrating a quantitative ",
             "data pipeline. The operator is ", tags$strong("not a broker-dealer, not an ",
             "investment adviser"), ", and not licensed to give financial advice. Nothing ",
             "here is a recommendation, solicitation or offer to buy or sell any security, ",
             "and no advisory relationship is created by using this site."),
      div(class="dg-flag",
        # Rendered from backtest_headline.csv, not typed in.
        #
        # This paragraph used to hardcode "32 rebalances ... coefficient +0.003,
        # t = 0.09". The pipeline had long since moved on: 28 rebalances, IC
        # +0.053, t = 1.99. Every number in the sentence was wrong, and the
        # Methodology tab renders the same count dynamically, so the app showed
        # 32 here and 28 four screens later. Being stale in the conservative
        # direction is still being stale, and this is the one paragraph on the
        # site written to be legally careful.
        #
        # The CLAIM is deliberately not derived. "No demonstrated predictive
        # power" is the conservative reading of a small sample, and it must not
        # start asserting the opposite the first night a t-statistic wanders
        # past 2 — a disclaimer that talks itself up is worse than a stale one.
        # So the numbers move and the caution does not.
        local({
          h <- if (!is.null(bt_headline) && nrow(bt_headline) > 0) bt_headline[1, ] else NULL
          # The period covered, from the rebalance dates themselves.
          #
          # This used to print `h$formation_days + h$hold_days` as "N trading
          # days of history" — 126 + 63 = 189. That sum is the window ONE
          # rebalance needs, not the history the test covers: 28 rebalances
          # spaced 21 trading days apart span 126 + 27*21 + 63 = 756, so the
          # figure understated the sample fourfold, in the paragraph written to
          # be legally careful, under a comment promising these numbers were
          # derived so they could not be wrong.
          #
          # Rather than rescale a wrong quantity, say what the data states
          # directly. backtest_ic.csv carries one rebalance_date per rebalance,
          # so the range is exact and needs no estimate of the spacing. A
          # trading-day count would need REBAL_DAYS, which this file does not
          # publish; the date range is both honest and more legible.
          span <- local({
            if (is.null(bt_ic) || !nrow(bt_ic) || !"rebalance_date" %in% names(bt_ic))
              return("")
            d <- suppressWarnings(as.Date(bt_ic$rebalance_date))
            d <- d[!is.na(d)]
            if (!length(d)) return("")
            sprintf(" between %s and %s", format(min(d), "%B %Y"), format(max(d), "%B %Y"))
          })
          # The overlap-corrected t where the book carries it, matching the
          # verdict on the Methodology tab. A disclaimer quoting the inflated
          # figure would be quoting a number the page no longer stands behind.
          t_show <- if (!is.null(h) && "ic_t_stat_nw" %in% names(h) &&
                        is.finite(suppressWarnings(as.numeric(h$ic_t_stat_nw))))
                      as.numeric(h$ic_t_stat_nw) else if (is.null(h)) NA_real_ else h$ic_t_stat
          measured <- if (is.null(h)) "" else sprintf(
            "In out-of-sample testing across %s rebalances%s, the rank information coefficient was %+.3f (t = %.2f), on a universe chosen after the fact. ",
            h$rebalances, span, h$mean_rank_ic, t_show)
          # The LEAD is derived from the same bar the Methodology tab branches
          # on, because it is a factual claim and the two must not disagree.
          # It was the hardcoded sentence "Rankings carry no demonstrated
          # predictive power", written when the corrected t was 1.35. On the
          # residual basis it is 2.21, and the Methodology tab now says the
          # relationship "clears the conventional |t| > 2 bar" -- so the gate
          # every visitor sees first would have been contradicting the evidence
          # page it points them to. Two independent statements of one fact is
          # the same defect this file fixed at 81cfeb1.
          #
          # Nothing cautionary is dropped on either branch. Clearing a
          # conventional bar on 28 overlapping windows over a universe chosen
          # after the fact is not demonstrated skill, and the sentence says so
          # in both cases; only the part that asserts a measurement changes.
          sig_now <- is.finite(t_show) && abs(t_show) >= 2
          tags$p(tags$strong(if (sig_now)
                   "Rankings are not forecasts and carry no reliable predictive power. "
                 else
                   "Rankings carry no demonstrated predictive power. "),
                 measured,
                 if (sig_now)
                   paste("That clears the conventional significance bar, but on a sample",
                         "far too small and a period far too short to establish a reliable",
                         "relationship to forward returns, with forward windows that",
                         "overlap heavily and a bucket ordering that is not monotonic.")
                 else
                   paste("That is far too small a sample, over far too short a period, to",
                         "establish a reliable relationship to forward returns."),
                 " Stocks are labelled by score ",
                 "band — Very Strong through Very Weak — describing where they sit in the ",
                 "model's own distribution. They are not forecasts, not endorsements, and ",
                 "not a basis for any investment decision. The Methodology tab shows the ",
                 "full evidence.")
        })),
      tags$p(tags$strong("Backtested results are hypothetical. "),
             "They do not represent actual trading, were produced with the benefit of ",
             "hindsight, and exclude trading costs, slippage and the effect of companies ",
             "that were delisted. No representation is made that any account will achieve ",
             "similar results. ", tags$strong("Past performance is not a guarantee of ",
             "future results."), ""),
      tags$p("Data comes from free public APIs, may be delayed, incomplete or inaccurate, ",
             "and is provided \"as is\" with no warranty of any kind. Do your own research ",
             "and consult a licensed financial professional before making any investment ",
             "decision. You are solely responsible for anything you do with this ",
             "information."),
      tags$button(id="disclaimer-accept", class="dg-btn",
                  onclick="dismissDisclaimer()", "I understand — continue"),
      div(class="dg-foot",
        "Shown once per session · Full disclosures on the Methodology tab · ",
        # The figures in the flag above come from backtest_headline.csv. This
        # says when that file was written, so a reader can tell a current
        # measurement from one the nightly quietly failed to refresh.
        bt_stamp_label(bt_headline), " · ",
        "Not affiliated with any exchange or data provider")
    )
  ),
  tags$script(HTML("
    // Runs before Shiny connects. sessionStorage means a returning visitor is
    // not nagged mid-session, but a fresh visit always sees it again.
    (function () {
      try {
        if (sessionStorage.getItem('edgescreener_disclaimer_v1') === 'ack') {
          var g = document.getElementById('disclaimer-gate');
          if (g) g.classList.add('hidden');
        }
      } catch (e) { /* private mode: just show it */ }
    })();
    function dismissDisclaimer() {
      var g = document.getElementById('disclaimer-gate');
      if (g) g.classList.add('hidden');
      try { sessionStorage.setItem('edgescreener_disclaimer_v1', 'ack'); } catch (e) {}
      window.dispatchEvent(new Event('resize'));  // let plots size correctly
    }
    document.addEventListener('keydown', function (e) {
      if (e.key === 'Enter' || e.key === 'Escape') {
        var g = document.getElementById('disclaimer-gate');
        if (g && !g.classList.contains('hidden')) dismissDisclaimer();
      }
    });
  ")),

  # ── TICKER TAPE ──────────────────────────────────────────────────────────
  div(class="ticker-wrap",
    div(class="ticker-label","▶ LIVE"),
    div(class="ticker-scroll-wrap",
      uiOutput("ticker_tape")
    )
  ),

  # ── TOPBAR ───────────────────────────────────────────────────────────────
  div(class="topbar",
    div(class="topbar-logo", "EdgeScreener",
        tags$span(class="topbar-sub", "EQUITY TERMINAL")),
    div(class="topbar-nav", id="topbar-nav-desktop",
      div(class="topbar-nav-item active", id="nav-overview",  onclick="showPane('overview')",  "Overview"),
      div(class="topbar-nav-item",        id="nav-screener",  onclick="showPane('screener')",  "Screener"),
      div(class="topbar-nav-item",        id="nav-squeeze",   onclick="showPane('squeeze')",   "Short/Squeeze"),
      div(class="topbar-nav-item",        id="nav-deepdive",  onclick="showPane('deepdive')",  "Deep Dive"),
      div(class="topbar-nav-item",        id="nav-macro",     onclick="showPane('macro')",     "Macro"),
      div(class="topbar-nav-item",        id="nav-news",      onclick="showPane('news')",      "News & Events"),
      div(class="topbar-nav-item",        id="nav-validation",onclick="showPane('validation')","Validation"),
      div(class="topbar-nav-item",        id="nav-about",     onclick="showPane('about')",     "Methodology")
    ),
    div(class="topbar-right",
      div(class="topbar-time",
        div(uiOutput("clock_display")),
        div(style="color:#444; font-size:9px;", paste("Updated:", meta$last_updated))
      ),
      div(class="hamburger", id="hamburger-btn", onclick="toggleMobileMenu()",
        tags$span(), tags$span(), tags$span()
      )
    )
  ),
  div(class="mobile-nav", id="mobile-nav",
    div(class="mobile-nav-item active", id="mnav-overview",  onclick="showPane('overview')",  "▸ Overview"),
    div(class="mobile-nav-item",        id="mnav-screener",  onclick="showPane('screener')",  "▸ Screener"),
    div(class="mobile-nav-item",        id="mnav-squeeze",   onclick="showPane('squeeze')",   "▸ Short / Squeeze"),
    div(class="mobile-nav-item",        id="mnav-deepdive",  onclick="showPane('deepdive')",  "▸ Deep Dive"),
    div(class="mobile-nav-item",        id="mnav-macro",     onclick="showPane('macro')",     "▸ Macro"),
    div(class="mobile-nav-item",        id="mnav-news",      onclick="showPane('news')",      "▸ News & Events"),
    div(class="mobile-nav-item",        id="mnav-validation",onclick="showPane('validation')","▸ Validation"),
    div(class="mobile-nav-item",        id="mnav-about",     onclick="showPane('about')",     "▸ Methodology")
  ),

  # ── BODY ─────────────────────────────────────────────────────────────────
  div(class="terminal-body",

    # ── OVERVIEW ───────────────────────────────────────────────────────────
    div(class="tab-pane active", id="pane-overview",
      div(class="kpi-strip",
        div(class="kpi-cell", div(class="kpi-k","Universe"),     div(class="kpi-v", uiOutput("kpi_n")),   div(class="kpi-s","stocks scored")),
        div(class="kpi-cell", div(class="kpi-k","Very Strong"),  div(class="kpi-v", uiOutput("kpi_sb")),  div(class="kpi-s","top score band")),
        div(class="kpi-cell", div(class="kpi-k","Strong"),       div(class="kpi-v", uiOutput("kpi_b")),   div(class="kpi-s","second band")),
        div(class="kpi-cell", div(class="kpi-k","Squeeze Setup"),div(class="kpi-v", uiOutput("kpi_sq")), div(class="kpi-s","candidates")),
        div(class="kpi-cell", div(class="kpi-k","Avg Score"),    div(class="kpi-v", uiOutput("kpi_avg")),div(class="kpi-s","universe avg")),
        div(class="kpi-cell", div(class="kpi-k","Golden Cross"), div(class="kpi-v", uiOutput("kpi_gc")), div(class="kpi-s","bullish MA signal"))
      ),
      div(class="g73",
        div(
          div(class="panel",
            div(class="panel-head",
              div(class="panel-head-regime",
                # Titled from the data. The file is written with head(15) and
                # the table renders every row with no slice, so a panel headed
                # "TOP 20" listed 15 names a reader could count — while the
                # sibling panel is honestly titled "TOP 15 UNICORNS".
                div(class="panel-head-title",
                    paste0("TOP ", if (is.null(top15_data)) 15 else nrow(top15_data),
                           " \u2014 SWEET SPOT")),
                uiOutput("regime_badge_ui")
              ),
              # Previously claimed predicted returns and backtested confidence,
              # which is exactly what the Methodology tab disproves.
              div(class="panel-head-meta",
                  "HIGHEST MODEL SCORE · RANKING OUTPUT, NOT A RECOMMENDATION",
                  local({
                    p <- fundamentals_provenance(master_data)
                    if (is.null(p)) NULL else tags$div(style="margin-top:3px;opacity:.75", p)
                  }))),
            div(class="panel-body ss-table-wrap", DTOutput("top15_table"))
          ),
          div(class="panel",
            div(class="panel-head",
              div(class="panel-head-title","🦄 TOP 15 UNICORNS"),
              # The screen's own criteria are vendor fields: market_cap is a
              # frozen passthrough of av_cache. Stating a threshold computed
              # from stale data is itself a stale claim, so the meta carries
              # the age rather than asserting the cut unqualified.
              div(class="panel-head-meta", uiOutput("unicorn_badge", inline = TRUE))),
            div(class="panel-body ss-table-wrap", DTOutput("unicorn_table"))
          )
        ),
        div(
          div(class="panel",
            div(class="panel-head",
              div(class="panel-head-title","LIVE TV"),
              div(class="panel-head-meta", uiOutput("tv_meta"))),
            div(class="panel-body",
              uiOutput("tv_player"),
              div(style="display:flex;gap:6px;flex-wrap:wrap;margin-top:10px;",
                lapply(names(TV_CHANNELS), function(n)
                  actionButton(paste0("tv_", make.names(n)), n, class="tv-btn")))
            )
          ),
          div(class="panel",
            div(class="panel-head", div(class="panel-head-title","SCORE DISTRIBUTION")),
            div(class="panel-body", plotlyOutput("score_dist", height="200px"))
          ),
          div(class="panel",
            div(class="panel-head", div(class="panel-head-title","RATING BREAKDOWN")),
            div(class="panel-body", plotlyOutput("rating_donut", height="200px"))
          )
        )
      ),
      div(class="g2",
        div(class="panel",
          div(class="panel-head", div(class="panel-head-title","SECTOR AVG SCORE")),
          div(class="panel-body", plotlyOutput("sector_bar", height="220px"))
        ),
        div(class="panel",
          div(class="panel-head", div(class="panel-head-title","SECTOR HEATMAP")),
          div(class="panel-body", plotlyOutput("sector_heat", height="220px"))
        )
      )
    ),

    # ── SCREENER ───────────────────────────────────────────────────────────
    div(class="tab-pane", id="pane-screener",
      div(class="panel",
        div(class="panel-head", div(class="panel-head-title","FILTERS")),
        div(class="panel-body",
          div(class="filter-bar",
            div(class="filter-grp", div(class="filter-lbl","Sector"),
              selectInput("f_sector","",choices=all_sectors,width="180px")),
            div(class="filter-grp", div(class="filter-lbl","Rating"),
              selectInput("f_rating","",choices=all_ratings,width="155px")),
            div(class="filter-grp", div(class="filter-lbl","Min Score"),
              sliderInput("f_score","",min=0,max=100,value=0,step=5,width="200px")),
            div(class="filter-grp", div(class="filter-lbl",""),
              checkboxInput("f_squeeze","Squeeze candidates only",FALSE)),
            div(class="filter-grp", div(class="filter-lbl",""),
              checkboxInput("f_golden","Golden cross only",FALSE))
          )
        )
      ),
      div(class="panel",
        div(class="panel-head",
          div(class="panel-head-title","FULL UNIVERSE SCREENER"),
          uiOutput("screener_badge")),
        div(class="panel-body", DTOutput("screener_table"))
      )
    ),

    # ── SHORT / SQUEEZE ────────────────────────────────────────────────────
    div(class="tab-pane", id="pane-squeeze",
      div(class="g84",
        div(class="panel",
          div(class="panel-head",
            div(class="panel-head-title","SHORT FLOAT VS EARNINGS GROWTH"),
            div(class="panel-head-meta","TOP-RIGHT QUADRANT = SQUEEZE SETUP")),
          div(class="panel-body", plotlyOutput("squeeze_scatter", height="420px"))
        ),
        div(
          div(class="panel",
            div(class="panel-head", div(class="panel-head-title","SQUEEZE TIERS")),
            div(class="panel-body", plotlyOutput("squeeze_tiers", height="180px"))
          ),
          div(class="panel",
            div(class="panel-head",
              div(class="panel-head-title","HIGH CONVICTION"),
              div(class="panel-head-meta","TOP SETUPS")),
            div(class="panel-body", DTOutput("squeeze_top"))
          )
        )
      ),
      div(class="g3",
        div(class="panel",
          div(class="panel-head", div(class="panel-head-title","SHORT TREND DIRECTION")),
          div(class="panel-body", plotlyOutput("short_trend", height="220px"))
        ),
        div(class="panel",
          div(class="panel-head", div(class="panel-head-title","DAYS TO COVER DIST.")),
          div(class="panel-body", plotlyOutput("days_cover", height="220px"))
        ),
        div(class="panel",
          div(class="panel-head", div(class="panel-head-title","SQUEEZE SCORE DIST.")),
          div(class="panel-body", plotlyOutput("squeeze_dist", height="220px"))
        )
      )
    ),

    # ── DEEP DIVE ──────────────────────────────────────────────────────────
    div(class="tab-pane", id="pane-deepdive",
      div(class="panel",
        div(class="panel-head", div(class="panel-head-title","SELECT STOCK")),
        div(class="panel-body",
          div(style="display:flex;align-items:center;gap:20px;flex-wrap:wrap;",
            div(style="min-width:180px;",
              selectInput("dd_ticker","",
                choices=if(!is.null(master_data)) sort(master_data$symbol) else "AAPL",
                width="100%")),
            uiOutput("dd_header")
          )
        )
      ),
      div(class="vbox-row",
        div(class="vbox", div(class="vbox-v", uiOutput("dd_v_master")),  div(class="vbox-k","Master Score")),
        div(class="vbox", div(class="vbox-v", uiOutput("dd_v_fund")),    div(class="vbox-k","Fundamental")),
        div(class="vbox", div(class="vbox-v", uiOutput("dd_v_mom")),     div(class="vbox-k","Momentum")),
        div(class="vbox", div(class="vbox-v", uiOutput("dd_v_squeeze")), div(class="vbox-k","Squeeze Score"))
      ),
      div(class="g84",
        div(class="panel",
          div(class="panel-head",
            div(class="panel-head-title", uiOutput("dd_chart_title")),
            div(style="display:flex;gap:8px;",
              actionButton("btn_1y","1Y",style="background:var(--s3);color:var(--orange2);border:1px solid var(--border2);font-family:var(--mono);font-size:10px;padding:3px 8px;cursor:pointer;"),
              actionButton("btn_6m","6M",style="background:var(--s3);color:var(--muted);border:1px solid var(--border2);font-family:var(--mono);font-size:10px;padding:3px 8px;cursor:pointer;"),
              actionButton("btn_3m","3M",style="background:var(--s3);color:var(--muted);border:1px solid var(--border2);font-family:var(--mono);font-size:10px;padding:3px 8px;cursor:pointer;")
            )
          ),
          div(class="panel-body", plotlyOutput("dd_price", height="340px")),
          div(class="panel-body", style="padding-top:0;", plotlyOutput("dd_volume", height="80px")),
          div(class="panel-body", style="padding-top:0;", plotlyOutput("dd_macd",   height="100px")),
          div(class="panel-body", style="padding-top:0;", plotlyOutput("dd_rsi",    height="100px"))
        ),
        div(
          div(class="panel",
            div(class="panel-head", div(class="panel-head-title","KEY METRICS")),
            div(class="panel-body", uiOutput("dd_metrics"))
          ),
          div(class="panel",
            div(class="panel-head", div(class="panel-head-title","SHORT INTEREST")),
            div(class="panel-body", uiOutput("dd_short"))
          )
        )
      ),
      div(class="g3",
        div(class="panel",
          div(class="panel-head", div(class="panel-head-title","SCORE RADAR")),
          div(class="panel-body", plotlyOutput("dd_radar", height="240px"))
        ),
        div(class="panel",
          div(class="panel-head", div(class="panel-head-title","DCF VALUATION")),
          div(class="panel-body", uiOutput("dd_dcf"))
        ),
        div(class="panel",
          # The note goes in the head because dd_comps is a renderDT and a
          # datatable cannot carry a footer div. Its "Mkt Cap" column is
          # formatted straight off the frozen market_cap, and the eight peers
          # shown are also SELECTED by that column, so the comparison set
          # itself is chosen on stale caps.
          div(class="panel-head", div(class="panel-head-title","PEER COMPS"),
              div(class="panel-head-meta", uiOutput("dd_comps_badge", inline = TRUE))),
          div(class="panel-body", DTOutput("dd_comps"))
        )
      ),
      # Deep Dive was entirely price, technicals and valuation. News is already
      # collected tagged by ticker and social sentiment per symbol, but neither
      # was ever connected to the stock being examined.
      div(class="g64",
        div(class="panel",
          div(class="panel-head",
            div(class="panel-head-title","COMPANY NEWS"),
            div(class="panel-head-meta", uiOutput("dd_news_count"))),
          div(class="panel-body", style="max-height:320px;overflow-y:auto;",
            uiOutput("dd_news"))
        ),
        div(class="panel",
          div(class="panel-head", div(class="panel-head-title","CROWD SENTIMENT")),
          div(class="panel-body", uiOutput("dd_sentiment"))
        )
      ),
      div(class="panel",
        div(class="panel-head",
          div(class="panel-head-title","SEC FILINGS & INSIDER ACTIVITY"),
          div(class="panel-head-meta", uiOutput("dd_filings_meta"))),
        div(class="panel-body", uiOutput("dd_filings"))
      ),
      div(class="panel",
        div(class="panel-head",
          div(class="panel-head-title","LBO RETURN SENSITIVITY"),
          div(class="panel-head-meta","EQUITY IRR")),
        div(class="panel-body", uiOutput("dd_lbo"))
      ),
      div(class="panel",
        div(class="panel-head",
          div(class="panel-head-title","RESEARCH BRIEF"),
          div(class="panel-head-meta","GENERATED")),
        div(class="panel-body", uiOutput("dd_pitch"))
      )
    ),

    # ── MACRO ──────────────────────────────────────────────────────────────
    div(class="tab-pane", id="pane-macro",
      div(class="panel",
        div(class="panel-head", div(class="panel-head-title","MACRO INDICATORS")),
        div(class="panel-body", uiOutput("macro_kpis"))
      ),
      div(class="g2",
        div(class="panel",
          div(class="panel-head", div(class="panel-head-title","YIELD CURVE (UST)")),
          div(class="panel-body", plotlyOutput("yield_curve", height="260px"))
        ),
        div(class="panel",
          div(class="panel-head", div(class="panel-head-title","10Y TREASURY YIELD — 2 YEAR")),
          div(class="panel-body", plotlyOutput("treasury_10y", height="260px"))
        )
      ),
      div(class="g2",
        div(class="panel",
          div(class="panel-head", div(class="panel-head-title","FED FUNDS RATE")),
          div(class="panel-body", plotlyOutput("fed_funds", height="220px"))
        ),
        div(class="panel",
          div(class="panel-head", div(class="panel-head-title","YIELD CURVE SPREAD (10Y-2Y)")),
          div(class="panel-body", plotlyOutput("yield_spread", height="220px"))
        )
      ),
      # CPI and unemployment were pulled from FRED on every run and never
      # rendered. Rates alone are half a macro picture; inflation and employment
      # are the other half.
      div(class="g2",
        div(class="panel",
          div(class="panel-head",
            div(class="panel-head-title","INFLATION (CPI, YEAR-OVER-YEAR)"),
            div(class="panel-head-meta", uiOutput("cpi_latest"))),
          div(class="panel-body", plotlyOutput("cpi_yoy", height="220px"))
        ),
        div(class="panel",
          div(class="panel-head",
            div(class="panel-head-title","UNEMPLOYMENT RATE"),
            div(class="panel-head-meta", uiOutput("unrate_latest"))),
          div(class="panel-body", plotlyOutput("unemployment", height="220px"))
        )
      )
    ),

    # ── NEWS & EVENTS ──────────────────────────────────────────────────────
    div(class="tab-pane", id="pane-news",
      div(class="g345",
        div(
          div(class="panel",
            div(class="panel-head",
              div(class="panel-head-title","EARNINGS CALENDAR"),
              # Derived from the list actually rendered. It said "NEXT 60
              # DAYS" while the feed is cut by head(40) with no horizon bound
              # at all — today those 40 events span a week, and the file
              # reaches six months out.
              div(class="panel-head-meta", uiOutput("earnings_horizon", inline = TRUE))),
            div(class="panel-body", style="max-height:420px;overflow-y:auto;",
              uiOutput("earnings_feed"))
          ),
          div(class="panel",
            div(class="panel-head", div(class="panel-head-title","SECTOR PERFORMANCE TODAY")),
            div(class="panel-body", plotlyOutput("sector_today", height="240px"))
          )
        ),
        div(
          div(class="panel",
            div(class="panel-head",
              div(class="panel-head-title","LIVE WIRE"),
              div(class="panel-head-meta", uiOutput("live_news_meta"))),
            div(class="panel-body", style="max-height:420px;overflow-y:auto;",
              uiOutput("live_news_feed"))
          ),
          div(class="panel",
            div(class="panel-head",
              div(class="panel-head-title","MARKET NEWS FEED"),
              div(class="panel-head-meta", uiOutput("news_count"))),
            div(class="panel-body", style="max-height:420px;overflow-y:auto;",
              uiOutput("news_feed"))
          )
        ),
        div(
          div(class="panel",
            div(class="panel-head",
              div(class="panel-head-title","WSB TRENDING"),
              div(class="panel-head-meta", uiOutput("wsb_count"))),
            div(class="panel-body", style="max-height:380px;overflow-y:auto;",
              uiOutput("wsb_feed"))
          ),
          div(class="panel",
            div(class="panel-head",
              div(class="panel-head-title","STOCKTWITS TRENDING"),
              div(class="panel-head-meta", uiOutput("stwits_count"))),
            div(class="panel-body", style="max-height:380px;overflow-y:auto;",
              uiOutput("stwits_feed"))
          )
        )
      )
    ),

    # ── VALIDATION ─────────────────────────────────────────────────────────
    # Answers "would holding this have beaten the index?" in money rather than
    # in units of alpha. Built so it can show the model losing: the bottom
    # quintile is drawn as a falsification control and the relative curve
    # exposes stretches of underperformance that the absolute chart hides
    # while both lines are rising.
    div(class="tab-pane", id="pane-validation",
      div(class="kpi-strip",
        div(class="kpi-cell", div(class="kpi-k","Model CAGR"),   div(class="kpi-v", uiOutput("val_cagr")),  div(class="kpi-s","top quintile, net of costs")),
        div(class="kpi-cell", div(class="kpi-k","S&P 500 CAGR"), div(class="kpi-v", uiOutput("val_bcagr")), div(class="kpi-s","SPY, same window")),
        div(class="kpi-cell", div(class="kpi-k","No-Signal Universe"), div(class="kpi-v", uiOutput("val_univ")), div(class="kpi-s","same list, no ranking")),
        div(class="kpi-cell", div(class="kpi-k","Edge vs Universe"),  div(class="kpi-v", uiOutput("val_edge")), div(class="kpi-s","what the score adds")),
        div(class="kpi-cell", div(class="kpi-k","Beta"),         div(class="kpi-v", uiOutput("val_beta")),  div(class="kpi-s","market exposure")),
        div(class="kpi-cell", div(class="kpi-k","Bottom Quintile"),div(class="kpi-v", uiOutput("val_q5")),  div(class="kpi-s","falsification control"))
      ),
      div(class="panel",
        div(class="panel-head",
          div(class="panel-head-title","GROWTH OF $1 — MODEL VS S&P 500"),
          div(class="panel-head-meta", uiOutput("val_curve_meta"))),
        div(class="panel-body", plotlyOutput("val_curve", height="340px"))
      ),
      div(class="g2",
        div(class="panel",
          div(class="panel-head",
            div(class="panel-head-title","RELATIVE — MODEL ÷ S&P 500"),
            div(class="panel-head-meta","rising = beating the index")),
          div(class="panel-body", plotlyOutput("val_rel", height="220px"))
        ),
        div(class="panel",
          div(class="panel-head",
            div(class="panel-head-title","DRAWDOWN"),
            div(class="panel-head-meta","peak-to-trough, both series")),
          div(class="panel-body", plotlyOutput("val_dd_chart", height="220px"))
        )
      ),
      div(class="panel",
        div(class="panel-head",
          div(class="panel-head-title","EVERY REBALANCE CALENDAR"),
          div(class="panel-head-meta",
              # Built in the UI, where eq_stat is not in scope, so the span is
              # read from the stats frame directly. It said "2.5 years" about a
              # window that is 2.2 and grows nightly — while val_curve_meta
              # printed the real start and end dates on the same screen.
              paste0(local({
                       # Both halves derived. The years were fixed here and the
                       # count left typed, in the one sentence whose purpose is
                       # to describe the sample -- and the sibling header for
                       # this same region reads `phases` from the data.
                       v <- tryCatch({
                         r <- bt_eq_stats[bt_eq_stats$series == "model", ]
                         list(y = as.numeric(as.Date(r$end_date[1]) -
                                             as.Date(r$start_date[1])) / 365.25,
                              n = suppressWarnings(as.numeric(
                                    if ("phases" %in% names(r)) r$phases[1] else r$tranches[1])))
                       }, error = function(e) list(y = NA_real_, n = NA_real_))
                       lead <- if (length(v$n) != 1 || is.na(v$n)) "Every view of"
                               else sprintf("%.0f views of", v$n)
                       if (length(v$y) != 1 || is.na(v$y)) paste(lead, "the same window")
                       else sprintf("%s the same %.1f years", lead, v$y)
                     }),
                     ", sharing nearly all the same returns ",
                     "· a range, not a confidence interval"))),
        div(class="panel-body", plotlyOutput("val_phases", height="320px"))
      ),
      div(class="panel",
        div(class="panel-head",
          div(class="panel-head-title","WHAT THIS DOES AND DOES NOT SHOW"),
          # Every figure in this panel is read from backtest_equity_stats.csv.
          # The nightly wraps run_equity_curve() in a tryCatch that only
          # message()s and copies data/ to app/ either way, and the verifier
          # does not check these files at all -- so a failed backtest
          # republishes yesterday's numbers with nothing to show for it. This
          # is the only place that failure becomes visible.
          div(class="panel-head-meta", bt_stamp_label(bt_eq_stats))),
        div(class="panel-body", div(class="doc", uiOutput("val_caveats")))
      )
    ),
    # ── METHODOLOGY ────────────────────────────────────────────────────────
    div(class="tab-pane", id="pane-about",
      div(class="panel",
        div(class="panel-head",
          div(class="panel-head-title","METHODOLOGY & VALIDATION"),
          div(class="panel-head-meta", uiOutput("about_meta"))),
        div(class="panel-body", div(class="doc", uiOutput("about_body")))
      )
    )
  ),

  # ── JS ────────────────────────────────────────────────────────────────────
  tags$script(HTML("
    function showPane(name, opts) {
      document.querySelectorAll('.tab-pane').forEach(p => p.classList.remove('active'));
      document.querySelectorAll('.topbar-nav-item').forEach(n => n.classList.remove('active'));
      document.querySelectorAll('.mobile-nav-item').forEach(n => n.classList.remove('active'));
      // The stream lives on the Overview pane now. Panes are hidden with CSS
      // rather than unmounted, so without this the video keeps playing — and
      // keeps making sound — while the viewer is on another tab.
      //
      // The frame is DETACHED rather than pointed at about:blank. Assigning
      // iframe.src navigates the frame, and a frame navigation pushes an entry
      // onto the PARENT page's session history. That cost nothing while the
      // app ignored history, but once panes became addressable every move cost
      // two entries, and the viewer's first Back undid only the invisible one
      // and looked broken. Removing the element destroys its browsing context,
      // which stops the audio just as well and writes no history at all.
      if (name !== 'overview') {
        var f = document.querySelector('#pane-overview iframe');
        if (f) { window.__edgeStream = {node: f, parent: f.parentNode, next: f.nextSibling}; f.remove(); }
      } else {
        var st = window.__edgeStream;
        // Shiny re-renders this panel on a timer, so it may have built a fresh
        // frame while the stashed one was away. Putting the old node back then
        // would show two players, one of them dead.
        if (st && st.parent && st.parent.isConnected && !st.parent.querySelector('iframe')) {
          var ref = (st.next && st.next.parentNode === st.parent) ? st.next : null;
          st.parent.insertBefore(st.node, ref);
        }
        window.__edgeStream = null;
      }
      var pane = document.getElementById('pane-' + name);
      pane.classList.add('active');
      // Guarded: these only exist once motion.dev has loaded successfully, so a
      // blocked CDN or reduced-motion preference simply skips the animation.
      if (window.animatePane) window.animatePane(pane);
      if (window.animateCounters) window.animateCounters(pane);
      var desktopNav = document.getElementById('nav-' + name);
      if (desktopNav) desktopNav.classList.add('active');
      var mobileNav = document.getElementById('mnav-' + name);
      if (mobileNav) mobileNav.classList.add('active');
      // Close mobile menu after selection
      var mobileMenu = document.getElementById('mobile-nav');
      if (mobileMenu) mobileMenu.classList.remove('open');
      var hamburger = document.getElementById('hamburger-btn');
      if (hamburger) hamburger.classList.remove('open');
      // Scroll to top on mobile
      window.scrollTo(0, 0);
      setTimeout(function(){ window.dispatchEvent(new Event('resize')); }, 80);
      // A move the viewer made gets a history entry. A move the URL asked for
      // does not, or restoring a link would push a duplicate over it and make
      // the first Back a no-op.
      if (!opts || !opts.fromUrl) syncUrl(true);
    }

    // ── URL routing ────────────────────────────────────────────────────────
    // Posit Connect Cloud 404s any path below the app root, so a real
    // /deepdive URL cannot survive a refresh: the request is answered by
    // Connect and never reaches Shiny at all. A query string does survive,
    // because the path stays at the root -- the reload returns the app, and
    // is rebuilt from ?pane=. Panes are plain divs that are only hidden with
    // CSS, never unmounted, so the restore can run as soon as the DOM is
    // ready without waiting for Shiny to connect.
    var PANE_DEFAULT = 'overview';

    function paneExists(name) {
      return !!(name && /^[a-z]+$/.test(name) && document.getElementById('pane-' + name));
    }
    function activePane() {
      var el = document.querySelector('.tab-pane.active');
      return el ? el.id.replace(/^pane-/, '') : PANE_DEFAULT;
    }
    function currentTicker() {
      var el = document.getElementById('dd_ticker');
      return (el && el.value) ? el.value : null;
    }
    function urlFor(pane, ticker) {
      var q = new URLSearchParams();
      q.set('pane', pane);
      // The ticker only means anything on Deep Dive. Carrying it everywhere
      // would put a stock in the URL of pages that do not show one.
      if (pane === 'deepdive' && ticker) q.set('t', ticker);
      return location.pathname + '?' + q.toString();
    }
    function syncUrl(push) {
      var url = urlFor(activePane(), currentTicker());
      if (url === location.pathname + location.search) return;  // nothing moved
      try {
        var st = {pane: activePane(), t: currentTicker()};
        if (push) history.pushState(st, '', url); else history.replaceState(st, '', url);
      } catch (e) {
        // Some embeds forbid history writes. Navigation itself still works;
        // only the address bar stops following along.
      }
    }
    function applyTicker(sym) {
      if (!sym) return;
      var el = document.getElementById('dd_ticker');
      if (!el || !el.selectize) return;          // not built yet: the server restores it
      if (!(sym in el.selectize.options)) return; // unknown symbol clears the box
      if (el.selectize.getValue() !== sym) el.selectize.setValue(sym, false);
    }
    function restoreFromUrl() {
      var q = new URLSearchParams(location.search);
      var pane = q.get('pane');
      // An unknown or malformed ?pane= falls back rather than throwing, so a
      // mangled link still opens the app instead of a blank frame.
      showPane(paneExists(pane) ? pane : PANE_DEFAULT, {fromUrl: true});
      // The stock has to move with the pane. The server-side restore fires
      // once per session, so on Back and Forward it is already spent -- without
      // this the address bar says one stock and the screen shows another, for
      // the rest of the session.
      applyTicker(q.get('t'));
    }

    // Shiny mounts the TV player asynchronously. A deep link that opens on any
    // other pane therefore has NO iframe for showPane to park, and the player
    // then arrives inside a hidden Overview and plays -- with sound -- unseen.
    // This parks any frame that appears while Overview is not the active pane.
    (function watchStream() {
      var host = document.getElementById('pane-overview');
      if (!host) { document.addEventListener('DOMContentLoaded', watchStream); return; }
      new MutationObserver(function() {
        if (activePane() === 'overview') return;
        var f = host.querySelector('iframe');
        if (f) { window.__edgeStream = {node: f, parent: f.parentNode, next: f.nextSibling}; f.remove(); }
      }).observe(host, {childList: true, subtree: true});
    })();
    window.addEventListener('popstate', restoreFromUrl);
    if (document.readyState === 'loading')
      document.addEventListener('DOMContentLoaded', restoreFromUrl);
    else
      restoreFromUrl();
    // The ticker is restored server-side, so the URL is refreshed from there
    // once the selector actually holds the new value.
    if (window.Shiny && Shiny.addCustomMessageHandler) {
      Shiny.addCustomMessageHandler('edgeSyncUrl', function(_) { syncUrl(false); });
      // Prices are written INTO the existing tape nodes. Re-rendering the tape
      // would restart its 60s scroll animation from 0%, which at a 10s poll
      // snaps the marquee back six times a cycle and leaves five sixths of the
      // top 25 permanently off screen. Writing textContent does not touch it.
      Shiny.addCustomMessageHandler('edgeTape', function(d) {
        if (!d || !d.sym) return;
        var syms = [].concat(d.sym), ps = [].concat(d.price), cs = [].concat(d.chg);
        var map = {};
        for (var i = 0; i < syms.length; i++) map[syms[i]] = {p: ps[i], c: Number(cs[i])};
        document.querySelectorAll('.ticker-item').forEach(function(el) {
          var q = map[el.dataset.sym];
          if (!q) return;
          var pe = el.querySelector('.ticker-price');
          var ce = el.querySelector('.ticker-up, .ticker-dn');
          if (pe) pe.textContent = '$' + q.p;
          if (ce && isFinite(q.c)) {
            var up = q.c >= 0;
            ce.className = up ? 'ticker-up' : 'ticker-dn';
            ce.textContent = (up ? '▲' : '▼') + ' ' + Math.abs(q.c).toFixed(2) + '%';
          }
        });
        var lab = document.querySelector('.ticker-label');
        if (lab) {
          lab.textContent = d.stale ? '⏸ DELAYED' : '▶ LIVE';
          lab.classList.toggle('delayed', !!d.stale);
        }
      });
    }
    // Opens a stock in Deep Dive from any table row. Setting the value through
    // selectize is what notifies Shiny; assigning to .value alone does not.
    window.openDeepDive = function(sym) {
      if (!sym) return;
      var sel = document.getElementById('dd_ticker');
      if (sel && sel.selectize) {
        // A symbol the selector does not know about would be silently ignored,
        // leaving the viewer on whatever stock was already open.
        if (!(sym in sel.selectize.options)) return;
        sel.selectize.setValue(sym, false);
      } else if (window.Shiny) {
        Shiny.setInputValue('dd_ticker', sym, {priority: 'event'});
      }
      showPane('deepdive');
    };
    // shinyapps.io bills active hours per connected session, and a timer that
    // keeps firing keeps a session active forever — a backgrounded tab was
    // burning the monthly allowance while nobody looked at it. Report
    // visibility so the server can stop scheduling work for hidden tabs.
    function reportVisible() {
      if (window.Shiny && Shiny.setInputValue) {
        Shiny.setInputValue('tab_visible', document.visibilityState === 'visible',
                            {priority: 'event'});
      }
    }
    document.addEventListener('visibilitychange', reportVisible);
    $(document).on('shiny:connected', reportVisible);

    Shiny.addCustomMessageHandler('tvActive', function(m) {
      document.querySelectorAll('.tv-btn').forEach(function(b) { b.classList.remove('tv-on'); });
      var el = document.getElementById(m.id);
      if (el) el.classList.add('tv-on');
    });
    function toggleMobileMenu() {
      var menu = document.getElementById('mobile-nav');
      var btn  = document.getElementById('hamburger-btn');
      menu.classList.toggle('open');
      btn.classList.toggle('open');
    }
    // Close menu if tapping outside
    document.addEventListener('click', function(e) {
      var menu = document.getElementById('mobile-nav');
      var btn  = document.getElementById('hamburger-btn');
      if (menu && btn && !menu.contains(e.target) && !btn.contains(e.target)) {
        menu.classList.remove('open');
        btn.classList.remove('open');
      }
    });
    // Live clock
    function updateClock() {
      var now = new Date();
      var timeStr = now.toLocaleTimeString('en-US', {hour12:false, hour:'2-digit', minute:'2-digit', second:'2-digit'});
      var dateStr = now.toLocaleDateString('en-US', {weekday:'short', month:'short', day:'numeric', year:'numeric'});
      // The interval starts before Shiny has initialised, so the first tick threw
      // an uncaught TypeError on every page load. Guarded so it waits quietly.
      if (window.Shiny && typeof Shiny.setInputValue === 'function') {
        Shiny.setInputValue('clock_tick', timeStr + '|' + dateStr, {priority:'event'});
      }
    }
    setInterval(updateClock, 1000);
    updateClock();
  "))
)

# =============================================================================
# SERVER
# =============================================================================
server <- function(input, output, session) {


  # Auto-refresh: log data age (pipeline runs via GitHub Actions cron, not in-app)
  observe({
    # "data/meta.rds" only exists when the app runs from the repo root; from the
    # app directory the file sits alongside. Resolve it the same way as the rest.
    meta_file <- file.path(APP_DATA_DIR, "meta.rds")
    if (file.exists(meta_file)) {
      tryCatch({
        m <- readRDS(meta_file)
        age_hours <- as.numeric(difftime(Sys.time(), as.POSIXct(m$last_updated), units="hours"))
        if (age_hours > 8) {
          message("Data is ", round(age_hours,1), " hours old. Pipeline refreshes daily via cron.")
        }
      }, error = function(e) NULL)
    }
  })

  # Dark plotly base
  # Shared hover styling. The price chart used hovermode="x unified", which
  # stacks every trace — price, three moving averages and both Bollinger bands —
  # into one tall tooltip that jumps around as the cursor moves. A single
  # readout plus a thin vertical crosshair tracks the cursor smoothly instead.
  HOVER_LABEL <- list(bgcolor="#14140F", bordercolor="#FF6B00",
                      font=list(color="#E8E8E8", family="IBM Plex Mono", size=11))

  dk <- function(p, ml=60, mr=20, mt=20, mb=40, spike=FALSE) {
    xa <- list(gridcolor="#2A2A2A", zerolinecolor="#2A2A2A", color="#666",
               tickfont=list(size=10))
    if (spike) {
      xa$showspikes  <- TRUE
      xa$spikemode   <- "across"
      xa$spikethickness <- 1
      xa$spikecolor  <- "rgba(255,107,0,0.45)"
      xa$spikedash   <- "solid"
      xa$spikesnap   <- "cursor"
    }
    p %>%
      layout(
        paper_bgcolor="rgba(0,0,0,0)", plot_bgcolor="rgba(0,0,0,0)",
        font=list(color="#666", family="IBM Plex Mono", size=10),
        xaxis=xa,
        yaxis=list(gridcolor="#2A2A2A", zerolinecolor="#2A2A2A", color="#666", tickfont=list(size=10)),
        margin=list(t=mt, b=mb, l=ml, r=mr),
        legend=list(font=list(color="#666", size=10), bgcolor="rgba(0,0,0,0)"),
        hoverlabel=HOVER_LABEL,
        transition=list(duration=250, easing="cubic-in-out")
      ) %>% config(displayModeBar=FALSE)
  }

  no_data <- function(msg="Run R/05_run_all.R to populate data") {
    plot_ly() %>% layout(
      paper_bgcolor="rgba(0,0,0,0)", plot_bgcolor="rgba(0,0,0,0)",
      annotations=list(list(text=msg, x=0.5, y=0.5, xref="paper", yref="paper",
                            showarrow=FALSE, font=list(color="#444", size=11, family="IBM Plex Mono"))),
      xaxis=list(visible=FALSE), yaxis=list(visible=FALSE)
    ) %>% config(displayModeBar=FALSE)
  }

  # Chart period
  chart_days <- reactiveVal(365)
  observeEvent(input$btn_1y, chart_days(365))
  observeEvent(input$btn_6m, chart_days(180))
  observeEvent(input$btn_3m, chart_days(90))

  # Clock
  output$clock_display <- renderUI({
    req(input$clock_tick)
    parts <- strsplit(input$clock_tick, "\\|")[[1]]
    div(parts[1], style="font-family:IBM Plex Mono;font-size:13px;color:#FF6B00;font-weight:600;")
  })

  # ── LIVE TICKER TAPE ────────────────────────────────────────────────────
  # Refresh live quotes every 60 seconds via quantmod::getQuote (Yahoo Finance)
  # invalidateLater rather than reactiveTimer: it only schedules the next tick
  # when this reactive runs, so a hidden tab stops rescheduling and the session
  # can finally go idle. Becoming visible again re-runs it and restarts polling.
  # Absent input (before the first client message) counts as visible.
  tab_is_visible <- function() !identical(input$tab_visible, FALSE)

  # ── URL routing (server half) ───────────────────────────────────────────
  # The pane is restored in the browser, because panes are static divs and do
  # not need Shiny. The ticker cannot be: writing a value into selectize before
  # it has finished initialising is silently dropped -- the same failure mode
  # the openDeepDive helper already documents -- so the restore goes through
  # the server, which only talks to the input once the client is connected.
  observeEvent(session$clientData$url_search, once = TRUE, {
    t <- route_ticker(session$clientData$url_search,
                      if (is.null(master_data)) NULL else master_data$symbol)
    if (is.null(t)) return()
    # Do not overwrite a choice the viewer has already made. The pane restore
    # is client-side and instant, so the selector is usable well before this
    # message arrives; applying the URL unconditionally would yank the stock
    # out from under someone who had already picked another during the flush.
    cur  <- isolate(input$dd_ticker)
    dflt <- if (is.null(master_data)) NULL else sort(master_data$symbol)[1]
    if (!is.null(cur) && nzchar(cur) && !identical(cur, dflt)) return()
    updateSelectInput(session, "dd_ticker", selected = t)
  })

  # Keep the URL in step with the stock on screen, so a refresh or a pasted
  # link reopens the same one. Replace rather than push: changing stock refines
  # the current view, and pushing an entry per change would fill the history
  # with near-identical states and make Back useless.
  observeEvent(input$dd_ticker, {
    session$sendCustomMessage("edgeSyncUrl", list())
  }, ignoreInit = TRUE)

  live_quotes <- reactive({
    if (tab_is_visible()) invalidateLater(quote_poll_interval())
    if (is.null(master_data)) return(NULL)
    top_syms <- master_data %>%
      arrange(desc(master_score)) %>%
      head(25) %>%
      pull(symbol)

    # Rows rebuilt from a cache entry. Absolute change is not cached because
    # the tape renders only the percentage; the column stays so that a cached
    # tape and a fetched one have the same shape.
    as_rows <- function(hits) {
      if (!length(hits)) return(NULL)
      bind_rows(lapply(names(hits), function(s) {
        e  <- hits[[s]]
        tm <- suppressWarnings(as.POSIXct(e$time))
        tibble(symbol     = s,
               price      = as.numeric(e$price),
               change     = NA_real_,
               change_pct = as.numeric(e$chg),
               qtime      = if (length(tm) == 1 && !is.na(tm)) tm else Sys.time())
      })) %>% filter(!is.na(price), price > 0)
    }

    # Read the shared cache before reaching upstream. Every session polls on the
    # same pacing, so the second and later viewers inside one interval find the
    # tape already fetched and make no request at all. Upstream load stops
    # scaling with the size of the audience, and that is what pays for the
    # faster rate: at 10s with the cache, a busy app asks Yahoo for less than it
    # did at 60s without it.
    cached <- quote_cache_get_many(top_syms)
    if (!length(cached$missing)) return(as_rows(cached$hits))

    # A refusal backs every session off at once. Serving the cached tape a
    # little past its interval beats hammering a feed that is already saying no,
    # and beats the static-CSV fallback below it, which is a whole day old.
    if (quote_is_blocked())
      return(as_rows(quote_cache_get_many(top_syms, ttl = QUOTE_POLL_SLOW / 1000)$hits))

    fetched <- tryCatch({
      q <- getQuote(cached$missing)
      # The trade time is carried INTO the tibble so it survives the filter
      # below. Passing q$`Trade Time` separately meant a pre-filter vector met
      # post-filter symbols, and one dropped row shifted every timestamp after
      # it onto the wrong stock.
      out <- tibble(
        symbol     = rownames(q),
        price      = as.numeric(q$Last),
        change     = as.numeric(q$Change),
        change_pct = as.numeric(q$`% Change`),
        qtime      = if ("Trade Time" %in% names(q)) q$`Trade Time` else Sys.time()
      ) %>% filter(!is.na(price), price > 0)
      # A 200 response whose fields are all empty is a refusal wearing a success
      # costume -- it throws nothing. Treated as success it would clear the
      # backoff and leave the app asking at full rate into a feed that is
      # already refusing, so it is raised into the handler below instead.
      if (!nrow(out)) stop("getQuote returned no usable rows")
      # Share them, so opening one of these in Deep Dive costs no request.
      quote_cache_put(out$symbol, out$price, out$change_pct, out$qtime)
      # basket = TRUE: this is the 25-symbol poll, so it is entitled to answer
      # the process-wide question of whether the market traded today. A single
      # name is not -- see quote_note_success in global.R.
      quote_note_success(out$qtime, basket = TRUE)
      out
    }, error = function(e) {
      wait <- quote_note_failure()
      message("getQuote failed (backing off ", wait, "s): ", conditionMessage(e))
      NULL
    })
    # Back into score order. bind_rows puts every cache hit ahead of every
    # fetched row, so with the cache partly warm the tape would reshuffle
    # between ticks instead of reading top-down by master_score.
    rows <- bind_rows(as_rows(cached$hits), fetched)
    if (!is.null(rows) && nrow(rows)) rows <- rows[order(match(rows$symbol, top_syms)), ]
    rows
  })

  # The tape is built ONCE and then patched in place. It must not be re-rendered
  # on every quote: .ticker-content carries a 60s scroll animation, and
  # replacing the node restarts that animation from 0%. At the old 60s poll the
  # replacement landed on the loop point and was invisible; at 10s it would snap
  # the tape back six times a cycle and only the first sixth would ever be seen.
  # So this renderUI depends on the SYMBOL LIST only -- which comes from the
  # nightly CSV and does not change within a session -- and prices arrive
  # separately as a patch. Initial values come from the stored close, so the
  # tape is never blank while the first quote is in flight.
  tape_seed <- reactive({
    if (is.null(master_data)) return(NULL)
    master_data %>%
      filter(!is.na(close), !is.na(changesPercentage)) %>%
      arrange(desc(master_score)) %>%
      head(25) %>%
      select(symbol, close, changesPercentage)
  })

  output$ticker_tape <- renderUI({
    seed <- tape_seed()
    if (is.null(seed) || !nrow(seed))
      return(div(class="ticker-content",
        div(class="ticker-item",
          span(class="ticker-sym","EDGESCREENER"),
          span(class="ticker-price","Run pipeline to load live data"))))

    make_item <- function(sym, price, chg) {
      cls <- if (chg >= 0) "ticker-up" else "ticker-dn"
      arrow <- if (chg >= 0) "▲" else "▼"
      # Clicking a tape entry opens that stock in Deep Dive, same as a table row.
      # data-sym is what the price patch addresses; the items are duplicated for
      # the seamless loop, so each symbol matches twice and both get updated.
      div(class="ticker-item", `data-sym`=sym,
          onclick=sprintf("openDeepDive('%s')", sym),
          title=paste("Open", sym, "in Deep Dive"),
        span(class="ticker-sym", sym),
        span(class="ticker-price", paste0("$", formatC(price, format="f", digits=2, big.mark=","))),
        span(class=cls, paste0(arrow, " ", round(abs(chg), 2), "%"))
      )
    }
    items <- mapply(make_item, seed$symbol, seed$close, seed$changesPercentage,
                    SIMPLIFY = FALSE)
    # Duplicate items for seamless infinite scroll
    div(class="ticker-content", do.call(tagList, c(items, items)))
  })

  # Prices, pushed as data rather than markup. Also carries whether the quotes
  # are being served from a backed-off cache, because the strip beside them
  # literally says LIVE and must stop saying it when that is no longer true.
  observe({
    lq <- live_quotes()
    if (is.null(lq) || !nrow(lq)) return()
    session$sendCustomMessage("edgeTape", list(
      sym   = as.character(lq$symbol),
      price = vapply(lq$price, function(x)
                formatC(x, format = "f", digits = 2, big.mark = ","), character(1),
                USE.NAMES = FALSE),
      chg   = as.numeric(lq$change_pct),
      stale = isTRUE(quote_is_blocked())
    ))
  })

  # ── KPIs ─────────────────────────────────────────────────────────────────
  output$kpi_n   <- renderUI({ if(!is.null(master_data)) nrow(master_data) else "—" })
  output$kpi_sb  <- renderUI({ if(!is.null(master_data)) sum(master_data$rating %in% c("Very Strong","Strong Buy"),na.rm=TRUE) else "—" })
  output$kpi_b   <- renderUI({ if(!is.null(master_data)) sum(master_data$rating %in% c("Strong","Buy"),na.rm=TRUE) else "—" })
  output$kpi_sq  <- renderUI({ if(!is.null(master_data)) sum(master_data$squeeze_candidate,na.rm=TRUE) else "—" })
  output$kpi_avg <- renderUI({ if(!is.null(master_data)) round(mean(master_data$master_score,na.rm=TRUE),1) else "—" })
  output$kpi_gc  <- renderUI({ if(!is.null(master_data)) sum(master_data$golden_cross_flag,na.rm=TRUE) else "—" })

  # ── Rating pill HTML ──────────────────────────────────────────────────────
  pill <- function(r) {
    cls <- switch(r, "Very Strong"="r-sb","Strong"="r-b","Neutral"="r-h","Weak"="r-u",
                 "Strong Buy"="r-sb","Buy"="r-b","Hold"="r-h","Underperform"="r-u","r-av")
    as.character(tags$b(class=cls, r))
  }
  sbar <- function(s) {
    s <- round(replace_na(as.numeric(s),0),1)
    col <- if(s>=65)"#00C853" else if(s>=45)"#FFD600" else "#FF3D00"
    as.character(div(class="sbar",
      div(class="sbar-track", div(class="sbar-fill", style=glue("width:{s}%;background:{col};"))),
      div(class="sbar-val", s)))
  }

  # ── Regime badge ─────────────────────────────────────────────────────────
  output$regime_badge_ui <- renderUI({
    regime <- if (!is.null(top15_data) && "regime" %in% names(top15_data))
      top15_data$regime[1] else
      if (!is.null(master_data) && "regime" %in% names(master_data))
        master_data$regime[1] else "NEUTRAL"
    if (is.na(regime)) regime <- "NEUTRAL"
    tags$span(class=paste("regime-badge", paste0("regime-", regime)), regime)
  })

  # ── Confidence bar HTML helper ────────────────────────────────────────────
  # Currently unused. The confidence columns were dropped from both overview
  # tables because every row scored exactly 100 — one distinct value across the
  # whole universe — so the bar drew an identical green line on every row and
  # told the reader nothing. Kept for when confidence becomes a real spread.
  conf_bar_html <- function(conf) {
    conf <- round(replace_na(as.numeric(conf), 0), 1)
    col  <- if (conf >= 75) "#00C853" else if (conf >= 55) "#FFD600" else "#FF3D00"
    as.character(div(class="conf-bar",
      div(class="conf-track",
        div(class="conf-fill", style=glue("width:{conf}%;background:{col};"))),
      div(class="conf-val", paste0(conf, "%"))))
  }

  # ── Expected return HTML helper ───────────────────────────────────────────
  # Input is a 1-day expected return stored as a decimal fraction
  # (0.0044 = 0.44%/day), so scale by 100 before display.
  exp_ret_html <- function(ret) {
    ret <- replace_na(as.numeric(ret), 0) * 100
    cls <- if (ret >= 0) "pos" else "neg"
    pfx <- if (ret >= 0) "+" else ""
    as.character(tags$span(class=paste("exp-ret", cls),
      paste0(pfx, round(ret, 2), "%")))
  }

  # Clicking a row opens that stock in Deep Dive. The symbol column is located by
  # its header text rather than a fixed index, because it sits in a different
  # position in each table (first in the screener, third in the unicorn table).
  # JS() joins its arguments with newlines, so every line here must stand alone
  # as a complete statement.
  dd_click <- function() JS(
    "table.on('click', 'tbody tr', function() {",
    "  var idx = -1;",
    "  table.columns().header().each(function(h, i) {",
    "    if ($(h).text().trim() === 'Symbol') idx = i;",
    "  });",
    "  if (idx < 0) return;",
    "  var d = table.row(this).data();",
    "  if (!d) return;",
    "  var sym = $('<div>').html(String(d[idx])).text().trim();",
    "  if (sym && window.openDeepDive) window.openDeepDive(sym);",
    "});",
    "$(table.table().node()).addClass('row-clickable');"
  )

  # ── Top 20 Sweet Spot Table ───────────────────────────────────────────────
  output$top15_table <- renderDT({
    if (is.null(top15_data) || nrow(top15_data) == 0)
      return(datatable(data.frame(
        Message="Run 01_fundamentals.R then 04_master_score.R to generate the sweet-spot table")))

    d <- top15_data

    df <- d %>%
      mutate(
        `#`          = row_number(),
        Score        = sapply(sweet_spot_score, sbar),
        Rating       = sapply(rating, pill),
        `Exp Return` = sapply(expected_return_1d, exp_ret_html),
        Percentile   = paste0(round(master_percentile, 1), "th"),
        Driver       = primary_driver,
        Signals      = signal_matches,
        pe_fmt       = ifelse(is.na(pe_ratio)|pe_ratio<=0,"N/A",
                              as.character(round(pe_ratio,1))),
        mktcap_fmt   = case_when(
          is.na(market_cap)  ~ "N/A",
          market_cap >= 1e12 ~ paste0("$",round(market_cap/1e12,1),"T"),
          market_cap >= 1e9  ~ paste0("$",round(market_cap/1e9,1),"B"),
          TRUE               ~ "N/A"),
        ret_1m_fmt   = fmt_ret(ret_1m),
        ret_3m_fmt   = fmt_ret(ret_3m),
        company_fmt  = coalesce(company, symbol),
        sector_fmt   = coalesce(sector, "—")
      ) %>%
      # `dm[symbol]` rather than dm[[symbol]]: single-bracket indexing returns NA
      # for a name that is not in the map, where [[ ]] would abort the render.
      mutate(`5D` = {
        dm <- delta_map(5)
        d  <- if (is.null(dm)) rep(NA_integer_, dplyr::n()) else unname(dm[symbol])
        vapply(d, delta_html, character(1), USE.NAMES = FALSE)
      }) %>%
      select(`#`, Symbol=symbol, Company=company_fmt, Sector=sector_fmt,
             Score, Rating, `5D`, `Exp Ret/D`=`Exp Return`,
             `1M`=ret_1m_fmt, `3M`=ret_3m_fmt,
             Percentile, Driver, `Sig Matches`=Signals,
             `P/E`=pe_fmt, `Mkt Cap`=mktcap_fmt)

    datatable(df, escape=FALSE, rownames=FALSE, selection="none", callback=dd_click(),
      options=list(dom="t", pageLength=20, ordering=FALSE, autoWidth=TRUE,
                   columnDefs=list(list(className="dt-left", targets="_all"))))
  })

  # ── Unicorn Table (Top 15) ────────────────────────────────────────────────
  output$unicorn_table <- renderDT({
    if (is.null(unicorn_data) || nrow(unicorn_data) == 0)
      return(datatable(data.frame(
        Message="Run 01_fundamentals.R then 04_master_score.R to generate Unicorns")))

    d <- unicorn_data

    if (nrow(d) == 0)
      return(datatable(data.frame(Msg="No unicorn candidates — re-run pipeline")))

    has_uconf   <- "unicorn_confidence"  %in% names(d)
    has_uscore  <- "unicorn_score"       %in% names(d)
    has_exp5d   <- "confidence_5d"       %in% names(d)
    has_driver  <- "primary_driver"      %in% names(d)

    df <- d %>%
      mutate(
        `#`          = row_number(),
        Badge        = as.character(tags$span(class="unicorn-badge","UNICORN")),
        Score        = sapply(if(has_uscore) unicorn_score else master_score, sbar),
        Rating       = sapply(rating, pill),
        Driver       = if(has_driver) primary_driver else "—",
        mktcap_fmt   = case_when(
          is.na(market_cap)  ~ "N/A",
          market_cap >= 1e9  ~ paste0("$",round(market_cap/1e9,2),"B"),
          market_cap >= 1e6  ~ paste0("$",round(market_cap/1e6,1),"M"),
          TRUE               ~ "N/A"),
        rev_g_fmt    = ifelse(is.na(revenue_growth),"N/A",
                              paste0(ifelse(revenue_growth>=0,"+",""),
                                     round(revenue_growth*100,1),"%")),
        ret_3m_fmt   = fmt_ret(ret_3m),
        ret_1m_fmt   = fmt_ret(ret_1m),
        pe_fmt       = ifelse(is.na(pe_ratio)|pe_ratio<=0,"N/A",
                              as.character(round(pe_ratio,1))),
        company_fmt  = coalesce(company, symbol),
        sector_fmt   = coalesce(sector, "—")
      ) %>%
      select(`#`, Badge, Symbol=symbol, Company=company_fmt, Sector=sector_fmt,
             Score, Rating, Driver,
             `1M`=ret_1m_fmt, `3M`=ret_3m_fmt,
             `Rev Growth`=rev_g_fmt, `Mkt Cap`=mktcap_fmt, `P/E`=pe_fmt)

    datatable(df, escape=FALSE, rownames=FALSE, selection="none", callback=dd_click(),
      options=list(dom="t", pageLength=15, ordering=FALSE, autoWidth=TRUE,
                   columnDefs=list(list(className="dt-left", targets="_all"))))
  })

  output$score_dist <- renderPlotly({
    if (is.null(master_data)) return(no_data())
    plot_ly(master_data, x=~master_score, type="histogram", nbinsx=20,
      marker=list(color="#FF6B00",opacity=0.85,line=list(color="#0A0A0A",width=1))) %>%
      layout(xaxis=list(title="Score"), yaxis=list(title="Count")) %>% dk(mt=10,mb=30)
  })

  output$rating_donut <- renderPlotly({
    if (is.null(master_data)) return(no_data())
    d <- master_data %>% count(rating) %>% filter(!is.na(rating))
    clrs <- c("Very Strong"="#00C853","Strong"="#64DD17","Neutral"="#FFD600","Weak"="#FF6D00","Very Weak"="#FF3D00")
    plot_ly(d, labels=~rating, values=~n, type="pie", hole=0.55,
      marker=list(colors=clrs[d$rating], line=list(color="#0A0A0A",width=2)),
      textfont=list(family="IBM Plex Mono",size=10), textinfo="label+percent") %>%
      dk(mt=5,mb=5,ml=5,mr=5)
  })

  output$sector_bar <- renderPlotly({
    if (is.null(master_data)) return(no_data())
    d <- master_data %>% filter(!is.na(sector)) %>%
      group_by(sector) %>% summarize(avg=round(mean(master_score,na.rm=TRUE),1),.groups="drop") %>% arrange(avg)
    plot_ly(d, x=~avg, y=~reorder(sector,avg), type="bar", orientation="h",
      marker=list(color="#FF6B00",opacity=0.85)) %>%
      layout(xaxis=list(title="Avg Score"), yaxis=list(title=""), margin=list(l=160)) %>% dk(ml=160)
  })

  output$sector_heat <- renderPlotly({
    if (is.null(master_data)) return(no_data())
    d <- master_data %>% filter(!is.na(sector)) %>%
      group_by(sector) %>%
      summarize(Fund=mean(fundamental_score,na.rm=TRUE),
                Mom=mean(momentum_score,na.rm=TRUE),
                Squeeze=mean(squeeze_score,na.rm=TRUE),
                Master=mean(master_score,na.rm=TRUE),.groups="drop") %>%
      arrange(desc(Master))
    m <- as.matrix(d[,-1]); rownames(m) <- d$sector
    plot_ly(x=colnames(m), y=rownames(m), z=round(m,1), type="heatmap",
      colorscale=list(list(0,"#1A0500"),list(0.5,"#FF6B00"),list(1,"#FFE0B2")),
      text=round(m,1), texttemplate="%{text}",
      colorbar=list(tickfont=list(color="#666",size=9))) %>%
      layout(xaxis=list(title=""), yaxis=list(title=""), margin=list(l=160)) %>% dk(ml=160)
  })

  # ── Screener ──────────────────────────────────────────────────────────────
  filtered <- reactive({
    req(master_data)
    d <- master_data
    if (input$f_sector != "All") d <- filter(d, sector==input$f_sector)
    if (input$f_rating != "All") d <- filter(d, rating==input$f_rating)
    d <- filter(d, master_score >= input$f_score)
    if (input$f_squeeze) d <- filter(d, squeeze_candidate==TRUE)
    if (input$f_golden)  d <- filter(d, golden_cross_flag==TRUE)
    d
  })

  output$screener_badge <- renderUI({
    p <- fundamentals_provenance(master_data)
    div(class="panel-head-meta", glue("{nrow(filtered())} STOCKS"),
        if (is.null(p)) NULL else tags$div(style="margin-top:3px;opacity:.75", p))
  })

  # The Unicorn screen's thresholds are read off vendor fields that stopped
  # refreshing on 2026-10-06, so the criteria line says how old they are. Built
  # here rather than as a static string in the UI for exactly that reason: a
  # constant cannot age.
  output$unicorn_badge <- renderUI({
    n <- vendor_stale_note(master_data)
    tagList(
      "MARKET CAP < $5B · REVENUE GROWTH >15% · WEEKLY CONFIDENCE",
      if (is.null(n)) NULL
      else tags$div(style="margin-top:3px;color:#FFD600;opacity:.85", n))
  })

  output$screener_table <- renderDT({
    d <- filtered(); if (nrow(d)==0) return(datatable(data.frame(Msg="No matches")))
    df <- d %>%
      mutate(
        Score   = sapply(master_score, sbar),
        Rating  = sapply(rating, pill),
        pe_fmt       = ifelse(is.na(pe_ratio)|pe_ratio<=0,"N/A",as.character(round(pe_ratio,1))),
        mktcap_fmt   = case_when(is.na(market_cap)~"N/A",market_cap>=1e12~paste0("$",round(market_cap/1e12,1),"T"),market_cap>=1e9~paste0("$",round(market_cap/1e9,1),"B"),TRUE~"N/A"),
        ret_1m_fmt   = fmt_ret(ret_1m),
        ret_3m_fmt   = fmt_ret(ret_3m),
        ret_6m_fmt   = fmt_ret(ret_6m),
        ret_1y_fmt   = fmt_ret(ret_1y),
        company_fmt  = coalesce(company, symbol),
        sector_fmt   = coalesce(sector, "—"),
        short_float_pct = ifelse(is.na(short_percent_float),"N/A",paste0(round(short_percent_float*100,1),"%")),
        squeeze_tier = ifelse(is.null(squeeze_tier)|is.na(squeeze_tier),"No Signal",squeeze_tier),
        momentum_score = coalesce(momentum_score, 45),
        squeeze_score  = coalesce(squeeze_score,  28.5)
      ) %>%
      # `dm[symbol]` rather than dm[[symbol]]: single-bracket indexing returns NA
      # for a name that is not in the map, where [[ ]] would abort the render.
      mutate(`5D` = {
        dm <- delta_map(5)
        d  <- if (is.null(dm)) rep(NA_integer_, dplyr::n()) else unname(dm[symbol])
        vapply(d, delta_html, character(1), USE.NAMES = FALSE)
      }) %>%
      select(Symbol=symbol, Company=company_fmt, Sector=sector_fmt, Score, Rating, `5D`,
             Fund=fundamental_score, Mom=momentum_score, Squeeze=squeeze_score,
             `P/E`=pe_fmt, `1M`=ret_1m_fmt, `3M`=ret_3m_fmt,
             `6M`=ret_6m_fmt, `1Y`=ret_1y_fmt,
             `Mkt Cap`=mktcap_fmt, `Short Float`=short_float_pct, Tier=squeeze_tier)
    datatable(df, escape=FALSE, rownames=FALSE, callback=dd_click(),
      options=list(pageLength=25, scrollX=TRUE,
                   columnDefs=list(list(className="dt-left",targets="_all"))))
  })

  # ── Squeeze ───────────────────────────────────────────────────────────────
  output$squeeze_scatter <- renderPlotly({
    if (is.null(master_data)) return(no_data())
    d <- master_data %>%
      mutate(
        earningsGrowth_safe = coalesce(earningsGrowth, 0.03),
        eg = earningsGrowth_safe * 100,
        sf = replace_na(short_percent_float, 0) * 100,
        # Carried as a column rather than a free variable so the plotly
        # formula below resolves it in the data frame, where it cannot be
        # shadowed or silently dropped. Empty string when the feed is current.
        eg_vintage = local({
          v <- vendor_age_stats(master_data)
          if (is.null(v) || v$oldest <= VENDOR_STALE_DAYS) ""
          else sprintf(" <i>(vendor, %.0f–%.0f d old)</i>", v$newest, v$oldest)
        })
      )
    clrs <- c("High Conviction"="#FF3D00","Watch List"="#FFD600","Low Signal"="#00B8D9","No Signal"="#333")
    plot_ly(d, x=~eg, y=~sf, type="scatter", mode="markers",
      color=~squeeze_tier, colors=clrs,
      # EPS Growth is a frozen passthrough of av_cache. The tooltip is the only
      # place this number appears on the chart, so the age rides with it there.
      text=~paste0("<b>",symbol,"</b><br>",company,"<br>Squeeze: ",squeeze_score,
                   "<br>Short Float: ",short_float_pct,
                   "<br>EPS Growth: ",round(earningsGrowth*100,1),"%",
                   eg_vintage),
      hoverinfo="text",
      # Sizes are scaled here rather than through plotly's `size=`/`sizes=`
      # arguments. That path rescales marker sizes internally and writes
      # marker.line.width while doing it, which emits one
      # "line.width does not currently support multiple values" warning per
      # trace on every render. Setting marker$size directly gives the identical
      # 4-24 point range with no warning, and keeps the outline.
      marker=list(size=~scales::rescale(replace_na(squeeze_score, 0), to=c(4,24)),
                  sizemode="diameter", opacity=0.82,
                  line=list(color="rgba(0,0,0,0.4)", width=0.5))) %>%
      layout(
        xaxis=list(title="Earnings Growth (%)"),
        yaxis=list(title="Short % of Float (%)"),
        shapes=list(
          list(type="line",x0=0,x1=0,y0=0,y1=100,line=list(color="#333",dash="dash",width=1)),
          list(type="line",x0=min(d$eg,na.rm=TRUE),x1=max(d$eg,na.rm=TRUE),
               y0=10,y1=10,line=list(color="#333",dash="dash",width=1))
        ),
        legend=list(orientation="h",y=-0.15)
      ) %>% dk()
  })

  output$squeeze_tiers <- renderPlotly({
    if (is.null(master_data)) return(no_data())
    d <- master_data %>% count(squeeze_tier) %>% filter(!is.na(squeeze_tier))
    clrs <- c("High Conviction"="#FF3D00","Watch List"="#FFD600","Low Signal"="#00B8D9","No Signal"="#333")
    plot_ly(d, x=~squeeze_tier, y=~n, type="bar",
      marker=list(color=clrs[d$squeeze_tier],opacity=0.9)) %>%
      layout(xaxis=list(title=""),yaxis=list(title="")) %>% dk(mt=5,mb=30)
  })

  output$squeeze_top <- renderDT({
    if (is.null(master_data)) return(datatable(data.frame()))
    master_data %>% filter(squeeze_tier=="High Conviction") %>%
      # Sort before taking the head, or this is not a top-eight panel. The
      # file is written in alphabetical order, so without this it showed the
      # first eight High Conviction names BY SYMBOL and labelled them the top:
      # on 2026-11-04 that was ANAB, ARHS, CAVA, CELH, CFR, DKS, DUOL, ETSY,
      # while seven of the eight genuinely strongest -- HALO, LOVE, OLLI,
      # PTGX, TROW, UPST, WING -- were not on the page at all. ordering=FALSE
      # below means the reader cannot re-sort it either, so the order this
      # produces is the only one they ever see.
      arrange(desc(squeeze_score)) %>%
      select(Symbol=symbol, Score=squeeze_score, `Short Float`=short_float_pct, Trend=short_trend) %>%
      head(8) %>%
      datatable(rownames=FALSE, selection="none", callback=dd_click(),
        options=list(dom="t",pageLength=8,ordering=FALSE))
  })

  output$short_trend <- renderPlotly({
    if (is.null(master_data)) return(no_data())
    d <- master_data %>% count(short_trend) %>% filter(!is.na(short_trend))
    clrs <- c("Decreasing"="#00C853","Stable"="#FFD600","Increasing"="#FF3D00","Unknown"="#333")
    plot_ly(d, x=~short_trend, y=~n, type="bar",
      marker=list(color=clrs[d$short_trend],opacity=0.9)) %>%
      layout(xaxis=list(title=""),yaxis=list(title="# Stocks")) %>% dk(mt=5)
  })

  output$days_cover <- renderPlotly({
    if (is.null(master_data)) return(no_data())
    d <- master_data %>% filter(!is.na(short_ratio),short_ratio<30)
    plot_ly(d, x=~short_ratio, type="histogram", nbinsx=25,
      marker=list(color="#FF6B00",opacity=0.85,line=list(color="#0A0A0A",width=1))) %>%
      layout(xaxis=list(title="Days to Cover"),yaxis=list(title="")) %>% dk(mt=5)
  })

  output$squeeze_dist <- renderPlotly({
    if (is.null(master_data)) return(no_data())
    plot_ly(master_data, x=~squeeze_score, type="histogram", nbinsx=20,
      marker=list(color="#FF3D00",opacity=0.85,line=list(color="#0A0A0A",width=1))) %>%
      layout(xaxis=list(title="Squeeze Score"),yaxis=list(title="")) %>% dk(mt=5)
  })

  # ── Deep Dive ─────────────────────────────────────────────────────────────
  sel <- reactive({
    req(master_data, input$dd_ticker)
    master_data %>% filter(symbol==input$dd_ticker) %>% slice(1)
  })

  sel_prices <- reactive({
    req(input$dd_ticker, price_history)
    days <- chart_days()
    price_history %>%
      filter(symbol==input$dd_ticker, date >= Sys.Date()-days) %>%
      arrange(date)
  })

  output$dd_chart_title <- renderUI({
    s <- sel(); req(nrow(s)>0)
    div(paste(s$symbol,"— PRICE CHART"))
  })

  # The tape polls only the top 25 by score, so the stock on screen is usually
  # not in it. This quotes whichever one Deep Dive is showing, on the same
  # cadence and the same visibility gate, so a hidden tab stops polling.
  dd_quote <- reactive({
    sym <- input$dd_ticker
    if (is.null(sym) || !nzchar(sym)) return(NULL)
    if (tab_is_visible()) invalidateLater(quote_poll_interval())
    # A fresh enough quote from the tape beats waiting on a request. "Fresh
    # enough" now moves with the poll rate rather than sitting at a fixed 60s,
    # so the header can never be five polls staler than the tape above it.
    hit <- quote_cache_get(sym, ttl = quote_fresh_ttl())
    if (!is.null(hit)) return(hit)
    # Backed off: show the last known quote rather than add to the refusals.
    # pick_price still dates it, so an old one cannot pass itself off as live.
    if (quote_is_blocked())
      return(quote_cache_get(sym, ttl = QUOTE_POLL_SLOW / 1000))
    tryCatch({
      q <- getQuote(sym)
      if (is.null(q) || !nrow(q)) return(NULL)
      tt <- if ("Trade Time" %in% names(q)) q$`Trade Time`[1] else Sys.time()
      quote_cache_put(sym, as.numeric(q$Last), as.numeric(q$`% Change`), tt)
      # basket = FALSE (the default, stated here because it matters): one
      # symbol must not set the process-wide traded_today. A viewer on a thin
      # name that has not printed today would otherwise demote the tape -- and
      # every other session -- from 10s to 60s.
      quote_note_success(tt, basket = FALSE)
      list(price = as.numeric(q$Last), chg = as.numeric(q$`% Change`), time = tt)
    }, error = function(e) {
      wait <- quote_note_failure()
      message("dd_quote failed for ", sym, " (backing off ", wait, "s): ",
              conditionMessage(e))
      NULL
    })
  })

  # The price chart must NOT ride the 10s quote cadence. output$dd_price
  # rebuilds the whole figure -- seven traces over ~365 rows, re-serialised and
  # pushed to Plotly.react -- and every push discards the viewer's zoom and pan.
  # At 60s that was once a minute; at 10s it would be six times a minute and the
  # chart would be unusable. This keeps the old 60s beat and only READS the
  # shared cache, so the slower redraw costs no extra upstream request.
  dd_quote_chart <- reactive({
    if (tab_is_visible()) invalidateLater(60000)
    sym <- input$dd_ticker
    if (is.null(sym) || !nzchar(sym)) return(NULL)
    quote_cache_get(sym, ttl = 60)
  })

  output$dd_header <- renderUI({
    s <- sel(); req(nrow(s)>0)
    lq <- dd_quote()
    p <- pick_price(
      live_price   = if (is.null(lq)) NA_real_ else lq$price,
      live_chg     = if (is.null(lq)) NA_real_ else lq$chg,
      live_time    = if (is.null(lq)) NULL     else lq$time,
      stored_close = s$close,
      stored_chg   = s$changesPercentage,
      stored_date  = STORED_AS_OF)
    up      <- !is.na(p$chg) && p$chg >= 0
    chg_col <- if (up) "#00C853" else "#FF3D00"
    chg_sym <- if (up) "▲" else "▼"
    badge_col <- if (p$is_live) "#00C853" else "#777"
    div(style="display:flex;align-items:center;gap:20px;flex-wrap:wrap;",
      div(style="font-family:IBM Plex Mono;font-size:20px;font-weight:700;color:#FF6B00;",
          paste0("$", formatC(replace_na(p$price,0), format="f", digits=2, big.mark=","))),
      div(style=glue("font-family:IBM Plex Mono;font-size:13px;color:{chg_col};font-weight:600;"),
          paste0(chg_sym," ", round(replace_na(p$chg,0),2),"%")),
      # Never show a price without saying how old it is.
      div(style=glue("font-family:IBM Plex Mono;font-size:10px;color:{badge_col};",
                     "border:1px solid {badge_col};border-radius:3px;padding:1px 5px;",
                     "letter-spacing:.5px;"), p$label),
      # The market cap rides on the same line as that LIVE/stored badge, so a
      # reader who has just been told the price's age reads the cap three items
      # to the right as equally current. It is the one place in the app where a
      # deliberate freshness badge and an undated 68-day-old vendor figure share
      # a row, so the cap states its own age inline rather than in a footer.
      div(style="font-size:13px;color:#AAA;",
          paste(s$company,"•",s$sector,"•",s$mktcap_fmt),
          local({
            v <- vendor_age_stats(master_data)
            if (is.null(v) || v$oldest <= VENDOR_STALE_DAYS) NULL
            else tags$span(style="color:#8a6d3b;font-size:10px;margin-left:5px;",
                           sprintf("(cap: vendor, %.0f–%.0f d old)",
                                   v$newest, v$oldest))
          }))
    )
  })

  # An unknown score reads as "--", not as 0. These four used
  # replace_na(x, 0), which renders a missing score as the WORST possible one
  # on a 0-100 axis: a name with no data looked like the worst name in the
  # universe rather than one the model cannot place. fundamental_score became
  # able to be NA on 2026-12-03, when missing components started abstaining
  # from the blend instead of voting a fabricated 50, so this stopped being
  # hypothetical for that one; the other three carry the identical line and
  # are fixed with it rather than left inconsistent beside it.
  score_or_dash <- function(x) {
    v <- suppressWarnings(as.numeric(x))[1]
    if (length(v) != 1L || !is.finite(v)) "--" else format(round(v, 1), nsmall = 1)
  }
  output$dd_v_master  <- renderUI({ score_or_dash(sel()$master_score) })
  output$dd_v_fund    <- renderUI({ score_or_dash(sel()$fundamental_score) })
  output$dd_v_mom     <- renderUI({ score_or_dash(sel()$momentum_score) })
  output$dd_v_squeeze <- renderUI({ score_or_dash(sel()$squeeze_score) })

  output$dd_price <- renderPlotly({
    p <- sel_prices()
    if (is.null(p) || nrow(p) == 0) {
      # Try fetching live
      tryCatch({
        sym <- input$dd_ticker
        env <- new.env()
        suppressWarnings(quantmod::getSymbols(sym, src="yahoo", env=env, auto.assign=TRUE, from=Sys.Date()-400))
        px <- env[[sym]]; px <- na.omit(px); cl <- as.numeric(quantmod::Cl(px))
        p <- data.frame(
          date=as.Date(zoo::index(px)), close=cl,
          volume=as.numeric(quantmod::Vo(px)),
          ma20=as.numeric(TTR::SMA(cl,20)), ma50=as.numeric(TTR::SMA(cl,50)),
          ma200=as.numeric(TTR::SMA(cl,200)),
          bb_upper=as.numeric(TTR::BBands(cl,n=20)[,"up"]),
          bb_lower=as.numeric(TTR::BBands(cl,n=20)[,"dn"]),
          macd_line=as.numeric(TTR::MACD(cl)[,"macd"]),
          macd_signal=as.numeric(TTR::MACD(cl)[,"signal"]),
          rsi14=as.numeric(TTR::RSI(cl,n=14))
        )
        p <- p[p$date >= Sys.Date()-365,]
      }, error=function(e) { p <- data.frame() })
    }
    if (is.null(p) || nrow(p) == 0) return(no_data("No price data available"))

    # Carry the line forward to the quote in the header, so the chart does not
    # stop two days short of the price printed above it. Deliberately the
    # chart-cadence quote, not dd_quote(): see dd_quote_chart above.
    lq <- dd_quote_chart()
    if (!is.null(lq)) p <- append_live_point(p, lq$price, lq$time)

    plt <- plot_ly(p) %>%
      add_lines(x=~date, y=~close, name="Price",
        line=list(color="#FF6B00", width=2, shape="spline", smoothing=0.5),
        hovertemplate="%{x|%b %d, %Y}   <b>$%{y:.2f}</b><extra></extra>")
    # Mark the live point so it cannot pass for a settled bar.
    if ("is_live" %in% names(p) && any(p$is_live, na.rm=TRUE)) {
      lp <- p[which(p$is_live), , drop=FALSE]
      plt <- plt %>% add_markers(
        x=lp$date, y=lp$close, name="Live", inherit=FALSE,
        marker=list(color="#00C853", size=9, line=list(color="#0A0A0A", width=1)),
        hovertemplate="Live  <b>$%{y:.2f}</b><extra></extra>")
    }
    # hoverinfo="skip" on the overlays: they are visual context, and including
    # them in the tooltip is what produced the six-line block.
    if ("ma20"  %in% names(p)) plt <- plt %>% add_lines(x=~date, y=~ma20,  name="MA20",  hoverinfo="skip", line=list(color="#FFD600",width=1,dash="dot"))
    if ("ma50"  %in% names(p)) plt <- plt %>% add_lines(x=~date, y=~ma50,  name="MA50",  hoverinfo="skip", line=list(color="#00B8D9",width=1.5,dash="dash"))
    if ("ma200" %in% names(p)) plt <- plt %>% add_lines(x=~date, y=~ma200, name="MA200", hoverinfo="skip", line=list(color="#FF3D00",width=1.5,dash="dash"))
    if (all(c("bb_lower","bb_upper") %in% names(p)))
      plt <- plt %>% add_ribbons(x=~date, ymin=~bb_lower, ymax=~bb_upper, hoverinfo="skip",
        fillcolor="rgba(255,107,0,0.06)", line=list(color="rgba(255,107,0,0.15)",width=1), name="BB")
    plt %>%
      layout(xaxis=list(title="",rangeslider=list(visible=FALSE)),
             yaxis=list(title="Price ($)"),
             hovermode="x", hoverdistance=-1,
             legend=list(orientation="h",y=-0.05)) %>% dk(mb=20, spike=TRUE)
  })

  output$dd_volume <- renderPlotly({
    p <- sel_prices(); req(nrow(p)>0)
    plot_ly(p, x=~date, y=~volume, type="bar",
      marker=list(color="rgba(255,107,0,0.5)")) %>%
      layout(xaxis=list(title="",showticklabels=FALSE),
             yaxis=list(title="Vol",tickformat=".2s")) %>% dk(mt=0,mb=10,ml=50)
  })

  output$dd_macd <- renderPlotly({
    p <- sel_prices(); req(nrow(p)>0)
    plot_ly(p) %>%
      add_lines(x=~date, y=~macd_line,   name="MACD",   line=list(color="#FF6B00",width=1.5)) %>%
      add_lines(x=~date, y=~macd_signal, name="Signal", line=list(color="#FFD600",width=1,dash="dash")) %>%
      add_bars(x=~date, y=~macd_hist, name="Hist",
        marker=list(color=~ifelse(macd_hist>=0,"rgba(0,200,83,0.7)","rgba(255,61,0,0.7)"))) %>%
      layout(xaxis=list(title="",showticklabels=FALSE),
             yaxis=list(title="MACD"),
             barmode="relative") %>% dk(mt=0,mb=5,ml=50)
  })

  output$dd_rsi <- renderPlotly({
    p <- sel_prices(); req(nrow(p)>0)
    plot_ly(p) %>%
      add_lines(x=~date, y=~rsi14, name="RSI(14)",
        line=list(color="#FF6B00",width=1.5)) %>%
      add_lines(x=~date, y=~rep(70,nrow(p)), name="OB",
        line=list(color="#FF3D00",width=0.8,dash="dot"), showlegend=FALSE) %>%
      add_lines(x=~date, y=~rep(30,nrow(p)), name="OS",
        line=list(color="#00C853",width=0.8,dash="dot"), showlegend=FALSE) %>%
      layout(xaxis=list(title=""),
             yaxis=list(title="RSI",range=c(0,100))) %>% dk(mt=0,mb=20,ml=50)
  })

  output$dd_metrics <- renderUI({
    s <- sel(); req(nrow(s)>0)
    rows <- list(
      c("Price",          paste0("$",round(replace_na(s$close,0),2))),
      c("Market Cap",     s$mktcap_fmt),
      c("52W High",       ifelse(is.na(s$yearHigh),"N/A",paste0("$",round(s$yearHigh,2)))),
      c("52W Low",        ifelse(is.na(s$yearLow), "N/A",paste0("$",round(s$yearLow,2)))),
      c("P/E (TTM)",      s$pe_fmt),
      c("P/B Ratio",      ifelse(is.na(coalesce(s$priceToBook,s$pb_ratio)),"N/A",round(coalesce(s$priceToBook,s$pb_ratio),1))),
      c("EV/EBITDA",      ifelse(is.na(s$enterpriseToEbitda),"N/A",round(s$enterpriseToEbitda,1))),
      c("Gross Margin",   fmt_pct(coalesce(s$grossMargin, s$gross_margin))),
      c("Op. Margin",     fmt_pct(coalesce(s$operatingMargin, s$operating_margin))),
      c("Net Margin",     fmt_pct(coalesce(s$profitMargins, s$profit_margin))),
      c("ROE",            fmt_pct(coalesce(s$returnOnEquity, s$roe))),
      c("Rev Growth",     fmt_pct(coalesce(s$revenueGrowth, s$revenue_growth))),
      c("EPS Growth",     fmt_pct(coalesce(s$earningsGrowth, 0))),
      c("Debt/Equity",    ifelse(is.na(coalesce(s$debtToEquity,s$debt_to_equity)),"N/A",round(coalesce(s$debtToEquity,s$debt_to_equity),2))),
      c("Current Ratio",  ifelse(is.na(coalesce(s$currentRatio,s$current_ratio)),"N/A",round(coalesce(s$currentRatio,s$current_ratio),2))),
      c("1M Return",      s$ret_1m_fmt),
      c("3M Return",      s$ret_3m_fmt),
      c("6M Return",      s$ret_6m_fmt),
      c("1Y Return",      s$ret_1y_fmt)
    )
    trs <- lapply(rows, function(r) tags$tr(tags$td(class="mk",r[1]),tags$td(class="mv",r[2])))
    # Market Cap, EV/EBITDA, Op. Margin and EPS Growth are frozen passthroughs
    # of av_cache; the returns and price beside them are current. Naming which
    # rows the age applies to, because an unqualified note on a table of
    # nineteen metrics reads as if all nineteen were stale.
    tagList(
      tags$table(class="mt", do.call(tagList,trs)),
      vendor_note_div(master_data,
                      "MARKET CAP, EV/EBITDA, OP. MARGIN, EPS GROWTH"))
  })

  output$dd_short <- renderUI({
    s <- sel(); req(nrow(s)>0)
    tier_cls <- switch(replace_na(s$squeeze_tier,"No Signal"),
      "High Conviction"="squeeze-badge sq-hc",
      "Watch List"="squeeze-badge sq-wl",
      "Low Signal"="squeeze-badge sq-ls",
      "squeeze-badge sq-ns")
    div(
      div(class="si-grid",
        div(class="si-cell", div(class="si-k","Short Float"),  div(class="si-v",replace_na(s$short_float_pct,"N/A"))),
        div(class="si-cell", div(class="si-k","Days to Cover"),div(class="si-v",ifelse(is.na(s$short_ratio),"N/A",round(s$short_ratio,1)))),
        div(class="si-cell", div(class="si-k","Short Trend"),  div(class="si-v",style="font-size:14px;",replace_na(s$short_trend,"N/A"))),
        div(class="si-cell", div(class="si-k","Fund. Improving"),div(class="si-v",style="font-size:14px;",ifelse(isTRUE(s$fundamentals_improving),"YES ✓","NO")))
      ),
      div(class=tier_cls, paste("TIER:", toupper(replace_na(s$squeeze_tier,"No Signal"))))
    )
  })

  output$dd_radar <- renderPlotly({
    s <- sel(); req(nrow(s)>0)
    cats <- c("Value","Quality","Growth","Safety","Momentum","Squeeze")
    vals <- c(s$value_score,s$quality_score,s$growth_score,
              s$safety_score,s$momentum_score,s$squeeze_score)
    vals <- replace(as.numeric(vals), is.na(vals), 0)
    plot_ly(type="scatterpolar", fill="toself",
      r=c(vals,vals[1]), theta=c(cats,cats[1]),
      line=list(color="#FF6B00",width=2),
      fillcolor="rgba(255,107,0,0.12)") %>%
      layout(
        polar=list(
          radialaxis=list(visible=TRUE,range=c(0,100),color="#2A2A2A",gridcolor="#2A2A2A",tickfont=list(size=9,color="#444")),
          angularaxis=list(color="#666",tickfont=list(size=10,color="#AAA"))),
        paper_bgcolor="rgba(0,0,0,0)", plot_bgcolor="rgba(0,0,0,0)",
        font=list(color="#666",family="IBM Plex Mono",size=10),
        showlegend=FALSE, margin=list(t=20,b=20,l=40,r=40)
      ) %>% config(displayModeBar=FALSE)
  })

  output$dd_dcf <- renderUI({
    s <- sel(); req(nrow(s)>0)
    dcf <- tryCatch(compute_dcf(s), error=function(e) list(intrinsic_value=NA,upside=NA,dcf_rating="N/A"))
    upside_cls <- if (!is.na(dcf$upside) && dcf$upside>0) "dcf-upside-pos" else "dcf-upside-neg"
    price <- replace_na(s$close[1], 0)
    div(
      if (!is.na(dcf$intrinsic_value)) {
        div(class=upside_cls, style="margin-bottom:12px;",
          paste0(ifelse(replace_na(dcf$upside,0)>0,"▲ ","▼ "),
                 round(abs(replace_na(dcf$upside,0))*100,1),"% ",
                 ifelse(replace_na(dcf$upside,0)>0,"UPSIDE","DOWNSIDE")))
      },
      lapply(list(
        c("Current Price",   paste0("$",round(price,2))),
        c("Intrinsic Value", ifelse(is.na(dcf$intrinsic_value),"N/A",paste0("$",dcf$intrinsic_value))),
        c("Valuation",       dcf$dcf_rating),
        # These were hardcoded strings sitting next to a permanently-N/A
        # valuation. They now report what the model actually used.
        c("WACC Used",       fmt_pct(dcf$wacc)),
        c("Risk-Free (10Y)", fmt_pct(dcf$rf)),
        c("Terminal Growth", fmt_pct(dcf$terminal_growth)),
        c("Rev Growth Used", fmt_pct(dcf$growth)),
        c("Free Cash Flow",  fmt_mktcap(s$fcf))
      ), function(r) div(class="dcf-row", div(class="dcf-lbl",r[1]), div(class="dcf-val",r[2]))),
      div(style="color:#555;font-size:9px;font-family:IBM Plex Mono;margin-top:10px;line-height:1.5;",
        if (is.na(dcf$intrinsic_value))
          paste0("No valuation: this model needs positive free cash flow, share count ",
                 "and price. Names with negative or unreported FCF are left blank ",
                 "rather than estimated.")
        else
          paste0("Ten-year two-stage model: growth held five years, then fading to ",
                 "terminal, discounted at a CAPM-derived WACC. Free cash flow is ",
                 "averaged across available filing years to smooth the capex cycle; ",
                 "cash flow, debt and cash come from SEC XBRL filings, and beta is ",
                 "the live 252-day rolling estimate. The share count that turns ",
                 "equity value into a per-share figure, and the market cap that ",
                 "weights the WACC, come from the vendor cache instead. A DCF is ",
                 "highly sensitive to its assumptions — see Methodology.")),
      # This footnote used to name only the filing-sourced inputs, which read as
      # a provenance statement for the whole model. It was selectively true: the
      # headline is equity value DIVIDED BY shares_outstanding, a frozen vendor
      # column, and the upside beside it compares that figure against a live
      # price -- so the single most prominent number on the panel mixes today's
      # close with a share count up to 68 days old.
      vendor_note_div(master_data, "SHARES OUTSTANDING, MARKET CAP")
    )
  })

  output$dd_comps <- renderDT({
    s <- sel(); req(nrow(s)>0, !is.null(master_data))
    # Peers = same sector, sorted by market cap
    peers <- master_data %>%
      filter(sector==s$sector[1], !is.na(close)) %>%
      arrange(desc(replace_na(coalesce(market_cap, marketCap, 0), 0))) %>%
      head(8) %>%
      mutate(
        highlight = symbol == s$symbol[1],
        `P/E` = pe_fmt, `3M` = ret_3m_fmt, Score = round(master_score,1),
        # These were computed inside select(), which only accepts column
        # selections and cannot evaluate coalesce(). The call aborted with
        # "object 'profitMargins' not found" even though the column exists, so
        # Peer Comps rendered an error rather than a table.
        Margin = coalesce(profitMargins, profit_margin),
        ROE    = coalesce(returnOnEquity, roe)
      ) %>%
      select(Symbol=symbol, Price=close, `Mkt Cap`=mktcap_fmt,
             `P/E`, Margin, ROE, `3M`, Score)
    dt <- datatable(peers, rownames=FALSE, selection="none",
      options=list(dom="t",pageLength=8,ordering=FALSE),
      # JS() joins its arguments with newlines, so interpolating the ticker
      # mid-string split the quoted literal across three lines and produced
      # invalid JavaScript. Shiny threw "Invalid or unexpected token" when it
      # evaluated this, and that client-side error aborted rendering for every
      # other output delivered in the same batch — which is why the entire Deep
      # Dive tab was blank while the server computed all of it correctly.
      # Built as one string so the result is always valid.
      callback=JS(sprintf(
        "table.rows().every(function(i){ if(this.data()[0] === '%s') $(this.node()).addClass('comp-highlight'); })",
        s$symbol[1]))) %>%
      formatPercentage(c("Margin","ROE"),1)
    dt
  })

  # MARKET CAP only: the Margin and ROE columns beside it are the partly
  # SEC-re-sourced profit_margin and roe, and marking those stale would be
  # the opposite error.
  output$dd_comps_badge <- renderUI({
    n <- vendor_stale_note(master_data)
    if (is.null(n)) NULL
    else tags$span(style="color:#FFD600;opacity:.85",
                   paste0("MKT CAP · ", n))
  })

  # ── Macro ─────────────────────────────────────────────────────────────────
  output$macro_kpis <- renderUI({
    if (is.null(macro_data)) return(div("Run pipeline to load macro data"))
    latest <- macro_data %>% group_by(series) %>%
      filter(!is.na(price)) %>% slice_tail(n=1) %>% ungroup()
    cells <- lapply(split(latest, latest$series), function(row) {
      div(class="macro-cell",
        div(class="macro-k", row$series),
        div(class="macro-v", round(row$price,2)),
        div(class="macro-sub", format(as.Date(row$date),"%b %d, %Y"))
      )
    })
    div(class="macro-grid", do.call(tagList, cells))
  })

  make_macro_plot <- function(series_name, color="#FF6B00") {
    if (is.null(macro_data)) return(no_data())
    d <- macro_data %>% filter(series==series_name, !is.na(price)) %>% arrange(date)
    if (nrow(d)==0) return(no_data(paste("No data for",series_name)))
    plot_ly(d, x=~date, y=~price, type="scatter", mode="lines",
      line=list(color=color,width=2),
      fill="tozeroy", fillcolor=paste0(gsub("#","rgba(",color),",0.08)")) %>%
      layout(xaxis=list(title=""), yaxis=list(title="")) %>% dk()
  }

  output$yield_curve <- renderPlotly({
    if (is.null(macro_data)) return(no_data())
    latest <- macro_data %>% group_by(ticker) %>%
      filter(!is.na(price)) %>% slice_tail(n=1) %>% ungroup() %>%
      filter(ticker %in% c("DGS3MO","DGS2","DGS10")) %>%
      mutate(maturity=factor(ticker,
        levels=c("DGS3MO","DGS2","DGS10"),
        labels=c("3M","2Y","10Y")))
    if (nrow(latest)==0) return(no_data())
    plot_ly(latest, x=~maturity, y=~price, type="scatter", mode="lines+markers",
      line=list(color="#FF6B00",width=2),
      marker=list(color="#FF6B00",size=8)) %>%
      layout(xaxis=list(title="Maturity"), yaxis=list(title="Yield (%)")) %>% dk()
  })

  output$treasury_10y <- renderPlotly({ make_macro_plot("10Y Treasury","#FF6B00") })
  output$fed_funds    <- renderPlotly({ make_macro_plot("Fed Funds Rate","#FFD600") })
  output$yield_spread <- renderPlotly({
    if (is.null(macro_data)) return(no_data())
    d <- macro_data %>% filter(series=="Yield Curve Spread",!is.na(price)) %>% arrange(date)
    if (nrow(d)==0) return(no_data())
    plot_ly(d, x=~date, y=~price, type="scatter", mode="lines",
      line=list(color=~ifelse(price>=0,"#00C853","#FF3D00"),width=2),
      fill="tozeroy",
      fillcolor=~ifelse(price>=0,"rgba(0,200,83,0.08)","rgba(255,61,0,0.08)")) %>%
      add_lines(x=~date, y=~rep(0,nrow(d)), line=list(color="#333",width=1), showlegend=FALSE) %>%
      layout(xaxis=list(title=""), yaxis=list(title="Spread (%)")) %>% dk()
  })

  # ── Deep Dive: company news ───────────────────────────────────────────────
  # Prefer the per-ticker RSS feed. The market-wide Alpha Vantage feed carries
  # ~50 articles for the entire market, so it covered roughly 6 of 195 stocks on
  # any given day and most tickers showed nothing. RSS is per-symbol, so it
  # covers essentially the whole universe; AV remains the fallback.
  dd_news_rows <- reactive({
    req(input$dd_ticker)
    sym <- input$dd_ticker
    if (!is.null(stock_news) && nrow(stock_news) > 0 && "symbol" %in% names(stock_news)) {
      rss <- stock_news %>% filter(!is.na(symbol), symbol == sym)
      if (nrow(rss) > 0) {
        return(rss %>%
          transmute(title,
                    url,
                    source    = if ("publisher" %in% names(rss)) publisher else "Yahoo Finance",
                    sentiment = NA_character_,
                    sentiment_score = NA_real_,
                    publishedDate = if ("published_parsed" %in% names(rss))
                                      suppressWarnings(as.POSIXct(published_parsed)) else as.POSIXct(NA)))
      }
    }
    if (is.null(news_data) || nrow(news_data) == 0) return(NULL)
    if (!"symbol" %in% names(news_data)) return(NULL)
    news_data %>% filter(!is.na(symbol), symbol == sym)
  })

  # ── Deep Dive: SEC filings ────────────────────────────────────────────────
  dd_filings <- reactive({
    req(input$dd_ticker)
    sym <- input$dd_ticker
    if (is.null(sec_filings) || nrow(sec_filings) == 0) return(NULL)
    if (!"symbol" %in% names(sec_filings)) return(NULL)
    f <- sec_filings %>% filter(symbol == sym)
    if (nrow(f) == 0) NULL else f
  })

  output$dd_filings_meta <- renderUI({
    f <- dd_filings()
    if (is.null(f)) return(div("—"))
    div(glue("{nrow(f)} RECENT"))
  })

  output$dd_filings <- renderUI({
    f <- dd_filings()
    if (is.null(f))
      return(div(glue("No recent SEC filings found for {input$dd_ticker}."),
                 style="color:#666;padding:18px;font-family:IBM Plex Mono;font-size:11px;"))

    ins   <- suppressWarnings(as.numeric(f$insider_filings_90d[1]))
    mna   <- isTRUE(as.logical(f$merger_activity_1y[1]))
    evts  <- suppressWarnings(as.numeric(f$material_events_1y[1]))

    # Form 4 is an insider transaction report — the closest a free source gets
    # to "what has this company been buying". S-4 signals a merger; SC 13D/G a
    # large stake being built.
    flags <- tagList(
      div(class="si-cell",
        div(class="si-k", "Insider filings, 90d"),
        div(class="si-v", style="font-size:15px;", ifelse(is.na(ins), "—", ins))),
      div(class="si-cell",
        div(class="si-k", "M&A activity, 1y"),
        div(class="si-v", style=paste0("font-size:15px;color:", if (mna) "#00C853" else "#666", ";"),
            if (mna) "S-4 filed" else "none")),
      div(class="si-cell",
        div(class="si-k", "Material events, 1y"),
        div(class="si-v", style="font-size:15px;", ifelse(is.na(evts), "—", evts)))
    )

    form_label <- function(form, desc) {
      # EDGAR often echoes the form back as the description, sometimes prefixed
      # ("FORM 8-K"), which rendered as a redundant second copy of the code.
      norm <- gsub("^FORM\\s+", "", toupper(trimws(ifelse(is.na(desc), "", desc))))
      if (nzchar(norm) && norm != toupper(form)) return(desc)
      switch(as.character(form),
        "10-K"    = "Annual report",
        "10-Q"    = "Quarterly report",
        "8-K"     = "Material event disclosure",
        "4"       = "Insider transaction",
        "S-4"     = "Merger / acquisition registration",
        "SC 13D"  = "Activist stake above 5%",
        "SC 13G"  = "Passive stake above 5%",
        "DEF 14A" = "Proxy statement",
        "S-1"     = "Securities registration",
        "S-3"     = "Shelf registration",
        as.character(form))
    }

    rows <- lapply(seq_len(nrow(f)), function(i) {
      r <- f[i, ]
      form_col <- switch(as.character(r$form),
        "8-K" = "#FFD600", "S-4" = "#00C853", "10-K" = "#00B8D9", "10-Q" = "#00B8D9", "#FF6B00")
      div(style="display:flex;align-items:center;gap:10px;padding:7px 0;border-bottom:1px solid var(--border);font-family:var(--mono);font-size:11px;",
        div(style=paste0("min-width:56px;font-weight:700;color:", form_col, ";"), r$form),
        div(style="min-width:80px;color:var(--muted);", format(as.Date(r$filed), "%b %d, %Y")),
        div(style="flex:1;overflow:hidden;text-overflow:ellipsis;white-space:nowrap;",
            tags$a(href = r$url, target = "_blank",
                   style="color:var(--text2);text-decoration:none;",
                   form_label(r$form, r$description)))
      )
    })

    tagList(
      div(class="si-grid", style="grid-template-columns:repeat(3,1fr);", flags),
      div(style="margin-top:10px;", do.call(tagList, rows)),
      div(style="color:#555;font-size:10px;font-family:IBM Plex Mono;margin-top:8px;line-height:1.5;",
          "Source: SEC EDGAR. Form 4 reports insider transactions; S-4 accompanies a ",
          "merger; 8-K discloses a material event. Counts are filings, not dollar amounts.")
    )
  })

  # ── Deep Dive: LBO return sensitivity ─────────────────────────────────────
  output$dd_lbo <- renderUI({
    s <- sel(); req(nrow(s) > 0)
    l <- tryCatch(compute_lbo(s), error = function(e) NULL)
    if (is.null(l))
      return(div(paste0("No LBO view for ", input$dd_ticker, ": this needs positive EBITDA, ",
                        "and a business already carrying more debt than the structure assumes ",
                        "leaves no sponsor equity to return on."),
                 style="color:#666;padding:18px;font-family:IBM Plex Mono;font-size:11px;line-height:1.6;"))

    cell <- function(v) {
      if (is.na(v)) return(tags$td("n/a", style="color:#444;text-align:right;padding:5px 10px;"))
      col <- if (v >= 0.25) "#00C853" else if (v >= 0.15) "#8BC34A"
             else if (v >= 0)   "#FFD600" else "#FF3D00"
      tags$td(paste0(round(v * 100), "%"),
              style=paste0("color:", col, ";text-align:right;padding:5px 10px;font-weight:600;"))
    }

    tbl <- tags$table(
      style="width:100%;border-collapse:collapse;font-family:var(--mono);font-size:11px;",
      tags$thead(tags$tr(
        tags$th("Exit multiple", style="text-align:left;padding:5px 10px;color:#666;font-weight:400;"),
        lapply(l$growth, function(g)
          tags$th(paste0(round(g * 100), "% growth"),
                  style="text-align:right;padding:5px 10px;color:#666;font-weight:400;")))),
      tags$tbody(lapply(seq_along(l$exit_mults), function(i) {
        xm <- l$exit_mults[i]
        entry <- abs(xm - l$entry_mult) < 0.05
        tags$tr(
          tags$td(paste0(xm, "x", if (entry) "  (entry)" else ""),
                  style=paste0("padding:5px 10px;color:", if (entry) "var(--orange)" else "var(--text2)",
                               ";font-weight:", if (entry) "700" else "400", ";")),
          lapply(l$grid[[i]], cell))
      })))

    tagList(
      div(class="si-grid", style="grid-template-columns:repeat(3,1fr);margin-bottom:12px;",
        div(class="si-cell", div(class="si-k","Entry EV / EBITDA"),
            div(class="si-v", style="font-size:15px;", paste0(l$entry_mult, "x"))),
        div(class="si-cell", div(class="si-k","Entry debt"),
            div(class="si-v", style="font-size:15px;", fmt_mktcap(l$entry_debt))),
        div(class="si-cell", div(class="si-k","Sponsor equity"),
            div(class="si-v", style="font-size:15px;", fmt_mktcap(l$equity_in)))),
      div(style="overflow-x:auto;", tbl),
      div(style="color:#555;font-size:10px;font-family:IBM Plex Mono;margin-top:10px;line-height:1.6;",
          paste0("Five-year hold at ", LBO_LEVERAGE, "x entry leverage, ", round(LBO_RATE*100),
                 "% cost of debt, ", round(LBO_TAX*100), "% tax, and capex plus working capital at ",
                 round(LBO_REINVEST*100), "% of EBITDA swept against the debt. Cells are equity IRR. ",
                 "The grid exists because the answer is dominated by two guesses — what you pay ",
                 "and what you sell for — so a single IRR would be false precision.")),
      # Every other input here is a hardcoded constant, so market_cap and ebitda
      # are the only live-data inputs the model has -- and both are frozen. The
      # entry multiple, the debt, the sponsor cheque and every cell of the IRR
      # grid derive from them, which makes this the purest frozen surface in the
      # app: nothing on it is current.
      vendor_note_div(master_data, "MARKET CAP, EBITDA")
    )
  })

  # ── Deep Dive: generated research brief ───────────────────────────────────
  output$dd_pitch <- renderUI({
    s <- sel(); req(nrow(s) > 0)
    sym <- input$dd_ticker
    f  <- dd_filings()
    nn <- tryCatch({ d <- dd_news_rows(); if (is.null(d)) NA else nrow(d) }, error = function(e) NA)
    w  <- if (!is.null(wsb_data) && "ticker" %in% names(wsb_data))
            wsb_data %>% filter(ticker == sym) else NULL
    p  <- tryCatch(pitch_bullets(s, f, nn, w), error = function(e) NULL)
    if (is.null(p))
      return(div("Brief unavailable for this name.",
                 style="color:#666;padding:18px;font-family:IBM Plex Mono;font-size:11px;"))

    side <- function(title, items, colour) {
      if (length(items) == 0)
        items <- list("Nothing in the current data argues this side.")
      div(style="flex:1;min-width:260px;",
        div(style=paste0("font-family:var(--mono);font-size:10px;letter-spacing:1px;",
                         "text-transform:uppercase;color:", colour, ";margin-bottom:8px;"), title),
        tags$ul(style="margin:0;padding-left:16px;",
          lapply(items, function(x)
            tags$li(x, style="color:var(--text2);font-size:12px;line-height:1.65;margin-bottom:7px;"))))
    }

    tagList(
      div(style="font-size:13px;color:var(--text);line-height:1.6;margin-bottom:14px;",
        tags$strong(p$company), glue(" ({p$symbol}) — {tolower(p$sector)}. ",
          "What follows is assembled from the same filings, prices, vendor fundamentals and ",
          "sentiment shown on this page, and inherits their vintages. It is a summary of the ",
          "evidence, not advice, and it deliberately argues both directions.")),
      div(style="display:flex;gap:26px;flex-wrap:wrap;",
        side("What supports the name", p$supports, "#00C853"),
        side("What argues against it", p$against,  "#FF3D00")),
      div(style="color:#555;font-size:10px;font-family:IBM Plex Mono;margin-top:14px;line-height:1.6;",
          paste0("Generated from this page's data at render time — no forecast, no price target, ",
                 "and no position. Every figure above appears in the panels on this page; read ",
                 "the linked filings and stories before relying on any of it.")),
      # Prose is the hardest form for a reader to discount, and this panel puts
      # frozen numbers into sentences: the EV/EBITDA bullet compares a stale
      # multiple against a sector median taken over the same stale column, and
      # the SIGN of that comparison decides whether the bullet is filed under
      # "supports" or "argues against". Stale data picks the side of the
      # argument, so the vintage belongs here more than anywhere.
      vendor_note_div(master_data, "EV/EBITDA, AND THE DCF AND LBO FIGURES QUOTED ABOVE")
    )
  })

  # ── Live TV ───────────────────────────────────────────────────────────────
  # Resolved once per session: opening on a channel that happens to be off air
  # is the dead-player case this panel exists to avoid.
  tv_choice <- reactiveVal(tryCatch(tv_first_live(), error = function(e) TV_DEFAULT))
  lapply(names(TV_CHANNELS), function(n) {
    observeEvent(input[[paste0("tv_", make.names(n))]], { tv_choice(n) }, ignoreInit = TRUE)
  })

  output$tv_meta <- renderUI({
    ch <- tv_choice()
    div(toupper(ch %||% TV_DEFAULT))
  })

  observe({
    ch <- tv_choice() %||% TV_DEFAULT
    session$sendCustomMessage("tvActive", list(id = paste0("tv_", make.names(ch))))
  })

  output$tv_player <- renderUI({
    # Always mounts a channel. An empty "pick a channel" placeholder meant the
    # panel opened as a dead grey box on the landing tab.
    ch <- tv_choice() %||% TV_DEFAULT
    # Only refuse to mount when the channel is positively known to be off air.
    # Treating an unreachable YouTube as off air blanked every channel at once.
    if (identical(tryCatch(tv_live_state(ch), error = function(e) NA), FALSE))
      return(div(style=paste0("border:1px solid var(--border);background:#0D0D0D;",
                              "aspect-ratio:16/9;display:flex;align-items:center;",
                              "justify-content:center;color:#666;font-family:IBM Plex Mono;",
                              "font-size:11px;text-align:center;padding:20px;line-height:1.6;"),
                 paste0(ch, " is not streaming live right now. Pick another channel.")))
    tags$div(style="position:relative;width:100%;aspect-ratio:16/9;border:1px solid var(--border);background:#000;",
      tags$iframe(src = tv_embed_url(ch),
        style = "position:absolute;inset:0;width:100%;height:100%;border:0;",
        allow = "autoplay; encrypted-media; picture-in-picture",
        allowfullscreen = NA, referrerpolicy = "strict-origin-when-cross-origin"))
  })

  # ── Live wire: re-polls the RSS feeds on a timer ──────────────────────────
  # The nightly CSV cannot change during the day, so refreshing the panel from
  # it would redraw identical rows. This re-fetches the feeds instead. The
  # fetch itself is cached in global.R for LIVE_NEWS_TTL seconds and shared
  # across sessions, so many viewers polling still produce one request per TTL.
  live_news <- reactive({
    if (tab_is_visible()) invalidateLater(30000)
    tryCatch(get_live_news(), error = function(e) NULL)
  })

  output$live_news_meta <- renderUI({
    d <- live_news()
    if (is.null(d) || nrow(d) == 0) return(div("—"))
    div(glue("{nrow(d)} · {format(Sys.time(), '%H:%M:%S')}"))
  })

  output$live_news_feed <- renderUI({
    d <- live_news()
    if (is.null(d) || nrow(d) == 0)
      # This used to tell the reader the nightly panel below was unaffected --
      # true when written, false the day that panel's source went quiet, and
      # read by exactly the people already wondering whether the page was
      # stale. A fallback must not vouch for a second panel's currency; that
      # panel states its own age now, so point at it instead.
      return(div("Live feeds unreachable right now. The Market News Feed below carries its own date.",
                 style="color:#666;padding:18px;font-family:IBM Plex Mono;font-size:11px;line-height:1.6;"))

    ago <- function(ts) {
      if (is.na(ts)) return("")
      m <- as.numeric(difftime(Sys.time(), ts, units = "mins"))
      if (m < 1) "just now" else if (m < 60) paste0(round(m), "m ago")
      else if (m < 1440) paste0(round(m / 60), "h ago") else paste0(round(m / 1440), "d ago")
    }

    items <- lapply(seq_len(min(25, nrow(d))), function(i) {
      r <- d[i, ]
      div(class="wire-item",
        div(style="display:flex;justify-content:space-between;gap:10px;margin-bottom:3px;",
          span(toupper(r$source), style="color:var(--orange);font-size:9px;font-family:IBM Plex Mono;letter-spacing:1px;"),
          span(ago(r$ts), style="color:#555;font-size:9px;font-family:IBM Plex Mono;")),
        tags$a(href=r$url, target="_blank",
          div(r$title, style="color:#E8E8E8;font-size:11px;line-height:1.45;")))
    })
    div(do.call(tagList, items))
  })

  output$dd_news_count <- renderUI({
    d <- dd_news_rows()
    if (is.null(d) || nrow(d) == 0) return(div("—"))
    div(glue("{nrow(d)} {ifelse(nrow(d) == 1, 'STORY', 'STORIES')}"))
  })

  output$dd_news <- renderUI({
    d <- dd_news_rows()
    if (is.null(d) || nrow(d) == 0)
      return(div(glue("No recent stories found for {input$dd_ticker}."),
                 style="color:#666;padding:18px;font-family:IBM Plex Mono;font-size:11px;line-height:1.5;"))

    items <- lapply(seq_len(min(12, nrow(d))), function(i) {
      r      <- d[i, ]
      title  <- replace_na(r$title, "Untitled")
      url    <- if ("url" %in% names(r)) replace_na(r$url, "#") else "#"
      src    <- if ("source" %in% names(r)) replace_na(r$source, "") else ""
      sent   <- if ("sentiment" %in% names(r)) replace_na(r$sentiment, "") else ""
      score  <- if ("sentiment_score" %in% names(r)) suppressWarnings(as.numeric(r$sentiment_score)) else NA
      when   <- if ("publishedDate" %in% names(r) && !is.na(r$publishedDate))
                  format(as.POSIXct(r$publishedDate), "%b %d") else ""

      col <- if (!is.na(score)) {
        if (score >= 0.15) "#00C853" else if (score <= -0.15) "#FF3D00" else "#FFD600"
      } else "#666666"

      div(style=paste0("border-left:2px solid ", col, ";padding:8px 12px;margin-bottom:6px;background:#0D0D0D;"),
        div(style="display:flex;justify-content:space-between;margin-bottom:4px;",
          span(src, style="color:#666;font-size:9px;font-family:IBM Plex Mono;text-transform:uppercase;letter-spacing:1px;"),
          span(paste(when, if (nzchar(sent)) paste0("· ", sent) else ""),
               style=paste0("color:", col, ";font-size:9px;font-family:IBM Plex Mono;"))
        ),
        tags$a(href=url, target="_blank",
          div(title, style="color:#E8E8E8;font-size:11px;line-height:1.4;"))
      )
    })
    div(do.call(tagList, items))
  })

  # ── Deep Dive: crowd sentiment ────────────────────────────────────────────
  output$dd_sentiment <- renderUI({
    req(input$dd_ticker)
    sym <- input$dd_ticker

    st  <- if (!is.null(stwits_data) && "symbol" %in% names(stwits_data))
             stwits_data %>% filter(symbol == sym) else NULL
    wsb <- if (!is.null(wsb_data) && "ticker" %in% names(wsb_data))
             wsb_data %>% filter(ticker == sym) else NULL

    cell <- function(k, v, colour = "#E8E8E8") div(class="si-cell",
      div(class="si-k", k),
      div(class="si-v", style=paste0("color:", colour, ";font-size:15px;"), v))

    has_st  <- !is.null(st)  && nrow(st)  > 0
    has_wsb <- !is.null(wsb) && nrow(wsb) > 0

    if (!has_st && !has_wsb)
      return(div(glue("{sym} is not currently trending on StockTwits or r/wallstreetbets. ",
                      "Those feeds cover the ~50 most-discussed tickers, so absence is ",
                      "the normal state for most stocks."),
                 style="color:#666;padding:18px;font-family:IBM Plex Mono;font-size:11px;line-height:1.5;"))

    # stocktwits_trending stores raw bullish/bearish counts, not a ratio; the
    # ratio only exists in sentiment_history, which this panel does not read.
    num  <- function(x) suppressWarnings(as.numeric(x))
    bull <- NA_real_
    if (has_st) {
      b <- num(st$bullish[1]); r <- num(st$bearish[1])
      if (!is.na(b) && !is.na(r) && (b + r) > 0) bull <- b / (b + r)
    }
    tiles <- tagList(
      if (has_st) cell("StockTwits watchers",
                       formatC(num(st$watchlist_count[1]), format="d", big.mark=",")) else NULL,
      if (has_st && !is.na(bull)) cell("Bullish share", sprintf("%.0f%%", bull * 100),
                                       if (bull >= 0.6) "#00C853" else if (bull <= 0.4) "#FF3D00" else "#FFD600") else NULL,
      if (has_wsb) cell("WSB mentions", formatC(num(wsb$mentions[1]), format="d", big.mark=",")) else NULL,
      if (has_wsb) cell("WSB rank", paste0("#", wsb$rank[1])) else NULL
    )

    tagList(
      div(class="si-grid", tiles),
      div(style="color:#555;font-size:10px;font-family:IBM Plex Mono;line-height:1.5;margin-top:4px;",
          "Retail chatter, shown for context. It carries no weight in the score — ",
          "see Methodology.")
    )
  })

  # Panes are toggled by a CSS class rather than Shiny's own tab widgets, so
  # Shiny never learns a pane became visible and keeps its outputs suspended.
  outputOptions(output, "dd_header", suspendWhenHidden = FALSE)
  outputOptions(output, "dd_v_master", suspendWhenHidden = FALSE)
  outputOptions(output, "dd_v_fund", suspendWhenHidden = FALSE)
  outputOptions(output, "dd_v_mom", suspendWhenHidden = FALSE)
  outputOptions(output, "dd_v_squeeze", suspendWhenHidden = FALSE)
  outputOptions(output, "dd_chart_title", suspendWhenHidden = FALSE)
  outputOptions(output, "dd_price", suspendWhenHidden = FALSE)
  outputOptions(output, "dd_volume", suspendWhenHidden = FALSE)
  outputOptions(output, "dd_macd", suspendWhenHidden = FALSE)
  outputOptions(output, "dd_rsi", suspendWhenHidden = FALSE)
  outputOptions(output, "dd_metrics", suspendWhenHidden = FALSE)
  outputOptions(output, "dd_short", suspendWhenHidden = FALSE)
  outputOptions(output, "dd_radar", suspendWhenHidden = FALSE)
  outputOptions(output, "dd_dcf", suspendWhenHidden = FALSE)
  outputOptions(output, "dd_comps", suspendWhenHidden = FALSE)
  outputOptions(output, "dd_news_count", suspendWhenHidden = FALSE)
  outputOptions(output, "dd_news", suspendWhenHidden = FALSE)
  outputOptions(output, "dd_sentiment", suspendWhenHidden = FALSE)
  outputOptions(output, "dd_filings", suspendWhenHidden = FALSE)
  outputOptions(output, "tv_player", suspendWhenHidden = FALSE)
  # The custom CSS panes never tell Shiny an output became visible, so without
  # this the live wire stays suspended and renders nothing.
  outputOptions(output, "live_news_feed", suspendWhenHidden = FALSE)
  outputOptions(output, "live_news_meta", suspendWhenHidden = FALSE)
  outputOptions(output, "tv_meta", suspendWhenHidden = FALSE)
  outputOptions(output, "dd_lbo", suspendWhenHidden = FALSE)
  outputOptions(output, "dd_pitch", suspendWhenHidden = FALSE)
  outputOptions(output, "dd_filings_meta", suspendWhenHidden = FALSE)

  # CPI arrives as an index level near 300, which tells a reader nothing on its
  # own. Year-over-year change is the number people mean by "inflation".
  cpi_yoy_data <- reactive({
    if (is.null(macro_data)) return(NULL)
    d <- macro_data %>%
      filter(series == "CPI", !is.na(price)) %>%
      arrange(date)
    if (nrow(d) < 13) return(NULL)
    d %>% mutate(yoy = (price / dplyr::lag(price, 12) - 1) * 100) %>%
      filter(!is.na(yoy))
  })

  output$cpi_latest <- renderUI({
    d <- cpi_yoy_data()
    if (is.null(d) || nrow(d) == 0) return(div("—"))
    last <- tail(d, 1)
    div(glue("{sprintf('%+.1f%%', last$yoy)} · {format(last$date, '%b %Y')}"))
  })

  output$cpi_yoy <- renderPlotly({
    d <- cpi_yoy_data()
    if (is.null(d) || nrow(d) == 0) return(no_data())
    plot_ly(d, x = ~date, y = ~yoy, type = "scatter", mode = "lines",
            line = list(color = "#00B8D9", width = 2),
            fill = "tozeroy", fillcolor = "rgba(0,184,217,0.08)") %>%
      # 2% is the Fed's stated target; the chart is far easier to read against it
      add_lines(x = ~date, y = ~rep(2, nrow(d)), name = "2% target",
                line = list(color = "#FFD600", width = 1, dash = "dot"),
                showlegend = FALSE) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "YoY (%)")) %>% dk()
  })

  output$unrate_latest <- renderUI({
    if (is.null(macro_data)) return(div("—"))
    d <- macro_data %>% filter(series == "Unemployment", !is.na(price)) %>% arrange(date)
    if (nrow(d) == 0) return(div("—"))
    last <- tail(d, 1)
    div(glue("{sprintf('%.1f%%', last$price)} · {format(last$date, '%b %Y')}"))
  })

  output$unemployment <- renderPlotly({ make_macro_plot("Unemployment", "#64DD17") })

  # ── News & Events ──────────────────────────────────────────────────────────
  # This panel is a nightly SNAPSHOT, and it sits directly beneath LIVE WIRE,
  # which stamps every item "3m ago". It used to render source, headline,
  # summary and category and no date at all, so when the snapshot stopped
  # advancing -- Alpha Vantage moved NEWS_SENTIMENT behind a paywall on
  # 2026-10-06 and market_news.csv has not moved since -- the page served
  # month-old headlines with nothing to date them, immediately under a column
  # of timestamps reading "3m ago". Nothing on the page was false; the
  # arrangement did the lying.
  #
  # Age is computed at render rather than at load, so a session left open does
  # not keep reporting the age it had when the tab was first drawn.
  NEWS_STALE_DAYS <- 3
  news_snapshot_age <- function(d = news_data, today = Sys.Date()) {
    if (is.null(d) || !nrow(d) || !("publishedDate" %in% names(d)))
      return(NA_real_)
    # Format stated, not guessed: as.Date() RAISES on an unparseable string
    # (see the note at the rank-movement helper below), so a single junk cell
    # would take the whole News tab down rather than reading as "unknown".
    pd <- suppressWarnings(as.Date(substr(as.character(d$publishedDate), 1, 10),
                                   format = "%Y-%m-%d"))
    if (!any(!is.na(pd))) return(NA_real_)
    as.numeric(today - max(pd, na.rm = TRUE))
  }

  output$news_count <- renderUI({
    if (is.null(news_data)) return(div("—"))
    age <- news_snapshot_age()
    # An unreadable date is reported as unknown, not quietly treated as fresh.
    if (is.na(age))
      return(div(glue("{nrow(news_data)} STORIES · DATE UNKNOWN"),
                 style = "color:#FFD600;"))
    if (age >= NEWS_STALE_DAYS)
      return(div(glue("{nrow(news_data)} STORIES · {round(age)} DAYS OLD"),
                 style = "color:#FF3D00;"))
    div(glue("{nrow(news_data)} STORIES · THROUGH {toupper(format(Sys.Date() - age, '%b %d'))}"))
  })

  output$news_feed <- renderUI({
    if (is.null(news_data) || nrow(news_data)==0) return(div("No news data available.", style="color:#666;padding:20px;font-family:IBM Plex Mono;"))
    # Said once at the top of the list, in words, because a reader who scrolls
    # past the header still needs to know what they are looking at.
    snap_age <- news_snapshot_age()
    banner <- if (is.na(snap_age)) {
      div("These stories carry no readable date. Treat them as undated.",
          style="border-left:3px solid #FFD600;background:rgba(255,214,0,0.06);color:#FFD600;padding:10px 14px;margin-bottom:8px;font-family:IBM Plex Mono;font-size:10px;line-height:1.5;")
    } else if (snap_age >= NEWS_STALE_DAYS) {
      div(HTML(sprintf(paste("This snapshot stopped updating <b>%s</b> and is <b>%d days old</b>.",
                             "Its source stopped answering; these are not today's",
                             "headlines. LIVE WIRE above is current."),
                       format(Sys.Date() - snap_age, "%b %d, %Y"), round(snap_age))),
          style="border-left:3px solid #FF3D00;background:rgba(255,61,0,0.07);color:#FF8A65;padding:10px 14px;margin-bottom:8px;font-family:IBM Plex Mono;font-size:10px;line-height:1.5;")
    } else NULL
    # Determine which columns exist
    has_date     <- "publishedDate" %in% names(news_data)
    has_source   <- "source"   %in% names(news_data)
    has_headline <- "headline" %in% names(news_data)
    has_title    <- "title"    %in% names(news_data)
    has_link     <- "link"     %in% names(news_data)
    has_url      <- "url"      %in% names(news_data)
    has_summary  <- "summary"  %in% names(news_data)
    has_category <- "category" %in% names(news_data)

    items <- lapply(1:min(50, nrow(news_data)), function(i) {
      row <- news_data[i,]
      src      <- if(has_source)   replace_na(row$source,"")   else ""
      headline <- if(has_headline) replace_na(row$headline,"") else if(has_title) replace_na(row$title,"Untitled") else "Untitled"
      url      <- if(has_link)     replace_na(row$link,"#")    else if(has_url) replace_na(row$url,"#") else "#"
      summary  <- if(has_summary)  replace_na(row$summary,"")  else ""
      category <- if(has_category) replace_na(row$category,"") else ""
      # Every item dates itself. The year is included because this feed can sit
      # frozen across a month boundary, and "Oct 06" beside a live "3m ago"
      # column still reads as this year's October to someone skimming.
      when     <- if (has_date) {
        dt <- suppressWarnings(as.Date(substr(as.character(row$publishedDate), 1, 10),
                                       format = "%Y-%m-%d"))
        if (is.na(dt)) "UNDATED" else toupper(format(dt, "%b %d %Y"))
      } else "UNDATED"

      src_color <- switch(src,
        "CNBC Markets"="#E00000","CNBC Finance"="#E00000",
        "Reuters"="#FF8C00","WSJ Markets"="#0080FF",
        "MarketWatch"="#00AA44","Reddit /r/stocks"="#FF4500",
        "Reddit /r/investing"="#FF4500","Reddit WSB"="#FF4500","StockTwits"="#00B8D9",
        "BBC Business"="#BB1919","Financial Times"="#FFA500",
        "#FF6B00"
      )
      # Mark stories about stocks in the tracked universe, the same way the
      # earnings calendar already does. Without it a headline about a name you
      # follow is indistinguishable from one about a company you do not.
      sym      <- if ("symbol" %in% names(row)) replace_na(row$symbol, "") else ""
      our_syms <- if (!is.null(master_data)) master_data$symbol else character(0)
      in_univ  <- nzchar(sym) && sym %in% our_syms

      div(style=paste0("border-left:3px solid ", if (in_univ) "#FF6B00" else "#1A1A1A",
                       ";padding:10px 14px;margin-bottom:6px;background:",
                       if (in_univ) "rgba(255,107,0,0.04)" else "#0D0D0D", ";"),
        div(style="display:flex;justify-content:space-between;margin-bottom:5px;",
          span(src, style=paste0("color:",src_color,";font-size:9px;font-weight:700;font-family:IBM Plex Mono;text-transform:uppercase;letter-spacing:1px;")),
          div(style="display:flex;gap:8px;align-items:center;",
            if (in_univ) span(sym, style="color:#FF6B00;font-size:9px;font-weight:700;font-family:IBM Plex Mono;border:1px solid #FF6B00;padding:1px 5px;") else NULL,
            span(category, style="color:#333;font-size:9px;font-family:IBM Plex Mono;"),
            span(when, style="color:#777;font-size:9px;font-family:IBM Plex Mono;letter-spacing:0.5px;")
          )
        ),
        tags$a(href=url, target="_blank",
          div(headline, style="color:#E8E8E8;font-size:11px;font-weight:600;line-height:1.4;margin-bottom:3px;")
        ),
        div(summary, style="color:#555;font-size:10px;font-family:IBM Plex Mono;line-height:1.4;")
      )
    })
    div(banner, do.call(tagList, items))
  })

  # One source for the feed and its header, so the label cannot describe a
  # horizon the list does not have.
  EARNINGS_SHOWN <- 40L
  earnings_upcoming <- reactive({
    if (is.null(earnings_data) || nrow(earnings_data) == 0) return(NULL)
    earnings_data %>%
      filter(!is.na(date), date >= Sys.Date()) %>%
      arrange(date) %>% head(EARNINGS_SHOWN)
  })

  output$earnings_horizon <- renderUI({
    u <- earnings_upcoming()
    if (is.null(u) || nrow(u) == 0) return(HTML("NO UPCOMING EVENTS"))
    HTML(sprintf("NEXT %d EVENTS &nbsp;\u00b7&nbsp; THROUGH %s",
                 nrow(u), toupper(format(max(u$date), "%b %d"))))
  })

  output$earnings_feed <- renderUI({
    if (is.null(earnings_data) || nrow(earnings_data)==0)
      return(div("No earnings data. Run pipeline.",
                 style="color:#666;padding:20px;font-family:IBM Plex Mono;font-size:11px;"))
    upcoming <- earnings_upcoming()
    if (is.null(upcoming) || nrow(upcoming)==0)
      return(div("No upcoming earnings scheduled.",
                 style="color:#666;padding:20px;font-family:IBM Plex Mono;"))
    # Flag stocks in our universe
    our_syms <- if (!is.null(master_data)) master_data$symbol else character(0)
    items <- lapply(1:nrow(upcoming), function(i) {
      row <- upcoming[i,]
      in_universe <- row$symbol %in% our_syms
      sym_style <- if (in_universe) "color:#FF6B00;font-weight:700;" else "color:#FF8C00;font-weight:600;"
      bg_style  <- if (in_universe) "background:rgba(255,107,0,0.05);" else ""
      eps_est   <- if (!is.na(row$epsEstimated)) paste0("Est $", round(row$epsEstimated, 2)) else ""
      rev_est   <- if ("revenueEstimated" %in% names(row) && !is.na(row$revenueEstimated))
                     paste0(" · Rev ", fmt_mktcap(row$revenueEstimated)) else ""
      # An all-NA column round-trips through CSV as logical, and replace_na
      # cannot put a character into a logical vector. Coerce before defaulting.
      time_str  <- replace_na(as.character(row$time), "")
      time_icon <- switch(time_str,
        "bmo" = "Pre-Market",
        "amc" = "After-Close",
        time_str
      )
      # Only names in the universe open a Deep Dive; anything else has no page
      # to show, so it must not look clickable.
      div(class = if (in_universe) "earn-item earn-clickable" else "earn-item",
          style = bg_style,
          onclick = if (in_universe) sprintf("openDeepDive('%s')", row$symbol) else NULL,
          title = if (in_universe) paste("Open", row$symbol, "in Deep Dive") else NULL,
        div(class="earn-date", format(row$date, "%b %d")),
        div(style=paste0(sym_style, "min-width:55px;font-family:var(--mono);font-size:11px;"), row$symbol),
        div(class="earn-time", time_icon),
        div(class="earn-eps", paste0(eps_est, rev_est))
      )
    })
    do.call(tagList, items)
  })

  # ── WSB Trending Feed ──────────────────────────────────────────────────
  output$wsb_count <- renderUI({
    if (!is.null(wsb_data) && nrow(wsb_data) > 0) {
      div(glue("TOP {nrow(wsb_data)} · r/WALLSTREETBETS"))
    } else {
      div("—")
    }
  })

  output$wsb_feed <- renderUI({
    if (is.null(wsb_data) || nrow(wsb_data) == 0) {
      return(div("No WSB data available. Pipeline will fetch on next run.",
                 style="color:#666;padding:20px;font-family:IBM Plex Mono;font-size:11px;"))
    }

    # Header row
    header <- div(class="wsb-item", style="border-bottom:2px solid #2A2A2A;",
      div(class="wsb-rank", "#"),
      div(class="wsb-sym", "TICKER"),
      div(class="wsb-name", "COMPANY"),
      div(class="wsb-mentions", "MENTIONS"),
      div(class="wsb-upvotes", "UPVOTES"),
      div(class="wsb-momentum", "TREND")
    )

    items <- lapply(1:min(30, nrow(wsb_data)), function(i) {
      row <- wsb_data[i,]
      rank_val    <- row$rank
      sym         <- row$ticker
      name_val    <- replace_na(row$name, "")
      mentions    <- row$mentions
      upvotes     <- row$upvotes
      momentum    <- if ("momentum" %in% names(row)) replace_na(row$momentum, "Steady") else "Steady"
      rank_chg    <- if ("rank_chg" %in% names(row)) replace_na(row$rank_chg, 0) else 0

      mom_cls <- switch(momentum,
        "Surging" = "wsb-surge",
        "Rising"  = "wsb-rise",
        "Falling" = "wsb-fall",
        "Fading"  = "wsb-fade",
        "wsb-steady"
      )

      rank_arrow <- if (rank_chg > 0) paste0("▲", rank_chg) else
                    if (rank_chg < 0) paste0("▼", abs(rank_chg)) else "—"

      div(class="wsb-item",
        div(class="wsb-rank", rank_val),
        div(class="wsb-sym", sym),
        div(class="wsb-name", name_val),
        div(class="wsb-mentions", formatC(mentions, format="d", big.mark=",")),
        div(class="wsb-upvotes", paste0("▲ ", formatC(upvotes, format="d", big.mark=","))),
        div(class=paste("wsb-momentum", mom_cls), paste0(rank_arrow, " ", momentum))
      )
    })

    div(header, do.call(tagList, items))
  })

  # ── StockTwits Trending Feed ──────────────────────────────────────────────
  output$stwits_count <- renderUI({
    if (!is.null(stwits_data) && nrow(stwits_data) > 0) {
      div(glue("TOP {nrow(stwits_data)} · SOCIAL"))
    } else {
      div("—")
    }
  })

  output$stwits_feed <- renderUI({
    if (is.null(stwits_data) || nrow(stwits_data) == 0) {
      return(div("No StockTwits data. Pipeline will fetch on next run.",
                 style="color:#666;padding:20px;font-family:IBM Plex Mono;font-size:11px;"))
    }

    header <- div(class="st-item", style="border-bottom:2px solid #2A2A2A;",
      div(class="st-rank", "#"),
      div(class="st-sym", "TICKER"),
      div(class="st-name", "NAME"),
      div(class="st-watch", "WATCHERS"),
      div(class="st-sent", "SENTIMENT")
    )

    items <- lapply(1:min(30, nrow(stwits_data)), function(i) {
      row <- stwits_data[i,]
      sym   <- row$symbol
      name  <- replace_na(row$title, "")
      watch <- if ("watchlist_count" %in% names(row) && !is.na(row$watchlist_count))
                 formatC(row$watchlist_count, format = "d", big.mark = ",") else "—"
      sent  <- if ("sentiment_label" %in% names(row)) replace_na(row$sentiment_label, "Neutral") else "Neutral"
      bull  <- if ("bullish" %in% names(row)) replace_na(row$bullish, 0) else 0
      bear  <- if ("bearish" %in% names(row)) replace_na(row$bearish, 0) else 0

      sent_cls <- if (grepl("Bull", sent)) "st-bull" else if (grepl("Bear", sent)) "st-bear" else "st-neut"
      sent_icon <- if (grepl("Very Bull", sent)) paste0("▲▲ ", sent) else
                   if (grepl("Bull", sent)) paste0("▲ ", sent) else
                   if (grepl("Very Bear", sent)) paste0("▼▼ ", sent) else
                   if (grepl("Bear", sent)) paste0("▼ ", sent) else sent

      div(class="st-item",
        div(class="st-rank", i),
        div(class="st-sym", sym),
        div(class="st-name", name),
        div(class="st-watch", watch),
        div(class=paste("st-sent", sent_cls), sent_icon)
      )
    })

    div(header, do.call(tagList, items))
  })

  # ── Methodology & Validation ──────────────────────────────────────────────
  output$about_meta <- renderUI({
    n <- if (!is.null(master_data)) nrow(master_data) else 0
    div(glue("{n} STOCKS · UPDATED {meta$last_updated}"))
  })

  output$about_body <- renderUI({
    pct <- function(x, d = 1) if (is.na(x)) "n/a" else sprintf("%+.*f%%", d, x * 100)

    # The two momentum verdicts, carried in names nothing else writes.
    #
    # The reversal section 400 lines below closes with a sentence about BOTH
    # legs and was gated only on the reversal table, so it asserted momentum
    # was rejected a few hundred pixels under the callout saying it cleared the
    # bar. That was not hypothetical: over the last 40 shipped headline books
    # the momentum channel was affirmative on 16 of them while the reversal
    # column was all-FALSE, so the contradiction rendered on 40% of them.
    #
    # Declared here, before the branch, because the validation-pending arm
    # never reaches the assignments below and FALSE is the arm that claims
    # less. `any_sig` could not carry this: the reversal section reassigns that
    # name for its own table.
    mom_ic_sig   <- FALSE
    mom_comp_sig <- FALSE

    # ── Validation block, driven by the live backtest output ────────────────
    validation <- if (is.null(bt_headline) || nrow(bt_headline) == 0) {
      div(class="callout",
        div(class="ct","Validation pending"),
        # 126 + 63 + 1, the guard in R/05_backtest.R. It said 85, which was
        # never the requirement for the windows this test actually uses.
        tags$p("The walk-forward backtest has not produced results yet. It needs at least ",
               "190 trading days of alpha history."))
    } else {
      h <- bt_headline[1, ]

      # The statistic the verdict is taken on.
      #
      # ic_t_stat divides by sqrt(rebalances) as if each were an independent
      # draw, but a HOLD_DAYS forward window rebalanced every REBAL_DAYS shares
      # two thirds of its days with the next, so 28 rebalances carry about 9 or
      # 10 effective observations. The backtest now publishes the overlap
      # correction next to the raw figure (ic_t_stat_nw, ic_nw_vif) the way the
      # equity path has always published nw_vif_vs_univ next to its own t. The
      # verdict below branches at a hard |t| > 2, so taking it on the inflated
      # number meant the strongest sentence this page can print rested on the
      # weakest version of the test: on the 2026-11-17 book the raw t was 2.59
      # and the corrected 1.78, and the page asserted the result "clears the
      # conventional |t| > 2 bar".
      #
      # Fallback: a book written before those columns existed has neither, so
      # the raw figure is used and said to be uncorrected rather than passed off
      # as corrected. Both arms are exercised by test-overlap-correction.R --
      # an untested fallback is how a page ends up reporting a number nobody
      # computed.
      num_or_na <- function(x) {
        v <- suppressWarnings(as.numeric(x))
        if (length(v) != 1L || !is.finite(v)) NA_real_ else v
      }
      ic_t_nw   <- if ("ic_t_stat_nw" %in% names(h)) num_or_na(h$ic_t_stat_nw) else NA_real_
      ic_vif    <- if ("ic_nw_vif"    %in% names(h)) num_or_na(h$ic_nw_vif)    else NA_real_
      # The measurement behind that divisor. When the series reports a ratio
      # below 1 the divisor is floored to exactly 1, so the "correction"
      # divides by sqrt(1) and changes nothing -- and the sentence below must
      # not describe that as a correction, nor report an effective sample size
      # of n/1 = n as though overlap had been accounted for.
      ic_vif_meas <- if ("ic_nw_vif_measured" %in% names(h))
                       num_or_na(h$ic_nw_vif_measured) else NA_real_
      ic_floored  <- !is.na(ic_vif_meas) && ic_vif_meas < 1
      ic_corr   <- !is.na(ic_t_nw)
      ic_t_used <- if (ic_corr) ic_t_nw else num_or_na(h$ic_t_stat)
      # The bar, written ONCE and read everywhere. Two copies of `> 2` in this
      # file is how the closing paragraph came to assert a rejection that the
      # callout above it contradicted.
      mom_ic_sig <- !is.na(ic_t_used) && abs(ic_t_used) >= 2
      # One sentence, rendered on BOTH sides of the verdict. A caveat that
      # appears only when the answer is unflattering is not a caveat.
      # Overlap depth, as published by the backtest: a forward window overlaps
      # this many of the windows that follow it.
      ic_lag <- if ("ic_overlap_lag" %in% names(h)) num_or_na(h$ic_overlap_lag) else NA_real_
      # The effective sample size comes from the VARIANCE INFLATION, not from
      # the lag. n / VIF is an identity, not an analogy: Newey-West gives
      # var(mean) = (sd^2 / n) * VIF, so an iid sample of n / VIF carries the
      # same variance and the corrected t IS the iid t at that size. Measured
      # on the IC series shipped 2026-12-02 -- n = 28, VIF = 1.6178,
      # t_iid = 1.4416 -- the iid t at n / VIF = 17.31 is 1.1334, equal to the
      # published t_nw. (An earlier version of this comment carried
      # 1.6997 / 0.9432 / 16.47 / 0.7235 from a book that had already rolled;
      # these are measurements from a dated book, not invariants.)
      #
      # This sentence used round(rebalances / (ic_lag + 1)) = 9. That is a
      # different and cruder quantity: it assumes every overlapping window is
      # perfectly correlated, which makes it a floor on the effective size
      # rather than an estimate of it. Printed in the same breath as the
      # measured 1.70x inflation it contradicted that figure by 1.77x -- one
      # sentence asserting 9 independent observations and a correction that
      # implies 16.
      # One line, and the condition the positive way round: a leading `else` on
      # its own line is a parse error wherever this block is lifted out and
      # evaluated, which the suite does in three places.
      # WHICH QUANTITY these figures are on, stated on both sides of the
      # verdict for the same reason overlap_note is: a reader cannot tell a
      # beta-hedged return from a raw excess return by looking at it, and until
      # 2026-12-04 this page called the second one the first.
      #
      # The walk-forward scored its formation window on raw excess vs SPY while
      # the live model ranked on the beta-adjusted residual, because all three
      # callers dropped the two columns the adjustment needed and the test for
      # them could not fail. The page meanwhile reported the outcome as
      # "risk-adjusted excess return". Both legs are now on the residual, and
      # the unhedged figure is published beside it rather than in place of it.
      q1_ex <- num_or_na(if ("q1_ann_excess" %in% names(h)) h$q1_ann_excess else NA)
      q5_ex <- num_or_na(if ("q5_ann_excess" %in% names(h)) h$q5_ann_excess else NA)
      # Read from the BOOK, not asserted in prose.
      #
      # Every backtest call in the nightly is wrapped in a tryCatch that only
      # message()s, and the copy step ships data/ regardless, so a backtest
      # that refuses to run leaves YESTERDAY's CSVs in place and the job stays
      # green. A page that states the basis in prose would then describe a
      # pre-fix raw-excess book as risk-adjusted -- the same falsehood this fix
      # removes, reintroduced by a stale file. So the sentence is chosen by the
      # column the producer wrote, and a book without it says so.
      fb <- if ("forward_basis" %in% names(h))
              as.character(h$forward_basis)[1] else NA_character_
      on_resid <- identical(fb, "beta_adjusted_residual")
      basis_note <- if (!on_resid) tags$p(
        tags$strong("What is being measured. "),
        "This book does not record its basis",
        if (is.na(fb)) "" else sprintf(" (it reports %s)", fb),
        ", which means it predates 2026-12-04 and its figures are ",
        tags$strong("raw excess return over SPY"),
        ", not the beta-adjusted residual the live score ranks on. A backtest ",
        "failure is non-fatal in the nightly and the previous book is shipped ",
        "unchanged, so this is what a skipped validation looks like. Treat the ",
        "numbers above as measuring a quantity the screener does not rank on.")
      else tags$p(
        tags$strong("What is being measured. "),
        "Both legs are on the ", tags$strong("beta-adjusted residual"),
        sprintf(" \u2014 the return left after removing beta \u00d7 SPY, with beta fitted inside the %d-day formation window and then held fixed across the forward window, so nothing from the future enters it. ",
                if (is.finite(num_or_na(h$formation_days))) as.integer(h$formation_days) else 126L),
        "That is the quantity the live score ranks on, which is the point: a ",
        "backtest on raw excess rewards a name for carrying market risk while ",
        "the market rises, and would be validating a metric this screener does ",
        "not use.",
        if (is.finite(q1_ex) && is.finite(q5_ex))
          sprintf(" Unhedged against SPY the same two buckets return %+.1f%% and %+.1f%% a year; those are what a holder earned without the hedge, and they are reported here rather than in place of the figures above.",
                  100 * q1_ex, 100 * q5_ex)
        else NULL)
      ic_neff <- if (ic_floored || is.na(ic_vif) || ic_vif <= 0) NA_real_ else h$rebalances / ic_vif
      overlap_note <- if (ic_corr && ic_floored)
        # The floor bound, so there is no effective-sample reduction and no
        # deflation to describe. Saying the rebalances are "worth roughly
        # fewer" observations would assert a discount the arithmetic did not
        # apply, and n / 1 = n would print "worth 28, not 28".
        tags$p(tags$strong("Overlapping windows. "),
               sprintf("Each %d-day forward window overlaps the next%s. The overlap estimator measures a variance ratio of %.2fx on this series -- below 1, so it finds no inflation to correct for and the %d rebalances are not discounted. The t-statistic is %.2f either way; the correction is reported because it was computed, not because it changed anything.",
                       h$hold_days,
                       if (is.na(ic_lag)) "" else sprintf(" %d of them", as.integer(ic_lag)),
                       ic_vif_meas, h$rebalances, num_or_na(h$ic_t_stat)))
      else if (ic_corr)
        tags$p(tags$strong("Overlapping windows. "),
               sprintf("Each %d-day forward window overlaps the next%s, so the %d rebalances are worth roughly %s independent observations, not %d. The uncorrected t-statistic is %.2f; %s, and that corrected figure is the one this verdict uses.",
                       h$hold_days,
                       if (is.na(ic_lag)) "" else sprintf(" %d of them", as.integer(ic_lag)),
                       h$rebalances,
                       if (is.na(ic_neff)) "fewer" else format(round(ic_neff)),
                       h$rebalances, num_or_na(h$ic_t_stat),
                       # The multiplier only appears when there IS one. Written
                       # as a bare %.2fx it printed "a NAx variance inflation"
                       # the moment the VIF was missing while the corrected
                       # t-statistic was present -- a shape the pipeline does
                       # not currently produce, since overlap_t returns NA for
                       # both together, but one a partial or hand-edited book
                       # can, and a sentence that can print NA to the page is
                       # the defect this whole block exists to remove.
                       if (ic_floored)
                         sprintf(paste0("the overlap-corrected figure is the same number, ",
                                        "because this series measures a variance RATIO of ",
                                        "%.2fx -- below 1, so no deflation was applied and ",
                                        "the correction leaves the statistic untouched"),
                                 ic_vif_meas)
                       else if (is.na(ic_vif))
                         "the Newey-West figure corrects for that overlap"
                       else
                         sprintf(paste0("the Newey-West figure divides it by the square ",
                                        "root of a %.2fx variance inflation"), ic_vif)))
      else
        tags$p(tags$strong("Overlapping windows, not corrected here. "),
               sprintf("The %.2f figure divides by the square root of %d rebalances as though each were independent, but the forward windows overlap, so it is an upper bound on the true significance. This book predates the published correction.",
                       num_or_na(h$ic_t_stat), h$rebalances))

      stats <- div(class="statrow",
        div(class="statcell", div(class="k","Q1 ann. alpha"),
            div(class="v", pct(h$q1_ann_alpha, 1)),
            div(class="s","top-scored quintile")),
        div(class="statcell", div(class="k","Q1 − Q5 spread"),
            div(class="v", pct(h$spread_ann, 1)),
            div(class="s","annualised")),
        div(class="statcell", div(class="k","Mean rank IC"),
            div(class="v", sprintf("%+.3f", h$mean_rank_ic)),
            # Both figures, with the corrected one labelled, so the tile cannot
            # imply a significance the verdict below does not take.
            div(class="s", if (ic_corr)
                  sprintf("t = %.2f (%.2f uncorrected)", ic_t_nw, num_or_na(h$ic_t_stat))
                else sprintf("t = %.2f, overlap uncorrected", num_or_na(h$ic_t_stat)))),
        div(class="statcell", div(class="k","Rebalances"),
            div(class="v", h$rebalances),
            div(class="s", sprintf("%dd hold", h$hold_days)))
      )

      tbl <- if (!is.null(bt_summary) && nrow(bt_summary) > 0) {
        rows <- lapply(seq_len(nrow(bt_summary)), function(i) {
          r <- bt_summary[i, ]
          tags$tr(
            tags$td(r$bucket_label),
            tags$td(class="num", pct(r$ann_alpha, 2)),
            tags$td(class="num", sprintf("%.2f", r$alpha_ir)),
            tags$td(class="num", sprintf("%.0f%%", r$hit_rate * 100)),
            tags$td(class="num", pct(r$worst_period, 2)),
            tags$td(class="num", r$avg_n)
          )
        })
        tags$table(class="dtable",
          tags$thead(tags$tr(tags$th("Bucket"), tags$th("Ann. alpha"), tags$th("IR"),
                             tags$th("Hit rate"), tags$th("Worst period"), tags$th("Names"))),
          tags$tbody(do.call(tagList, rows)))
      } else NULL

      honest <- if (!mom_ic_sig) {
        div(class="callout",
          div(class="ct","How to read this"),
          tags$p(tags$strong("The spread is encouraging; the significance is not. "),
            sprintf("Top-quintile names returned %s annualised beta-adjusted return against %s for the bottom quintile, but the mean rank information coefficient is %+.3f with a t-statistic of %.2f.",
                    pct(h$q1_ann_alpha,1), pct(h$q5_ann_alpha,1), h$mean_rank_ic, ic_t_used)),
          tags$p("A t-statistic below 2 means that relationship is not statistically ",
                 "distinguishable from zero. With ", h$rebalances, " rebalances there is not ",
                 "enough independent evidence to claim the score has genuine predictive skill."),
          basis_note,
          overlap_note,
          if (!isTRUE(h$monotonic)) tags$p(tags$strong("Bucket ordering is not monotonic. "),
            "Alpha does not decline cleanly from Q1 to Q5, which is what you would expect ",
            "from a signal with consistent power. Q1 separating from the rest, with the ",
            "middle buckets noisy, is the honest description.") else NULL)
      } else {
        div(class="callout",
          div(class="ct","How to read this"),
          tags$p(sprintf("Mean rank IC of %+.3f with t = %.2f clears the conventional |t| > 2 bar, so the relationship between score and forward alpha is statistically distinguishable from zero over this sample.",
                         h$mean_rank_ic, ic_t_used)),
          # Carried into this branch deliberately. Crossing the threshold is
          # exactly when a reader most needs to know how the threshold was
          # measured, and the previous version of this branch was a single
          # unqualified sentence -- the caveats existed only on the other side.
          basis_note,
          overlap_note,
          if (!isTRUE(h$monotonic)) tags$p(tags$strong("Bucket ordering is still not monotonic. "),
            "Alpha does not decline cleanly from Q1 to Q5. A significant mean IC with a ",
            "non-monotonic ordering is a weaker result than the t-statistic alone suggests.") else NULL)
      }

      tagList(stats, tbl, honest)
    }

    tagList(
      tags$h2("What this is"),
      tags$p("A quantitative screener that ranks a ", tags$strong("195-stock universe"),
             " by risk-adjusted excess return against SPY. The pipeline runs unattended ",
             "every trading day at 21:30 UTC on GitHub Actions — pulling market data, ",
             "recomputing the model, and redeploying this dashboard without any manual step."),
      tags$p("The model ranks on ", tags$strong("alpha, not raw return"),
             ". A stock up 15% while the market is up 14% scores worse than one up 6% ",
             "while the market is up 2%."),

      tags$h2("Composite score"),
      # Show the weighting actually in force, read from the scored output rather
      # than hardcoded, so this page cannot drift from the model.
      (function() {
        live <- !is.null(master_data) && "options_live" %in% names(master_data) &&
                isTRUE(master_data$options_live[1])
        if (live) tagList(
          tags$pre(
"final_score = alpha_score    x 0.55
            + tech_filter    x 0.22
            + quality_gate   x 0.13
            + options_signal x 0.10"),
          tags$p("The options term is active: Polygon is returning options data ",
                 "that varies across the universe."))
        else tagList(
          tags$pre(
"final_score = alpha_score  x 0.61
            + tech_filter  x 0.24
            + quality_gate x 0.15"),
          tags$p("The options term is ", tags$strong("currently excluded"),
                 ". Polygon's free tier returns no options snapshot, so every stock ",
                 "falls back to an identical 50 — a constant that would take 10% of ",
                 "the weight while distinguishing nothing, compressing the score range ",
                 "by the same 10%. The model detects this and redistributes that weight ",
                 "across the three components that do carry signal. A paid Polygon key ",
                 "reactivates the term with no code change."))
      })(),
      tags$p("The alpha component is a percentile blend of five measures. All five are ",
             "taken from the part of a stock's return the market does not explain — its ",
             "return minus beta times the index, with beta fitted over the same 126-day ",
             "window the score uses:"),
      tags$pre(
"alpha_raw = annualised_alpha  x 0.30   Jensen's alpha, CAPM-adjusted
          + information_ratio x 0.25   alpha per unit of tracking error
          + hit_rate          x 0.20   % of days the residual was positive
          + alpha_63d         x 0.15   compounded residual over one quarter
          + streak            x 0.10   consecutive positive-residual days"),
      tags$p(tags$b("Changed 2026-09-23."), " Until then these five were measured on raw ",
             "excess over the index rather than on the residual, which rewarded a stock ",
             "for carrying market risk while the market rose. The walk-forward curve showed ",
             "the cost: the ranking had inverted, and the bottom quintile was beating the ",
             "top by 8.7 points a year. Re-running the same backtest on the residual turned ",
             # Pre-change figures are frozen history and cannot be recomputed;
             # the post-change ones drifted (beta 1.33, drawdown -29.5%, spread
             # +23pp today, more than double the +10.1 printed). Marking the
             # whole comparison as a dated measurement is honest and stops it
             # reading as current.
             "that spread from -8.7 to +10.1 points, lowered the book's beta from 1.42 to ",
             "1.32 and its worst drawdown from -33.8% to -30.6% — all measured on the day ",
             "of the change, not since. The change was made because ",
             "the reasoning holds on its own, not because it backtested better — the excess ",
             "return still is not statistically significant, and this is one more ",
             sprintf("configuration tried on the same %s. Note also that the description ",
                     local({ y <- bt_window_years()
                             if (is.na(y)) "window" else sprintf("%.1f years", y) })),
             "above said CAPM-adjusted before the code did."),

      tags$h2("Confidence weighting"),
      tags$p("A short return series gives a noisy alpha estimate, so the raw score is ",
             "shrunk toward a neutral 50 in proportion to how much history supports it:"),
      tags$pre("alpha_score = alpha_raw x w + 50 x (1 - w),   w = min(days_scored / 63, 1)"),
      tags$p("63 trading days is one quarter — the point at which an information ratio ",
             "becomes statistically meaningful. Below that the model deliberately refuses ",
             "to express conviction. Alpha history is rebuilt from the full three-year price ",
             "window on every run, so a missed run backfills itself and a newly added ticker ",
             "is judged on the same evidence as one tracked since day one."),

      tags$h2("Does it actually work?"),
      # Windows read from the backtest's own output rather than typed. This
      # paragraph said "a 63-day formation window ... the following 21 days";
      # the test actually uses 126 and 63, and 21 is the rebalance INTERVAL,
      # not the measurement horizon. The Validation tab described the same
      # backtest correctly 900 lines further down, so the file disagreed with
      # itself about what it had run.
      local({
        h  <- if (!is.null(bt_headline) && nrow(bt_headline) > 0) bt_headline[1, ] else NULL
        fw <- if (is.null(h)) 126 else h$formation_days
        hw <- if (is.null(h)) 63  else h$hold_days
        tags$p("Walk-forward test, out-of-sample by construction: at each rebalance the score ",
               sprintf("is computed from a %s-day formation window, stocks are sorted into ", fw),
               sprintf("quintiles, and realised alpha is measured over the following %s days ", hw),
               "— data the score could not have seen. The weights are the live model's, not ",
               "fitted here.")
      }),
      validation,

      # ── Per-component diagnostic ────────────────────────────────────────
      if (!is.null(bt_components) && nrow(bt_components) > 0) {
        # Whether this book carries the overlap correction at all. A book
        # written before the backtest published it does not, and the prose
        # below has to say which of the two it is describing rather than
        # assert a correction that is not in the file.
        comp_corr <- "t_stat_nw" %in% names(bt_components) &&
                     any(is.finite(suppressWarnings(as.numeric(bt_components$t_stat_nw))))
        rows <- lapply(seq_len(nrow(bt_components)), function(i) {
          r <- bt_components[i, ]
          sig <- isTRUE(r$significant)
          # Show the t the flag is actually taken on, with the raw one beside
          # it, so the column and the flag cannot disagree silently.
          tnw <- if (comp_corr) suppressWarnings(as.numeric(r$t_stat_nw)) else NA_real_
          tags$tr(
            tags$td(r$label),
            tags$td(class="num", sprintf("%+.4f", r$mean_ic)),
            tags$td(class="num", if (is.finite(tnw))
                      sprintf("%.2f (%.2f)", tnw, r$t_stat) else sprintf("%.2f", r$t_stat)),
            tags$td(class="num", sprintf("%.0f%%", r$pct_positive * 100)),
            tags$td(style = if (sig) "color:#00C853;font-weight:600;" else "color:#666;",
                    if (sig) "significant" else "no")
          )
        })
        any_sig <- any(bt_components$significant, na.rm = TRUE)
        # Read again by the reversal section's closing paragraph, which claims
        # both legs were rejected. The bar inside `significant` is
        # R/05_backtest.R's, so nothing is thresholded a second time here.
        mom_comp_sig <- any_sig
        tagList(
          tags$p(tags$strong("Is the blend hiding a good signal? "),
                 "The composite could look flat because one informative component is ",
                 "being averaged away by four uninformative ones. Testing each ",
                 "separately against forward alpha rules that out — or finds it."),
          tags$table(class="dtable",
            tags$thead(tags$tr(tags$th("Component"), tags$th("Mean IC"),
                               tags$th(if (comp_corr) "t (raw)" else "t"),
                               tags$th("Correct sign"), tags$th("|t| > 2"))),
            tags$tbody(do.call(tagList, rows))),
          div(class="callout",
            div(class="ct","What this settles"),
            if (any_sig)
              tagList(
                tags$p("At least one component clears the significance bar on its own, ",
                       "which means the blend may be diluting real signal and the weights ",
                       "are worth revisiting."),
                # The same asymmetry the IC verdict had: this branch was one
                # unqualified sentence while the other carried four paragraphs
                # of qualification. A component's t is computed over the same
                # overlapping forward windows as the headline IC, and these are
                # six tests on one dataset, so both corrections belong here --
                # and they belong on the side that makes the stronger claim.
                tags$p(tags$strong("Read that narrowly. "),
                       if (comp_corr)
                         "The flag is set on the overlap-corrected t-statistic, but it is still an uncorrected "
                       else
                         "The flag is set on a t-statistic that treats the overlapping forward windows as independent, so it is an upper bound — and it is an uncorrected ",
                       tags$strong("|t| > 2 per component"),
                       " across ", nrow(bt_components), " components tested on one sample. ",
                       sprintf("At %d tests, one crossing 2 by chance is ordinary; a Bonferroni bar would sit near %.1f.",
                               nrow(bt_components),
                               stats::qnorm(1 - 0.025 / nrow(bt_components))),
                       " Treat a single flagged component as a lead to investigate, not as ",
                       "evidence the weights are wrong."))
            else tagList(
              tags$p(tags$strong("No component carries signal either. "),
                "Every measure sits within noise of zero, so the flat composite is not ",
                "a weighting problem — trailing daily alpha simply does not predict ",
                # One month is REBAL_DAYS, the rebalance cadence. Forward alpha
                # is measured over HOLD_DAYS, one quarter.
                sprintf("forward excess return for this universe at a %d-day horizon.",
                        if (!is.null(bt_headline) && nrow(bt_headline) > 0)
                          bt_headline$hold_days[1] else 63L)),
              tags$p("That is a real finding rather than a bug, and it is the honest ",
                     "conclusion of the validation: a screener built on momentum in ",
                     "risk-adjusted excess return does not, on this evidence, identify ",
                     "stocks that go on to outperform.")))
        )
      },

      # ── Reversal hypothesis ─────────────────────────────────────────────
      if (!is.null(bt_reversal) && nrow(bt_reversal) > 0) {
        n_win  <- nrow(bt_reversal)
        hold_d <- if (!is.null(bt_headline) && nrow(bt_headline) > 0)
                    bt_headline$hold_days[1] else 63L
        # The statistic `significant` and `effect` were actually taken on.
        # R/05_backtest.R sets both from coalesce(ic_t_nw, ic_t), but every
        # consumer here still read the raw ic_t -- the table column, the pick of
        # the extreme window, and the sentence quoting it -- so the page stated
        # the bar with one statistic and tested it with another. A book written
        # before the correction carries no ic_t_nw at all and a partial run can
        # carry it as NA; both fall back to the raw figure and the prose says
        # which of the two it is describing.
        rev_tnw <- if ("ic_t_nw" %in% names(bt_reversal))
                     suppressWarnings(as.numeric(bt_reversal$ic_t_nw))
                   else rep(NA_real_, n_win)
        rev_tnw[!is.finite(rev_tnw)] <- NA_real_
        rev_traw <- suppressWarnings(as.numeric(bt_reversal$ic_t))
        rev_traw[!is.finite(rev_traw)] <- NA_real_
        # Whole-table, matching run_reversal_test. That function used to
        # coalesce(ic_t_nw, ic_t) per row; it no longer does, because falling
        # back to the raw figure falls back to the LARGER one and so leans
        # toward claiming significance exactly when the correction could not be
        # estimated. It now sets `significant` from ic_t_nw alone and calls a
        # row with no corrected figure "undetermined". So the fallback here is
        # all-or-nothing too: a book written before the correction carries no
        # ic_t_nw column at all and is read raw with the note saying so, while
        # in a book that does carry it, a row with no corrected value is not
        # quietly replaced by its raw one -- that substitution is the very
        # mismatch this block exists to remove.
        rev_corr <- any(!is.na(rev_tnw))
        rev_tuse <- if (rev_corr) rev_tnw else rev_traw
        # One copy of the bar, read by the prose and by the comparison, so the
        # sentence cannot name a bar it does not test against. Mirrors
        # REVERSAL_T_BAR in R/05_backtest.R, which the CSV does not publish.
        REV_BAR <- 2.5
        rows <- lapply(seq_len(nrow(bt_reversal)), function(i) {
          r <- bt_reversal[i, ]
          sig <- isTRUE(r$significant)
          tags$tr(
            tags$td(paste0(r$formation_days, " days")),
            tags$td(class="num", sprintf("%+.4f", r$mean_ic)),
            # In a corrected book a row with no corrected figure says so
            # rather than showing its raw one in the corrected position.
            tags$td(class="num", if (!rev_corr) sprintf("%.2f", r$ic_t)
                    else if (is.finite(rev_tnw[i]))
                      sprintf("%.2f (%.2f)", rev_tnw[i], rev_traw[i])
                    else sprintf("n/a (%.2f)", rev_traw[i])),
            tags$td(class="num", sprintf("%+.2f%%", r$ls_spread_ann * 100)),
            tags$td(style = if (sig) "color:#00C853;font-weight:600;" else "color:#666;",
                    r$effect)
          )
        })
        all_neg <- all(bt_reversal$mean_ic < 0, na.rm = TRUE)
        any_sig <- any(bt_reversal$significant, na.rm = TRUE)
        # Both notes render on BOTH sides of the verdict. A caveat that appears
        # only when the answer is unflattering is not a caveat -- the same
        # asymmetry the IC and component verdicts carried until 81cfeb1. The
        # affirmative branch here was a single unqualified sentence while the
        # other side carried the multiple-comparisons bar, the which-statistic
        # note and the correlated-signs warning.
        rev_multi_note <- tags$p(
          sprintf("Testing %d formation windows means %d chances at a false positive, ",
                  n_win, n_win),
          sprintf("so the bar here is |t| > %.1f rather than the usual 2.0. ", REV_BAR),
          if (rev_corr)
            "The flag is set on the overlap-corrected t-statistic."
          else
            paste0("The flag is set on a t-statistic that divides by the square root of ",
                   "the rebalance count as though each forward window were independent; ",
                   "they overlap, so it is an upper bound on significance. This book ",
                   "predates the published correction."))
        rev_signs_note <- if (all_neg) tags$p(
          "Every window does carry a negative sign, which is the reversal ",
          "direction. That is suggestive but it is ", tags$strong("not"),
          # Was "four independent confirmations" against a table whose row
          # count is nrow(bt_reversal).
          sprintf(" %d independent confirmations — the windows overlap heavily and ", n_win),
          "read the same underlying returns, so their signs are correlated by ",
          "construction. Treating agreement across them as evidence would be a ",
          "mistake.") else NULL
        tagList(
          tags$h2("Testing the opposite hypothesis"),
          # Derived from bt_components, not asserted.
          #
          # This paragraph said "of the six measures, the positive-alpha streak
          # had the largest magnitude, it was negative". All six mean_ic values
          # are positive today and streak is fourth by magnitude, so three
          # claims were false at once — directly above the table that lists
          # them. It was written as the motivation for the whole section when
          # the strongest component happened to be negative, and never guarded.
          local({
            # Rank by |t|, not by |mean_ic|, and read the significance column
            # rather than judging the number here.
            #
            # This paragraph ranked by effect size and then made a significance
            # claim about whatever came top, so it called the measure the table
            # directly above prints in green "a weak positive" and "an absence
            # of evidence for momentum" -- contradicting, on the same screen,
            # both that table and the callout beneath it that says at least one
            # component clears the bar on its own.
            #
            # The blended score is the BASELINE the components are tested
            # against, not one of them, so it is excluded rather than reported
            # as "the strongest measure". And the count is read, not typed: the
            # producing code drops a component entirely when it never clears its
            # per-rebalance filters, so "six" is not a constant.
            cmp <- if (is.null(bt_components) || !nrow(bt_components)) NULL else {
              x <- bt_components[bt_components$component != "score" &
                                 !is.na(bt_components$t_stat), , drop = FALSE]
              if (!nrow(x)) NULL else x[order(-abs(x$t_stat)), , drop = FALSE]
            }
            if (is.null(cmp)) {
              tags$p("The component diagnostic produced no usable result for this window, ",
                     "so nothing is claimed from it here. Short-term reversal is a documented ",
                     "effect, so it is tested directly below rather than inferred from the ",
                     "sign of a noisy average.")
            } else {
              top <- cmp[1, ]
              n   <- nrow(cmp)
              neg <- isTRUE(top$mean_ic < 0)
              sig <- isTRUE(top$significant)
              tags$p(
                # Punctuation kept inside the sprintf: tagList joins its
                # arguments with a space, so a bare ", which" rendered as
                # "+0.0552 , which".
                if (neg)
                  tagList("The component diagnostic produced a result the model did not ",
                          sprintf("predict: the strongest of the %d components is ", n),
                          tags$strong(top$label),
                          sprintf(" at %+.4f (t = %.2f), and its sign points ",
                                  top$mean_ic, top$t_stat),
                          tags$strong("against"),
                          " the momentum premise the score is built on. ")
                else
                  tagList("Whichever way the components come out, the opposite hypothesis is ",
                          sprintf("worth testing rather than assumed away. The strongest of the %d ", n),
                          "components is currently ", tags$strong(top$label),
                          sprintf(" at %+.4f (t = %.2f), which carries the sign the design expects ",
                                  top$mean_ic, top$t_stat),
                          if (sig)
                            "and clears the bar on its own, so the blend may be diluting it. "
                          else
                            "but does not clear the bar on its own. "),
                "Short-term reversal is a documented effect, so the honest step is to ",
                "test it directly rather than infer it from the sign of a noisy average.")
            }
          }),
          tags$p("Same walk-forward harness, but correlating trailing alpha with forward ",
                 "alpha directly. The sign is the whole answer: ",
                 tags$strong("negative means losers outperform"), " (reversal), positive ",
                 "means winners do (momentum). Long the worst trailing quintile, short ",
                 "the best."),
          tags$table(class="dtable",
            tags$thead(tags$tr(tags$th("Formation"), tags$th("Mean IC"),
                               tags$th(if (rev_corr) "t (raw)" else "t"),
                               tags$th("Long/short, ann."), tags$th("Verdict"))),
            tags$tbody(do.call(tagList, rows))),
          div(class="callout",
            div(class="ct","Verdict"),
            # The extreme window is read from the table above, not typed. The
            # not-significant branch said "the strongest is the 10-day window
            # at t = -1.53"; every ic_t in the file is positive, the largest
            # magnitude is the 63-day, and no value anywhere is -1.53. It was a
            # reading of a different column of an older run, printed under the
            # table that contradicts it.
            #
            # which.max() on an all-NA vector returns integer(0), which indexes
            # to a zero-row frame and collapses the whole sprintf to
            # character(0) -- tagList then drops it and the published sentence
            # truncates mid-phrase with no fallback.
            if (any_sig)
              tagList(
                local({
                  i <- if (all(is.na(rev_tuse))) integer(0) else which.max(abs(rev_tuse))
                  tags$p(tags$strong("A window clears the adjusted significance bar. "),
                    if (!length(i))
                      "The flag is set, but no window reports a usable t-statistic to quote."
                    else local({
                      ex <- bt_reversal[i, ]
                      # WHICH DIRECTION, derived from the sign rather than left
                      # to the section title. This section is called "Testing
                      # the opposite hypothesis", so an unqualified "a window
                      # clears the bar" reads as reversal confirmed. On the
                      # residual basis the sign came out POSITIVE, which is
                      # evidence for the momentum premise the score is built
                      # on -- the exact opposite reading. A sentence that is
                      # direction-agnostic beside a table whose own Effect
                      # column says "momentum" is how that inversion would
                      # have shipped.
                      up <- isTRUE(ex$mean_ic > 0)
                      tagList(
                        sprintf(paste0("The %d-day formation window reaches t = %+.2f, past the ",
                                       "%.1f bar, with a mean IC of %+.4f. "),
                                ex$formation_days, rev_tuse[i], REV_BAR, ex$mean_ic),
                        if (up)
                          tagList("The sign is ", tags$strong("positive"),
                                  ", so this is not evidence of reversal: it points the ",
                                  "same way as the momentum premise the score is built ",
                                  "on, and the hypothesis this section set out to test ",
                                  "is the one being rejected. ")
                        else
                          tagList("The sign is ", tags$strong("negative"),
                                  ", the reversal direction, so this window does support ",
                                  "the hypothesis under test. "),
                        sprintf("That is one window of %d, and it is worth pursuing rather than acting on.",
                                n_win))
                    }))
                }),
                rev_multi_note,
                rev_signs_note)
            else tagList(
              local({
                i <- if (all(is.na(rev_tuse))) integer(0) else which.max(abs(rev_tuse))
                tags$p(tags$strong("No window clears significance either. "),
                  if (!length(i)) "No window reports a usable t-statistic for this run."
                  else local({
                    ex <- bt_reversal[i, ]
                    # The adjective is DERIVED from the measured extreme.
                    # "Nothing comes close" was hardcoded beside a figure read
                    # from the file, in a sentence that also names 2.0 as the
                    # usual bar -- so a window at 2.01 printed "nothing comes
                    # close" directly above its own 2.01. The 2026-11-18 book
                    # shipped a headline t of exactly that order.
                    m <- abs(rev_tuse[i])
                    sprintf("%s the strongest is the %d-day window at t = %+.2f.",
                            if (m < 2) "Nothing comes close;"
                            else if (m < REV_BAR)
                              paste0("The strongest window clears the conventional 2.0 bar ",
                                     "but not the adjusted one:")
                            else "The strongest window sits below the adjusted bar:",
                            ex$formation_days, rev_tuse[i])
                  }))
              }),
              rev_multi_note,
              rev_signs_note,
              # BOTH legs, read rather than retyped: the headline IC verdict
              # above and the per-component flag the pipeline writes. Gated only
              # on the reversal table, this sentence claimed momentum was
              # rejected on 16 of the last 40 shipped books while the callouts
              # above it said the opposite. The affirmative wording below
              # claims only what the reversal table supports and defers upward
              # rather than restating a significance those callouts qualify.
              if (!mom_ic_sig && !mom_comp_sig)
                tags$p("Two hypotheses tested, both rejected on the evidence. Neither ",
                       "momentum nor reversal in risk-adjusted excess return predicts ",
                       sprintf("forward performance for this universe at a %d-day horizon.",
                               hold_d))
              else
                tags$p("Reversal is rejected on the evidence: no formation window predicts ",
                       sprintf("forward performance for this universe at a %d-day horizon. ",
                               hold_d),
                       "The momentum leg is not rejected on this book — see the validation ",
                       "and component callouts above, which set out what that does and ",
                       "does not establish.")))
        )
      },

      tags$h2("Data sources"),
      tags$table(class="dtable",
        tags$thead(tags$tr(tags$th("Source"), tags$th("Provides"), tags$th("Cadence"))),
        tags$tbody(
          tags$tr(tags$td("Yahoo Finance"), tags$td("Prices, market cap, P/E, EPS"), tags$td("Every run, all 195")),
          # Both of these rows described a cadence that stopped on 2026-10-06,
          # when Alpha Vantage moved the endpoints to a paid plan. A table of
          # data sources that advertises a refresh rate no longer being met is
          # a stale claim in the one place a reader goes to check provenance.
          tags$tr(tags$td("Alpha Vantage OVERVIEW"),
                  tags$td(HTML("Market cap, EBITDA, EV/EBITDA, share count, analyst ratings, forward P/E, PEG &mdash; <b>frozen</b>")),
                  tags$td(HTML("<b>Stopped 2026-10-06</b> — moved to a paid plan. P/E, P/B, ROE and margin were re-sourced from SEC filings; the fields listed here were not, and are served from the last cache."))),
          tags$tr(tags$td("Alpha Vantage NEWS"),
                  tags$td(HTML("Market news with sentiment scoring &mdash; <b>frozen</b>")),
                  tags$td(HTML("<b>Stopped 2026-10-06</b> — moved to a paid plan. The Market News Feed states its own age; live headlines come from RSS."))),
          tags$tr(tags$td("Alpha Vantage EARNINGS"), tags$td("Earnings dates and EPS estimates"), tags$td("Cached 3 days")),
          tags$tr(tags$td("FRED"), tags$td("Treasury curve, CPI, unemployment, Fed funds"), tags$td("Daily")),
          tags$tr(tags$td("ApeWisdom"), tags$td("r/wallstreetbets mentions and rank deltas"), tags$td("Daily")),
          tags$tr(tags$td("StockTwits"), tags$td("Trending symbols, bull/bear sentiment"), tags$td("Daily")),
          tags$tr(tags$td("SEC EDGAR (XBRL frames)"), tags$td("Free cash flow, debt, cash, revenue — the valuation inputs"), tags$td("Daily, whole universe")),
          tags$tr(tags$td("SEC EDGAR (submissions)"), tags$td("Recent filings, insider Form 4 counts, M&A flags"), tags$td("Daily, whole universe")),
          tags$tr(tags$td("Yahoo Finance RSS"), tags$td("Per-ticker company news"), tags$td("Daily, whole universe")),
          tags$tr(tags$td("Polygon.io"), tags$td("Options positioning, share counts"), tags$td("See limitations")))),
      # Said once here rather than badged on a dozen panels. analyst_score is
      # a tenth of quality_gate, which feeds value, quality and safety, so the
      # frozen analyst votes reach the radar, the sector heatmap and the master
      # score as a small indirect leg. A per-panel marker on a 10% component of
      # a derived score would be arbitrary -- it would fire on the radar and not
      # on the dozen other panels carrying the identical leg -- and it would
      # spend the marker's meaning, which is reserved for a number the reader
      # reads directly off the vendor.
      tags$p(style="color:#8a6d3b;font-size:11px;line-height:1.6;margin-top:10px;",
             HTML(paste0("<b>Where the frozen fields still reach the scores.</b> ",
                         "The five analyst vote counts are part of the Alpha Vantage ",
                         "cache above and carry its age. They make up a tenth of the ",
                         "quality gate, which in turn feeds the value, quality and ",
                         "safety scores, so the radar, the sector heatmap and the ",
                         "master score all inherit a small frozen component. The ",
                         "valuation ratios themselves — P/E, P/B, ROE and margin — ",
                         "do not: those are read from SEC filings."))),

      tags$h2("Valuation model"),
      tags$p("The Deep Dive carries a discounted cash flow estimate. It is a ",
             tags$strong("ten-year, two-stage model"), ": free cash flow grows at the ",
             "observed rate for five years, then fades linearly to a 2.5% terminal rate, ",
             "with a Gordon terminal value. Cash flows are discounted at a WACC built from ",
             "CAPM — the live 10-year Treasury as the risk-free rate, a 5% equity risk ",
             "premium, the stock's beta, and an after-tax cost of debt at the risk-free ",
             "rate plus 200bp."),
      tags$p("Free cash flow is operating cash flow less capital expenditure, taken from ",
             "SEC XBRL filings and ", tags$strong("averaged across the available filing years"),
             ". A single year is misleading for any company in a heavy investment cycle: ",
             "Amazon's most recent year nets to roughly $8B against a share price in the ",
             "hundreds, while its three-year average is around $24B."),
      tags$p(tags$strong("What it will not do. "),
             "Companies with negative or unreported free cash flow are left blank rather ",
             "than estimated — a DCF on negative cash flow has no meaningful terminal ",
             "value. Growth is capped at 20% no matter what the filings show, because no ",
             "company compounds its trailing rate for a decade. Banks and insurers are ",
             "shown but should be ignored: a free-cash-flow DCF does not describe a ",
             "balance-sheet business."),
      tags$p(tags$strong("Treat the output as one input, not an answer. "),
             "A DCF is extremely sensitive to its assumptions — moving the discount rate ",
             "or terminal growth by a point moves the value by tens of percent. The ",
             "figure shown is what this specific set of conservative assumptions implies, ",
             "and on those assumptions most large-cap technology names screen well above ",
             "their computed value. That is a property of the method as much as a ",
             "statement about the companies."),

      tags$h2("Known limitations"),
      tags$p("Stated plainly, because they change how the output should be read."),
      tags$ul(
        tags$li(tags$strong("Survivorship bias in the backtest. "),
                # "a year" was wrong and load-bearing: the pipeline pulls
                # PRICE_LOOKBACK_DAYS = 1095 (~3 years), so a name must have
                # survived three years to enter the universe at all -- which
                # makes the bias larger than this bullet was conceding, in the
                # bullet that calls it the single largest caveat.
                # Three years, because R/02_momentum.R pulls
                # PRICE_LOOKBACK_DAYS = 1095 and a name needs the full window to
                # be scored. It cannot be derived from price_history here: the
                # copy shipped with the app is truncated to about a year, so
                # measuring it app-side would report the shipped file rather
                # than the filter. tests/testthat/test-app-claims.R pins this
                # sentence to the constant so the two cannot drift.
                "The universe is built from tickers that exist and carry three years of ",
                "history today, so companies that were delisted or acquired over the test window are ",
                "absent. That biases measured returns upward, and it is the single largest ",
                "caveat on the numbers above."),
        tags$li(tags$strong("No options data on the free Polygon tier. "),
                "Options snapshots and SEC financials are paid-tier endpoints, so put/call ",
                "ratio, options sentiment and implied volatility are all empty. The score ",
                "drops the term rather than letting a constant dilute every stock, but the ",
                "signal itself is genuinely missing until a paid key is configured."),
        tags$li(tags$strong("Sector coverage is partial. "),
                "Sector comes only from Alpha Vantage, which refreshes 22 tickers per run, ",
                "so recently added names show an em dash until rotation reaches them."),
        tags$li(tags$strong("Short interest is a stub. "),
                "No free API provides reliable short-float data, so the field is explicitly ",
                "NA rather than filled with an unrelated proxy."),
        tags$li(tags$strong("Small sample. "),
                # Derived. The window is 2.2 years and the honest unit is the 8
                # independent 63-day blocks, not a one-year pull that has not
                # existed since the lookback went to three years.
                local({
                  yrs <- bt_window_years()
                  nd  <- eq_stat("model", "n_decisions")
                  paste0(
                    if (is.na(yrs)) "The history here " else sprintf("%.1f years of history ", yrs),
                    "supports only ",
                    if (is.na(nd)) "a handful of" else sprintf("%.0f", nd),
                    " independent holding periods. ")
                }),
                "Treat every figure above as directional, not conclusive.")),

      tags$h2("Engineering"),
      # No count: it said five, the workflow sources six, R/05_run_all.R four.
      # A number nothing derives goes stale on the next module.
      tags$p("The R modules run in sequence, each writing CSV that is committed back to the ",
             "repo and copied into the app before deploy — so the dashboard is a pure read of ",
             "pre-computed state and stays responsive regardless of upstream API latency."),
      tags$ul(
        tags$li("Incomplete price bars are dropped per symbol and every technical indicator ",
                "is individually guarded — one malformed series cannot halt a run."),
        tags$li("A fetch returning empty keeps the previous file rather than overwriting it, ",
                "so a transient API failure degrades a panel to stale instead of blank."),
        tags$li("Payloads with variable nested schemas are parsed field by field from atomic ",
                "vectors rather than bulk-coerced."),
        tags$li("Every run publishes a data-health table — row counts, file age, status — to ",
                "the workflow summary."),
        tags$li("Deploys retry three times, then fail the run loudly rather than reporting ",
                "success while the live site goes stale.")),
      tags$h2("Disclosures"),
      tags$p(tags$strong("Not investment advice. "),
             "EdgeScreener is a personal portfolio and educational project. The operator ",
             "is not a broker-dealer, not a registered investment adviser, and not ",
             "licensed to provide financial advice. Nothing on this site constitutes ",
             "investment, financial, legal or tax advice, nor a recommendation, ",
             "solicitation or offer to buy or sell any security. Using this site creates ",
             "no advisory or fiduciary relationship."),
      tags$p(tags$strong("Model output is not a recommendation. "),
             "Score bands — Very Strong, Strong, Neutral, Weak, Very Weak — are produced ",
             "mechanically by ranking a formula's output. They describe position in that ",
             "distribution, involve no human judgment about any company, and are ",
             "deliberately not phrased as buy or sell recommendations. ",
             # Was: "As documented above, this model shows no statistically
             # significant ability to predict forward returns." That asserted a
             # statistical RESULT and bound it to the verdict 350 lines above in
             # this same renderUI, which derives that result from bt_headline
             # and branches at a hard |t| > 2. On 27 of the 74 shipped headline
             # books it branched the other way, so the disclosure contradicted
             # the page it cross-referenced.
             #
             # Deriving this sentence would be worse than the bug, not better. A
             # legal disclosure that talks itself up the first night a
             # t-statistic over a handful of effective observations wanders past
             # 2 is a worse failure than one that is occasionally
             # over-cautious -- and the score gate four screens away carries the
             # opposite rule explicitly, that the numbers move and the caution
             # does not, enforced by tests/testthat/test-data-integrity.R.
             #
             # So it now claims what its two siblings claim: the absence of a
             # DEMONSTRATION, which is true on both sides of the bar, rather
             # than a statistical result that is only true on one.
             "No predictive skill has been demonstrated for it. The backtest above is a ",
             "single overlapping-window test on one universe over a few years, which is ",
             "not enough evidence to establish skill whichever way its t-statistic falls."),
      # Language adapted from the CFTC Rule 4.41 hypothetical-performance
      # statement. That rule governs commodity trading advisors rather than an
      # equity screener, so it is not binding here — it is simply the industry
      # standard for presenting backtested results, and worth meeting.
      div(class="callout",
        div(class="ct","Hypothetical performance"),
        tags$p(style="font-family:var(--mono);font-size:11px;line-height:1.6;",
          "HYPOTHETICAL OR SIMULATED PERFORMANCE RESULTS HAVE CERTAIN INHERENT ",
          "LIMITATIONS. UNLIKE AN ACTUAL PERFORMANCE RECORD, SIMULATED RESULTS DO NOT ",
          "REPRESENT ACTUAL TRADING. SINCE THE TRADES HAVE NOT BEEN EXECUTED, THE RESULTS ",
          "MAY HAVE UNDER- OR OVER-COMPENSATED FOR THE IMPACT OF CERTAIN MARKET FACTORS ",
          "SUCH AS LACK OF LIQUIDITY. SIMULATED PROGRAMS ARE ALSO SUBJECT TO THE FACT ",
          "THAT THEY ARE DESIGNED WITH THE BENEFIT OF HINDSIGHT. NO REPRESENTATION IS ",
          "BEING MADE THAT ANY ACCOUNT WILL OR IS LIKELY TO ACHIEVE PROFITS OR LOSSES ",
          "SIMILAR TO THOSE SHOWN."),
        tags$p(style="margin-top:10px;",
          "Specific to this project: the backtest charges no commissions, spread or ",
          "slippage; assumes positions fill at closing prices; and draws its universe from ",
          "tickers listed today, so companies delisted or acquired during the test window ",
          "are absent. Each of those biases results upward.")),
      tags$p(tags$strong("Past performance is not a guarantee of future results. "),
             "Any historical figure shown, whether realised or simulated, may bear no ",
             "relationship to future outcomes. Investing involves risk, including the ",
             "possible loss of principal."),
      tags$p(tags$strong("No warranty. "),
             "Data is sourced from free public APIs, may be delayed, incomplete, ",
             "misattributed or simply wrong, and is provided \"as is\" and \"as available\" ",
             "without warranty of any kind, express or implied. No representation is made ",
             "as to accuracy, completeness, timeliness or fitness for any purpose."),
      tags$p(tags$strong("Limitation of liability. "),
             "To the maximum extent permitted by law, the operator accepts no liability ",
             "for any loss or damage, direct or indirect, arising from use of or reliance ",
             "on this site. You are solely responsible for your own investment decisions ",
             "and should consult a licensed financial professional before acting on any ",
             "information here."),
      tags$p(tags$strong("Third-party data. "),
             "Market data is retrieved from Yahoo Finance, Alpha Vantage, Polygon.io, ",
             "FRED, ApeWisdom and StockTwits, each subject to its own terms of use. This ",
             "project is not affiliated with, endorsed by, or sponsored by any of them, ",
             "nor by any exchange. All trademarks belong to their respective owners."),
      tags$p(tags$strong("No positions. "),
             "The operator holds no position in, and receives no compensation from, any ",
             "security displayed here, and receives no payment for its inclusion."),

      tags$p(style="margin-top:18px;color:#555;font-size:11px;font-family:var(--mono);",
             "Built in R — quantmod, dplyr, TTR, Shiny, plotly. CI/CD on GitHub Actions.")
    )
  })

  output$sector_today <- renderPlotly({
    if (is.null(sector_perf) || nrow(sector_perf)==0) {
      # Fallback: compute from master data
      if (is.null(master_data)) return(no_data())
      d <- master_data %>% filter(!is.na(sector),!is.na(ret_1m)) %>%
        group_by(sector) %>%
        summarize(changesPercentage=mean(ret_1m*100,na.rm=TRUE),.groups="drop") %>%
        rename(sector=sector) %>% arrange(changesPercentage)
      plot_ly(d, x=~changesPercentage, y=~reorder(sector,changesPercentage),
        type="bar", orientation="h",
        marker=list(color=~ifelse(changesPercentage>=0,"#00C853","#FF3D00"),opacity=0.9)) %>%
        layout(xaxis=list(title="1M Avg Return (%)"),yaxis=list(title=""),margin=list(l=160)) %>% dk(ml=160)
    } else {
      d <- sector_perf %>% arrange(changesPercentage)
      plot_ly(d, x=~as.numeric(changesPercentage), y=~reorder(sector,as.numeric(changesPercentage)),
        type="bar", orientation="h",
        marker=list(color=~ifelse(as.numeric(changesPercentage)>=0,"#00C853","#FF3D00"),opacity=0.9)) %>%
        layout(xaxis=list(title="Change (%)"),yaxis=list(title=""),margin=list(l=160)) %>% dk(ml=160)
    }
  })

  # ── ADDITIONAL OUTPUTS ──────────────────────────────────────────────────

  # ── DEEP DIVE: Stock selector ──────────────────────────────────────────────
  output$deep_dive_selector <- renderUI({
    req(master_data)
    syms <- sort(master_data$symbol)
    selectInput("selected_stock", "Select Stock:", choices=syms, selected=syms[1])
  })

  output$deep_dive_sector_filter <- renderUI({
    req(master_data)
    sectors <- c("All", sort(unique(master_data$sector)))
    selectInput("dd_sector", "Filter by Sector:", choices=sectors, selected="All")
  })

  dd_stock <- reactive({
    req(input$selected_stock)
    input$selected_stock
  })

  output$dd_master_score  <- renderText({ req(master_data, dd_stock()); s <- master_data[master_data$symbol==dd_stock(),]; if(nrow(s)==0) "N/A" else round(s$master_score[1],1) })
  output$dd_fund_score    <- renderText({ req(master_data, dd_stock()); s <- master_data[master_data$symbol==dd_stock(),]; if(nrow(s)==0) "N/A" else round(s$fundamental_score[1],1) })
  output$dd_mom_score     <- renderText({ req(master_data, dd_stock()); s <- master_data[master_data$symbol==dd_stock(),]; if(nrow(s)==0) "N/A" else round(coalesce(s$momentum_score[1],45),1) })
  output$dd_squeeze_score <- renderText({ req(master_data, dd_stock()); s <- master_data[master_data$symbol==dd_stock(),]; if(nrow(s)==0) "N/A" else round(coalesce(s$squeeze_score[1],28.5),1) })


  output$dd_key_metrics <- renderUI({
    req(master_data, dd_stock())
    s <- master_data[master_data$symbol == dd_stock(), ]
    if (nrow(s) == 0) return(div("No data"))
    s <- s[1,]
    
    pe_val     <- if (!is.na(s$pe_ratio) && s$pe_ratio > 0) paste0(round(s$pe_ratio,1), "x") else "N/A"
    pb_val     <- if ("pb_ratio" %in% names(s) && !is.na(s$pb_ratio)) paste0(round(s$pb_ratio,2), "x") else "N/A"
    roe_val    <- if ("roe" %in% names(s) && !is.na(s$roe)) paste0(round(s$roe*100,1), "%") else "N/A"
    margin_val <- if ("profit_margin" %in% names(s) && !is.na(s$profit_margin)) paste0(round(s$profit_margin*100,1), "%") else "N/A"
    mktcap_val <- if (!is.na(s$market_cap) && s$market_cap > 0) {
      if(s$market_cap>=1e12) paste0("$",round(s$market_cap/1e12,1),"T")
      else if(s$market_cap>=1e9) paste0("$",round(s$market_cap/1e9,1),"B")
      else paste0("$",round(s$market_cap/1e6,1),"M")
    } else "N/A"
    
    tagList(
      div(class="metric-grid",
        div(class="metric-box", span("P/E Ratio", class="metric-label"), span(pe_val, class="metric-val")),
        div(class="metric-box", span("P/B Ratio", class="metric-label"), span(pb_val, class="metric-val")),
        div(class="metric-box", span("ROE", class="metric-label"), span(roe_val, class="metric-val")),
        div(class="metric-box", span("Profit Margin", class="metric-label"), span(margin_val, class="metric-val")),
        div(class="metric-box", span("Market Cap", class="metric-label"), span(mktcap_val, class="metric-val")),
        div(class="metric-box", span("Sector", class="metric-label"), span(s$sector, class="metric-val")),
        div(class="metric-box", span("Rating", class="metric-label"), span(s$rating, class="metric-val")),
        div(class="metric-box", span("Tier", class="metric-label"), span(coalesce(s$tier,"N/A"), class="metric-val"))
      ),
      # Market Cap here is a frozen passthrough of av_cache. P/E, P/B, ROE and
      # Profit Margin are re-sourced from SEC filings for most names, so they
      # are not named -- the four of them carry their own provenance line on
      # the panels that show the whole universe.
      #
      # NOTE: this output is currently unreachable -- nothing in the UI calls
      # uiOutput("dd_key_metrics"), so none of the above renders today. The
      # marker is here so that wiring the panel up cannot ship it unlabelled.
      vendor_note_div(master_data, "MARKET CAP")
    )
  })



  # ── MACRO TAB ──────────────────────────────────────────────────────────────
  output$macro_indicators <- renderUI({
    req(macro_data)
    df <- macro_data
    if (is.null(df) || nrow(df) == 0) return(div("No macro data available"))

    # Show latest value per series (not all rows)
    latest <- df %>% group_by(ticker) %>%
      arrange(desc(date)) %>% slice(1) %>% ungroup()

    items <- lapply(1:nrow(latest), function(i) {
      row <- latest[i,]
      val <- round(as.numeric(coalesce(row$value, row$price)), 2)
      color <- if (!is.na(val) && val >= 0) "#00C853" else "#FF3D00"
      display_name <- if ("series" %in% names(row)) row$series else row$ticker
      div(class="macro-card",
        div(class="macro-name", display_name),
        div(class="macro-value", style=paste0("color:",color,";font-size:1.6em;font-weight:700;"),
            paste0(val, "%")),
        div(class="macro-date", style="color:#666;font-size:0.75em;", as.character(row$date))
      )
    })
    div(class="macro-grid", style="display:grid;grid-template-columns:repeat(3,1fr);gap:12px;", items)
  })

  output$yield_curve_plot <- renderPlotly({
    req(macro_data)
    df <- macro_data
    maturities <- c("2Y","10Y")
    yields <- c(
      df$value[df$ticker=="DGS2"][1],
      df$value[df$ticker=="DGS10"][1]
    )
    yields <- suppressWarnings(as.numeric(yields))
    
    plotly::plot_ly(
      x = maturities, y = yields, type="scatter", mode="lines+markers",
      line=list(color="#FF6B00", width=3),
      marker=list(color="#FF6B00", size=10)
    ) %>%
    plotly::layout(
      title=list(text="<b>Yield Curve (UST)</b>", font=list(color="#E8E8E8")),
      paper_bgcolor="#0A0A0A", plot_bgcolor="#111111",
      xaxis=list(title="Maturity", color="#999", gridcolor="#1A1A1A"),
      yaxis=list(title="Yield (%)", color="#999", gridcolor="#1A1A1A"),
      font=list(color="#E8E8E8")
    )
  })

  output$treasury_spread_plot <- renderPlotly({
    req(macro_data)
    df <- macro_data
    g10 <- suppressWarnings(as.numeric(df$value[df$ticker=="DGS10"][1]))
    g2  <- suppressWarnings(as.numeric(df$value[df$ticker=="DGS2"][1]))
    spread <- g10 - g2
    
    plotly::plot_ly(
      x = c("2Y","10Y"), y = c(g2, g10), type="bar",
      marker=list(color=c("#666","#FF6B00"))
    ) %>%
    plotly::layout(
      title=list(text=paste0("<b>10Y Treasury (", round(g10,2), "%) vs 2Y (", round(g2,2), "%)</b><br>Spread: ", round(spread,3), "%"), font=list(color="#E8E8E8")),
      paper_bgcolor="#0A0A0A", plot_bgcolor="#111111",
      xaxis=list(color="#999"), yaxis=list(title="Yield (%)", color="#999", gridcolor="#1A1A1A"),
      font=list(color="#E8E8E8")
    )
  })

  output$fed_funds_plot <- renderPlotly({
    req(macro_data)
    df <- macro_data
    ff  <- suppressWarnings(as.numeric(df$value[df$ticker=="FEDFUNDS"][1]))
    cpi <- suppressWarnings(as.numeric(df$value[df$ticker=="CPIAUCSL"][1]))
    
    plotly::plot_ly(
      x=c("Fed Funds Rate","CPI YoY","Real Rate (approx)"),
      y=c(ff, cpi, round(ff-cpi,2)),
      type="bar",
      marker=list(color=c("#FF6B00","#FFD600","#00C853"))
    ) %>%
    plotly::layout(
      title=list(text="<b>Fed Funds Rate vs Inflation</b>", font=list(color="#E8E8E8")),
      paper_bgcolor="#0A0A0A", plot_bgcolor="#111111",
      xaxis=list(color="#999"), yaxis=list(title="%", color="#999", gridcolor="#1A1A1A"),
      font=list(color="#E8E8E8")
    )
  })

  output$yield_spread_plot <- renderPlotly({
    req(macro_data)
    df <- macro_data
    g10 <- suppressWarnings(as.numeric(df$value[df$ticker=="DGS10"][1]))
    g2  <- suppressWarnings(as.numeric(df$value[df$ticker=="DGS2"][1]))
    spread <- g10 - g2
    inv_color <- if (spread < 0) "#FF3D00" else "#00C853"
    
    plotly::plot_ly(
      x=c("10Y-2Y Spread"), y=c(spread), type="bar",
      marker=list(color=inv_color)
    ) %>%
    plotly::add_annotations(
      x=0, y=spread/2, text=if(spread<0) "⚠ INVERTED (Recession Signal)" else "Normal",
      showarrow=FALSE, font=list(color="#E8E8E8", size=14)
    ) %>%
    plotly::layout(
      title=list(text="<b>Yield Curve Spread (10Y-2Y)</b>", font=list(color="#E8E8E8")),
      paper_bgcolor="#0A0A0A", plot_bgcolor="#111111",
      xaxis=list(color="#999"), yaxis=list(title="Spread (%)", color="#999", gridcolor="#1A1A1A"),
      font=list(color="#E8E8E8")
    )
  })



  # ── NEWS TAB ───────────────────────────────────────────────────────────────
  output$news_source_tabs <- renderUI({
    req(news_data)
    sources <- c("All", sort(unique(as.character(news_data$source))))
    sources <- sources[!is.na(sources) & nzchar(sources)]
    # tabsetPanel takes panels as separate arguments; handing it a single list
    # from lapply makes it reject the lot as not being tabPanels.
    do.call(tabsetPanel,
            c(list(id = "news_source_tab"),
              lapply(sources, function(src) tabPanel(src))))
  })

  filtered_news <- reactive({
    req(news_data)
    df <- news_data
    if (!is.null(input$news_source_tab) && input$news_source_tab != "All") {
      df <- df[df$source == input$news_source_tab, ]
    }
    if (!is.null(input$news_category) && input$news_category != "All") {
      df <- df[df$category == input$news_category, ]
    }
    head(df, 50)
  })

  # An orphaned duplicate of output$news_feed used to sit here, shadowing
  # the real definition in the News & Events section above, so the universe
  # highlighting added there never took effect.

  output$sector_perf_plot <- renderPlotly({
    req(master_data)
    df <- master_data
    
    # Compute avg 1M return by sector
    if ("ret_1m" %in% names(df)) {
      sect_perf <- df %>%
        group_by(sector) %>%
        summarise(avg_ret = mean(ret_1m * 100, na.rm=TRUE), n=n(), .groups="drop") %>%
        filter(!is.na(avg_ret)) %>%
        arrange(avg_ret)
    } else {
      sect_perf <- df %>%
        group_by(sector) %>%
        summarise(avg_score = mean(master_score, na.rm=TRUE), n=n(), .groups="drop") %>%
        rename(avg_ret=avg_score) %>%
        arrange(avg_ret)
    }
    
    colors <- ifelse(sect_perf$avg_ret >= 0, "#00C853", "#FF3D00")
    
    plotly::plot_ly(sect_perf,
      x=~avg_ret, y=~reorder(sector, avg_ret),
      type="bar", orientation="h",
      marker=list(color=colors),
      text=~paste0(sector, ": ", round(avg_ret,2), ifelse("ret_1m" %in% names(df), "%", " pts")),
      hoverinfo="text"
    ) %>%
    plotly::layout(
      title=list(text="<b>Sector Performance — 1M Avg Return</b>", font=list(color="#E8E8E8")),
      paper_bgcolor="#0A0A0A", plot_bgcolor="#111111",
      xaxis=list(title=ifelse("ret_1m" %in% names(df), "1M Return (%)", "Avg Score"),
                 color="#999", gridcolor="#1A1A1A", zeroline=TRUE, zerolinecolor="#333"),
      yaxis=list(title="", color="#E8E8E8"),
      font=list(color="#E8E8E8"),
      margin=list(l=130)
    )
  })



  # ── SHORT/SQUEEZE TAB ──────────────────────────────────────────────────────
  squeeze_filtered <- reactive({
    req(master_data)
    df <- master_data
    # Base-R subsetting on a column containing NA yields all-NA phantom rows.
    # Harmless while every stock had a sector; now that sector is NA until
    # Alpha Vantage enriches a ticker, filter() is required so those drop out.
    if (!is.null(input$squeeze_sector) && input$squeeze_sector != "All")
      df <- dplyr::filter(df, !is.na(sector), sector == input$squeeze_sector)
    df %>% arrange(desc(master_score))
  })

  output$squeeze_sector_filter <- renderUI({
    req(master_data)
    sectors <- c("All", sort(unique(master_data$sector)))
    selectInput("squeeze_sector", "Sector:", choices=sectors, selected="All", width="200px")
  })

  output$short_float_scatter <- renderPlotly({
    req(squeeze_filtered())
    df <- squeeze_filtered()
    
    # Use momentum as x-axis if short_float is all NA
    if (all(is.na(df$short_float))) {
      xvar <- if("momentum_score" %in% names(df)) df$momentum_score else df$fundamental_score
      xlabel <- "Momentum Score"
    } else {
      xvar <- df$short_float * 100
      xlabel <- "Short % of Float"
    }
    
    yvar   <- if("earningsGrowth" %in% names(df)) df$earningsGrowth * 100 else df$fundamental_score
    # earningsGrowth is a frozen passthrough of av_cache, so the axis carries
    # its age. A chart has no panel footer to put this in; the axis title is
    # the only thing a reader looks at while reading the y values.
    #
    # NOTE: this output is currently unreachable -- nothing in the UI calls
    # plotlyOutput("short_float_scatter"). Marked anyway so that wiring the
    # chart up cannot ship an unlabelled vendor axis.
    ylabel <- if("earningsGrowth" %in% names(df)) {
      v <- vendor_age_stats(master_data)
      paste0("Earnings Growth (%)",
             if (!is.null(v) && v$oldest > VENDOR_STALE_DAYS)
               sprintf(" — vendor, %.0f–%.0f days old", v$newest, v$oldest)
             else "")
    } else "Fundamental Score"
    
    color_vals <- df$master_score
    
    plotly::plot_ly(df,
      x=~xvar, y=~yvar, type="scatter", mode="markers",
      marker=list(
        size=10, opacity=0.85,
        color=~color_vals,
        colorscale=list(c(0,"#FF3D00"), c(0.5,"#FFD600"), c(1,"#00C853")),
        colorbar=list(title="Score", tickfont=list(color="#E8E8E8")),
        showscale=TRUE
      ),
      text=~paste0("<b>",symbol,"</b> (", sector,")<br>Score: ",master_score,"<br>Rating: ",rating,"<br>Tier: ",tier),
      hoverinfo="text"
    ) %>%
    plotly::layout(
      title=list(text="<b>Stock Universe — Score Map</b>", font=list(color="#E8E8E8")),
      paper_bgcolor="#0A0A0A", plot_bgcolor="#111111",
      xaxis=list(title=xlabel, color="#999", gridcolor="#1A1A1A"),
      yaxis=list(title=ylabel, color="#999", gridcolor="#1A1A1A"),
      font=list(color="#E8E8E8")
    )
  })

  output$squeeze_tiers_plot <- renderPlotly({
    req(squeeze_filtered())
    df <- squeeze_filtered()
    tier_counts <- table(df$tier)
    tier_df <- data.frame(tier=names(tier_counts), count=as.numeric(tier_counts))
    tier_df <- tier_df[order(tier_df$count, decreasing=TRUE),]
    
    colors <- c(
      "Tier 1: Golden Squeeze"="#FFD700",
      "Tier 2: Golden Cross"="#FF6B00",
      "Tier 3: Squeeze Setup"="#00C853",
      "Tier 4: High Score"="#0080FF",
      "Tier 5: Underdog Watch"="#AA00FF",
      "No Signal"="#333333"
    )
    bar_colors <- sapply(tier_df$tier, function(t) ifelse(t %in% names(colors), colors[t], "#555"))
    
    plotly::plot_ly(tier_df,
      x=~count, y=~reorder(tier,count), type="bar", orientation="h",
      marker=list(color=bar_colors),
      text=~paste(tier,":", count, "stocks"), hoverinfo="text"
    ) %>%
    plotly::layout(
      title=list(text="<b>Signal Tier Distribution</b>", font=list(color="#E8E8E8")),
      paper_bgcolor="#0A0A0A", plot_bgcolor="#111111",
      xaxis=list(title="# Stocks", color="#999", gridcolor="#1A1A1A"),
      yaxis=list(title="", color="#E8E8E8"),
      font=list(color="#E8E8E8"),
      margin=list(l=200)
    )
  })

  output$high_conviction_table <- renderDT({
    req(squeeze_filtered())
    df <- squeeze_filtered() %>%
      filter(tier != "No Signal") %>%
      select(symbol, company, sector, master_score, rating, tier,
             any_of(c("ret_1m","ret_3m","short_float","momentum_score","fundamental_score"))) %>%
      arrange(desc(master_score)) %>%
      head(20)
    
    if ("ret_1m" %in% names(df)) df$ret_1m <- paste0(round(df$ret_1m*100,1),"%")
    if ("ret_3m" %in% names(df)) df$ret_3m <- paste0(round(df$ret_3m*100,1),"%")
    
    datatable(df,
      options=list(pageLength=10, dom="tp", scrollX=TRUE),
      rownames=FALSE, class="display compact"
    ) %>%
    formatStyle("master_score",
      background=styleColorBar(range(df$master_score,na.rm=TRUE), "#FF6B00"),
      backgroundSize="100% 80%", backgroundRepeat="no-repeat", backgroundPosition="center"
    )
  })

  output$short_trend_plot <- renderPlotly({
    req(squeeze_filtered())
    df <- squeeze_filtered()
    trend_col <- if("short_trend" %in% names(df)) df$short_trend else rep("Unknown", nrow(df))
    tc <- table(trend_col)
    
    plotly::plot_ly(
      labels=names(tc), values=as.numeric(tc), type="pie",
      marker=list(colors=c("#FF3D00","#00C853","#FFD600","#666")),
      textinfo="label+percent", hoverinfo="label+value"
    ) %>%
    plotly::layout(
      title=list(text="<b>Short Trend Direction</b>", font=list(color="#E8E8E8")),
      paper_bgcolor="#0A0A0A", font=list(color="#E8E8E8"),
      showlegend=TRUE, legend=list(font=list(color="#E8E8E8"))
    )
  })

  output$squeeze_score_dist <- renderPlotly({
    req(squeeze_filtered())
    df <- squeeze_filtered()
    
    plotly::plot_ly(df, x=~master_score, type="histogram",
      nbinsx=15,
      marker=list(color="#FF6B00", line=list(color="#0A0A0A", width=1))
    ) %>%
    plotly::layout(
      title=list(text="<b>Master Score Distribution</b>", font=list(color="#E8E8E8")),
      paper_bgcolor="#0A0A0A", plot_bgcolor="#111111",
      xaxis=list(title="Master Score", color="#999", gridcolor="#1A1A1A"),
      yaxis=list(title="Count", color="#999", gridcolor="#1A1A1A"),
      font=list(color="#E8E8E8")
    )
  })


  # ── VALIDATION ───────────────────────────────────────────────────────────
  # The point of this panel is that it can show the model losing. Everything
  # is drawn from data/backtest_equity.csv, which is computed walk-forward in
  # R/05_backtest.R: rank on 126 days of PAST data only, hold the top quintile
  # 63 days, net of a 10bp turnover charge.
  eq_stat <- function(series, field) {
    if (is.null(bt_eq_stats) || nrow(bt_eq_stats) == 0) return(NA_real_)
    row <- bt_eq_stats[bt_eq_stats$series == series, , drop = FALSE]
    if (nrow(row) == 0 || !field %in% names(row)) return(NA_real_)
    suppressWarnings(as.numeric(row[[field]][1]))
  }
  # The backtest window, in years, derived once and used everywhere it is
  # described. Three places said "two and a half years" / "2.5 years" about a
  # span that is 2.2 and grows nightly, in sentences whose whole purpose was to
  # state the sample honestly — while val_curve_meta printed the real dates on
  # the same screen.
  bt_window_years <- function() {
    a <- eq_chr("model", "start_date"); b <- eq_chr("model", "end_date")
    if (is.na(a) || is.na(b)) return(NA_real_)
    # as.Date() RAISES on an unparseable string rather than warning, so the
    # suppressWarnings around as.numeric never caught it and a malformed
    # start_date would have taken the panel down instead of returning NA.
    d <- tryCatch(suppressWarnings(as.numeric(as.Date(b) - as.Date(a))),
                  error = function(e) NA_real_)
    if (is.na(d) || d <= 0) NA_real_ else d / 365.25
  }

  # eq_stat coerces to numeric; this is its text sibling, for the few fields
  # that carry names rather than numbers.
  eq_chr <- function(series, field) {
    if (is.null(bt_eq_stats) || nrow(bt_eq_stats) == 0) return(NA_character_)
    row <- bt_eq_stats[bt_eq_stats$series == series, , drop = FALSE]
    if (nrow(row) == 0 || !field %in% names(row)) return(NA_character_)
    as.character(row[[field]][1])
  }
  pct1 <- function(x, sign = FALSE) {
    if (is.na(x)) return("N/A")
    sprintf("%s%.1f%%", if (sign && x > 0) "+" else "", x * 100)
  }
  val_tone <- function(x, good_when_positive = TRUE) {
    if (is.na(x)) return("#666")
    good <- if (good_when_positive) x > 0 else x < 0
    if (good) "#00C853" else "#FF3D00"
  }

  output$val_cagr   <- renderUI(HTML(pct1(eq_stat("model", "cagr"))))
  output$val_bcagr  <- renderUI(HTML(pct1(eq_stat("spy",   "cagr"))))
  # What the score adds ON TOP of simply being in this universe. The universe
  # itself beats the index because it is a list written in 2026 and backtested
  # from 2024, so crediting the model with that gap flatters it.
  output$val_univ <- renderUI(HTML(pct1(eq_stat("univ", "cagr"))))
  output$val_edge <- renderUI({
    m <- eq_stat("model", "cagr"); u <- eq_stat("univ", "cagr")
    x <- if (is.na(m) || is.na(u)) NA_real_ else m - u
    HTML(sprintf("<span style='color:%s'>%s</span>", val_tone(x), pct1(x, sign = TRUE)))
  })
  output$val_beta <- renderUI({
    b <- eq_stat("model", "beta")
    HTML(if (is.na(b)) "N/A" else sprintf("%.2f", b))
  })
  output$val_dd <- renderUI({
    HTML(sprintf("<span style='color:#FF3D00'>%s</span>", pct1(eq_stat("model", "max_drawdown"))))
  })
  output$val_q5 <- renderUI({
    x <- eq_stat("q5", "cagr")
    HTML(if (is.na(x)) "N/A" else sprintf("%.1f%%", x * 100))
  })

  output$val_curve_meta <- renderUI({
    if (is.null(bt_eq_stats) || nrow(bt_eq_stats) == 0) return(HTML("no backtest yet"))
    s <- bt_eq_stats[1, ]
    HTML(sprintf(paste0("%s to %s &nbsp;·&nbsp; %s overlapping rebalance calendars ",
                        "&nbsp;·&nbsp; %s independent holding periods &nbsp;·&nbsp; ",
                        "buy-and-hold, net of %sbp turnover &nbsp;·&nbsp; ",
                        "%s corporate actions neutralised"),
                 s$start_date, s$end_date,
                 if ("phases" %in% names(s)) s$phases else s$tranches,
                 s$n_decisions, s$cost_bps,
                 s$corporate_actions_neutralised))
  })

  output$val_curve <- renderPlotly({
    if (is.null(bt_equity) || nrow(bt_equity) == 0)
      return(no_data("Run R/05_backtest.R to generate the equity curve"))
    d <- bt_equity
    # Log y-axis: over a 2x range a linear axis exaggerates the terminal gap
    # into a fan, when the honest reading is a steady annual edge.
    plot_ly(d) %>%
      add_lines(x = ~date, y = ~model_cum, name = "Model (top quintile)",
                line = list(color = "#FF9E1B", width = 2)) %>%
      add_lines(x = ~date, y = ~spy_cum, name = "S&P 500 (SPY)",
                line = list(color = "#00B8D9", width = 2)) %>%
      add_lines(x = ~date, y = ~q5_cum, name = "Model (bottom quintile)",
                line = list(color = "#777777", width = 1.5, dash = "dot")) %>%
      add_lines(x = ~date, y = ~univ_cum, name = "Universe, no signal",
                line = list(color = "#B388FF", width = 1.5, dash = "dash")) %>%
      layout(xaxis = list(title = ""),
             yaxis = list(title = "Growth of $1", type = "log",
                          tickvals = c(0.8, 1, 1.25, 1.5, 2, 2.5, 3),
                          ticktext = c("$0.80","$1.00","$1.25","$1.50","$2.00","$2.50","$3.00")),
             hovermode = "x", hoverdistance = -1,
             legend = list(orientation = "h", y = -0.08)) %>%
      dk(mb = 30, spike = TRUE)
  })

  output$val_rel <- renderPlotly({
    if (is.null(bt_equity) || nrow(bt_equity) == 0) return(no_data("No equity curve"))
    d <- bt_equity
    plot_ly(d) %>%
      add_lines(x = ~date, y = ~rel_cum, name = "Model / SPY",
                line = list(color = "#FF9E1B", width = 2)) %>%
      layout(xaxis = list(title = ""),
             yaxis = list(title = "Ratio"),
             shapes = list(list(type = "line", x0 = min(d$date), x1 = max(d$date),
                                y0 = 1, y1 = 1, layer = "below",
                                line = list(color = "#555", width = 1, dash = "dash"))),
             showlegend = FALSE, hovermode = "x") %>%
      dk(mt = 10, mb = 30)
  })

  output$val_dd_chart <- renderPlotly({
    if (is.null(bt_equity) || nrow(bt_equity) == 0) return(no_data("No equity curve"))
    d <- bt_equity
    plot_ly(d) %>%
      add_lines(x = ~date, y = ~model_dd, name = "Model",
                line = list(color = "#FF3D00", width = 1.5),
                fill = "tozeroy", fillcolor = "rgba(255,61,0,0.12)") %>%
      add_lines(x = ~date, y = ~spy_dd, name = "S&P 500",
                line = list(color = "#00B8D9", width = 1.5)) %>%
      layout(xaxis = list(title = ""),
             yaxis = list(title = "Drawdown", tickformat = ".0%"),
             legend = list(orientation = "h", y = -0.15), hovermode = "x") %>%
      dk(mt = 10, mb = 30)
  })

  # The distribution the old single-calendar number was drawing one sample from.
  #
  # Plotted against the NO-SIGNAL UNIVERSE, not against the bottom quintile.
  # The axes used to be top-vs-bottom, which measured the quintile spread — a
  # quantity the headline no longer uses, since the page leads with the edge
  # over the universe. It also invited the misreading the statistics review
  # warned about: a cloud of dots above a diagonal reads as "it worked 92% of
  # the time", as though 63 calendars were 63 trials. They are 63 views of the
  # same couple of years, sharing nearly all the same returns, which is
  # why the panel header calls this a range rather than a confidence interval.
  #
  # The diagonal is now the honest null: on it the score added nothing that
  # holding the whole list would not have given you anyway.
  output$val_phases <- renderPlotly({
    if (is.null(bt_phase_sweep) || nrow(bt_phase_sweep) == 0)
      return(no_data("Run R/05_backtest.R to generate the calendar sweep"))
    d <- bt_phase_sweep
    if (!all(c("top", "univ") %in% names(d)))
      return(no_data("Calendar sweep predates the universe comparison"))
    lim <- range(c(d$top, d$univ), na.rm = TRUE)
    pad <- diff(lim) * 0.06
    lim <- c(lim[1] - pad, lim[2] + pad)
    # The composite's own figures on the SAME annualisation the sweep uses.
    # Falling back to `cagr` would put the marker a fifth of a point off the
    # cloud purely by convention, on the one chart whose entire point is that
    # the book sits among the calendars it averages.
    mdl <- eq_stat("model", "composite_top_ann")
    unv <- eq_stat("model", "composite_univ_ann")
    if (is.na(mdl)) mdl <- eq_stat("model", "cagr")
    if (is.na(unv)) unv <- eq_stat("univ",  "cagr")
    plot_ly(d) %>%
      add_lines(x = lim, y = lim, inherit = FALSE, hoverinfo = "skip",
                name = "the score adds nothing on this line",
                line = list(color = "#555", width = 1, dash = "dash")) %>%
      add_markers(x = ~univ, y = ~top, inherit = FALSE,
                  name = "one calendar",
                  marker = list(color = "#FF9E1B", size = 7,
                                line = list(color = "#0A0A0A", width = 1)),
                  text = ~sprintf("start day %d", phase),
                  hovertemplate = paste0("%{text}<br>ranked <b>%{y:.1%}</b>",
                                         "<br>same list, unranked %{x:.1%}<extra></extra>")) %>%
      add_markers(x = unv, y = mdl, inherit = FALSE, name = "the book (all 63)",
                  marker = list(color = "#00C853", size = 13, symbol = "diamond",
                                line = list(color = "#0A0A0A", width = 1)),
                  hovertemplate = paste0("all 63 calendars<br>ranked <b>%{y:.1%}</b>",
                                         "<br>same list, unranked %{x:.1%}<extra></extra>")) %>%
      # Both axes share one range so the diagonal reads at 45 degrees and
      # vertical distance above it IS the edge. That leaves the x data in a
      # narrow band, which is the point: the unranked list barely moves across
      # calendars (sd ~1.9pp) while the ranked book swings about two and a half
      # times as far (sd ~4.7pp). "Five times" was the ratio for the
      # top-minus-bottom spread, not for the top quintile plotted here.
      layout(xaxis = list(title = "Same list, no ranking \u2014 annualised",
                          tickformat = ".0%", range = lim, zeroline = FALSE),
             yaxis = list(title = "Top quintile, annualised",
                          tickformat = ".0%", range = lim, zeroline = FALSE),
             # Clear of the x-axis title, which it used to sit on top of.
             legend = list(orientation = "h", y = -0.30, x = 0)) %>%
      dk(mt = 10, mb = 76)
  })

  output$val_caveats <- renderUI({
    q5x    <- eq_stat("q5", "excess_cagr")
    beta   <- eq_stat("model", "beta")
    m_cagr <- eq_stat("model", "cagr"); b_cagr <- eq_stat("spy", "cagr")
    # The regression intercept, which is what "not explained by market exposure"
    # means — and is already the estimator used for the universe comparison
    # further down. The old `m_cagr - beta * b_cagr` shortcut gave +19.7pp
    # against this +16.6pp, so the page was carrying two definitions of alpha
    # four paragraphs apart.
    beta_adj <- eq_stat("model", "alpha_vs_spy")
    if (is.na(beta_adj) && !is.na(beta) && !is.na(m_cagr) && !is.na(b_cagr))
      beta_adj <- m_cagr - beta * b_cagr
    beta_adj_t <- eq_stat("model", "alpha_vs_spy_t")
    ex_t    <- eq_stat("model", "excess_t")
    ex_t_tr <- eq_stat("model", "excess_t_tranche")
    n_dec   <- eq_stat("model", "n_decisions")
    n_align <- local({
      v <- eq_stat("model", "phases")
      if (is.na(v)) eq_stat("model", "tranches") else v
    })
    u_cagr  <- eq_stat("univ", "cagr")
    u_beta  <- eq_stat("univ", "beta")
    n_ca    <- eq_stat("model", "corporate_actions_neutralised")
    ph_lo   <- eq_stat("model", "phase_model_cagr_min")
    ph_hi   <- eq_stat("model", "phase_model_cagr_max")
    ph_win  <- eq_stat("model", "phase_top_beats_bottom")
    # Against the no-signal universe, which is the comparison this page argues
    # for. The t against the index answers an easier question.
    ed_u    <- eq_stat("model", "edge_vs_univ_cagr")
    ed_u_t  <- eq_stat("model", "edge_vs_univ_t_tranche")
    ed_u_ba <- eq_stat("model", "edge_vs_univ_beta_adj")
    vif_u   <- eq_stat("model", "nw_vif_vs_univ")
    # Ranges, because where the 63-day periods start is as arbitrary as where
    # the rebalance calendar starts, and it moves the t by about as much.
    et_lo   <- eq_stat("model", "excess_t_align_min")
    et_hi   <- eq_stat("model", "excess_t_align_max")
    eu_lo   <- eq_stat("model", "edge_vs_univ_t_align_min")
    eu_hi   <- eq_stat("model", "edge_vs_univ_t_align_max")
    ed_share <- eq_stat("model", "edge_vs_univ_top_block_share")
    ed_jack  <- eq_stat("model", "edge_vs_univ_jack_min")
    # The effect measured on the window the t-statistic actually covers, plus
    # the p-values and the real 5% threshold at this many degrees of freedom.
    ed_u_t2  <- eq_stat("model", "edge_vs_univ_cagr_tested")
    ed_u_p   <- eq_stat("model", "edge_vs_univ_p_tranche")
    ex_p     <- eq_stat("model", "excess_p_tranche")
    df_tr    <- eq_stat("model", "df_tranche")
    t_crit   <- eq_stat("model", "t_crit_95")
    # Same estimator on both legs of the comparison below.
    u_alpha  <- eq_stat("univ", "alpha_vs_spy")
    if (is.na(u_alpha) && !is.na(u_beta) && !is.na(u_cagr) && !is.na(b_cagr))
      u_alpha <- u_cagr - u_beta * b_cagr
    # What share of the universe's gap over the index beta explains.
    #
    # Defined FROM the alpha, so the two halves the sentence prints always sum
    # to the gap it is decomposing. They used to be computed independently --
    # the share from a CAGR shortcut, (u_beta-1)*b_cagr/(u_cagr-b_cagr), and the
    # residual from a regression intercept. Those agree only while the univ
    # alpha column is NA and the shortcut fallback supplies both. The moment the
    # nightly writes the real regression value they diverge: 3.7pp + 8.1pp
    # against a 13.2pp gap leaves 1.4pp in neither printed bucket, and the bold
    # lede flips from "not mainly" to "only partly" on estimator choice alone.
    #
    # The denominator is also a premise, not just a divisor: if the universe did
    # not meaningfully beat the index there is no gap to apportion, and a share
    # taken over a near-zero or negative gap is noise with a percent sign.
    u_gap    <- if (!is.na(u_cagr) && !is.na(b_cagr)) u_cagr - b_cagr else NA_real_
    u_share  <- if (!is.na(u_alpha) && !is.na(u_gap) && u_gap > 0.005)
                  1 - u_alpha / u_gap else NA_real_
    u_share_lede <- if (is.na(u_share)) "partly market exposure"
                    else if (u_share > 0.5)  "mostly market exposure"
                    else if (u_share > 0.33) "only partly market exposure"
                    else if (u_share > 0)    "not mainly market exposure"
                    else                     "not market exposure at all"
    win_yrs  <- bt_window_years()
    spy_dd   <- eq_stat("spy", "max_drawdown")
    q5_beta  <- eq_stat("q5", "beta")
    q5t      <- eq_stat("q5", "excess_t_tranche")
    # How much of the control's win over the index is just carrying more market
    # than the index does. Excess over the index decomposes as
    # alpha + (beta - 1) * market return, so above a beta of one a rising market
    # hands the control a head start before any skill is involved. The q5 row's
    # own alpha_vs_spy is blanked by the backtest, so it is reconstructed here.
    q5_lev_sh <- bt_leverage_share(q5_beta, b_cagr, q5x)
    q5_lev    <- if (is.na(q5_lev_sh)) NA_real_ else q5_lev_sh * q5x
    ex2      <- eq_stat("model", "edge_vs_univ_ex_top2")
    ex2_win  <- eq_stat("model", "edge_vs_univ_ex_top2_win")
    ex2_nm   <- eq_chr("model",  "edge_vs_univ_ex_top2_names")
    # How much a book with NO signal at all moves when you shift the calendar.
    # It is the null band for the scatter above: sensitivity below this is just
    # rebalancing, not the score.
    null_sd  <- if (!is.null(bt_phase_sweep) && nrow(bt_phase_sweep) > 2)
                  sd(bt_phase_sweep$univ, na.rm = TRUE) else NA_real_
    top_sd   <- if (!is.null(bt_phase_sweep) && nrow(bt_phase_sweep) > 2)
                  sd(bt_phase_sweep$top, na.rm = TRUE) else NA_real_

    HTML(paste0(
      "<p><b>How this is built.</b> At each rebalance the score is computed from the previous ",
      "126 trading days only, the top quintile (~39 names) is bought equal-weighted and held ",
      "63 days without intervening trades, then the basket is rebuilt. Weights drift with the ",
      "prices, as they would in a real account. Returns are net of a ",
      eq_stat("model", "cost_bps"),
      " basis point charge on the fraction of the book that actually turns over.</p>",

      "<p><b>Every rebalance calendar, not one of them.</b> A single calendar has to start ",
      "somewhere, and that choice alone moved this page a great deal: because the price window ",
      "rolls, one week of new data used to redraw every basket boundary and could flip the ",
      "bottom quintile above the top. So the book is split across all 63 possible start days — ",
      "a 63rd of capital on each, every one still held a full 63 days — which rebalances a ",
      "63rd of the book daily. That is a strategy you could actually run, and the answer no ",
      "longer depends on which Monday you happened to begin. The chart below shows what the ",
      "old single-calendar number was drawing one sample from.</p>",

      "<p><b>The bottom quintile is the control.</b> If the names the model ranks <i>worst</i> ",
      "also beat the index, the ranking is sorting on market exposure rather than skill. ",
      # The DIAGNOSIS is measured, not assumed.
      #
      # This branch asserted "the score separates high-beta names from low-beta
      # ones at least as much as good from bad" whenever the bottom quintile
      # beat the index. But the betas are in the same row of the same file:
      # 1.33 for the model against 1.30 for the bottom quintile. A spread of
      # 0.03 is not beta-sorting, and the sentence was refuted by a column
      # printed four paragraphs above it. It is also worth saying whether the
      # control's excess clears significance — it does not, at t = 0.30.
      if (!is.na(q5x) && q5x > 0)
        paste0("<span style='color:#FF3D00'>It currently does beat the index, by ",
               sprintf("%.1f", q5x * 100), " points a year",
               if (!is.na(q5t)) sprintf(" (t = %.2f, against the %s bar this page uses below)",
                                        q5t, if (is.na(t_crit)) "conventional" else sprintf("%.2f", t_crit)) else "",
               ". ",
               # Two different questions, and on this data two different
               # answers. The LEVEL of the control's win over the index is
               # mostly leverage; the SPREAD between the quintiles' betas is
               # not. An earlier version of this branch answered the first
               # question with the second, and so denied that the control's
               # 7 points were market exposure while the page concedes exactly
               # that for the universe sixty lines further down.
               # Three bands, because the share is a ratio with the excess in
               # its denominator and genuinely exceeds 1 on this data.
               #
               # The "X of those Y points, leaving Z" wording presupposes X <= Y.
               # It does not hold: the shipped book has (beta - 1) * mkt_cagr =
               # 3.7 points against an excess of 1.7, so the sentence read
               # "accounts for 3.7 of those 1.7 points, leaving about -2.0" --
               # a part larger than the whole and a negative remainder, on the
               # live page. The arithmetic was never wrong; the decomposition is
               # exact and -2.0 is a real number, the amount the ranking gave
               # back against what the leverage alone would have earned. Only
               # the template was wrong, so capping the share at 1 would have
               # deleted a true and unflattering result rather than fixed it.
               # The share > 1 band states that result instead.
               if (!is.na(q5_lev_sh) && q5_lev_sh > 1)
                 paste0("That margin is less than its market exposure alone would have earned: ",
                        "at a beta of ", sprintf("%.2f", q5_beta), " in a market that returned ",
                        sprintf("%.1f%%", b_cagr * 100), " a year, carrying more market than the ",
                        "index is worth ", sprintf("%.1f", q5_lev * 100), " points on its own, ",
                        "against the ", sprintf("%.1f", q5x * 100), " it actually beat the index ",
                        "by — so the ranking itself cost about ",
                        sprintf("%.1f", abs(q5x - q5_lev) * 100),
                        " points. None of this margin is evidence of skill. ")
               else if (!is.na(q5_lev_sh) && q5_lev_sh > 0.5)
                 paste0("Most of that is the market rather than the ranking: at a beta of ",
                        sprintf("%.2f", q5_beta), " in a market that returned ",
                        sprintf("%.1f%%", b_cagr * 100), " a year, carrying more market than the ",
                        "index does accounts for ", sprintf("%.1f", q5_lev * 100), " of those ",
                        sprintf("%.1f", q5x * 100), " points, leaving about ",
                        sprintf("%.1f", (q5x - q5_lev) * 100), ". ")
               else if (!is.na(q5_lev_sh) && q5_lev_sh > 0)
                 paste0("Its beta of ", sprintf("%.2f", q5_beta), " accounts for ",
                        sprintf("%.0f%%", q5_lev_sh * 100), " of that, so most of it is not ",
                        "market exposure. ")
               # A share at or below zero means beta < 1: the market exposure
               # worked AGAINST the control, so the margin is understated rather
               # than inflated. Previously silent, which read as "no comment on
               # leverage" in the one case where leverage favours the ranking.
               else if (!is.na(q5_lev_sh))
                 paste0("Its beta of ", sprintf("%.2f", q5_beta), " is below the index, so ",
                        "market exposure worked against it rather than for it: none of this ",
                        "margin is leverage. ")
               else "",
               if (!is.na(beta) && !is.na(q5_beta) && abs(beta - q5_beta) < 0.15)
                 paste0("The ranking is not sorting on beta — top and bottom run ",
                        sprintf("%.2f", beta), " and ", sprintf("%.2f", q5_beta),
                        " — but both are high-beta, so what the control shows is that this ",
                        "universe rose over the window whatever you held, which is the same ",
                        "point the no-signal line makes below.")
               else if (!is.na(beta) && !is.na(q5_beta))
                 paste0("It is sorting on beta as well: the top quintile runs ",
                        sprintf("%.2f", beta), " against the bottom quintile's ",
                        sprintf("%.2f", q5_beta), ", so on this evidence the score separates ",
                        "high-beta names from low-beta ones as much as good from bad.")
               else "",
               "</span>")
      else
        "It currently underperforms the index, which is the result you want: the ranking separates.",
      "</p>",

      "<p><b>Beta does much of the work.</b> The portfolio carries a beta of ",
      if (is.na(beta)) "N/A" else sprintf("%.2f", beta),
      ", so a rising market alone lifts it above the index. Regressing the daily excess on the ",
      "index, the part market exposure does not explain is ",
      if (is.na(beta_adj)) "N/A" else sprintf("%+.1f%% a year", beta_adj * 100),
      if (is.na(beta_adj_t)) "" else sprintf(" (t = %.1f)", beta_adj_t),
      ", against a headline gap of ",
      if (is.na(m_cagr) || is.na(b_cagr)) "N/A" else sprintf("%+.1f%%", (m_cagr - b_cagr) * 100),
      # Direction derived from beta. The text said "measured against T-bills it
      # would be smaller", which is backwards for a portfolio with beta above
      # one: CAPM alpha is alpha_0 + Rf*(beta - 1), so a positive cash rate
      # makes it LARGER here. At beta 1.33 and Rf 4.3% it is about 1.4pp
      # larger, not smaller.
      ". That figure assumes cash pays nothing; measured against T-bills it would be ",
      if (is.na(beta)) "a little different"
      else if (beta > 1.02) "slightly larger, because the portfolio\u2019s beta exceeds one"
      else if (beta < 0.98) "slightly smaller, because the portfolio\u2019s beta is below one"
      else "much the same, because the portfolio\u2019s beta is close to one",
      ".</p>",

      "<p><b>Much of the edge is the universe, not the score.</b> The purple line holds every ",
      "name equal-weighted with no ranking at all, and it returns ",
      if (is.na(u_cagr)) "N/A" else sprintf("%.1f%% a year", u_cagr * 100),
      " against the index\'s ",
      if (is.na(b_cagr)) "N/A" else sprintf("%.1f%%", b_cagr * 100),
      ". Measured against that baseline rather than the index, the score adds ",
      if (is.na(m_cagr) || is.na(u_cagr)) "N/A" else sprintf("%+.1f points a year", (m_cagr - u_cagr) * 100),
      ", not the ",
      if (is.na(m_cagr) || is.na(b_cagr)) "N/A" else sprintf("%+.1f", (m_cagr - b_cagr) * 100),
      " the index comparison suggests.</p>",

      # Heading derived from the share, because "mostly" is a majority claim.
      # It was fixed text asserting market exposure explains most of the
      # universe gap while the body printed the number that refutes it: beta
      # accounts for about a third, not a majority. The bold lede was arguing
      # against the sentence beneath it.
      #
      # Both sides of the ratio now use the SAME estimator — the regression
      # intercept, for the universe leg as well as the model's. Dividing a
      # cagr-minus-beta shortcut by a regression intercept moved the printed
      # share by five points for no reason a reader could see.
      "<p><b>That universe gap is ", u_share_lede, ".</b> An earlier version of this page ",
      "called it survivorship. Measuring it says otherwise: the no-signal universe carries a ",
      "beta of ",
      if (is.na(u_beta)) "N/A" else sprintf("%.2f", u_beta),
      ", which accounts for ",
      if (is.na(u_share) || is.na(u_gap)) "an amount this window cannot pin down"
      else if (u_share <= 0)
        sprintf("none of its %+.1f-point gap over the index \u2014 the gap is larger than beta alone would give",
                u_gap * 100)
      else sprintf("%.0f%% of its %+.1f-point gap over the index", u_share * 100, u_gap * 100),
      ". The part the market does not explain is ",
      if (is.na(u_alpha)) "N/A" else sprintf("%+.1f points a year", u_alpha * 100),
      ". That is not a small number, and an earlier version of this paragraph called it ",
      "“only”. Set it beside the thing it is the control for: the score’s own ",
      "beta-adjusted edge over this same list is ",
      if (is.na(ed_u_ba)) "N/A" else sprintf("%+.1f points", ed_u_ba * 100),
      ". So picking the list contributed roughly ",
      # A negative ranking edge is not parity. Widening this guard from == 0 to
      # <= 0 replaced a visibly broken percentage with a calm assertion that the
      # two contributions are comparable, printed straight after the two figures
      # that refute it. The edge is not distinguishable from zero on this page's
      # own test, so the sign flip is in range.
      if (!is.na(ed_u_ba) && ed_u_ba <= 0)
        "more than the ranking did, which contributed nothing at all,"
      else if (is.na(u_alpha) || is.na(ed_u_ba))
        "as much as" else
        sprintf("%.0f%% as much as", 100 * u_alpha / ed_u_ba),
      " ranking it did, and the list was picked with hindsight while the ranking was not. ",
      "The reason is visible in the ticker list\'s own history: 145 of the names were added in ",
      "August 2026 and are smaller and more volatile, while the 50 tracked before that ",
      "returned no more than the index did \u2014 measured once, in September 2026, when both ",
      "came out within a tenth of a point of each other. The index leg of that comparison now ",
      "reads ",
      if (is.na(b_cagr)) "N/A" else sprintf("%.1f%% a year", b_cagr * 100),
      "; the cohort figure is not recomputed nightly, so treat it as a dated observation ",
      "rather than a current one. Adding those names raised the universe\'s beta, and a rising ",
      "market did the rest.</p>",

      "<p><b>Survivorship was introduced deliberately, and it cannot be bounded.</b> An earlier ",
      "version of this paragraph said no name had ever been removed from the list, which made ",
      "the bias sound like an oversight. The commit that built the list says otherwise: when it ",
      "was assembled in August 2026, <b>15 candidates were dropped for being delisted or lacking ",
      "history</b>. That is a survival filter, applied once, with full knowledge of who had ",
      "survived — and then every number above was computed by running that list backwards from ",
      "2024. The companies that failed in between were removed from the sample before the sample ",
      "was measured, and they are missing from the controls as much as from the model, so the ",
      "no-signal universe is no defence against this one.</p>",

      "<p>How much is it worth? The honest answer is that nobody can say from this repository. ",
      "The 15 names were filtered out before they were ever written to a file, so they are not ",
      "recoverable from the commit history — there is no list to go and price. Bounding it would ",
      "need point-in-time index membership, which this pipeline does not have and would have to ",
      "be bought. What can be said is the direction: it flatters every figure on this page, ",
      "including the controls, and it is the one caveat here with no measurement attached.</p>",

      "<p><b>What this cannot prove.</b> The significance test uses the most recent ",
      if (is.na(n_dec)) "N/A" else sprintf("%.0f", n_dec),
      " complete 63-day holding periods, over which the score beat the no-signal universe by ",
      if (is.na(ed_u_t2)) "N/A" else sprintf("%+.1f points a year", ed_u_t2 * 100),
      " — that is the figure the statistic below tests, and it is quoted here rather than the ",
      "headline because the two cover slightly different windows. That gives ",
      if (is.na(ed_u_t)) "N/A" else sprintf("t = %.2f", ed_u_t),
      " on ", if (is.na(df_tr)) "N/A" else sprintf("%.0f", df_tr),
      " degrees of freedom, so ",
      if (is.na(ed_u_p)) "N/A" else sprintf("<b>p = %.2f</b>", ed_u_p),
      ". At this sample size the 5% threshold is t = ",
      if (is.na(t_crit)) "N/A" else sprintf("%.2f", t_crit),
      ", not 2. Against the index — the easier comparison — the same test gives ",
      if (is.na(ex_t_tr)) "N/A" else sprintf("t = %.2f, p = %.2f", ex_t_tr, ex_p),
      ". Neither clears it. On the question this page is actually asking, the answer is not ",
      "distinguishable from luck.</p>",

      "<p><b>Nor does any other way of cutting it.</b> Where you start counting those periods ",
      "is itself an arbitrary choice, so it is worth sweeping. Against the universe the ",
      "t-statistic runs ",
      if (is.na(eu_lo)) "N/A" else sprintf("%.1f to %.1f", eu_lo, eu_hi),
      # "under none of them" was an unguarded absolute about a range the
      # pipeline recomputes and prints in the same clause, and it was measured
      # against 2 -- the bar this page argues four paragraphs earlier is the
      # wrong one at this sample size.
      if (is.na(n_align)) " across every alignment" else sprintf(" across all %.0f alignments", n_align),
      local({
        bar <- if (is.na(t_crit)) 2 else t_crit
        lab <- sprintf("%.2f", bar)
        if (is.na(eu_hi)) paste0(" and cannot be compared with the ", lab, " bar")
        else if (eu_hi < bar) paste0(" and reaches ", lab, " under none of them")
        else if (is.na(eu_lo) || eu_lo < bar) paste0(" and reaches ", lab, " under some of them")
        else paste0(" and clears ", lab, " under all of them")
      }),
      ". Against the index it runs ",
      if (is.na(et_lo)) "N/A" else sprintf("%.1f to %.1f", et_lo, et_hi),
      " — wide enough that a single chosen alignment could be made to say almost anything, ",
      "which is why the range is printed instead of a pick.</p>",

      "<p><b>And one quarter is doing most of it.</b> There are only ",
      if (is.na(n_dec)) "N/A" else sprintf("%.0f", n_dec),
      " independent 63-day periods in this sample. The single best of them accounts for ",
      if (is.na(ed_share)) "N/A" else sprintf("%.0f%%", ed_share * 100),
      " of the entire edge over the universe; drop the most favourable one and the average ",
      "period falls to ",
      if (is.na(ed_jack)) "N/A" else sprintf("%+.1f%%", ed_jack * 100),
      if (is.na(n_dec)) ". A result that rests on one period out of a handful "
      else sprintf(". A result that rests on one quarter out of %.0f ", n_dec),
      "is a result you should expect to move.</p>",

      "<p><b>One correction.</b> An earlier version of this page said the daily t-statistic ",
      "was inflated because it “counts every day as separate evidence when each 63-day hold ",
      "is one decision”. That was wrong, and an adversarial review of this page caught it. ",
      "Holding the same names does not make today’s return predict tomorrow’s, and for ",
      "independent daily returns the two statistics are the same number. Measured here, the ",
      "daily series has essentially no autocorrelation, and the Newey-West variance inflation ",
      "comes out around ",
      if (is.na(vif_u)) "N/A" else sprintf("%.1f", vif_u),
      " against the universe — near one on any bandwidth, where an eightfold inflation of the ",
      "t would have needed roughly sixty. (The exact figure drifts with the bandwidth you ",
      "choose, which is why it is quoted loosely here; the point is the order of magnitude, ",
      "not the second decimal.) The per-period figure comes out close to the daily one rather ",
      "than eight times smaller. The real limit is simply the sample: ",
      if (is.na(win_yrs)) "a short one" else sprintf("%.1f years", win_yrs), ".</p>",

      "<p><b>",
      # The heading and the closing sentence BOTH have to follow the measured
      # direction. They were written as fixed text on a night when removing the
      # two names raised the edge, and four days later it lowered it instead —
      # leaving the page asserting they were "a headwind" directly underneath
      # numbers showing the opposite. Anything stated here is derived now.
      if (is.na(ex2) || is.na(ed_u)) "Without the two biggest winners."
      else if (ex2 >= ed_u) "It is not resting on the two moonshots."
      else "Part of it is the two moonshots.",
      "</b> This candidate list was not assembled ",
      # Was "the two largest total returns in the whole file are among them",
      # which overstated it: QBTS is in that 68-name small-cap block, but HOOD
      # is in the 77-name mid-cap one. The hindsight point stands for the whole
      # list — every tier was picked in August 2026 — so it is made about the
      # list rather than about one block it does not fit.
      "neutrally: every name in it was chosen in August 2026, with full hindsight, and 68 of ",
      "the 195 sit in a block whose own comment says they exist to make the small-cap screen ",
      # The runner-up's tier was typed, and is wrong today: both of the two
      # largest total returns sit in that same block. It is the assertion this
      # change deleted from R/05_backtest.R for rotating nightly, left standing
      # in the prose, so it is simply dropped rather than re-typed.
      "meaningful. The largest total return in the whole file is in that block. ",
      "Because the figure above is the ",
      "model minus its own universe, those names sit on both sides of the subtraction, so which ",
      "side they move more has to be measured rather than argued. Deleting ",
      if (is.na(ex2_nm)) "the two biggest winners" else ex2_nm,
      " outright ",
      if (is.na(ex2) || is.na(ed_u)) "does not change the conclusion" else
        sprintf("moves the edge from %+.1f to %+.1f points a year", ed_u * 100, ex2 * 100),
      if (is.na(ex2) || is.na(ed_u)) "" else if (ex2 >= ed_u)
        " — it goes up, because those names inflate the no-signal control more than they flatter the model"
      else
        " — it goes down, so some of the edge genuinely is those two names",
      if (is.na(ex2_win)) "" else
        sprintf(", and the top quintile then beats the bottom on %.0f%% of calendars", ex2_win * 100),
      ". ",
      if (is.na(ex2) || is.na(ed_u)) "" else if (ex2 >= ed_u)
        "The result is carrying those two as a headwind, not standing on them."
      else
        sprintf(paste0("What is left without them, %+.1f points a year, is the part that does ",
                       "not depend on the single best outcome in a list chosen after the fact."),
                ex2 * 100),
      " This is re-measured every night rather than asserted once — and it has already ",
      "changed sign once, which is the reason it is measured rather than claimed.</p>",

      "<p><b>And the calendars still disagree.</b> The individual calendars disagree sharply — the ",
      "top quintile runs from ",
      if (is.na(ph_lo)) "N/A" else sprintf("%.0f%% to %.0f%% a year", ph_lo * 100, ph_hi * 100),
      " depending only on which day you start, and the top quintile beats the bottom in ",
      if (is.na(ph_win)) "N/A" else sprintf("%.0f%% of them", ph_win * 100),
      ". That spread is the honest measure of how much this rests on an arbitrary choice; it ",
      "is not a confidence interval, because all 63 calendars trade nearly the same returns. ",
      "For scale, a book with no signal in it at all — the purple line, holding every name — ",
      "still swings ",
      if (is.na(null_sd)) "N/A" else sprintf("%.1f points", null_sd * 100),
      " across the same calendars simply from rebalancing on different days, against ",
      if (is.na(top_sd)) "N/A" else sprintf("%.1f points", top_sd * 100),
      " for the ranked book. Some of that scatter is the calendar, not the score. ",
      # Derived. This was fixed text about a quantity the pipeline recomputes,
      # sitting in the list of things the page concedes it cannot rule out —
      # where a silently false concession is the worst kind. It holds today by
      # 1.0pp.
      # The branch tests what the sentence PRINTS, not the unrounded value.
      # Testing spy_dd against -0.20 while printing it to zero decimals left a
      # half-point band in which the page read "the deepest drawdown is -20%,
      # so there is no bear market in it" -- contradicting, in one clause, the
      # 20% convention it was applying.
      if (is.na(spy_dd)) "The index drawdown for this window is not available, "
      else if (round(spy_dd * 100) > -20)
        sprintf("The index's deepest drawdown in the window is %.0f%%, so there is no bear market in it, ",
                spy_dd * 100)
      else
        sprintf("The window now contains a %.0f%% index drawdown, so it does include a bear market, ",
                spy_dd * 100),
      "and the formation and holding periods were ",
      "chosen after trying several, with no multiple-testing penalty applied.</p>",

      "<p><b>Data note.</b> Prices are Yahoo\'s raw close, never adjusted backwards for splits, ",
      "so a reverse split would otherwise arrive as a fake one-day gain of several hundred ",
      "percent. Such bars are identified by their signature — price and share volume moving in ",
      "opposite directions, which no news event does — and set to zero, since a split preserves ",
      "the value of a position. ",
      if (!is.na(n_ca) && n_ca > 0)
        paste0(sprintf("%.0f", n_ca), " bars in this window were treated that way. ")
      else
        "No bars in this window required it. ",
      "Genuine large moves are left alone: an earlier version of this filter used a plain 50% ",
      "threshold and deleted real catalysts, which cost the model about 4 points a year when ",
      "that was measured at the time of the change. Nothing in the nightly output recomputes ",
      # The clause here asserted that the filter neutralises no bars, which the
      # same paragraph derives from n_ca six lines above -- so whenever n_ca
      # went above zero the page said both in one breath.
      "it, so it is history rather than a live figure. ",
      "The same unadjusted prices still feed the momentum scores on the other tabs.</p>"
    ))
  })
  # The tab panes are plain divs toggled with a CSS class, so Shiny is never
  # told an output became visible and leaves it suspended — it renders nothing
  # and the panel looks broken while the server is perfectly healthy. That has
  # now caused three separate bugs, each patched by adding one more name to a
  # hand-maintained list: the Deep Dive tab, the live news wire, and the
  # earnings calendar. Cover every output instead of remembering to add the
  # next one. The explicit calls above are left in place as documentation of
  # which panels were hit.
  for (nm in names(outputOptions(output))) {
    try(outputOptions(output, nm, suspendWhenHidden = FALSE), silent = TRUE)
  }
}

shinyApp(ui=ui, server=server)
