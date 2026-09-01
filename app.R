# =============================================================================
# NICU Fluid / Electrolyte / Nutrition calculator 
#
# Each regimen (current/proposed) is a self-contained Shiny module (so the two columns' dynamic
# input IDs don't collide). Weight is shared. A comparison table shows Current | Proposed | Change for every output.
# 
# Edit fluid/feed values in  data/fluids.csv then run convert_fluids_to_yaml.R
# =============================================================================

library(shiny)
library(bslib)

`%||%` <- function(a, b) if (is.null(a) || (length(a) == 1 && is.na(a))) b else a

# Hard lock against negative entries: if a numeric input goes below 0, reset it
# to 0 immediately
clamp_nonneg <- function(input, session, id) {
  observeEvent(input[[id]], {
    v <- input[[id]]
    if (!is.null(v) && !is.na(v) && v < 0)
      updateNumericInput(session, id, value = 0)
  }, ignoreInit = TRUE)
}

source("R/calc.R")
FLUIDS <- load_fluids("data/fluids.yaml")

# Dropdown choices grouped by category
fluid_choices <- local({
  cats <- c(enteral = "Enteral feeds", ivn = "IVN", lipid = "Lipid",
            dextrose = "Dextrose", saline = "Saline", infusion = "Infusions",
            blood = "Blood products")
  out <- list()
  for (cat in names(cats)) {
    sub <- FLUIDS[FLUIDS$category == cat, ]
    if (nrow(sub)) out[[cats[[cat]]]] <- setNames(sub$id, sub$label)
  }
  out
})

ivn_defaults <- as.list(FLUIDS[FLUIDS$id == "ivn_std", ])
MODE_CHOICES <- c("mL/hr" = "ml_hr", "mL/kg/day" = "ml_kg_day")
# Lipid and IVN can also be charted by macronutrient dose (g/kg/day): lipid for a
# lipid bag, amino acids for IVN.
MACRO_MODE_CHOICES <- c(MODE_CHOICES, "g/kg/day" = "g_kg_day")
# Enteral feeds can also be entered as a per-feed volume given x-hourly
FEED_MODE_CHOICES <- c(MODE_CHOICES, "mL Q2H" = "ml_2hrly",
                       "mL Q3H" = "ml_3hrly", "mL Q4H" = "ml_4hrly")
FLUSH_ID <- "saline_flush"   # entered in mL/24 hr only

fluid_category <- function(id) {
  if (is.null(id) || is.na(id) || id == "") return(NA_character_)
  FLUIDS$category[match(id, FLUIDS$id)]
}

# Rate units offered for a given fluid: the flush uses mL/24 hr only; blood
# products use a per-kg transfusion dose (mL/kg) only; enteral feeds add
# per-feed x-hourly volumes; lipid/IVN add a g/kg/day macro dose; everything
# else uses mL/hr or mL/kg/day
mode_choices <- function(fluid) {
  cat <- fluid_category(fluid)
  if (identical(fluid, FLUSH_ID)) return(c("mL/24 hr" = "ml_24hr"))
  if (isTRUE(cat == "blood")) return(c("mL/kg" = "ml_kg"))
  if (identical(cat, "enteral")) return(FEED_MODE_CHOICES)
  if (isTRUE(cat %in% c("lipid", "ivn"))) return(MACRO_MODE_CHOICES)
  MODE_CHOICES
}

# Which choice-set a fluid maps to (used to detect when a fluid change needs the
# rate-unit dropdown rebuilt)
mode_kind <- function(fluid) {
  cat <- fluid_category(fluid)
  if (identical(fluid, FLUSH_ID)) "flush"
  else if (isTRUE(cat == "blood")) "blood"
  else if (identical(cat, "enteral")) "enteral"
  else if (isTRUE(cat %in% c("lipid", "ivn"))) "macro"
  else "std"
}

# Human-readable unit label for every rate mode (used in the text summary)
ALL_MODE_LABELS <- c(ml_hr = "mL/hr", ml_kg_day = "mL/kg/day",
                     ml_kg = "mL/kg", g_kg_day = "g/kg/day",
                     ml_2hrly = "mL Q2H", ml_3hrly = "mL Q3H",
                     ml_4hrly = "mL Q4H", ml_24hr = "mL/24 hr")

# Units the notes summary ALWAYS reports for a fluid, regardless of the unit it
# was charted in (keyed by fluid category). IVN/lipid get mL/hr, g/kg/day and
# mL/kg/day; dextrose, saline and sodium-acetate infusions get mL/hr and
# mL/kg/day. Special cases handled in format_orders: the medication flush gets
# mL/24 hr + mL/kg/day; enteral feeds keep their charted unit and add mL/kg/day;
# blood keeps its charted unit only.
SUMMARY_UNITS <- list(
  ivn      = c("ml_hr", "g_kg_day", "ml_kg_day"),
  lipid    = c("ml_hr", "g_kg_day", "ml_kg_day"),
  dextrose = c("ml_hr", "ml_kg_day"),
  saline   = c("ml_hr", "ml_kg_day"),
  infusion = c("ml_hr", "ml_kg_day")
)

# Round to `dp` then drop trailing zeros (and any dangling decimal point), e.g.
# 4.0 -> "4", 10.80 -> "10.8", 193 -> "193". Keeps the summary free of "x.0".
fmt_trim <- function(x, dp) {
  s <- formatC(round(x, dp), format = "f", digits = dp)
  if (grepl("\\.", s)) { s <- sub("0+$", "", s); s <- sub("\\.$", "", s) }
  s
}

# Compact number for regimen amounts: up to 2 dp, no trailing zeros (6.90 -> 6.9)
num_str <- function(x) {
  if (is.null(x) || is.na(x)) return("0")
  fmt_trim(x, 2)
}

# g/100mL of the macronutrient behind a g/kg/day figure, for the summary. IVN
# uses the (editable) charted amino-acid %, lipid its fixed lipid %; everything
# else has no characteristic macro (NA).
summary_macro_density <- function(fid, ivn_aa = NA_real_) {
  if (identical(fluid_category(fid), "ivn")) return(ivn_aa)
  comp <- FLUIDS[FLUIDS$id == fid, ]
  if (nrow(comp) == 0) return(NA_real_)
  macro_g_100ml(comp[1, ])
}

# Render a regimen's order rows as Markdown bullet lines for the summary. Each
# fluid is reported in the units that are standard for it (see SUMMARY_UNITS),
# converting from whatever unit it was charted in; feeds keep their charted unit
# and add mL/kg/day; anything else (blood) keeps only its charted unit.
# `ivn_aa` is the regimen's editable IVN amino-acid % (for IVN g/kg/day).
format_orders <- function(orders, weight_kg, ivn_aa = NA_real_) {
  if (is.null(orders) || nrow(orders) == 0) return("- (none)")
  rows <- orders[!is.na(orders$fluid_id) & orders$fluid_id != "", , drop = FALSE]
  if (nrow(rows) == 0) return("- (none)")
  lines <- vapply(seq_len(nrow(rows)), function(i) {
    fid  <- rows$fluid_id[i]
    lab  <- FLUIDS$label[match(fid, FLUIDS$id)]
    mode <- rows$mode[i]
    cat  <- fluid_category(fid)
    # The medication flush is charted in mL/24 hr; report it that way plus
    # mL/kg/day (not mL/hr like the other salines).
    modes <- if (identical(fid, FLUSH_ID)) c("ml_24hr", "ml_kg_day")
             else SUMMARY_UNITS[[cat %||% ""]]
    if (is.null(modes))
      modes <- if (identical(cat, "enteral")) unique(c(mode, "ml_kg_day")) else mode
    g100   <- summary_macro_density(fid, ivn_aa)
    ml_day <- to_ml_day(rows$value[i], mode, weight_kg, 24, g100)
    if (is.na(ml_day)) ml_day <- 0
    parts <- vapply(modes, function(md) {
      v <- from_ml_day(ml_day, md, weight_kg, g100)
      sprintf("%s %s", num_str(v), ALL_MODE_LABELS[[md]] %||% md)
    }, character(1))
    sprintf("- %s: %s", lab, paste(parts, collapse = ", "))
  }, character(1))
  paste(lines, collapse = "\n")
}

# each column starts empty with no rows awaiting user input
SEED_ROWS <- data.frame(
  fluid_id = character(0), mode = character(0), value = numeric(0),
  stringsAsFactors = FALSE)

# Default IVN bag composition (used to reset the editable fields)
DEFAULT_IVN <- list(
  na = ivn_defaults$na_mmol_l, k = ivn_defaults$k_mmol_l, cl = ivn_defaults$cl_mmol_l,
  po = ivn_defaults$po4_mmol_l, ca = ivn_defaults$ca_mmol_l,
  aa = ivn_defaults$protein_g_100ml, glu = ivn_defaults$glucose_g_100ml)

# Outputs shown in the comparison table
METRICS <- list(
  list(key = "tfi_ml_kg_day", name = "TFI",          unit = "mL/kg/d",   dp = 0,
       line_key = "ml_kg_day"),
  # Rate excludes blood products (one-off transfusions, not a running rate);
  # they still count toward TFI and the fluid-balance input volume
  list(key = "ml_day_ex_blood", name = "Rate",       unit = "mL/hr",     dp = 1,
       line_key = "ml_day", transform = function(x) x / 24),
  list(key = "gur_mg_kg_min", name = "GUR",          unit = "mg/kg/min", dp = 1),
  list(key = "protein_g_kg",  name = "Protein",      unit = "g/kg/d",    dp = 1),
  list(key = "lipid_g_kg",    name = "Lipid",        unit = "g/kg/d",    dp = 1),
  list(key = "na_mmol_kg",    name = "Sodium",       unit = "mmol/kg/d", dp = 1),
  list(key = "cl_mmol_kg",    name = "Chloride",     unit = "mmol/kg/d", dp = 1),
  list(key = "k_mmol_kg",     name = "Potassium",    unit = "mmol/kg/d", dp = 1),
  list(key = "ca_mmol_kg",    name = "Calcium",      unit = "mmol/kg/d", dp = 1),
  list(key = "po4_mmol_kg",   name = "Phosphate",    unit = "mmol/kg/d", dp = 1),
  list(key = "energy_kj_kg",  name = "Energy",       unit = "kJ/kg/d",   dp = 0)
)

# Choices for the show/hide outputs picker: label -> metric key.
METRIC_CHOICES <- setNames(vapply(METRICS, `[[`, "", "key"),
                           vapply(METRICS, `[[`, "", "name"))

# Outputs ticked by default (on startup and via the picker): TFI, Rate, GUR,
# Protein, Lipid. Users can add the rest via the Choose outputs button.
DEFAULT_METRICS <- c("tfi_ml_kg_day", "ml_day_ex_blood", "gur_mg_kg_min",
                     "protein_g_kg", "lipid_g_kg")

# One editable order row 
order_row_ui <- function(ns, id, fluid = NULL, mode = "ml_hr", value = 0) {
  div(
    id = ns(paste0("rowdiv_", id)), class = "order-row",
    fluidRow(
      column(5, selectInput(ns(paste0("fluid_", id)), NULL, choices = fluid_choices,
                            selected = fluid, width = "100%", selectize = FALSE)),
      column(3, selectInput(ns(paste0("mode_", id)), NULL, choices = mode_choices(fluid),
                            selected = mode, width = "100%", selectize = FALSE)),
      column(3, numericInput(ns(paste0("value_", id)), NULL, value = value,
                            min = 0, step = 0.1, width = "100%")),
      column(1, actionButton(ns(paste0("rm_", id)), "✕",
                            class = "btn-sm btn-outline-danger"))
    )
  )
}

# =============================== Regimen module ==============================
regimen_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "order-header",
        fluidRow(column(5, "Fluid / feed"), column(3, "Rate"),
                 column(3, "Amount"), column(1, ""))),
    div(id = ns("orders_container")),
    uiOutput(ns("dup_warning")),
    accordion(
      class = "mt-2",
      open = FALSE,
      accordion_panel(
        "IVN bag composition (editable)",
        helpText("Applies to any IVN row in this regimen."),
        fluidRow(
          column(6, numericInput(ns("ivn_na"), "Na (mmol/L)", ivn_defaults$na_mmol_l, min = 0, step = 1)),
          column(6, numericInput(ns("ivn_k"),  "K (mmol/L)",  ivn_defaults$k_mmol_l,  min = 0, step = 1))
        ),
        fluidRow(
          column(6, numericInput(ns("ivn_cl"), "Cl (mmol/L)", ivn_defaults$cl_mmol_l, min = 0, step = 1)),
          column(6, numericInput(ns("ivn_ca"), "Ca (mmol/L)", ivn_defaults$ca_mmol_l, min = 0, step = 0.5))
        ),
        fluidRow(
          column(6, numericInput(ns("ivn_po"), "Phosphate (mmol/L)", ivn_defaults$po4_mmol_l, min = 0, step = 0.5))
        ),
        fluidRow(
          column(6, numericInput(ns("ivn_aa"),  "Amino acids (%)", ivn_defaults$protein_g_100ml, min = 0, step = 0.1)),
          column(6, numericInput(ns("ivn_glu"), "Glucose (%)",     ivn_defaults$glucose_g_100ml, min = 0, step = 0.5))
        )
      )
    )
  )
}

regimen_server <- function(id, weight, fluids, seed = SEED_ROWS) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    rv <- reactiveValues(ids = character(0))
    next_id <- local({ n <- 0L; function() { n <<- n + 1L; as.character(n) } })
    prev_mode  <- new.env(parent = emptyenv())  # last-seen unit per row id
    prev_fluid <- new.env(parent = emptyenv())  # last-seen fluid per row id

    # Macro density (g/100mL) backing a g/kg/day order in this row, honouring the
    # editable IVN bag. NA when the current fluid has no charted macro.
    row_macro_density <- function(rid) {
      fid <- input[[paste0("fluid_", rid)]]
      if (is.null(fid) || is.na(fid) || fid == "") return(NA_real_)
      comp <- if (identical(fid, "ivn_std")) ivn_override() else fluids[fluids$id == fid, ]
      if (nrow(comp) == 0) return(NA_real_)
      macro_g_100ml(comp[1, ])
    }

    add_row <- function(fluid, mode, value) {
      rid <- next_id()
      prev_mode[[rid]]  <- mode
      prev_fluid[[rid]] <- fluid
      insertUI(paste0("#", ns("orders_container")), "beforeEnd",
               order_row_ui(ns, rid, fluid, mode, value))
      observeEvent(input[[paste0("rm_", rid)]], {
        removeUI(paste0("#", ns(paste0("rowdiv_", rid))))
        rv$ids <- setdiff(rv$ids, rid)
      }, once = TRUE, ignoreInit = TRUE)

      clamp_nonneg(input, session, paste0("value_", rid))   # no negative rates

      # Switching units (mL/hr <-> mL/kg/day <-> mL/24 hr) auto-converts the rate
      # to the equivalent value: convert the old value to mL/day, then to the new unit
      observeEvent(input[[paste0("mode_", rid)]], {
        new_mode <- input[[paste0("mode_", rid)]]
        old_mode <- prev_mode[[rid]]
        prev_mode[[rid]] <- new_mode
        if (is.null(old_mode) || identical(old_mode, new_mode)) return()
        val <- input[[paste0("value_", rid)]]
        w   <- weight()
        if (is.null(val) || is.na(val)) return()
        needs_w <- any(c("ml_kg_day", "ml_kg", "g_kg_day") %in% c(old_mode, new_mode))
        if (needs_w && (is.null(w) || is.na(w) || w <= 0)) return()
        # g/kg/day conversions need the fluid's macro density; skip (leave the
        # value as-is) if it is unavailable rather than blanking the field.
        g100 <- row_macro_density(rid)
        if (("g_kg_day" %in% c(old_mode, new_mode)) && (is.na(g100) || g100 <= 0)) return()
        ml_day    <- to_ml_day(val, old_mode, w, 24, g100)
        converted <- from_ml_day(ml_day, new_mode, w, g100)
        if (is.na(converted)) return()
        dp <- if (new_mode == "ml_hr") 2 else 1
        updateNumericInput(session, paste0("value_", rid), value = round(converted, dp))
      }, ignoreInit = TRUE)

      # The rate-unit dropdown depends on the fluid: the flush is mL/24 hr
      # only, blood products are mL/kg only,
      # enteral feeds add per-feed x-hourly volumes, everything else uses
      # mL/hr or mL/kg/day. Rebuild it only when the fluid moves between these
      # groups, keeping the current unit if it is still valid (otherwise the new
      # default unit triggers the mode observer above, converting the value).
      observeEvent(input[[paste0("fluid_", rid)]], {
        new_f    <- input[[paste0("fluid_", rid)]]
        old_kind <- mode_kind(prev_fluid[[rid]])
        new_kind <- mode_kind(new_f)
        prev_fluid[[rid]] <- new_f
        if (identical(old_kind, new_kind)) return()
        choices  <- mode_choices(new_f)
        cur_mode <- input[[paste0("mode_", rid)]]
        new_mode <- if (!is.null(cur_mode) && cur_mode %in% choices) cur_mode else choices[[1]]
        updateSelectInput(session, paste0("mode_", rid),
                          choices = choices, selected = new_mode)
      }, ignoreInit = TRUE)

      rv$ids <- c(rv$ids, rid)
    }

    # Replace all rows with a given set (used by Copy Current -> Proposed)
    load_rows <- function(df, ivn = NULL) {
      for (rid in rv$ids) removeUI(paste0("#", ns(paste0("rowdiv_", rid))))
      rv$ids <- character(0)
      if (!is.null(df) && nrow(df) > 0)
        for (i in seq_len(nrow(df))) add_row(df$fluid_id[i], df$mode[i], df$value[i])
      if (!is.null(ivn)) {
        updateNumericInput(session, "ivn_na",  value = ivn$na)
        updateNumericInput(session, "ivn_k",   value = ivn$k)
        updateNumericInput(session, "ivn_cl",  value = ivn$cl)
        updateNumericInput(session, "ivn_po",  value = ivn$po)
        updateNumericInput(session, "ivn_ca",  value = ivn$ca)
        updateNumericInput(session, "ivn_aa",  value = ivn$aa)
        updateNumericInput(session, "ivn_glu", value = ivn$glu)
      }
    }

    observeEvent(TRUE, {
      for (i in seq_len(nrow(seed))) add_row(seed$fluid_id[i], seed$mode[i], seed$value[i])
    }, once = TRUE)

    observeEvent(input$add, add_row("glu10", "ml_hr", 0))

    # No negative IVN composition values
    for (f in c("ivn_na", "ivn_k", "ivn_cl", "ivn_po", "ivn_ca", "ivn_aa", "ivn_glu"))
      clamp_nonneg(input, session, f)

    ivn_values <- reactive(list(
      na = input$ivn_na, k = input$ivn_k, cl = input$ivn_cl, po = input$ivn_po,
      ca = input$ivn_ca, aa = input$ivn_aa, glu = input$ivn_glu))

    ivn_override <- reactive({
      row <- fluids[fluids$id == "ivn_std", ]
      v <- ivn_values()
      row$na_mmol_l       <- v$na  %||% row$na_mmol_l
      row$k_mmol_l        <- v$k   %||% row$k_mmol_l
      row$cl_mmol_l       <- v$cl  %||% row$cl_mmol_l
      row$po4_mmol_l      <- v$po  %||% row$po4_mmol_l
      row$ca_mmol_l       <- v$ca  %||% row$ca_mmol_l
      row$protein_g_100ml <- v$aa  %||% row$protein_g_100ml
      row$glucose_g_100ml <- v$glu %||% row$glucose_g_100ml
      row
    })

    orders <- reactive({
      ids <- rv$ids
      if (length(ids) == 0) return(NULL)
      do.call(rbind.data.frame, lapply(ids, function(rid) {
        data.frame(
          fluid_id = input[[paste0("fluid_", rid)]] %||% NA_character_,
          value    = input[[paste0("value_", rid)]] %||% 0,
          mode     = input[[paste0("mode_", rid)]]  %||% "ml_hr",
          stringsAsFactors = FALSE)
      }))
    })

    result <- reactive({
      w <- weight()
      req(is.numeric(w), w > 0)
      compute_regimen(orders(), fluids, weight_kg = w,
                      overrides = list(ivn_std = ivn_override()))
    })

    # Soft warning: same fluid/feed entered on more than one row in this column
    output$dup_warning <- renderUI({
      o <- orders()
      if (is.null(o) || nrow(o) == 0) return(NULL)
      ids <- o$fluid_id[!is.na(o$fluid_id) & o$fluid_id != ""]
      dup <- unique(ids[duplicated(ids)])
      if (length(dup) == 0) return(NULL)
      labs <- vapply(dup, function(d) fluids$label[fluids$id == d][1], character(1))
      div(class = "dup-warn",
          sprintf("Note: %s entered more than once - the rows are added together.",
                  paste(labs, collapse = ", ")))
    })

    list(result = result, orders = orders, ivn = ivn_values, load = load_rows)
  })
}

# ================================== App UI ===================================
ui <- page_fillable(
  padding = c(8, 12),
  theme = bs_theme(version = 5, primary = "#0b6e99"),
  tags$head(tags$style(HTML("
    /* compact colored header bar */
    .app-header { display:flex; align-items:center; justify-content:space-between;
      gap:1rem; padding:.45rem .9rem; background:#0b6e99; color:#fff;
      border-radius:.45rem; }
    .app-header .title { font-size:1.15rem; font-weight:700; line-height:1.1; }
    .app-header .controls { display:flex; align-items:flex-end; gap:1rem; }
    .app-header .controls .form-group { margin-bottom:0; }
    .app-header .controls label { color:#fff; font-size:.72rem; margin-bottom:.1rem; }

    /* comparison dashboard - compact tiles */
    .tile { border:1px solid #e6ebef; border-radius:.45rem; padding:.35rem .6rem;
      background:#fff; }
    .t-name { font-size:.7rem; color:#566; font-weight:700; text-transform:uppercase;
      letter-spacing:.03em; line-height:1.1; }
    .t-unit { color:#9aa6ad; font-weight:400; text-transform:none; letter-spacing:0;
      font-size:.68rem; }
    .t-main { font-size:1.2rem; font-weight:700; margin-top:.05rem; line-height:1.15; }
    .t-cur { color:#6b757b; } .t-arrow { color:#c2c8cc; } .t-prop { color:#0b6e99; }
    .t-chg { font-size:.82rem; font-weight:700; }
    .chg-up { color:#0b6e99; } .chg-dn { color:#b35a00; } .chg-0 { color:#c2c8cc; }
    .cmp-note { font-size:.72rem; color:#8a949a; margin-top:.3rem; }
    /* target-TFI gap band (neutral, arithmetic only - no pass/fail judgement) */
    .target-band { margin-top:.45rem; padding:.4rem .7rem; background:#eef4f8;
      border:1px solid #cfe0ea; border-radius:.4rem; font-size:.85rem; color:#33474f; }
    .target-band .tb-gap { font-weight:700; color:#0b6e99; }
    .target-band .tb-lbl { color:#6b757b; }
    /* trim dead space at the bottom of the outputs card: tighten the flex gap
       and bottom padding, and collapse empty output placeholders (target gap,
       fluid balance, warnings, detail) so they don't each add a blank gap row */
    .outputs-card > .card-body { padding-bottom:.35rem; gap:.35rem; }
    .outputs-card > .card-body > .shiny-html-output:empty { display:none; }
    /* tighten the page-level gap and collapse the empty weight-warning
       placeholder so the outputs card sits close under the header */
    body.bslib-page-fill { gap:.4rem; }
    body.bslib-page-fill > .shiny-html-output:empty { display:none; }
    /* the per-input breakdown's column grid carries a default 1rem bottom
       margin - remove it so the table ends flush with the card's padding */
    .detail .bslib-grid { margin-bottom:0; }
    .no-weight { padding:1rem .2rem; color:#b35a00; font-weight:600; font-size:1rem; }
    .weight-warn { margin:.2rem 0 .5rem; padding:.5rem .8rem; background:#fdeaea;
      border:1px solid #e3a3a3; border-radius:.4rem; color:#a11; font-weight:700; }
    .dup-warn { margin-top:.15rem; padding:.4rem .6rem; font-size:.8rem; color:#8a5a00;
      background:#fff6e6; border:1px solid #f0d9a8; border-radius:.4rem; }
    .tile { cursor:pointer; transition:box-shadow .1s; }
    .tile:hover { box-shadow:0 0 0 2px #cfe6f2 inset; }
    .tile.tile-open { box-shadow:0 0 0 2px #0b6e99 inset; }
    .t-caret { float:right; color:#b6c2c9; font-size:.7rem; }

    /* per-input breakdown panel */
    .detail { margin-top:.3rem; border-top:2px solid #0b6e99; padding-top:.3rem; }
    .detail-head { font-weight:700; font-size:.92rem; margin-bottom:.4rem; }
    .detail-close { float:right; color:#888; text-decoration:none; font-weight:700; }
    .bd-title { font-size:.72rem; text-transform:uppercase; letter-spacing:.03em;
      color:#566; font-weight:700; margin-bottom:.15rem; }
    table.bd { width:100%; border-collapse:collapse; }
    table.bd td { padding:.18rem .5rem; border-bottom:1px solid #eef1f4; }
    table.bd td.bd-val { text-align:right; font-weight:600; }
    table.bd tr.bd-total td { border-top:2px solid #cdd5db; border-bottom:none; font-weight:700; }
    .bd-empty { color:#9aa6ad; font-size:.85rem; }

    /* regimen editors */
    .cur-head  { border-top:4px solid #8a949a; font-weight:700; }
    .prop-head { border-top:4px solid #0b6e99; font-weight:700; }
    .regimen-head { display:flex; align-items:center; gap:.5rem;
      padding-top:.35rem; padding-bottom:.35rem; }
    .regimen-head .btn { min-width:65%; }
    .regimen-body { padding-top:.4rem; padding-bottom:.5rem; }
    .summary { color:#6b757b; font-weight:400; font-size:.85rem; }
    .order-row { padding-top:.25rem; }
    .order-row:last-child .shiny-input-container { margin-bottom:0; }
    .order-header { font-size:.72rem; color:#666; font-weight:600; }
  ")),
  # Copy-to-clipboard for the summary box. Tries the async Clipboard API, but
  # that is unavailable on non-HTTPS hosts and blocked in some embedded webviews
  # (RStudio Viewer, etc.), so it falls back to execCommand on the selected
  # textarea. Only reports success when a copy actually happened.
  tags$script(HTML("
    function copySummary(btn){
      var t = document.getElementById('summary_box');
      if (!t) return;
      t.focus(); t.select();
      try { t.setSelectionRange(0, t.value.length); } catch (e) {}
      function ok(){ btn.textContent = 'Copied'; }
      function fallback(){
        try {
          if (document.execCommand('copy')) ok();
          else btn.textContent = 'Press Ctrl+C to copy';
        } catch (e) { btn.textContent = 'Press Ctrl+C to copy'; }
      }
      if (navigator.clipboard && navigator.clipboard.writeText) {
        navigator.clipboard.writeText(t.value).then(ok, fallback);
      } else {
        fallback();
      }
    }
  "))),

  div(class = "app-header",
    div(class = "title", "CLEM-culator - Calculating Loads about Electrolytes and Milk"),
    div(class = "controls",
      numericInput("weight", "Weight (kg)", value = 0,
                   min = 0.2, max = 10, step = 0.005, width = "110px"),
      numericInput("target_tfi", "Target TFI (mL/kg/d, optional)", value = NA,
                   min = 0, max = 300, step = 5, width = "165px"),
      numericInput("urine_output", "Urine output (mL/kg/hr, optional)", value = NA,
                   min = 0, max = 20, step = 0.1, width = "175px"),
      actionButton("copy", "Copy Current → Proposed", class = "btn-light btn-sm"),
      actionButton("pick_outputs", "Choose outputs", class = "btn-light btn-sm"),
      actionButton("summary", "Summary for notes", class = "btn-light btn-sm"),
      actionButton("reset", "Reset all", class = "btn-light btn-sm")
    )
  ),

  uiOutput("weight_warn"),

  card(
    fill = FALSE,
    class = "outputs-card",
    card_header("Outputs - Current vs Proposed"),
    card_body(
      uiOutput("comparison"), uiOutput("target_gap"),
      uiOutput("fluid_balance"), uiOutput("blood_note"),
      uiOutput("unit_mismatch"), uiOutput("detail"))
  ),

  layout_columns(
    col_widths = c(6, 6),
    card(full_screen = TRUE,
      card_header(class = "cur-head regimen-head",
        "Current  ", tags$span(class = "summary", textOutput("cur_summary", inline = TRUE)),
        actionButton(NS("cur")("add"), "+ Add fluid / feed", class = "btn-primary btn-sm ms-auto")),
      card_body(class = "regimen-body", regimen_ui("cur"))),
    card(full_screen = TRUE,
      card_header(class = "prop-head regimen-head",
        "Proposed  ", tags$span(class = "summary", textOutput("prop_summary", inline = TRUE)),
        actionButton(NS("prop")("add"), "+ Add fluid / feed", class = "btn-primary btn-sm ms-auto")),
      card_body(class = "regimen-body", regimen_ui("prop")))
  )
)

# ================================ App server =================================
server <- function(input, output, session) {
  weight_r <- reactive(input$weight)
  clamp_nonneg(input, session, "weight")       # no negative weight
  clamp_nonneg(input, session, "target_tfi")   # no negative target TFI
  clamp_nonneg(input, session, "urine_output") # no negative urine output

  # Hard lock weight to the neonatal range 0.2-10 kg: an out-of-range value is
  # reset to 0 and a persistent inline warning shows until a valid weight is
  # entered. weight_warn holds the message (NULL = no warning)
  weight_warn <- reactiveVal(NULL)
  observeEvent(input$weight, {
    w <- input$weight
    if (is.null(w) || is.na(w)) return()
    if (w > 10) {
      updateNumericInput(session, "weight", value = 0)
      weight_warn("Weight cannot exceed 10 kg. Weight has been reset - please re-enter.")
    } else if (w > 0 && w < 0.2) {
      updateNumericInput(session, "weight", value = 0)
      weight_warn("Weight cannot be below 0.2 kg. Weight has been reset - please re-enter.")
    } else if (w >= 0.2 && w <= 10) {
      weight_warn(NULL)
    }
  })

  output$weight_warn <- renderUI({
    msg <- weight_warn()
    if (is.null(msg)) return(NULL)
    div(class = "weight-warn", msg)
  })
  cur  <- regimen_server("cur",  weight_r, FLUIDS)
  prop <- regimen_server("prop", weight_r, FLUIDS)

  observeEvent(input$copy, prop$load(cur$orders(), cur$ivn()))

  # Reset everything: clear all fluid rows in both columns, reset the IVN bags to
  # default, and clear the weight
  observeEvent(input$reset, {
    cur$load(NULL, DEFAULT_IVN)
    prop$load(NULL, DEFAULT_IVN)
    updateNumericInput(session, "weight", value = 0)
    updateNumericInput(session, "target_tfi", value = NA)
    updateNumericInput(session, "urine_output", value = NA)
    shown_metrics_rv(DEFAULT_METRICS)
    updateCheckboxGroupInput(session, "shown_metrics", selected = DEFAULT_METRICS)
    weight_warn(NULL)
  })

  # Disclaimer shown whenever either regimen contains a blood product: they are
  # deliberately counted in TFI / sodium / fluid balance only
  BLOOD_NOTE_TEXT <- paste(
    "Blood products are only included in the TFI (including target TFI),",
    "sodium, and fluid input vs urine output calculations.",
    "They are excluded from all other outputs, including the mL/hr rate.")
  has_blood <- reactive({
    any_blood <- function(o) {
      if (is.null(o) || nrow(o) == 0) return(FALSE)
      ids <- o$fluid_id[!is.na(o$fluid_id) & o$fluid_id != ""]
      any(FLUIDS$category[match(ids, FLUIDS$id)] == "blood", na.rm = TRUE)
    }
    any_blood(cur$orders()) || any_blood(prop$orders())
  })

  output$blood_note <- renderUI({
    if (!has_blood()) return(NULL)
    div(class = "dup-warn", paste("Note:", BLOOD_NOTE_TEXT))
  })

  # Soft warning: a fluid present in BOTH columns but entered in different units
  output$unit_mismatch <- renderUI({
    clean <- function(o) if (is.null(o)) NULL else o[!is.na(o$fluid_id) & o$fluid_id != "", , drop = FALSE]
    co <- clean(cur$orders()); po <- clean(prop$orders())
    if (is.null(co) || is.null(po) || nrow(co) == 0 || nrow(po) == 0) return(NULL)
    common <- intersect(unique(co$fluid_id), unique(po$fluid_id))
    mismatched <- Filter(function(id)
      !identical(sort(unique(co$mode[co$fluid_id == id])),
                 sort(unique(po$mode[po$fluid_id == id]))), common)
    if (length(mismatched) == 0) return(NULL)
    labs <- vapply(mismatched, function(d) FLUIDS$label[FLUIDS$id == d][1], character(1))
    div(class = "dup-warn",
        sprintf("Note: %s is entered in different units in Current vs Proposed — compare with care.",
                paste(labs, collapse = ", ")))
  })

  fmt <- function(x, dp) formatC(round(x, dp), format = "f", digits = dp)
  mval <- function(totals, m) {
    v <- totals[[m$key]]
    if (!is.null(m$transform)) v <- m$transform(v)
    v
  }

  has_weight <- reactive({
    w <- input$weight
    !is.null(w) && !is.na(w) && w > 0
  })

  # Selected output metrics (tiles shown + included in the notes summary). Held
  # server-side because the checkbox group only exists while the picker modal is
  # open; a default subset is ticked on startup.
  shown_metrics_rv <- reactiveVal(DEFAULT_METRICS)

  show_outputs_modal <- function() {
    showModal(modalDialog(
      title = "Choose outputs to show / include in notes",
      easyClose = TRUE,
      checkboxGroupInput("shown_metrics", NULL, choices = METRIC_CHOICES,
                         selected = shown_metrics_rv(), inline = TRUE),
      footer = tagList(
        actionButton("metrics_clear_all", "Clear All", class = "btn-light btn-sm"),
        actionButton("metrics_include_all", "Include All", class = "btn-light btn-sm"),
        modalButton("Done")
      )
    ))
  }

  # Prompt the user to choose outputs as soon as the app opens (runs once, in a
  # reactive context so the modal can read the current selection).
  observeEvent(TRUE, show_outputs_modal(), once = TRUE)

  observeEvent(input$pick_outputs, show_outputs_modal())

  observeEvent(input$metrics_clear_all,
    updateCheckboxGroupInput(session, "shown_metrics", selected = character(0)))
  observeEvent(input$metrics_include_all,
    updateCheckboxGroupInput(session, "shown_metrics", selected = unname(METRIC_CHOICES)))

  # ignoreNULL = FALSE so unticking every box registers as "none selected";
  # closing the modal sends no update, so the last selection is kept
  observeEvent(input$shown_metrics, {
    shown_metrics_rv(input$shown_metrics %||% character(0))
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  # Outputs the user has ticked to show (tiles) and include in the notes summary.
  # Preserves METRICS order; empty when nothing is ticked.
  visible_metrics <- reactive({
    sel <- shown_metrics_rv()
    Filter(function(m) m$key %in% sel, METRICS)
  })

  output$comparison <- renderUI({
    if (!has_weight())
      return(div(class = "no-weight", "Enter a working weight (kg) to see the outputs."))
    vis <- visible_metrics()
    if (length(vis) == 0)
      return(div(class = "cmp-note", "No outputs selected - tick one or more via the ",
                 tags$em("Choose outputs"), " button in the header."))
    ct <- cur$result()$totals
    pt <- prop$result()$totals
    sel <- selected_metric()
    tiles <- lapply(vis, function(m) {
      cv <- mval(ct, m); pv <- mval(pt, m); d <- pv - cv
      cls <- if (abs(d) < 10^(-m$dp) / 2) "chg-0" else if (d > 0) "chg-up" else "chg-dn"
      arrow <- if (cls == "chg-0") "no change" else if (d > 0) paste0("▲ +", fmt(abs(d), m$dp))
               else paste0("▼ -", fmt(abs(d), m$dp))
      open <- !is.null(sel) && identical(sel, m$key)
      div(class = paste("tile", if (open) "tile-open"),
        onclick = sprintf("Shiny.setInputValue('sel_metric', '%s', {priority:'event'})", m$key),
        div(class = "t-name", m$name, " ", tags$span(class = "t-unit", m$unit),
            tags$span(class = "t-caret", if (open) "▴" else "▾")),
        div(class = "t-main",
            tags$span(class = "t-cur", fmt(cv, m$dp)),
            tags$span(class = "t-arrow", " → "),
            tags$span(class = "t-prop", fmt(pv, m$dp))),
        div(class = paste("t-chg", cls), arrow)
      )
    })
    tagList(
      do.call(layout_column_wrap, c(list(width = "150px", gap = "0.5rem"), tiles)),
      tags$div(class = "cmp-note",
               "Current → Proposed. ▲ higher,  ▼ lower.  ",
               "Click any box for the per-input breakdown.")
    )
  })

  # ---- gap between the Proposed regimen's TFI and an optional target --------
  # Pure arithmetic: shows how far Proposed is from a user-set target TFI, in
  # both mL/kg/day and mL/hr. No judgement / recommendation - just the numbers.
  output$target_gap <- renderUI({
    if (!has_weight()) return(NULL)
    tgt <- input$target_tfi
    if (is.null(tgt) || is.na(tgt) || tgt <= 0) return(NULL)
    w        <- input$weight
    prop_tfi <- prop$result()$totals$tfi_ml_kg_day   # mL/kg/day
    gap_kg   <- tgt - prop_tfi                        # +ve = below target
    gap_hr   <- gap_kg * w / 24                       # same gap expressed as mL/hr
    at_target <- abs(gap_kg) < 0.5
    dir <- if (at_target) "at target" else if (gap_kg > 0) "below target" else "above target"
    div(class = "target-band",
      tags$span(class = "tb-lbl", "Target TFI "),
      sprintf("%s mL/kg/d", fmt(tgt, 0)),
      tags$span(class = "tb-lbl", "  ·  Proposed "),
      sprintf("%s mL/kg/d", fmt(prop_tfi, 0)),
      tags$span(class = "tb-lbl", "  ·  Gap "),
      if (at_target)
        tags$span(class = "tb-gap", "0 mL/kg/d (0.0 mL/hr) - ", dir)
      else
        tags$span(class = "tb-gap",
          sprintf("%s mL/kg/d (%s mL/hr) %s",
                  fmt(abs(gap_kg), 0), fmt(abs(gap_hr), 1), dir))
    )
  })

  # ---- net fluid balance: Proposed input vs projected urine output ----------
  # Pure arithmetic: projects the entered urine output (mL/kg/hr) over 24 h and
  # subtracts it from the Proposed regimen's total fluid input over 24 h. Shows
  # the numbers only - no judgement / recommendation.
  output$fluid_balance <- renderUI({
    if (!has_weight()) return(NULL)
    uo <- input$urine_output
    if (is.null(uo) || is.na(uo)) return(NULL)   # 0 (anuric) is a valid entry
    w        <- input$weight
    input_ml <- prop$result()$totals$ml_day      # Proposed fluid input, mL/24 h
    urine_ml <- uo * w * 24                       # Projected urine output, mL/24 h
    diff_ml  <- input_ml - urine_ml               # input minus output
    signed   <- function(x) if (x >= 0) paste0("+", fmt(x, 0)) else paste0("-", fmt(abs(x), 0))
    dir <- if (abs(diff_ml) < 0.5) "input matches urine output"
           else if (diff_ml > 0)   "input exceeds urine output"
           else                    "urine output exceeds input"
    div(class = "target-band",
      tags$span(class = "tb-lbl", "Proposed input "),
      sprintf("%s mL/24h", fmt(input_ml, 0)),
      tags$span(class = "tb-lbl", "  ·  Projected urine output "),
      sprintf("%s mL/24h", fmt(urine_ml, 0)),
      tags$span(class = "tb-lbl", "  ·  Difference "),
      tags$span(class = "tb-gap",
                sprintf("%s mL/24h - %s", signed(diff_ml), dir))
    )
  })

  # ---- plain-text summary for pasting into clinical documentation ----------
  # Summarises weight/target, both regimens' components, and the Current vs
  # Proposed value for every output. Monospace, fixed-width columns.
  summary_text <- reactive({
    w <- input$weight
    if (is.null(w) || is.na(w) || w <= 0)
      return("Enter a working weight (kg) to generate a summary.")
    ct <- cur$result()$totals
    pt <- prop$result()$totals

    tgt     <- input$target_tfi
    has_tgt <- !is.null(tgt) && !is.na(tgt) && tgt > 0
    hdr <- sprintf("NICU Fluid Summary (Weight %s kg%s)", fmt_trim(w, 3),
                   if (has_tgt) sprintf(", Target TFI %s mL/kg/d", fmt_trim(tgt, 0)) else "")

    # Outputs as one bullet per line, values inline (no column alignment) so it
    # pastes cleanly into an EPIC plain-text note regardless of the note's font.
    # Only the outputs ticked in the picker are included.
    vis <- visible_metrics()
    out_lines <- if (length(vis) == 0) "- (no outputs selected)" else
      vapply(vis, function(m) {
        cv <- mval(ct, m); pv <- mval(pt, m); d <- pv - cv
        chg <- if (abs(d) < 10^(-m$dp) / 2) "no change"
               else if (d > 0) paste0("+", fmt_trim(d, m$dp)) else fmt_trim(d, m$dp)
        sprintf("- %s: %s -> %s %s (%s)",
                m$name, fmt_trim(cv, m$dp), fmt_trim(pv, m$dp), m$unit, chg)
      }, character(1))

    # Optional net fluid balance: Proposed input minus projected urine output
    uo <- input$urine_output
    balance_lines <- if (!is.null(uo) && !is.na(uo)) {
      input_ml <- pt$ml_day
      urine_ml <- uo * w * 24
      diff_ml  <- input_ml - urine_ml
      sgn      <- if (diff_ml >= 0) "+" else "-"
      c("", sprintf("Fluid balance (urine output %s mL/kg/hr):", fmt_trim(uo, 2)),
        sprintf("- Proposed input %s mL/24h - projected urine %s mL/24h = %s%s mL/24h",
                fmt_trim(input_ml, 0), fmt_trim(urine_ml, 0), sgn, fmt_trim(abs(diff_ml), 0)))
    } else character(0)

    blood_lines <- if (has_blood()) c("", paste("Note:", BLOOD_NOTE_TEXT))
                   else character(0)

    parts <- c(
      hdr, "",
      "Current regimen:",  format_orders(cur$orders(),  w, cur$ivn()$aa),  "",
      "Proposed regimen:", format_orders(prop$orders(), w, prop$ivn()$aa), "",
      "Outputs (Current -> Proposed):",
      out_lines,
      balance_lines,
      blood_lines)

    paste(parts, collapse = "\n")
  })

  observeEvent(input$summary, {
    showModal(modalDialog(
      title = "Summary for documentation",
      easyClose = TRUE, size = "l",
      tags$p(class = "text-muted mb-2",
             "Numbers reflect current entries."),
      tags$textarea(
        id = "summary_box", class = "form-control", rows = 20, wrap = "off",
        readonly = NA, onclick = "this.select();",
        style = "font-family:monospace; font-size:.78rem; white-space:pre; overflow-x:auto;",
        summary_text()),
      footer = tagList(
        tags$button(
          type = "button", class = "btn btn-primary",
          onclick = "copySummary(this)",
          "Copy to clipboard"),
        modalButton("Close"))
    ))
  })

  # ---- per-input breakdown (revealed by clicking an output tile) ------------
  selected_metric <- reactiveVal(NULL)
  observeEvent(input$sel_metric, {
    selected_metric(if (identical(selected_metric(), input$sel_metric)) NULL else input$sel_metric)
  })
  observeEvent(input$detail_close, selected_metric(NULL))

  output$detail <- renderUI({
    if (!has_weight()) return(NULL)
    key <- selected_metric()
    if (is.null(key)) return(NULL)
    if (!key %in% shown_metrics_rv()) return(NULL)  # hidden -> no panel
    m  <- Filter(function(x) x$key == key, METRICS)[[1]]
    lk <- m$line_key %||% m$key

    # Blood products count toward TFI and sodium only (not the mL/hr rate), so
    # their rows are dropped from every other metric's breakdown
    keep_blood <- m$key %in% c("tfi_ml_kg_day", "na_mmol_kg")

    one_side <- function(lines, title) {
      if (!keep_blood && !is.null(lines) && nrow(lines) > 0)
        lines <- lines[lines$category != "blood", , drop = FALSE]
      if (is.null(lines) || nrow(lines) == 0)
        return(div(class = "bd-col", div(class = "bd-title", title),
                   div(class = "bd-empty", "No inputs")))
      vals <- lines[[lk]]
      if (!is.null(m$transform)) vals <- m$transform(vals)
      body <- lapply(seq_len(nrow(lines)), function(i)
        tags$tr(tags$td(lines$label[i]), tags$td(class = "bd-val", fmt(vals[i], m$dp))))
      total <- tags$tr(class = "bd-total",
                       tags$td("Total"), tags$td(class = "bd-val", fmt(sum(vals), m$dp)))
      div(class = "bd-col", div(class = "bd-title", title),
          tags$table(class = "bd", do.call(tags$tbody, c(body, list(total)))))
    }

    div(class = "detail",
      div(class = "detail-head",
          sprintf("%s - contribution by input (%s)", m$name, m$unit),
          actionLink("detail_close", "✕", class = "detail-close")),
      layout_columns(col_widths = c(6, 6),
        one_side(cur$result()$lines,  "Current"),
        one_side(prop$result()$lines, "Proposed"))
    )
  })

  mk_summary <- function(res) renderText({
    t <- res()$totals
    sprintf("(TFI %s mL/kg/d, GUR %s)",
            fmt(t$tfi_ml_kg_day, 0), fmt(t$gur_mg_kg_min, 1))
  })
  output$cur_summary  <- mk_summary(cur$result)
  output$prop_summary <- mk_summary(prop$result)

  # The .shiny-html-output:empty CSS rule display:none's these placeholders
  # until they have content, and Shiny suspends hidden outputs by default -
  # without this they would never render and stay empty (hidden) forever
  for (id in c("comparison", "target_gap", "fluid_balance", "blood_note",
               "unit_mismatch", "detail"))
    outputOptions(output, id, suspendWhenHidden = FALSE)
}

shinyApp(ui, server)
