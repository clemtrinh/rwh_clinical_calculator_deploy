# ---------------------------------------------------------------------------
# NICU Fluid / Electrolyte / Nutrition calculator - calculation core
#
# Pure functions only so the clinical logic can be unit-tested
# independently of the UI. The Shiny app sources this file and calls these.
# ---------------------------------------------------------------------------

FLUID_COLS <- c("id", "label", "category", "na_mmol_l", "k_mmol_l", "cl_mmol_l",
                "po4_mmol_l", "ca_mmol_l", "protein_g_100ml", "glucose_g_100ml",
                "lipid_g_100ml", "energy_kj_100ml", "editable", "verify", "notes")
FLUID_NUM  <- c("na_mmol_l", "k_mmol_l", "cl_mmol_l", "po4_mmol_l", "ca_mmol_l",
                "protein_g_100ml", "glucose_g_100ml", "lipid_g_100ml", "energy_kj_100ml")

# Parse a YAML composition file (top-level `fluids:` list) into a data.frame
read_fluids_yaml <- function(path) {
  y <- yaml::read_yaml(path)
  recs <- if (!is.null(y$fluids)) y$fluids else y
  do.call(rbind, lapply(recs, function(r) {
    vals <- setNames(lapply(FLUID_COLS, function(k) { v <- r[[k]]; if (is.null(v)) NA else v }),
                     FLUID_COLS)
    as.data.frame(vals, stringsAsFactors = FALSE)
  }))
}

# Load the fluid/feed composition table from YAML
load_fluids <- function(path = "data/fluids.yaml") {
  if (!file.exists(path))
    stop("Fluid composition file not found: '", path, "'. ",
         "Generate it from the source with scripts/convert_fluids_to_yaml.R ",
         "before starting the app.", call. = FALSE)

  df <- read_fluids_yaml(path)

  for (col in c("id", "label", "category", "notes"))
    if (col %in% names(df)) df[[col]] <- as.character(df[[col]])
  for (col in FLUID_NUM) df[[col]] <- as.numeric(df[[col]])
  df$editable <- as.logical(df$editable)
  df$verify   <- as.logical(df$verify)
  df
}

# Grams-per-100mL of the macronutrient a g/kg/day order refers to: lipid for a
# lipid bag, amino-acid (protein) for IVN. NA for fluids with no characteristic
# macro (the g/kg/day rate unit is not offered for them).
macro_g_100ml <- function(comp) {
  switch(as.character(comp$category),
    lipid = comp$lipid_g_100ml,
    ivn   = comp$protein_g_100ml,
    NA_real_)
}

# Convert an order to volume in mL/day.
#   mode = "ml_hr"        -> rate is mL/hour (optionally infused over `hours` < 24)
#   mode = "ml_kg_day"    -> rate is mL/kg/day (needs weight)
#   mode = "ml_kg"        -> value is a per-kg dose given over the day (needs
#                            weight); arithmetically the same as ml_kg_day but
#                            labelled mL/kg for one-off doses (blood products)
#   mode = "ml_24hr"      -> value is the total mL given over 24 h (= mL/day)
#   mode = "ml_2hrly"     -> value is the mL given per feed, fed 2-hourly (12/day)
#   mode = "ml_3hrly"     -> value is the mL given per feed, fed 3-hourly (8/day)
#   mode = "ml_4hrly"     -> value is the mL given per feed, fed 4-hourly (6/day)
#   mode = "g_kg_day"     -> macronutrient dose in g/kg/day (needs weight and the
#                            fluid's `g_per_100ml`: lipid for a lipid bag, amino
#                            acids for IVN). Used to chart lipid / IVN by dose.
# The x-hourly modes are for enteral bolus feeds prescribed as a per-feed volume
# (e.g. "20 mL 3-hourly"): daily volume = per-feed volume * (24 / interval_hours).
# `hours` lets a maintenance fluid run over <24 h while still delivering its
# daily volume (matches the existing tool's "infuse over X hours" behaviour:
# the bag's daily volume = rate_per_hour * hours).
# Returns NA for g_kg_day when the macro density is missing/zero (can't convert).
to_ml_day <- function(value, mode, weight_kg, hours = 24, g_per_100ml = NA_real_) {
  if (is.na(value) || value == 0) return(0)
  switch(mode,
    ml_hr     = value * hours,
    ml_kg_day = value * weight_kg,
    ml_kg     = value * weight_kg,
    ml_24hr   = value,
    ml_2hrly  = value * 12,
    ml_3hrly  = value * 8,
    ml_4hrly  = value * 6,
    # dose_g_kg_day * weight = g/day; / (g_per_100ml / 100) = mL/day
    g_kg_day  = if (is.na(g_per_100ml) || g_per_100ml <= 0) NA_real_
                else value * weight_kg * 100 / g_per_100ml,
    stop("Unknown mode: ", mode)
  )
}

# Inverse of to_ml_day: express a daily volume (mL/day) back in a given mode.
# Used by the UI to convert a rate when the user switches its unit. g_kg_day needs
# the same `g_per_100ml` as to_ml_day; returns NA when it is missing/zero.
from_ml_day <- function(ml_day, mode, weight_kg, g_per_100ml = NA_real_) {
  switch(mode,
    ml_hr     = ml_day / 24,
    ml_kg_day = ml_day / weight_kg,
    ml_kg     = ml_day / weight_kg,
    ml_24hr   = ml_day,
    ml_2hrly  = ml_day / 12,
    ml_3hrly  = ml_day / 8,
    ml_4hrly  = ml_day / 6,
    g_kg_day  = if (is.na(g_per_100ml) || g_per_100ml <= 0) NA_real_
                else ml_day * g_per_100ml / 100 / weight_kg,
    stop("Unknown mode: ", mode)
  )
}

# Compute the per-fluid contribution to each required output.
# `comp` is one row of the fluids table; `ml_day` is volume in mL/day.
contribution <- function(comp, ml_day, weight_kg) {
  if (weight_kg <= 0) stop("weight must be > 0")
  per_kg_vol <- ml_day / weight_kg
  list(
    ml_day        = ml_day,
    ml_kg_day     = per_kg_vol,
    na_mmol_kg    = ml_day * comp$na_mmol_l / 1000 / weight_kg,
    k_mmol_kg     = ml_day * comp$k_mmol_l  / 1000 / weight_kg,
    cl_mmol_kg    = ml_day * comp$cl_mmol_l / 1000 / weight_kg,
    po4_mmol_kg   = ml_day * comp$po4_mmol_l / 1000 / weight_kg,
    ca_mmol_kg    = ml_day * comp$ca_mmol_l / 1000 / weight_kg,
    protein_g_kg  = ml_day * comp$protein_g_100ml / 100 / weight_kg,
    lipid_g_kg    = ml_day * comp$lipid_g_100ml / 100 / weight_kg,
    # GUR mg/kg/min = ml_day * g_glucose_per_mL * 1000 mg/g / 1440 min/day / kg
    #             = ml_day * (glucose_g_100ml/100) * 1000 / 1440 / kg
    #             = ml_day * glucose_g_100ml / 144 / kg
    gur_mg_kg_min = ml_day * comp$glucose_g_100ml / 144 / weight_kg,
    energy_kj_kg = ml_day * comp$energy_kj_100ml / 100 / weight_kg
  )
}

# Compute a full regimen.
# `orders` is a data.frame with columns: fluid_id, value, mode, and optional hours
# `fluids` is the composition table; `weight_kg` the working weight
# `overrides` (optional) is a named list of one-row replacement composition rows
# keyed by fluid_id, used for the editable IVN / infusion bags
# Returns a list with $lines (per-order detail) and $totals (summed outputs)
compute_regimen <- function(orders, fluids, weight_kg, overrides = list()) {
  outputs <- c("ml_day", "ml_kg_day", "na_mmol_kg", "k_mmol_kg", "cl_mmol_kg",
               "po4_mmol_kg", "ca_mmol_kg", "protein_g_kg", "lipid_g_kg",
               "gur_mg_kg_min", "energy_kj_kg")
  totals <- setNames(as.list(rep(0, length(outputs))), outputs)
  # Continuous-rate volume: blood products are one-off transfusions, not a
  # running rate, so they are excluded here (but still count toward ml_day /
  # TFI, i.e. total fluid input)
  totals$ml_day_ex_blood <- 0
  lines  <- list()

  if (!is.null(orders) && nrow(orders) > 0) {
    for (i in seq_len(nrow(orders))) {
      ord <- orders[i, ]
      fid <- ord$fluid_id
      if (is.na(fid) || fid == "") next

      comp <- if (!is.null(overrides[[fid]])) overrides[[fid]] else fluids[fluids$id == fid, ]
      if (nrow(comp) == 0) stop("Unknown fluid_id: ", fid)
      comp <- comp[1, ]

      hours  <- if (!is.null(ord$hours) && !is.na(ord$hours)) ord$hours else 24
      ml_day <- to_ml_day(ord$value, ord$mode, weight_kg, hours, macro_g_100ml(comp))
      if (is.na(ml_day)) ml_day <- 0   # g/kg/day with no macro density -> no volume
      contr  <- contribution(comp, ml_day, weight_kg)

      lines[[length(lines) + 1]] <- c(
        list(fluid_id = fid, label = comp$label, category = comp$category), contr
      )
      for (o in outputs) totals[[o]] <- totals[[o]] + contr[[o]]
      if (!identical(comp$category, "blood"))
        totals$ml_day_ex_blood <- totals$ml_day_ex_blood + contr$ml_day
    }
  }

  # TFI in mL/kg/day is just the summed volume per kg.
  totals$tfi_ml_kg_day <- totals$ml_kg_day
  list(
    lines  = if (length(lines)) do.call(rbind.data.frame, c(lines, stringsAsFactors = FALSE)) else NULL,
    totals = totals
  )
}
