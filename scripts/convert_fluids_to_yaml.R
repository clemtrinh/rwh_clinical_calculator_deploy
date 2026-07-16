#!/usr/bin/env Rscript
# =============================================================================
# Convert the editable fluid/feed composition source into data/fluids.yaml,
# the deployment artifact the app reads.
#
# The source is normally data/fluids.csv (edited in Excel), but an .xlsx/.xlsm
# is also accepted.
#
# Usage:
#   Rscript scripts/convert_fluids_to_yaml.R [source] [output]
#   # defaults: source = data/fluids.csv, output = data/fluids.yaml
#
# Workflow: edit the CSV -> run this -> commit/deploy data/fluids.yaml.
# =============================================================================

args <- commandArgs(trailingOnly = TRUE)
src  <- if (length(args) >= 1) args[[1]] else "data/fluids.csv"
out  <- if (length(args) >= 2) args[[2]] else "data/fluids.yaml"

cols <- c("id", "label", "category", "na_mmol_l", "k_mmol_l", "cl_mmol_l",
          "po4_mmol_l", "ca_mmol_l", "protein_g_100ml", "glucose_g_100ml",
          "lipid_g_100ml", "energy_kj_100ml", "editable", "verify", "notes")
num  <- c("na_mmol_l", "k_mmol_l", "cl_mmol_l", "po4_mmol_l", "ca_mmol_l",
          "protein_g_100ml", "glucose_g_100ml", "lipid_g_100ml", "energy_kj_100ml")

ext <- tolower(tools::file_ext(src))
df <- if (ext %in% c("xlsx", "xlsm", "xls")) {
  if (!requireNamespace("readxl", quietly = TRUE)) stop("Package 'readxl' is required for Excel input.")
  as.data.frame(readxl::read_excel(src), stringsAsFactors = FALSE)
} else {
  utils::read.csv(src, stringsAsFactors = FALSE, check.names = FALSE)
}

# The phosphate column is exported from Excel as "po_mmol/L" (slash, capital L);
# normalise it (and a couple of common spellings) to the internal po4_mmol_l name.
po_aliases <- c("po_mmol/L", "po_mmol_l", "po4_mmol/l", "po4_mmol_l", "phos_mmol_l")
hit <- intersect(po_aliases, names(df))
if (length(hit)) names(df)[match(hit[1], names(df))] <- "po4_mmol_l"

missing <- setdiff(cols, names(df))
if (length(missing)) stop("Source is missing columns: ", paste(missing, collapse = ", "))

# Data integrity: ids must be unique and every fluid needs a category, otherwise
# the app silently merges rows / drops a feed from the dropdown
ids <- trimws(as.character(df$id))
dup <- unique(ids[duplicated(ids) & ids != ""])
if (length(dup)) stop("Duplicate fluid id(s) in source: ", paste(dup, collapse = ", "))
blank_cat <- ids[is.na(df$category) | trimws(as.character(df$category)) == ""]
if (length(blank_cat)) stop("Fluid(s) with no category: ", paste(blank_cat, collapse = ", "))

# Build one typed record per fluid (preserving column order).
recs <- lapply(seq_len(nrow(df)), function(i) {
  r <- df[i, ]
  rec <- list(id = as.character(r$id), label = as.character(r$label),
              category = as.character(r$category))
  for (c in num) rec[[c]] <- as.numeric(r[[c]])
  rec$editable <- isTRUE(as.logical(r$editable))
  rec$verify   <- isTRUE(as.logical(r$verify))
  rec$notes    <- if (is.na(r$notes)) "" else as.character(r$notes)
  rec
})

yaml::write_yaml(list(fluids = recs), out)

# provenance header
header <- c(
  "# NICU calculator - fluid/feed composition (GENERATED; do not edit by hand).",
  paste0("# Source: ", src),
  "# Regenerate: Rscript scripts/convert_fluids_to_yaml.R",
  "# Units: electrolytes mmol/L; protein/glucose/lipid g/100mL; energy kJ/100mL.",
  "")
writeLines(c(header, readLines(out)), out)

cat("Wrote", out, "(", length(recs), "fluids ) from", src, "\n")
