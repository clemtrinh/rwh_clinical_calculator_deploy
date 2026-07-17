# NICU Fluid / Electrolyte / Nutrition Calculator

A Shiny web app for calculating fluids and electrolytes in NICU. From a working weight and a list of
manually entered fluid, feed, and blood-product orders, it computes the
resulting intake (TFI, rate, GUR, protein, lipid, electrolytes, energy) and
compares a **Current** regimen with a **Proposed** one side by side.

---

## Dependencies

- **R** (project developed against the version pinned in `renv.lock`)
- **Packages used by the app:**
  - `shiny` — web app framework
  - `bslib` — Bootstrap 5 theming/layout
  - `yaml` — reads the fluid composition file `data/fluids.yaml`
  - `readxl` — for converting composition data from an Excel source
    instead of CSV (`scripts/convert_fluids_to_yaml.R`)

Exact package versions are locked in `renv.lock`. To reproduce the environment:

```r
install.packages("renv")
renv::restore()
```

Or install the packages manually: `install.packages(c("shiny", "bslib", "yaml"))`.

### Running the app

From the project root:

```r
shiny::runApp()
```

The app requires `data/fluids.yaml` to exist (it is generated from
`data/fluids.csv` — see [Updating workflow](#updating-workflow)).

---

## Repository structure

```
clinical calculator/
├── app.R                          # Shiny app: UI + server (single file)
├── R/
│   └── calc.R                     # Calculation core — pure functions, no UI
├── data/
│   ├── fluids.csv                 # EDITABLE source: fluid/feed composition table
│   ├── fluids.yaml                # GENERATED artifact the app reads (do not edit by hand)
├── scripts/
│   └── convert_fluids_to_yaml.R   # fluids.csv → fluids.yaml 
└── renv.lock                      # Locked R package versions
```


## Functionality

**Inputs**
- Shared working weight (kg); optional target TFI (mL/kg/d) and urine output (mL/kg/hr)
- Per regimen: any number of order rows, each a fluid/feed from the library plus
  a rate and unit. Units offered depend on the fluid:
  - Standard fluids: mL/hr or mL/kg/day
  - Enteral feeds: also per-feed volumes at Q2H / Q3H / Q4H
  - Lipid and IVN: also a macronutrient dose in g/kg/day
  - Blood products: mL/kg one-off transfusion dose only
  - Saline flush: mL/24 hr only
- Editable IVN bag composition per regimen (Na, K, Cl, PO4, Ca, amino acids %, glucose %)
- Switching a row's unit auto-converts the entered number (one-off conversion)

**Outputs** (Current | Proposed | Change comparison table)
- TFI (mL/kg/d), Rate (mL/hr, excluding blood products), GUR (mg/kg/min),
  Protein, Lipid (g/kg/d), Na, Cl, K, Ca, PO4 (mmol/kg/d), Energy (kJ/kg/d)
- Target-TFI gap and fluid input vs urine output balance (when those inputs given)
- **Choose outputs** header button opens a picker (with Clear All / Include All)
  controlling which tiles are shown and which lines appear in the notes summary
- **Summary for notes** generates a copy-paste text summary of orders + outputs
- **Copy Current → Proposed** and **Reset all** convenience buttons
- Soft warnings: duplicate fluids in a column, same fluid entered in different
  units across columns, and a note when blood products are present (they count
  only toward TFI, sodium, and fluid balance — not the mL/hr rate or nutrition)

---

## Updating workflow

### 1. Changing composition data (fluids/feeds)

The app never reads `fluids.csv` directly — it reads the generated
`data/fluids.yaml`. After any edit:

```bash
# 1. Edit data/fluids.csv (or an Excel source)
# 2. Regenerate the YAML artifact (validates unique ids + categories present)
Rscript scripts/convert_fluids_to_yaml.R          # defaults: data/fluids.csv → data/fluids.yaml
```


### 2. Adding a new fluid/feed

1. Add a row to `data/fluids.csv` with a unique `id`, a `label`, and one of the
   existing categories (`enteral`, `ivn`, `lipid`, `dextrose`, `saline`,
   `infusion`, `blood`) — the category controls which rate units the UI offers
   and how the fluid is treated (e.g. blood products excluded from rate/nutrition).
2. Follow the composition-data workflow above