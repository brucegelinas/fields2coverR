## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 9, fig.height = 6,
                      out.width = "100%", dpi = 96)

## -----------------------------------------------------------------------------
library(fields2coverR)

## ----eval = FALSE-------------------------------------------------------------
#  ?format_scenarios

## ----eval = FALSE-------------------------------------------------------------
#  mes_scenarios <- combine_scenarios(
#    before_fields = "C:/Users/moi/Documents/champs_actuels.shp",
#    after_fields  = "C:/Users/moi/Documents/champs_projetes.gpkg",
#    change_column = "projet",                               # relie avant et après
#    field_column  = "no_champ",                             # facultatif
#    change_types  = "C:/Users/moi/Documents/natures.csv",   # facultatif : changement;nature
#    output_path   = "C:/Users/moi/Documents/scenarios.gpkg" # pour revoir le tout dans QGIS
#  )

## ----eval = FALSE-------------------------------------------------------------
#  create_scenario_template("C:/Users/moi/Documents/scenarios.gpkg", include_examples = FALSE)

## -----------------------------------------------------------------------------
scenarios <- example_scenarios()
sf::st_drop_geometry(scenarios)

## -----------------------------------------------------------------------------
scenarios_valides <- read_scenarios(scenarios)
table(scenarios_valides$change_id, scenarios_valides$scenario)

## ----message = FALSE----------------------------------------------------------
pulverisateur <- make_robot(operating_width = 12, min_turning_radius = 6,
                            forward_speed_kmh = 10, turning_speed_kmh = 6)

comparaison <- compare_scenarios(
  scenarios,
  robot = pulverisateur,
  operations_per_year = 4,        # passages de cette machine par année
  machine_cost_per_hour = 150,    # $/h, tracteur et opérateur compris
  field_entry_time_min = 5,       # temps fixe par champ : se rendre, entrer, démarrer
  angle_step_deg = 5              # 2 par défaut ; 5 pour aller plus vite
)
comparaison

## -----------------------------------------------------------------------------
comparaison$by_change_type[, c("change_type", "n_changes", "time_gain_h_per_year",
                                "area_gain_ha", "cost_gain_per_year")]

comparaison$changes[, c("change_id", "change_type", "time_before_min", "time_after_min",
                        "time_gain_h_per_year", "area_gain_ha")]

## ----gains, fig.height = 4.5--------------------------------------------------
plot_change_gains(comparaison, "cost")

## ----carte--------------------------------------------------------------------
plot_change_comparison(comparaison, "E")

## -----------------------------------------------------------------------------
chemin_rapport <- write_comparison_report(
  comparaison,
  html_path = file.path(tempdir(), "comparaison_avant_apres.html"),
  n_maps = 4,
  author = "Bruce Gélinas",
  csv_path = file.path(tempdir(), "comparaison_avant_apres.csv")
)

## ----eval = FALSE-------------------------------------------------------------
#  utils::browseURL(chemin_rapport)

