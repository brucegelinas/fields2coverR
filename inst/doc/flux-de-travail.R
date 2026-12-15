## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 8, fig.height = 7,
                      out.width = "100%", dpi = 96)

## -----------------------------------------------------------------------------
library(fields2coverR)

## ----eval = FALSE-------------------------------------------------------------
#  limite_champ <- prepare_field("C:/Users/moi/Documents/champ_12.shp")

## -----------------------------------------------------------------------------
dossier_sortie <- tempdir()
chemin_shapefile <- file.path(dossier_sortie, "champ_exemple.shp")
sf::st_write(example_field(), chemin_shapefile, quiet = TRUE, delete_dsn = TRUE)

limite_champ <- prepare_field(chemin_shapefile)
limite_champ

## -----------------------------------------------------------------------------
pulverisateur <- make_robot(
  operating_width = 12,     # largeur de travail (m) = espacement des passages
  min_turning_radius = 6,   # rayon de braquage minimal (m)
  forward_speed_kmh = 10,   # vitesse de travail
  turning_speed_kmh = 6     # vitesse dans les virages et transitions
)
pulverisateur

## -----------------------------------------------------------------------------
plan_couverture <- plan_field_coverage(
  field = limite_champ,
  robot = pulverisateur,
  n_headland_passes = 2,           # tours de tournière
  objective = "n_swaths",          # critère de l'angle : nombre de passages
  route_pattern = "snake",         # ordre : "boustrophedon", "snake", "spiral"
  turn_type = "dubins",            # virages : "dubins" ou "reeds_shepp"
  drive_headland_passes = "after"  # tournière parcourue après les passages
)
plan_couverture

## -----------------------------------------------------------------------------
summary(plan_couverture)[, c("total_length_m", "n_turns", "coverage_pct", "estimated_time_min")]

## ----carte--------------------------------------------------------------------
carte_couverture <- plot_coverage_plan(plan_couverture, title = "Champ d'exemple, motif serpent")
carte_couverture

## ----eval = FALSE-------------------------------------------------------------
#  plot_coverage_plan(plan_couverture, arrow_spacing_m = 60, arrow_length_m = 10)

## ----eval = FALSE-------------------------------------------------------------
#  ggplot2::ggsave("carte_couverture.png", carte_couverture, width = 8, height = 8, bg = "white")

## ----angles, fig.height = 4.5-------------------------------------------------
plot_angle_scores(plan_couverture)

## -----------------------------------------------------------------------------
motifs <- c("boustrophedon", "snake", "spiral")
comparaison_motifs <- do.call(rbind, lapply(motifs, function(motif) {
  plan_motif <- plan_field_coverage(limite_champ, pulverisateur,
                                    swath_angle_deg = plan_couverture$swath_angle_deg,
                                    route_pattern = motif)
  cbind(motif = motif, plan_motif$metrics)
}))
comparaison_motifs[, c("motif", "total_length_m", "turn_length_m", "estimated_time_min")]

## -----------------------------------------------------------------------------
chemin_gpkg <- file.path(dossier_sortie, "plan_couverture.gpkg")
chemin_csv <- file.path(dossier_sortie, "plan_couverture_points.csv")
write_coverage_plan(plan_couverture, chemin_gpkg, chemin_csv)

sf::st_layers(chemin_gpkg)$name
head(read.csv(chemin_csv), 3)

## -----------------------------------------------------------------------------
chemin_rapport <- write_coverage_report(
  plan_couverture,
  html_path = file.path(dossier_sortie, "rapport_couverture.html"),
  field_name = "Champ d'exemple",
  author = "Bruce Gélinas",
  notes = "Plan préliminaire, à valider avec l'opérateur."
)

## ----eval = FALSE-------------------------------------------------------------
#  utils::browseURL(chemin_rapport)

## -----------------------------------------------------------------------------
champ_interieur <- generate_headland(limite_champ, headland_width = 2 * 12)
tours_tourniere <- generate_headland_passes(limite_champ, operating_width = 12, n_passes = 2)
meilleur_angle <- optimize_swath_angle(champ_interieur, operating_width = 12)$best_angle_deg
cellules <- decompose_field(champ_interieur, meilleur_angle)
passages <- do.call(rbind, lapply(seq_len(nrow(cellules)), function(rang_cellule) {
  generate_swaths(cellules[rang_cellule, ], meilleur_angle, operating_width = 12,
                  cell_id = cellules$cell_id[rang_cellule])
}))
route <- plan_route(passages, pattern = "boustrophedon")
trajet <- plan_path(route, pulverisateur, turn_type = "reeds_shepp",
                    headland_passes = tours_tourniere, drive_headland_passes = "after")
path_metrics(trajet, pulverisateur)

