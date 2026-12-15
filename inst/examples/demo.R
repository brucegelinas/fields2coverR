# Démonstration de fields2coverR ----
# À exécuter ligne par ligne dans RStudio. Pour en garder une copie modifiable :
# file.copy(system.file("examples/demo.R", package = "fields2coverR"), "mon_plan.R")

library(fields2coverR)

## Limite du champ ----
# Avec votre propre champ :
#   chemin_shapefile <- "C:/Users/moi/Documents/champ_12.shp"
# Ici, on écrit le champ d'exemple en shapefile dans un dossier temporaire.
dossier_sortie <- tempdir()
chemin_shapefile <- file.path(dossier_sortie, "champ_exemple.shp")
sf::st_write(example_field(), chemin_shapefile, quiet = TRUE, delete_dsn = TRUE)
limite_champ <- prepare_field(chemin_shapefile)

## Machine ----
pulverisateur <- make_robot(operating_width = 12, min_turning_radius = 6,
                            forward_speed_kmh = 10, turning_speed_kmh = 6)

## Plan en un seul appel ----
plan_couverture <- plan_field_coverage(
  field = limite_champ,
  robot = pulverisateur,
  n_headland_passes = 2,
  objective = "n_swaths",          # ou "swath_length", "field_coverage", "overlap"
  route_pattern = "snake",         # ou "boustrophedon", "spiral"
  turn_type = "dubins",            # ou "reeds_shepp"
  drive_headland_passes = "after"
)
plan_couverture
plot_coverage_plan(plan_couverture, title = "Motif serpent, virages de Dubins")
plot_angle_scores(plan_couverture)

## Comparer les motifs ----
comparaison_motifs <- do.call(rbind, lapply(c("boustrophedon", "snake", "spiral"), function(motif) {
  plan_motif <- plan_field_coverage(example_field(), pulverisateur, n_headland_passes = 2,
                                    swath_angle_deg = plan_couverture$swath_angle_deg,
                                    route_pattern = motif)
  cbind(motif = motif, plan_motif$metrics)
}))
comparaison_motifs[, c("motif", "total_length_m", "turn_length_m", "estimated_time_min")]

## Étape par étape (équivalent de plan_field_coverage) ----
limite_champ <- prepare_field(example_field())
champ_interieur <- generate_headland(limite_champ, headland_width = 2 * pulverisateur$operating_width)
tours_tourniere <- generate_headland_passes(limite_champ, pulverisateur$operating_width, n_passes = 2)
meilleur_angle <- optimize_swath_angle(champ_interieur, pulverisateur$operating_width)$best_angle_deg
cellules <- decompose_field(champ_interieur, meilleur_angle)
passages <- do.call(rbind, lapply(seq_len(nrow(cellules)), function(rang_cellule) {
  generate_swaths(cellules[rang_cellule, ], meilleur_angle, pulverisateur$operating_width,
                  cell_id = cellules$cell_id[rang_cellule])
}))
route <- plan_route(passages, pattern = "boustrophedon")
trajet <- plan_path(route, pulverisateur, turn_type = "reeds_shepp",
                    headland_passes = tours_tourniere, drive_headland_passes = "after")
path_metrics(trajet, pulverisateur)

## Exporter pour QGIS ou une console de guidage ----
write_coverage_plan(plan_couverture,
                    gpkg_path = file.path(dossier_sortie, "plan_couverture.gpkg"),
                    csv_path = file.path(dossier_sortie, "plan_couverture_points.csv"))

## Rapport HTML ----
chemin_rapport <- write_coverage_report(plan_couverture,
                                        file.path(dossier_sortie, "rapport_couverture.html"),
                                        field_name = "Champ d'exemple",
                                        author = "Bruce Gélinas",
                                        notes = "Plan préliminaire, à valider avec l'opérateur.")
utils::browseURL(chemin_rapport)
