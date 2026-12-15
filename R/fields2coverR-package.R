#' fields2coverR : planification de trajets de couverture des champs en R pur
#'
#' Réécriture en R de la chaîne principale de Fields2Cover (Mier et al.,
#' 2023). Le package part de la limite d'un champ et de la description d'une
#' machine et produit les tournières, les passages, l'ordre de parcours, les
#' virages, une carte, des fichiers pour QGIS ou une console de guidage et un
#' rapport HTML.
#'
#' @section Flux de travail :
#' 1. **Limite du champ** : [prepare_field()] lit un shapefile, un
#'    GeoPackage, un GeoJSON, un KML ou un objet `sf`, et le projette en
#'    mètres (UTM par défaut).
#' 2. **Machine** : [make_robot()] (largeur de travail, rayon de braquage,
#'    vitesses).
#' 3. **Plan** : [plan_field_coverage()] fait tout en un appel. Les étapes
#'    peuvent aussi être appelées une à une : [generate_headland()],
#'    [generate_headland_passes()], [optimize_swath_angle()],
#'    [decompose_field()], [generate_swaths()], [plan_route()],
#'    [plan_path()].
#' 4. **Résultats** : `print(plan)`, `summary(plan)` et [path_metrics()].
#' 5. **Graphiques** : [plot_coverage_plan()] (carte) et
#'    [plot_angle_scores()] (choix de l'angle).
#' 6. **Exportations** : [write_coverage_plan()] (GeoPackage pour QGIS et
#'    CSV de points pour une console de guidage).
#' 7. **Rapport** : [write_coverage_report()] (fichier HTML autonome, à
#'    ouvrir dans un navigateur ou à imprimer en PDF).
#'
#' Le guide complet, avec les graphiques, s'ouvre avec
#' `vignette("flux-de-travail", package = "fields2coverR")`. Un script prêt
#' à modifier se trouve dans
#' `system.file("examples/demo.R", package = "fields2coverR")` ; ouvrez-le
#' dans RStudio avec `file.edit(system.file("examples/demo.R", package = "fields2coverR"))`.
#'
#' @section Comparer des dizaines de champs avant/après :
#' Pour évaluer des aménagements (jumelage de champs, construction d'un
#' chemin, retrait d'obstacle, redressement de bordure...) sur plusieurs
#' champs à la fois :
#' 1. Préparez **un seul fichier de polygones** avec les colonnes
#'    `changement`, `scenario` (`avant`/`apres`), `champ` et `nature`. Le
#'    format est expliqué en détail dans [format_scenarios]. Deux façons
#'    de le préparer : [combine_scenarios()] assemble une couche de champs
#'    actuels et une couche de champs projetés ; [create_scenario_template()]
#'    crée un gabarit à remplir dans QGIS.
#' 2. Vérifiez-le avec [read_scenarios()] (messages d'erreur précis).
#' 3. Calculez tous les gains avec [compare_scenarios()] (temps, distance,
#'    virages, surface, coût, par année).
#' 4. Produisez le rapport avec [write_comparison_report()] : chiffres clés,
#'    bilan par nature, graphique des gains, cartes avant/après des plus
#'    grands changements, tableau complet.
#'
#' Guide pas à pas :
#' `vignette("comparaison-avant-apres", package = "fields2coverR")`.
#'
#' @section Conventions :
#' * Les distances sont en mètres, les surfaces en hectares, les vitesses en
#'   km/h.
#' * `swath_angle_deg` se mesure dans le sens antihoraire depuis l'Est
#'   (0 = passages Est-Ouest, 90 = Nord-Sud) ; les résultats donnent aussi
#'   l'azimut (sens horaire depuis le Nord).
#' * Les trous du polygone du champ sont des obstacles.
#'
#' @examples
#' \donttest{
#' # 1. Limite du champ ---------------------------------------------------
#' # Avec votre propre champ :
#' #   chemin_shapefile <- "C:/Users/moi/Documents/champ_12.shp"
#' # Ici, on écrit le champ d'exemple en shapefile dans un dossier temporaire.
#' dossier_sortie <- tempdir()
#' chemin_shapefile <- file.path(dossier_sortie, "champ_exemple.shp")
#' sf::st_write(example_field(), chemin_shapefile, quiet = TRUE, delete_dsn = TRUE)
#'
#' limite_champ <- prepare_field(chemin_shapefile)
#'
#' # 2. Machine -----------------------------------------------------------
#' pulverisateur <- make_robot(operating_width = 12, min_turning_radius = 6,
#'                             forward_speed_kmh = 10, turning_speed_kmh = 6)
#' pulverisateur
#'
#' # 3. Plan de couverture ------------------------------------------------
#' plan <- plan_field_coverage(limite_champ, pulverisateur,
#'                             n_headland_passes = 2,
#'                             objective = "n_swaths",
#'                             route_pattern = "snake",
#'                             turn_type = "dubins",
#'                             drive_headland_passes = "after")
#'
#' # 4. Résultats ---------------------------------------------------------
#' plan
#' summary(plan)
#'
#' # 5. Graphiques --------------------------------------------------------
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   carte_couverture <- plot_coverage_plan(plan, title = "Champ d'exemple")
#'   print(carte_couverture)
#'   ggplot2::ggsave(file.path(dossier_sortie, "carte_couverture.png"),
#'                   carte_couverture, width = 8, height = 8, bg = "white")
#'   print(plot_angle_scores(plan))
#' }
#'
#' # 6. Exportations pour QGIS et la console de guidage -------------------
#' write_coverage_plan(plan,
#'                     gpkg_path = file.path(dossier_sortie, "plan_couverture.gpkg"),
#'                     csv_path = file.path(dossier_sortie, "plan_couverture_points.csv"))
#'
#' # 7. Rapport HTML ------------------------------------------------------
#' chemin_rapport <- write_coverage_report(plan,
#'                                         file.path(dossier_sortie, "rapport_couverture.html"),
#'                                         field_name = "Champ d'exemple",
#'                                         author = "Bruce Gelinas")
#' if (interactive()) utils::browseURL(chemin_rapport)
#' }
#' @keywords package
"_PACKAGE"
