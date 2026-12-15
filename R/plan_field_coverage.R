# Planification complète en un appel ----

#' Planifier la couverture d'un champ en un seul appel
#'
#' Exécute toute la chaîne de traitement à la Fields2Cover : préparation du
#' champ, tournière, optimisation de l'angle des passages, décomposition
#' boustrophédon, génération des passages, ordre de la route et planification
#' des virages.
#'
#' @param field Chemin de fichier, `sf` ou `sfc` de type polygone (voir
#'   [prepare_field()]).
#' @param robot Résultat de [make_robot()].
#' @param n_headland_passes Nombre de tours de tournière (0 = pas de
#'   tournière).
#' @param swath_angle_deg Direction des passages en degrés, sens antihoraire
#'   depuis l'Est, ou `NULL` pour l'optimiser.
#' @param objective Objectif utilisé pour optimiser l'angle (voir
#'   [swath_cost()]).
#' @param angle_step_deg Résolution angulaire de l'optimisation (degrés).
#' @param decompose Découper les champs non convexes et les obstacles en
#'   cellules ?
#' @param route_pattern `"boustrophedon"`, `"snake"` (serpent), `"spiral"`
#'   (spirale) ou `"custom"` (personnalisé).
#' @param spiral_size Taille des groupes pour le motif en spirale.
#' @param custom_order Ordre de visite pour le motif personnalisé (une seule
#'   cellule).
#' @param turn_type `"dubins"` (marche avant seulement) ou `"reeds_shepp"`
#'   (avec marche arrière).
#' @param drive_headland_passes `"after"` (après), `"before"` (avant) ou
#'   `"none"` (aucun).
#' @param start_point `c(x, y)` facultatif (SCR du champ) près de l'entrée
#'   du champ.
#' @param min_swath_length Longueur minimale des passages conservés (m).
#' @param step_m Espacement des points du trajet (m).
#' @param target_crs SCR projeté facultatif (voir [prepare_field()]).
#' @return Un objet de classe `f2c_plan` : une liste avec `field`,
#'   `inner_field`, `headland_passes`, `cells`, `swaths`, `route`, `path`,
#'   `metrics`, `swath_angle_deg`, `angle_scores` et `robot`.
#' @examples
#' \donttest{
#' pulverisateur <- make_robot(operating_width = 12, min_turning_radius = 6)
#'
#' # Depuis un fichier : plan_field_coverage("C:/.../champ_12.shp", pulverisateur)
#' plan <- plan_field_coverage(example_field(), pulverisateur,
#'                             n_headland_passes = 2,
#'                             route_pattern = "snake",
#'                             turn_type = "dubins")
#' plan
#' summary(plan)
#'
#' # Angle imposé (p. ex. parallèle à la route) et virages avec marche arrière
#' plan_impose <- plan_field_coverage(example_field(), pulverisateur,
#'                                    swath_angle_deg = 90,
#'                                    turn_type = "reeds_shepp")
#' plan_impose$metrics[, c("total_length_m", "n_turns", "estimated_time_min")]
#'
#' if (requireNamespace("ggplot2", quietly = TRUE)) plot_coverage_plan(plan)
#' }
#' @seealso [fields2coverR-package] pour le flux de travail complet, du
#'   shapefile au rapport.
#' @export
plan_field_coverage <- function(field, robot,
                                n_headland_passes = 2,
                                swath_angle_deg = NULL,
                                objective = "n_swaths",
                                angle_step_deg = 1,
                                decompose = TRUE,
                                route_pattern = c("boustrophedon", "snake", "spiral", "custom"),
                                spiral_size = 6,
                                custom_order = NULL,
                                turn_type = c("dubins", "reeds_shepp"),
                                drive_headland_passes = c("after", "before", "none"),
                                start_point = NULL,
                                min_swath_length = robot$operating_width,
                                step_m = 1,
                                target_crs = NULL) {
  route_pattern <- match.arg(route_pattern)
  turn_type <- match.arg(turn_type)
  drive_headland_passes <- match.arg(drive_headland_passes)
  operating_width <- robot$operating_width

  prepared_field <- prepare_field(field, target_crs)
  headland_width <- n_headland_passes * operating_width
  inner_field <- generate_headland(prepared_field, headland_width)
  headland_passes <- if (n_headland_passes > 0)
    generate_headland_passes(prepared_field, operating_width, n_headland_passes) else NULL

  angle_scores <- NULL
  if (is.null(swath_angle_deg)) {
    optimisation <- optimize_swath_angle(inner_field, operating_width, objective = objective,
                                         angle_step_deg = angle_step_deg,
                                         min_swath_length = min_swath_length)
    swath_angle_deg <- optimisation$best_angle_deg
    angle_scores <- optimisation$angle_scores
  }

  cells <- if (decompose) decompose_field(inner_field, swath_angle_deg) else
    sf::st_sf(cell_id = 1L, area_ha = as.numeric(sf::st_area(inner_field)) / 1e4,
              geometry = sf::st_geometry(inner_field))
  swaths <- do.call(rbind, lapply(seq_len(nrow(cells)), function(cell_index) {
    generate_swaths(cells[cell_index, ], swath_angle_deg, operating_width,
                    min_swath_length = min_swath_length,
                    cell_id = cells$cell_id[cell_index])
  }))
  if (nrow(swaths) == 0) stop_too_small("Aucun passage ne tient dans le champ avec ces r\u00e9glages.")
  swaths$swath_id <- seq_len(nrow(swaths))

  route <- plan_route(swaths, route_pattern, spiral_size, custom_order, start_point)
  path <- plan_path(route, robot, turn_type, headland_passes,
                    if (is.null(headland_passes)) "none" else drive_headland_passes, step_m)

  covering_lines <- sf::st_geometry(swaths)
  if (!is.null(headland_passes) && drive_headland_passes != "none") {
    covering_lines <- c(covering_lines, sf::st_geometry(headland_passes))
  }
  coverage <- coverage_statistics(covering_lines, prepared_field, operating_width)
  metrics <- path_metrics(path, robot)
  metrics$field_area_ha <- as.numeric(sf::st_area(prepared_field)) / 1e4
  metrics$coverage_pct <- 100 * coverage$coverage_share
  metrics$overlap_pct <- 100 * coverage$overlap_share
  metrics$n_swaths <- nrow(swaths)
  metrics$n_cells <- nrow(cells)
  metrics$path_points_outside_field_pct <- 100 * share_of_path_outside(path, prepared_field)

  structure(list(
    field = prepared_field, inner_field = inner_field, headland_passes = headland_passes,
    cells = cells, swaths = swaths, route = route, path = path, metrics = metrics,
    swath_angle_deg = swath_angle_deg, angle_scores = angle_scores, robot = robot,
    settings = list(n_headland_passes = n_headland_passes, route_pattern = route_pattern,
                    turn_type = turn_type, objective = objective,
                    drive_headland_passes = drive_headland_passes)
  ), class = "f2c_plan")
}

share_of_path_outside <- function(path, field) {
  path_points <- sf::st_as_sf(path[, c("x", "y")], coords = c("x", "y"), crs = sf::st_crs(field))
  tolerance_field <- sf::st_buffer(field, 0.01)
  mean(!as.vector(sf::st_intersects(path_points, tolerance_field, sparse = FALSE)))
}

# nombres à la française : virgule décimale, espace comme séparateur de milliers
format_fr <- function(value, digits = 0) {
  formatC(value, format = "f", digits = digits, decimal.mark = ",", big.mark = " ")
}

route_pattern_label <- function(route_pattern) {
  c(boustrophedon = "aller-retour (boustroph\u00e9don)", snake = "serpent",
    spiral = "spirale", custom = "personnalis\u00e9")[[route_pattern]]
}

turn_type_label <- function(turn_type) {
  c(dubins = "Dubins (marche avant)", reeds_shepp = "Reeds-Shepp (avec marche arri\u00e8re)")[[turn_type]]
}

#' @export
print.f2c_plan <- function(x, ...) {
  m <- x$metrics
  cat("<f2c_plan>  ", format_fr(m$field_area_ha, 2), " ha, ",
      m$n_cells, " cellule(s), ", m$n_swaths, " passages\n", sep = "")
  cat("  angle des passages   : ", format_fr(x$swath_angle_deg), "\u00b0 depuis l'Est (azimut ",
      format_fr((90 - x$swath_angle_deg) %% 180), "\u00b0)\n", sep = "")
  cat("  motif / virages      : ", route_pattern_label(x$settings$route_pattern), " / ",
      turn_type_label(x$settings$turn_type), "\n", sep = "")
  cat("  trajet total         : ", format_fr(m$total_length_m), " m (passages ",
      format_fr(m$swath_length_m), ", tours de tourni\u00e8re ", format_fr(m$headland_pass_length_m),
      ", virages ", format_fr(m$turn_length_m), ", transitions ",
      format_fr(m$transition_length_m), ")\n", sep = "")
  cat("  virages / marches arri\u00e8re : ", m$n_turns, " / ", m$n_reverse_manoeuvres, "\n", sep = "")
  cat("  couverture / chevauchement : ", format_fr(m$coverage_pct, 1), " % / ",
      format_fr(m$overlap_pct, 1), " %\n", sep = "")
  cat("  dur\u00e9e estim\u00e9e        : ", format_fr(m$estimated_time_min), " min\n", sep = "")
  if (m$path_points_outside_field_pct > 0) {
    cat("  ATTENTION : ", format_fr(m$path_points_outside_field_pct, 1),
        " % des points du trajet sont hors de la limite du champ\n",
        "  (les virages ne tiennent pas dans la tourni\u00e8re : ajoutez un tour de\n",
        "   tourni\u00e8re, utilisez le motif serpent ou les virages de Reeds-Shepp)\n", sep = "")
  }
  invisible(x)
}

#' @export
summary.f2c_plan <- function(object, ...) object$metrics
