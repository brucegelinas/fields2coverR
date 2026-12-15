# Génération des passages ----

swath_direction_vectors <- function(swath_angle_deg) {
  angle_rad <- swath_angle_deg * pi / 180
  list(along = c(cos(angle_rad), sin(angle_rad)),
       across = c(-sin(angle_rad), cos(angle_rad)))
}

#' Générer des passages parallèles dans un champ
#'
#' Équivalent de `BruteForce::generateSwaths()` de Fields2Cover pour un angle
#' donné. Des lignes parallèles espacées de `operating_width` traversent le
#' champ, la première à `operating_width / 2` de la bordure, puis sont
#' découpées par le champ. Une ligne coupée par un obstacle donne plusieurs
#' passages.
#'
#' @param field Surface à couvrir (`sfc`), habituellement le champ intérieur
#'   renvoyé par [generate_headland()] ou une cellule de [decompose_field()].
#' @param swath_angle_deg Direction des passages en degrés, sens antihoraire
#'   depuis l'Est (0 = passages Est-Ouest, 90 = passages Nord-Sud).
#' @param operating_width Largeur de travail (m).
#' @param min_swath_length Les passages plus courts que cette longueur (m)
#'   sont retirés.
#' @param cell_id Identifiant conservé dans le résultat (utilisé après la
#'   décomposition).
#' @return Un data frame `sf` de LINESTRING orientés dans la direction des
#'   passages, avec les colonnes `swath_id`, `cell_id`, `line_index` (rang à
#'   travers le champ), `length_m`, `angle_deg` et `azimuth_deg` (sens
#'   horaire depuis le Nord).
#' @examples
#' champ_interieur <- generate_headland(prepare_field(example_field()), 24)
#' passages <- generate_swaths(champ_interieur, swath_angle_deg = 0, operating_width = 12)
#' head(passages)
#' plot(champ_interieur)
#' plot(sf::st_geometry(passages), col = "dodgerblue4", add = TRUE)
#' @export
generate_swaths <- function(field, swath_angle_deg, operating_width,
                            min_swath_length = operating_width,
                            cell_id = 1L) {
  field <- sf::st_geometry(field)
  field_crs <- sf::st_crs(field)
  directions <- swath_direction_vectors(swath_angle_deg)
  field_vertices <- sf::st_coordinates(field)[, c("X", "Y"), drop = FALSE]
  position_along <- field_vertices %*% directions$along
  position_across <- field_vertices %*% directions$across

  across_range <- range(position_across)
  along_range <- range(position_along) + c(-1, 1)
  field_depth <- diff(across_range)
  n_lines <- max(1L, ceiling(field_depth / operating_width - 1e-9))
  line_offsets <- across_range[1] + operating_width / 2 + (seq_len(n_lines) - 1) * operating_width
  # un champ plus étroit qu'une largeur reçoit quand même un passage centré
  if (field_depth < operating_width) line_offsets <- mean(across_range)

  long_lines <- lapply(line_offsets, function(offset_across) {
    start_point <- offset_across * directions$across + along_range[1] * directions$along
    end_point <- offset_across * directions$across + along_range[2] * directions$along
    sf::st_linestring(rbind(start_point, end_point))
  })
  long_lines <- sf::st_sf(line_index = seq_along(long_lines),
                          geometry = sf::st_sfc(long_lines, crs = field_crs))

  clipped <- suppressWarnings(sf::st_intersection(long_lines, sf::st_union(field)))
  empty_result <- sf::st_sf(swath_id = integer(0), cell_id = integer(0),
                            line_index = integer(0), length_m = numeric(0),
                            angle_deg = numeric(0), azimuth_deg = numeric(0),
                            geometry = sf::st_sfc(crs = field_crs))
  if (nrow(clipped) == 0) return(empty_result)
  clipped <- clipped[sf::st_geometry_type(clipped) %in% c("LINESTRING", "MULTILINESTRING", "GEOMETRYCOLLECTION"), ]
  if (nrow(clipped) == 0) return(empty_result)
  clipped <- suppressWarnings(sf::st_collection_extract(clipped, "LINESTRING"))
  clipped <- suppressWarnings(sf::st_cast(sf::st_cast(clipped, "MULTILINESTRING"), "LINESTRING"))

  # orienter chaque passage dans la direction des passages
  oriented_geometries <- lapply(sf::st_geometry(clipped), function(swath_line) {
    swath_coordinates <- line_coordinates(swath_line)
    first_last <- swath_coordinates[c(1, nrow(swath_coordinates)), , drop = FALSE]
    if (sum((first_last[2, ] - first_last[1, ]) * directions$along) < 0) {
      swath_coordinates <- swath_coordinates[nrow(swath_coordinates):1, , drop = FALSE]
    }
    sf::st_linestring(swath_coordinates)
  })
  swaths <- sf::st_sf(line_index = clipped$line_index,
                      geometry = sf::st_sfc(oriented_geometries, crs = field_crs))
  swaths$length_m <- as.numeric(sf::st_length(swaths))
  swaths <- swaths[swaths$length_m >= min_swath_length, ]
  if (nrow(swaths) == 0) return(empty_result)

  start_along <- vapply(sf::st_geometry(swaths), function(swath_line) {
    sum(line_coordinates(swath_line)[1, ] * directions$along)
  }, numeric(1))
  swaths <- swaths[order(swaths$line_index, start_along), ]
  swaths$swath_id <- seq_len(nrow(swaths))
  swaths$cell_id <- cell_id
  swaths$angle_deg <- swath_angle_deg %% 180
  swaths$azimuth_deg <- (90 - swath_angle_deg) %% 180
  swaths[, c("swath_id", "cell_id", "line_index", "length_m", "angle_deg", "azimuth_deg")]
}

# Fonctions objectifs des passages ----

#' Fonctions objectifs servant à comparer les angles de passage
#'
#' * `n_swaths` : nombre de passages (≈ nombre de virages). À minimiser.
#' * `swath_length` : longueur totale des passages (m). À minimiser
#'   (`SwathLength` de Fields2Cover).
#' * `field_coverage` : part de la surface couverte par les passages. À
#'   maximiser ; la valeur est renvoyée avec un signe négatif pour que tous les
#'   objectifs soient minimisés.
#' * `overlap` : part de la surface couverte plus d'une fois. À minimiser.
#'
#' @param swaths Résultat de [generate_swaths()].
#' @param field Surface que les passages doivent couvrir.
#' @param operating_width Largeur de travail (m).
#' @param objective Un des noms ci-dessus.
#' @return Un nombre ; plus il est bas, mieux c'est.
#' @examples
#' champ_interieur <- generate_headland(prepare_field(example_field()), 24)
#' passages <- generate_swaths(champ_interieur, 0, 12)
#' swath_cost(passages, champ_interieur, 12, "n_swaths")
#' swath_cost(passages, champ_interieur, 12, "swath_length")
#' @export
swath_cost <- function(swaths, field, operating_width,
                       objective = c("n_swaths", "swath_length", "field_coverage", "overlap")) {
  objective <- match.arg(objective)
  if (nrow(swaths) == 0) return(Inf)
  switch(objective,
    n_swaths = nrow(swaths),
    swath_length = sum(swaths$length_m),
    field_coverage = -coverage_statistics(swaths, field, operating_width)$coverage_share,
    overlap = coverage_statistics(swaths, field, operating_width)$overlap_share
  )
}

#' Parts couverte et en chevauchement d'un champ
#'
#' @param covering_lines `sf`/`sfc` de lignes (passages et/ou tours de
#'   tournière).
#' @param field Le champ.
#' @param operating_width Largeur de travail (m).
#' @return Une liste avec `coverage_share` et `overlap_share` (0-1).
#' @examples
#' limite_champ <- prepare_field(example_field())
#' champ_interieur <- generate_headland(limite_champ, 24)
#' passages <- generate_swaths(champ_interieur, 0, 12)
#' coverage_statistics(passages, champ_interieur, operating_width = 12)
#' @export
coverage_statistics <- function(covering_lines, field, operating_width) {
  field <- sf::st_union(sf::st_geometry(field))
  footprints <- sf::st_buffer(sf::st_geometry(covering_lines), operating_width / 2,
                              endCapStyle = "FLAT", joinStyle = "MITRE", mitreLimit = 3)
  footprints <- suppressWarnings(sf::st_intersection(footprints, field))
  covered_union <- sf::st_union(footprints)
  field_area <- as.numeric(sf::st_area(field))
  union_area <- as.numeric(sf::st_area(covered_union))
  summed_area <- sum(as.numeric(sf::st_area(footprints)))
  list(coverage_share = union_area / field_area,
       overlap_share = max(0, summed_area - union_area) / field_area)
}

# Optimisation de l'angle ----

#' Trouver le meilleur angle de passage par force brute
#'
#' Équivalent de `BruteForce::generateBestSwaths()` de Fields2Cover : chaque
#' angle entre 0 et 180 degrés (par pas de `angle_step_deg`) est essayé et
#' évalué. En cas d'égalité, l'angle le plus proche du plus long côté du champ
#' est retenu, ce qui correspond habituellement au choix d'un opérateur.
#'
#' @inheritParams generate_swaths
#' @param objective Voir [swath_cost()].
#' @param angle_step_deg Résolution angulaire (degrés).
#' @param custom_cost Fonction facultative `(swaths, field) -> nombre`
#'   utilisée à la place de `objective`.
#' @return Une liste avec `best_angle_deg` et `angle_scores` (data frame).
#' @examples
#' \donttest{
#' champ_interieur <- generate_headland(prepare_field(example_field()), 24)
#' optimisation <- optimize_swath_angle(champ_interieur, operating_width = 12,
#'                                      objective = "n_swaths", angle_step_deg = 10)
#' optimisation$best_angle_deg
#' head(optimisation$angle_scores)
#' }
#' @export
optimize_swath_angle <- function(field, operating_width,
                                 objective = "n_swaths",
                                 angle_step_deg = 1,
                                 min_swath_length = operating_width,
                                 custom_cost = NULL) {
  candidate_angles <- seq(0, 180 - angle_step_deg, by = angle_step_deg)
  angle_costs <- vapply(candidate_angles, function(candidate_angle) {
    candidate_swaths <- generate_swaths(field, candidate_angle, operating_width,
                                        min_swath_length = min_swath_length)
    if (is.null(custom_cost)) {
      swath_cost(candidate_swaths, field, operating_width, objective)
    } else {
      custom_cost(candidate_swaths, field)
    }
  }, numeric(1))

  if (!any(is.finite(angle_costs))) {
    stop_too_small("Aucun passage d'au moins ", round(min_swath_length), " m ne tient dans le champ, ",
                   "quel que soit l'angle : champ trop petit ou trop \u00e9troit pour cette machine.")
  }
  reference_angle <- longest_edge_angle(sf::st_geometry(field))
  angle_gap_to_edge <- abs(((candidate_angles - reference_angle + 90) %% 180) - 90)
  best_cost <- min(angle_costs)
  is_tied <- abs(angle_costs - best_cost) <= 1e-9 * max(1, abs(best_cost))
  best_angle <- candidate_angles[is_tied][which.min(angle_gap_to_edge[is_tied])]

  list(best_angle_deg = best_angle,
       angle_scores = data.frame(angle_deg = candidate_angles, cost = angle_costs,
                                 objective = if (is.null(custom_cost)) objective else "custom"))
}
