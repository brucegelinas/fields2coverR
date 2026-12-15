# Conversion en sf ----

segment_type_label <- function(segment_type) {
  french_labels <- c(swath = "passage", turn = "virage",
                     headland_transition = "transition en tourni\u00e8re",
                     headland_pass = "tour de tourni\u00e8re")
  unname(french_labels[segment_type])
}

#' Convertir un trajet en objet sf
#'
#' @param path Résultat de [plan_path()] (ou `plan$path`).
#' @param as `"lines"` (une LINESTRING par passage, virage ou transition,
#'   prête pour QGIS) ou `"points"` (un POINT par position).
#' @param crs SCR des coordonnées ; pris dans le trajet par défaut.
#' @return Un data frame `sf`. La colonne `segment_label` donne le type de
#'   segment en français.
#' @examples
#' \donttest{
#' plan <- plan_field_coverage(example_field(), make_robot(12, 6), angle_step_deg = 10)
#' lignes_trajet <- path_to_sf(plan$path, "lines")
#' head(lignes_trajet)
#' points_trajet <- path_to_sf(plan$path, "points")
#' }
#' @export
path_to_sf <- function(path, as = c("lines", "points"), crs = attr(path, "crs")) {
  as <- match.arg(as)
  if (as == "points") {
    path_points <- sf::st_as_sf(path, coords = c("x", "y"), crs = crs, remove = FALSE)
    path_points$segment_label <- segment_type_label(path_points$segment_type)
    path_points$heading_deg <- (path_points$heading * 180 / pi) %% 360
    path_points$azimuth_deg <- (90 - path_points$heading_deg) %% 360
    return(path_points)
  }
  segment_ids <- unique(path$segment_id)
  segment_rows <- lapply(segment_ids, function(one_segment) {
    rows <- which(path$segment_id == one_segment)
    # commencer chaque ligne au dernier point du segment précédent pour que les lignes se touchent
    if (rows[1] > 1) rows <- c(rows[1] - 1, rows)
    rows
  })
  segment_lines <- lapply(segment_rows, function(rows) {
    sf::st_linestring(as.matrix(path[rows, c("x", "y")]))
  })
  first_rows <- vapply(segment_ids, function(one_segment) which(path$segment_id == one_segment)[1], integer(1))
  segment_table <- path[first_rows, c("segment_id", "segment_type", "swath_id", "cell_id")]
  segment_table$segment_label <- segment_type_label(segment_table$segment_type)
  segment_table$reverse_share <- vapply(segment_rows, function(rows) mean(path$direction[rows] < 0), numeric(1))
  segment_table$drive_order <- seq_along(segment_ids)
  segment_sf <- sf::st_sf(segment_table, geometry = sf::st_sfc(segment_lines, crs = crs))
  segment_sf$length_m <- as.numeric(sf::st_length(segment_sf))
  rownames(segment_sf) <- NULL
  segment_sf
}

# Écriture des fichiers ----

#' Écrire un plan de couverture dans un GeoPackage (et un CSV de points)
#'
#' Couches : `champ`, `champ_interieur`, `cellules`, `tours_tourniere`,
#' `passages` (dans l'ordre de parcours), `trajet_lignes` et `trajet_points`.
#' Ouvrez le fichier dans QGIS ou convertissez-le pour une console de
#' guidage.
#'
#' @param plan Résultat de [plan_field_coverage()].
#' @param gpkg_path Chemin du fichier `.gpkg` à écrire (écrasé s'il existe).
#' @param csv_path Chemin facultatif d'un CSV des points du trajet, avec
#'   longitude et latitude (WGS 84), utile pour les systèmes de guidage qui
#'   importent des CSV. Le fichier utilise la virgule comme séparateur de
#'   colonnes et le point comme séparateur décimal.
#' @return Les chemins, de façon invisible.
#' @examples
#' \donttest{
#' plan <- plan_field_coverage(example_field(), make_robot(12, 6), angle_step_deg = 10)
#' chemin_gpkg <- file.path(tempdir(), "plan_couverture.gpkg")
#' write_coverage_plan(plan, chemin_gpkg, file.path(tempdir(), "points.csv"))
#' sf::st_layers(chemin_gpkg)
#' }
#' @seealso [fields2coverR-package] pour le flux de travail complet, du
#'   shapefile au rapport.
#' @export
write_coverage_plan <- function(plan, gpkg_path, csv_path = NULL) {
  if (file.exists(gpkg_path)) file.remove(gpkg_path)
  write_layer <- function(layer_object, layer_name) {
    if (is.null(layer_object)) return(invisible())
    if (inherits(layer_object, "sfc")) layer_object <- sf::st_sf(geometry = layer_object)
    sf::st_write(layer_object, gpkg_path, layer = layer_name, quiet = TRUE, append = TRUE)
  }
  write_layer(plan$field, "champ")
  write_layer(plan$inner_field, "champ_interieur")
  write_layer(plan$cells, "cellules")
  write_layer(plan$headland_passes, "tours_tourniere")
  write_layer(plan$route, "passages")
  write_layer(path_to_sf(plan$path, "lines"), "trajet_lignes")
  path_points <- path_to_sf(plan$path, "points")
  write_layer(path_points, "trajet_points")

  if (!is.null(csv_path)) {
    lonlat <- sf::st_coordinates(sf::st_transform(path_points, 4326))
    csv_table <- data.frame(
      ordre_point = seq_len(nrow(path_points)),
      longitude = round(lonlat[, "X"], 8), latitude = round(lonlat[, "Y"], 8),
      x_est = round(path_points$x, 3), y_nord = round(path_points$y, 3),
      azimut_deg = round(path_points$azimuth_deg, 2),
      sens = ifelse(path_points$direction < 0, "marche arri\u00e8re", "marche avant"),
      type_segment = path_points$segment_label,
      id_segment = path_points$segment_id,
      id_passage = path_points$swath_id,
      outil_actif = path_points$segment_type %in% c("swath", "headland_pass")
    )
    utils::write.csv(csv_table, csv_path, row.names = FALSE, fileEncoding = "UTF-8")
  }
  invisible(c(gpkg_path, csv_path))
}
