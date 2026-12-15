# Décomposition boustrophédon en cellules ----

#' Découper un champ non convexe en cellules couvrables en aller-retour
#'
#' Décomposition cellulaire boustrophédon (Choset, 2000), la méthode du
#' `BoustrophedonDecomp` de Fields2Cover. Une ligne parallèle aux passages
#' balaie le champ ; chaque sommet où cette ligne touche la bordure par
#' l'intérieur (coin rentrant ou pointe d'un obstacle) ouvre ou ferme une
#' cellule. Dans chaque cellule, chaque passage est une seule ligne continue :
#' la machine n'a jamais à traverser un obstacle ou une échancrure du champ.
#'
#' @param field Surface à décomposer (`sfc`), habituellement le champ
#'   intérieur.
#' @param swath_angle_deg Direction des passages (degrés, sens antihoraire
#'   depuis l'Est).
#' @param min_cell_area Les cellules plus petites que cette surface (m²) sont
#'   retirées.
#' @return Un data frame `sf` de POLYGON avec une colonne `cell_id`.
#' @examples
#' champ_interieur <- generate_headland(prepare_field(example_field()), 24)
#' cellules <- decompose_field(champ_interieur, swath_angle_deg = 0)
#' cellules
#' plot(cellules["cell_id"])
#' @export
decompose_field <- function(field, swath_angle_deg, min_cell_area = 1) {
  field <- sf::st_union(sf::st_geometry(field))
  field_crs <- sf::st_crs(field)
  directions <- swath_direction_vectors(swath_angle_deg)
  field_vertices <- sf::st_coordinates(field)
  ring_key <- paste(field_vertices[, "L1"], field_vertices[, "L2"])
  field_extent <- sqrt(sum(apply(field_vertices[, c("X", "Y")], 2, function(v) diff(range(v)))^2))
  tolerance <- 1e-6 * max(1, field_extent)
  snap_tolerance <- 1e-3
  extension <- 1e-2

  split_segments <- list()
  for (one_ring in unique(ring_key)) {
    ring_coordinates <- field_vertices[ring_key == one_ring, c("X", "Y"), drop = FALSE]
    ring_coordinates <- ring_coordinates[-nrow(ring_coordinates), , drop = FALSE]  # retirer le sommet de fermeture
    n_vertices <- nrow(ring_coordinates)
    if (n_vertices < 3) next
    sweep_position <- as.vector(ring_coordinates %*% directions$across)
    # voisins à une position de balayage différente (ignore les côtés parallèles aux passages)
    previous_position <- next_position <- rep(NA_real_, n_vertices)
    for (vertex_index in seq_len(n_vertices)) {
      for (step in seq_len(n_vertices - 1)) {
        candidate <- sweep_position[((vertex_index - 1 - step) %% n_vertices) + 1]
        if (abs(candidate - sweep_position[vertex_index]) > tolerance) { previous_position[vertex_index] <- candidate; break }
      }
      for (step in seq_len(n_vertices - 1)) {
        candidate <- sweep_position[((vertex_index - 1 + step) %% n_vertices) + 1]
        if (abs(candidate - sweep_position[vertex_index]) > tolerance) { next_position[vertex_index] <- candidate; break }
      }
    }
    is_local_extremum <- (previous_position - sweep_position) * (next_position - sweep_position) > 0
    is_local_extremum[is.na(is_local_extremum)] <- FALSE

    for (vertex_index in which(is_local_extremum)) {
      vertex <- ring_coordinates[vertex_index, ]
      slice_line <- sf::st_sfc(sf::st_linestring(rbind(
        vertex - 2 * field_extent * directions$along,
        vertex + 2 * field_extent * directions$along)), crs = field_crs)
      slice_pieces <- suppressWarnings(sf::st_intersection(slice_line, field))
      slice_pieces <- extract_linestrings(slice_pieces)
      if (length(slice_pieces) == 0) next
      # GEOS peut couper la tranche au sommet lui-même : on regroupe les morceaux
      # qui touchent le sommet et on mesure leur étendue de chaque côté
      vertex_along <- sum(vertex * directions$along)
      touching_extent <- NULL
      for (piece_index in seq_along(slice_pieces)) {
        piece_along <- as.vector(line_coordinates(slice_pieces[piece_index]) %*% directions$along)
        touches_vertex <- min(piece_along) - snap_tolerance <= vertex_along &&
          max(piece_along) + snap_tolerance >= vertex_along
        if (touches_vertex) touching_extent <- range(c(touching_extent, piece_along))
      }
      if (is.null(touching_extent)) next
      vertex_is_inside_slice <- touching_extent[1] < vertex_along - snap_tolerance &&
        touching_extent[2] > vertex_along + snap_tolerance
      if (vertex_is_inside_slice) {
        vertex_across <- sum(vertex * directions$across)
        # le sommet est gardé comme nœud pour que les cellules soient coupées exactement là
        split_segments[[length(split_segments) + 1]] <- sf::st_linestring(rbind(
          vertex_across * directions$across + (touching_extent[1] - extension) * directions$along,
          vertex,
          vertex_across * directions$across + (touching_extent[2] + extension) * directions$along))
      }
    }
  }

  if (length(split_segments) == 0) {
    field_parts <- sf::st_cast(sf::st_cast(field, "MULTIPOLYGON"), "POLYGON")
    return(renumber_cells(sf::st_sf(cell_id = seq_along(field_parts), geometry = field_parts)))
  }

  boundary_lines <- sf::st_cast(sf::st_boundary(field), "MULTILINESTRING")
  noded_lines <- sf::st_union(c(boundary_lines, sf::st_sfc(split_segments, crs = field_crs)))
  cells <- sf::st_collection_extract(sf::st_polygonize(noded_lines), "POLYGON")
  cells <- sf::st_cast(cells, "POLYGON")
  cell_inside_field <- as.vector(sf::st_within(sf::st_point_on_surface(cells), field, sparse = FALSE))
  cells <- cells[cell_inside_field]
  cells <- cells[as.numeric(sf::st_area(cells)) >= min_cell_area]
  # redécouper par le champ pour retirer les petits prolongements des lignes de coupe
  cells <- extract_polygons(sf::st_make_valid(sf::st_intersection(cells, field)))
  cells <- sf::st_cast(sf::st_cast(cells, "MULTIPOLYGON"), "POLYGON")
  cells <- cells[as.numeric(sf::st_area(cells)) >= min_cell_area]
  renumber_cells(sf::st_sf(cell_id = seq_along(cells), geometry = cells))
}

renumber_cells <- function(cells) {
  # ordonner les cellules (en bas à gauche d'abord) pour des identifiants stables
  cell_centres <- sf::st_coordinates(sf::st_point_on_surface(sf::st_geometry(cells)))
  cells <- cells[order(cell_centres[, "X"], cell_centres[, "Y"]), ]
  cells$cell_id <- seq_len(nrow(cells))
  cells$area_ha <- as.numeric(sf::st_area(cells)) / 1e4
  rownames(cells) <- NULL
  cells[, c("cell_id", "area_ha")]
}
