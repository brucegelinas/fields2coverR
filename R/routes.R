# Motifs d'ordre des passages ----

#' Ordre dans lequel les passages d'une cellule sont parcourus
#'
#' Mêmes motifs que les planificateurs de route de Fields2Cover :
#' * `"boustrophedon"` : 1, 2, 3, ... (aller-retour sur des passages
#'   voisins).
#' * `"snake"` (serpent) : sauter un passage à l'aller et faire les passages
#'   sautés au retour (1, 3, 5, ..., 6, 4, 2). Les virages couvrent deux
#'   largeurs, ce qui convient aux machines dont le diamètre de braquage
#'   dépasse la largeur de travail.
#' * `"spiral"` (spirale) : par groupes de `spiral_size` passages, alterner
#'   entre les passages extérieurs du groupe en progressant vers le centre
#'   (1, 6, 2, 5, 3, 4).
#' * `"custom"` (personnalisé) : l'ordre donné dans `custom_order`.
#'
#' @param n_swaths Nombre de passages dans la cellule.
#' @param pattern Un des motifs ci-dessus.
#' @param spiral_size Taille des groupes pour le motif en spirale.
#' @param custom_order Vecteur d'entiers, une permutation de `1:n_swaths`.
#' @return Un vecteur d'entiers donnant l'ordre de visite.
#' @examples
#' swath_visit_order(8, "boustrophedon")
#' swath_visit_order(8, "snake")
#' swath_visit_order(8, "spiral", spiral_size = 4)
#' @export
swath_visit_order <- function(n_swaths,
                              pattern = c("boustrophedon", "snake", "spiral", "custom"),
                              spiral_size = 6, custom_order = NULL) {
  pattern <- match.arg(pattern)
  if (n_swaths <= 1) return(seq_len(n_swaths))
  switch(pattern,
    boustrophedon = seq_len(n_swaths),
    snake = {
      odd_swaths <- seq(1, n_swaths, by = 2)
      even_swaths <- rev(seq(2, n_swaths, by = 2))
      c(odd_swaths, even_swaths)
    },
    spiral = {
      group_starts <- seq(1, n_swaths, by = spiral_size)
      unlist(lapply(group_starts, function(group_start) {
        group_members <- group_start:min(n_swaths, group_start + spiral_size - 1)
        outside_in <- rbind(group_members, rev(group_members))[seq_along(group_members)]
        outside_in
      }))
    },
    custom = {
      if (is.null(custom_order) || !setequal(custom_order, seq_len(n_swaths))) {
        stop("custom_order doit \u00eatre une permutation de 1:", n_swaths)
      }
      as.integer(custom_order)
    }
  )
}

swath_endpoints <- function(swath_geometry) {
  swath_coordinates <- unname(line_coordinates(swath_geometry))
  list(start = swath_coordinates[1, ], end = swath_coordinates[nrow(swath_coordinates), ])
}

# Planification de la route ----

#' Planifier l'ordre et le sens de parcours de tous les passages
#'
#' Dans chaque cellule, les passages suivent `pattern` ; chaque passage est
#' parcouru dans le sens dont le début est le plus proche de la fin du
#' passage précédent (ce qui donne l'aller-retour). Les cellules sont
#' enchaînées de façon gloutonne : la cellule suivante est celle dont le point
#' d'entrée est le plus proche de la position actuelle.
#'
#' @param swaths Passages issus de [generate_swaths()] (éventuellement
#'   plusieurs cellules, identifiées par `cell_id`).
#' @inheritParams swath_visit_order
#' @param start_point `c(x, y)` facultatif près duquel la route doit
#'   commencer (p. ex. l'entrée du champ), dans le SCR du champ.
#' @return Les passages dans l'ordre de parcours, sous forme de data frame
#'   `sf`, avec les colonnes `route_order`, `reversed` (TRUE si parcouru
#'   à contresens de la direction du passage) et `enters_new_cell`.
#' @examples
#' champ_interieur <- generate_headland(prepare_field(example_field()), 24)
#' cellules <- decompose_field(champ_interieur, 0)
#' passages <- do.call(rbind, lapply(seq_len(nrow(cellules)), function(rang_cellule) {
#'   generate_swaths(cellules[rang_cellule, ], 0, 12, cell_id = cellules$cell_id[rang_cellule])
#' }))
#' route <- plan_route(passages, pattern = "snake")
#' head(sf::st_drop_geometry(route))
#' @seealso [fields2coverR-package] pour le flux de travail complet, du
#'   shapefile au rapport.
#' @export
plan_route <- function(swaths,
                       pattern = c("boustrophedon", "snake", "spiral", "custom"),
                       spiral_size = 6, custom_order = NULL, start_point = NULL) {
  pattern <- match.arg(pattern)
  cell_ids <- unique(swaths$cell_id)
  cell_sequences <- lapply(cell_ids, function(one_cell) {
    cell_rows <- which(swaths$cell_id == one_cell)
    cell_rows[swath_visit_order(length(cell_rows), pattern, spiral_size, custom_order)]
  })
  names(cell_sequences) <- cell_ids
  endpoints <- lapply(sf::st_geometry(swaths), swath_endpoints)

  orient_sequence <- function(row_sequence, current_position) {
    reversed_flags <- logical(length(row_sequence))
    for (sequence_index in seq_along(row_sequence)) {
      swath_ends <- endpoints[[row_sequence[sequence_index]]]
      if (is.null(current_position)) {
        reversed_flags[sequence_index] <- FALSE
      } else {
        distance_to_start <- sum((swath_ends$start - current_position)^2)
        distance_to_end <- sum((swath_ends$end - current_position)^2)
        reversed_flags[sequence_index] <- distance_to_end < distance_to_start
      }
      current_position <- if (reversed_flags[sequence_index]) swath_ends$start else swath_ends$end
    }
    list(rows = row_sequence, reversed = reversed_flags, end_position = current_position)
  }

  remaining_cells <- as.character(cell_ids)
  current_position <- start_point
  route_rows <- integer(0)
  route_reversed <- logical(0)
  route_new_cell <- logical(0)
  while (length(remaining_cells) > 0) {
    best_option <- NULL
    for (one_cell in remaining_cells) {
      for (row_sequence in list(cell_sequences[[one_cell]], rev(cell_sequences[[one_cell]]))) {
        first_ends <- endpoints[[row_sequence[1]]]
        entry_distance <- if (is.null(current_position)) 0 else
          min(sum((first_ends$start - current_position)^2), sum((first_ends$end - current_position)^2))
        if (is.null(best_option) || entry_distance < best_option$distance) {
          best_option <- list(cell = one_cell, rows = row_sequence, distance = entry_distance)
        }
      }
      if (is.null(current_position)) break  # première cellule : garder l'ordre naturel
    }
    oriented <- orient_sequence(best_option$rows, current_position)
    route_rows <- c(route_rows, oriented$rows)
    route_reversed <- c(route_reversed, oriented$reversed)
    route_new_cell <- c(route_new_cell, length(route_rows) > length(oriented$rows),
                        rep(FALSE, length(oriented$rows) - 1))
    current_position <- oriented$end_position
    remaining_cells <- setdiff(remaining_cells, best_option$cell)
  }

  route <- swaths[route_rows, ]
  driven_geometries <- lapply(seq_along(route_rows), function(route_index) {
    swath_coordinates <- line_coordinates(sf::st_geometry(route)[route_index])
    if (route_reversed[route_index]) swath_coordinates <- swath_coordinates[nrow(swath_coordinates):1, , drop = FALSE]
    sf::st_linestring(swath_coordinates)
  })
  sf::st_geometry(route) <- sf::st_sfc(driven_geometries, crs = sf::st_crs(swaths))
  route$route_order <- seq_along(route_rows)
  route$reversed <- route_reversed
  route$enters_new_cell <- route_new_cell
  rownames(route) <- NULL
  route
}
