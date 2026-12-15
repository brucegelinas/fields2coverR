# Outils pour les polylignes (anneaux fermés de tournière) ----

ring_profile <- function(ring_geometry) {
  ring_coordinates <- unname(line_coordinates(ring_geometry))
  segment_lengths <- sqrt(rowSums(diff(ring_coordinates)^2))
  list(coordinates = ring_coordinates,
       cumulative = c(0, cumsum(segment_lengths)),
       total_length = sum(segment_lengths))
}

project_on_ring <- function(profile, point) {
  ring_coordinates <- profile$coordinates
  best <- list(distance = Inf, position = 0)
  for (segment_index in seq_len(nrow(ring_coordinates) - 1)) {
    segment_start <- ring_coordinates[segment_index, ]
    segment_vector <- ring_coordinates[segment_index + 1, ] - segment_start
    segment_squared <- sum(segment_vector^2)
    if (segment_squared == 0) next
    fraction <- min(1, max(0, sum((point - segment_start) * segment_vector) / segment_squared))
    projected <- segment_start + fraction * segment_vector
    distance <- sqrt(sum((point - projected)^2))
    if (distance < best$distance) {
      best <- list(distance = distance,
                   position = profile$cumulative[segment_index] + fraction * sqrt(segment_squared))
    }
  }
  best
}

pose_on_ring <- function(profile, position, travel_sign) {
  position <- position %% profile$total_length
  segment_index <- max(1, min(findInterval(position, profile$cumulative, rightmost.closed = TRUE),
                              nrow(profile$coordinates) - 1))
  segment_start <- profile$coordinates[segment_index, ]
  segment_vector <- profile$coordinates[segment_index + 1, ] - segment_start
  segment_length <- sqrt(sum(segment_vector^2))
  point <- unname(segment_start + segment_vector * (position - profile$cumulative[segment_index]) / segment_length)
  heading <- atan2(segment_vector[2], segment_vector[1]) + if (travel_sign < 0) pi else 0
  c(point, wrap_to_pi(heading))
}

ring_stretch_poses <- function(profile, from_position, to_position, travel_sign, step_m) {
  travelled <- if (travel_sign > 0) (to_position - from_position) %% profile$total_length else
    (from_position - to_position) %% profile$total_length
  n_steps <- max(1, ceiling(travelled / step_m))
  positions <- from_position + travel_sign * travelled * (0:n_steps) / n_steps
  # inclure les coins de l'anneau pour que le trajet le suive exactement
  corner_positions <- profile$cumulative[-length(profile$cumulative)]
  unwrapped_corners <- unlist(lapply(-1:2, function(lap) corner_positions + lap * profile$total_length))
  low <- min(positions); high <- max(positions)
  inner_corners <- unwrapped_corners[unwrapped_corners > low & unwrapped_corners < high]
  positions <- sort(unique(c(positions, inner_corners)), decreasing = travel_sign < 0)
  poses <- t(vapply(positions, function(one_position) pose_on_ring(profile, one_position, travel_sign), numeric(3)))
  data.frame(x = poses[, 1], y = poses[, 2], heading = poses[, 3], direction = 1)
}

# Construction des segments ----

straight_poses <- function(line_geometry, step_m) {
  line_points <- line_coordinates(line_geometry)
  pieces <- lapply(seq_len(nrow(line_points) - 1), function(piece_index) {
    piece_start <- unname(line_points[piece_index, ])
    piece_end <- unname(line_points[piece_index + 1, ])
    piece_length <- sqrt(sum((piece_end - piece_start)^2))
    n_steps <- max(1, ceiling(piece_length / step_m))
    fractions <- (if (piece_index == 1) 0:n_steps else 1:n_steps) / n_steps
    data.frame(x = piece_start[1] + fractions * (piece_end[1] - piece_start[1]),
               y = piece_start[2] + fractions * (piece_end[2] - piece_start[2]),
               heading = atan2(piece_end[2] - piece_start[2], piece_end[1] - piece_start[1]),
               direction = 1)
  })
  do.call(rbind, pieces)
}

turn_poses <- function(start_pose, goal_pose, robot, turn_type, step_m) {
  curve <- switch(turn_type,
    dubins = dubins_shortest(start_pose, goal_pose, robot$min_turning_radius),
    reeds_shepp = reeds_shepp_shortest(start_pose, goal_pose, robot$min_turning_radius))
  sample_curve(start_pose, curve, robot$min_turning_radius, step_m)
}

start_and_end_poses <- function(poses) {
  list(start = c(poses$x[1], poses$y[1], poses$heading[1]),
       end = c(poses$x[nrow(poses)], poses$y[nrow(poses)], poses$heading[nrow(poses)]))
}

headland_transition_poses <- function(from_pose, to_pose, ring_profiles, robot, turn_type, step_m) {
  radius <- robot$min_turning_radius
  lead_distance <- 2 * radius
  ring_choice <- NULL
  for (ring_index in seq_along(ring_profiles)) {
    from_projection <- project_on_ring(ring_profiles[[ring_index]], from_pose[1:2])
    to_projection <- project_on_ring(ring_profiles[[ring_index]], to_pose[1:2])
    combined_distance <- from_projection$distance + to_projection$distance
    if (is.null(ring_choice) || combined_distance < ring_choice$distance) {
      ring_choice <- list(index = ring_index, distance = combined_distance,
                          from = from_projection$position, to = to_projection$position)
    }
  }
  if (is.null(ring_choice)) return(NULL)
  profile <- ring_profiles[[ring_choice$index]]
  forward_gap <- (ring_choice$to - ring_choice$from) %% profile$total_length
  travel_sign <- if (forward_gap <= profile$total_length / 2) 1 else -1
  travel_gap <- if (travel_sign > 0) forward_gap else profile$total_length - forward_gap
  if (travel_gap < 2 * lead_distance + step_m) return(NULL)

  entry_position <- ring_choice$from + travel_sign * lead_distance
  exit_position <- ring_choice$to - travel_sign * lead_distance
  entry_pose <- pose_on_ring(profile, entry_position, travel_sign)
  exit_pose <- pose_on_ring(profile, exit_position, travel_sign)
  rbind(turn_poses(from_pose, entry_pose, robot, turn_type, step_m),
        ring_stretch_poses(profile, entry_position, exit_position, travel_sign, step_m)[-1, ],
        turn_poses(exit_pose, to_pose, robot, turn_type, step_m)[-1, ])
}

# Planification du trajet ----

#' Transformer une route en trajet carrossable
#'
#' Équivalent de `PathPlanning::planPath()` de Fields2Cover. Les passages
#' sont parcourus en ligne droite ; les passages successifs sont reliés par
#' des courbes de Dubins (marche avant seulement) ou de Reeds-Shepp (avec
#' marche arrière) au rayon de braquage minimal. Quand la route passe à une
#' autre cellule et que `headland_passes` est fourni, la machine longe le tour
#' de tournière le plus intérieur au lieu de traverser la culture.
#'
#' @param route Résultat de [plan_route()].
#' @param robot Résultat de [make_robot()].
#' @param turn_type `"dubins"` ou `"reeds_shepp"`.
#' @param headland_passes Résultat facultatif de
#'   [generate_headland_passes()].
#' @param drive_headland_passes `"none"` (aucun), `"after"` (finir par les
#'   tours de tournière, le plus intérieur d'abord) ou `"before"` (commencer
#'   par eux, le plus extérieur d'abord).
#' @param step_m Distance entre les points du trajet (m).
#' @return Un data frame de positions : `x`, `y`, `heading` (cap, rad),
#'   `direction` (1 marche avant, -1 marche arrière), `segment_type`
#'   ("swath" = passage, "turn" = virage, "headland_transition" = transition
#'   en tournière, "headland_pass" = tour de tournière), `segment_id`,
#'   `swath_id`, `cell_id` et la distance cumulée `distance_m`. Le SCR est
#'   conservé dans `attr(path, "crs")`.
#' @examples
#' \donttest{
#' pulverisateur <- make_robot(12, 6)
#' limite_champ <- prepare_field(example_field())
#' champ_interieur <- generate_headland(limite_champ, 24)
#' tours_tourniere <- generate_headland_passes(limite_champ, 12, 2)
#' cellules <- decompose_field(champ_interieur, 0)
#' passages <- do.call(rbind, lapply(seq_len(nrow(cellules)), function(rang_cellule) {
#'   generate_swaths(cellules[rang_cellule, ], 0, 12, cell_id = cellules$cell_id[rang_cellule])
#' }))
#' route <- plan_route(passages, "boustrophedon")
#' trajet <- plan_path(route, pulverisateur, turn_type = "dubins",
#'                     headland_passes = tours_tourniere, drive_headland_passes = "after")
#' head(trajet)
#' path_metrics(trajet, pulverisateur)
#' }
#' @seealso [fields2coverR-package] pour le flux de travail complet, du
#'   shapefile au rapport.
#' @export
plan_path <- function(route, robot,
                      turn_type = c("dubins", "reeds_shepp"),
                      headland_passes = NULL,
                      drive_headland_passes = c("none", "after", "before"),
                      step_m = 1) {
  turn_type <- match.arg(turn_type)
  drive_headland_passes <- match.arg(drive_headland_passes)
  path_pieces <- list()
  segment_counter <- 0L
  add_piece <- function(poses, segment_type, swath_id = NA_integer_, cell_id = NA_integer_) {
    if (is.null(poses) || nrow(poses) == 0) return(invisible())
    segment_counter <<- segment_counter + 1L
    poses$segment_type <- segment_type
    poses$segment_id <- segment_counter
    poses$swath_id <- swath_id
    poses$cell_id <- cell_id
    path_pieces[[length(path_pieces) + 1]] <<- poses
  }
  current_pose <- function() {
    last_piece <- path_pieces[[length(path_pieces)]]
    c(last_piece$x[nrow(last_piece)], last_piece$y[nrow(last_piece)], last_piece$heading[nrow(last_piece)])
  }

  transition_profiles <- NULL
  pass_groups <- NULL
  if (!is.null(headland_passes) && nrow(headland_passes) > 0) {
    innermost <- headland_passes[headland_passes$pass_number == max(headland_passes$pass_number), ]
    transition_profiles <- lapply(sf::st_geometry(innermost), ring_profile)
    pass_numbers_in_order <- sort(unique(headland_passes$pass_number),
                                  decreasing = drive_headland_passes == "after")
    pass_groups <- lapply(pass_numbers_in_order, function(one_pass) {
      lapply(sf::st_geometry(headland_passes)[headland_passes$pass_number == one_pass], ring_profile)
    })
  }

  drive_rings <- function() {
    lead_distance <- 2 * robot$min_turning_radius
    for (ring_group in pass_groups) {
      remaining_rings <- seq_along(ring_group)
      while (length(remaining_rings) > 0) {
        if (length(path_pieces) == 0) {
          profile <- ring_group[[remaining_rings[1]]]
          remaining_rings <- remaining_rings[-1]
          add_piece(ring_stretch_poses(profile, 0, profile$total_length - step_m, 1, step_m), "headland_pass")
          next
        }
        from_pose <- current_pose()
        # l'anneau le plus proche de ce tour d'abord
        projections <- lapply(remaining_rings, function(ring_index) project_on_ring(ring_group[[ring_index]], from_pose[1:2]))
        nearest <- which.min(vapply(projections, function(projection) projection$distance, numeric(1)))
        profile <- ring_group[[remaining_rings[nearest]]]
        remaining_rings <- remaining_rings[-nearest]
        # parcourir l'anneau dans le sens qui donne la manoeuvre d'entrée la plus courte
        entry_options <- lapply(c(1, -1), function(travel_sign) {
          entry_position <- projections[[nearest]]$position + travel_sign * lead_distance
          entry_pose <- pose_on_ring(profile, entry_position, travel_sign)
          connection <- turn_poses(from_pose, entry_pose, robot, turn_type, step_m)
          list(travel_sign = travel_sign, entry_position = entry_position, connection = connection,
               connection_length = sum(sqrt(diff(connection$x)^2 + diff(connection$y)^2)))
        })
        best_entry <- entry_options[[which.min(vapply(entry_options, function(option) option$connection_length, numeric(1)))]]
        connection_type <- if (projections[[nearest]]$distance > 2 * robot$operating_width) "headland_transition" else "turn"
        add_piece(best_entry$connection[-1, ], connection_type)
        add_piece(ring_stretch_poses(profile, best_entry$entry_position,
                                     best_entry$entry_position + best_entry$travel_sign * (profile$total_length - lead_distance),
                                     best_entry$travel_sign, step_m)[-1, ],
                  "headland_pass")
      }
    }
  }

  if (drive_headland_passes == "before" && !is.null(pass_groups)) drive_rings()

  for (route_index in seq_len(nrow(route))) {
    swath_poses <- straight_poses(sf::st_geometry(route)[route_index], step_m)
    swath_ends <- start_and_end_poses(swath_poses)
    if (length(path_pieces) > 0) {
      from_pose <- current_pose()
      connection <- NULL
      connection_type <- "turn"
      if (isTRUE(route$enters_new_cell[route_index]) && !is.null(transition_profiles)) {
        connection <- headland_transition_poses(from_pose, swath_ends$start, transition_profiles,
                                                robot, turn_type, step_m)
        connection_type <- "headland_transition"
      }
      if (is.null(connection)) {
        connection <- turn_poses(from_pose, swath_ends$start, robot, turn_type, step_m)
        if (isTRUE(route$enters_new_cell[route_index])) connection_type <- "headland_transition"
      }
      add_piece(connection[-c(1, nrow(connection)), ], connection_type)
    }
    add_piece(swath_poses, "swath", route$swath_id[route_index], route$cell_id[route_index])
  }

  if (drive_headland_passes == "after" && !is.null(pass_groups)) drive_rings()

  path <- do.call(rbind, path_pieces)
  step_lengths <- c(0, sqrt(diff(path$x)^2 + diff(path$y)^2))
  path$distance_m <- cumsum(step_lengths)
  rownames(path) <- NULL
  attr(path, "crs") <- sf::st_crs(route)
  path
}

#' Statistiques sommaires d'un trajet
#'
#' @param path Résultat de [plan_path()].
#' @param robot Résultat de [make_robot()].
#' @return Un data frame d'une ligne avec les longueurs (m), le nombre de
#'   virages, le nombre de manœuvres en marche arrière et une durée estimée
#'   (min).
#' @examples
#' \donttest{
#' plan <- plan_field_coverage(example_field(), make_robot(12, 6), angle_step_deg = 10)
#' path_metrics(plan$path, plan$robot)
#' }
#' @export
path_metrics <- function(path, robot) {
  step_lengths <- c(0, sqrt(diff(path$x)^2 + diff(path$y)^2))
  # un pas appartient au segment du point d'arrivée
  length_by_type <- tapply(step_lengths, path$segment_type, sum)
  get_length <- function(type) if (type %in% names(length_by_type)) unname(length_by_type[type]) else 0
  working_length <- get_length("swath") + get_length("headland_pass")
  manoeuvre_length <- get_length("turn") + get_length("headland_transition")
  turn_segments <- unique(path$segment_id[path$segment_type == "turn"])
  reverse_changes <- sum(diff(path$direction) != 0 & path$direction[-1] < 0)
  data.frame(
    total_length_m = working_length + manoeuvre_length,
    swath_length_m = get_length("swath"),
    headland_pass_length_m = get_length("headland_pass"),
    turn_length_m = get_length("turn"),
    transition_length_m = get_length("headland_transition"),
    n_turns = length(turn_segments),
    n_reverse_manoeuvres = reverse_changes,
    estimated_time_min = (working_length / (robot$forward_speed_kmh / 3.6) +
                          manoeuvre_length / (robot$turning_speed_kmh / 3.6)) / 60
  )
}
