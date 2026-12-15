# Courbes de virage : outils communs ----
# Une courbe est une liste de segments. Chaque segment a une valeur de braquage
# (+1 = arc à gauche, -1 = arc à droite, 0 = ligne droite) et une longueur
# signée exprimée en rayons de braquage (négative = parcourue en marche
# arrière). Pour un arc, la longueur est l'angle parcouru en radians.

make_curve <- function(steering, unit_lengths, word) {
  keep <- abs(unit_lengths) > 1e-10
  list(steering = steering[keep], unit_lengths = unit_lengths[keep], word = word,
       total_unit_length = sum(abs(unit_lengths)))
}

advance_pose <- function(pose, steering, signed_distance, radius) {
  if (steering == 0) {
    c(pose[1] + signed_distance * cos(pose[3]),
      pose[2] + signed_distance * sin(pose[3]),
      pose[3])
  } else {
    curvature <- steering / radius
    new_heading <- pose[3] + curvature * signed_distance
    c(pose[1] + (sin(new_heading) - sin(pose[3])) / curvature,
      pose[2] + (cos(pose[3]) - cos(new_heading)) / curvature,
      new_heading)
  }
}

#' Échantillonner une courbe de virage en positions
#'
#' @param start_pose Vecteur numérique `c(x, y, cap_rad)`.
#' @param curve Une courbe issue de [dubins_shortest()] ou de
#'   [reeds_shepp_shortest()].
#' @param radius Rayon de braquage (m).
#' @param step_m Distance entre les positions échantillonnées (m).
#' @return Un data frame avec `x`, `y`, `heading` (cap, rad) et `direction`
#'   (1 marche avant, -1 marche arrière).
#' @examples
#' courbe <- dubins_shortest(c(0, 0, 0), c(0, 12, pi), radius = 6)
#' positions <- sample_curve(c(0, 0, 0), courbe, radius = 6, step_m = 1)
#' plot(positions$x, positions$y, type = "l", asp = 1)
#' @export
sample_curve <- function(start_pose, curve, radius, step_m = 0.5) {
  start_pose <- unname(start_pose)
  current_pose <- start_pose
  sampled <- list(data.frame(x = start_pose[1], y = start_pose[2],
                             heading = start_pose[3], direction = 1))
  for (segment_index in seq_along(curve$steering)) {
    segment_distance <- curve$unit_lengths[segment_index] * radius
    n_steps <- max(1, ceiling(abs(segment_distance) / step_m))
    step_distances <- segment_distance * seq_len(n_steps) / n_steps
    segment_poses <- t(vapply(step_distances, function(distance_from_segment_start) {
      advance_pose(current_pose, curve$steering[segment_index], distance_from_segment_start, radius)
    }, numeric(3)))
    sampled[[length(sampled) + 1]] <- data.frame(
      x = segment_poses[, 1], y = segment_poses[, 2], heading = segment_poses[, 3],
      direction = sign(segment_distance))
    current_pose <- segment_poses[n_steps, ]
  }
  sampled_poses <- do.call(rbind, sampled)
  if (nrow(sampled_poses) > 1) sampled_poses$direction[1] <- sampled_poses$direction[2]
  sampled_poses$heading <- wrap_to_pi(sampled_poses$heading)
  sampled_poses
}

curve_end_pose <- function(start_pose, curve, radius) {
  current_pose <- start_pose
  for (segment_index in seq_along(curve$steering)) {
    current_pose <- advance_pose(current_pose, curve$steering[segment_index],
                                 curve$unit_lengths[segment_index] * radius, radius)
  }
  current_pose
}

goal_in_start_frame <- function(start_pose, goal_pose, radius) {
  delta_x <- goal_pose[1] - start_pose[1]
  delta_y <- goal_pose[2] - start_pose[2]
  c(( delta_x * cos(start_pose[3]) + delta_y * sin(start_pose[3])) / radius,
    (-delta_x * sin(start_pose[3]) + delta_y * cos(start_pose[3])) / radius,
    mod_2pi(goal_pose[3] - start_pose[3]))
}

# ne garder que les courbes qui atteignent vraiment le but (protège des cas dégénérés)
pick_shortest_valid <- function(candidate_curves, start_pose, goal_pose, radius) {
  best_curve <- NULL
  for (candidate in candidate_curves) {
    if (is.null(candidate) || any(!is.finite(candidate$unit_lengths))) next
    reached_pose <- curve_end_pose(start_pose, candidate, radius)
    position_error <- sqrt(sum((reached_pose[1:2] - goal_pose[1:2])^2))
    heading_error <- abs(wrap_to_pi(reached_pose[3] - goal_pose[3]))
    if (position_error > 1e-6 * max(1, radius) || heading_error > 1e-6) next
    if (is.null(best_curve) || candidate$total_unit_length < best_curve$total_unit_length) {
      best_curve <- candidate
    }
  }
  best_curve
}

# Courbes de Dubins (marche avant seulement) ----

#' Plus courte courbe de Dubins entre deux positions
#'
#' Trajet en marche avant seulement, fait d'arcs de rayon minimal et de lignes
#' droites (mots LSL, RSR, LSR, RSL, RLR, LRL ; Dubins, 1957). Équivalent des
#' `DubinsCurves` de Fields2Cover.
#'
#' @param start_pose,goal_pose Vecteurs numériques `c(x, y, cap_rad)`.
#' @param radius Rayon de braquage minimal (m).
#' @return Une courbe (liste) avec `steering`, `unit_lengths`, `word` et
#'   `total_unit_length` ; multiplier `total_unit_length` par `radius` pour
#'   obtenir des mètres.
#' @examples
#' # Demi-tour entre deux passages espacés de 12 m, rayon de 6 m
#' courbe <- dubins_shortest(c(0, 0, 0), c(0, 12, pi), radius = 6)
#' courbe$word
#' courbe$total_unit_length * 6   # longueur en mètres
#' @export
dubins_shortest <- function(start_pose, goal_pose, radius) {
  delta_x <- goal_pose[1] - start_pose[1]
  delta_y <- goal_pose[2] - start_pose[2]
  scaled_distance <- sqrt(delta_x^2 + delta_y^2) / radius
  line_angle <- mod_2pi(atan2(delta_y, delta_x))
  alpha <- mod_2pi(start_pose[3] - line_angle)
  beta <- mod_2pi(goal_pose[3] - line_angle)
  d <- scaled_distance
  sin_a <- sin(alpha); cos_a <- cos(alpha)
  sin_b <- sin(beta);  cos_b <- cos(beta)
  cos_ab <- cos(alpha - beta)

  candidates <- list()
  # LSL
  p_squared <- 2 + d^2 - 2 * cos_ab + 2 * d * (sin_a - sin_b)
  if (p_squared >= 0) {
    angle_term <- atan2(cos_b - cos_a, d + sin_a - sin_b)
    candidates$LSL <- make_curve(c(1, 0, 1),
      c(mod_2pi(-alpha + angle_term), sqrt(p_squared), mod_2pi(beta - angle_term)), "LSL")
  }
  # RSR
  p_squared <- 2 + d^2 - 2 * cos_ab + 2 * d * (sin_b - sin_a)
  if (p_squared >= 0) {
    angle_term <- atan2(cos_a - cos_b, d - sin_a + sin_b)
    candidates$RSR <- make_curve(c(-1, 0, -1),
      c(mod_2pi(alpha - angle_term), sqrt(p_squared), mod_2pi(-beta + angle_term)), "RSR")
  }
  # LSR
  p_squared <- -2 + d^2 + 2 * cos_ab + 2 * d * (sin_a + sin_b)
  if (p_squared >= 0) {
    p_value <- sqrt(p_squared)
    angle_term <- atan2(-cos_a - cos_b, d + sin_a + sin_b) - atan2(-2, p_value)
    candidates$LSR <- make_curve(c(1, 0, -1),
      c(mod_2pi(-alpha + angle_term), p_value, mod_2pi(-beta + angle_term)), "LSR")
  }
  # RSL
  p_squared <- -2 + d^2 + 2 * cos_ab - 2 * d * (sin_a + sin_b)
  if (p_squared >= 0) {
    p_value <- sqrt(p_squared)
    angle_term <- atan2(cos_a + cos_b, d - sin_a - sin_b) - atan2(2, p_value)
    candidates$RSL <- make_curve(c(-1, 0, 1),
      c(mod_2pi(alpha - angle_term), p_value, mod_2pi(beta - angle_term)), "RSL")
  }
  # RLR
  cos_middle <- (6 - d^2 + 2 * cos_ab + 2 * d * (sin_a - sin_b)) / 8
  if (abs(cos_middle) <= 1) {
    middle_angle <- mod_2pi(2 * pi - acos(cos_middle))
    first_angle <- mod_2pi(alpha - atan2(cos_a - cos_b, d - sin_a + sin_b) + middle_angle / 2)
    candidates$RLR <- make_curve(c(-1, 1, -1),
      c(first_angle, middle_angle, mod_2pi(alpha - beta - first_angle + middle_angle)), "RLR")
  }
  # LRL
  cos_middle <- (6 - d^2 + 2 * cos_ab + 2 * d * (sin_b - sin_a)) / 8
  if (abs(cos_middle) <= 1) {
    middle_angle <- mod_2pi(2 * pi - acos(cos_middle))
    first_angle <- mod_2pi(-alpha - atan2(cos_a - cos_b, d + sin_a - sin_b) + middle_angle / 2)
    candidates$LRL <- make_curve(c(1, -1, 1),
      c(first_angle, middle_angle, mod_2pi(beta - alpha - first_angle + middle_angle)), "LRL")
  }
  best_curve <- pick_shortest_valid(candidates, start_pose, goal_pose, radius)
  if (is.null(best_curve)) stop("Aucune courbe de Dubins trouv\u00e9e entre ces positions.")
  best_curve
}

# Courbes de Reeds-Shepp (marche avant et arrière) ----
# Formules de Reeds et Shepp (1990), section 8, pour un rayon de braquage
# unitaire, le but (x, y, phi) étant exprimé dans le repère de départ. Chaque
# famille est résolue pour un cas de base ; les autres cas s'obtiennent par
# les symétries « inversion du temps » (x -> -x, chaque segment parcouru à
# l'envers) et « réflexion » (y -> -y, gauche et droite échangées).

polar_coordinates <- function(x, y) c(sqrt(x^2 + y^2), atan2(y, x))

tau_omega <- function(u, v, xi, eta, phi) {
  delta <- mod_2pi(u - v)
  term_a <- sin(u) - sin(delta)
  term_b <- cos(u) - cos(delta) - 1
  t1 <- atan2(eta * term_a - xi * term_b, xi * term_a + eta * term_b)
  t2 <- 2 * (cos(delta) - cos(v) - cos(u)) + 3
  tau <- if (t2 < 0) mod_2pi(t1 + pi) else mod_2pi(t1)
  c(tau, mod_2pi(tau - u + v - phi))
}

rs_tolerance <- 1e-10

rs_LpSpLp <- function(x, y, phi) {
  polar <- polar_coordinates(x - sin(phi), y - 1 + cos(phi))
  u <- polar[1]; t <- polar[2]
  if (t >= -rs_tolerance) {
    v <- mod_2pi(phi - t)
    if (v >= -rs_tolerance) return(c(t, u, v))
  }
  NULL
}

rs_LpSpRp <- function(x, y, phi) {
  polar <- polar_coordinates(x + sin(phi), y - 1 - cos(phi))
  u_squared <- polar[1]^2
  if (u_squared >= 4) {
    u <- sqrt(u_squared - 4)
    t <- mod_2pi(polar[2] + atan2(2, u))
    v <- mod_2pi(t - phi)
    if (t >= -rs_tolerance && v >= -rs_tolerance) return(c(t, u, v))
  }
  NULL
}

rs_LpRmL <- function(x, y, phi) {
  polar <- polar_coordinates(x - sin(phi), y - 1 + cos(phi))
  if (polar[1] <= 4) {
    u <- -2 * asin(0.25 * polar[1])
    t <- mod_2pi(polar[2] + 0.5 * u + pi)
    v <- mod_2pi(phi - t + u)
    if (t >= -rs_tolerance && u <= rs_tolerance) return(c(t, u, v))
  }
  NULL
}

rs_LpRupLumRm <- function(x, y, phi) {
  xi <- x + sin(phi); eta <- y - 1 - cos(phi)
  rho <- 0.25 * (2 + sqrt(xi^2 + eta^2))
  if (rho <= 1) {
    u <- acos(rho)
    tv <- tau_omega(u, -u, xi, eta, phi)
    if (tv[1] >= -rs_tolerance && tv[2] <= rs_tolerance) return(c(tv[1], u, tv[2]))
  }
  NULL
}

rs_LpRumLumRp <- function(x, y, phi) {
  xi <- x + sin(phi); eta <- y - 1 - cos(phi)
  rho <- (20 - xi^2 - eta^2) / 16
  if (rho >= 0 && rho <= 1) {
    u <- -acos(rho)
    if (u >= -0.5 * pi) {
      tv <- tau_omega(u, u, xi, eta, phi)
      if (tv[1] >= -rs_tolerance && tv[2] >= -rs_tolerance) return(c(tv[1], u, tv[2]))
    }
  }
  NULL
}

rs_LpRmSmLm <- function(x, y, phi) {
  xi <- x - sin(phi); eta <- y - 1 + cos(phi)
  polar <- polar_coordinates(xi, eta)
  if (polar[1] >= 2) {
    r <- sqrt(polar[1]^2 - 4)
    u <- 2 - r
    t <- mod_2pi(polar[2] + atan2(r, -2))
    v <- mod_2pi(phi - 0.5 * pi - t)
    if (t >= -rs_tolerance && u <= rs_tolerance && v <= rs_tolerance) return(c(t, u, v))
  }
  NULL
}

rs_LpRmSmRm <- function(x, y, phi) {
  xi <- x + sin(phi); eta <- y - 1 - cos(phi)
  polar <- polar_coordinates(-eta, xi)
  if (polar[1] >= 2) {
    t <- polar[2]
    u <- 2 - polar[1]
    v <- mod_2pi(t + 0.5 * pi - phi)
    if (t >= -rs_tolerance && u <= rs_tolerance && v <= rs_tolerance) return(c(t, u, v))
  }
  NULL
}

rs_LpRmSLmRp <- function(x, y, phi) {
  xi <- x + sin(phi); eta <- y - 1 - cos(phi)
  polar <- polar_coordinates(xi, eta)
  if (polar[1] >= 2) {
    u <- 4 - sqrt(polar[1]^2 - 4)
    if (u <= rs_tolerance) {
      t <- mod_2pi(atan2((4 - u) * xi - 2 * eta, -2 * xi + (u - 4) * eta))
      v <- mod_2pi(t - phi)
      if (t >= -rs_tolerance && v >= -rs_tolerance) return(c(t, u, v))
    }
  }
  NULL
}

# Construire les 4 variantes symétriques d'une formule.
# `layout` transforme la solution (t, u, v) en longueurs du mot de base ;
# `base_steering` est la suite de braquages du mot de base (L = +1).
rs_symmetric_candidates <- function(formula, x, y, phi, base_steering, layout, word) {
  variants <- list(
    list(x = x,  y = y,  phi = phi,  time_sign = 1,  steering_sign = 1),
    list(x = -x, y = y,  phi = -phi, time_sign = -1, steering_sign = 1),
    list(x = x,  y = -y, phi = -phi, time_sign = 1,  steering_sign = -1),
    list(x = -x, y = -y, phi = phi,  time_sign = -1, steering_sign = -1)
  )
  lapply(variants, function(variant) {
    solution <- formula(variant$x, variant$y, variant$phi)
    if (is.null(solution)) return(NULL)
    steering <- base_steering * variant$steering_sign
    steering_letters <- ifelse(steering > 0, "L", ifelse(steering < 0, "R", "S"))
    make_curve(steering, variant$time_sign * layout(solution),
               paste0(steering_letters, collapse = ""))
  })
}

#' Plus courte courbe de Reeds-Shepp entre deux positions
#'
#' Trajets avec segments en marche avant et en marche arrière (Reeds et
#' Shepp, 1990), comme les `ReedsSheppCurves` de Fields2Cover. Les manœuvres
#' en marche arrière permettent des virages plus serrés quand la tournière
#' est étroite.
#'
#' @inheritParams dubins_shortest
#' @return Une courbe (voir [dubins_shortest()]) ; les `unit_lengths`
#'   négatives sont parcourues en marche arrière.
#' @examples
#' # Demi-tour serré : espacement de 4 m pour un rayon de 6 m
#' courbe <- reeds_shepp_shortest(c(0, 0, 0), c(0, 4, pi), radius = 6)
#' courbe$word
#' courbe$unit_lengths   # valeurs négatives = marche arrière
#' @export
reeds_shepp_shortest <- function(start_pose, goal_pose, radius) {
  goal_local <- goal_in_start_frame(start_pose, goal_pose, radius)
  x <- goal_local[1]; y <- goal_local[2]; phi <- goal_local[3]
  backward_x <- x * cos(phi) + y * sin(phi)
  backward_y <- x * sin(phi) - y * cos(phi)
  half_pi <- 0.5 * pi

  candidates <- c(
    # CSC
    rs_symmetric_candidates(rs_LpSpLp, x, y, phi, c(1, 0, 1), function(s) s, "LSL"),
    rs_symmetric_candidates(rs_LpSpRp, x, y, phi, c(1, 0, -1), function(s) s, "LSR"),
    # CCC
    rs_symmetric_candidates(rs_LpRmL, x, y, phi, c(1, -1, 1), function(s) s, "LRL"),
    rs_symmetric_candidates(rs_LpRmL, backward_x, backward_y, phi, c(1, -1, 1),
                            function(s) c(s[3], s[2], s[1]), "LRL"),
    # CCCC
    rs_symmetric_candidates(rs_LpRupLumRm, x, y, phi, c(1, -1, 1, -1),
                            function(s) c(s[1], s[2], -s[2], s[3]), "LRLR"),
    rs_symmetric_candidates(rs_LpRumLumRp, x, y, phi, c(1, -1, 1, -1),
                            function(s) c(s[1], s[2], s[2], s[3]), "LRLR"),
    # CCSC
    rs_symmetric_candidates(rs_LpRmSmLm, x, y, phi, c(1, -1, 0, 1),
                            function(s) c(s[1], -half_pi, s[2], s[3]), "LRSL"),
    rs_symmetric_candidates(rs_LpRmSmRm, x, y, phi, c(1, -1, 0, -1),
                            function(s) c(s[1], -half_pi, s[2], s[3]), "LRSR"),
    rs_symmetric_candidates(rs_LpRmSmLm, backward_x, backward_y, phi, c(1, 0, -1, 1),
                            function(s) c(s[3], s[2], -half_pi, s[1]), "LSRL"),
    rs_symmetric_candidates(rs_LpRmSmRm, backward_x, backward_y, phi, c(-1, 0, -1, 1),
                            function(s) c(s[3], s[2], -half_pi, s[1]), "RSRL"),
    # CCSCC
    rs_symmetric_candidates(rs_LpRmSLmRp, x, y, phi, c(1, -1, 0, 1, -1),
                            function(s) c(s[1], -half_pi, s[2], -half_pi, s[3]), "LRSLR")
  )
  best_curve <- pick_shortest_valid(candidates, start_pose, goal_pose, radius)
  if (is.null(best_curve)) stop("Aucune courbe de Reeds-Shepp trouv\u00e9e entre ces positions.")
  best_curve
}
