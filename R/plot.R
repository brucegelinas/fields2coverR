# Graphiques ----

pick_font_family <- function(preferred_family) {
  if (identical(preferred_family, "")) return("")
  if (requireNamespace("systemfonts", quietly = TRUE)) {
    installed_families <- unique(systemfonts::system_fonts()$family)
    if (preferred_family %in% installed_families) return(preferred_family)
  }
  ""
}

# Flèches de sens de marche ----

#' Positions des flèches indiquant le sens de marche
#'
#' Place des flèches à intervalle régulier le long des segments du trajet.
#' Chaque flèche pointe dans le sens où la machine avance (en marche arrière,
#' elle pointe vers l'arrière de la machine). Un segment plus court que
#' l'espacement reçoit une flèche en son milieu.
#'
#' @param path Résultat de [plan_path()] (ou `plan$path`).
#' @param arrow_spacing_m Distance entre deux flèches le long d'un segment (m).
#' @param arrow_length_m Longueur d'une flèche (m).
#' @param segment_types Types de segments qui reçoivent des flèches :
#'   `"swath"` (passages), `"headland_pass"` (tours de tournière),
#'   `"headland_transition"` (transitions) et `"turn"` (virages).
#' @return Un data frame avec `x_start`, `y_start`, `x_end`, `y_end`,
#'   `segment_type` et `segment_id`, dans le SCR du trajet.
#' @examples
#' plan <- plan_field_coverage(example_field(), make_robot(12, 6), angle_step_deg = 10)
#' fleches <- direction_arrow_positions(plan$path, arrow_spacing_m = 100, arrow_length_m = 8)
#' head(fleches)
#' @export
direction_arrow_positions <- function(path, arrow_spacing_m, arrow_length_m,
                                      segment_types = c("swath", "headland_pass")) {
  arrow_rows <- lapply(unique(path$segment_id[path$segment_type %in% segment_types]), function(one_segment) {
    rows <- which(path$segment_id == one_segment)
    if (length(rows) < 2) return(NULL)
    distance_in_segment <- path$distance_m[rows] - path$distance_m[rows[1]]
    segment_length <- distance_in_segment[length(rows)]
    if (segment_length <= 0) return(NULL)
    arrow_centres <- if (segment_length < arrow_spacing_m) segment_length / 2 else
      seq(arrow_spacing_m / 2, segment_length, by = arrow_spacing_m)
    centre_x <- stats::approx(distance_in_segment, path$x[rows], arrow_centres, ties = "ordered")$y
    centre_y <- stats::approx(distance_in_segment, path$y[rows], arrow_centres, ties = "ordered")$y
    nearest_rows <- rows[findInterval(arrow_centres, distance_in_segment, all.inside = TRUE)]
    travel_heading <- path$heading[nearest_rows] + ifelse(path$direction[nearest_rows] < 0, pi, 0)
    half_length <- arrow_length_m / 2
    data.frame(x_start = centre_x - half_length * cos(travel_heading),
               y_start = centre_y - half_length * sin(travel_heading),
               x_end = centre_x + half_length * cos(travel_heading),
               y_end = centre_y + half_length * sin(travel_heading),
               segment_type = path$segment_type[rows[1]],
               segment_id = one_segment)
  })
  arrow_rows <- arrow_rows[!vapply(arrow_rows, is.null, logical(1))]
  if (length(arrow_rows) == 0) {
    return(data.frame(x_start = numeric(0), y_start = numeric(0), x_end = numeric(0),
                      y_end = numeric(0), segment_type = character(0), segment_id = integer(0)))
  }
  do.call(rbind, arrow_rows)
}

#' Carte d'un plan de couverture
#'
#' Champ, tours de tournière, passages, virages et transitions, avec le point
#' de départ marqué et des flèches qui indiquent le sens de marche de la
#' machine. Nécessite 'ggplot2' ; les mots colorés du sous-titre utilisent
#' 'ggtext' s'il est installé.
#'
#' @param plan Résultat de [plan_field_coverage()].
#' @param title Titre du graphique.
#' @param show_cells Tracer les limites des cellules ?
#' @param show_direction_arrows Ajouter des flèches de sens de marche ?
#' @param arrow_spacing_m Distance entre deux flèches le long d'un passage
#'   ou d'un tour de tournière (m). Par défaut, environ un sixième de la
#'   diagonale du champ, si bien que chaque passage reçoit une à six
#'   flèches.
#' @param arrow_length_m Longueur des flèches (m). Par défaut, 70 % de la
#'   largeur de travail.
#' @param arrow_segment_types Types de segments qui reçoivent des flèches
#'   (voir [direction_arrow_positions()]). Par défaut : passages, tours de
#'   tournière et transitions (lignes jaunes) ; ajoutez `"turn"` pour les
#'   virages.
#' @param font_family Police ; la police par défaut est utilisée si elle n'est
#'   pas installée.
#' @param base_size Taille de base du texte.
#' @return Un objet ggplot.
#' @examples
#' \donttest{
#' plan <- plan_field_coverage(example_field(), make_robot(12, 6), angle_step_deg = 10)
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   carte_couverture <- plot_coverage_plan(plan, title = "Champ d'exemple")
#'   carte_couverture
#'   # Le résultat est un ggplot ordinaire : on peut le modifier
#'   carte_couverture + ggplot2::labs(caption = "Source : fields2coverR")
#' }
#' }
#' @seealso [fields2coverR-package] pour le flux de travail complet, du
#'   shapefile au rapport.
#' @export
plot_coverage_plan <- function(plan, title = "Plan de couverture",
                               show_cells = TRUE,
                               show_direction_arrows = TRUE,
                               arrow_spacing_m = NULL,
                               arrow_length_m = NULL,
                               arrow_segment_types = c("swath", "headland_pass", "headland_transition"),
                               font_family = "Source Sans Pro",
                               base_size = 16) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("Installez 'ggplot2' pour faire des graphiques.")
  font_family <- pick_font_family(font_family)
  swath_colour <- "dodgerblue4"
  turn_colour <- "firebrick4"
  transition_colour <- "#E69F00"
  headland_colour <- "#009E73"

  path_lines <- path_to_sf(plan$path, "lines")
  start_point <- sf::st_as_sf(plan$path[1, c("x", "y")], coords = c("x", "y"),
                              crs = attr(plan$path, "crs"))
  line_colours <- c(swath = swath_colour, turn = turn_colour,
                    headland_transition = transition_colour, headland_pass = headland_colour)
  line_widths <- c(swath = 0.6, turn = 0.35, headland_transition = 0.6, headland_pass = 0.6)

  m <- plan$metrics
  has_ggtext <- requireNamespace("ggtext", quietly = TRUE)
  colour_word <- function(word, colour) {
    if (has_ggtext) sprintf("<span style='color:%s'>**%s**</span>", colour, word) else word
  }
  subtitle_text <- paste0(
    colour_word("Passages", swath_colour), ", ", colour_word("virages", turn_colour), ", ",
    colour_word("transitions", transition_colour), " et ",
    colour_word("tours de tourni\u00e8re", headland_colour),
    " \u00b7 ", format_fr(m$field_area_ha, 1), " ha \u00b7 ", m$n_swaths, " passages \u00e0 ",
    format_fr(plan$swath_angle_deg), "\u00b0 \u00b7 ", format_fr(m$total_length_m / 1000, 1), " km \u00b7 ~",
    format_fr(m$estimated_time_min), " min")
  subtitle_element <- if (has_ggtext) ggtext::element_markdown(colour = "grey30", size = base_size * 0.7) else
    ggplot2::element_text(colour = "grey30", size = base_size * 0.7)

  coverage_map <- ggplot2::ggplot() +
    ggplot2::geom_sf(data = sf::st_sf(geometry = plan$field), fill = "grey95", colour = "grey40", linewidth = 0.5)
  if (show_cells && nrow(plan$cells) > 1) {
    coverage_map <- coverage_map +
      ggplot2::geom_sf(data = plan$cells, fill = NA, colour = "grey70", linetype = "dashed", linewidth = 0.3)
  }
  coverage_map <- coverage_map +
    ggplot2::geom_sf(data = path_lines,
                     ggplot2::aes(colour = .data$segment_type, linewidth = .data$segment_type))
  if (show_direction_arrows) {
    field_box <- sf::st_bbox(plan$field)
    field_diagonal <- sqrt(as.numeric(field_box["xmax"] - field_box["xmin"])^2 +
                           as.numeric(field_box["ymax"] - field_box["ymin"])^2)
    if (is.null(arrow_spacing_m)) arrow_spacing_m <- field_diagonal / 6
    if (is.null(arrow_length_m)) arrow_length_m <- 0.7 * plan$robot$operating_width
    direction_arrows <- direction_arrow_positions(plan$path, arrow_spacing_m, arrow_length_m,
                                                  arrow_segment_types)
    if (nrow(direction_arrows) > 0) {
      coverage_map <- coverage_map +
        ggplot2::geom_segment(data = direction_arrows,
                              ggplot2::aes(x = .data$x_start, y = .data$y_start,
                                           xend = .data$x_end, yend = .data$y_end,
                                           colour = .data$segment_type),
                              linewidth = 0.5, linejoin = "mitre",
                              arrow = grid::arrow(angle = 25, length = grid::unit(0.14, "cm"),
                                                  type = "closed"))
    }
  }
  coverage_map +
    ggplot2::geom_sf(data = start_point, shape = 21, size = 4, fill = "white", colour = "black", stroke = 1) +
    ggplot2::scale_colour_manual(values = line_colours) +
    ggplot2::scale_linewidth_manual(values = line_widths) +
    ggplot2::labs(title = title, subtitle = subtitle_text) +
    ggplot2::theme_minimal(base_size = base_size, base_family = font_family) +
    ggplot2::theme(
      legend.position = "none",
      plot.title.position = "plot",
      plot.title = ggplot2::element_text(face = "bold"),
      plot.subtitle = subtitle_element,
      panel.grid = ggplot2::element_blank(),
      axis.text = ggplot2::element_blank(),
      axis.title = ggplot2::element_blank()
    )
}

#' Graphique du score de chaque angle essayé par l'optimisation
#'
#' @inheritParams plot_coverage_plan
#' @return Un objet ggplot.
#' @examples
#' \donttest{
#' plan <- plan_field_coverage(example_field(), make_robot(12, 6), angle_step_deg = 5)
#' if (requireNamespace("ggplot2", quietly = TRUE)) plot_angle_scores(plan)
#' }
#' @export
plot_angle_scores <- function(plan, font_family = "Source Sans Pro", base_size = 16) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("Installez 'ggplot2' pour faire des graphiques.")
  if (is.null(plan$angle_scores)) stop("L'angle des passages \u00e9tait impos\u00e9 : il n'y a pas de scores \u00e0 afficher.")
  font_family <- pick_font_family(font_family)
  objective_labels <- c(n_swaths = "nombre de passages", swath_length = "longueur des passages",
                        field_coverage = "couverture du champ (n\u00e9gative)", overlap = "chevauchement",
                        custom = "fonction personnalis\u00e9e")
  angle_scores <- plan$angle_scores
  best_score <- angle_scores[angle_scores$angle_deg == plan$swath_angle_deg, ]
  ggplot2::ggplot(angle_scores, ggplot2::aes(.data$angle_deg, .data$cost)) +
    ggplot2::geom_line(colour = "grey60") +
    ggplot2::geom_point(data = best_score, shape = 21, size = 4, fill = "dodgerblue4", colour = "black") +
    ggplot2::annotate("text", x = best_score$angle_deg, y = best_score$cost,
                      label = paste0(format_fr(best_score$angle_deg), "\u00b0"),
                      vjust = -1.2, colour = "dodgerblue4", fontface = "bold", family = font_family) +
    ggplot2::scale_x_continuous(breaks = seq(0, 180, 30), labels = function(x) paste0(x, "\u00b0")) +
    ggplot2::scale_y_continuous(labels = function(y) format_fr(y, 0)) +
    ggplot2::labs(title = "Optimisation de l'angle des passages",
                  subtitle = paste0("Objectif : ", objective_labels[[angle_scores$objective[1]]],
                                    " (plus bas = meilleur)"),
                  x = "Angle des passages (sens antihoraire depuis l'Est)", y = NULL) +
    ggplot2::theme_minimal(base_size = base_size, base_family = font_family) +
    ggplot2::theme(plot.title.position = "plot",
                   plot.title = ggplot2::element_text(face = "bold"),
                   panel.grid.minor = ggplot2::element_blank())
}
