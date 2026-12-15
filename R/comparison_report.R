# Graphiques de comparaison ----

comparison_theme <- function(base_size, font_family) {
  ggplot2::theme_minimal(base_size = base_size, base_family = font_family) +
    ggplot2::theme(
      legend.position = "none",
      plot.title.position = "plot",
      plot.title = ggplot2::element_text(face = "bold"),
      panel.grid.minor = ggplot2::element_blank()
    )
}

markdown_or_text <- function(base_size, colour = "grey30") {
  if (requireNamespace("ggtext", quietly = TRUE)) {
    ggtext::element_markdown(colour = colour, size = base_size * 0.7)
  } else {
    ggplot2::element_text(colour = colour, size = base_size * 0.7)
  }
}

coloured_word <- function(word, colour) {
  if (requireNamespace("ggtext", quietly = TRUE)) {
    sprintf("<span style='color:%s'>**%s**</span>", colour, word)
  } else {
    word
  }
}

#' Cartes avant/après d'un changement
#'
#' Deux cartes côte à côte (avant, après) avec les champs, les trajets, les
#' flèches de sens de marche et les principaux gains en sous-titre.
#'
#' @param comparison Résultat de [compare_scenarios()].
#' @param change_id Identifiant du changement (valeur de la colonne
#'   `changement`).
#' @param show_direction_arrows Ajouter les flèches de sens de marche ?
#' @param font_family Police ; la police par défaut est utilisée si elle n'est
#'   pas installée.
#' @param base_size Taille de base du texte.
#' @return Un objet ggplot.
#' @examples
#' \donttest{
#' comparaison <- compare_scenarios(example_scenarios(), make_robot(12, 6),
#'                                  angle_step_deg = 10, verbose = FALSE)
#' if (requireNamespace("ggplot2", quietly = TRUE)) plot_change_comparison(comparaison, "A")
#' }
#' @export
plot_change_comparison <- function(comparison, change_id,
                                   show_direction_arrows = TRUE,
                                   font_family = "Source Sans Pro",
                                   base_size = 16) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("Installez 'ggplot2' pour faire des graphiques.")
  change_id <- as.character(change_id)
  if (!change_id %in% comparison$changes$change_id) {
    stop("Changement inconnu : ", change_id, ". Changements disponibles : ",
         paste(comparison$changes$change_id, collapse = ", "))
  }
  font_family <- pick_font_family(font_family)
  scenario_labels <- c(avant = "Avant", apres = "Apr\u00e8s")
  change_fields <- comparison$scenarios[comparison$scenarios$change_id == change_id, ]
  change_fields$scenario_label <- factor(scenario_labels[change_fields$scenario], levels = scenario_labels)
  change_field_status <- comparison$fields[comparison$fields$change_id == change_id, ]
  not_farmed_keys <- with(change_field_status[change_field_status$status == "ok" &
                                                change_field_status$farmed_area_ha == 0, ],
                          paste(scenario, field_id))
  change_fields$is_not_farmed <- paste(change_fields$scenario, change_fields$field_id) %in% not_farmed_keys

  change_box <- sf::st_bbox(change_fields)
  change_diagonal <- sqrt(as.numeric(change_box["xmax"] - change_box["xmin"])^2 +
                          as.numeric(change_box["ymax"] - change_box["ymin"])^2)
  arrow_spacing_m <- change_diagonal / 6
  arrow_length_m <- 0.7 * comparison$robot$operating_width

  line_layers <- list(); arrow_layers <- list(); start_layers <- list()
  for (one_scenario in c("avant", "apres")) {
    for (field_plan in comparison$plans[[change_id]][[one_scenario]]) {
      plan_lines <- path_to_sf(field_plan$path, "lines")
      plan_lines$scenario_label <- scenario_labels[[one_scenario]]
      line_layers[[length(line_layers) + 1]] <- plan_lines[, c("segment_type", "scenario_label")]
      start_point <- sf::st_as_sf(field_plan$path[1, c("x", "y")], coords = c("x", "y"),
                                  crs = attr(field_plan$path, "crs"))
      start_point$scenario_label <- scenario_labels[[one_scenario]]
      start_layers[[length(start_layers) + 1]] <- start_point
      if (show_direction_arrows) {
        plan_arrows <- direction_arrow_positions(field_plan$path, arrow_spacing_m, arrow_length_m,
                                                 c("swath", "headland_pass", "headland_transition"))
        if (nrow(plan_arrows) > 0) {
          plan_arrows$scenario_label <- scenario_labels[[one_scenario]]
          arrow_layers[[length(arrow_layers) + 1]] <- plan_arrows
        }
      }
    }
  }

  line_colours <- c(swath = "dodgerblue4", turn = "firebrick4",
                    headland_transition = "#E69F00", headland_pass = "#009E73")
  line_widths <- c(swath = 0.5, turn = 0.3, headland_transition = 0.5, headland_pass = 0.5)
  change_row <- comparison$changes[comparison$changes$change_id == change_id, ]
  # sous-titre sur plusieurs lignes courtes : les champs longs et étroits donnent
  # une carte étroite, et une longue ligne serait coupée
  subtitle_text <- paste0(
    if (is.na(change_row$productivity_loss_pct)) "Toute la surface cultiv\u00e9e est perdue<br>" else
      paste0("Temps par hectare : ", format_fr(change_row$time_per_ha_before_min, 1), " \u2192 ",
             format_fr(change_row$time_per_ha_after_min, 1), " min/ha (",
             format_signed_fr(change_row$productivity_loss_pct, 1), " %)<br>"),
    "Virages : ", change_row$turns_before, " \u2192 ", change_row$turns_after,
    " \u00b7 surface cultiv\u00e9e : ", format_fr(change_row$area_before_ha, 2), " \u2192 ",
    format_fr(change_row$area_after_ha, 2), " ha<br>",
    coloured_word("Passages", line_colours[["swath"]]), ", ",
    coloured_word("virages", line_colours[["turn"]]), ", ",
    coloured_word("transitions", line_colours[["headland_transition"]]), "<br>",
    coloured_word("tours de tourni\u00e8re", line_colours[["headland_pass"]]),
    if (length(not_farmed_keys) > 0) paste0(" \u00b7 ", coloured_word("champ non cultiv\u00e9", "#C0504D")) else "")
  if (!requireNamespace("ggtext", quietly = TRUE)) subtitle_text <- gsub("<br>", "\n", subtitle_text)

  as_scenario_factor <- function(layer) {
    layer$scenario_label <- factor(as.character(layer$scenario_label), levels = scenario_labels)
    layer
  }
  change_map <- ggplot2::ggplot() +
    ggplot2::geom_sf(data = change_fields, ggplot2::aes(fill = .data$is_not_farmed),
                     colour = "grey40", linewidth = 0.4) +
    ggplot2::scale_fill_manual(values = c(`FALSE` = "grey95", `TRUE` = "#F4CCCC"))
  if (length(line_layers) > 0) {
    change_map <- change_map +
      ggplot2::geom_sf(data = as_scenario_factor(do.call(rbind, line_layers)),
                       ggplot2::aes(colour = .data$segment_type, linewidth = .data$segment_type))
  }
  if (length(arrow_layers) > 0) {
    change_map <- change_map +
      ggplot2::geom_segment(data = as_scenario_factor(do.call(rbind, arrow_layers)),
                            ggplot2::aes(x = .data$x_start, y = .data$y_start,
                                         xend = .data$x_end, yend = .data$y_end,
                                         colour = .data$segment_type),
                            linewidth = 0.45, linejoin = "mitre",
                            arrow = grid::arrow(angle = 25, length = grid::unit(0.12, "cm"), type = "closed"))
  }
  if (length(start_layers) > 0) {
    change_map <- change_map +
      ggplot2::geom_sf(data = as_scenario_factor(do.call(rbind, start_layers)), shape = 21, size = 3,
                       fill = "white", colour = "black", stroke = 0.8)
  }
  # un champ long et étroit donnerait une carte trop étroite pour le titre :
  # on élargit le cadre de chaque carte jusqu'à un rapport largeur/hauteur minimal
  minimum_width_ratio <- 0.7
  x_limits <- as.numeric(change_box[c("xmin", "xmax")])
  y_limits <- as.numeric(change_box[c("ymin", "ymax")])
  box_width <- diff(x_limits)
  box_height <- diff(y_limits)
  if (box_width < minimum_width_ratio * box_height) {
    x_limits <- mean(x_limits) + c(-0.5, 0.5) * minimum_width_ratio * box_height
  }
  change_map +
    ggplot2::coord_sf(xlim = x_limits, ylim = y_limits, datum = NA) +
    ggplot2::facet_wrap(ggplot2::vars(.data$scenario_label)) +
    ggplot2::scale_colour_manual(values = line_colours) +
    ggplot2::scale_linewidth_manual(values = line_widths) +
    ggplot2::labs(title = paste(strwrap(paste0("Changement ", change_id, " : ", change_row$change_type),
                                        width = 34), collapse = "\n"),
                  subtitle = subtitle_text) +
    comparison_theme(base_size, font_family) +
    ggplot2::theme(plot.subtitle = markdown_or_text(base_size),
                   strip.text = ggplot2::element_text(face = "bold", size = base_size * 0.85, hjust = 0),
                   panel.grid = ggplot2::element_blank(),
                   axis.text = ggplot2::element_blank(),
                   axis.title = ggplot2::element_blank())
}

#' Graphique des gains et des pertes par changement
#'
#' Une barre par changement, en bleu si le changement est favorable et en
#' rouge s'il est défavorable ; les plus défavorables sont en haut. Quand il
#' y a plus de `n_changes` changements, seuls les pires, les meilleurs ou les
#' deux extrêmes sont montrés (argument `which`).
#'
#' @param comparison Résultat de [compare_scenarios()].
#' @param metric Ce qui est comparé :
#'   * `"productivity"` : effet de la productivité, en heures par année. C'est
#'     le temps ajouté (perte) ou économisé (gain) sur la surface qui reste
#'     cultivée, parce que chaque hectare demande plus ou moins de minutes ;
#'   * `"time"` : variation du temps total de travail (h/an), qui baisse
#'     aussi quand de la surface est perdue ;
#'   * `"cost"` : coût de l'effet de productivité ($/an), si un coût horaire
#'     a été fourni ;
#'   * `"area"` : surface cultivée gagnée ou perdue (ha) ;
#'   * `"distance"` : distance parcourue (km/an).
#' @param which `"worst"` (les pires), `"best"` (les meilleurs) ou
#'   `"extremes"` (la moitié pires, la moitié meilleurs), quand il y a plus
#'   de `n_changes` changements.
#' @param n_changes Nombre maximal de barres.
#' @inheritParams plot_change_comparison
#' @return Un objet ggplot.
#' @examples
#' \donttest{
#' comparaison <- compare_scenarios(example_scenarios(), make_robot(12, 6),
#'                                  operations_per_year = 4, machine_cost_per_hour = 150,
#'                                  angle_step_deg = 10, verbose = FALSE)
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   plot_change_gains(comparaison, "productivity")
#'   plot_change_gains(comparaison, "area")
#' }
#' }
#' @export
plot_change_gains <- function(comparison,
                              metric = c("productivity", "time", "cost", "area", "distance"),
                              which = c("worst", "best", "extremes"),
                              n_changes = 30,
                              font_family = "Source Sans Pro", base_size = 16) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("Installez 'ggplot2' pour faire des graphiques.")
  metric <- match.arg(metric)
  which <- match.arg(which)
  font_family <- pick_font_family(font_family)
  changes <- comparison$changes[comparison$changes$status == "ok", ]
  # valeur « favorable si positive » pour chaque mesure
  metric_settings <- switch(metric,
    productivity = list(value = -changes$productivity_loss_h_per_year, unit = "h/an", digits = 1,
                        title = "Effet sur la productivit\u00e9, par ann\u00e9e"),
    time = list(value = changes$time_gain_h_per_year, unit = "h/an", digits = 1,
                title = "Variation du temps total de travail, par ann\u00e9e"),
    cost = list(value = -changes$productivity_loss_cost_per_year, unit = "$/an", digits = 0,
                title = "Co\u00fbt de l'effet sur la productivit\u00e9, par ann\u00e9e"),
    area = list(value = changes$area_gain_ha, unit = "ha", digits = 2,
                title = "Surface cultiv\u00e9e gagn\u00e9e ou perdue"),
    distance = list(value = changes$distance_gain_km_per_year, unit = "km/an", digits = 1,
                    title = "Variation de la distance parcourue, par ann\u00e9e"))
  changes$gain_value <- metric_settings$value
  changes <- changes[!is.na(changes$gain_value), ]
  if (nrow(changes) == 0) {
    stop("Aucune valeur pour cette mesure (pour \"cost\", fournissez machine_cost_per_hour \u00e0 compare_scenarios()).")
  }
  n_total <- nrow(changes)
  title_suffix <- ""
  if (n_total > n_changes) {
    worst_rows <- order(changes$gain_value)[seq_len(n_changes)]
    best_rows <- order(-changes$gain_value)[seq_len(n_changes)]
    kept_rows <- switch(which,
      worst = worst_rows,
      best = best_rows,
      extremes = unique(c(utils::head(worst_rows, ceiling(n_changes / 2)), utils::head(best_rows, floor(n_changes / 2)))))
    changes <- changes[kept_rows, ]
    title_suffix <- switch(which,
      worst = paste0(" : les ", n_changes, " pires sur ", n_total),
      best = paste0(" : les ", n_changes, " meilleurs sur ", n_total),
      extremes = paste0(" : les extr\u00eames (", nrow(changes), " sur ", n_total, ")"))
  }
  changes$change_label <- paste0(changes$change_id, " \u00b7 ", changes$change_type)
  # les plus défavorables en haut du graphique
  changes$change_label <- factor(changes$change_label, levels = changes$change_label[order(-changes$gain_value)])
  changes$is_favourable <- changes$gain_value >= 0
  changes$value_label <- paste(format_signed_fr(changes$gain_value, metric_settings$digits), metric_settings$unit)
  value_limits <- range(c(0, changes$gain_value))
  gain_colour <- "dodgerblue4"
  loss_colour <- "firebrick4"

  ggplot2::ggplot(changes, ggplot2::aes(x = .data$gain_value, y = .data$change_label)) +
    ggplot2::geom_vline(xintercept = 0, colour = "grey40") +
    ggplot2::geom_col(ggplot2::aes(fill = .data$is_favourable), width = 0.7) +
    ggplot2::geom_text(ggplot2::aes(label = .data$value_label,
                                    hjust = ifelse(.data$is_favourable, -0.1, 1.1),
                                    colour = .data$is_favourable),
                       size = base_size * 0.22, family = font_family) +
    ggplot2::scale_fill_manual(values = c(`TRUE` = gain_colour, `FALSE` = loss_colour)) +
    ggplot2::scale_colour_manual(values = c(`TRUE` = gain_colour, `FALSE` = loss_colour)) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.3),
                                limits = value_limits,
                                labels = function(x) format_fr(x, metric_settings$digits)) +
    ggplot2::labs(title = paste(strwrap(paste0(metric_settings$title, title_suffix), width = 55), collapse = "\n"),
                  subtitle = paste0(coloured_word("Gain", gain_colour), " (valeur positive) ou ",
                                    coloured_word("perte", loss_colour), " (valeur n\u00e9gative), en ",
                                    metric_settings$unit),
                  x = NULL, y = NULL) +
    comparison_theme(base_size, font_family) +
    ggplot2::theme(plot.subtitle = markdown_or_text(base_size),
                   panel.grid.major.y = ggplot2::element_blank())
}

# Rapport de comparaison ----

html_data_table <- function(data, numeric_columns = character(0)) {
  header_html <- paste0("<tr>", paste0("<th>", escape_html(names(data)), "</th>", collapse = ""), "</tr>")
  row_html <- vapply(seq_len(nrow(data)), function(row_index) {
    cells <- vapply(names(data), function(column_name) {
      cell_class <- if (column_name %in% numeric_columns) " class=\"num\"" else ""
      paste0("<td", cell_class, ">", escape_html(as.character(data[[column_name]][row_index])), "</td>")
    }, character(1))
    paste0("<tr>", paste(cells, collapse = ""), "</tr>")
  }, character(1))
  paste0("<table>", header_html, paste(row_html, collapse = "\n"), "</table>")
}

french_change_table <- function(changes, include_cost) {
  productivity_text <- ifelse(
    is.na(changes$time_per_ha_after_min),
    "toute la surface perdue",
    paste0(format_fr(changes$time_per_ha_before_min, 1), " \u2192 ", format_fr(changes$time_per_ha_after_min, 1),
           " (", format_signed_fr(changes$productivity_loss_pct, 1), " %)"))
  french_table <- stats::setNames(data.frame(changes$change_id,
    changes$change_type,
    paste(changes$n_fields_before, "\u2192", changes$n_fields_after),
    paste(format_fr(changes$area_before_ha, 2), "\u2192", format_fr(changes$area_after_ha, 2)),
    format_signed_fr(changes$area_gain_ha, 2),
    productivity_text,
    format_signed_fr(changes$productivity_loss_h_per_year, 1), stringsAsFactors = FALSE),
    c("Changement", "Nature", "Champs avant \u2192 apr\u00e8s", "Surface cultiv\u00e9e (ha)", "Variation de surface (ha)", "Temps par ha (min/ha)", "Temps d\u00fb \u00e0 la productivit\u00e9 (h/an)"))
  if (include_cost) {
    french_table[["Co\u00fbt d\u00fb \u00e0 la productivit\u00e9 ($/an)"]] <- format_signed_fr(changes$productivity_loss_cost_per_year)
  }
  french_table[["Temps total (h/an)"]] <- format_signed_fr(-changes$time_gain_h_per_year, 1)
  french_table[["Virages par op."]] <- paste(changes$turns_before, "\u2192", changes$turns_after)
  french_table$Statut <- changes$status
  french_table
}

# CSV pour Excel en français : point-virgule, virgule décimale, UTF-8 avec BOM
write_change_csv <- function(changes, csv_path) {
  csv_table <- data.frame(
    changement = changes$change_id,
    nature = changes$change_type,
    champs_avant = changes$n_fields_before,
    champs_apres = changes$n_fields_after,
    surface_avant_ha = round(changes$area_before_ha, 4),
    surface_apres_ha = round(changes$area_after_ha, 4),
    variation_surface_ha = round(changes$area_gain_ha, 4),
    min_par_ha_avant = round(changes$time_per_ha_before_min, 3),
    min_par_ha_apres = round(changes$time_per_ha_after_min, 3),
    variation_min_par_ha_pct = round(changes$productivity_loss_pct, 2),
    temps_productivite_h_an = round(changes$productivity_loss_h_per_year, 3),
    cout_productivite_dollars_an = round(changes$productivity_loss_cost_per_year, 2),
    temps_total_avant_min = round(changes$time_before_min, 2),
    temps_total_apres_min = round(changes$time_after_min, 2),
    variation_temps_total_h_an = round(-changes$time_gain_h_per_year, 3),
    effet_surface_h_an = round(-changes$area_effect_h_per_year, 3),
    virages_avant = changes$turns_before,
    virages_apres = changes$turns_after,
    statut = changes$status)
  csv_connection <- file(csv_path, open = "w", encoding = "UTF-8")
  on.exit(close(csv_connection), add = TRUE)
  writeLines("\ufeff", csv_connection, sep = "")
  utils::write.table(csv_table, csv_connection, sep = ";", dec = ",", row.names = FALSE,
                     qmethod = "double", na = "")
}

#' Écrire le rapport HTML d'une comparaison avant/après
#'
#' Produit un fichier HTML autonome (images intégrées) qui résume une
#' comparaison faite avec [compare_scenarios()]. Le texte s'adapte au sens
#' des résultats : il parle de gain ou de perte selon le cas.
#'
#' Le rapport sépare deux effets que le temps total confond :
#' * l'**effet de surface** : quand un aménagement retire de la surface, il
#'   reste moins d'hectares à travailler et le temps total baisse, sans que
#'   le travail soit plus efficace ;
#' * l'**effet de productivité** : le temps par hectare (min/ha) sur la
#'   surface qui reste. S'il augmente (champ écourté, obstacle, pointes,
#'   plus de virages), chaque hectare coûte plus cher à travailler.
#'
#' Contenu : chiffres clés, résumé en phrases, bilan par nature de
#' changement, graphique des gains et des pertes, cartes avant/après de
#' `n_maps` changements choisis par `map_selection` et `ranking_metric`,
#' tableau de tous les changements, champs adaptés à la machine, erreurs,
#' paramètres et méthode.
#'
#' @param comparison Résultat de [compare_scenarios()].
#' @param html_path Chemin du fichier `.html` à écrire.
#' @param n_maps Nombre de changements montrés en cartes (0 pour aucune
#'   carte).
#' @param map_selection Quels changements montrer en cartes :
#'   `"worst"` (les pires), `"best"` (les meilleurs) ou `"largest"` (les plus
#'   grands effets, dans un sens ou dans l'autre).
#' @param ranking_metric Mesure qui classe les changements, pour les cartes,
#'   le graphique et le tableau : `"productivity"` (temps ajouté ou économisé
#'   par année sur la surface qui reste ; par défaut), `"area"` (surface
#'   cultivée perdue ou gagnée) ou `"time"` (temps total de travail).
#' @param report_title Titre du rapport.
#' @param author Nom de l'auteur (facultatif).
#' @param notes Texte libre ajouté à la fin (facultatif).
#' @param csv_path Chemin facultatif d'un CSV du tableau des changements,
#'   prêt pour Excel en français (point-virgule, virgule décimale) : une
#'   colonne par valeur, avant et après.
#' @return Le chemin du rapport, de façon invisible.
#' @seealso [format_scenarios] pour préparer les données.
#' @examples
#' \donttest{
#' comparaison <- compare_scenarios(example_scenarios(), make_robot(12, 6),
#'                                  operations_per_year = 4, machine_cost_per_hour = 150,
#'                                  field_entry_time_min = 5, angle_step_deg = 10,
#'                                  verbose = FALSE)
#' # cartes des 3 changements où la productivité baisse le plus
#' chemin_rapport <- write_comparison_report(comparaison,
#'                                           file.path(tempdir(), "comparaison.html"),
#'                                           n_maps = 3, map_selection = "worst",
#'                                           csv_path = file.path(tempdir(), "comparaison.csv"))
#' if (interactive()) utils::browseURL(chemin_rapport)
#' }
#' @export
write_comparison_report <- function(comparison, html_path, n_maps = 4,
                                    map_selection = c("largest", "worst", "best"),
                                    ranking_metric = c("productivity", "area", "time"),
                                    report_title = "Comparaison avant/apr\u00e8s des am\u00e9nagements",
                                    author = NULL, notes = NULL, csv_path = NULL) {
  map_selection <- match.arg(map_selection)
  ranking_metric <- match.arg(ranking_metric)
  totals <- comparison$totals
  settings <- comparison$settings
  robot <- comparison$robot
  include_cost <- !is.null(settings$machine_cost_per_hour)
  changes <- comparison$changes
  valid_changes <- changes[changes$status == "ok", ]

  # « défavorabilité » de chaque changement selon la mesure choisie (positive = pire)
  badness_of <- function(change_rows) {
    switch(ranking_metric,
      productivity = change_rows$productivity_loss_h_per_year,
      area = -change_rows$area_gain_ha,
      time = -change_rows$time_gain_h_per_year)
  }
  ranking_label <- c(productivity = "la productivit\u00e9 (temps par hectare)",
                     area = "la surface cultiv\u00e9e",
                     time = "le temps total de travail")[[ranking_metric]]

  # Chiffres clés ----
  productivity_change_pct <- 100 * (totals$time_per_ha_after_min - totals$time_per_ha_before_min) /
    totals$time_per_ha_before_min
  productivity_is_worse <- isTRUE(totals$productivity_loss_h_per_year > 0)
  kpi_box <- function(value_text, label_text, css_class = "") {
    sprintf("<div class=\"kpi %s\"><span>%s</span>%s</div>", css_class, value_text, label_text)
  }
  key_figures <- c(
    kpi_box(totals$n_changes, "Changements analys\u00e9s"),
    kpi_box(paste(totals$n_fields_before, "\u2192", totals$n_fields_after), "Champs avant \u2192 apr\u00e8s"),
    kpi_box(paste0(format_signed_fr(productivity_change_pct, 1), " %"),
            paste0("Temps par hectare (", format_fr(totals$time_per_ha_before_min, 1), " \u2192 ",
                   format_fr(totals$time_per_ha_after_min, 1), " min/ha)"),
            if (productivity_is_worse) "bad" else "good"),
    kpi_box(paste(format_fr(abs(totals$productivity_loss_h_per_year), 1), "h"),
            if (productivity_is_worse) "Perte de productivit\u00e9 par ann\u00e9e" else "Gain de productivit\u00e9 par ann\u00e9e",
            if (productivity_is_worse) "bad" else "good"),
    if (include_cost) kpi_box(paste(format_fr(abs(totals$productivity_loss_cost_per_year)), "$"),
                              if (productivity_is_worse) "Co\u00fbt de la perte de productivit\u00e9 par ann\u00e9e" else
                                "\u00c9conomie due \u00e0 la productivit\u00e9 par ann\u00e9e",
                              if (productivity_is_worse) "bad" else "good"),
    kpi_box(paste(format_fr(abs(totals$area_gain_ha), 2), "ha"),
            if (totals$area_gain_ha < 0) "Surface cultiv\u00e9e perdue" else "Surface cultiv\u00e9e gagn\u00e9e",
            if (totals$area_gain_ha < 0) "bad" else "good"),
    kpi_box(paste(format_fr(abs(totals$time_gain_h_per_year), 1), "h"),
            if (totals$time_gain_h_per_year >= 0) "Baisse du temps total par ann\u00e9e" else
              "Hausse du temps total par ann\u00e9e",
            "neutral")
  )

  # Résumé en phrases, selon le sens des résultats ----
  operations_text <- paste0(settings$operations_per_year, " op\u00e9ration(s) par ann\u00e9e")
  sentence_count <- paste0(
    "Sur ", totals$n_changes_ok, " changement(s) calcul\u00e9(s), la productivit\u00e9 baisse dans ",
    totals$n_changes_productivity_worse, " et s'am\u00e9liore dans ", totals$n_changes_productivity_better, ".")
  sentence_area <- if (abs(totals$area_gain_ha) < 0.005) "La surface cultiv\u00e9e ne change pas." else
    paste0("Les am\u00e9nagements ", if (totals$area_gain_ha < 0) "retirent " else "ajoutent ",
           format_fr(abs(totals$area_gain_ha), 2), " ha ", if (totals$area_gain_ha < 0) "\u00e0 la" else "de",
           " culture (", format_fr(totals$area_before_ha, 1), " \u2192 ", format_fr(totals$area_after_ha, 1), " ha).")
  sentence_productivity <- paste0(
    "Sur la surface qui reste, chaque hectare demande ", format_fr(totals$time_per_ha_after_min, 1),
    " min au lieu de ", format_fr(totals$time_per_ha_before_min, 1), " (", format_signed_fr(productivity_change_pct, 1),
    " %) : ", if (productivity_is_worse) "c'est " else "c'est une \u00e9conomie de ",
    format_fr(abs(totals$productivity_loss_h_per_year), 1), " h de travail ",
    if (productivity_is_worse) "de plus " else "", "par ann\u00e9e",
    if (include_cost) paste0(" (", format_fr(abs(totals$productivity_loss_cost_per_year)), " $)") else "", ".")
  sentence_total <- paste0(
    "Au total, le temps de travail ", if (totals$time_gain_h_per_year >= 0) "baisse" else "augmente",
    " de ", format_fr(abs(totals$time_gain_h_per_year), 1), " h par ann\u00e9e : la variation de surface ",
    if (totals$area_effect_h_per_year >= 0) "en retire " else "en ajoute ",
    format_fr(abs(totals$area_effect_h_per_year), 1), " h et la productivit\u00e9 ",
    if (productivity_is_worse) "en ajoute " else "en retire ",
    format_fr(abs(totals$productivity_loss_h_per_year), 1), " h.",
    if (productivity_is_worse && totals$time_gain_h_per_year > 0)
      " La baisse du temps total ne vient donc que de la surface perdue, pas d'un travail plus efficace." else "")
  summary_paragraph <- paste0("<p>", paste(sentence_count, sentence_area, sentence_productivity, sentence_total),
                              " Calcul pour ", operations_text, " avec la m\u00eame machine.</p>")

  parameter_table <- html_table(
    c("Largeur de travail", "Rayon de braquage minimal", "Vitesse de travail / dans les virages",
      "Op\u00e9rations par ann\u00e9e", "Co\u00fbt horaire de la machine",
      "Temps fixe par champ et par op\u00e9ration", "Tours de tourni\u00e8re",
      "Champs trop \u00e9troits pour la tourni\u00e8re", "Champs trop petits pour la machine",
      "Motif de parcours", "Type de virages"),
    c(paste(format_fr(robot$operating_width, 1), "m"), paste(format_fr(robot$min_turning_radius, 1), "m"),
      paste(format_fr(robot$forward_speed_kmh, 1), "/", format_fr(robot$turning_speed_kmh, 1), "km/h"),
      settings$operations_per_year,
      if (include_cost) paste(format_fr(settings$machine_cost_per_hour, 2), "$/h") else "non fourni",
      paste(format_fr(settings$field_entry_time_min, 1), "min"),
      settings$n_headland_passes,
      if (isTRUE(settings$adapt_headland)) "tourni\u00e8re r\u00e9duite tour par tour" else "en erreur",
      if (identical(settings$unworkable_fields, "exclude")) "exclus (en erreur)" else
        "compt\u00e9s comme non cultiv\u00e9s",
      route_pattern_label(settings$route_pattern),
      turn_type_label(settings$turn_type)))

  # Bilan par nature ----
  reading_note <- paste0(
    "<p class=\"caption\">Les variations se lisent <b>apr\u00e8s \u2212 avant</b>. Pour le temps et le co\u00fbt, ",
    "un nombre positif est d\u00e9favorable (plus de travail) ; pour la surface, un nombre n\u00e9gatif est ",
    "une perte. \u00ab Temps d\u00fb \u00e0 la productivit\u00e9 \u00bb : heures ajout\u00e9es (+) ou ",
    "\u00e9conomis\u00e9es (\u2212) chaque ann\u00e9e sur la surface qui reste, parce que chaque hectare demande ",
    "plus ou moins de temps.</p>")
  by_type <- comparison$by_change_type
  type_table_data <- stats::setNames(data.frame(by_type$change_type,
    by_type$n_changes,
    paste(by_type$n_changes_productivity_worse, "/",
                                                    by_type$n_changes_productivity_better),
    format_signed_fr(by_type$area_gain_ha, 2),
    paste0(format_fr(by_type$time_per_ha_before_min, 1), " \u2192 ",
                                     format_fr(by_type$time_per_ha_after_min, 1), " (",
                                     format_signed_fr(by_type$productivity_loss_pct, 1), " %)"),
    format_signed_fr(by_type$productivity_loss_h_per_year, 1), stringsAsFactors = FALSE),
    c("Nature du changement", "Changements", "Productivit\u00e9 en baisse / en hausse", "Variation de surface (ha)", "Temps par ha (min/ha)", "Temps d\u00fb \u00e0 la productivit\u00e9 (h/an)"))
  if (include_cost) {
    type_table_data[["Co\u00fbt d\u00fb \u00e0 la productivit\u00e9 ($/an)"]] <-
      format_signed_fr(by_type$productivity_loss_cost_per_year)
  }
  type_table_data[["Temps total (h/an)"]] <- format_signed_fr(-by_type$time_gain_h_per_year, 1)
  type_table <- html_data_table(type_table_data, setdiff(names(type_table_data), "Nature du changement"))

  # Graphique et cartes ----
  figures_html <- ""
  maps_html <- ""
  has_ggplot <- requireNamespace("ggplot2", quietly = TRUE)
  chart_which <- c(worst = "worst", best = "best", largest = "extremes")[[map_selection]]
  if (!has_ggplot) {
    figures_html <- "<p><em>Installez le package ggplot2 pour ajouter les graphiques et les cartes.</em></p>"
  } else if (nrow(valid_changes) > 0) {
    n_bars <- min(30, nrow(valid_changes))
    chart_height <- 2 + 0.36 * n_bars
    figures_html <- paste0(
      "<h2>Gains et pertes par changement</h2>",
      png_as_html_image(plot_change_gains(comparison, ranking_metric, which = chart_which, n_changes = 30),
                        9, chart_height, "Gains et pertes par changement"),
      "<p class=\"caption\">Les changements les plus d\u00e9favorables sont en haut.</p>")

    if (n_maps > 0) {
      change_badness <- badness_of(valid_changes)
      ranked_rows <- switch(map_selection,
        worst = which(change_badness > 1e-9)[order(-change_badness[change_badness > 1e-9])],
        best = which(change_badness < -1e-9)[order(change_badness[change_badness < -1e-9])],
        largest = which(!is.na(change_badness))[order(-abs(change_badness[!is.na(change_badness)]))])
      shown_changes <- valid_changes[utils::head(ranked_rows, n_maps), ]
      selection_text <- switch(map_selection,
        worst = paste0("o\u00f9 ", ranking_label, " se d\u00e9grade le plus"),
        best = paste0("o\u00f9 ", ranking_label, " s'am\u00e9liore le plus"),
        largest = paste0("o\u00f9 ", ranking_label, " change le plus, dans un sens ou dans l'autre"))
      if (nrow(shown_changes) == 0) {
        maps_html <- paste0("<h2>Changements illustr\u00e9s</h2><p>Aucun changement ",
                            if (map_selection == "worst") "ne d\u00e9grade " else "n'am\u00e9liore ",
                            ranking_label, ".</p>")
      } else {
        map_blocks <- vapply(seq_len(nrow(shown_changes)), function(map_index) {
          one_change <- shown_changes[map_index, ]
          change_fields <- comparison$scenarios[comparison$scenarios$change_id == one_change$change_id, ]
          change_box <- sf::st_bbox(change_fields)
          box_ratio <- as.numeric((change_box["ymax"] - change_box["ymin"]) / (change_box["xmax"] - change_box["xmin"]))
          map_height <- min(10, max(2.4, 4.2 * box_ratio)) + 2
          # deux cartes côte à côte : largeur réduite pour les champs longs et étroits
          map_width <- min(9, max(6, 2 * (map_height - 2) / max(1, box_ratio / 0.7) + 1.5))
          productivity_text <- if (is.na(one_change$productivity_loss_min_per_ha)) {
            "toute la surface cultiv\u00e9e est perdue"
          } else {
            paste0("Temps par hectare : ", format_fr(one_change$time_per_ha_before_min, 1), " \u2192 ",
                   format_fr(one_change$time_per_ha_after_min, 1), " min/ha (",
                   format_signed_fr(one_change$productivity_loss_pct, 1), " %), soit une <b>",
                   gain_loss_phrase(-one_change$productivity_loss_h_per_year, "h/an", 1,
                                    "\u00e9conomie", "perte"), "</b>",
                   if (include_cost) paste0(" (", format_fr(abs(one_change$productivity_loss_cost_per_year)), " $/an)") else "")
          }
          paste0(
            "<h3>", map_index, ". ", escape_html(one_change$change_id), " \u2014 ",
            escape_html(one_change$change_type), "</h3>",
            "<p class=\"gains\">", productivity_text,
            " \u00b7 surface cultiv\u00e9e : <b>", gain_loss_phrase(one_change$area_gain_ha, "ha", 2), "</b>",
            " \u00b7 temps total : ", gain_loss_phrase(one_change$time_gain_h_per_year, "h/an", 1, "baisse", "hausse"),
            " \u00b7 virages : ", one_change$turns_before, " \u2192 ", one_change$turns_after, " par op\u00e9ration</p>",
            png_as_html_image(plot_change_comparison(comparison, one_change$change_id), map_width, map_height,
                              paste("Cartes avant et apr\u00e8s du changement", one_change$change_id)))
        }, character(1))
        maps_html <- paste0(
          "<h2>Changements illustr\u00e9s</h2>",
          "<p>Les ", nrow(shown_changes), " changement(s) ", selection_text, ". ",
          "Les fl\u00e8ches indiquent le sens de marche et le cercle blanc, le d\u00e9part ; les champs en rose ",
          "sont trop petits pour la machine.</p>",
          paste(map_blocks, collapse = "\n"))
      }
    }
  }

  # Tableaux ----
  change_order <- order(-badness_of(changes), na.last = TRUE)
  if (map_selection == "best") change_order <- order(badness_of(changes), na.last = TRUE)
  change_table_data <- french_change_table(changes[change_order, ], include_cost)
  change_table <- html_data_table(change_table_data,
                                  setdiff(names(change_table_data), c("Changement", "Nature", "Statut")))
  if (!is.null(csv_path)) write_change_csv(changes[change_order, ], csv_path)

  adapted_html <- ""
  adapted_fields <- comparison$fields[comparison$fields$status == "ok" & comparison$fields$note != "", ]
  if (nrow(adapted_fields) > 0) {
    adapted_html <- paste0(
      "<h2>Champs adapt\u00e9s \u00e0 la machine</h2>",
      "<p>", totals$n_fields_reduced_headland, " champ(s) trop \u00e9troit(s) pour ", settings$n_headland_passes,
      " tours de tourni\u00e8re ont \u00e9t\u00e9 planifi\u00e9s avec une tourni\u00e8re r\u00e9duite ; ",
      totals$n_fields_not_farmed, " champ(s) o\u00f9 aucun passage ne tient sont compt\u00e9s comme non ",
      "cultiv\u00e9s (surface cultiv\u00e9e, temps et distance nuls).</p>",
      html_data_table(stats::setNames(data.frame(adapted_fields$change_id,
    adapted_fields$scenario,
    adapted_fields$field_id,
    format_fr(adapted_fields$area_ha, 2),
    adapted_fields$note, stringsAsFactors = FALSE),
    c("Changement", "Sc\u00e9nario", "Champ", "Surface (ha)", "Note")),
                      "Surface (ha)"))
  }

  error_html <- ""
  error_fields <- comparison$fields[comparison$fields$status != "ok", ]
  if (nrow(error_fields) > 0) {
    error_html <- paste0(
      "<h2>Champs non calcul\u00e9s</h2><p class=\"warning\">Ces champs n'ont pas pu \u00eatre planifi\u00e9s ; ",
      "leur changement est exclu des totaux.</p>",
      html_data_table(stats::setNames(data.frame(error_fields$change_id,
    error_fields$scenario,
    error_fields$field_id,
    error_fields$status, stringsAsFactors = FALSE),
    c("Changement", "Sc\u00e9nario", "Champ", "Message"))))
  }

  notes_html <- if (is.null(notes)) "" else
    paste0("<h2>Notes</h2><p>", gsub("\n", "<br>", escape_html(notes)), "</p>")
  byline <- paste0("Produit le ", format(Sys.Date(), "%Y-%m-%d"),
                   if (!is.null(author)) paste0(" par ", escape_html(author)) else "",
                   " avec fields2coverR ", utils::packageVersion("fields2coverR"))

  html_lines <- c(
    "<!DOCTYPE html>", "<html lang=\"fr\">", "<head>", "<meta charset=\"utf-8\">",
    paste0("<title>", escape_html(report_title), "</title>"),
    "<style>",
    "body { font-family: 'Source Sans Pro', 'Segoe UI', Arial, sans-serif; max-width: 1000px; margin: 2em auto; padding: 0 1em; color: #222; line-height: 1.45; }",
    "h1 { font-family: Merriweather, Georgia, serif; margin-bottom: 0.2em; }",
    "h2 { border-bottom: 2px solid #104E8B; padding-bottom: 0.2em; margin-top: 1.8em; color: #104E8B; }",
    "h3 { margin-bottom: 0.2em; }",
    ".byline { color: #666; margin-top: 0; }",
    ".kpis { display: grid; grid-template-columns: repeat(auto-fit, minmax(150px, 1fr)); gap: 0.8em; margin: 1em 0; }",
    ".kpi { background: #f4f6f8; border-radius: 6px; padding: 0.7em 0.9em; color: #555; font-size: 0.9em; }",
    ".kpi span { display: block; font-size: 1.6em; font-weight: bold; color: #222; }",
    ".kpi.good span { color: #104E8B; } .kpi.bad span { color: #8B1A1A; } .kpi.neutral span { color: #444; }",
    "table { border-collapse: collapse; width: 100%; margin: 0.5em 0; font-size: 0.92em; }",
    "td, th { padding: 0.3em 0.5em; border-bottom: 1px solid #ddd; text-align: left; vertical-align: top; }",
    "th { background: #f2f2f2; }",
    "td.num { text-align: right; font-variant-numeric: tabular-nums; white-space: nowrap; }",
    "img { max-width: 100%; height: auto; display: block; margin: 0.5em auto; }",
    ".caption, .gains { color: #555; font-size: 0.92em; }",
    ".warning { background: #fdecea; border-left: 4px solid #8B1A1A; padding: 0.6em 1em; }",
    ".method { color: #555; font-size: 0.9em; }",
    "@media print { body { margin: 0; } h2, h3 { break-after: avoid; } img, table { break-inside: avoid; } }",
    "</style>", "</head>", "<body>",
    paste0("<h1>", escape_html(report_title), "</h1>"),
    paste0("<p class=\"byline\">", byline, "</p>"),
    "<h2>En bref</h2>",
    paste0("<div class=\"kpis\">", paste(key_figures, collapse = ""), "</div>"),
    summary_paragraph,
    "<h2>Bilan par nature de changement</h2>", reading_note, type_table,
    figures_html,
    maps_html,
    "<h2>Tous les changements</h2>",
    paste0("<p class=\"caption\">Class\u00e9s selon ", ranking_label,
           if (map_selection == "best") ", du meilleur au pire." else ", du pire au meilleur.",
           " Variations apr\u00e8s \u2212 avant.</p>"),
    change_table,
    adapted_html,
    error_html,
    "<h2>Param\u00e8tres</h2>", parameter_table,
    notes_html,
    "<h2>M\u00e9thode et lecture</h2>",
    paste0("<p class=\"method\">Chaque champ des sc\u00e9narios avant et apr\u00e8s est planifi\u00e9 avec la ",
           "m\u00eame machine et les m\u00eames r\u00e9glages : tourni\u00e8re de largeur constante, angle des ",
           "passages choisi par force brute pour chaque champ, d\u00e9composition autour des obstacles, ",
           "virages au rayon de braquage minimal. Le temps d'un champ est la dur\u00e9e estim\u00e9e de ",
           "son trajet aux vitesses saisies, plus le temps fixe par champ.</p>",
           "<p class=\"method\">La variation du temps total se d\u00e9compose en deux effets. ",
           "<b>Effet de surface</b> : les hectares perdus (ou gagn\u00e9s), travaill\u00e9s au rythme d'avant ",
           "(min/ha avant \u00d7 variation de surface). <b>Effet de productivit\u00e9</b> : la variation du ",
           "temps par hectare appliqu\u00e9e \u00e0 la surface qui reste (variation de min/ha \u00d7 surface apr\u00e8s). ",
           "Temps total apr\u00e8s \u2212 avant = effet de productivit\u00e9 \u2212 effet de surface. Une perte ",
           "de surface fait donc baisser le temps total m\u00eame quand le travail devient moins efficace ; ",
           "c'est l'effet de productivit\u00e9 qui mesure la perte d'efficacit\u00e9. Les valeurs annuelles ",
           "sont multipli\u00e9es par le nombre d'op\u00e9rations par ann\u00e9e, et le co\u00fbt par le co\u00fbt ",
           "horaire de la machine.</p>",
           "<p class=\"method\">Ne sont pas compt\u00e9s : le d\u00e9placement entre les champs (sauf par ",
           "le temps fixe par champ), le remplissage, les arr\u00eats et la valeur de la r\u00e9colte sur la ",
           "surface perdue ou gagn\u00e9e. M\u00e9thodes d'apr\u00e8s Fields2Cover (Mier, Valente et de Bruin, ",
           "2023).</p>"),
    "</body>", "</html>")
  writeLines(enc2utf8(html_lines), html_path, useBytes = TRUE)
  invisible(html_path)
}
