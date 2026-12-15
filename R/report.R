# Rapport HTML ----

# encodage base64 (pour intégrer les images dans un HTML autonome sans dépendance)
encode_base64 <- function(raw_bytes) {
  base64_alphabet <- c(LETTERS, letters, 0:9, "+", "/")
  n_bytes <- length(raw_bytes)
  if (n_bytes == 0) return("")
  padding <- (3 - n_bytes %% 3) %% 3
  byte_values <- c(as.integer(raw_bytes), rep(0L, padding))
  byte_triplets <- matrix(byte_values, nrow = 3)
  packed_values <- byte_triplets[1, ] * 65536L + byte_triplets[2, ] * 256L + byte_triplets[3, ]
  sextets <- rbind(packed_values %/% 262144L,
                   (packed_values %/% 4096L) %% 64L,
                   (packed_values %/% 64L) %% 64L,
                   packed_values %% 64L)
  encoded_characters <- base64_alphabet[as.vector(sextets) + 1]
  if (padding > 0) {
    n_characters <- length(encoded_characters)
    encoded_characters[(n_characters - padding + 1):n_characters] <- "="
  }
  paste(encoded_characters, collapse = "")
}

escape_html <- function(text) {
  text <- gsub("&", "&amp;", text, fixed = TRUE)
  text <- gsub("<", "&lt;", text, fixed = TRUE)
  gsub(">", "&gt;", text, fixed = TRUE)
}

png_as_html_image <- function(ggplot_object, width_in, height_in, alt_text) {
  image_path <- tempfile(fileext = ".png")
  on.exit(unlink(image_path), add = TRUE)
  ggplot2::ggsave(image_path, ggplot_object, width = width_in, height = height_in,
                  dpi = 120, bg = "white")
  image_bytes <- readBin(image_path, "raw", file.info(image_path)$size)
  sprintf('<img src="data:image/png;base64,%s" alt="%s">',
          encode_base64(image_bytes), escape_html(alt_text))
}

html_table <- function(labels, values, header = NULL) {
  header_html <- if (is.null(header)) "" else
    paste0("<tr>", paste0("<th>", escape_html(header), "</th>", collapse = ""), "</tr>")
  rows_html <- paste0("<tr><td>", escape_html(labels), "</td><td class=\"num\">",
                      escape_html(values), "</td></tr>", collapse = "\n")
  paste0("<table>", header_html, rows_html, "</table>")
}

#' Écrire un rapport HTML du plan de couverture
#'
#' Produit un fichier HTML autonome (images intégrées, aucun fichier
#' externe) qu'on ouvre dans n'importe quel navigateur, qu'on imprime en PDF
#' ou qu'on envoie par courriel. Le rapport contient la machine, les réglages,
#' les résultats (longueurs, virages, couverture, durée estimée), la carte du
#' trajet, le graphique d'optimisation de l'angle et un tableau par cellule.
#'
#' @param plan Résultat de [plan_field_coverage()].
#' @param html_path Chemin du fichier `.html` à écrire.
#' @param field_name Nom du champ affiché dans le rapport.
#' @param report_title Titre du rapport ; par défaut « Plan de couverture -
#'   `field_name` ».
#' @param author Nom de l'auteur (facultatif).
#' @param notes Texte libre ajouté à la fin du rapport (facultatif).
#' @return Le chemin du rapport, de façon invisible.
#' @seealso [fields2coverR-package] pour le flux de travail complet.
#' @examples
#' \donttest{
#' plan <- plan_field_coverage(example_field(), make_robot(12, 6), angle_step_deg = 10)
#' chemin_rapport <- write_coverage_report(plan, file.path(tempdir(), "rapport.html"),
#'                                         field_name = "Champ d'exemple")
#' if (interactive()) utils::browseURL(chemin_rapport)
#' }
#' @export
write_coverage_report <- function(plan, html_path, field_name = "Champ",
                                  report_title = NULL, author = NULL, notes = NULL) {
  if (is.null(report_title)) report_title <- paste("Plan de couverture -", field_name)
  m <- plan$metrics
  robot <- plan$robot
  settings <- plan$settings

  machine_table <- html_table(
    c("Largeur de travail", "Rayon de braquage minimal", "Largeur de la machine",
      "Vitesse de travail", "Vitesse dans les virages"),
    c(paste(format_fr(robot$operating_width, 1), "m"), paste(format_fr(robot$min_turning_radius, 1), "m"),
      paste(format_fr(robot$machine_width, 1), "m"), paste(format_fr(robot$forward_speed_kmh, 1), "km/h"),
      paste(format_fr(robot$turning_speed_kmh, 1), "km/h")))

  objective_labels <- c(n_swaths = "nombre de passages", swath_length = "longueur des passages",
                        field_coverage = "couverture du champ", overlap = "chevauchement")
  headland_order_labels <- c(after = "apr\u00e8s les passages", before = "avant les passages",
                             none = "non parcourus")
  settings_table <- html_table(
    c("Tours de tourni\u00e8re", "Angle des passages", "Choix de l'angle",
      "Motif de parcours", "Type de virages", "Tours de tourni\u00e8re parcourus"),
    c(settings$n_headland_passes,
      paste0(format_fr(plan$swath_angle_deg), "\u00b0 depuis l'Est (azimut ",
             format_fr((90 - plan$swath_angle_deg) %% 180), "\u00b0)"),
      if (is.null(plan$angle_scores)) "impos\u00e9" else
        paste("optimis\u00e9 :", objective_labels[[settings$objective]]),
      route_pattern_label(settings$route_pattern), turn_type_label(settings$turn_type),
      headland_order_labels[[settings$drive_headland_passes]]))

  results_table <- html_table(
    c("Surface du champ", "Cellules", "Passages", "Longueur totale du trajet",
      "dont passages", "dont tours de tourni\u00e8re", "dont virages", "dont transitions",
      "Nombre de virages", "Manoeuvres en marche arri\u00e8re",
      "Couverture du champ", "Chevauchement", "Dur\u00e9e estim\u00e9e"),
    c(paste(format_fr(m$field_area_ha, 2), "ha"), m$n_cells, m$n_swaths,
      paste(format_fr(m$total_length_m), "m"), paste(format_fr(m$swath_length_m), "m"),
      paste(format_fr(m$headland_pass_length_m), "m"), paste(format_fr(m$turn_length_m), "m"),
      paste(format_fr(m$transition_length_m), "m"), m$n_turns, m$n_reverse_manoeuvres,
      paste(format_fr(m$coverage_pct, 1), "%"), paste(format_fr(m$overlap_pct, 1), "%"),
      paste(format_fr(m$estimated_time_min), "min")))

  swaths_per_cell <- table(factor(plan$swaths$cell_id, levels = plan$cells$cell_id))
  swath_length_per_cell <- tapply(plan$swaths$length_m, factor(plan$swaths$cell_id, levels = plan$cells$cell_id), sum)
  swath_length_per_cell[is.na(swath_length_per_cell)] <- 0
  cell_rows <- paste0("<tr><td>", plan$cells$cell_id, "</td><td class=\"num\">",
                      format_fr(plan$cells$area_ha, 2), "</td><td class=\"num\">",
                      as.integer(swaths_per_cell), "</td><td class=\"num\">",
                      format_fr(swath_length_per_cell), "</td></tr>", collapse = "\n")
  cell_table <- paste0("<table><tr><th>Cellule</th><th>Surface (ha)</th><th>Passages</th>",
                       "<th>Longueur des passages (m)</th></tr>", cell_rows, "</table>")

  warning_html <- ""
  if (m$path_points_outside_field_pct > 0) {
    warning_html <- paste0(
      "<p class=\"warning\"><strong>Attention :</strong> ", format_fr(m$path_points_outside_field_pct, 1),
      " % des points du trajet sont hors de la limite du champ. Les virages ne tiennent pas ",
      "dans la tourni\u00e8re : ajoutez un tour de tourni\u00e8re, utilisez le motif serpent ",
      "ou les virages de Reeds-Shepp.</p>")
  }

  figures_html <- "<p><em>Installez le package ggplot2 pour ajouter la carte et les graphiques au rapport.</em></p>"
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    field_box <- sf::st_bbox(plan$field)
    map_ratio <- as.numeric((field_box["ymax"] - field_box["ymin"]) / (field_box["xmax"] - field_box["xmin"]))
    map_height <- min(12, max(4, 8 * map_ratio)) + 1
    figures_html <- paste0(
      "<h2>Carte du trajet</h2>",
      png_as_html_image(plot_coverage_plan(plan, title = field_name), 8, map_height,
                        "Carte du plan de couverture"),
      "<p class=\"caption\">Le cercle blanc marque le d\u00e9part et les fl\u00e8ches, le sens de marche. Les lignes pointill\u00e9es grises ",
      "d\u00e9limitent les cellules de la d\u00e9composition.</p>")
    if (!is.null(plan$angle_scores)) {
      figures_html <- paste0(
        figures_html, "<h2>Choix de l'angle des passages</h2>",
        png_as_html_image(plot_angle_scores(plan), 8, 4.5, "Score de chaque angle de passage"))
    }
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
    "body { font-family: 'Source Sans Pro', 'Segoe UI', Arial, sans-serif; max-width: 880px; margin: 2em auto; padding: 0 1em; color: #222; line-height: 1.45; }",
    "h1 { font-family: Merriweather, Georgia, serif; margin-bottom: 0.2em; }",
    "h2 { border-bottom: 2px solid #104E8B; padding-bottom: 0.2em; margin-top: 1.8em; color: #104E8B; }",
    ".byline { color: #666; margin-top: 0; }",
    ".grid { display: grid; grid-template-columns: 1fr 1fr; gap: 0 2em; }",
    "table { border-collapse: collapse; width: 100%; margin: 0.5em 0; }",
    "td, th { padding: 0.3em 0.6em; border-bottom: 1px solid #ddd; text-align: left; }",
    "th { background: #f2f2f2; }",
    "td.num { text-align: right; font-variant-numeric: tabular-nums; }",
    "img { max-width: 100%; height: auto; display: block; margin: 0.5em auto; }",
    ".caption { color: #666; font-size: 0.9em; }",
    ".warning { background: #fdecea; border-left: 4px solid #8B1A1A; padding: 0.6em 1em; }",
    ".method { color: #555; font-size: 0.9em; }",
    "@media print { body { margin: 0; } h2 { break-after: avoid; } img { break-inside: avoid; } }",
    "</style>", "</head>", "<body>",
    paste0("<h1>", escape_html(report_title), "</h1>"),
    paste0("<p class=\"byline\">", byline, "</p>"),
    warning_html,
    "<div class=\"grid\"><div><h2>Machine</h2>", machine_table, "</div>",
    "<div><h2>R\u00e9glages</h2>", settings_table, "</div></div>",
    "<h2>R\u00e9sultats</h2>", results_table,
    figures_html,
    "<h2>D\u00e9tail par cellule</h2>", cell_table,
    notes_html,
    "<h2>M\u00e9thode</h2>",
    paste0("<p class=\"method\">Tourni\u00e8re de largeur constante, passages parall\u00e8les espac\u00e9s ",
           "de la largeur de travail (le premier \u00e0 une demi-largeur de la bordure), angle choisi ",
           "par force brute, d\u00e9composition boustroph\u00e9don autour des obstacles et des coins ",
           "rentrants, virages au rayon de braquage minimal. La dur\u00e9e est estim\u00e9e \u00e0 partir ",
           "des longueurs et des vitesses saisies, sans temps de remplissage ni d'arr\u00eat. ",
           "M\u00e9thodes d'apr\u00e8s Fields2Cover (Mier, Valente et de Bruin, 2023).</p>"),
    "</body>", "</html>")
  writeLines(enc2utf8(html_lines), html_path, useBytes = TRUE)
  invisible(html_path)
}
