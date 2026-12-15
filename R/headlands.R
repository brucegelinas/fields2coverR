# Tournières ----

#' Retirer une tournière de largeur constante
#'
#' Équivalent du générateur `ConstHL` de Fields2Cover : le champ est rétréci
#' par un tampon négatif. Les obstacles (trous) grossissent de la même
#' largeur, ce qui laisse aussi à la machine la place de tourner autour.
#'
#' @param field Champ préparé (`sfc`, voir [prepare_field()]).
#' @param headland_width Largeur de la tournière (m). Habituellement
#'   `n_headland_passes * operating_width`.
#' @param mitre_limit Limite d'onglet des coins du tampon. Une valeur élevée
#'   conserve les coins pointus ; une valeur faible les chanfreine.
#' @return Le champ intérieur (`sfc` POLYGON/MULTIPOLYGON) où sont tracés les
#'   passages.
#' @examples
#' limite_champ <- prepare_field(example_field())
#' champ_interieur <- generate_headland(limite_champ, headland_width = 24)
#' plot(sf::st_geometry(limite_champ), col = "grey90")
#' plot(champ_interieur, col = "white", add = TRUE)
#' @export
generate_headland <- function(field, headland_width, mitre_limit = 3) {
  if (headland_width <= 0) return(field)
  inner_field <- sf::st_buffer(field, -headland_width,
                               joinStyle = "MITRE", mitreLimit = mitre_limit)
  inner_field <- extract_polygons(sf::st_make_valid(inner_field))
  if (length(inner_field) == 0 || all(sf::st_is_empty(inner_field))) {
    stop_too_small("La tourni\u00e8re est plus large que le champ : il ne reste rien \u00e0 couvrir.")
  }
  sf::st_union(inner_field)
}

#' Tours de tournière (anneaux parcourus le long de la bordure)
#'
#' Crée `n_passes` lignes fermées parallèles à la bordure du champ, à
#' `operating_width / 2`, `3 * operating_width / 2`, ... de celle-ci. Les
#' parcourir couvre la tournière.
#'
#' @param field Champ préparé (`sfc`).
#' @param operating_width Largeur de travail (m).
#' @param n_passes Nombre de tours de tournière.
#' @param mitre_limit Limite d'onglet des coins.
#' @return Un data frame `sf` de LINESTRING avec les colonnes `pass_number`
#'   (1 = le plus à l'extérieur) et `ring_id`.
#' @examples
#' limite_champ <- prepare_field(example_field())
#' tours_tourniere <- generate_headland_passes(limite_champ, operating_width = 12, n_passes = 2)
#' plot(sf::st_geometry(limite_champ))
#' plot(sf::st_geometry(tours_tourniere), col = "seagreen", add = TRUE)
#' @export
generate_headland_passes <- function(field, operating_width, n_passes,
                                     mitre_limit = 3) {
  if (n_passes < 1) return(NULL)
  passes <- lapply(seq_len(n_passes), function(pass_number) {
    offset_distance <- (pass_number - 0.5) * operating_width
    offset_polygon <- sf::st_buffer(field, -offset_distance,
                                    joinStyle = "MITRE", mitreLimit = mitre_limit)
    offset_polygon <- extract_polygons(sf::st_make_valid(offset_polygon))
    if (length(offset_polygon) == 0 || all(sf::st_is_empty(offset_polygon))) return(NULL)
    rings <- offset_polygon |>
      sf::st_cast("MULTIPOLYGON") |>
      sf::st_cast("POLYGON") |>
      sf::st_cast("MULTILINESTRING") |>
      sf::st_cast("LINESTRING")
    sf::st_sf(pass_number = pass_number,
              ring_id = seq_along(rings),
              geometry = rings)
  })
  passes <- passes[!vapply(passes, is.null, logical(1))]
  if (length(passes) == 0) return(NULL)
  do.call(rbind, passes)
}
