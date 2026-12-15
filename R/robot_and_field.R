# Définition de la machine ----

#' Décrire la machine qui couvrira le champ
#'
#' @param operating_width Largeur de travail effective (m) : distance entre
#'   deux passages voisins (rampe de pulvérisateur, tête de récolte, semoir...).
#' @param min_turning_radius Rayon de braquage minimal du tracteur et de
#'   l'outil (m).
#' @param machine_width Largeur physique de la machine (m). Sert uniquement
#'   d'information ; vaut `operating_width` par défaut.
#' @param forward_speed_kmh Vitesse de travail sur les passages (km/h).
#' @param turning_speed_kmh Vitesse dans les virages et les transitions en
#'   tournière (km/h).
#' @return Un objet de classe `f2c_robot`.
#' @examples
#' pulverisateur <- make_robot(operating_width = 24, min_turning_radius = 8)
#' @seealso [fields2coverR-package] pour le flux de travail complet, du
#'   shapefile au rapport.
#' @export
make_robot <- function(operating_width,
                       min_turning_radius,
                       machine_width = operating_width,
                       forward_speed_kmh = 10,
                       turning_speed_kmh = 6) {
  stopifnot(operating_width > 0, min_turning_radius > 0, machine_width > 0)
  structure(
    list(
      operating_width = operating_width,
      min_turning_radius = min_turning_radius,
      machine_width = machine_width,
      forward_speed_kmh = forward_speed_kmh,
      turning_speed_kmh = turning_speed_kmh
    ),
    class = "f2c_robot"
  )
}

#' @export
print.f2c_robot <- function(x, ...) {
  cat("<f2c_robot>\n",
      "  largeur de travail        : ", format_fr(x$operating_width, 2), " m\n",
      "  rayon de braquage min.    : ", format_fr(x$min_turning_radius, 2), " m\n",
      "  largeur de la machine     : ", format_fr(x$machine_width, 2), " m\n",
      "  vitesses (travail/virage) : ", format_fr(x$forward_speed_kmh, 1), " / ",
      format_fr(x$turning_speed_kmh, 1), " km/h\n", sep = "")
  invisible(x)
}

# Préparation du champ ----

#' Système de coordonnées UTM qui contient une géométrie
#'
#' @param geometry Un objet `sf` ou `sfc` muni d'un SCR.
#' @return Un code EPSG (entier) WGS 84 / UTM.
#' @examples
#' champ_lonlat <- sf::st_transform(example_field(), 4326)
#' utm_epsg_for(champ_lonlat)   # 32618 : UTM 18N
#' @export
utm_epsg_for <- function(geometry) {
  centroid_lonlat <- geometry |>
    sf::st_geometry() |>
    sf::st_union() |>
    sf::st_centroid() |>
    sf::st_transform(4326) |>
    sf::st_coordinates()
  utm_zone <- floor((centroid_lonlat[1, "X"] + 180) / 6) + 1
  if (centroid_lonlat[1, "Y"] >= 0) 32600L + utm_zone else 32700L + utm_zone
}

#' Lire et préparer la limite d'un champ
#'
#' Accepte un chemin de fichier (tout ce que lit `sf::st_read()` : shapefile,
#' GeoPackage, GeoJSON, KML...), un objet `sf` ou un objet `sfc`. Tous les
#' polygones sont fusionnés en un seul (multi)polygone. Les coordonnées
#' géographiques (lon/lat) sont projetées dans la zone UTM correspondante,
#' car tous les calculs se font en mètres. Les trous du polygone sont traités
#' comme des obstacles.
#'
#' @param field Chemin de fichier, `sf` ou `sfc` de type polygone.
#' @param target_crs SCR facultatif (code EPSG ou objet `sf::st_crs()`) à
#'   utiliser au lieu de l'UTM automatique, p. ex. 32198 (Québec Lambert) ou
#'   2950 (MTM 7).
#' @return Un `sfc` de longueur 1 (POLYGON ou MULTIPOLYGON) dans un SCR
#'   projeté.
#' @examples
#' # Depuis un fichier (ici un shapefile écrit dans un dossier temporaire)
#' chemin_shapefile <- file.path(tempdir(), "champ.shp")
#' sf::st_write(example_field(), chemin_shapefile, quiet = TRUE, delete_dsn = TRUE)
#' limite_champ <- prepare_field(chemin_shapefile)
#'
#' # Un champ en lon/lat est projeté en UTM ; on peut aussi imposer un SCR
#' champ_lonlat <- sf::st_transform(example_field(), 4326)
#' prepare_field(champ_lonlat)
#' prepare_field(champ_lonlat, target_crs = 32198)   # Québec Lambert
#' @seealso [fields2coverR-package] pour le flux de travail complet, du
#'   shapefile au rapport.
#' @export
prepare_field <- function(field, target_crs = NULL) {
  if (is.character(field)) field <- sf::st_read(field, quiet = TRUE)
  field_geometry <- linearize_curves(sf::st_geometry(field))
  if (is.na(sf::st_crs(field_geometry))) {
    warning("Le champ n'a pas de SCR ; les coordonn\u00e9es sont consid\u00e9r\u00e9es en m\u00e8tres.")
  } else if (!is.null(target_crs)) {
    field_geometry <- sf::st_transform(field_geometry, target_crs)
  } else if (isTRUE(sf::st_is_longlat(field_geometry))) {
    field_geometry <- sf::st_transform(field_geometry, utm_epsg_for(field_geometry))
  }
  field_geometry <- field_geometry |>
    sf::st_make_valid() |>
    sf::st_union() |>
    extract_polygons()
  if (length(field_geometry) == 0 || sf::st_is_empty(field_geometry)) {
    stop("Le champ n'a aucune surface : polygone aplati, r\u00e9duit \u00e0 une ligne ou \u00e0 un point ",
         "(voir le script de nettoyage des g\u00e9om\u00e9tries).")
  }
  sf::st_union(field_geometry)
}

#' Champ d'exemple synthétique (en L, avec un obstacle)
#'
#' Un champ en L d'environ 13 ha près de Trois-Rivières (UTM 18N), avec un
#' obstacle rectangulaire à l'intérieur (p. ex. un tas de roches). Utile pour
#' les tests et les démonstrations.
#' @return Un data frame `sf` contenant un polygone.
#' @examples
#' champ <- example_field()
#' plot(sf::st_geometry(champ), col = "grey90")
#' @export
example_field <- function() {
  origin_x <- 690000
  origin_y <- 5135000
  outer_ring <- cbind(
    origin_x + c(0, 420, 430, 200, 190, 0, 0),
    origin_y + c(0, 15, 260, 250, 420, 410, 0)
  )
  obstacle_ring <- cbind(
    origin_x + c(90, 130, 130, 90, 90),
    origin_y + c(120, 120, 170, 170, 120)
  )
  field_polygon <- sf::st_polygon(list(outer_ring, obstacle_ring))
  sf::st_sf(name = "champ_exemple",
            geometry = sf::st_sfc(field_polygon, crs = 32618))
}

# Erreur « champ trop petit pour la machine » ----
# Classe distincte pour que compare_scenarios() puisse réessayer avec une
# tournière plus étroite au lieu d'abandonner.
stop_too_small <- function(...) {
  stop(structure(class = c("f2c_too_small", "error", "condition"),
                 list(message = paste0(...), call = sys.call(-1))))
}

# Petits outils géométriques ----

wrap_to_pi <- function(angle_rad) {
  angle_rad - 2 * pi * floor((angle_rad + pi) / (2 * pi))
}

mod_2pi <- function(angle_rad) {
  angle_rad - 2 * pi * floor(angle_rad / (2 * pi))
}

line_coordinates <- function(line_geometry) {
  sf::st_coordinates(line_geometry)[, c("X", "Y"), drop = FALSE]
}

#' Direction (degrés, sens antihoraire depuis l'Est) du plus long côté du champ
#'
#' @param field Champ préparé (`sfc`).
#' @return Angle en degrés dans \[0, 180).
#' @examples
#' longest_edge_angle(prepare_field(example_field()))
#' @export
longest_edge_angle <- function(field) {
  outer_coordinates <- sf::st_coordinates(sf::st_cast(field, "MULTILINESTRING"))
  edge_dx <- diff(outer_coordinates[, "X"])
  edge_dy <- diff(outer_coordinates[, "Y"])
  # ignorer les sauts d'un anneau à l'autre
  same_ring <- diff(outer_coordinates[, "L1"]) == 0 & diff(outer_coordinates[, "L2"]) == 0
  edge_length <- ifelse(same_ring, sqrt(edge_dx^2 + edge_dy^2), 0)
  longest <- which.max(edge_length)
  (atan2(edge_dy[longest], edge_dx[longest]) * 180 / pi) %% 180
}

extract_polygons <- function(geometry) {
  geometry_types <- as.character(sf::st_geometry_type(geometry))
  if (all(geometry_types %in% c("POLYGON", "MULTIPOLYGON"))) return(geometry)
  # une ligne ou un point (polygone aplati après réparation) n'a aucune surface
  geometry <- geometry[geometry_types %in% c("POLYGON", "MULTIPOLYGON", "GEOMETRYCOLLECTION")]
  if (length(geometry) == 0) return(geometry)
  suppressWarnings(sf::st_collection_extract(geometry, "POLYGON"))
}

curve_geometry_types <- c("CURVEPOLYGON", "MULTISURFACE", "COMPOUNDCURVE", "CIRCULARSTRING",
                          "MULTICURVE", "CURVE", "SURFACE", "POLYHEDRALSURFACE", "TIN", "TRIANGLE")

# Les polygones courbes (arcs de cercle dessinés dans QGIS) sont convertis en
# polygones ordinaires par GDAL, qui remplace chaque arc par une suite de segments.
linearize_curves <- function(spatial_object) {
  if (!any(as.character(sf::st_geometry_type(spatial_object)) %in% curve_geometry_types)) {
    return(spatial_object)
  }
  was_sfc <- inherits(spatial_object, "sfc")
  if (was_sfc) spatial_object <- sf::st_sf(geometry = spatial_object)
  temporary_path <- tempfile(fileext = ".gpkg")
  on.exit(unlink(temporary_path), add = TRUE)
  sf::st_write(spatial_object, temporary_path, quiet = TRUE)
  linearized <- sf::st_read(temporary_path, quiet = TRUE, type = 6)
  if (was_sfc) sf::st_geometry(linearized) else linearized
}

extract_linestrings <- function(geometry) {
  geometry <- sf::st_geometry(geometry)
  geometry <- geometry[!sf::st_is_empty(geometry)]
  if (length(geometry) == 0) return(geometry)
  geometry_types <- as.character(sf::st_geometry_type(geometry))
  geometry <- geometry[geometry_types %in% c("LINESTRING", "MULTILINESTRING", "GEOMETRYCOLLECTION")]
  if (length(geometry) == 0) return(geometry)
  if (any(as.character(sf::st_geometry_type(geometry)) == "GEOMETRYCOLLECTION")) {
    geometry <- suppressWarnings(sf::st_collection_extract(geometry, "LINESTRING"))
  }
  if (length(geometry) == 0) return(geometry)
  suppressWarnings(sf::st_cast(sf::st_cast(geometry, "MULTILINESTRING"), "LINESTRING"))
}
