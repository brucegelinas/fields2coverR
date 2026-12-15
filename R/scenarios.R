# Format des données de scénarios ----

#' Format des données pour comparer des scénarios avant/après
#'
#' Cette page explique comment préparer le fichier lu par
#' [read_scenarios()] et [compare_scenarios()] pour comparer, en un seul
#' appel, des dizaines de champs avant et après un aménagement (jumelage de
#' champs, construction d'un chemin, retrait d'un obstacle, etc.).
#'
#' @section Principe (un changement = des champs avant et des champs après) :
#' L'unité de comparaison est le **changement**, pas le champ. Un
#' changement regroupe un ou plusieurs champs **avant** et un ou plusieurs
#' champs **après**. Exemples :
#' * jumelage de deux champs : 2 champs avant, 1 champ après ;
#' * construction d'un chemin qui coupe un champ : 1 champ avant, 2 champs
#'   après ;
#' * retrait d'un tas de roches : 1 champ avant (avec un trou), 1 champ
#'   après (sans trou).
#'
#' Les gains se calculent pour l'ensemble du changement : somme des champs
#' après moins somme des champs avant.
#'
#' @section Préparer vos propres données : deux façons :
#' **Façon 1 : vous avez déjà deux couches (la plus rapide).** Une couche de
#' vos champs actuels et une couche des champs projetés (dessinée dans QGIS,
#' par exemple). Dans chacune, ajoutez une colonne qui donne le numéro du
#' changement de chaque champ (la même valeur pour les champs avant et
#' après d'un même projet). Puis, dans R :
#' \preformatted{
#' library(fields2coverR)
#'
#' mes_scenarios <- combine_scenarios(
#'   before_fields = "C:/Users/moi/Documents/champs_actuels.shp",
#'   after_fields  = "C:/Users/moi/Documents/champs_projetes.gpkg",
#'   change_column = "projet",     # colonne qui relie avant et après
#'   field_column  = "no_champ",   # facultatif : numéro de chaque champ
#'   change_types  = "C:/Users/moi/Documents/natures.csv",  # facultatif
#'   output_path   = "C:/Users/moi/Documents/scenarios.gpkg"
#' )
#' }
#' Le fichier `natures.csv` (facultatif) a deux colonnes, `changement` et
#' `nature`, une ligne par changement ; dans Excel : « Enregistrer sous »,
#' type **CSV UTF-8**. Sans ce fichier, la colonne `nature` des couches est
#' utilisée si elle existe ; sinon, la nature vaut « non précisée ».
#'
#' **Façon 2 : tout saisir dans un gabarit QGIS.**
#' 1. Dans R :
#'    `create_scenario_template("C:/Users/moi/Documents/scenarios.gpkg", include_examples = FALSE)`.
#' 2. Dans QGIS, ouvrez `scenarios.gpkg` (glisser-déposer), activez
#'    l'édition (icône crayon).
#' 3. Pour chaque champ **avant** : copiez-le depuis votre couche de champs
#'    (sélection, Ctrl+C) et collez-le dans la couche `scenarios` (Ctrl+V),
#'    ou dessinez-le.
#' 4. Pour chaque champ **après** : dessinez-le (ou collez puis modifiez la
#'    copie avec l'outil de sommets).
#' 5. Ouvrez la table attributaire et remplissez `changement`, `scenario`
#'    (`avant` ou `apres`), `champ` et `nature`. Enregistrez.
#'
#' **Ensuite, dans les deux cas :**
#' \preformatted{
#' read_scenarios("C:/Users/moi/Documents/scenarios.gpkg")   # vérification
#'
#' pulverisateur <- make_robot(operating_width = 24, min_turning_radius = 8)
#' comparaison <- compare_scenarios("C:/Users/moi/Documents/scenarios.gpkg",
#'                                  pulverisateur,
#'                                  operations_per_year = 4,
#'                                  machine_cost_per_hour = 150,
#'                                  field_entry_time_min = 5)
#' comparaison
#' write_comparison_report(comparaison,
#'                         "C:/Users/moi/Documents/comparaison.html",
#'                         csv_path = "C:/Users/moi/Documents/comparaison.csv")
#' }
#' Sous Windows, écrivez les chemins avec des barres obliques `/`, comme ci-dessus.
#'
#' @section Fichier à fournir :
#' **Un seul fichier de polygones**, une ligne (une entité) par champ et par
#' scénario. Formats acceptés : tout ce que lit `sf::st_read()`.
#' Recommandé : **GeoPackage** (`.gpkg`). Le shapefile (`.shp`) fonctionne
#' aussi ; les noms de colonnes ci-dessous ont 10 caractères ou moins pour
#' cette raison. On peut aussi passer directement un objet `sf` déjà chargé
#' dans R.
#'
#' Le système de coordonnées peut être quelconque (lon/lat, MTM, Québec
#' Lambert, UTM) : les données en lon/lat sont projetées en UTM
#' automatiquement, ou dans `target_crs` si vous le précisez.
#'
#' Le plus simple est de partir du gabarit créé par
#' [create_scenario_template()] et de dessiner les champs dans QGIS.
#'
#' @section Colonnes :
#' \tabular{lll}{
#'   **Colonne** \tab **Obligatoire** \tab **Contenu** \cr
#'   `changement` \tab oui \tab Identifiant du changement (texte ou nombre).
#'     Toutes les lignes d'un même changement, avant et après, portent la
#'     même valeur. Ex. : `"ferme-tremblay-12"`, `"C07"`, `7`. \cr
#'   `scenario` \tab oui \tab `"avant"` ou `"apres"`. Acceptés aussi :
#'     `"après"`, `"Avant"`, `"APRES"`, `"before"`, `"after"`. \cr
#'   `champ` \tab non \tab Identifiant du champ à l'intérieur du changement
#'     (ex. `"12a"`, `"12b"` avant et `"12"` après). Doit être unique pour un
#'     même changement et un même scénario. S'il est absent, les champs sont
#'     numérotés 1, 2, 3... \cr
#'   `nature` \tab recommandée \tab Nature du changement, en texte libre.
#'     Les changements qui portent exactement le même texte sont regroupés
#'     dans le bilan par nature. Il suffit de l'inscrire sur une ligne du
#'     changement (sur les autres, laisser vide ou répéter la même valeur ;
#'     deux valeurs différentes dans un même changement provoquent une
#'     erreur). Si elle est absente : `"non précisée"`.
#' }
#'
#' Les autres colonnes sont ignorées. Si vos colonnes portent d'autres noms,
#' indiquez-les avec les arguments `change_column`, `scenario_column`,
#' `field_column` et `change_type_column`.
#'
#' @section Vocabulaire conseillé pour la nature du changement :
#' Pour que le bilan par nature soit lisible, utilisez toujours la même
#' orthographe. Suggestions :
#' * `"jumelage de champs"` (haie, fossé ou bande retirés entre deux champs) ;
#' * `"construction d'un chemin"` (chemin de ferme qui coupe ou longe un
#'   champ) ;
#' * `"retrait d'obstacle"` (tas de roches, arbre isolé, bâtiment) ;
#' * `"redressement de bordure"` (lisière, cours d'eau ou fossé redressés) ;
#' * `"déplacement d'obstacle"` (pylône, puits, ponceau déplacés en
#'   bordure) ;
#' * `"agrandissement"` (défrichement, remise en culture).
#'
#' @section Règles pour les géométries :
#' * Un champ = un polygone. Les **trous** du polygone sont des obstacles
#'   (tas de roches, pylône, boisé) : le champ est contourné autour.
#' * Un champ en plusieurs morceaux (multipolygone) est traité comme un seul
#'   champ.
#' * Les champs avant et après n'ont pas besoin de se superposer
#'   exactement, mais ils doivent représenter le même terrain pour que la
#'   comparaison ait un sens.
#' * Les géométries invalides sont réparées automatiquement
#'   (`sf::st_make_valid()`) et les polygones courbes (arcs dessinés dans
#'   QGIS) sont convertis en segments.
#' * Une entité sans surface (polygone aplati, dont tous les sommets sont
#'   alignés, ou réduit à une ligne ou à un point après réparation) est
#'   ignorée, avec un avertissement qui la nomme.
#' * Les bordures tracées au GPS, très irrégulières, découpent le champ en
#'   nombreuses petites cellules et gonflent le nombre de virages :
#'   simplifiez-les avant le calcul (tolérance de 1 à 2 m), de la même façon
#'   pour les champs avant et après.
#'
#' @section Exemple de table :
#' \preformatted{
#'  changement  scenario  champ  nature
#'  A           avant     A-1    jumelage de champs
#'  A           avant     A-2
#'  A           apres     A
#'  B           avant     B      construction d'un chemin
#'  B           apres     B-nord construction d'un chemin
#'  B           apres     B-sud  construction d'un chemin
#'  C           avant     C      retrait d'obstacle
#'  C           apres     C      retrait d'obstacle
#' }
#' Ce jeu de données (avec les géométries) est fourni par
#' [example_scenarios()].
#'
#' @seealso [combine_scenarios()], [create_scenario_template()],
#'   [read_scenarios()], [compare_scenarios()], [write_comparison_report()].
#' @name format_scenarios
#' @aliases format_scenarios
NULL

# Données d'exemple ----

rectangle_polygon <- function(x_min, y_min, x_max, y_max, holes = list()) {
  outer_ring <- cbind(c(x_min, x_max, x_max, x_min, x_min), c(y_min, y_min, y_max, y_max, y_min))
  hole_rings <- lapply(holes, function(hole) {
    cbind(c(hole[1], hole[1], hole[3], hole[3], hole[1]), c(hole[2], hole[4], hole[4], hole[2], hole[2]))
  })
  sf::st_polygon(c(list(outer_ring), hole_rings))
}

shift_polygon <- function(polygon, shift_x, shift_y) polygon + c(shift_x, shift_y)

#' Scénarios d'exemple (avant/après)
#'
#' Six changements fictifs près de Trois-Rivières (UTM 18N), au format décrit
#' dans [format_scenarios] : deux jumelages de champs, une construction de
#' chemin, deux retraits d'obstacles et un redressement de bordure.
#'
#' @return Un data frame `sf` avec les colonnes `changement`, `scenario`,
#'   `champ` et `nature`.
#' @examples
#' scenarios <- example_scenarios()
#' sf::st_drop_geometry(scenarios)
#' plot(scenarios["scenario"])
#' @export
example_scenarios <- function() {
  origin_x <- 650000
  origin_y <- 5130000
  spacing_x <- 700
  scenario_rows <- list(
    list("A", "avant", "A-1", "jumelage de champs", rectangle_polygon(0, 0, 200, 320)),
    list("A", "avant", "A-2", NA, rectangle_polygon(208, 0, 400, 320)),
    list("A", "apres", "A", NA, rectangle_polygon(0, 0, 400, 320)),
    list("B", "avant", "B", "construction d'un chemin", rectangle_polygon(0, 0, 520, 260)),
    list("B", "apres", "B-nord", NA, rectangle_polygon(0, 134, 520, 260)),
    list("B", "apres", "B-sud", NA, rectangle_polygon(0, 0, 520, 126)),
    list("C", "avant", "C", "retrait d'obstacle", rectangle_polygon(0, 0, 380, 300, list(c(150, 120, 195, 170)))),
    list("C", "apres", "C", NA, rectangle_polygon(0, 0, 380, 300)),
    list("D", "avant", "D", "redressement de bordure",
         sf::st_polygon(list(cbind(c(0, 300, 335, 285, 345, 295, 325, 0, 0),
                                   c(0, 0, 60, 120, 190, 250, 320, 320, 0))))),
    list("D", "apres", "D", NA, rectangle_polygon(0, 0, 310, 320)),
    list("E", "avant", "E-1", "jumelage de champs", rectangle_polygon(0, 0, 150, 250)),
    list("E", "avant", "E-2", NA, rectangle_polygon(156, 0, 300, 250)),
    list("E", "avant", "E-3", NA, rectangle_polygon(0, 256, 300, 380)),
    list("E", "apres", "E", NA, rectangle_polygon(0, 0, 300, 380)),
    list("F", "avant", "F", "retrait d'obstacle",
         rectangle_polygon(0, 0, 450, 280, list(c(120, 110, 150, 140), c(300, 150, 335, 185)))),
    list("F", "apres", "F", NA, rectangle_polygon(0, 0, 450, 280))
  )
  change_order <- c(A = 0, B = 1, C = 2, D = 3, E = 4, F = 5)
  geometries <- lapply(scenario_rows, function(one_row) {
    shift_polygon(one_row[[5]], origin_x + spacing_x * change_order[[one_row[[1]]]], origin_y)
  })
  sf::st_sf(
    changement = vapply(scenario_rows, `[[`, character(1), 1),
    scenario = vapply(scenario_rows, `[[`, character(1), 2),
    champ = vapply(scenario_rows, `[[`, character(1), 3),
    nature = vapply(scenario_rows, function(one_row) as.character(one_row[[4]]), character(1)),
    geometry = sf::st_sfc(geometries, crs = 32618)
  )
}

#' Créer un gabarit GeoPackage pour saisir des scénarios
#'
#' Écrit un GeoPackage avec une couche `scenarios` qui a déjà les bonnes
#' colonnes (`changement`, `scenario`, `champ`, `nature`). Ouvrez-le dans
#' QGIS, dessinez ou copiez vos champs, remplissez les colonnes, puis
#' lisez-le avec [compare_scenarios()]. Voir [format_scenarios] pour les
#' règles de saisie.
#'
#' @param gpkg_path Chemin du fichier `.gpkg` à créer (écrasé s'il existe).
#' @param include_examples Inclure les scénarios d'exemple comme modèle ?
#'   S'ils sont inclus, supprimez-les avant d'ajouter vos champs.
#' @param crs SCR de la couche ; 32618 (UTM 18N) par défaut. Pour le Québec,
#'   32198 (Québec Lambert) ou une zone MTM conviennent aussi.
#' @return Le chemin du fichier, de façon invisible.
#' @examples
#' gabarit <- create_scenario_template(file.path(tempdir(), "mes_scenarios.gpkg"))
#' sf::st_read(gabarit, quiet = TRUE)
#' @export
create_scenario_template <- function(gpkg_path, include_examples = TRUE, crs = 32618) {
  if (file.exists(gpkg_path)) file.remove(gpkg_path)
  template <- sf::st_transform(example_scenarios(), crs)
  if (include_examples) {
    sf::st_write(template, gpkg_path, layer = "scenarios", quiet = TRUE,
                 layer_options = "GEOMETRY_NAME=geom")
  } else {
    # couche vide mais typée POLYGON, pour pouvoir dessiner directement dans QGIS
    temporary_path <- tempfile(fileext = ".gpkg")
    on.exit(unlink(temporary_path), add = TRUE)
    sf::st_write(template, temporary_path, layer = "scenarios", quiet = TRUE)
    sf::gdal_utils("vectortranslate", temporary_path, gpkg_path,
                   options = c("-where", "1=0", "-nlt", "POLYGON", "-nln", "scenarios",
                               "-lco", "GEOMETRY_NAME=geom"))
  }
  invisible(gpkg_path)
}

# Assemblage de deux couches ----

read_layer_or_sf <- function(layer_input, argument_name) {
  if (is.character(layer_input)) {
    if (!file.exists(layer_input)) stop("Fichier introuvable pour ", argument_name, " : ", layer_input)
    layer_input <- sf::st_read(layer_input, quiet = TRUE)
  }
  if (!inherits(layer_input, "sf")) stop(argument_name, " doit \u00eatre un chemin de fichier ou un objet sf.")
  layer_input
}

read_change_type_table <- function(change_types) {
  if (is.data.frame(change_types)) return(change_types)
  if (!file.exists(change_types)) stop("Fichier des natures introuvable : ", change_types)
  first_line <- readLines(change_types, n = 1, warn = FALSE, encoding = "UTF-8")
  separator <- if (lengths(regmatches(first_line, gregexpr(";", first_line))) >
                   lengths(regmatches(first_line, gregexpr(",", first_line)))) ";" else ","
  utils::read.table(change_types, header = TRUE, sep = separator, quote = "\"",
                    fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE,
                    colClasses = "character", check.names = FALSE)
}

#' Assembler une couche « avant » et une couche « après » en scénarios
#'
#' La façon la plus simple de préparer vos données quand vous avez déjà une
#' couche de vos champs actuels et une couche des champs projetés. Les deux
#' couches doivent avoir une colonne qui relie chaque champ à son changement
#' (la même valeur avant et après). Le résultat est au format décrit dans
#' [format_scenarios], prêt pour [compare_scenarios()], et peut être
#' enregistré en GeoPackage pour être revu dans QGIS.
#'
#' @param before_fields Couche des champs avant : chemin de fichier
#'   (shapefile, GeoPackage...) ou objet `sf`.
#' @param after_fields Couche des champs après : chemin de fichier ou objet
#'   `sf`. Elle est reprojetée dans le SCR de `before_fields` au besoin.
#' @param change_column Nom de la colonne qui donne le changement de chaque
#'   champ. Un seul nom si c'est le même dans les deux couches, ou deux noms
#'   `c(avant, apres)`, p. ex. `c("projet", "no_projet")`. Les champs dont
#'   cette colonne est vide sont ignorés (champs non touchés).
#' @param field_column Nom facultatif de la colonne qui identifie chaque
#'   champ (un ou deux noms, comme `change_column`). Sans elle, les champs
#'   sont numérotés 1, 2, 3...
#' @param change_types Facultatif : natures des changements, sous forme d'un
#'   data frame ou d'un fichier CSV avec deux colonnes, `changement` et
#'   `nature` (une ligne par changement ; séparateur virgule ou
#'   point-virgule ; Excel : « CSV UTF-8 »). Sans ce tableau, la colonne
#'   `change_type_column` des couches est utilisée si elle existe.
#' @param change_type_column Nom de la colonne de nature dans les couches,
#'   si elle existe (`"nature"` par défaut).
#' @param output_path Chemin facultatif d'un GeoPackage à écrire (couche
#'   `scenarios`).
#' @return Un data frame `sf` avec les colonnes `changement`, `scenario`,
#'   `champ` et `nature`, vérifié par [read_scenarios()].
#' @seealso [format_scenarios] pour les règles de saisie.
#' @examples
#' # Deux couches d'exemple : les champs avant et les champs après,
#' # avec une colonne "projet" qui les relie
#' exemple <- example_scenarios()
#' champs_actuels <- exemple[exemple$scenario == "avant", ]
#' champs_projetes <- exemple[exemple$scenario == "apres", ]
#' names(champs_actuels)[names(champs_actuels) == "changement"] <- "projet"
#' names(champs_projetes)[names(champs_projetes) == "changement"] <- "projet"
#'
#' natures <- data.frame(
#'   changement = c("A", "B", "C", "D", "E", "F"),
#'   nature = c("jumelage de champs", "construction d'un chemin", "retrait d'obstacle",
#'              "redressement de bordure", "jumelage de champs", "retrait d'obstacle"))
#'
#' mes_scenarios <- combine_scenarios(champs_actuels, champs_projetes,
#'                                    change_column = "projet",
#'                                    field_column = "champ",
#'                                    change_types = natures,
#'                                    output_path = file.path(tempdir(), "scenarios.gpkg"))
#' sf::st_drop_geometry(mes_scenarios)
#' @export
combine_scenarios <- function(before_fields, after_fields,
                              change_column = "changement",
                              field_column = NULL,
                              change_types = NULL,
                              change_type_column = "nature",
                              output_path = NULL) {
  before_layer <- read_layer_or_sf(before_fields, "before_fields")
  after_layer <- read_layer_or_sf(after_fields, "after_fields")
  if (!is.na(sf::st_crs(before_layer)) && !is.na(sf::st_crs(after_layer)) &&
      sf::st_crs(before_layer) != sf::st_crs(after_layer)) {
    after_layer <- sf::st_transform(after_layer, sf::st_crs(before_layer))
  }
  change_columns <- rep_len(change_column, 2)
  field_columns <- if (is.null(field_column)) c(NA, NA) else rep_len(field_column, 2)

  standardise_layer <- function(layer, scenario_value, layer_change_column, layer_field_column, layer_label) {
    layer_columns <- setdiff(names(layer), attr(layer, "sf_column"))
    if (!layer_change_column %in% layer_columns) {
      stop("La couche ", layer_label, " n'a pas de colonne '", layer_change_column,
           "'. Colonnes trouv\u00e9es : ", paste(layer_columns, collapse = ", "), ".")
    }
    if (!is.na(layer_field_column) && !layer_field_column %in% layer_columns) {
      stop("La couche ", layer_label, " n'a pas de colonne '", layer_field_column,
           "'. Colonnes trouv\u00e9es : ", paste(layer_columns, collapse = ", "), ".")
    }
    change_values <- trimws(as.character(layer[[layer_change_column]]))
    in_a_change <- !is.na(change_values) & change_values != ""
    layer <- layer[in_a_change, ]
    sf::st_sf(
      changement = change_values[in_a_change],
      scenario = rep(scenario_value, nrow(layer)),
      champ = if (is.na(layer_field_column)) rep(NA_character_, nrow(layer)) else
        trimws(as.character(layer[[layer_field_column]])),
      nature = if (change_type_column %in% layer_columns)
        trimws(as.character(layer[[change_type_column]])) else rep(NA_character_, nrow(layer)),
      geometry = sf::st_geometry(layer)
    )
  }
  combined <- rbind(
    standardise_layer(before_layer, "avant", change_columns[1], field_columns[1], "avant"),
    standardise_layer(after_layer, "apres", change_columns[2], field_columns[2], "apr\u00e8s"))
  if (nrow(combined) == 0) stop("Aucun champ n'a de valeur dans la colonne '", change_column[1], "'.")

  if (!is.null(change_types)) {
    change_type_table <- read_change_type_table(change_types)
    names(change_type_table) <- tolower(trimws(names(change_type_table)))
    if (!all(c("changement", "nature") %in% names(change_type_table))) {
      stop("Le tableau des natures doit avoir les colonnes 'changement' et 'nature' ",
           "(colonnes trouv\u00e9es : ", paste(names(change_type_table), collapse = ", "), ").")
    }
    matched_types <- change_type_table$nature[match(combined$changement,
                                                     trimws(as.character(change_type_table$changement)))]
    unknown_changes <- setdiff(unique(combined$changement[is.na(matched_types)]), character(0))
    if (length(unknown_changes) > 0) {
      warning("Changement(s) absent(s) du tableau des natures : ", paste(unknown_changes, collapse = ", "),
              ". Leur nature sera celle des couches ou \u00ab non pr\u00e9cis\u00e9e \u00bb.")
    }
    combined$nature <- ifelse(is.na(matched_types), combined$nature, trimws(matched_types))
  }

  read_scenarios(combined)  # arrête avec un message clair si le résultat est incomplet
  if (!is.null(output_path)) {
    if (file.exists(output_path)) file.remove(output_path)
    sf::st_write(combined, output_path, layer = "scenarios", quiet = TRUE)
  }
  combined
}

# Lecture et validation ----

normalise_scenario_value <- function(values) {
  cleaned <- tolower(trimws(as.character(values)))
  cleaned <- gsub("\u00e8|\u00e9|\u00ea", "e", cleaned)
  result <- rep(NA_character_, length(cleaned))
  result[cleaned %in% c("avant", "av", "before", "pre", "initial", "actuel")] <- "avant"
  result[cleaned %in% c("apres", "ap", "after", "post", "projet", "propose")] <- "apres"
  result
}

#' Lire et valider un fichier de scénarios avant/après
#'
#' Vérifie le fichier décrit dans [format_scenarios] et renvoie des messages
#' d'erreur précis (colonne manquante, valeur de scénario inconnue,
#' changement sans « avant » ou sans « après », identifiants de champs en
#' double...). Appelée automatiquement par [compare_scenarios()] ; utile
#' seule pour vérifier un fichier avant un long calcul.
#'
#' @param scenarios Chemin d'un fichier de polygones (GeoPackage,
#'   shapefile...) ou objet `sf`. Voir [format_scenarios].
#' @param change_column,scenario_column,field_column,change_type_column Noms
#'   des colonnes dans vos données.
#' @param layer Nom de la couche à lire si le fichier en contient plusieurs.
#' @param target_crs SCR projeté facultatif (voir [prepare_field()]).
#' @return Un data frame `sf` projeté en mètres, avec les colonnes
#'   normalisées `change_id`, `scenario` (`"avant"` ou `"apres"`),
#'   `field_id` et `change_type`.
#' @seealso [format_scenarios] pour le format des données.
#' @examples
#' scenarios <- read_scenarios(example_scenarios())
#' table(scenarios$change_id, scenarios$scenario)
#' @export
read_scenarios <- function(scenarios,
                           change_column = "changement",
                           scenario_column = "scenario",
                           field_column = "champ",
                           change_type_column = "nature",
                           layer = NULL,
                           target_crs = NULL) {
  if (is.character(scenarios)) {
    if (!file.exists(scenarios)) stop("Fichier introuvable : ", scenarios)
    scenarios <- if (is.null(layer)) sf::st_read(scenarios, quiet = TRUE) else
      sf::st_read(scenarios, layer = layer, quiet = TRUE)
  }
  if (!inherits(scenarios, "sf")) stop("Les sc\u00e9narios doivent \u00eatre un fichier de polygones ou un objet sf.")
  available_columns <- setdiff(names(scenarios), attr(scenarios, "sf_column"))
  missing_columns <- setdiff(c(change_column, scenario_column), available_columns)
  if (length(missing_columns) > 0) {
    stop("Colonne(s) obligatoire(s) absente(s) : ", paste(missing_columns, collapse = ", "),
         ".\nColonnes trouv\u00e9es : ", paste(available_columns, collapse = ", "),
         ".\nVoir ?format_scenarios (ou utilisez les arguments change_column et scenario_column).")
  }
  if (nrow(scenarios) == 0) stop("Le fichier de sc\u00e9narios ne contient aucune entit\u00e9.")

  geometry_types <- unique(as.character(sf::st_geometry_type(scenarios)))
  accepted_types <- c("POLYGON", "MULTIPOLYGON", "GEOMETRY", "GEOMETRYCOLLECTION", curve_geometry_types)
  if (!all(geometry_types %in% accepted_types)) {
    stop("Les sc\u00e9narios doivent contenir des polygones (types trouv\u00e9s : ",
         paste(geometry_types, collapse = ", "), ").")
  }

  # G\u00e9om\u00e9tries : courbes converties, projection en m\u00e8tres, r\u00e9paration, et retrait
  # des entit\u00e9s sans surface (polygones aplatis qui deviennent des lignes une fois r\u00e9par\u00e9s)
  scenarios <- linearize_curves(scenarios)
  scenario_geometry <- sf::st_geometry(scenarios)
  if (is.na(sf::st_crs(scenario_geometry))) {
    warning("Les sc\u00e9narios n'ont pas de SCR ; les coordonn\u00e9es sont consid\u00e9r\u00e9es en m\u00e8tres.")
  } else if (!is.null(target_crs)) {
    scenario_geometry <- sf::st_transform(scenario_geometry, target_crs)
  } else if (isTRUE(sf::st_is_longlat(scenario_geometry))) {
    scenario_geometry <- sf::st_transform(scenario_geometry, utm_epsg_for(scenario_geometry))
  }
  scenario_geometry <- sf::st_make_valid(scenario_geometry)
  polygonal_parts <- lapply(seq_along(scenario_geometry), function(feature_index) {
    one_geometry <- scenario_geometry[feature_index]
    one_type <- as.character(sf::st_geometry_type(one_geometry))
    if (one_type %in% c("POLYGON", "MULTIPOLYGON")) return(sf::st_cast(one_geometry, "MULTIPOLYGON")[[1]])
    if (one_type == "GEOMETRYCOLLECTION") {
      polygon_parts <- extract_polygons(one_geometry)
      if (length(polygon_parts) > 0 && !all(sf::st_is_empty(polygon_parts))) {
        return(sf::st_cast(sf::st_union(polygon_parts), "MULTIPOLYGON")[[1]])
      }
    }
    sf::st_multipolygon()
  })
  scenario_geometry <- sf::st_sfc(polygonal_parts, crs = sf::st_crs(scenario_geometry))
  has_no_area <- sf::st_is_empty(scenario_geometry) | as.numeric(sf::st_area(scenario_geometry)) < 1
  if (any(has_no_area)) {
    raw_field <- if (field_column %in% available_columns) as.character(scenarios[[field_column]]) else
      rep("", nrow(scenarios))
    dropped_labels <- paste0(scenarios[[change_column]], " / ", scenarios[[scenario_column]], " / ",
                             raw_field, " (ligne ", seq_len(nrow(scenarios)), ")")[has_no_area]
    warning(sum(has_no_area), " entit\u00e9(s) sans surface ignor\u00e9e(s) (polygone aplati, ",
            "r\u00e9duit \u00e0 une ligne ou \u00e0 un point, ou vide) : ",
            paste(utils::head(dropped_labels, 20), collapse = "; "),
            if (length(dropped_labels) > 20) paste0("; ... et ", length(dropped_labels) - 20, " autre(s)") else "",
            call. = FALSE)
    scenarios <- scenarios[!has_no_area, ]
    scenario_geometry <- scenario_geometry[!has_no_area]
    if (nrow(scenarios) == 0) stop("Aucune entit\u00e9 n'a de surface.")
  }

  change_id <- trimws(as.character(scenarios[[change_column]]))
  empty_change <- is.na(change_id) | change_id == ""
  if (any(empty_change)) {
    stop("La colonne '", change_column, "' est vide aux lignes : ",
         paste(which(empty_change), collapse = ", "), ".")
  }

  scenario_value <- normalise_scenario_value(scenarios[[scenario_column]])
  unknown_scenario <- is.na(scenario_value)
  if (any(unknown_scenario)) {
    stop("Valeur(s) inconnue(s) dans la colonne '", scenario_column, "' : ",
         paste(unique(as.character(scenarios[[scenario_column]][unknown_scenario])), collapse = ", "),
         " (lignes ", paste(which(unknown_scenario), collapse = ", "),
         "). Utilisez \"avant\" ou \"apres\".")
  }

  field_id <- if (field_column %in% available_columns) trimws(as.character(scenarios[[field_column]])) else
    rep(NA_character_, nrow(scenarios))
  missing_field <- is.na(field_id) | field_id == ""
  if (any(missing_field)) {
    group_key <- paste(change_id, scenario_value)
    running_number <- stats::ave(seq_along(group_key), group_key, FUN = seq_along)
    field_id[missing_field] <- as.character(running_number[missing_field])
  }
  duplicated_field <- duplicated(paste(change_id, scenario_value, field_id))
  if (any(duplicated_field)) {
    stop("Identifiant(s) de champ en double dans un m\u00eame changement et sc\u00e9nario : ",
         paste(unique(paste0(change_id, " / ", scenario_value, " / ", field_id)[duplicated_field]), collapse = "; "),
         ".")
  }

  raw_change_type <- if (change_type_column %in% available_columns)
    trimws(as.character(scenarios[[change_type_column]])) else rep(NA_character_, nrow(scenarios))
  change_type <- rep(NA_character_, nrow(scenarios))
  conflicting_changes <- character(0)
  for (one_change in unique(change_id)) {
    change_rows <- which(change_id == one_change)
    declared_types <- unique(raw_change_type[change_rows])
    declared_types <- declared_types[!is.na(declared_types) & declared_types != ""]
    if (length(declared_types) > 1) {
      conflicting_changes <- c(conflicting_changes,
                               paste0(one_change, " (", paste(declared_types, collapse = " / "), ")"))
    }
    change_type[change_rows] <- if (length(declared_types) == 0) "non pr\u00e9cis\u00e9e" else declared_types[1]
  }
  if (length(conflicting_changes) > 0) {
    stop("Plusieurs natures diff\u00e9rentes pour un m\u00eame changement : ",
         paste(conflicting_changes, collapse = "; "), ". Une seule nature par changement.")
  }

  incomplete_changes <- vapply(unique(change_id), function(one_change) {
    present <- unique(scenario_value[change_id == one_change])
    if (all(c("avant", "apres") %in% present)) NA_character_ else
      paste0(one_change, " (manque : ", paste(setdiff(c("avant", "apres"), present), collapse = ", "), ")")
  }, character(1))
  incomplete_changes <- incomplete_changes[!is.na(incomplete_changes)]
  if (length(incomplete_changes) > 0) {
    stop("Chaque changement doit avoir au moins un champ \"avant\" et un champ \"apres\". ",
         "Incomplet(s) : ", paste(incomplete_changes, collapse = "; "), ".")
  }

  validated <- sf::st_sf(change_id = change_id, scenario = scenario_value,
                         field_id = field_id, change_type = change_type,
                         geometry = scenario_geometry)
  validated <- validated[order(match(validated$change_id, unique(change_id)),
                               match(validated$scenario, c("avant", "apres")), validated$field_id), ]
  rownames(validated) <- NULL
  validated
}
