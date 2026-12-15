# Comparaison de scénarios avant/après ----

#' Comparer des dizaines de champs avant et après un aménagement
#'
#' Planifie la couverture de chaque champ des scénarios « avant » et
#' « après » avec la même machine et les mêmes réglages, puis calcule pour
#' chaque changement les gains ou les pertes : temps, distance parcourue,
#' nombre de virages, surface cultivée et, si un coût horaire est fourni,
#' coût en dollars. Les gains sont aussi exprimés par année.
#'
#' **Convention de signe** : un gain positif est toujours favorable. Un
#' gain de temps positif veut dire que le scénario après prend moins de
#' temps ; un gain de surface positif veut dire que la surface cultivée
#' augmente.
#'
#' Chaque champ est planifié séparément ; les déplacements d'un champ à
#' l'autre ne sont pas tracés. Pour en tenir compte (p. ex. le gain d'un
#' jumelage, qui évite de sortir d'un champ pour entrer dans l'autre),
#' utilisez `field_entry_time_min` : un temps fixe ajouté pour chaque champ
#' (déplacement, entrée, mise en route).
#'
#' **Champs étroits ou petits.** Avec une large rampe et deux tours de
#' tournière, un champ étroit n'a plus d'espace intérieur. Par défaut
#' (`adapt_headland = TRUE`), le nombre de tours de tournière est alors réduit
#' un à un, jusqu'à zéro, comme le ferait l'opérateur ; le nombre utilisé est
#' noté pour chaque champ. Un champ où aucun passage ne tient, même sans
#' tournière, est traité selon `unworkable_fields` : compté comme **non
#' cultivé** (surface cultivée nulle, aucun temps de travail ; par défaut) ou
#' exclu avec son changement.
#'
#' Le calcul prend quelques secondes par champ : comptez quelques minutes
#' pour quelques dizaines de champs. Un champ qui ne peut pas être planifié
#' (trop petit pour la tournière, par exemple) n'arrête pas le calcul : son
#' changement est marqué en erreur et exclu des totaux.
#'
#' @param scenarios Fichier ou objet `sf` au format décrit dans
#'   [format_scenarios].
#' @param robot Machine, résultat de [make_robot()] ; la même pour tous les
#'   champs.
#' @param operations_per_year Nombre de passages de cette machine dans le
#'   champ par année (p. ex. 4 pour quatre pulvérisations). Multiplie les
#'   gains de temps, de distance, de virages et de coût.
#' @param machine_cost_per_hour Coût horaire de la machine, opérateur et
#'   tracteur compris ($/h). `NULL` pour ne pas calculer de coût.
#' @param field_entry_time_min Temps fixe par champ et par opération (min)
#'   pour se rendre au champ, y entrer et se mettre en route. 0 par défaut.
#' @param adapt_headland Réduire le nombre de tours de tournière d'un champ
#'   trop étroit pour en garder un espace intérieur ?
#' @param unworkable_fields Que faire d'un champ où aucun passage ne tient,
#'   même sans tournière : `"not_farmed"` (le compter comme non cultivé :
#'   surface cultivée, temps et distance nuls) ou `"exclude"` (le marquer en
#'   erreur et exclure son changement des totaux).
#' @param n_headland_passes,route_pattern,turn_type,drive_headland_passes,objective
#'   Réglages de planification, identiques pour tous les champs (voir
#'   [plan_field_coverage()]).
#' @param angle_step_deg Résolution de l'optimisation de l'angle (degrés).
#'   2 par défaut pour accélérer le calcul ; 1 pour la précision maximale.
#' @param change_column,scenario_column,field_column,change_type_column Noms
#'   des colonnes dans vos données (voir [read_scenarios()]).
#' @param layer Couche à lire si le fichier en contient plusieurs.
#' @param target_crs SCR projeté facultatif.
#' @param n_cores Nombre de cœurs du processeur à utiliser. Les changements
#'   sont alors calculés en parallèle, ce qui divise presque le temps de
#'   calcul par le nombre de cœurs. `parallel::detectCores() - 1` laisse un
#'   cœur libre pour le reste de l'ordinateur. Fonctionne sous Windows sans
#'   droits d'administrateur ; nécessite la version package (pas le fichier
#'   chargé avec `source()`). La progression ne s'affiche pas en parallèle.
#' @param verbose Afficher la progression ?
#' @return Un objet de classe `f2c_comparison`, une liste avec :
#'   * `changes` : une ligne par changement (valeurs avant, après et gains) ;
#'   * `by_change_type` : bilan par nature de changement ;
#'   * `totals` : bilan global ;
#'   * `fields` : une ligne par champ et par scénario, avec la surface
#'     cultivée, le nombre de tours de tournière utilisés et une note
#'     (tournière réduite, champ non cultivé) ;
#'   * `plans` : les plans de couverture, par changement et par scénario ;
#'   * `scenarios` : les géométries lues ;
#'   * `settings` et `robot`.
#' @seealso [format_scenarios] pour préparer les données,
#'   [write_comparison_report()] pour le rapport,
#'   [plot_change_comparison()] et [plot_change_gains()] pour les
#'   graphiques.
#' @examples
#' \donttest{
#' pulverisateur <- make_robot(operating_width = 12, min_turning_radius = 6)
#'
#' # Avec votre fichier : compare_scenarios("C:/.../scenarios.gpkg", pulverisateur, ...)
#' comparaison <- compare_scenarios(example_scenarios(), pulverisateur,
#'                                  operations_per_year = 4,
#'                                  machine_cost_per_hour = 150,
#'                                  field_entry_time_min = 5,
#'                                  angle_step_deg = 5)
#' comparaison
#' comparaison$by_change_type
#' comparaison$changes[, c("change_id", "change_type", "time_gain_h_per_year",
#'                         "area_gain_ha", "cost_gain_per_year")]
#' }
#' @export
compare_scenarios <- function(scenarios, robot,
                              operations_per_year = 1,
                              machine_cost_per_hour = NULL,
                              field_entry_time_min = 0,
                              adapt_headland = TRUE,
                              unworkable_fields = c("not_farmed", "exclude"),
                              n_headland_passes = 2,
                              route_pattern = c("boustrophedon", "snake", "spiral"),
                              turn_type = c("dubins", "reeds_shepp"),
                              drive_headland_passes = c("after", "before", "none"),
                              objective = "n_swaths",
                              angle_step_deg = 2,
                              change_column = "changement",
                              scenario_column = "scenario",
                              field_column = "champ",
                              change_type_column = "nature",
                              layer = NULL,
                              target_crs = NULL,
                              n_cores = 1,
                              verbose = TRUE) {
  route_pattern <- match.arg(route_pattern)
  turn_type <- match.arg(turn_type)
  drive_headland_passes <- match.arg(drive_headland_passes)
  unworkable_fields <- match.arg(unworkable_fields)
  # évaluer les arguments ici : en parallèle, une expression non évaluée comme
  # make_robot(24, 8) ne pourrait pas l'être sur les autres cœurs
  invisible(list(robot, operations_per_year, machine_cost_per_hour, field_entry_time_min,
                 adapt_headland, n_headland_passes, objective, angle_step_deg, n_cores, verbose))
  scenario_fields <- read_scenarios(scenarios, change_column, scenario_column, field_column,
                                    change_type_column, layer, target_crs)
  change_ids <- unique(scenario_fields$change_id)
  fields_per_change <- table(scenario_fields$change_id)
  if (max(fields_per_change) > 20) {
    largest_change <- names(fields_per_change)[which.max(fields_per_change)]
    message("Attention : le changement \u00ab ", largest_change, " \u00bb regroupe ", max(fields_per_change),
            " champs. La colonne '", change_column, "' doit identifier chaque am\u00e9nagement ",
            "(p. ex. le num\u00e9ro de la parcelle), pas sa nature : un seul champ en erreur exclut tout ",
            "le changement des totaux. Voir ?format_scenarios.")
  }

  # planification de tous les champs d'un changement (appelée en série ou en parallèle)
  plan_change <- function(change_index) {
    one_change <- change_ids[change_index]
    change_fields <- scenario_fields[scenario_fields$change_id == one_change, ]
    if (verbose && n_cores == 1) {
      message(sprintf("Changement %d/%d : %s (%s, %d champ(s))", change_index, length(change_ids),
                      one_change, change_fields$change_type[1], nrow(change_fields)))
    }
    change_plans <- list(avant = list(), apres = list())
    change_rows <- list()
    for (field_index in seq_len(nrow(change_fields))) {
      field_row <- change_fields[field_index, ]
      headland_options <- if (adapt_headland) seq(n_headland_passes, 0) else n_headland_passes
      field_plan <- NULL
      planning_error <- NULL
      for (headland_passes in headland_options) {
        attempt <- tryCatch(
          plan_field_coverage(sf::st_geometry(field_row), robot,
                              n_headland_passes = headland_passes,
                              objective = objective, angle_step_deg = angle_step_deg,
                              route_pattern = route_pattern, turn_type = turn_type,
                              drive_headland_passes = drive_headland_passes),
          error = function(attempt_error) attempt_error)
        if (!inherits(attempt, "error")) {
          field_plan <- attempt
          headland_passes_used <- headland_passes
          break
        }
        planning_error <- attempt
        if (!inherits(attempt, "f2c_too_small")) break   # autre erreur : inutile de réessayer
      }
      field_area_ha <- as.numeric(sf::st_area(field_row)) / 1e4
      if (is.null(field_plan)) {
        is_too_small <- inherits(planning_error, "f2c_too_small")
        if (is_too_small && unworkable_fields == "not_farmed") {
          if (verbose && n_cores == 1) message("  champ ", field_row$field_id, " (", field_row$scenario,
                               ") : trop petit pour la machine, compt\u00e9 comme non cultiv\u00e9")
          change_rows[[length(change_rows) + 1]] <- data.frame(
            change_id = one_change, change_type = field_row$change_type, scenario = field_row$scenario,
            field_id = field_row$field_id, area_ha = field_area_ha, farmed_area_ha = 0,
            headland_passes_used = NA_integer_, total_length_m = 0, time_min = 0,
            n_turns = 0L, n_swaths = 0L, swath_angle_deg = NA_real_, coverage_pct = NA_real_,
            status = "ok", note = "non cultiv\u00e9 : trop petit ou trop \u00e9troit pour la machine")
          next
        }
        if (verbose && n_cores == 1) message("  erreur pour le champ ", field_row$field_id, " : ", conditionMessage(planning_error))
        change_rows[[length(change_rows) + 1]] <- data.frame(
          change_id = one_change, change_type = field_row$change_type, scenario = field_row$scenario,
          field_id = field_row$field_id, area_ha = field_area_ha, farmed_area_ha = NA_real_,
          headland_passes_used = NA_integer_, total_length_m = NA_real_,
          time_min = NA_real_, n_turns = NA_integer_, n_swaths = NA_integer_,
          swath_angle_deg = NA_real_, coverage_pct = NA_real_,
          status = paste("erreur :", conditionMessage(planning_error)), note = "")
        next
      }
      change_plans[[field_row$scenario]][[field_row$field_id]] <- field_plan
      field_metrics <- field_plan$metrics
      change_rows[[length(change_rows) + 1]] <- data.frame(
        change_id = one_change, change_type = field_row$change_type, scenario = field_row$scenario,
        field_id = field_row$field_id, area_ha = field_metrics$field_area_ha,
        farmed_area_ha = field_metrics$field_area_ha, headland_passes_used = headland_passes_used,
        total_length_m = field_metrics$total_length_m,
        time_min = field_metrics$estimated_time_min + field_entry_time_min,
        n_turns = field_metrics$n_turns, n_swaths = field_metrics$n_swaths,
        swath_angle_deg = field_plan$swath_angle_deg, coverage_pct = field_metrics$coverage_pct,
        status = "ok",
        note = if (headland_passes_used < n_headland_passes)
          paste0("tourni\u00e8re r\u00e9duite \u00e0 ", headland_passes_used, " tour(s)") else "")
    }
    list(plans = change_plans, rows = change_rows)
  }

  # la version en un seul fichier (source()) ne peut pas être envoyée aux autres cœurs
  if (n_cores > 1 && !identical(environmentName(topenv(environment(plan_field_coverage))), "fields2coverR")) {
    warning("n_cores > 1 n\u00e9cessite la version package de fields2coverR ; calcul sur 1 c\u0153ur.")
    n_cores <- 1
  }
  if (n_cores > 1) {
    if (verbose) {
      message("Calcul parall\u00e8le : ", length(change_ids), " changement(s) sur ", n_cores,
              " c\u0153urs. La progression ne s'affiche pas ; d\u00e9but : ", format(Sys.time(), "%H:%M"), ".")
    }
    worker_cluster <- parallel::makeCluster(n_cores)
    on.exit(parallel::stopCluster(worker_cluster), add = TRUE)
    # chaque cœur est une session R neuve : mêmes bibliothèques, et sf chargé avant tout
    parallel::clusterCall(worker_cluster, function(library_paths) {
      .libPaths(library_paths)
      loadNamespace("sf")
      loadNamespace("fields2coverR")
      invisible(NULL)
    }, .libPaths())
    change_results <- parallel::parLapplyLB(worker_cluster, seq_along(change_ids), plan_change)
    if (verbose) message("Termin\u00e9 \u00e0 ", format(Sys.time(), "%H:%M"), ".")
  } else {
    change_results <- lapply(seq_along(change_ids), plan_change)
  }
  plans <- stats::setNames(lapply(change_results, function(change_result) change_result$plans), change_ids)
  field_rows <- unlist(lapply(change_results, function(change_result) change_result$rows), recursive = FALSE)
  error_fields <- vapply(field_rows, function(field_row) grepl("^erreur", field_row$status), logical(1))
  if (verbose && n_cores > 1 && any(error_fields)) {
    message(sum(error_fields), " champ(s) en erreur : voir comparaison$fields$status.")
  }
  fields <- do.call(rbind, field_rows)
  changes <- summarise_changes(fields, operations_per_year, machine_cost_per_hour)

  structure(list(
    changes = changes,
    by_change_type = summarise_change_types(changes),
    totals = summarise_totals(changes, fields),
    fields = fields,
    plans = plans,
    scenarios = scenario_fields,
    robot = robot,
    settings = list(operations_per_year = operations_per_year,
                    machine_cost_per_hour = machine_cost_per_hour,
                    field_entry_time_min = field_entry_time_min,
                    adapt_headland = adapt_headland, unworkable_fields = unworkable_fields,
                    n_headland_passes = n_headland_passes, route_pattern = route_pattern,
                    turn_type = turn_type, drive_headland_passes = drive_headland_passes,
                    objective = objective, angle_step_deg = angle_step_deg)
  ), class = "f2c_comparison")
}

# Agrégation ----

summarise_changes <- function(fields, operations_per_year, machine_cost_per_hour) {
  change_rows <- lapply(unique(fields$change_id), function(one_change) {
    change_fields <- fields[fields$change_id == one_change, ]
    before <- change_fields[change_fields$scenario == "avant", ]
    after <- change_fields[change_fields$scenario == "apres", ]
    all_ok <- all(change_fields$status == "ok")
    sum_or_na <- function(values) if (all_ok) sum(values) else NA_real_
    data.frame(
      change_id = one_change,
      change_type = change_fields$change_type[1],
      n_fields_before = nrow(before), n_fields_after = nrow(after),
      area_before_ha = sum(before$farmed_area_ha), area_after_ha = sum(after$farmed_area_ha),
      n_not_farmed_before = sum(before$status == "ok" & before$farmed_area_ha == 0, na.rm = TRUE),
      n_not_farmed_after = sum(after$status == "ok" & after$farmed_area_ha == 0, na.rm = TRUE),
      time_before_min = sum_or_na(before$time_min), time_after_min = sum_or_na(after$time_min),
      distance_before_km = sum_or_na(before$total_length_m) / 1000,
      distance_after_km = sum_or_na(after$total_length_m) / 1000,
      turns_before = sum_or_na(before$n_turns), turns_after = sum_or_na(after$n_turns),
      status = if (all_ok) "ok" else paste(unique(change_fields$status[change_fields$status != "ok"]), collapse = " ; ")
    )
  })
  changes <- do.call(rbind, change_rows)
  changes$area_gain_ha <- changes$area_after_ha - changes$area_before_ha
  changes$time_per_ha_before_min <- changes$time_before_min / changes$area_before_ha
  changes$time_per_ha_after_min <- changes$time_after_min / changes$area_after_ha
  changes$time_gain_min <- changes$time_before_min - changes$time_after_min
  changes$time_gain_h_per_year <- changes$time_gain_min * operations_per_year / 60
  changes$distance_gain_km_per_year <- (changes$distance_before_km - changes$distance_after_km) * operations_per_year
  changes$turns_gain_per_year <- (changes$turns_before - changes$turns_after) * operations_per_year
  changes$cost_gain_per_year <- if (is.null(machine_cost_per_hour)) NA_real_ else
    changes$time_gain_h_per_year * machine_cost_per_hour

  # Productivité (minutes par hectare). La variation du temps total se décompose en
  #   effet de surface : moins (ou plus) d'hectares à travailler, au rythme d'avant ;
  #   effet de productivité : chaque hectare restant demande plus (ou moins) de temps.
  # temps avant - temps après = effet de surface - perte de productivité
  has_both_areas <- changes$area_before_ha > 0 & changes$area_after_ha > 0
  changes$time_per_ha_after_min[changes$area_after_ha <= 0] <- NA_real_
  changes$productivity_loss_min_per_ha <- ifelse(
    has_both_areas, changes$time_per_ha_after_min - changes$time_per_ha_before_min, NA_real_)
  changes$productivity_loss_pct <- 100 * changes$productivity_loss_min_per_ha / changes$time_per_ha_before_min
  changes$productivity_loss_h_per_year <- changes$productivity_loss_min_per_ha * changes$area_after_ha *
    operations_per_year / 60
  changes$productivity_loss_cost_per_year <- if (is.null(machine_cost_per_hour)) NA_real_ else
    changes$productivity_loss_h_per_year * machine_cost_per_hour
  changes$area_effect_h_per_year <- changes$time_per_ha_before_min *
    (changes$area_before_ha - changes$area_after_ha) * operations_per_year / 60
  changes
}

sum_or_missing <- function(values) if (all(is.na(values))) NA_real_ else sum(values, na.rm = TRUE)

summarise_change_types <- function(changes) {
  valid_changes <- changes[changes$status == "ok", ]
  change_types <- unique(changes$change_type)
  type_rows <- lapply(change_types, function(one_type) {
    type_changes <- valid_changes[valid_changes$change_type == one_type, ]
    data.frame(
      change_type = one_type,
      n_changes = sum(changes$change_type == one_type),
      n_changes_ok = nrow(type_changes),
      area_gain_ha = sum(type_changes$area_gain_ha),
      time_gain_h_per_year = sum(type_changes$time_gain_h_per_year),
      distance_gain_km_per_year = sum(type_changes$distance_gain_km_per_year),
      turns_gain_per_year = sum(type_changes$turns_gain_per_year),
      cost_gain_per_year = if (all(is.na(type_changes$cost_gain_per_year))) NA_real_ else
        sum(type_changes$cost_gain_per_year),
      mean_time_gain_h_per_year = if (nrow(type_changes) > 0) mean(type_changes$time_gain_h_per_year) else NA_real_,
      time_per_ha_before_min = sum(type_changes$time_before_min) / sum(type_changes$area_before_ha),
      time_per_ha_after_min = sum(type_changes$time_after_min) / sum(type_changes$area_after_ha),
      productivity_loss_h_per_year = sum_or_missing(type_changes$productivity_loss_h_per_year),
      productivity_loss_cost_per_year = sum_or_missing(type_changes$productivity_loss_cost_per_year),
      area_effect_h_per_year = sum_or_missing(type_changes$area_effect_h_per_year),
      n_changes_productivity_worse = sum(type_changes$productivity_loss_min_per_ha > 1e-9, na.rm = TRUE),
      n_changes_productivity_better = sum(type_changes$productivity_loss_min_per_ha < -1e-9, na.rm = TRUE)
    )
  })
  by_type <- do.call(rbind, type_rows)
  by_type$productivity_loss_pct <- 100 * (by_type$time_per_ha_after_min - by_type$time_per_ha_before_min) /
    by_type$time_per_ha_before_min
  # les natures les plus défavorables à la productivité en premier
  by_type[order(-by_type$productivity_loss_h_per_year, na.last = TRUE), ]
}

summarise_totals <- function(changes, fields) {
  valid_changes <- changes[changes$status == "ok", ]
  data.frame(
    n_changes = nrow(changes),
    n_changes_ok = nrow(valid_changes),
    n_fields_before = sum(fields$scenario == "avant"),
    n_fields_after = sum(fields$scenario == "apres"),
    area_before_ha = sum(valid_changes$area_before_ha),
    area_after_ha = sum(valid_changes$area_after_ha),
    area_gain_ha = sum(valid_changes$area_gain_ha),
    time_gain_h_per_year = sum(valid_changes$time_gain_h_per_year),
    distance_gain_km_per_year = sum(valid_changes$distance_gain_km_per_year),
    turns_gain_per_year = sum(valid_changes$turns_gain_per_year),
    cost_gain_per_year = if (all(is.na(valid_changes$cost_gain_per_year))) NA_real_ else
      sum(valid_changes$cost_gain_per_year),
    n_fields_not_farmed = sum(fields$status == "ok" & fields$farmed_area_ha == 0, na.rm = TRUE),
    n_fields_reduced_headland = sum(grepl("^tourni", fields$note)),
    n_changes_with_gain = sum(valid_changes$time_gain_min > 0),
    n_changes_with_loss = sum(valid_changes$time_gain_min < 0),
    time_per_ha_before_min = sum(valid_changes$time_before_min) / sum(valid_changes$area_before_ha),
    time_per_ha_after_min = sum(valid_changes$time_after_min) / sum(valid_changes$area_after_ha),
    productivity_loss_h_per_year = sum_or_missing(valid_changes$productivity_loss_h_per_year),
    productivity_loss_cost_per_year = sum_or_missing(valid_changes$productivity_loss_cost_per_year),
    area_effect_h_per_year = sum_or_missing(valid_changes$area_effect_h_per_year),
    n_changes_productivity_worse = sum(valid_changes$productivity_loss_min_per_ha > 1e-9, na.rm = TRUE),
    n_changes_productivity_better = sum(valid_changes$productivity_loss_min_per_ha < -1e-9, na.rm = TRUE)
  )
}

# « gain de 3,2 h/an » ou « perte de 3,2 h/an » selon le signe (valeur positive = favorable)
gain_loss_phrase <- function(value, unit, digits = 1, gain_word = "gain", loss_word = "perte") {
  ifelse(is.na(value), "\u2014",
         paste0(ifelse(value >= 0, gain_word, loss_word), " de ", format_fr(abs(value), digits), " ", unit))
}

format_signed_fr <- function(value, digits = 0) {
  ifelse(is.na(value), "\u2014",
         paste0(ifelse(value > 0, "+", ""), format_fr(value, digits)))
}

#' @export
print.f2c_comparison <- function(x, ...) {
  totals <- x$totals
  settings <- x$settings
  cat("<f2c_comparison>  ", totals$n_changes, " changement(s), ", totals$n_fields_before,
      " champ(s) avant, ", totals$n_fields_after, " champ(s) apr\u00e8s\n", sep = "")
  cat("  op\u00e9rations par an     : ", settings$operations_per_year, "\n", sep = "")
  productivity_change_pct <- 100 * (totals$time_per_ha_after_min - totals$time_per_ha_before_min) /
    totals$time_per_ha_before_min
  cat("  productivit\u00e9          : ", format_fr(totals$time_per_ha_before_min, 1), " \u2192 ",
      format_fr(totals$time_per_ha_after_min, 1), " min/ha (", format_signed_fr(productivity_change_pct, 1),
      " %), ", gain_loss_phrase(-totals$productivity_loss_h_per_year, "h/an"), "\n", sep = "")
  if (!is.na(totals$productivity_loss_cost_per_year)) {
    cat("  co\u00fbt de productivit\u00e9  : ",
        gain_loss_phrase(-totals$productivity_loss_cost_per_year, "$/an", 0, "\u00e9conomie", "surco\u00fbt"),
        "\n", sep = "")
  }
  cat("  surface cultiv\u00e9e      : ", gain_loss_phrase(totals$area_gain_ha, "ha", 2), "\n", sep = "")
  cat("  temps total            : ", gain_loss_phrase(totals$time_gain_h_per_year, "h/an", 1,
                                                       "baisse", "hausse"),
      " (dont surface : ", gain_loss_phrase(totals$area_effect_h_per_year, "h/an", 1, "baisse", "hausse"), ")\n",
      sep = "")
  cat("  changements o\u00f9 la productivit\u00e9 baisse / s'am\u00e9liore : ",
      totals$n_changes_productivity_worse, " / ", totals$n_changes_productivity_better, "\n", sep = "")
  if (totals$n_fields_reduced_headland > 0) {
    cat("  tourni\u00e8re r\u00e9duite     : ", totals$n_fields_reduced_headland, " champ(s) trop \u00e9troit(s)\n", sep = "")
  }
  if (totals$n_fields_not_farmed > 0) {
    cat("  non cultiv\u00e9s          : ", totals$n_fields_not_farmed,
        " champ(s) trop petit(s) pour la machine (voir x$fields$note)\n", sep = "")
  }
  if (totals$n_changes_ok < totals$n_changes) {
    cat("  ATTENTION : ", totals$n_changes - totals$n_changes_ok,
        " changement(s) en erreur, exclu(s) des totaux (voir x$changes$status)\n", sep = "")
  }
  cat("\n  Par nature de changement (productivit\u00e9) :\n")
  by_type <- x$by_change_type
  for (type_index in seq_len(nrow(by_type))) {
    cat("    ", format(by_type$change_type[type_index], width = 28), " ",
        format(paste0(format_signed_fr(by_type$productivity_loss_pct[type_index], 1), " % min/ha"),
               width = 16, justify = "right"), "  ",
        gain_loss_phrase(-by_type$productivity_loss_h_per_year[type_index], "h/an"),
        "  (", by_type$n_changes[type_index], " changement(s))\n", sep = "")
  }
  invisible(x)
}

#' @export
summary.f2c_comparison <- function(object, ...) object$changes
