test_that("Les courbes de Dubins et de Reeds-Shepp atteignent la position visée", {
  set.seed(42)
  for (trial in 1:200) {
    start_pose <- c(runif(2, -20, 20), runif(1, -pi, pi))
    goal_pose <- c(runif(2, -20, 20), runif(1, -pi, pi))
    radius <- runif(1, 2, 10)
    for (curve in list(dubins_shortest(start_pose, goal_pose, radius),
                       reeds_shepp_shortest(start_pose, goal_pose, radius))) {
      sampled <- sample_curve(start_pose, curve, radius, step_m = 0.5)
      last_pose <- unlist(sampled[nrow(sampled), c("x", "y")])
      expect_lt(sqrt(sum((last_pose - goal_pose[1:2])^2)), 1e-6)
    }
    # Reeds-Shepp n'est jamais plus long que Dubins
    expect_lte(reeds_shepp_shortest(start_pose, goal_pose, radius)$total_unit_length,
               dubins_shortest(start_pose, goal_pose, radius)$total_unit_length + 1e-9)
  }
})

test_that("Un demi-tour d'exactement deux rayons est un demi-cercle", {
  curve <- dubins_shortest(c(0, 0, 0), c(0, 10, pi), 5)
  expect_equal(curve$total_unit_length * 5, pi * 5)
})

test_that("Les motifs d'ordre des passages sont des permutations", {
  for (pattern in c("boustrophedon", "snake", "spiral")) {
    for (n_swaths in 1:15) {
      expect_setequal(swath_visit_order(n_swaths, pattern, spiral_size = 4), seq_len(n_swaths))
    }
  }
  expect_equal(swath_visit_order(6, "snake"), c(1, 3, 5, 6, 4, 2))
  expect_equal(swath_visit_order(6, "spiral", spiral_size = 6), c(1, 6, 2, 5, 3, 4))
})

test_that("La décomposition donne un passage par ligne et par cellule et conserve la surface", {
  field <- prepare_field(example_field())
  inner_field <- generate_headland(field, 24)
  for (swath_angle in c(0, 37, 90, 145)) {
    cells <- decompose_field(inner_field, swath_angle)
    expect_equal(sum(cells$area_ha), as.numeric(sf::st_area(inner_field)) / 1e4, tolerance = 1e-6)
    swaths <- do.call(rbind, lapply(seq_len(nrow(cells)), function(cell_index) {
      generate_swaths(cells[cell_index, ], swath_angle, 12, cell_id = cells$cell_id[cell_index])
    }))
    expect_equal(max(table(paste(swaths$cell_id, swaths$line_index))), 1)
  }
})

test_that("Les exportations sont en français", {
  plan <- plan_field_coverage(example_field(), make_robot(12, 6), angle_step_deg = 10)
  gpkg_path <- tempfile(fileext = ".gpkg")
  csv_path <- tempfile(fileext = ".csv")
  write_coverage_plan(plan, gpkg_path, csv_path)
  expect_true(all(c("champ", "passages", "trajet_lignes") %in% sf::st_layers(gpkg_path)$name))
  expect_true("type_segment" %in% names(utils::read.csv(csv_path)))
  expect_output(print(plan), "passages")
})

test_that("La chaîne complète couvre le champ d'exemple", {
  plan <- plan_field_coverage(example_field(), make_robot(12, 6),
                              n_headland_passes = 2, angle_step_deg = 5)
  expect_s3_class(plan, "f2c_plan")
  expect_gt(plan$metrics$coverage_pct, 95)
  expect_equal(nrow(plan$route), plan$metrics$n_swaths)
  expect_equal(plan$metrics$path_points_outside_field_pct, 0)
  lines <- path_to_sf(plan$path)
  expect_true(all(sf::st_is_valid(lines)))
})

test_that("Les champs en lon/lat sont projetés en UTM", {
  field_lonlat <- sf::st_transform(example_field(), 4326)
  expect_equal(sf::st_crs(prepare_field(field_lonlat))$epsg, 32618L)
})

test_that("Le rapport HTML est autonome et en français", {
  plan <- plan_field_coverage(example_field(), make_robot(12, 6), angle_step_deg = 10)
  report_path <- tempfile(fileext = ".html")
  write_coverage_report(plan, report_path, field_name = "Champ test", author = "Test")
  report_text <- paste(readLines(report_path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  expect_match(report_text, "Plan de couverture - Champ test", fixed = TRUE)
  expect_match(report_text, "Résultats", fixed = TRUE)
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    expect_match(report_text, "data:image/png;base64,", fixed = TRUE)
  }
})

test_that("read_scenarios valide le format et donne des messages clairs", {
  scenarios <- example_scenarios()
  validated <- read_scenarios(scenarios)
  expect_setequal(unique(validated$scenario), c("avant", "apres"))
  expect_equal(validated$change_type[validated$change_id == "A"][3], "jumelage de champs")

  wrong_value <- scenarios; wrong_value$scenario[2] <- "plus tard"
  expect_error(read_scenarios(wrong_value), "plus tard")
  missing_after <- scenarios[!(scenarios$changement == "C" & scenarios$scenario == "apres"), ]
  expect_error(read_scenarios(missing_after), "C \\(manque : apres\\)")
  two_types <- scenarios; two_types$nature[2] <- "autre chose"
  expect_error(read_scenarios(two_types), "Plusieurs natures")
  renamed <- scenarios; names(renamed)[1] <- "projet"
  expect_error(read_scenarios(renamed), "changement")
  expect_s3_class(read_scenarios(renamed, change_column = "projet"), "sf")
  accents <- scenarios; accents$scenario <- ifelse(accents$scenario == "apres", "Après", "AVANT")
  expect_equal(nrow(read_scenarios(accents)), nrow(scenarios))
})

test_that("compare_scenarios calcule les gains et le rapport est produit", {
  scenarios <- example_scenarios()
  comparison <- compare_scenarios(scenarios[scenarios$changement %in% c("A", "B"), ],
                                  make_robot(12, 6), operations_per_year = 3,
                                  machine_cost_per_hour = 100, field_entry_time_min = 5,
                                  angle_step_deg = 15, verbose = FALSE)
  expect_s3_class(comparison, "f2c_comparison")
  expect_equal(nrow(comparison$changes), 2)
  change_a <- comparison$changes[comparison$changes$change_id == "A", ]
  expect_equal(change_a$area_gain_ha, 0.256, tolerance = 1e-6)
  expect_equal(change_a$time_gain_h_per_year,
               (change_a$time_before_min - change_a$time_after_min) * 3 / 60)
  expect_equal(change_a$cost_gain_per_year, change_a$time_gain_h_per_year * 100)
  expect_equal(comparison$totals$area_gain_ha, sum(comparison$changes$area_gain_ha))

  report_path <- tempfile(fileext = ".html")
  csv_path <- tempfile(fileext = ".csv")
  write_comparison_report(comparison, report_path, n_maps = 1, csv_path = csv_path)
  report_text <- paste(readLines(report_path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  expect_match(report_text, "Bilan par nature de changement", fixed = TRUE)
  expect_equal(nrow(utils::read.csv2(csv_path, fileEncoding = "UTF-8-BOM")), 2)
})

test_that("combine_scenarios assemble deux couches et un tableau des natures", {
  example <- example_scenarios()
  before_layer <- example[example$scenario == "avant", c("changement", "champ")]
  after_layer <- example[example$scenario == "apres", c("changement", "champ")]
  names(before_layer)[1] <- "projet"
  names(after_layer)[1] <- "no_projet"
  untouched_field <- before_layer[1, ]
  untouched_field$projet <- NA
  before_layer <- rbind(before_layer, untouched_field)
  natures_csv <- tempfile(fileext = ".csv")
  writeLines(c("changement;nature", "A;jumelage de champs", "B;construction d'un chemin",
               "C;retrait d'obstacle", "D;redressement de bordure", "E;jumelage de champs",
               "F;retrait d'obstacle"), natures_csv)
  gpkg_path <- tempfile(fileext = ".gpkg")
  combined <- combine_scenarios(before_layer, after_layer, change_column = c("projet", "no_projet"),
                                field_column = "champ", change_types = natures_csv,
                                output_path = gpkg_path)
  expect_equal(nrow(combined), nrow(example))
  expect_equal(unique(combined$nature[combined$changement == "B"]), "construction d'un chemin")
  expect_equal(nrow(read_scenarios(gpkg_path)), nrow(example))
  expect_error(combine_scenarios(before_layer, after_layer, change_column = "projet"), "no_projet")
})

test_that("Les entités sans surface et les polygones courbes sont gérés", {
  scenarios <- example_scenarios()
  flat_polygon <- sf::st_polygon(list(cbind(c(0, 100, 200, 0), c(0, 0, 0, 0)) +
                                        matrix(c(650000, 5130000), 4, 2, byrow = TRUE)))
  flat_row <- scenarios[1, ]
  flat_row$champ <- "plat"
  sf::st_geometry(flat_row) <- sf::st_sfc(flat_polygon, crs = 32618)
  with_flat <- rbind(scenarios, flat_row)
  expect_warning(validated <- read_scenarios(with_flat), "sans surface.*plat")
  expect_equal(nrow(validated), nrow(scenarios))
  expect_error(plan_field_coverage(sf::st_sfc(flat_polygon, crs = 32618), make_robot(12, 6)),
               "aucune surface")

  curved_wkt <- paste0("CURVEPOLYGON(COMPOUNDCURVE(CIRCULARSTRING(650000 5130000, 650150 5130080, ",
                       "650300 5130000),(650300 5130000, 650300 5129700, 650000 5129700, 650000 5130000)))")
  curved_path <- tempfile(fileext = ".gpkg")
  sf::st_write(sf::st_sf(changement = "X", geom = sf::st_as_sfc(curved_wkt, crs = 32618)),
               curved_path, quiet = TRUE)
  curved_plan <- plan_field_coverage(curved_path, make_robot(12, 6), angle_step_deg = 15)
  expect_gt(curved_plan$metrics$field_area_ha, 9)
})

test_that("Les champs étroits ont une tournière réduite et les trop petits sont non cultivés", {
  origin <- c(650000, 5130000)
  long_lot <- sf::st_polygon(list(cbind(c(0, 80, 80, 0, 0), c(0, 0, 600, 600, 0)))) + origin
  long_lot_after <- sf::st_polygon(list(cbind(c(0, 80, 80, 0, 0), c(0, 0, 520, 520, 0)))) + origin
  remnant <- sf::st_polygon(list(cbind(c(0, 15, 15, 0, 0), c(540, 540, 560, 560, 540)))) + origin
  narrow_scenarios <- sf::st_sf(changement = "20598666", scenario = c("avant", "apres", "apres"),
                                champ = c("lot", "lot", "residu"), nature = "chemin d'accès éolien",
                                geometry = sf::st_sfc(long_lot, long_lot_after, remnant, crs = 32618))
  robot <- make_robot(operating_width = 24, min_turning_radius = 8)

  comparison <- compare_scenarios(narrow_scenarios, robot, angle_step_deg = 15, verbose = FALSE)
  expect_equal(comparison$changes$status, "ok")
  expect_equal(comparison$fields$headland_passes_used[comparison$fields$field_id == "lot"], c(1L, 1L))
  remnant_row <- comparison$fields[comparison$fields$field_id == "residu", ]
  expect_equal(remnant_row$farmed_area_ha, 0)
  expect_match(remnant_row$note, "non cultiv")
  expect_equal(comparison$changes$area_after_ha, 80 * 520 / 1e4)

  excluded <- compare_scenarios(narrow_scenarios, robot, angle_step_deg = 15, verbose = FALSE,
                                unworkable_fields = "exclude")
  expect_match(excluded$changes$status, "erreur")

  expect_error(optimize_swath_angle(sf::st_sfc(remnant, crs = 32618), 24, angle_step_deg = 30),
               class = "f2c_too_small")

  report_path <- tempfile(fileext = ".html")
  write_comparison_report(comparison, report_path, n_maps = 1)
  expect_match(paste(readLines(report_path, encoding = "UTF-8", warn = FALSE), collapse = ""),
               "Champs adapt", fixed = TRUE)
})

test_that("La productivité est séparée de l'effet de surface et le rapport parle de pertes", {
  scenarios <- example_scenarios()
  # scénarios inversés : les changements deviennent défavorables (champs coupés, obstacles ajoutés)
  worsened <- scenarios[scenarios$changement %in% c("A", "C"), ]
  worsened$scenario <- ifelse(worsened$scenario == "avant", "apres", "avant")
  comparison <- compare_scenarios(worsened, make_robot(12, 6), operations_per_year = 2,
                                  machine_cost_per_hour = 100, angle_step_deg = 15, verbose = FALSE)
  changes <- comparison$changes
  # temps avant - temps après = effet de surface - perte de productivité
  expect_equal(changes$time_gain_h_per_year,
               changes$area_effect_h_per_year - changes$productivity_loss_h_per_year, tolerance = 1e-9)
  expect_true(all(changes$productivity_loss_h_per_year > 0))
  expect_equal(comparison$totals$n_changes_productivity_worse, 2)

  report_path <- tempfile(fileext = ".html")
  csv_path <- tempfile(fileext = ".csv")
  write_comparison_report(comparison, report_path, n_maps = 1, map_selection = "worst", csv_path = csv_path)
  report_text <- paste(readLines(report_path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  expect_match(report_text, "Perte de productivité par année", fixed = TRUE)
  expect_match(report_text, "se dégrade le plus", fixed = TRUE)
  expect_false(grepl("Gain de productivité", report_text, fixed = TRUE))
  csv_table <- utils::read.csv2(csv_path, fileEncoding = "UTF-8-BOM")
  expect_true(all(c("changement", "temps_productivite_h_an", "variation_surface_ha") %in% names(csv_table)))
  expect_equal(nrow(csv_table), 2)
})

test_that("Le calcul en parallèle donne les mêmes résultats", {
  skip_on_cran()
  scenarios <- example_scenarios()
  subset_scenarios <- scenarios[scenarios$changement %in% c("A", "C", "D"), ]
  sequential <- compare_scenarios(subset_scenarios, make_robot(12, 6), angle_step_deg = 15, verbose = FALSE)
  in_parallel <- compare_scenarios(subset_scenarios, make_robot(12, 6), angle_step_deg = 15, verbose = FALSE,
                                   n_cores = 2)
  expect_true(all(in_parallel$fields$status == "ok"))
  # comme dans un script : l'expression du robot est évaluée dans l'environnement global
  global_call <- quote(fields2coverR::compare_scenarios(scenario_subset, fields2coverR::make_robot(12, 6),
                                                        angle_step_deg = 15, verbose = FALSE, n_cores = 2))
  global_env <- new.env(parent = globalenv())
  global_env$scenario_subset <- subset_scenarios
  from_global <- eval(global_call, global_env)
  expect_true(all(from_global$fields$status == "ok"))
  expect_equal(in_parallel$changes, sequential$changes)
  expect_equal(names(in_parallel$plans), names(sequential$plans))
})
