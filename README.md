# fields2coverR

Planification de trajets de couverture des champs agricoles **en R pur**.
C'est une réécriture de la chaîne principale de la bibliothèque C++
[Fields2Cover](https://github.com/Fields2Cover/Fields2Cover) (Mier et al.,
2023), construite sur `sf`. Il n'y a **aucun code compilé** : le package
s'installe sur un ordinateur sans droits d'administrateur ni Rtools.

| Fields2Cover (C++)                        | fields2coverR                                  |
|-------------------------------------------|------------------------------------------------|
| `F2CRobot`                                | `make_robot()`                                 |
| `HG_Const_gen` (tournière constante)      | `generate_headland()`, `generate_headland_passes()` |
| `SG_BruteForce` + objectifs (`NSwath`, `SwathLength`, `FieldCoverage`, `Overlaps`) | `generate_swaths()`, `optimize_swath_angle()`, `swath_cost()` |
| `BoustrophedonDecomp`                     | `decompose_field()`                            |
| `RP_Boustrophedon`, `RP_Snake`, `RP_Spiral`, `RP_CustomOrder` | `plan_route(pattern = ...)`        |
| `PP_DubinsCurves`, `PP_ReedsSheppCurves`  | `plan_path(turn_type = ...)`, `dubins_shortest()`, `reeds_shepp_shortest()` |
| Visualizer                                | `plot_coverage_plan()`, `plot_angle_scores()`  |
| —                                         | `write_coverage_plan()` (GeoPackage + CSV)     |
| —                                         | `write_coverage_report()` (rapport HTML)       |
| —                                         | `compare_scenarios()`, `write_comparison_report()` (avant/après) |

Non repris : les variantes à courbure continue (`DubinsCurvesCC`,
`ReedsSheppCurvesHC`), l'optimiseur de route OR-tools et la décomposition
trapézoïdale. Les cellules sont plutôt enchaînées de proche en proche, en
longeant le tour de tournière le plus intérieur.

Les noms des fonctions, des arguments et des colonnes restent en anglais,
comme dans Fields2Cover ; la documentation, les messages, les affichages, les
graphiques et les exportations sont en français.

> Projet indépendant, non affilié à Fields2Cover ni à ses auteurs.

## Installation (sans droits d'administrateur)

Depuis GitHub (aucun compilateur requis, le package est en R pur) :

```r
install.packages("remotes")
remotes::install_github("brucegelinas/fields2coverR")
```

Ou téléchargez le fichier `.tar.gz` de la dernière version dans
[Releases](https://github.com/brucegelinas/fields2coverR/releases) (il
contient aussi les guides) et installez-le :


Seul `sf` est requis (`ggplot2` pour les graphiques, `ggtext` facultatif).
Sous Windows, CRAN installe `sf` sous forme de binaire précompilé dans votre
bibliothèque personnelle.

```r
install.packages(c("sf", "ggplot2"))   # s'ils ne sont pas déjà installés
install.packages("C:/Users/<vous>/Downloads/fields2coverR_0.3.5.tar.gz",
                 repos = NULL, type = "source")
```

Si l'installation de packages est complètement bloquée, utilisez la version
en un seul fichier :

```r
source("C:/Users/<vous>/Documents/fields2coverR_standalone.R")
```

## Démarrage rapide

```r
library(fields2coverR)

pulverisateur <- make_robot(operating_width = 12, min_turning_radius = 6)

plan_couverture <- plan_field_coverage(
  field = "champ_12.shp",          # ou un objet sf ; le lon/lat est projeté en UTM
  robot = pulverisateur,
  n_headland_passes = 2,
  route_pattern = "snake",
  turn_type = "dubins"
)
plan_couverture
plot_coverage_plan(plan_couverture)
write_coverage_plan(plan_couverture, "champ_12_plan.gpkg", "champ_12_points.csv")
```

Aide et exemples :

* `?fields2coverR` : page d'aide du package, avec un exemple complet du
  shapefile au rapport (bouton « Run examples » dans RStudio).
* `vignette("flux-de-travail", package = "fields2coverR")` : guide pas à pas
  avec les graphiques.
* `file.edit(system.file("examples/demo.R", package = "fields2coverR"))` :
  script prêt à modifier.
* Chaque fonction a sa propre section « Examples » (`?plan_field_coverage`,
  `?write_coverage_report`, ...).

## Comparer des dizaines de champs avant/après

```r
create_scenario_template("scenarios.gpkg", include_examples = FALSE)  # gabarit à remplir dans QGIS
comparaison <- compare_scenarios("scenarios.gpkg", pulverisateur,
                                 operations_per_year = 4,
                                 machine_cost_per_hour = 150,
                                 field_entry_time_min = 5)
comparaison
write_comparison_report(comparaison, "comparaison.html", n_maps = 4,
                        csv_path = "comparaison.csv")
```

Le format du fichier (colonnes `changement`, `scenario`, `champ`, `nature`)
est expliqué dans `?format_scenarios` ; le guide complet s'ouvre avec
`vignette("comparaison-avant-apres", package = "fields2coverR")`.

## Conventions

* Tous les calculs se font en mètres. Les coordonnées lon/lat sont projetées
  dans la zone UTM correspondante ; passez `target_crs = 32198` (Québec
  Lambert) ou une zone MTM pour imposer un autre SCR.
* `swath_angle_deg` se mesure dans le sens antihoraire depuis l'Est
  (convention de Fields2Cover) : 0 = passages Est-Ouest, 90 = Nord-Sud. Les
  résultats donnent aussi `azimuth_deg` (sens horaire depuis le Nord).
* Les trous du polygone du champ sont des obstacles : ils ont leur propre
  tournière et le champ est décomposé autour d'eux.
* `plan$metrics$path_points_outside_field_pct > 0` signifie que certains
  virages sortent du champ. Ajoutez un tour de tournière, utilisez
  `route_pattern = "snake"` ou `turn_type = "reeds_shepp"`.
* Types de segments du trajet (`segment_type`) : `swath` = passage,
  `turn` = virage, `headland_transition` = transition en tournière,
  `headland_pass` = tour de tournière. La colonne `segment_label` les donne en
  français dans les exportations.

## Licence

BSD à 3 clauses, comme Fields2Cover. Les algorithmes suivent Mier, G.,
Valente, J. et de Bruin, S. (2023). Fields2Cover: An open-source coverage
path planning library for unmanned agricultural vehicles. *IEEE Robotics and
Automation Letters*, 8(4), 2166–2172.
