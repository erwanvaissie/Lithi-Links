# Correspondance script → package

| Module | Rôle |
|---|---|
| R/api.R | Fonctions publiques, validation des appels, résultat de session et mode interactif |
| R/moteur.R | Calcul des H, contrôles, export GeoPackage/CSV, styles et profils QGIS |
| R/enveloppes.R | Enveloppes convexes XY, métriques et export |
| R/statistiques.R | Statistiques élémentaires et géométrie des nuages |
| R/analyse.R | Tables analytiques, topologie et orchestration |
| R/comparaisons.R | Appariement des contacts H1/H2/H3.1 |
| R/indicateurs.R | Registre embarqué des 61 indicateurs |
| R/rapport.R | Rapport HTML, figures SVG et fiches |

L'import et les contrôles de données restent internes au moteur pour limiter les changements par rapport à la version validée. Le calcul exporte encore les géométries et styles ensemble ; cette première version ne prétend pas fournir un moteur entièrement en mémoire ni un exporteur indépendant.

Changements intentionnels : absence d'autorun ; aucun argument récupéré implicitement depuis commandArgs dans le moteur ; fonction interactive dédiée ; analyses et rapport exécutables séparément ; version du package dans les métadonnées ; objet de classe lithi_resultat.

Le nom interne des helpers ll_* reste privé. Leur présence dans le namespace ne signifie pas qu'ils font partie de l'interface publique stable. Seules les sept fonctions listées dans NAMESPACE sont exportées, avec la méthode print associée.

Le script intact est fourni hors du package dans reference_script/. Les tests de non-régression comparent ses sorties au package, y compris les tables analytiques. Les anciennes notices restent valables pour les règles et le format des données ; la notice de numéros de lignes est propre à ce script intact.
