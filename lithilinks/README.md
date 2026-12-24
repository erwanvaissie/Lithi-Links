# lithilinks · Bêta 0.1.0.9010

Les Fragments de Narsil illustrent les raccords, remontages et rapprochements sur 182 pièces réparties en 30 lots. La fonction exemple_lithi_links() renvoie la feuille Pièces au format CSV UTF-8.

## Installer localement

Décompresser le dossier livré. Dans R :

```r
install.packages(c("sf", "DBI", "RSQLite", "readxl"))
install.packages("/chemin/vers/lithilinks", repos = NULL, type = "source")
library(lithilinks)
```

Le package ne contient pas de code compilé. L'installation de ses dépendances peut demander des bibliothèques système selon votre environnement. Utiliser les dépendances déjà fonctionnelles pour le script. Aucun calcul ne se déclenche avec `library(lithilinks)`.

## Première session

```r
resultat <- lithi_links(
  fichier = exemple_lithi_links(),
  sortie = tempfile("exemple_lithilinks_"),
  epsg = 9845,
  unite_xy = "m",
  unite_z = "m",
  modeles = c("H1", "H2", "H4_2a", "H4_2b")
)
print(resultat)
resultat$analyse$dispersion_H4
browseURL(resultat$rapport_html)
```

Pour votre tableau, remplacer `fichier` par son chemin et `sortie` par un dossier nouveau. Le choix des H accepte `"principaux"`, `"alternatifs"`, `"tous"`, `c("H1","H2")` ou `"H1,H2"`. Déclarer le SCR et les unités correspondant aux valeurs réelles. Le code EPSG décrit la source ; il n'effectue pas de reprojection.

Pour retrouver les questions interactives :

```r
lithi_links_interactif()
```

Pour utiliser seulement H1 et H2, répondre `H1,H2` à la question des modèles.

## Travailler par étapes

```r
resultat <- calculer_liaisons(
  exemple_lithi_links(), tempfile("etapes_lithilinks_"),
  epsg = 9845, modeles = "principaux"
)
resultat <- analyser_liaisons(resultat)
chemin_html <- generer_rapport(resultat)
```

`calculer_liaisons()` construit les modèles, écrit les couches, les styles, les rapports de qualité et les enveloppes XY. `analyser_liaisons()` ajoute les tables et le dictionnaire ; `generer_rapport()` écrit le HTML. Il faut réaffecter le résultat de l'analyse comme ci-dessus. Par défaut, les fonctions de session choisissent un dossier temporaire ; préciser un chemin durable pour conserver une étude.

Une session peut être conservée par `saveRDS(resultat, "session.rds")`. Les chemins de sortie enregistrés restent ceux de l'exécution : conserver le dossier à cet emplacement pour régénérer le rapport.

## Documentation et indicateurs

```r
?lithi_links
?calculer_liaisons
?analyser_liaisons
?generer_rapport
indicateurs_lithi_links(c("rms", "iqr", "cv"))
```

Tutoriel du package : `system.file("doc", "demarrage.html", package="lithilinks")`.
La notice 03 présente les modèles sur Narsil. La notice 08 détaille le relief, les pentes et l’effort. La notice 09 couvre les taux de participation sur inventaire complet. Consulter le sommaire installé avec `browseURL(system.file("doc", "index.html", package="lithilinks"))`.

## Format d'entrée

CSV UTF-8 (virgule ou point-virgule) ou XLSX. Une ligne par pièce, avec `id_piece`, `X`, `Y`, `Z`, `type_liaison`, `id_liaison`, `ordre_liaison` ; `reference_h4` et `nature_piece` facultatives. Les colonnes supplémentaires sont admises, l'ordre des colonnes est libre. Conserver les pièces sans coordonnées avec des valeurs manquantes ; zéro est une coordonnée réelle. Identité de pièce unique dans le fichier.

## Statut de cette version

Bêta de recherche diffusée pour évaluation. Les exemples sont synthétiques. Les modèles produisent des descriptions spatiales à confronter aux observations archéologiques et expérimentales.

Auteur et maintenance : Erwan Vaissié · [ORCID](https://orcid.org/0000-0002-7676-9807).
