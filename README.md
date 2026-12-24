# Lithi-Links

**Modélisation et analyse spatiale des raccords, remontages et rapprochements archéologiques**

Version **0.1.0.9010** · Bêta de recherche · [Erwan Vaissié](https://orcid.org/0000-0002-7676-9807)

Lithi-Links est un logiciel de recherche en R avec une interface Shiny locale. Il compare huit représentations spatiales des relations entre pièces archéologiques, mesure la dispersion, les orientations et les relations avec la pente, et calcule les taux de participation dans un inventaire complet. Il produit des couches pour QGIS, des tableaux et des rapports. Cette bêta inclut les données synthétiques des Fragments de Narsil et les scripts de contrôle. Les tests externes sont prévus début 2027.

## Explorer la méthode

À partir d’une ligne par pièce, Lithi-Links construit des représentations alternatives de chaque lot. Les flèches des remontages indiquent une succession technique. La comparaison entre modèles sert à examiner l’effet des choix de représentation sur les mesures.

![Les huit modèles appliqués au même lot de six pièces, N2-MIX04](Narsil.png)

Le lot **N2-MIX04** permet de comparer les huit modèles. Sur **N3-MIX08**, les centres calculés par pièce et par objet reconstitué se situent à 1,313 m l’un de l’autre en plan. La notice 03 présente ces exemples en détail.

## Démarrer avec RStudio

1. Télécharger [l’atelier complet](Lithi-Links-0.1.0.9010.zip) et extraire l’archive.
2. Ouvrir `ATELIER.Rproj` dans le dossier `Lithi-Links`, puis exécuter les commandes suivantes dans une session R neuve.

```r
source("INSTALLER_ATELIER.R")
source("LANCER.R")
```

Dans Shiny, choisir **Les Fragments de Narsil** avec le repère EPSG 9845 et les coordonnées en mètres. Pour la console, exécuter `library(lithilinks)` puis `resultat <- lithi_links_interactif()`. Le logiciel Quarto intervient dans le rendu des rapports et des notices.

## Vérification et périmètre

Les [sources du package R](lithilinks/) et les [tests](lithilinks/tests/) sont consultables dans ce dépôt. L’archive de l’atelier contient également le code de l’interface Shiny, les neuf notices, les rapports Quarto, les jeux synthétiques et l’archive installable. Le développement se poursuit. Les tests sur plusieurs corpus par des collègues sont prévus début 2027.

```r
source("tests/TESTER_NARSIL.R")
source("tests/TESTER_INVENTAIRE.R")
```

## Citation et contributions

Vaissié, E. *Lithi-Links — Modélisation et analyse spatiale des raccords, remontages et rapprochements archéologiques*. Logiciel, version bêta 0.1.0.9010. Voir [CITATION.cff](CITATION.cff).

Conception méthodologique, définition des hypothèses, contrôle archéologique et maintenance par Erwan Vaissié. Le développement du code et la rédaction documentaire ont bénéficié de l’assistance de ChatGPT (OpenAI).

Le code R et l’interface Shiny sont diffusés sous [licence GPL-3.0-only](LICENSE). Les composants tiers conservent leurs licences respectives.
