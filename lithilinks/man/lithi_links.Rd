\name{lithi_links}
\alias{lithi_links}
\title{Exécuter une session complète}
\description{Calcule les modèles, exporte les couches, ajoute les analyses et, par défaut, le rapport de session.}
\usage{
lithi_links(fichier, sortie = tempfile("lithilinks_"), epsg,
  unite_xy = "m", unite_z = unite_xy, modeles = "principaux",
  feuille = 1, rapport = TRUE, variables = NULL,
  regroupements = NULL, pas_orientation = 10, cone_orientation = 15, relief = NULL, inventaire = NULL)
}
\arguments{
\item{inventaire}{NULL pour les pièces liées seules. TRUE pour un inventaire complet. Une liste accepte groupes, dimension, minimum et unite (seuil inclus), ou classe, ordre_classes et classe_min. Voir la notice 09 pour les définitions et les cas sans lot.}
\item{relief}{Liste facultative : geometrie, tolerance_m, unite (champ source), pentes (table par unité), secteurs (polygones), surfaces (rasters nommés), transects (lignes), effort (table). Voir la notice 08.}
\item{regroupements}{Noms de variables complémentaires sélectionnées pour des exports séparés. Chaque variable est traitée séparément.}
\item{pas_orientation}{Largeur des classes angulaires, en degrés, diviseur positif de 90. Défaut : 10.}
\item{cone_orientation}{Demi-angle du cône axial utilisé pour la chaleur de Schmidt, en degrés, strictement entre 0 et 90. Défaut : 15.}
\item{variables}{Colonnes complémentaires à exporter : NULL ou character() pour aucune, TRUE pour toutes, ou vecteur de noms exacts. Les champs de calcul sont toujours conservés.}
\item{fichier}{Chemin vers un CSV UTF-8 ou un classeur XLSX.}
\item{sortie}{Dossier nouveau pour les résultats. Par défaut un dossier temporaire ; donner un chemin durable pour conserver une étude.}
\item{epsg}{Code EPSG explicite du repère projeté source. Aucune reprojection.}
\item{unite_xy}{Unité des valeurs X et Y : m, cm, mm, km, ft ou us_survey_ft.}
\item{unite_z}{Unité des valeurs Z. Par défaut identique à unite_xy.}
\item{modeles}{Noms des modèles, vecteur ou liste séparée par virgules ; principaux, alternatifs ou tous sont admis.}
\item{feuille}{Nom ou numéro de feuille Excel, première feuille par défaut.}
\item{rapport}{Booléen : produire le rapport HTML après les analyses.}
}
\value{Un objet de classe lithi_resultat, retourné invisiblement. Contient noeuds, segments, controles, rapport (qualité), enveloppes, donnees, modeles, facteur_crs, sortie et analyse ; rapport_html si demandé.}
\details{Le type rapprochement représente une association hypothétique sans chronologie ; ordre_liaison peut être vide pour ces pièces. H1, H2 et H3 sont non applicables à ces lots ; H4 et H5 sont utilisables selon leurs conditions de calcul. Les coordonnées des analyses sont en mètres. Les couches SIG conservent l’unité du SCR. Les pièces sans coordonnées restent documentées. Les résultats sont descriptifs et ne fournissent pas automatiquement un diagnostic de conservation. Voir les notices dans le répertoire installé doc.}
\examples{
r <- lithi_links(exemple_lithi_links(), epsg = 9845, modeles = c("H1", "H2"))
print(r)
}
