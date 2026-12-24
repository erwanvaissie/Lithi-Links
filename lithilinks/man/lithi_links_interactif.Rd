\name{lithi_links_interactif}
\alias{lithi_links_interactif}
\title{Lancer une session avec questions}
\description{Sélectionne le fichier puis demande EPSG, unités, modèles et dossier de sortie. Refuse une session non interactive. Charger le package seul ne déclenche jamais ces questions.}
\usage{
lithi_links_interactif()
}
\value{Objet lithi_resultat de la session complète, retourné invisiblement.}
\details{Les coordonnées des analyses sont en mètres. Les couches SIG conservent l’unité du SCR. Les pièces sans coordonnées restent documentées. Les résultats sont descriptifs et ne fournissent pas automatiquement un diagnostic de conservation. Voir les notices dans le répertoire installé doc.}
\examples{
if (interactive()) {
  # lithi_links_interactif()
}
}
