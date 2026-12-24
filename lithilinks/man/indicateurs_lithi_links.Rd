\name{indicateurs_lithi_links}
\alias{indicateurs_lithi_links}
\title{Consulter les fiches des indicateurs}
\description{Retourne les définitions, formules, unités, exemples et limites du registre des 61 indicateurs. Les noms inconnus provoquent une erreur explicite.}
\usage{
indicateurs_lithi_links(champs = NULL)
}
\arguments{
\item{champs}{Noms exacts des champs à consulter ; NULL renvoie toutes les fiches.}
}
\value{Une table, avec une ligne par indicateur.}
\details{Les coordonnées des analyses sont en mètres. Les couches SIG conservent l’unité du SCR. Les pièces sans coordonnées restent documentées. Les résultats sont descriptifs et ne fournissent pas automatiquement un diagnostic de conservation. Voir les notices dans le répertoire installé doc.}
\examples{
indicateurs_lithi_links(c("rms", "iqr", "cv"))
}
