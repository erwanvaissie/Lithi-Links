\name{exemple_lithi_links}
\alias{exemple_lithi_links}
\title{Obtenir un fichier synthétique fourni}
\description{Renvoie le chemin installé d’un exemple CSV. Les coordonnées sont fictives. Les exemples ne contiennent aucune donnée du corpus archéologique privé.}
\usage{
exemple_lithi_links(nom = c("narsil", "figure", "tests"))
}
\arguments{
\item{nom}{Par défaut, narsil renvoie les 182 pièces des Fragments de Narsil (EPSG 9845, mètres). Le CSV reprend la feuille Pièces du classeur de l’atelier. Les options historiques figure et tests donnent accès aux témoins de régression.}
}
\value{Un chemin de fichier existant.}
\details{Les coordonnées des analyses sont en mètres. Les couches SIG conservent l’unité du SCR. Les pièces sans coordonnées restent documentées. Les résultats sont descriptifs et ne fournissent pas automatiquement un diagnostic de conservation. Voir les notices dans le répertoire installé doc.}
\examples{
exemple_lithi_links()
}
