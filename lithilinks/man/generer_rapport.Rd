\name{generer_rapport}
\alias{generer_rapport}
\title{Écrire le rapport HTML d’une session}
\description{Génère le rapport autonome avec SVG intégrés, tableaux et aide. Réécrit le rapport et les figures de cette session. La sortie PDF se fait par impression depuis le navigateur.}
\usage{
generer_rapport(resultat, ouvrir = FALSE)
}
\arguments{
\item{resultat}{Objet lithi_resultat dont les analyses ont été calculées.}
\item{ouvrir}{Ouvrir le HTML dans le navigateur, uniquement en session interactive.}
}
\value{Chemin absolu du HTML, retourné invisiblement. Ne modifie pas l’objet resultat.}
\details{Les coordonnées des analyses sont en mètres. Les couches SIG conservent l’unité du SCR. Les pièces sans coordonnées restent documentées. Les résultats sont descriptifs et ne fournissent pas automatiquement un diagnostic de conservation. Voir les notices dans le répertoire installé doc.}
\examples{
r <- lithi_links(exemple_lithi_links(), epsg = 9845, modeles = "H4_2a", rapport = FALSE)
html <- generer_rapport(r)
}
