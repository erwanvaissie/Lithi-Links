\name{analyser_liaisons}
\alias{analyser_liaisons}
\title{Analyser une session calculée}
\description{Calcule et exporte les statistiques, formes des nuages, comparaisons et topologie. Exporte aussi les fiches et le dictionnaire. Une nouvelle exécution remplace les tables analytiques de cette session.}
\usage{
analyser_liaisons(resultat, rapport = FALSE)
}
\arguments{
\item{resultat}{Objet lithi_resultat renvoyé par calculer_liaisons ou lithi_links.}
\item{rapport}{Booléen : produire aussi le rapport HTML.}
}
\value{Le résultat enrichi, retourné invisiblement. Réaffecter le retour à resultat pour conserver analyse.}
\details{Les coordonnées des analyses sont en mètres. Les couches SIG conservent l’unité du SCR. Les pièces sans coordonnées restent documentées. Les résultats sont descriptifs et ne fournissent pas automatiquement un diagnostic de conservation. Voir les notices dans le répertoire installé doc.}
\examples{
r <- calculer_liaisons(exemple_lithi_links(), epsg = 9845, modeles = "H4_2a")
r <- analyser_liaisons(r)
head(r$analyse$dispersion_H4)
}
