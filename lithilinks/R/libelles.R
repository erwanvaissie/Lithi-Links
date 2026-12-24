# Les clés techniques restent celles du schéma des fichiers SIG et CSV.
.ll_libelle_lien <- function(x) {
  libelles <- c(technique_chronologique = "Relation technique hiérarchisée",
                technique_non_chronologique = "Relation technique non hiérarchisée",
                fragment = "Relation entre fragments", autre = "Autre relation")
  valeurs <- as.character(x)
  correspondance <- match(valeurs, names(libelles))
  ok <- !is.na(correspondance)
  valeurs[ok] <- unname(libelles[correspondance[ok]])
  valeurs
}

.ll_table_affichee <- function(d) {
  if ("type_lien" %in% names(d)) d$type_lien <- .ll_libelle_lien(d$type_lien)
  d
}
