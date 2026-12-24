# Les deux chemins sont des frères : normaliser le parent une seule fois
# évite de mélanger chemin DOS court, chemin long et séparateurs Windows.
.ll_publier_dossier <- function(source, destination, renommer=file.rename,
                                copier=file.copy) {
  source <- normalizePath(source, winslash="/", mustWork=TRUE)
  parent <- normalizePath(dirname(destination), winslash="/", mustWork=TRUE)
  destination <- file.path(parent, basename(destination))
  if (file.exists(destination)) stop("La destination existe déjà : ", destination)
  if (isTRUE(suppressWarnings(renommer(source, destination)))) return(invisible(destination))

  # Un refus du déplacement d'un dossier peut laisser ses fichiers lisibles.
  # dir.create réserve la destination sans fusionner avec une sortie existante.
  if (!dir.create(destination, showWarnings=FALSE))
    stop("Impossible de réserver le dossier de sortie : ", destination)
  termine <- FALSE
  on.exit(if (!termine) unlink(destination, recursive=TRUE), add=TRUE)
  entrees <- list.files(source, all.files=TRUE, no..=TRUE, recursive=TRUE,
                        include.dirs=TRUE)
  src <- file.path(source, entrees)
  dst <- file.path(destination, entrees)
  dossiers <- dir.exists(src)
  for (chemin in dst[dossiers][order(nchar(dst[dossiers]))]) {
    if (!dir.create(chemin, showWarnings=FALSE))
      stop("Impossible de créer le sous-dossier : ", chemin)
  }
  fichiers <- which(!dossiers)
  if (length(fichiers)) {
    ok <- copier(src[fichiers], dst[fichiers], overwrite=FALSE)
    if (!all(ok)) stop("Copie impossible : ", dst[fichiers][which(!ok)[1L]])
    origine <- unname(tools::md5sum(src[fichiers]))
    arrivee <- unname(tools::md5sum(dst[fichiers]))
    if (anyNA(origine) || anyNA(arrivee) || !identical(origine, arrivee))
      stop("La copie des résultats n’a pas pu être vérifiée : ", destination)
  }
  termine <- TRUE
  invisible(destination)
}
