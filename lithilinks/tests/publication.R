(function() {
  publier <- getFromNamespace(".ll_publier_dossier","lithilinks")
  racine <- tempfile("publication avec espaces ")
  dir.create(racine)
  on.exit(unlink(racine,recursive=TRUE),add=TRUE)
  s <- file.path(racine,"origine")
  dir.create(file.path(s,"analyse","relief"),recursive=TRUE)
  dir.create(file.path(s,"vide"))
  writeLines("écriture UTF-8",file.path(s,".temoin"),useBytes=TRUE)
  writeBin(as.raw(c(0,27,128,255)),file.path(s,"analyse","relief","points.gpkg"))
  refus <- function(...) FALSE
  d <- file.path(racine,"sortie")
  publier(s,d,renommer=refus)
  entrees <- function(x) list.files(x,recursive=TRUE,include.dirs=TRUE,all.files=TRUE,no..=TRUE)
  stopifnot(identical(entrees(s),entrees(d)),dir.exists(file.path(d,"vide")))
  fichiers <- c(".temoin",file.path("analyse","relief","points.gpkg"))
  stopifnot(identical(unname(tools::md5sum(file.path(s,fichiers))),
                      unname(tools::md5sum(file.path(d,fichiers)))))
  stopifnot(inherits(try(publier(s,d),silent=TRUE),"try-error"))
  autre <- file.path(racine,"echec")
  corrompre <- function(from,to,...) {
    ok <- file.copy(from,to,...)
    writeBin(as.raw(c(1,2,3)),to[1]);ok
  }
  stopifnot(inherits(try(publier(s,autre,renommer=refus,copier=corrompre),silent=TRUE),
                     "try-error"),!dir.exists(autre),file.exists(file.path(s,".temoin")))
  publier(s,autre)
  stopifnot(identical(entrees(d),entrees(autre)))
})()
