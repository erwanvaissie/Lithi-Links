# Depuis ATELIER.Rproj après installation.
local({
  library(lithilinks)
  f <- "fixtures/inventaire_temoin.csv"
  cfg <- list(groupes=c("UPS","Ensemble taphonomique"),dimension="Longueur_max_cm",minimum=2,unite="cm")
  r <- lithi_links(f,epsg=9845,modeles=c("H1","H2"),inventaire=cfg)
  t <- r$inventaire
  global <- t[is.na(t$variable) & t$categorie=="toutes",]
  stopifnot(identical(global$n_eligible,c(12L,5L)), all(global$n_pieces_liees==c(4,2)),
    all(global$n_gabarit_inconnu==c(0,2)), all(global$n_sous_seuil==c(0,5)),
    max(abs(global$taux_pct-c(100/3,40)))<1e-8, nrow(r$donnees)==4L,
    file.exists(file.path(r$sortie,"analyse","inventaire","pieces_inventaire.csv")),
    any(grepl("taux_participation.csv",readLines(r$rapport_html,warn=FALSE),fixed=TRUE)))
  u <- t[which(t$variable=="UPS" & t$cohorte=="tous_gabarits" & t$categorie=="toutes"),]
  stopifnot(sum(u$n_eligible)==12L,u$n_pieces_liees[is.na(u$modalite)]==0L,
    u$n_pieces_liees[which(u$modalite=="UPS 2")]==2L)
  calc <- getFromNamespace(".ll_inventaire","lithilinks")
  d <- read.csv(f,check.names=FALSE,colClasses="character",na.strings=c("","NA"))
  z <- calc(d,list(classe="Classe",ordre_classes=c("petit","moyen","grand"),classe_min="moyen"),NULL)$taux
  z <- z[z$cohorte=="classe_min" & z$categorie=="toutes",]
  stopifnot(z$n_eligible==5L,z$taux_pct==40)
  # Les quatre catégories comptent une pièce au plus par id, sans dépendance au modèle.
  multi <- d
  multi$type_liaison[1:4] <- c("mixte","mixte","rapprochement","rapprochement")
  z <- calc(multi,TRUE,NULL)$taux
  stopifnot(z$n_pieces_liees[z$categorie=="toutes"]==4L,
    z$n_pieces_liees[z$categorie=="mixte"]==2L,z$n_pieces_liees[z$categorie=="rapprochement"]==2L)
  ecrit <- function(g) {
    tmp <- tempfile(fileext=".csv"); write.csv(g,tmp,row.names=FALSE,na="");tmp
  }
  g <- d[1:4,]
  reference <- calculer_liaisons(ecrit(g),epsg=9845,modeles=c("H1","H2"))
  stopifnot(isTRUE(all.equal(r$segments,reference$segments)),isTRUE(all.equal(r$noeuds,reference$noeuds)))
  vide <- lithi_links(ecrit(d[5:12,]),epsg=9845,inventaire=list(dimension="Longueur_max_cm",minimum=100,unite="cm"))
  stopifnot(isTRUE(vide$sans_lot), all(vide$inventaire$taux_pct[vide$inventaire$cohorte=="tous_gabarits"]==0),
    all(is.na(vide$inventaire$taux_pct[vide$inventaire$cohorte=="dimension_min"])),
    file.exists(vide$rapport_html), !file.exists(file.path(vide$sortie,"liaisons.gpkg")))
  err <- function(x) inherits(try(x,silent=TRUE),"try-error")
  stopifnot(err(calc(rbind(d,d[1,]),TRUE,NULL)),err(calc(d[-1,],TRUE,NULL)))
  faux <- d; faux$ordre_liaison[5] <- "1"
  stopifnot(err(calc(faux,TRUE,NULL)),err(calc(d,list(classe="Classe",ordre_classes=c("grand"),classe_min="grand"),NULL)))
  message("SUCCÈS : taux, géométries, seuils, données manquantes et inventaire sans lot.")
})
