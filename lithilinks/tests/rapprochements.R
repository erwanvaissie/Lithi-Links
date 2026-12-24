library(lithilinks)
local({
  fail <- function(expr) inherits(tryCatch({force(expr);NULL},error=identity),'error')
  d <- data.frame(id_piece=paste0('p',1:5),X=c(0,2,0,2,1),Y=c(0,0,2,2,1),
    Z=c(0,0,1,1,NA),type_liaison='rapprochement',id_liaison='rap_1',
    ordre_liaison=c('',NA,'2a','17',''),reference_h4=c(1,0,0,0,0),US=c('A','A','B','B',NA))
  rem <- d[1:2,];rem$id_piece <- c('r1','r2');rem$type_liaison <- 'remontage'
  rem$id_liaison <- 'rem_1';rem$ordre_liaison <- c('1','2');rem$US <- 'A'
  corpus <- rbind(d,rem);f <- tempfile(fileext='.csv');write.csv(corpus,f,row.names=FALSE,na='')
  r <- lithi_links(f,epsg=9845,modeles='tous',variables='US')
  e <- r$segments[r$segments$id_liaison=='rap_1',,drop=FALSE]
  stopifnot(nrow(e)>0,all(e$orientee==0L),all(e$type_lien=='autre'),
    all(startsWith(e$sous_type,'rapprochement_')),
    !any(e$modele %in% c('H1','H2','H3_1','H3_2')),
    all(e$type_liaison=='rapprochement'))
  q <- r$rapport[r$rapport$id_liaison=='rap_1',]
  stopifnot(all(q$statut[q$modele %in% c('H1','H2','H3_1','H3_2')]=='non_applicable'),
    all(q$statut[q$modele %in% c('H4_1','H4_2a','H4_2b')]=='calcule_donnees_incompletes'),
    q$statut[q$modele=='H5']=='calcule',
    'ordre_ignore_rapprochement' %in% r$controles$code,
    all(is.na(r$donnees$rang[r$donnees$type_liaison=='rapprochement'])),
    all(r$donnees$suffixe[r$donnees$type_liaison=='rapprochement']==''))
  centres <- r$noeuds[r$noeuds$id_liaison=='rap_1' & r$noeuds$nature_noeud=='centre_lot',]
  a <- centres[centres$modele=='H4_2a',c('X','Y','Z')]
  b <- centres[centres$modele=='H4_2b',c('X','Y','Z')]
  stopifnot(isTRUE(all.equal(unname(as.matrix(a)),unname(as.matrix(b)))),
    all(centres$US_statut=='incomplet'))
  ss <- r$analyse$synthese_liens
  stopifnot('type_liaison' %in% names(ss),all(c('rapprochement','remontage') %in% ss$type_liaison))
  for(type in c('rapprochement','remontage')) stopifnot(file.exists(file.path(r$sortie,
    'analyse',paste0('type_',type),'analyse','RAPPORT_SYNTHESE.html')))
  layer <- sf::st_read(file.path(r$sortie,'liaisons.gpkg'),layer='H4_2a',quiet=TRUE)
  stopifnot('type_liaison' %in% names(layer),any(layer$type_liaison=='rapprochement'))
  qml <- paste(readLines(file.path(r$sortie,'H4_2a.qml'),warn=FALSE),collapse='')
  stopifnot(grepl('Rapprochement hypothétique',qml,fixed=TRUE),grepl('dash dot',qml,fixed=TRUE),
    grepl('<elevation',qml,fixed=TRUE))
  # Corpus uniquement hypothétique et modèle non applicable : aucune liaison inventée.
  write.csv(d,f,row.names=FALSE,na='')
  x <- lithi_links(f,epsg=9845,modeles='H1',variables='US')
  stopifnot(is.null(x$segments) || nrow(x$segments)==0L,all(x$rapport$statut=='non_applicable'))
  # Référence absente et références multiples : pas de choix arbitraire.
  for(refs in list(rep(0,5),c(1,1,0,0,0))) {
    d$reference_h4 <- refs;write.csv(d,f,row.names=FALSE,na='')
    x <- calculer_liaisons(f,epsg=9845,modeles='H4_1')
    stopifnot(is.null(x$segments) || nrow(x$segments)==0L,
      x$rapport$statut=='non_calcule_ou_incomplet')
  }
  # L'assouplissement de l'ordre ne s'applique pas aux remontages.
  rem$ordre_liaison[1] <- NA;write.csv(rem,f,row.names=FALSE,na='')
  stopifnot(fail(calculer_liaisons(f,epsg=9845,modeles='H1')))
  message('SUCCES : rapprochements, applicabilité, rangs ignorés, références, données manquantes, exports et rapports séparés.')
})
