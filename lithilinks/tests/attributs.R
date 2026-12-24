library(lithilinks)
local({
  selection <- getFromNamespace('.ll_selection_variables','lithilinks')
  enrich <- getFromNamespace('.ll_attributs','lithilinks')
  fail <- function(expr) inherits(tryCatch({force(expr);NULL},error=identity),'error')
  d <- data.frame(id_piece=c('a','b','c'),id_liaison='lot',US=c('U1','U2',NA),
    materiau=c('silex','silex','silex'),rang=c('annexe A','annexe B','annexe C'))
  stopifnot(identical(selection(d,NULL),character()),
    identical(selection(d,TRUE),c('US','materiau','rang')),
    fail(selection(d,'inconnue')),fail(selection(d,NA_character_)))
  N <- data.frame(id_liaison='lot',modele='H1',noeud=c('P:a','P:b','C:ab','C:ac'),
    ids_sources=c('a','b','a|b','a|c'))
  E <- data.frame(id_liaison='lot',modele='H1',noeud_depart=c('P:a','C:ab','C:ac'),
    noeud_arrivee='P:b')
  out <- tempfile();dir.create(out)
  z <- enrich(d,c('US','materiau','rang'),N,E,out)
  stopifnot(identical(z$noeuds$US_statut,c('homogene','homogene','heterogene','incomplet')),
    is.na(z$noeuds$US_valeur[3]),is.na(z$noeuds$US_valeur[4]),
    all(z$noeuds$materiau_valeur=='silex'),
    identical(z$segments$US_relation,c('valeurs_differentes','indetermine','indetermine')),
    nrow(z$tables$noeuds_pieces)==6L,
    identical(z$tables$pieces$rang,d$rang))
  # Exports réels : invariance des géométries et conservation des attributs SIG.
  corpus <- read.csv(exemple_lithi_links("figure"),check.names=FALSE,colClasses='character')
  corpus$US <- rep(c('U1','U2'),length.out=nrow(corpus))
  corpus$materiau <- 'silex'; corpus$rang <- 'information annexe'
  f <- tempfile(fileext='.csv');write.csv(corpus,f,row.names=FALSE,na='')
  a <- calculer_liaisons(f,epsg=9845,modeles=c('H1','H2','H4_2a'))
  b <- lithi_links(f,epsg=9845,modeles=c('H1','H2','H4_2a'),variables=c('US','materiau','rang'))
  stopifnot(isTRUE(all.equal(a$segments,b$segments[,names(a$segments)],check.attributes=FALSE)),
    isTRUE(all.equal(a$noeuds,b$noeuds[,names(a$noeuds)],check.attributes=FALSE)),
    identical(b$donnees_source$rang,corpus$rang),
    file.exists(file.path(b$sortie,'attributs_pieces.csv')),
    any(grepl('variables-session',readLines(b$rapport_html,warn=FALSE),fixed=TRUE)))
  gpkg <- list.files(b$sortie,pattern='\\.gpkg$',full.names=TRUE)
  layer <- sf::st_read(gpkg[1],layer='H2',quiet=TRUE)
  stopifnot('US_valeur_depart' %in% names(layer))
  # Une donnée catégorielle manquante n'est jamais une relation inter-catégories.
  corpus$US[1] <- NA_character_;write.csv(corpus,f,row.names=FALSE,na='')
  c <- calculer_liaisons(f,epsg=9845,modeles='H2',variables='US')
  stopifnot(any(c$noeuds$US_statut=='incomplet'))
  message('SUCCES : sélection, collisions, centroïdes, valeurs manquantes, invariance géométrique et exports.')
})
