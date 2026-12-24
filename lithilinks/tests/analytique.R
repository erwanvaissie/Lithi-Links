# TESTER_ANALYTIQUE_CORRIGE.R — lithilinks 0.1.0.9010
# Ouvrir dans RStudio puis Source, ou source(file.choose(), encoding="UTF-8").
# Test autonome : aucun dossier à sélectionner, aucune réinstallation requise.
# Ne modifie pas les données archéologiques. Recrée des exemples synthétiques temporaires.
# Correctif : sf::st_read(..., optional=TRUE) conserve les noms non syntaxiques.
# Vérifie également les noms stockés via DBI avant toute relecture sf.
# Documentation : https://r-spatial.github.io/sf/reference/st_read.html
# Préparé sans exécution R dans l'environnement de développement.

library(lithilinks)
local({
  if(as.character(utils::packageVersion('lithilinks'))!='0.1.0.9010')
    stop('Ce test corrigé nécessite lithilinks 0.1.0.9010 déjà installé.')
  # Contrôler le schéma stocké avant toute normalisation éventuelle par sf.
  verifier_champs <- function(gpkg,couche,attendus) {
    con <- DBI::dbConnect(RSQLite::SQLite(),gpkg,flags=RSQLite::SQLITE_RO)
    champs <- tryCatch(DBI::dbListFields(con,couche),finally=DBI::dbDisconnect(con))
    absents <- setdiff(attendus,champs)
    if(length(absents)) stop('Noms absents dans le GeoPackage, couche ',couche,': ',
      paste(absents,collapse=', '),' ; noms stockés : ',paste(champs,collapse=', '))
    layer <- sf::st_read(gpkg,layer=couche,quiet=TRUE,optional=TRUE)
    absents <- setdiff(attendus,names(layer))
    if(length(absents)) stop('Noms présents sur disque mais modifiés à la lecture de ',couche,': ',
      paste(absents,collapse=', '),' ; noms relus : ',paste(names(layer),collapse=', '))
    layer
  }
  angles <- getFromNamespace('.ll_angles','lithilinks')
  density <- getFromNamespace('.ll_densite_axes','lithilinks')
  classes <- getFromNamespace('.ll_classes_angles','lithilinks')
  equal <- function(a,b) isTRUE(all.equal(a,b,tolerance=1e-10))
  a <- angles(c(0,0,0),c(1,0,0),1L)
  stopifnot(equal(a$azimut_directionnel_deg,90),equal(a$azimut_axial_deg,90),
    equal(a$inclinaison_deg,0),equal(a$schmidt_x,1),equal(a$schmidt_y,0))
  a <- angles(c(0,0,0),c(0,1,0),0L)
  stopifnot(is.na(a$azimut_directionnel_deg),equal(a$azimut_axial_deg,0),equal(a$schmidt_y,1))
  a <- angles(c(0,0,0),c(0,0,2),1L)
  stopifnot(is.na(a$azimut_axial_deg),a$statut_orientation=='vertical',equal(a$inclinaison_deg,90),
    equal(a$schmidt_x,0),equal(a$schmidt_y,0))
  a <- angles(c(0,0,0),c(1,1,1),1L);b <- angles(c(1,1,1),c(0,0,0),1L)
  stopifnot(equal(a$schmidt_x,b$schmidt_x),equal(a$schmidt_y,b$schmidt_y),
    equal(a$azimut_axial_deg,b$azimut_axial_deg),equal(a$delta_z_m,-b$delta_z_m))
  stopifnot(angles(c(0,0),c(1,0))$statut_orientation=='xy_seulement',
    is.na(angles(c(0,0),c(1,0))$inclinaison_deg),
    angles(c(0,0,0),c(0,0,0))$statut_orientation=='segment_nul')
  stopifnot(equal(classes(c(0,10,90),90,10)$effectif,c(1L,1L,0L,0L,0L,0L,0L,0L,1L)))
  u <- matrix(c(0,0,-1),nrow=1)
  z <- density(u,c(0,1),c(0),15)
  stopifnot(equal(z[1,1],100),equal(z[2,1],0),equal(z,density(-u,c(0,1),c(0),15)))
  select <- getFromNamespace('.ll_selection_groupes','lithilinks')
  stopifnot(inherits(try(select('UPS',character()),silent=TRUE),'try-error'))
  d <- data.frame(id_piece=c('a','b','c','d'),X=c(0,1,1,2),Y=c(0,0,1,1),Z=c(0,1,0,1),
    type_liaison='remontage',id_liaison='lot',ordre_liaison=1:4,
    reference_h4=c(1,0,0,0),UPS=c('A','A','B',NA),check.names=FALSE)
  d[['Matière première']] <- 'silex'
  d[['ups']] <- 'test collision casse'
  f <- tempfile(fileext='.csv');utils::write.csv(d,f,row.names=FALSE,na='')
  r <- lithi_links(f,epsg=9845,modeles=c('H1','H4_2a'),variables=c('UPS','Matière première','ups'),regroupements='UPS')
  stopifnot(all(c('UPS_valeur','UPS_statut','Matière première_valeur') %in% names(r$noeuds)),
    'UPS_valeur_depart' %in% names(r$segments),
    r$attributs$selection$prefixe_export[3]=='ups__2',
    !anyDuplicated(tolower(names(r$segments))),
    all(r$orientations$index$erreurs==''),
    sum(r$groupes$index$nb_liaisons)==nrow(r$segments),
    all(c('intra_modalite','inter_modalites','indetermine','rayon_H4_par_piece') %in% r$groupes$index$classe))
  for(i in seq_len(nrow(r$orientations$index))) for(ext in c('svg','pdf')) {
    path <- file.path(r$sortie,'analyse','orientations',paste0(r$orientations$index$figure[i],'.',ext))
    stopifnot(file.exists(path),file.info(path)$size>100)
  }
  for(i in seq_len(nrow(r$groupes$index))) {
    path <- file.path(r$sortie,'analyse','groupes',r$groupes$index$dossier[i])
    stopifnot(file.exists(file.path(path,'liaisons.gpkg')),file.exists(file.path(path,'RAPPORT_GROUPE.html')))
  }
  html <- paste(readLines(r$rapport_html,warn=FALSE),collapse='')
  stopifnot(grepl('Schmidt',html,fixed=TRUE),grepl('UPS',html,fixed=TRUE),grepl('<svg',html,fixed=TRUE))
  lines <- verifier_champs(file.path(r$sortie,'liaisons.gpkg'),'H1',
    c('Matière première_valeur_depart','Matière première_valeur_arrivee',
      'UPS_valeur_depart','ups__2_valeur_depart','azimut_axial_deg'))
  stopifnot(all(lines[['Matière première_valeur_depart']]=='silex'))
  pts <- verifier_champs(file.path(r$sortie,'liaisons.gpkg'),'points_H4_2a',
    c('Matière première_valeur','UPS_statut','ups__2_valeur'))
  stopifnot(all(pts[['Matière première_valeur']]=='silex'))
  for(i in seq_len(nrow(r$groupes$index))) {
    gpkg <- file.path(r$sortie,'analyse','groupes',r$groupes$index$dossier[i],'liaisons.gpkg')
    con <- DBI::dbConnect(RSQLite::SQLite(),gpkg,flags=RSQLite::SQLITE_RO)
    couches <- tryCatch(DBI::dbGetQuery(con,
      "SELECT table_name FROM gpkg_contents WHERE data_type = 'features'")$table_name,
      finally=DBI::dbDisconnect(con))
    for(couche in couches) verifier_champs(gpkg,couche,
      if(startsWith(couche,'points_')) 'Matière première_valeur' else 'Matière première_valeur_depart')
  }
  message('Noms exacts vérifiés sur disque et à la relecture, couches principales et groupes.')
  # H5 sans Z : figures azimutales disponibles, inclinaisons non inventées.
  d$type_liaison <- 'rapprochement';d$Z <- NA;d$ordre_liaison <- NA
  utils::write.csv(d,f,row.names=FALSE,na='')
  h <- lithi_links(f,epsg=9845,modeles='H5')
  stopifnot(all(is.na(h$segments$inclinaison_deg)),all(h$orientations$index$n_xyz==0L),
    all(h$orientations$index$erreurs==''))
  log <- file.path(r$sortie,'VALIDATION_ANALYTIQUE_CORRIGEE.txt')
  writeLines(c('SUCCES : test analytique corrigé pour lithilinks 0.1.0.9010.',
    'Schéma GeoPackage contrôlé directement ; relecture sf avec optional=TRUE.',
    paste('Sorties principales :',r$sortie),paste('Essai H5 :',h$sortie),
    capture.output(sessionInfo())),log,useBytes=TRUE)
  message('SUCCES : angles, classes, Schmidt, densité axiale, champs lisibles, regroupements, exports et rapports.')
  message('Rapport de validation : ',log)
  message('Conserver ce rapport avant de fermer R : le dossier de test est temporaire.')
})
