.ll_table_source <- function(x) {
  if(is.data.frame(x)) return(x)
  if(!is.character(x)||length(x)!=1L || !file.exists(x)) stop('Table de paramètres introuvable.')
  .ll_lire_source(x,1)
}
.ll_vecteur <- function(x,crs,types) {
  if(inherits(x,'sf')) s <- x else {
    if(is.character(x)) x <- list(fichier=x)
    if(is.null(x$couche)) {
      couches <- sf::st_layers(x$fichier)$name
      if(length(couches)!=1) stop('Préciser le nom de couche du GeoPackage.')
      x$couche <- couches[1]
    }
    s <- sf::st_read(x$fichier,layer=x$couche,quiet=TRUE)
  }
  if(is.na(sf::st_crs(s)) || !(sf::st_crs(s)==crs)) stop('La couche doit être dans le SCR projeté de la session.')
  if(!nrow(s)||any(sf::st_is_empty(s))||!all(as.character(sf::st_geometry_type(s)) %in% types))
    stop('Géométries absentes ou de type inattendu : ',paste(types,collapse=', '))
  s
}
.ll_numerique <- function(x,champ) {
  v <- suppressWarnings(as.numeric(sub(',','.',as.character(x),fixed=TRUE)))
  if(any(!is.na(x) & nzchar(trimws(as.character(x))) & !is.finite(v))) stop('Valeur numérique invalide : ',champ)
  v
}
.ll_pentes_table <- function(x) {
  if(!nrow(x)) stop('Table de pentes vide.')
  requis <- c('unite','inclinaison_deg','azimut_descente_deg')
  if(!all(requis %in% names(x))) stop('Champs de pente attendus : ',paste(requis,collapse=', '))
  x$unite <- as.character(x$unite)
  if(anyNA(x$unite)||any(!nzchar(trimws(x$unite)))) stop('Unité de pente manquante.')
  for(k in c('inclinaison_deg','azimut_descente_deg','X','Y','Z_m')) {
    if(!k %in% names(x)) x[[k]] <- NA_real_ else x[[k]] <- .ll_numerique(x[[k]],k)
  }
  i <- x$inclinaison_deg; a <- x$azimut_descente_deg
  if(anyNA(i)||any(i<0|i>=90)||any(i>0 & is.na(a))||any(a<0|a>=360,na.rm=TRUE))
    stop('Pente : inclinaison [0,90[, azimut [0,360[ exigé hors terrain horizontal.')
  x$azimut_descente_deg[i==0] <- NA_real_
  if(any(is.finite(x$X)!=is.finite(x$Y)) || any(is.finite(x$Z_m) & !is.finite(x$X))) stop('Ancrage : fournir X et Y ensemble, et avant Z_m.')
  if(!'source' %in% names(x)) x$source <- ''
  x
}
.ll_prep_ref <- function(cfg,crs) {
  if(!is.null(cfg$pentes)) {
    g <- .ll_pentes_table(.ll_table_source(cfg$pentes))
    if(anyDuplicated(g$unite)) stop('Une pente générale par unité ; employer une clé site/secteur/UPS si nécessaire.')
    cfg$pentes <- g
  }
  if(!is.null(cfg$secteurs)) cfg$secteurs <- .ll_pentes_table(.ll_vecteur(cfg$secteurs,crs,c('POLYGON','MULTIPOLYGON')))
  if(!is.null(cfg$surfaces)) {
    if(!requireNamespace('terra',quietly=TRUE)) stop('Installer terra pour les surfaces raster.')
    if(is.null(names(cfg$surfaces))||anyDuplicated(names(cfg$surfaces))||any(!nzchar(names(cfg$surfaces)))) stop('Nommer chaque raster avec son unité ou *.')
    cfg$surfaces <- lapply(cfg$surfaces,function(f) {
      r <- terra::rast(f)
      if(terra::nlyr(r)!=1 || !(sf::st_crs(terra::crs(r))==crs)) stop('MNT attendu : une bande altimétrique en mètres, même SCR.')
      r
    })
  }
  cfg
}
.ll_normale <- function(i,a) {
  if(i==0) return(c(0,0,1))
  c(sin(i*pi/180)*sin(a*pi/180),sin(i*pi/180)*cos(a*pi/180),cos(i*pi/180))
}
.ll_ref <- function(unite,x,y,cfg,crs,fac) {
  vide <- function(statut) list(statut=statut,unite=unite,source=NA_character_,i=NA_real_,a=NA_real_,z=NA_real_,n=rep(NA_real_,3))
  if(is.na(unite)) {
    commun <- (!is.null(cfg$pentes) && all(cfg$pentes$unite=='*')) ||
      (!is.null(cfg$secteurs) && all(cfg$secteurs$unite=='*')) ||
      (!is.null(cfg$surfaces) && identical(names(cfg$surfaces),'*'))
    if(!commun) return(vide('unite_indeterminee'))
    unite <- '*'
  }
  if(!is.finite(x)||!is.finite(y)) return(vide('xy_absents'))
  g <- cfg$secteurs
  if(!is.null(g)) {
    point <- sf::st_sfc(sf::st_point(c(x,y)),crs=crs)
    hits <- sf::st_intersects(point,g)[[1]]
    exact <- hits[g$unite[hits]==unite]
    sel <- if(length(exact)) exact else hits[g$unite[hits]=='*']
    if(length(sel)>1) return(vide('secteurs_ambigus'))
    if(!length(sel)) return(vide('hors_secteur'))
    ref <- sf::st_drop_geometry(g[sel,,drop=FALSE])
    provenance <- 'secteur'
  } else if(!is.null(cfg$surfaces)) {
    r <- cfg$surfaces[[unite]]
    if(is.null(r)) r <- cfg$surfaces[['*']]
    if(is.null(r)) return(vide('unite_sans_surface'))
    res <- terra::res(r)
    pts <- cbind(x+res[1]*c(0,1,-1,0,0),y+res[2]*c(0,0,0,1,-1))
    ech <- as.data.frame(terra::extract(r,pts))
    v <- as.numeric(ech[[ncol(ech)]])
    if(length(v)!=5L) stop('Nombre de cellules inattendu pour le gradient local.')
    if(any(!is.finite(v))) return(vide('raster_bord_ou_nodata'))
    grad <- c(v[2]-v[3],v[4]-v[5])/(2*res*fac)
    i <- atan(.ll_norme(grad))*180/pi
    a <- if(i>1e-10) (atan2(-grad[1],-grad[2])*180/pi)%%360 else NA_real_
    if(is.na(a)) i <- 0
    return(list(statut='ok',unite=unite,source='raster',i=i,a=a,z=v[1],n=.ll_normale(i,a)))
  } else {
    g <- cfg$pentes
    if(is.null(g)) return(vide('sans_reference'))
    k <- match(unite,g$unite)
    if(is.na(k)) k <- match('*',g$unite)
    if(is.na(k)) return(vide('unite_sans_reference'))
    ref <- g[k,,drop=FALSE]; provenance <- 'generale'
  }
  i <- ref$inclinaison_deg; a <- ref$azimut_descente_deg; n <- .ll_normale(i,a)
  z <- if(is.finite(ref$Z_m)) ref$Z_m-fac*sum(n[1:2]*c(x-ref$X,y-ref$Y))/n[3] else NA_real_
  list(statut='ok',unite=unite,source=paste(provenance,ref$source,sep='/'),i=i,a=a,z=z,n=n)
}
.ll_effort <- function(x) {
  if(is.null(x)) return(data.frame())
  d <- .ll_table_source(x)
  if(!'perimetre' %in% names(d)||!nrow(d)||anyNA(d$perimetre)||any(!nzchar(trimws(d$perimetre)))) stop('Préciser le périmètre de chaque campagne de recherche.')
  for(n in c('jours','jours_min','jours_max','participants','jours_personnes','pieces_examinees')) {
    d[[n]] <- if(n %in% names(d)) .ll_numerique(d[[n]],n) else NA_real_
    v <- d[[n]]
    if(any(v<0,na.rm=TRUE)|| (n %in% c('participants','pieces_examinees') && any(v!=floor(v),na.rm=TRUE))) stop('Effectif ou durée invalide : ',n)
  }
  if(any(d$jours_min>d$jours_max | d$jours<d$jours_min | d$jours>d$jours_max,na.rm=TRUE)) stop('Intervalle de jours inversé.')
  for(n in c('investissement','competence')) {
    if(!n %in% names(d)) d[[n]] <- NA_character_
    v <- as.character(d[[n]])
    ok <- if(n=='investissement') c('faible','important') else c('faible','élevée')
    if(any(!is.na(v) & !v %in% c('',ok))) stop('Modalité inattendue : ',n)
    d[[n]] <- v
  }
  d
}
