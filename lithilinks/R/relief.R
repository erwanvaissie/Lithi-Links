.ll_comparer_segments <- function(r,unites,ref) {
  e <- r$segments; nodes <- r$noeuds
  if(is.null(e)||!nrow(e)) return(data.frame())
  cle <- c('id_liaison','modele','noeud')
  nd <- function(champ) {
    idx <- data.frame(id_liaison=e$id_liaison,modele=e$modele,noeud=e[[champ]],ordre=seq_len(nrow(e)))
    m <- merge(idx,nodes,by=cle,all.x=TRUE,sort=FALSE)
    if(nrow(m)!=nrow(e)) stop('Identité de nœud ambiguë.')
    m[order(m$ordre),,drop=FALSE]
  }
  dep <- nd('noeud_depart'); arr <- nd('noeud_arrivee')
  unite <- function(ids) {
    vals <- unique(unname(unites[strsplit(ids,'|',fixed=TRUE)[[1]]]))
    if(length(vals)==1L && !is.na(vals) && nzchar(vals)) vals else NA_character_
  }
  lignes <- vector('list',2L*nrow(e))
  for(i in seq_len(nrow(e))) {
    p <- as.numeric(unlist(dep[i,c('X','Y','Z')]))
    q <- as.numeric(unlist(arr[i,c('X','Y','Z')]))
    v <- (q-p)*r$facteur_crs
    if(e$modele[i]=='H5') v[3] <- NA_real_
    h <- .ll_norme(v[1:2]); long <- .ll_norme(v)
    az <- if(h>1e-9) (atan2(v[1],v[2])*180/pi)%%360 else NA_real_
    unites_i <- c(unite(e$ids_depart[i]),unite(e$ids_arrivee[i]))
    # Identifiant partagé seulement par les deux rayons d'un vrai raccord binaire complet.
    binaire <- e$modele[i]=='H1' && e$type_lien[i]=='fragment' &&
      arr$nature_noeud[i]=='centroide_raccord' && arr$n_attendus[i]==2 && arr$n_localises[i]==2
    axe <- if(binaire) paste0('C/',arr$noeud[i]) else paste0('S/',i)
    for(j in 1:2) {
      pos <- if(j==1) p else q
      a <- ref(unites_i[j],pos[1],pos[2])
      u <- if(is.finite(long) && long>1e-9) v/long else rep(NA_real_,3)
      ecart <- if(is.finite(az) && is.finite(a$a)) abs(((az-a$a+90)%%180)-90) else NA_real_
      angle <- if(all(is.finite(c(u,a$n)))) asin(min(1,abs(sum(u*a$n))))*180/pi else NA_real_
      signe <- if(e$orientee[i]==1 && is.finite(az) && is.finite(a$a)) cos((az-a$a)*pi/180) else NA_real_
      lignes[[2L*(i-1)+j]] <- data.frame(id_segment=i,id_axe=axe,id_liaison=e$id_liaison[i],modele=e$modele[i],
        noeud_depart=e$noeud_depart[i],noeud_arrivee=e$noeud_arrivee[i],type_lien=e$type_lien[i],sous_type=e$sous_type[i],
        extremite=c('depart','arrivee')[j],unite=unites_i[j],inter_unites=if(anyNA(unites_i)) NA else unites_i[1]!=unites_i[2],
        statut_reference=a$statut,source=a$source,pente_deg=a$i,descente_deg=a$a,azimut_axe_deg=az%%180,
        ecart_axe_descente_deg=ecart,angle_segment_plan_deg=angle,projection_aval_orientee=signe,
        ecart_vertical_m=pos[3]*r$facteur_crs-a$z)
    }
  }
  do.call(rbind,lignes)
}
.ll_moy <- function(x) if(any(is.finite(x))) mean(x[is.finite(x)]) else NA_real_
.ll_axes <- function(d) {
  if(is.null(d)||!nrow(d)) return(data.frame())
  cles <- c('modele','id_liaison','id_axe','type_lien','sous_type','unite','statut_reference')
  cle <- d[cles]; cle$unite <- addNA(factor(cle$unite))
  groupes <- split(seq_len(nrow(d)),do.call(interaction,c(as.list(cle),list(drop=TRUE,lex.order=TRUE))))
  do.call(rbind,unname(lapply(groupes,function(ix) {
    g <- d[ix,,drop=FALSE]
    data.frame(g[1,cles,drop=FALSE],n_segments=length(unique(g$id_segment)),
      n_bouts=nrow(g),azimut_axe_deg=g$azimut_axe_deg[1],
      ecart_axe_descente_deg=.ll_moy(g$ecart_axe_descente_deg),
      angle_segment_plan_deg=.ll_moy(g$angle_segment_plan_deg))
  })))
}
.ll_plan_refs <- function(r,formes,unites,ref) {
  d <- r$donnees; rows <- list()
  for(id in names(formes$normales)) {
    f <- formes$normales[[id]]
    for(i in which(d$id_liaison==id & d$ok)) {
      a <- ref(unites[[d$id_piece[i]]],d$X[i],d$Y[i])
      angle <- if(all(is.finite(a$n))) .ll_acos(abs(sum(f$n*a$n))) else NA_real_
      rows[[length(rows)+1L]] <- data.frame(id_liaison=id,id_piece=d$id_piece[i],unite=a$unite,
        source=a$source,statut_reference=a$statut,angle_plans_deg=angle,
        ecart_vertical_m=d$Z[i]*r$facteur_crs-a$z)
    }
  }
  if(length(rows)) do.call(rbind,rows) else data.frame()
}
.ll_symboles <- function(r,unit,g,crs,gpkg,dest,transects) {
  if(is.null(g)) return(data.frame())
  gg <- list(); tab <- prof <- traces <- traceinfo <- list()
  for(i in seq_len(nrow(g))) {
    a <- g$azimut_descente_deg[i]; dip <- g$inclinaison_deg[i]
    ii <- if(g$unite[i]=='*') rep(TRUE,length(unit)) else !is.na(unit) & unit==g$unite[i]
    ii <- ii & r$donnees$ok_xy
    xy <- if(is.finite(g$X[i])) c(g$X[i],g$Y[i]) else if(any(ii))
      colMeans(r$donnees[ii,c('X','Y'),drop=FALSE]) else c(NA_real_,NA_real_)
    # SVG autonome, nord du repère vers le haut. La longueur du dessin est conventionnelle.
    symbole <- if(is.finite(a)) sprintf('<g transform="rotate(%.8f 50 50)"><path d="M50 81V18 M40 29 L50 18 L60 29"/></g>',a) else '<circle cx="50" cy="50" r="13"/>'
    writeLines(sprintf('<svg xmlns="http://www.w3.org/2000/svg" width="100" height="120" viewBox="0 0 100 120"><g fill="none" stroke="#494a73" stroke-width="4">%s</g><text x="50" y="111" text-anchor="middle" font-size="16">%.2f°</text></svg>',symbole,dip),
      file.path(dest,sprintf('pente_%03d.svg',i)),useBytes=TRUE)
    if(all(is.finite(xy))) {
      marker <- if(is.na(a)) {
        t <- seq(0,2*pi,length.out=33);list(cbind(cos(t),sin(t))*.25)
      } else {
        u <- c(sin(a*pi/180),cos(a*pi/180));n <- c(-u[2],u[1])
        list(rbind(-u,u),rbind(.6*u+.2*n,u,.6*u-.2*n))
      }
      marker <- lapply(marker,function(m) sweep(m/r$facteur_crs,2,xy,'+'))
      gg[[length(gg)+1L]] <- sf::st_multilinestring(marker)
      tab[[length(tab)+1L]] <- data.frame(unite=g$unite[i],inclinaison_deg=dip,azimut_descente_deg=a,svg=sprintf('pente_%03d.svg',i))
    }
    if(!is.null(transects)) {
      for(j in seq_len(nrow(transects))) {
        pp <- sf::st_coordinates(sf::st_geometry(transects)[[j]])[,1:2,drop=FALSE]
        for(k in seq_len(nrow(pp)-1L)) {
          v <- pp[k+1,]-pp[k,];if(.ll_norme(v)==0) next
          n <- .ll_normale(dip,a)
          # Positif si le profil monte dans le sens de numérisation.
          apparent <- atan(-sum(n[1:2]*v/.ll_norme(v))/n[3])*180/pi
          idp <- if('id_profil' %in% names(transects)) as.character(transects$id_profil[j]) else as.character(j)
          if(is.finite(g$Z_m[i])) {
            pp2 <- pp[c(k,k+1L),,drop=FALSE]
            delta <- sweep(pp2,2,c(g$X[i],g$Y[i]))
            zz <- g$Z_m[i]/r$facteur_crs-drop(delta %*% n[1:2])/n[3]
            traces[[length(traces)+1L]] <- sf::st_linestring(unname(cbind(pp2,zz)),dim='XYZ')
            traceinfo[[length(traceinfo)+1L]] <- data.frame(unite=g$unite[i],id_profil=idp,troncon=k,pente_apparente_deg=apparent)
          }
          prof[[length(prof)+1L]] <- data.frame(unite=g$unite[i],id_profil=idp,troncon=k,
            pendage_reel_deg=dip,pente_apparente_signee_deg=apparent)
        }
      }
    }
  }
  .ll_ecrire_couche(do.call(rbind,tab),gg,crs,gpkg,'symboles_pentes')
  .ll_ecrire_couche(do.call(rbind,traceinfo),traces,crs,gpkg,'pentes_en_coupe')
  if(length(prof)) do.call(rbind,prof) else data.frame()
}
.ll_relief <- function(r,cfg,epsg) {
  if(!is.list(cfg)) stop('relief doit être une liste de paramètres.')
  inconnus <- setdiff(names(cfg),c('geometrie','unite','pentes','secteurs','surfaces','transects','effort','tolerance_m'))
  if(length(inconnus)) stop('Paramètre relief inconnu : ',paste(inconnus,collapse=', '))
  crs <- sf::st_crs(as.integer(sub('^EPSG:','',toupper(as.character(epsg)))))
  fac <- r$facteur_crs;tol <- if(is.null(cfg$tolerance_m)) 1e-7 else cfg$tolerance_m
  if(length(tol)!=1 || !is.finite(tol)||tol<=0) stop('Tolérance en mètres strictement positive attendue.')
  if(!is.null(cfg$geometrie) && (!is.logical(cfg$geometrie)||length(cfg$geometrie)!=1L||is.na(cfg$geometrie))) stop('geometrie doit être TRUE ou FALSE.')
  geom <- is.null(cfg$geometrie)||isTRUE(cfg$geometrie)
  if(geom && !requireNamespace('geometry',quietly=TRUE)) stop('Installer le package geometry pour les enveloppes 3D.')
  if(sum(!vapply(cfg[c('pentes','secteurs','surfaces')],is.null,logical(1)))>1) stop('Choisir une seule source de pentes par session.')
  cfg <- .ll_prep_ref(cfg,crs); effort <- .ll_effort(cfg$effort)
  d <- r$donnees
  if(!is.null(cfg$unite) && (!is.character(cfg$unite)||length(cfg$unite)!=1L||is.na(cfg$unite)||!nzchar(cfg$unite))) stop('unite doit désigner une seule colonne.')
  if(is.null(cfg$unite)) unit <- rep('*',nrow(d)) else {
    if(!cfg$unite %in% names(r$donnees_source)) stop('Champ des unités de référence absent du fichier.')
    src <- r$donnees_source
    unit <- as.character(src[[cfg$unite]][match(d$id_piece,src$id_piece)])
  }
  names(unit) <- d$id_piece
  ref <- local({
    cache <- new.env(parent=emptyenv())
    function(u,x,y) {
      key <- paste(serialize(list(unname(u),unname(x),unname(y)),NULL,version=2),collapse='')
      if(!exists(key,cache,inherits=FALSE)) assign(key,.ll_ref(unname(u),x,y,cfg,crs,fac),cache)
      get(key,cache,inherits=FALSE)
    }
  })
  transects <- if(!is.null(cfg$transects)) .ll_vecteur(cfg$transects,crs,'LINESTRING') else NULL
  if(!is.null(transects) && !geom) stop('Les coupes nécessitent la géométrie 3D.')
  parent <- file.path(r$sortie,'analyse');dir.create(parent,showWarnings=FALSE)
  dest <- file.path(parent,'relief')
  temp <- tempfile('relief_',tmpdir=parent);dir.create(temp)
  on.exit(unlink(temp,recursive=TRUE),add=TRUE)
  gp <- file.path(temp,'relief.gpkg')
  tables <- list(effort_recherche=effort)
  hasref <- !is.null(cfg$pentes)||!is.null(cfg$secteurs)||!is.null(cfg$surfaces)
  if(geom) {
    f <- .ll_formes_lots(d,fac,tol)
    tables$formes_lots <- f$bilan
    .ll_geopackage(f,crs,gp)
    tables$coupes <- .ll_coupes(transects,f,crs,fac,tol,gp)
    if(nrow(tables$coupes)) tables$coupes$figure <- sprintf('coupe_%03d.svg',match(tables$coupes$id_profil,unique(tables$coupes$id_profil)))
    .ll_profils_svg(tables$coupes,temp)
    if(hasref) tables$plans_pentes <- .ll_plan_refs(r,f,unit,ref)
  }
  if(hasref) {
    tables$segments_pentes <- .ll_comparer_segments(r,unit,ref)
    tables$axes_pentes <- .ll_axes(tables$segments_pentes)
    tables$bilan_pentes_lots <- .ll_bilan_axes(tables$axes_pentes)
    tables$axes_orientation <- .ll_distinct_axes(tables$segments_pentes)
    tables$classes_axes <- .ll_roses_axes(tables$axes_orientation,r$pas_orientation,temp)
    tables$pentes_apparentes <- .ll_symboles(r,unit,cfg$pentes,crs,gp,temp,transects)
  }
  .ll_styles_relief(gp,temp)
  if(!is.null(cfg$pentes)) {
    tables$references_generales <- cfg$pentes
    tables$references_generales$svg <- sprintf('pente_%03d.svg',seq_len(nrow(cfg$pentes)))
  }
  for(n in names(tables)) if(ncol(tables[[n]])>0) utils::write.csv(tables[[n]],file.path(temp,paste0(n,'.csv')),row.names=FALSE,na='',fileEncoding='UTF-8')
  utils::write.csv(data.frame(epsg=crs$epsg,unite_distance='m',tolerance_m=tol,
    champ_unite=if(is.null(cfg$unite)) '*' else cfg$unite,
    reference=if(!is.null(cfg$pentes)) 'generale' else if(!is.null(cfg$secteurs)) 'secteurs' else if(!is.null(cfg$surfaces)) 'raster' else 'aucune'),
    file.path(temp,'parametres_relief.csv'),row.names=FALSE)
  .ll_publier_dossier(temp, dest)
  tables
}

.ll_bilan_axes <- function(a) {
  if(is.null(a)||!nrow(a)) return(data.frame())
  a <- a[a$statut_reference=='ok',,drop=FALSE]
  if(!nrow(a)) return(data.frame())
  keys <- c('id_liaison','modele','type_lien','sous_type','unite')
  a$unite[is.na(a$unite)] <- '(indéterminée)'
  gr <- split(seq_len(nrow(a)),do.call(interaction,c(as.list(a[keys]),list(drop=TRUE,lex.order=TRUE))))
  do.call(rbind,unname(lapply(gr,function(ix) {
    g <- a[ix,,drop=FALSE]
    data.frame(g[1,keys,drop=FALSE],n_axes=nrow(g),n_xy=sum(is.finite(g$ecart_axe_descente_deg)),
      moyenne_ecart_xy_deg=.ll_moy(g$ecart_axe_descente_deg),n_xyz=sum(is.finite(g$angle_segment_plan_deg)),
      moyenne_angle_plan_deg=.ll_moy(g$angle_segment_plan_deg))
  })))
}
