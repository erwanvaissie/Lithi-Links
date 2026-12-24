# Les points sont centrés en mètres pour tous les calculs numériques.
.ll_norme <- function(x) sqrt(sum(x*x))
.ll_acos <- function(x) acos(pmin(1,pmax(-1,x)))*180/pi
.ll_forme <- function(p,tol) {
  centre <- colMeans(p)
  q <- sweep(p,2,centre)
  e <- eigen(crossprod(q)/nrow(p),symmetric=TRUE)
  rayons <- sqrt(pmax(e$values,0))
  rang <- sum(rayons>max(tol,rayons[1]*1e-8))
  n <- e$vectors[,3]
  if(n[3]<0) n <- -n
  plan_defini <- rang>=2 && (rayons[2]-rayons[3])>max(tol,rayons[1]*1e-8)
  incl <- if(plan_defini) .ll_acos(n[3]) else NA_real_
  az <- if(plan_defini && .ll_norme(n[1:2])>1e-8 && abs(n[3])>1e-8)
    (atan2(n[1],n[2])*180/pi)%%360 else NA_real_
  list(centre=centre,axes=e$vectors,r=rayons,rang=rang,plan_defini=plan_defini,n=n,incl=incl,az=az)
}
.ll_cercle <- function(f,a,b) {
  t <- seq(0,2*pi,length.out=73)
  sweep(outer(cos(t),f$axes[,a]*f$r[a])+outer(sin(t),f$axes[,b]*f$r[b]),2,f$centre,'+')
}
.ll_dispersion <- function(f) {
  if(f$rang==0) return(NULL)
  if(f$rang==1) return(list(sweep(outer(c(-1,1),f$axes[,1]*f$r[1]),2,f$centre,'+')))
  if(f$rang==2) return(list(.ll_cercle(f,1,2)))
  # Parallèles et méridiens d'un ellipsoïde à un écart-type.
  point <- function(lon,lat) {
    u <- cbind(cos(lat)*cos(lon),cos(lat)*sin(lon),sin(lat)+0*lon)
    sweep(sweep(u,2,f$r,'*') %*% t(f$axes),2,f$centre,'+')
  }
  c(lapply(seq(-60,60,30)*pi/180,function(v) point(seq(0,2*pi,length.out=73),v)),
    lapply(seq(0,150,30)*pi/180,function(v) point(v,seq(0,2*pi,length.out=73))))
}
.ll_formes_lots <- function(d,fac,tol) {
  bilan <- faces <- lignes <- normales <- list()
  for(id in unique(d$id_liaison)) {
    g <- d[d$id_liaison==id,c('X','Y','Z')]
    p <- as.matrix(g[complete.cases(g),,drop=FALSE])*fac
    f <- if(nrow(p)) .ll_forme(p,tol) else NULL
    u <- unique(p)
    statut <- if(nrow(p)<nrow(g)) 'coordonnees_manquantes' else if(nrow(u)<4) 'moins_de_4_positions' else if(f$rang<3) 'coplanaire_ou_degenere' else 'eligible'
    volume <- surface <- stabilite <- NA_real_
    if(statut=='eligible') {
      centre <- colMeans(u)
      hull <- tryCatch(geometry::convhulln(sweep(u,2,centre),options='Qt',output.options='FA'),error=function(e) NULL)
      if(is.null(hull)) statut <- 'echec_enveloppe' else {
        volume <- hull$vol; surface <- hull$area
        faces[[id]] <- lapply(seq_len(nrow(hull$hull)),function(i) u[hull$hull[i,],,drop=FALSE]/fac)
      }
    }
    if(!is.null(f)) {
      fils <- .ll_dispersion(f)
      lignes[[id]] <- lapply(fils,function(x) x/fac)
      if(f$plan_defini) {
        normales[[id]] <- f
        if(nrow(p)>=4) {
          differences <- vapply(seq_len(nrow(p)),function(i) {
            v <- .ll_forme(p[-i,,drop=FALSE],tol)
            if(!v$plan_defini) NA_real_ else .ll_acos(abs(sum(f$n*v$n)))
          },numeric(1))
          if(all(is.finite(differences))) stabilite <- max(differences)
        }
      }
    }
    radii <- if(is.null(f)) rep(NA_real_,3) else f$r
    rang <- if(is.null(f)) NA_integer_ else f$rang
    bilan[[id]] <- data.frame(id_liaison=id,n_pieces=nrow(g),n_xyz=nrow(p),positions_xyz=nrow(u),
      rang=rang,forme=if(is.na(rang)) 'indisponible' else c('point','axe','ellipse','ellipsoide')[rang+1L],
      statut_volume=statut,volume_m3=volume,surface_m2=surface,
      azimut_axe1_deg=if(!is.null(f) && f$rang>=1 && radii[1]-radii[2]>tol && .ll_norme(f$axes[1:2,1])>1e-8) (atan2(f$axes[1,1],f$axes[2,1])*180/pi)%%180 else NA_real_,
      plongee_axe1_deg=if(!is.null(f) && f$rang>=1 && radii[1]-radii[2]>tol) asin(min(1,abs(f$axes[3,1])))*180/pi else NA_real_,
      rayon1_m=radii[1],rayon2_m=radii[2],epaisseur_rms_m=radii[3],
      planarite=if(is.finite(radii[1]) && radii[1]>0) (radii[2]^2-radii[3]^2)/radii[1]^2 else NA_real_,
      statut_plan=if(is.null(f)||f$rang<2) "rang_insuffisant" else if(!f$plan_defini) "normale_non_unique" else "ajuste",
      pendage_deg=if(is.null(f)) NA_real_ else f$incl,azimut_descente_deg=if(is.null(f)) NA_real_ else f$az,
      variation_max_retrait_deg=stabilite)
  }
  list(bilan=do.call(rbind,unname(bilan)),faces=faces,lignes=lignes,normales=normales)
}

# Intersection avec le plan vertical de chaque tronçon, puis découpe à sa longueur.
.ll_section <- function(faces,a,b,tol) {
  v <- b-a; longueur <- .ll_norme(v)
  if(longueur<=tol) return(NULL)
  u <- v/longueur; n <- c(-u[2],u[1])
  morceaux <- lapply(faces,function(t) {
    xy <- sweep(t[,1:2,drop=FALSE],2,a)
    h <- drop(xy %*% n); h[abs(h)<tol] <- 0
    p <- cbind(drop(xy%*%u),t[,3])
    coupe <- p[h==0,,drop=FALSE]
    for(i in 1:3) {
      j <- i%%3+1
      if(h[i]*h[j]<0) coupe <- rbind(coupe,p[i,]+h[i]/(h[i]-h[j])*(p[j,]-p[i,]))
    }
    coupe
  })
  p <- unique(do.call(rbind,morceaux))
  if(nrow(p)<2) return(NULL)
  poly <- p[grDevices::chull(p),,drop=FALSE]
  poly <- rbind(poly,poly[1,])
  t0 <- max(0,min(poly[,1])); t1 <- min(longueur,max(poly[,1]))
  if(t1-t0<=tol) return(NULL)
  ab <- sort(unique(c(t0,poly[poly[,1]>t0 & poly[,1]<t1,1],t1)))
  hauteur <- function(x) {
    z <- numeric()
    for(i in seq_len(nrow(poly)-1L)) {
      q <- poly[i,];s <- poly[i+1,]
      if(x<min(q[1],s[1])-tol || x>max(q[1],s[1])+tol) next
      if(abs(s[1]-q[1])<tol) z <- c(z,q[2],s[2]) else
        z <- c(z,q[2]+(x-q[1])/(s[1]-q[1])*(s[2]-q[2]))
    }
    range(z)
  }
  h <- vapply(ab,hauteur,numeric(2))
  data.frame(distance=ab,X=a[1]+u[1]*ab,Y=a[2]+u[2]*ab,bas=h[1,],haut=h[2,])
}
.ll_ecrire_couche <- function(attrs,geoms,crs,gpkg,couche) {
  if(!length(geoms)) return(invisible(NULL))
  s <- sf::st_sf(attrs,geometry=sf::st_sfc(geoms,crs=crs))
  sf::st_write(s,gpkg,layer=couche,quiet=TRUE,delete_layer=TRUE,layer_options='GEOMETRY_NAME=geom')
}
.ll_geopackage <- function(formes,crs,gpkg) {
  polys <- fils <- list(); ids <- types <- lots <- character()
  for(id in names(formes$faces)) for(m in formes$faces[[id]]) {
    polys[[length(polys)+1L]] <- sf::st_polygon(list(unname(rbind(m,m[1,]))),dim='XYZ')
    ids <- c(ids,id)
  }
  for(id in names(formes$lignes)) for(m in formes$lignes[[id]]) {
    fils[[length(fils)+1L]] <- sf::st_linestring(unname(m),dim='XYZ')
    lots <- c(lots,id)
    types <- c(types,formes$bilan$forme[match(id,formes$bilan$id_liaison)])
  }
  .ll_ecrire_couche(data.frame(id_liaison=ids),polys,crs,gpkg,'enveloppes_faces')
  .ll_ecrire_couche(data.frame(id_liaison=lots,forme=types),fils,crs,gpkg,'dispersion_xyz')
}
.ll_coupes <- function(transects,formes,crs,fac,tol,gpkg) {
  if(is.null(transects)) return(data.frame())
  s <- .ll_vecteur(transects,crs,'LINESTRING')
  geoms <- records <- tables <- list()
  noms <- if('id_profil' %in% names(s)) as.character(s$id_profil) else as.character(seq_len(nrow(s)))
  if(anyNA(noms)||anyDuplicated(noms)||any(!nzchar(noms))) stop('Les id_profil doivent être renseignés et uniques.')
  for(k in seq_len(nrow(s))) {
    p <- sf::st_coordinates(sf::st_geometry(s)[[k]])[,1:2,drop=FALSE]; cumul <- 0
    for(i in seq_len(nrow(p)-1L)) {
      for(id in names(formes$faces)) {
        sec <- .ll_section(formes$faces[[id]],p[i,],p[i+1,],tol/fac)
        if(is.null(sec)) next
        info <- data.frame(id_profil=noms[k],troncon=i,id_liaison=id)
        tables[[length(tables)+1L]] <- data.frame(info,abscisse_m=(cumul+sec$distance)*fac,
          X=sec$X,Y=sec$Y,z_bas_m=sec$bas*fac,z_haut_m=sec$haut*fac)
        for(bord in c('bas','haut')) {
          geoms[[length(geoms)+1L]] <- sf::st_linestring(as.matrix(sec[c('X','Y',bord)]),dim='XYZ')
          records[[length(records)+1L]] <- data.frame(info,bord=bord)
        }
      }
      cumul <- cumul+.ll_norme(p[i+1,]-p[i,])
    }
  }
  .ll_ecrire_couche(do.call(rbind,records),geoms,crs,gpkg,'coupes_enveloppes')
  if(length(tables)) do.call(rbind,tables) else data.frame()
}
