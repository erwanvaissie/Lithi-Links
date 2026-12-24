.ll_options_angles <- function(pas,cone) {
  if(!is.numeric(pas) || length(pas)!=1L || !is.finite(pas) || pas<=0 || pas>90 || abs(90/pas-round(90/pas))>1e-8)
    stop('pas_orientation doit être un diviseur positif de 90 (par exemple 5, 10, 15).')
  if(!is.numeric(cone) || length(cone)!=1L || !is.finite(cone) || cone<=0 || cone>=90)
    stop('cone_orientation doit être strictement compris entre 0 et 90 degrés.')
}
.ll_angles <- function(p,q,orientee=0L,facteur=1) {
  v <- (q-p)*facteur;h <- sqrt(sum(v[1:2]^2));is3 <- length(v)==3L && all(is.finite(v))
  longueur <- sqrt(sum(v^2));zero <- !is.finite(longueur) || longueur<=1e-9
  az <- if(h>1e-9) (atan2(v[1],v[2])*180/pi)%%360 else NA_real_
  incl <- if(is3 && !zero) atan2(abs(v[3]),h)*180/pi else NA_real_
  u <- rep(NA_real_,3);sx <- sy <- NA_real_
  if(is3 && !zero) {
    u <- v/longueur
    # Axes sans sens : rabattement dans l'hémisphère inférieur.
    if(u[3]>0 || (abs(u[3])<1e-15 && is.finite(az) && az>=180)) u <- -u
    rayon <- sqrt(max(0,1+u[3]))
    hh <- sqrt(sum(u[1:2]^2))
    sx <- if(hh>1e-15) rayon*u[1]/hh else 0
    sy <- if(hh>1e-15) rayon*u[2]/hh else 0
  }
  data.frame(azimut_directionnel_deg=if(orientee==1L && !zero) az else NA_real_,
    azimut_axial_deg=if(!zero) az%%180 else NA_real_,inclinaison_deg=incl,
    delta_z_m=if(is3) v[3] else NA_real_,
    statut_orientation=if(zero) 'segment_nul' else if(!is3) 'xy_seulement' else if(h<=1e-9) 'vertical' else 'xyz',
    schmidt_x=sx,schmidt_y=sy,axe_unitaire_x=u[1],axe_unitaire_y=u[2],axe_unitaire_z=u[3])
}
.ll_classes_angles <- function(x,maximum,pas) {
  x <- x[is.finite(x)]
  # 90° reste dans la dernière classe d'inclinaison, pas dans une classe vide supplémentaire.
  idx <- pmin(floor(x/pas)+1L,as.integer(round(maximum/pas)))
  data.frame(debut_deg=seq(0,maximum-pas,by=pas),fin_deg=seq(pas,maximum,by=pas),
    effectif=tabulate(idx,nbins=round(maximum/pas)))
}
.ll_densite_axes <- function(u,x,y,cone) {
  z <- matrix(NA_real_,length(x),length(y))
  if(!nrow(u)) return(z)
  for(i in seq_along(x)) for(j in seq_along(y)) {
    r2 <- x[i]^2+y[j]^2
    if(r2<=1) {
      vv <- c(x[i]*sqrt(2-r2),y[j]*sqrt(2-r2),r2-1)
      z[i,j] <- 100*mean(abs(as.vector(u%*%vv))>=cos(cone*pi/180)-1e-12)
    }
  }
  z
}
.ll_panneaux_angles <- function(g,pas,cone,titre) {
  old <- graphics::par(no.readonly=TRUE);on.exit(graphics::par(old))
  graphics::par(mfrow=c(1,3),mar=c(3,2,4,1),oma=c(3,0,3,0))
  counts <- .ll_classes_angles(g$azimut_axial_deg,180,pas)
  maximum <- max(1,counts$effectif)
  graphics::plot.new();graphics::plot.window(xlim=c(-1.28,1.28),ylim=c(-1.28,1.28),asp=1)
  theta <- seq(0,2*pi,length.out=361)
  for(radius in c(.25,.5,.75,1)) graphics::lines(radius*sin(theta),radius*cos(theta),col='grey80')
  for(i in seq_len(nrow(counts))) for(offset in c(0,180)) {
    a <- seq(counts$debut_deg[i]+offset,counts$fin_deg[i]+offset,length.out=12)*pi/180
    radius <- sqrt(counts$effectif[i]/maximum)
    graphics::polygon(c(0,radius*sin(a),0),c(0,radius*cos(a),0),col='#6d9fae',border='grey30')
    mid <- mean(range(a));graphics::text(1.10*sin(mid),1.10*cos(mid),counts$effectif[i],cex=.55)
  }
  graphics::text(c(0,1.25,0,-1.25),c(1.25,0,-1.25,0),c('N grille','E','S','O'),cex=.75)
  graphics::title(main=paste0('Azimuts axiaux — n = ',sum(counts$effectif)),cex.main=.9)
  graphics::mtext('Effectifs par classe ; miroir ≠ double effectif',side=1,line=1,cex=.65)
  inc <- .ll_classes_angles(g$inclinaison_deg,90,pas)
  maximum <- max(1,inc$effectif)
  graphics::plot.new();graphics::plot.window(xlim=c(-.15,1.25),ylim=c(-1.25,.15),asp=1)
  theta <- seq(0,pi/2,length.out=100)
  graphics::lines(c(0,1),c(0,0));graphics::lines(c(0,0),c(0,-1));graphics::lines(cos(theta),-sin(theta))
  for(i in seq_len(nrow(inc))) {
    a <- seq(inc$debut_deg[i],inc$fin_deg[i],length.out=12)*pi/180;r <- sqrt(inc$effectif[i]/maximum)
    graphics::polygon(c(0,r*cos(a),0),c(0,-r*sin(a),0),col='#b6b6b6',border='grey30')
    mid <- mean(range(a));graphics::text(1.1*cos(mid),-1.1*sin(mid),inc$effectif[i],cex=.65)
  }
  graphics::text(c(1,0),c(.09,-1.2),c('0° horizontal','90° vertical'),cex=.7)
  graphics::title(main=paste0('Inclinaisons — n = ',sum(inc$effectif)),cex.main=.9)
  graphics::mtext(paste('Classes de',pas,'degrés ; aire ∝ effectif'),side=1,line=1,cex=.65)
  ok <- is.finite(g$schmidt_x)&is.finite(g$schmidt_y);u <- as.matrix(g[ok,c('axe_unitaire_x','axe_unitaire_y','axe_unitaire_z'),drop=FALSE]);n <- sum(ok)
  graphics::plot.new();graphics::plot.window(xlim=c(-1.2,1.35),ylim=c(-1.2,1.2),asp=1)
  if(n>=3L) {
    grid <- seq(-1,1,length.out=61);z <- .ll_densite_axes(u,grid,grid,cone)
    cols <- grDevices::colorRampPalette(c('#fff7ec','#fdbb84','#e34a33','#7f0000'))(32)
    lim <- c(0,max(z,na.rm=TRUE));if(lim[2]==0) lim[2]<-1
    graphics::image(grid,grid,z,add=TRUE,col=cols,zlim=lim,useRaster=FALSE)
    lev <- pretty(lim,n=5);lev <- lev[lev>0 & lev<lim[2]]
    if(length(lev)) graphics::contour(grid,grid,z,levels=lev,add=TRUE,drawlabels=TRUE,labcex=.5,col='#844f38')
    for(k in seq_along(cols)) graphics::rect(1.08,-.8+(k-1)*1.6/32,1.15,-.8+k*1.6/32,col=cols[k],border=NA)
    graphics::text(1.2,c(-.8,.8),format(round(lim,1),trim=TRUE),cex=.55)
  }
  graphics::lines(sin(seq(0,2*pi,length.out=361)),cos(seq(0,2*pi,length.out=361)))
  if(n) graphics::points(g$schmidt_x[ok],g$schmidt_y[ok],pch=16,cex=.45)
  graphics::points(0,0,pch=3,cex=.7)
  graphics::text(c(0,1.02,0,-1.02),c(1.1,0,-1.1,0),c('N grille','90°','180°','270°'),cex=.65,pos=c(3,4,1,2))
  graphics::title(main=paste0('Schmidt inférieur — n = ',n),cex.main=.9)
  graphics::mtext(if(n>=3) paste0('% d’axes dans un cône ±',cone,'°') else 'Densité non tracée : moins de 3 axes XYZ',side=1,line=1,cex=.65)
  graphics::mtext(titre,outer=TRUE,side=3,line=.6,cex=.9)
  graphics::mtext(paste0(nrow(g),' liaisons ; ',length(unique(g$id_liaison)),' lots. Axes de liaisons, pas axes des objets. Nord du repère, non magnétique.'),outer=TRUE,side=1,line=.8,cex=.75)
}
.ll_export_orientations <- function(E,d,dest,pas=10,cone=15,par_modele=FALSE) {
  .ll_options_angles(pas,cone);dir.create(dest,recursive=TRUE,showWarnings=FALSE)
  if(is.null(E) || !nrow(E)) {
    writeLines('Aucune liaison : aucune orientation calculable.',file.path(dest,'LIRE_MOI.txt'))
    for(nom in c('orientations_liaisons','index_figures','effectifs_classes','synthese_orientations'))
      utils::write.csv(data.frame(statut=character()),file.path(dest,paste0(nom,'.csv')),row.names=FALSE)
    return(list(index=data.frame(),classes=data.frame(),synthese=data.frame()))
  }
  if(!'type_liaison' %in% names(E)) E$type_liaison <- d$type_liaison[match(E$id_liaison,d$id_liaison)]
  E$qualite <- ifelse(E$lot_incomplet==1L,'lot_incomplet','lot_complet')
  keys <- if(par_modele) 'modele' else c('modele','type_liaison','type_lien','sous_type','qualite')
  groups <- split(seq_len(nrow(E)),interaction(E[keys],drop=TRUE,lex.order=TRUE))
  rows <- classes <- stats <- list();counter <- 0L
  for(ii in groups) {
    g <- E[ii,,drop=FALSE];counter <- counter+1L;file <- sprintf('orientation_%04d',counter)
    title <- paste(unlist(.ll_table_affichee(g[1,keys,drop=FALSE]),use.names=FALSE),collapse=' / ')
    if(par_modele) title <- paste0(title,' / tous types de liens / toutes donnees disponibles')
    errors <- character()
    for(ext in c('svg','pdf')) {
      opened <- FALSE
      tryCatch({
        if(ext=='svg') grDevices::svg(file.path(dest,paste0(file,'.svg')),width=14,height=5.5)
        else if(capabilities('cairo')) grDevices::cairo_pdf(file.path(dest,paste0(file,'.pdf')),width=14,height=5.5)
        else grDevices::pdf(file.path(dest,paste0(file,'.pdf')),width=14,height=5.5)
        opened <- TRUE;.ll_panneaux_angles(g,pas,cone,title);grDevices::dev.off();opened <- FALSE
      },error=function(e) {if(opened) grDevices::dev.off();errors <<- c(errors,paste(ext,conditionMessage(e)))})
    }
    rows[[counter]] <- cbind(g[1,keys,drop=FALSE],figure=file,n_liaisons=nrow(g),n_lots=length(unique(g$id_liaison)),
      n_azimuts=sum(is.finite(g$azimut_axial_deg)),n_xyz=sum(is.finite(g$inclinaison_deg)),
      n_liens_lots_incomplets=sum(g$lot_incomplet==1L),
      n_ponts=sum(g$sous_type=='pont_lacune_spatiale'),
      niveau=if(par_modele) 'global_par_modele' else 'detail',
      erreurs=paste(errors,collapse=' ; '))
    for(dim in c('azimut','inclinaison')) {
      cts <- .ll_classes_angles(if(dim=='azimut') g$azimut_axial_deg else g$inclinaison_deg,if(dim=='azimut') 180 else 90,pas)
      classes[[length(classes)+1L]] <- cbind(figure=file,dimension=dim,cts)
    }
    az <- g$azimut_axial_deg[is.finite(g$azimut_axial_deg)]*pi/180
    R <- if(length(az)) sqrt(mean(cos(2*az))^2+mean(sin(2*az))^2) else NA_real_
    mu <- if(is.finite(R) && R>1e-10) (atan2(mean(sin(2*az)),mean(cos(2*az)))*90/pi)%%180 else NA_real_
    stats[[counter]] <- cbind(rows[[counter]],orientation_moyenne_axiale_deg=mu,concentration_axiale_R=R,
      n_verticaux=sum(g$statut_orientation=='vertical'),n_nuls=sum(g$statut_orientation=='segment_nul'),
      classe_deg=pas,cone_densite_deg=cone)
  }
  index <- ll_bind(rows);cts <- ll_bind(classes);ss <- ll_bind(stats)
  for(pair in list(list(E,'orientations_liaisons'),list(index,'index_figures'),list(cts,'effectifs_classes'),list(ss,'synthese_orientations')))
    utils::write.csv(pair[[1]],file.path(dest,paste0(pair[[2]],'.csv')),row.names=FALSE,na='',fileEncoding='UTF-8')
  writeLines(c('Azimuts depuis le nord de grille, sens horaire ; axes modulo 180 degrés.',
    'Rose symétrique : les classes opposées représentent les mêmes axes, sans doubler n. Aire des secteurs proportionnelle aux effectifs.',
    'Schmidt = projection équivalente, hémisphère inférieur. Chaleur : pourcentage des axes dans un cône angulaire axial (valeur absolue du produit scalaire).',
    'La chaleur ne représente ni une probabilité de déplacement ni un pourcentage intégrant à 100 sur le disque. Pas de densité pour n<3.',
    'Segments nuls exclus des angles ; verticaux exclus des azimuts, inclus dans les inclinaisons et Schmidt ; H5 uniquement XY.',
    'Poids égal par liaison. Les liaisons et les modèles ne sont pas des observations indépendantes. Aucun test de significativité ni intervalle de confiance automatique.',
    if(par_modele) 'Synthèse par modèle : toutes les liaisons produites incluses une fois, types et complétudes réunis. Aucun lissage supplémentaire ni moyenne des diagrammes de détail.' else 'Groupes séparés par modèle, type de lot, type/sous-type de lien et complétude du lot. Les ponts restent séparés.'),file.path(dest,'LIRE_MOI.txt'),useBytes=TRUE)
  list(index=index,classes=cts,synthese=ss)
}
