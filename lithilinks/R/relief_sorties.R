.ll_styles_relief <- function(gpkg,dest) {
  if(!file.exists(gpkg)) return(invisible(NULL))
  couches <- sf::st_layers(gpkg)$name
  con <- DBI::dbConnect(RSQLite::SQLite(),gpkg)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbWithTransaction(con,{
    DBI::dbExecute(con,"CREATE TABLE IF NOT EXISTS layer_styles (id INTEGER PRIMARY KEY AUTOINCREMENT, f_table_catalog TEXT, f_table_schema TEXT, f_table_name TEXT, f_geometry_column TEXT, styleName TEXT, styleQML TEXT, styleSLD TEXT, useAsDefault BOOLEAN, description TEXT, owner TEXT, ui TEXT, update_time DATETIME DEFAULT CURRENT_TIMESTAMP)")
    for(n in couches) {
      f <- system.file('styles','relief',paste0(n,'.qml'),package='lithilinks')
      if(!nzchar(f)) next
      qml <- paste(readLines(f,warn=FALSE,encoding='UTF-8'),collapse='\n')
      DBI::dbExecute(con,"INSERT INTO layer_styles(f_table_catalog,f_table_schema,f_table_name,f_geometry_column,styleName,styleQML,useAsDefault) SELECT '','',table_name,column_name,?, ?,1 FROM gpkg_geometry_columns WHERE table_name=?",params=list(n,qml,n))
      if(!file.copy(f,dest)) stop('Échec de copie du style ',n)
    }
  })
}
.ll_distinct_axes <- function(s) {
  if(NROW(s)==0L) return(data.frame())
  s[!duplicated(s[c('id_liaison','modele','id_axe')]),c('id_liaison','modele','id_axe','type_lien','sous_type','azimut_axe_deg'),drop=FALSE]
}
.ll_roses_axes <- function(d,pas,dest) {
  if(!nrow(d)) return(data.frame())
  bornes <- seq(0,180,by=pas)
  tab <- list()
  for(m in unique(d$modele)) {
    g <- d[d$modele==m & is.finite(d$azimut_axe_deg),,drop=FALSE]
    counts <- tabulate(findInterval(g$azimut_axe_deg%%180,bornes),nbins=length(bornes)-1)
    tab[[m]] <- data.frame(modele=m,de_deg=head(bornes,-1),a_deg=tail(bornes,-1),n_axes=counts)
    if(!nrow(g)) next
    path <- file.path(dest,paste0('rose_axes_',m,'.svg'))
    grDevices::svg(path,width=6.5,height=6.5)
    tryCatch({
      .ll_dessiner_rose_axes(m,bornes,counts)
    },finally=grDevices::dev.off())
  }
  do.call(rbind,unname(tab))
}
.ll_profils_svg <- function(s,dest) {
  if(!nrow(s)) return(invisible(NULL))
  ident <- unique(s$id_profil)
  for(i in seq_along(ident)) {
    g <- s[s$id_profil==ident[i],,drop=FALSE]
    grDevices::svg(file.path(dest,sprintf('coupe_%03d.svg',i)),width=9,height=4)
    tryCatch({
      graphics::plot(range(g$abscisse_m),range(c(g$z_bas_m,g$z_haut_m)),type='n',
        xlab='Distance le long du transect (m)',ylab='Altitude (m)',main=ident[i])
      for(ix in split(seq_len(nrow(g)),interaction(g$id_liaison,g$troncon,drop=TRUE))) {
        a <- g[ix,,drop=FALSE]
        graphics::polygon(c(a$abscisse_m,rev(a$abscisse_m)),c(a$z_bas_m,rev(a$z_haut_m)),
          col=grDevices::adjustcolor('#65849b',alpha.f=.3),border='#465774')
        graphics::text(mean(a$abscisse_m),max(a$z_haut_m),a$id_liaison[1],cex=.65,pos=3)
      }
    },finally=grDevices::dev.off())
  }
}

.ll_dessiner_rose_axes <- function(m,bornes,counts) {
      graphics::par(mar=c(1,1,3,1));graphics::plot.new()
      graphics::plot.window(c(-1.28,1.28),c(-1.28,1.28),asp=1)
      for(i in seq_along(counts)) for(offset in c(0,180)) {
        t <- (seq(bornes[i],bornes[i+1],length.out=16)+offset)*pi/180
        rayon <- sqrt(counts[i]/max(counts))
        graphics::polygon(c(0,rayon*sin(t)),c(0,rayon*cos(t)),col='#849bb0',border='white')
        if(offset==0 && counts[i]>0) graphics::text(1.09*sin(mean(t)),1.09*cos(mean(t)),counts[i],cex=.65)
      }
      graphics::text(0,1.22,'N');graphics::title(main=paste(m,'·',sum(counts),'axes en plan'))
}
