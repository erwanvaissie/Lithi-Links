# ===== 15 · Enveloppes convexes XY des lots (indépendantes des H) =====
lithi_enveloppes <- function(d, crs, f_crs, out, gpkg) {
  rows <- list(); shapes <- list()
  for(lot in unique(d$id_liaison)) {
    rr <- d[d$id_liaison==lot,,drop=FALSE]
    ok <- complete.cases(rr[c("X","Y")])
    xy <- unique(as.matrix(rr[ok,c("X","Y"),drop=FALSE]))
    status <- if(!any(ok)) "sans_xy" else if(nrow(xy)<3L) "moins_de_3_positions_xy" else "a_calculer"
    area <- perimeter <- NA_real_
    hull <- NULL
    if(status=="a_calculer") {
      xy <- xy[order(xy[,1],xy[,2]),,drop=FALSE]
      hull <- sf::st_convex_hull(sf::st_sfc(sf::st_multipoint(xy),crs=crs))
      if(as.character(sf::st_geometry_type(hull))[1]!="POLYGON") {
        status <- "positions_alignees"
      } else {
        area <- as.numeric(sf::st_area(hull))*f_crs^2
        perimeter <- as.numeric(sf::st_length(sf::st_boundary(hull)))*f_crs
        if(!is.finite(area) || area<=0) {
          status <- "surface_nulle"; area <- perimeter <- NA_real_
        } else status <- if(all(ok)) "calcule" else "calcule_xy_incomplets"
      }
    }
    row <- data.frame(id_liaison=lot,type_liaison=rr$type_liaison[1],
      statut=status,nb_pieces=nrow(rr),nb_xy_localisees=sum(ok),
      nb_positions_xy=nrow(xy),nb_xy_absentes=sum(!ok),
      ids_xy_absentes=paste(rr$id_piece[!ok],collapse="|"),
      nb_z_absents_parmi_xy=sum(ok & is.na(rr$Z)),
      partiel_xy=as.integer(any(!ok)),surface_m2=area,perimetre_m=perimeter,
      dimension="XY",source_points="pieces_reelles",stringsAsFactors=FALSE)
    rows[[length(rows)+1L]] <- row
    if(status %in% c("calcule","calcule_xy_incomplets"))
      shapes[[length(shapes)+1L]] <- sf::st_sf(row,geometry=hull)
  }
  report <- do.call(rbind,rows)
  write.csv(report,file.path(out,"rapport_enveloppes.csv"),row.names=FALSE,na="",fileEncoding="UTF-8")
  polygons <- if(length(shapes)) do.call(rbind,shapes) else NULL
  if(!is.null(polygons)) {
    sf::st_write(polygons,gpkg,layer="enveloppes_lots",layer_options="GEOMETRY_NAME=geom",quiet=TRUE)
    qml <- '<qgis version="3.40" styleCategories="Symbology"><renderer-v2 type="singleSymbol" symbollevels="0"><symbols><symbol name="0" type="fill" alpha="1"><layer class="SimpleFill" enabled="1"><Option type="Map"><Option name="color" value="80,125,160,30" type="QString"/><Option name="outline_color" value="45,80,110,255" type="QString"/><Option name="outline_style" value="solid" type="QString"/><Option name="outline_width" value="0.35" type="QString"/><Option name="outline_width_unit" value="MM" type="QString"/><Option name="style" value="solid" type="QString"/></Option></layer></symbol></symbols></renderer-v2></qgis>'
    writeLines(qml,file.path(out,"enveloppes_lots.qml"),useBytes=TRUE)
    con <- DBI::dbConnect(RSQLite::SQLite(),gpkg)
    tryCatch({
      DBI::dbExecute(con,"CREATE TABLE IF NOT EXISTS layer_styles (id INTEGER PRIMARY KEY AUTOINCREMENT, f_table_catalog TEXT, f_table_schema TEXT, f_table_name TEXT, f_geometry_column TEXT, styleName TEXT, styleQML TEXT, styleSLD TEXT, useAsDefault BOOLEAN, description TEXT, owner TEXT, ui TEXT, update_time DATETIME DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ','now')))")
      DBI::dbExecute(con,"INSERT INTO layer_styles (f_table_catalog,f_table_schema,f_table_name,f_geometry_column,styleName,styleQML,styleSLD,useAsDefault,description,owner,ui) VALUES ('','','enveloppes_lots','geom','Lithi_Links_enveloppes',?,'',1,'Enveloppes convexes XY des pieces reelles','','')",params=list(qml))
    },finally=DBI::dbDisconnect(con))
  }
  writeLines(c("Enveloppes convexes XY : une par lot, independamment des modeles H.",
    "Couche enveloppes_lots dans liaisons.gpkg si au moins un polygone est calculable.",
    "Toutes les pieces avec XY sont utilisees, meme si Z manque ; aucun centroide ajoute.",
    "Les lots degeneres ne sont pas transformes en polygones artificiels : voir rapport_enveloppes.csv.",
    "Surfaces en m2 et perimetres en m ; ce sont des emprises planimetriques, pas des volumes ni des surfaces d'occupation demontrees."),
    file.path(out,"LIRE_MOI_enveloppes.txt"),useBytes=TRUE)
  invisible(list(polygones=polygons,rapport=report))
}



