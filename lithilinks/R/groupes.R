.ll_selection_groupes <- function(regroupements,variables) {
  if(is.null(regroupements)) return(character())
  if(!is.character(regroupements) || anyNA(regroupements) || any(!nzchar(regroupements)))
    stop('regroupements doit être un vecteur de noms de variables sélectionnées.')
  if(any(!regroupements %in% variables)) stop('Variables de regroupement non sélectionnées : ',
    paste(setdiff(regroupements,variables),collapse=', '))
  unique(regroupements)
}
.ll_partition_liens <- function(E,prefix) {
  a <- E[[paste0(prefix,'_valeur_depart')]];b <- E[[paste0(prefix,'_valeur_arrivee')]]
  sa <- E[[paste0(prefix,'_statut_depart')]];sb <- E[[paste0(prefix,'_statut_arrivee')]]
  radial <- E$modele %in% c('H4_1','H4_2a','H4_2b') & startsWith(E$noeud_depart,'P:')
  n <- nrow(E);kind <- rep('indetermine',n);va <- vb <- rep(NA_character_,n)
  for(i in seq_len(n)) {
    if(radial[i]) {
      if(sa[i]=='homogene') {kind[i]<-'rayon_H4_par_piece';va[i]<-a[i]}
    } else if(sa[i]=='homogene' && sb[i]=='homogene') {
      if(a[i]==b[i]) {kind[i]<-'intra_modalite';va[i]<-a[i]}
      else {kind[i]<-'inter_modalites';v<-sort(c(a[i],b[i]),method='radix');va[i]<-v[1];vb[i]<-v[2]}
    }
  }
  data.frame(classe=kind,modalite_a=va,modalite_b=vb,stringsAsFactors=FALSE)
}
.ll_export_groupes <- function(r) {
  vars <- r$regroupements
  dest <- file.path(r$sortie,'analyse','groupes');dir.create(dest,showWarnings=FALSE,recursive=TRUE)
  rows <- list();variable_rows <- list();save <- function(x,path) utils::write.csv(x,path,row.names=FALSE,na='',fileEncoding='UTF-8')
  if(!length(vars)) return(list(index=data.frame(),variables=data.frame()))
  E <- r$segments
  if(!is.null(E) && !'type_liaison' %in% names(E)) E$type_liaison <- r$donnees$type_liaison[match(E$id_liaison,r$donnees$id_liaison)]
  params <- utils::read.csv(file.path(r$sortie,'parametres.csv'),colClasses='character')
  epsg <- as.integer(params$valeur[match('epsg',params$parametre)])
  folders <- .ll_dossiers_lisibles(vars,reserves=c('index_groupes.csv','index_variables.csv','LIRE_MOI.txt'))
  for(j in seq_along(vars)) {
    var <- vars[j];folder <- folders[j];vd <- file.path(dest,folder);dir.create(vd,showWarnings=FALSE)
    variable_rows[[j]] <- data.frame(variable=var,dossier=folder)
    local_rows <- summaries <- detailed <- orientation_rows <- list()
    values <- as.character(r$donnees_source[[var]])
    missing <- is.na(values)|!nzchar(trimws(values));values[missing]<-NA_character_
    modalities <- unique(values)
    effectifs <- ll_bind(lapply(modalities,function(v) {
      use <- if(is.na(v)) is.na(values) else !is.na(values)&values==v
      data.frame(modalite=v,manquante=is.na(v),nb_pieces=sum(use),nb_lots=length(unique(r$donnees$id_liaison[use])),nb_xyz=sum(r$donnees$ok[use]),nb_xy=sum(r$donnees$ok_xy[use]))
    }))
    save(effectifs,file.path(vd,'effectifs_pieces.csv'))
    save(r$donnees_source[,unique(c('id_piece','id_liaison',var)),drop=FALSE],file.path(vd,'pieces_modalites.csv'))
    pref <- r$attributs$selection$prefixe_export[match(var,r$attributs$selection$champ_source)]
    partition <- if(is.null(E) || !nrow(E)) data.frame() else .ll_partition_liens(E,pref)
    distinct <- unique(partition)
    subdirs <- .ll_dossiers_lisibles(.ll_libelles_groupes(distinct))
    for(k in seq_len(nrow(distinct))) {
      same <- function(x,v) if(is.na(v)) is.na(x) else !is.na(x)&x==v
      mask <- partition$classe==distinct$classe[k] & same(partition$modalite_a,distinct$modalite_a[k]) & same(partition$modalite_b,distinct$modalite_b[k])
      ee <- E[mask,,drop=FALSE];subdir <- subdirs[k];gd <- file.path(vd,subdir);dir.create(gd,showWarnings=FALSE)
      # Conserver les centres/références de la représentation initiale ; aucune reconstruction par sous-groupe.
      keep <- rep(FALSE,nrow(r$noeuds))
      for(i in seq_len(nrow(ee))) keep <- keep | (r$noeuds$id_liaison==ee$id_liaison[i] & r$noeuds$modele==ee$modele[i] & r$noeuds$noeud %in% c(ee$noeud_depart[i],ee$noeud_arrivee[i]))
      nn <- r$noeuds[keep,,drop=FALSE]
      save(ee,file.path(gd,'segments.csv'));save(nn,file.path(gd,'noeuds.csv'))
      gpkg <- file.path(gd,'liaisons.gpkg')
      if(file.exists(gpkg)) unlink(gpkg)
      for(m in unique(ee$modele)) {
        layer <- sf::st_as_sf(ee[ee$modele==m,,drop=FALSE],wkt='wkt',crs=epsg)
        sf::st_write(layer,gpkg,layer=m,layer_options='GEOMETRY_NAME=geom',quiet=TRUE)
        np <- nn[nn$modele==m,,drop=FALSE];coords <- if(m=='H5') c('X','Y') else c('X','Y','Z')
        np <- np[complete.cases(np[coords]),,drop=FALSE]
        if(nrow(np)) sf::st_write(sf::st_as_sf(np,coords=coords,crs=epsg,remove=FALSE),gpkg,
          layer=paste0('points_',m),layer_options='GEOMETRY_NAME=geom',quiet=TRUE)
        for(name in c(m,paste0('points_',m))) {
          qml <- file.path(r$sortie,paste0(name,'.qml'))
          if(file.exists(qml)) file.copy(qml,file.path(gd,paste0(name,'.qml')),overwrite=TRUE)
        }
      }
      # Reprendre les styles intégrés pour le chargement automatique dans QGIS.
      .ll_copier_styles(file.path(r$sortie,'liaisons.gpkg'),gpkg)
      metrics <- list();keys <- c('id_liaison','modele','type_liaison','type_lien','sous_type','lot_incomplet')
      groups <- split(seq_len(nrow(ee)),interaction(ee[keys],drop=TRUE))
      for(ii in groups) for(dim in c('XY','XYZ')) {
        g <- ee[ii,,drop=FALSE];if(g$modele[1]=='H5' && dim=='XYZ') next
        metrics[[length(metrics)+1L]] <- cbind(g[1,keys,drop=FALSE],dimension=dim,
          ll_stats(g[[if(dim=='XY') 'longueur_2d' else 'longueur_3d']]))
      }
      met <- ll_bind(metrics);save(met,file.path(gd,'indicateurs_liens.csv'))
      ori <- .ll_export_orientations(ee,r$donnees,file.path(gd,'orientations'),r$pas_orientation,r$cone_orientation)
      record <- cbind(variable=var,distinct[k,,drop=FALSE],dossier=paste(folder,subdir,sep='/'),
        nb_liaisons=nrow(ee),nb_lots=length(unique(ee$id_liaison)))
      rows[[length(rows)+1L]] <- record
      local_record <- record;local_record$dossier <- subdir
      local_rows[[length(local_rows)+1L]] <- local_record
      aggregate <- .ll_synthese_longueurs(ee)
      if(nrow(aggregate)) summaries[[length(summaries)+1L]] <- cbind(local_record[rep(1L,nrow(aggregate)),c('variable','classe','modalite_a','modalite_b','dossier'),drop=FALSE],aggregate)
      if(nrow(met)) detailed[[length(detailed)+1L]] <- cbind(local_record[rep(1L,nrow(met)),c('variable','classe','modalite_a','modalite_b','dossier'),drop=FALSE],met)
      ori_global <- .ll_export_orientations(ee,r$donnees,file.path(gd,'orientations_generales'),r$pas_orientation,r$cone_orientation,par_modele=TRUE)
      if(nrow(ori_global$index)) orientation_rows[[length(orientation_rows)+1L]] <- cbind(local_record[rep(1L,nrow(ori_global$index)),c('variable','classe','modalite_a','modalite_b','dossier'),drop=FALSE],ori_global$index)
      label <- paste(var,distinct$classe[k],distinct$modalite_a[k],distinct$modalite_b[k],sep=' / ')
      figs <- if(nrow(ori$index)) paste0('<ul>',paste0('<li><a href="orientations/',ori$index$figure,'.svg">',
        ll_escape(paste(ori$index$modele,ori$index$type_liaison,ori$index$sous_type,ori$index$qualite)),
        '</a></li>',collapse=''),'</ul>') else '<p>Aucune figure.</p>'
      html <- paste0('<!doctype html><html lang="fr"><meta charset="utf-8">',ll_css(),'<body><main class="ll-analyse"><h1>',ll_escape(label),'</h1>',
        '<p>Les géométries originales sont conservées. Pour H4 : sélection selon la pièce de départ, centre/référence du lot entier maintenu. ',
        'Pour les autres modèles : liens intra-modalité, inter-modalités et indéterminés séparés. Aucune ligne n’est coupée ni reconstruite.</p>',
        '<h2>Effectifs</h2>',ll_table(record),'<h2>Indicateurs par lot et relation</h2>',ll_table(met,60),
        '<h2>Orientations globales par modèle</h2>',ll_table(ori_global$synthese,20),.ll_figures_liens(ori_global$index,'orientations_generales'),
        '<h2>Orientations détaillées</h2>',ll_table(ori$synthese,40),figs,
        '<p>Exports : segments.csv, noeuds.csv, indicateurs_liens.csv et liaisons.gpkg. ',
        'Les points incluent les extrémités nécessaires, même si leur modalité diffère. Pas de nouvel ajustement des centres ou des enveloppes par modalité.</p></main></body></html>')
      writeLines(html,file.path(gd,'RAPPORT_GROUPE.html'),useBytes=TRUE)
    }
    ix <- ll_bind(local_rows);sy <- ll_bind(summaries);de <- ll_bind(detailed);oi <- ll_bind(orientation_rows)
    save(ix,file.path(vd,'index_modalites.csv'));save(sy,file.path(vd,'synthese_modalites_modeles.csv'))
    save(de,file.path(vd,'indicateurs_detailles.csv'));save(oi,file.path(vd,'index_orientations_generales.csv'))
    .ll_rapport_variable(r,var,vd,effectifs,ix,sy,de,oi)
  }
  index <- ll_bind(rows);save(index,file.path(dest,'index_groupes.csv'))
  var_index <- ll_bind(variable_rows);save(var_index,file.path(dest,'index_variables.csv'))
  writeLines(c('Chaque variable est analysée séparément ; aucun croisement automatique entre variables.',
    'H4 : rayons regroupés selon la pièce de départ ; centre du lot entier inchangé.',
    'Autres H : intra-modalité, inter-modalités (paire non ordonnée), indéterminé. Une liaison figure dans un seul groupe par variable.',
    'Les colonnes numériques ne sont pas discrétisées : chaque valeur distincte devient une modalité. Choisir des variables catégorielles.',
    'Les variables sélectionnées mais non demandées comme regroupement restent des attributs.',
    'Pour comparer les zones, tenir compte des lots partagés entre groupes et des effectifs. Les centroïdes hétérogènes ne reçoivent pas une catégorie arbitraire.'),file.path(dest,'LIRE_MOI.txt'),useBytes=TRUE)
  list(index=index,variables=var_index)
}
.ll_copier_styles <- function(source,dest) {
  a <- DBI::dbConnect(RSQLite::SQLite(),source);on.exit(DBI::dbDisconnect(a))
  if(!DBI::dbExistsTable(a,'layer_styles')) return(invisible(NULL))
  tab <- DBI::dbReadTable(a,'layer_styles')
  b <- DBI::dbConnect(RSQLite::SQLite(),dest);on.exit(DBI::dbDisconnect(b),add=TRUE)
  actual <- DBI::dbGetQuery(b,'SELECT table_name FROM gpkg_contents')$table_name
  tab <- tab[tab$f_table_name %in% actual,,drop=FALSE]
  DBI::dbWriteTable(b,'layer_styles',tab,overwrite=TRUE,row.names=FALSE)
  invisible(NULL)
}
