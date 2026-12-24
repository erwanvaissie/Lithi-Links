# Rapports séparés par type de lot : aucun résumé ni graphique commun entre
# rapprochements hypothétiques et relations matérielles documentées.
.ll_rapports_types <- function(tables,dictionary,RAP,p,models,out) {
  dest <- file.path(out,'analyse');dir.create(dest,showWarnings=FALSE)
  liens <- character()
  for(type in sort(unique(p$type_liaison))) {
    pp <- p[p$type_liaison==type,,drop=FALSE];ids <- unique(pp$id_liaison)
    rr <- RAP[RAP$id_liaison %in% ids,,drop=FALSE]
    tt <- lapply(tables,function(tab) {
      if(!nrow(tab)) return(tab)
      if('type_liaison' %in% names(tab)) return(tab[tab$type_liaison==type,,drop=FALSE])
      if('id_liaison' %in% names(tab)) return(tab[tab$id_liaison %in% ids,,drop=FALSE])
      stop('Table analytique non attribuable à un type de lot.')
    })
    subout <- file.path(dest,paste0('type_',type))
    subanalysis <- file.path(subout,'analyse');dir.create(subanalysis,recursive=TRUE,showWarnings=FALSE)
    for(nm in names(tt)) utils::write.csv(tt[[nm]],file.path(subanalysis,paste0(nm,'.csv')),
      row.names=FALSE,na='',fileEncoding='UTF-8')
    for(nom in c('parametres.csv','variables_session.csv'))
      if(file.exists(file.path(out,nom))) file.copy(file.path(out,nom),file.path(subout,nom),overwrite=TRUE)
    hull <- file.path(out,'rapport_enveloppes.csv')
    if(file.exists(hull)) {
      hh <- utils::read.csv(hull,check.names=FALSE)
      if('id_liaison' %in% names(hh)) utils::write.csv(hh[hh$id_liaison %in% ids,,drop=FALSE],
        file.path(subout,'rapport_enveloppes.csv'),row.names=FALSE,fileEncoding='UTF-8')
    }
    utils::write.csv(dictionary,file.path(subanalysis,'dictionnaire_indicateurs.csv'),
      row.names=FALSE,fileEncoding='UTF-8')
    writeLines(ll_cards(dictionary),file.path(subanalysis,'FICHES_INDICATEURS.html'),useBytes=TRUE)
    ll_report(tt,dictionary,rr,pp,models,subout,separer=FALSE)
    liens <- c(liens,paste0('<li><a href="type_',type,'/analyse/RAPPORT_SYNTHESE.html">',
      ll_escape(type),'</a> — ',length(ids),' lots, ',nrow(pp),' pièces.</li>'))
  }
  html <- paste0('<!doctype html><html lang="fr"><meta charset="utf-8"><title>Lithi-Links — rapports par type</title>',
    ll_css(),'<body><main class="ll-analyse"><h1>Lithi-Links 0.1.0.9010 — rapports par type de lot</h1>',
    '<p>Les rapprochements reposent sur des critères de similarité ; aucune relation matérielle ni chronologique ne leur est attribuée. ',
    'Les analyses, figures et résumés sont séparés par type de lot. Les tableaux CSV globaux conservent la colonne type_liaison.</p>',
    '<ul>',paste(liens,collapse=''),'</ul><h2>Applicabilité et contrôles</h2>',
    ll_table(RAP,40),'<p>Les liens violets en tirets-points sont des associations hypothétiques non orientées. ',
    'H1, H2 et H3 sont non applicables aux rapprochements. H4.1 utilise une référence choisie ; H4.2a un centre moyen ; ',
    'H4.2b donne le même centre en absence de raccord ; H5 décrit le voisinage XY. ',
    'Les coordonnées manquantes restent signalées ; aucune chaîne chronologique ni pont chronologique n’est inventé.</p>',
    '<p>Conserver tout le dossier de résultats pour ouvrir les rapports liés.</p></main></body></html>')
  writeLines(html,file.path(dest,'RAPPORT_SYNTHESE.html'),useBytes=TRUE)
  writeLines('Rapports séparés par type ; consulter rapport_generation.txt dans chaque sous-rapport.',
    file.path(dest,'rapport_generation.txt'),useBytes=TRUE)
  invisible(NULL)
}
