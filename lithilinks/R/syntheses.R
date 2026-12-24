# Noms lisibles et portables. La correspondance originale est toujours exportée.
.ll_dossiers_lisibles <- function(labels,reserves=character(),max_octets=48L) {
  truncate <- function(x,n) {
    while(nchar(enc2utf8(x),type='bytes')>n && nchar(x)>0L) x<-substr(x,1,nchar(x)-1L)
    x
  }
  used <- tolower(reserves);out <- character(length(labels))
  for(i in seq_along(labels)) {
    x <- enc2utf8(as.character(labels[i]));if(is.na(x) || !nzchar(trimws(x))) x <- 'Sans_intitule'
    for(ch in c('<','>',':','"','/','\\','|','?','*','#','%','&')) x<-gsub(ch,'_',x,fixed=TRUE)
    x<-gsub('[[:cntrl:][:space:]]+','_',x);x<-gsub('_+','_',x)
    x<-gsub('^[. ]+|[. ]+$','',x)
    if(!nzchar(x)) x<-'Sans_intitule'
    if(grepl('^(CON|PRN|AUX|NUL|COM[1-9]|LPT[1-9])($|[.])',toupper(x))) x<-paste0('Nom_',x)
    base <- truncate(x,max_octets);candidate <- base;k<-1L
    while(tolower(candidate) %in% used) {
      k<-k+1L;suffix<-paste0('__',k)
      candidate<-paste0(truncate(base,max_octets-nchar(suffix,type='bytes')),suffix)
    }
    out[i]<-candidate;used<-c(used,tolower(candidate))
  }
  out
}
.ll_libelles_groupes <- function(d) {
  vapply(seq_len(nrow(d)),function(i) switch(d$classe[i],
    intra_modalite=paste0('Intra__',d$modalite_a[i]),
    inter_modalites=paste0('Inter__',d$modalite_a[i],'__et__',d$modalite_b[i]),
    rayon_H4_par_piece=paste0('Rayons_H4__',d$modalite_a[i]),
    indetermine='Indetermine',stop('Classe de groupe inconnue.')),character(1))
}
.ll_synthese_longueurs <- function(E) {
  if(is.null(E) || !nrow(E)) return(data.frame())
  rows<-list()
  for(m in unique(E$modele)) for(dim in c('XY','XYZ')) {
    if(m=='H5' && dim=='XYZ') next
    g<-E[E$modele==m,,drop=FALSE];x<-g[[if(dim=='XY') 'longueur_2d' else 'longueur_3d']]
    lot_means<-vapply(split(x,g$id_liaison),function(v) if(any(is.finite(v))) mean(v[is.finite(v)]) else NA_real_,numeric(1))
    rows[[length(rows)+1L]]<-cbind(data.frame(modele=m,dimension=dim,
      population='tous_liens_disponibles',nb_lots=length(unique(g$id_liaison)),
      nb_liens_lots_incomplets=sum(g$lot_incomplet==1L),
      moyenne_des_moyennes_par_lot=if(any(is.finite(lot_means))) mean(lot_means[is.finite(lot_means)]) else NA_real_),ll_stats(x))
  }
  ll_bind(rows)
}
.ll_composition_liens <- function(E) {
  if(is.null(E) || !nrow(E)) return(data.frame())
  keys<-c('modele','type_liaison','type_lien','sous_type')
  ll_bind(lapply(split(seq_len(nrow(E)),interaction(E[keys],drop=TRUE)),function(ii) {
    g<-E[ii,,drop=FALSE];cbind(g[1,keys,drop=FALSE],nb_liens=nrow(g),
      nb_lots=length(unique(g$id_liaison)),nb_liens_lots_incomplets=sum(g$lot_incomplet==1L))
  }))
}
.ll_figures_liens <- function(index,prefix,maximum=12L) {
  if(is.null(index) || !nrow(index)) return('<p>Aucune orientation calculable pour cette sélection.</p>')
  all<-paste0(prefix,'/',index$figure)
  cards<-vapply(head(seq_len(nrow(index)),maximum),function(i) {
    if(!is.na(index$erreurs[i]) && nzchar(index$erreurs[i])) return(paste0('<p>Figure indisponible : ',ll_escape(index$erreurs[i]),'</p>'))
    paste0('<figure><img style="width:100%;height:auto" src="',ll_escape(paste0(all[i],'.svg')),
      '" alt="Orientations ',ll_escape(index$modele[i]),'"><figcaption>',ll_escape(index$modele[i]),
      ' : ',index$n_liaisons[i],' liaisons, ',index$n_lots[i],' lots ; ',index$n_azimuts[i],
      ' azimuts et ',index$n_xyz[i],' inclinaisons. <a href="',ll_escape(paste0(all[i],'.pdf')),'">PDF</a></figcaption></figure>')
  },character(1))
  paste0(paste(cards,collapse=''),'<details><summary>Catalogue de toutes les figures</summary><ul>',
    paste0('<li><a href="',ll_escape(paste0(all,'.svg')),'">',ll_escape(paste(index$modele,index$figure)),
      '</a></li>',collapse=''),'</ul></details>')
}
.ll_export_modeles <- function(r) {
  dest<-file.path(r$sortie,'analyse','modeles');dir.create(dest,recursive=TRUE,showWarnings=FALSE)
  E<-r$segments
  if(!is.null(E) && !'type_liaison' %in% names(E)) E$type_liaison<-r$donnees$type_liaison[match(E$id_liaison,r$donnees$id_liaison)]
  rows<-list();save<-function(d,path) utils::write.csv(d,path,row.names=FALSE,na='',fileEncoding='UTF-8')
  for(m in r$modeles) {
    gd<-file.path(dest,m);dir.create(gd,showWarnings=FALSE)
    ee<-if(is.null(E)) NULL else E[E$modele==m,,drop=FALSE]
    rr<-r$rapport[r$rapport$modele==m,,drop=FALSE]
    met<-.ll_synthese_longueurs(ee);composition<-.ll_composition_liens(ee)
    save(met,file.path(gd,'synthese_longueurs.csv'));save(composition,file.path(gd,'composition_liens.csv'));save(rr,file.path(gd,'rapport_lots.csv'))
    ori<-.ll_export_orientations(ee,r$donnees,file.path(gd,'orientations'),r$pas_orientation,r$cone_orientation,par_modele=TRUE)
    rows[[length(rows)+1L]]<-data.frame(modele=m,dossier=m,nb_lots_attendus=nrow(rr),
      nb_lots_avec_liens=if(is.null(ee)) 0L else length(unique(ee$id_liaison)),nb_liaisons=if(is.null(ee)) 0L else nrow(ee),
      nb_non_applicables=sum(rr$statut=='non_applicable'))
    p<-character();add<-function(x) p<<-c(p,x)
    add(paste0('<h1>Synthèse du modèle ',ll_escape(m),'</h1>'))
    add('<p class="note">Toutes les liaisons produites pour ce modèle sont réunies, tous types et toutes complétudes confondus. Une ligne exportée compte une fois. Les rapprochements, fragments, liens techniques et ponts contribuent donc ensemble lorsqu’ils existent pour ce modèle. Cette agrégation est descriptive : les figures détaillées permettent de vérifier les effets de composition.</p>')
    add('<h2>Effectifs et état des lots</h2>');add(ll_table(rows[[length(rows)]]));add(ll_table(rr,35))
    add('<h2>Composition des liaisons</h2>');add(ll_table(composition,80))
    add('<h2>Longueurs : synthèse globale</h2>');add(ll_table(met,10))
    add('<h2>Orientations : synthèse globale</h2>');add(ll_table(ori$synthese,10));add(.ll_figures_liens(ori$index,'orientations'))
    add('<p>Les histogrammes sont recalculés à partir des angles individuels ; ce ne sont pas des moyennes des histogrammes détaillés. Aucun lissage supplémentaire n’est appliqué à la rose. Les segments nuls sont exclus des angles ; les verticaux sont exclus des azimuts, mais restent dans le Schmidt. H5 reste exclusivement XY.</p>')
    for(nom in c('dispersion_H4','topologie_representations')) {
      tab<-r$analyse[[nom]];if(nrow(tab) && 'modele'%in%names(tab)) tab<-tab[tab$modele==m,,drop=FALSE]
      save(tab,file.path(gd,paste0(nom,'.csv')))
      add(paste0('<h2>',ll_escape(nom),'</h2>'));add(ll_table(tab,30))
    }
    add('<p><a href="../../RAPPORT_SYNTHESE.html">Synthèse générale et figures détaillées</a>. Aucun lot sans lien n’est ajouté artificiellement aux orientations.</p>')
    writeLines(paste0('<!doctype html><html lang="fr"><meta charset="utf-8">',ll_css(),'<body><main class="ll-analyse">',paste(p,collapse='\n'),'</main></body></html>'),file.path(gd,'RAPPORT_MODELE.html'),useBytes=TRUE)
  }
  index<-ll_bind(rows);save(index,file.path(dest,'index_modeles.csv'))
  list(index=index)
}
.ll_apercu_modeles <- function(r) {
  if(is.null(r$syntheses_modeles)) return('')
  ix<-r$syntheses_modeles$index
  if(!nrow(ix)) return('')
  cards<-vapply(seq_len(nrow(ix)),function(i) {
    dir<-paste0('modeles/',ix$dossier[i]);csv<-file.path(r$sortie,'analyse',dir,'orientations','index_figures.csv')
    fig<-if(file.exists(csv)) utils::read.csv(csv,check.names=FALSE,na.strings=NULL,colClasses='character') else data.frame()
    paste0('<h3><a href="',dir,'/RAPPORT_MODELE.html">',ll_escape(ix$modele[i]),' — rapport global</a></h3>',
      .ll_figures_liens(fig,paste0(dir,'/orientations'),maximum=1L))
  },character(1))
  paste0('<h2>Synthèses globales par modèle H</h2><p>Tous types de liaisons et toutes données disponibles réunis dans chaque H. Les figures de détail sont conservées plus bas.</p>',ll_table(ix,30),paste(cards,collapse=''))
}
.ll_rapport_variable <- function(r,var,vd,effectifs,index,synthese,detail,orientations) {
  parts<-character();add<-function(x) parts<<-c(parts,x)
  add(paste0('<h1>Synthèse de la variable ',ll_escape(var),'</h1>'))
  add('<p class="note">Comparaison des modalités de cette variable, séparément pour chaque modèle. Les géométries initiales sont conservées. Un lot peut contribuer à plusieurs modalités ; leurs effectifs de lots ne sont donc pas additionnables comme des observations indépendantes.</p>')
  add('<h2>1. Paramètres et population</h2>')
  add(paste0('<p>Modèles : ',ll_escape(paste(r$modeles,collapse=', ')),'. Classes angulaires : ',r$pas_orientation,'° ; cône de concentration : ',r$cone_orientation,'°. Longueurs en mètres.</p>'))
  add(ll_table(effectifs,100))
  add('<p>Ces effectifs de pièces proviennent du tableau source, y compris les pièces non localisées ou sans liaison produite. Une pièce est comptée une fois dans ce tableau, indépendamment du nombre de modèles.</p>')
  add('<h2>2. Construction des sous-ensembles</h2>')
  add('<p>H4 : les rayons sont classés selon la pièce de départ ; le centre ou la référence du lot entier reste inchangé. Autres modèles : liens intra-modalité, inter-modalités et indéterminés sont séparés. Les extrémités hétérogènes ou incomplètes ne sont pas affectées arbitrairement à une modalité.</p>')
  add(ll_table(index,60))
  add('<h2>3. Synthèses des longueurs par modalité et modèle</h2>');add(ll_table(synthese,60))
  add('<p>Tous les types de liens disponibles dans chaque sous-ensemble sont réunis pour cette synthèse. La colonne nb_liens_lots_incomplets en indique la part issue de lots incomplets. La moyenne par segment et la moyenne des moyennes par lot donnent deux pondérations différentes.</p>')
  add('<h2>4. Comparaisons graphiques des longueurs</h2>')
  if(nrow(synthese)) for(m in unique(synthese$modele)) {
    dimension_cible <- if(m=='H5') 'XY' else 'XYZ'
    g<-synthese[synthese$modele==m & synthese$dimension==dimension_cible,,drop=FALSE]
    g<-g[is.finite(g$moyenne),,drop=FALSE]
    if(!nrow(g)) next
    # Affichage limité, tableau complet toujours conservé.
    total<-nrow(g);g<-head(g,30)
    label<-paste(g$classe,ifelse(is.na(g$modalite_a),'',g$modalite_a),ifelse(is.na(g$modalite_b),'',g$modalite_b),sep=' / ')
    filename<-paste0('comparaison_longueurs_',m,'.svg');opened<-FALSE
    err<-tryCatch({
      grDevices::svg(file.path(vd,filename),width=11,height=max(4,min(14,2+nrow(g)*.3)));opened<-TRUE
      old<-graphics::par(mar=c(5,18,3,1))
      graphics::plot(g$moyenne,seq_len(nrow(g)),pch=16,col='#277e89',yaxt='n',ylab='',
        xlab='Longueur moyenne des liaisons disponibles (m)',main=paste('Modalités —',m),ylim=c(.5,nrow(g)+.5),
        xlim=c(0,if(max(g$moyenne)>0) max(g$moyenne)*1.35 else 1))
      graphics::axis(2,seq_len(nrow(g)),label,las=1,cex.axis=.65)
      graphics::text(g$moyenne,seq_len(nrow(g)),labels=paste0(' n=',g$n),pos=4,cex=.6)
      graphics::par(old);grDevices::dev.off();opened<-FALSE;NULL
    },error=function(e) {if(opened) grDevices::dev.off();conditionMessage(e)})
    if(is.null(err)) add(paste0('<img style="width:100%;height:auto" src="',filename,'" alt="Longueurs ',ll_escape(m),'"><p>',nrow(g),' sous-ensembles affichés sur ',total,'. n = nombre de longueurs disponibles ; pas un nombre de lots indépendants.</p>'))
    else add(paste0('<p>Figure non produite : ',ll_escape(err),'</p>'))
  }
  add('<h2>5. Orientations comparées</h2>');add(ll_table(orientations,60))
  if(nrow(orientations)) {
    add('<p>Douze planches sont affichées ci-dessous. Chaque planche rassemble tous les types de liens disponibles pour un modèle au sein du sous-ensemble indiqué. Le catalogue donne accès à toutes les planches et aux rapports détaillés.</p>')
    for(i in head(seq_len(nrow(orientations)),12)) {
      add(paste0('<h3>',ll_escape(paste(orientations$classe[i],orientations$modalite_a[i],orientations$modalite_b[i],orientations$modele[i],sep=' / ')),'</h3>'))
      add(.ll_figures_liens(orientations[i,,drop=FALSE],paste0(orientations$dossier[i],'/orientations_generales'),maximum=1L))
    }
  }
  add('<h2>6. H4 et détail des relations</h2>')
  h4<-if(nrow(synthese)) synthese[synthese$modele %in% c('H4_1','H4_2a','H4_2b'),,drop=FALSE] else data.frame()
  add(ll_table(h4,30));add('<p>Pour H4, les longueurs sont les distances au centre ou à la référence initiale. RMS, CV et IQR décrivent les rayons sélectionnés. Il ne s’agit pas d’un nouveau centre calculé sur chaque modalité.</p>')
  add(ll_table(detail,30))
  add('<h2>7. Fichiers et rapports par sous-ensemble</h2>')
  if(nrow(index)) add(paste0('<ul>',paste0('<li><a href="',ll_escape(index$dossier),'/RAPPORT_GROUPE.html">',
    ll_escape(paste(index$classe,index$modalite_a,index$modalite_b,sep=' / ')),'</a></li>',collapse=''),'</ul>'))
  add('<p><a href="effectifs_pieces.csv">Effectifs des pièces</a> · <a href="synthese_modalites_modeles.csv">Synthèses par modalité et modèle</a> · <a href="indicateurs_detailles.csv">Indicateurs détaillés</a> · <a href="index_orientations_generales.csv">Catalogue des orientations</a> · <a href="../../RAPPORT_SYNTHESE.html">Synthèse générale de la session</a></p>')
  add('<p>Les nuages, enveloppes et topologies du lot entier restent accessibles dans le rapport général. Ils ne sont pas présentés ici comme des géométries recalculées pour les modalités. Aucun test de différence entre modalités ni diagnostic archéologique automatique n’est appliqué.</p>')
  writeLines(paste0('<!doctype html><html lang="fr"><meta charset="utf-8">',ll_css(),'<body><main class="ll-analyse">',paste(parts,collapse='\n'),'</main></body></html>'),file.path(vd,'RAPPORT_VARIABLE.html'),useBytes=TRUE)
}
