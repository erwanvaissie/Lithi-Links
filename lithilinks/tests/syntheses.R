library(lithilinks)
local({
  noms<-getFromNamespace('.ll_dossiers_lisibles','lithilinks')
  labels<-c('UPS_vdef','Décapage / FM','A/B','A:B','a_b','CON','..',paste(rep('é',100),collapse=''),'index_groupes.csv')
  got<-noms(labels,reserves='index_groupes.csv')
  stopifnot(got[1]=='UPS_vdef',got[2]=='Décapage_FM',!anyDuplicated(tolower(got)),
    all(nchar(enc2utf8(got),type='bytes')<=48),!any(grepl('[/:*?"<>|]',got)),
    got[6]=='Nom_CON',got[7]!='..',got[9]!='index_groupes.csv')
  d<-data.frame(id_piece=c('a','b','c','d','e','f'),X=c(0,1,4,5,6,7),Y=c(0,1,0,0,1,1),
    Z=c(0,1,0,1,NA,0),type_liaison=c('raccord','raccord',rep('remontage',4)),
    id_liaison=c('rac_1','rac_1',rep('rem_1',4)),ordre_liaison=c('1a','1b','1','2','3','4'),
    reference_h4=c(1,0,1,0,0,0),UPS_vdef=c('A/B','A/B','A:B','A:B',NA,'B'),check.names=FALSE)
  d[['Décapage / FM']]<-c('FM 1','FM 1','FM 2','FM 2',NA,'FM 3')
  f<-tempfile(fileext='.csv');write.csv(d,f,row.names=FALSE,na='')
  r<-lithi_links(f,epsg=9845,modeles=c('H2','H4_2a'),variables=c('UPS_vdef','Décapage / FM'),
    regroupements=c('UPS_vdef','Décapage / FM'))
  stopifnot(identical(r$groupes$variables$dossier,c('UPS_vdef','Décapage_FM')),
    !any(grepl('variable_[0-9]+|groupe_[0-9]+',r$groupes$index$dossier)))
  read<-function(p) utils::read.csv(p,check.names=FALSE)
  for(m in r$modeles) {
    folder<-file.path(r$sortie,'analyse','modeles',m)
    stopifnot(file.exists(file.path(folder,'RAPPORT_MODELE.html')))
    ix<-read(file.path(folder,'orientations','index_figures.csv'))
    ee<-r$segments[r$segments$modele==m,]
    stopifnot(nrow(ix)==1L,ix$n_liaisons==nrow(ee),ix$n_lots==length(unique(ee$id_liaison)),
      ix$n_liens_lots_incomplets==sum(ee$lot_incomplet==1),
      ix$n_azimuts==sum(is.finite(ee$azimut_axial_deg)),
      ix$n_liaisons==sum(r$orientations$index$n_liaisons[r$orientations$index$modele==m]))
    cts<-read(file.path(folder,'orientations','effectifs_classes.csv'))
    stopifnot(sum(cts$effectif[cts$dimension=='azimut'])==ix$n_azimuts)
    expected<-getFromNamespace('.ll_classes_angles','lithilinks')(ee$azimut_axial_deg,180,r$pas_orientation)
    stopifnot(identical(as.integer(cts$effectif[cts$dimension=='azimut']),expected$effectif))
    composition<-read(file.path(folder,'composition_liens.csv'))
    stopifnot(sum(composition$nb_liens)==nrow(ee))
  }
  for(i in seq_len(nrow(r$groupes$variables))) {
    variable<-r$groupes$variables$variable[i];folder<-file.path(r$sortie,'analyse','groupes',r$groupes$variables$dossier[i])
    stopifnot(file.exists(file.path(folder,'RAPPORT_VARIABLE.html')),
      sum(r$groupes$index$nb_liaisons[r$groupes$index$variable==variable])==nrow(r$segments),
      sum(read(file.path(folder,'effectifs_pieces.csv'))$nb_pieces)==nrow(d))
    ix<-read(file.path(folder,'index_modalites.csv'))
    stopifnot(!anyDuplicated(tolower(ix$dossier)))
    for(g in ix$dossier) stopifnot(file.exists(file.path(folder,g,'RAPPORT_GROUPE.html')))
  }
  # Variable avec uniquement des points et modèle non applicable : rapport conservé.
  d$type_liaison<-'rapprochement';d$id_liaison<-'rap';d$ordre_liaison<-NA
  write.csv(d,f,row.names=FALSE,na='')
  z<-lithi_links(f,epsg=9845,modeles='H1',variables='UPS_vdef',regroupements='UPS_vdef')
  stopifnot(file.exists(file.path(z$sortie,'analyse','groupes','UPS_vdef','RAPPORT_VARIABLE.html')),
    z$syntheses_modeles$index$nb_liaisons==0L)
  message('SUCCES : dossiers lisibles, collisions, synthèses globales par H, conservation des effectifs et rapports par variable.')
})
