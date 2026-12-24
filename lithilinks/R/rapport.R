# ===== 18 · Rapport HTML autonome et fiches d'interprétation =====
ll_escape <- function(x) {
 x<-as.character(x);x[is.na(x)]<-'Non calculable'
 x<-gsub('&','&amp;',x,fixed=TRUE);x<-gsub('<','&lt;',x,fixed=TRUE);x<-gsub('>','&gt;',x,fixed=TRUE);x<-gsub('"','&quot;',x,fixed=TRUE);x
}
ll_table <- function(d,maxrows=30) {
 if(!nrow(d)) return('<p>Aucun résultat calculable pour cette sélection.</p>')
 total<-nrow(d);d<-.ll_table_affichee(head(d,maxrows))
 vals<-lapply(d,function(x) if(is.numeric(x)) ifelse(is.finite(x),format(signif(x,4),trim=TRUE,scientific=FALSE),'Non calculable') else x)
 lines<-vapply(seq_len(nrow(d)),function(i) paste0('<tr>',paste0('<td>',vapply(vals,function(x) ll_escape(x[i]),character(1)),'</td>',collapse=''),'</tr>'),character(1))
 paste0('<div class="scroll" role="region" aria-label="Tableau de résultats" tabindex="0"><table><thead><tr>',paste0('<th>',ll_escape(names(d)),'</th>',collapse=''),'</tr></thead><tbody>',paste(lines,collapse=''),'</tbody></table></div>',if(total>maxrows) paste0('<p>',maxrows,' lignes affichées sur ',total,'. Consulter le CSV complet.</p>') else '')
}
ll_css <- function() {
  fichier <- getOption("lithilinks.rapport_css")
  if (is.null(fichier))
    fichier <- system.file("styles", "edition.css", package = "lithilinks", mustWork = TRUE)
  style <- paste(readLines(fichier, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  paste0('<meta name="viewport" content="width=device-width, initial-scale=1">',
         '<style id="ll-edition">', style, '</style>')
}
ll_cards <- function(d) {
 cards<-vapply(seq_len(nrow(d)),function(i) {
   r<-d[i,];fields<-setdiff(names(d),c('champ','nom'))
   paste0('<section class="card" id="',ll_escape(r$champ),'"><h3>',ll_escape(r$nom),' — <code>',ll_escape(r$champ),'</code></h3><dl>',paste0('<dt>',ll_escape(fields),'</dt><dd>',ll_escape(unlist(r[fields],use.names=FALSE)),'</dd>',collapse=''),'</dl></section>')
 },character(1))
 paste0('<!doctype html><html lang="fr"><meta charset="utf-8"><title>Lithi-Links : fiches des indicateurs</title>',ll_css(),'<body><main class="ll-analyse"><h1>Fiches des indicateurs — Lithi-Links 0.1.0.9010</h1><p>Descriptions géométriques et statistiques. Aucun seuil de conservation ou de remobilisation n’est attribué automatiquement. NA signifie non calculable et ne doit pas être remplacé par zéro.</p>',paste(cards,collapse='\n'),'</main></body></html>')
}
ll_report <- function(tables,dictionary,RAP,p,models,out,separer=TRUE) {
 if(separer && any(p$type_liaison=='rapprochement')) {
   return(.ll_rapports_types(tables,dictionary,RAP,p,models,out))
 }
 dir<-file.path(out,'analyse');parts<-character();alerts<-character()
 add<-function(x) parts<<-c(parts,x)
 add('<h1>Lithi-Links — rapport de session</h1>')
 add(paste0('<p>Types de lots : ',ll_escape(paste(unique(p$type_liaison),collapse=', ')),'.</p>'))
 if(any(p$type_liaison=='rapprochement')) add('<p class="note">Rapprochements hypothétiques : les liens expriment une construction géométrique sur des pièces associées par critères. Ils ne prouvent ni contact matériel, ni chronologie. H1, H2 et H3 sont non applicables. H4.2b équivaut à H4.2a en absence de raccord documenté.</p>')
 add(paste0('<p>Version 0.1.0.9010 · ',ll_escape(format(Sys.time(),'%Y-%m-%d %H:%M:%S %Z')),' · Modèles : ',ll_escape(paste(models,collapse=', ')),'.</p>'))
 add('<p class="note">Rapport descriptif exploratoire. Les différences entre modèles ne constituent pas à elles seules des indices de conservation, de remobilisation ou de comportement. Le rapport utilise les données de cette session ; aucune zone n’est attribuée automatiquement.</p>')
 add('<h2>1. Paramètres et qualité des données</h2>')
 parfile<-file.path(out,'parametres.csv')
 if(file.exists(parfile)) add(ll_table(read.csv(parfile,check.names=FALSE),100))
 add(ll_table(data.frame(pieces=nrow(p),lots=length(unique(p$id_liaison)),pieces_xyz=sum(complete.cases(p[c('X','Y','Z')])),pieces_xyz_absentes=sum(!complete.cases(p[c('X','Y','Z')])))))
 add('<p>Les nombres ci-dessous portent sur des couples lot × modèle : un même lot peut être compté plusieurs fois.</p>')
 add(ll_table(as.data.frame(table(modele=RAP$modele,statut=RAP$statut)),100))
 bad<-RAP[RAP$metrique_a_traiter_separement==1,,drop=FALSE]
 add('<h3>Lots à traiter séparément</h3>');add(ll_table(bad[,intersect(c('id_liaison','modele','statut','nb_non_localisees','codes'),names(bad)),drop=FALSE]))
 add('<p>Les ponts signalant une pièce manquante restent séparés des contacts directs par type et sous-type dans les tables. Un lot sans ligne statistique n’a pas nécessairement une valeur nulle : consulter rapport_lots.csv.</p>')
 add('<h2>2. Longueurs des liaisons</h2>')
 ss<-tables$synthese_liens
 if(nrow(ss)) ss<-ss[ss$filtre=='lots_complets_calculables',,drop=FALSE]
 add('<p>Table ci-dessous : lots complets et calculables. Moyenne = poids égal par segment ; moyenne_des_moyennes_par_lot = poids égal par lot. Les types de relations restent séparés. H5 est exclusivement mesuré en XY.</p>')
 add(ll_table(ss[,intersect(c('modele','type_lien','sous_type','dimension','nb_lots','n','moyenne','moyenne_des_moyennes_par_lot','ecart_type','minimum','maximum'),names(ss)),drop=FALSE],40))
 figure<-function(name,title,caption,fun) {
  path<-file.path(dir,paste0(name,'.svg'));opened<-FALSE;ok<-FALSE
  tryCatch({grDevices::svg(path,width=9,height=5.5);opened<-TRUE;fun();grDevices::dev.off();opened<-FALSE;ok<-TRUE},error=function(e) {if(opened) grDevices::dev.off();alerts<<-c(alerts,paste(title,conditionMessage(e)))})
  if(ok) {s<-paste(readLines(path,warn=FALSE),collapse='\n');pos<-regexpr('<svg',s,fixed=TRUE)[1];s<-substring(s,pos)
    s<-gsub('id="',paste0('id="',name,'_'),s,fixed=TRUE)
    s<-gsub('url(#',paste0('url(#',name,'_'),s,fixed=TRUE)
    s<-gsub('href="#',paste0('href="#',name,'_'),s,fixed=TRUE)
    add(paste0('<h3>',ll_escape(title),'</h3>',s,'<p>',ll_escape(caption),'</p>'))}
 }
 li<-tables$indicateurs_liens_par_lot
 if(nrow(li)) {
   a<-li[li$metrique_a_traiter_separement==0 & ((li$modele=='H5' & li$dimension=='XY') | (li$modele!='H5' & li$dimension=='XYZ')) & is.finite(li$moyenne),,drop=FALSE]
   if(nrow(a)) {
    a$groupe<-paste(a$modele,.ll_libelle_lien(a$type_lien),a$sous_type,a$dimension,sep=' / ')
    groups<-sort(unique(a$groupe));shown<-head(groups,12);aa<-a[a$groupe%in%shown,,drop=FALSE]
    figure('00_longueurs','Longueurs moyennes par lot et type de relation',paste('Un point par lot et groupe. Lots complets et calculables ;',length(shown),'groupes affichés sur',length(groups),'. H5 : XY ; autres modèles : XYZ. Les directions et sous-types ne sont pas mélangés.'),function(){old<-par(mar=c(5,18,2,1));on.exit(par(old));plot(aa$moyenne,match(aa$groupe,shown),pch=16,col='#277e89',yaxt='n',ylab='',xlab='Longueur moyenne par lot (m)',ylim=c(.5,length(shown)+.5));axis(2,seq_along(shown),shown,las=1,cex.axis=.6)})
   }
 }
 rad<-tables$dispersion_H4
 add('<h2>3. Dispersion H4</h2>')
 if(nrow(rad)) {
  z<-rad[rad$dimension=='XYZ',,drop=FALSE]
  summary<-ll_bind(lapply(split(z,z$modele),function(g) data.frame(modele=g$modele[1],lots=nrow(g),lots_incomplets=sum(g$lot_incomplet),mediane_rayons_moyens=median(g$moyenne,na.rm=TRUE),mediane_rms=median(g$rms,na.rm=TRUE))))
  add(ll_table(summary));add('<p>Ces résumés portent sur les lots disponibles pour chaque H : leurs populations peuvent différer. H4.1 exclut la référence de ses rayons ordinaires. Comparer les H sur les mêmes lots et, pour la moyenne, utiliser moyenne_tous_elements_reference_incluse.</p>')
  m<-if('H4_2a'%in%z$modele) 'H4_2a' else unique(z$modele)[1];a<-z[z$modele==m & is.finite(z$cv)&is.finite(z$moyenne),,drop=FALSE]
  if(nrow(a)) figure('01_diagnostic_H4',paste('Éloignement et hétérogénéité —',m),'Un point par lot. Gris : n = 2 ; bleu : autres effectifs ; croix rouge : lot incomplet. H4.2a impose un CV nul à deux pièces. Le CV décrit les rayons, pas la symétrie spatiale.',function(){plot(a$moyenne,a$cv,pch=ifelse(a$n==2,16,18),col=ifelse(a$n==2,'#9bafb6','#207f88'),xlab='Rayon moyen XYZ (m)',ylab='CV des rayons (sans unité)');points(a$moyenne[a$lot_incomplet==1],a$cv[a$lot_incomplet==1],pch=4,col='#b52838',cex=1.4)})
  # Comparaison appariée : mêmes lots, même population (référence incluse).
  mods<-intersect(c('H4_1','H4_2a','H4_2b'),unique(z$modele))
  if(length(mods)>1) {
   sets<-lapply(mods,function(m) z$id_liaison[z$modele==m & is.finite(z$moyenne_tous_elements_reference_incluse)])
   common<-Reduce(intersect,sets)
   if(length(common)) {mat<-sapply(mods,function(m) {g<-z[z$modele==m,];g$moyenne_tous_elements_reference_incluse[match(common,g$id_liaison)]});mat<-matrix(mat,nrow=length(common),ncol=length(mods))
    figure('02_H4_apparies','Comparer les centres sur les mêmes lots',paste(length(common),'lots communs. Chaque ligne relie un lot. Référence H4.1 incluse à distance zéro ; trait noir = médiane des lots. Ce n’est pas un classement de validité des modèles.'),function(){matplot(seq_along(mods),t(mat),type='b',pch=16,lty=1,col='#9cb5bd',xaxt='n',xlab='Modèle',ylab='Rayon moyen XYZ, toutes pièces (m)');axis(1,seq_along(mods),mods);points(seq_along(mods),apply(mat,2,median),pch=95,cex=3,col='black')})
   }
  }
  cmp<-tables$comparaison_centres_H4
  add('<h3>Sensibilité au changement H4.2a → H4.2b</h3>')
  if(nrow(cmp)) {cmp<-cmp[order(cmp$deplacement_centre_xyz,decreasing=TRUE),];add(ll_table(cmp,10))} else add('<p>Comparaison indisponible : les deux modèles doivent être sélectionnés et calculables.</p>')
 } else add('<p>Aucun rayon H4 calculable pour cette session.</p>')
 add('<h2>4. Géométrie des nuages et emprises</h2>')
 cloud<-tables$forme_nuages
 if(nrow(cloud)) {
  a<-cloud[cloud$population=='elements',,drop=FALSE]
  if('distance_standard_xyz'%in%names(a)) {a<-a[order(a$distance_standard_xyz,decreasing=TRUE,na.last=TRUE),];add('<p>Dix lots aux distances standards les plus élevées : sélection descriptive, pas détection statistique d’anomalies.</p>');add(ll_table(a[,intersect(c('id_liaison','n','lot_incomplet','distance_standard_xyz','dispersion_z_population','dispersion_normale_plan','linearite','planarite','sphericite'),names(a)),drop=FALSE],10))}
  loc<-p[complete.cases(p[c('X','Y','Z')]),,drop=FALSE]
  if(nrow(loc)) figure('03_carte','Distribution des pièces localisées','Coordonnées XY translatées pour la lisibilité, exprimées ici en mètres. Cette carte ne délimite pas des zones et ne sépare pas les occupations stratigraphiques.',function(){plot(loc$X-min(loc$X),loc$Y-min(loc$Y),pch=16,cex=.6,col='#407f89',asp=1,xlab='X − X minimum (m)',ylab='Y − Y minimum (m)')})
 }
 hull<-file.path(out,'rapport_enveloppes.csv')
 if(file.exists(hull)) {hh<-read.csv(hull);add(ll_table(as.data.frame(table(statut=hh$statut)),20));add('<p>Enveloppes convexes XY : emprises des pièces observées ; les éventuels volumes XYZ sont documentés séparément dans le module relief. Une surface nulle ou non calculable n’est pas remplacée par un polygone artificiel.</p>')}
 add('<h2>5. Lecture et limites</h2><ul><li>RMS élevé : fort éloignement quadratique autour du centre retenu. H4.2a correspond à la distance standard des pièces.</li><li>CV ou IQR élevés : distances plus contrastées ; cela ne prouve pas l’existence de plusieurs concentrations.</li><li>Dispersion Z élevée : épaisseur verticale ou pente ; consulter aussi la dispersion au meilleur plan.</li><li>Les petits effectifs, la fragmentation et les coordonnées manquantes influencent les résultats.</li><li>Les degrés et cycles décrivent les graphes construits par les H. H4 est une étoile par construction.</li><li>Aucun taux de remobilisation, seuil de conservation ou résultat prédictif n’est déduit automatiquement.</li></ul>')
 add('<h2>6. Fichiers et reproductibilité</h2><p>Tous les tableaux complets sont dans analyse/. Les paramètres et versions sont enregistrés à la racine des résultats. Pour une comparaison locale, définir des zones fixes, conserver les lots interzones et comparer les effectifs des lots. La session ne procède à aucun zonage automatique.</p>')
 add(paste0('<ul>',paste0('<li><a href="',names(tables),'.csv">',names(tables),'.csv</a></li>',collapse=''),'<li><a href="FICHES_INDICATEURS.html">Fiches détaillées de tous les indicateurs</a></li><li><a href="dictionnaire_indicateurs.csv">Dictionnaire structuré</a></li></ul>'))
 active<-unique(c(unlist(lapply(tables,names)),if(file.exists(hull)) c('surface_m2','perimetre_m') else character()))
 used<-dictionary[dictionary$champ%in%active,,drop=FALSE]
 write.csv(used,file.path(dir,'dictionnaire_session.csv'),row.names=FALSE,na='',fileEncoding='UTF-8')
 add('<h2>7. Aide intégrée : indicateurs présents dans la session</h2>')
 cards<-ll_cards(used);body<-sub('^[\\s\\S]*?<body><main class="ll-analyse">','',cards,perl=TRUE);body<-sub('</main></body></html>$','',body);add(paste0('<details><summary>Ouvrir les fiches détaillées des indicateurs de cette session</summary>',body,'</details>'))
 if(length(alerts)) {add('<h2>Figures non produites</h2>');add(paste0('<p class="note">',paste(ll_escape(alerts),collapse='<br>'),'</p>'))}
 writeLines(paste0('<!doctype html><html lang="fr"><meta charset="utf-8"><title>Lithi-Links — rapport de session</title>',ll_css(),'<body><main class="ll-analyse">',paste(parts,collapse='\n'),'</main></body></html>'),file.path(dir,'RAPPORT_SYNTHESE.html'),useBytes=TRUE)
 writeLines(if(length(alerts)) alerts else 'Rapport HTML produit ; aucune erreur de figure.',file.path(dir,'rapport_generation.txt'),useBytes=TRUE)
}

