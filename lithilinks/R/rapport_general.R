.ll_rapport_general <- function(r) {
  dest <- file.path(r$sortie,'analyse');path <- file.path(dest,'RAPPORT_SYNTHESE.html')
  if(file.exists(path)) file.copy(path,file.path(dest,'RAPPORT_DETAIL.html'),overwrite=TRUE)
  parts <- character();add <- function(x) parts <<- c(parts,x)
  add('<h1>Lithi-Links 0.1.0.9010 — synthèse générale</h1>')
  add('<p class="note">Géométries descriptives de liaisons et d’associations hypothétiques. Les modèles, les segments d’un même lot et les groupes partageant des pièces ne sont pas des observations indépendantes. Aucun diagnostic de remobilisation n’est produit automatiquement.</p>')
  add(.ll_section_inventaire(r))
  params <- utils::read.csv(file.path(r$sortie,'parametres.csv'),check.names=FALSE)
  add('<h2>1. Paramètres et populations</h2>');add(ll_table(params,50))
  add(paste0('<p>Classes angulaires : ',r$pas_orientation,'°. Demi-angle du cône de concentration : ',r$cone_orientation,'°. Nord utilisé : nord du repère de coordonnées, sans correction magnétique ni convergence de grille.</p>'))
  counts <- ll_bind(lapply(split(r$donnees,r$donnees$type_liaison),function(d) data.frame(type_liaison=d$type_liaison[1],
    pieces=nrow(d),lots=length(unique(d$id_liaison)),xyz_complets=sum(d$ok),xy_complets=sum(d$ok_xy))))
  add(ll_table(counts));add('<h3>État des modèles</h3>')
  add(ll_table(as.data.frame(table(modele=r$rapport$modele,statut=r$rapport$statut)),80))
  add('<h3>Anomalies et limites de calcul</h3>');add(ll_table(if(is.null(r$controles)) data.frame() else r$controles,30))
  add('<h2 id="variables-session">2. Attributs et regroupements</h2>')
  add(ll_table(r$attributs$selection,100))
  add(paste0('<p>Variables de regroupement : ',if(length(r$regroupements)) ll_escape(paste(r$regroupements,collapse=', ')) else 'aucune',
    '. Les noms originaux sont repris dans les champs exportés ; variables_session.csv documente les rares suffixes nécessaires pour éviter une collision.</p>'))
  if(length(r$regroupements)) {
    vi <- r$groupes$variables
    if(!is.null(vi) && nrow(vi)) add(paste0('<h3>Rapports synthétiques par variable</h3><ul>',
      paste0('<li><a href="groupes/',vi$dossier,'/RAPPORT_VARIABLE.html">',ll_escape(vi$variable),'</a></li>',collapse=''),'</ul>'))
    add(ll_table(r$groupes$index,40))
    if(nrow(r$groupes$index)) add(paste0('<ul>',paste0('<li><a href="groupes/',r$groupes$index$dossier,
      '/RAPPORT_GROUPE.html">',ll_escape(paste(r$groupes$index$variable,r$groupes$index$classe,
        r$groupes$index$modalite_a,r$groupes$index$modalite_b,sep=' / ')),'</a></li>',collapse=''),'</ul>'))
  }
  add(.ll_apercu_modeles(r))
  add('<h2>3. Longueurs et types de relations</h2>');add(ll_table(r$analyse$synthese_liens,45))
  add('<p>Les lots complets et tous les lots sont distingués par filtre. Les types et sous-types de liens restent séparés ; les rapprochements ne sont pas assimilés aux contacts matériels.</p>')
  add('<h2>4. Orientations et inclinaisons</h2>')
  add('<p>Les figures concernent les axes des liaisons, et non le grand axe des objets. Rose axiale symétrique, histogramme des inclinaisons et projection équivalente de Schmidt sur l’hémisphère inférieur. Les chiffres autour des secteurs sont les effectifs de classes ; les secteurs opposés de la rose représentent les mêmes axes.</p>')
  add('<p>La chaleur indique le pourcentage des axes dans un cône angulaire autour de chaque direction (distance axiale). Ce pourcentage local ne somme pas à 100 % sur le disque. Les axes verticaux participent au Schmidt mais pas à la rose ; les segments nuls sont exclus ; H5 ne fournit pas d’inclinaison. Pas de chaleur pour moins de trois axes XYZ.</p>')
  add(ll_table(r$orientations$synthese,40))
  oi <- r$orientations$index
  if(nrow(oi)) {
    add('<p>Toutes les figures sont exportées en SVG et PDF. Les douze premières sont affichées ci-dessous ; le catalogue donne accès à toutes les figures.</p>')
    for(i in head(seq_len(nrow(oi)),12)) {
      title <- paste(unlist(.ll_table_affichee(oi[i,intersect(c('modele','type_liaison','type_lien','sous_type','qualite'),names(oi)),drop=FALSE]),use.names=FALSE),collapse=' / ')
      add(paste0('<h3>',ll_escape(title),'</h3>'))
      svgpath <- file.path(dest,'orientations',paste0(oi$figure[i],'.svg'))
      if(file.exists(svgpath) && !nzchar(oi$erreurs[i])) {
        svg <- paste(readLines(svgpath,warn=FALSE,encoding='UTF-8'),collapse='\n')
        start <- regexpr('<svg',svg,fixed=TRUE)[1]
        if(start>0) {
          svg <- substring(svg,start);prefix <- paste0('og',i,'_')
          svg <- gsub('id="',paste0('id="',prefix),svg,fixed=TRUE)
          svg <- gsub('url(#',paste0('url(#',prefix),svg,fixed=TRUE)
          svg <- gsub('href="#',paste0('href="#',prefix),svg,fixed=TRUE)
          add(svg)
        }
      } else add(paste0('<p>Figure non produite : ',ll_escape(oi$erreurs[i]),'</p>'))
    }
    add(paste0('<details><summary>Catalogue complet des figures</summary><ul>',paste0('<li><a href="orientations/',oi$figure,'.svg">',
      ll_escape(paste(oi$figure,oi$modele,oi$type_liaison,oi$sous_type,oi$qualite)),
      '</a> — <a href="orientations/',oi$figure,'.pdf">PDF</a></li>',collapse=''),'</ul></details>'))
  }
  add('<h2>5. Dispersion autour des centres H4</h2>');add(ll_table(r$analyse$dispersion_H4,30))
  add('<p>RMS : éloignement quadratique au centre ; CV et IQR : hétérogénéité des rayons. Le choix du centre et les effectifs influencent ces valeurs. Dans un export par UPS, les rayons sont sélectionnés selon la pièce, sans recalculer le centre du lot.</p>')
  add('<h3>Comparaison des centres</h3>');add(ll_table(r$analyse$comparaison_centres_H4,20))
  add('<h2>6. Forme, emprise et topologie</h2>')
  add('<h3>Géométrie des nuages de pièces</h3>');add(ll_table(r$analyse$forme_nuages,20))
  add('<h3>Enveloppes convexes</h3>');add(ll_table(r$enveloppes$rapport,20))
  add('<p>Les enveloppes_lots sont des polygones XY sans altitude. Elles ne représentent ni un volume 3D ni une surface stratigraphique. Leur affichage dans un profil nécessite de choisir explicitement un modèle vertical ; cette version ne leur attribue pas une altitude arbitraire.</p>')
  add('<h3>Topologie des représentations</h3>');add(ll_table(r$analyse$topologie_representations,25))
  add('<p>Les degrés et cycles décrivent les graphes construits par les modèles. Pour un modèle non applicable, les indicateurs sont laissés non calculables.</p>')
  add('<h2>7. Comparaisons techniques appariées</h2>');add(ll_table(r$analyse$comparaison_transitions,20))
  add('<p>Seuls les contacts directs compatibles sont appariés ; les ponts et rapprochements ne prouvent pas une relation technique.</p>')
  if(!is.null(r$relief)) {
    add('<h2>Relief, géométrie des lots et effort de recherche</h2>')
    for(nom in names(r$relief)) if(nrow(r$relief[[nom]])) {
      add(paste0('<h3>',ll_escape(nom),'</h3>'));add(ll_table(r$relief[[nom]],12))
      add(paste0('<p><a href="relief/',nom,'.csv">Table complète</a></p>'))
    }
    figures_relief <- list.files(file.path(r$sortie,'analyse','relief'),pattern='^(rose_axes_|coupe_).*[.]svg$')
    for(f in figures_relief) add(paste0('<figure><img loading="lazy" src="relief/',ll_escape(f),'" alt="',ll_escape(f),'"><figcaption>',ll_escape(f),'</figcaption></figure>'))
    add('<p>Les angles sont en degrés. Chaque segment dispose de deux extrémités. Les axes H1 des raccords binaires sont regroupés dans la synthèse axiale. Les valeurs d’effort concernent la campagne déclarée.</p>')
  }
  add('<h2>8. Accès aux données détaillées</h2><p><a href="RAPPORT_DETAIL.html">Rapport détaillé et rapports par type de lot</a> · <a href="FICHES_INDICATEURS.html">Fiches des indicateurs géométriques</a> · <a href="orientations/LIRE_MOI.txt">Conventions des orientations</a></p>')
  add(paste0('<ul>',paste0('<li><a href="',names(r$analyse),'.csv">',names(r$analyse),'.csv</a></li>',collapse=''),
    '<li><a href="orientations/orientations_liaisons.csv">Angles de chaque liaison</a></li>',
    '<li><a href="orientations/effectifs_classes.csv">Effectifs par classe angulaire</a></li>',
    '<li><a href="orientations/synthese_orientations.csv">Synthèse des orientations</a></li></ul>'))
  add('<p>Les tableaux affichés sont des aperçus : les CSV conservent toutes les lignes. Conserver le dossier complet pour les liens vers sous-rapports, figures et fichiers SIG.</p>')
  writeLines(paste0('<!doctype html><html lang="fr"><meta charset="utf-8"><title>Lithi-Links — synthèse générale</title>',ll_css(),'<body><main class="ll-analyse">',paste(parts,collapse='\n'),'</main></body></html>'),path,useBytes=TRUE)
}
