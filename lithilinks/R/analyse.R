# ===== 17 · Tables analytiques par lot et par modèle =====
ll_analyser <- function(d,N,E,RAP,models,f_crs,out,rapport=TRUE) {
  dest<-file.path(out,'analyse');dir.create(dest,showWarnings=FALSE)
  save<-function(x,name) write.csv(x,file.path(dest,paste0(name,'.csv')),row.names=FALSE,na='',fileEncoding='UTF-8')
  # Seules les coordonnées du calcul analytique sont converties en mètres.
  p<-d; p[c('X','Y','Z')]<-p[c('X','Y','Z')]*f_crs
  nodes<-N;if(!is.null(nodes)) nodes[c('X','Y','Z')]<-nodes[c('X','Y','Z')]*f_crs
  p$objet<-ifelse(p$type_liaison=='raccord'|nzchar(p$suffixe),paste0('R:',p$rang),paste0('P:',p$id_piece))
  edges<-E; liens<-list();synth<-list();clouds<-list();radial<-list();centres<-list();topo<-list()
  if(!is.null(edges) && nrow(edges)) {
    edges$type_liaison<-p$type_liaison[match(edges$id_liaison,p$id_liaison)]
    edges$delta_z_abs<-vapply(seq_len(nrow(edges)),function(i) {
      e<-edges[i,];if(e$modele=='H5') return(NA_real_)
      nn<-nodes[nodes$id_liaison==e$id_liaison & nodes$modele==e$modele,]
      abs(nn$Z[match(e$noeud_arrivee,nn$noeud)]-nn$Z[match(e$noeud_depart,nn$noeud)])
    },numeric(1))
    # merge sur deux clés explicites : pas de concaténation ambiguë des identifiants.
    edges<-merge(edges,RAP[,c('id_liaison','modele','statut','metrique_a_traiter_separement')],by=c('id_liaison','modele'),sort=FALSE)
    keys<-c('id_liaison','type_liaison','modele','type_lien','sous_type')
    groups<-split(seq_len(nrow(edges)),interaction(edges[keys],drop=TRUE))
    dims<-c(XY='longueur_2d',XYZ='longueur_3d',ABS_DZ='delta_z_abs')
    for(ii in groups) {g<-edges[ii,,drop=FALSE]
      for(dim in names(dims)) {if(g$modele[1]=='H5' && dim!='XY') next
        liens[[length(liens)+1]]<-cbind(g[1,c(keys,'statut','metrique_a_traiter_separement'),drop=FALSE],dimension=dim,ll_stats(g[[dims[[dim]]]]))
      }
    }
    for(filter in c('tous','lots_complets_calculables')) {
      ee<-if(filter=='tous') edges else edges[edges$metrique_a_traiter_separement==0,,drop=FALSE]
      if(!nrow(ee)) next
      kk<-c(if(any(p$type_liaison=='rapprochement')) 'type_liaison', 'modele','type_lien','sous_type')
      for(ii in split(seq_len(nrow(ee)),interaction(ee[kk],drop=TRUE))) {g<-ee[ii,,drop=FALSE]
        for(dim in c('XY','XYZ')) {if(g$modele[1]=='H5' && dim=='XYZ') next
          x<-g[[dims[[dim]]]];means<-vapply(split(x,g$id_liaison),mean,numeric(1))
          synth[[length(synth)+1]]<-cbind(g[1,kk,drop=FALSE],dimension=dim,filtre=filter,nb_lots=length(means),moyenne_des_moyennes_par_lot=mean(means),ll_stats(x))
        }
      }
    }
  }
  for(lot in unique(p$id_liaison)) {
    rr<-p[p$id_liaison==lot,,drop=FALSE];valid<-rr[complete.cases(rr[c('X','Y','Z')]),,drop=FALSE]
    x<-as.matrix(valid[c('X','Y','Z')]);incomplete<-as.integer(nrow(valid)<nrow(rr))
    representatives<-if(nrow(valid)) do.call(rbind,lapply(split(valid,valid$objet),function(g) colMeans(g[c('X','Y','Z')]))) else matrix(numeric(),0,3)
    for(pop in c('elements','objets_representes')) clouds[[length(clouds)+1]]<-cbind(data.frame(id_liaison=lot,type_liaison=rr$type_liaison[1],population=pop,nb_pieces_attendues=nrow(rr),nb_pieces_xyz=nrow(valid),lot_incomplet=incomplete),ll_cloud(if(pop=='elements') x else representatives))
    if(!nrow(x)) next
    mu<-colMeans(x);standard<-sqrt(mean(rowSums(sweep(x,2,mu)^2)))
    for(m in intersect(models,c('H4_1','H4_2a','H4_2b'))) {
      q<-RAP[RAP$id_liaison==lot & RAP$modele==m,,drop=FALSE]
      if(m=='H4_1') {
        refs<-rr[!is.na(rr$reference_h4)&rr$reference_h4=='1',,drop=FALSE]
        if(nrow(refs)!=1 || !all(complete.cases(refs[c('X','Y','Z')])) ) next
        center<-as.numeric(unlist(refs[1,c('X','Y','Z')]));mask<-valid$id_piece!=refs$id_piece
      } else {
        cn<-nodes[nodes$id_liaison==lot & nodes$modele==m & nodes$nature_noeud=='centre_lot',,drop=FALSE]
        if(nrow(cn)!=1 || !all(complete.cases(cn[c('X','Y','Z')]))) next
        center<-as.numeric(unlist(cn[1,c('X','Y','Z')]));mask<-rep(TRUE,nrow(x))
      }
      centres[[length(centres)+1]]<-data.frame(id_liaison=lot,modele=m,X=center[1],Y=center[2],Z=center[3])
      for(k in 2:3) {
        radii<-sqrt(rowSums(sweep(x[,seq_len(k),drop=FALSE],2,center[seq_len(k)])^2))
        radial[[length(radial)+1]]<-cbind(data.frame(id_liaison=lot,modele=m,dimension=if(k==2) 'XY' else 'XYZ',population=if(m=='H4_1') 'elements_hors_reference' else 'tous_elements_xyz',statut_lot=q$statut,lot_incomplet=incomplete,excentration_centre_xyz=sqrt(sum((center-mu)^2)),excentration_normalisee=if(standard>0) sqrt(sum((center-mu)^2))/standard else NA_real_,moyenne_tous_elements_reference_incluse=mean(radii)),ll_stats(radii[mask]))
      }
    }
  }
  C<-ll_bind(centres); comparisons<-list()
  if(nrow(C)) for(lot in unique(C$id_liaison)) {
    cc<-C[C$id_liaison==lot,,drop=FALSE]
    if(!all(c('H4_2a','H4_2b')%in%cc$modele)) next
    a<-as.numeric(unlist(cc[cc$modele=='H4_2a',c('X','Y','Z')]));b<-as.numeric(unlist(cc[cc$modele=='H4_2b',c('X','Y','Z')]))
    rr<-p[p$id_liaison==lot,,drop=FALSE];x<-as.matrix(rr[complete.cases(rr[c('X','Y','Z')]),c('X','Y','Z')])
    ra<-sqrt(rowSums(sweep(x,2,a)^2));rb<-sqrt(rowSums(sweep(x,2,b)^2));standard<-sqrt(mean(rowSums(sweep(x,2,colMeans(x))^2)))
    comparisons[[length(comparisons)+1]]<-data.frame(id_liaison=lot,lot_incomplet=as.integer(nrow(x)<nrow(rr)),deplacement_centre_xy=sqrt(sum((b[1:2]-a[1:2])^2)),deplacement_centre_xyz=sqrt(sum((b-a)^2)),deplacement_normalise=if(standard>0) sqrt(sum((b-a)^2))/standard else NA_real_,delta_rayon_moyen_b_moins_a=mean(rb)-mean(ra),delta_rms_b_moins_a=sqrt(mean(rb^2))-sqrt(mean(ra^2)),ecart_absolu_moyen_rayons=mean(abs(rb-ra)))
  }
  for(i in seq_len(nrow(RAP))) {
    q<-RAP[i,]
    if(q$statut=='non_applicable') {
      topo[[length(topo)+1]] <- data.frame(id_liaison=q$id_liaison,modele=q$modele,
        statut_lot=q$statut,nb_noeuds_localises=NA_integer_,nb_noeuds_synthetiques=NA_integer_,
        nb_segments=NA_integer_,nb_aretes_simples=NA_integer_,nb_composantes=NA_integer_,
        nb_isoles=NA_integer_,degre_max=NA_integer_,degre_moyen=NA_real_,nb_cycles_independants=NA_integer_)
      next
    }
    nn<-if(is.null(nodes)) data.frame() else nodes[nodes$id_liaison==q$id_liaison & nodes$modele==q$modele,,drop=FALSE]
    if(nrow(nn)) nn<-nn[complete.cases(nn[if(q$modele=='H5') c('X','Y') else c('X','Y','Z')]),,drop=FALSE]
    verts<-if(nrow(nn)) unique(nn$noeud) else character();nv<-length(verts)
    ee<-if(is.null(E)) data.frame() else E[E$id_liaison==q$id_liaison & E$modele==q$modele,,drop=FALSE]
    pairs<-if(nrow(ee)) unique(data.frame(a=pmin(match(ee$noeud_depart,verts),match(ee$noeud_arrivee,verts)),b=pmax(match(ee$noeud_depart,verts),match(ee$noeud_arrivee,verts)))) else data.frame(a=integer(),b=integer())
    stopifnot(!anyNA(pairs));adj<-replicate(nv,integer(),simplify=FALSE)
    if(nrow(pairs)) for(j in seq_len(nrow(pairs))) {a<-pairs$a[j];b<-pairs$b[j];adj[[a]]<-union(adj[[a]],b);adj[[b]]<-union(adj[[b]],a)}
    unseen<-seq_len(nv);nc<-0L
    while(length(unseen)) {nc<-nc+1L;todo<-unseen[1];unseen<-setdiff(unseen,todo)
      while(length(todo)) {v<-todo[1];todo<-todo[-1];new<-intersect(adj[[v]],unseen);unseen<-setdiff(unseen,new);todo<-c(todo,new)}
    }
    deg<-lengths(adj)
    topo[[length(topo)+1]]<-data.frame(id_liaison=q$id_liaison,modele=q$modele,statut_lot=q$statut,nb_noeuds_localises=nv,nb_noeuds_synthetiques=if(nrow(nn)) sum(nn$nature_noeud%in%c('centre_lot','centroide_raccord')) else 0,nb_segments=nrow(ee),nb_aretes_simples=nrow(pairs),nb_composantes=nc,nb_isoles=sum(deg==0),degre_max=if(nv) max(deg) else 0,degre_moyen=if(nv) mean(deg) else NA_real_,nb_cycles_independants=nrow(pairs)-nv+nc)
  }
  tables<-list(indicateurs_liens_par_lot=ll_bind(liens),synthese_liens=ll_bind(synth),forme_nuages=ll_bind(clouds),dispersion_H4=ll_bind(radial),comparaison_centres_H4=ll_bind(comparisons),topologie_representations=ll_bind(topo))
  tables<-c(tables,ll_transitions(p,nodes,E,models))
  if(any(p$type_liaison=='rapprochement')) for(nm in names(tables)) {
    tab <- tables[[nm]]
    if(nrow(tab) && 'id_liaison' %in% names(tab) && !'type_liaison' %in% names(tab))
      tab$type_liaison <- p$type_liaison[match(tab$id_liaison,p$id_liaison)]
    tables[[nm]] <- tab
  }
  for(nm in names(tables)) save(tables[[nm]],nm)
  dictionary<-ll_dictionary();save(dictionary,'dictionnaire_indicateurs')
  writeLines(ll_cards(dictionary),file.path(dest,'FICHES_INDICATEURS.html'),useBytes=TRUE)
  if(isTRUE(rapport)) ll_report(tables,dictionary,RAP,p,models,out)
  invisible(tables)
}

