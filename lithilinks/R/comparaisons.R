ll_transitions <- function(p,nodes,edges,models) {
 contacts<-list();matched<-list();comparison<-list()
 if(is.null(edges) || !nrow(edges)) return(list(transitions_appariees=data.frame(),comparaison_transitions=data.frame()))
 for(m in intersect(models,c('H1','H2','H3_1'))) {
  ee<-edges[edges$modele==m & edges$type_lien=='technique_chronologique' & edges$sous_type=='contact_direct',,drop=FALSE]
  if(!nrow(ee)) {contacts[[m]]<-data.frame();next}
  object<-function(lot,node) {
   nn<-nodes[nodes$id_liaison==lot & nodes$modele==m & nodes$noeud==node,,drop=FALSE]
   ids<-strsplit(nn$ids_sources,'|',fixed=TRUE)[[1]];rr<-p[p$id_liaison==lot,,drop=FALSE]
   obj<-unique(rr$objet[match(ids,rr$id_piece)]);stopifnot(length(obj)==1,!anyNA(obj));obj
  }
  ee$objet_depart<-vapply(seq_len(nrow(ee)),function(i) object(ee$id_liaison[i],ee$noeud_depart[i]),character(1))
  ee$objet_arrivee<-vapply(seq_len(nrow(ee)),function(i) object(ee$id_liaison[i],ee$noeud_arrivee[i]),character(1))
  stopifnot(!anyDuplicated(ee[c('id_liaison','objet_depart','objet_arrivee')]))
  contacts[[m]]<-ee
 }
 if(length(contacts)<2) return(list(transitions_appariees=data.frame(),comparaison_transitions=data.frame()))
 pairs<-combn(names(contacts),2,simplify=FALSE)
 for(pair in pairs) for(lot in unique(p$id_liaison)) {
  a<-contacts[[pair[1]]];b<-contacts[[pair[2]]]
  if(nrow(a)) a<-a[a$id_liaison==lot,,drop=FALSE]
  if(nrow(b)) b<-b[b$id_liaison==lot,,drop=FALSE]
  if(!nrow(a) && !nrow(b)) next
  delta<-numeric();joint<-data.frame()
  if(nrow(a) && nrow(b)) joint<-merge(a[c('objet_depart','objet_arrivee','longueur_3d')],b[c('objet_depart','objet_arrivee','longueur_3d')],by=c('objet_depart','objet_arrivee'),suffixes=c('_a','_b'))
  rr<-p[p$id_liaison==lot,,drop=FALSE];inc<-as.integer(any(!complete.cases(rr[c('X','Y','Z')])))
  if(nrow(joint)) {
   delta<-joint$longueur_3d_b-joint$longueur_3d_a
   matched[[length(matched)+1]]<-data.frame(id_liaison=lot,modele_a=pair[1],modele_b=pair[2],objet_depart=joint$objet_depart,objet_arrivee=joint$objet_arrivee,longueur_a_xyz=joint$longueur_3d_a,longueur_b_xyz=joint$longueur_3d_b,delta_b_moins_a=delta,lot_incomplet=inc)
  }
  comparison[[length(comparison)+1]]<-data.frame(id_liaison=lot,modele_a=pair[1],modele_b=pair[2],n_a=nrow(a),n_b=nrow(b),n_apparies=length(delta),n_non_apparies_a=nrow(a)-length(delta),n_non_apparies_b=nrow(b)-length(delta),lot_incomplet=inc,delta_moyen=if(length(delta)) mean(delta) else NA_real_,delta_absolu_moyen=if(length(delta)) mean(abs(delta)) else NA_real_,delta_max_absolu=if(length(delta)) max(abs(delta)) else NA_real_)
 }
 list(transitions_appariees=ll_bind(matched),comparaison_transitions=ll_bind(comparison))
}

