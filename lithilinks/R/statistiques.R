# ===== 16 · Statistiques descriptives, unités en mètres =====
ll_stats <- function(x) {
  x <- x[is.finite(x)]; n <- length(x)
  q <- if(n) as.numeric(quantile(x,c(.1,.25,.5,.75,.9),type=7)) else rep(NA_real_,5)
  mu <- if(n) mean(x) else NA_real_; sdv <- if(n>1) sd(x) else NA_real_
  v <- if(n) mean((x-mu)^2) else NA_real_
  data.frame(n=n,somme=if(n) sum(x) else NA_real_,moyenne=mu,mediane=q[3],
    ecart_type=sdv,minimum=if(n) min(x) else NA_real_,maximum=if(n) max(x) else NA_real_,
    q10=q[1],q25=q[2],q50=q[3],q75=q[4],q90=q[5],iqr=q[4]-q[2],
    cv=if(n>1 && mu>0) sdv/mu else NA_real_,rms=if(n) sqrt(mean(x^2)) else NA_real_,
    asymetrie_moment3=if(n>=3 && v>1e-24) mean((x-mu)^3)/v^1.5 else NA_real_)
}
ll_bind <- function(rows) {
  if(!length(rows)) return(data.frame())
  cols <- unique(unlist(lapply(rows,names)))
  do.call(rbind,lapply(rows,function(r) {for(k in setdiff(cols,names(r))) r[[k]]<-NA; r[,cols,drop=FALSE]}))
}
ll_cloud <- function(x) {
  x <- as.matrix(x); n <- nrow(x)
  out <- data.frame(n=n,forme_interpretable_minimalement=as.integer(n>=4))
  if(!n) return(out)
  mu <- colMeans(x); v <- sweep(x,2,mu); eg <- eigen(crossprod(v)/n,symmetric=TRUE)
  lam <- pmax(eg$values,0); vec <- eg$vectors
  for(j in 1:3) if(vec[which.max(abs(vec[,j])),j]<0) vec[,j] <- -vec[,j]
  out$centre_X<-mu[1];out$centre_Y<-mu[2];out$centre_Z<-mu[3]
  out$distance_standard_xyz<-sqrt(sum(lam));out$distance_standard_xy<-sqrt(mean(rowSums(v[,1:2,drop=FALSE]^2)))
  out$dispersion_z_population<-sqrt(mean(v[,3]^2));out$amplitude_z<-diff(range(x[,3]))
  out$dispersion_normale_plan<-sqrt(lam[3]);out$lambda1<-lam[1];out$lambda2<-lam[2];out$lambda3<-lam[3]
  out$linearite<-if(lam[1]>1e-24) (lam[1]-lam[2])/lam[1] else NA_real_
  out$planarite<-if(lam[1]>1e-24) (lam[2]-lam[3])/lam[1] else NA_real_
  out$sphericite<-if(lam[1]>1e-24) lam[3]/lam[1] else NA_real_
  out$rang_geometrique<-sum(lam>max(lam[1]*1e-12,1e-24))
  e2<-eigen(crossprod(v[,1:2,drop=FALSE])/n,symmetric=TRUE);l2<-pmax(e2$values,0)
  stable<-l2[1]>1e-24 && (l2[1]-l2[2])/l2[1]>1e-8
  out$rapport_petit_grand_axe_xy<-if(l2[1]>1e-24) sqrt(l2[2]/l2[1]) else NA_real_
  out$azimut_axe_xy_deg<-if(stable) (atan2(e2$vectors[1,1],e2$vectors[2,1])*180/pi)%%180 else NA_real_
  out$axe_xy_stable_spectralement<-as.integer(stable)
  out$asymetrie_axe1<-if(n>=3 && lam[1]>1e-24 && (lam[1]-lam[2])/lam[1]>1e-8) ll_stats(as.vector(v%*%vec[,1]))$asymetrie_moment3 else NA_real_
  out$normale_plan_inclinaison_deg<-if(n>=3 && lam[2]>1e-24 && (lam[2]-lam[3])/lam[2]>1e-8) acos(min(1,abs(vec[3,3])))*180/pi else NA_real_
  for(k in 2:3) {
    nm<-if(k==2) 'xy' else 'xyz';dd<-as.matrix(dist(x[,seq_len(k),drop=FALSE]))
    out[[paste0('diametre_',nm)]]<-max(dd);diag(dd)<-Inf
    out[[paste0('plus_proche_voisin_moyen_',nm)]]<-if(n>1) mean(apply(dd,1,min)) else NA_real_
  }
  out
}
