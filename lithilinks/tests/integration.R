library(lithilinks)
ns <- asNamespace("lithilinks")
stats_ll <- get("ll_stats",ns)
cloud_ll <- get("ll_cloud",ns)
s <- stats_ll(c(0,2,4))
stopifnot(s$moyenne==2,s$ecart_type==2,s$iqr==2,s$cv==1,abs(s$rms-sqrt(20/3))<1e-12)
stopifnot(is.na(stats_ll(numeric())$rms),is.na(stats_ll(0)$cv))
x <- rbind(c(0,0,0),c(2,0,0),c(2,2,0),c(0,2,0))
a <- cloud_ll(x);b <- cloud_ll(sweep(x,2,c(1500000,4200000,70),"+"))
stopifnot(a$planarite==1,abs(a$distance_standard_xyz-sqrt(2))<1e-12,
  abs(a$distance_standard_xyz-b$distance_standard_xyz)<1e-9,is.na(a$azimut_axe_xy_deg))
stopifnot(nrow(indicateurs_lithi_links())==61L,
  identical(indicateurs_lithi_links(c("rms","cv"))$champ,c("rms","cv")))
err <- try(indicateurs_lithi_links("inexistant"),silent=TRUE)
stopifnot(inherits(err,"try-error"))
if(!interactive()) stopifnot(inherits(try(lithi_links_interactif(),silent=TRUE),"try-error"))
root <- tempfile("lithilinks_tests_");dir.create(root)
r <- lithi_links(exemple_lithi_links("figure"),file.path(root,"complet"),9845,modeles="tous")
stopifnot(inherits(r,"lithi_resultat"),file.exists(r$rapport_html),length(r$analyse)==8L)
text <- paste(readLines(r$rapport_html,warn=FALSE),collapse="\n")
stopifnot(grepl("<svg",text,fixed=TRUE),grepl("H4",text,fixed=TRUE))
stopifnot(all(c("H1","H2","points_H1","points_H2","enveloppes_lots") %in% sf::st_layers(file.path(r$sortie,"liaisons.gpkg"))$name))
# Même résultat complet ou calcul/analyse/rapport séparés.
t <- calculer_liaisons(exemple_lithi_links("figure"),file.path(root,"etapes"),9845,modeles="tous")
stopifnot(is.null(t$analyse),!file.exists(file.path(t$sortie,"analyse","RAPPORT_SYNTHESE.html")))
t <- analyser_liaisons(t)
stopifnot(!file.exists(file.path(t$sortie,"analyse","RAPPORT_SYNTHESE.html")))
stopifnot(isTRUE(all.equal(r$analyse,t$analyse,tolerance=1e-10)))
html <- generer_rapport(t)
stopifnot(file.exists(html))
# Modèles limités, aucune section H4 calculée.
h <- lithi_links(exemple_lithi_links("figure"),file.path(root,"H1_H2"),9845,modeles="H1,H2")
stopifnot(setequal(h$modeles,c("H1","H2")),nrow(h$analyse$dispersion_H4)==0)
# Styles d'élévation exportés et coordonnées XYZ.
qml <- paste(readLines(file.path(h$sortie,"H1.qml"),warn=FALSE),collapse="")
stopifnot(grepl('clamping="Absolute"',qml,fixed=TRUE),grepl('respectLayerSymbol="0"',qml,fixed=TRUE))
geo <- sf::st_read(file.path(h$sortie,"liaisons.gpkg"),layer="H1",quiet=TRUE)
stopifnot("Z" %in% colnames(sf::st_coordinates(geo)))
# Refus d'écraser une session existante.
stopifnot(inherits(try(calculer_liaisons(exemple_lithi_links("figure"),h$sortie,9845),silent=TRUE),"try-error"))
# Objectifs H3, ramification, lacune et XY sans Z.
u <- lithi_links(exemple_lithi_links("tests"),file.path(root,"cas"),9845,modeles="alternatifs")
e <- u$segments
pick <- function(lot,m) e[e$id_liaison==lot & e$modele==m,,drop=FALSE]
g <- pick("GLOBAL","H3_1")
stopifnot(abs(sum(g$longueur_3d[g$orientee==1])-10)<1e-8,
  nrow(pick("BRANCH","H3_2"))==0,nrow(pick("BRANCH","H3_1"))==4,
  nrow(pick("TRIANGLE","H5"))==3,
  abs(sum(pick("TRIANGLE","H5")$longueur_2d)-12)<1e-8)
# Invariance d'unités de toute la chaîne, analyses incluses.
d <- read.csv(exemple_lithi_links("figure"),colClasses="character")
for(k in c("X","Y","Z")) d[[k]] <- as.numeric(d[[k]])*if(k=="Z") 1000 else 100
f <- file.path(root,"cm_mm.csv");write.csv(d,f,row.names=FALSE,na="")
v <- lithi_links(f,file.path(root,"unites"),9845,"cm","mm","tous")
stopifnot(isTRUE(all.equal(r$analyse,v$analyse,tolerance=1e-7)))
message("SUCCES : API, modèles, statistiques, unités, session par étapes, HTML et exports.")
