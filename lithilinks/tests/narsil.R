library(lithilinks)
f <- exemple_lithi_links()
d <- read.csv(f, check.names=FALSE, colClasses="character", fileEncoding="UTF-8")
stopifnot(nrow(d)==182L, length(unique(d$id_liaison))==30L, !anyDuplicated(d$id_piece))
g <- d[d$id_liaison %in% c("N2-MIX04","N3-MIX08","N1-REM01","N1-REM03","N1-REM08"), , drop=FALSE]
test <- tempfile(fileext=".csv")
write.csv(g, test, row.names=FALSE, na="", fileEncoding="UTF-8")
r <- lithi_links(test, epsg=9845, modeles="tous", rapport=FALSE)
v <- r$analyse$comparaison_centres_H4
stopifnot(length(v$deplacement_centre_xy[v$id_liaison=="N1-REM01"])==1L,
          abs(v$deplacement_centre_xy[v$id_liaison=="N1-REM01"])<1e-7)
v <- v[v$id_liaison=="N3-MIX08", , drop=FALSE]
stopifnot(nrow(v)==1L, abs(v$deplacement_centre_xy-1.312709727)<1e-6,
          abs(v$deplacement_centre_xyz-1.312712026)<1e-6)
e <- r$segments
g <- e[e$id_liaison=="N2-MIX04", , drop=FALSE]
stopifnot(length(unique(g$modele))==8L)
arc <- function(model, a, b) {
  any(g$modele==model & g$noeud_depart==paste0("P:",a) & g$noeud_arrivee==paste0("P:",b))
}
stopifnot(arc("H2","NAR-099","NAR-100"),
          arc("H3_1","NAR-099","NAR-102"),
          arc("H3_2","NAR-099","NAR-101"),
          arc("H3_2","NAR-100","NAR-103"),
          !any(e$id_liaison=="N1-REM03" & e$modele=="H3_2"),
          any(e$id_liaison=="N1-REM08" & e$modele=="H1" & e$sous_type=="pont_lacune_spatiale" &
              e$noeud_depart=="P:NAR-058" & e$noeud_arrivee=="P:NAR-060"))
message("Narsil : effectifs, centres et exemples de la notice 03 vérifiés.")
