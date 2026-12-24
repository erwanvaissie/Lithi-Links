library(lithilinks)
afficher <- getFromNamespace(".ll_table_affichee", "lithilinks")
d <- data.frame(type_lien=c("technique_chronologique", "fragment", "autre",
                             "technique_non_chronologique", NA_character_),
                UPS=c("technique_chronologique", "fragment", "autre", "", NA_character_))
vue <- afficher(d)
stopifnot(identical(vue$UPS,d$UPS), is.na(vue$type_lien[5]),
          identical(vue$type_lien[1:4], c("Relation technique hiérarchisée", "Relation entre fragments",
                                          "Autre relation", "Relation technique non hiérarchisée")),
          d$type_lien[1] == "technique_chronologique")
