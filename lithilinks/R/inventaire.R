# Une ligne de l'inventaire correspond à une pièce physique.
.ll_inventaire <- function(d, cfg, groupes) {
  if (is.null(cfg) || identical(cfg, FALSE)) return(NULL)
  if (identical(cfg, TRUE)) cfg <- list()
  permis <- c("groupes","dimension","minimum","unite","classe","ordre_classes","classe_min")
  if (!is.list(cfg) || length(setdiff(names(cfg), permis)) ||
      (length(cfg) && (is.null(names(cfg)) || any(!nzchar(names(cfg))) || anyDuplicated(names(cfg)))))
    stop("Options d’inventaire inconnues ou dupliquées.")
  requis <- c("id_piece","id_liaison","type_liaison","ordre_liaison")
  if (!all(requis %in% names(d)) || !nrow(d)) stop("Inventaire vide ou colonnes d’identification manquantes.")
  vide <- function(x) is.na(x) | !nzchar(trimws(x))
  ids <- trimws(d$id_piece)
  if (any(vide(ids)) || anyDuplicated(ids)) stop("L’inventaire exige un id_piece renseigné et unique par pièce.")
  lot <- trimws(d$id_liaison)
  typ <- tolower(trimws(d$type_liaison))
  types <- c("raccord","remontage","mixte","rapprochement")
  liee <- !vide(lot)
  isolee <- vide(lot) & (vide(typ) | typ %in% c("isolé","isolée","isole","isolee")) & vide(d$ordre_liaison)
  if ("reference_h4" %in% names(d))
    isolee <- isolee & (vide(d$reference_h4) | trimws(d$reference_h4) %in% c("0","0.0"))
  err <- !(isolee | (liee & typ %in% types))
  if (any(err)) stop("Attribution de liaison incomplète ou contradictoire pour : ",paste(head(ids[err],10),collapse=", "))
  lots <- split(typ[liee], lot[liee])
  mauvais <- vapply(lots,function(t) length(t)<2L || length(unique(t))!=1L,logical(1))
  if (any(mauvais)) stop("Lots à une seule pièce ou à types contradictoires : ",paste(head(names(lots)[mauvais],10),collapse=", "))
  typ[!liee] <- NA_character_
  champs <- if (is.null(cfg$groupes)) groupes else cfg$groupes
  if (length(champs) && (!is.character(champs) || anyNA(champs) || !all(champs %in% names(d)) || anyDuplicated(champs)))
    stop("Choisir des colonnes de regroupement distinctes présentes dans l’inventaire.")
  champ <- function(nom) {
    if (!is.character(nom) || length(nom)!=1L || is.na(nom) || !nom %in% names(d))
      stop("Choisir une colonne de gabarit présente dans le fichier.")
    trimws(d[[nom]])
  }
  cohortes <- list(tous_gabarits=rep(TRUE,nrow(d)))
  critere <- c(tous_gabarits="Toutes les pièces")
  dimopt <- any(c("dimension","unite","minimum") %in% names(cfg))
  clopt <- any(c("classe","ordre_classes","classe_min") %in% names(cfg))
  if (dimopt && clopt) stop("Choisir un seuil de dimension ou un seuil de classe par session.")
  if (dimopt) {
    vals <- champ(cfg$dimension)
    v <- suppressWarnings(as.numeric(sub(",",".",vals,fixed=TRUE)))
    fautes <- !vide(vals) & (!is.finite(v) | v<0)
    if (any(fautes)) stop("Dimension non numérique ou négative pour : ",paste(head(ids[fautes],10),collapse=", "))
    if (length(cfg$minimum)!=1L || !is.numeric(cfg$minimum) || !is.finite(cfg$minimum) || cfg$minimum<0 ||
        length(cfg$unite)!=1L || !cfg$unite %in% c("mm","cm","m")) stop("Préciser un seuil positif ou nul et son unité (mm, cm ou m), identique à la colonne.")
    v[vide(vals)] <- NA_real_
    cohortes$dimension_min <- v>=cfg$minimum
    critere["dimension_min"] <- paste(cfg$dimension,">=",cfg$minimum,cfg$unite)
  }
  if (clopt) {
    vals <- champ(cfg$classe)
    ordre <- cfg$ordre_classes
    if (!is.character(ordre) || !length(ordre) || any(vide(ordre)) || anyDuplicated(trimws(ordre)) ||
        length(cfg$classe_min)!=1L || !cfg$classe_min %in% trimws(ordre)) stop("Donner les classes dans l’ordre croissant et choisir une classe minimale de cette liste.")
    ordre <- trimws(ordre)
    v <- match(vals, ordre)
    if (any(!vide(vals) & is.na(v))) stop("Classe absente de l’ordre déclaré : ",paste(unique(vals[!vide(vals) & is.na(v)]),collapse=", "))
    cohortes$classe_min <- v>=match(cfg$classe_min,ordre)
    critere["classe_min"] <- paste0(cfg$classe," ≥ ",cfg$classe_min," (ordre : ",paste(ordre,collapse=" < "),")")
  }
  lignes <- list()
  calcul <- function(i, variable, modalite) {
    lapply(names(cohortes),function(coh) {
      ok <- cohortes[[coh]][i]
      elig <- i[which(ok)]
      effectifs <- tabulate(match(typ[elig],types), nbins=length(types))
      n <- length(elig)
      nums <- c(sum(effectifs),effectifs)
      data.frame(cohorte=coh,critere=unname(critere[coh]),variable=variable,modalite=modalite,
                 categorie=c("toutes",types),n_inventorie=length(i),n_sous_seuil=sum(!ok,na.rm=TRUE),
                 n_gabarit_inconnu=sum(is.na(ok)),n_eligible=n,n_pieces_liees=nums,
                 taux_pct=if(n) 100*nums/n else NA_real_, stringsAsFactors=FALSE)
    })
  }
  lignes <- calcul(seq_len(nrow(d)), NA_character_, NA_character_)
  for (v in champs) {
    modal <- trimws(d[[v]])
    modal[vide(modal)] <- NA_character_
    niveaux <- unique(modal)
    for (i in split(seq_len(nrow(d)),match(modal,niveaux)))
      lignes <- c(lignes,calcul(i,v,modal[i[1]]))
  }
  pieces <- data.frame(id_piece=d$id_piece,id_liaison=ifelse(liee,lot,NA_character_),
    type_liaison=typ,statut=ifelse(liee,"liee","sans_liaison_documentee"),stringsAsFactors=FALSE)
  for (coh in names(cohortes)) pieces[[coh]] <- cohortes[[coh]]
  list(liee=liee,taux=do.call(rbind,lignes),pieces=pieces)
}

.ll_texte_inventaire <- function() paste(
  "Pièces liées / pièces éligibles de l’inventaire déclaré complet, en pourcentage.",
  "Une pièce est comptée une fois par cohorte. La catégorie mixte est distincte.",
  "La modalité est celle de la pièce. Les partenaires peuvent relever d’une autre modalité ou être sous le seuil.",
  "Les coordonnées et le choix des modèles n’interviennent pas dans ces taux.")

.ll_section_inventaire <- function(r) {
  if (is.null(r$inventaire)) return(character())
  t <- r$inventaire
  paste0("<h2>Participation aux liaisons dans l’inventaire complet</h2><p>",.ll_texte_inventaire(),"</p>",
    if (t$n_eligible[1]==t$n_pieces_liees[1]) "<p>Toutes les pièces du fichier ont une liaison documentée. Vérifier le périmètre avant d’extrapoler le taux au site.</p>" else "",
    ll_table(t[is.na(t$variable),,drop=FALSE]),
    if(any(!is.na(t$variable))) paste0("<h3>Par modalité (aperçu)</h3>",ll_table(t[!is.na(t$variable),,drop=FALSE],40)) else "",
    '<p><a href="inventaire/taux_participation.csv">Télécharger le tableau complet</a>.</p>')
}

.ll_export_inventaire <- function(r) {
  dest <- file.path(r$sortie,"analyse","inventaire")
  dir.create(dest,recursive=TRUE,showWarnings=FALSE)
  utils::write.csv(r$pieces_inventaire,file.path(dest,"pieces_inventaire.csv"),row.names=FALSE,na="",fileEncoding="UTF-8")
  utils::write.csv(r$inventaire,file.path(dest,"taux_participation.csv"),row.names=FALSE,na="",fileEncoding="UTF-8")
}

.ll_rapport_sans_lot <- function(r) {
  path <- file.path(r$sortie,"analyse","RAPPORT_SYNTHESE.html")
  writeLines(paste0('<!doctype html><html lang="fr"><meta charset="UTF-8"><title>Lithi-Links · Inventaire</title>',
    ll_css(),'<body><main class="ll-analyse"><h1>Inventaire sans lot de liaison</h1>',
    .ll_section_inventaire(r),'</main></body></html>'),path,useBytes=TRUE)
  path
}

.ll_dialogue_inventaire <- function(ask,champs,groupes) {
  if (!tolower(ask("Le fichier couvre-t-il l’inventaire complet ? (oui/non)","non")) %in% c("oui","o")) return(NULL)
  cfg <- list(groupes=character())
  if (length(champs)) cfg$groupes <- utils::select.list(champs,multiple=TRUE,preselect=intersect(groupes,champs),
    title="Variables pour les taux par modalité (annuler = global uniquement)")
  mode <- tolower(ask("Gabarit supplémentaire : aucun, dimension ou classe","aucun"))
  if (!mode %in% c("aucun","dimension","classe")) stop("Choix de gabarit inconnu.")
  if (mode=="dimension") {
    cfg$dimension <- utils::select.list(champs,title="Colonne de la plus grande dimension")
    cfg$unite <- ask("Unité de cette colonne (mm, cm ou m)","cm")
    cfg$minimum <- as.numeric(sub(",",".",ask("Seuil dans cette unité (inclus)","2"),fixed=TRUE))
  }
  if (mode=="classe") {
    cfg$classe <- utils::select.list(champs,title="Colonne de classe granulométrique")
    cfg$ordre_classes <- trimws(strsplit(ask("Classes, de la plus petite à la plus grande, séparées par |"),"|",fixed=TRUE)[[1]])
    cfg$classe_min <- ask("Première classe incluse (libellé exact)")
  }
  cfg
}
