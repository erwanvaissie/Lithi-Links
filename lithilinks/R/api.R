# API publique : aucun calcul ni écriture au chargement du package.
.ll_scalar_text <- function(x, nom) {
  if(!is.character(x) || length(x)!=1L || is.na(x) || !nzchar(trimws(x)))
    stop(nom, " doit être une chaîne non vide.", call.=FALSE)
  x
}
.ll_resultat <- function(x) {
  if(!inherits(x,"lithi_resultat") || !all(c("donnees","modeles","facteur_crs","sortie","rapport") %in% names(x)))
    stop("Utiliser un résultat de calculer_liaisons() ou lithi_links().",call.=FALSE)
  if(!dir.exists(x$sortie)) stop("Le dossier de la session n'existe plus : ",x$sortie,call.=FALSE)
  invisible(TRUE)
}

calculer_liaisons <- function(fichier, sortie=tempfile("lithilinks_"), epsg,
                              unite_xy="m", unite_z=unite_xy,
                              modeles="principaux", feuille=1, variables=NULL, regroupements=NULL, pas_orientation=10, cone_orientation=15, relief=NULL, inventaire=NULL) {
  fichier <- .ll_scalar_text(fichier,"fichier")
  sortie <- .ll_scalar_text(sortie,"sortie")
  if(missing(epsg) || length(epsg)!=1L || is.na(epsg))
    stop("Préciser explicitement le code EPSG du repère source.",call.=FALSE)
  unite_xy <- .ll_scalar_text(unite_xy,"unite_xy")
  unite_z <- .ll_scalar_text(unite_z,"unite_z")
  if(!is.character(modeles) || !length(modeles) || anyNA(modeles) || any(!nzchar(modeles)))
    stop("modeles doit contenir au moins un nom de modèle.",call.=FALSE)
  if (file.exists(file.path(sortie,"analyse","inventaire","taux_participation.csv")))
    stop("Ce dossier contient déjà un inventaire : choisir un autre dossier de sortie.")
  source_check <- .ll_lire_source(fichier,feuille)
  selected <- .ll_selection_variables(source_check,variables)
  regroupements <- .ll_selection_groupes(regroupements,selected)
  population <- .ll_inventaire(source_check,inventaire,regroupements)
  if (is.null(population) && "id_liaison" %in% names(source_check) &&
      any(is.na(source_check$id_liaison) | !nzchar(trimws(source_check$id_liaison))))
    stop("Des pièces ont un id_liaison vide. Pour traiter un inventaire complet, activer inventaire=TRUE ou la case Inventaire complet.")
  if (!nrow(source_check)) stop("Le fichier ne contient aucune pièce.")
  pieces <- source_check
  if (!is.null(population)) {
    if (!nrow(source_check)) stop("Le fichier ne contient aucune pièce.")
  pieces <- source_check[population$liee,,drop=FALSE]
    pieces$id_liaison <- trimws(pieces$id_liaison)
    if (dir.exists(sortie) && length(list.files(sortie, all.files=TRUE, no..=TRUE)))
      stop("Choisir un nouveau dossier ou un dossier vide pour cet inventaire.")
  }
  .ll_options_angles(pas_orientation,cone_orientation)
  # Évaluer le dialogue et préparer une session isolée avant toute écriture du moteur.
  force(relief)
  travail <- sortie
  parent <- dirname(sortie)
  verrou <- file.path(parent,paste0(".",basename(sortie),".lithilinks-lock"))
  if(dir.exists(verrou)) stop("Une publication est déjà en cours : ",verrou)
  isoler <- (!is.null(relief) || !is.null(population)) && !file.exists(sortie)
  if(isoler) {
    if(!dir.exists(parent)) dir.create(parent,recursive=TRUE,showWarnings=FALSE)
    if(!dir.create(verrou,showWarnings=FALSE))
      stop("Dossier parent inaccessible ou autre calcul en cours : ",verrou)
    on.exit(unlink(verrou,recursive=TRUE),add=TRUE)
    travail <- tempfile(".lithilinks_",tmpdir=parent)
    nettoyer <- TRUE
    on.exit(if(nettoyer) unlink(travail,recursive=TRUE),add=TRUE)
  }
  resultat <- .ll_engine(fichier=fichier,sortie=travail,epsg=epsg,
    unite_xy=unite_xy,unite_z=unite_z,modeles=modeles,feuille=feuille,variables=variables,source_pieces=pieces)
  resultat$sortie <- normalizePath(resultat$sortie,winslash="/",mustWork=TRUE)
  resultat$version_package <- as.character(utils::packageVersion("lithilinks"))
  resultat$source <- normalizePath(fichier,winslash="/",mustWork=TRUE)
  if (!is.null(population)) {
    resultat$inventaire <- population$taux
    resultat$pieces_inventaire <- population$pieces
    .ll_export_inventaire(resultat)
  }
  resultat$regroupements <- regroupements
  resultat$pas_orientation <- pas_orientation
  resultat$cone_orientation <- cone_orientation
  paramfile <- file.path(resultat$sortie,"parametres.csv")
  param <- utils::read.csv(paramfile,colClasses="character",check.names=FALSE)
  extra <- data.frame(parametre=c("pas_orientation_deg","cone_orientation_deg","reference_azimuts"),
    valeur=c(as.character(pas_orientation),as.character(cone_orientation),"nord_du_repere_sens_horaire"))
  if(length(regroupements)) extra <- rbind(extra,data.frame(parametre=paste0("regroupement_",seq_along(regroupements)),valeur=regroupements))
  utils::write.csv(rbind(param,extra),paramfile,row.names=FALSE,fileEncoding="UTF-8")
  if(!is.null(relief) && !isTRUE(resultat$sans_lot)) resultat$relief <- .ll_relief(resultat,relief,epsg)
  if(!is.null(relief) && isTRUE(resultat$sans_lot)) {
    message("Aucun lot spatial ; seules les données d’effort éventuelles sont exportées pour le relief.")
    if (!is.null(relief$effort)) {
      effort <- .ll_effort(relief$effort)
      dest <- file.path(resultat$sortie,"analyse","relief")
      dir.create(dest,recursive=TRUE,showWarnings=FALSE)
      utils::write.csv(effort,file.path(dest,"effort_recherche.csv"),row.names=FALSE,na="",fileEncoding="UTF-8")
      resultat$relief <- list(effort_recherche=effort)
    }
  }
  if(isoler) {
    nettoyer <- FALSE
    tryCatch(.ll_publier_dossier(travail, sortie), error=function(e)
      stop(conditionMessage(e), "\nRésultats calculés conservés dans : ", travail, call.=FALSE))
    nettoyer <- TRUE
    resultat$sortie <- normalizePath(sortie,winslash="/",mustWork=TRUE)
  }
  class(resultat) <- c("lithi_resultat","list")
  invisible(resultat)
}

analyser_liaisons <- function(resultat, rapport=FALSE) {
  .ll_resultat(resultat)
  if(!is.logical(rapport) || length(rapport)!=1L || is.na(rapport))
    stop("rapport doit être TRUE ou FALSE.",call.=FALSE)
  if (isTRUE(resultat$sans_lot)) {
    resultat$analyse <- list()
    if (rapport) resultat$rapport_html <- .ll_rapport_sans_lot(resultat)
    return(invisible(resultat))
  }
  resultat$analyse <- ll_analyser(resultat$donnees,resultat$noeuds,
    resultat$segments,resultat$rapport,resultat$modeles,resultat$facteur_crs,
    resultat$sortie,rapport=rapport)
  resultat$orientations <- .ll_export_orientations(resultat$segments,resultat$donnees,
    file.path(resultat$sortie,"analyse","orientations"),resultat$pas_orientation,resultat$cone_orientation)
  resultat$syntheses_modeles <- .ll_export_modeles(resultat)
  resultat$groupes <- .ll_export_groupes(resultat)
  if(rapport) .ll_rapport_general(resultat)
  if(rapport) resultat$rapport_html <- file.path(resultat$sortie,"analyse","RAPPORT_SYNTHESE.html")
  invisible(resultat)
}

generer_rapport <- function(resultat, ouvrir=FALSE) {
  .ll_resultat(resultat)
  if(is.null(resultat$analyse)) stop("Exécuter d'abord resultat <- analyser_liaisons(resultat).",call.=FALSE)
  if(!is.logical(ouvrir) || length(ouvrir)!=1L || is.na(ouvrir))
    stop("ouvrir doit être TRUE ou FALSE.",call.=FALSE)
  if (isTRUE(resultat$sans_lot)) {
    path <- .ll_rapport_sans_lot(resultat)
    if (ouvrir && interactive()) utils::browseURL(path)
    return(invisible(path))
  }
  p <- resultat$donnees
  p[c("X","Y","Z")] <- p[c("X","Y","Z")]*resultat$facteur_crs
  ll_report(resultat$analyse,ll_dictionary(),resultat$rapport,p,
    resultat$modeles,resultat$sortie)
  .ll_rapport_general(resultat)
  path <- normalizePath(file.path(resultat$sortie,"analyse","RAPPORT_SYNTHESE.html"),winslash="/",mustWork=TRUE)
  if(ouvrir && interactive()) utils::browseURL(path)
  invisible(path)
}

lithi_links <- function(fichier, sortie=tempfile("lithilinks_"), epsg,
                       unite_xy="m", unite_z=unite_xy,
                       modeles="principaux", feuille=1, rapport=TRUE, variables=NULL, regroupements=NULL, pas_orientation=10, cone_orientation=15, relief=NULL, inventaire=NULL) {
  if(!is.logical(rapport) || length(rapport)!=1L || is.na(rapport))
    stop("rapport doit être TRUE ou FALSE.",call.=FALSE)
  resultat <- calculer_liaisons(fichier,sortie,epsg,unite_xy,unite_z,modeles,feuille,variables=variables,regroupements=regroupements,
    pas_orientation=pas_orientation,cone_orientation=cone_orientation,relief=relief,inventaire=inventaire)
  resultat <- analyser_liaisons(resultat,rapport=rapport)
  invisible(resultat)
}

lithi_links_interactif <- function() {
  if(!interactive()) stop("Cette fonction nécessite une session interactive. Utiliser lithi_links() en script.",call.=FALSE)
  fichier <- file.choose()
  ask <- function(label,default="") {
    x <- trimws(readline(paste0(label,if(nzchar(default)) paste0(" [",default,"]") else "", " : ")))
    if(nzchar(x)) x else default
  }
  epsg <- ask("Code EPSG du repère source (obligatoire)")
  xy <- ask("Unité XY","m"); z <- ask("Unité Z",xy)
  modeles <- ask("Modèles : principaux, alternatifs, tous, ou H1,H2","principaux")
  sortie <- ask("Dossier de sortie",file.path(dirname(fichier),paste0("resultats_lithilinks_",format(Sys.time(),"%Y%m%d_%H%M%S"))))
  feuille <- if(grepl("\\.xlsx$",fichier,ignore.case=TRUE)) ask("Nom de la feuille Excel (vide : première)") else ""
  if(!nzchar(feuille)) feuille <- 1
  colonnes <- names(.ll_lire_source(fichier,feuille))
  candidates <- setdiff(colonnes,.ll_champs_calcul())
  variables <- character()
  if(length(candidates)) {
    mode <- tolower(ask("Variables complémentaires : aucune, toutes, choisir","aucune"))
    if(!mode %in% c("aucune","toutes","choisir")) stop("Choix de variables inconnu.")
    if(mode=="toutes") variables <- candidates
    if(mode=="choisir") variables <- utils::select.list(candidates,multiple=TRUE,
      title="Choisir les colonnes complémentaires (annuler = aucune)")
  }
  regroupements <- character()
  if(length(variables)) {
    mode <- tolower(ask("Exports par variable : aucun, choisir","aucun"))
    if(!mode %in% c("aucun","choisir")) stop("Choix de regroupement inconnu.")
    if(mode=="choisir") regroupements <- utils::select.list(variables,multiple=TRUE,
      title="Variables de regroupement (analysées séparément)")
  }
  lithi_links(fichier,sortie,epsg,xy,z,modeles,feuille=feuille,variables=variables,
    regroupements=regroupements,relief=.ll_dialogue_relief(ask,colonnes),
    inventaire=.ll_dialogue_inventaire(ask,candidates,regroupements))
}

indicateurs_lithi_links <- function(champs=NULL) {
  d <- ll_dictionary()
  if(is.null(champs)) return(d)
  if(!is.character(champs) || anyNA(champs)) stop("champs doit être un vecteur de noms de champs.",call.=FALSE)
  unknown <- setdiff(champs,d$champ)
  if(length(unknown)) stop("Indicateur inconnu : ",paste(unknown,collapse=", "),call.=FALSE)
  d[match(unique(champs),d$champ),,drop=FALSE]
}

exemple_lithi_links <- function(nom=c("narsil","figure","tests")) {
  fichier <- switch(match.arg(nom),
    narsil = "Les_Fragments_de_Narsil.csv",
    figure = "exemple_figure.csv",
    tests = "cas_tests.csv")
  system.file("extdata", fichier, package="lithilinks", mustWork=TRUE)
}

print.lithi_resultat <- function(x, ...) {
  cat("Session Lithi-Links\n")
  cat("Modèles : ",paste(x$modeles,collapse=", "),"\n",sep="")
  if (!is.null(x$inventaire)) cat("Pièces inventoriées : ",x$inventaire$n_inventorie[1],"\n",sep="")
  cat("Lots : ",length(unique(x$donnees$id_liaison))," ; pièces : ",nrow(x$donnees),"\n",sep="")
  cat("Segments : ",if(is.null(x$segments)) 0L else nrow(x$segments),"\n",sep="")
  cat("Analyse : ",if(is.null(x$analyse)) "non calculée" else "calculée","\n",sep="")
  cat("Dossier : ",x$sortie,"\n",sep="")
  if(!is.null(x$rapport_html)) cat("Rapport : ",x$rapport_html,"\n",sep="")
  invisible(x)
}
