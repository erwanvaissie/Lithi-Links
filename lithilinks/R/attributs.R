# Attributs de session : noms d'origine conservés dans les tables sources.
.ll_champs_calcul <- function() c("id_piece","X","Y","Z","type_liaison",
  "id_liaison","ordre_liaison","reference_h4","nature_piece")

.ll_lire_source <- function(fichier,feuille=1) {
  if(grepl("\\.xlsx$",fichier,ignore.case=TRUE)) {
    if(!requireNamespace("readxl",quietly=TRUE)) stop("Installer readxl.")
    d <- as.data.frame(readxl::read_excel(fichier,sheet=feuille,col_types="text",.name_repair="minimal"))
  } else {
    if(!grepl("\\.csv$",fichier,ignore.case=TRUE)) stop("Formats acceptés : .xlsx et .csv UTF-8.")
    h <- readLines(fichier,n=1L,warn=FALSE,encoding="UTF-8")
    d <- read.table(fichier,header=TRUE,sep=if(grepl(";",h,fixed=TRUE)) ";" else ",",
      quote='"',comment.char="",colClasses="character",fileEncoding="UTF-8-BOM",
      check.names=FALSE,na.strings="NA",fill=FALSE)
  }
  if(anyNA(names(d)) || any(!nzchar(trimws(names(d)))) || anyDuplicated(names(d)))
    stop("Les noms de colonnes doivent être renseignés et uniques.",call.=FALSE)
  d
}
.ll_selection_variables <- function(d,variables) {
  candidates <- setdiff(names(d),.ll_champs_calcul())
  if(is.null(variables) || identical(variables,FALSE)) return(character())
  if(identical(variables,TRUE)) return(candidates)
  if(!is.character(variables) || anyNA(variables) || any(!nzchar(variables)))
    stop("variables : NULL, TRUE ou vecteur de noms exacts.",call.=FALSE)
  if(any(!variables %in% names(d)))
    stop("Variables absentes : ",paste(setdiff(variables,names(d)),collapse=", "),call.=FALSE)
  unique(setdiff(variables,.ll_champs_calcul()))
}
.ll_attributs <- function(source,variables,N,E,out) {
  save <- function(d,nom) utils::write.csv(d,file.path(out,paste0(nom,".csv")),
    row.names=FALSE,na="",fileEncoding="UTF-8")
  mapping <- data.frame(champ_source=variables,
    prefixe_export=variables)
  # Garder le nom exact ; suffixe seulement en cas de collision (SQLite ignore la casse).
  occupied <- tolower(c(names(N),names(E)))
  for(j in seq_along(variables)) {
    base <- variables[j];pref <- base;k <- 1L
    repeat {
      candidate <- paste0(pref,c("_valeur","_statut","_nb_valeurs","_nb_manquants"))
      allfields <- c(candidate,paste0(candidate,"_depart"),paste0(candidate,"_arrivee"),paste0(pref,"_relation"))
      if(!any(tolower(allfields) %in% occupied)) break
      k <- k+1L;pref <- paste0(base,"__",k)
    }
    mapping$prefixe_export[j] <- pref;occupied <- c(occupied,tolower(allfields))
  }
  save(mapping,"variables_session")
  if(!length(variables)) return(list(noeuds=N,segments=E,tables=list(selection=mapping)))
  pieces <- source[,unique(c("id_piece","id_liaison",variables)),drop=FALSE]
  save(pieces,"attributs_pieces")
  correspondances <- list(); distributions <- list()
  for(j in seq_along(variables)) {
    nom <- variables[j]; pref <- mapping$prefixe_export[j]
    val <- rep(NA_character_,nrow(N)); status <- rep("incomplet",nrow(N))
    nb <- manquants <- integer(nrow(N))
    for(i in seq_len(nrow(N))) {
      ids <- strsplit(N$ids_sources[i],"|",fixed=TRUE)[[1]]
      idx <- match(ids,source$id_piece)
      if(anyNA(idx)) stop("Pièce source introuvable pour un nœud.")
      if(j==1L) correspondances[[i]] <- data.frame(id_liaison=N$id_liaison[i],
        modele=N$modele[i],noeud=N$noeud[i],id_piece=ids)
      v <- as.character(source[[nom]][idx])
      absent <- is.na(v) | !nzchar(trimws(v))
      manquants[i] <- sum(absent); vv <- unique(v[!absent]); nb[i] <- length(vv)
      status[i] <- if(any(absent)) "incomplet" else if(length(vv)>1L) "heterogene" else "homogene"
      if(status[i]=="homogene") val[i] <- vv[1]
      # Une ligne par modalité, plus une ligne manquante si nécessaire : aucun séparateur ambigu.
      for(k in seq_along(vv)) distributions[[length(distributions)+1L]] <- data.frame(
        id_liaison=N$id_liaison[i],modele=N$modele[i],noeud=N$noeud[i],
        champ_source=nom,valeur=vv[k],valeur_manquante=0L,effectif=sum(v[!absent]==vv[k]))
      if(any(absent)) distributions[[length(distributions)+1L]] <- data.frame(
        id_liaison=N$id_liaison[i],modele=N$modele[i],noeud=N$noeud[i],
        champ_source=nom,valeur=NA_character_,valeur_manquante=1L,effectif=sum(absent))
    }
    N[[paste0(pref,"_valeur")]] <- val
    N[[paste0(pref,"_statut")]] <- status
    N[[paste0(pref,"_nb_valeurs")]] <- nb
    N[[paste0(pref,"_nb_manquants")]] <- manquants
    if(!is.null(E) && nrow(E)) {
      # Appariement explicite par lot et modèle, même si les noms de nœuds se répètent.
      a <- b <- integer(nrow(E))
      for(i in seq_len(nrow(E))) {
        subset <- which(N$id_liaison==E$id_liaison[i] & N$modele==E$modele[i])
        a[i] <- subset[match(E$noeud_depart[i],N$noeud[subset])]
        b[i] <- subset[match(E$noeud_arrivee[i],N$noeud[subset])]
      }
      if(anyNA(a) || anyNA(b)) stop("Extrémité de segment introuvable.")
      for(suffix in c("valeur","statut","nb_valeurs","nb_manquants")) {
        field <- paste0(pref,"_",suffix)
        E[[paste0(field,"_depart")]] <- N[[field]][a]
        E[[paste0(field,"_arrivee")]] <- N[[field]][b]
      }
      relation <- rep("indetermine",nrow(E))
      certain <- status[a]=="homogene" & status[b]=="homogene"
      relation[certain] <- ifelse(val[a[certain]]==val[b[certain]],"meme_valeur","valeurs_differentes")
      E[[paste0(pref,"_relation")]] <- relation
    }
  }
  liens <- do.call(rbind,correspondances); dist <- do.call(rbind,distributions)
  save(liens,"noeuds_pieces_sources");save(dist,"attributs_noeuds_distribution")
  list(noeuds=N,segments=E,tables=list(selection=mapping,pieces=pieces,
    noeuds_pieces=liens,distributions=dist))
}
