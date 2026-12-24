.ll_dialogue_relief <- function(ask,colonnes) {
  if(tolower(ask('Configurer relief, pentes ou effort (oui/non)','non'))!='oui') return(NULL)
  cfg <- list(geometrie=tolower(ask('Calculer les formes et volumes 3D (oui/non)','oui'))=='oui')
  mode <- match.arg(ask('Pentes : aucune, simple, table, secteurs, surface','aucune'),
                    c('aucune','simple','table','secteurs','surface'))
  if(mode!='aucune') {
    champ <- ask('Colonne des unités (vide si référence commune)')
    if(nzchar(champ)) {if(!champ %in% colonnes) stop('Champ des unités inconnu.');cfg$unite <- champ}
    if(mode=='simple') cfg$pentes <- data.frame(unite='*',inclinaison_deg=ask('Inclinaison (°)'),
      azimut_descente_deg=ask('Azimut de descente (°), vide si horizontal'))
    if(mode=='table') cfg$pentes <- file.choose()
    if(mode=='secteurs') {
      cfg$secteurs <- list(fichier=file.choose()); nom <- ask('Nom de la couche (vide si unique)')
      if(nzchar(nom)) cfg$secteurs$couche <- nom
    }
    if(mode=='surface') cfg$surfaces <- setNames(list(file.choose()),ask('Unité rattachée au raster','*'))
  }
  if(cfg$geometrie && tolower(ask('Importer des transects GPKG (oui/non)','non'))=='oui') {
    cfg$transects <- list(fichier=file.choose());nom <- ask('Couche de transects (vide si unique)')
    if(nzchar(nom)) cfg$transects$couche <- nom
  }
  effort <- match.arg(ask('Effort de recherche : aucun, saisir, table','aucun'),c('aucun','saisir','table'))
  if(effort=='table') cfg$effort <- file.choose()
  if(effort=='saisir') cfg$effort <- data.frame(perimetre=ask('Périmètre','Session'),jours=ask('Jours'),
    participants=ask('Nombre de chercheurs'),jours_personnes=ask('Jours-personnes'),pieces_examinees=ask('Pièces examinées'),
    investissement=ask('Investissement : faible / important'),competence=ask('Compétence : faible / élevée'))
  cfg
}
