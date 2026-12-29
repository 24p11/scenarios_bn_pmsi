###############################################################################
# helpers.R — helpers purs du pipeline scenarios_bn_pmsi (v8, industrialisation)
#
# Sourcé par extraction.R, tirage.R et les tests.
# Règles : aucune variable globale implicite (toute table de référence est un argument),
# aucun `<<-`, dépendances limitées à dplyr/tidyr/tibble/stringr/purrr/base (+ arrow via
# les arguments `ecrire`/`lire` de pmap_chunks). Ces fonctions masquent les versions
# homonymes de utils.R (retro_code_diabete, get_codes_diabete_from_neo).
# Partie A : helpers de tirage (ex-section 4 du v8 mono-fichier, déplacée telle quelle).
# Partie B : industrialisation (chunking, sélection, résolution des besoins, livrables).
###############################################################################
`%+%` <- function(x, y) paste0(x, y)

## ---- A. Helpers de tirage (ex-section 4) ----

# Classes d'âge (même découpage que prep_data, v7.1.2 l.53-66 / l.238-251)
decoupe_cage <- function(age){
  dplyr::case_when(
    age < 1 ~ "[0-1[",
    age < 5 ~ "[1-5[",
    age < 10 ~ "[5-10[",
    age < 15 ~ "[10-15[",
    age < 18 ~ "[15-18[",
    age < 30 ~ "[18-30[",
    age < 40 ~ "[30-40[",
    age < 50 ~ "[40-50[",
    age < 60 ~ "[50-60[",
    age < 70 ~ "[60-70[",
    age < 80 ~ "[70-80[",
    TRUE ~ "[80-["
  )
}

# Tirage d'un âge (scalaire) dans une classe semi-ouverte "[a-b[" -> a:(b-1) ;
# classe ouverte "[a-[" -> a:age_max. Libellé inconnu -> NA (§5.6).
sample_age_ligne <- function(cage, age_max = 95){
  cage <- as.character(cage)
  if(length(cage) != 1 || is.na(cage)) return(NA_integer_)
  bornes <- as.integer(unlist(regmatches(cage, gregexpr("[0-9]+", cage))))
  if(length(bornes) == 0) return(NA_integer_)
  if(length(bornes) == 1) bornes <- c(bornes, as.integer(age_max) + 1L)
  if(bornes[2] <= bornes[1]) return(bornes[1])
  v <- seq.int(bornes[1], bornes[2] - 1L)
  v[sample.int(length(v), 1)]
}

# Version vectorisée : un tirage indépendant par ligne (§5.6)
sample_age <- function(cage, age_max = 95){
  vapply(as.character(cage), sample_age_ligne, integer(1), age_max = age_max, USE.NAMES = FALSE)
}

# Dédoublonnage à la catégorie 3 caractères (au plus un code par substr(code,1,3), premier
# arrivé conservé) + exclusions par paires de préfixes (§6.4). La graine et les codes
# doctrine doivent être passés en tête de `codes`.
dedup_categorie <- function(codes, paires_exclues = list()){
  codes <- as.character(codes)
  codes <- codes[!is.na(codes) & nzchar(codes)]
  gardes <- character(0)
  for(x in codes){
    if(substr(x, 1, 3) %in% substr(gardes, 1, 3)) next
    exclu <- FALSE
    for(p in paires_exclues){
      p <- as.character(p)
      if(length(p) != 2) stop("exclusions_paires : chaque entrée doit être une paire [prefixeA, prefixeB]")
      if((startsWith(x, p[1]) && any(startsWith(gardes, p[2]))) ||
         (startsWith(x, p[2]) && any(startsWith(gardes, p[1])))){
        exclu <- TRUE
        break
      }
    }
    if(exclu) next
    gardes <- c(gardes, x)
  }
  gardes
}

# Néo-code diabète à partir d'un code (DP ou DAS) ; `defaut` sinon (v7.2 l.341-344)
neo_code_de_diag <- function(diag, code_did, code_dnid_ins, code_dnid, defaut = "N"){
  dplyr::case_when(diag %in% code_dnid_ins ~ "E11i",
                   diag %in% code_dnid ~ "E11ni",
                   diag %in% code_did ~ "E10",
                   TRUE ~ defaut)
}

# Rétro-codage néo-code + complication -> code CIM-10 (utils.R l.336-342).
# 5e caractère : "0" = insulinotraité (E11i, cf. code_dnid_ins = E1120...),
# "8" = non insulinotraité ou sans précision (E11ni, cf. code_dnid = E1128...).
# utils.R inversait 0/8 : corrigé ici (voir MODIFICATIONS_V8.md, écart H1).
retro_code_diabete <- function(neocode, comp){
  comp <- as.character(comp)
  dplyr::case_when(neocode == "E10" ~ paste0("E10", comp),
                   neocode == "E11i" ~ paste0("E11", comp, "0"),
                   neocode == "E11ni" ~ paste0("E11", comp, "8"))
}

# Chemins (codes_diabete.yaml) des codes astérisques obligatoires par type de complication
CHEMINS_ASTERISQUES_DIABETE <- c(
  "2" = "renal/asterisques_obligatoires",
  "3" = "oculaire/asterisques_obligatoires",
  "4" = "neurologique/asterisques_obligatoires",
  "5" = "vasculaire_peripherique/asterisques_obligatoires",
  "6" = "autres_precisees/asterisques_obligatoires"
)

# Tirage de la complication (4e caractère) d'un diabète : distribution empirique
# ref_comp_diabete (cage, diabete, comp, nb), repli toutes classes d'âge si strate vide,
# repli "9" si aucune information. comp "8" (non précisées) -> "9" ; comp "7" (multiples)
# -> 3 à 4 complications distinctes parmi 2:6 (v7 : utils.R l.350-358, v7.2 l.373-385).
tirer_comp_diabete <- function(diabete_, cage_, ref_comp_diabete, comp_forcee = NULL){
  if(!is.null(comp_forcee)){
    comp <- as.character(comp_forcee)
  } else {
    ok <- !is.na(ref_comp_diabete$nb) & ref_comp_diabete$nb > 0 & ref_comp_diabete$diabete == diabete_
    prep_diab <- ref_comp_diabete[ok & ref_comp_diabete$cage == cage_, ]
    if(nrow(prep_diab) == 0) prep_diab <- ref_comp_diabete[ok, ]
    if(nrow(prep_diab) == 0) return(list(comp = "9", comps = "9"))
    comp <- as.character(prep_diab$comp[sample.int(nrow(prep_diab), 1, prob = prep_diab$nb)])
  }
  if(comp == "8") comp <- "9"
  comps <- comp
  if(comp == "7") comps <- sample(c("2", "3", "4", "5", "6"), sample(3:4, 1))
  list(comp = comp, comps = comps)
}

# Codes CIM-10 à insérer pour un néo-code diabète : code E10x / E11xx + astérisques
# obligatoires pour chaque complication 2:6 (utils.R l.345-382, signature explicite §5.2).
# codes_diab : tibble (code, chemin) issu de lire_codes_diabete().
get_codes_diabete_from_neo <- function(diabete_, cage_, ref_comp_diabete, codes_diab, comp_forcee = NULL){
  tc <- tirer_comp_diabete(diabete_, cage_, ref_comp_diabete, comp_forcee)
  code_diabete_sample <- retro_code_diabete(diabete_, tc$comp)
  comp_diag <- character(0)
  for(c_ in tc$comps){
    if(!c_ %in% names(CHEMINS_ASTERISQUES_DIABETE)) next
    candidats <- codes_diab$code[grepl(CHEMINS_ASTERISQUES_DIABETE[[c_]], codes_diab$chemin)]
    if(length(candidats) == 0) next
    comp_diag <- c(comp_diag, candidats[sample.int(length(candidats), 1)])
  }
  c(comp_diag, code_diabete_sample)
}

# Insertion de I10 quand le patient est hypertendu et qu'aucun code hta_autres n'est
# présent (v7.2 l.365). I10 n'est jamais gardé en plus d'un code hta_autres.
ajoute_hta <- function(das, hta_flag, hta_autres){
  das <- das[das != "I10"]
  if(!is.na(hta_flag) && hta_flag != "N" && length(intersect(hta_autres, das)) == 0) das <- c("I10", das)
  das
}

# Regroupement des objets de référence passés aux fonctions de tirage (§5.2 : plus de
# variable globale implicite).
construire_refs <- function(comp_diabete, codes_diab, codes_comp_sat_diab, hta_autres,
                            code_did, code_dnid_ins, code_dnid, neo_codes, paires_exclues = list()){
  stopifnot(is.data.frame(comp_diabete), all(c("cage", "diabete", "comp", "nb") %in% names(comp_diabete)),
            is.data.frame(codes_diab), all(c("code", "chemin") %in% names(codes_diab)),
            is.character(hta_autres), is.character(neo_codes), is.list(paires_exclues))
  list(comp_diabete = comp_diabete, codes_diab = codes_diab, codes_comp_sat_diab = codes_comp_sat_diab,
       hta_autres = hta_autres, code_did = code_did, code_dnid_ins = code_dnid_ins, code_dnid = code_dnid,
       neo_codes = neo_codes, paires_exclues = paires_exclues)
}

# Table de prévalence chronique en deux niveaux : strate (diag2, cage, sexe) et repli (cage, sexe) (§6.2)
prep_ref_chronique <- function(ref_das_chronique){
  list(
    strate = ref_das_chronique |> dplyr::summarise(nb_das = sum(nb_das), .by = c(diag2, das, sexe, cage)),
    repli  = ref_das_chronique |> dplyr::summarise(nb_das = sum(nb_das), .by = c(das, sexe, cage))
  )
}

# Codes candidats d'une strate, avec repli si moins de seuil_ref codes (§6.2)
candidats_chroniques <- function(diag, sexe_, cage_, ref_chro, seuil_ref){
  if(inherits(ref_chro$strate, "index_ref_chro")){   # accès direct (indexer_ref_chronique) : identique au filtre
    tmp <- ref_chro$strate[[cle_strate(diag, sexe_, cage_)]]; if(is.null(tmp)) tmp <- vide_comme(ref_chro$colonnes_strate)
    source <- "strate"
    if(nrow(tmp) < seuil_ref){ tmp <- ref_chro$repli[[cle_strate(sexe_, cage_)]]; if(is.null(tmp)) tmp <- vide_comme(ref_chro$colonnes_repli); source <- "repli" }
    return(list(tmp = tmp, source = source))
  }
  tmp <- ref_chro$strate |> dplyr::filter(meme_code(diag2, diag), sexe == sexe_, cage == cage_)   # §29 : diag2 nullable (Z autonome)
  source <- "strate"
  if(nrow(tmp) < seuil_ref){
    tmp <- ref_chro$repli |> dplyr::filter(sexe == sexe_, cage == cage_)
    source <- "repli"
  }
  list(tmp = tmp, source = source)
}

# Nombre cible de DAS chroniques : distribution empirique (cage, sexe, nb_chro, nb) sinon
# cible dégradée uniforme dans cibles_defaut[[cage]] (§6.2)
tirer_nb_chroniques <- function(cage_, sexe_, ref_nb_chro, cibles_defaut = list()){
  tmp <- ref_nb_chro[ref_nb_chro$cage == cage_ & ref_nb_chro$sexe == sexe_ & !is.na(ref_nb_chro$nb) & ref_nb_chro$nb > 0, ]
  if(nrow(tmp) > 0) return(as.integer(tmp$nb_chro[sample.int(nrow(tmp), 1, prob = tmp$nb)]))
  b <- cibles_defaut[[cage_]]
  if(is.null(b)) return(0L)
  v <- seq.int(b[1], b[2])
  as.integer(v[sample.int(length(v), 1)])
}

# Filtre GHM en C (v7.1.2 l.131-133) : exclut R2630, F0x et F1x sauf F17.
# v7.1.2 écrivait substr(das,1,2)!="F10" (2 caractères comparés à 3 : toujours vrai, F1x
# jamais exclu) ; corrigé en substr(das,1,2)!="F1" (MODIFICATIONS_V8.md, écart H2).
filtre_das_ghm_c <- function(tmp, ghm2_){
  if(substr(ghm2_,3,3)=="C"){
    tmp<-tmp |> dplyr::filter(das !="R2630", substr(das,1,2)!="F0", ( substr(das,1,2)!="F1"  | substr(das,1,3)=="F17") )
  }
  tmp
}

# Cœur de tirage des séjours courts (§6.2). Source : v7.1.2 l.117-164 (sample_das), refondu :
# nb de DAS tiré dans ref_nb_chro (plus de boucle 2:4), repli de strate, dedup_categorie,
# diabète/HTA, nb_tirages variantes. Retourne NULL si la strate est vide.
# Campagnes (chantier « courts en campagnes ») : mêmes mécaniques que sample_das_long — variantes numérotées
# à partir de variante_debut (variante_max du pivot au registre + 1), dédoublonnage souple des variantes
# (dedoublonner), exclusion des hash_das déjà enregistrés pour ce pivot (hash_exclus), AUCUN re-tirage ;
# la doctrine de tirage (saturation, diabète, I10, dedup de catégorie) est inchangée.
sample_das_court <- function(mode_hospit, sexe, cage, ghm2, diag2, duree, nb = NA,
                             ref_chro, ref_nb_chro, refs,
                             nb_tirages = 1, seuil_ref = 20, cibles_defaut = list(), age_max = 95,
                             dedoublonner = FALSE, id_profil = NA_character_, variante_debut = 1L, hash_exclus = "", mdp_pose = NULL, ...){
  mode_hospit_ = as.character(mode_hospit)
  sexe_ = as.character(sexe)
  cage_ = as.character(cage)
  ghm2_ = as.character(ghm2)
  diag = as.character(diag2)
  duree_ = as.integer(duree)
  poids_ = as.numeric(nb)
  
  cand <- candidats_chroniques(diag, sexe_, cage_, ref_chro, seuil_ref)
  tmp <- filtre_das_ghm_c(cand$tmp, ghm2_)
  if(nrow(tmp) < 1) return(NULL)
  
  diabete_dp <- neo_code_de_diag(diag, refs$code_did, refs$code_dnid_ins, refs$code_dnid)
  
  df_tmp <- NULL
  for(i in seq_len(nb_tirages)){
    nb_cible <- tirer_nb_chroniques(cage_, sexe_, ref_nb_chro, cibles_defaut)
    age_i <- sample_age_ligne(cage_, age_max)
    das_samples <- character(0)
    if(nb_cible > 0){
      das_samples <- sample(x = tmp$das, prob = tmp$nb_das, size = min(nb_cible, nrow(tmp)))
    }
    das_samples <- dedup_categorie(das_samples, refs$paires_exclues)
    
    # Diabète : flag issu du DP, sinon d'un néo-code tiré ; néo-codes remplacés par les codes réels
    diabete_ <- diabete_dp
    neo_tires <- intersect(refs$neo_codes, das_samples)
    if(diabete_ == "N" && length(neo_tires) > 0) diabete_ <- neo_tires[1]
    das_samples <- das_samples[!das_samples %in% refs$neo_codes]
    codes_diabete <- character(0)
    if(diabete_ != "N") codes_diabete <- get_codes_diabete_from_neo(diabete_, cage_, refs$comp_diabete, refs$codes_diab)
    
    # HTA : flag porté par un I10 tiré ; I10 retiré si un code hta_autres est présent
    hta_ <- if("I10" %in% das_samples) "I10" else "N"
    das_final <- nettoyer_tokens_das(dedup_categorie(c(codes_diabete, ajoute_hta(das_samples, hta_, refs$hta_autres)), refs$paires_exclues))   # doctrine kit §5 : jamais de token NA / vide collé
    
    tibble::tibble(mode_hospit = mode_hospit_, sexe = sexe_, cage = cage_, ghm2 = ghm2_, diag2 = diag,
                   duree = duree_, poids = poids_, variante = as.integer(variante_debut) + i - 1L, age = age_i,
                   source_ref = cand$source, nb_cible = nb_cible, nb_das = length(das_final),
                   diabete_scenario = diabete_, hta_scenario = hta_,
                   diagnostic_associes = paste(das_final, collapse = " ")) |>
      dplyr::bind_rows(df_tmp) -> df_tmp
  }
  
  # Unicité souple (campagnes) : variantes d'un même pivot dédoublonnées sur le jeu complet de DAS ; AUCUN re-tirage.
  if(isTRUE(dedoublonner) && !is.null(df_tmp)){
    df_tmp$nb_variantes_demandees <- as.integer(nb_tirages)
    df_tmp <- dedoublonner_variantes(df_tmp, "diagnostic_associes")
  }
  # Identifiants stables (recette id_courts_v1) et exclusion des jeux déjà enregistrés au registre pour ce pivot
  if(!is.null(df_tmp) && !is.na(id_profil)){
    df_tmp$id_profil <- as.character(id_profil)
    df_tmp$hash_das <- hash_das_de(df_tmp$diagnostic_associes, mdp_pose)   # §29 : hash étendu au code Z posé (Z autonomes) ; inchangé sinon
    exclus <- strsplit(as.character(hash_exclus), " ", fixed = TRUE)[[1]]; exclus <- exclus[nzchar(exclus)]
    if(length(exclus) > 0) df_tmp <- df_tmp[!df_tmp$hash_das %in% exclus, , drop = FALSE]
    df_tmp$id_scenario <- id_scenario_de(df_tmp$id_profil, df_tmp$variante)
    if(nrow(df_tmp) == 0) return(NULL)
  }
  if(!is.null(df_tmp) && !is.null(mdp_pose)) df_tmp$mdp_pose <- as.character(mdp_pose)   # §29 : le Z posé à la sélection suit le scénario jusqu'à l'habillage (colonne présente seulement si la sélection la porte)
  
  return(df_tmp)
}

# Cœur de tirage des séjours longs (§6.3). Source : v7.2 l.330-422 (sample_das), corrigé :
# §5.1 sexe == sexe_ ; §5.2 age en argument ; §5.4 dedup_categorie ; §5.5 codes_diab ;
# tables de référence en argument. Retourne NULL si la strate est vide.
sample_das_long <- function(mode_hospit, sexe, age, cage, racine, ghm2, diabete, hta, diag2, nbda,
                            diagnostic_associes, type_unite = NA, prep_sc = NA, poids = NA,
                            ref_das_aigu, refs, nb_tirage = 1, dedoublonner = FALSE,
                            id_profil = NA_character_, variante_debut = 1L, hash_exclus = "", mdp_pose = NULL, ...){
  
  mode_hospit_ = as.character(mode_hospit)
  sexe_ = as.character(sexe)
  age_ = as.character(age)
  cage_ = as.character(cage)
  racine_ = as.character(racine)
  ghm2_ = as.character(ghm2)
  type_unite_ = as.character(type_unite)
  prep_sc_ = as.numeric(prep_sc)
  poids_ = as.numeric(poids)
  
  da = unlist(stringr::str_split(diagnostic_associes," "))
  da = da[!is.na(da) & nzchar(da)]
  # Doctrine kit §5 (journal §27.6) : une graine VIDE arrive du catalogue comme le texte "NA" (collapse_graine : NA -> "NA").
  # La graine reste TELLE QUELLE (colonne `graine` de sortie, catalogue, identifiants : la recette id_v1 porte sur elle) ;
  # seul l'ASSEMBLAGE des DAS écarte les tokens non-code — plus de DAS littéral « NA » dans diagnostic_associes.
  graine_ = paste(da, collapse = " ")
  da = nettoyer_tokens_das(da)
  diag = as.character(diag2)
  diabete_ = as.character(diabete)
  diabete_ = neo_code_de_diag(diag, refs$code_did, refs$code_dnid_ins, refs$code_dnid, defaut = diabete_)
  hta_ = as.character(hta)
  
  nbda_ = as.integer(nbda)
  
  if(inherits(ref_das_aigu, "index_ref_das")){   # accès direct à la strate (indexer_ref_das) : identique au filtre, prouvé en test
    tmp <- ref_das_aigu[[cle_strate(diag, mode_hospit_, sexe_, cage_, ghm2_)]]
    if(is.null(tmp)) return(NULL)
    tmp <- tmp[!tmp$das %in% da, , drop = FALSE]
  } else {
  ref_das_aigu |> dplyr::filter(meme_code(diag2, diag),mode_hospit == mode_hospit_, sexe == sexe_, cage== cage_,ghm2==ghm2_,!das%in%da )  -> tmp   # §5.1 (ex sexe_ ==sexe_)
  }
  
  if(nrow(tmp)<1) return(NULL)
  
  df_tmp<-NULL
  
  nb_max = min(nbda_,nrow(tmp))
  
  for(i in seq_len(nb_tirage)){
    
    sample(x= tmp$das,prob = tmp$n,size = nb_max)->das_samples
    
    das_samples <- dedup_categorie(c(da, das_samples), refs$paires_exclues)   # §5.4 (ex filter_chap) ; la graine passe en premier
    
    das_samples <- ajoute_hta(das_samples, hta_, refs$hta_autres)
    
    #Pour le diabète :
    # - Vérification des DAS finalement choisis :
    #   * Si complication en lien avec diabète = complication multiples
    #   * Sinon : répartition en fonction de l'âge et du diabète
    if(diabete_ != "N"){
      comp_forcee <- if(length(intersect(c(diag, das_samples), refs$codes_comp_sat_diab)) != 0) "7" else NULL
      codes_diabete <- get_codes_diabete_from_neo(diabete_, cage_, refs$comp_diabete, refs$codes_diab, comp_forcee)
      das_samples <- dedup_categorie(c(da, codes_diabete, das_samples), refs$paires_exclues)
    }
    das_samples <- nettoyer_tokens_das(das_samples)   # doctrine kit §5 : filtre des tokens non-code AVANT le collage
    
    tibble::tibble(mode_hospit = mode_hospit_, sexe = sexe_, age = age_, cage = cage_, racine = racine_,
                   ghm2 = ghm2_, diabete = as.character(diabete), hta = hta_, diag2 = diag, nbda = nbda_,
                   type_unite = type_unite_, prep_sc = prep_sc_, poids = poids_, variante = as.integer(variante_debut) + i - 1L,
                   graine = graine_, diabete_scenario = diabete_,
                   nb_das = length(das_samples),
                   diagnostic_associes = paste(das_samples, collapse = " ")) |>
      dplyr::bind_rows(df_tmp) -> df_tmp
    
  }
  
  # Unicité souple (quota_dp_fixe) : les nb_tirage variantes d'une même ligne sont dédoublonnées
  # sur le jeu complet de DAS (graine + complétion + doctrine, ordre indifférent) ; AUCUN re-tirage.
  if(isTRUE(dedoublonner) && !is.null(df_tmp)){
    df_tmp$nb_variantes_demandees <- as.integer(nb_tirage)
    df_tmp <- dedoublonner_variantes(df_tmp, "diagnostic_associes")
  }
  # Campagnes : identifiants stables et exclusion des jeux déjà enregistrés au registre pour ce profil
  # (recyclage à variantes nouvelles : doublon inter-campagnes éliminé comme un doublon intra-ligne, sans re-tirage)
  if(!is.null(df_tmp) && !is.na(id_profil)){
    df_tmp$id_profil <- as.character(id_profil)
    df_tmp$hash_das <- hash_das_de(df_tmp$diagnostic_associes, mdp_pose)   # §29 : hash étendu au code Z posé (Z autonomes) ; inchangé sinon
    exclus <- strsplit(as.character(hash_exclus), " ", fixed = TRUE)[[1]]; exclus <- exclus[nzchar(exclus)]
    if(length(exclus) > 0) df_tmp <- df_tmp[!df_tmp$hash_das %in% exclus, , drop = FALSE]
    df_tmp$id_scenario <- id_scenario_de(df_tmp$id_profil, df_tmp$variante)
    if(nrow(df_tmp) == 0) return(NULL)
  }
  if(!is.null(df_tmp) && !is.null(mdp_pose)) df_tmp$mdp_pose <- as.character(mdp_pose)   # §29 : le Z posé à la sélection suit le scénario jusqu'à l'habillage (colonne présente seulement si la sélection la porte)
  
  return(df_tmp)
  
}

# Codes CIM-10 dont le libellé indique « sans précision » (§7.5) ; codes sans point.
codes_imprecis_de_cim <- function(cim, motif = "sans précision|non précisé"){
  stopifnot(all(c("code", "libelle") %in% names(cim)))
  code <- gsub(".", "", as.character(cim$code), fixed = TRUE)
  unique(code[grepl(motif, enc2utf8(as.character(cim$libelle)), ignore.case = TRUE, perl = TRUE)])
}

# --- Helpers du rapport de contrôle (§8.2) ---
split_das <- function(x){
  x <- ifelse(is.na(x), "", as.character(x))
  lapply(strsplit(x, " ", fixed = TRUE), function(v) v[nzchar(v)])
}

# Vérifications programmatiques d'un jeu de scénarios. Retourne une liste de compteurs
# (0 attendu partout). NA si la colonne nécessaire est absente.
controler_scenarios <- function(df, hta_autres, seuil_pivot){
  n <- nrow(df)
  res <- list(n = n, doublons_categorie = NA, diabete_hors_flag = NA, i10_avec_hta_autres = NA, poids_sous_seuil = NA)
  if("poids" %in% names(df)) res$poids_sous_seuil <- sum(!(df$poids > seuil_pivot), na.rm = TRUE)
  if(!"diagnostic_associes" %in% names(df) || n == 0) return(res)
  das <- split_das(df$diagnostic_associes)
  res$doublons_categorie <- sum(vapply(das, function(v) any(duplicated(substr(v, 1, 3))), logical(1)))
  res$i10_avec_hta_autres <- sum(vapply(das, function(v) "I10" %in% v && length(intersect(v, hta_autres)) > 0, logical(1)))
  if("diabete_scenario" %in% names(df)){
    a_diab <- vapply(das, function(v) any(substr(v, 1, 3) %in% c("E10", "E11")), logical(1))
    res$diabete_hors_flag <- sum(a_diab & df$diabete_scenario == "N")
  }
  res
}

# Distribution du nombre de DAS par classe d'âge (comptes)
distribution_nb_das <- function(df){
  if(!"diagnostic_associes" %in% names(df) || nrow(df) == 0) return(NULL)
  df |>
    dplyr::mutate(nb_das = lengths(split_das(diagnostic_associes))) |>
    dplyr::summarise(n = dplyr::n(), moy = round(mean(nb_das), 2), min = min(nb_das),
                     q50 = stats::median(nb_das), max = max(nb_das), .by = cage) |>
    dplyr::arrange(cage)
}

# Taux de DAS « sans précision » parmi les DAS de sortie (mesuré, pas corrigé)
taux_imprecis <- function(df, codes_imprecis){
  if(!"diagnostic_associes" %in% names(df) || nrow(df) == 0) return(NA_real_)
  v <- unlist(split_das(df$diagnostic_associes))
  if(length(v) == 0) return(NA_real_)
  round(mean(v %in% codes_imprecis), 4)
}

## ---- B. Industrialisation ----

# --- B1. Chunking DYNAMIQUE avec reprise ----------------------------------------------------
# Taille de chunk dimensionnée par les données : au plus nb_chunks_max chunks par tirage, jamais
# de chunks minuscules (plancher chunk_size_min) ; chunk_size_fixe non-NA court-circuite le calcul.
taille_chunk <- function(n, nb_chunks_max = NB_CHUNKS_MAX, chunk_size_min = CHUNK_SIZE_MIN, chunk_size_fixe = CHUNK_SIZE_FIXE){
  if(!is.na(chunk_size_fixe)) return(as.integer(chunk_size_fixe))
  stopifnot(nb_chunks_max >= 1, chunk_size_min >= 1)
  as.integer(max(chunk_size_min, ceiling(n / nb_chunks_max)))
}

# Sidecar de reprise : <dossier>/<prefixe>_chunks_meta.yaml (n, chunk_size, seed_base, nb_chunks,
# date), écrit AVANT le premier chunk. Les index de chunks désignent des PLAGES DE LIGNES de df :
# reprendre sur un découpage différent (n, chunk_size ou seed_base) corromprait silencieusement
# le résultat -> stop() explicite. Chunks présents sans sidecar (dossier antérieur au chantier)
# -> même stop, en l'expliquant.
verifier_chunks_meta <- function(existant, courant, dossier, prefixe){
  cles <- c("n", "chunk_size", "seed_base")
  if(is.null(existant)){
    return(sprintf("pmap_chunks : des chunks `%s_chunk_*` existent dans %s sans sidecar %s_chunks_meta.yaml (dossier antérieur au chantier « chunking dynamique » : découpage inconnu). Videz %s ou restaurez le sidecar.", prefixe, dossier, prefixe, dossier))
  }
  diff <- cles[vapply(cles, function(k) !identical(as.numeric(unlist(existant[[k]])), as.numeric(courant[[k]])), logical(1))]
  if(length(diff) == 0) return(NULL)
  sprintf("pmap_chunks : découpage incompatible avec les chunks existants de `%s` dans %s ; videz %s ou restaurez les paramètres : attendu %s ; reçu %s.",
          prefixe, dossier, dossier,
          paste(sprintf("%s = %s", cles, vapply(cles, function(k) paste(unlist(existant[[k]]), collapse = ","), character(1))), collapse = ", "),
          paste(sprintf("%s = %s", cles, vapply(cles, function(k) as.character(courant[[k]]), character(1))), collapse = ", "))
}

# Découpe df en chunks de chunk_size lignes (NULL = taille_chunk(nrow(df))) ; chunk i : si
# <dossier>/<prefixe>_chunk_%04d<ext> existe -> sauté (reprise) ; sinon set.seed(seed_base + i),
# pmap(f, ...), écriture du chunk. Fin : relecture de tous les chunks, retour assemblé. Le seed
# par chunk garantit : reprise après plantage == exécution complète, bit à bit. `ecrire`/`lire`
# sont injectables (arrow par défaut ; les tests peuvent passer saveRDS/readRDS).
# chunk_range = c(i, j) : ne traite que les chunks i..j (PARALLÉLISME par sessions sur plages
# disjointes du même dossier ; sidecar partagé, vérifié, pas réécrit s'il existe et concorde) ;
# assembler = FALSE (défaut quand une plage est donnée) : pas de relecture finale. Écriture
# ATOMIQUE de chaque chunk (.tmp puis file.rename) : un plantage ne laisse jamais un chunk
# partiel pris pour complet (les .tmp orphelins sont ignorés et recalculés). Débit imprimé.
pmap_chunks <- function(df, f, chunk_size = NULL, dossier, prefixe, seed_base, ...,
                        garder_chunks = TRUE, ecrire = arrow::write_parquet, lire = arrow::read_parquet,
                        ext = ".parquet", verbose = TRUE, chunk_range = NULL, assembler = is.null(chunk_range)){
  stopifnot(is.data.frame(df))
  if(!dir.exists(dossier)) dir.create(dossier, recursive = TRUE)
  n <- nrow(df)
  if(is.null(chunk_size)) chunk_size <- taille_chunk(n)
  stopifnot(chunk_size >= 1)
  n_chunks <- if(n == 0) 0L else as.integer(ceiling(n / chunk_size))
  if(verbose) cat(sprintf("  [chunks %s] n = %d lignes ; chunk_size = %d ; %d chunk(s) dans %s\n", prefixe, n, as.integer(chunk_size), n_chunks, dossier))
  # Garde-fou de reprise (sidecar)
  f_meta <- file.path(dossier, prefixe %+% "_chunks_meta.yaml")
  courant <- list(n = as.integer(n), chunk_size = as.integer(chunk_size), seed_base = as.numeric(seed_base), nb_chunks = n_chunks, date = as.character(Sys.Date()))
  motif_chunk <- "^" %+% prefixe %+% "_chunk_[0-9]{4}" %+% gsub(".", "\\.", ext, fixed = TRUE) %+% "$"
  chunks_presents <- list.files(dossier, pattern = motif_chunk)
  if(length(chunks_presents) > 0 || file.exists(f_meta)){
    msg <- verifier_chunks_meta(if(file.exists(f_meta)) yaml::read_yaml(f_meta) else NULL, courant, dossier, prefixe)
    if(!is.null(msg)) stop(msg, call. = FALSE)
  }
  if(!file.exists(f_meta)) yaml::write_yaml(courant, f_meta)   # écrit AVANT le premier chunk ; jamais réécrit s'il concorde
  a_traiter <- seq_len(n_chunks)
  if(!is.null(chunk_range)){
    stopifnot(length(chunk_range) == 2, chunk_range[1] >= 1, chunk_range[2] >= chunk_range[1])
    a_traiter <- a_traiter[a_traiter >= chunk_range[1] & a_traiter <= chunk_range[2]]
    if(verbose) cat(sprintf("  [chunks %s] plage traitée : %d..%d\n", prefixe, chunk_range[1], min(chunk_range[2], n_chunks)))
  }
  fichiers <- file.path(dossier, sprintf("%s_chunk_%04d%s", prefixe, seq_len(n_chunks), ext))
  n_faits <- 0L; t_cum <- 0; lignes_cum <- 0L   # extrapolation (bannière tous les 10 chunks traités dans cette session)
  for(i in a_traiter){
    fichier <- fichiers[i]
    if(file.exists(fichier)){
      if(verbose) cat(sprintf("  chunk %s %04d/%04d : déjà présent, sauté\n", prefixe, i, n_chunks))
      next
    }
    idx <- ((i - 1) * chunk_size + 1):min(i * chunk_size, n)
    t0 <- Sys.time()
    set.seed(seed_base + i)
    res <- purrr::pmap(df[idx, , drop = FALSE], f, ...) |> purrr::list_rbind()
    if(is.null(res) || nrow(res) == 0 || ncol(res) == 0) res <- tibble::tibble(.chunk_vide = logical(0))
    tmp <- fichier %+% ".tmp"
    ecrire(res, tmp); if(!file.rename(tmp, fichier)) stop("pmap_chunks : échec du renommage atomique de " %+% tmp, call. = FALSE)
    d <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    if(verbose) cat(sprintf("  chunk %s %04d/%04d : %d lignes (%d entrées) en %.1f s — débit %.0f scénarios/s\n", prefixe, i, n_chunks, nrow(res), length(idx), d, if(d > 0) nrow(res) / d else NA))
    n_faits <- n_faits + 1L; t_cum <- t_cum + d; lignes_cum <- lignes_cum + nrow(res)
    if(verbose && n_faits %% 10L == 0L){
      restant <- sum(!file.exists(fichiers[a_traiter]))
      cat(sprintf("  [chunks %s] %d chunk(s) traités dans cette session (%.1f min) ; restant dans la plage : %d ≈ %.1f min au débit moyen (%.0f scénarios/s)\n",
                  prefixe, n_faits, t_cum / 60, restant, if(n_faits > 0) restant * (t_cum / n_faits) / 60 else NA, if(t_cum > 0) lignes_cum / t_cum else NA))
    }
  }
  if(!assembler) return(invisible(NULL))
  manquants <- fichiers[!file.exists(fichiers)]
  if(length(manquants) > 0) stop("pmap_chunks : assemblage impossible, chunks manquants : " %+% paste(basename(manquants), collapse = ", "), call. = FALSE)
  out <- purrr::map(fichiers, function(fi) tibble::as_tibble(lire(fi))) |> purrr::list_rbind()
  if(".chunk_vide" %in% names(out)) out$.chunk_vide <- NULL
  if(!garder_chunks) unlink(fichiers)
  out
}

# Relecture des chunks d'un dossier par lots (finalisation en flux) : applique f(df_lot, i_lot)
lire_chunks_par_lots <- function(dossier, prefixe, taille_lot, f, ext = ".parquet", lire = arrow::read_parquet){
  motif <- "^" %+% prefixe %+% "_chunk_[0-9]{4}" %+% gsub(".", "\\.", ext, fixed = TRUE) %+% "$"
  fichiers <- sort(list.files(dossier, pattern = motif, full.names = TRUE))
  if(length(fichiers) == 0) return(invisible(0L))
  lots <- split(fichiers, ceiling(seq_along(fichiers) / taille_lot))
  for(i in seq_along(lots)){
    d <- purrr::map(lots[[i]], function(fi) tibble::as_tibble(lire(fi))) |> purrr::list_rbind()
    if(".chunk_vide" %in% names(d)) d$.chunk_vide <- NULL
    f(d, i); rm(d); gc()
  }
  invisible(length(lots))
}

# --- B2. Sélection des séjours longs -------------------------------------------------
# Mode "catalogue_complet" : chaque ligne du catalogue -> nb_variantes tirages de complétion.
selection_catalogue_complet <- function(df, budget){
  stopifnot(nrow(df) > 0, budget >= 1)
  nb_variantes <- as.integer(ceiling(budget / nrow(df)))
  list(nb_variantes = nb_variantes, nrow = nrow(df), volume_attendu = nrow(df) * nb_variantes)
}

# Répartition d'un entier x entre des clés, méthode des plus forts restes ; à égalité de
# reste (cas général : parts égales), priorité décroissante puis ordre alphabétique des clés.
repartir_equitable <- function(x, cles, priorite = NULL){
  n <- length(cles)
  base <- x %/% n
  reste <- x %% n
  parts <- rep(as.integer(base), n)
  if(reste > 0){
    ordre <- if(is.null(priorite)) order(cles) else order(-priorite, cles)
    parts[ordre[seq_len(reste)]] <- parts[ordre[seq_len(reste)]] + 1L
  }
  stats::setNames(parts, cles)
}

tirer_avec_remise <- function(df, taille, col_poids){
  if(taille <= 0 || nrow(df) == 0) return(df[0, , drop = FALSE])
  idx <- sample.int(nrow(df), taille, replace = TRUE, prob = df[[col_poids]])
  df[idx, , drop = FALSE]
}

# Mode "quota_dp" : X = ceiling(budget / nb de diag2) scénarios par DP exactement.
# Par diag2 : U = types d'unités présents, P = quota_min_par_unite.
#   si length(U) * P >= X : X réparti équitablement entre les types (plus forts restes),
#                           tirage pondéré par poids avec remise dans chaque type ;
#   sinon : P par type (pondéré, avec remise, dans le type), puis X - length(U) * P au poids
#           avec remise sur tout le catalogue du DP (origine "libre").
selection_quota_dp <- function(df, budget, quota_min_par_unite, col_dp = "diag2", col_unite = "type_unite", col_poids = "poids"){
  stopifnot(all(c(col_dp, col_unite, col_poids) %in% names(df)), nrow(df) > 0, budget >= 1)
  dps <- unique(df[[col_dp]])
  X <- as.integer(ceiling(budget / length(dps)))
  P <- as.integer(quota_min_par_unite)
  res <- vector("list", length(dps))
  for(k in seq_along(dps)){
    d <- df[meme_code(df[[col_dp]], dps[k]), , drop = FALSE]   # §29 : diag2 nullable (les Z autonomes forment UN groupe « sans DP »)
    poids_type <- tapply(d[[col_poids]], d[[col_unite]], sum)
    U <- names(poids_type)
    parts <- list()
    if(length(U) * P >= X){
      quotas <- repartir_equitable(X, U, priorite = as.numeric(poids_type))
      for(u in U) if(quotas[[u]] > 0){
        s <- tirer_avec_remise(d[d[[col_unite]] == u, , drop = FALSE], quotas[[u]], col_poids)
        s$origine <- "plancher_" %+% u
        parts[[length(parts) + 1]] <- s
      }
    } else {
      for(u in U){
        s <- tirer_avec_remise(d[d[[col_unite]] == u, , drop = FALSE], P, col_poids)
        s$origine <- "plancher_" %+% u
        parts[[length(parts) + 1]] <- s
      }
      s <- tirer_avec_remise(d, X - length(U) * P, col_poids)
      s$origine <- "libre"
      parts[[length(parts) + 1]] <- s
    }
    res[[k]] <- dplyr::bind_rows(parts)
  }
  out <- dplyr::bind_rows(res)
  out$id_selection <- seq_len(nrow(out))
  list(selection = out, quota_par_dp = X, nb_dp = length(dps))
}

# Effectifs sélectionnés par diag2 × type_unite (mode quota_dp), format long + total par DP
effectifs_selection <- function(sel){
  sel |>
    dplyr::summarise(n = dplyr::n(), .by = c(diag2, type_unite)) |>
    tidyr::pivot_wider(names_from = type_unite, values_from = n, values_fill = 0L) |>
    dplyr::mutate(total = rowSums(dplyr::pick(-diag2))) |>
    dplyr::arrange(diag2)
}

# --- B3. Résolution des besoins (extraction) ------------------------------------------
etbs_label  <- function(etbs) gsub("[^A-Za-z0-9]", "", etbs)
nom_partiel <- function(etbs, an) sprintf("catalogue_partiel_%s_%s.parquet", etbs_label(etbs), an)
nom_ref     <- function(nom) nom %+% ".parquet"

# Fonction pure : à partir des fichiers présents (noms de base), calcule le plan :
# itérations (etbs, an) à faire, refs à faire, années à préparer (prep_data), besoin de
# prep_das_chronique. Ordre des itérations = celui des boucles (types × années).
# ans_courts / refs_courts (chantier « courts en campagnes » §1bis) : les refs du tirable courts exigent prep_data (et
# prep_das_chronique pour les chroniques) des années ANS_COURTS ; les autres refs, AN_REF seule. La résolution des besoins
# l'assure : annees_a_preparer et annees_das_chronique.
resoudre_besoins <- function(types_etbs, ans, an_ref, fichiers_partiels, fichiers_exports,
                             forcer_refs = FALSE, noms_refs, refs_chroniques, ans_courts = an_ref, refs_courts = character(0)){
  it <- data.frame(etbs = rep(types_etbs, each = length(ans)), an = rep(as.integer(ans), times = length(types_etbs)),
                   stringsAsFactors = FALSE)
  it$fichier <- nom_partiel(it$etbs, it$an)
  it$a_faire <- !(it$fichier %in% basename(fichiers_partiels))
  refs <- data.frame(nom = noms_refs, fichier = nom_ref(noms_refs), stringsAsFactors = FALSE)
  refs$a_faire <- isTRUE(forcer_refs) | !(refs$fichier %in% basename(fichiers_exports))
  courts <- refs$nom %in% refs_courts
  annees <- sort(unique(c(it$an[it$a_faire], if(any(refs$a_faire & !courts)) as.integer(an_ref), if(any(refs$a_faire & courts)) as.integer(ans_courts))))
  chro <- refs$a_faire & refs$nom %in% refs_chroniques
  annees_chro <- sort(unique(c(if(any(chro & !courts)) as.integer(an_ref), if(any(chro & courts)) as.integer(ans_courts))))
  list(iterations = it, refs = refs, annees_a_preparer = as.integer(annees),
       prep_das_chronique = length(annees_chro) > 0, annees_das_chronique = as.integer(annees_chro),
       rien_a_faire = !any(it$a_faire) && !any(refs$a_faire))
}

imprimer_plan <- function(plan){
  it <- plan$iterations; refs <- plan$refs
  cat("== PLAN D'EXTRACTION ==\n")
  cat(sprintf("Itérations (etbs, an) : %d à faire, %d sautées (partiel présent)\n", sum(it$a_faire), sum(!it$a_faire)))
  for(i in seq_len(nrow(it))) cat(sprintf("  %-6s %-6s %s\n", it$etbs[i], it$an[i], if(it$a_faire[i]) "A FAIRE" else "sauté"))
  cat(sprintf("Références : %d à faire, %d sautées\n", sum(refs$a_faire), sum(!refs$a_faire)))
  for(i in seq_len(nrow(refs))) cat(sprintf("  %-36s %s\n", refs$nom[i], if(refs$a_faire[i]) "A FAIRE" else "sautée"))
  cat("Années à préparer (prep_data) : ", if(length(plan$annees_a_preparer)) paste(plan$annees_a_preparer, collapse = ", ") else "aucune", "\n")
  cat("prep_das_chronique            : ", if(plan$prep_das_chronique) paste(plan$annees_das_chronique, collapse = ", ") else "non", "\n")
  if(plan$rien_a_faire) cat("TOUT EST A JOUR : aucune requête base, passage direct à l'agrégation.\n")
  invisible(plan)
}

# --- B4. Partiels : méta et instrumentation --------------------------------------------
# Les partiels dépendent de K_GRAINE_LONGS et de la logique amont (prep_data, prep_scenarios2,
# NBDA_MAX, DUREE_LONGS, PIVOTS_LONGS : filtres des séjours et grain des comptes), PAS du seuil
# > SEUIL_PIVOT ni du périmètre d'années. Toute différence sur ces clés rend les partiels
# invalides -> stop() ; VERSION_SCRIPT différent -> avertissement seulement.
CLES_PARTIELS_BLOQUANTES <- c("K_GRAINE_LONGS", "NBDA_MAX", "DUREE_LONGS", "PIVOTS_LONGS")
CLES_PARTIELS_AVERTISSEMENT <- c("VERSION_SCRIPT")

meta_partiels_courant <- function(k, nbda_max, duree_longs, pivots, version, doctrine_z = NULL){
  c(list(K_GRAINE_LONGS = as.integer(k), NBDA_MAX = as.integer(nbda_max),
       DUREE_LONGS = as.integer(range(duree_longs)), PIVOTS_LONGS = as.character(pivots)),
    if(!is.null(doctrine_z)) stats::setNames(list(as.character(doctrine_z)), CLE_DOCTRINE_Z),   # §29 : signature de la doctrine des Z en DP
    list(VERSION_SCRIPT = as.character(version), date = as.character(Sys.Date())))
}

# Retourne list(erreur = message ou NULL, avertissements = character()).
verifier_partiels_meta <- function(existant, courant){
  if(is.null(existant)) return(list(erreur = NULL, avertissements = character(0)))
  meme <- function(ch) identical(as.character(unlist(existant[[ch]])), as.character(unlist(courant[[ch]])))
  detail <- function(ch) sprintf("%s (partiels : %s ; courant : %s)", ch,
                                 paste(unlist(existant[[ch]]), collapse = ","), paste(unlist(courant[[ch]]), collapse = ","))
  v <- verifier_magasin("partiels", existant, courant)
  erreur <- if(v$ok) NULL else v$message
  av <- character(0)
  for(ch in CLES_PARTIELS_AVERTISSEMENT) if(!meme(ch)) av <- c(av, "00_partiels/_meta.yaml : " %+% detail(ch))
  list(erreur = erreur, avertissements = av)
}

# Ligne d'instrumentation d'un partiel SEUL (P2 : plus d'accumulateur) : lignes, sum(n)
# (= séjours éligibles), diag2 distincts, diag2 nouveaux par rapport au set déjà vu.
apports_partiel <- function(etbs, an, statut, df_partiel, diag2_vus){
  d <- unique(df_partiel$diag2)
  data.frame(etbs = etbs, an = as.integer(an), statut = statut,
             nb_lignes_partiel = nrow(df_partiel), sum_n_partiel = sum(df_partiel$n),
             nb_diag2_partiel = length(d), nb_diag2_nouveaux = length(setdiff(d, diag2_vus)),
             stringsAsFactors = FALSE)
}

# --- B5. Tirage : références et méta ---------------------------------------------------
# Pénalisation des effectifs .9 des codes diabète (v7.1.2 l.207-214), appliquée côté tirage.
penaliser_comp_diabete <- function(df, cage_ped, cage_ages, penalite_ages, penalite_autres){
  df |>
    dplyr::mutate(tot = sum(nb,na.rm=TRUE),.by=c(cage,diabete)) |>
    dplyr::mutate(nb = dplyr::case_when(comp=="9"&cage%in%cage_ages~tot*penalite_ages,
                                        comp=="9"&! cage%in%cage_ped~tot*penalite_autres,
                                        TRUE~nb)) |>
    dplyr::select(-tot)
}

# Fichiers manquants dans un dossier (noms de base) ; character(0) si tout est là.
fichiers_manquants <- function(dossier, noms) noms[!file.exists(file.path(dossier, noms))]

# selection/_meta.yaml : la sélection/les chunks ne sont valides que pour ces paramètres.
verifier_meta_tirage <- function(existant, courant, cles){
  if(is.null(existant)) return(NULL)
  diff <- cles[vapply(cles, function(ch) !identical(as.character(unlist(existant[[ch]])), as.character(unlist(courant[[ch]]))), logical(1))]
  if(length(diff) == 0) return(NULL)
  sprintf("selection/_meta.yaml : paramètres différents de la sélection figée (%s). Ouvrez une nouvelle campagne (CAMPAGNE <- \"Cn\") ou videz 40_campagnes/<CAMPAGNE>/ (sélection, chunks, habillé) avant de relancer.",
          paste(diff, collapse = ", "))
}

# --- B6. Livrables de validation ---------------------------------------------------------
libelles_cim <- function(cim){
  stopifnot(all(c("code", "libelle") %in% names(cim)))
  code <- gsub(".", "", as.character(cim$code), fixed = TRUE)
  lib <- as.character(cim$libelle)
  ok <- !duplicated(code)
  stats::setNames(lib[ok], code[ok])
}

# n lignes stratifiées par col_cmd (round-robin sur les CMD, ordre aléatoire sous le seed)
echantillonner_revue <- function(df, n, col_cmd = "cmd"){
  if(nrow(df) == 0) return(df)
  df |>
    dplyr::mutate(.r = stats::runif(dplyr::n())) |>
    dplyr::arrange(.r) |>
    dplyr::mutate(.k = dplyr::row_number(), .by = dplyr::all_of(col_cmd)) |>
    dplyr::arrange(.k, .r) |>
    dplyr::slice_head(n = n) |>
    dplyr::select(-.r, -.k)
}

# Colonnes lisibles : DP et chaque DAS avec libellé CIM, graine marquée [G] (longs)
formater_revue <- function(df, branche, lib){
  if(nrow(df) == 0) return(tibble::tibble())
  das <- split_das(df$diagnostic_associes)
  graine <- if("graine" %in% names(df)) split_das(df$graine) else rep(list(character(0)), nrow(df))
  libelle <- function(code){ l <- unname(lib[code]); ifelse(is.na(l), "?", l) }
  das_lib <- mapply(function(d, g){
    if(length(d) == 0) return("")
    paste0(d, " (", libelle(d), ")", ifelse(d %in% g, " [G]", ""), collapse = " | ")
  }, das, graine)
  col <- function(nom, defaut = NA){
    if(nom %in% names(df)) return(df[[nom]])
    if(length(defaut) == nrow(df)) defaut else rep(defaut, nrow(df))
  }
  tibble::tibble(branche = branche, id_scenario = col("id_scenario", NA_character_), cmd = substr(df$ghm2, 1, 2), ghm2 = df$ghm2,
                 type_unite = col("type_unite", NA_character_), sexe = df$sexe,
                 age = as.character(col("age")), cage = col("cage", NA_character_), duree = col("duree"),
                 mode_entree = col("mode_entree", NA_character_), mode_sortie = col("mode_sortie", NA_character_),
                 dp = df$diag2, dp_libelle = libelle(df$diag2),
                 nb_das = lengths(das), das_libelles = unname(das_lib),
                 diabete_scenario = col("diabete_scenario", NA_character_), hta = col("hta", col("hta_scenario", NA_character_)))
}

# Top n DAS par CMD (fréquence dans les DAS de sortie)
top_das_par_cmd <- function(df, n_top = 30){
  if(nrow(df) == 0) return(tibble::tibble(cmd = character(0), das = character(0), n = integer(0), rang = integer(0)))
  das <- split_das(df$diagnostic_associes)
  tibble::tibble(cmd = rep(substr(df$ghm2, 1, 2), lengths(das)), das = unlist(das)) |>
    dplyr::count(cmd, das, name = "n") |>
    dplyr::arrange(cmd, dplyr::desc(n), das) |>
    dplyr::mutate(rang = dplyr::row_number(), .by = cmd) |>
    dplyr::filter(rang <= n_top)
}

## ---- C. Conversion E669 -> E660 (doctrine : E669x = erreur de codage) ----
# Périmètre STRICT : ^E669 uniquement (E661, E662, E668 intacts). Conversion entièrement
# post-collect ; les partiels restent en codes bruts (la conversion n'est pas une clé de
# verifier_partiels_meta : elle s'applique à la ré-agrégation).
# Règles : (a) E669 à suffixe -> E660 + suffixe conservé (déterministe) ;
#          (b) E669 NU -> effectifs répartis selon la distribution observée des E660x, en cascade
#              strate (cage, sexe) -> toutes strates -> "E660" + defaut, plus forts restes
#              (sum(n) conservé exactement, aucun aléa).

# cibles (doctrine kit §3, journal §27.4) : NULL = comportement historique (toute image E660x est acceptée) ; sinon vecteur des
# E660x CODABLES au kit courant — un E669 suffixé dont l'image n'est pas une cible codable (ex. E6690 -> E6600, supprimé en 2025)
# est ramené au E669 NU, donc réparti ensuite sur les cibles codables (repartir_e669_nu) : jamais une cible hors kit.
convertir_e669 <- function(codes, cibles = NULL){
  codes <- as.character(codes)
  suff <- !is.na(codes) & grepl("^E669.", codes)
  image <- paste0("E660", substring(codes[suff], 5))
  if(!is.null(cibles)) image[!image %in% cibles] <- "E669"
  codes[suff] <- image
  codes
}

est_e669_nu <- function(codes) !is.na(codes) & codes == "E669"

# Répartition d'un effectif n selon des parts (normalisées), arrondi aux plus forts restes :
# sum(résultat) == n exactement. Égalité de reste -> ordre des parts.
repartir_proportionnel <- function(n, parts){
  if(length(parts) == 0) return(numeric(0))
  parts <- parts / sum(parts)
  brut <- n * parts
  base <- floor(brut)
  reste <- round(n - sum(base))
  if(reste > 0){
    ordre <- order(-(brut - base), seq_along(parts))
    base[ordre[seq_len(reste)]] <- base[ordre[seq_len(reste)]] + 1
  }
  base
}

# Distribution de référence des E660x : lignes par strate (cage, sexe, code, n, part) puis
# lignes globales (cage = sexe = NA). Calculée AVANT toute conversion de df_ref.
distribution_e660 <- function(df_ref, col_code = "das", col_n = "nb_das"){
  vide <- tibble::tibble(cage = character(0), sexe = character(0), code = character(0), n = numeric(0), part = numeric(0))
  if(!all(c(col_code, col_n) %in% names(df_ref))) return(vide)
  d <- df_ref[!is.na(df_ref[[col_code]]) & grepl("^E660", df_ref[[col_code]]), , drop = FALSE]
  if(nrow(d) == 0) return(vide)
  d <- tibble::tibble(cage = if("cage" %in% names(d)) as.character(d$cage) else NA_character_,
                      sexe = if("sexe" %in% names(d)) as.character(d$sexe) else NA_character_,
                      code = as.character(d[[col_code]]), n = as.numeric(d[[col_n]]))
  globale <- d |> dplyr::summarise(n = sum(n), .by = code) |> dplyr::mutate(cage = NA_character_, sexe = NA_character_, part = n / sum(n))
  strate <- d[!is.na(d$cage) & !is.na(d$sexe), ]
  if(nrow(strate) > 0){
    strate <- strate |> dplyr::summarise(n = sum(n), .by = c(cage, sexe, code)) |> dplyr::mutate(part = n / sum(n), .by = c(cage, sexe))
  } else strate <- vide
  dplyr::bind_rows(strate, globale) |> dplyr::select(cage, sexe, code, n, part) |> dplyr::arrange(!is.na(cage), cage, sexe, code)
}

# Classes cibles d'un E669 nu, cascade strate -> globale -> défaut. Retourne tibble(code, part).
# cibles (doctrine kit §3) : NULL = historique ; sinon la distribution observée est RESTREINTE aux cibles codables à chaque étage
# de la cascade (les parts sont renormalisées par repartir_proportionnel : plus forts restes inchangés) ; ultime repli :
# "E660" + defaut s'il est codable, sinon la DERNIÈRE cible codable en ordre de code (kit 2025 : E6609, « IMC non précisé » —
# question au journal §27) ; aucune cible codable au kit -> le E669 nu reste tel quel (le filtre des références l'écartera, compté).
classes_e660 <- function(dist, cage_ = NA, sexe_ = NA, defaut = "0", cibles = NULL){
  if(!is.null(cibles)) dist <- dist[dist$code %in% cibles, , drop = FALSE]
  if(nrow(dist) > 0 && !is.na(cage_) && !is.na(sexe_)){
    s <- dist[!is.na(dist$cage) & dist$cage == cage_ & dist$sexe == sexe_, , drop = FALSE]
    if(nrow(s) > 0) return(s[order(s$code), c("code", "part")])
  }
  g <- dist[is.na(dist$cage), , drop = FALSE]
  if(nrow(g) > 0) return(g[order(g$code), c("code", "part")])
  if(is.null(cibles)) return(tibble::tibble(code = paste0("E660", defaut), part = 1))
  cibles <- sort(unique(as.character(cibles)), method = "radix")
  if(length(cibles) == 0) return(tibble::tibble(code = "E669", part = 1))
  # Repli quand AUCUNE classe observée n'est codable (Q99 actée, §27.15) : E660<défaut> s'il est codable ; sinon E6609 — non pas
  # « la dernière du kit » mais « obésité due à un excès calorique, SANS PRÉCISION » de la classe d'IMC : le repli honnête, qui
  # n'invente pas une classe d'IMC que rien n'a observée ; à défaut seulement (kit sans E6609), la dernière cible.
  tibble::tibble(code = if(paste0("E660", defaut) %in% cibles) paste0("E660", defaut) else if("E6609" %in% cibles) "E6609" else cibles[length(cibles)], part = 1)
}

# Éclate les lignes dont col_code == "E669" (nu) en autant de lignes que de classes E660x
# (cascade sur cage/sexe si présentes), effectifs col_n répartis aux plus forts restes.
# cols_strate : colonnes conservées telles quelles. Même schéma en sortie.
repartir_e669_nu <- function(df, col_code, cols_strate, col_n, dist, defaut = "0", cibles = NULL){
  nu <- est_e669_nu(df[[col_code]])
  if(!any(nu)) return(df)
  garde <- df[!nu, , drop = FALSE]
  lignes <- df[nu, , drop = FALSE]
  a_cage <- "cage" %in% names(df); a_sexe <- "sexe" %in% names(df)
  out <- vector("list", nrow(lignes))
  for(i in seq_len(nrow(lignes))){
    cl <- classes_e660(dist, if(a_cage) as.character(lignes$cage[i]) else NA, if(a_sexe) as.character(lignes$sexe[i]) else NA, defaut, cibles)
    alloc <- repartir_proportionnel(lignes[[col_n]][i], cl$part)
    k <- which(alloc > 0)
    if(length(k) == 0) next
    l <- lignes[rep(i, length(k)), , drop = FALSE]
    l[[col_code]] <- cl$code[k]
    l[[col_n]] <- alloc[k]
    out[[i]] <- l
  }
  dplyr::bind_rows(garde, dplyr::bind_rows(out))
}

reagreger <- function(df, cols, col_n){
  res <- df |> dplyr::summarise(.n_tmp = sum(.data[[col_n]]), .by = dplyr::all_of(cols))
  names(res)[names(res) == ".n_tmp"] <- col_n
  res[, intersect(names(df), names(res)), drop = FALSE]
}

# Table de comptes : conversion suffixée, répartition du nu, ré-agrégation sum(col_n) par
# (cols_strate, col_code). Schéma de sortie = cols_strate + col_code + col_n (ordre d'origine).
convertir_e669_comptes <- function(df, col_code, cols_strate, col_n, dist, defaut = "0", cibles = NULL){
  df[[col_code]] <- convertir_e669(df[[col_code]], cibles)
  df <- repartir_e669_nu(df, col_code, cols_strate, col_n, dist, defaut, cibles)
  reagreger(df, c(cols_strate, col_code), col_n)
}

# Combinaisons de codes séparés par un espace (graines) : conversion de chaque code, E669 nu
# réparti par la cascade (ligne éclatée en autant de lignes que de classes), codes re-triés
# (ordre C, comme dplyr::arrange(das) dans prep_scenarios2) et dédoublonnés, ré-agrégation.
convertir_e669_combo <- function(df, col_combo, cols_strate, col_n, dist, defaut = "0"){
  combos <- lapply(split_das(df[[col_combo]]), convertir_e669)
  norm <- function(v) paste(sort(unique(v), method = "radix"), collapse = " ")
  df[[col_combo]] <- vapply(combos, norm, character(1), USE.NAMES = FALSE)
  a_nu <- vapply(combos, function(v) "E669" %in% v, logical(1))
  if(!any(a_nu)) return(reagreger(df, c(cols_strate, col_combo), col_n))
  garde <- df[!a_nu, , drop = FALSE]
  lignes <- df[a_nu, , drop = FALSE]; combos_nu <- combos[a_nu]
  a_cage <- "cage" %in% names(df); a_sexe <- "sexe" %in% names(df)
  out <- vector("list", nrow(lignes))
  for(i in seq_len(nrow(lignes))){
    cl <- classes_e660(dist, if(a_cage) as.character(lignes$cage[i]) else NA, if(a_sexe) as.character(lignes$sexe[i]) else NA, defaut)
    alloc <- repartir_proportionnel(lignes[[col_n]][i], cl$part)
    k <- which(alloc > 0)
    if(length(k) == 0) next
    l <- lignes[rep(i, length(k)), , drop = FALSE]
    l[[col_combo]] <- vapply(cl$code[k], function(cd) norm(replace(combos_nu[[i]], combos_nu[[i]] == "E669", cd)), character(1), USE.NAMES = FALSE)
    l[[col_n]] <- alloc[k]
    out[[i]] <- l
  }
  reagreger(dplyr::bind_rows(garde, dplyr::bind_rows(out)), c(cols_strate, col_combo), col_n)
}

# Tables sans effectif (v_admin) : conversion suffixée ; E669 nu remplacé par CHAQUE classe de
# la cascade (une ligne par classe) ; dédoublonnage.
convertir_e669_distinct <- function(df, col_code, dist, defaut = "0"){
  df[[col_code]] <- convertir_e669(df[[col_code]])
  nu <- est_e669_nu(df[[col_code]])
  if(any(nu)){
    garde <- df[!nu, , drop = FALSE]; lignes <- df[nu, , drop = FALSE]
    a_cage <- "cage" %in% names(df); a_sexe <- "sexe" %in% names(df)
    out <- vector("list", nrow(lignes))
    for(i in seq_len(nrow(lignes))){
      cl <- classes_e660(dist, if(a_cage) as.character(lignes$cage[i]) else NA, if(a_sexe) as.character(lignes$sexe[i]) else NA, defaut)
      l <- lignes[rep(i, nrow(cl)), , drop = FALSE]; l[[col_code]] <- cl$code
      out[[i]] <- l
    }
    df <- dplyr::bind_rows(garde, dplyr::bind_rows(out))
  }
  dplyr::distinct(df)
}

# Comptage des ^E669 résiduels dans des colonnes de codes (scalaires ou combinaisons)
compter_e669 <- function(df, cols){
  cols <- intersect(cols, names(df))
  if(length(cols) == 0 || nrow(df) == 0) return(0L)
  sum(vapply(cols, function(cc) sum(grepl("^E669", unlist(split_das(df[[cc]])))), integer(1), USE.NAMES = FALSE))
}

# Effectifs E660x par classe dans des colonnes de codes
effectifs_e660 <- function(df, cols){
  cols <- intersect(cols, names(df))
  if(length(cols) == 0 || nrow(df) == 0) return(tibble::tibble(code = character(0), n = integer(0)))
  v <- unname(unlist(lapply(cols, function(cc) unlist(split_das(df[[cc]])))))
  v <- v[grepl("^E660", v)]
  if(length(v) == 0) return(tibble::tibble(code = character(0), n = integer(0)))
  tibble::tibble(code = v) |> dplyr::count(code, name = "n") |> dplyr::arrange(code)
}

# Mesure d'impact de la conversion sur le catalogue agrégé (avant / après, avant seuil).
# Profils « entrés » : clés pivot > seuil après conversion sans clé > seuil avant (clés
# avant comparées après conversion suffixée de diag2) ; « sortis » : l'inverse.
impact_conversion_catalogue <- function(avant, apres, pivots_seuil, seuil, col_n = "n"){
  # clés pivot > seuil, sommées sur les codes TELS QUELS ; les clés retenues sont ensuite
  # exprimées avec diag2 converti (suffixe) pour être comparables avant / après
  seuil_cles <- function(d){
    s <- d |> dplyr::summarise(nb = sum(.data[[col_n]]), .by = dplyr::all_of(pivots_seuil)) |> dplyr::filter(nb > seuil)
    do.call(paste, c(lapply(pivots_seuil, function(p) if(p == "diag2") convertir_e669(s[[p]]) else as.character(s[[p]])), sep = "\r"))
  }
  k_avant <- unique(seuil_cles(avant)); k_apres <- unique(seuil_cles(apres))
  diag2_e669 <- grepl("^E669", avant$diag2)
  das_e669 <- vapply(split_das(avant$diagnostic_associes), function(v) sum(grepl("^E669", v)), integer(1))
  list(n_total_avant = sum(avant[[col_n]]), n_total_apres = sum(apres[[col_n]]),
       lignes_avant = nrow(avant), lignes_apres = nrow(apres), lignes_fusionnees = nrow(avant) - nrow(apres),
       e669_diag2_suffixe = sum(avant[[col_n]][diag2_e669 & !avant$diag2 %in% "E669"]),
       e669_diag2_nu = sum(avant[[col_n]][avant$diag2 %in% "E669"]),
       e669_graine_suffixe = sum(avant[[col_n]] * vapply(split_das(avant$diagnostic_associes), function(v) sum(grepl("^E669.", v)), integer(1))),
       e669_graine_nu = sum(avant[[col_n]] * vapply(split_das(avant$diagnostic_associes), function(v) sum(v == "E669"), integer(1))),
       profils_seuil_avant = length(k_avant), profils_seuil_apres = length(k_apres),
       profils_entres = length(setdiff(k_apres, k_avant)), profils_sortis = length(setdiff(k_avant, k_apres)))
}

# Conversions changeant le niveau CMA : niveau par code observé dans une table (code, niveau)
# brute ; compte les effectifs E669x dont le niveau diffère de celui de la cible E660x
# (cible non observée -> "inconnu"). Mesure, ne bloque pas.
impact_niveau_cma <- function(df_raw, col_code = "das", col_niveau = "niveau", col_n = "nb_das"){
  vide <- list(effectif_e669 = 0, niveau_change = 0, cible_inconnue = 0)
  if(!all(c(col_code, col_niveau, col_n) %in% names(df_raw))) return(vide)
  niv <- df_raw |> dplyr::distinct(.data[[col_code]], .data[[col_niveau]]) |> dplyr::distinct(.data[[col_code]], .keep_all = TRUE)
  niv <- stats::setNames(as.character(niv[[col_niveau]]), as.character(niv[[col_code]]))
  e <- df_raw[grepl("^E669.", df_raw[[col_code]]), , drop = FALSE]
  if(nrow(e) == 0) return(vide)
  cible <- convertir_e669(e[[col_code]])
  niv_cible <- unname(niv[cible])
  list(effectif_e669 = sum(e[[col_n]]),
       niveau_change = sum(e[[col_n]][!is.na(niv_cible) & niv_cible != as.character(e[[col_niveau]])]),
       cible_inconnue = sum(e[[col_n]][is.na(niv_cible)]))
}

## ---- D. Mémoire 15 GiB : collapse vectorisé, agrégation des partiels, recouvrement, mesure ----

# Collapse séjour -> graine (diagnostic_associes) sur la table top-k collectée (colonnes ident,
# pivots, das ; au plus k lignes par ident). k == 2 : chemin vectorisé (arrange + match, aucun
# summarise par groupe) ; sinon repli générique summarise + paste0 (non utilisé en production,
# K_GRAINE_LONGS = 2). Reproduit exactement l'ancien enchaînement group_by(ident, pivots) |>
# arrange(das) |> summarise(paste0(das, collapse = " ")) : ordre C des codes, NA -> "NA".
# Le collapse est PAR SÉJOUR : un ident a une seule cage, donc le morcelage par cage ne coupe
# jamais un séjour (invariant vérifié en test).
collapse_graine <- function(df, pivots, k){
  cols_out <- c(pivots, "diagnostic_associes", "n")
  if(nrow(df) == 0){
    out <- df[0, pivots, drop = FALSE]; out$diagnostic_associes <- character(0); out$n <- integer(0)
    return(tibble::as_tibble(out))
  }
  if(k == 2){
    df <- df |> dplyr::arrange(ident, das)
    premier <- !duplicated(df$ident)
    p <- df[premier, , drop = FALSE]
    second <- df[!premier, c("ident", "das"), drop = FALSE]
    das2 <- second$das[match(p$ident, second$ident)]
    p$diagnostic_associes <- ifelse(is.na(das2), paste(p$das), paste(p$das, das2))
    p |> dplyr::summarise(n = dplyr::n(), .by = dplyr::all_of(c(pivots, "diagnostic_associes")))
  } else {
    df |>
      dplyr::group_by_at(c("ident", pivots)) |>
      dplyr::arrange(das) |>
      dplyr::summarise(diagnostic_associes = paste0(das, collapse = " "), .groups = "drop") |>
      dplyr::ungroup() |>
      dplyr::summarise(n = dplyr::n(), .by = dplyr::all_of(c(pivots, "diagnostic_associes")))
  }
}

# Agrégation de partiels parquet (même schéma) : sum(col_n) par cols, avec semi-jointure
# optionnelle sur filtre_cles (data.frame de clés). Deux chemins : (a) arrow::open_dataset
# (production, mémoire bornée par le moteur arrow) ; (b) pur R incrémental, un partiel à la
# fois, fusion successive (référence sémantique ; utilisé quand arrow est le mock des tests).
arrow_dataset_disponible <- function() requireNamespace("arrow", quietly = TRUE) && "open_dataset" %in% getNamespaceExports("arrow")

agreger_partiels_incremental <- function(fichiers, cols, col_n, filtre_cles = NULL, lire = arrow::read_parquet){
  acc <- NULL
  for(f in fichiers){
    d <- tibble::as_tibble(lire(f))
    if(!is.null(filtre_cles)) d <- dplyr::semi_join(d, filtre_cles, by = names(filtre_cles))
    d <- reagreger(d[, c(cols, col_n), drop = FALSE], cols, col_n)
    acc <- if(is.null(acc)) d else reagreger(dplyr::bind_rows(acc, d), cols, col_n)
    rm(d)
  }
  if(is.null(acc)){
    acc <- tibble::as_tibble(lire(fichiers[1]))[0, c(cols, col_n), drop = FALSE]
  }
  acc
}

agreger_partiels_arrow <- function(fichiers, cols, col_n, filtre_cles = NULL){
  ds <- arrow::open_dataset(fichiers)
  if(!is.null(filtre_cles)) ds <- dplyr::semi_join(ds, filtre_cles, by = names(filtre_cles))
  # symboles explicites : le pronom .data[[ ]] et across(all_of()) ne sont pas traduits par arrow
  res <- ds |> dplyr::group_by(!!!dplyr::syms(cols)) |>
    dplyr::summarise(.n_tmp = sum(!!dplyr::sym(col_n), na.rm = TRUE), .groups = "drop") |>
    dplyr::collect() |> tibble::as_tibble()
  res$.n_tmp <- as.integer(res$.n_tmp)
  names(res)[names(res) == ".n_tmp"] <- col_n
  res
}

agreger_partiels <- function(fichiers, cols, col_n, filtre_cles = NULL, chemin = c("auto", "arrow", "incremental")){
  chemin <- match.arg(chemin)
  if(length(fichiers) == 0) stop("agreger_partiels : aucun fichier")
  if(chemin == "auto") chemin <- if(arrow_dataset_disponible()) "arrow" else "incremental"
  if(chemin == "arrow"){
    res <- tryCatch(agreger_partiels_arrow(fichiers, cols, col_n, filtre_cles),
                    error = function(e){ warning("agreger_partiels : chemin arrow en échec (" %+% conditionMessage(e) %+% "), repli incrémental", call. = FALSE); NULL })
    if(!is.null(res)) return(res |> dplyr::arrange(dplyr::across(dplyr::all_of(cols))))
  }
  agreger_partiels_incremental(fichiers, cols, col_n, filtre_cles) |> dplyr::arrange(dplyr::across(dplyr::all_of(cols)))
}

# Clés pivot BRUTES contribuant à une clé pivot retenue (après conversion E669 de diag2) :
# diag2 hors E669 -> identité ; E669 suffixé -> sa cible ; E669 nu -> retenu si AU MOINS une
# de ses cibles de redistribution (cascade sur cage/sexe) est retenue.
cles_brutes_retenues <- function(pivots_bruts, cles_retenues, cols, dist, defaut = "0"){
  if(nrow(pivots_bruts) == 0) return(pivots_bruts[0, cols, drop = FALSE])
  cle <- function(d) do.call(paste, c(lapply(cols, function(p) as.character(d[[p]])), sep = "\r"))
  ret <- unique(cle(cles_retenues[, cols, drop = FALSE]))
  b <- pivots_bruts[, cols, drop = FALSE]
  b_conv <- b; b_conv$diag2 <- convertir_e669(b$diag2)
  garde <- cle(b_conv) %in% ret
  nu <- which(est_e669_nu(b$diag2))
  a_cage <- "cage" %in% cols; a_sexe <- "sexe" %in% cols
  for(i in nu){
    cl <- classes_e660(dist, if(a_cage) as.character(b$cage[i]) else NA, if(a_sexe) as.character(b$sexe[i]) else NA, defaut)
    cibles <- b[rep(i, nrow(cl)), , drop = FALSE]; cibles$diag2 <- cl$code
    garde[i] <- any(cle(cibles) %in% ret)
  }
  dplyr::distinct(b[garde, , drop = FALSE])
}

# Effectifs E669 (suffixé / nu) portés par les graines d'une table de combinaisons
effectif_e669_combos <- function(df, col_combo, col_n){
  if(nrow(df) == 0) return(list(suffixe = 0, nu = 0))
  das <- split_das(df[[col_combo]])
  list(suffixe = sum(df[[col_n]] * vapply(das, function(v) sum(grepl("^E669.", v)), integer(1))),
       nu = sum(df[[col_n]] * vapply(das, function(v) sum(v == "E669"), integer(1))))
}

# Impact de la conversion au niveau des tables PIVOT (petites) : profils > seuil avant / après,
# entrés / sortis (clés avant exprimées avec diag2 converti par suffixe), effectifs E669 diag2.
impact_conversion_pivots <- function(pivots_bruts, pivots_convertis, cols, seuil, col_n = "n"){
  seuil_cles <- function(d){
    s <- reagreger(d[, c(cols, col_n), drop = FALSE], cols, col_n); s <- s[s[[col_n]] > seuil, , drop = FALSE]
    unique(do.call(paste, c(lapply(cols, function(p) if(p == "diag2") convertir_e669(s[[p]]) else as.character(s[[p]])), sep = "\r")))
  }
  k_avant <- seuil_cles(pivots_bruts); k_apres <- seuil_cles(pivots_convertis)
  list(n_total_avant = sum(pivots_bruts[[col_n]]), n_total_apres = sum(pivots_convertis[[col_n]]),
       e669_diag2_suffixe = sum(pivots_bruts[[col_n]][grepl("^E669.", pivots_bruts$diag2)]),
       e669_diag2_nu = sum(pivots_bruts[[col_n]][est_e669_nu(pivots_bruts$diag2)]),
       profils_seuil_avant = length(k_avant), profils_seuil_apres = length(k_apres),
       profils_entres = length(setdiff(k_apres, k_avant)), profils_sortis = length(setdiff(k_avant, k_apres)))
}

# Recouvrement entre deux partiels A (référence) et B (candidat) : combinaisons (pivots ×
# diagnostic_associes), pivots seuls, diag2 nouveaux. Parts en proportion de B.
recouvrement_partiels <- function(A, B, pivots, col_combo = "diagnostic_associes", col_n = "n"){
  cle <- function(d, cols) do.call(paste, c(lapply(cols, function(p) as.character(d[[p]])), sep = "\r"))
  cA <- cle(A, c(pivots, col_combo)); cB <- cle(B, c(pivots, col_combo))
  communes <- cB %in% cA
  pA <- reagreger(A[, c(pivots, col_n)], pivots, col_n); pB <- reagreger(B[, c(pivots, col_n)], pivots, col_n)
  piv_communs <- cle(pB, pivots) %in% cle(pA, pivots)
  data.frame(nb_A = nrow(A), nb_B = nrow(B), nb_communes = sum(communes),
             part_combos_B_vues = if(nrow(B)) sum(communes) / nrow(B) else NA,
             part_sejours_B_vus = if(sum(B[[col_n]])) sum(B[[col_n]][communes]) / sum(B[[col_n]]) else NA,
             nb_pivots_A = nrow(pA), nb_pivots_B = nrow(pB), nb_pivots_communs = sum(piv_communs),
             part_pivots_B_vus = if(nrow(pB)) sum(piv_communs) / nrow(pB) else NA,
             part_sejours_pivots_B_vus = if(sum(pB[[col_n]])) sum(pB[[col_n]][piv_communs]) / sum(pB[[col_n]]) else NA,
             nb_diag2_B_nouveaux = length(setdiff(unique(B$diag2), unique(A$diag2))),
             sejours_B_uniques_nouveaux = sum(B[[col_n]][!communes]))
}

# Instrumentation mémoire : une ligne par mesure (étiquette, horodatage, taille de l'objet,
# mémoire utilisée et pic gc() depuis la mesure précédente, en Go) ; avertissement visible
# si le pic dépasse seuil_alerte_go. Retourne le journal augmenté (data.frame).
mesurer_memoire <- function(etiquette, objet = NULL, journal = NULL, seuil_alerte_go = 10, verbose = TRUE){
  g <- gc(reset = TRUE)   # colonnes : used, (Mb), gc trigger, (Mb), [limit (Mb),] max used, (Mb) -> dernière colonne = pic en Mb
  taille_mo <- if(is.null(objet)) NA_real_ else as.numeric(utils::object.size(objet)) / 1024^2
  utilise_go <- sum(g[, 2]) / 1024
  pic_go <- sum(g[, ncol(g)]) / 1024
  ligne <- data.frame(etiquette = etiquette, horodatage = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                      taille_objet_mo = round(taille_mo, 1), memoire_utilisee_go = round(utilise_go, 3),
                      pic_go = round(pic_go, 3), alerte = pic_go > seuil_alerte_go, stringsAsFactors = FALSE)
  if(verbose) cat(sprintf("  [mémoire] %-40s objet = %8s Mo ; utilisé = %6.2f Go ; pic = %6.2f Go%s\n", etiquette,
                          if(is.na(taille_mo)) "-" else format(round(taille_mo, 1)), utilise_go, pic_go,
                          if(pic_go > seuil_alerte_go) "  <<< AVERTISSEMENT : pic > SEUIL_ALERTE_GO" else ""))
  if(pic_go > seuil_alerte_go) warning(sprintf("Pic mémoire %.2f Go > SEUIL_ALERTE_GO (%s) à l'étape « %s »", pic_go, seuil_alerte_go, etiquette), call. = FALSE)
  rbind(journal, ligne)
}

## ---- E. Aval production : typologie, catalogue partitionné, sélection quota_dp_fixe, index, mémoire ----

# --- E1. Typologie DPEC / TPEC ------------------------------------------------------------
charger_typologie <- function(chemin){
  t <- yaml::read_yaml(chemin)
  stopifnot(!is.null(t$version))
  for(k in c("RACINES_GREFFES_CART", "RACINES_TRANSPLANT", "RACINES_IMG_FC", "GHM_ACC_NORMAL", "RACINES_ACC_PATHO",
             "GHM_BB_NORMAL", "RACINES_BB_MED", "RACINES_BB_CHIR", "RACINES_AUTRE_NEONAT")) t[[k]] <- as.character(unlist(t[[k]]))
  t$DPEC_TO_TPEC <- unlist(t$DPEC_TO_TPEC)
  t
}

# Traduction fidèle du STREAM (with_typologie, polars) en case_when ; ORDRE = précédence : séjours
# complexes (CMD 27 CAR-T / transplantations, CMD 22 brûlés) ; obstétrique (IVG 14Z08Z, IMG/FC,
# accouchement normal, ACC_PATHO & sévérité hors A/T) ; néonat (BB_NORMAL, BB_MED, BB_CHIR,
# AUTRE_NEONAT) ; séances CMD 28 (polysomno Z04801, chimio Z511 & adulte, simples — code Z lu dans mdp quand il porte un code, dans
# diag2 sinon : Q145 actée, §30) ; médecine M/Z
# (HDJ si HP, puis duree >= 3 / < 3) ; chirurgie C / interventionnel K (même borne) ; sinon "Autre".
# racine = substr(ghm2, 1, 5) (identique à la colonne racine de prep_data). col_age : numérique
# (agean >= 18) ou classe "ge_18"/"lt_18" (pivot age des longs). Catalogue longs : duree_defaut = 3
# (périmètre 3-100 par construction ; classes < 3 nuits / HDJ / séances inaccessibles, attendu) ;
# les courts seront typés avec leur vraie durée.
typologie_sejour <- function(df, typo, col_age = "age", col_duree = "duree", col_mode = "mode_hospit", duree_defaut = NA){
  ghm2 <- as.character(df$ghm2)
  cmd <- substr(ghm2, 1, 2); type_ghm <- substr(ghm2, 3, 3); racine <- substr(ghm2, 1, 5); sev <- substr(ghm2, nchar(ghm2), nchar(ghm2))
  age <- df[[col_age]]
  adulte <- if(is.numeric(age)) !is.na(age) & age >= 18 else !is.na(age) & as.character(age) == "ge_18"
  duree <- if(col_duree %in% names(df)) as.numeric(df[[col_duree]]) else rep(as.numeric(duree_defaut), nrow(df))
  hdj <- if(col_mode %in% names(df)) as.character(df[[col_mode]]) == "HP" else rep(FALSE, nrow(df))
  dp <- as.character(df$diag2)
  # Q145 ACTÉE (arbitrage du 2026-12-25, journal §30) : les règles qui VISENT UN CODE Z (séance polysomno Z04801, séance de chimiothérapie
  # Z511) lisent le mdp quand il PORTE UN CODE (nouvelle génération : le Z d'un séjour à DP en Z est dans mdp — posé à la sélection pour un
  # Z autonome : mdp_pose —, et diag2 porte la maladie ou est vide), et diag2 sinon (mdp absent, vide ou 'DP' : ancienne génération, où le Z
  # d'un séjour sans DR était dans diag2). Les autres règles ne lisent pas le DP : inchangées.
  code_z <- dp
  for(cc in intersect(c("mdp_pose", "mdp"), names(df))){ m <- as.character(df[[cc]]); porte <- !is.na(m) & nzchar(m) & m != MDP_SANS_CODE; code_z[porte] <- m[porte] }
  dpec <- dplyr::case_when(
    # --- Séjours complexes (CMD 27, 22)
    racine %in% typo$RACINES_GREFFES_CART ~ "Greffes de moelle, CAR-T Cells",
    racine %in% typo$RACINES_TRANSPLANT ~ "Transplantations",
    cmd == "22" ~ "Brûlés",   # critère à confirmer (CMD 22), comme dans STREAM
    # --- Obstétrique
    ghm2 == "14Z08Z" ~ "IVG",
    racine %in% typo$RACINES_IMG_FC ~ "IMG & fausses couches",
    ghm2 %in% typo$GHM_ACC_NORMAL ~ "Accouchement normal mère",
    racine %in% typo$RACINES_ACC_PATHO & !sev %in% c("A", "T") ~ "Accouchement pathologique mère",
    # --- Néonatalogie
    ghm2 %in% typo$GHM_BB_NORMAL ~ "Bébé normal",
    racine %in% typo$RACINES_BB_MED ~ "Bébé néonat med",
    racine %in% typo$RACINES_BB_CHIR ~ "Bébé néonat chir",
    racine %in% typo$RACINES_AUTRE_NEONAT ~ "Autre néonat",
    # --- Médecine : séances (les spécifiques avant le tout-venant CMD 28)
    cmd == "28" & code_z %in% "Z04801" ~ "Séance polysomno",
    cmd == "28" & code_z %in% "Z511" & adulte ~ "Séance chimiothérapie simple adulte",
    cmd == "28" ~ "Séances simples",
    # --- Médecine hors séances (HDJ d'abord, puis durée ; 3 nuits et plus => « > 3 nuits »)
    hdj & type_ghm %in% c("M", "Z") ~ "HDJ médecine adultes",
    !is.na(duree) & duree >= 3 & type_ghm %in% c("M", "Z") ~ "Médecine adultes > 3 nuits",
    !is.na(duree) & duree < 3 & type_ghm %in% c("M", "Z") ~ "Médecine adultes < 3 nuits",
    # --- Chirurgie et interventionnel (même borne à 3)
    !is.na(duree) & duree < 3 & type_ghm == "K" ~ "Interventionnel adultes < 3 nuits",
    !is.na(duree) & duree < 3 & type_ghm == "C" ~ "Chirurgie adultes < 3 nuits",
    !is.na(duree) & duree >= 3 & type_ghm == "K" ~ "Interventionnel adultes > 3 nuits",
    !is.na(duree) & duree >= 3 & type_ghm == "C" ~ "Chirurgie adultes > 3 nuits",
    TRUE ~ "Autre")
  tpec <- unname(typo$DPEC_TO_TPEC[dpec]); tpec[is.na(tpec)] <- "Autre"
  df$DPEC <- dpec; df$TPEC <- tpec
  df
}

# --- E2. Catalogue partitionné par lettre ---------------------------------------------------
# Disposition : <dir>/part_<L>.parquet (colonne `lettre` = substr(diag2, 1, 1) dans chaque part),
# méta <dir>/_meta.yaml (ignoré par arrow::open_dataset : préfixe "_").
# §29 (diag2 nullable) : un profil SANS diag2 (« Z autonome », séjour sans pathologie principale) va dans la part LETTRE_SANS_DIAG
# (« 0 » : un chiffre, jamais l'initiale d'un code CIM-10, trié avant les lettres sous toute locale).
LETTRE_SANS_DIAG <- "0"
lettre_de <- function(diag2){ l <- substr(as.character(diag2), 1, 1); l[is.na(l) | !nzchar(l)] <- LETTRE_SANS_DIAG; l }
nom_part_lettre <- function(lettre) sprintf("part_%s.parquet", lettre)

# Lecteur UNIQUE du catalogue : dataset arrow filtré (lettres, colonnes) ; mock arrow (sans
# open_dataset) : rbind des parts demandées ; monofichier : lecture dépréciée avec message.
lire_catalogue <- function(dir_dataset, monofichier = NULL, lettres = NULL, colonnes = NULL){
  if(dir.exists(dir_dataset) && length(list.files(dir_dataset, pattern = "^part_.*\\.parquet$")) > 0){
    parts <- list.files(dir_dataset, pattern = "^part_.*\\.parquet$", full.names = TRUE)
    if(!is.null(lettres)) parts <- parts[sub("^part_(.*)\\.parquet$", "\\1", basename(parts)) %in% lettres]
    if(length(parts) == 0) return(NULL)
    if(arrow_dataset_disponible()){
      ds <- arrow::open_dataset(parts)
      if(!is.null(colonnes)) ds <- dplyr::select(ds, dplyr::all_of(unique(c(colonnes))))
      return(tibble::as_tibble(dplyr::collect(ds)))
    }
    out <- purrr::map(parts, function(p){ d <- tibble::as_tibble(arrow::read_parquet(p)); if(!is.null(colonnes)) d[, unique(colonnes), drop = FALSE] else d }) |> purrr::list_rbind()
    return(out)
  }
  if(!is.null(monofichier) && file.exists(monofichier)){
    message("lire_catalogue : lecture du MONOFICHIER ", basename(monofichier), " (déprécié : lancez etape_repartitionner_catalogue() pour un catalogue partitionné par lettre).")
    d <- tibble::as_tibble(arrow::read_parquet(monofichier))
    let <- if("lettre" %in% names(d)) as.character(d$lettre) else lettre_de(d$diag2)
    if(!is.null(lettres)) d <- d[let %in% lettres, , drop = FALSE]
    if(!is.null(colonnes) && "lettre" %in% colonnes && !"lettre" %in% names(d)) d$lettre <- lettre_de(d$diag2)
    if(!is.null(colonnes)) d <- d[, unique(colonnes), drop = FALSE]
    return(d)   # schéma du monofichier inchangé (pas de colonne lettre ajoutée d'office)
  }
  stop(message_catalogue_absent("lire_catalogue", dirname(dir_dataset)), call. = FALSE)
}
lettres_catalogue <- function(dir_dataset, monofichier = NULL){
  if(dir.exists(dir_dataset)){
    p <- list.files(dir_dataset, pattern = "^part_.*\\.parquet$")
    if(length(p) > 0) return(sort(sub("^part_(.*)\\.parquet$", "\\1", p)))
  }
  if(!is.null(monofichier) && file.exists(monofichier)) return(sort(unique(lettre_de(lire_catalogue(dir_dataset, monofichier, colonnes = "diag2")$diag2))))
  character(0)
}

# --- E3. Sélection quota_dp_fixe ----------------------------------------------------------
# Partition des cages : exhaustive et exclusive, sinon stop
verifier_populations <- function(populations, cages){
  toutes <- unlist(populations)
  dup <- unique(toutes[duplicated(toutes)]); manq <- setdiff(cages, toutes)
  if(length(dup) > 0 || length(manq) > 0)
    stop("POPULATIONS : partition des cages invalide", if(length(dup)) " ; en double : " %+% paste(dup, collapse = ", ") else "",
         if(length(manq)) " ; absentes : " %+% paste(manq, collapse = ", ") else "", call. = FALSE)
  invisible(TRUE)
}
population_de <- function(cage, populations){
  m <- stats::setNames(rep(names(populations), lengths(populations)), unlist(populations))
  unname(m[as.character(cage)])
}
# Budget par population au prorata du nb de DP (arrondi, dernier ajusté pour totaliser)
repartir_budget_populations <- function(budget, nb_dp){
  if(sum(nb_dp) == 0) return(stats::setNames(rep(0L, length(nb_dp)), names(nb_dp)))
  b <- round(budget * nb_dp / sum(nb_dp)); b[length(b)] <- budget - sum(b[-length(b)])
  stats::setNames(as.integer(b), names(nb_dp))
}
# Seed stable par (population, lettre)
seed_selection <- function(seed, population, lettre, populations) as.integer(seed + 7e6 + 1e4 * match(population, names(populations)) + utf8ToInt(substr(lettre, 1, 1)))

# Choix de k lignes distinctes d'un groupe, au poids, sans remise ; planchers par type d'unité
# seulement si k >= nb de types présents (sinon désactivés, mention au rapport).
choisir_lignes_dp <- function(d, k, col_poids = "poids", col_unite = "type_unite"){
  k_eff <- min(k, nrow(d))
  if(k_eff <= 0) return(list(lignes = d[0, , drop = FALSE], planchers = FALSE))
  types <- unique(as.character(d[[col_unite]]))
  planchers <- length(types) > 1 && k_eff >= length(types)
  if(planchers){
    idx <- integer(0)
    for(u in types){ cand <- which(d[[col_unite]] == u); idx <- c(idx, if(length(cand) == 1) cand else cand[sample.int(length(cand), 1, prob = d[[col_poids]][cand])]) }
    reste <- setdiff(seq_len(nrow(d)), idx)
    if(k_eff - length(idx) > 0 && length(reste) > 0) idx <- c(idx, if(length(reste) == 1) reste else reste[sample.int(length(reste), k_eff - length(idx), prob = d[[col_poids]][reste])])
  } else {
    idx <- if(nrow(d) == 1) 1L else sample.int(nrow(d), k_eff, prob = d[[col_poids]])
  }
  list(lignes = d[idx, , drop = FALSE], planchers = planchers)
}
# Variantes : n_var = ceiling(X / k_eff) par ligne, dernière ligne tronquée pour totaliser X
variantes_par_ligne <- function(k_eff, X){
  if(k_eff == 0 || X <= 0) return(integer(0))
  n_var <- as.integer(ceiling(X / k_eff)); v <- rep(n_var, k_eff)
  v[k_eff] <- as.integer(X - n_var * (k_eff - 1))
  v
}
# Sélection d'UNE population sur UNE lettre (df déjà filtré) : X par DP (plafonds DPEC par
# (DP × DPEC plafonné), le reste du DP suit X), k lignes distinctes au poids sans remise,
# n_var variantes par ligne. Retourne list(selection, stats).
selection_quota_dp_fixe_lettre <- function(df, X, k, plafonds_dpec = list(), col_dp = "diag2", col_dpec = "DPEC", col_poids = "poids", col_unite = "type_unite"){
  if(nrow(df) == 0) return(list(selection = df[0, ], stats = NULL))
  df$.grp <- ifelse(df[[col_dpec]] %in% names(plafonds_dpec), df[[col_dpec]], ".reste")
  cles <- unique(df[, c(col_dp, ".grp"), drop = FALSE])
  out <- vector("list", nrow(cles)); st <- vector("list", nrow(cles))
  for(i in seq_len(nrow(cles))){
    d <- df[meme_code(df[[col_dp]], cles[[col_dp]][i]) & df$.grp == cles$.grp[i], , drop = FALSE]
    X_dp <- if(cles$.grp[i] == ".reste") X else min(X, as.integer(plafonds_dpec[[cles$.grp[i]]]))
    ch <- choisir_lignes_dp(d, k, col_poids, col_unite)
    nv <- variantes_par_ligne(nrow(ch$lignes), X_dp)
    l <- ch$lignes; l$n_var <- nv; l <- l[l$n_var > 0, , drop = FALSE]
    out[[i]] <- l
    st[[i]] <- data.frame(dp = cles[[col_dp]][i], groupe = cles$.grp[i], lignes_disponibles = nrow(d), X_dp = X_dp, k_eff = nrow(ch$lignes),
                          variantes = sum(nv), planchers_actifs = ch$planchers, plafonne = cles$.grp[i] != ".reste",
                          manque_a_gagner = max(0L, X_dp - nrow(d)), stringsAsFactors = FALSE)
  }
  sel <- dplyr::bind_rows(out); sel$.grp <- NULL
  list(selection = sel, stats = dplyr::bind_rows(st))
}

# Dédoublonnage souple des variantes d'une même ligne sur le jeu complet de DAS (ordre indifférent)
dedoublonner_variantes <- function(df, col_combo = "diagnostic_associes"){
  if(nrow(df) <= 1) return(df)
  cle <- vapply(split_das(df[[col_combo]]), function(v) paste(sort(unique(v), method = "radix"), collapse = " "), character(1))
  df[!duplicated(cle), , drop = FALSE]
}

# --- E4. Index des tables de référence (accès direct au lieu du filtre) ------------------
cle_strate <- function(...) do.call(paste, c(lapply(list(...), as.character), sep = "\r"))
indexer_ref_das <- function(ref){
  cle <- cle_strate(ref$diag2, ref$mode_hospit, ref$sexe, ref$cage, ref$ghm2)
  idx <- split(ref, cle)
  structure(idx, class = c("index_ref_das", "list"))
}
indexer_ref_chronique <- function(ref_chro){
  list(strate = structure(split(ref_chro$strate, cle_strate(ref_chro$strate$diag2, ref_chro$strate$sexe, ref_chro$strate$cage)), class = c("index_ref_chro", "list")),
       repli  = structure(split(ref_chro$repli, cle_strate(ref_chro$repli$sexe, ref_chro$repli$cage)), class = c("index_ref_chro", "list")),
       colonnes_strate = names(ref_chro$strate), colonnes_repli = names(ref_chro$repli))
}
vide_comme <- function(cols) tibble::as_tibble(stats::setNames(replicate(length(cols), character(0), simplify = FALSE), cols))

# --- E5. Mémoire de session -------------------------------------------------------------
memoire_session <- function(envs = list(globalenv = globalenv(), ETAPES_ENV = if(exists("ETAPES_ENV")) ETAPES_ENV else NULL, CACHE_E669 = if(exists("CACHE_E669")) CACHE_E669 else NULL), n_max = 30){
  rows <- list()
  for(nom_env in names(envs)){
    e <- envs[[nom_env]]; if(is.null(e)) next
    for(o in ls(e, all.names = TRUE)){
      obj <- get(o, envir = e)
      rows[[length(rows) + 1]] <- data.frame(env = nom_env, objet = o, classe = class(obj)[1], taille_mo = round(as.numeric(utils::object.size(obj)) / 1024^2, 2), stringsAsFactors = FALSE)
    }
  }
  if(length(rows) == 0) return(data.frame(env = character(0), objet = character(0), classe = character(0), taille_mo = numeric(0)))
  d <- do.call(rbind, rows); d <- d[order(-d$taille_mo), ]; rownames(d) <- NULL
  print(utils::head(d, n_max), row.names = FALSE)
  g <- gc(); cat(sprintf("gc() : utilisé %.2f Go ; pic %.2f Go (le RSS de R ne redescend pas toujours après gc() : Restart R avant une étape lourde)\n", sum(g[, 2]) / 1024, sum(g[, ncol(g)]) / 1024))
  invisible(d)
}

# --- E6. Statistiques accumulées par lot (finalisation en flux) --------------------------
acc_stats_init <- function() list(n = 0L, pivots = NULL, nb_das = NULL, top_das = NULL, e660 = NULL, imprecis_num = 0L, imprecis_den = 0L,
                                  controles = c(doublons_categorie = 0L, diabete_hors_flag = 0L, i10_avec_hta_autres = 0L, poids_sous_seuil = 0L), e669_residuels = 0L)
acc_stats_ajouter <- function(acc, df, pivots, codes_imprecis, hta_autres, seuil_pivot, cols_e669){
  if(nrow(df) == 0) return(acc)
  acc$n <- acc$n + nrow(df)
  acc$pivots <- dplyr::distinct(dplyr::bind_rows(acc$pivots, dplyr::distinct(df[, intersect(pivots, names(df))])))
  das <- split_das(df$diagnostic_associes)
  acc$nb_das <- dplyr::bind_rows(acc$nb_das, tibble::tibble(cage = as.character(df$cage), nb_das = lengths(das)) |> dplyr::count(cage, nb_das, name = "n")) |>
    dplyr::summarise(n = sum(n), .by = c(cage, nb_das))
  acc$top_das <- dplyr::bind_rows(acc$top_das, tibble::tibble(cmd = rep(substr(df$ghm2, 1, 2), lengths(das)), das = unname(unlist(das))) |> dplyr::count(cmd, das, name = "n")) |>
    dplyr::summarise(n = sum(n), .by = c(cmd, das))
  acc$e660 <- dplyr::bind_rows(acc$e660, effectifs_e660(df, c("diag2", "diagnostic_associes"))) |> dplyr::summarise(n = sum(n), .by = code)
  v <- unlist(das); acc$imprecis_num <- acc$imprecis_num + sum(v %in% codes_imprecis); acc$imprecis_den <- acc$imprecis_den + length(v)
  cc <- controler_scenarios(df, hta_autres, seuil_pivot)
  for(k in names(acc$controles)) acc$controles[[k]] <- acc$controles[[k]] + (if(is.na(cc[[k]])) 0L else cc[[k]])
  acc$e669_residuels <- acc$e669_residuels + compter_e669(df, cols_e669)
  acc
}
acc_stats_final <- function(acc, n_top = 30){
  if(acc$n == 0) return(list(n = 0L, pivots = 0L, distribution = NULL, top_das = NULL, taux_imprecis = NA_real_, controles = as.list(acc$controles), e669_residuels = 0L, e660 = NULL))
  nb <- acc$nb_das
  distribution <- nb |> dplyr::summarise(n = sum(n), moy = round(sum(nb_das * n) / sum(n), 2), min = min(nb_das), q50 = { o <- order(nb_das); cs <- cumsum(n[o]); nb_das[o][which(cs >= sum(n) / 2)[1]] }, max = max(nb_das), .by = cage) |> dplyr::arrange(cage)
  top <- acc$top_das |> dplyr::summarise(n = sum(n), .by = c(cmd, das)) |> dplyr::arrange(cmd, dplyr::desc(n), das) |> dplyr::mutate(rang = dplyr::row_number(), .by = cmd) |> dplyr::filter(rang <= n_top)
  list(n = acc$n, pivots = nrow(acc$pivots), distribution = distribution, top_das = top,
       taux_imprecis = if(acc$imprecis_den > 0) round(acc$imprecis_num / acc$imprecis_den, 4) else NA_real_,
       controles = as.list(acc$controles), e669_residuels = acc$e669_residuels, e660 = acc$e660 |> dplyr::arrange(code))
}

## ---- F. Finitions exploitation ----
# (La migration inter-profils — localiser_catalogue, condition_q13, fichiers_migration_catalogue — est RETIRÉE au
#  chantier « livrable unique + arborescence » : les magasins sont partagés entre profils et gardés par verifier_magasin.)
# Message quand le catalogue longs est absent du magasin partagé 20_catalogue/.
message_catalogue_absent <- function(etape, dir_catalogue){
  sprintf(paste0("%s : catalogue absent du magasin partagé %s (ni catalogue_longs_seuil.parquet, ni catalogue_longs_seuil/ partitionné). ",
                 "Lancez etape_catalogue() (extraction, coûteux ; partiels réutilisés s'ils existent) puis etape_repartitionner_catalogue()."), etape, sub("/$", "", dir_catalogue))
}

## ---- G. Campagnes : identifiants stables, registre des tirages, plafonds de classe, sélection sous registre ----

# --- G1. Identifiants stables --------------------------------------------------------------
# RECETTE FIGÉE (version RECETTE_ID) : sha256 de la concaténation, séparateur "\r", des valeurs
# as.character (NA -> "") des colonnes, DANS CET ORDRE : PIVOTS_LONGS = mode_hospit, sexe, age, cage,
# racine, ghm2, diabete, hta, diag2, nbda, type_unite, prep_sc, puis diagnostic_associes ; hex tronqué
# à 16 caractères. Déterministe, indépendant de l'ordre des lignes, recalculable sur tout fichier.
# La changer invaliderait le registre (MODIFICATIONS_V8.md section 18).
RECETTE_ID <- "id_v1"
COLONNES_RECETTE_ID <- c("mode_hospit", "sexe", "age", "cage", "racine", "ghm2", "diabete", "hta", "diag2", "nbda", "type_unite", "prep_sc", "diagnostic_associes")
sha256_vec <- function(x){
  x <- as.character(x)
  if(requireNamespace("openssl", quietly = TRUE)) return(as.character(openssl::sha256(x)))
  if(requireNamespace("digest", quietly = TRUE)) return(unname(digest::getVDigest(algo = "sha256")(x, serialize = FALSE)))
  stop("id_profil : ni openssl ni digest disponible (sha256). Installer l'un des deux (MODIFICATIONS_V8.md, Q37).", call. = FALSE)
}
norm_val <- function(v){ v <- as.character(v); v[is.na(v)] <- ""; v }
id_profil_de <- function(df, colonnes = COLONNES_RECETTE_ID){
  manq <- setdiff(colonnes, names(df)); if(length(manq)) stop("id_profil_de : colonnes manquantes : " %+% paste(manq, collapse = ", "), call. = FALSE)
  if(nrow(df) == 0) return(character(0))
  cle <- do.call(paste, c(lapply(colonnes, function(cc) norm_val(df[[cc]])), sep = "\r"))
  substr(sha256_vec(cle), 1, 16)
}
id_scenario_de <- function(id_profil, variante) paste0(id_profil, "-", sprintf("%03d", as.integer(variante)))
# Empreinte du jeu complet de DAS réellement tiré (graine + complétion + doctrine), ordre indifférent
# §29 (Q1 actée) — EMPREINTE ANTI-DOUBLON ÉTENDUE des profils « Z autonomes » (diag2 vide) : quand un mdp est POSÉ à la sélection
# (mdp_pose : le code Z, sujet du séjour), hash_das = hash du code Z + DAS triés — deux scénarios de même strate et mêmes DAS mais
# de Z différents sont DIFFÉRENTS. Sans mdp posé (tous les profils à diag2 rempli, toutes les campagnes antérieures) : la clé et
# donc la valeur sont STRICTEMENT celles d'avant. Aucun effet rétroactif : aucun registre ne porte de profil à diag2 vide.
hash_das_de <- function(diagnostic_associes, mdp_pose = NULL){
  cle <- vapply(split_das(diagnostic_associes), function(v) paste(sort(unique(v), method = "radix"), collapse = " "), character(1))
  if(!is.null(mdp_pose)){ m <- rep_len(as.character(mdp_pose), length(cle)); z <- !is.na(m) & nzchar(m); cle[z] <- paste0("mdp:", m[z], "|", cle[z]) }
  substr(sha256_vec(cle), 1, 16)
}
seed_campagne <- function(seed, campagne) as.integer(seed + 1000L * (sum(utf8ToInt(as.character(campagne))) %% 100000L))
# Identifiants des SÉJOURS COURTS — recette FIGÉE id_courts_v1 (lot « notebook campagnes », §7) : même
# mécanique que id_v1 (sha256, séparateur "\r", NA -> "") sur les PIVOTS_COURTS DANS CET ORDRE :
# mode_hospit, sexe, cage, ghm2, diag2, duree ; id_profil = "k" + 15 hex (préfixe de domaine HORS alphabet
# hexadécimal : l'identifiant dit sa branche à lui seul ; les longs restent 16 hex sans préfixe — Q63 résolue,
# corrigé avant toute circulation). id_scenario = id_profil-variante et hash_das : fonctions communes.
# Chantier « courts en campagnes » : les courts s'inscrivent au registre comme les longs (branche = "court"), tirage par
# campagne à variantes nouvelles ; l'id d'un pivot est un hash de contenu, stable sous extension du tirable (ANS_COURTS).
RECETTE_ID_COURTS <- "id_courts_v1"
COLONNES_RECETTE_ID_COURTS <- c("mode_hospit", "sexe", "cage", "ghm2", "diag2", "duree")
id_profil_courts_de <- function(df, colonnes = COLONNES_RECETTE_ID_COURTS){
  manq <- setdiff(colonnes, names(df)); if(length(manq)) stop("id_profil_courts_de : colonnes manquantes : " %+% paste(manq, collapse = ", "), call. = FALSE)
  if(nrow(df) == 0) return(character(0))
  cle <- do.call(paste, c(lapply(colonnes, function(cc) norm_val(df[[cc]])), sep = "\r"))
  paste0("k", substr(sha256_vec(cle), 1, 15))
}

# --- G2. Registre des tirages (append-only) ------------------------------------------------
# Colonne `branche` AJOUTÉE (chantier « courts en campagnes ») : "long" / "court" ; les registres écrits avant portent
# branche = "long" implicite à la relecture. Un seul fichier registre_<C>.parquet par campagne, les deux branches.
COLONNES_REGISTRE <- c("id_profil", "variante", "id_scenario", "hash_das", "campagne", "population", "diag2", "DPEC", "date", "branche")
nom_registre <- function(campagne) sprintf("registre_%s.parquet", campagne)
registre_vide <- function(){ v <- tibble::as_tibble(stats::setNames(replicate(length(COLONNES_REGISTRE), character(0), simplify = FALSE), COLONNES_REGISTRE)); v$variante <- integer(0); v }
normaliser_registre <- function(df){
  df <- tibble::as_tibble(df)
  if(!"branche" %in% names(df)) df$branche <- rep("long", nrow(df)) else { df$branche <- as.character(df$branche); df$branche[is.na(df$branche)] <- "long" }
  df$variante <- as.integer(df$variante)
  for(cc in setdiff(COLONNES_REGISTRE, "variante")) df[[cc]] <- as.character(df[[cc]])
  df[, COLONNES_REGISTRE] |> dplyr::arrange(branche, id_profil, variante)
}
# Écrit registre_<campagne>.parquet ; APPEND-ONLY : idempotent si le contenu est identique (hors date) ; EXTENSION acceptée
# seulement si toutes les lignes existantes sont conservées à l'identique et que les ajouts sont d'une branche absente du
# fichier (ex. courts adoptés après une rétro-inscription des longs) ; toute autre différence -> stop, rien réécrit.
ecrire_registre_campagne <- function(df, campagne, dir_registre, ecrire = arrow::write_parquet, lire = arrow::read_parquet){
  manq <- setdiff(setdiff(COLONNES_REGISTRE, "branche"), names(df)); if(length(manq)) stop("registre : colonnes manquantes : " %+% paste(manq, collapse = ", "), call. = FALSE)
  df <- normaliser_registre(df)
  if(!dir.exists(dir_registre)) dir.create(dir_registre, recursive = TRUE)
  f <- file.path(dir_registre, nom_registre(campagne))
  if(file.exists(f)){
    ex <- normaliser_registre(lire(f)); cols <- setdiff(COLONNES_REGISTRE, "date")
    cle <- function(x) do.call(paste, c(lapply(cols, function(cc) norm_val(x[[cc]])), sep = "\r"))
    br_ex <- unique(ex$branche); df_vues <- df[df$branche %in% br_ex, , drop = FALSE]; nouvelles <- df[!df$branche %in% br_ex, , drop = FALSE]
    # branches déjà présentes : le contenu fourni pour ces branches doit être EXACTEMENT celui du fichier ; branches absentes : ajoutées
    if(nrow(df_vues) > 0 && !identical(sort(cle(df_vues)), sort(cle(ex[ex$branche %in% unique(df_vues$branche), , drop = FALSE]))))
      stop("registre : " %+% basename(f) %+% " existe déjà avec un contenu DIFFÉRENT (registre append-only, jamais réécrit). Choisissez un autre identifiant de campagne.", call. = FALSE)
    if(nrow(nouvelles) == 0) return(invisible(f))
    ecrire(normaliser_registre(dplyr::bind_rows(ex, nouvelles)), f)
    cat("registre ", basename(f), " : étendu (append-only) — branche ", paste(unique(nouvelles$branche), collapse = ","), " ajoutée : ", nrow(nouvelles), " scénarios ; lignes existantes intactes\n", sep = "")
    return(invisible(f))
  }
  ecrire(df, f); invisible(f)
}
# Lecteur unique du registre : lignes + agrégats (par id_profil : variante_max, nb, hash_das ; par diag2, par DPEC,
# par branche, par campagne × branche). Registre vide -> tables vides. Fichier par fichier (schémas anciens sans
# `branche` relus avec branche = "long" implicite).
lire_registre <- function(dir_registre, lire = arrow::read_parquet){
  fichiers <- if(dir.exists(dir_registre)) sort(list.files(dir_registre, pattern = "^registre_.*\\.parquet$", full.names = TRUE)) else character(0)
  lignes <- if(length(fichiers) == 0) registre_vide() else purrr::map(fichiers, function(f) normaliser_registre(lire(f))) |> purrr::list_rbind()
  par_profil <- if(nrow(lignes) == 0) tibble::tibble(id_profil = character(0), variante_max = integer(0), nb_scenarios = integer(0), hash_das = list()) else
    lignes |> dplyr::summarise(variante_max = max(variante), nb_scenarios = dplyr::n(), hash_das = list(unique(hash_das)), .by = id_profil)
  list(lignes = lignes, fichiers = fichiers, nb_campagnes = length(fichiers), nb_scenarios = nrow(lignes),
       par_profil = par_profil,
       par_diag2 = lignes |> dplyr::summarise(nb_scenarios = dplyr::n(), nb_profils = dplyr::n_distinct(id_profil), .by = diag2),
       par_dpec = lignes |> dplyr::summarise(nb_scenarios = dplyr::n(), nb_profils = dplyr::n_distinct(id_profil), .by = DPEC),
       par_branche = lignes |> dplyr::summarise(nb_scenarios = dplyr::n(), nb_profils = dplyr::n_distinct(id_profil), .by = branche),
       par_campagne = lignes |> dplyr::summarise(nb_scenarios = dplyr::n(), nb_longs = sum(branche == "long"), nb_courts = sum(branche == "court"), .by = campagne))
}

# --- G3. Plafonds de CLASSE DPEC (amendement Q33) -------------------------------------------
# Plafond = total de la classe DPEC, par population. Chaque DP de la classe reçoit d'abord 1 ligne ×
# 1 variante (le représentant prime : si nb_dp > plafond, total = nb_dp, dépassement consigné) ; le
# surplus (plafond - nb_dp) est réparti au poids (plus forts restes) entre les DP de la classe.
# Entrée : lignes de la classe (diag2, poids) ; sortie : tibble(diag2, quota) + résumé.
allocation_classe_plafonnee <- function(df_classe, plafond, col_dp = "diag2", col_poids = "poids"){
  if(nrow(df_classe) == 0) return(list(quotas = tibble::tibble(diag2 = character(0), quota = integer(0)), nb_dp = 0L, plafond = as.integer(plafond), total = 0L, depassement = 0L))
  p <- df_classe |> dplyr::summarise(poids = sum(.data[[col_poids]]), .by = dplyr::all_of(col_dp))
  names(p)[1] <- "diag2"
  nb_dp <- nrow(p); surplus <- max(0L, as.integer(plafond) - nb_dp)
  quota <- rep(1L, nb_dp) + if(surplus > 0) as.integer(repartir_proportionnel(surplus, p$poids)) else 0L
  list(quotas = tibble::tibble(diag2 = p$diag2, quota = quota), nb_dp = nb_dp, plafond = as.integer(plafond), total = sum(quota), depassement = max(0L, nb_dp - as.integer(plafond)))
}

# --- G4. Sélection d'un DP sous registre (fraîcheur d'abord, recyclage à variantes nouvelles) ----
# d : lignes du DP (avec id_profil) ; registre_profil : tibble(id_profil, variante_max, hash_das (list))
# ou NULL (registre inactif). Retourne les k lignes + colonnes origine_profil, variante_debut, hash_exclus.
choisir_lignes_dp_registre <- function(d, k, registre_profil = NULL, col_poids = "poids", col_unite = "type_unite"){
  if(is.null(registre_profil) || nrow(registre_profil) == 0 || !"id_profil" %in% names(d)){
    ch <- choisir_lignes_dp(d, k, col_poids, col_unite)
    l <- ch$lignes; l$origine_profil <- "vierge"; l$variante_debut <- 1L; l$hash_exclus <- ""
    return(list(lignes = l, planchers = ch$planchers, nb_vierges = nrow(d), nb_recycles = 0L))
  }
  vierge <- !d$id_profil %in% registre_profil$id_profil
  dv <- d[vierge, , drop = FALSE]; du <- d[!vierge, , drop = FALSE]
  k_eff <- min(k, nrow(d))
  ch <- choisir_lignes_dp(dv, min(k_eff, nrow(dv)), col_poids, col_unite)
  l <- ch$lignes
  if(nrow(l) > 0){ l$origine_profil <- "vierge"; l$variante_debut <- 1L; l$hash_exclus <- "" }
  reste <- k_eff - nrow(l)
  if(reste > 0 && nrow(du) > 0){
    idx <- if(nrow(du) == 1) 1L else sample.int(nrow(du), min(reste, nrow(du)), prob = du[[col_poids]])
    r <- du[idx, , drop = FALSE]
    m <- match(r$id_profil, registre_profil$id_profil)
    r$origine_profil <- "recycle"; r$variante_debut <- as.integer(registre_profil$variante_max[m]) + 1L
    r$hash_exclus <- vapply(registre_profil$hash_das[m], function(h) paste(unique(h), collapse = " "), character(1))
    l <- dplyr::bind_rows(l, r)
  }
  list(lignes = l, planchers = ch$planchers, nb_vierges = nrow(dv), nb_recycles = sum(l$origine_profil == "recycle"))
}

# Sélection d'UNE population sur UNE lettre, sous registre et plafonds de classe (remplace
# selection_quota_dp_fixe_lettre en mode campagne). quotas_classe : tibble(diag2, DPEC, quota) issu
# d'allocation_classe_plafonnee (toutes lettres) ; NULL = pas de classe plafonnée.
selection_campagne_lettre <- function(df, X, k, quotas_classe = NULL, registre_profil = NULL, col_dp = "diag2", col_dpec = "DPEC", col_poids = "poids", col_unite = "type_unite"){
  if(nrow(df) == 0) return(list(selection = df[0, ], stats = NULL))
  classes <- if(is.null(quotas_classe)) character(0) else unique(quotas_classe$DPEC)
  df$.grp <- ifelse(df[[col_dpec]] %in% classes, df[[col_dpec]], ".reste")
  cles <- unique(df[, c(col_dp, ".grp"), drop = FALSE])
  out <- vector("list", nrow(cles)); st <- vector("list", nrow(cles))
  for(i in seq_len(nrow(cles))){
    d <- df[meme_code(df[[col_dp]], cles[[col_dp]][i]) & df$.grp == cles$.grp[i], , drop = FALSE]
    if(cles$.grp[i] == ".reste"){ X_dp <- X; k_grp <- k } else {
      q <- quotas_classe$quota[meme_code(quotas_classe$diag2, cles[[col_dp]][i]) & quotas_classe$DPEC == cles$.grp[i]]
      X_dp <- if(length(q)) as.integer(q[1]) else 1L; k_grp <- 1L   # classe plafonnée : 1 ligne par DP, variantes = quota
    }
    ch <- choisir_lignes_dp_registre(d, k_grp, registre_profil, col_poids, col_unite)
    nv <- variantes_par_ligne(nrow(ch$lignes), X_dp)
    l <- ch$lignes; l$n_var <- nv; l <- l[l$n_var > 0, , drop = FALSE]
    out[[i]] <- l
    st[[i]] <- data.frame(dp = cles[[col_dp]][i], groupe = cles$.grp[i], lignes_disponibles = nrow(d), X_dp = X_dp, k_eff = nrow(ch$lignes),
                          variantes = sum(nv), planchers_actifs = ch$planchers, plafonne = cles$.grp[i] != ".reste",
                          manque_a_gagner = max(0L, X_dp - nrow(d)), nb_vierges = ch$nb_vierges, nb_recycles = ch$nb_recycles,
                          vierges_restantes = max(0L, ch$nb_vierges - sum(ch$lignes$origine_profil == "vierge")), stringsAsFactors = FALSE)
  }
  sel <- dplyr::bind_rows(out); sel$.grp <- NULL
  list(selection = sel, stats = dplyr::bind_rows(st))
}

# --- G5. Rétro-inscription : registre d'une campagne tirée avant ce chantier -----------------
# Reconstruit les lignes de registre depuis les chunks tirés (pivots + graine -> id_profil ; DAS
# réellement tirés -> hash_das ; variante telle que tirée) et la sélection (population, DPEC).
# §29 — « hash au tiré » : le registre inscrit l'empreinte du jeu de DAS TEL QUE TIRÉ. Quand le scénario porte déjà hash_das
# (campagnes sous identifiants), c'est LUI qui est inscrit — jamais un recalcul sur les DAS du livrable, qui peuvent avoir reçu un
# DAS obligatoire à l'habillage (Z35.x) ; à défaut (rétro-inscription d'un corpus sans hash), recalcul — étendu au code Z des
# scénarios sans diag2 (mdp_pose, sinon mdp). Sans DAS obligatoire ni Z autonome, les deux voies donnent la même valeur qu'avant.
hash_das_tire <- function(d){
  z <- if("diag2" %in% names(d)) is.na(d$diag2) else rep(FALSE, nrow(d))
  m <- rep(NA_character_, nrow(d)); if(any(z)) m[z] <- as.character((if("mdp_pose" %in% names(d)) d$mdp_pose else if("mdp" %in% names(d)) d$mdp else rep(NA_character_, nrow(d)))[z])
  h <- hash_das_de(d$diagnostic_associes, m)
  if("hash_das" %in% names(d)){ ex <- !is.na(d$hash_das) & nzchar(as.character(d$hash_das)); h[ex] <- as.character(d$hash_das[ex]) }
  h
}
registre_depuis_chunks <- function(df_chunks, campagne, population = NA_character_, dpec_par_profil = NULL, typo = NULL){
  if(nrow(df_chunks) == 0) return(tibble::as_tibble(stats::setNames(replicate(length(COLONNES_REGISTRE), character(0), simplify = FALSE), COLONNES_REGISTRE)))
  d <- df_chunks
  d$id_profil <- id_profil_de(dplyr::mutate(d, diagnostic_associes = graine))
  d$hash_das <- hash_das_tire(d)
  d$id_scenario <- id_scenario_de(d$id_profil, d$variante)
  d$campagne <- as.character(campagne); d$population <- if("population" %in% names(d)) as.character(d$population) else as.character(population)
  d$DPEC <- if("DPEC" %in% names(d)) as.character(d$DPEC) else if(!is.null(dpec_par_profil)) unname(dpec_par_profil[d$id_profil]) else if(!is.null(typo)) typologie_sejour(d, typo, col_age = "age", duree_defaut = 3)$DPEC else NA_character_
  d$date <- as.character(Sys.Date()); d$branche <- "long"
  tibble::as_tibble(d[, COLONNES_REGISTRE])
}
# Lignes de registre des SÉJOURS COURTS depuis un corpus ou des chunks courts : id_profil recalculé (recette id_courts_v1 sur
# les pivots), hash_das sur les DAS tirés, variante telle que tirée, UN scénario par id_scenario (les variantes d'habillage
# admin d'un même scénario sont repliées), population par cage, DPEC par typologie (vraie durée, âge tiré) si absent.
registre_depuis_courts <- function(df, campagne, typo = NULL, populations = POPULATIONS){
  if(nrow(df) == 0) return(registre_vide())
  d <- tibble::as_tibble(df)
  d$id_profil <- id_profil_courts_de(d); d$hash_das <- hash_das_tire(d)
  d$variante <- as.integer(d$variante); d$id_scenario <- id_scenario_de(d$id_profil, d$variante)
  d <- d[!duplicated(d$id_scenario), , drop = FALSE]
  d$campagne <- as.character(campagne); d$population <- population_de(as.character(d$cage), populations)
  if(!"DPEC" %in% names(d)) d$DPEC <- if(!is.null(typo)) typologie_sejour(d, typo, col_age = "age", col_duree = "duree")$DPEC else NA_character_
  d$DPEC <- as.character(d$DPEC); d$date <- as.character(Sys.Date()); d$branche <- "court"
  tibble::as_tibble(d[, COLONNES_REGISTRE])
}

## ---- H. Lot « notebook campagnes + config locale » : nommage par campagne, fichiers datés, garde-fous ----
if(!exists("%||%")) `%||%` <- function(a, b) if(is.null(a)) b else a

# --- H1. (résolution des fichiers datés RETIRÉE : règle « nom stable, date dans le méta », section 22) ----
# Message quand les scénarios courts DE LA CAMPAGNE sont introuvables (chantier « courts en campagnes » : étape de campagne).
message_courts_absent <- function(dir_courts_campagne){
  paste0("etape_finalisation : scénarios courts de la campagne absents (", sub("/$", "", dir_courts_campagne), "). ",
         "Lancez etape_tirage_courts() — étape DE CAMPAGNE, sans base, après etape_selection_longs() (budget = NB_CRH_CIBLE_COURTS, ou RATIO_COURTS × volume longs attendu) ; ",
         "le tirable (30_courts/ref_pivots_courts.parquet, magasin partagé) et les refs viennent d'etape_refs() (extraction, 01_preparation_donnees.Rmd).")
}

# --- H2. Corpus final nommé par CAMPAGNE : garde-fou sur le dossier existant --------------------
# `meta_existant` : NULL (dossier absent) ; list() (dossier présent sans _meta.yaml, antérieur au lot) ;
# sinon le contenu de _meta.yaml. Retourne list(action = "creer" | "reprise" | "stop", message).
verifier_dossier_final <- function(meta_existant, campagne, dossier = ""){
  if(is.null(meta_existant)) return(list(action = "creer", message = "corpus " %+% campagne %+% " : dossier créé (" %+% dossier %+% ")"))
  autre <- meta_existant$campagne
  if(is.null(autre)) return(list(action = "reprise", message = "corpus " %+% campagne %+% " : dossier présent SANS _meta.yaml (antérieur au nommage par campagne) : repris, parts réécrites"))
  if(!identical(as.character(autre), as.character(campagne)))
    return(list(action = "stop", message = "etape_finalisation : le dossier " %+% dossier %+% " porte un _meta.yaml d'une AUTRE campagne (" %+% autre %+% ", du " %+% (meta_existant$date %||% "?") %+%
                  "). Rien n'est écrasé. Choisissez un autre identifiant (CAMPAGNE <- \"Cn\", Restart R) ou déplacez ce corpus."))
  list(action = "reprise", message = "corpus " %+% campagne %+% " : dossier présent (même campagne, du " %+% (meta_existant$date %||% "?") %+% ") : repris, parts réécrites")
}

# --- H3. Statut d'une campagne au registre (affichage session, stop précoce de la sélection) ------
# branche = NULL : les deux branches ; "long" / "court" : statut de cette seule branche (les courts s'inscrivent aussi).
statut_campagne_registre <- function(campagne, registre, branche = NULL){
  l <- if(is.null(registre) || is.null(registre$lignes)) NULL else registre$lignes[registre$lignes$campagne == campagne, , drop = FALSE]
  if(!is.null(l) && !is.null(branche)) l <- l[(if("branche" %in% names(l)) l$branche else rep("long", nrow(l))) %in% branche, , drop = FALSE]
  if(is.null(l) || nrow(l) == 0) return(list(inscrite = FALSE, nb = 0L, nb_longs = 0L, nb_courts = 0L, texte = "jamais inscrite au registre" %+% (if(is.null(branche)) "" else " (branche " %+% branche %+% ")")))
  br <- if("branche" %in% names(l)) l$branche else rep("long", nrow(l)); nl <- sum(br == "long"); nc <- sum(br == "court")
  list(inscrite = TRUE, nb = nrow(l), nb_longs = nl, nb_courts = nc, date = max(as.character(l$date)),
       texte = sprintf("déjà inscrite au registre : %d scénarios (%d longs, %d courts) le %s — changez d'identifiant", nrow(l), nl, nc, max(as.character(l$date))))
}

# --- H4. Lecteurs à repli ------------------------------------------------------------------
# Lecteur UNIQUE du livrable d'une campagne (<profil>/60_export_final/scenarios_<campagne>.parquet, ou le repli en parts
# scenarios_<campagne>/part_*.parquet au-delà de SEUIL_MONOFICHIER) : dataset arrow si arrow réel, sinon rbind des parts.
# Filtres optionnels : populations (colonne population des longs), branche ("long" / "court"), colonnes. NULL si absent.
lire_corpus_final <- function(campagne = CAMPAGNE, populations = NULL, colonnes = NULL, branche = NULL, dir_export = DIR_EXPORT_FINAL){
  dir_export <- sub("/+$", "", dir_export)
  f_mono <- file.path(dir_export, "scenarios_" %+% campagne %+% ".parquet"); d_parts <- file.path(dir_export, "scenarios_" %+% campagne)
  cols <- if(is.null(colonnes)) NULL else unique(c(colonnes, if(!is.null(populations)) "population", if(!is.null(branche)) "branche"))
  if(file.exists(f_mono)){
    d <- tibble::as_tibble(arrow::read_parquet(f_mono)); if(!is.null(cols)) d <- d[, intersect(cols, names(d)), drop = FALSE]
  } else {
    parts <- if(dir.exists(d_parts)) list.files(d_parts, pattern = "^part_[0-9]{4}\\.parquet$", full.names = TRUE) else character(0)
    if(length(parts) == 0) return(NULL)
    d <- if(arrow_dataset_disponible()){
      ds <- arrow::open_dataset(parts); if(!is.null(cols)) ds <- dplyr::select(ds, dplyr::all_of(cols)); tibble::as_tibble(dplyr::collect(ds))
    } else purrr::map(parts, function(p){ x <- tibble::as_tibble(arrow::read_parquet(p)); if(!is.null(cols)) x[, intersect(cols, names(x)), drop = FALSE] else x }) |> purrr::list_rbind()
  }
  if(!is.null(branche) && "branche" %in% names(d)) d <- d[d$branche %in% branche, , drop = FALSE]
  if(!is.null(populations) && "population" %in% names(d)) d <- d[is.na(d$population) & is.null(branche) | d$population %in% populations, , drop = FALSE]
  if(!is.null(colonnes)) d <- d[, intersect(unique(colonnes), names(d)), drop = FALSE]
  d
}
# Dernier fichier (tri lexical = chronologique sur AAAAMMJJ) d'un dossier au motif ; NA si aucun.
dernier_fichier <- function(dossier, motif){
  f <- if(!is.na(dossier) && dir.exists(dossier)) sort(list.files(dossier, pattern = motif)) else character(0)
  if(length(f)) file.path(dossier, f[length(f)]) else NA_character_
}
# Lecture robuste d'un produit d'étape : fichier absent -> message actionnable (pas d'erreur R brute), NULL invisible ;
# présent -> lecture selon l'extension (txt : lignes ; csv : read.csv, ou read.csv2 si ';' en tête ; parquet ; yaml),
# `mode` pour forcer ("lignes", "csv", "csv2", "parquet", "yaml") ou "chemin" pour rendre le chemin résolu.
lire_si_present <- function(chemin, produit_par = "l'étape amont", mode = "auto", nom = NULL){
  if(length(chemin) != 1 || is.na(chemin) || !file.exists(chemin)){
    cat(if(!is.null(nom)) nom else if(length(chemin) == 1 && !is.na(chemin)) basename(chemin) else "<fichier>",
        " absent — produit par ", produit_par, ", pas encore exécutée dans ce profil (voir etat_pipeline()).\n", sep = "")
    return(invisible(NULL))
  }
  if(mode == "chemin") return(chemin)
  if(mode == "auto"){
    ext <- tolower(tools::file_ext(chemin))
    mode <- if(ext == "csv"){ if(grepl(";", readLines(chemin, n = 1, warn = FALSE)[1], fixed = TRUE)) "csv2" else "csv" }
            else switch(ext, parquet = "parquet", yaml = "yaml", yml = "yaml", "lignes")
  }
  switch(mode, lignes = readLines(chemin, warn = FALSE), csv = utils::read.csv(chemin), csv2 = utils::read.csv2(chemin),
         parquet = tibble::as_tibble(arrow::read_parquet(chemin)), yaml = yaml::read_yaml(chemin),
         stop("lire_si_present : mode inconnu : " %+% mode, call. = FALSE))
}

## ---- I. Chantier « livrable unique + nommage + arborescence » : magasins partagés, livrable, réorganisation ----

# --- I1. Gardes des magasins partagés (généralisation de l'ancienne condition Q13) ------------
# Chaque magasin partagé porte un _meta.yaml avec LES PARAMÈTRES QUI LE DÉFINISSENT ; à chaque chargement la config
# courante lui est comparée : divergence -> stop nommant les clés en écart et les issues. Les partiels gardent leurs
# clés bloquantes historiques ; les références les 6 clés de l'ancienne condition Q13.
CLES_KIT <- c("millesime_kit", "version_livraison")   # provenance de la référence importée ref_codes_kit (lues dans son méta, pas dans la config)
CLE_CODES_DIABETE <- "empreinte_codes_diabete"       # empreinte de referentiels/codes_diabete.yaml (empreinte_codes_diab, §28) : ses astérisques sont exclus des références de DAS à l'extraction
# §29 : signature de la doctrine des codes Z en DP (signature_doctrine_z : version déclarée + empreinte de chacun des quatre
# référentiels de referentiels/) — clé des QUATRE magasins, tous construits depuis prep_data où la règle mdp / diag2 s'applique :
# un référentiel modifié, ou un magasin antérieur au chantier (clé absente), est en écart -> régénération (coût de bascule, RUN.md).
CLE_DOCTRINE_Z <- "doctrine_z"
CLES_MAGASINS <- list(
  partiels   = c("K_GRAINE_LONGS", "NBDA_MAX", "DUREE_LONGS", "PIVOTS_LONGS", CLE_DOCTRINE_Z),
  references = c("AN_REF", "ANS_COURTS", "SEUIL_REF_DAS", "SEUIL_REF_IMPRECIS", "SEUIL_REF_PAIRES", "CONVERSION_E669", "BARE_E669_DEFAUT", "CLES_ADMIN_LONGS", "DUREE_LONGS", "DUREE_COURTS", "COLS_ADMIN_COURTS",   # COLS_ADMIN_COURTS : photographie courts AVEC type_unite (§26)
                 CLES_KIT,    # doctrine kit (§27) : millesime_kit + version_livraison de ref_codes_kit — un changement de kit met les références FILTRÉES en écart -> FORCER_REFS
                 CLE_CODES_DIABETE, CLE_DOCTRINE_Z),   # §28 : un codes_diabete.yaml modifié (ex. M1426 / M1427 / M1467 -> M142 / M146) met les références en écart -> FORCER_REFS
  catalogue  = c("ANS_HISTORIQUE", "TYPES_ETBS_LONGS", "SEUIL_PIVOT", "CONVERSION_E669", "BARE_E669_DEFAUT", "K_GRAINE_LONGS", "NBDA_MAX", "DUREE_LONGS", "PIVOTS_LONGS", CLE_DOCTRINE_Z),
  courts     = c("ANS_COURTS", "SEUIL_PIVOT", "DUREE_COURTS", "PIVOTS_COURTS", "CONVERSION_E669", "BARE_E669_DEFAUT", CLE_DOCTRINE_Z))   # 30_courts = le TIRABLE (pivots), plus le tirage
DRAPEAUX_MAGASINS <- c(partiels = "FORCER_PARTIELS", references = "FORCER_REFS", catalogue = "FORCER_CATALOGUE", courts = "FORCER_COURTS")
DOSSIERS_MAGASINS <- c(partiels = "00_partiels", references = "10_references", catalogue = "20_catalogue", courts = "30_courts")
# Méta d'un magasin : les clés qui le définissent, prises dans `config` (valeurs effectives), + date (+ champs libres).
meta_magasin <- function(magasin, config, ...){
  cles <- CLES_MAGASINS[[magasin]]
  m <- lapply(cles, function(k){ v <- config[[k]]; if(is.numeric(v) && length(v) > 1) as.integer(v) else v }); names(m) <- cles
  c(list(magasin = magasin), m, list(date = as.character(Sys.Date())), list(...))
}
# verifier_magasin(magasin, meta_existant, config_courante) -> list(ok, differences, message). NULL existant -> ok.
verifier_magasin <- function(magasin, meta_existant, config_courante, cles = CLES_MAGASINS[[magasin]], dossier = DOSSIERS_MAGASINS[[magasin]]){
  if(is.null(meta_existant)) return(list(ok = TRUE, differences = character(0), message = NULL))
  norm <- function(v){ v <- as.character(unlist(v)); if(length(v) > 1 && !is.null(v)) v else v }
  diff <- cles[vapply(cles, function(k) !identical(norm(meta_existant[[k]]), norm(config_courante[[k]])), logical(1))]
  if(length(diff) == 0) return(list(ok = TRUE, differences = character(0), message = NULL))
  det <- vapply(diff, function(k) sprintf("%s : magasin = %s ; courant = %s", k, paste(unlist(meta_existant[[k]]), collapse = ","), paste(unlist(config_courante[[k]]), collapse = ",")), character(1))
  list(ok = FALSE, differences = diff,
       message = sprintf("magasin partagé %s (%s/_meta.yaml) : paramètres en écart avec la config courante — %s. Issues : (1) régénérer le magasin avec %s <- TRUE — ATTENTION, il sert TOUS les profils ; (2) surcharger son chemin pour ce seul profil (CHEMINS_SURCHARGES$%s en config)%s.",
                         magasin, dossier, paste(det, collapse = " ; "), DRAPEAUX_MAGASINS[[magasin]], magasin,
                         if(magasin == "catalogue" && any(diff %in% c("ANS_HISTORIQUE", "TYPES_ETBS_LONGS"))) " ; (3) aligner ANS_HISTORIQUE / TYPES_ETBS_LONGS de la config sur la décision de périmètre du catalogue" else ""))
}

# --- I2. Livrable unique par campagne : union de schémas, familles de colonnes, revue ----------
# Modèle de schéma = union (bind_rows) des tibbles vides ; harmoniser() aligne un tibble sur le modèle (colonnes
# manquantes = NA typés, ordre du modèle, colonne branche en tête).
# Type commun d'une colonne présente dans plusieurs branches : identique -> conservé ; integer/numeric -> numeric ;
# sinon character (ex. `age` : entier chez les courts, classe lt_18/ge_18 chez les longs -> texte, documenté au méta).
type_commun <- function(classes){
  cl <- unique(classes)
  if(length(cl) == 1) return(cl)
  if(all(cl %in% c("integer", "numeric"))) return("numeric")
  "character"
}
coercer <- function(x, type) switch(type, character = as.character(x), numeric = as.numeric(x), integer = as.integer(x), logical = as.logical(x), x)
modele_schema <- function(...){
  frames <- list(...); noms <- unique(unlist(lapply(frames, names)))
  types <- vapply(noms, function(n) type_commun(unlist(lapply(frames, function(d) if(n %in% names(d)) class(d[[n]])[1]))), character(1))
  m <- tibble::as_tibble(stats::setNames(lapply(noms, function(n){ d <- frames[[which(vapply(frames, function(x) n %in% names(x), logical(1)))[1]]]; coercer(d[[n]][0], types[[n]]) }), noms))
  m[, c("branche", setdiff(names(m), "branche")), drop = FALSE]
}
harmoniser <- function(d, modele){
  for(n in intersect(names(d), names(modele))){ t_m <- class(modele[[n]])[1]; if(class(d[[n]])[1] != t_m) d[[n]] <- coercer(d[[n]], t_m) }
  h <- dplyr::bind_rows(modele, d); h[, names(modele), drop = FALSE]
}
# poids : la colonne de RÉ-ÉCHANTILLONNAGE du livrable (micro-lot « Q74 + poids documenté », journal §24.12) — même note au méta,
# dans VISITE_GUIDEE.md et au README ; le curseur alpha est une décision de l'équipe apprentissage (question ouverte du consortium).
NOTE_POIDS <- paste0("poids = effectif réel du profil dans la base sur le périmètre du catalogue (longs : profil du catalogue ; courts : n du pivot) — ",
                     "la colonne de ré-échantillonnage : le corpus est construit à couverture équitable (quota par DP), l'entraînement peut restituer la ",
                     "distribution réelle en échantillonnant proportionnellement à poids (ou poids^alpha, curseur réalisme / couverture — décision équipe apprentissage) ; ",
                     "numérique, jamais NA sur les deux branches")
# Provenance PAR BRANCHE de type_unite (chantier « type_unite côté courts, via l'habillage », journal §26) : nuance épistémique
# que l'aval doit connaître (règle de substitution des DP imprécis : les UHCD sont exemptés).
NOTE_TYPE_UNITE <- paste0("type_unite : provenance PAR BRANCHE — longs : pivot du profil (PIVOTS_LONGS, tiré du réel avec la graine) ; ",
                          "courts : tiré à l'habillage sur les effectifs réels de la strate, AVEC la tenue admin (modes, mdp : une unité UHCD vient avec les modes ",
                          "observés avec elle), jamais un pivot (PIVOTS_COURTS et la recette id_courts_v1 sont figés) ; campagnes adoptées (courts historiques) : ",
                          "NA assumé — la règle aval par défaut (substituer les DP imprécis) s'y applique ; doctrine UHCD de l'extraction : seuls les séjours entièrement UHCD sont « UHCD »")
# §29 — CHANGEMENT DE CONTRAT pour l'aval : diag2 peut être VIDE.
NOTE_DIAG2_NULLABLE <- paste0("diag2 NULLABLE (changement de contrat, journal §29) : un scénario « Z autonome » n'a pas de pathologie principale — diag2 est VIDE et mdp porte le code Z du motif de ",
                              "prise en charge, seul à rédiger ; mdp = 'DP' signifie que le motif EST le diagnostic principal (diag2) ; mdp = un code Z avec diag2 rempli : prise en charge Z d'une maladie ",
                              "(ex. Z511 + cancer) ; requalif : vide, ou le code Z d'origine d'un séjour requalifié (la maladie a pris le DP, ou le Z94 a pris le mdp d'une surveillance Z08 / Z09) ; ",
                              "das_obligatoire : vide, ou le(s) code(s) imposé(s) en DAS (Z35.x d'une obstétrique requalifiée ; affection relevée au cours d'un bilan préopératoire Z04802), déjà ajouté(s) à diagnostic_associes ; lettre = '0' quand diag2 est vide ; ",
                              "Z IMPOSÉ (guide méthodologique, règle D3 — journal §32) : pour une exploration programmée (mdp = Z04800, Z04801, Z015) diag2 peut porter un SYMPTÔME, celui qui motive l'examen (ex. Z04801 + ronflements), et non une maladie ; ",
                              "pour un bilan préopératoire (mdp = Z04802) diag2 est toujours vide et l'affection éventuelle est dans les DAS ; ",
                              "IDENTIFIANTS des Z autonomes (Q140 actée) : les codes Z d'une même strate partagent UN id_profil (recettes inchangées, diag2 vide) et un recyclage commun au registre — ",
                              "le code Z se lit dans mdp, PAS dans l'identifiant ; hash_das inclut le Z (deux Z d'une même strate ne se confondent jamais)")
FAMILLES_COLONNES <- list(
  identite_livrable = c("branche", "population", "campagne"),
  profil_clinique   = c("sexe", "age", "cage", "cage2"),
  contexte_sejour   = c("mode_hospit", "ghm2", "racine", "duree", "nbda", "type_unite", "prep_sc"),
  diagnostics       = c("diag2", "graine", "diagnostic_associes", "nb_das", "diabete", "diabete_scenario", "hta", "hta_scenario"),
  habillage_admin   = c("mode_entree", "mode_sortie", "mdp", "das_obligatoire", "repli_admin"),   # + das_obligatoire (§29, Q2 actée) : mécanique générique, tirée avec la tenue
  typologie         = c("lettre", "DPEC", "TPEC"),
  tracabilite       = c("id_profil", "id_scenario", "hash_das", "variante", "origine_profil", "id_selection", "variante_debut"),
  audit             = c("poids", "source_ref", "nb_cible", "nb_variantes_demandees", "hash_exclus", "requalif"))   # + requalif (§29 ; Q141 ACTÉE le 2026-12-25, §30 : famille AUDIT — provenance de fabrication, JAMAIS dans un prompt de génération)
# §29 (Q2 actée, arbitrage du 2026-12-24) : notes des deux colonnes nouvelles, écrites au méta du livrable (notes_colonnes).
NOTES_COLONNES_REGLE_Z <- list(
  requalif = "requalif : code Z d'ORIGINE d'un séjour requalifié par la règle mdp / diag2 (le DP codé était ce Z ; la maladie a pris le DP). Colonne d'AUDIT (provenance de fabrication ; Q141 actée), tirée avec la tenue d'habillage au poids réel : JAMAIS dans un prompt de génération (elle décrit le codage d'origine, pas le séjour à rédiger). Vide sinon.",
  das_obligatoire = "das_obligatoire : mécanique générique — code(s) (séparés par une espace) que la tenue d'habillage IMPOSE dans les DAS du scénario (aujourd'hui : le Z35.x d'une obstétrique requalifiée ; l'affection relevée au cours d'un bilan préopératoire Z04802 — guide, règle D3, journal §32). Tirée avec la tenue au poids réel ; chaque code est ajouté à diagnostic_associes à l'habillage s'il n'y est pas (nb_das recalculé, hash_das inchangé : empreinte du jeu TIRÉ). Le code est validé contre le kit AVANT ajout (Q142 actée) : non admis en DAS, il est replié vers son ancêtre codable — la colonne porte alors le code RÉELLEMENT imposé (pour un Z35 le code d'origine reste dans requalif) ; sans ancêtre codable, rien n'est ajouté (compté) et la colonne est vide. Contrôle du livrable : tout das_obligatoire figure dans diagnostic_associes. Vide sinon.")
# Contrôle du livrable (Q2) : lignes portant un das_obligatoire, et lignes où l'un de ses codes MANQUE dans diagnostic_associes.
controle_das_obligatoire <- function(df, col_das = "diagnostic_associes", col_obl = "das_obligatoire"){
  if(!all(c(col_das, col_obl) %in% names(df)) || nrow(df) == 0) return(list(lignes = 0L, manquants = 0L))
  i <- which(!is.na(df[[col_obl]]) & nzchar(trimws(as.character(df[[col_obl]])))); if(length(i) == 0) return(list(lignes = 0L, manquants = 0L))
  das <- split_das(df[[col_das]][i]); obl <- split_das(df[[col_obl]][i])
  list(lignes = length(i), manquants = as.integer(sum(!mapply(function(o, d) all(nettoyer_tokens_das(o) %in% d), obl, das))))
}
familles_colonnes <- function(noms){
  f <- lapply(FAMILLES_COLONNES, function(cols) cols[cols %in% noms]); f <- f[lengths(f) > 0]
  reste <- setdiff(noms, unlist(FAMILLES_COLONNES)); if(length(reste)) f$autres <- reste
  f
}
# Échantillon de revue tiré du livrable unifié : n_courts = round(n × part_courts) lignes de branche "court",
# le reste de branche "long" ; round-robin par CMD dans chaque branche (echantillonner_revue).
echantillonner_livrable <- function(df, n, part_courts, seed){
  n_c <- as.integer(round(n * part_courts)); n_l <- as.integer(n) - n_c
  set.seed(seed);     ec <- echantillonner_revue(df[df$branche == "court", , drop = FALSE] |> dplyr::mutate(cmd = substr(ghm2, 1, 2)), n_c)
  set.seed(seed + 1); el <- echantillonner_revue(df[df$branche == "long",  , drop = FALSE] |> dplyr::mutate(cmd = substr(ghm2, 1, 2)), n_l)
  dplyr::bind_rows(ec, el)
}

# --- I3. Réorganisation SUR PLACE de l'ancien results/ (plan pur) ----------------------------------
# inventaire : data.frame(chemin = chemin relatif à _a_reorganiser/, mtime, taille). Retourne un data.frame
# (source, categorie ∈ reconnu / ignore / inconnu, destination (relative à PATH_RESULTS), action, motif) ; RIEN n'est
# déplacé ici. Anciens noms de refs -> ref_* ; doublons (datés, ou inter-profils exports/exports_diagnostic) : le plus
# récent retenu, les autres « ignoré (doublon) » ; registre -> production/50_registre/ seulement si migrer_registre.
ANCIENS_NOMS_REFS <- c(ref_das_chronique = "ref_das_chronique", distribution_e660 = "ref_distribution_e660", ref_das_aigu = "ref_das_aigu",
                       ref_nb_chroniques = "ref_nb_chroniques", ref_comp_diabete = "ref_comp_diabete", pivots_courts = "ref_pivots_courts",
                       v_admin_courts = "ref_v_admin_courts", v_admin_longs = "ref_v_admin_longs",
                       referentiel_substitution_imprecis = "ref_substitution_imprecis", referentiel_paires_chroniques = "ref_paires_chroniques")
planifier_reorganisation <- function(inventaire, migrer_registre = FALSE){
  stopifnot(all(c("chemin", "mtime") %in% names(inventaire)))
  inv <- inventaire[order(inventaire$chemin, method = "radix"), , drop = FALSE]   # ordre C (déterministe, indépendant de la locale)
  n <- nrow(inv); cat_ <- rep("inconnu", n); dest <- rep(NA_character_, n); action <- rep("arbitrage humain", n); motif <- rep("non reconnu : à arbitrer, jamais déplacé", n)
  ch <- inv$chemin; base <- basename(ch); dir1 <- sub("/.*$", "", ch)
  profil_de <- function(d) ifelse(d == "exports", "production", ifelse(d == "exports_diagnostic", "diagnostic", NA_character_))
  est_export <- grepl("^exports(_diagnostic)?/", ch)
  reste <- ifelse(est_export, sub("^exports(_diagnostic)?/", "", ch), NA_character_)
  poser <- function(i, categorie, destination, act, mot){ cat_[i] <<- categorie; dest[i] <<- destination; action[i] <<- act; motif[i] <<- mot }
  for(i in seq_len(n)){
    if(grepl("^partiels/catalogue_partiel_.*\\.parquet$", ch[i])){ poser(i, "reconnu", "00_partiels/" %+% base[i], "copier", "partiel"); next }
    if(ch[i] == "partiels/partiels_meta.yaml"){ poser(i, "reconnu", "00_partiels/_meta.yaml", "convertir méta", "méta des partiels (clés bloquantes reprises)"); next }
    if(grepl("\\.tmp$", ch[i])){ poser(i, "ignore", NA, "ignorer", "fichier temporaire"); next }
    if(!est_export[i]) next
    r <- reste[i]; b <- base[i]; nom_sans_ext <- sub("\\.parquet$", "", b)
    if(!grepl("/", r) && grepl("\\.parquet$", b) && nom_sans_ext %in% names(ANCIENS_NOMS_REFS)){
      nv <- ANCIENS_NOMS_REFS[[nom_sans_ext]]
      if(nv == "ref_pivots_courts") poser(i, "reconnu", "30_courts/ref_pivots_courts.parquet", "copier + renommer", "le TIRABLE courts (pivots = catalogue des courts, magasin 30_courts)")
      else poser(i, "reconnu", "10_references/" %+% nv %+% ".parquet", "copier + renommer", "référence (ancien nom -> ref_*)")
      next }
    if(grepl("^catalogue_longs_seuil/part_[A-Z" %+% LETTRE_SANS_DIAG %+% "]\\.parquet$", r)){ poser(i, "reconnu", "20_catalogue/catalogue_longs_seuil/" %+% b, "copier", "part du catalogue"); next }
    if(r == "catalogue_longs_seuil/_sidecar.yaml"){ poser(i, "reconnu", "20_catalogue/catalogue_longs_seuil/_meta.yaml", "convertir méta", "sidecar du catalogue -> _meta.yaml (+ clés du magasin depuis catalogue_longs_seuil_meta.yaml)"); next }
    if(r == "catalogue_longs_seuil_meta.yaml"){ poser(i, "reconnu", "20_catalogue/catalogue_longs_seuil_meta.yaml", "copier", "méta du catalogue"); next }
    if(r == "catalogue_longs_seuil.parquet"){ poser(i, "reconnu", "20_catalogue/catalogue_longs_seuil.parquet", "copier", "catalogue monofichier (non partitionné)"); next }
    if(r == "catalogue_longs_seuil.parquet.ancien"){ poser(i, "ignore", NA, "ignorer", "monofichier .ancien (les parts font foi)"); next }
    if(grepl("^chunks/courts_chunk_[0-9]{4}\\.parquet$", r) || r == "chunks/courts_chunks_meta.yaml"){ poser(i, "ignore", NA, "ignorer", "chunks courts de l'ancienne génération (corpus courts FIXE : adopté depuis scenarios_courts_v8_<date>, jamais re-tiré)"); next }
    if(grepl("^scenarios_courts_v8_[0-9]{8}\\.parquet$", r)){ poser(i, "reconnu", "30_courts/scenarios_courts.parquet", "copier + dé-dater", "corpus courts HISTORIQUE (méta scenarios_courts_meta.yaml avec la date d'origine ; adopté en C1 par etape_adopter_campagne)"); next }
    if(r %in% c("diagnostic_apports.csv", "recouvrement.csv")){ poser(i, "reconnu", "90_diagnostics/" %+% b, "copier", "diagnostic partagé"); next }
    if(r == "diagnostic_memoire.csv"){ poser(i, "reconnu", "90_diagnostics/diagnostic_memoire_" %+% profil_de(dir1[i]) %+% ".csv", "copier + renommer", "diagnostic mémoire par profil"); next }
    if(grepl("^registre_tirages/registre_.*\\.parquet$", r)){
      if(dir1[i] != "exports") poser(i, "ignore", NA, "ignorer", "registre hors production (exports_diagnostic)")
      else if(migrer_registre) poser(i, "reconnu", "production/50_registre/registre_tirages/" %+% b, "copier", "registre (migrer_registre = TRUE : les campagnes passées comptent)")
      else poser(i, "ignore", NA, "ignorer", "registre non migré (migrer_registre = FALSE : registre vierge)")
      next
    }
    if(grepl("^(selection_longs|chunks/longs_chunk_|chunks/[^/]+/|habille/|scenarios_longs_tirage_v8_|rapport_v8_|rapport_extraction_v8_|echantillon_revue|top30_das_par_cmd|meta_tirage\\.yaml|selection_longs_effectifs|chunks/longs_chunks_meta)", r)){
      poser(i, "ignore", NA, "ignorer", "transitoire ou ancienne génération (sélection, chunks longs, habillé, corpus, rapports, annexes)"); next
    }
  }
  plan <- data.frame(source = ch, categorie = cat_, destination = dest, action = action, motif = motif, mtime = inv$mtime, stringsAsFactors = FALSE)
  # doublons de destination (datés ou inter-profils) : le plus récent retenu, les autres ignorés
  rec <- which(plan$categorie == "reconnu")
  for(d in unique(plan$destination[rec])){
    idx <- rec[plan$destination[rec] == d]
    if(length(idx) > 1){
      # le plus récent retenu ; à égalité de date, exports/ (production) prime sur exports_diagnostic/, puis l'ordre des noms
      prio <- order(-as.numeric(plan$mtime[idx]), !grepl("^exports/", plan$source[idx]), plan$source[idx], method = "radix")
      garde <- idx[prio[1]]
      for(k in setdiff(idx, garde)){ plan$categorie[k] <- "ignore"; plan$action[k] <- "ignorer"; plan$motif[k] <- "doublon : plus ancien que " %+% plan$source[garde] %+% " (le plus récent est retenu)"; plan$destination[k] <- NA }
    }
  }
  plan
}
imprimer_plan_reorganisation <- function(plan){
  for(cat_ in c("reconnu", "ignore", "inconnu")){
    p <- plan[plan$categorie == cat_, , drop = FALSE]
    cat(sprintf("\n== %s (%d) ==\n", c(reconnu = "1. RECONNUS -> destination", ignore = "2. IGNORÉS volontairement", inconnu = "3. NON RECONNUS (arbitrage humain)")[[cat_]], nrow(p)))
    if(nrow(p) == 0){ cat("   (aucun)\n"); next }
    for(i in seq_len(nrow(p))) cat(sprintf("   %-60s %s%s\n", p$source[i], if(cat_ == "reconnu") "-> " %+% p$destination[i] %+% "  [" %+% p$action[i] %+% "]" else p$motif[i], if(cat_ == "reconnu") "" else ""))
  }
  invisible(plan)
}

## ---- J. Trois niveaux de paramètres : doctrine (config.R) / poste (config_locale.R) / campagne (campagne.R) ----
# La décision d'exploitation d'une campagne ne s'édite plus dans config.R : elle s'écrit dans campagne.R (gitignoré),
# depuis le notebook 02_campagne.Rmd (chunk ouvrir_campagne), et s'active par SCENARIOS_PMSI_SURCHARGE — même mécanique que palier.R.
# Les deux surcharges sont EXCLUSIVES ; la surcharge démo (troisième cas légitime) est hors de cette exclusivité.
PARAMETRES_CAMPAGNE <- c("CAMPAGNE", "NB_CRH_CIBLE", "NB_LIGNES_PAR_DP", "REGISTRE_ACTIF", "PLAFONDS_DPEC", "NB_CRH_CIBLE_COURTS", "RATIO_COURTS", "NB_VARIANTES_ADMIN_LONGS", "NB_VARIANTES_ADMIN_COURTS")
MARQUEUR_CAMPAGNE <- "SURCHARGE_CAMPAGNE_ACTIVE <- TRUE"
MARQUEUR_PALIER   <- "PALIER_ACTIF <- TRUE"
entier_R <- function(x, nom){ if(length(x) != 1 || is.na(x) || x != round(x) || x < 1) stop(nom %+% " : entier >= 1 attendu", call. = FALSE); sprintf("%dL", as.integer(x)) }
contenu_surcharge_campagne <- function(campagne, nb_crh_cible, nb_lignes_par_dp = 1L, registre_actif = TRUE, plafonds_dpec = NULL, nb_crh_cible_courts = NULL, ratio_courts = NULL, nb_variantes_admin = NULL, nb_variantes_admin_courts = NULL){
  if(!is.null(nb_variantes_admin) && length(nb_variantes_admin) != 1) stop("NB_VARIANTES_ADMIN_LONGS : entier >= 1 ou NA attendu", call. = FALSE)
  if(!is.character(campagne) || length(campagne) != 1 || !nzchar(campagne) || grepl("[^A-Za-z0-9_-]", campagne)) stop("CAMPAGNE : identifiant court obligatoire ([A-Za-z0-9_-])", call. = FALSE)
  if(!is.null(ratio_courts) && (!is.numeric(ratio_courts) || length(ratio_courts) != 1 || is.na(ratio_courts) || ratio_courts <= 0)) stop("RATIO_COURTS : nombre > 0 attendu", call. = FALSE)
  c("# campagne.R — DÉCISION D'EXPLOITATION de la campagne (niveau campagne ; gitignoré ; écrit par le chunk ouvrir_campagne de 02_campagne.Rmd).",
    "# Activé par SCENARIOS_PMSI_SURCHARGE ; exclusif du palier (palier.R). Les défauts vivent dans config.R, le poste dans config_locale.R.",
    MARQUEUR_CAMPAGNE,
    "CAMPAGNE <- \"" %+% campagne %+% "\"",
    "NB_CRH_CIBLE <- " %+% entier_R(nb_crh_cible, "NB_CRH_CIBLE"),
    "NB_LIGNES_PAR_DP <- " %+% entier_R(nb_lignes_par_dp, "NB_LIGNES_PAR_DP"),
    "REGISTRE_ACTIF <- " %+% (if(isTRUE(registre_actif)) "TRUE" else "FALSE"),
    if(!is.null(plafonds_dpec)) "PLAFONDS_DPEC <- " %+% paste(deparse(plafonds_dpec), collapse = ""),
    if(!is.null(nb_crh_cible_courts)) "NB_CRH_CIBLE_COURTS <- " %+% entier_R(nb_crh_cible_courts, "NB_CRH_CIBLE_COURTS") %+% "   # budget courts ABSOLU (sinon RATIO_COURTS × volume longs)",
    if(!is.null(ratio_courts)) "RATIO_COURTS <- " %+% format(as.numeric(ratio_courts)) %+% "   # provisoire — à calibrer avec l'équipe apprentissage",
    if(!is.null(nb_variantes_admin)) "NB_VARIANTES_ADMIN_LONGS <- " %+% (if(is.na(nb_variantes_admin)) "NA   # toutes les combinaisons (v7.2)" else entier_R(nb_variantes_admin, "NB_VARIANTES_ADMIN_LONGS") %+% "   # tenues admin par scénario long (N > 1 : id_scenario suffixé -aN)"),
    if(!is.null(nb_variantes_admin_courts)) "NB_VARIANTES_ADMIN_COURTS <- " %+% entier_R(nb_variantes_admin_courts, "NB_VARIANTES_ADMIN_COURTS") %+% "   # tenues admin par scénario court (N > 1 : id_scenario suffixé -aN ; 2 = v7.1.2)")
}
contenu_surcharge_palier <- function(nb_crh_cible = 100000L){
  c("# palier.R — PALIER DE MESURE (budget réduit, hors registre) ; gitignoré ; écrit par le chunk palier_surcharge de 03_outils_maintenance.Rmd.",
    "NB_CRH_CIBLE <- " %+% entier_R(nb_crh_cible, "NB_CRH_CIBLE"), MARQUEUR_PALIER, "REGISTRE_ACTIF <- FALSE   # imposé : un palier n'écrit jamais au registre")
}
# Type d'une surcharge d'après son contenu : "palier", "campagne", "autre" (ex. démo), "aucune" (vide / absente).
type_surcharge <- function(lignes){
  if(is.null(lignes) || length(lignes) == 0) return("aucune")
  l <- sub("#.*$", "", lignes)
  if(any(grepl("^\\s*PALIER_ACTIF\\s*<-\\s*TRUE", l))) return("palier")
  if(any(grepl("^\\s*SURCHARGE_CAMPAGNE_ACTIVE\\s*<-\\s*TRUE", l))) return("campagne")
  "autre"
}
# Exclusivité palier / campagne : écrire l'une alors que l'autre est active -> refus, message disant laquelle retirer et comment.
verifier_exclusivite_surcharges <- function(type_demande, chemin_actif, lignes_actives = NULL){
  type_actif <- type_surcharge(lignes_actives)
  if(type_actif %in% c("aucune", "autre") || type_actif == type_demande) return(list(ok = TRUE, message = NULL))
  autre <- if(type_actif == "palier") "le PALIER (" %+% chemin_actif %+% ")" else "la CAMPAGNE (" %+% chemin_actif %+% ")"
  list(ok = FALSE, message = "surcharge " %+% type_demande %+% " refusée : " %+% autre %+% " est actif. Retirez-le d'abord : " %+%
         (if(type_actif == "palier") "chunk vider_palier (JE_CONFIRME_VIDAGE_PALIER) de 03_outils_maintenance.Rmd, ou Sys.setenv(SCENARIOS_PMSI_SURCHARGE = \"\") puis Restart R"
          else "Sys.setenv(SCENARIOS_PMSI_SURCHARGE = \"\") puis Restart R (campagne.R peut rester : il n'est actif que par SCENARIOS_PMSI_SURCHARGE)") %+% ", puis relancez ce chunk.")
}
# Source de chaque paramètre de campagne : "défaut config" ou "surcharge <type> (<fichier>)" si la surcharge active le définit.
sources_parametres <- function(noms, lignes_surcharge = NULL, chemin = ""){
  type <- type_surcharge(lignes_surcharge); l <- if(is.null(lignes_surcharge)) character(0) else sub("#.*$", "", lignes_surcharge)
  vapply(noms, function(n) if(type != "aucune" && any(grepl("^\\s*" %+% n %+% "\\s*<-", l))) "surcharge " %+% type %+% " (" %+% basename(chemin) %+% ")" else "défaut config", character(1))
}

## ---- K. Chantier « courts en campagnes + habillage robuste » ----
# Décisions actées : les séjours courts ont le MÊME STATUT que les longs dans le corpus (leur traitement diffère — saturation
# des DAS sous-codés en routine — pas leur rôle) ; ils entrent dans l'économie des campagnes (tirage par campagne à
# variantes nouvelles, registre commun, composition pilotée par RATIO_COURTS provisoire) ; les pivots courts SONT le
# catalogue des courts (magasin 30_courts = le tirable) ; habillage admin des longs robuste (nbda retiré des clés, repli
# hiérarchique, jamais de NA silencieux) — défaut trouvé en REVUE CLINIQUE.

# --- K1. Budget courts d'une campagne et répartition sur les pivots -----------------------------
# budget_courts : NB_CRH_CIBLE_COURTS absolu si posé, sinon RATIO_COURTS × volume longs attendu (sélection de la campagne).
budget_courts <- function(nb_cible_courts = NULL, ratio = 1, volume_longs = NULL){
  if(!is.null(nb_cible_courts)) return(list(budget = as.integer(nb_cible_courts), source = "absolu", detail = "NB_CRH_CIBLE_COURTS = " %+% as.integer(nb_cible_courts)))
  if(is.null(volume_longs) || is.na(volume_longs)) stop("budget courts : NB_CRH_CIBLE_COURTS est NULL et le volume longs attendu de la campagne est inconnu (lancez etape_selection_longs() d'abord, ou posez NB_CRH_CIBLE_COURTS dans campagne.R).", call. = FALSE)
  b <- as.integer(round(as.numeric(ratio) * as.numeric(volume_longs)))
  list(budget = b, source = "ratio", detail = sprintf("RATIO_COURTS %s × volume longs attendu %d = %d", format(ratio), as.integer(volume_longs), b))
}
# Répartition du budget sur les pivots AU POIDS (n), plus forts restes ; remise au niveau pivot autorisée (un pivot reçoit
# nb_tirages variantes). Somme == budget ; les pivots à 0 ne sont pas tirés.
repartir_budget_pivots <- function(budget, poids){
  if(length(poids) == 0 || is.na(budget) || budget < 1) return(integer(length(poids)))
  as.integer(repartir_proportionnel(as.integer(budget), as.numeric(poids)))
}
# Colonnes de tirage d'un pivot sous registre : variante_debut (variante_max + 1) et hash_exclus du pivot (id k…), sinon vierge.
pivots_sous_registre <- function(pivots, registre_profil = NULL){
  p <- tibble::as_tibble(pivots); p$id_profil <- id_profil_courts_de(p)
  p$origine_profil <- "vierge"; p$variante_debut <- 1L; p$hash_exclus <- ""
  if(!is.null(registre_profil) && nrow(registre_profil) > 0){
    m <- match(p$id_profil, registre_profil$id_profil); vu <- !is.na(m)
    p$origine_profil[vu] <- "recycle"; p$variante_debut[vu] <- as.integer(registre_profil$variante_max[m[vu]]) + 1L
    p$hash_exclus[vu] <- vapply(registre_profil$hash_das[m[vu]], function(h) paste(unique(h), collapse = " "), character(1))
  }
  p
}

# --- K2. Habillage admin robuste (défaut trouvé en revue clinique : NA durée + modes sur les longs) --------------
# Cause : jointure naturelle sur 7 clés dont l'âge EXACT et nbda, v_admin photographié sur AN_REF seule -> profils du
# catalogue multi-années sans candidat -> NA sur les 4 colonnes apportées, ensemble. Décision : nbda SORT des clés
# (fabrique_v_admin_longs sans nbda) ; repli hiérarchique : (0) strate fine 6 clés -> (1) cage au lieu de l'âge exact ->
# (2) mode_hospit × cage × racine ; tirage au premier niveau non vide, PONDÉRÉ par les effectifs n de la photographie
# (Q70 actée : l'uniforme entre combinaisons distinctes sur-représente les issues rares ; aux replis, n sommés sur les
# strates fusionnées) ; colonne repli_admin (0/1/2) tracée jusqu'au corpus ; tous niveaux vides -> stop NOMINATIF, jamais
# de NA silencieux. La photographie est filtrée sur le périmètre de durée de sa branche (Q72 actée).
# CLES_ADMIN_LONGS (config, doctrine) = niveau 0 ; niveaux de repli dérivés.
NIVEAUX_REPLI_ADMIN <- list(c("mode_hospit", "sexe", "age", "cage", "ghm2", "diag2"), c("mode_hospit", "sexe", "cage", "ghm2", "diag2"), c("mode_hospit", "cage", "racine"))
# d : scénarios ; v_admin : photographie admin avec effectifs n (racine dérivée de ghm2 si absente) ; nb_variantes : N tenues
# admin par scénario tirées SANS remise au poids n parmi les combinaisons de la strate (toutes si moins ; NA = toutes, v7.2) ;
# nb_repli : idem aux niveaux de repli (NULL = aligné sur nb_variantes, 1 si NA ; n sommés sur les strates fusionnées) ;
# cols_apport : colonnes apportées. suffixer_id : pour N > 1, id_scenario suffixé -a2..-aN à partir de la 2e tenue (unicité ;
# aucun suffixe à N = 1 — le registre compte les jeux de DAS, les tenues admin sont un raffinement en dessous).
# Photographie sans colonne n -> stop (magasin à régénérer).
# §29 : das_obligatoires = TRUE -> après l'habillage, les codes de das_obligatoire (Z35.x d'une obstétrique requalifiée) absents
# de diagnostic_associes y sont ajoutés (appliquer_das_obligatoire ; hash_das inchangé : « hash au tiré » ; ik = le kit : code validé
# AVANT ajout, replié vers l'ancêtre codable s'il n'est pas admis en DAS, non ajouté et compté sans ancêtre — Q142 actée). FALSE au re-habillage
# d'un corpus ADOPTÉ (ses DAS ne sont jamais touchés par l'habillage).
habiller_admin <- function(d, v_admin, niveaux = NIVEAUX_REPLI_ADMIN, cols_apport = c(COLS_ADMIN, "duree"), nb_variantes = NA, nb_repli = NULL, etiquette = "longs", suffixer_id = FALSE, das_obligatoires = TRUE, ik = NULL, bilan = NULL){
  d <- tibble::as_tibble(d); v <- tibble::as_tibble(v_admin)
  if(is.null(nb_repli)) nb_repli <- if(is.na(nb_variantes)) 1L else as.integer(nb_variantes)
  if(!"n" %in% names(v)) stop("habiller_admin (" %+% etiquette %+% ") : la photographie admin ne porte pas d'effectifs (colonne n) : magasin 10_references antérieur au micro-lot « v_admin : périmètre de durée + pondération » — régénérer avec FORCER_REFS <- TRUE.", call. = FALSE)
  if(!"racine" %in% names(v) && "ghm2" %in% names(v)) v$racine <- substr(as.character(v$ghm2), 1, 5)
  if(any(vapply(niveaux, function(k) "racine" %in% k, logical(1))) && !"racine" %in% names(d) && "ghm2" %in% names(d)) d$racine <- substr(as.character(d$ghm2), 1, 5)
  manq <- setdiff(cols_apport, names(v)); if(length(manq)) stop("habiller_admin : colonnes apportées absentes de v_admin : " %+% paste(manq, collapse = ", "), call. = FALSE)
  # §29 : requalif / das_obligatoire (COLS_REGLE_Z) sont des attributs du SÉJOUR photographié : ils voyagent AVEC la tenue (au
  # poids réel, comme mdp), dès que la photographie les porte (une photographie antérieure au chantier ne les porte pas).
  cols_apport <- union(cols_apport, intersect(COLS_REGLE_Z, names(v)))
  # §29 : à un niveau de repli SANS diag2, une tenue de séjour « sans diag2 » (Z autonome : mdp = le Z) ne doit habiller que
  # des scénarios sans diag2, et réciproquement (sinon : mdp = 'DP' sur un scénario sans DP, ou un Z autonome posé sur une
  # maladie) : clé dérivée .sans_diag ajoutée à ces niveaux. Sans diag2 vide de part et d'autre, rien ne change.
  # Q1 ACTÉE (arbitrage du 2026-12-24) : le code Z d'un Z autonome est le SUJET du séjour — il est POSÉ à la sélection (mdp_pose)
  # et les tenues candidates sont FILTRÉES sur lui : clé .mdp_pose à TOUS les niveaux (côté tenues : le mdp des séjours sans
  # diag2, vide sinon). Un scénario sans diag2 et sans mdp posé est un défaut de la sélection : arrêt.
  if("diag2" %in% names(v) && "diag2" %in% names(d)){
    v$.mdp_pose <- ifelse(is.na(v$diag2), as.character(v$mdp), NA_character_)
    d$.mdp_pose <- if("mdp_pose" %in% names(d)) ifelse(is.na(d$diag2), as.character(d$mdp_pose), NA_character_) else NA_character_
    if(any(is.na(d$diag2) & is.na(d$.mdp_pose))) stop("habillage " %+% etiquette %+% " : " %+% sum(is.na(d$diag2) & is.na(d$.mdp_pose)) %+% " scénario(s) sans diag2 (Z autonome) et sans mdp posé à la sélection (colonne mdp_pose) : la sélection doit poser le code Z (poser_z_autonomes).", call. = FALSE)
    niveaux <- lapply(niveaux, function(k) c(k, ".mdp_pose"))
  }
  if(nrow(d) == 0){ d$repli_admin <- integer(0); d$.mdp_pose <- NULL; d$mdp_pose <- NULL; for(cc in setdiff(cols_apport, names(d))) d[[cc]] <- v[[cc]][0]; return(d) }
  d$.rid <- seq_len(nrow(d)); restants <- d[, setdiff(names(d), cols_apport), drop = FALSE]; out <- list()
  for(j in seq_along(niveaux)){
    cles <- niveaux[[j]]
    manq <- setdiff(cles, c(names(v), names(restants))); if(length(manq)) stop("habiller_admin : clés absentes au niveau " %+% (j - 1) %+% " : " %+% paste(manq, collapse = ", "), call. = FALSE)
    cand <- v[, c(cles, cols_apport, "n"), drop = FALSE] |> dplyr::summarise(.n_admin = sum(n), .by = dplyr::all_of(c(cles, cols_apport)))   # n sommés sur les strates fusionnées
    h <- dplyr::inner_join(restants, cand, by = cles, relationship = "many-to-many")
    n_var <- if(j == 1) nb_variantes else nb_repli
    if(!is.na(n_var)) h <- h |> dplyr::group_by(.rid) |> dplyr::slice_sample(n = as.integer(n_var), weight_by = .n_admin) |> dplyr::ungroup()
    h$.n_admin <- NULL
    # §29 : à un niveau sans diag2 la tenue vient d'un AUTRE diagnostic — requalif / das_obligatoire (propres au couple DP × DR
    # du séjour photographié) n'y sont pas transportés.
    if(!"diag2" %in% cles && nrow(h) > 0){ autre <- is.na(h$.mdp_pose); for(cc in intersect(COLS_REGLE_Z, names(h))) h[[cc]][autre] <- NA_character_ }   # Z autonome : tenue du MÊME Z, attributs gardés
    h$repli_admin <- as.integer(j - 1L); out[[j]] <- h
    restants <- restants[!restants$.rid %in% h$.rid, , drop = FALSE]
    if(nrow(restants) == 0) break
  }
  if(nrow(restants) > 0){
    cles <- unique(c(setdiff(niveaux[[length(niveaux)]], ".mdp_pose"), "diag2", if(any(!is.na(restants$.mdp_pose))) ".mdp_pose")); ex <- utils::head(unique(restants[, intersect(cles, names(restants)), drop = FALSE]), 10)
    stop("habillage " %+% etiquette %+% " : aucun candidat admin à AUCUN niveau de repli pour " %+% nrow(restants) %+% " scénario(s) — profils (" %+% paste(names(ex), collapse = ", ") %+% ") : " %+%
           paste(apply(as.data.frame(ex), 1, paste, collapse = "/"), collapse = " ; ") %+% ". Jamais de NA silencieux : élargir la photographie v_admin (années) ou les niveaux de repli.", call. = FALSE)
  }
  res <- dplyr::bind_rows(out); res <- res[order(res$.rid), , drop = FALSE]
  if(isTRUE(suffixer_id) && !is.na(nb_variantes) && nb_variantes > 1 && "id_scenario" %in% names(res)){
    k <- stats::ave(seq_len(nrow(res)), res$.rid, FUN = seq_along)
    res$id_scenario <- ifelse(k > 1, paste0(res$id_scenario, "-a", k), res$id_scenario)
  }
  res$.rid <- NULL; res$.mdp_pose <- NULL; res$mdp_pose <- NULL   # le mdp posé est désormais dans mdp (tenue filtrée sur lui)
  if(isTRUE(das_obligatoires)){ ro <- appliquer_das_obligatoire(res, ik); res <- ro$df; if(ro$n_hors_kit > 0) cat(texte_das_obligatoire_kit(ro, etiquette), "\n", sep = "")   # Q142 actée : validé contre le kit AVANT ajout (ik), compté
    if(is.environment(bilan)) bilan$das_obligatoire <- c(ro[COMPTES_DAS_OBLIGATOIRE], list(par_code = par_code_das_obligatoire(ro$replis))) }   # Q152 (§32) : les comptes remontent jusqu'au rapport de finalisation (bilan_regle_z_habillage)
  res
}
# id_scenario sans le suffixe de tenue admin (-aN) : le jeu de DAS, tel qu'inscrit au registre
id_scenario_base <- function(x) sub("-a[0-9]+$", "", as.character(x))
# Contrôle « zéro NA d'habillage » (contrôles §8.2) : nb de lignes avec au moins un NA sur les colonnes apportées, lignes dont la
# durée sort du périmètre de la branche (duree_perimetre, Q72 : plus aucune ligne longue à durée < 3), distribution du repli,
# et multiplication admin (N tenues par scénario : lignes attendues = scénarios × N ; lignes EN TROP = anomalie, strates à
# moins de N combinaisons = information ; NA = toutes les combinaisons, non contrôlé).
controle_habillage <- function(df, cols_apport = c(COLS_ADMIN, "duree"), duree_perimetre = NULL, N = NA){
  cols <- intersect(cols_apport, names(df))
  na_lignes <- if(length(cols) == 0 || nrow(df) == 0) 0L else sum(rowSums(is.na(df[, cols, drop = FALSE])) > 0)
  hors <- if(is.null(duree_perimetre) || !"duree" %in% names(df) || nrow(df) == 0) 0L else sum(!is.na(df$duree) & !(as.numeric(df$duree) %in% as.numeric(duree_perimetre)))
  repli <- if("repli_admin" %in% names(df) && nrow(df) > 0) as.data.frame(table(niveau = df$repli_admin), responseName = "n") else data.frame(niveau = character(0), n = integer(0))
  scen <- if("id_scenario" %in% names(df)) dplyr::n_distinct(id_scenario_base(df$id_scenario)) else NA_integer_
  att <- if(is.na(N) || is.na(scen)) NA_integer_ else as.integer(scen * N)
  list(na_habillage = as.integer(na_lignes), duree_hors_perimetre = as.integer(hors), colonnes = cols, repli = repli, N = N, scenarios = scen, lignes = nrow(df), lignes_attendues = att,
       lignes_hors_multiplication = if(is.na(att)) 0L else as.integer(max(0L, nrow(df) - att)), lignes_manquantes = if(is.na(att)) 0L else as.integer(max(0L, att - nrow(df))))
}
# Unicité de id_scenario dans un livrable (toutes branches, campagnes NOUVELLES : les tenues admin sont suffixées -aN) ;
# les livrables ADOPTÉS (corpus historiques : 2 tenues par scénario court sans suffixe, convention v7.1.2) ne sont pas soumis à ce contrôle.
controle_unicite_ids <- function(ids){ ids <- ids[!is.na(ids)]; as.integer(sum(duplicated(ids))) }   # NA (modes historiques sans identifiant) ignorés

# --- K3. Adoption de C1 (longs + courts historiques, SANS re-tirage) ---------------------------------------------
# Candidats : dossiers ou fichiers scenarios_longs_tirage_v8_<AAAAMMJJ> dans un dossier de recherche ; le choix est
# toujours explicite quand il y a plusieurs candidats (jamais de choix silencieux).
candidats_corpus_longs <- function(dossier){
  if(is.null(dossier) || !dir.exists(dossier)) return(character(0))
  sort(list.files(dossier, pattern = "^scenarios_longs_tirage_v8_[0-9]{8}(\\.parquet)?$", full.names = TRUE))
}
choisir_source_longs <- function(explicite = NULL, candidats = character(0)){
  if(!is.null(explicite)){ if(!file.exists(explicite)) stop("adoption : source longs introuvable : " %+% explicite, call. = FALSE); return(list(source = explicite, message = "source longs (argument explicite) : " %+% explicite)) }
  if(length(candidats) == 0) stop("adoption : aucun corpus longs daté (scenarios_longs_tirage_v8_<AAAAMMJJ>) trouvé ; passez source_longs = \"<chemin>\" explicitement.", call. = FALSE)
  if(length(candidats) > 1) stop("adoption : plusieurs corpus longs datés trouvés, jamais de choix silencieux — passez source_longs = l'un de : " %+% paste(candidats, collapse = " ; "), call. = FALSE)
  list(source = candidats[1], message = "source longs (candidat unique) : " %+% candidats[1])
}
# Longs adoptés : population reconstituée (cage) si absente, DPEC/TPEC si absents (duree = 3 comme le catalogue), id_profil
# (recette id_v1 sur pivots + graine) et hash_das recalculés s'ils manquent, id_scenario = id_profil-variante ; branche "long".
preparer_longs_adoptes <- function(df, campagne, typo = NULL, populations = POPULATIONS){
  d <- tibble::as_tibble(df)
  manq <- setdiff(c(PIVOTS_LONGS, "graine", "variante", "diagnostic_associes"), names(d)); if(length(manq)) stop("adoption longs : colonnes manquantes : " %+% paste(manq, collapse = ", "), call. = FALSE)
  if(!"population" %in% names(d) || all(is.na(d$population))) d$population <- population_de(as.character(d$cage), populations)
  if(!all(c("DPEC", "TPEC") %in% names(d))){ if(is.null(typo)) stop("adoption longs : typologie requise pour DPEC/TPEC", call. = FALSE); d <- typologie_sejour(d, typo, col_age = "age", col_duree = ".aucune", duree_defaut = 3) }
  d$id_profil <- id_profil_de(dplyr::mutate(d, diagnostic_associes = graine)); d$hash_das <- hash_das_de(d$diagnostic_associes)
  d$variante <- as.integer(d$variante); d$id_scenario <- id_scenario_de(d$id_profil, d$variante)
  d$branche <- "long"; d$campagne <- as.character(campagne)
  reg <- registre_depuis_chunks(d[!duplicated(d$id_scenario), , drop = FALSE], campagne, typo = typo)
  list(df = d, registre = reg)
}
# Courts adoptés : ids (recette id_courts_v1), hash, population, DPEC/TPEC (vraie durée, âge tiré) ; branche "court".
preparer_courts_adoptes <- function(df, campagne, typo = NULL, populations = POPULATIONS){
  d <- tibble::as_tibble(df)
  manq <- setdiff(c(PIVOTS_COURTS, "variante", "diagnostic_associes"), names(d)); if(length(manq)) stop("adoption courts : colonnes manquantes : " %+% paste(manq, collapse = ", "), call. = FALSE)
  d$id_profil <- id_profil_courts_de(d); d$hash_das <- hash_das_de(d$diagnostic_associes)
  d$variante <- as.integer(d$variante); d$id_scenario <- id_scenario_de(d$id_profil, d$variante)
  d$population <- population_de(as.character(d$cage), populations)
  if(!all(c("DPEC", "TPEC") %in% names(d)) && !is.null(typo)) d <- typologie_sejour(d, typo, col_age = "age", col_duree = "duree")
  if(!"lettre" %in% names(d)) d$lettre <- lettre_de(d$diag2)
  d$branche <- "court"; d$campagne <- as.character(campagne)
  list(df = d, registre = registre_depuis_courts(d, campagne, typo, populations))
}
# Cohérence livrable / registre d'une campagne adoptée : scénarios distincts par branche du livrable == lignes du registre.
verifier_adoption <- function(df_livrable, registre_lignes){
  b <- c("long", "court")
  liv <- vapply(b, function(x) dplyr::n_distinct(id_scenario_base(df_livrable$id_scenario[df_livrable$branche == x])), integer(1))   # sans le suffixe -aN des tenues admin (longs re-habillés à N > 1, §27)
  reg <- vapply(b, function(x) sum(registre_lignes$branche == x), integer(1))
  list(ok = all(liv == reg), livrable = liv, registre = reg,
       texte = paste(sprintf("%s : livrable %d scénarios distincts / registre %d (%s)", b, liv, reg, ifelse(liv == reg, "égaux", "ÉCART")), collapse = " ; "))
}

## ---- L. Chantier « notebooks par parcours utilisateur » : empreinte de version du code ----
# Empreinte affichée par le chunk `session` de chaque notebook : nombre de fonctions etape_* chargées + hash court (8 hex,
# sha256) de la concaténation des fichiers de code. Pour les déploiements par copie manuelle : le cas réel « notebook à jour
# + etapes.R ancien = fonction inconnue » doit se lire d'un coup d'œil (deux postes à jour affichent la même empreinte ;
# 03_outils_maintenance.Rmd y renvoie). Pure : lit des fichiers, inspecte un environnement, n'écrit rien.
FICHIERS_CODE <- c("config.R", "helpers.R", "etapes.R", "extraction.R", "tirage.R", "utils.R", "referentiels.R", "exclusions.R")
empreinte_version <- function(racine, fichiers = FICHIERS_CODE, env = globalenv()){
  chemins <- file.path(racine, fichiers); presents <- file.exists(chemins)
  contenu <- unlist(lapply(chemins[presents], readLines, warn = FALSE), use.names = FALSE)
  hash <- if(length(contenu)) substr(sha256_vec(paste(contenu, collapse = "\n")), 1, 8) else NA_character_
  noms <- sort(grep("^etape_", ls(env), value = TRUE)); noms <- noms[vapply(noms, function(n) is.function(get(n, envir = env, inherits = FALSE)), logical(1))]
  list(hash = hash, nb_etapes = length(noms), etapes = noms, fichiers = fichiers[presents], manquants = fichiers[!presents],
       texte = sprintf("code : empreinte %s (%d fichiers%s) ; %d fonctions etape_* chargées", hash, sum(presents),
                       if(any(!presents)) " ; ABSENTS : " %+% paste(fichiers[!presents], collapse = ", ") else "", length(noms)))
}

## ---- M. Chantier « doctrine kit courant + adoption réparée » (journal §27) ----
# Doctrine : plus AUCUN code hors du kit ATIH courant dans les campagnes nouvelles. Le kit (liste des codes codables, livraison
# recode-icd) est une référence IMPORTÉE — fournie par un autre projet, pas extraite de la base (premier usage de ce type de
# référence ; la CCAM suivra) : 10_references/ref_codes_kit.parquet + ref_codes_kit_meta.yaml (provenance). Il sert à quatre
# endroits, jamais sur les graines ni sur le catalogue (les identifiants ne bougent pas) : (1) le filtre des références qui
# FOURNISSENT des codes aux tirages ; (2) les cibles de la conversion E669 ; (3) l'exclusion à la sélection des profils (et des
# pivots courts) dont le DP est interdit ; (4) les contrôles « zéro code hors kit » du livrable.

# --- M1. Référence importée ref_codes_kit : lecture du CSV, validation, index -------------------------------------
COLONNES_KIT <- c("code_atih", "code", "libelle", "codable_mco", "statut_mco", "interdit_dp", "interdit_dr", "interdit_das", "millesime_kit", "version_livraison")
# Clé de jointure avec les codes de la base : code_atih (format PMSI, sans point : E1100 ; la colonne `code` porte le point, E11.00).
# Normalisation défensive des deux côtés : majuscules, tout caractère hors [A-Z0-9+] retiré (le kit 2025 porte 360 codes à extension « + »).
normaliser_code_kit <- function(x) gsub("[^A-Z0-9+]", "", toupper(as.character(x)))
booleen_kit <- function(x){
  if(is.logical(x)) return(x)
  v <- tolower(trimws(as.character(x))); r <- rep(NA, length(v))
  r[v %in% c("true", "t", "1", "vrai", "oui")] <- TRUE; r[v %in% c("false", "f", "0", "faux", "non")] <- FALSE
  r
}
lire_csv_kit <- function(chemin_csv){
  if(length(chemin_csv) != 1 || is.na(chemin_csv) || !file.exists(chemin_csv)) stop("importer_codes_kit : fichier introuvable : " %+% paste(chemin_csv, collapse = "") %+% " (attendu : le codes.csv de la livraison recode-icd).", call. = FALSE)
  utils::read.csv(chemin_csv, colClasses = "character", fileEncoding = "UTF-8", check.names = FALSE, na.strings = character(0), stringsAsFactors = FALSE)
}
# Validation et mise en forme : colonnes attendues, drapeaux booléens, clé unique, UNE provenance (millésime, livraison).
# Retourne list(kit = tibble, meta = provenance pour ref_codes_kit_meta.yaml).
preparer_kit <- function(df, chemin_source = NA_character_){
  manq <- setdiff(COLONNES_KIT, names(df)); if(length(manq)) stop("kit : colonnes manquantes dans le CSV : " %+% paste(manq, collapse = ", ") %+% " (attendues : " %+% paste(COLONNES_KIT, collapse = ", ") %+% ").", call. = FALSE)
  if(nrow(df) == 0) stop("kit : le CSV ne contient aucun code.", call. = FALSE)
  k <- tibble::as_tibble(df[, COLONNES_KIT, drop = FALSE])
  k$code_atih <- normaliser_code_kit(k$code_atih)
  for(cc in c("codable_mco", "interdit_dp", "interdit_dr", "interdit_das")){
    b <- booleen_kit(k[[cc]]); if(anyNA(b)) stop("kit : colonne " %+% cc %+% " : valeurs non booléennes (true / false attendus), ex. " %+% paste(utils::head(unique(as.character(k[[cc]])[is.na(b)]), 3), collapse = ", "), call. = FALSE)
    k[[cc]] <- b
  }
  if(any(!nzchar(k$code_atih))) stop("kit : code_atih vide sur " %+% sum(!nzchar(k$code_atih)) %+% " ligne(s).", call. = FALSE)
  if(anyDuplicated(k$code_atih)) stop("kit : code_atih dupliqué (clé de jointure) : " %+% paste(utils::head(unique(k$code_atih[duplicated(k$code_atih)]), 5), collapse = ", "), call. = FALSE)
  mil <- unique(as.character(k$millesime_kit)); ver <- unique(as.character(k$version_livraison))
  if(length(mil) != 1 || length(ver) != 1 || !nzchar(mil) || !nzchar(ver)) stop("kit : une seule provenance attendue (millesime_kit : " %+% paste(mil, collapse = ",") %+% " ; version_livraison : " %+% paste(ver, collapse = ",") %+% ").", call. = FALSE)
  k$millesime_kit <- as.character(k$millesime_kit); k$version_livraison <- as.character(k$version_livraison)
  list(kit = k, meta = list(reference = "ref_codes_kit", type = "importee", statut = "exportable",
                            millesime_kit = mil, version_livraison = ver, date_import = as.character(Sys.Date()), chemin_source = as.character(chemin_source),
                            colonne_jointure = "code_atih", n_codes = nrow(k), n_codables_mco = sum(k$codable_mco), n_interdit_dp = sum(k$interdit_dp), n_interdit_dr = sum(k$interdit_dr),
                            n_interdit_das = sum(k$interdit_das), statuts_mco = as.list(table(k$statut_mco)),
                            note = "référence IMPORTÉE (fournie par la livraison recode-icd, pas extraite de la base) ; données ATIH publiques ; le CSV source n'est pas versionné dans le dépôt"))
}
# Index du kit : trois ensembles de codes (présents, admis en DAS, admis en DP) + provenance. Admis en DAS = présent, codable_mco,
# non interdit_das ; admis en DP = présent, codable_mco, non interdit_dp.
indexer_kit <- function(kit){
  k <- as.data.frame(kit); code <- normaliser_code_kit(k$code_atih); cod <- booleen_kit(k$codable_mco)
  structure(list(codes = code, codables = code[cod], das_ok = code[cod & !booleen_kit(k$interdit_das)], dp_ok = code[cod & !booleen_kit(k$interdit_dp)],
                 millesime_kit = as.character(k$millesime_kit[1]), version_livraison = as.character(k$version_livraison[1]), n = nrow(k)), class = c("index_kit", "list"))
}
das_admis_kit <- function(codes, ik, exempts = character(0)){ codes <- as.character(codes); codes %in% ik$das_ok | codes %in% exempts }
# §29 (diag2 nullable) : un DP VIDE (Z autonome) n'a rien à contrôler côté DP — admis ; c'est son mdp (le Z) qui se valide contre le kit.
dp_admis_kit  <- function(codes, ik){ codes <- as.character(codes); is.na(codes) | codes %in% ik$dp_ok }
# Motif du rejet d'un code (NA = admis) : « absent du kit » (supprimé sans trace, ex. M1426), « non codable » (père interdit,
# supprimé listé), « interdit en DAS » / « interdit en DP ».
motif_das_kit <- function(codes, ik){ codes <- as.character(codes)
  ifelse(codes %in% ik$das_ok, NA_character_, ifelse(!codes %in% ik$codes, "absent du kit", ifelse(!codes %in% ik$codables, "non codable", "interdit en DAS"))) }
motif_dp_kit <- function(codes, ik){ codes <- as.character(codes)
  ifelse(is.na(codes) | codes %in% ik$dp_ok, NA_character_, ifelse(!codes %in% ik$codes, "absent du kit", ifelse(!codes %in% ik$codables, "non codable", "interdit en DP"))) }

# --- M2. Filtre des références qui FOURNISSENT des codes aux tirages (complétion des longs, saturation des courts) ---
# filtrer_ref_kit : retire toute ligne dont un code (colonnes cols_code) est absent du kit, non codable ou interdit en DAS.
# exempts : les néo-codes diabète (E10 / E11i / E11ni) des références — des marqueurs internes, rétro-codés en codes réels au
# tirage, jamais des codes du livrable. AUCUN filtre sur les colonnes de STRATE (diag2 des références : une clé qui doit
# épouser le catalogue, intact). Retourne list(df, exclus = tibble(code, motif, lignes, effectif) trié par effectif décroissant,
# codes_exclus, lignes_exclues, effectif_exclu).
filtrer_ref_kit <- function(df, cols_code, ik, col_n, exempts = character(0)){
  garde <- rep(TRUE, nrow(df)); ex <- NULL
  for(cc in cols_code){
    adm <- das_admis_kit(df[[cc]], ik, exempts); garde <- garde & adm
    if(any(!adm)) ex <- dplyr::bind_rows(ex, tibble::tibble(code = as.character(df[[cc]][!adm]), effectif = as.numeric(df[[col_n]][!adm])))
  }
  exclus <- if(is.null(ex)) tibble::tibble(code = character(0), motif = character(0), lignes = integer(0), effectif = numeric(0)) else
    ex |> dplyr::summarise(lignes = dplyr::n(), effectif = sum(effectif), .by = code) |> dplyr::mutate(motif = motif_das_kit(code, ik)) |>
      dplyr::arrange(dplyr::desc(effectif), code) |> dplyr::select(code, motif, lignes, effectif)
  list(df = df[garde, , drop = FALSE], exclus = exclus, codes_exclus = nrow(exclus), lignes_exclues = as.integer(sum(!garde)), effectif_exclu = sum(as.numeric(df[[col_n]][!garde])))
}
# ref_comp_diabete ne porte pas de codes mais les ENGENDRE : (néo-code, complication) -> code réel par retro_code_diabete (E10x,
# E11x0, E11x8 ; complication 8 -> 9 comme au tirage). Une ligne dont le code engendré est hors kit est retirée.
filtrer_comp_diabete_kit <- function(df, ik){
  comp <- as.character(df$comp); comp[!is.na(comp) & comp == "8"] <- "9"
  d <- df; d$.code <- retro_code_diabete(as.character(df$diabete), comp); d$.code[is.na(d$.code)] <- "E10"   # néo-code inconnu : ligne conservée (exempt)
  r <- filtrer_ref_kit(d, ".code", ik, "nb", exempts = "E10"); r$df$.code <- NULL
  r
}
# Compte rendu d'un filtre : la ligne imprimée (« N codes exclus par la doctrine kit : <les 10 premiers avec effectifs> ») et
# l'entrée consignée au méta du magasin des références (par référence filtrée).
texte_exclus_kit <- function(nom, r, n_max = 10){
  if(r$codes_exclus == 0) return(sprintf("  %s : 0 code exclu par la doctrine kit", nom))
  sprintf("  %s : %d codes exclus par la doctrine kit (%d lignes, effectif %s) : %s%s", nom, r$codes_exclus, r$lignes_exclues, format(r$effectif_exclu, big.mark = " "),
          paste(sprintf("%s (%s, %s)", utils::head(r$exclus$code, n_max), format(utils::head(r$exclus$effectif, n_max), trim = TRUE), utils::head(r$exclus$motif, n_max)), collapse = " ; "),
          if(r$codes_exclus > n_max) " ; …" else "")
}
resume_exclus_kit <- function(r, n_max = 10) list(codes_exclus = as.integer(r$codes_exclus), lignes_exclues = as.integer(r$lignes_exclues), effectif_exclu = as.numeric(r$effectif_exclu),
  premiers = if(r$codes_exclus == 0) list() else as.list(stats::setNames(as.numeric(utils::head(r$exclus$effectif, n_max)), utils::head(r$exclus$code, n_max))),
  motifs = if(r$codes_exclus == 0) list() else as.list(table(r$exclus$motif)))
# Codes de doctrine (astérisques du diabète, codes_diabete.yaml) : une « autre pourvoyeuse de codes » — même filtre, au chargement du contexte.
filtrer_codes_diab_kit <- function(codes_diab, ik){
  adm <- das_admis_kit(codes_diab$code, ik)
  list(codes_diab = codes_diab[adm, , drop = FALSE], exclus = as.character(codes_diab$code[!adm]))
}

# Graine hors kit (Q98 actée, §27.15) : un profil long dont la GRAINE porte un code absent du kit, non codable ou interdit en
# DAS n'est pas sélectionné (même doctrine que les DP interdits : exclusion à la lecture, catalogue intact). La graine vide
# (texte "NA") n'est pas un code : elle est admise. graine_admise_kit : logique par ligne ; codes_graine_hors_kit : occurrences.
graine_admise_kit <- function(graines, ik){
  g <- as.character(graines); u <- unique(g)
  if(length(g) == 0) return(logical(0))   # split_das ne supporte pas le vecteur vide (ifelse -> logical(0))
  ok_u <- vapply(split_das(u), function(v){ v <- nettoyer_tokens_das(v); length(v) == 0 || all(v %in% ik$das_ok) }, logical(1), USE.NAMES = FALSE)
  ok_u[match(g, u)]
}
codes_graine_hors_kit <- function(graines, ik){
  if(length(graines) == 0) return(stats::setNames(integer(0), character(0)))
  tok <- nettoyer_tokens_das(unlist(split_das(graines), use.names = FALSE)); tok <- tok[!tok %in% ik$das_ok]
  if(length(tok) == 0) return(stats::setNames(integer(0), character(0)))
  t <- table(tok); t <- t[order(-as.integer(t), names(t))]; stats::setNames(as.integer(t), names(t))
}
additionner_codes <- function(a, b){ n <- union(names(a), names(b)); if(length(n) == 0) return(stats::setNames(integer(0), character(0)))
  r <- stats::setNames(integer(length(n)), n); r[names(a)] <- r[names(a)] + as.integer(a); r[names(b)] <- r[names(b)] + as.integer(b); r[order(-r, names(r))] }
exclure_dp_interdits <- function(d, ik){
  adm <- dp_admis_kit(d$diag2, ik)
  # Q98 actée (§27.15) : même doctrine pour la GRAINE des profils longs (colonne diagnostic_associes du catalogue) — un code
  # absent du kit, non codable ou interdit en DAS dans la graine écarte le profil. Les pivots courts n'ont pas de graine
  # (ni colonne diagnostic_associes) : la garde y est sans objet, et n_graine vaut 0.
  adm_g <- if("diagnostic_associes" %in% names(d)) graine_admise_kit(d$diagnostic_associes, ik) else rep(TRUE, nrow(d))
  ex_g <- adm & !adm_g
  list(d = d[adm & adm_g, , drop = FALSE], n = as.integer(sum(!adm)), codes = sort(unique(as.character(d$diag2[!adm]))),
       n_graine = as.integer(sum(ex_g)), codes_graine = if(any(ex_g)) codes_graine_hors_kit(d$diagnostic_associes[ex_g], ik) else stats::setNames(integer(0), character(0)))
}
texte_graine_hors_kit <- function(n, codes) sprintf("%d profils exclus : doctrine kit, graine hors kit%s", n, if(n > 0) " (" %+% paste(sprintf("%s = %d", utils::head(names(codes), 20), utils::head(codes, 20)), collapse = ", ") %+% (if(length(codes) > 20) ", …" else "") %+% " ; occurrences dans les graines exclues)" else "")
# Légende de « M scénarios potentiels » (Q107 actée) : écrite au rapport et aux métas pour que le chiffre ne soit jamais mal lu.
LEGENDE_SCENARIOS_POTENTIELS <- "M scénarios potentiels = ce que la campagne aurait attribué aux exclus pour DP interdit — longs quota_dp_fixe : somme, sur les couples (population, DP exclu), du quota X de la population ; quota_dp : nombre de DP exclus × quota par DP ; catalogue_complet : profils exclus × variantes ; courts : part du budget que les pivots exclus auraient reçue au poids. Ce n'est PAS un nombre de scénarios perdus : le budget est redistribué aux DP admis."

# --- M3. Cibles de la conversion E669 alignées sur le kit ------------------------------------------------------------
# Les cibles ne sont plus figées : ce sont les E660x admis en DAS au kit courant (kit 2025 : E6603..E6609 ; E6600..E6602 supprimés).
cibles_e660_kit <- function(ik) sort(unique(grep("^E660.", ik$das_ok, value = TRUE)), method = "radix")

# --- M4. Le token « NA » dans diagnostic_associes --------------------------------------------------------------------
# Bug d'assemblage trouvé par l'audit : un profil à graine vide collait le NA de R comme TEXTE dans diagnostic_associes.
# nettoyer_tokens_das : filtre des tokens NA, "NA" et vides AVANT le paste (les deux branches, tirage et adoption).
# Les graines restent telles quelles dans le catalogue et les pivots : aucun identifiant ne bouge.
nettoyer_tokens_das <- function(v){ v <- as.character(v); v[!is.na(v) & nzchar(v) & v != "NA"] }
nettoyer_das_colle <- function(x){
  r <- vapply(split_das(x), function(v) paste(nettoyer_tokens_das(v), collapse = " "), character(1), USE.NAMES = FALSE)
  r[is.na(x)] <- NA_character_
  r
}

# --- M5. Contrôles « zéro code hors kit » du livrable (contrôles §8.2, les deux branches) ---------------------------
# (a) tout DP (diag2) est codable et non interdit en DP ; (b) tout DAS est codable et non interdit en DAS ; (c) aucun token
# non-code (motif MOTIF_CODE_DAS). par_code chiffre les restes ; dont_graine = tokens hors kit PORTÉS PAR LA GRAINE du scénario
# (longs : la graine n'est jamais filtrée — décision utilisateur du 2026-12-03 : aucune action, les restes sont comptés).
# §29 (diag2 nullable) : (a) ne porte que sur les DP REMPLIS ; (d) le mdp, quand il est un code (≠ MDP_SANS_CODE : le Z d'un
# séjour à DP en Z, seul pour un Z autonome), se valide LUI contre le kit, comme un DP (mdp_hors_kit, position « MDP »).
controle_kit <- function(df, ik, motif = MOTIF_CODE_DAS, col_dp = "diag2", col_das = "diagnostic_associes", col_graine = "graine", col_mdp = "mdp"){
  vide <- tibble::tibble(position = character(0), code = character(0), motif = character(0), n = integer(0), dont_graine = integer(0))
  res <- list(lignes = nrow(df), dp_hors_kit = 0L, das_hors_kit = 0L, tokens_non_code = 0L, das_hors_kit_graine = 0L, mdp_hors_kit = 0L, dp_vides = 0L, das_obligatoire_manquants = 0L, par_code = vide)
  if(nrow(df) == 0) return(res)
  res$das_obligatoire_manquants <- controle_das_obligatoire(df, col_das)$manquants   # §29 (Q2) : tout das_obligatoire figure dans diagnostic_associes
  pc <- NULL
  if(col_dp %in% names(df)){
    dp <- as.character(df[[col_dp]]); m <- motif_dp_kit(dp, ik); res$dp_hors_kit <- as.integer(sum(!is.na(m))); res$dp_vides <- as.integer(sum(is.na(dp)))
    if(any(!is.na(m))) pc <- tibble::tibble(position = "DP", code = dp[!is.na(m)], motif = m[!is.na(m)], graine = FALSE)
  }
  if(col_mdp %in% names(df)){
    mdp <- as.character(df[[col_mdp]]); code <- !is.na(mdp) & mdp != MDP_SANS_CODE; m <- rep(NA_character_, length(mdp)); m[code] <- motif_dp_kit(mdp[code], ik); res$mdp_hors_kit <- as.integer(sum(!is.na(m)))
    if(any(!is.na(m))) pc <- dplyr::bind_rows(pc, tibble::tibble(position = "MDP", code = mdp[!is.na(m)], motif = m[!is.na(m)], graine = FALSE))
  }
  if(col_das %in% names(df)){
    das <- split_das(df[[col_das]]); tok <- unlist(das, use.names = FALSE)
    if(length(tok) > 0){
      ligne <- rep(seq_len(nrow(df)), lengths(das))
      m <- motif_das_kit(tok, ik); non_code <- !grepl(motif, tok); m[non_code] <- "token non-code"
      en_graine <- rep(FALSE, length(tok))
      if(col_graine %in% names(df)){ g <- split_das(df[[col_graine]]); en_graine <- paste(ligne, tok, sep = "\r") %in% paste(rep(seq_len(nrow(df)), lengths(g)), unlist(g, use.names = FALSE), sep = "\r") }
      ko <- !is.na(m)
      res$tokens_non_code <- as.integer(sum(non_code)); res$das_hors_kit <- as.integer(sum(ko & !non_code)); res$das_hors_kit_graine <- as.integer(sum(ko & !non_code & en_graine))
      if(any(ko)) pc <- dplyr::bind_rows(pc, tibble::tibble(position = "DAS", code = tok[ko], motif = m[ko], graine = en_graine[ko]))
    }
  }
  if(!is.null(pc)) res$par_code <- pc |> dplyr::summarise(n = dplyr::n(), dont_graine = sum(graine), .by = c(position, code, motif)) |> dplyr::arrange(position, dplyr::desc(n), code)
  res
}
fusionner_controles_kit <- function(liste){
  liste <- liste[!vapply(liste, is.null, logical(1))]
  if(length(liste) == 0) return(controle_kit(data.frame(), NULL))
  r <- list(); for(k in c("lignes", "dp_hors_kit", "das_hors_kit", "tokens_non_code", "das_hors_kit_graine", "mdp_hors_kit", "dp_vides", "das_obligatoire_manquants")) r[[k]] <- as.integer(sum(vapply(liste, function(x) as.integer(if(is.null(x[[k]])) 0L else x[[k]]), integer(1))))
  pc <- dplyr::bind_rows(lapply(liste, function(x) x$par_code))
  r$par_code <- if(nrow(pc) == 0) pc else pc |> dplyr::summarise(n = sum(n), dont_graine = sum(dont_graine), .by = c(position, code, motif)) |> dplyr::arrange(position, dplyr::desc(n), code)
  r
}
anomalies_kit <- function(ck) as.integer(ck$dp_hors_kit + ck$das_hors_kit + ck$tokens_non_code + (if(is.null(ck$mdp_hors_kit)) 0L else ck$mdp_hors_kit) + (if(is.null(ck$das_obligatoire_manquants)) 0L else ck$das_obligatoire_manquants))   # §29 : + mdp en code hors kit, + das_obligatoire absent des DAS
ligne_controle_kit <- function(nom, ck, informatif = FALSE){
  a <- anomalies_kit(ck)
  sprintf("%-16s dp_hors_kit = %d ; das_hors_kit = %d (dont portés par la graine = %d) ; tokens_non_code = %d ; mdp_hors_kit = %d ; das_obligatoire manquants = %d ; DP vides (Z autonomes) = %d%s", nom, ck$dp_hors_kit, ck$das_hors_kit, ck$das_hors_kit_graine, ck$tokens_non_code,
          if(is.null(ck$mdp_hors_kit)) 0L else ck$mdp_hors_kit, if(is.null(ck$das_obligatoire_manquants)) 0L else ck$das_obligatoire_manquants, if(is.null(ck$dp_vides)) 0L else ck$dp_vides,
          if(a > 0) (if(informatif) "  (informatif : corpus historique)" else "  <- ANOMALIE") else "")
}
meta_controle_kit <- function(ck, n_max = 50) list(dp_hors_kit = ck$dp_hors_kit, das_hors_kit = ck$das_hors_kit, das_hors_kit_graine = ck$das_hors_kit_graine, tokens_non_code = ck$tokens_non_code,
  mdp_hors_kit = if(is.null(ck$mdp_hors_kit)) 0L else ck$mdp_hors_kit, dp_vides = if(is.null(ck$dp_vides)) 0L else ck$dp_vides, das_obligatoire_manquants = if(is.null(ck$das_obligatoire_manquants)) 0L else ck$das_obligatoire_manquants,
  par_code = if(nrow(ck$par_code) == 0) list() else lapply(seq_len(min(nrow(ck$par_code), n_max)), function(i) as.list(ck$par_code[i, ])))

# --- M7. Adoption : REPLI des DAS hors kit vers l'ancêtre codable (micro-lot « repli des codes hors kit », journal §28) ---
# Doctrine « livrable au kit, hash au tiré » : le filtre des références (M2) ne protège que les tirages FUTURS ; un corpus
# adopté porte encore les DAS tirés avant la doctrine kit (C1 : M1426 / M1427 / M1467, supprimés du kit 2025). À l'adoption,
# tout DAS absent du kit, non codable ou interdit en DAS est REMPLACÉ par son ancêtre codable le plus proche — troncature
# successive du code (un caractère à la fois, jusqu'à la catégorie à 3 caractères) jusqu'à un code admis en DAS (codable_mco et
# non interdit_das : l'ensemble das_ok de l'index ; la même relation que descendants_codables de recode-icd, lue du fils vers
# le père). hash_das, id_profil, id_scenario, variante, graine et registre ne sont JAMAIS recalculés : ils portent sur les DAS
# tels que tirés (même doctrine que le token « NA », M4). Le DP n'est pas substitué (c'est un pivot : l'identité du profil).
ancetre_codable_kit <- function(codes, ik, longueur_min = 3L){
  p <- as.character(codes); r <- rep(NA_character_, length(p))
  actif <- !is.na(p) & nchar(p) > longueur_min
  while(any(actif)){
    p[actif] <- substr(p[actif], 1L, nchar(p[actif]) - 1L)
    trouve <- actif & p %in% ik$das_ok
    r[trouve] <- p[trouve]
    actif <- actif & !trouve & nchar(p) > longueur_min
  }
  r
}
# replier_das_kit(x, ik) : x = diagnostic_associes collés (tokens « NA » déjà retirés). Par ligne, dans l'ordre des tokens :
#   - ancêtre codable absent de la liste      -> le code est REMPLACÉ à sa place (ordre conservé) ;
#   - ancêtre codable déjà dans la liste      -> DÉDUP : le code disparaît (le père y est déjà — ou vient d'y entrer par un
#                                                repli précédent de la même ligne : M1426 M1427 -> M142 une seule fois) ;
#   - aucun ancêtre codable                   -> le code est RETIRÉ, compté à part.
# Les tokens qui ne sont pas des codes (motif) ne sont pas touchés : ils relèvent du contrôle « tokens non-code ».
# Retourne list(das, table = tibble(code, repli, motif, n_remplaces, n_dedupliques, n_retires), n_remplaces, n_dedupliques,
# n_retires, lignes_modifiees).
replier_das_kit <- function(x, ik, motif = MOTIF_CODE_DAS){
  vide <- tibble::tibble(code = character(0), repli = character(0), motif = character(0), n_remplaces = integer(0), n_dedupliques = integer(0), n_retires = integer(0))
  res <- list(das = as.character(x), table = vide, n_remplaces = 0L, n_dedupliques = 0L, n_retires = 0L, lignes_modifiees = 0L)
  if(length(x) == 0) return(res)
  das <- split_das(x); tok <- unlist(das, use.names = FALSE)
  if(length(tok) == 0) return(res)
  ligne <- rep(seq_along(das), lengths(das))
  hors <- grepl(motif, tok) & !tok %in% ik$das_ok
  if(!any(hors)) return(res)
  u <- unique(tok[hors]); anc <- stats::setNames(ancetre_codable_kit(u, ik), u)
  lignes <- unique(ligne[hors]); jr <- vector("list", length(lignes))
  for(k in seq_along(lignes)){
    v <- das[[lignes[k]]]; garde <- rep(TRUE, length(v)); pos <- which(v %in% u); sort_ <- character(length(pos)); code0 <- v[pos]
    for(q in seq_along(pos)){
      j <- pos[q]; a <- anc[[v[j]]]
      if(is.na(a)){ garde[j] <- FALSE; sort_[q] <- "retire" }
      else if(a %in% v[garde & seq_along(v) != j]){ garde[j] <- FALSE; sort_[q] <- "deduplique" }
      else { v[j] <- a; sort_[q] <- "remplace" }
    }
    res$das[lignes[k]] <- paste(v[garde], collapse = " ")
    jr[[k]] <- tibble::tibble(code = code0, repli = unname(anc[code0]), sort = sort_)
  }
  jr <- dplyr::bind_rows(jr)
  res$table <- jr |> dplyr::summarise(n_remplaces = sum(sort == "remplace"), n_dedupliques = sum(sort == "deduplique"), n_retires = sum(sort == "retire"), .by = c(code, repli)) |>
    dplyr::mutate(motif = motif_das_kit(code, ik)) |> dplyr::arrange(dplyr::desc(n_remplaces + n_dedupliques + n_retires), code) |>
    dplyr::select(code, repli, motif, n_remplaces, n_dedupliques, n_retires)
  res$n_remplaces <- as.integer(sum(res$table$n_remplaces)); res$n_dedupliques <- as.integer(sum(res$table$n_dedupliques)); res$n_retires <- as.integer(sum(res$table$n_retires))
  res$lignes_modifiees <- length(lignes)
  res
}
# Compte rendu d'un repli : lignes du rapport d'adoption (une ligne de synthèse + la table code -> repli) et entrée du méta.
lignes_repli_das <- function(nom, rp, n_max = 200){
  c(sprintf("%-16s DAS hors kit repliés : remplacés par l'ancêtre codable = %d ; dédupliqués (ancêtre déjà dans la liste) = %d ; retirés faute d'ancêtre codable = %d ; lignes modifiées = %d",
            nom, rp$n_remplaces, rp$n_dedupliques, rp$n_retires, rp$lignes_modifiees),
    if(nrow(rp$table) > 0) sprintf("   %-8s -> %-8s (%s) : remplacés = %d ; dédupliqués = %d ; retirés = %d", utils::head(rp$table$code, n_max), ifelse(is.na(utils::head(rp$table$repli, n_max)), "(aucun)", utils::head(rp$table$repli, n_max)),
                                   utils::head(rp$table$motif, n_max), utils::head(rp$table$n_remplaces, n_max), utils::head(rp$table$n_dedupliques, n_max), utils::head(rp$table$n_retires, n_max)),
    if(nrow(rp$table) > n_max) sprintf("   … (%d codes de plus)", nrow(rp$table) - n_max))
}
meta_repli_das <- function(rp, n_max = 200) list(n_remplaces = rp$n_remplaces, n_dedupliques = rp$n_dedupliques, n_retires = rp$n_retires, lignes_modifiees = as.integer(rp$lignes_modifiees),
  table = if(nrow(rp$table) == 0) list() else lapply(seq_len(min(nrow(rp$table), n_max)), function(i) as.list(rp$table[i, ])))
# nb_das du livrable adopté : le nombre de DAS de la liste LIVRÉE (après retrait des tokens « NA » et repli). Colonne absente ->
# rien. Retourne list(df, n_modifiees).
recalculer_nb_das <- function(df){
  if(!"nb_das" %in% names(df) || !"diagnostic_associes" %in% names(df)) return(list(df = df, n_modifiees = 0L))
  nv <- lengths(split_das(df$diagnostic_associes)); av <- suppressWarnings(as.integer(df$nb_das))
  n <- as.integer(sum(is.na(av) | av != nv))
  df$nb_das <- if(is.integer(df$nb_das)) as.integer(nv) else methods::as(nv, class(df$nb_das)[1])
  list(df = df, n_modifiees = n)
}
# Empreinte des codes de doctrine du diabète (codes_diabete.yaml lu par lire_codes_diabete : couples chemin / code) — clé du
# magasin des références (CLES_MAGASINS$references) : les astérisques du yaml sont EXCLUS des références de DAS à
# l'extraction (ils n'entrent que par leur axe, avec leur dague) ; un yaml modifié met donc 10_references en écart -> FORCER_REFS.
empreinte_codes_diab <- function(codes_diab){
  if(is.null(codes_diab) || !all(c("code", "chemin") %in% names(codes_diab))) return(NULL)
  substr(sha256_vec(paste(sort(paste(as.character(codes_diab$chemin), as.character(codes_diab$code), sep = "|"), method = "radix"), collapse = "\n")), 1, 16)
}

# --- M6. Adoption : RE-HABILLAGE des longs (défaut confirmé sur pièces : l'adoption reproduisait l'habillage de l'ancien corpus) ---
# L'habillage est la couche REJOUABLE (doctrine existante) : depuis l'ancien corpus préparé (preparer_longs_adoptes : ids, hash,
# registre — inchangés), les colonnes d'habillage (COLS_ADMIN + duree, repli_admin) sont retirées, les tenues multiples de
# l'ancienne convention redeviennent UN scénario (une ligne par id_scenario), puis l'habillage COURANT est rejoué (habiller_admin :
# tirage pondéré par n, photographie filtrée sur la durée de la branche, repli hiérarchique, nb_variantes courant) et la typologie
# DPEC / TPEC recalculée avec la durée re-tirée. DAS, graines, id_profil, id_scenario, hash_das : intouchés. Le set.seed est à
# la charge de l'appelant (déterminisme par campagne).
rehabiller_longs_adoptes <- function(df, v_admin, typo, nb_variantes = 1L, niveaux = NIVEAUX_REPLI_ADMIN, cols_apport = c(COLS_ADMIN, "duree"), duree_perimetre = DUREE_LONGS){
  d0 <- tibble::as_tibble(df)
  ch0 <- controle_habillage(d0, cols_apport, duree_perimetre)
  scen <- dplyr::n_distinct(d0$id_scenario)
  avant <- list(lignes = nrow(d0), scenarios = scen, tenues_par_scenario = if(scen > 0) round(nrow(d0) / scen, 2) else NA_real_, na_habillage = ch0$na_habillage, duree_hors_perimetre = ch0$duree_hors_perimetre)
  d <- d0[!duplicated(d0$id_scenario), setdiff(names(d0), c(cols_apport, "repli_admin")), drop = FALSE]
  h <- habiller_admin(d, v_admin, niveaux, cols_apport, nb_variantes, NULL, "longs adoptés", suffixer_id = TRUE, das_obligatoires = FALSE)   # §29 : DAS d'un corpus adopté jamais touchés
  h <- typologie_sejour(h, typo, col_age = "age", col_duree = "duree")
  list(df = h, avant = avant, apres = controle_habillage(h, cols_apport, duree_perimetre, nb_variantes))
}

## ---- N. Chantier « refonte de la construction mdp / diag2 — référentiel Z sans DR » (journal §29) ----
# OUVERTURE DU CHANTIER : briques PURES, testées, pas encore branchées dans l'extraction (prep_data porte toujours l'ancienne
# règle ; le branchement attend les réponses d'architecture Q129-Q133). Le référentiel referentiels/z_sans_dr.csv (doctrine du
# médecin DIM : pour chaque code Z en DP, un VERDICT en texte libre) est traduit en une ACTION machine ; la fonction
# construire_mdp_diag2 applique ensuite la règle du brief au couple (DP, DR). PERSONNE n'arbitre dans le code : un verdict que
# la table ne connaît pas — ou qu'elle ne sait pas traduire sans interpréter — vaut A_ARBITRER (écarté, compté, recyclable).

# --- N1. Lecture et validation des deux référentiels ----------------------------------------------------------------
COLONNES_Z_SANS_DR <- c("code", "libelle", "verdict", "justification")
COLONNES_SYMPTOMES_HORS_R <- c("prefixe", "libelle", "justification")
ACTIONS_Z <- c("DR_REQUIS", "SANS_DR", "REQUALIFIER", "QUARANTAINE", "A_ARBITRER", "Z_IMPOSE", "Z_IMPOSE_DAS")
# Z_IMPOSE / Z_IMPOSE_DAS (journal §32, arbitrage du 2026-12-28 — guide méthodologique MCO, chapitre VI, règle D3 : exploration programmée) :
# le Z de l'examen S'IMPOSE en DP, il n'est JAMAIS requalifié. Deux variantes, deux verdicts du CSV (z_sans_dr.csv, version 2) :
#   Z_IMPOSE      (standard, Z04800 / Z04801 / Z015) : mdp = le Z ; diag2 = le DR s'il est une maladie valide OU un symptôme (exception propre à
#                 cette action, légitimée par le guide : « DP Z04.801, DR ronflements ») ; DR vide -> Z autonome ; DR en Z -> règle des doubles Z ;
#   Z_IMPOSE_DAS  (« affection en DAS », Z04802 bilan préopératoire) : mdp = le Z ; diag2 TOUJOURS vide ; le DR (maladie valide ou symptôme) devient
#                 un DAS du séjour, par la mécanique générique das_obligatoire (dédup, validation kit et repli : appliquer_das_obligatoire).
# Mapping verdict -> action (journal §29.2, proposé AVANT implémentation). N'y figurent QUE les verdicts sans ambiguïté, au
# texte EXACT du CSV. Tout autre verdict — ambigu aujourd'hui (Q120 : dispositifs Z45 / Z46 ; Q121 : Z42 règle T5 ; Q123 :
# Z718), ou nouveau demain — vaut A_ARBITRER : ajouter une ligne ici est une décision journalisée, jamais une interprétation.
MAPPING_VERDICTS_Z <- c(
  "sans DR (Z autonome)" = "SANS_DR",
  "Z autonome admis (conseil génétique, couple sain)" = "SANS_DR",
  "mdp en Z confirmé (règle T7) ; DR = maladie causale persistante ; guérie → Z autonome sans DR (hors RUM) ; lignes diag2 C1 à refaire" = "SANS_DR",
  "Z94 s'impose en DP (guide 1.3.1, règle S2) ; Z autonome admis (surveillance négative) ; DR = maladie d'origine si elle persiste ; doubles Z (Z09.x/Z51.2 × Z94) → requalifier DP=Z94" = "SANS_DR",
  "DR requis" = "DR_REQUIS",
  "DR requis (la maladie étudiée par le protocole) ; volontaire sain = enrichissement futur" = "DR_REQUIS",
  "DR obligatoire = la maladie qui motivait l'acte ; lignes sans maladie → écartées du tirage, enrichissement futur" = "DR_REQUIS",
  "DR requis : cancer controlatéral actif, anomalie génétique, ou Z80.x en DR" = "DR_REQUIS",
  "DR requis = l'infertilité (N97/N46) ; diag2 C1 → requalifier vers mdp" = "DR_REQUIS",
  "DR requis (T5) : Z85.3 si mastectomie pour tumeur, Z90.1 hors tumeur ; C50 actif → requalifier/filtrer" = "DR_REQUIS",
  "DR requis : maladie allergique chronique, ou Z88.x/Z91.0 en DR ; filtre amont des T78.x" = "DR_REQUIS",
  "catégorie suspicion non confirmée : jamais de DR ; maladie établie → requalifier" = "REQUALIFIER",
  "requalifier si maladie établie ; Z autonome « suspicion infirmée » si symptôme" = "REQUALIFIER",
  "requalifier (FFRSP) : pathologie O → DP + Z35 en DAS obligatoire ; terrain pur → Z autonome sans DR" = "REQUALIFIER",
  "quarantaine" = "QUARANTAINE",
  "quarantaine — pas clair pour l'instant" = "QUARANTAINE",
  "quarantaine (dépistage = collectivités ; ne s'emploie pas pour un problème personnel de santé — guide, N.B. du 1.1.3)" = "QUARANTAINE",   # v2 du CSV (§32) : Z11 / Z12 / Z13
  "Z imposé (guide D3)" = "Z_IMPOSE",                                # v2 du CSV (§32) : Z04800, Z04801, Z015
  "Z imposé (guide D3) — affection en DAS" = "Z_IMPOSE_DAS",          # v2 du CSV (§32) : Z04802
  "à arbitrer (non tranché)" = "A_ARBITRER")
lire_csv_doctrine <- function(chemin, colonnes, nom){
  if(length(chemin) != 1 || is.na(chemin) || !file.exists(chemin)) stop(nom %+% " : référentiel introuvable : " %+% paste(chemin, collapse = "") %+% " (fichier de doctrine versionné dans referentiels/, mis à jour par le médecin DIM).", call. = FALSE)
  d <- utils::read.csv(chemin, colClasses = "character", fileEncoding = "UTF-8", check.names = FALSE, na.strings = character(0), stringsAsFactors = FALSE)
  manq <- setdiff(colonnes, names(d)); if(length(manq)) stop(nom %+% " : colonnes manquantes : " %+% paste(manq, collapse = ", ") %+% " (attendues : " %+% paste(colonnes, collapse = ", ") %+% ").", call. = FALSE)
  if(nrow(d) == 0) stop(nom %+% " : le référentiel est vide.", call. = FALSE)
  tibble::as_tibble(d[, colonnes, drop = FALSE])
}
# Empreinte de contenu d'un référentiel de doctrine (sha256 tronqué des lignes, ordre indifférent) : tracée avec la version
# déclarée en config — elle attrape un CSV remplacé sans que la version ait été incrémentée (Q128).
empreinte_doctrine <- function(d) substr(sha256_vec(paste(sort(enc2utf8(do.call(paste, c(unname(as.list(d)), sep = "\r"))), method = "radix"), collapse = "\n")), 1, 16)
# z_sans_dr.csv -> tibble(code, libelle, verdict, justification, action) ; attributs : verdicts_non_mappes (tibble verdict, n —
# ceux qui valent A_ARBITRER faute de ligne au mapping), empreinte. Codes normalisés à la forme PMSI (sans point, majuscules).
lire_z_sans_dr <- function(chemin, mapping = MAPPING_VERDICTS_Z){
  d <- lire_csv_doctrine(chemin, COLONNES_Z_SANS_DR, "z_sans_dr")
  emp <- empreinte_doctrine(d)
  d$code <- normaliser_code_kit(d$code); d$verdict <- trimws(d$verdict)
  if(any(!grepl("^Z[0-9]{2}", d$code))) stop("z_sans_dr : codes hors chapitre XXI (Z) : " %+% paste(utils::head(d$code[!grepl("^Z[0-9]{2}", d$code)], 5), collapse = ", "), call. = FALSE)
  if(anyDuplicated(d$code)) stop("z_sans_dr : code dupliqué : " %+% paste(utils::head(unique(d$code[duplicated(d$code)]), 5), collapse = ", "), call. = FALSE)
  if(any(!nzchar(d$verdict))) stop("z_sans_dr : verdict vide pour " %+% paste(utils::head(d$code[!nzchar(d$verdict)], 5), collapse = ", "), call. = FALSE)
  if(!all(mapping %in% ACTIONS_Z)) stop("z_sans_dr : action inconnue au mapping : " %+% paste(setdiff(mapping, ACTIONS_Z), collapse = ", "), call. = FALSE)
  d$action <- unname(mapping[d$verdict]); nm <- is.na(d$action); d$action[nm] <- "A_ARBITRER"
  attr(d, "verdicts_non_mappes") <- if(any(nm)) tibble::as_tibble(as.data.frame(table(verdict = d$verdict[nm]), responseName = "n", stringsAsFactors = FALSE)) else tibble::tibble(verdict = character(0), n = integer(0))
  attr(d, "empreinte") <- emp
  d
}
lire_symptomes_hors_r <- function(chemin){
  d <- lire_csv_doctrine(chemin, COLONNES_SYMPTOMES_HORS_R, "symptomes_hors_r")
  emp <- empreinte_doctrine(d)
  d$prefixe <- normaliser_code_kit(d$prefixe)
  if(any(!grepl("^[A-Z][0-9]{2}", d$prefixe))) stop("symptomes_hors_r : préfixe mal formé : " %+% paste(utils::head(d$prefixe[!grepl("^[A-Z][0-9]{2}", d$prefixe)], 5), collapse = ", "), call. = FALSE)
  if(any(grepl("^R", d$prefixe))) stop("symptomes_hors_r : préfixe du chapitre XVIII (déjà un symptôme par définition) : " %+% paste(d$prefixe[grepl("^R", d$prefixe)], collapse = ", "), call. = FALSE)
  attr(d, "empreinte") <- emp
  d
}
# Les deux LISTES de la règle vivent elles aussi dans referentiels/ (complément au brief : « listes en référentiel, pas en
# dur » — doctrine DIM, mise à jour sans chantier), même forme que symptomes_hors_r.csv (prefixe, libelle, justification),
# préfixes à la forme ATIH sans point : un préfixe vaut le code ET toutes ses subdivisions (Z85 -> Z85.*, Z8670 -> Z86.70 et
# ses extensions).
#   z_admis_en_dr.csv            : les Z admis en DR d'un DP en Z (règle des doubles Z) ;
#   symptomes_maladie_valide.csv : les symptômes qui comptent comme MALADIE VALIDE (R52.1 et ses extensions).
lire_prefixes_doctrine <- function(chemin, nom, motif, attendu){
  d <- lire_csv_doctrine(chemin, COLONNES_SYMPTOMES_HORS_R, nom)
  emp <- empreinte_doctrine(d)
  d$prefixe <- normaliser_code_kit(d$prefixe)
  if(any(!grepl(motif, d$prefixe))) stop(nom %+% " : préfixe inattendu (" %+% attendu %+% ") : " %+% paste(utils::head(d$prefixe[!grepl(motif, d$prefixe)], 5), collapse = ", "), call. = FALSE)
  if(anyDuplicated(d$prefixe)) stop(nom %+% " : préfixe dupliqué : " %+% paste(utils::head(unique(d$prefixe[duplicated(d$prefixe)]), 5), collapse = ", "), call. = FALSE)
  attr(d, "empreinte") <- emp
  d
}
lire_z_admis_en_dr <- function(chemin) lire_prefixes_doctrine(chemin, "z_admis_en_dr", "^Z[0-9]{2}", "un code du chapitre XXI, forme ATIH sans point")
lire_symptomes_maladie_valide <- function(chemin) lire_prefixes_doctrine(chemin, "symptomes_maladie_valide", "^[A-T][0-9]{2}", "un code des chapitres I à XIX, forme ATIH sans point")
# Le LOT de doctrine de la règle : les quatre référentiels lus et validés, et leur trace (version déclarée en config + empreinte
# de contenu, par fichier) — c'est ce lot que reçoit construire_mdp_diag2, jamais une liste en dur.
REFERENTIELS_DOCTRINE_Z <- c("z_sans_dr", "symptomes_hors_r", "z_admis_en_dr", "symptomes_maladie_valide")
lire_doctrine_z <- function(chemins, versions = NULL, mapping = MAPPING_VERDICTS_Z){
  manq <- setdiff(REFERENTIELS_DOCTRINE_Z, names(chemins)); if(length(manq)) stop("lire_doctrine_z : chemin non déclaré pour " %+% paste(manq, collapse = ", "), call. = FALSE)
  z <- lire_z_sans_dr(chemins[["z_sans_dr"]], mapping); sy <- lire_symptomes_hors_r(chemins[["symptomes_hors_r"]])
  za <- lire_z_admis_en_dr(chemins[["z_admis_en_dr"]]); mv <- lire_symptomes_maladie_valide(chemins[["symptomes_maladie_valide"]])
  hors <- mv$prefixe[!est_symptome(mv$prefixe, sy$prefixe)]
  if(length(hors)) stop("symptomes_maladie_valide : " %+% paste(hors, collapse = ", ") %+% " n'est pas un symptôme (ni chapitre XVIII, ni préfixe de symptomes_hors_r.csv) : l'exception est sans objet.", call. = FALSE)
  emp <- vapply(list(z, sy, za, mv), function(d) attr(d, "empreinte"), character(1)); names(emp) <- REFERENTIELS_DOCTRINE_Z
  list(z_ref = z, prefixes_symptomes = sy$prefixe, z_admis_en_dr = za$prefixe, exceptions_maladie = mv$prefixe,
       trace = list(versions = if(is.null(versions)) NULL else as.list(versions[REFERENTIELS_DOCTRINE_Z]), empreintes = as.list(emp)))
}

# --- N2. Définitions du brief : SYMPTÔME, MALADIE VALIDE, Z admis en DR ----------------------------------------------
# SYMPTÔME = chapitre XVIII (R00-R99) OU préfixe de symptomes_hors_r.csv ; exception : les préfixes de
# symptomes_maladie_valide.csv (R52.1 et ses extensions, douleur chronique irréductible) = MALADIE VALIDE (décision de la revue
# médicale). MALADIE VALIDE = chapitres I à XIX (A00-T98) hors symptômes. Aucune liste en dur : elles sont passées en argument.
commence_par <- function(codes, prefixes){ codes <- as.character(codes); if(length(prefixes) == 0) return(rep(FALSE, length(codes)))
  r <- rep(FALSE, length(codes)); for(p in prefixes) r <- r | startsWith(codes, p); r & !is.na(codes) }
est_symptome <- function(codes, prefixes_hors_r = character(0), exceptions_maladie = character(0)){
  codes <- as.character(codes)
  !is.na(codes) & !commence_par(codes, exceptions_maladie) & (startsWith(codes, "R") | commence_par(codes, prefixes_hors_r))
}
est_maladie_valide <- function(codes, prefixes_hors_r = character(0), exceptions_maladie = character(0)){
  codes <- as.character(codes)
  !is.na(codes) & grepl("^[A-T][0-9]{2}", codes) & !est_symptome(codes, prefixes_hors_r, exceptions_maladie)
}
# Z ADMIS EN DR : referentiels/z_admis_en_dr.csv (codages validés par le guide — T5 pour Z42.1 × Z85.3 / Z90.1, S2 pour Z94,
# principe général acté), lu par lire_z_admis_en_dr.
# Catégories à sort particulier dans l'action REQUALIFIER (brief) : sans maladie en DR, Z03 / Z04 = Z autonome (« suspicion
# infirmée ») ; requalifié, Z35 = DAS obligatoire du scénario. Double Z requalifié : DP en Z08 / Z09 et DR en Z94 (règle S2).
Z_REQUALIF_AUTONOME <- c("Z03", "Z04"); Z_REQUALIF_DAS_OBLIGATOIRE <- "Z35"
Z_SURVEILLANCE <- c("Z08", "Z09"); Z_TRANSPLANTE <- "Z94"

# --- N3. La règle : UNE fonction pure ------------------------------------------------------------------------------
# construire_mdp_diag2(dp, dr, doctrine) -> tibble, une ligne par séjour (doctrine : le lot de lire_doctrine_z) :
#   mdp, diag2      : NA pour un séjour écarté ; diag2 NA aussi pour un « Z autonome » (séjour sans pathologie principale) ;
#   requalif        : NA, ou le code Z d'origine d'un séjour requalifié ;
#   das_obligatoire : NA, ou le(s) code(s) imposé(s) en DAS (Z35.x d'une obstétrique requalifiée ; affection relevée au cours d'un bilan
#                     préopératoire Z04802, action Z_IMPOSE_DAS — §32 ; mécanisme générique : codes séparés par une espace) ;
#   cas             : "conforme" | "z_autonome" | "requalifie" | "ecarte" ;
#   motif_ecart     : NA, ou le motif (MOTIFS_ECART_Z) ;
#   action          : NA (DP hors Z) ou l'action du référentiel (A_ARBITRER aussi pour un Z absent du référentiel, Q126) ;
#   dr_perdu        : TRUE pour un DP hors Z dont le DR est rempli (il est perdu, comme avant : mesure Q-a du brief).
# Ordre des décisions : (1) DP hors Z : inchangé ; (2) action du référentiel sur le code DP (appariement exact) ; QUARANTAINE /
# A_ARBITRER écartent sans regarder le DR ; (3) DR en Z -> règle des doubles Z, le cas SPÉCIFIQUE d'abord (Z08 / Z09 × Z94 :
# le Z94 prend le DP — Q125) puis la liste des Z admis en DR, sinon écarté ; (4) DR ni maladie valide, ni symptôme, ni Z, ni
# vide (chapitres XX, XXII, code mal formé) : écarté (Q127). Un DR vide est NA ou "".
MOTIFS_ECART_Z <- c(quarantaine = "quarantaine", a_arbitrer = "à arbitrer (verdict non tranché ou non mappé)", hors_referentiel = "DP en Z absent du référentiel",
                    dr_absent = "DR requis absent", dr_symptome = "DR symptôme", requalif_sans_maladie = "requalification sans maladie en DR",
                    double_z = "double Z non admis", dr_hors_champ = "DR hors champ (ni maladie, ni symptôme, ni Z)",
                    z_impose_das_dr_z = "Z imposé « affection en DAS » : DR en Z (cas non prévu par la règle D3)")   # §32, Q163 : jamais deviné
construire_mdp_diag2 <- function(dp, dr, doctrine, z35_sans_dr_ecarte = TRUE){
  manq <- setdiff(c("z_ref", "prefixes_symptomes", "z_admis_en_dr", "exceptions_maladie"), names(doctrine))
  if(!is.list(doctrine) || length(manq)) stop("construire_mdp_diag2 : doctrine incomplète (lire_doctrine_z) — manque : " %+% paste(manq, collapse = ", "), call. = FALSE)
  z_ref <- doctrine$z_ref; prefixes_symptomes <- doctrine$prefixes_symptomes; exceptions_maladie <- doctrine$exceptions_maladie
  dp <- normaliser_code_kit(dp); dp[is.na(dp) | !nzchar(dp)] <- NA_character_
  dr <- as.character(dr); dr[!is.na(dr)] <- normaliser_code_kit(dr[!is.na(dr)]); dr[!is.na(dr) & !nzchar(dr)] <- NA_character_
  n <- length(dp); if(length(dr) != n) stop("construire_mdp_diag2 : dp et dr de longueurs différentes.", call. = FALSE)
  if(!all(c("code", "action") %in% names(z_ref))) stop("construire_mdp_diag2 : z_ref doit porter code et action (lire_z_sans_dr).", call. = FALSE)
  na <- rep(NA_character_, n)
  mdp <- na; diag2 <- na; requalif <- na; das_obl <- na; cas <- na; motif <- na
  poser <- function(i, m, d, c, rq = NULL, dobl = NULL, mo = NULL){ if(!any(i)) return(invisible())
    mdp[i] <<- if(length(m) == 1) m else m[i]; diag2[i] <<- if(length(d) == 1) d else d[i]; cas[i] <<- c
    if(!is.null(rq)) requalif[i] <<- rq[i]; if(!is.null(dobl)) das_obl[i] <<- dobl[i]; if(!is.null(mo)) motif[i] <<- MOTIFS_ECART_Z[[mo]] }
  z <- !is.na(dp) & startsWith(dp, "Z"); vide <- is.na(dr)
  action <- na; action[z] <- z_ref$action[match(dp[z], z_ref$code)]; hors_ref <- z & is.na(action); action[hors_ref] <- "A_ARBITRER"
  dr_z <- !vide & startsWith(dr, "Z"); dr_mal <- est_maladie_valide(dr, prefixes_symptomes, exceptions_maladie); dr_sym <- est_symptome(dr, prefixes_symptomes, exceptions_maladie)
  dr_autre <- !vide & !dr_z & !dr_mal & !dr_sym
  # (1) DP hors Z (DP vide compris : rien à construire d'autre que l'ancienne règle)
  poser(!z, "DP", dp, "conforme")
  # (2) écarts décidés par le référentiel seul
  poser(z & action == "QUARANTAINE", NA_character_, NA_character_, "ecarte", mo = "quarantaine")
  poser(hors_ref, NA_character_, NA_character_, "ecarte", mo = "hors_referentiel")
  poser(z & action == "A_ARBITRER" & !hors_ref, NA_character_, NA_character_, "ecarte", mo = "a_arbitrer")
  actif <- z & action %in% c("SANS_DR", "DR_REQUIS", "REQUALIFIER", "Z_IMPOSE", "Z_IMPOSE_DAS")
  # (3) doubles Z — le cas spécifique d'abord. Z_IMPOSE_DAS (diag2 toujours vide) : la règle D3 ne dit rien d'un DR en Z -> écarté, motif propre (Q163)
  poser(actif & action == "Z_IMPOSE_DAS" & dr_z, NA_character_, NA_character_, "ecarte", mo = "z_impose_das_dr_z")
  dz <- actif & dr_z & action != "Z_IMPOSE_DAS"
  s2 <- dz & commence_par(dp, Z_SURVEILLANCE) & commence_par(dr, Z_TRANSPLANTE)
  poser(s2, dr, NA_character_, "requalifie", rq = dp)
  adm <- dz & !s2 & commence_par(dr, doctrine$z_admis_en_dr)
  poser(adm, dp, dr, "conforme")
  poser(dz & !s2 & !adm, NA_character_, NA_character_, "ecarte", mo = "double_z")
  # (4) DR hors champ
  poser(actif & dr_autre, NA_character_, NA_character_, "ecarte", mo = "dr_hors_champ")
  # SANS_DR
  a <- actif & action == "SANS_DR"
  poser(a & vide, dp, NA_character_, "z_autonome")
  poser(a & dr_mal, dp, dr, "conforme")
  poser(a & dr_sym, NA_character_, NA_character_, "ecarte", mo = "dr_symptome")
  # DR_REQUIS
  a <- actif & action == "DR_REQUIS"
  poser(a & dr_mal, dp, dr, "conforme")
  poser(a & vide, NA_character_, NA_character_, "ecarte", mo = "dr_absent")
  poser(a & dr_sym, NA_character_, NA_character_, "ecarte", mo = "dr_symptome")
  # REQUALIFIER
  a <- actif & action == "REQUALIFIER"
  obl <- ifelse(commence_par(dp, Z_REQUALIF_DAS_OBLIGATOIRE), dp, NA_character_)
  poser(a & dr_mal, "DP", dr, "requalifie", rq = dp, dobl = obl)
  sans <- a & (vide | dr_sym); auto <- sans & (commence_par(dp, Z_REQUALIF_AUTONOME) | (!isTRUE(z35_sans_dr_ecarte) & commence_par(dp, Z_REQUALIF_DAS_OBLIGATOIRE)))
  poser(auto, dp, NA_character_, "z_autonome")
  poser(sans & !auto, NA_character_, NA_character_, "ecarte", mo = "requalif_sans_maladie")
  # Z_IMPOSE (standard) : le Z garde le mdp, TOUJOURS ; diag2 = le DR, maladie valide OU symptôme ; DR vide -> Z autonome, gardé
  a <- actif & action == "Z_IMPOSE"
  poser(a & (dr_mal | dr_sym), dp, dr, "conforme")
  poser(a & vide, dp, NA_character_, "z_autonome")
  # Z_IMPOSE_DAS (« affection en DAS ») : le Z garde le mdp, diag2 TOUJOURS vide ; le DR (maladie valide ou symptôme) est imposé en DAS
  a <- actif & action == "Z_IMPOSE_DAS"
  poser(a & (dr_mal | dr_sym), dp, NA_character_, "z_autonome", dobl = dr)
  poser(a & vide, dp, NA_character_, "z_autonome")
  if(anyNA(cas)) stop("construire_mdp_diag2 : " %+% sum(is.na(cas)) %+% " séjour(s) sans décision (défaut de la règle) — ex. DP / DR : " %+% paste(utils::head(paste(dp[is.na(cas)], dr[is.na(cas)], sep = " / "), 5), collapse = " ; "), call. = FALSE)
  tibble::tibble(mdp = mdp, diag2 = diag2, requalif = requalif, das_obligatoire = das_obl, cas = cas, motif_ecart = motif, action = action, dr_perdu = !z & !vide)
}
# Effectifs de la règle : par cas (conformes / Z autonomes / requalifiés / écartés) et, pour les écartés, par motif puis par code
# DP ; compteur Q-a (DP hors Z à DR rempli). `poids` : effectif porté par chaque ligne (1 par défaut).
effectifs_regle_z <- function(res, dp = NULL, poids = NULL){
  w <- if(is.null(poids)) rep(1, nrow(res)) else as.numeric(poids)
  somme <- function(i) sum(w[i])
  par_cas <- vapply(c("conforme", "z_autonome", "requalifie", "ecarte"), function(k) somme(res$cas == k), numeric(1))
  ec <- res$cas == "ecarte"
  par_motif <- if(any(ec)) vapply(split(w[ec], res$motif_ecart[ec]), sum, numeric(1)) else stats::setNames(numeric(0), character(0))
  par_code <- if(any(ec) && !is.null(dp)) tibble::tibble(dp = normaliser_code_kit(dp)[ec], motif_ecart = res$motif_ecart[ec], n = w[ec]) |> dplyr::summarise(n = sum(n), .by = c(motif_ecart, dp)) |> dplyr::arrange(motif_ecart, dplyr::desc(n), dp)
              else tibble::tibble(motif_ecart = character(0), dp = character(0), n = numeric(0))
  par_motif <- par_motif[order(-par_motif, names(par_motif))]
  par_code <- par_code[order(match(par_code$motif_ecart, names(par_motif)), -par_code$n, par_code$dp, method = "radix"), , drop = FALSE]   # Q3 actée : motifs PUIS codes triés par volume décroissant (liste de travail du DIM)
  list(total = sum(w), par_cas = par_cas, conformes_dont_dp_en_z = somme(res$cas == "conforme" & !is.na(res$action)), ecartes_par_motif = par_motif, ecartes_par_code = par_code,
       dr_perdu = somme(res$dr_perdu))
}

# --- N4. Branchement : table de décision pour l'extraction, colonnes nouvelles, trace aux métas ----------------------
# Égalité de codes SÛRE face au vide (diag2 nullable) : deux vides sont égaux, un vide n'égale aucun code ; jamais de NA.
meme_code <- function(a, b){ a <- as.character(a); b <- as.character(b); (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b) }
MDP_SANS_CODE <- "DP"                              # valeur de mdp quand le motif de prise en charge EST le diagnostic principal (diag2)
COLS_REGLE_Z  <- c("requalif", "das_obligatoire")   # colonnes nouvelles : portées par prep_data, photographiées avec la tenue admin, exportées
# decisions_regle_z(couples, doctrine) : couples = tibble(dp, dr, n) — les couples (DP, DR) DISTINCTS de l'extraction et leurs
# effectifs (agrégat, aucune donnée au grain séjour). Applique LA fonction de la règle (construire_mdp_diag2) à chaque couple et rend :
#   table     : la table de décision des DP en Z, à joindre en base sur (dp, dr_cle) — dr_cle = le DR, chaîne vide si absent (une
#               jointure SQL n'apparie pas deux NULL) : mdp_z, diag2_z, requalif, das_obligatoire, regle_garde (1 gardé / 0 écarté) ;
#   effectifs : effectifs_regle_z pondéré par n (par cas, écartés par motif et par code, compteur Q-a).
# Les DP hors Z n'entrent PAS dans la table : pour eux la règle est l'identité (mdp = 'DP', diag2 = le DP), posée en base par
# l'absence d'appariement — et VÉRIFIÉE ici sur chaque couple (arrêt sinon : la table et la fonction ne peuvent pas diverger).
decisions_regle_z <- function(couples, doctrine, z35_sans_dr_ecarte = TRUE){
  manq <- setdiff(c("dp", "dr", "n"), names(couples)); if(length(manq)) stop("decisions_regle_z : colonnes manquantes : " %+% paste(manq, collapse = ", "), call. = FALSE)
  dp <- as.character(couples$dp); dr <- as.character(couples$dr)
  res <- construire_mdp_diag2(dp, dr, doctrine, z35_sans_dr_ecarte)
  z <- !is.na(res$action)
  if(any(!z & (res$mdp != MDP_SANS_CODE | res$cas != "conforme" | !meme_code(res$diag2, { d0 <- normaliser_code_kit(dp); d0[is.na(dp) | !nzchar(d0)] <- NA_character_; d0 })))) stop("decisions_regle_z : un DP hors Z ne rend pas l'identité (défaut de la règle).", call. = FALSE)
  tab <- tibble::tibble(dp = dp[z], dr_cle = ifelse(is.na(dr[z]), "", dr[z]), mdp_z = res$mdp[z], diag2_z = res$diag2[z], requalif = res$requalif[z], das_obligatoire = res$das_obligatoire[z],
                        regle_garde = as.integer(res$cas[z] != "ecarte"))
  tab <- tab[!duplicated(tab[, c("dp", "dr_cle")]), , drop = FALSE]   # DR NULL et DR chaîne vide : même clé, même décision
  list(table = tab, effectifs = effectifs_regle_z(res, dp, as.numeric(couples$n)))
}
# Effectifs de la règle -> liste prête pour un méta yaml (méta d'extraction) : par cas, écartés par motif et par code DP (tous
# les codes : « compté par code au méta », recyclables sous une version suivante du référentiel), compteur Q-a.
meta_effectifs_regle_z <- function(eff){
  pc <- eff$ecartes_par_code
  list(sejours = eff$total, conformes = eff$par_cas[["conforme"]], conformes_dont_dp_en_z = eff$conformes_dont_dp_en_z, z_autonomes = eff$par_cas[["z_autonome"]], requalifies = eff$par_cas[["requalifie"]],
       ecartes = eff$par_cas[["ecarte"]], ecartes_par_motif = as.list(eff$ecartes_par_motif),
       ecartes_par_code = if(nrow(pc) == 0) list() else lapply(split(pc, factor(pc$motif_ecart, unique(pc$motif_ecart))), function(d) as.list(stats::setNames(d$n, d$dp))),
       dp_hors_z_avec_dr_perdu = eff$dr_perdu,
       note = "règle mdp / diag2 du référentiel Z sans DR (journal §29) appliquée à l'extraction ; écartés = exclus de prep_data, jamais supprimés de la base : ré-extraits sous une version suivante du référentiel ; ecartes_par_code = MOTIF × CODE DP, motifs et codes triés par volume décroissant (liste de travail du médecin DIM) ; dp_hors_z_avec_dr_perdu = mesure Q-a (DR rempli d'un DP hors Z, non repris)",
       note_diffusion = "méta INTERNE à la plateforme : aucun seuil. Si ce tableau sort un jour de la plateforme, les effectifs < 11 doivent être masqués.")
}
# Lignes de console / de rapport des effectifs de la règle (une année).
lignes_effectifs_regle_z <- function(an, eff){
  m <- eff$ecartes_par_motif
  c(sprintf("règle mdp / diag2 20%s : %s séjours ; conformes = %s (dont DP en Z = %s) ; Z autonomes = %s ; requalifiés = %s ; ÉCARTÉS = %s ; DP hors Z à DR rempli (perdu, Q-a) = %s",
            an, eff$total, eff$par_cas[["conforme"]], eff$conformes_dont_dp_en_z, eff$par_cas[["z_autonome"]], eff$par_cas[["requalifie"]], eff$par_cas[["ecarte"]], eff$dr_perdu),
    if(length(m)) "   écartés par motif : " %+% paste(sprintf("%s = %s", names(m), m), collapse = " ; "))
}
# Signature de la doctrine (version déclarée + empreinte de contenu, par référentiel) : LA clé des magasins construits depuis
# prep_data (CLE_DOCTRINE_Z) — un référentiel modifié (ou une version incrémentée) met ces magasins en écart : régénération.
signature_doctrine_z <- function(doctrine) paste(vapply(REFERENTIELS_DOCTRINE_Z, function(r) sprintf("%s %s %s", r, if(is.null(doctrine$trace$versions[[r]])) "?" else doctrine$trace$versions[[r]], doctrine$trace$empreintes[[r]]), character(1)), collapse = " | ")
# DAS OBLIGATOIRES (mécanisme générique ; aujourd'hui : le Z35.x d'une obstétrique requalifiée) : après l'habillage, chaque code de
# das_obligatoire (séparés par une espace) absent de diagnostic_associes y est AJOUTÉ (en queue), nb_das recalculé. Doctrine
# « livrable au kit, hash au tiré » (§28) : hash_das — l'empreinte du jeu de DAS TIRÉ, inscrite au registre — n'est pas recalculé.
# Q142 ACTÉE (arbitrage du 2026-12-25, journal §30) — ik (kit) fourni : le code se valide contre le kit AVANT ajout ; non admis en DAS
# (absent, non codable ou interdit en DAS) -> REPLI vers l'ancêtre codable le plus proche (ancetre_codable_kit, la règle du §28) : c'est
# l'ancêtre qui est imposé (ajouté s'il n'y est pas déjà) et la colonne das_obligatoire porte désormais le code RÉELLEMENT imposé (le
# contrôle du livrable « tout das_obligatoire figure dans les DAS » reste vrai ; le code d'origine reste lisible dans requalif) ; SANS
# ancêtre codable -> rien n'est ajouté, la ligne est COMPTÉE (n_sans_repli) et son das_obligatoire vidé. Sans kit (ik NULL) : ajout tel quel.
# Retourne list(df, n_lignes, n_ajouts, n_deja_presents, n_hors_kit (codes non admis), n_replies, n_sans_repli, codes (ajoutés), replis
# (tibble code, repli, n)).
appliquer_das_obligatoire <- function(df, ik = NULL, col_das = "diagnostic_associes", col_obl = "das_obligatoire"){
  res <- list(df = df, n_lignes = 0L, n_ajouts = 0L, n_deja_presents = 0L, n_hors_kit = 0L, n_replies = 0L, n_sans_repli = 0L, codes = stats::setNames(integer(0), character(0)),
              replis = tibble::tibble(code = character(0), repli = character(0), n = integer(0)))
  if(!col_obl %in% names(df) || !col_das %in% names(df) || nrow(df) == 0) return(res)
  i <- which(!is.na(df[[col_obl]]) & nzchar(trimws(as.character(df[[col_obl]])))); if(length(i) == 0) return(res)
  das <- split_das(df[[col_das]][i]); obl <- split_das(df[[col_obl]][i]); aj <- character(0); hk_code <- character(0); hk_repli <- character(0)
  for(j in seq_along(i)){
    d <- nettoyer_tokens_das(das[[j]]); o <- unique(nettoyer_tokens_das(obl[[j]])); impose <- o
    if(!is.null(ik) && length(o)){
      hk <- !das_admis_kit(o, ik)
      if(any(hk)){ anc <- ancetre_codable_kit(o[hk], ik); hk_code <- c(hk_code, o[hk]); hk_repli <- c(hk_repli, anc); impose[hk] <- anc; impose <- unique(impose[!is.na(impose)])
        df[[col_obl]][i[j]] <- if(length(impose)) paste(impose, collapse = " ") else NA_character_ }
    }
    deja <- impose %in% d; res$n_deja_presents <- res$n_deja_presents + sum(deja)
    plus <- impose[!deja]; aj <- c(aj, plus)
    if(length(plus)) df[[col_das]][i[j]] <- paste(c(das[[j]], plus), collapse = " ")
  }
  res$n_lignes <- length(i); res$n_ajouts <- length(aj); if(length(aj)){ t <- table(aj); res$codes <- stats::setNames(as.integer(t), names(t)) }
  res$n_hors_kit <- length(hk_code); res$n_replies <- as.integer(sum(!is.na(hk_repli))); res$n_sans_repli <- as.integer(sum(is.na(hk_repli)))
  if(length(hk_code)) res$replis <- tibble::tibble(code = hk_code, repli = hk_repli) |> dplyr::summarise(n = dplyr::n(), .by = c(code, repli)) |> dplyr::arrange(dplyr::desc(n), code)
  if("nb_das" %in% names(df)) df <- recalculer_nb_das(df)$df
  res$df <- df; res
}
# Q152 et Q149 (arbitrages du 2026-12-28, journal §32) — BILAN de la règle Z à l'habillage, remonté jusqu'au rapport de finalisation et au méta du livrable :
#   das_obligatoire : les comptes d'appliquer_das_obligatoire (lignes, ajouts, déjà présents, non admis au kit, repliés, NON AJOUTÉS faute d'ancêtre) ;
#   typologie       : lignes dont la classe DPEC du LIVRABLE (relue après l'habillage, code Z du mdp lu : Q145) diffère de celle de la SÉLECTION (calculée
#                     avant que la tenue soit connue : c'est elle qui a servi aux plafonds de classe et qui est inscrite au registre). Q149 : PAS
#                     d'alignement — la classe du livrable fait foi, les divergences sont COMPTÉES (par couple de classes), à revoir sur volumes réels.
COMPTES_DAS_OBLIGATOIRE <- c("n_lignes", "n_ajouts", "n_deja_presents", "n_hors_kit", "n_replies", "n_sans_repli")
# Q172 actée (2026-12-29, journal §34) — détail PAR CODE des DAS obligatoires dont le code voulu n'est pas celui du livrable (replié vers l'ancêtre codable,
# ou non ajouté faute d'ancêtre) : liste nommée « code voulu -> devenu » = nombre de lignes (forme stable en yaml) ; pas de colonne nouvelle au livrable.
DAS_OBLIGATOIRE_NON_AJOUTE <- "(rien : non ajouté)"
par_code_das_obligatoire <- function(replis){ if(is.null(replis) || nrow(replis) == 0) return(list())
  k <- paste(replis$code, ifelse(is.na(replis$repli), DAS_OBLIGATOIRE_NON_AJOUTE, replis$repli), sep = " -> "); t <- tapply(as.integer(replis$n), k, sum); t <- t[order(-t, names(t))]
  as.list(stats::setNames(as.integer(t), names(t))) }
cumuler_par_code <- function(a, b){ a <- if(is.null(a)) list() else a; for(k in names(b)) a[[k]] <- as.integer((if(is.null(a[[k]])) 0L else a[[k]]) + b[[k]]); a }
lignes_codes_das_obligatoire_regle_z <- function(etiquette, r) if(length(r$par_code) == 0) character(0) else
  sprintf("%-16s    code voulu %s : %d ligne(s)", etiquette, sub(" -> ", " -> devenu ", names(r$par_code), fixed = TRUE), as.integer(unlist(r$par_code)))
bilan_regle_z_habillage <- function(dpec_selection = NULL, dpec_livrable = NULL, ro = NULL){
  z <- stats::setNames(as.list(rep(0L, length(COMPTES_DAS_OBLIGATOIRE))), COMPTES_DAS_OBLIGATOIRE); if(!is.null(ro)) for(k in COMPTES_DAS_OBLIGATOIRE) z[[k]] <- as.integer(ro[[k]])
  z$par_code <- if(is.null(ro$par_code)) list() else ro$par_code
  if(is.null(dpec_livrable)) return(list(das_obligatoire = z, typologie = list(lignes = NA_integer_, divergences = NA_integer_, par_classe = list())))
  dif <- !meme_code(dpec_selection, dpec_livrable); k <- paste(ifelse(is.na(dpec_selection), "(vide)", dpec_selection), ifelse(is.na(dpec_livrable), "(vide)", dpec_livrable), sep = " -> ")[dif]; t <- table(k)
  list(das_obligatoire = z, typologie = list(lignes = length(dif), divergences = as.integer(sum(dif)), par_classe = as.list(stats::setNames(as.integer(t), names(t)))))
}
cumuler_bilans_regle_z <- function(a, b){
  if(is.null(a)) return(b); if(is.null(b)) return(a)
  for(k in COMPTES_DAS_OBLIGATOIRE) a$das_obligatoire[[k]] <- as.integer(a$das_obligatoire[[k]] + b$das_obligatoire[[k]])
  a$das_obligatoire$par_code <- cumuler_par_code(a$das_obligatoire$par_code, b$das_obligatoire$par_code)
  a$typologie$lignes <- a$typologie$lignes + b$typologie$lignes; a$typologie$divergences <- a$typologie$divergences + b$typologie$divergences
  for(k in names(b$typologie$par_classe)) a$typologie$par_classe[[k]] <- as.integer((if(is.null(a$typologie$par_classe[[k]])) 0L else a$typologie$par_classe[[k]]) + b$typologie$par_classe[[k]])
  a
}
ligne_das_obligatoire_regle_z <- function(etiquette, r) sprintf("%-16s DAS obligatoires : lignes concernées = %d ; codes ajoutés = %d ; déjà présents = %d ; non admis en DAS au kit = %d, dont repliés vers l'ancêtre codable = %d et NON AJOUTÉS faute d'ancêtre = %d",
                                                                 etiquette, r$n_lignes, r$n_ajouts, r$n_deja_presents, r$n_hors_kit, r$n_replies, r$n_sans_repli)
ligne_typologie_regle_z <- function(etiquette, t) if(is.null(t$divergences) || is.na(t$divergences)) sprintf("%-16s classe DPEC : non relue après l'habillage dans ce mode de sélection (modes secondaires, Q151) — aucune divergence à compter", etiquette) else
  sprintf("%-16s classe DPEC sélection / livrable : %d ligne(s) divergente(s) sur %d%s", etiquette, t$divergences, t$lignes, if(length(t$par_classe)) " — " %+% paste(sprintf("%s : %d", names(t$par_classe), unlist(t$par_classe)), collapse = " ; ") else "")
# Ligne de console / de rapport du Q142 (vide quand aucun code obligatoire n'est hors kit).
texte_das_obligatoire_kit <- function(r, etiquette = "") if(r$n_hors_kit == 0) character(0) else
  sprintf("DAS obligatoires%s : %d code(s) non admis en DAS au kit — repliés vers l'ancêtre codable = %d ; SANS repli, non ajoutés = %d (%s)", if(nzchar(etiquette)) " (" %+% etiquette %+% ")" else "", r$n_hors_kit, r$n_replies, r$n_sans_repli,
          paste(sprintf("%s -> %s : %d", r$replis$code, ifelse(is.na(r$replis$repli), "(aucun)", r$replis$repli), r$replis$n), collapse = " ; "))

# --- N5. Q1 actée (arbitrage du 2026-12-24) : le code Z d'un Z autonome est POSÉ à la sélection ------------------------------
# Principe : l'identité suit le sujet clinique du document, l'habillage suit la tenue. Sous l'ancienne règle le Z d'un séjour
# « Z sans DR » était dans diag2, donc dans l'identité du profil ; la nouvelle règle le déplace vers mdp (hors pivots). Sans
# toucher aux recettes figées (id_v1, id_courts_v1 : un profil sans diag2 par strate), on lui rend son rôle discriminant :
#   - ref_z_autonomes (référence du magasin 10_references, interne, seuillée n > SEUIL_PIVOT) : strate × code Z × effectif réel,
#     fabriquée depuis prep_data (longs : AN_REF, DUREE_LONGS ; courts : ANS_COURTS, DUREE_COURTS — les périmètres des photographies) ;
#   - poser_z_autonomes : à la sélection, chaque profil sans diag2 est ÉCLATÉ en une ligne par code Z de sa strate, poids réparti
#     au prorata des effectifs réels (niveaux de repli NIVEAUX_Z_AUTONOMES) ; mdp_pose = le Z ; dp_quota = le Z (diag2 sinon) :
#     les quotas « par DP » traitent chaque code Z comme un DP à part entière ; Z non admis au kit jamais posé ; profil sans
#     aucun Z connu dans sa strate : non sélectionnable (compté) ;
#   - decaler_variantes_partagees : les lignes d'un même id_profil (même profil, Z différents) reçoivent des plages de
#     variantes disjointes (id_scenario = id_profil-variante reste unique) ;
#   - hash_das étendu au Z (hash_das_de) ; tenue filtrée sur le mdp posé (habiller_admin).
NIVEAUX_Z_AUTONOMES <- list(long  = list(c("mode_hospit", "sexe", "age", "cage", "ghm2"), c("mode_hospit", "sexe", "cage", "ghm2"), c("mode_hospit", "cage", "racine")),
                            court = list(c("mode_hospit", "sexe", "cage", "ghm2", "duree")))
COLONNES_REF_Z_AUTONOMES <- c("branche", "mode_hospit", "sexe", "age", "cage", "racine", "ghm2", "duree", "mdp", "n")
poser_z_autonomes <- function(d, ref_z, branche, ik = NULL, col_poids = "poids"){
  d <- tibble::as_tibble(d); sans <- is.na(d$diag2)
  d$mdp_pose <- NA_character_; d$dp_quota <- as.character(d$diag2)
  res <- list(d = d, n_profils = as.integer(sum(sans)), n_sans_z = 0L, codes_hors_kit = character(0), codes = character(0))
  if(!any(sans)) return(res)
  manq <- setdiff(COLONNES_REF_Z_AUTONOMES, names(ref_z)); if(length(manq)) stop("poser_z_autonomes : ref_z_autonomes sans les colonnes " %+% paste(manq, collapse = ", ") %+% " (magasin 10_references à régénérer : FORCER_REFS <- TRUE).", call. = FALSE)
  r <- tibble::as_tibble(ref_z); r <- r[r$branche == branche, , drop = FALSE]
  if(!is.null(ik)){ hk <- !dp_admis_kit(r$mdp, ik) | is.na(r$mdp); res$codes_hors_kit <- sort(unique(as.character(r$mdp[hk]))); r <- r[!hk, , drop = FALSE] }
  d$.ord <- seq_len(nrow(d)); z <- d[sans, , drop = FALSE]; if(!"racine" %in% names(z)) z$racine <- substr(as.character(z$ghm2), 1, 5)
  rest <- z; out <- list()
  for(cles in NIVEAUX_Z_AUTONOMES[[branche]]){
    if(nrow(r) == 0 || nrow(rest) == 0) break
    cand <- r |> dplyr::summarise(.n_z = sum(n), .by = dplyr::all_of(c(cles, "mdp")))
    cand$.k <- do.call(cle_strate, unname(as.list(cand[, cles, drop = FALSE]))); rest$.k <- do.call(cle_strate, unname(as.list(rest[, cles, drop = FALSE])))
    h <- dplyr::inner_join(rest, cand[, c(".k", "mdp", ".n_z")] |> dplyr::rename(.mdp_z = mdp), by = ".k", relationship = "many-to-many")
    if(nrow(h) > 0){ h[[col_poids]] <- as.numeric(h[[col_poids]]) * h$.n_z / stats::ave(h$.n_z, h$.ord, FUN = sum); out[[length(out) + 1L]] <- h; rest <- rest[!rest$.ord %in% h$.ord, , drop = FALSE] }
  }
  res$n_sans_z <- as.integer(nrow(rest))
  e <- dplyr::bind_rows(out)
  if(nrow(e) > 0){ e$mdp_pose <- e$.mdp_z; e$dp_quota <- e$.mdp_z; res$codes <- sort(unique(e$.mdp_z)) }
  d[[col_poids]] <- as.numeric(d[[col_poids]])
  tout <- dplyr::bind_rows(d[!sans, , drop = FALSE], e); tout <- tout[order(tout$.ord, tout$mdp_pose, method = "radix"), intersect(names(d), names(tout)), drop = FALSE]
  if(!"racine" %in% names(d)) tout$racine <- NULL
  tout$.ord <- NULL; res$d <- tout
  res
}
texte_z_autonomes <- function(pz) sprintf("Z autonomes : %d profil(s) sans diag2 ; code Z posé depuis ref_z_autonomes (%d code(s) : %s)%s%s", pz$n_profils, length(pz$codes), if(length(pz$codes)) paste(utils::head(pz$codes, 20), collapse = ", ") else "aucun",
  if(pz$n_sans_z > 0) sprintf(" ; %d profil(s) sans aucun Z connu dans leur strate : non sélectionnables", pz$n_sans_z) else "", if(length(pz$codes_hors_kit)) " ; Z non admis au kit, jamais posés : " %+% paste(pz$codes_hors_kit, collapse = ", ") else "")
# Plages de variantes disjointes pour les lignes qui partagent un id_profil (un profil sans diag2 éclaté en plusieurs Z).
decaler_variantes_partagees <- function(p, col_n){
  if(nrow(p) == 0 || !all(c("id_profil", "variante_debut", col_n) %in% names(p)) || !any(duplicated(p$id_profil))) return(p)
  p$variante_debut <- as.integer(p$variante_debut + stats::ave(as.numeric(p[[col_n]]), p$id_profil, FUN = function(v) cumsum(v) - v))
  p
}
# Modes historiques (sans pose à la sélection) : UN code Z tiré par scénario sans diag2, au poids de ref_z_autonomes (mêmes
# niveaux de repli) ; un scénario dont la strate ne connaît aucun Z est retiré (compté, imprimé) — jamais habillé au hasard.
tirer_z_autonomes <- function(d, ref_z, branche, ik = NULL){
  d <- tibble::as_tibble(d); if(!"mdp_pose" %in% names(d)) d$mdp_pose <- NA_character_
  i <- which(is.na(d$diag2) & is.na(d$mdp_pose)); if(length(i) == 0) return(d)
  z <- d[i, setdiff(names(d), "mdp_pose"), drop = FALSE]; z$.w <- 1; z$.i <- i
  pz <- poser_z_autonomes(z, ref_z, branche, ik, col_poids = ".w")$d
  if(nrow(pz) > 0){ ch <- pz |> dplyr::group_by(.i) |> dplyr::slice_sample(n = 1, weight_by = .w) |> dplyr::ungroup(); d$mdp_pose[ch$.i] <- ch$mdp_pose }
  sans <- is.na(d$diag2) & is.na(d$mdp_pose)
  if(any(sans)){ cat(sprintf("Z autonomes : %d scénario(s) sans diag2 dont la strate ne connaît aucun code Z (ref_z_autonomes) : retirés avant l'habillage\n", sum(sans))); d <- d[!sans, , drop = FALSE] }
  d
}

## ---- O. Chantier « redressement de C1 sous la nouvelle nomenclature Z » (journal §31) ----
# CONTEXTE DE DOCTRINE. C1 est une tranche PERMANENTE du corpus final : l'union C1 + C2 + … doit être juste et sans doublon. Or (a) ses
# lignes « Z traité comme maladie » sont les exemples fautifs que la revue clinique a condamnés, et (b) les identités ont déménagé : les
# profils Z de C1 sont au registre sous leur identité d'époque (diag2 = le Z), les campagnes futures portent la nouvelle (diag2 vide, le Z
# dans mdp). Le redressement RÉPARE le contenu et REBRANCHE C1 à l'anti-doublon. Tout est calculable SANS BASE, depuis le livrable seul :
# sous l'ancienne règle, mdp = 'DP' et diag2 = Z équivaut à « DP en Z sans DR », et (mdp = Z, diag2 = X) à « DP en Z avec le DR X ».
# Briques PURES (l'étape etape_redresser_campagne, etapes.R, fait les entrées / sorties) : la règle est LA fonction du §29
# (construire_mdp_diag2) et les référentiels de referentiels/ — aucune règle d'arbitrage ici.
SUFFIXE_ARCHIVE_REDRESSEMENT <- "_avant_redressement_z"
SUFFIXE_COMP_REDRESSEMENT    <- "_comp"
SUFFIXE_REGISTRE_REDRESSEMENT <- "_redressement_z"     # étiquette de campagne du complément de registre : <C>_redressement_z
STATUTS_REDRESSEMENT <- c("conforme", "retype", "redresse_z_autonome", "requalifie", "retire")   # + retype (Q157, §32) : « retypé, contenu inchangé »
STATUT_CRH_REDRESSEMENT <- c(conforme = "CRH valide", retype = "CRH valide (retypé, contenu inchangé)", redresse_z_autonome = "CRH à refaire", requalifie = "CRH à refaire", retire = "CRH à retirer")
MOTIF_NON_RECONSTITUABLE <- "quarantaine du redressement : mdp vide sur un diag2 en Z (couple DP / DR non reconstituable)"
# Motifs de retrait des arbitrages du 2026-12-28 (journal §32) — propres au redressement, à côté des motifs de la règle (MOTIFS_ECART_Z) :
MOTIF_Z_HORS_KIT           <- "Z autonome non admis au kit en position de DP (règle de la sélection d'une campagne nouvelle)"                       # Q159 (b)
MOTIF_RETRAIT_CONSERVATEUR <- "retrait conservateur : une autre tenue du même identifiant est retirée (identifiant retiré en entier)"            # Q158
MOTIF_DOUBLON_REDRESSEMENT <- "doublon né du redressement : même nouvelle identité et même jeu de DAS qu'un scénario gardé (plus petit numéro de variante)"   # Q161
MOTIFS_REDRESSEMENT <- c(MOTIF_NON_RECONSTITUABLE, MOTIF_Z_HORS_KIT, MOTIF_RETRAIT_CONSERVATEUR, MOTIF_DOUBLON_REDRESSEMENT)
# Q169 actée (2026-12-28, journal §33) — sort du code qu'un DAS obligatoire VOULAIT imposer (affection d'un bilan préopératoire Z04802, Z35 d'une obstétrique
# requalifiée), une fois validé contre le kit : colonne das_obligatoire_sort de la table de traçage, à côté du code voulu (das_obligatoire_regle).
SORTS_DAS_OBLIGATOIRE <- c(impose = "imposé tel quel", replie = "replié vers l'ancêtre codable du kit (code d'origine absent du livrable)", non_ajoute = "non ajouté : hors kit, sans ancêtre codable (code d'origine absent du livrable)")
SUFFIXE_REVUE_VERDICTS_Z <- "revue_verdicts_z"   # liste de travail des arbitrages futurs (§32, partie 5)
# (DP, DR) d'ORIGINE d'une ligne de l'ancienne génération — l'inverse exact de l'ancienne règle (prep_data d'avant le §29) :
#   DR vide          -> mdp = 'DP', diag2 = le DP          => mdp 'DP'      : dp = diag2, dr = vide (pour un DP hors Z le DR est perdu : sans effet) ;
#   DP en Z avec DR  -> mdp = le DP (le Z), diag2 = le DR  => mdp = un code : dp = mdp,   dr = diag2.
# mdp VIDE (NA d'habillage d'un corpus historique) : même lecture que 'DP' si diag2 n'est pas un Z (la règle est alors l'identité) ; sur un
# diag2 en Z le couple n'est PAS reconstituable (DP en Z sans DR, ou DR en Z d'un double Z ?) — jamais deviné : reconstituable = FALSE.
dp_dr_ancienne_regle <- function(mdp, diag2){
  mdp <- as.character(mdp); diag2 <- as.character(diag2)
  code <- !is.na(mdp) & nzchar(mdp) & mdp != MDP_SANS_CODE; vide <- is.na(mdp) | !nzchar(mdp)
  tibble::tibble(dp = ifelse(code, mdp, diag2), dr = ifelse(code, diag2, NA_character_),
                 reconstituable = !(vide & !is.na(diag2) & startsWith(diag2, "Z")))
}
# GARDE-FOU DE GÉNÉRATION : le livrable à redresser doit être de l'ANCIENNE règle. Signes de la nouvelle (journal §29) : diag2 vide,
# colonne requalif ou das_obligatoire renseignée, contrat_diag2 au méta. Autre incohérence : un mdp en code hors chapitre XXI (l'ancienne
# règle ne posait dans mdp que 'DP' ou un DP en Z). Retourne list(ancienne, motifs).
generation_livrable_z <- function(df, meta = NULL){
  m <- character(0)
  if(!all(c("mdp", "diag2") %in% names(df))) m <- c(m, "colonnes mdp / diag2 absentes")
  else {
    if(anyNA(df$diag2)) m <- c(m, sum(is.na(df$diag2)) %+% " ligne(s) à diag2 vide (Z autonomes de la nouvelle règle)")
    mdp <- as.character(df$mdp); hz <- !is.na(mdp) & nzchar(mdp) & mdp != MDP_SANS_CODE & !startsWith(mdp, "Z")
    if(any(hz)) m <- c(m, sum(hz) %+% " ligne(s) dont le mdp est un code hors chapitre XXI (ex. " %+% paste(utils::head(unique(mdp[hz]), 3), collapse = ", ") %+% ") : pas un produit de l'ancienne règle")
  }
  for(cc in intersect(COLS_REGLE_Z, names(df))) if(any(!is.na(df[[cc]]) & nzchar(as.character(df[[cc]])))) m <- c(m, "colonne " %+% cc %+% " renseignée (nouvelle règle)")
  if(!is.null(meta$contrat_diag2)) m <- c(m, "méta : contrat_diag2 présent (livrable produit sous la nouvelle règle)")
  list(ancienne = length(m) == 0, motifs = m)
}
# redresser_livrable_z(df, doctrine, ik, typo) : df = le livrable d'ORIGINE (ancienne règle, les deux branches). Chaque ligne passe au
# référentiel des verdicts (construire_mdp_diag2 sur le couple (DP, DR) reconstitué), puis aux arbitrages du 2026-12-28 (journal §32) :
#   conforme             : INCHANGÉE (aucune colonne touchée) ;
#   retype               : conforme dont SEULE la classe DPEC / TPEC change sous la typologie Q145 (le code Z du mdp est lu) — « retypé, contenu
#                          inchangé » : aucune autre colonne touchée, CRH valide (la classe n'entre pas dans le prompt de génération) — Q157 ;
#   redresse_z_autonome  : diag2 devient VIDE — Z autonome (mdp = le Z ; Z imposé « affection en DAS » : l'ancien diag2 passe en DAS) ou
#                          surveillance Z08 / Z09 d'un transplanté (règle S2 : le Z94 prend le mdp, requalif = le Z d'origine — comptée, Q156) ;
#                          lettre « 0 » là où la colonne est portée ; typologie recalculée (Q145) ;
#   requalifie           : la maladie garde diag2, mdp = 'DP', requalif = le Z d'origine ; typologie recalculée ;
#   retire               : écartable (motif de la règle), code Z SANS verdict au référentiel, couple non reconstituable (Q159 a) ; Z autonome dont
#                          le mdp n'est pas admis au kit en position de DP (Q159 b : la règle de la sélection, Q147) ; IDENTIFIANT ENTIER dès qu'une
#                          de ses tenues est retirée (Q158, « retrait conservateur ») ; doublon né du redressement (Q161 : deux scénarios de même
#                          nouvelle identité et même jeu de DAS — celui de plus petit numéro de variante est gardé). La ligne sort du livrable.
# das_obligatoire (Z35 d'un requalifié, affection d'un bilan préopératoire) : validé contre le kit et ajouté à la liste livrée (Q142).
# id_profil, id_scenario, variante et hash_das tels qu'ENREGISTRÉS : jamais touchés (hash au tiré, §28). Pour les lignes dont l'identité a
# déménagé (redresse_z_autonome), la NOUVELLE identité est calculée à côté, par les recettes inchangées (id_v1 sur pivots + graine, id_courts_v1
# sur les pivots — diag2 vide) et hash_das_de étendu au Z (§29), sur les DAS LIVRÉS d'avant (Q154) : id_profil_reinscrit, hash_das_reinscrit.
# Garde : la recette doit d'abord REDONNER l'id_profil enregistré depuis les colonnes d'avant (n_id_non_reproduits, l'étape s'arrête sinon).
# Retourne list(apres (toutes les lignes, dans l'ordre, retirées comprises), tracage (une ligne par ligne du livrable), n_id_non_reproduits,
# das_obligatoire (compte rendu Q142)).
redresser_livrable_z <- function(df, doctrine, ik = NULL, typo = NULL){
  d <- tibble::as_tibble(df); n <- nrow(d)
  manq <- setdiff(c("branche", "id_scenario", "id_profil", "hash_das", "mdp", "diag2", "diagnostic_associes"), names(d)); if(length(manq)) stop("redresser_livrable_z : colonnes manquantes : " %+% paste(manq, collapse = ", "), call. = FALSE)
  for(cc in setdiff(COLS_REGLE_Z, names(d))) d[[cc]] <- NA_character_
  avant <- d
  o <- dp_dr_ancienne_regle(d$mdp, d$diag2); res <- construire_mdp_diag2(o$dp, o$dr, doctrine)
  statut <- ifelse(!o$reconstituable | res$cas == "ecarte", "retire", ifelse(res$cas == "conforme", "conforme", ifelse(is.na(res$diag2), "redresse_z_autonome", "requalifie")))
  motif <- ifelse(!o$reconstituable, MOTIF_NON_RECONSTITUABLE, res$motif_ecart); motif[statut != "retire"] <- NA_character_
  code_z <- ifelse(!is.na(o$dp) & startsWith(o$dp, "Z"), o$dp, NA_character_)
  conf <- statut == "conforme"; mdp0 <- as.character(d$mdp); mdp0[is.na(mdp0) | !nzchar(mdp0)] <- MDP_SANS_CODE
  if(any(conf & (res$mdp != mdp0 | !meme_code(res$diag2, d$diag2)))) stop("redresser_livrable_z : une ligne conforme ne redonne pas son (mdp, diag2) d'origine (défaut de la reconstitution).", call. = FALSE)
  chg <- statut %in% c("redresse_z_autonome", "requalifie")
  d$mdp[chg] <- res$mdp[chg]; d$diag2[chg] <- res$diag2[chg]; d$requalif[chg] <- res$requalif[chg]; d$das_obligatoire[chg] <- res$das_obligatoire[chg]
  obl_regle <- rep(NA_character_, n); obl_regle[chg] <- res$das_obligatoire[chg]   # Q169 actée (§33) : le code VOULU par la règle, avant validation contre le kit
  ro <- appliquer_das_obligatoire(d[chg, , drop = FALSE], ik); d[chg, ] <- ro$df
  # Q169 : sort du code voulu — jamais invisible. Replié ou non ajouté : le code d'origine n'est plus dans le livrable ; il reste dans la table de traçage.
  obl_sort <- ifelse(is.na(obl_regle), NA_character_, ifelse(is.na(d$das_obligatoire), SORTS_DAS_OBLIGATOIRE[["non_ajoute"]], ifelse(meme_code(obl_regle, d$das_obligatoire), SORTS_DAS_OBLIGATOIRE[["impose"]], SORTS_DAS_OBLIGATOIRE[["replie"]])))
  # Q159 (b) : le mdp d'un Z autonome se valide contre le kit comme à la sélection d'une campagne nouvelle (dp_admis_kit, Q147) — sinon retiré
  hk <- statut == "redresse_z_autonome" & !is.null(ik) & !dp_admis_kit(d$mdp, ik)
  statut[hk] <- "retire"; motif[hk] <- MOTIF_Z_HORS_KIT
  # Q158 : retrait de l'IDENTIFIANT ENTIER dès qu'une de ses tenues est retirée (courts historiques : 2 tenues par id_scenario)
  cle_id <- paste(d$branche, d$id_scenario, sep = "\r"); cons <- statut != "retire" & cle_id %in% cle_id[statut == "retire"]
  statut[cons] <- "retire"; motif[cons] <- MOTIF_RETRAIT_CONSERVATEUR
  # Nouvelle identité des lignes dont le diag2 devient vide : recettes INCHANGÉES, diag2 vide ; hash étendu au Z, sur les DAS livrés d'avant
  red <- statut == "redresse_z_autonome"
  idp <- rep(NA_character_, n); hsh <- rep(NA_character_, n); non_repro <- 0L
  recette <- function(x, court) if(court) id_profil_courts_de(x) else id_profil_de(dplyr::mutate(x, diagnostic_associes = graine))
  for(b in c("long", "court")){
    i <- which(red & d$branche == b); if(length(i) == 0) next
    non_repro <- non_repro + sum(recette(avant[i, , drop = FALSE], b == "court") != avant$id_profil[i])
    idp[i] <- recette(d[i, , drop = FALSE], b == "court"); hsh[i] <- hash_das_de(avant$diagnostic_associes[i], d$mdp[i])
  }
  # Q161 : doublons NÉS du redressement — deux scénarios (identifiants différents) de même nouvelle identité et même jeu de DAS : UN seul reste,
  # celui de plus petit numéro de variante (puis d'identifiant) ; l'autre est retiré EN ENTIER (toutes ses tenues)
  if(any(red)){
    cle_n <- paste(idp, hsh, sep = "\r"); vr <- if("variante" %in% names(d)) suppressWarnings(as.numeric(d$variante)) else rep(NA_real_, n); vr[is.na(vr)] <- Inf
    sc <- unique(tibble::tibble(id = cle_id[red], v = vr[red])); sc <- sc[!duplicated(sc$id), , drop = FALSE]; sc <- sc[order(sc$v, sc$id, method = "radix"), , drop = FALSE]
    pris <- character(0); perdants <- character(0)
    for(s in sc$id){ k <- unique(cle_n[red & cle_id == s]); if(any(k %in% pris)) perdants <- c(perdants, s) else pris <- c(pris, k) }
    dup <- cle_id %in% perdants
    statut[dup] <- "retire"; motif[dup] <- MOTIF_DOUBLON_REDRESSEMENT
  }
  red <- statut == "redresse_z_autonome"; req <- statut == "requalifie"; chg <- red | req; conf <- statut == "conforme"
  idp[!red] <- NA_character_; hsh[!red] <- NA_character_
  if("lettre" %in% names(d)) d$lettre[red & !is.na(d$lettre)] <- LETTRE_SANS_DIAG
  # Typologie (Q145) : recalculée sur les lignes dont le contenu change ; âge numérique chez les courts (le livrable unifié le porte en texte)
  typer <- function(x){ if(nrow(x) == 0 || is.null(typo)) return(x[, intersect(c("DPEC", "TPEC"), names(x)), drop = FALSE])
    crt <- x$branche == "court"; x$.age <- NA_real_; out <- x[, 0]; out$DPEC <- NA_character_; out$TPEC <- NA_character_
    if(any(crt)){ xc <- x[crt, , drop = FALSE]; xc$.age <- suppressWarnings(as.numeric(xc$age)); t <- typologie_sejour(xc, typo, col_age = ".age", col_duree = "duree"); out$DPEC[crt] <- t$DPEC; out$TPEC[crt] <- t$TPEC }
    if(any(!crt)){ t <- typologie_sejour(x[!crt, , drop = FALSE], typo, col_age = "age", col_duree = "duree"); out$DPEC[!crt] <- t$DPEC; out$TPEC[!crt] <- t$TPEC }
    out }
  if(!is.null(typo) && all(c("DPEC", "TPEC", "ghm2", "age") %in% names(d))){
    if(any(chg)){ t <- typer(d[chg, , drop = FALSE]); d$DPEC[chg] <- t$DPEC; d$TPEC[chg] <- t$TPEC }
    # Q157 : conformes RE-TYPÉES. Q145 ne peut changer la classe que d'une ligne dont le mdp PORTE un code : la classe est calculée deux fois, mdp lu
    # (Q145) et mdp masqué (lecture d'époque) ; seul cet écart — l'effet de Q145, isolé de toute autre cause — fait retyper la ligne.
    cand <- which(conf & !is.na(d$mdp) & nzchar(as.character(d$mdp)) & d$mdp != MDP_SANS_CODE)
    if(length(cand)){ x <- d[cand, , drop = FALSE]; t1 <- typer(x); x$mdp <- NA_character_; t0 <- typer(x)
      rt <- !meme_code(t1$DPEC, t0$DPEC) | !meme_code(t1$TPEC, t0$TPEC)
      if(any(rt)){ j <- cand[rt]; d$DPEC[j] <- t1$DPEC[rt]; d$TPEC[j] <- t1$TPEC[rt]; statut[j] <- "retype" } }
  }
  col <- function(x, cc) if(cc %in% names(x)) as.character(x[[cc]]) else rep(NA_character_, nrow(x))
  tr <- tibble::tibble(id_scenario = as.character(d$id_scenario), branche = as.character(d$branche),
                       tenue = as.integer(stats::ave(seq_len(n), d$branche, d$id_scenario, FUN = seq_along)),
                       statut = statut, statut_crh = unname(STATUT_CRH_REDRESSEMENT[statut]), motif = motif, code_z = code_z, action = res$action,
                       surveillance_transplante = statut == "redresse_z_autonome" & !is.na(d$requalif),
                       mdp_avant = col(avant, "mdp"), diag2_avant = col(avant, "diag2"), DPEC_avant = col(avant, "DPEC"), TPEC_avant = col(avant, "TPEC"), nb_das_avant = col(avant, "nb_das"), diagnostic_associes_avant = col(avant, "diagnostic_associes"),
                       mdp_apres = col(d, "mdp"), diag2_apres = col(d, "diag2"), requalif = col(d, "requalif"), das_obligatoire = col(d, "das_obligatoire"), das_obligatoire_regle = obl_regle, das_obligatoire_sort = obl_sort, DPEC_apres = col(d, "DPEC"), TPEC_apres = col(d, "TPEC"), nb_das_apres = col(d, "nb_das"), diagnostic_associes_apres = col(d, "diagnostic_associes"),
                       id_profil = as.character(d$id_profil), variante = col(d, "variante"), hash_das = as.character(d$hash_das), id_profil_reinscrit = idp, hash_das_reinscrit = hsh,
                       das_livres_differents_du_tire = hash_das_de(avant$diagnostic_associes) != as.character(avant$hash_das))
  ret <- statut == "retire"; for(cc in grep("_apres$", names(tr), value = TRUE)) tr[[cc]][ret] <- NA_character_; tr$requalif[ret] <- NA_character_; tr$das_obligatoire[ret] <- NA_character_; tr$das_obligatoire_sort[ret] <- NA_character_   # das_obligatoire_regle reste lisible sur une ligne retirée
  list(apres = d, tracage = tr, n_id_non_reproduits = as.integer(non_repro), das_obligatoire = ro[setdiff(names(ro), "df")])
}
# Comptes du redressement : par nature × branche ; retirés par motif × branche ; par code Z × nature × branche ; codes Z SANS verdict au
# référentiel (quarantaine du redressement) ; lignes des arbitrages du 2026-12-28 (retraits conservateurs, doublons, Z hors kit, S2, retypées).
comptes_redressement <- function(tr){
  par <- function(d, cols) if(nrow(d) == 0) tibble::as_tibble(stats::setNames(c(replicate(length(cols), character(0), simplify = FALSE), list(integer(0))), c(cols, "n"))) else
    d |> dplyr::summarise(n = dplyr::n(), .by = dplyr::all_of(cols)) |> dplyr::arrange(dplyr::across(dplyr::all_of(cols)))
  ret <- tr[tr$statut == "retire", , drop = FALSE]; nb <- function(m) as.integer(sum(ret$motif %in% m))
  list(lignes = nrow(tr), par_statut = par(tr, c("branche", "statut")), retires_par_motif = par(ret, c("branche", "motif")),
       par_code_z = par(tr[!is.na(tr$code_z), , drop = FALSE], c("branche", "code_z", "statut")),
       sans_verdict = par(ret[ret$motif %in% MOTIFS_ECART_Z[["hors_referentiel"]], , drop = FALSE], c("branche", "code_z")),
       non_reconstituables = nb(MOTIF_NON_RECONSTITUABLE), retraits_conservateurs = nb(MOTIF_RETRAIT_CONSERVATEUR), doublons_du_redressement = nb(MOTIF_DOUBLON_REDRESSEMENT), z_hors_kit = nb(MOTIF_Z_HORS_KIT),
       codes_origine_perdus = par(tr[tr$das_obligatoire_sort %in% SORTS_DAS_OBLIGATOIRE[c("replie", "non_ajoute")], , drop = FALSE], c("branche", "das_obligatoire_regle", "das_obligatoire", "das_obligatoire_sort")),   # Q169 : PAR CODE
       surveillance_transplante = as.integer(sum(tr$surveillance_transplante)), retypees = as.integer(sum(tr$statut == "retype")),
       das_livres_differents_du_tire = as.integer(sum(tr$das_livres_differents_du_tire & tr$statut == "redresse_z_autonome")))
}
# Extraits pour l'aval — EXACTEMENT des extraits de la table de traçage :
#   lignes_comp_redressement  : indices des lignes dont le CONTENU a changé (redressées + requalifiées) -> scenarios_<C>_comp.parquet ; les lignes
#                               retypées n'y sont pas (contenu inchangé : pas un CRH à refaire) ;
#   retraits_redressement     : les id_scenario retirés, avec motif — la liste de suppression des CRH. Depuis Q158 un identifiant est toujours retiré
#                               EN ENTIER (arrêt sinon) ; avertissement DANS le fichier (colonne note) : chez les courts historiques, 2 tenues
#                               partagent un id_scenario (convention v7.1.2).
lignes_comp_redressement <- function(tr) which(tr$statut %in% c("redresse_z_autonome", "requalifie"))
NOTE_RETRAITS_COURTS <- "courts historiques : 2 tenues partagent un id_scenario (convention v7.1.2) — un identifiant retiré couvre donc les deux lignes / CRH"
retraits_redressement <- function(tr){
  tot <- tr |> dplyr::summarise(lignes_identifiant = dplyr::n(), .by = c(branche, id_scenario))
  r <- tr[tr$statut == "retire", , drop = FALSE] |> dplyr::summarise(motif = paste(unique(motif), collapse = " | "), code_z = paste(unique(code_z[!is.na(code_z)]), collapse = " "), lignes_retirees = dplyr::n(), .by = c(branche, id_scenario)) |>
    dplyr::left_join(tot, by = c("branche", "id_scenario")) |> dplyr::arrange(branche, id_scenario)
  if(any(r$lignes_retirees != r$lignes_identifiant)) stop("retraits_redressement : un identifiant n'est retiré qu'en partie (défaut du retrait conservateur, Q158).", call. = FALSE)
  r$note <- ifelse(r$branche == "court", NOTE_RETRAITS_COURTS, "")
  r[, c("id_scenario", "branche", "motif", "code_z", "lignes_retirees", "lignes_identifiant", "note")]
}
# COMPLÉMENT DE REGISTRE : chaque scénario dont l'identité a déménagé est RÉ-INSCRIT sous sa nouvelle identité (id_profil_reinscrit,
# hash_das_reinscrit), dans un fichier À PART (registre_<C>_redressement_z.parquet, étiquette <C>_redressement_z — un complément de
# ré-inscription, PAS une campagne) : les inscriptions d'époque ne sont ni modifiées ni réécrites, les retirés ne sont pas ré-inscrits.
# Arbitrage du 2026-12-28 (§32, partie 4) : le complément est RÉGÉNÉRÉ EN BLOC à chaque exécution — les lignes d'un complément précédent
# (étiquette) sont ignorées, jamais reconduites : une sortie d'avant est périmée. Un scénario = un couple (id_profil, hash_das).
#   - couple déjà au registre sous une AUTRE campagne -> non ré-inscrit, compté ; la correspondance pointe l'inscription existante ;
#   - sinon -> variante numérotée APRÈS la variante maximale de ce profil au registre hors complément (les codes Z d'une même strate partagent
#     un id_profil, Q140 : jamais deux fois le même id_scenario).
# Retourne list(lignes (le complément entier), correspondance (id_profil, hash_das -> id_scenario, variante, campagne : COMPLÈTE, Q155),
# n_nouvelles, n_deja_ailleurs, n_precedentes (lignes du complément précédent), n_reconduites (couples communs aux deux), n_doublons_internes
# (0 attendu depuis Q161)).
complement_registre_redressement <- function(tr, apres, registre_lignes, etiquette, date = as.character(Sys.Date())){
  i <- which(tr$statut == "redresse_z_autonome")
  cand <- tibble::tibble(id_profil = tr$id_profil_reinscrit[i], hash_das = tr$hash_das_reinscrit[i], branche = tr$branche[i], population = if("population" %in% names(apres)) as.character(apres$population[i]) else NA_character_,
                         DPEC = tr$DPEC_apres[i], .ord = paste(tr$branche[i], tr$mdp_apres[i], tr$id_scenario[i], tr$tenue[i], sep = "\r"))
  cand <- cand[order(cand$.ord, method = "radix"), , drop = FALSE]; cle <- function(x) paste(x$id_profil, x$hash_das, sep = "\r")
  # scénarios distincts : les 2 tenues d'un court historique (même id_scenario, même jeu de DAS) n'en font qu'un — pas un doublon
  n_scen <- dplyr::n_distinct(paste(tr$branche[i], tr$id_scenario[i], tr$id_profil_reinscrit[i], tr$hash_das_reinscrit[i], sep = "\r"))
  cand <- cand[!duplicated(cle(cand)), , drop = FALSE]; n_dup <- as.integer(n_scen - nrow(cand))
  reg <- normaliser_registre(registre_lignes); ex <- reg[reg$campagne == etiquette, , drop = FALSE]; autres <- reg[reg$campagne != etiquette, , drop = FALSE]
  ailleurs <- cle(cand) %in% cle(autres)
  nv <- cand[!ailleurs, , drop = FALSE]
  if(nrow(nv) > 0){
    vmax <- if(nrow(autres)) tapply(autres$variante, autres$id_profil, max) else numeric(0); base <- unname(vmax[nv$id_profil]); base[is.na(base)] <- 0L
    nv$variante <- as.integer(base + stats::ave(seq_len(nrow(nv)), nv$id_profil, FUN = seq_along)); nv$id_scenario <- id_scenario_de(nv$id_profil, nv$variante)
    nv$campagne <- etiquette; nv$diag2 <- NA_character_; nv$date <- date
  }
  lignes <- normaliser_registre(if(nrow(nv) > 0) nv[, COLONNES_REGISTRE] else reg[0, , drop = FALSE])
  ail <- autres[match(cle(cand)[ailleurs], cle(autres)), c("id_profil", "hash_das", "id_scenario", "variante", "campagne"), drop = FALSE]
  list(lignes = lignes, correspondance = dplyr::bind_rows(lignes[, c("id_profil", "hash_das", "id_scenario", "variante", "campagne")], ail), n_nouvelles = nrow(nv), n_deja_ailleurs = as.integer(sum(ailleurs)),
       n_precedentes = nrow(ex), n_reconduites = as.integer(sum(cle(lignes) %in% cle(ex))), n_doublons_internes = n_dup)
}
# LISTE DE TRAVAIL des arbitrages futurs (§32, partie 5) : chaque code Z du référentiel — code, libellé, verdict, action machine — et son volume
# dans le livrable passé (lignes où le code est en diag2, lignes où il est en mdp, par branche), trié par volume décroissant. Support des
# arbitrages de quarantaine restants, que le médecin DIM fera par versions successives de z_sans_dr.csv : AUCUN verdict n'est modifié ici.
# Les codes Z rencontrés dans le livrable mais ABSENTS du référentiel sont listés aussi (au_referentiel = FALSE, verdict vide) : ce sont ceux
# que le redressement met en quarantaine faute de verdict.
revue_verdicts_z <- function(df, doctrine){
  z <- doctrine$z_ref; d <- tibble::as_tibble(df)
  cpt <- function(col, b){ v <- as.character(d[[col]][d$branche == b]); v <- v[!is.na(v) & startsWith(v, "Z")]; t <- table(v); stats::setNames(as.integer(t), names(t)) }
  n <- list(n_diag2_long = cpt("diag2", "long"), n_mdp_long = cpt("mdp", "long"), n_diag2_court = cpt("diag2", "court"), n_mdp_court = cpt("mdp", "court"))
  codes <- union(z$code, sort(unique(unlist(lapply(n, names)))))
  r <- tibble::tibble(code = codes, libelle = z$libelle[match(codes, z$code)], verdict = z$verdict[match(codes, z$code)], action = z$action[match(codes, z$code)], au_referentiel = codes %in% z$code)
  for(k in names(n)){ v <- unname(n[[k]][codes]); v[is.na(v)] <- 0L; r[[k]] <- as.integer(v) }
  r$n_total <- as.integer(r$n_diag2_long + r$n_mdp_long + r$n_diag2_court + r$n_mdp_court)
  r[order(-r$n_total, r$code, method = "radix"), , drop = FALSE]
}
