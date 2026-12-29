###############################################################################
# demo/generateur_donnees_fictives.R — générateur de données PMSI FICTIVES (source unique)
#
# Extrait de tests/test_chaines_sqlite.R (chantier « packaging + démo ») : les tests le
# sourcent depuis ici, le mode démo aussi (demo/creer_base_demo.R). AUCUNE donnée réelle :
# tirages aléatoires uniformes dans de petits pools de codes ; aucune validité épidémiologique.
#
# generer_donnees_fictives(db_file, n_sejours = 4000L, annees = c(17L, 20L, 26L), graine = 20260907L)
#   écrit dans la base SQLite `db_file` les vues attendues par les chaînes dbplyr du pipeline :
#   PRD_VUE_MCOBL_20<an>.{fixe, um, diag, rgp} pour chaque millésime, nomgen.finessgeo,
#   prd_vue_nompmsi.mco_diag_niveau, prd_vue_nompmsi.all_cim10_caract_patient ; plus deux jeux
#   de fixtures contrôlées sur le dernier millésime (écart B1-10 : IDENT_B110 ; fusion E669 :
#   IDENT_FUSION, GHM 88M991). Retourne (invisible) la liste des paramètres et fixtures.
#   Même graine + mêmes paramètres = même base (ordre des tirages figé : ne pas réordonner).
#
# Prérequis : DBI, RSQLite, dplyr, tidyr, purrr, tibble.
###############################################################################
generer_donnees_fictives <- function(db_file, n_sejours = 4000L, annees = c(17L, 20L, 26L), graine = 20260907L){
  for(p in c("DBI", "RSQLite", "dplyr", "tidyr", "purrr", "tibble")) if(!requireNamespace(p, quietly = TRUE)) stop("Paquet manquant : ", p)
  stopifnot(is.numeric(n_sejours), n_sejours >= 100, length(annees) >= 1, all(annees %in% 0:99))
  N <- as.integer(n_sejours); annees <- as.integer(annees)
  set.seed(graine)
  pool_das <- c("I10","I110","E1120","E1128","E102","E785","J449","N189","N185","F172","I48","G20","M199",
                "R2630","F050","F102","N083","E1198","I509","I500","K802","J440","C189","Z511","D649","E669","E6690","E6602","E6600")
  pool_ghm <- c("04M053","05M093","06C041","10M021","03K021","14Z081","90Z001","06C042","14Z13A")
  pool_dp  <- c("J449","I500","E1120","E102","Z511","K802","I10","E6690")
  chroniques <- c("I10","I110","E1120","E1128","E102","E785","J449","N189","N185","F172","I48","G20","M199","E1198","I509","I500","J440","C189","E669","E6690","E6602","E6600")
  conn0 <- DBI::dbConnect(RSQLite::SQLite(), db_file); on.exit(DBI::dbDisconnect(conn0), add = TRUE)
  gen_annee <- function(an){
    ident <- seq_len(N) + an * 100000
    fixe <- tibble::tibble(
      anonyme = sample(1:(N * 0.7), N, replace = TRUE), ident = ident,
      dp = sample(pool_dp, N, replace = TRUE), dr = NA_character_,
      age = sample(0:95, N, replace = TRUE), sexe = sample(c("1","2"), N, replace = TRUE),
      provenance = sample(c("5","8",NA), N, replace = TRUE), modesortie = sample(c("8","9","7"), N, replace = TRUE, prob = c(8,1,1)),
      destination = sample(c("1","2",NA), N, replace = TRUE), duree = sample(c(0,0,1,2,3,4,5,8,12,30), N, replace = TRUE),
      rumdudp = 1L, nbda = sample(0:8, N, replace = TRUE), ghm2 = sample(pool_ghm, N, replace = TRUE),
      passage_urg = sample(c("5","U","V","0"), N, replace = TRUE), nbrum = sample(1:2, N, replace = TRUE, prob = c(8, 2)),
      raac = sample(c("0","1"), N, replace = TRUE))
    fixe$dr[fixe$dp == "Z511"] <- "C189"
    um <- fixe |> dplyr::select(ident, nbrum, duree) |> tidyr::uncount(nbrum, .id = "rum") |>
      dplyr::mutate(finessgeo = sample(c("750100042","750100075","920100013"), dplyr::n(), replace = TRUE),
                    type_hospum_1 = ifelse(duree == 0 & runif(dplyr::n()) < 0.5, "P", "C"),
                    type_rum_1 = sample(c("01A","07A","27","04","06","10","10","10"), dplyr::n(), replace = TRUE)) |>
      dplyr::select(ident, rum, finessgeo, type_hospum_1, type_rum_1)
    diag <- fixe |> dplyr::select(ident, dp, nbda) |>
      dplyr::mutate(das = purrr::map(nbda, ~ sample(pool_das, .x, replace = FALSE))) |>
      tidyr::unnest(das) |> dplyr::transmute(ident, rum = 1L, diag = das, typ_diag = 5L) |>
      dplyr::bind_rows(fixe |> dplyr::transmute(ident, rum = 1L, diag = dp, typ_diag = 1L))
    rgp <- fixe |> dplyr::transmute(ident, ghmv2023 = ghm2, ghmv2021 = ghm2)
    DBI::dbWriteTable(conn0, paste0("PRD_VUE_MCOBL_20", an, ".fixe"), as.data.frame(fixe), overwrite = TRUE)
    DBI::dbWriteTable(conn0, paste0("PRD_VUE_MCOBL_20", an, ".um"), as.data.frame(um), overwrite = TRUE)
    DBI::dbWriteTable(conn0, paste0("PRD_VUE_MCOBL_20", an, ".diag"), as.data.frame(diag), overwrite = TRUE)
    DBI::dbWriteTable(conn0, paste0("PRD_VUE_MCOBL_20", an, ".rgp"), as.data.frame(rgp), overwrite = TRUE)
  }
  for(an_ in annees) gen_annee(an_)
  # Fixtures contrôlées (écart B1-10), sur le dernier millésime (26 par défaut)
  an_fx <- max(annees); tbl_fx <- function(x) paste0("PRD_VUE_MCOBL_20", an_fx, ".", x)
  IDENT_B110 <- c(hc_sc = 99001, hc_uhcd = 99002, uhcd_seul = 99003, ger_sc = 99004) + an_fx * 100000
  invisible(DBI::dbAppendTable(conn0, tbl_fx("fixe"), as.data.frame(tibble::tibble(
    anonyme = 999001:999004, ident = unname(IDENT_B110), dp = "J449", dr = NA_character_, age = 70, sexe = "1",
    provenance = "8", modesortie = "8", destination = "1", duree = 5, rumdudp = 1L, nbda = 2L, ghm2 = "04M053",
    passage_urg = "0", nbrum = c(2L, 2L, 1L, 2L), raac = "0"))))
  invisible(DBI::dbAppendTable(conn0, tbl_fx("um"), as.data.frame(tibble::tibble(
    ident = c(rep(IDENT_B110[["hc_sc"]], 2), rep(IDENT_B110[["hc_uhcd"]], 2), IDENT_B110[["uhcd_seul"]], rep(IDENT_B110[["ger_sc"]], 2)),
    rum = c(1L, 2L, 1L, 2L, 1L, 1L, 2L), finessgeo = "750100042", type_hospum_1 = "C",
    type_rum_1 = c("10", "01A", "10", "07A", "07A", "27", "01A")))))
  invisible(DBI::dbAppendTable(conn0, tbl_fx("diag"), as.data.frame(tibble::tibble(ident = rep(unname(IDENT_B110), each = 2), rum = 1L, diag = rep(c("I10", "E785"), 4), typ_diag = 5L))))
  # Fixture fusion E669 (chantier conversion) : deux séjours identiques sauf DP E6690 / E6600 sur un
  # GHM dédié 88M991 -> deux profils n = 1 (<= SEUIL_PIVOT = 1) qui fusionnent (n = 2 > seuil) après conversion.
  IDENT_FUSION <- c(99101, 99102) + an_fx * 100000
  invisible(DBI::dbAppendTable(conn0, tbl_fx("fixe"), as.data.frame(tibble::tibble(
    anonyme = 999101:999102, ident = IDENT_FUSION, dp = c("E6690", "E6600"), dr = NA_character_, age = 72, sexe = "2",
    provenance = "8", modesortie = "8", destination = "1", duree = 6, rumdudp = 1L, nbda = 1L, ghm2 = "88M991",
    passage_urg = "0", nbrum = 1L, raac = "0"))))
  invisible(DBI::dbAppendTable(conn0, tbl_fx("um"), as.data.frame(tibble::tibble(
    ident = IDENT_FUSION, rum = 1L, finessgeo = "750100042", type_hospum_1 = "C", type_rum_1 = "10"))))
  invisible(DBI::dbAppendTable(conn0, tbl_fx("diag"), as.data.frame(tibble::tibble(ident = IDENT_FUSION, rum = 1L, diag = "I48", typ_diag = 5L))))
  # Fixtures « règle mdp / diag2 — référentiel Z sans DR » (journal §29, complément point 4) : au moins un cas de CHAQUE branche
  # de la règle, sur le dernier millésime et un GHM dédié (23M201), ajoutés APRÈS les tirages aléatoires et sans en consommer
  # (aucun sample() ici) : les séjours aléatoires de la base restent identiques, octet pour octet. Cas GARDÉS : 4 séjours longs
  # (durée 5, 4 DAS identiques) + 4 courts (durée 1, 2 DAS) chacun, pour franchir SEUIL_PIVOT et traverser la chaîne jusqu'au
  # livrable ; cas ÉCARTÉS : 2 séjours longs chacun (comptés par motif à l'extraction, jamais au catalogue) ; mesure Q-a : 1 séjour.
  etat_alea <- get(".Random.seed", envir = globalenv())   # l'état du générateur aléatoire est restauré après ce bloc : les tirages qui suivent (niveaux des DAS) restent ceux d'avant le chantier
  FIXTURES_Z <- tibble::tribble(
    ~cas,                     ~dp,    ~dr,    ~garde,
    "sans_dr_autonome",       "Z431", NA,     TRUE,    # SANS_DR, DR vide            -> Z autonome (mdp = Z431, diag2 vide)
    "sans_dr_avec_maladie",   "Z940", "N185", TRUE,    # SANS_DR, DR maladie         -> conforme (mdp = Z940, diag2 = N185)
    "requalif_z03",           "Z038", "K359", TRUE,    # REQUALIFIER, DR maladie     -> la maladie prend le DP, requalif = Z038
    "requalif_z35",           "Z350", "O244", TRUE,    # REQUALIFIER Z35             -> idem + Z350 en DAS obligatoire
    "requalif_z03_autonome",  "Z038", NA,     TRUE,    # REQUALIFIER Z03, DR vide    -> Z autonome (« suspicion infirmée »)
    "double_z_admis",         "Z421", "Z853", TRUE,    # double Z, DR dans la liste  -> conforme (mdp = Z421, diag2 = Z853)
    "double_z_s2",            "Z090", "Z940", TRUE,    # double Z, Z09 × Z94         -> requalifié : le Z94 prend le mdp, diag2 vide
    "dr_requis_absent",       "Z511", NA,     FALSE,   # DR_REQUIS, DR vide          -> écarté
    "dr_requis_symptome",     "Z511", "R53",  FALSE,   # DR_REQUIS, DR symptôme      -> écarté
    "requalif_z35_sans_dr",   "Z350", NA,     FALSE,   # REQUALIFIER hors Z03 / Z04  -> écarté
    "double_z_ecarte",        "Z511", "Z512", FALSE,   # double Z non admis          -> écarté
    "quarantaine",            "Z712", NA,     FALSE,   # QUARANTAINE                 -> écarté
    "a_arbitrer",             "Z450", "I495", FALSE,   # verdict ambigu non mappé    -> écarté
    "hors_referentiel",       "Z370", NA,     FALSE,   # Z absent du référentiel     -> écarté
    "dr_hors_champ",          "Z511", "W19",  FALSE,   # DR ni maladie ni symptôme ni Z -> écarté
    "dp_hors_z_dr_perdu",     "J449", "I10",  NA,      # DP hors Z à DR rempli       -> conforme, DR perdu (mesure Q-a) : 1 séjour
    # Micro-lot Q165 (journal §35) — action « Z imposé » (guide, règle D3 ; v2 du référentiel), ajoutés À LA SUITE : les identifiants des cas précédents ne bougent pas
    "z_impose_maladie",       "Z04801", "G473",  TRUE,    # Z_IMPOSE, DR maladie       -> conforme (mdp = Z04801, diag2 = G473), JAMAIS requalifié
    "z_impose_symptome",      "Z04801", "R0683", TRUE,    # Z_IMPOSE, DR symptôme      -> conforme (mdp = Z04801, diag2 = R0683 : le symptôme en diag2)
    "z_impose_das",           "Z04802", "N390",  TRUE,    # Z_IMPOSE_DAS, DR maladie   -> Z autonome (mdp = Z04802, diag2 vide), N390 en DAS obligatoire
    "z_impose_das_dr_z",      "Z04802", "Z950",  FALSE)   # Z_IMPOSE_DAS, DR en Z      -> écarté (motif propre, Q163 option A)
  DAS_FIXTURES_Z <- c("E785", "J449", "N189", "F172")
  fz <- purrr::pmap(FIXTURES_Z, function(cas, dp, dr, garde){
    durees <- if(is.na(garde)) 5 else if(garde) c(rep(5, 4), rep(1, 4)) else c(5, 5)
    tibble::tibble(cas = cas, dp = dp, dr = dr, duree = durees)
  }) |> purrr::list_rbind()
  fz$ident <- 99200 + seq_len(nrow(fz)) + an_fx * 100000; fz$anonyme <- 999200L + seq_len(nrow(fz)); fz$nbda <- ifelse(fz$duree >= 3, 4L, 2L)
  IDENT_Z <- split(fz$ident, factor(fz$cas, unique(fz$cas)))
  invisible(DBI::dbAppendTable(conn0, tbl_fx("fixe"), as.data.frame(tibble::tibble(
    anonyme = fz$anonyme, ident = fz$ident, dp = fz$dp, dr = fz$dr, age = 45, sexe = "2",
    provenance = "8", modesortie = "8", destination = "1", duree = fz$duree, rumdudp = 1L, nbda = fz$nbda, ghm2 = "23M201",
    passage_urg = "0", nbrum = 1L, raac = "0"))))
  invisible(DBI::dbAppendTable(conn0, tbl_fx("um"), as.data.frame(tibble::tibble(
    ident = fz$ident, rum = 1L, finessgeo = "750100042", type_hospum_1 = "C", type_rum_1 = "10"))))
  invisible(DBI::dbAppendTable(conn0, tbl_fx("diag"), as.data.frame(tibble::tibble(
    ident = rep(fz$ident, fz$nbda), rum = 1L, diag = unlist(lapply(fz$nbda, function(k) DAS_FIXTURES_Z[seq_len(k)])), typ_diag = 5L))))
  invisible(DBI::dbAppendTable(conn0, tbl_fx("rgp"), as.data.frame(tibble::tibble(ident = fz$ident, ghmv2023 = "23M201", ghmv2021 = "23M201"))))
  assign(".Random.seed", etat_alea, envir = globalenv())
  DBI::dbWriteTable(conn0, "nomgen.finessgeo", data.frame(finessgeo = c("750100042","750100075","920100013"), categ_pmsi = c("CHR/U","CHR/U","CH")), overwrite = TRUE)
  DBI::dbWriteTable(conn0, "prd_vue_nompmsi.mco_diag_niveau",
                    data.frame(code = pool_das, v2021 = as.character(sample(1:4, length(pool_das), TRUE)), v2023 = as.character(sample(1:4, length(pool_das), TRUE)), v2025 = as.character(sample(1:4, length(pool_das), TRUE))), overwrite = TRUE)
  DBI::dbWriteTable(conn0, "prd_vue_nompmsi.all_cim10_caract_patient",
                    data.frame(code = pool_das, type_liste = ifelse(pool_das %in% chroniques, "Patho_chro", "Aigu"), caract = "x"), overwrite = TRUE)
  invisible(list(db_file = db_file, n_sejours = N, annees = annees, graine = graine, pool_das = pool_das, pool_ghm = pool_ghm, pool_dp = pool_dp,
                 IDENT_B110 = IDENT_B110, IDENT_FUSION = IDENT_FUSION, IDENT_Z = IDENT_Z, FIXTURES_Z = FIXTURES_Z))
}

###############################################################################
# generer_kit_fixture(chemin_csv, variante = c("reduit", "neutre", "collisions")) — kit ATIH FIXTURE (chantier « doctrine kit courant »,
# MODIFICATIONS_V8.md §27). Écrit un codes.csv au format de la livraison recode-icd (colonnes code_atih, code, libelle,
# codable_mco, statut_mco, interdit_dp, interdit_dr, interdit_das, millesime_kit, version_livraison), à importer par
# importer_codes_kit() : le vrai codes.csv n'est PAS versionné, la démo et les tests utilisent ce kit réduit aux codes de
# la base fictive (aucun tirage aléatoire ici : la base fictive et ses identifiants ne dépendent pas du kit).
#   - "neutre" : tous les codes de la base fictive sont codables, aucun interdit — la doctrine kit ne change RIEN (bras
#     témoin : identité avec les chaînes d'origine, empreinte canonique) ;
#   - "reduit" (défaut ; démo et chaîne SQLite) : kit ALLÉGÉ (Q109 actée, MODIFICATIONS_V8.md §27.16). Dans la base fictive
#     tout code du pool est fréquent en graine (41 à 231 profils sur 1 047) : on ne retire que le strict nécessaire pour que
#     CHAQUE chemin de la doctrine garde un cas réel, en préservant une branche longs représentative —
#       K802  interdit en DP seulement (codable, admis en DAS)  -> un DP interdit, sans effet sur les graines ;
#       I500  père interdit (fils I5000 codable)                -> un père interdit : DP non codable, graine hors kit (le code
#                                                                  le plus RARE en graine), DAS filtré des références ;
#       E6602 supprimé (+ E6601, E6690..E6692, sans cas)        -> un E660x supprimé : cibles E669 = E6600, E6603..E6609 ;
#       E669  père interdit ; H360 (astérisque du diabète) supprimé ;
#       E1198 ABSENT du kit (supprimé sans trace)               -> filtre de ref_comp_diabete, jamais en graine ;
#       N083  interdit en DAS seulement                         -> codes de saturation du diabète, jamais en graine.
#   - "collisions" (tests unitaires de helpers) : la composition d'origine du chantier, qui réunit TOUS les genres de
#     collision du kit 2025 sur des codes fréquents — E6600 / E6601 / E6602 supprimés (cibles restantes E6603..E6609), E669
#     et I500 pères interdits, E6690..E6692 et H360 supprimés, M199 ABSENT, K802 interdit en DP seulement, D649 interdit en
#     DAS seulement. Trop lourde pour une campagne (elle vide la branche longs de la démo : Q109), précieuse en unitaire.
#   - "diabete" (garde permanente de referentiels/codes_diabete.yaml, micro-lot « repli des codes hors kit », §28) : le kit
#     réduit à CODES_DIABETE_KIT (ci-dessous), tous codables — la VÉRITÉ DU KIT pour les codes de doctrine du diabète.
#     tests/test_helpers.R valide chaque code du yaml contre ce kit : un code hors kit dans le yaml fait rougir la suite.
# codes_plus : codes supplémentaires à déclarer codables (tests : tous les codes de la base fictive, fixtures comprises).
# Retourne (invisible) le data.frame écrit.
###############################################################################
# CODES_DIABETE_KIT : les codes de codes_diabete.yaml ADMIS EN DAS (codable_mco et non interdit_das) au kit ATIH 2025, vérifiés
# un à un dans le codes.csv de la livraison recode-icd 0715ee4 (2026-12-08). Liste tenue À LA MAIN, indépendante du yaml :
# ajouter un code au yaml impose de vérifier qu'il est codable au kit courant AVANT de l'ajouter ici (jamais l'inverse) ; à
# chaque nouveau millésime du kit, la re-vérifier. N'y figurent PAS : M1426 / M1427 / M1467 (supprimés du kit 2025, repliés
# vers M142 / M146) ni I70200 / I70201 / I70210 / I70211 (satellites absents du kit : Q113, en attente de décision).
CODES_DIABETE_KIT <- c(
  "E109", "E100", "E101", "E102", "E103", "E104", "E105", "E106", "E107", "E1190", "E1198", "E1100", "E1108", "E1110", "E1118", "E1120", "E1128",
  "E1130", "E1138", "E1140", "E1148", "E1150", "E1158", "E1160", "E1168", "E1170", "E1178", "E139", "E149", "N083", "N183", "N184", "N185", "I120",
  "H360", "H280", "G632", "G590", "G990", "I792", "L97", "R02", "A46", "L031", "M8617", "M8667", "Z894", "Z895", "M142", "M146", "M8215", "M8219",
  "I10", "E780", "E782", "E785", "E6609", "E6604", "E6605", "E6606", "E6603", "G473", "K760", "I251", "I259", "I482", "I489", "I5011", "I693", "Z8670",
  "Z8671", "J189", "N390", "N179", "E8760", "E8768", "E160")
generer_kit_fixture <- function(chemin_csv, variante = c("reduit", "neutre", "collisions", "diabete"), codes_plus = character(0)){
  variante <- match.arg(variante)
  codes <- if(variante == "diabete") sort(unique(c(CODES_DIABETE_KIT, as.character(codes_plus)))) else sort(unique(c(
    "I10","I110","E1120","E1128","E102","E785","J449","N189","N185","F172","I48","G20","M199","R2630","F050","F102","N083","E1198","I509","I500","K802","J440","C189","Z511","D649",   # pools DAS / DP de la base fictive
    "E669", paste0("E669", 0:9), paste0("E660", 0:9),                                                                                    # obésité : famille E669 et ses cibles E660x
    paste0("E10", 2:9), paste0("E11", 2:9, "0"), paste0("E11", 2:9, "8"),                                                               # diabète : codes rétro-codés des néo-codes
    "I119","I120","I129","I131","I132","I139","I150","I151","I152","I158","I159",                                                       # HTA « autres »
    "H360","G632","I792","M142","I5000","M1990",
    "Z431","Z940","Z038","Z350","Z421","Z090","N185","K359","O244","Z853",
    "Z04801","Z04802","G473","R0683","N390",                                                                                             # fixtures « Z imposé » (§35) : mdp en Z, diag2 et DAS obligatoire des cas gardés                                                              # fixtures de la règle mdp / diag2 (§29) : mdp en Z, diag2 et DAS obligatoire des cas gardés
    as.character(codes_plus))))                                                                                       # astérisques du diabète (stubs), fils codables
  k <- data.frame(code_atih = codes, code = ifelse(nchar(codes) > 3, paste0(substr(codes, 1, 3), ".", substring(codes, 4)), codes), libelle = paste("Libellé fictif", codes),
                  codable_mco = TRUE, statut_mco = "codable", interdit_dp = FALSE, interdit_dr = FALSE, interdit_das = FALSE, stringsAsFactors = FALSE)
  if(!variante %in% c("neutre", "diabete")){
    poser <- function(cd, statut, codable, idp, idas){ i <- k$code_atih %in% cd; k$statut_mco[i] <<- statut; k$codable_mco[i] <<- codable; k$interdit_dp[i] <<- idp; k$interdit_dr[i] <<- idp; k$interdit_das[i] <<- idas }
    poser(c(if(variante == "collisions") "E6600", "E6601", "E6602", "E6690", "E6691", "E6692", "H360"), "supprime", FALSE, TRUE, TRUE)
    poser(c("E669", "I500"), "pere_interdit", FALSE, TRUE, TRUE)
    poser("K802", "interdit_dp", TRUE, TRUE, FALSE)
    poser(if(variante == "collisions") "D649" else "N083", "interdit_das", TRUE, FALSE, TRUE)
    k <- k[k$code_atih != (if(variante == "collisions") "M199" else "E1198"), , drop = FALSE]
  }
  k$millesime_kit <- "2025"; k$version_livraison <- paste0("fixture-", variante)
  for(cc in c("codable_mco", "interdit_dp", "interdit_dr", "interdit_das")) k[[cc]] <- ifelse(k[[cc]], "true", "false")   # booléens au format de la livraison
  if(!dir.exists(dirname(chemin_csv))) dir.create(dirname(chemin_csv), recursive = TRUE)
  utils::write.csv(k, chemin_csv, row.names = FALSE, fileEncoding = "UTF-8")
  invisible(k)
}
