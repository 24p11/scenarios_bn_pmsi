###############################################################################
# tests/test_helpers.R — tests unitaires hors base des helpers purs (SPEC §8.1 + brief
# industrialisation §8). Exécution : Rscript tests/test_helpers.R (racine du dépôt ou tests/).
# Source config.R (constantes, sans effet de bord) puis helpers.R : aucune connexion
# base, aucune dépendance à utils.R / referentiels.R. arrow optionnel (repli saveRDS/readRDS
# pour pmap_chunks, dans le test uniquement).
###############################################################################
suppressPackageStartupMessages({library(dplyr); library(tibble); library(stringr)})
for(loc in c("fr_FR.UTF-8", "en_US.UTF-8", "C.UTF-8")) if(!is.na(suppressWarnings(Sys.setlocale("LC_CTYPE", loc))) && Sys.getlocale("LC_CTYPE") == loc) break
lib_test <- Sys.getenv("R_LIBS_TEST", unset = ""); if(nzchar(lib_test)) .libPaths(c(lib_test, .libPaths()))

# Repli arrow (tests UNIQUEMENT) : si arrow est absent, un paquet mock `arrow` (write_parquet/read_parquet =
# saveRDS/readRDS) est installé dans tempdir — source unique : demo/mock_pratihque.R (chantier « packaging + démo »).
racine <- c(".", "..")[file.exists(c("config.R", "../config.R"))][1]
stopifnot(!is.na(racine))
source(file.path(racine, "demo", "mock_pratihque.R"))
ARROW_MOCK <- !requireNamespace("arrow", quietly = TRUE)
if(ARROW_MOCK) installer_mock_arrow()

Sys.unsetenv("SCENARIOS_PMSI_SURCHARGE"); Sys.setenv(SCENARIOS_PMSI_PATH = normalizePath(racine))   # les tests posent leur chemin (plus de défaut versionné)
source(file.path(racine, "config.R"))
source(file.path(racine, "helpers.R"))

`%+%` <- function(x, y) paste0(x, y)
n_ok <- 0
ok <- function(nom, expr){
  if(!isTRUE(expr)) stop("ECHEC : " %+% nom)
  n_ok <<- n_ok + 1
  cat("  ok  ", nom, "\n")
}

# ---------------------------------------------------------------- fixtures --
CAGES <- c("[0-1[", "[1-5[", "[5-10[", "[10-15[", "[15-18[", "[18-30[", "[30-40[",
           "[40-50[", "[50-60[", "[60-70[", "[70-80[", "[80-[")
BORNES <- list("[0-1[" = c(0, 0), "[1-5[" = c(1, 4), "[5-10[" = c(5, 9), "[10-15[" = c(10, 14),
               "[15-18[" = c(15, 17), "[18-30[" = c(18, 29), "[30-40[" = c(30, 39), "[40-50[" = c(40, 49),
               "[50-60[" = c(50, 59), "[60-70[" = c(60, 69), "[70-80[" = c(70, 79), "[80-[" = c(80, 95))

codes_diab_fx <- tibble::tibble(
  code   = c("N083", "H360", "G632", "I792", "M142", "L998", "E1120", "E1128"),
  chemin = c("complications/renal/asterisques_obligatoires/x",
             "complications/oculaire/asterisques_obligatoires/x",
             "complications/neurologique/asterisques_obligatoires/x",
             "complications/vasculaire_peripherique/asterisques_obligatoires/x",
             "complications/autres_precisees/asterisques_obligatoires/x",
             "complications/autres_precisees/asterisques_obligatoires/y",
             "satellites/E1120", "satellites/E1128"))
comp_diabete_fx <- tibble::tibble(
  cage = rep(c("[60-70[", "[30-40["), each = 4),
  diabete = "E11i",
  comp = rep(c("2", "7", "8", "9"), 2),
  nb = c(10, 5, 3, 20, 4, 1, 1, 30)) |>
  dplyr::bind_rows(tibble::tibble(cage = "[60-70[", diabete = "E10", comp = c("1", "7"), nb = c(2, 5)))
code_did_fx      <- c("E102", "E103", "E104", "E105", "E106", "E107", "E108", "E109")
code_dnid_ins_fx <- c("E1120", "E1130", "E1140", "E1150", "E1160", "E1170", "E1180", "E1190")
code_dnid_fx     <- c("E1128", "E1138", "E1148", "E1158", "E1168", "E1178", "E1188", "E1198")
hta_autres_fx    <- c("I110", "I119", "I120", "I129", "I131", "I132", "I139", "I150", "I151", "I152", "I158", "I159")
neo_fx           <- c("E10", "E11i", "E11ni")
paires_fx        <- list(c("E10", "E11"), c("I10", "I15"))

refs_fx <- construire_refs(comp_diabete = comp_diabete_fx, codes_diab = codes_diab_fx,
                           codes_comp_sat_diab = c("N083", "H360"), hta_autres = hta_autres_fx,
                           code_did = code_did_fx, code_dnid_ins = code_dnid_ins_fx, code_dnid = code_dnid_fx,
                           neo_codes = neo_fx, paires_exclues = paires_fx)

# ------------------------------------------------------- sample_age_ligne --
cat("\n# sample_age_ligne / sample_age / decoupe_cage\n")
set.seed(1)
for(cg in CAGES){
  tir <- replicate(1000, sample_age_ligne(cg, age_max = 95))
  ok("bornes semi-ouvertes " %+% cg, all(tir >= BORNES[[cg]][1] & tir <= BORNES[[cg]][2]) && is.integer(tir))
  ok("decoupe_cage(âge tiré) == classe " %+% cg, all(decoupe_cage(tir) == cg))
}
ok("[1-5[ atteint 1 et 4, jamais 5", { t <- replicate(2000, sample_age_ligne("[1-5[")); all(c(1, 4) %in% t) && !5 %in% t })
ok("[80-[ atteint 95", 95 %in% replicate(3000, sample_age_ligne("[80-[", 95)))
ok("libellé inconnu -> NA", is.na(sample_age_ligne("inconnu")))
ok("vectorisation : 100 cages identiques -> > 1 valeur distincte (régression §5.6)",
   length(unique(sample_age(rep("[50-60[", 100)))) > 1)
ok("sample_age conserve la longueur et le type", { v <- sample_age(rep(CAGES, 3)); length(v) == 36 && is.integer(v) })

# ------------------------------------------------------- dedup_categorie --
cat("\n# dedup_categorie\n")
ok("conserve E110+E780+I100", identical(dedup_categorie(c("E110", "E780", "I100")), c("E110", "E780", "I100")))
ok("élimine le second de E110+E119", identical(dedup_categorie(c("E110", "E119")), "E110"))
ok("respecte l'ordre : la graine (en tête) n'est jamais éliminée",
   identical(dedup_categorie(c("I500", "E119", "E110", "I501")), c("I500", "E119")))
ok("exclusion YAML [E10, E11] : E11 écarté si E10 gardé", identical(dedup_categorie(c("E102", "E1120", "I10"), paires_fx), c("E102", "I10")))
ok("exclusion YAML symétrique : E10 écarté si E11 gardé", identical(dedup_categorie(c("E1120", "E102"), paires_fx), "E1120"))
ok("exclusion YAML [I10, I15]", identical(dedup_categorie(c("I10", "I150"), paires_fx), "I10"))
ok("sans YAML : I10 + I150 coexistent (catégories différentes)", identical(dedup_categorie(c("I10", "I150")), c("I10", "I150")))
ok("NA et chaînes vides ignorés", identical(dedup_categorie(c(NA, "", "A000")), "A000"))
ok("vecteur vide -> character(0)", identical(dedup_categorie(character(0)), character(0)))
ok("paire mal formée -> erreur", inherits(try(dedup_categorie("A00", list(c("A"))), silent = TRUE), "try-error"))

# ------------------------------------------- retro_code / get_codes_diabete --
cat("\n# retro_code_diabete / tirer_comp_diabete / get_codes_diabete_from_neo\n")
ok("retro E10 + 2 -> E102", retro_code_diabete("E10", "2") == "E102")
ok("retro E11i + 2 -> E1120 (insulinotraité = 5e caractère 0, cf. code_dnid_ins)", retro_code_diabete("E11i", 2) == "E1120")
ok("retro E11ni + 9 -> E1198", retro_code_diabete("E11ni", "9") == "E1198")
ok("rétro-codes E11 appartiennent aux listes code_dnid_ins / code_dnid",
   all(retro_code_diabete("E11i", 2:9) %in% code_dnid_ins_fx) && all(retro_code_diabete("E11ni", 2:9) %in% code_dnid_fx))

set.seed(2)
ok("comp forcée 8 -> code en 9, sans astérisque",
   identical(get_codes_diabete_from_neo("E11i", "[60-70[", comp_diabete_fx, codes_diab_fx, comp_forcee = "8"), "E1190"))
res7 <- replicate(200, get_codes_diabete_from_neo("E11ni", "[60-70[", comp_diabete_fx, codes_diab_fx, comp_forcee = "7"), simplify = FALSE)
ok("comp forcée 7 -> code E1178 en dernier", all(vapply(res7, function(v) v[length(v)] == "E1178", logical(1))))
ok("comp 7 -> 3 à 4 astérisques distincts, tous dans les chemins asterisques_obligatoires",
   all(vapply(res7, function(v){ a <- v[-length(v)]; length(a) %in% 3:4 && !any(duplicated(a)) && all(a %in% codes_diab_fx$code[1:6]) }, logical(1))))
ok("comp 7 -> les astérisques couvrent des complications distinctes (2:6)",
   all(vapply(res7, function(v){ a <- v[-length(v)]; ch <- codes_diab_fx$chemin[match(a, codes_diab_fx$code)]; !any(duplicated(sub("/asterisques.*", "", ch))) }, logical(1))))
res_marg <- replicate(500, get_codes_diabete_from_neo("E11i", "[60-70[", comp_diabete_fx, codes_diab_fx), simplify = FALSE)
codes_e11 <- vapply(res_marg, function(v) v[length(v)], character(1))
ok("tirage marginal : jamais de code E11 sans 4e+5e caractères valides",
   all(nchar(codes_e11) == 5 & substr(codes_e11, 1, 3) == "E11" & substr(codes_e11, 4, 4) %in% as.character(2:9) & substr(codes_e11, 5, 5) %in% c("0", "8")))
ok("tirage marginal : comp 8 jamais en sortie (remplacé par 9)", !any(substr(codes_e11, 4, 4) == "8"))
ok("tirage marginal : comps 2, 7 et 9 tous observés", all(c("2", "7", "9") %in% substr(codes_e11, 4, 4)))
ok("comp 2 -> exactement un astérisque rénal", all(vapply(res_marg[substr(codes_e11, 4, 4) == "2"], function(v) identical(v, c("N083", "E1120")), logical(1))))
ok("comp 9 -> aucun astérisque", all(vapply(res_marg[substr(codes_e11, 4, 4) == "9"], function(v) identical(v, "E1190"), logical(1))))
ok("strate d'âge absente -> repli toutes classes (pas d'erreur)",
   { v <- get_codes_diabete_from_neo("E11i", "[0-1[", comp_diabete_fx, codes_diab_fx); nchar(v[length(v)]) == 5 })
ok("aucune information -> comp 9", identical(get_codes_diabete_from_neo("E11ni", "[0-1[", comp_diabete_fx[0, ], codes_diab_fx), "E1198"))
ok("E10 comp 1 (sans astérisque) -> E101 seul, pas de NA",
   identical(get_codes_diabete_from_neo("E10", "[60-70[", comp_diabete_fx, codes_diab_fx, comp_forcee = "1"), "E101"))

# ------------------------------------------------------------- ajoute_hta --
cat("\n# ajoute_hta / neo_code_de_diag\n")
ok("hta != N sans hta_autres -> I10 en tête", identical(ajoute_hta(c("J449"), "I10", hta_autres_fx), c("I10", "J449")))
ok("hta != N avec hta_autres -> pas de I10", identical(ajoute_hta(c("I110", "J449"), "I10", hta_autres_fx), c("I110", "J449")))
ok("hta == N -> inchangé", identical(ajoute_hta(c("J449"), "N", hta_autres_fx), "J449"))
ok("I10 déjà présent + hta_autres -> I10 retiré", identical(ajoute_hta(c("I10", "I150"), "I10", hta_autres_fx), "I150"))
ok("neo_code_de_diag", identical(neo_code_de_diag(c("E1120", "E1128", "E102", "J449"), code_did_fx, code_dnid_ins_fx, code_dnid_fx), c("E11i", "E11ni", "E10", "N")))
ok("neo_code_de_diag defaut", neo_code_de_diag("J449", code_did_fx, code_dnid_ins_fx, code_dnid_fx, defaut = "E11i") == "E11i")

# ------------------------------------------------------- sample_das_court --
cat("\n# sample_das_court\n")
ref_chro_brut <- tibble::tibble(
  diag2 = "J449", cage = "[60-70[",
  sexe  = c(rep("1", 25), rep("2", 25)),
  das   = c(paste0("H", sprintf("%02d", 1:25), "0"), paste0("F", sprintf("%02d", 20:44), "0")),
  niveau = "1", type_liste = "Patho_chro", caract = "x",
  nb_das = 10)
ref_chro_fx <- prep_ref_chronique(ref_chro_brut)
ref_nb_fx <- tibble::tibble(cage = "[60-70[", sexe = "1", nb_chro = c(2, 3), nb = c(50, 50))
codes_sexe1 <- ref_chro_brut$das[ref_chro_brut$sexe == "1"]
codes_sexe2 <- ref_chro_brut$das[ref_chro_brut$sexe == "2"]

set.seed(3)
res_c <- purrr::map(1:100, ~ sample_das_court("HC", "1", "[60-70[", "04M05", "J449", 1, nb = 40,
                                              ref_chro = ref_chro_fx, ref_nb_chro = ref_nb_fx, refs = refs_fx,
                                              nb_tirages = 2, seuil_ref = 20, cibles_defaut = list(), age_max = 95)) |> purrr::list_rbind()
das_c <- split_das(res_c$diagnostic_associes)
ok("sexe respecté : aucun code de la strate de l'autre sexe (régression §5.1)", !any(unlist(das_c) %in% codes_sexe2) && all(unlist(das_c) %in% codes_sexe1))
ok("nb_tirages variantes par pivot", nrow(res_c) == 200 && all(sort(unique(res_c$variante)) == 1:2))
ok("nombre de DAS tiré dans ref_nb_chro (2 ou 3)", all(lengths(das_c) %in% 2:3) && all(c(2L, 3L) %in% lengths(das_c)))
ok("jamais deux codes de même catégorie", !any(vapply(das_c, function(v) any(duplicated(substr(v, 1, 3))), logical(1))))
ok("âge par variante dans la classe", all(res_c$age >= 60 & res_c$age <= 69) && length(unique(res_c$age)) > 1)
ok("colonnes de sortie", all(c("mode_hospit", "sexe", "cage", "ghm2", "diag2", "duree", "poids", "variante", "age", "nb_das", "diabete_scenario", "hta_scenario", "diagnostic_associes") %in% names(res_c)))
ok("poids propagé", all(res_c$poids == 40))
ok("source_ref = strate (25 codes >= seuil 20)", all(res_c$source_ref == "strate"))

# repli : strate (diag2 inconnu) vide -> repli (cage, sexe)
res_r <- sample_das_court("HC", "2", "[60-70[", "04M05", "ZZZZ", 1, ref_chro = ref_chro_fx, ref_nb_chro = ref_nb_fx, refs = refs_fx,
                          nb_tirages = 1, seuil_ref = 20, cibles_defaut = list("[60-70[" = c(1, 1)))
ok("repli sur (cage, sexe) quand la strate diag2 est vide", res_r$source_ref == "repli" && all(unlist(split_das(res_r$diagnostic_associes)) %in% codes_sexe2))
ok("cible dégradée utilisée quand ref_nb_chro vide pour la strate", res_r$nb_cible == 1 && res_r$nb_das == 1)
ok("return(NULL) propre quand la strate est vide",
   is.null(sample_das_court("HC", "1", "[80-[", "04M05", "J449", 1, ref_chro = ref_chro_fx, ref_nb_chro = ref_nb_fx, refs = refs_fx)))
ok("GHM en C : R2630 / F0x / F10 exclus, F17 conservé",
   { tmp <- tibble::tibble(das = c("R2630", "F050", "F102", "F172", "J449"), nb_das = 1)
     identical(filtre_das_ghm_c(tmp, "06C04")$das, c("F172", "J449")) && identical(filtre_das_ghm_c(tmp, "06M04")$das, tmp$das) })

# diabète dans les courts : néo-code tiré remplacé par les codes réels, flag positionné
ref_chro_diab <- prep_ref_chronique(tibble::tibble(diag2 = "J449", cage = "[60-70[", sexe = "1", das = c("E11i", "I10", "I110"),
                                                   niveau = "1", type_liste = "Patho_chro", caract = "x", nb_das = c(100, 1, 1)))
set.seed(4)
res_d <- purrr::map(1:50, ~ sample_das_court("HC", "1", "[60-70[", "04M05", "J449", 1, ref_chro = ref_chro_diab, ref_nb_chro = ref_nb_fx[0, ], refs = refs_fx,
                                             nb_tirages = 1, seuil_ref = 1, cibles_defaut = list("[60-70[" = c(3, 3)))) |> purrr::list_rbind()
das_d <- split_das(res_d$diagnostic_associes)
ok("néo-code E11i jamais en sortie", !any(unlist(das_d) %in% neo_fx))
ok("flag diabete_scenario = E11i et code E11xx présent", all(res_d$diabete_scenario == "E11i") && all(vapply(das_d, function(v) any(grepl("^E11[2-9][08]$", v)), logical(1))))
ok("I10 jamais avec un code hta_autres", !any(vapply(das_d, function(v) "I10" %in% v && any(v %in% hta_autres_fx), logical(1))))
ok("hta_scenario cohérent avec I10 tiré", all((res_d$hta_scenario == "I10") == vapply(das_d, function(v) "I10" %in% v, logical(1)) | vapply(das_d, function(v) any(v %in% hta_autres_fx), logical(1))))
res_dp <- sample_das_court("HC", "1", "[60-70[", "04M05", "E1128", 1, ref_chro = ref_chro_fx, ref_nb_chro = ref_nb_fx, refs = refs_fx, nb_tirages = 1)
ok("DP diabète -> flag E11ni depuis le DP", res_dp$diabete_scenario == "E11ni" && any(grepl("^E11[2-9]8$", split_das(res_dp$diagnostic_associes)[[1]])))

# -------------------------------------------------------- sample_das_long --
cat("\n# sample_das_long\n")
ref_aigu_fx <- tibble::tibble(
  mode_hospit = "HC", cage = "[60-70[", racine = "04M05", ghm2 = "04M053", diag2 = "J449",
  sexe = c(rep("1", 30), rep("2", 30)),
  das = c(paste0("N", sprintf("%02d", 10:39)), paste0("K", sprintf("%02d", 20:49))),
  n = 5)
codes_aigu_s1 <- ref_aigu_fx$das[ref_aigu_fx$sexe == "1"]
codes_aigu_s2 <- ref_aigu_fx$das[ref_aigu_fx$sexe == "2"]

set.seed(5)
res_l <- purrr::map(1:100, ~ sample_das_long("HC", "1", "ge_18", "[60-70[", "04M05", "04M053", "N", "N", "J449", 4,
                                             "I500 N189", type_unite = "HC", prep_sc = 0, poids = 123,
                                             ref_das_aigu = ref_aigu_fx, refs = refs_fx, nb_tirage = 1)) |> purrr::list_rbind()
das_l <- split_das(res_l$diagnostic_associes)
ok("sexe respecté : aucun code de la strate de l'autre sexe (régression §5.1)", !any(unlist(das_l) %in% codes_aigu_s2))
ok("codes tirés ∈ strate du sexe ou graine", all(unlist(das_l) %in% c(codes_aigu_s1, "I500", "N189")))
ok("la graine n'est jamais retirée et passe en tête", all(vapply(das_l, function(v) identical(v[1:2], c("I500", "N189")), logical(1))))
ok("jamais deux codes de même catégorie (N18 de la graine bloque N18x tiré)", !any(vapply(das_l, function(v) any(duplicated(substr(v, 1, 3))), logical(1))))
ok("taille tirée = min(nbda, candidats) avant dédoublonnage : <= 2 + 4", all(lengths(das_l) <= 6 & lengths(das_l) >= 3))
ok("colonnes pivots + graine + poids + type_unite/prep_sc conservées",
   all(c("mode_hospit", "sexe", "age", "cage", "racine", "ghm2", "diabete", "hta", "diag2", "nbda", "type_unite", "prep_sc", "poids", "graine", "diabete_scenario", "nb_das", "diagnostic_associes") %in% names(res_l)) &&
     all(res_l$age == "ge_18") && all(res_l$graine == "I500 N189") && all(res_l$poids == 123) && all(res_l$type_unite == "HC"))
ok("return(NULL) propre quand la strate est vide",
   is.null(sample_das_long("HP", "1", "ge_18", "[60-70[", "04M05", "04M053", "N", "N", "J449", 4, "I500", ref_das_aigu = ref_aigu_fx, refs = refs_fx)))
ok("nb_tirage variantes", nrow(sample_das_long("HC", "1", "ge_18", "[60-70[", "04M05", "04M053", "N", "N", "J449", 4, "I500", ref_das_aigu = ref_aigu_fx, refs = refs_fx, nb_tirage = 3)) == 3)

# HTA et diabète dans les longs
set.seed(6)
res_h <- purrr::map(1:50, ~ sample_das_long("HC", "1", "ge_18", "[60-70[", "04M05", "04M053", "E11i", "I10", "J449", 3,
                                            "I500", ref_das_aigu = ref_aigu_fx, refs = refs_fx)) |> purrr::list_rbind()
das_h <- split_das(res_h$diagnostic_associes)
ok("hta != N -> I10 présent (aucun hta_autres possible ici)", all(vapply(das_h, function(v) "I10" %in% v, logical(1))))
ok("flag diabète -> un code E11x0 présent, jamais de néo-code", all(vapply(das_h, function(v) any(grepl("^E11[2-9]0$", v)) && !any(v %in% neo_fx), logical(1))))
ok("graine en tête même avec diabète/HTA", all(vapply(das_h, function(v) v[1] == "I500", logical(1))))
ok("jamais deux codes de même catégorie avec diabète/HTA", !any(vapply(das_h, function(v) any(duplicated(substr(v, 1, 3))), logical(1))))
res_hta2 <- sample_das_long("HC", "1", "ge_18", "[60-70[", "04M05", "04M053", "N", "I10", "J449", 1, "I110", ref_das_aigu = ref_aigu_fx, refs = refs_fx)
ok("hta != N mais hta_autres en graine -> pas de I10", !"I10" %in% split_das(res_hta2$diagnostic_associes)[[1]])
# complication satellite présente -> complications multiples (comp 7)
set.seed(7)
res_sat <- sample_das_long("HC", "1", "ge_18", "[60-70[", "04M05", "04M053", "E11ni", "N", "J449", 1, "N083", ref_das_aigu = ref_aigu_fx, refs = refs_fx)
ok("code satellite en graine -> E1178 (complications multiples)", "E1178" %in% split_das(res_sat$diagnostic_associes)[[1]])
ok("DP diabète -> diabete_scenario depuis le DP, colonne diabete (pivot) inchangée",
   { r <- sample_das_long("HC", "1", "ge_18", "[60-70[", "04M05", "04M053", "N", "N", "E102", 1, "I500", ref_das_aigu = ref_aigu_fx |> dplyr::mutate(diag2 = "E102"), refs = refs_fx)
     r$diabete_scenario == "E10" && r$diabete == "N" })

# ------------------------------------------------------- contrôles §8.2 --
cat("\n# helpers du rapport\n")
df_ctrl <- tibble::tibble(diagnostic_associes = c("E1120 N083 J449", "I10 I110", "E1198 J449", "J449 J440", ""),
                          diabete_scenario = c("E11i", "N", "N", "N", "N"), poids = c(11, 11, 10, 11, 11), cage = "[60-70[")
cc <- controler_scenarios(df_ctrl, hta_autres_fx, 10)
ok("controler_scenarios détecte doublon catégorie / diabète hors flag / I10+hta_autres / poids",
   cc$doublons_categorie == 1 && cc$diabete_hors_flag == 1 && cc$i10_avec_hta_autres == 1 && cc$poids_sous_seuil == 1 && cc$n == 5)
ok("controler_scenarios sans colonne DAS -> NA", is.na(controler_scenarios(tibble::tibble(poids = 11), hta_autres_fx, 10)$doublons_categorie))
ok("taux_imprecis", taux_imprecis(df_ctrl, c("J449")) == round(3 / 9, 4))
ok("distribution_nb_das", { d <- distribution_nb_das(df_ctrl); d$n == 5 && d$min == 0 && d$max == 3 })
ok("codes_imprecis_de_cim", identical(codes_imprecis_de_cim(tibble::tibble(code = c("J44.9", "J44.0", "I10"), libelle = c("BPCO, sans précision", "BPCO avec infection", "HTA non précisée"))), c("J449", "I10")))
ok("split_das gère NA", identical(split_das(c(NA, "A B")), list(character(0), c("A", "B"))))
ok("tirer_nb_chroniques : distribution empirique", { set.seed(8); v <- replicate(200, tirer_nb_chroniques("[60-70[", "1", ref_nb_fx, list())); all(v %in% 2:3) && all(2:3 %in% v) })
ok("tirer_nb_chroniques : cible dégradée", { set.seed(9); v <- replicate(200, tirer_nb_chroniques("[70-80[", "1", ref_nb_fx, list("[70-80[" = c(3, 5)))); all(v %in% 3:5) && all(3:5 %in% v) })
ok("tirer_nb_chroniques : rien -> 0", tirer_nb_chroniques("[70-80[", "1", ref_nb_fx, list()) == 0L)

# ----------------------------------------------------------- déterminisme --
cat("\n# déterminisme\n")
run_all <- function(){
  set.seed(20260907)
  list(sample_age(rep(CAGES, 5)),
       get_codes_diabete_from_neo("E11i", "[60-70[", comp_diabete_fx, codes_diab_fx),
       purrr::map(1:5, ~ sample_das_court("HC", "1", "[60-70[", "04M05", "J449", 1, ref_chro = ref_chro_fx, ref_nb_chro = ref_nb_fx, refs = refs_fx, nb_tirages = 2)) |> purrr::list_rbind(),
       purrr::map(1:5, ~ sample_das_long("HC", "1", "ge_18", "[60-70[", "04M05", "04M053", "E11i", "I10", "J449", 4, "I500", ref_das_aigu = ref_aigu_fx, refs = refs_fx)) |> purrr::list_rbind())
}
ok("deux exécutions sous le même seed donnent le même résultat", identical(run_all(), run_all()))


# =========================================================== industrialisation ==
cat("\n# taille_chunk / pmap_chunks (chunking dynamique)\n")
ok("taille_chunk : n petit -> un seul chunk de n (plancher)", taille_chunk(23, 50L, 500L, NA_integer_) == 500L && ceiling(23 / taille_chunk(23, 50L, 500L, NA_integer_)) == 1)
ok("taille_chunk : n moyen -> plancher actif (moins de chunks que NB_CHUNKS_MAX)", taille_chunk(10000, 50L, 500L, NA_integer_) == 500L && ceiling(10000 / 500) == 20)
ok("taille_chunk : n grand -> exactement <= NB_CHUNKS_MAX chunks", { cs <- taille_chunk(1234567, 50L, 500L, NA_integer_); cs == 24692L && ceiling(1234567 / cs) <= 50 && ceiling(1234567 / cs) == 50 })
ok("taille_chunk : CHUNK_SIZE_FIXE prioritaire", taille_chunk(1234567, 50L, 500L, 40L) == 40L && taille_chunk(5, 50L, 500L, 2L) == 2L)
ok("taille_chunk : défauts pris dans la config", taille_chunk(10) == max(CHUNK_SIZE_MIN, ceiling(10 / NB_CHUNKS_MAX)))
ecrire_t <- arrow::write_parquet; lire_t <- arrow::read_parquet; ext_t <- ".parquet"
cat("   (écriture des chunks :", if(ARROW_MOCK) "mock arrow = RDS (test uniquement)" else "arrow", ")\n")
f_test <- function(id, k){ if(k == 0) return(NULL); tibble::tibble(id = id, k = k, u = round(stats::runif(1), 6), s = sample(letters, 1)) }
df_in <- tibble::tibble(id = 1:23, k = c(rep(1L, 10), 0L, rep(2L, 12)))
run_chunks <- function(dossier, chunk_size = 5, df = df_in, seed_base = 100, ...) pmap_chunks(df, f_test, chunk_size = chunk_size, dossier = dossier, prefixe = "t", seed_base = seed_base,
                                                                                         ecrire = ecrire_t, lire = lire_t, ext = ext_t, verbose = FALSE, ...)
d1 <- file.path(tempdir(), "chunks1"); unlink(d1, recursive = TRUE)
r1 <- run_chunks(d1)
ok("découpage exact : 23 lignes / 5 -> 5 chunks", length(list.files(d1, pattern = "^t_chunk_\\d{4}")) == 5 && all(sprintf("t_chunk_%04d%s", 1:5, ext_t) %in% list.files(d1)))
ok("lignes NULL ignorées : 22 lignes en sortie, ordre conservé", nrow(r1) == 22 && identical(r1$id, setdiff(1:23, 11L)))
sc <- yaml::read_yaml(file.path(d1, "t_chunks_meta.yaml"))
ok("sidecar écrit et complet (n, chunk_size, seed_base, nb_chunks, date)", sc$n == 23 && sc$chunk_size == 5 && sc$seed_base == 100 && sc$nb_chunks == 5 && nzchar(sc$date))
unlink(file.path(d1, sprintf("t_chunk_%04d%s", 3, ext_t)))
r2 <- run_chunks(d1)
ok("reprise mêmes paramètres : chunk du milieu supprimé, relance -> identité bit à bit avec le run complet", identical(r1, r2))
err <- tryCatch({ run_chunks(d1, df = df_in[1:20, ]); NULL }, error = function(e) conditionMessage(e))
ok("reprise avec n modifié -> stop explicite (attendu / reçu)", !is.null(err) && grepl("découpage incompatible", err) && grepl("attendu", err) && grepl("reçu", err))
err <- tryCatch({ run_chunks(d1, chunk_size = 7); NULL }, error = function(e) conditionMessage(e))
ok("reprise avec chunk_size modifié -> stop", !is.null(err) && grepl("chunk_size", err))
err <- tryCatch({ run_chunks(d1, seed_base = 101); NULL }, error = function(e) conditionMessage(e))
ok("reprise avec seed_base modifié -> stop", !is.null(err) && grepl("seed_base", err))
unlink(file.path(d1, "t_chunks_meta.yaml"))
err <- tryCatch({ run_chunks(d1); NULL }, error = function(e) conditionMessage(e))
ok("chunks présents sans sidecar (dossier antérieur) -> stop explicatif", !is.null(err) && grepl("sans sidecar", err) && grepl("Videz", err))
d2 <- file.path(tempdir(), "chunks2"); unlink(d2, recursive = TRUE)
ok("déterminisme : second run complet dans un autre dossier identique", identical(r1, run_chunks(d2)))
# sidecar écrit AVANT le premier chunk : f qui échoue au premier appel
d_av <- file.path(tempdir(), "chunks_avant"); unlink(d_av, recursive = TRUE)
err <- tryCatch({ pmap_chunks(df_in, function(id, k) stop("boum"), chunk_size = 5, dossier = d_av, prefixe = "t", seed_base = 1, ecrire = ecrire_t, lire = lire_t, ext = ext_t, verbose = FALSE); NULL }, error = function(e) conditionMessage(e))
ok("sidecar écrit avant le premier chunk (présent même si le chunk 1 échoue)", !is.null(err) && file.exists(file.path(d_av, "t_chunks_meta.yaml")) && length(list.files(d_av, pattern = "^t_chunk_")) == 0)
# chunking automatique
d_auto <- file.path(tempdir(), "chunks_auto"); unlink(d_auto, recursive = TRUE)
df_big <- tibble::tibble(id = 1:1200, k = 1L)
r_auto <- pmap_chunks(df_big, f_test, chunk_size = NULL, dossier = d_auto, prefixe = "a", seed_base = 7, ecrire = ecrire_t, lire = lire_t, ext = ext_t, verbose = FALSE)
ok("pmap_chunks auto : nombre de chunks <= NB_CHUNKS_MAX, sidecar cohérent avec taille_chunk", { n_ch <- length(list.files(d_auto, pattern = "^a_chunk_")); sc <- yaml::read_yaml(file.path(d_auto, "a_chunks_meta.yaml"))
   n_ch <= NB_CHUNKS_MAX && n_ch == ceiling(1200 / taille_chunk(1200)) && sc$chunk_size == taille_chunk(1200) && nrow(r_auto) == 1200 })
d3 <- file.path(tempdir(), "chunks3"); unlink(d3, recursive = TRUE)
df_null <- tibble::tibble(id = 1:7, k = 0L)
r3 <- pmap_chunks(df_null, f_test, chunk_size = 3, dossier = d3, prefixe = "n", seed_base = 1, ecrire = ecrire_t, lire = lire_t, ext = ext_t, verbose = FALSE)
ok("chunk dont f retourne NULL : chunks écrits, sortie vide sans colonne .chunk_vide", length(list.files(d3, pattern = "^n_chunk_")) == 3 && nrow(r3) == 0 && !".chunk_vide" %in% names(r3))
d4 <- file.path(tempdir(), "chunks4"); unlink(d4, recursive = TRUE)
r4 <- pmap_chunks(df_in, f_test, chunk_size = 5, dossier = d4, prefixe = "g", seed_base = 100, garder_chunks = FALSE, ecrire = ecrire_t, lire = lire_t, ext = ext_t, verbose = FALSE)
ok("garder_chunks = FALSE : chunks supprimés (sidecar conservé), résultat identique", length(list.files(d4, pattern = "^g_chunk_")) == 0 && identical(r4, r1))
ok("df vide -> tibble vide", nrow(pmap_chunks(df_in[0, ], f_test, 5, file.path(tempdir(), "chunks5"), "v", 1, ecrire = ecrire_t, lire = lire_t, ext = ext_t, verbose = FALSE)) == 0)
ok("deux préfixes dans un même dossier : sidecars distincts", { d6 <- file.path(tempdir(), "chunks6"); unlink(d6, recursive = TRUE)
   pmap_chunks(df_in, f_test, 5, d6, "x", 1, ecrire = ecrire_t, lire = lire_t, ext = ext_t, verbose = FALSE); pmap_chunks(df_in[1:10, ], f_test, 5, d6, "y", 1, ecrire = ecrire_t, lire = lire_t, ext = ext_t, verbose = FALSE)
   all(c("x_chunks_meta.yaml", "y_chunks_meta.yaml") %in% list.files(d6)) })

cat("\n# sélection longs\n")
cat_fx <- tibble::tibble(diag2 = rep(c("J449", "I500", "K802"), c(10, 4, 2)),
                         type_unite = c(rep("HC", 6), rep("SC", 3), "GERIATRIE", rep("HC", 3), "UHCD", "HC", "HC"),
                         poids = c(50, 40, 30, 20, 15, 12, 11, 11, 11, 11, 20, 20, 20, 20, 30, 30),
                         mode_hospit = "HC", diagnostic_associes = "I10 E785")
ok("repartir_equitable : plus forts restes, priorité", identical(repartir_equitable(7L, c("a", "b", "c"), priorite = c(1, 3, 2)), c(a = 2L, b = 3L, c = 2L)))
ok("repartir_equitable : sans priorité -> ordre alphabétique", identical(repartir_equitable(4L, c("z", "y", "x")), c(z = 1L, y = 1L, x = 2L)))
set.seed(11)
sq <- selection_quota_dp(cat_fx, budget = 30, quota_min_par_unite = 5L)
ok("quota_dp : X = ceiling(30/3) = 10, nb_dp = 3", sq$quota_par_dp == 10L && sq$nb_dp == 3L)
cnt <- table(sq$selection$diag2)
ok("quota exact par diag2 (10 chacun, total 30)", all(cnt == 10) && nrow(sq$selection) == 30)
sel_j <- sq$selection |> dplyr::filter(diag2 == "J449")
ok("J449 : 3 types × 5 >= 10 -> répartition équitable 4/3/3, plus fort poids (HC) servi en premier",
   { t <- table(sel_j$type_unite); t[["HC"]] == 4 && t[["SC"]] == 3 && t[["GERIATRIE"]] == 3 && all(grepl("^plancher_", sel_j$origine)) })
sel_i <- sq$selection |> dplyr::filter(diag2 == "I500")
ok("I500 : 2 types × 5 < 10 -> plancher 5 par type (dont UHCD, 1 seule ligne, avec remise) + 0 libre",
   { t <- table(sel_i$type_unite); t[["UHCD"]] == 5 && t[["HC"]] == 5 && !"libre" %in% sel_i$origine })
sel_k <- sq$selection |> dplyr::filter(diag2 == "K802")
ok("K802 : 1 type × 5 < 10 -> 5 plancher + 5 libre, avec remise sur 2 lignes",
   sum(sel_k$origine == "plancher_HC") == 5 && sum(sel_k$origine == "libre") == 5 && nrow(sel_k) == 10)
ok("colonne id_selection unique", identical(sq$selection$id_selection, 1:30))
ok("plancher : type absent du catalogue du DP jamais sélectionné", !any(sel_k$type_unite != "HC"))
set.seed(11); sq2 <- selection_quota_dp(cat_fx, 30, 5L)
ok("déterminisme de la sélection sous seed", identical(sq$selection, sq2$selection))
ok("effectifs_selection : total par DP = quota", all(effectifs_selection(sq$selection)$total == 10))
sc <- selection_catalogue_complet(cat_fx, budget = 40)
ok("catalogue_complet : NB_VARIANTES = ceiling(40/16) = 3, volume = 48", sc$nb_variantes == 3L && sc$volume_attendu == 48 && sc$nrow == 16)
ok("catalogue_complet : budget < nrow -> 1 variante", selection_catalogue_complet(cat_fx, 5)$nb_variantes == 1L)

cat("\n# résolution des besoins\n")
refs_all <- NOMS_REFS
plan0 <- resoudre_besoins(c("CHR/U", "CH"), 17:19, 26L, character(0), character(0), FALSE, refs_all, REFS_CHRONIQUES)
ok("rien de présent : 6 itérations, 10 refs, années 17,18,19,26, prep_das_chronique",
   sum(plan0$iterations$a_faire) == 6 && all(plan0$refs$a_faire) && identical(plan0$annees_a_preparer, c(17:19, 26L)) && plan0$prep_das_chronique && !plan0$rien_a_faire)
ok("ordre des itérations = types × années", identical(plan0$iterations$etbs, rep(c("CHR/U", "CH"), each = 3)) && identical(plan0$iterations$fichier[1], "catalogue_partiel_CHRU_17.parquet"))
plan1 <- resoudre_besoins(c("CHR/U", "CH"), 17:19, 26L,
                          fichiers_partiels = nom_partiel(rep(c("CHR/U", "CH"), each = 3), rep(17:19, 2))[-4],
                          fichiers_exports = nom_ref(refs_all), FALSE, refs_all, REFS_CHRONIQUES)
ok("un seul partiel manquant (CH,17), refs présentes : 1 itération, années = 17, pas de prep_das_chronique",
   sum(plan1$iterations$a_faire) == 1 && plan1$iterations$an[plan1$iterations$a_faire] == 17 && !any(plan1$refs$a_faire) &&
     identical(plan1$annees_a_preparer, 17L) && !plan1$prep_das_chronique && !plan1$rien_a_faire)
plan2 <- resoudre_besoins(c("CHR/U", "CH"), 17:19, 26L, nom_partiel(rep(c("CHR/U", "CH"), each = 3), rep(17:19, 2)), nom_ref(refs_all), FALSE, refs_all, REFS_CHRONIQUES)
ok("tout présent : rien à faire, aucune année", plan2$rien_a_faire && length(plan2$annees_a_preparer) == 0)
plan3 <- resoudre_besoins(c("CHR/U", "CH"), 17:19, 26L, nom_partiel(rep(c("CHR/U", "CH"), each = 3), rep(17:19, 2)), nom_ref(setdiff(refs_all, "ref_das_chronique")), FALSE, refs_all, REFS_CHRONIQUES)
ok("seule ref_das_chronique manque : année AN_REF, prep_das_chronique", identical(plan3$annees_a_preparer, 26L) && plan3$prep_das_chronique && sum(plan3$refs$a_faire) == 1)
plan4 <- resoudre_besoins(c("CHR/U", "CH"), 17:19, 26L, nom_partiel(rep(c("CHR/U", "CH"), each = 3), rep(17:19, 2)), nom_ref(setdiff(refs_all, "ref_das_aigu")), FALSE, refs_all, REFS_CHRONIQUES)
ok("seule ref_das_aigu manque : année AN_REF, pas de prep_das_chronique", identical(plan4$annees_a_preparer, 26L) && !plan4$prep_das_chronique)
plan5 <- resoudre_besoins(c("CHR/U", "CH"), 17:19, 26L, nom_partiel(rep(c("CHR/U", "CH"), each = 3), rep(17:19, 2)), nom_ref(refs_all), TRUE, refs_all, REFS_CHRONIQUES)
ok("FORCER_REFS : toutes les refs à faire, année AN_REF", all(plan5$refs$a_faire) && identical(plan5$annees_a_preparer, 26L) && plan5$prep_das_chronique)
ok("ordre des refs : ref_das_chronique puis distribution_e660 avant toute ref convertie", identical(plan0$refs$nom[1:2], c("ref_das_chronique", "ref_distribution_e660")) && "ref_distribution_e660" %in% REFS_CHRONIQUES)
ok("chemins complets acceptés (basename)", !any(resoudre_besoins("CH", 17L, 26L, "/x/y/catalogue_partiel_CH_17.parquet", file.path("/z", nom_ref(refs_all)), FALSE, refs_all, REFS_CHRONIQUES)$iterations$a_faire))
ok("imprimer_plan renvoie le plan", identical(utils::capture.output(p <- imprimer_plan(plan1)) |> length() > 0, TRUE) && identical(p, plan1))

cat("\n# partiels : méta et apports\n")
mc <- meta_partiels_courant(2L, 25L, 3:100, PIVOTS_LONGS, "v8-test")
ok("meta courant", mc$K_GRAINE_LONGS == 2L && identical(mc$DUREE_LONGS, c(3L, 100L)))
rt <- yaml::yaml.load(yaml::as.yaml(mc))
ok("aller-retour yaml compatible", is.null(verifier_partiels_meta(rt, mc)$erreur) && length(verifier_partiels_meta(rt, mc)$avertissements) == 0)
bloque <- function(courant, cle){ v <- verifier_partiels_meta(rt, courant); !is.null(v$erreur) && grepl(cle, v$erreur) && grepl("00_partiels", v$erreur) && grepl("FORCER_PARTIELS", v$erreur) }
ok("K_GRAINE_LONGS différent -> bloquant", bloque(meta_partiels_courant(3L, 25L, 3:100, PIVOTS_LONGS, "v8-test"), "K_GRAINE_LONGS"))
ok("NBDA_MAX différent -> bloquant", bloque(meta_partiels_courant(2L, 20L, 3:100, PIVOTS_LONGS, "v8-test"), "NBDA_MAX"))
ok("DUREE_LONGS différent -> bloquant", bloque(meta_partiels_courant(2L, 25L, 3:60, PIVOTS_LONGS, "v8-test"), "DUREE_LONGS"))
ok("PIVOTS_LONGS différent -> bloquant", bloque(meta_partiels_courant(2L, 25L, 3:100, setdiff(PIVOTS_LONGS, "prep_sc"), "v8-test"), "PIVOTS_LONGS"))
ok("plusieurs clés différentes -> toutes listées dans le message", { v <- verifier_partiels_meta(rt, meta_partiels_courant(3L, 20L, 3:100, PIVOTS_LONGS, "v8-test")); grepl("K_GRAINE_LONGS", v$erreur) && grepl("NBDA_MAX", v$erreur) })
ok("VERSION_SCRIPT différent -> avertissement seulement, non bloquant", { v <- verifier_partiels_meta(rt, meta_partiels_courant(2L, 25L, 3:100, PIVOTS_LONGS, "v8-autre")); is.null(v$erreur) && length(v$avertissements) == 1 && grepl("VERSION_SCRIPT", v$avertissements) })
ok("pas de méta existante -> rien", is.null(verifier_partiels_meta(NULL, mc)$erreur))
ap <- apports_partiel("CH", 17L, "calculé", tibble::tibble(diag2 = c("A", "B", "A"), n = c(2L, 3L, 1L)), "B")
ok("apports_partiel : stats du partiel seul", ap$nb_lignes_partiel == 3 && ap$sum_n_partiel == 6 && ap$nb_diag2_partiel == 2 && ap$nb_diag2_nouveaux == 1 && !"nb_lignes_cumul" %in% names(ap))
ok("verifier_meta_tirage : identique -> NULL ; différent -> message", is.null(verifier_meta_tirage(list(a = 1L, b = "x"), list(a = 1L, b = "x"), c("a", "b"))) &&
     grepl("b", verifier_meta_tirage(list(a = 1L, b = "x"), list(a = 1L, b = "y"), c("a", "b"))))

cat("\n# tirage : pénalisation et livrables\n")
pen <- penaliser_comp_diabete(comp_diabete_fx, CAGE_PED, CAGE_AGES, 0.2, 0.5)
ok("penaliser_comp_diabete : .9 = 20 % du total chez [60-70[, 50 % chez [30-40[, autres inchangés",
   pen$nb[pen$cage == "[60-70[" & pen$diabete == "E11i" & pen$comp == "9"] == 0.2 * 38 &&
     pen$nb[pen$cage == "[30-40[" & pen$comp == "9"] == 0.5 * 36 && all(pen$nb[pen$comp != "9"] == comp_diabete_fx$nb[comp_diabete_fx$comp != "9"]))
lib <- libelles_cim(tibble::tibble(code = c("J44.9", "I10", "J44.9"), libelle = c("BPCO sp", "HTA", "doublon")))
ok("libelles_cim : codes sans point, premier libellé conservé", identical(lib, c(J449 = "BPCO sp", I10 = "HTA")))
df_rev <- tibble::tibble(ghm2 = c(rep("04M053", 6), rep("05M093", 2), "06C041"), sexe = "1", age = 70, cage = "[60-70[", duree = 5,
                         diag2 = "J449", diagnostic_associes = c(rep("I10 E785", 8), "N189"), graine = c(rep("I10", 8), ""), hta = "I10",
                         cmd = substr(c(rep("04M053", 6), rep("05M093", 2), "06C041"), 1, 2))
set.seed(12); e <- echantillonner_revue(df_rev, 5)
ok("echantillonner_revue : 5 lignes, chaque CMD représentée (round-robin)", nrow(e) == 5 && all(c("04", "05", "06") %in% e$cmd))
fr <- formater_revue(e, "longs", lib)
ok("formater_revue : libellés et marque [G] sur la graine", all(grepl("I10 \\(HTA\\) \\[G\\]", fr$das_libelles[fr$dp == "J449" & fr$nb_das == 2])) && all(fr$dp_libelle == "BPCO sp") && all(fr$branche == "longs"))
ok("formater_revue : branche courts (hta_scenario, sans graine) -> colonne hta reprise, pas de [G]",
   { fc <- formater_revue(df_rev |> dplyr::select(-graine, -hta) |> dplyr::mutate(hta_scenario = "I10"), "courts", lib)
     nrow(fc) == nrow(df_rev) && all(fc$hta == "I10") && !any(grepl("\\[G\\]", fc$das_libelles)) })
ok("formater_revue : code inconnu -> ?", any(grepl("N189 \\(\\?\\)", formater_revue(df_rev, "longs", lib)$das_libelles)))
td <- top_das_par_cmd(df_rev, 1)
ok("top_das_par_cmd : 1 par CMD, rang 1", nrow(td) == 3 && all(td$rang == 1) && td$das[td$cmd == "04"] == "E785")


# ============================================================ conversion E669 ==
cat("\n# convertir_e669\n")
ok("suffixes conservés : E6690 -> E6600, E6692 -> E6602, E66920 -> E66020, E6691 -> E6601",
   identical(convertir_e669(c("E6690", "E6692", "E66920", "E6691")), c("E6600", "E6602", "E66020", "E6601")))
ok("E669 nu inchangé à ce niveau", convertir_e669("E669") == "E669")
ok("NA-sûre", is.na(convertir_e669(NA)) && identical(convertir_e669(c(NA, "E6690")), c(NA, "E6600")))
ok("E661/E662/E668 et E660 intacts", identical(convertir_e669(c("E6610", "E6620", "E6680", "E6600", "E66")), c("E6610", "E6620", "E6680", "E6600", "E66")))
ok("codes non E66 intacts, vecteur vide", identical(convertir_e669(c("I10", "J449", "K6690")), c("I10", "J449", "K6690")) && length(convertir_e669(character(0))) == 0)
ok("repartir_proportionnel : sum conservée, plus forts restes", identical(repartir_proportionnel(10, c(0.5, 0.3, 0.2)), c(5, 3, 2)) &&
     identical(repartir_proportionnel(7, c(1, 1, 1)), c(3, 2, 2)) && sum(repartir_proportionnel(11, c(0.45, 0.35, 0.2))) == 11 && length(repartir_proportionnel(3, numeric(0))) == 0)

cat("\n# distribution_e660 / classes_e660\n")
ref_e660 <- tibble::tibble(diag2 = "J449", das = c("E6600", "E6601", "E6602", "E6600", "E6602", "E6690", "I10"),
                           sexe = c("1", "1", "1", "2", "2", "1", "1"), cage = c(rep("[60-70[", 5), "[60-70[", "[60-70["),
                           niveau = "1", type_liste = "Patho_chro", caract = "x", nb_das = c(60, 30, 10, 20, 20, 5, 100))
dist <- distribution_e660(ref_e660)
ok("distribution : E660x seulement (E6690 exclu), strates + globale", !any(dist$code == "E6690") && sum(is.na(dist$cage)) == 3 && nrow(dist) == 8)
ok("parts par strate : (1) 0.6/0.3/0.1 ; (2) 0.5/0.5", { s1 <- dist[!is.na(dist$cage) & dist$sexe == "1", ]; s2 <- dist[!is.na(dist$cage) & dist$sexe == "2", ]
   identical(round(s1$part[order(s1$code)], 3), c(0.6, 0.3, 0.1)) && identical(round(s2$part[order(s2$code)], 3), c(0.5, 0.5)) })
ok("part globale : 80/30/30 sur 140", identical(round(dist$part[is.na(dist$cage)][order(dist$code[is.na(dist$cage)])], 4), round(c(80, 30, 30) / 140, 4)))
ok("cascade : strate connue", identical(classes_e660(dist, "[60-70[", "2")$code, c("E6600", "E6602")))
ok("cascade : strate inconnue -> globale", identical(classes_e660(dist, "[80-[", "1")$code, c("E6600", "E6601", "E6602")))
ok("cascade : sans distribution -> défaut", identical(classes_e660(distribution_e660(ref_e660[0, ]), "[60-70[", "1", "0"), tibble::tibble(code = "E6600", part = 1)))
ok("distribution vide sur table sans E660", nrow(distribution_e660(tibble::tibble(das = "I10", nb_das = 1, cage = "a", sexe = "1"))) == 0)

cat("\n# repartir_e669_nu / convertir_e669_comptes\n")
df_nu <- tibble::tibble(diag2 = "J449", das = c("E669", "E669", "E669", "I10"), sexe = c("1", "2", "1", "1"),
                        cage = c("[60-70[", "[60-70[", "[80-[", "[60-70["), nb_das = c(100, 7, 10, 3))
r <- repartir_e669_nu(df_nu, "das", c("diag2", "sexe", "cage"), "nb_das", dist)
ok("proportionnalité exacte strate (1) : 100 -> 60/30/10", { x <- r[r$sexe == "1" & r$cage == "[60-70[" & grepl("^E660", r$das), ]; identical(x$nb_das[order(x$das)], c(60, 30, 10)) })
ok("plus forts restes strate (2) : 7 -> 4/3, sum conservée", { x <- r[r$sexe == "2", ]; identical(x$nb_das[order(x$das)], c(4, 3)) })
ok("cascade globale pour strate inconnue : 10 -> 6/2/2 (80/30/30 sur 140)", { x <- r[r$cage == "[80-[", ]; identical(x$nb_das[order(x$das)], c(6, 2, 2)) })
ok("sum(n) conservée globalement, ligne I10 intacte, schéma préservé", sum(r$nb_das) == sum(df_nu$nb_das) && any(r$das == "I10" & r$nb_das == 3) && identical(names(r), names(df_nu)))
ok("cascade défaut sans distribution", { x <- repartir_e669_nu(df_nu[1, ], "das", c("diag2", "sexe", "cage"), "nb_das", dist[0, ], "0"); x$das == "E6600" && x$nb_das == 100 })
ok("sans E669 nu : df inchangé", identical(repartir_e669_nu(df_nu[4, ], "das", c("diag2", "sexe", "cage"), "nb_das", dist), df_nu[4, ]))
df_c <- tibble::tibble(diag2 = c("J449", "J449", "J449", "E6690", "E669"), das = c("E6690", "E6600", "E669", "I10", "I10"),
                       sexe = "1", cage = "[60-70[", nb_das = c(5, 10, 10, 2, 10))
rc <- convertir_e669_comptes(df_c, "das", c("diag2", "sexe", "cage"), "nb_das", dist)
ok("comptes : E6690 fusionné avec E6600, nu réparti, ré-agrégation, sum conservée",
   sum(rc$nb_das) == sum(df_c$nb_das) && rc$nb_das[rc$diag2 == "J449" & rc$das == "E6600"] == 5 + 10 + 6 && !any(grepl("^E669", rc$das)) && identical(names(rc), names(df_c)))
rc2 <- convertir_e669_comptes(rc, "diag2", c("das", "sexe", "cage"), "nb_das", dist)
ok("comptes sur diag2 : E6690 -> E6600, E669 nu réparti (10 -> 6/3/1), aucun ^E669 résiduel",
   !any(grepl("^E669", rc2$diag2)) && sum(rc2$nb_das) == sum(df_c$nb_das) && rc2$nb_das[rc2$diag2 == "E6600" & rc2$das == "I10"] == 2 + 6)

cat("\n# convertir_e669_combo\n")
df_g <- tibble::tibble(mode_hospit = "HC", sexe = "1", cage = "[60-70[", diag2 = "J449",
                       diagnostic_associes = c("I10 N189", "E6690 I10", "E6600 I10", "E669 I10", "E6600 E669"), n = c(4, 3, 2, 10, 10))
rg <- convertir_e669_combo(df_g, "diagnostic_associes", c("mode_hospit", "sexe", "cage", "diag2"), "n", dist)
ok("combo : tri C et fusion E6690 -> E6600 avec la ligne existante", rg$n[rg$diagnostic_associes == "E6600 I10"] == 3 + 2 + 6)
ok("combo : E669 nu éclaté en 3 lignes (6/3/1), totaux conservés", sum(rg$n) == sum(df_g$n) && rg$n[rg$diagnostic_associes == "E6601 I10"] == 3 && rg$n[rg$diagnostic_associes == "E6602 I10"] == 1)
ok("combo : E6600 E669 -> E6600 seul (dédoublonné) 6, E6600 E6601 3, E6600 E6602 1", rg$n[rg$diagnostic_associes == "E6600"] == 6 && rg$n[rg$diagnostic_associes == "E6600 E6601"] == 3 && rg$n[rg$diagnostic_associes == "E6600 E6602"] == 1)
ok("combo : aucun ^E669, schéma préservé, ligne sans E66 intacte", !any(grepl("E669", rg$diagnostic_associes)) && identical(names(rg), names(df_g)) && rg$n[rg$diagnostic_associes == "I10 N189"] == 4)
ok("combo sans E669 : ré-agrégation seule", identical(convertir_e669_combo(df_g[1, ], "diagnostic_associes", c("mode_hospit", "sexe", "cage", "diag2"), "n", dist)$n, 4))
ok("convertir_e669_distinct : nu -> une ligne par classe de la strate, suffixé converti, distinct",
   { d <- tibble::tibble(sexe = "1", cage = "[60-70[", diag2 = c("E669", "E6690", "E6600", "I10"), mdp = "DP")
     x <- convertir_e669_distinct(d, "diag2", dist); setequal(x$diag2, c("E6600", "E6601", "E6602", "I10")) && nrow(x) == 4 })
ok("compter_e669 / effectifs_e660", compter_e669(df_g, c("diag2", "diagnostic_associes")) == 3 && identical(effectifs_e660(rg, "diagnostic_associes")$code, c("E6600", "E6601", "E6602")))
imp <- impact_conversion_catalogue(df_g, rg, c("mode_hospit", "sexe", "cage", "diag2"), 5, "n")
ok("impact_conversion_catalogue : totaux, lignes fusionnées, effectifs E669", imp$n_total_avant == imp$n_total_apres && imp$lignes_fusionnees == nrow(df_g) - nrow(rg) &&
     imp$e669_graine_suffixe == 3 && imp$e669_graine_nu == 20 && imp$e669_diag2_nu == 0)
ok("impact_niveau_cma : niveau différent compté", { r <- impact_niveau_cma(tibble::tibble(das = c("E6690", "E6600", "E6692"), niveau = c("2", "1", "2"), nb_das = c(5, 1, 3)))
     r$effectif_e669 == 8 && r$niveau_change == 5 && r$cible_inconnue == 3 })


# ============================================================ mémoire 15 GiB ==
cat("\n# collapse_graine\n")
piv_t <- c("mode_hospit", "sexe", "cage", "diag2")
topk <- tibble::tibble(ident = c(3, 3, 1, 2, 2, 4), mode_hospit = "HC", sexe = "1",
                       cage = c("[60-70[", "[60-70[", "[60-70[", "[80-[", "[80-[", "[60-70["), diag2 = "J449",
                       das = c("N189", "I500", "I10", "E785", "A000", NA))
cg2 <- collapse_graine(topk, piv_t, 2)
ok("k = 2 : appariement trié en ordre C, séjour à 1 DAS, séjour sans DAS -> \"NA\"",
   setequal(cg2$diagnostic_associes, c("I500 N189", "I10", "A000 E785", "NA")) && all(cg2$n == 1) && identical(names(cg2), c(piv_t, "diagnostic_associes", "n")))
ok("k = 2 vectorisé == repli générique (k = 3 sur mêmes données à 2 DAS max)", identical(dplyr::arrange(cg2, dplyr::across(dplyr::everything())), dplyr::arrange(collapse_graine(topk, piv_t, 3), dplyr::across(dplyr::everything()))))
ok("k = 2 : agrégation des séjours identiques", { t2 <- dplyr::bind_rows(topk, topk |> dplyr::mutate(ident = ident + 10)); all(collapse_graine(t2, piv_t, 2)$n == 2) })
ok("df vide -> schéma complet, 0 ligne", { e <- collapse_graine(topk[0, ], piv_t, 2); nrow(e) == 0 && identical(names(e), c(piv_t, "diagnostic_associes", "n")) })
ok("k = 2 : ordre d'entrée indifférent", identical(dplyr::arrange(collapse_graine(topk[c(6, 5, 4, 3, 2, 1), ], piv_t, 2), dplyr::across(dplyr::everything())), dplyr::arrange(cg2, dplyr::across(dplyr::everything()))))

cat("\n# agreger_partiels (chemin incrémental et arrow)\n")
mk <- function(i) tibble::tibble(mode_hospit = "HC", sexe = c("1", "2", "1"), cage = "[60-70[", diag2 = c("J449", "J449", "E6690"),
                                 nbda = 2L, diagnostic_associes = c("I10 N189", "I10", "E785"), n = c(1L, 2L, 3L) * i)
dpart <- file.path(tempdir(), "partiels_t"); unlink(dpart, recursive = TRUE); dir.create(dpart)
fp <- file.path(dpart, sprintf("p_%d.parquet", 1:3))
for(i in 1:3) arrow::write_parquet(mk(i), fp[i])
ref_global <- dplyr::bind_rows(lapply(1:3, mk)) |> dplyr::summarise(n = sum(n), .by = c(mode_hospit, sexe, cage, diag2, nbda, diagnostic_associes)) |>
  dplyr::arrange(dplyr::across(dplyr::everything()))
r_inc <- agreger_partiels(fp, c("mode_hospit", "sexe", "cage", "diag2", "nbda", "diagnostic_associes"), "n", chemin = "incremental")
ok("chemin (b) incrémental == bind_rows + summarise global", identical(as.data.frame(r_inc), as.data.frame(ref_global)))
cles <- tibble::tibble(sexe = "1", diag2 = "J449")
ref_f <- ref_global |> dplyr::semi_join(cles, by = c("sexe", "diag2"))
r_inc_f <- agreger_partiels(fp, c("mode_hospit", "sexe", "cage", "diag2", "nbda", "diagnostic_associes"), "n", filtre_cles = cles, chemin = "incremental")
ok("chemin (b) avec filtre de clés == référence filtrée", identical(as.data.frame(r_inc_f), as.data.frame(ref_f)) && nrow(r_inc_f) == 1)
r_piv <- agreger_partiels(fp, c("sexe", "diag2"), "n", chemin = "incremental")
ok("chemin (b) niveau pivots : sommes exactes", r_piv$n[r_piv$sexe == "1" & r_piv$diag2 == "J449"] == 6 && r_piv$n[r_piv$diag2 == "E6690"] == 18)
if(!ARROW_MOCK){
  sans_repli <- function(expr){ w <- NULL; v <- withCallingHandlers(expr, warning = function(x){ w <<- conditionMessage(x); invokeRestart("muffleWarning") }); list(v = v, repli = !is.null(w) && grepl("repli", w)) }
  ra <- sans_repli(agreger_partiels(fp, c("mode_hospit", "sexe", "cage", "diag2", "nbda", "diagnostic_associes"), "n", chemin = "arrow"))
  ok("chemin (a) arrow::open_dataset == chemin (b), SANS repli", !ra$repli && identical(as.data.frame(ra$v), as.data.frame(r_inc)))
  raf <- sans_repli(agreger_partiels(fp, c("mode_hospit", "sexe", "cage", "diag2", "nbda", "diagnostic_associes"), "n", filtre_cles = cles, chemin = "arrow"))
  ok("chemin (a) avec filtre == chemin (b) avec filtre, SANS repli", !raf$repli && identical(as.data.frame(raf$v), as.data.frame(r_inc_f)))
  rap <- sans_repli(agreger_partiels(fp, c("sexe", "diag2"), "n", chemin = "arrow"))
  ok("chemin (a) niveau pivots == chemin (b), SANS repli", !rap$repli && identical(as.data.frame(rap$v), as.data.frame(r_piv)))
  ok("sélection auto = arrow quand disponible", arrow_dataset_disponible())
} else ok("mock arrow : sélection auto = incrémental", !arrow_dataset_disponible())
ok("filtre sans correspondance -> 0 ligne, schéma conservé", { z <- agreger_partiels(fp, c("sexe", "diag2"), "n", filtre_cles = tibble::tibble(diag2 = "ZZZ"), chemin = "incremental"); nrow(z) == 0 && identical(names(z), c("sexe", "diag2", "n")) })

cat("\n# cles_brutes_retenues\n")
cols_s <- c("sexe", "cage", "diag2")
pb <- tibble::tibble(sexe = "1", cage = "[60-70[", diag2 = c("J449", "E6690", "E669", "E669", "I10", "E6691"), n = c(5L, 1L, 1L, 1L, 1L, 1L))
pb$cage[4] <- "[80-["
ret <- tibble::tibble(sexe = "1", cage = c("[60-70[", "[60-70[", "[80-["), diag2 = c("J449", "E6600", "E6602"))
cb <- cles_brutes_retenues(pb, ret, cols_s, dist)
ok("identité : J449 retenu ; suffixé : E6690 -> E6600 retenu ; E6691 -> E6601 non retenu ; I10 non retenu",
   "J449" %in% cb$diag2 && "E6690" %in% cb$diag2 && !"E6691" %in% cb$diag2 && !"I10" %in% cb$diag2)
ok("nu multi-cibles dont une retenue (strate 1 : E6600/1/2, E6600 retenu) -> retenu", any(cb$diag2 == "E669" & cb$cage == "[60-70["))
ok("nu dont une cible retenue via cascade globale ([80-[ -> E6602 retenu) -> retenu", any(cb$diag2 == "E669" & cb$cage == "[80-["))
ok("nu aucune cible retenue -> non retenu", !any(cles_brutes_retenues(pb, ret[ret$diag2 == "J449", ], cols_s, dist)$diag2 == "E669"))
ok("sans clé retenue -> vide ; schéma = cols", { z <- cles_brutes_retenues(pb, ret[0, ], cols_s, dist); nrow(z) == 0 && identical(names(z), cols_s) })
ip <- impact_conversion_pivots(pb, convertir_e669_comptes(pb, "diag2", c("sexe", "cage"), "n", dist), cols_s, 1, "n")
ok("impact_conversion_pivots : totaux, E669 diag2 suffixé/nu, profils", ip$n_total_avant == ip$n_total_apres && ip$e669_diag2_suffixe == 2 && ip$e669_diag2_nu == 2 && ip$profils_seuil_avant == 1 && ip$profils_seuil_apres >= 1)
ok("effectif_e669_combos", { e <- effectif_e669_combos(tibble::tibble(g = c("E6690 I10", "E669", "I10"), n = c(2, 3, 4)), "g", "n"); e$suffixe == 2 && e$nu == 3 })

cat("\n# recouvrement_partiels\n")
A <- tibble::tibble(mode_hospit = "HC", sexe = "1", diag2 = c("J449", "J449", "I500"), diagnostic_associes = c("I10", "N189", "I10"), n = c(10L, 5L, 2L))
B <- tibble::tibble(mode_hospit = "HC", sexe = c("1", "1", "1", "2"), diag2 = c("J449", "J449", "K802", "J449"), diagnostic_associes = c("I10", "E785", "I10", "I10"), n = c(4L, 6L, 3L, 7L))
rc <- recouvrement_partiels(A, B, c("mode_hospit", "sexe", "diag2"))
ok("combinaisons : 1 commune sur 4 (25 %), séjours vus 4/20", rc$nb_A == 3 && rc$nb_B == 4 && rc$nb_communes == 1 && rc$part_combos_B_vues == 0.25 && rc$part_sejours_B_vus == 0.2 && rc$sejours_B_uniques_nouveaux == 16)
ok("pivots : (HC,1,J449) commun sur 3 pivots B, séjours pivots 10/20", rc$nb_pivots_A == 2 && rc$nb_pivots_B == 3 && rc$nb_pivots_communs == 1 && rc$part_pivots_B_vus == 1/3 && rc$part_sejours_pivots_B_vus == 0.5)
ok("diag2 nouveaux : K802", rc$nb_diag2_B_nouveaux == 1)
ok("B vide -> parts NA sans erreur", is.na(recouvrement_partiels(A, B[0, ], c("mode_hospit", "sexe", "diag2"))$part_combos_B_vues))

cat("\n# mesurer_memoire\n")
jm <- mesurer_memoire("etape 1", numeric(1e6), NULL, 10, verbose = FALSE)
jm <- mesurer_memoire("etape 2", NULL, jm, 10, verbose = FALSE)
ok("schéma du csv : etiquette, horodatage, taille_objet_mo, memoire_utilisee_go, pic_go, alerte",
   identical(names(jm), c("etiquette", "horodatage", "taille_objet_mo", "memoire_utilisee_go", "pic_go", "alerte")) && nrow(jm) == 2 && is.na(jm$taille_objet_mo[2]) && jm$taille_objet_mo[1] > 0 && all(!jm$alerte))
ok("seuil d'alerte : avertissement et colonne alerte", { w <- NULL; j3 <- withCallingHandlers(mesurer_memoire("gros", NULL, NULL, 0.000001, verbose = FALSE), warning = function(x){ w <<- conditionMessage(x); invokeRestart("muffleWarning") }); j3$alerte && grepl("SEUIL_ALERTE_GO", w) })


# ============================================================ aval production ==
cat("\n# typologie_sejour\n")
typo <- charger_typologie(file.path(racine, "referentiels", "typologie_sejours.yaml"))
ok("yaml == listes STREAM (recopiées telles quelles)", identical(typo$RACINES_GREFFES_CART, c("27Z02", "27Z03")) && identical(typo$RACINES_TRANSPLANT, c("27C02", "27C03", "27C04", "27C05", "27C06", "27C07")) &&
     identical(typo$RACINES_IMG_FC, c("14Z04", "14C05", "14C06", "14C09", "14Z10", "14Z15", "14Z09")) && identical(typo$RACINES_BB_CHIR, c("15C02", "15C03", "15C04", "15C05", "15C06", "15M10", "15M11", "15M13", "15M14")) &&
     identical(typo$RACINES_AUTRE_NEONAT, c("15M02", "15M03", "15M04")) && length(typo$DPEC_TO_TPEC) == 22 && typo$DPEC_TO_TPEC[["Chirurgie adultes > 3 nuits"]] == "Chirurgie et interventionnel")
cas <- tibble::tibble(
  ghm2 = c("27Z02Z", "27C06A", "22Z02B", "14Z08Z", "14Z04Z", "14Z13T", "14Z13B", "14Z13A", "15M05A", "15M10B", "15C02A", "15M02A", "28Z04Z", "28Z07Z", "28Z07Z", "28Z01Z", "04M05B", "04M05B", "04M05B", "06C04B", "06C04B", "05K10A", "05K10A", "90H00Z"),
  diag2 = c(rep("J449", 12), "Z04801", "Z511", "Z511", "Z512", rep("J449", 8)),
  age = c(rep(70, 14), 15, 70, rep(70, 8)), duree = c(rep(5, 16), 5, 2, 5, 5, 2, 5, 2, 5),
  mode_hospit = c(rep("HC", 18), "HP", rep("HC", 5)))
r <- typologie_sejour(cas, typo)
attendu <- c("Greffes de moelle, CAR-T Cells", "Transplantations", "Brûlés", "IVG", "IMG & fausses couches", "Accouchement normal mère", "Accouchement pathologique mère", "Accouchement normal mère",
             "Bébé normal", "Bébé néonat med", "Bébé néonat chir", "Autre néonat", "Séance polysomno", "Séance chimiothérapie simple adulte", "Séances simples", "Séances simples",
             "Médecine adultes > 3 nuits", "Médecine adultes < 3 nuits", "HDJ médecine adultes", "Chirurgie adultes > 3 nuits", "Chirurgie adultes < 3 nuits", "Interventionnel adultes > 3 nuits", "Interventionnel adultes < 3 nuits", "Autre")
ok("typologie : un cas par classe atteignable (libellés STREAM)", identical(r$DPEC, attendu))
ok("ordre : 15M10 -> Bébé néonat med malgré BB_CHIR ; 14Z13T -> accouchement normal ; 14Z13A (sévérité A) -> normal, pas pathologique",
   r$DPEC[10] == "Bébé néonat med" && r$DPEC[6] == "Accouchement normal mère" && r$DPEC[8] == "Accouchement normal mère" && r$DPEC[7] == "Accouchement pathologique mère")
ok("ordre : Z511 age 15 -> Séances simples (pas chimio adulte) ; CMD 28 avant M/Z", r$DPEC[15] == "Séances simples" && r$DPEC[13] == "Séance polysomno")
ok("ordre : 14Z10 (IMG_FC et ACC_PATHO) -> IMG & fausses couches (IMG_FC testé avant)", typologie_sejour(tibble::tibble(ghm2 = "14Z10B", diag2 = "O03", age = 30, duree = 2, mode_hospit = "HC"), typo)$DPEC == "IMG & fausses couches")
ok("TPEC via DPEC_TO_TPEC, défaut Autre", r$TPEC[1] == "Séjours complexes" && r$TPEC[6] == "Obstétrique" && r$TPEC[24] == "Autre" && all(r$TPEC[17:19] == "Médecine") && all(r$TPEC[20:23] == "Chirurgie et interventionnel") && r$TPEC[13] == "Médecine")
ok("âge en classe ge_18/lt_18 et durée constante (catalogue longs)",
   { c2 <- typologie_sejour(tibble::tibble(ghm2 = c("28Z07Z", "28Z07Z", "04M05B"), diag2 = "Z511", age = c("ge_18", "lt_18", "ge_18"), mode_hospit = "HC"), typo, duree_defaut = 3)
     identical(c2$DPEC, c("Séance chimiothérapie simple adulte", "Séances simples", "Médecine adultes > 3 nuits")) })
ok("chevauchement BB_MED/BB_CHIR présent dans le yaml (inoffensif, l'ordre prime)", all(c("15M10", "15M11", "15M13", "15M14") %in% typo$RACINES_BB_CHIR))

cat("\n# lire_catalogue / parts par lettre\n")
dcat <- file.path(tempdir(), "cat_ds"); unlink(dcat, recursive = TRUE); dir.create(dcat)
cat_fx2 <- tibble::tibble(diag2 = c("J449", "J440", "I500", "K802"), cage = c("[60-70[", "[60-70[", "[70-80[", "[1-5["), poids = c(5, 3, 8, 2), age = c("ge_18", "ge_18", "ge_18", "lt_18"),
                          type_unite = "HC", ghm2 = "04M053", mode_hospit = "HC", diagnostic_associes = "I10")
cat_fx2$lettre <- lettre_de(cat_fx2$diag2)
for(L in unique(cat_fx2$lettre)) arrow::write_parquet(cat_fx2[cat_fx2$lettre == L, ], file.path(dcat, nom_part_lettre(L)))
ok("lettres_catalogue", identical(lettres_catalogue(dcat), c("I", "J", "K")))
ok("lire_catalogue : parts filtrées par lettres et colonnes", { d <- lire_catalogue(dcat, lettres = c("J", "K"), colonnes = c("diag2", "poids")); setequal(d$diag2, c("J449", "J440", "K802")) && identical(names(d), c("diag2", "poids")) })
ok("lire_catalogue : toutes les parts == fixture", setequal(lire_catalogue(dcat)$diag2, cat_fx2$diag2) && nrow(lire_catalogue(dcat)) == 4)
ok("lire_catalogue : lettre absente -> NULL", is.null(lire_catalogue(dcat, lettres = "Z")))
mono <- file.path(tempdir(), "mono.parquet"); arrow::write_parquet(cat_fx2[, setdiff(names(cat_fx2), "lettre")], mono)
ok("lire_catalogue : monofichier déprécié (message) avec lettre ajoutée", { msg <- NULL; d <- withCallingHandlers(lire_catalogue(file.path(tempdir(), "inexistant"), mono, lettres = "I"), message = function(m){ msg <<- conditionMessage(m); invokeRestart("muffleMessage") }); grepl("déprécié", msg) && d$diag2 == "I500" })
ok("lire_catalogue : ni dataset ni monofichier -> stop nommant le magasin partagé et les étapes (etape_catalogue puis repartitionner)", { m <- tryCatch(lire_catalogue(file.path(tempdir(), "x", "catalogue_longs_seuil"), file.path(tempdir(), "x", "y.parquet")), error = function(e) conditionMessage(e)); grepl("magasin partagé", m) && grepl("etape_catalogue\\(\\)", m) && grepl("etape_repartitionner_catalogue", m) })
if(!ARROW_MOCK) ok("lire_catalogue : chemin dataset arrow (réel)", arrow_dataset_disponible() && nrow(lire_catalogue(dcat, lettres = "J")) == 2) else ok("lire_catalogue : dataset arrow non testé (mock, note)", TRUE)

cat("\n# sélection quota_dp_fixe\n")
pops <- list(pediatrie = c("[0-1[", "[1-5[", "[5-10[", "[10-15[", "[15-18["), adulte = c("[18-30[", "[30-40[", "[40-50[", "[50-60[", "[60-70[", "[70-80[", "[80-["))
ok("partition des cages exhaustive et exclusive", isTRUE(verifier_populations(pops, c("[1-5[", "[60-70["))))
ok("partition : cage absente -> stop", grepl("absentes", tryCatch(verifier_populations(pops, "[99-["), error = function(e) conditionMessage(e))))
ok("partition : cage en double -> stop", grepl("en double", tryCatch(verifier_populations(list(a = "[1-5[", b = "[1-5["), "[1-5["), error = function(e) conditionMessage(e))))
ok("population_de", identical(population_de(c("[1-5[", "[80-["), pops), c("pediatrie", "adulte")))
ok("budget au prorata du nb de DP, total exact", { b <- repartir_budget_populations(1000L, c(pediatrie = 30L, adulte = 70L)); identical(b, c(pediatrie = 300L, adulte = 700L)) && sum(repartir_budget_populations(1001L, c(a = 1L, b = 2L))) == 1001 })
ok("variantes_par_ligne : k=1 -> X ; k=3, X=10 -> 4/4/2 ; total exact", identical(variantes_par_ligne(1, 7L), 7L) && identical(variantes_par_ligne(3, 10L), c(4L, 4L, 2L)) && sum(variantes_par_ligne(4, 9L)) == 9)
cat_sel <- tibble::tibble(
  diag2 = c(rep("J449", 6), rep("I500", 2), "K802", "O800", "O800", "O800"),
  ghm2 = c(rep("04M053", 3), rep("04M052", 3), "05M093", "05M093", "06C041", "14Z13A", "14Z13B", "14Z13A"),
  type_unite = c("HC", "HC", "SC", "HC", "GERIATRIE", "HC", "HC", "UHCD", "HC", "HC", "HC", "SC"),
  poids = c(50, 40, 30, 20, 15, 12, 20, 20, 30, 300, 200, 100), cage = "[60-70[", age = "ge_18", mode_hospit = "HC",
  diagnostic_associes = c("I10", "E785", "N189", "I10 E785", "I48", "G20", "I10", "E785", "I10", "Z370", "Z370 O342", "Z371"))
cat_sel$lettre <- lettre_de(cat_sel$diag2)
cat_sel <- typologie_sejour(cat_sel, typo, duree_defaut = 3)
ok("fixture : 14Z13A -> Accouchement normal mère (plafonné), 14Z13B -> pathologique (non plafonné)", cat_sel$DPEC[10] == "Accouchement normal mère" && cat_sel$DPEC[11] == "Accouchement pathologique mère")
set.seed(1); r1 <- selection_quota_dp_fixe_lettre(cat_sel, X = 10L, k = 1L, plafonds_dpec = list("Accouchement normal mère" = 3L))
ok("k = 1 : une ligne par (DP × groupe), X_dp variantes ; total exact", all(r1$stats$k_eff == 1) && all(r1$stats$variantes == r1$stats$X_dp) && sum(r1$selection$n_var) == sum(r1$stats$X_dp))
ok("plafond par (DP × DPEC plafonné) : O800 normal -> X_dp = 3 ; O800 reste -> 10", { st <- r1$stats[r1$stats$dp == "O800", ]; st$X_dp[st$groupe == "Accouchement normal mère"] == 3 && st$X_dp[st$groupe == ".reste"] == 10 && st$plafonne[st$groupe == "Accouchement normal mère"] })
ok("sans remise : aucune ligne dupliquée hors variantes", !any(duplicated(r1$selection[, c("diag2", "ghm2", "type_unite", "diagnostic_associes")])))
ok("planchers d'unités désactivés à k = 1 (mention)", all(!r1$stats$planchers_actifs) && sum(!r1$stats$planchers_actifs & r1$stats$lignes_disponibles > 1) >= 1)
ok("manque à gagner = max(0, X_dp - lignes disponibles)", r1$stats$manque_a_gagner[r1$stats$dp == "K802"] == 9 && r1$stats$manque_a_gagner[r1$stats$dp == "J449"] == 4)
set.seed(2); r3 <- selection_quota_dp_fixe_lettre(cat_sel, X = 10L, k = 3L)
ok("k = 3 : J449 -> 3 lignes distinctes, variantes 4/4/2 (dernière tronquée) ; K802 (1 ligne) -> 1 ligne × 10", { sj <- r3$selection[r3$selection$diag2 == "J449", ]; sk <- r3$selection[r3$selection$diag2 == "K802", ]
   nrow(sj) == 3 && identical(sort(sj$n_var, decreasing = TRUE), c(4L, 4L, 2L)) && nrow(sk) == 1 && sk$n_var == 10 })
ok("k = 3 : planchers actifs pour J449 (3 types, k >= 3) : un type par ligne", { sj <- r3$selection[r3$selection$diag2 == "J449", ]; r3$stats$planchers_actifs[r3$stats$dp == "J449"] && length(unique(sj$type_unite)) == 3 })
ok("DP à moins de k lignes -> toutes ses lignes", nrow(r3$selection[r3$selection$diag2 == "I500", ]) == 2)
set.seed(1); r1b <- selection_quota_dp_fixe_lettre(cat_sel, X = 10L, k = 1L, plafonds_dpec = list("Accouchement normal mère" = 3L))
ok("déterminisme sous seed", identical(r1$selection, r1b$selection))
ok("seed stable par (population, lettre)", seed_selection(1, "adulte", "J", pops) == seed_selection(1, "adulte", "J", pops) && seed_selection(1, "adulte", "J", pops) != seed_selection(1, "pediatrie", "J", pops) && seed_selection(1, "adulte", "J", pops) != seed_selection(1, "adulte", "K", pops))
ok("dedoublonner_variantes : jeux identiques à l'ordre près éliminés", { d <- tibble::tibble(diagnostic_associes = c("I10 E785", "E785 I10", "I10 N189"), variante = 1:3); nrow(dedoublonner_variantes(d)) == 2 })

cat("\n# index des références et tirage indexé\n")
idx <- indexer_ref_das(ref_aigu_fx)
ok("indexer_ref_das : une entrée par strate", length(idx) == 2 && inherits(idx, "index_ref_das"))
set.seed(21); a <- purrr::map(1:30, ~ sample_das_long("HC", "1", "ge_18", "[60-70[", "04M05", "04M053", "E11i", "I10", "J449", 4, "I500 N189", ref_das_aigu = ref_aigu_fx, refs = refs_fx, nb_tirage = 2)) |> purrr::list_rbind()
set.seed(21); b <- purrr::map(1:30, ~ sample_das_long("HC", "1", "ge_18", "[60-70[", "04M05", "04M053", "E11i", "I10", "J449", 4, "I500 N189", ref_das_aigu = idx, refs = refs_fx, nb_tirage = 2)) |> purrr::list_rbind()
ok("sample_das_long indexé == filtré sous même seed (identité)", identical(a, b))
ok("indexé : strate absente -> NULL", is.null(sample_das_long("HP", "1", "ge_18", "[60-70[", "04M05", "04M053", "N", "N", "J449", 4, "I500", ref_das_aigu = idx, refs = refs_fx)))
idx_c <- indexer_ref_chronique(ref_chro_fx)
set.seed(22); a <- purrr::map(1:20, ~ sample_das_court("HC", "1", "[60-70[", "04M05", "J449", 1, ref_chro = ref_chro_fx, ref_nb_chro = ref_nb_fx, refs = refs_fx, nb_tirages = 2)) |> purrr::list_rbind()
set.seed(22); b <- purrr::map(1:20, ~ sample_das_court("HC", "1", "[60-70[", "04M05", "J449", 1, ref_chro = idx_c, ref_nb_chro = ref_nb_fx, refs = refs_fx, nb_tirages = 2)) |> purrr::list_rbind()
ok("sample_das_court indexé == filtré (strate et repli)", identical(a, b) && identical(candidats_chroniques("ZZZ", "2", "[60-70[", idx_c, 20)$source, "repli"))
# unicité souple
set.seed(23)
u_riche <- sample_das_long("HC", "1", "ge_18", "[60-70[", "04M05", "04M053", "N", "N", "J449", 4, "I500", ref_das_aigu = idx, refs = refs_fx, nb_tirage = 5, dedoublonner = TRUE)
ok("unicité souple : strate riche -> jeux distincts, colonne nb_variantes_demandees", nrow(u_riche) >= 4 && all(u_riche$nb_variantes_demandees == 5) && !any(duplicated(vapply(split_das(u_riche$diagnostic_associes), function(v) paste(sort(v), collapse = " "), character(1)))))
ref_pauvre <- ref_aigu_fx[ref_aigu_fx$sexe == "1", ][1:2, ]; ref_pauvre$das <- c("N10", "N11")
set.seed(24)
u_pauvre <- sample_das_long("HC", "1", "ge_18", "[60-70[", "04M05", "04M053", "N", "N", "J449", 1, "I500", ref_das_aigu = indexer_ref_das(ref_pauvre), refs = refs_fx, nb_tirage = 5, dedoublonner = TRUE)
ok("unicité souple : strate pauvre (2 jeux possibles, n_var = 5) -> <= 2 variantes, aucun re-tirage", nrow(u_pauvre) <= 2 && all(u_pauvre$nb_variantes_demandees == 5) && all(u_pauvre$variante <= 5))
set.seed(24); u2 <- sample_das_long("HC", "1", "ge_18", "[60-70[", "04M05", "04M053", "N", "N", "J449", 1, "I500", ref_das_aigu = indexer_ref_das(ref_pauvre), refs = refs_fx, nb_tirage = 5, dedoublonner = TRUE)
ok("unicité souple : déterminisme inchangé", identical(u_pauvre, u2))

cat("\n# pmap_chunks : plages, atomicité, lots\n")
f_var <- function(id, nb_tirage){ tibble::tibble(id = id, variante = seq_len(nb_tirage), u = round(stats::runif(nb_tirage), 6)) }
df_v <- tibble::tibble(id = 1:23, nb_tirage = c(rep(3L, 11), rep(2L, 12)))
dA <- file.path(tempdir(), "pl_A"); dB <- file.path(tempdir(), "pl_B"); unlink(c(dA, dB), recursive = TRUE)
rA <- pmap_chunks(df_v, f_var, chunk_size = 5, dossier = dA, prefixe = "p", seed_base = 9, ecrire = ecrire_t, lire = lire_t, ext = ext_t, verbose = FALSE)
ok("une ligne et ses variantes vivent dans le même chunk", all(vapply(1:5, function(i){ d <- lire_t(file.path(dA, sprintf("p_chunk_%04d%s", i, ext_t))); all(table(d$id) == df_v$nb_tirage[match(unique(d$id), df_v$id)]) }, logical(1))))
r_none <- pmap_chunks(df_v, f_var, chunk_size = 5, dossier = dB, prefixe = "p", seed_base = 9, ecrire = ecrire_t, lire = lire_t, ext = ext_t, verbose = FALSE, chunk_range = c(1, 2))
ok("plage 1..2 : 2 chunks écrits, sidecar écrit, pas d'assemblage", is.null(r_none) && length(list.files(dB, pattern = "^p_chunk_")) == 2 && file.exists(file.path(dB, "p_chunks_meta.yaml")))
pmap_chunks(df_v, f_var, chunk_size = 5, dossier = dB, prefixe = "p", seed_base = 9, ecrire = ecrire_t, lire = lire_t, ext = ext_t, verbose = FALSE, chunk_range = c(4, 5))
err <- tryCatch({ pmap_chunks(df_v, f_var, chunk_size = 5, dossier = dB, prefixe = "p", seed_base = 9, ecrire = ecrire_t, lire = lire_t, ext = ext_t, verbose = FALSE, chunk_range = c(1, 2), assembler = TRUE); NULL }, error = function(e) conditionMessage(e))
ok("assemblage demandé alors qu'un chunk hors plage manque -> stop listant le chunk", !is.null(err) && grepl("p_chunk_0003", err))
rB <- pmap_chunks(df_v, f_var, chunk_size = 5, dossier = dB, prefixe = "p", seed_base = 9, ecrire = ecrire_t, lire = lire_t, ext = ext_t, verbose = FALSE, chunk_range = c(3, 3), assembler = TRUE)
ok("plages disjointes couvrant tout == run complet bit à bit", identical(rA, rB))
ok("sidecar partagé non réécrit entre sessions (même contenu)", identical(yaml::read_yaml(file.path(dA, "p_chunks_meta.yaml"))[c("n", "chunk_size", "seed_base", "nb_chunks")], yaml::read_yaml(file.path(dB, "p_chunks_meta.yaml"))[c("n", "chunk_size", "seed_base", "nb_chunks")]))
unlink(file.path(dB, sprintf("p_chunk_%04d%s", 2, ext_t))); writeLines("partiel", file.path(dB, sprintf("p_chunk_%04d%s.tmp", 2, ext_t)))
rC <- pmap_chunks(df_v, f_var, chunk_size = 5, dossier = dB, prefixe = "p", seed_base = 9, ecrire = ecrire_t, lire = lire_t, ext = ext_t, verbose = FALSE)
ok("atomicité : .tmp orphelin ignoré et chunk recalculé, résultat identique", identical(rA, rC) && !file.exists(file.path(dB, sprintf("p_chunk_%04d%s.tmp", 2, ext_t))))
lots <- list(); lire_chunks_par_lots(dA, "p", 2, function(d, i) lots[[i]] <<- nrow(d), ext = ext_t, lire = lire_t)
ok("lire_chunks_par_lots : 5 chunks en lots de 2 -> 3 lots, total conservé", length(lots) == 3 && sum(unlist(lots)) == nrow(rA))

cat("\n# statistiques accumulées par lot et mémoire de session\n")
df_st <- dplyr::bind_rows(sc_st1 <- tibble::tibble(mode_hospit = "HC", sexe = "1", age = "ge_18", cage = c("[60-70[", "[60-70[", "[70-80["), racine = "04M05", ghm2 = "04M053", diabete = "N", hta = "N", diag2 = "J449", nbda = 2L, type_unite = "HC", prep_sc = 0,
                                                    poids = 11, graine = "I10", diabete_scenario = "N", diagnostic_associes = c("I10 E785", "I10 N189", "I10 E785 J440")))
ref_st <- stats_branche_test <- list(n = nrow(df_st), distribution = distribution_nb_das(df_st), top = top_das_par_cmd(df_st, 30), taux = taux_imprecis(df_st, c("J440")), e660 = effectifs_e660(df_st, c("diag2", "diagnostic_associes")))
acc <- acc_stats_init(); acc <- acc_stats_ajouter(acc, df_st[1:2, ], PIVOTS_LONGS, c("J440"), hta_autres_fx, 10, c("diag2", "graine", "diagnostic_associes")); acc <- acc_stats_ajouter(acc, df_st[3, ], PIVOTS_LONGS, c("J440"), hta_autres_fx, 10, c("diag2", "graine", "diagnostic_associes"))
fs <- acc_stats_final(acc)
ok("acc_stats par lots == stats globales (n, distribution, top, taux, contrôles)",
   fs$n == 3 && identical(as.data.frame(fs$distribution)[, c("cage", "n", "moy", "min", "max")], as.data.frame(ref_st$distribution)[, c("cage", "n", "moy", "min", "max")]) &&
     identical(as.data.frame(fs$top_das), as.data.frame(ref_st$top)) && fs$taux_imprecis == ref_st$taux && fs$controles$doublons_categorie == 0 && fs$pivots == 2)
ok("memoire_session : tableau trié décroissant", { m <- utils::capture.output(d <- memoire_session(list(g = environment()), n_max = 5)); is.data.frame(d) && all(diff(d$taille_mo) <= 0) && all(c("env", "objet", "classe", "taille_mo") %in% names(d)) })


# ============================================================ finitions exploitation / magasins partagés ==
cat("\n# gardes des magasins partagés (verifier_magasin, généralisation de Q13), message catalogue absent\n")
cfg <- valeurs_effectives_config()
ok("verifier_magasin : méta absent -> ok ; méta identique -> ok (références, catalogue, courts, partiels)",
   all(vapply(names(CLES_MAGASINS), function(m) verifier_magasin(m, NULL, cfg)$ok && verifier_magasin(m, meta_magasin(m, cfg), cfg)$ok, logical(1))))
v <- verifier_magasin("references", meta_magasin("references", cfg), modifyList(cfg, list(AN_REF = 25L, CONVERSION_E669 = FALSE)))
ok("verifier_magasin : clés en écart nommées (magasin / courant), drapeau FORCER et soupape de chemin dans le message",
   !v$ok && setequal(v$differences, c("AN_REF", "CONVERSION_E669")) && grepl("AN_REF : magasin = 26 ; courant = 25", v$message) && grepl("FORCER_REFS <- TRUE", v$message) &&
     grepl("sert TOUS les profils", v$message) && grepl("CHEMINS_SURCHARGES\\$references", v$message) && grepl("10_references/_meta.yaml", v$message))
ok("verifier_magasin catalogue : écart de périmètre -> issue (3) aligner ANS_HISTORIQUE ; vecteurs comparés valeur à valeur (3:100 == liste yaml)",
   { m <- meta_magasin("catalogue", cfg); f <- file.path(tempdir(), "m_cat.yaml"); yaml::write_yaml(m, f); rt <- yaml::read_yaml(f)
     verifier_magasin("catalogue", rt, cfg)$ok && { w <- verifier_magasin("catalogue", rt, modifyList(cfg, list(ANS_HISTORIQUE = 22:26))); !w$ok && grepl("aligner ANS_HISTORIQUE", w$message) } })
ok("meta_magasin : magasin, date, clés du magasin, champs libres", { m <- meta_magasin("courts", cfg, n_lignes = 12L); m$magasin == "courts" && !is.null(m$date) && all(CLES_MAGASINS$courts %in% names(m)) && m$n_lignes == 12L })
ok("message_catalogue_absent : magasin partagé nommé, etape_catalogue puis repartitionner", { m <- message_catalogue_absent("x", "/r/20_catalogue/"); grepl("magasin partagé /r/20_catalogue", m) && grepl("etape_catalogue\\(\\)", m) && grepl("etape_repartitionner_catalogue", m) })
ok("message_courts_absent : scénarios courts DE LA campagne, étape de campagne après la sélection, tirable et refs", { m <- message_courts_absent("/r/production/40_campagnes/C2/habille/courts/"); grepl("campagne absents \\(/r/production/40_campagnes/C2/habille/courts\\)", m) && grepl("etape_tirage_courts\\(\\) — étape DE CAMPAGNE", m) && grepl("etape_selection_longs", m) && grepl("30_courts/ref_pivots_courts", m) && grepl("etape_refs", m) })

cat("\n# réorganisation sur place : planifier_reorganisation (plan pur sur un inventaire ENCOMBRÉ)\n")
t_old <- as.POSIXct("2026-09-01 10:00:00"); t_new <- as.POSIXct("2026-09-18 10:00:00")
inv <- data.frame(chemin = c("partiels/catalogue_partiel_CHRU_17.parquet", "partiels/catalogue_partiel_CH_26.parquet", "partiels/partiels_meta.yaml",
                             "exports/ref_das_aigu.parquet", "exports/pivots_courts.parquet", "exports_diagnostic/pivots_courts.parquet", "exports/distribution_e660.parquet",
                             "exports/catalogue_longs_seuil/part_J.parquet", "exports/catalogue_longs_seuil/_sidecar.yaml", "exports/catalogue_longs_seuil_meta.yaml", "exports/catalogue_longs_seuil.parquet.ancien",
                             "exports_diagnostic/catalogue_longs_seuil.parquet", "exports_diagnostic/catalogue_longs_seuil_meta.yaml",
                             "exports/chunks/courts_chunk_0001.parquet", "exports/chunks/courts_chunks_meta.yaml", "exports/scenarios_courts_v8_20260901.parquet", "exports/scenarios_courts_v8_20260918.parquet",
                             "exports/diagnostic_apports.csv", "exports_diagnostic/diagnostic_apports.csv", "exports/diagnostic_memoire.csv", "exports_diagnostic/diagnostic_memoire.csv", "exports/recouvrement.csv",
                             "exports/registre_tirages/registre_C1.parquet", "exports_diagnostic/registre_tirages/registre_C0.parquet",
                             "exports/selection_longs/adulte/part_J.parquet", "exports/chunks/adulte/longs_chunk_0001.parquet", "exports/chunks/longs_chunk_0001.parquet", "exports/habille/adulte/lot_0001.parquet",
                             "exports/scenarios_longs_tirage_v8_C1/adulte/part_0001.parquet", "exports/scenarios_longs_tirage_v8_20260901.parquet", "exports/rapport_v8_20260901.txt", "exports/echantillon_revue.csv",
                             "exports/top30_das_par_cmd.csv", "exports/meta_tirage.yaml", "exports/selection_longs_effectifs.csv", "exports/chunks/longs_chunks_meta.yaml", "exports/x.parquet.tmp",
                             "notes.txt", "exports/bizarre.parquet"),
                  mtime = t_old, stringsAsFactors = FALSE)
inv$mtime[inv$chemin %in% c("exports/scenarios_courts_v8_20260918.parquet", "exports/pivots_courts.parquet", "exports/diagnostic_apports.csv")] <- t_new
plan <- planifier_reorganisation(inv, migrer_registre = FALSE)
dest <- function(src) plan$destination[plan$source == src]; cat_ <- function(src) plan$categorie[plan$source == src]
ok("plan : tout inventorié, rien de non listé (reconnus + ignorés + inconnus = inventaire)", nrow(plan) == nrow(inv) && all(plan$categorie %in% c("reconnu", "ignore", "inconnu")))
ok("plan : partiels -> 00_partiels/, méta convertie", dest("partiels/catalogue_partiel_CHRU_17.parquet") == "00_partiels/catalogue_partiel_CHRU_17.parquet" && dest("partiels/partiels_meta.yaml") == "00_partiels/_meta.yaml")
ok("plan : refs anciens noms -> ref_* dans 10_references/ ; doublon inter-profils : le plus récent retenu, l'autre ignoré (motif doublon)",
   dest("exports/ref_das_aigu.parquet") == "10_references/ref_das_aigu.parquet" && dest("exports/distribution_e660.parquet") == "10_references/ref_distribution_e660.parquet" &&
     dest("exports/pivots_courts.parquet") == "30_courts/ref_pivots_courts.parquet" && cat_("exports_diagnostic/pivots_courts.parquet") == "ignore" && grepl("doublon", plan$motif[plan$source == "exports_diagnostic/pivots_courts.parquet"]))
ok("plan : catalogue parts + sidecar -> 20_catalogue/catalogue_longs_seuil/ (_meta.yaml), méta -> 20_catalogue/, .ancien ignoré, monofichier diagnostic reconnu",
   dest("exports/catalogue_longs_seuil/part_J.parquet") == "20_catalogue/catalogue_longs_seuil/part_J.parquet" && dest("exports/catalogue_longs_seuil/_sidecar.yaml") == "20_catalogue/catalogue_longs_seuil/_meta.yaml" &&
     dest("exports/catalogue_longs_seuil_meta.yaml") == "20_catalogue/catalogue_longs_seuil_meta.yaml" && cat_("exports/catalogue_longs_seuil.parquet.ancien") == "ignore" &&
     dest("exports_diagnostic/catalogue_longs_seuil.parquet") == "20_catalogue/catalogue_longs_seuil.parquet" && cat_("exports_diagnostic/catalogue_longs_seuil_meta.yaml") == "ignore")
ok("plan : courts -> 30_courts/ (corpus historique dé-daté : le plus récent des deux fichiers datés retenu ; chunks courts de l'ancienne génération ignorés, motif explicite)",
   cat_("exports/chunks/courts_chunk_0001.parquet") == "ignore" && grepl("ancienne génération", plan$motif[plan$source == "exports/chunks/courts_chunk_0001.parquet"]) && cat_("exports/chunks/courts_chunks_meta.yaml") == "ignore" &&
     dest("exports/scenarios_courts_v8_20260918.parquet") == "30_courts/scenarios_courts.parquet" && grepl("HISTORIQUE", plan$motif[plan$source == "exports/scenarios_courts_v8_20260918.parquet"]) && cat_("exports/scenarios_courts_v8_20260901.parquet") == "ignore")
ok("plan : diagnostics -> 90_diagnostics/ (apports : plus récent retenu ; mémoire par profil)",
   dest("exports/diagnostic_apports.csv") == "90_diagnostics/diagnostic_apports.csv" && cat_("exports_diagnostic/diagnostic_apports.csv") == "ignore" && dest("exports/recouvrement.csv") == "90_diagnostics/recouvrement.csv" &&
     dest("exports/diagnostic_memoire.csv") == "90_diagnostics/diagnostic_memoire_production.csv" && dest("exports_diagnostic/diagnostic_memoire.csv") == "90_diagnostics/diagnostic_memoire_diagnostic.csv")
ok("plan : registre ignoré sans migrer_registre (motif explicite), registre diagnostic toujours ignoré", cat_("exports/registre_tirages/registre_C1.parquet") == "ignore" && grepl("migrer_registre = FALSE", plan$motif[plan$source == "exports/registre_tirages/registre_C1.parquet"]) && cat_("exports_diagnostic/registre_tirages/registre_C0.parquet") == "ignore")
plan2 <- planifier_reorganisation(inv, migrer_registre = TRUE)
ok("plan : migrer_registre = TRUE -> production/50_registre/registre_tirages/", plan2$destination[plan2$source == "exports/registre_tirages/registre_C1.parquet"] == "production/50_registre/registre_tirages/registre_C1.parquet")
ok("plan : transitoires et ancienne génération ignorés volontairement (sélection, chunks longs, habillé, corpus, rapports, annexes, .tmp)",
   all(vapply(c("exports/selection_longs/adulte/part_J.parquet", "exports/chunks/adulte/longs_chunk_0001.parquet", "exports/chunks/longs_chunk_0001.parquet", "exports/habille/adulte/lot_0001.parquet",
                "exports/scenarios_longs_tirage_v8_C1/adulte/part_0001.parquet", "exports/scenarios_longs_tirage_v8_20260901.parquet", "exports/rapport_v8_20260901.txt", "exports/echantillon_revue.csv",
                "exports/top30_das_par_cmd.csv", "exports/meta_tirage.yaml", "exports/selection_longs_effectifs.csv", "exports/chunks/longs_chunks_meta.yaml", "exports/x.parquet.tmp"), cat_, character(1)) == "ignore"))
ok("plan : inconnus listés pour arbitrage, jamais de destination", cat_("notes.txt") == "inconnu" && cat_("exports/bizarre.parquet") == "inconnu" && all(is.na(plan$destination[plan$categorie == "inconnu"])) && sum(plan$categorie == "inconnu") == 2)
ok("imprimer_plan_reorganisation : trois tables", { o <- utils::capture.output(imprimer_plan_reorganisation(plan)); any(grepl("1. RECONNUS", o)) && any(grepl("2. IGNORÉS", o)) && any(grepl("3. NON RECONNUS", o)) && any(grepl("notes.txt", o)) })

# ============================================================ campagnes ==
cat("\n# identifiants stables (recette id_v1 figée)\n")
ligne_id <- tibble::tibble(mode_hospit = "HC", sexe = "1", age = "ge_18", cage = "[60-70[", racine = "04M05", ghm2 = "04M053", diabete = "N", hta = "N",
                           diag2 = "J449", nbda = 2L, type_unite = "HC", prep_sc = 0, diagnostic_associes = "I10 N189")
ok("recette figée : valeur attendue EN DUR (détecte tout changement involontaire)", id_profil_de(ligne_id) == "095c6d0dfbcf46f4" && RECETTE_ID == "id_v1" && identical(COLONNES_RECETTE_ID, c(PIVOTS_LONGS, "diagnostic_associes")))
ok("16 caractères hex", nchar(id_profil_de(ligne_id)) == 16 && grepl("^[0-9a-f]{16}$", id_profil_de(ligne_id)))
df_ids <- dplyr::bind_rows(ligne_id, dplyr::mutate(ligne_id, diag2 = "I500"), dplyr::mutate(ligne_id, diagnostic_associes = "I10 N189 E785"), dplyr::mutate(ligne_id, nbda = NA))
ok("déterminisme : ordres de lignes différents -> mêmes id", identical(sort(id_profil_de(df_ids)), sort(id_profil_de(df_ids[c(3, 1, 4, 2), ]))))
ok("sensibilité : pivot ou graine changés -> id différents", length(unique(id_profil_de(df_ids))) == 4)
ok("NA normalisé en \"\" ; types numériques (0 / 0L, 2 / 2L) équivalents", id_profil_de(dplyr::mutate(ligne_id, nbda = NA)) == id_profil_de(dplyr::mutate(ligne_id, nbda = NA_character_)) &&
     id_profil_de(dplyr::mutate(ligne_id, prep_sc = 0L, nbda = 2)) == id_profil_de(ligne_id))
ok("colonne manquante -> stop", grepl("colonnes manquantes", tryCatch(id_profil_de(ligne_id[, -1]), error = function(e) conditionMessage(e))))
ok("id_scenario et hash_das (ordre des DAS indifférent)", id_scenario_de("abc", 7) == "abc-007" && hash_das_de("I10 N189") == hash_das_de("N189 I10") && hash_das_de("I10 N189") != hash_das_de("I10") && nchar(hash_das_de("I10")) == 16)
ok("seed_campagne : stable et distinct par campagne", seed_campagne(1, "C1") == seed_campagne(1, "C1") && seed_campagne(1, "C1") != seed_campagne(1, "C2"))

cat("\n# plafonds de classe DPEC (amendement Q33)\n")
cl5 <- tibble::tibble(diag2 = rep(c("O800", "O801", "O802", "O803", "O804"), each = 2), poids = c(50, 50, 30, 10, 10, 10, 5, 5, 3, 2))
a3 <- allocation_classe_plafonnee(cl5, 3L)
ok("classe 5 DP, plafond 3 -> 5 lignes (1 par DP, le représentant prime), dépassement 2", a3$nb_dp == 5 && a3$total == 5 && a3$depassement == 2 && all(a3$quotas$quota == 1))
a12 <- allocation_classe_plafonnee(cl5, 12L)
ok("plafond 12 -> 5 + 7 au poids (plus forts restes), total exact, O800 le mieux servi", a12$total == 12 && a12$depassement == 0 && a12$quotas$quota[a12$quotas$diag2 == "O800"] == max(a12$quotas$quota) && all(a12$quotas$quota >= 1))
ok("classe vide -> 0", allocation_classe_plafonnee(cl5[0, ], 3L)$total == 0)
cat_cl <- tibble::tibble(diag2 = c("O800", "O800", "O800", "O801", "J449", "J449"), ghm2 = c("14Z13A", "14Z13A", "14Z13B", "14Z13A", "04M053", "04M052"),
                         DPEC = c("Accouchement normal mère", "Accouchement normal mère", "Accouchement pathologique mère", "Accouchement normal mère", "Médecine adultes > 3 nuits", "Médecine adultes > 3 nuits"),
                         type_unite = "HC", poids = c(10, 5, 8, 3, 6, 4), cage = "[30-40[", age = "ge_18", mode_hospit = "HC", diagnostic_associes = c("Z370", "Z371", "Z370 O342", "Z370", "I10", "E785"))
cat_cl$id_profil <- paste0("p", seq_len(nrow(cat_cl)))
qc <- dplyr::mutate(allocation_classe_plafonnee(cat_cl[cat_cl$DPEC == "Accouchement normal mère", ], 5L)$quotas, DPEC = "Accouchement normal mère")
set.seed(3); rc <- selection_campagne_lettre(cat_cl, X = 10L, k = 1L, quotas_classe = qc)
ok("DP multi-DPEC : lignes de la classe plafonnée suivent le quota de classe (1 ligne, variantes = quota), autres lignes du DP à X",
   { st <- rc$stats; st$X_dp[st$dp == "O800" & st$groupe == "Accouchement normal mère"] == qc$quota[qc$diag2 == "O800"] && st$X_dp[st$dp == "O800" & st$groupe == ".reste"] == 10 &&
     st$k_eff[st$dp == "O800" & st$groupe == "Accouchement normal mère"] == 1 && sum(rc$selection$n_var[rc$selection$DPEC == "Accouchement normal mère"]) == 5 })
ok("colonnes campagne présentes, origine vierge sans registre", all(c("origine_profil", "variante_debut", "hash_exclus", "n_var") %in% names(rc$selection)) && all(rc$selection$origine_profil == "vierge") && all(rc$selection$variante_debut == 1L))

cat("\n# registre des tirages (append-only) et sélection sous registre\n")
dreg <- file.path(tempdir(), "registre_t"); unlink(dreg, recursive = TRUE)
reg1 <- tibble::tibble(id_profil = c("p1", "p1", "p2"), variante = c(1L, 2L, 1L), id_scenario = c("p1-001", "p1-002", "p2-001"), hash_das = c("h1", "h2", "h3"),
                       campagne = "C1", population = "adulte", diag2 = c("O800", "O800", "O800"), DPEC = "Accouchement normal mère", date = "2026-09-16")
f1 <- ecrire_registre_campagne(reg1, "C1", dreg)
ok("registre écrit ; réécriture identique -> idempotent", file.exists(f1) && identical(ecrire_registre_campagne(reg1[c(3, 1, 2), ], "C1", dreg), f1))
ok("réécriture divergente -> stop (append-only)", grepl("append-only", tryCatch(ecrire_registre_campagne(dplyr::mutate(reg1, hash_das = "x"), "C1", dreg), error = function(e) conditionMessage(e))))
ecrire_registre_campagne(dplyr::mutate(reg1[1, ], variante = 3L, id_scenario = "p1-003", hash_das = "h4", campagne = "C2"), "C2", dreg)
lr <- lire_registre(dreg)
ok("lire_registre : agrégats (variante_max, nb, hash_das, consommations par diag2 / DPEC / campagne) ; registres SANS colonne branche relus avec branche = long implicite (par_branche, par_campagne nb_longs / nb_courts)",
   lr$nb_campagnes == 2 && lr$nb_scenarios == 4 && lr$par_profil$variante_max[lr$par_profil$id_profil == "p1"] == 3 && setequal(lr$par_profil$hash_das[[which(lr$par_profil$id_profil == "p1")]], c("h1", "h2", "h4")) &&
     lr$par_diag2$nb_scenarios == 4 && lr$par_dpec$nb_profils == 2 && identical(sort(lr$par_campagne$campagne), c("C1", "C2")) &&
     all(lr$lignes$branche == "long") && lr$par_branche$branche == "long" && lr$par_branche$nb_scenarios == 4 && all(lr$par_campagne$nb_courts == 0) && sum(lr$par_campagne$nb_longs) == 4 &&
     { d0 <- file.path(tempdir(), "registre_ancien"); unlink(d0, recursive = TRUE); dir.create(d0); arrow::write_parquet(reg1, file.path(d0, "registre_C0.parquet"))   # fichier ANCIEN, sans colonne branche
       !"branche" %in% names(arrow::read_parquet(file.path(d0, "registre_C0.parquet"))) && all(lire_registre(d0)$lignes$branche == "long") && lire_registre(d0)$par_campagne$nb_longs == 3 })
ok("registre vide -> tables vides", { v <- lire_registre(file.path(tempdir(), "registre_vide")); v$nb_campagnes == 0 && nrow(v$par_profil) == 0 })
set.seed(4)
ch <- choisir_lignes_dp_registre(cat_cl[cat_cl$diag2 == "O800", ], k = 1L, lr$par_profil)
ok("fraîcheur d'abord : ligne vierge choisie tant qu'il en reste (p3 seule vierge)", ch$lignes$origine_profil == "vierge" && ch$lignes$id_profil == "p3" && ch$nb_vierges == 1 && ch$nb_recycles == 0)
d_epuise <- cat_cl[cat_cl$id_profil %in% c("p1", "p2"), ]
ch2 <- choisir_lignes_dp_registre(d_epuise, k = 3L, lr$par_profil)
ok("DP épuisé : recyclage, variantes numérotées après variante_max, hash_das déjà enregistrés exclus",
   all(ch2$lignes$origine_profil == "recycle") && ch2$lignes$variante_debut[ch2$lignes$id_profil == "p1"] == 4L && ch2$lignes$variante_debut[ch2$lignes$id_profil == "p2"] == 2L &&
     setequal(strsplit(ch2$lignes$hash_exclus[ch2$lignes$id_profil == "p1"], " ")[[1]], c("h1", "h2", "h4")) && ch2$nb_recycles == 2)
set.seed(5); s1 <- selection_campagne_lettre(cat_cl, 10L, 1L, NULL, NULL)
set.seed(5); s0 <- selection_quota_dp_fixe_lettre(cat_cl, 10L, 1L, list())
ok("REGISTRE_ACTIF = FALSE (registre NULL, sans classe) == comportement antérieur sans plafond", identical(as.data.frame(s1$selection[, names(s0$selection)]), as.data.frame(s0$selection)))
set.seed(6); s2a <- selection_campagne_lettre(cat_cl, 10L, 1L, qc, lr$par_profil); set.seed(6); s2b <- selection_campagne_lettre(cat_cl, 10L, 1L, qc, lr$par_profil)
ok("déterminisme sous seed avec registre", identical(s2a$selection, s2b$selection) && any(s2a$selection$origine_profil == "recycle"))

cat("\n# tirage avec identifiants : variante_debut, exclusion des hash déjà enregistrés\n")
set.seed(7); t1 <- sample_das_long("HC", "1", "ge_18", "[60-70[", "04M05", "04M053", "N", "N", "J449", 4, "I500", ref_das_aigu = idx, refs = refs_fx, nb_tirage = 3, dedoublonner = TRUE, id_profil = "abcd", variante_debut = 5L)
ok("colonnes id_profil / id_scenario / hash_das, variantes 5..7", all(c("id_profil", "id_scenario", "hash_das") %in% names(t1)) && all(t1$variante >= 5 & t1$variante <= 7) && all(t1$id_scenario == paste0("abcd-", sprintf("%03d", t1$variante))) && all(t1$hash_das == hash_das_de(t1$diagnostic_associes)))
set.seed(7); t2 <- sample_das_long("HC", "1", "ge_18", "[60-70[", "04M05", "04M053", "N", "N", "J449", 4, "I500", ref_das_aigu = idx, refs = refs_fx, nb_tirage = 3, dedoublonner = TRUE, id_profil = "abcd", variante_debut = 5L, hash_exclus = paste(t1$hash_das[1], "zzz"))
ok("hash déjà enregistré (collision volontaire) -> variante éliminée sans re-tirage", nrow(t2) == nrow(t1) - 1 && !t1$hash_das[1] %in% t2$hash_das && all(t2$hash_das %in% t1$hash_das))
set.seed(7); t0 <- sample_das_long("HC", "1", "ge_18", "[60-70[", "04M05", "04M053", "N", "N", "J449", 4, "I500", ref_das_aigu = idx, refs = refs_fx, nb_tirage = 3, dedoublonner = TRUE)
ok("sans id_profil : aucune colonne d'identifiant (schéma antérieur conservé)", !any(c("id_profil", "id_scenario", "hash_das") %in% names(t0)) && identical(t0$diagnostic_associes, t1$diagnostic_associes))
ok("registre_depuis_chunks : id_profil recalculé sur pivots + graine, hash sur DAS tirés, DPEC par profil",
   { ch <- t1; for(cc in PIVOTS_LONGS) if(!cc %in% names(ch)) ch[[cc]] <- "x"
     r <- registre_depuis_chunks(ch, "C9", "adulte", dpec_par_profil = stats::setNames("DPEC test", id_profil_de(dplyr::mutate(ch, diagnostic_associes = graine))[1]))
     nrow(r) == nrow(t1) && all(r$campagne == "C9") && all(r$DPEC == "DPEC test") && all(r$hash_das == t1$hash_das) && identical(names(r), COLONNES_REGISTRE) && all(r$branche == "long") })


# ================================== lot « notebook campagnes » : identifiants courts, section H ==
cat("\n# identifiants des séjours courts (recette id_courts_v1 figée)\n")
ligne_c <- tibble::tibble(mode_hospit = "HC", sexe = "1", cage = "[60-70[", ghm2 = "04M053", diag2 = "J449", duree = 2L)
ok("recette courts figée : valeur attendue EN DUR, préfixe k + 15 hex (k hors alphabet hexadécimal)", id_profil_courts_de(ligne_c) == "ke3839ff42c0f1ca" && RECETTE_ID_COURTS == "id_courts_v1" &&
     identical(COLONNES_RECETTE_ID_COURTS, PIVOTS_COURTS) && grepl("^k[0-9a-f]{15}$", id_profil_courts_de(ligne_c)) && nchar(id_profil_courts_de(ligne_c)) == 16)
df_c4 <- dplyr::bind_rows(ligne_c, dplyr::mutate(ligne_c, duree = 1L), dplyr::mutate(ligne_c, sexe = "2"), dplyr::mutate(ligne_c, diag2 = "I10"))
ok("courts : unicité et déterminisme (ordre des lignes indifférent, duree 2 / 2L équivalents)", length(unique(id_profil_courts_de(df_c4))) == 4 &&
     identical(sort(id_profil_courts_de(df_c4)), sort(id_profil_courts_de(df_c4[4:1, ]))) && id_profil_courts_de(dplyr::mutate(ligne_c, duree = 2)) == id_profil_courts_de(ligne_c))
ok("courts : domaine distinct des longs — tout id court commence par k, aucun id long ne le peut (alphabet hexadécimal strict) ; colonne manquante -> stop",
   all(grepl("^k", id_profil_courts_de(df_c4))) && all(grepl("^[0-9a-f]{16}$", id_profil_de(df_ids))) && !grepl("^k", id_profil_de(ligne_id)) &&
     grepl("colonnes manquantes", tryCatch(id_profil_courts_de(ligne_c[, -1]), error = function(e) conditionMessage(e))) && id_scenario_de(id_profil_courts_de(ligne_c), 2) == "ke3839ff42c0f1ca-002")

cat("\n# section H : fichiers datés, dossier final par campagne, statut au registre, message courts absent\n")
# (resoudre_export_date retirée : règle « nom stable, date dans le méta » — section 22 du journal)
ok("aucune résolution de fichiers datés ni DATE_TAG dans le code", !exists("resoudre_export_date") && !exists("chemin_export_lecture") && !exists("DATE_TAG") && !any(grepl("DATE_TAG|chemin_export", readLines(file.path(racine, "etapes.R")))))
ok("verifier_dossier_final : absent -> creer ; sans méta -> reprise ; même campagne -> reprise ; autre campagne -> stop",
   verifier_dossier_final(NULL, "C1", "/d")$action == "creer" && verifier_dossier_final(list(), "C1", "/d")$action == "reprise" &&
     verifier_dossier_final(list(campagne = "C1", date = "20260919"), "C1", "/d")$action == "reprise" &&
     { v <- verifier_dossier_final(list(campagne = "C1", date = "20260919"), "C2", "/d"); v$action == "stop" && grepl("AUTRE campagne \\(C1, du 20260919\\)", v$message) && grepl("Rien n'est écrasé", v$message) })
reg_fx <- list(lignes = tibble::tibble(campagne = c("C1", "C1", "C2"), date = c("2026-09-01", "2026-09-02", "2026-09-03")))
ok("statut_campagne_registre : inscrite (nb, dernière date) / jamais inscrite / registre vide",
   { s1 <- statut_campagne_registre("C1", reg_fx); s3 <- statut_campagne_registre("C3", reg_fx); s0 <- statut_campagne_registre("C1", NULL)
     s1$inscrite && s1$nb == 2 && grepl("2 scénarios \\(2 longs, 0 courts\\) le 2026-09-02", s1$texte) && grepl("changez d'identifiant", s1$texte) && !s3$inscrite && s3$texte == "jamais inscrite au registre" && !s0$inscrite })


# ============================ lot « correctifs post-contrôle » : lecteurs à repli, lecture robuste, extrapolation, gardes notebooks ==
cat("\n# lecteurs à repli (lire_corpus_final : monofichier ET parts), lecture robuste (lire_si_present, dernier_fichier)\n")
dex <- file.path(tempdir(), "export_final"); unlink(dex, recursive = TRUE); dir.create(dex, recursive = TRUE)
liv <- tibble::tibble(branche = c("court", "long", "long", "long"), population = c(NA, "adulte", "adulte", "pediatrie"), DPEC = c("z", "a", "b", "c"), x = 1:4)
arrow::write_parquet(liv, file.path(dex, "scenarios_C9.parquet"))
dir.create(file.path(dex, "scenarios_C8")); arrow::write_parquet(liv[1:2, ], file.path(dex, "scenarios_C8", "part_0001.parquet")); arrow::write_parquet(liv[3:4, ], file.path(dex, "scenarios_C8", "part_0002.parquet"))
cf <- lire_corpus_final("C9", dir_export = dex); cp <- lire_corpus_final("C8", dir_export = dex)
ok("lire_corpus_final : monofichier et parts lus à l'identique ; branche, population, colonnes ; NULL si absent ; chemin " %+% if(ARROW_MOCK) "rbind (mock)" else "dataset arrow",
   nrow(cf) == 4 && identical(as.data.frame(cf), as.data.frame(cp)) && nrow(lire_corpus_final("C9", branche = "long", dir_export = dex)) == 3 && nrow(lire_corpus_final("C9", branche = "court", dir_export = dex)) == 1 &&
     nrow(lire_corpus_final("C8", populations = "pediatrie", branche = "long", dir_export = dex)) == 1 && identical(names(lire_corpus_final("C9", colonnes = c("population", "DPEC"), dir_export = dex)), c("population", "DPEC")) &&
     is.null(lire_corpus_final("C7", dir_export = dex)) && (if(ARROW_MOCK) !arrow_dataset_disponible() else arrow_dataset_disponible()))
cat("\n# livrable unique : union de schémas, familles de colonnes, échantillon de revue\n")
dc <- tibble::tibble(branche = "court", mode_hospit = "HC", sexe = "1", cage = "[60-70[", ghm2 = "04M053", diag2 = "J449", duree = 2L, variante = 1:3, age = 65L, diagnostic_associes = "I10", id_scenario = paste0("c", 1:3), mode_entree = "8")
dl_ <- tibble::tibble(branche = "long", mode_hospit = "HC", sexe = "2", age = "ge_18", cage = "[70-80[", racine = "04M05", ghm2 = "04M053", diag2 = "J449", nbda = 3L, graine = "I10 E785", diagnostic_associes = "I10 E785 N189", poids = 12, id_scenario = paste0("l", 1:2), population = "adulte", DPEC = "d", TPEC = "Médecine", mode_entree = "8")
mod <- modele_schema(dc, dl_); ordre <- unlist(familles_colonnes(names(mod)), use.names = FALSE)
ok("modele_schema : union des colonnes, branche en tête ; types conservés (age integer chez les courts vs character chez les longs -> character)",
   names(mod)[1] == "branche" && setequal(names(mod), union(names(dc), names(dl_))) && is.character(mod$age) && is.integer(mod$duree) && is.numeric(mod$poids))
hc <- harmoniser(dc, mod[, ordre]); hl <- harmoniser(dl_, mod[, ordre])
ok("harmoniser : mêmes colonnes dans le même ordre, NA typés croisés (poids NA chez les courts, duree NA chez les longs), lignes conservées",
   identical(names(hc), names(hl)) && nrow(hc) == 3 && nrow(hl) == 2 && all(is.na(hc$poids)) && all(is.na(hl$duree)) && all(hl$population == "adulte") && all(is.na(hc$population)) && identical(hc$id_scenario, paste0("c", 1:3)))
fam <- familles_colonnes(names(mod))
ok("familles_colonnes : chaque colonne dans une famille, ordre des familles, 'autres' pour l'inconnu", setequal(unlist(fam), names(mod)) && names(fam)[1] == "identite_livrable" && "typologie" %in% names(fam) && !is.null(familles_colonnes(c("branche", "zzz"))$autres))
u <- dplyr::bind_rows(hc, hl)
ok("echantillonner_livrable : n × part courts, reste longs, déterministe sous seed", { e1 <- echantillonner_livrable(u, 4, 0.5, 7); e2 <- echantillonner_livrable(u, 4, 0.5, 7); sum(e1$branche == "court") == 2 && sum(e1$branche == "long") == 2 && identical(e1, e2) })
dl <- file.path(tempdir(), "lsp"); unlink(dl, recursive = TRUE); dir.create(dl)
writeLines(c("a;b", "1;2"), file.path(dl, "x2.csv")); writeLines(c("a,b", "1,2"), file.path(dl, "x1.csv")); writeLines(c("l1", "l2"), file.path(dl, "rapport_v8_20260918.txt"))
writeLines("l3", file.path(dl, "rapport_v8_20260919.txt")); yaml::write_yaml(list(k = 1), file.path(dl, "m.yaml"))
msg <- utils::capture.output(r0 <- lire_si_present(file.path(dl, "absent.csv"), "etape_x()"))
ok("lire_si_present : absent -> message actionnable (fichier, étape, etat_pipeline), NULL, aucune erreur", is.null(r0) && any(grepl("absent.csv absent — produit par etape_x\\(\\), pas encore exécutée", msg)) && any(grepl("etat_pipeline", msg)))
msg2 <- utils::capture.output(r1 <- lire_si_present(NA_character_, "etape_finalisation()", nom = "rapport_v8_<date>.txt"))
ok("lire_si_present : motif sans fichier (NA) -> message avec le nom donné", is.null(r1) && any(grepl("^rapport_v8_<date>.txt absent", msg2)))
ok("lire_si_present : csv2 détecté, csv, lignes, yaml, chemin", identical(lire_si_present(file.path(dl, "x2.csv"))$b, 2L) && identical(lire_si_present(file.path(dl, "x1.csv"))$b, 2L) &&
     identical(lire_si_present(file.path(dl, "rapport_v8_20260918.txt")), c("l1", "l2")) && lire_si_present(file.path(dl, "m.yaml"))$k == 1 && lire_si_present(file.path(dl, "m.yaml"), mode = "chemin") == file.path(dl, "m.yaml"))
ok("dernier_fichier : le plus récent au motif, NA si aucun ou dossier absent", basename(dernier_fichier(dl, "^rapport_v8_[0-9]{8}\\.txt$")) == "rapport_v8_20260919.txt" && is.na(dernier_fichier(dl, "^zz")) && is.na(dernier_fichier(file.path(dl, "nope"), ".")))
dx <- file.path(tempdir(), "chunks_extrap"); unlink(dx, recursive = TRUE)
lg <- utils::capture.output(r <- pmap_chunks(tibble::tibble(v = 1:25), function(v) tibble::tibble(v = v), chunk_size = 1, dossier = dx, prefixe = "t", seed_base = 1))
ok("pmap_chunks : débit par chunk et extrapolation tous les 10 chunks (25 chunks -> 2 bannières, restant 15 puis 5)",
   sum(grepl("— débit", lg)) == 25 && sum(grepl("restant dans la plage", lg)) == 2 && any(grepl("restant dans la plage : 15 ", lg)) && any(grepl("restant dans la plage : 5 ", lg)) && nrow(r) == 25)
# ---- chantier « notebooks par parcours utilisateur » (section 25) : trois notebooks, un parcours chacun, exécutables de haut en bas
NOTEBOOKS <- c("01_preparation_donnees.Rmd", "02_campagne.Rmd", "03_outils_maintenance.Rmd")
rmd <- lapply(NOTEBOOKS, function(f) readLines(file.path(racine, f), warn = FALSE)); names(rmd) <- NOTEBOOKS
chunks_rmd <- function(l){ deb <- grep("^```\\{r", l); lapply(deb, function(i){ fin <- i + which(grepl("^```\\s*$", l[(i + 1):length(l)]))[1]; ent <- sub("^```\\{r\\s*([^}]*)\\}.*$", "\\1", l[i])
  list(nom = trimws(strsplit(ent, ",")[[1]][1]), options = ent, code = l[(i + 1):(fin - 1)]) }) }
ch_nb <- lapply(rmd, chunks_rmd); noms_nb <- lapply(ch_nb, function(x) vapply(x, `[[`, character(1), "nom"))
code_chunk <- function(nb, nom) ch_nb[[nb]][[match(nom, noms_nb[[nb]])]]$code
ok("notebooks : aucun appel direct à un dataset arrow (open_dataset / write_dataset) — lecteurs à repli seulement", !any(grepl("arrow::open_dataset|arrow::write_dataset|open_dataset\\(", unlist(rmd))))
ok("notebooks : les trois parcours existent, les anciens notebooks sont supprimés, le principe « un notebook = UN parcours » est gravé en tête de chacun, noms de chunks uniques, bloc « À qui, quand, prérequis » en tête",
   all(file.exists(file.path(racine, NOTEBOOKS))) && !any(file.exists(file.path(racine, c("RUN.Rmd", "RUN_aval.Rmd")))) && all(vapply(rmd, function(l) any(grepl("un notebook = UN parcours utilisateur", l)), logical(1))) &&
     all(vapply(noms_nb, function(n) !anyDuplicated(n), logical(1))) && all(vapply(rmd, function(l) any(grepl("^## À qui, quand, prérequis", l)), logical(1))))
ok("01 et 02 : parcours nominal — aucun chunk demo=FALSE, eval=FALSE seulement sur opts et mode_demo, chaque chunk ouvre sur un en-tête d'au moins deux lignes de commentaire (ce qu'il fait, ce qu'on verra, durée)",
   all(vapply(NOTEBOOKS[1:2], function(nb){ x <- ch_nb[[nb]]; opt <- vapply(x, `[[`, character(1), "options"); n <- noms_nb[[nb]]
     !any(grepl("demo\\s*=\\s*FALSE", opt)) && all(n[grepl("eval\\s*=\\s*FALSE", opt)] %in% c("opts", "mode_demo")) &&
       all(vapply(x[n != "opts"], function(c) sum(grepl("^\\s*#", c$code[1:min(2, length(c$code))])) == 2, logical(1))) }, logical(1))))
ok("03 : boîte à outils hors parcours — TOUS les chunks en eval=FALSE, chacun avec QUAND s'en servir / quand pas en tête, table « symptôme -> chunk » avec le cas « fonction inconnue -> version du code »",
   { x <- ch_nb[[3]]; opt <- vapply(x, `[[`, character(1), "options"); all(grepl("eval\\s*=\\s*FALSE", opt[noms_nb[[3]] != "opts"])) &&
     all(vapply(x[noms_nb[[3]] != "opts"], function(c) any(grepl("QUAND", c$code[1:min(6, length(c$code))])), logical(1))) && any(grepl("^## Symptôme", rmd[[3]])) && any(grepl("fonction inconnue", rmd[[3]])) })
ok("02 : ordre nominal des chunks (session, ouvrir_campagne, session_campagne, selection, tirage_longs, tirage_courts, habillage, finalisation, registre, rapport, revue, etat_final) ; chunk registre = etape_registre_campagne gardé par REGISTRE_ACTIF (« registre inactif — rien à inscrire »), après la finalisation",
   { n <- noms_nb[["02_campagne.Rmd"]]; attendu <- c("session", "ouvrir_campagne", "session_campagne", "selection", "tirage_longs", "tirage_courts", "habillage", "finalisation", "registre", "rapport", "revue", "etat_final"); r <- code_chunk("02_campagne.Rmd", "registre")
     all(attendu %in% n) && !is.unsorted(match(attendu, n)) && any(grepl("^if \\(isTRUE\\(REGISTRE_ACTIF\\)\\) etape_registre_campagne\\(\\)", r)) && any(grepl("registre inactif", r)) })
ok("02 : chunk ouvrir_campagne = LA décision — paramètres en clair (identifiant, budget, k, registre, ratio et budget courts, tenues admin = 1L), ecrire_surcharge_campagne, vidage des transitoires derrière JE_CONFIRME_NOUVELLE_CAMPAGNE <- FALSE, branche démo ; aucun `CAMPAGNE <-` en dur dans les notebooks",
   { c2 <- code_chunk("02_campagne.Rmd", "ouvrir_campagne")
     any(grepl("^CAMPAGNE_A_OUVRIR\\s*<-\\s*\"", c2)) && any(grepl("^NB_CRH_CIBLE_CAMP\\s*<-\\s*[0-9]+L", c2)) && any(grepl("^NB_LIGNES_PAR_DP_CAMP\\s*<-", c2)) && any(grepl("^REGISTRE_ACTIF_CAMP\\s*<-", c2)) &&
       any(grepl("^RATIO_COURTS_CAMP\\s*<-", c2)) && any(grepl("^NB_CRH_CIBLE_COURTS_CAMP\\s*<-", c2)) && any(grepl("^NB_VARIANTES_ADMIN_LONGS_CAMP\\s*<-\\s*1L", c2)) && any(grepl("^NB_VARIANTES_ADMIN_COURTS_CAMP\\s*<-\\s*1L", c2)) &&
       any(grepl("ecrire_surcharge_campagne\\(", c2)) && any(grepl("^JE_CONFIRME_NOUVELLE_CAMPAGNE\\s*<-\\s*FALSE", c2)) && any(grepl("SCENARIOS_PMSI_DEMO", c2)) && !any(grepl("^CAMPAGNE\\s*<-", unlist(rmd))) })
ok("03 : palier_surcharge passe par ecrire_surcharge_palier (jamais writeLines) ; adoption = appel ACTIF d'etape_adopter_campagne avec arguments en tête (plus rien à décommenter) ; oublier_campagne = etape_oublier_campagne derrière JE_CONFIRME_OUBLI <- FALSE ; rétro-inscriptions longs et courts actives",
   { p <- code_chunk("03_outils_maintenance.Rmd", "palier_surcharge"); a <- code_chunk("03_outils_maintenance.Rmd", "adoption"); o <- code_chunk("03_outils_maintenance.Rmd", "oublier_campagne")
     rl <- code_chunk("03_outils_maintenance.Rmd", "retro_inscription_longs"); rc <- code_chunk("03_outils_maintenance.Rmd", "retro_inscription_courts")
     any(grepl("ecrire_surcharge_palier\\(", p)) && !any(grepl("writeLines", p)) && any(grepl("^etape_adopter_campagne\\(", a)) && any(grepl("^CAMPAGNE_A_ADOPTER\\s*<-", a)) && any(grepl("^SOURCE_LONGS\\s*<-", a)) &&
       any(grepl("^etape_oublier_campagne\\(", o)) && any(grepl("^JE_CONFIRME_OUBLI\\s*<-\\s*FALSE", o)) && any(grepl("^etape_retro_inscrire\\(", rl)) && any(grepl("^etape_retro_inscrire_courts\\(", rc)) })
ok("01 : partiels puis références AVANT le catalogue (dépendance ref_distribution_e660), aucun tirage des courts, chunk tirable_courts de vérification, encadré FORCER_* ; le chunk session de chaque notebook affiche l'empreinte de version",
   { n1 <- noms_nb[["01_preparation_donnees.Rmd"]]; match("partiels", n1) < match("references", n1) && match("references", n1) < match("catalogue", n1) && !any(grepl("^etape_tirage_courts\\(", rmd[[1]])) && "tirable_courts" %in% n1 &&
     any(grepl("FORCER_CATALOGUE <- TRUE", rmd[[1]])) && all(vapply(NOTEBOOKS, function(nb) any(grepl("empreinte_version\\(", code_chunk(nb, "session"))), logical(1))) })
ok("balayage : plus aucune référence aux anciens notebooks (RUN.Rmd, RUN_aval.Rmd) dans le code, les notebooks, la démo, la CI et la documentation courante (hors journal, instantanés et ligne « historique » du README)",
   { fs <- c(list.files(racine, pattern = "\\.(R|Rmd|md|yml)$", full.names = TRUE), list.files(file.path(racine, "demo"), pattern = "\\.(R|md)$", full.names = TRUE), file.path(racine, ".github", "workflows", "tests.yml"))
     fs <- fs[basename(fs) != "MODIFICATIONS_V8.md"]
     !any(vapply(fs, function(f){ l <- readLines(f, warn = FALSE); any(grepl("RUN\\.Rmd|RUN_aval\\.Rmd", l[!grepl("[Hh]istorique", l)])) }, logical(1))) })
cat("\n# empreinte de version du code (chunk session des notebooks)\n")
dv <- file.path(tempdir(), "version_code"); unlink(dv, recursive = TRUE); dir.create(dv)
writeLines(c("a <- 1", "b <- 2"), file.path(dv, "config.R")); writeLines("f <- function() 1", file.path(dv, "helpers.R"))
env_v <- new.env(); assign("etape_a", function() 1, envir = env_v); assign("etape_b", function() 2, envir = env_v); assign("etape_pas_fonction", 3, envir = env_v); assign("autre", function() 4, envir = env_v)
e1 <- empreinte_version(dv, c("config.R", "helpers.R", "absent.R"), env_v); e1b <- empreinte_version(dv, c("config.R", "helpers.R", "absent.R"), env_v)
writeLines(c("a <- 1", "b <- 3"), file.path(dv, "config.R")); e2 <- empreinte_version(dv, c("config.R", "helpers.R", "absent.R"), env_v)
ok("empreinte_version : hash court 8 hex déterministe, change avec le contenu d'un fichier, 2 fonctions etape_* comptées (objet non-fonction et autres noms ignorés), fichiers absents listés, texte prêt à afficher",
   grepl("^[0-9a-f]{8}$", e1$hash) && identical(e1$hash, e1b$hash) && !identical(e1$hash, e2$hash) && e1$nb_etapes == 2L && identical(e1$etapes, c("etape_a", "etape_b")) && identical(e1$manquants, "absent.R") &&
     grepl("ABSENTS : absent.R", e1$texte) && grepl("2 fonctions etape_\\* chargées", e1$texte) && grepl("^code : empreinte [0-9a-f]{8} \\(2 fichiers", e1$texte))
ev <- empreinte_version(racine)
ok("empreinte_version sur le dépôt : les 8 fichiers de code présents, hash 8 hex", length(ev$manquants) == 0 && length(ev$fichiers) == 8 && grepl("^[0-9a-f]{8}$", ev$hash))


# ============================ lot « trois niveaux de paramètres » : surcharges campagne / palier, sources, frontière de config.R ==
cat("\n# trois niveaux de paramètres : contenu de campagne.R, exclusivité palier / campagne, sources des paramètres, frontière de config.R\n")
lc <- contenu_surcharge_campagne("C2", 500000, 1L, TRUE)
ok("contenu_surcharge_campagne : marqueur, CAMPAGNE, entiers avec L, REGISTRE_ACTIF ; plafonds optionnels ; identifiant et entiers validés",
   any(lc == MARQUEUR_CAMPAGNE) && 'CAMPAGNE <- "C2"' %in% lc && "NB_CRH_CIBLE <- 500000L" %in% lc && "NB_LIGNES_PAR_DP <- 1L" %in% lc && "REGISTRE_ACTIF <- TRUE" %in% lc &&
     any(grepl("^PLAFONDS_DPEC <- list", contenu_surcharge_campagne("C3", 10L, 1L, FALSE, list(a = 2L)))) && !any(grepl("PLAFONDS", lc)) &&
     grepl("identifiant court", tryCatch(contenu_surcharge_campagne("C 2", 10L), error = function(e) conditionMessage(e))) && grepl("entier", tryCatch(contenu_surcharge_campagne("C2", 1.5), error = function(e) conditionMessage(e))) &&
     { f <- file.path(tempdir(), "campagne_test.R"); writeLines(lc, f); e <- new.env(); sys.source(f, e); e$CAMPAGNE == "C2" && is.integer(e$NB_CRH_CIBLE) && e$NB_CRH_CIBLE == 500000L && isTRUE(e$SURCHARGE_CAMPAGNE_ACTIVE) })
lp <- contenu_surcharge_palier(100000L)
ok("contenu_surcharge_palier : budget, marqueur PALIER_ACTIF, REGISTRE_ACTIF <- FALSE imposé", "NB_CRH_CIBLE <- 100000L" %in% lp && any(lp == MARQUEUR_PALIER) && any(grepl("^REGISTRE_ACTIF <- FALSE", lp)))
ok("type_surcharge : palier / campagne / autre (démo) / aucune", type_surcharge(lp) == "palier" && type_surcharge(lc) == "campagne" && type_surcharge(c("PATH_RESULTS <- '/x/'", "CAMPAGNE <- 'DEMO'")) == "autre" && type_surcharge(NULL) == "aucune" && type_surcharge(character(0)) == "aucune" && type_surcharge("# PALIER_ACTIF <- TRUE (commentaire)") == "autre")
ok("exclusivité : campagne refusée sous palier actif (message : retirer le palier, chunk vider_palier) ; palier refusé sous campagne active ; même type, démo ou aucune -> ok",
   { v1 <- verifier_exclusivite_surcharges("campagne", "/p/palier.R", lp); v2 <- verifier_exclusivite_surcharges("palier", "/p/campagne.R", lc)
     !v1$ok && grepl("PALIER \\(/p/palier.R\\)", v1$message) && grepl("vider_palier", v1$message) && !v2$ok && grepl("CAMPAGNE \\(/p/campagne.R\\)", v2$message) && grepl("Sys.setenv", v2$message) &&
       verifier_exclusivite_surcharges("campagne", "/p/campagne.R", lc)$ok && verifier_exclusivite_surcharges("palier", "/d/surcharge_demo.R", c("PATH_RESULTS <- '/x/'"))$ok && verifier_exclusivite_surcharges("campagne", "", NULL)$ok })
ok("sources_parametres : défaut config / surcharge campagne (campagne.R) / surcharge palier (palier.R), paramètre non défini par la surcharge = défaut",
   { s0 <- sources_parametres(PARAMETRES_CAMPAGNE, NULL, ""); s1 <- sources_parametres(PARAMETRES_CAMPAGNE, lc, "/p/campagne.R"); s2 <- sources_parametres(PARAMETRES_CAMPAGNE, lp, "/p/palier.R")
     all(s0 == "défaut config") && s1[["CAMPAGNE"]] == "surcharge campagne (campagne.R)" && s1[["NB_CRH_CIBLE"]] == "surcharge campagne (campagne.R)" && s1[["PLAFONDS_DPEC"]] == "défaut config" &&
       s2[["NB_CRH_CIBLE"]] == "surcharge palier (palier.R)" && s2[["REGISTRE_ACTIF"]] == "surcharge palier (palier.R)" && s2[["CAMPAGNE"]] == "défaut config" })
cfg_txt <- sub("#.*$", "", readLines(file.path(racine, "config.R"), warn = FALSE))
ok("frontière de config.R : aucun chemin personnel (~/, /home/, /Users/, commun/), aucun pschema ni identifiant en dur — doctrine et défauts seulement",
   !any(grepl("~/|/home/|/Users/|commun/|rflicoteaux|pschema", cfg_txt)) && any(grepl("^CAMPAGNE\\s*<-", cfg_txt)) && any(grepl("DÉFAUT", readLines(file.path(racine, "config.R"), warn = FALSE))))


# ============================ chantier « courts en campagnes + habillage robuste » (helpers K, registre deux branches, plan des besoins) ==
cat("\n# courts en campagnes : budget, répartition au poids, pivots sous registre, tirage courts à variantes nouvelles\n")
ok("budget_courts : absolu prime ; sinon ratio × volume longs attendu (arrondi) ; ni l'un ni l'autre -> stop actionnable",
   { b1 <- budget_courts(500L, 1, 1000); b2 <- budget_courts(NULL, 0.5, 1001); b3 <- budget_courts(NULL, 1, 2200)
     b1$budget == 500 && b1$source == "absolu" && b2$budget == 500 && b2$source == "ratio" && grepl("RATIO_COURTS 0.5", b2$detail) && b3$budget == 2200 &&
       grepl("etape_selection_longs", tryCatch(budget_courts(NULL, 1, NULL), error = function(e) conditionMessage(e))) })
ok("repartir_budget_pivots : somme == budget, au poids (plus forts restes), pivots légers à 0, budget nul -> zéros",
   { r <- repartir_budget_pivots(100L, c(50, 30, 15, 4, 1)); r2 <- repartir_budget_pivots(3L, c(1, 1, 1, 1, 100))
     sum(r) == 100 && r[1] == 50 && r[2] == 30 && r[5] <= 1 && sum(r2) == 3 && r2[5] == 3 && all(repartir_budget_pivots(0L, c(1, 2)) == 0L) && is.integer(r) })
piv <- tibble::tibble(mode_hospit = "HC", sexe = c("1", "2", "1"), cage = "[60-70[", ghm2 = "04M053", diag2 = c("J449", "J449", "I10"), duree = c(2L, 1L, 0L), nb = c(40, 30, 10))
reg_courts <- tibble::tibble(id_profil = id_profil_courts_de(piv[1, ]), variante_max = 4L, nb_scenarios = 4L, hash_das = list(c("hA", "hB")))
ps <- pivots_sous_registre(piv, reg_courts)
ok("pivots_sous_registre : id_profil k… par pivot ; pivot connu = recyclé (variante_debut = variante_max + 1, hash_exclus), sinon vierge ; sans registre tout vierge",
   all(grepl("^k[0-9a-f]{15}$", ps$id_profil)) && ps$origine_profil[1] == "recycle" && ps$variante_debut[1] == 5L && ps$hash_exclus[1] == "hA hB" && all(ps$origine_profil[2:3] == "vierge") && all(ps$variante_debut[2:3] == 1L) &&
     all(pivots_sous_registre(piv, NULL)$origine_profil == "vierge") && all(pivots_sous_registre(piv, reg_courts[0, ])$variante_debut == 1L))
set.seed(11); tc1 <- sample_das_court("HC", "1", "[60-70[", "04M05", "J449", 1, nb = 40, ref_chro = ref_chro_fx, ref_nb_chro = ref_nb_fx, refs = refs_fx, nb_tirages = 4, seuil_ref = 1, dedoublonner = TRUE, id_profil = "kabc", variante_debut = 5L)
ok("sample_das_court sous registre : variantes numérotées à partir de variante_debut, id_profil / id_scenario / hash_das, nb_variantes_demandees, dédoublonnage souple sans re-tirage",
   !is.null(tc1) && all(c("id_profil", "id_scenario", "hash_das", "nb_variantes_demandees") %in% names(tc1)) && all(tc1$variante >= 5 & tc1$variante <= 8) && all(tc1$id_scenario == paste0("kabc-", sprintf("%03d", tc1$variante))) &&
     all(tc1$hash_das == hash_das_de(tc1$diagnostic_associes)) && !anyDuplicated(tc1$hash_das) && all(tc1$nb_variantes_demandees == 4L) && nrow(tc1) <= 4)
set.seed(11); tc2 <- sample_das_court("HC", "1", "[60-70[", "04M05", "J449", 1, nb = 40, ref_chro = ref_chro_fx, ref_nb_chro = ref_nb_fx, refs = refs_fx, nb_tirages = 4, seuil_ref = 1, dedoublonner = TRUE, id_profil = "kabc", variante_debut = 5L, hash_exclus = paste(tc1$hash_das[1], "zzz"))
ok("sample_das_court : hash déjà enregistré pour ce pivot (collision volontaire) -> variante éliminée SANS re-tirage ; déterminisme sous seed",
   nrow(tc2) == nrow(tc1) - 1 && !tc1$hash_das[1] %in% tc2$hash_das && all(tc2$hash_das %in% tc1$hash_das) && identical(tc2$diagnostic_associes, tc1$diagnostic_associes[-1]))
set.seed(11); tc0 <- sample_das_court("HC", "1", "[60-70[", "04M05", "J449", 1, nb = 40, ref_chro = ref_chro_fx, ref_nb_chro = ref_nb_fx, refs = refs_fx, nb_tirages = 4, seuil_ref = 1)
ok("sample_das_court sans registre : schéma antérieur conservé (variantes 1..n, aucune colonne d'identifiant), mêmes DAS que sous registre (doctrine de tirage inchangée)",
   !any(c("id_profil", "id_scenario", "hash_das", "nb_variantes_demandees") %in% names(tc0)) && identical(sort(tc0$variante), 1:4) && identical(sort(unique(tc0$diagnostic_associes)), sort(unique(tc1$diagnostic_associes))))

cat("\n# registre deux branches : colonne branche, extension append-only, statut par branche, registre depuis les courts\n")
dreg2 <- file.path(tempdir(), "registre_2b"); unlink(dreg2, recursive = TRUE)
regL <- tibble::tibble(id_profil = c("p1", "p2"), variante = 1L, id_scenario = c("p1-001", "p2-001"), hash_das = c("h1", "h2"), campagne = "C1", population = "adulte", diag2 = "J449", DPEC = "d", date = "2026-09-20")
regC <- tibble::tibble(id_profil = c("kaaa", "kaaa"), variante = 1:2, id_scenario = c("kaaa-001", "kaaa-002"), hash_das = c("c1", "c2"), campagne = "C1", population = "adulte", diag2 = "J449", DPEC = "dc", date = "2026-09-21", branche = "court")
fL <- ecrire_registre_campagne(regL, "C1", dreg2)
ok("registre : lignes sans branche écrites avec branche = long ; réécriture identique idempotente", identical(COLONNES_REGISTRE[10], "branche") && all(arrow::read_parquet(fL)$branche == "long") && identical(ecrire_registre_campagne(regL, "C1", dreg2), fL))
o_ext <- utils::capture.output(fE <- ecrire_registre_campagne(dplyr::bind_rows(regL, regC), "C1", dreg2))
lE <- lire_registre(dreg2)
ok("registre : EXTENSION append-only (lignes existantes intactes + branche absente ajoutée) acceptée ; agrégats par branche et par campagne",
   any(grepl("étendu \\(append-only\\) — branche court ajoutée : 2", o_ext)) && lE$nb_scenarios == 4 && all(lE$lignes$date[lE$lignes$branche == "long"] == "2026-09-20") && lE$par_branche$nb_scenarios[lE$par_branche$branche == "court"] == 2 &&
     lE$par_campagne$nb_longs == 2 && lE$par_campagne$nb_courts == 2 && identical(ecrire_registre_campagne(dplyr::bind_rows(regL, regC), "C1", dreg2), fL))
ok("registre : extension acceptée depuis un df ne portant QUE la branche nouvelle (rétro-inscription des courts seuls) ; refusée si une ligne d'une branche présente manque ou diffère, ou si les ajouts sont d'une branche déjà présente (append-only strict)",
   identical(ecrire_registre_campagne(regC, "C1", dreg2), fL) && lire_registre(dreg2)$nb_scenarios == 4 &&
     grepl("append-only", tryCatch(ecrire_registre_campagne(dplyr::bind_rows(regL[1, ], regC), "C1", dreg2), error = function(e) conditionMessage(e))) &&
     grepl("append-only", tryCatch(ecrire_registre_campagne(dplyr::bind_rows(dplyr::mutate(regL, hash_das = "x"), regC), "C1", dreg2), error = function(e) conditionMessage(e))) &&
     grepl("append-only", tryCatch(ecrire_registre_campagne(dplyr::bind_rows(regL, regC, dplyr::mutate(regL[1, ], variante = 2L, id_scenario = "p1-002", hash_das = "h9")), "C1", dreg2), error = function(e) conditionMessage(e))) &&
     lire_registre(dreg2)$nb_scenarios == 4)
ok("statut_campagne_registre : deux branches (nb longs / courts dans le texte) ; par branche ; jamais inscrite (branche)",
   { s <- statut_campagne_registre("C1", lE); sc <- statut_campagne_registre("C1", lE, "court"); sl <- statut_campagne_registre("C1", lE, "long"); s2 <- statut_campagne_registre("C2", lE, "court")
     s$inscrite && s$nb == 4 && s$nb_longs == 2 && s$nb_courts == 2 && grepl("4 scénarios \\(2 longs, 2 courts\\)", s$texte) && grepl("changez d'identifiant", s$texte) &&
       sc$inscrite && sc$nb == 2 && sc$nb_courts == 2 && sl$nb_longs == 2 && sl$nb_courts == 0 && !s2$inscrite && grepl("jamais inscrite au registre \\(branche court\\)", s2$texte) })
corpus_c <- tibble::tibble(mode_hospit = "HC", sexe = "1", cage = c("[60-70[", "[60-70[", "[5-10["), ghm2 = "04M053", diag2 = "J449", duree = c(2L, 2L, 1L), variante = c(1L, 1L, 1L), age = c(65L, 65L, 7L),
                           diagnostic_associes = c("I10 E785", "I10 E785", ""), mode_entree = c("8", "URGENCES", "8"))
rc <- registre_depuis_courts(corpus_c, "C1")
ok("registre_depuis_courts : id_profil k… recalculé, hash sur les DAS, UN scénario par id_scenario (variantes d'habillage repliées), population par cage, branche court, DPEC NA sans typologie",
   nrow(rc) == 2 && all(grepl("^k", rc$id_profil)) && identical(names(rc), COLONNES_REGISTRE) && all(rc$branche == "court") && setequal(rc$population, c("adulte", "pediatrie")) && all(rc$hash_das == hash_das_de(c("I10 E785", ""))) && all(is.na(rc$DPEC)))
typo_t <- charger_typologie(file.path(racine, "referentiels", "typologie_sejours.yaml"))
ok("registre_depuis_courts avec typologie : DPEC par la vraie durée et l'âge tiré", { r <- registre_depuis_courts(corpus_c, "C1", typo_t); all(!is.na(r$DPEC)) && all(r$DPEC == "Médecine adultes < 3 nuits") })

cat("\n# habillage admin robuste : nbda hors des clés, repli hiérarchique, jamais de NA silencieux\n")
ok("clés d'habillage : nbda absent des clés (doctrine config CLES_ADMIN_LONGS), niveau 0 == CLES_ADMIN_LONGS, clé du magasin références",
   !"nbda" %in% CLES_ADMIN_LONGS && identical(NIVEAUX_REPLI_ADMIN[[1]], CLES_ADMIN_LONGS) && "CLES_ADMIN_LONGS" %in% CLES_MAGASINS$references && "ANS_COURTS" %in% CLES_MAGASINS$references && !"nbda" %in% unlist(NIVEAUX_REPLI_ADMIN))
v_adm <- tibble::tibble(mode_hospit = "HC", mode_entree = c("8", "URGENCES", "8", "8", "URGENCES"), mode_sortie = "8", sexe = c("1", "1", "2", "1", "1"), age = c("ge_18", "ge_18", "ge_18", "ge_18", "ge_18"),
                        cage = c("[60-70[", "[60-70[", "[60-70[", "[70-80[", "[70-80["), ghm2 = c("04M053", "04M053", "04M053", "04M053", "05M093"), diag2 = c("J449", "J449", "J449", "I500", "I500"), mdp = "6", duree = c(4, 7, 5, 9, 3), n = c(90, 10, 5, 3, 2))
d_l <- tibble::tibble(mode_hospit = "HC", sexe = c("1", "2", "1", "1"), age = "ge_18", cage = c("[60-70[", "[60-70[", "[70-80[", "[70-80["), racine = c("04M05", "04M05", "04M05", "05M09"), ghm2 = c("04M053", "04M053", "04M053", "05M093"),
                      diag2 = c("J449", "J449", "J449", "K802"), nbda = c(3L, 8L, 2L, 4L), variante = 1L, diagnostic_associes = "I10")
set.seed(3); h <- habiller_admin(d_l, v_adm, NIVEAUX_REPLI_ADMIN, c(COLS_ADMIN, "duree"), NA, 2L)
ok("habiller_admin : niveau 0 (6 clés, sans nbda) -> TOUTES les variantes admin (nb_variantes = NA) ; sans candidat fin -> repli 1 (cage pour l'âge) puis repli 2 (mode_hospit × cage × racine) ; colonne repli_admin ; zéro NA",
   sum(h$repli_admin == 0 & h$sexe == "1" & h$cage == "[60-70[") == 2 && all(h$repli_admin[h$sexe == "2"] == 0) && nrow(h[h$sexe == "2", ]) == 1 &&
     all(h$repli_admin[h$cage == "[70-80[" & h$diag2 == "J449"] == 2) && all(h$repli_admin[h$diag2 == "K802"] == 2) && all(h$duree[h$diag2 == "K802"] == 3) &&
     !any(is.na(h$mode_entree)) && !any(is.na(h$duree)) && all(c("nbda", "variante", "diagnostic_associes") %in% names(h)) && controle_habillage(h)$na_habillage == 0 &&
     identical(as.character(controle_habillage(h)$repli$niveau), c("0", "2")))
v_adm2 <- dplyr::bind_rows(v_adm, tibble::tibble(mode_hospit = "HC", mode_entree = "8", mode_sortie = "9", sexe = "1", age = "lt_18", cage = "[70-80[", ghm2 = "04M053", diag2 = "J449", mdp = "6", duree = 12, n = 1))
set.seed(3); h2 <- habiller_admin(d_l[3, ], v_adm2, NIVEAUX_REPLI_ADMIN, c(COLS_ADMIN, "duree"), NA, 2L)
ok("habiller_admin : premier niveau non vide — âge exact absent mais cage présente -> repli 1 (pas 2), nb_repli variantes au plus", nrow(h2) == 1 && h2$repli_admin == 1 && h2$duree == 12)
set.seed(4); h3 <- habiller_admin(d_l[1, ], v_adm, NIVEAUX_REPLI_ADMIN, c(COLS_ADMIN, "duree"), 1L, 2L)
ok("habiller_admin : nb_variantes = 1 au niveau fin -> une ligne tirée parmi les candidats ; déterminisme sous seed", nrow(h3) == 1 && h3$repli_admin == 0 && { set.seed(4); identical(habiller_admin(d_l[1, ], v_adm, NIVEAUX_REPLI_ADMIN, c(COLS_ADMIN, "duree"), 1L, 2L), h3) })
ok("habiller_admin : tous niveaux vides -> stop NOMINATIF (profil cité), jamais de NA silencieux",
   { e <- tryCatch(habiller_admin(dplyr::mutate(d_l[1, ], mode_hospit = "HP"), v_adm, NIVEAUX_REPLI_ADMIN, c(COLS_ADMIN, "duree")), error = function(e) conditionMessage(e)); grepl("AUCUN niveau de repli", e) && grepl("HP/\\[60-70\\[/04M05/J449", e) && grepl("Jamais de NA silencieux", e) })
ok("habiller_admin : courts (une strate = les 6 pivots, colonnes admin seules) ; d vide -> schéma avec repli_admin", { hc <- habiller_admin(tibble::tibble(mode_hospit = "HC", sexe = "1", cage = "[60-70[", ghm2 = "04M053", diag2 = "J449", duree = 4L, variante = 1L), v_adm, list(PIVOTS_COURTS), COLS_ADMIN, 2L, 2L, "courts")
   nrow(hc) == 1 && hc$repli_admin == 0 && hc$duree == 4L && "repli_admin" %in% names(habiller_admin(d_l[0, ], v_adm)) })
ok("controle_habillage : NA comptés par ligne (au moins un NA sur les colonnes apportées) ; durées hors du périmètre de la branche comptées (Q72)",
   { x <- h; x$duree[1] <- NA; x$mode_entree[2] <- NA; x$mode_entree[1] <- NA; y <- h; y$duree[1:2] <- 1
     controle_habillage(x)$na_habillage == 2 && controle_habillage(x)$duree_hors_perimetre == 0 && controle_habillage(y, duree_perimetre = DUREE_LONGS)$duree_hors_perimetre == 2 && controle_habillage(y)$duree_hors_perimetre == 0 && controle_habillage(h, duree_perimetre = DUREE_LONGS)$duree_hors_perimetre == 0 })
cat("\n# micro-lot v_admin : pondération par les effectifs (Q70), photographie sans n refusée\n")
ok("habiller_admin : photographie sans colonne n -> stop (magasin à régénérer, FORCER_REFS)", grepl("FORCER_REFS", tryCatch(habiller_admin(d_l[1, ], v_adm[, setdiff(names(v_adm), "n")], NIVEAUX_REPLI_ADMIN), error = function(e) conditionMessage(e))))
set.seed(21); tir_fin <- purrr::map(1:400, ~ habiller_admin(d_l[1, ], v_adm, NIVEAUX_REPLI_ADMIN, c(COLS_ADMIN, "duree"), 1L, 2L)$mode_entree) |> unlist()
ok("tirage pondéré au niveau fin : effectifs 90 / 10 -> proportions attendues sous seed (entre 82 % et 96 % pour la combinaison majoritaire), déterminisme",
   { p <- mean(tir_fin == "8"); p > 0.82 && p < 0.96 && { set.seed(21); identical(purrr::map(1:400, ~ habiller_admin(d_l[1, ], v_adm, NIVEAUX_REPLI_ADMIN, c(COLS_ADMIN, "duree"), 1L, 2L)$mode_entree) |> unlist(), tir_fin) } })
# niveau de repli 2 (mode_hospit × cage × racine) : strates fusionnées -> n sommés ; candidats (mode_entree 8 : durées 9 et 4/5 ; URGENCES : 7 et 3)
v_rep <- dplyr::bind_rows(v_adm, tibble::tibble(mode_hospit = "HC", mode_entree = "URGENCES", mode_sortie = "8", sexe = "2", age = "ge_18", cage = "[60-70[", ghm2 = "04M053", diag2 = "I500", mdp = "6", duree = 7, n = 10))
d_rep <- dplyr::mutate(d_l[1, ], diag2 = "K802", sexe = "1")   # aucun candidat aux niveaux 0 et 1 -> niveau 2 : mode_hospit HC × cage [60-70[ × racine 04M05
set.seed(22); tir_rep <- purrr::map(1:400, ~ habiller_admin(d_rep, v_rep, NIVEAUX_REPLI_ADMIN, c(COLS_ADMIN, "duree"), NA, 1L)) |> purrr::list_rbind()
ok("tirage pondéré à un niveau de repli : n sommés sur les strates fusionnées (URGENCES/7 : 10 + 10 = 20 vs 8/4 : 90) -> proportions attendues ; repli_admin = 2",
   all(tir_rep$repli_admin == 2) && { p8 <- mean(tir_rep$mode_entree == "8" & tir_rep$duree == 4); pu <- mean(tir_rep$mode_entree == "URGENCES" & tir_rep$duree == 7); p8 > 0.7 && p8 < 0.93 && pu > 0.08 && pu < 0.28 })
ok("niveau fin avec nb_variantes = NA : toutes les combinaisons distinctes conservées (comportement v7.2, non pondéré), colonne n absente de la sortie", nrow(h[h$sexe == "1" & h$cage == "[60-70[", ]) == 2 && !"n" %in% names(h) && !".n_admin" %in% names(h))
cat("\n# micro-lot Q74 + poids : défaut 1 tenue, N tenues pondérées sans remise, suffixe -aN, nb_repli aligné, paramètre de campagne\n")
d_id <- dplyr::mutate(d_l, id_scenario = paste0("p", 1:4, "-001"))
set.seed(31); h1 <- habiller_admin(d_id, v_adm, NIVEAUX_REPLI_ADMIN, c(COLS_ADMIN, "duree"), 1L, suffixer_id = TRUE)
ok("Q74 : défaut config NB_VARIANTES_ADMIN_LONGS = 1L ; N = 1 -> une ligne par scénario, id_scenario SANS suffixe, nb_repli aligné (repli 2 : une seule tenue)",
   identical(NB_VARIANTES_ADMIN_LONGS, 1L) && !exists("NB_VARIANTES_ADMIN_REPLI") && nrow(h1) == 4 && identical(h1$id_scenario, d_id$id_scenario) && all(table(h1$repli_admin[h1$diag2 == "K802"]) == 1))
set.seed(32); h3s <- habiller_admin(d_id, v_adm, NIVEAUX_REPLI_ADMIN, c(COLS_ADMIN, "duree"), 3L, suffixer_id = TRUE)
ok("N = 3 : jusqu'à 3 tenues par scénario SANS remise (toutes si moins : sexe 2 n'a qu'une combinaison), id_scenario suffixé -a2 / -a3 à partir de la 2e tenue, unicité des id_scenario, base intacte",
   { par <- table(id_scenario_base(h3s$id_scenario)); all(par <= 3) && par[["p1-001"]] == 2 && par[["p2-001"]] == 1 && !anyDuplicated(h3s$id_scenario) && all(grepl("-a[23]$", h3s$id_scenario[duplicated(id_scenario_base(h3s$id_scenario))])) &&
       identical(unique(id_scenario_base(h3s$id_scenario)), d_id$id_scenario) && !anyDuplicated(h3s[, c("id_scenario")]) && !anyDuplicated(h3s[h3s$diag2 == "J449" & h3s$sexe == "1" & h3s$cage == "[60-70[", c("mode_entree", "duree")]) })
ok("suffixer_id = FALSE : N = 2 tenues partagent l'id_scenario (mécanique v7.1.2, utilisée seulement pour la lecture des corpus historiques)", { set.seed(33); hh <- habiller_admin(d_id[1, ], v_adm, NIVEAUX_REPLI_ADMIN, c(COLS_ADMIN, "duree"), 2L); nrow(hh) == 2 && all(hh$id_scenario == "p1-001") })
ok("Q76 : défaut NB_VARIANTES_ADMIN_COURTS = 1L ; courts N = 2 avec suffixer_id -> -a2 sur la 2e tenue, unicité ; contenu_surcharge_campagne écrit NB_VARIANTES_ADMIN_COURTS seulement s'il est posé ; dans PARAMETRES_CAMPAGNE",
   identical(NB_VARIANTES_ADMIN_COURTS, 1L) && { v_c2 <- dplyr::bind_rows(v_adm[1, ], dplyr::mutate(v_adm[1, ], mode_entree = "URGENCES", n = 30))   # deux combinaisons admin dans la strate courte (duree 4 est une clé)
     set.seed(34); hc2 <- habiller_admin(tibble::tibble(mode_hospit = "HC", sexe = "1", cage = "[60-70[", ghm2 = "04M053", diag2 = "J449", duree = 4, variante = 1L, id_scenario = "kabc-001"), v_c2, list(PIVOTS_COURTS), COLS_ADMIN, 2L, etiquette = "courts", suffixer_id = TRUE)
     nrow(hc2) == 2 && identical(hc2$id_scenario, c("kabc-001", "kabc-001-a2")) && !anyDuplicated(hc2$id_scenario) } &&
     any(grepl("^NB_VARIANTES_ADMIN_COURTS <- 2L", contenu_surcharge_campagne("C4", 10L, nb_variantes_admin_courts = 2))) && !any(grepl("ADMIN_COURTS", contenu_surcharge_campagne("C4", 10L))) && "NB_VARIANTES_ADMIN_COURTS" %in% PARAMETRES_CAMPAGNE &&
     controle_unicite_ids(c("a", "b", "a")) == 1L && { cc <- controle_habillage(hc2, COLS_ADMIN, DUREE_LONGS, 2L); cc$scenarios == 1 && cc$lignes_attendues == 2 && cc$lignes_hors_multiplication == 0 && cc$lignes_manquantes == 0 })
ok("id_scenario_base : suffixe -aN retiré, ids sans suffixe intacts", identical(id_scenario_base(c("abc-001-a2", "abc-001", "k1-003-a12")), c("abc-001", "abc-001", "k1-003")))
ok("contenu_surcharge_campagne : NB_VARIANTES_ADMIN_LONGS écrit (entier L, ou NA = v7.2) seulement s'il est posé ; dans PARAMETRES_CAMPAGNE",
   any(grepl("^NB_VARIANTES_ADMIN_LONGS <- 3L", contenu_surcharge_campagne("C4", 10L, nb_variantes_admin = 3))) && any(grepl("^NB_VARIANTES_ADMIN_LONGS <- NA", contenu_surcharge_campagne("C4", 10L, nb_variantes_admin = NA))) &&
     !any(grepl("NB_VARIANTES_ADMIN", contenu_surcharge_campagne("C4", 10L))) && "NB_VARIANTES_ADMIN_LONGS" %in% PARAMETRES_CAMPAGNE && grepl("poids\\^alpha", NOTE_POIDS))

cat("\n# adoption de C1 : choix de la source, préparation des longs et des courts adoptés, vérification livrable / registre\n")
d_ad <- file.path(tempdir(), "adopt"); unlink(d_ad, recursive = TRUE); dir.create(file.path(d_ad, "scenarios_longs_tirage_v8_20260901", "adulte"), recursive = TRUE); dir.create(file.path(d_ad, "scenarios_longs_tirage_v8_20260918"))
ok("choisir_source_longs : explicite prime ; candidat unique accepté (message) ; plusieurs -> stop listant, jamais de choix silencieux ; aucun -> stop",
   { cand <- candidats_corpus_longs(d_ad); length(cand) == 2 && grepl("jamais de choix silencieux", tryCatch(choisir_source_longs(NULL, cand), error = function(e) conditionMessage(e))) &&
       choisir_source_longs(NULL, cand[1])$source == cand[1] && grepl("candidat unique", choisir_source_longs(NULL, cand[1])$message) && choisir_source_longs(cand[2], cand)$source == cand[2] &&
       grepl("aucun corpus longs daté", tryCatch(choisir_source_longs(NULL, character(0)), error = function(e) conditionMessage(e))) && grepl("introuvable", tryCatch(choisir_source_longs(file.path(d_ad, "nope")), error = function(e) conditionMessage(e))) &&
       length(candidats_corpus_longs(file.path(d_ad, "absent"))) == 0 })
lg_ad <- tibble::tibble(mode_hospit = "HC", sexe = "1", age = "ge_18", cage = c("[60-70[", "[60-70[", "[5-10["), racine = "04M05", ghm2 = "04M053", diabete = "N", hta = "N", diag2 = "J449", nbda = 3L, type_unite = "HC", prep_sc = 0,
                        graine = c("I10 E785", "I10 E785", "N189"), variante = c(1L, 1L, 2L), diagnostic_associes = c("I10 E785 N189", "I10 E785 N189", "N189 K802"), mode_entree = c("8", "URGENCES", "8"), poids = 12)
pa <- preparer_longs_adoptes(lg_ad, "C1", typo_t)
ok("preparer_longs_adoptes : population reconstituée (cage), DPEC/TPEC, id_profil (id_v1 pivots + graine) et hash recalculés, branche long, registre = scénarios distincts",
   setequal(pa$df$population, c("adulte", "pediatrie")) && all(c("DPEC", "TPEC") %in% names(pa$df)) && all(pa$df$id_profil == id_profil_de(dplyr::mutate(lg_ad, diagnostic_associes = graine))) && all(pa$df$branche == "long") && all(pa$df$campagne == "C1") &&
     nrow(pa$registre) == 2 && all(pa$registre$branche == "long") && setequal(pa$registre$id_scenario, unique(pa$df$id_scenario)) && grepl("colonnes manquantes", tryCatch(preparer_longs_adoptes(lg_ad[, -1], "C1", typo_t), error = function(e) conditionMessage(e))))
pcx <- preparer_courts_adoptes(corpus_c, "C1", typo_t)
ok("preparer_courts_adoptes : ids id_courts_v1, population, DPEC/TPEC (vraie durée), lettre, branche court, registre = scénarios distincts",
   all(grepl("^k", pcx$df$id_profil)) && all(c("DPEC", "TPEC", "lettre", "population") %in% names(pcx$df)) && all(pcx$df$branche == "court") && nrow(pcx$registre) == 2 && all(pcx$registre$branche == "court"))
liv_ad <- dplyr::bind_rows(pa$df[, c("branche", "id_scenario")], pcx$df[, c("branche", "id_scenario")])
ok("verifier_adoption : scénarios distincts par branche == registre ; écart signalé sinon",
   verifier_adoption(liv_ad, dplyr::bind_rows(pa$registre, pcx$registre))$ok && { v <- verifier_adoption(liv_ad, pa$registre); !v$ok && grepl("court : livrable 2 scénarios distincts / registre 0 \\(ÉCART\\)", v$texte) })

cat("\n# plan des besoins avec ANS_COURTS : années du tirable préparées, prep_das_chronique par année ; paramètres de campagne courts\n")
pb <- resoudre_besoins("CH", 26L, 26L, character(0), c("ref_das_aigu.parquet", "ref_comp_diabete.parquet", "ref_substitution_imprecis.parquet", "ref_paires_chroniques.parquet", "ref_v_admin_longs.parquet"), FALSE, NOMS_REFS, REFS_CHRONIQUES, ans_courts = c(24L, 25L, 26L), refs_courts = REFS_COURTS)
ok("resoudre_besoins : refs du tirable manquantes -> prep_data de ANS_COURTS, prep_das_chronique sur ANS_COURTS seulement (paires déjà présente)",
   identical(pb$annees_a_preparer, c(24L, 25L, 26L)) && pb$prep_das_chronique && identical(pb$annees_das_chronique, c(24L, 25L, 26L)))
pb2 <- resoudre_besoins("CH", 26L, 26L, character(0), setdiff(nom_ref(NOMS_REFS), "ref_paires_chroniques.parquet"), FALSE, NOMS_REFS, REFS_CHRONIQUES, ans_courts = c(24L, 25L, 26L), refs_courts = REFS_COURTS)
ok("resoudre_besoins : seule une ref AN_REF manque (paires) -> AN_REF seule préparée, prep_das_chronique(AN_REF)", identical(pb2$annees_a_preparer, 26L) && identical(pb2$annees_das_chronique, 26L))
pb3 <- resoudre_besoins("CH", 26L, 26L, nom_partiel("CH", 26L), nom_ref(NOMS_REFS), FALSE, NOMS_REFS, REFS_CHRONIQUES, ans_courts = c(24L, 25L, 26L), refs_courts = REFS_COURTS)
ok("resoudre_besoins : tout présent -> rien à préparer (compatibilité : prep_das_chronique FALSE)", pb3$rien_a_faire && length(pb3$annees_a_preparer) == 0 && !pb3$prep_das_chronique)
lc2 <- contenu_surcharge_campagne("C3", 500000, 1L, TRUE, nb_crh_cible_courts = 250000, ratio_courts = 0.5)
ok("contenu_surcharge_campagne : NB_CRH_CIBLE_COURTS (entier L) et RATIO_COURTS écrits seulement s'ils sont posés ; ratio validé ; sources des paramètres courts",
   any(grepl("^NB_CRH_CIBLE_COURTS <- 250000L", lc2)) && any(grepl("^RATIO_COURTS <- 0.5", lc2)) && !any(grepl("COURTS", contenu_surcharge_campagne("C3", 10L))) &&
     grepl("RATIO_COURTS", tryCatch(contenu_surcharge_campagne("C3", 10L, ratio_courts = 0), error = function(e) conditionMessage(e))) &&
     all(c("NB_CRH_CIBLE_COURTS", "RATIO_COURTS") %in% PARAMETRES_CAMPAGNE) && sources_parametres(PARAMETRES_CAMPAGNE, lc2, "/p/campagne.R")[["RATIO_COURTS"]] == "surcharge campagne (campagne.R)")
ok("notebooks : chunk tirage_courts de 02 après la sélection et avant l'habillage ; adoption dans 03 seulement ; 01 sans tirage des courts (tirable_courts = vérification)",
   { n2 <- noms_nb[["02_campagne.Rmd"]]; match("tirage_courts", n2) > match("selection", n2) && match("tirage_courts", n2) < match("habillage", n2) && !any(grepl("etape_adopter_campagne\\(", c(rmd[[1]], rmd[[2]]))) &&
       "adoption" %in% noms_nb[["03_outils_maintenance.Rmd"]] && !any(grepl("^etape_tirage_courts\\(", rmd[[1]])) && any(grepl("^```\\{r tirable_courts", rmd[[1]])) })

# ---- chantier « type_unite côté courts, via l'habillage » (section 26) : tiré AVEC la tenue, pondéré, repli, zéro NA ; pivots et recette figés
cat("\n# type_unite côté courts : colonne de l'habillage (pas un pivot), tirée avec la tenue\n")
ok("doctrine : COLS_ADMIN_COURTS = COLS_ADMIN + type_unite ; type_unite HORS des pivots courts et de la recette id_courts_v1 (valeur en dur INCHANGÉE) ; clé du magasin 10_references (CLES_MAGASINS, NOMS_CONFIG_META) ; méta antérieur sans la clé -> écart nommant COLS_ADMIN_COURTS et FORCER_REFS ; NOTE_TYPE_UNITE documente les deux branches et les adoptées",
   identical(COLS_ADMIN_COURTS, c(COLS_ADMIN, "type_unite")) && !"type_unite" %in% PIVOTS_COURTS && !"type_unite" %in% COLONNES_RECETTE_ID_COURTS && id_profil_courts_de(ligne_c) == "ke3839ff42c0f1ca" && RECETTE_ID_COURTS == "id_courts_v1" &&
     "COLS_ADMIN_COURTS" %in% CLES_MAGASINS$references && "COLS_ADMIN_COURTS" %in% NOMS_CONFIG_META &&
     { cfg <- valeurs_effectives_config(); m_old <- meta_magasin("references", cfg); m_old$COLS_ADMIN_COURTS <- NULL; v <- verifier_magasin("references", m_old, cfg); !v$ok && identical(v$differences, "COLS_ADMIN_COURTS") && grepl("FORCER_REFS <- TRUE", v$message) } &&
     grepl("longs : pivot du profil", NOTE_TYPE_UNITE) && grepl("courts : tiré à l'habillage", NOTE_TYPE_UNITE) && grepl("campagnes adoptées", NOTE_TYPE_UNITE))
v_tu <- tibble::tibble(mode_hospit = "HC", sexe = "1", cage = "[60-70[", ghm2 = "04M053", diag2 = "J449", duree = c(1L, 1L), mode_entree = c("8", "URGENCES"), mode_sortie = "8", mdp = "6", type_unite = c("HC", "UHCD"), n = c(90, 10))
d_tu <- tibble::tibble(mode_hospit = "HC", sexe = "1", cage = "[60-70[", ghm2 = "04M053", diag2 = "J449", duree = 1L, variante = 1L, id_scenario = "kabc-001", diagnostic_associes = "I10")
tirer_tu <- function(seed){ set.seed(seed); purrr::map(1:400, ~ habiller_admin(d_tu, v_tu, list(PIVOTS_COURTS), COLS_ADMIN_COURTS, 1L, etiquette = "courts", suffixer_id = TRUE)) |> purrr::list_rbind() }
tir_tu <- tirer_tu(41)
ok("habillage courts : type_unite tiré AVEC la tenue (UHCD toujours avec URGENCES, HC toujours avec 8 : jamais de mélange), proportions 90 / 10 sous seed (UHCD entre 4 % et 18 %), zéro NA (controle_habillage sur COLS_ADMIN_COURTS), repli_admin = 0, déterminisme",
   { p <- mean(tir_tu$type_unite == "UHCD"); cat("   part UHCD tirée :", round(100 * p, 1), "%\n")
     nrow(tir_tu) == 400 && all(tir_tu$type_unite %in% c("HC", "UHCD")) && all((tir_tu$type_unite == "UHCD") == (tir_tu$mode_entree == "URGENCES")) && p > 0.04 && p < 0.18 &&
       controle_habillage(tir_tu, COLS_ADMIN_COURTS)$na_habillage == 0 && identical(controle_habillage(tir_tu, COLS_ADMIN_COURTS)$colonnes, COLS_ADMIN_COURTS) && all(tir_tu$repli_admin == 0) && identical(tirer_tu(41), tir_tu) })
set.seed(42); h_rep <- habiller_admin(dplyr::mutate(d_tu, ghm2 = "05M093"), v_tu, list(PIVOTS_COURTS, c("mode_hospit", "sexe", "cage")), COLS_ADMIN_COURTS, 1L, etiquette = "courts")
ok("habillage courts : au repli, type_unite suit la tenue (colonne apportée en bloc, repli_admin = 1, aucun NA) ; photographie sans type_unite -> stop « colonnes apportées absentes » (magasin à régénérer) ; habillage des longs inchangé (cols_apport = COLS_ADMIN + duree, sans type_unite)",
   nrow(h_rep) == 1 && h_rep$repli_admin == 1 && !is.na(h_rep$type_unite) && ((h_rep$type_unite == "UHCD") == (h_rep$mode_entree == "URGENCES")) &&
     grepl("colonnes apportées absentes.*type_unite", tryCatch(habiller_admin(d_tu, v_tu[, setdiff(names(v_tu), "type_unite")], list(PIVOTS_COURTS), COLS_ADMIN_COURTS, 1L), error = function(e) conditionMessage(e))) &&
     identical(formals(habiller_admin)$cols_apport, quote(c(COLS_ADMIN, "duree"))) && !"type_unite" %in% names(v_adm))
ok("statut des références (Q88, Q93 actées) : ref_substitution_imprecis et ref_paires_chroniques exportables (agrégats seuillés, usage aval déclaré) ; v_admin_longs / v_admin_courts internes ; toute référence non marquée est interne par défaut ; REFS_EXPORTABLES inclus dans NOMS_REFS ; statuts_refs = liste nommée prête pour le méta",
   all(statut_ref(c("ref_substitution_imprecis", "ref_paires_chroniques")) == "exportable") && all(statut_ref(c("ref_v_admin_longs", "ref_v_admin_courts", "ref_pivots_courts", "ref_inconnue")) == "interne") && all(REFS_EXPORTABLES %in% c(NOMS_REFS, REFS_IMPORTEES)) && identical(REFS_IMPORTEES, "ref_codes_kit") && statut_ref("ref_codes_kit") == "exportable" && !any(REFS_IMPORTEES %in% NOMS_REFS) &&   # §27 : la référence importée est exportable, hors NOMS_REFS
    
     sum(statut_ref(NOMS_REFS) == "exportable") == 2 && identical(names(statuts_refs(NOMS_REFS)), NOMS_REFS) && statuts_refs(NOMS_REFS)[["ref_paires_chroniques"]] == "exportable" && is.list(statuts_refs(NOMS_REFS)))

cat("\n# chantier « doctrine kit courant + adoption réparée » (journal §27)\n")
source(file.path(racine, "demo", "generateur_donnees_fictives.R"))
f_kr <- file.path(tempdir(), "kit_helpers", "reduit.csv"); f_kn <- file.path(tempdir(), "kit_helpers", "neutre.csv")
kr_csv <- generer_kit_fixture(f_kr, "collisions"); kn_csv <- generer_kit_fixture(f_kn, "neutre")
pk <- preparer_kit(lire_csv_kit(f_kr), f_kr); ik <- indexer_kit(pk$kit); ikn <- indexer_kit(preparer_kit(lire_csv_kit(f_kn))$kit)
ok("kit fixture du générateur : format de la livraison (10 colonnes, booléens true / false) ; « neutre » = tout codable, aucun interdit ; « collisions » (tests unitaires) = collisions du kit 2025 (E6600-2 supprimés, I500 et E669 pères interdits, M199 absent, K802 interdit en DP seulement, D649 interdit en DAS seulement) ; « reduit » (démo, chaîne) = kit ALLÉGÉ de Q109 (K802 interdit en DP, I500 père interdit, E6602 supprimé, E1198 absent, N083 interdit en DAS ; E6600, M199, D649 codables)",
   identical(names(kr_csv), COLONNES_KIT) && all(unlist(kr_csv[, c("codable_mco", "interdit_dp", "interdit_das")]) %in% c("true", "false")) && all(kn_csv$codable_mco == "true") && all(kn_csv$interdit_dp == "false") && all(kn_csv$interdit_das == "false") &&
     !"M199" %in% kr_csv$code_atih && "M199" %in% kn_csv$code_atih && all(kr_csv$statut_mco[kr_csv$code_atih %in% c("E6600", "E6601", "E6602")] == "supprime") && all(kr_csv$statut_mco[kr_csv$code_atih %in% c("I500", "E669")] == "pere_interdit") &&
     unique(kr_csv$version_livraison) == "fixture-collisions" && unique(kn_csv$version_livraison) == "fixture-neutre" && kr_csv$code[kr_csv$code_atih == "E1120"] == "E11.20" &&
     { ka <- generer_kit_fixture(file.path(tempdir(), "kit_helpers", "allege.csv"), "reduit"); st <- function(cd) ka$statut_mco[ka$code_atih == cd]
       unique(ka$version_livraison) == "fixture-reduit" && !"E1198" %in% ka$code_atih && all(c("M199", "D649", "E6600") %in% ka$code_atih[ka$statut_mco == "codable"]) && st("K802") == "interdit_dp" && st("I500") == "pere_interdit" &&
         st("E6602") == "supprime" && st("N083") == "interdit_das" && identical(cibles_e660_kit(indexer_kit(preparer_kit(ka)$kit)), paste0("E660", c(0, 3:9))) })
ok("preparer_kit : colonnes de la livraison, drapeaux logiques, méta de provenance (millésime, livraison, date d'import, chemin source, type importée, statut exportable, effectifs)",
   identical(names(pk$kit), COLONNES_KIT) && is.logical(pk$kit$codable_mco) && is.logical(pk$kit$interdit_das) && pk$meta$millesime_kit == "2025" && pk$meta$version_livraison == "fixture-collisions" && pk$meta$date_import == as.character(Sys.Date()) &&
     pk$meta$chemin_source == f_kr && pk$meta$type == "importee" && pk$meta$statut == "exportable" && pk$meta$n_codes == nrow(kr_csv) && pk$meta$n_codables_mco == sum(kr_csv$codable_mco == "true") && pk$meta$colonne_jointure == "code_atih")
ok("preparer_kit : validations bloquantes — fichier introuvable, colonne manquante, drapeau non booléen, clé dupliquée, deux provenances, CSV vide",
   { e <- function(x) tryCatch({ x; "" }, error = function(e) conditionMessage(e)); b <- lire_csv_kit(f_kr)
     grepl("fichier introuvable", e(lire_csv_kit(file.path(tempdir(), "absent.csv")))) && grepl("colonnes manquantes.*interdit_das", e(preparer_kit(b[, setdiff(names(b), "interdit_das")]))) &&
       grepl("valeurs non booléennes", e(preparer_kit(transform(b, codable_mco = "peut-être")))) && grepl("code_atih dupliqué", e(preparer_kit(rbind(b, b[1, ])))) &&
       grepl("une seule provenance", e(preparer_kit(transform(b, version_livraison = c("a", rep("b", nrow(b) - 1)))))) && grepl("aucun code", e(preparer_kit(b[0, ]))) })
ok("index du kit : admis en DAS = présent, codable, non interdit en DAS ; admis en DP = présent, codable, non interdit en DP ; motifs du rejet ; clé normalisée (sans point, majuscules, « + » conservé)",
   identical(das_admis_kit(c("I10", "M199", "I500", "K802", "D649", "E6600", "E6605"), ik), c(TRUE, FALSE, FALSE, TRUE, FALSE, FALSE, TRUE)) && identical(dp_admis_kit(c("I10", "M199", "I500", "K802", "D649"), ik), c(TRUE, FALSE, FALSE, FALSE, TRUE)) &&
     identical(motif_das_kit(c("I10", "M199", "I500", "D649"), ik), c(NA, "absent du kit", "non codable", "interdit en DAS")) && identical(motif_dp_kit(c("J449", "M199", "E6600", "K802"), ik), c(NA, "absent du kit", "non codable", "interdit en DP")) &&
     identical(normaliser_code_kit(c("e11.00", "B24+0", " I10 ")), c("E1100", "B24+0", "I10")) && all(das_admis_kit(kn_csv$code_atih, ikn)) && all(dp_admis_kit(kn_csv$code_atih, ikn)) && das_admis_kit("E11i", ik, exempts = "E11i") && !das_admis_kit("E11i", ik))
ref_k <- tibble::tibble(diag2 = "I500", das = c("I10", "M199", "I500", "D649", "E11i", "K802"), nb_das = c(10, 20, 30, 40, 50, 60))
fr <- filtrer_ref_kit(ref_k, "das", ik, "nb_das", exempts = c("E10", "E11i", "E11ni")); fr0 <- filtrer_ref_kit(ref_k, "das", ikn, "nb_das", exempts = c("E10", "E11i", "E11ni"))
ok("filtrer_ref_kit : codes absents / non codables / interdits en DAS retirés de la colonne POURVOYEUSE (diag2, clé de strate, intact même hors kit) ; néo-codes diabète exemptés ; K802 (interdit en DP seulement) conservé ; exclus triés par effectif, motifs ; ligne imprimée « N codes exclus par la doctrine kit : … » ; kit neutre = aucun effet",
   identical(fr$df$das, c("I10", "E11i", "K802")) && all(fr$df$diag2 == "I500") && fr$codes_exclus == 3 && fr$lignes_exclues == 3 && fr$effectif_exclu == 90 && identical(fr$exclus$code, c("D649", "I500", "M199")) && identical(fr$exclus$effectif, c(40, 30, 20)) &&
     identical(fr$exclus$motif, c("interdit en DAS", "non codable", "absent du kit")) && grepl("^  ref_x : 3 codes exclus par la doctrine kit \\(3 lignes, effectif 90\\) : D649 \\(40, interdit en DAS\\) ; I500 \\(30, non codable\\) ; M199 \\(20, absent du kit\\)$", texte_exclus_kit("ref_x", fr)) &&
     identical(fr0$df, ref_k) && fr0$codes_exclus == 0 && texte_exclus_kit("ref_x", fr0) == "  ref_x : 0 code exclu par la doctrine kit" && resume_exclus_kit(fr)$premiers$D649 == 40 && resume_exclus_kit(fr)$codes_exclus == 3 && length(resume_exclus_kit(fr0)$premiers) == 0)
ok("filtrer_ref_kit sur deux colonnes (paires) : une paire dont l'un des deux codes est hors kit est retirée ; filtrer_codes_diab_kit : astérisque du diabète supprimé (H360) écarté",
   { pa <- tibble::tibble(das_a = c("I10", "I10", "M199"), das_b = c("E785", "I500", "N189"), nb = c(7, 8, 9)); r <- filtrer_ref_kit(pa, c("das_a", "das_b"), ik, "nb"); fd <- filtrer_codes_diab_kit(codes_diab_fx, ik)
     nrow(r$df) == 1 && r$df$das_b == "E785" && r$codes_exclus == 2 && r$effectif_exclu == 17 && identical(fd$exclus, intersect(codes_diab_fx$code, fd$exclus)) && "H360" %in% fd$exclus && !"H360" %in% fd$codes_diab$code && "N083" %in% fd$codes_diab$code })
ok("filtrer_comp_diabete_kit : la ligne (néo-code, complication) dont le code rétro-codé est hors kit est retirée (complication 8 -> 9 comme au tirage) ; néo-code inconnu conservé",
   { ik2 <- indexer_kit(preparer_kit(lire_csv_kit(f_kn))$kit[!kn_csv$code_atih %in% c("E1130", "E109"), ]); cd <- tibble::tibble(cage = "[60-70[", diabete = c("E10", "E11i", "E11ni", "E10", NA), comp = c("2", "3", "8", "9", "2"), nb = c(1, 2, 3, 4, 5))
     r <- filtrer_comp_diabete_kit(cd, ik2); identical(r$df$comp, c("2", "8", "2")) && identical(names(r$df), names(cd)) && setequal(r$exclus$code, c("E1130", "E109")) && nrow(filtrer_comp_diabete_kit(cd, ikn)$df) == 5 })
dist_k <- tibble::tibble(code = c("E6600", "E6605"), cage = NA_character_, sexe = NA_character_, part = c(0.6, 0.4)); cib <- cibles_e660_kit(ik)
ok("cibles E669 dérivées du kit : E660x codables (réduit : E6603..E6609 ; neutre : E6600..E6609) ; E669x dont l'image est supprimée -> E669 nu (réparti ensuite) ; sans cibles (NULL) = comportement d'origine",
   identical(cib, paste0("E660", 3:9)) && identical(cibles_e660_kit(ikn), paste0("E660", 0:9)) && identical(convertir_e669(c("E6690", "E6695", "E669", "I10", NA), cib), c("E669", "E6605", "E669", "I10", NA)) &&
     identical(convertir_e669(c("E6690", "E6695", "E669", "I10", NA)), c("E6600", "E6605", "E669", "I10", NA)) && identical(convertir_e669(c("E6690", "E6695"), cibles_e660_kit(ikn)), convertir_e669(c("E6690", "E6695"))))
ok("classes_e660 sous cibles : distribution restreinte aux cibles ; aucune classe observée parmi les cibles -> E660<défaut> s'il est codable, sinon la dernière cible ; aucune cible -> E669 laissé ; E6600 supprimé n'est JAMAIS une cible",
   identical(classes_e660(dist_k, NA, NA, "0", cib)$code, "E6605") && identical(classes_e660(dist_k[1, ], NA, NA, "0", cib)$code, "E6609") && identical(classes_e660(dist_k[1, ], NA, NA, "5", cib)$code, "E6605") &&
     identical(classes_e660(dist_k, NA, NA, "0", character(0))$code, "E669") && identical(classes_e660(dist_k, NA, NA, "0")$code, c("E6600", "E6605")) && identical(classes_e660(dist_k, NA, NA, "0", cibles_e660_kit(ikn)), classes_e660(dist_k, NA, NA, "0")))
ok("convertir_e669_comptes sous cibles : E669 nu et E6690 répartis sur les seules cibles du kit (effectif conservé, plus forts restes) ; E6600 n'est jamais produit ; le E6600 BRUT reste (retiré ensuite par le filtre) ; kit neutre == sans cibles",
   { d <- tibble::tibble(x = "a", das = c("E669", "E6690", "E6600", "I10"), n = c(10, 5, 7, 3)); r <- convertir_e669_comptes(d, "das", "x", "n", dist_k, "0", cib); r1 <- convertir_e669_comptes(d, "das", "x", "n", dist_k[1, ], "0", cib)
     sum(r$n) == 25 && r$n[r$das == "E6605"] == 15 && r$n[r$das == "E6600"] == 7 && r1$n[r1$das == "E6609"] == 15 && !any(grepl("^E669", r$das)) &&
       identical(filtrer_ref_kit(r, "das", ik, "n")$df$das |> sort(), c("E6605", "I10")) && identical(convertir_e669_comptes(d, "das", "x", "n", dist_k, "0", cibles_e660_kit(ikn)), convertir_e669_comptes(d, "das", "x", "n", dist_k, "0")) })
ok("token « NA » : nettoyer_tokens_das filtre NA, \"NA\" et vide AVANT le collage ; nettoyer_das_colle idem sur la colonne collée (NA reste NA) ; motif des codes : « NA » rejeté, codes à « + » acceptés",
   identical(nettoyer_tokens_das(c("I10", "NA", NA, "", "E785")), c("I10", "E785")) && identical(nettoyer_das_colle(c("NA I10", "NA", NA, "I10 E785", "")), c("I10", "", NA, "I10 E785", "")) &&
     !grepl(MOTIF_CODE_DAS, "NA") && all(grepl(MOTIF_CODE_DAS, c("I10", "E1120", "B24+0", "C189+0", "R2630"))) && !any(grepl(MOTIF_CODE_DAS, c("", "na", "1I0", "E"))))
set.seed(11); res_na <- purrr::map(1:30, ~ sample_das_long("HC", "1", "ge_18", "[60-70[", "04M05", "04M053", "N", "N", "J449", 4, "NA", ref_das_aigu = ref_aigu_fx, refs = refs_fx)) |> purrr::list_rbind()
ok("sample_das_long, profil à graine VIDE (« NA » au catalogue) : la colonne graine reste « NA » (identifiants inchangés), plus aucun token « NA » dans diagnostic_associes, nb_das cohérent ; graine non vide : inchangée",
   nrow(res_na) == 30 && all(res_na$graine == "NA") && !any(unlist(split_das(res_na$diagnostic_associes)) %in% c("NA", "")) && all(res_na$nb_das == lengths(split_das(res_na$diagnostic_associes))) && all(res_na$nb_das == 4) &&
     all(res_l$graine == "I500 N189") && all(grepl(MOTIF_CODE_DAS, unlist(split_das(res_na$diagnostic_associes)))))
liv_k <- tibble::tibble(diag2 = c("J449", "I500", "K802"), diagnostic_associes = c("I10 M199 NA", "I10", "D649 E785"), graine = c("M199", "", "E785"))
ck <- controle_kit(liv_k, ik); ckn <- controle_kit(liv_k, ikn)
ok("controle_kit : (a) DP non codable ou interdit en DP ; (b) DAS hors kit, dont portés par la graine ; (c) tokens non-code ; restes par code ; kit neutre : seul le token « NA » reste ; fusion par lots additive ; lignes de rapport et méta",
   ck$dp_hors_kit == 2 && ck$das_hors_kit == 2 && ck$das_hors_kit_graine == 1 && ck$tokens_non_code == 1 && anomalies_kit(ck) == 5 && nrow(ck$par_code) == 5 &&
     ck$par_code$dont_graine[ck$par_code$code == "M199"] == 1 && ck$par_code$dont_graine[ck$par_code$code == "D649"] == 0 && ck$par_code$motif[ck$par_code$code == "NA"] == "token non-code" && ck$par_code$motif[ck$par_code$code == "K802"] == "interdit en DP" &&
     anomalies_kit(ckn) == 1 && ckn$tokens_non_code == 1 && anomalies_kit(controle_kit(liv_k[0, ], ik)) == 0 &&
     { f <- fusionner_controles_kit(list(ck, ck, NULL)); f$das_hors_kit == 4 && f$dp_hors_kit == 4 && f$par_code$n[f$par_code$code == "M199"] == 2 && f$lignes == 6 } && anomalies_kit(fusionner_controles_kit(list())) == 0 &&
     grepl("dp_hors_kit = 2 ; das_hors_kit = 2 \\(dont portés par la graine = 1\\) ; tokens_non_code = 1 ; mdp_hors_kit = 0 ; das_obligatoire manquants = 0 ; DP vides \\(Z autonomes\\) = 0  <- ANOMALIE$", ligne_controle_kit("longs", ck)) && grepl("\\(informatif : corpus historique\\)$", ligne_controle_kit("longs", ck, informatif = TRUE)) &&
     !grepl("ANOMALIE", ligne_controle_kit("x", controle_kit(liv_k[0, ], ik))) && meta_controle_kit(ck)$das_hors_kit_graine == 1 && length(meta_controle_kit(ck)$par_code) == 5)
ok("magasin des références : millesime_kit + version_livraison en sont des clés — kit changé -> écart (FORCER_REFS) ; références antérieures à la doctrine kit (méta sans ces clés) -> écart dès qu'un kit est présent ; sans kit des deux côtés -> pas d'écart",
   { cfg_k <- modifyList(valeurs_effectives_config(), list(millesime_kit = "2025", version_livraison = "70ff953")); m <- meta_magasin("references", cfg_k); f <- file.path(tempdir(), "m_refs_kit.yaml"); yaml::write_yaml(m, f); rt <- yaml::read_yaml(f)
     v1 <- verifier_magasin("references", rt, modifyList(cfg_k, list(version_livraison = "abc1234"))); v2 <- verifier_magasin("references", meta_magasin("references", valeurs_effectives_config()), cfg_k)
     all(CLES_KIT %in% CLES_MAGASINS$references) && !any(CLES_KIT %in% unlist(CLES_MAGASINS[c("partiels", "catalogue", "courts")])) && verifier_magasin("references", rt, cfg_k)$ok && !v1$ok && identical(v1$differences, "version_livraison") && grepl("FORCER_REFS", v1$message) &&
       grepl("magasin = 70ff953 ; courant = abc1234", v1$message) && !v2$ok && identical(v2$differences, CLES_KIT) && verifier_magasin("references", meta_magasin("references", valeurs_effectives_config()), valeurs_effectives_config())$ok })
vieux_h <- dplyr::bind_rows(d_l[1:2, ], d_l[1:2, ], d_l[1, ]); vieux_h$id_scenario <- c("pA-1", "pB-1", "pA-1", "pB-1", "pA-1"); vieux_h$graine <- "I10"; vieux_h$hash_das <- "h"
vieux_h$mode_entree <- c(NA, NA, "8", "8", "8"); vieux_h$mode_sortie <- c(NA, NA, "8", "8", "8"); vieux_h$mdp <- c(NA, NA, "6", "6", "6"); vieux_h$duree <- c(NA, NA, 1, 2, 5); vieux_h$repli_admin <- 0L; vieux_h$DPEC <- "ancien"; vieux_h$TPEC <- "ancien"
set.seed(21); rh <- rehabiller_longs_adoptes(vieux_h, v_adm, typo_t, 1L)
ok("rehabiller_longs_adoptes (adoption réparée) : tenues multiples + NA + durées courtes -> UNE ligne par id_scenario, zéro NA d'habillage, durées du périmètre, repli tracé, DPEC / TPEC recalculés ; DAS, graine, id_scenario, hash_das intouchés ; état « avant » chiffré ; déterministe sous seed ; N = 2 -> suffixe -a2",
   nrow(rh$df) == 2 && identical(sort(rh$df$id_scenario), c("pA-1", "pB-1")) && !anyNA(rh$df[, c(COLS_ADMIN, "duree")]) && all(rh$df$duree %in% DUREE_LONGS) && all(rh$df$repli_admin == 0) && !any(rh$df$DPEC == "ancien") && all(!is.na(rh$df$TPEC)) &&
     all(rh$df$diagnostic_associes == "I10") && all(rh$df$graine == "I10") && all(rh$df$hash_das == "h") && rh$avant$lignes == 5 && rh$avant$scenarios == 2 && rh$avant$tenues_par_scenario == 2.5 && rh$avant$na_habillage == 2 && rh$avant$duree_hors_perimetre == 2 &&
     rh$apres$na_habillage == 0 && rh$apres$duree_hors_perimetre == 0 && rh$apres$lignes_hors_multiplication == 0 && rh$apres$lignes_attendues == 2 && { set.seed(21); identical(rehabiller_longs_adoptes(vieux_h, v_adm, typo_t, 1L)$df, rh$df) } &&
     { set.seed(22); r2 <- rehabiller_longs_adoptes(vieux_h, v_adm, typo_t, 2L); nrow(r2$df) == 3 && sum(grepl("-a2$", r2$df$id_scenario)) == 1 && dplyr::n_distinct(id_scenario_base(r2$df$id_scenario)) == 2 })
ok("Q98 — graine_admise_kit : une graine dont UN code est absent du kit, non codable ou interdit en DAS n'est pas admise ; graine vide (« NA », NA, chaîne vide) admise ; codes_graine_hors_kit : occurrences triées ; additionner_codes ; exclure_dp_interdits écarte DP interdits PUIS graines hors kit (comptes disjoints), sans graine (pivots courts) : garde sans objet ; repli E6609 de classes_e660 (Q99)",
   { g <- c("NA", "I10", "I10 M199", "D649 I10", "E6605 I10", NA, "", "I500 M199", "K802"); cg <- codes_graine_hors_kit(g, ik)
     dd <- tibble::tibble(diag2 = c("I10", "K802", "I10", "I500", "I10"), diagnostic_associes = c("I10", "I10", "M199 I10", "M199", "NA")); ex <- exclure_dp_interdits(dd, ik); exn <- exclure_dp_interdits(dd, ikn)
     identical(graine_admise_kit(g, ik), c(TRUE, TRUE, FALSE, FALSE, TRUE, TRUE, TRUE, FALSE, TRUE)) && all(graine_admise_kit(g, ikn)) && identical(graine_admise_kit(character(0), ik), logical(0)) &&
       identical(cg, c(M199 = 2L, D649 = 1L, I500 = 1L)) && length(codes_graine_hors_kit(c("NA", "I10"), ik)) == 0 && identical(additionner_codes(cg, c(M199 = 1L, Z999 = 5L)), c(Z999 = 5L, M199 = 3L, D649 = 1L, I500 = 1L)) &&
       nrow(ex$d) == 2 && ex$n == 2 && identical(ex$codes, c("I500", "K802")) && ex$n_graine == 1 && identical(ex$codes_graine, c(M199 = 1L)) && nrow(exn$d) == 5 && exn$n == 0 && exn$n_graine == 0 &&
       exclure_dp_interdits(dd[, "diag2"], ik)$n_graine == 0 && nrow(exclure_dp_interdits(dd[, "diag2"], ik)$d) == 3 &&
       grepl("^1 profils exclus : doctrine kit, graine hors kit \\(M199 = 1 ;", texte_graine_hors_kit(1L, c(M199 = 1L))) && identical(texte_graine_hors_kit(0L, integer(0)), "0 profils exclus : doctrine kit, graine hors kit") &&
       grepl("quota_dp_fixe", LEGENDE_SCENARIOS_POTENTIELS) && grepl("courts", LEGENDE_SCENARIOS_POTENTIELS) })
ok("verifier_adoption : scénarios comptés SANS le suffixe de tenue -aN (longs re-habillés à N > 1)",
   verifier_adoption(tibble::tibble(id_scenario = c("p-1", "p-1-a2", "k-1"), branche = c("long", "long", "court")), tibble::tibble(branche = c("long", "court")))$ok)
ok("mode démo : refuser_poste_reel s'arrête si config_locale.R existe à la racine (poste réel), passe sinon ; session_demo.R l'appelle avant tout effet",
   { d <- file.path(tempdir(), "racine_demo"); dir.create(d, showWarnings = FALSE); unlink(file.path(d, "config_locale.R")); sans <- isTRUE(refuser_poste_reel(d)); writeLines("# poste", file.path(d, "config_locale.R"))
     err <- tryCatch({ refuser_poste_reel(d); "" }, error = function(e) conditionMessage(e)); sd <- readLines(file.path(racine, "demo", "session_demo.R"))
     sans && err == "poste réel détecté — le mode démo est réservé aux environnements de test ; supprimez config_locale.R si c'est vraiment voulu" && any(grepl("refuser_poste_reel\\(racine\\)", sd)) &&
       grep("refuser_poste_reel\\(racine\\)", sd)[1] < grep("generer_donnees_fictives\\(base_demo\\)", sd)[1] && !file.exists(file.path(racine, "config_locale.R")) })

cat("\n# micro-lot « repli des codes hors kit : yaml diabète + adoption » (journal §28)\n")
# Le VRAI referentiels/codes_diabete.yaml, lu par le VRAI lecteur (lire_codes_diabete de utils.R, seule définition évaluée : utils.R charge
# tidyverse et des objets de session), validé contre le kit fixture « diabete » (CODES_DIABETE_KIT : la vérité du kit pour ces codes).
lire_yaml_diabete <- local({ env <- new.env(); env$str_detect <- stringr::str_detect; env$`%||%` <- function(a, b) if(is.null(a)) b else a
  for(e in parse(file.path(racine, "utils.R"), keep.source = FALSE)) if(is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("lire_codes_diabete"))) eval(e, env)
  env$lire_codes_diabete })
cd_yaml <- lire_yaml_diabete(file.path(racine, "referentiels", "codes_diabete.yaml")); cd_yaml$code <- normaliser_code_kit(cd_yaml$code)   # le yaml porte des codes avec point (E78.0) : forme du kit
ikd <- indexer_kit(preparer_kit(generer_kit_fixture(file.path(tempdir(), "kit_helpers", "diabete.csv"), "diabete"))$kit)
YAML_DIABETE_HORS_KIT_EN_QUESTION <- c("I70200", "I70201", "I70210", "I70211")   # Q113 (satellites absents du kit 2025) : signalés, JAMAIS corrigés en silence ; liste à vider quand la question est tranchée
est_asterisque <- grepl("asterisques_obligatoires", cd_yaml$chemin)
ok("GARDE PERMANENTE — codes_diabete.yaml contre le kit fixture « diabete » : tout code du yaml est admis en DAS, hors les exceptions NOMMÉES en question (Q113 : 4 satellites I7020x / I7021x) ; aucun astérisque hors kit ; un code supprimé (M1426 / M1427 / M1467) ferait rougir ; kit « diabete » = CODES_DIABETE_KIT, tous codables",
   nrow(cd_yaml) > 50 && setequal(unique(cd_yaml$code[!das_admis_kit(cd_yaml$code, ikd)]), YAML_DIABETE_HORS_KIT_EN_QUESTION) && all(das_admis_kit(cd_yaml$code[est_asterisque], ikd)) &&
     !any(c("M1426", "M1427", "M1467") %in% cd_yaml$code) && !any(das_admis_kit(c("M1426", "M1427", "M1467"), ikd)) && setequal(ikd$das_ok, CODES_DIABETE_KIT) && !any(YAML_DIABETE_HORS_KIT_EN_QUESTION %in% CODES_DIABETE_KIT) &&
     grepl("^fixture-diabete$", ikd$version_livraison))
ok("yaml diabète : l'axe arthropathie (complication 6) est exprimé en codes du kit — M142 (UNE entrée, poids dominant conservé) et M146 ; les 5 axes à astérisque gardent chacun au moins un candidat après le filtre du kit ; avec les anciens codes (M1426 / M1427 / M1467) l'axe DISPARAISSAIT (zéro candidat)",
   { y <- yaml::read_yaml(file.path(racine, "referentiels", "codes_diabete.yaml"))$axes_complications$autres_precisees$asterisques_obligatoires
     fd <- filtrer_codes_diab_kit(cd_yaml, ikd); cand <- function(cdb, c_) cdb$code[grepl(CHEMINS_ASTERISQUES_DIABETE[[c_]], cdb$chemin)]
     anciens <- tibble::tibble(code = c("M1427", "M1426", "M1467"), chemin = "axes_complications/autres_precisees/asterisques_obligatoires")
     identical(vapply(y, function(e) e$code, character(1)), c("M142", "M146")) && identical(y[[1]]$poids_suggere, "dominant") && identical(cand(fd$codes_diab, "6"), c("M142", "M146")) &&
       all(vapply(names(CHEMINS_ASTERISQUES_DIABETE), function(c_) length(cand(fd$codes_diab, c_)) >= 1, logical(1))) && setequal(fd$exclus, YAML_DIABETE_HORS_KIT_EN_QUESTION) &&
       length(cand(filtrer_codes_diab_kit(anciens, ikd)$codes_diab, "6")) == 0 })
ok("axe arthropathie PRÉSENT après filtre du kit, de bout en bout : ref_comp_diabete garde ses lignes de complication 6 (codes engendrés E106 / E1160 / E1168 au kit) ET le tirage d'une complication 6 rend la paire dague + astérisque (E1160† + M142* ou M146*) ; avec les anciens codes filtrés : la dague seule, sans astérisque",
   { rc <- tibble::tibble(cage = "[60-70[", diabete = c("E10", "E11i", "E11ni"), comp = "6", nb = c(3, 4, 5)); fc <- filtrer_comp_diabete_kit(rc, ikd); fd <- filtrer_codes_diab_kit(cd_yaml, ikd)
     tir <- lapply(1:20, function(i){ set.seed(i); get_codes_diabete_from_neo("E11i", "[60-70[", fc$df, fd$codes_diab, comp_forcee = "6") })
     vide <- fd$codes_diab[!grepl("autres_precisees", fd$codes_diab$chemin), ]; set.seed(1); seul <- get_codes_diabete_from_neo("E11i", "[60-70[", fc$df, vide, comp_forcee = "6")
     nrow(fc$df) == 3 && fc$codes_exclus == 0 && all(lengths(tir) == 2) && all(vapply(tir, function(v) v[2], "") == "E1160") && setequal(unique(vapply(tir, function(v) v[1], "")), c("M142", "M146")) && identical(seul, "E1160") })
ok("empreinte_codes_diab : clé du magasin des références (CLE_CODES_DIABETE dans CLES_MAGASINS$references seulement) ; stable, indifférente à l'ordre, sensible au moindre code ; un yaml modifié met 10_references en écart (FORCER_REFS) ; magasin sans la clé (antérieur) -> en écart aussi",
   { e1 <- empreinte_codes_diab(cd_yaml); e2 <- empreinte_codes_diab(cd_yaml[rev(seq_len(nrow(cd_yaml))), ]); mod <- cd_yaml; mod$code[mod$code == "M142"] <- "M1427"; e3 <- empreinte_codes_diab(mod)
     cfg <- valeurs_effectives_config(); cfg[[CLE_CODES_DIABETE]] <- e1; cfg3 <- cfg; cfg3[[CLE_CODES_DIABETE]] <- e3; m <- meta_magasin("references", cfg); f <- tempfile(fileext = ".yaml"); yaml::write_yaml(m, f); rt <- yaml::read_yaml(f)
     v3 <- verifier_magasin("references", rt, cfg3); v0 <- verifier_magasin("references", meta_magasin("references", valeurs_effectives_config()), cfg)
     grepl("^[0-9a-f]{16}$", e1) && identical(e1, e2) && !identical(e1, e3) && is.null(empreinte_codes_diab(NULL)) && CLE_CODES_DIABETE %in% CLES_MAGASINS$references && !CLE_CODES_DIABETE %in% unlist(CLES_MAGASINS[c("partiels", "catalogue", "courts")]) &&
       verifier_magasin("references", rt, cfg)$ok && !v3$ok && identical(v3$differences, CLE_CODES_DIABETE) && grepl("FORCER_REFS", v3$message) && !v0$ok && identical(v0$differences, CLE_CODES_DIABETE) })
# Repli des DAS hors kit (adoption) — kit « collisions » : M1426 / M1427 absents (père M142 codable), H360 supprimé et I500 père interdit (aucun ancêtre au kit), D649 interdit en DAS seulement
ok("ancetre_codable_kit : troncature successive jusqu'à un code admis en DAS (M1427, M1426, M14279 -> M142) ; jamais le code lui-même (I5000 -> I500 au kit neutre) ; aucun ancêtre codable -> NA (H360, I500, D649 ; I5000 quand I500 est père interdit ; catégorie nue ; NA)",
   identical(ancetre_codable_kit(c("M1427", "M1426", "M14279", "H360", "I500", "M14", NA, "I5000"), ikn), c("M142", "M142", "M142", NA, NA, NA, NA, "I500")) &&
     identical(ancetre_codable_kit(c("I5000", "D649", "M1427"), ik), c(NA, NA, "M142")) && identical(ancetre_codable_kit(character(0), ik), character(0)))
x_rp <- c("I10 M1427 E785", "M1426 M142 I10", "M1426 M1427", "H360 I10", "I10 E785", NA, "", "ZZ M1427", "D649")
rp <- replier_das_kit(x_rp, ik); tb <- as.data.frame(rp$table)
ok("replier_das_kit : DAS supprimé à père codable -> REMPLACÉ à sa place (ordre conservé) ; père déjà dans la liste (ou entré par un repli précédent de la ligne) -> DÉDUP ; aucun ancêtre codable -> RETIRÉ, compté à part ; token non-code, liste vide et NA intouchés ; table code -> repli (motif, remplacés, dédupliqués, retirés)",
   identical(rp$das, c("I10 M142 E785", "M142 I10", "M142", "I10", "I10 E785", NA, "", "ZZ M142", "")) && rp$n_remplaces == 3 && rp$n_dedupliques == 2 && rp$n_retires == 2 && rp$lignes_modifiees == 6 &&
     identical(tb$code, c("M1427", "M1426", "D649", "H360")) && identical(tb$repli, c("M142", "M142", NA, NA)) && identical(tb$motif, c("absent du kit", "absent du kit", "interdit en DAS", "non codable")) &&
     identical(tb$n_remplaces, c(2L, 1L, 0L, 0L)) && identical(tb$n_dedupliques, c(1L, 1L, 0L, 0L)) && identical(tb$n_retires, c(0L, 0L, 1L, 1L)))
ok("replier_das_kit : zéro DAS hors kit après repli (controle_kit ; le token non-code reste compté à part) ; idempotent ; rien à replier -> entrée rendue telle quelle, table vide ; kit neutre : seuls les codes absents sont repliés (H360 et D649, codables, restent) ; vecteur vide",
   { ck2 <- controle_kit(tibble::tibble(diag2 = "I10", diagnostic_associes = rp$das), ik); r2 <- replier_das_kit(rp$das, ik); rn <- replier_das_kit(x_rp, ikn); r0 <- replier_das_kit(character(0), ik)
     ck2$das_hors_kit == 0 && ck2$tokens_non_code == 1 && controle_kit(tibble::tibble(diag2 = "I10", diagnostic_associes = x_rp), ik)$das_hors_kit == 7 &&
       identical(r2$das, rp$das) && nrow(r2$table) == 0 && r2$n_remplaces + r2$n_dedupliques + r2$n_retires == 0 && r2$lignes_modifiees == 0 &&
       identical(rn$das, c("I10 M142 E785", "M142 I10", "M142", "H360 I10", "I10 E785", NA, "", "ZZ M142", "D649")) && rn$n_retires == 0 && length(r0$das) == 0 && nrow(r0$table) == 0 })
ok("doctrine « livrable au kit, hash au tiré » : hash_das porte sur les DAS TELS QUE TIRÉS — calculé avant le repli il n'est pas recalculé (le hash de la liste repliée diffère là où un code a bougé) ; nb_das recalculé sur la liste livrée (décrémenté par la dédup et le retrait) ; colonne nb_das absente -> rien",
   { d <- tibble::tibble(diagnostic_associes = x_rp, nb_das = lengths(split_das(x_rp))); h0 <- hash_das_de(d$diagnostic_associes); d$hash_das <- h0; d$diagnostic_associes <- rp$das; n <- recalculer_nb_das(d)
     identical(n$df$hash_das, h0) && !identical(hash_das_de(n$df$diagnostic_associes), h0) && identical(which(hash_das_de(n$df$diagnostic_associes) != h0), c(1L, 2L, 3L, 4L, 8L, 9L)) &&
       identical(n$df$nb_das, c(3L, 2L, 1L, 1L, 2L, 0L, 0L, 2L, 0L)) && is.integer(n$df$nb_das) && n$n_modifiees == 4 && recalculer_nb_das(d[, "diagnostic_associes"])$n_modifiees == 0 })
ok("compte rendu du repli : lignes du rapport d'adoption (synthèse + table code -> repli, « (aucun) » faute d'ancêtre) et entrée du méta (comptes, table)",
   { l <- lignes_repli_das("sejours_longs", rp); m <- meta_repli_das(rp); l0 <- lignes_repli_das("sejours_courts", replier_das_kit("I10", ik))
     length(l) == 5 && grepl("^sejours_longs +DAS hors kit repliés : remplacés par l'ancêtre codable = 3 ; dédupliqués \\(ancêtre déjà dans la liste\\) = 2 ; retirés faute d'ancêtre codable = 2 ; lignes modifiées = 6$", l[1]) &&
       any(grepl("^   M1427 +-> M142 +\\(absent du kit\\) : remplacés = 2 ; dédupliqués = 1 ; retirés = 0$", l)) && any(grepl("^   H360 +-> \\(aucun\\) +\\(non codable\\) : remplacés = 0 ; dédupliqués = 0 ; retirés = 1$", l)) &&
       m$n_remplaces == 3 && m$n_dedupliques == 2 && m$n_retires == 2 && m$lignes_modifiees == 6 && length(m$table) == 4 && m$table[[1]]$code == "M1427" && length(l0) == 1 && length(meta_repli_das(replier_das_kit("I10", ik))$table) == 0 })

cat("\n# chantier « refonte mdp / diag2 — référentiel Z sans DR » (journal §29) : OUVERTURE — référentiels, mapping des verdicts, règle pure (non branchée)\n")
z_ref <- lire_z_sans_dr(PATH_Z_SANS_DR); sy_ref <- lire_symptomes_hors_r(PATH_SYMPTOMES_HORS_R); px_sy <- sy_ref$prefixe
doc_z <- lire_doctrine_z(CHEMINS_DOCTRINE_Z, VERSIONS_DOCTRINE_Z); ex_mv <- doc_z$exceptions_maladie
ok("référentiels du chantier : déclarés au bloc des chemins de config.R (PATH_Z_SANS_DR, PATH_SYMPTOMES_HORS_R, versions déclarées), présents et VERSIONNÉS (exception .gitignore à *.csv) ; z_sans_dr.csv : 638 lignes, colonnes code / libelle / verdict / justification, codes Z uniques ; symptomes_hors_r.csv : préfixes hors chapitre XVIII ; z_sans_dr.md lié depuis le README et la VISITE_GUIDEE",
   file.exists(PATH_Z_SANS_DR) && file.exists(PATH_SYMPTOMES_HORS_R) && basename(PATH_Z_SANS_DR) == "z_sans_dr.csv" && nzchar(VERSION_Z_SANS_DR) && nzchar(VERSION_SYMPTOMES_HORS_R) &&
     nrow(z_ref) == 638 && identical(names(z_ref), c(COLONNES_Z_SANS_DR, "action")) && !anyDuplicated(z_ref$code) && all(grepl("^Z[0-9]{2}", z_ref$code)) &&
     identical(names(sy_ref), COLONNES_SYMPTOMES_HORS_R) && all(c("M54", "M255") %in% px_sy) && !any(grepl("^R", px_sy)) && any(grepl("^!referentiels/\\*\\.csv$", readLines(file.path(racine, ".gitignore")))) &&
     file.exists(file.path(racine, "referentiels", "z_sans_dr.md")) && any(grepl("referentiels/z_sans_dr.md", readLines(file.path(racine, "README.md")), fixed = TRUE)) && any(grepl("referentiels/z_sans_dr.md", readLines(file.path(racine, "VISITE_GUIDEE.md")), fixed = TRUE)))
ok("mapping verdict -> action (journal §29.2, v2 du référentiel : §32) : sept actions ; seuls les verdicts SANS AMBIGUÏTÉ sont mappés (texte exact, tous présents au CSV) ; tout autre verdict vaut A_ARBITRER et est listé (Q120 dispositifs Z45 / Z46, Q121 Z42 règle T5, Q123 Z718 : 25 codes) ; effectifs : DR_REQUIS 81, SANS_DR 457, REQUALIFIER 27, QUARANTAINE 42, A_ARBITRER 27, Z_IMPOSE 3, Z_IMPOSE_DAS 1",
   { nm <- attr(z_ref, "verdicts_non_mappes"); act <- function(cd) z_ref$action[match(cd, z_ref$code)]
     all(z_ref$action %in% ACTIONS_Z) && all(MAPPING_VERDICTS_Z %in% ACTIONS_Z) && all(names(MAPPING_VERDICTS_Z) %in% z_ref$verdict) &&
       identical(as.integer(table(factor(z_ref$action, ACTIONS_Z))), c(81L, 457L, 27L, 42L, 27L, 3L, 1L)) && sum(nm$n) == 25 && nrow(nm) == 10 && setequal(z_ref$code[z_ref$verdict %in% nm$verdict], z_ref$code[z_ref$action == "A_ARBITRER" & z_ref$verdict != "à arbitrer (non tranché)"]) &&
       identical(act(c("Z000", "Z511", "Z038", "Z350", "Z712", "Z710", "Z450", "Z420", "Z718", "Z431", "Z940", "Z421", "Z315")), c("SANS_DR", "DR_REQUIS", "REQUALIFIER", "REQUALIFIER", "QUARANTAINE", "A_ARBITRER", "A_ARBITRER", "A_ARBITRER", "A_ARBITRER", "SANS_DR", "SANS_DR", "DR_REQUIS", "SANS_DR")) })
ok("lecture des référentiels : colonnes manquantes, code dupliqué, code hors Z, verdict vide, fichier absent -> stop explicite ; verdict INCONNU (nouvelle version du CSV) -> A_ARBITRER, jamais une erreur ni une interprétation ; codes normalisés (Z51.1 -> Z511) ; empreinte de contenu stable, indifférente à l'ordre, sensible à un verdict",
   { d <- file.path(tempdir(), "z_ref"); dir.create(d, showWarnings = FALSE); ecr <- function(df, n){ f <- file.path(d, n); utils::write.csv(df, f, row.names = FALSE, fileEncoding = "UTF-8"); f }
     base <- data.frame(code = c("Z51.1", "Z000", "Z999"), libelle = "x", verdict = c("DR requis", "sans DR (Z autonome)", "verdict jamais vu"), justification = "y")
     e_ <- function(f) tryCatch({ f(); "" }, error = function(e) conditionMessage(e)); r <- lire_z_sans_dr(ecr(base, "ok.csv")); r2 <- lire_z_sans_dr(ecr(base[3:1, ], "ordre.csv")); b3 <- base; b3$verdict[1] <- "quarantaine"
     identical(r$code, c("Z511", "Z000", "Z999")) && identical(r$action, c("DR_REQUIS", "SANS_DR", "A_ARBITRER")) && identical(attr(r, "verdicts_non_mappes")$verdict, "verdict jamais vu") &&
       grepl("^[0-9a-f]{16}$", attr(r, "empreinte")) && identical(attr(r, "empreinte"), attr(r2, "empreinte")) && !identical(attr(r, "empreinte"), attr(lire_z_sans_dr(ecr(b3, "v.csv")), "empreinte")) &&
       grepl("colonnes manquantes : verdict", e_(function() lire_z_sans_dr(ecr(base[, -3], "c.csv")))) && grepl("code dupliqué : Z000", e_(function() lire_z_sans_dr(ecr(rbind(base, base[2, ]), "d.csv")))) &&
       grepl("hors chapitre XXI", e_(function() lire_z_sans_dr(ecr(transform(base, code = c("J449", "Z000", "Z999")), "h.csv")))) && grepl("verdict vide pour Z000", e_(function() lire_z_sans_dr(ecr(transform(base, verdict = c("DR requis", "", "x")), "w.csv")))) &&
       grepl("référentiel introuvable", e_(function() lire_z_sans_dr(file.path(d, "absent.csv")))) && grepl("chapitre XVIII", e_(function() lire_symptomes_hors_r(ecr(data.frame(prefixe = "R10", libelle = "x", justification = "y"), "s.csv")))) })
ok("définitions du brief : SYMPTÔME = chapitre XVIII ou préfixe de symptomes_hors_r.csv (M54.5 lombalgie) ; exception R52.1 et ses extensions = MALADIE VALIDE ; MALADIE VALIDE = chapitres I à XIX hors symptômes (ni Z, ni V-Y, ni U, ni NA)",
   identical(est_symptome(c("R104", "R53", "M545", "M2550", "R521", "R5210", "R520", "C189", "Z511", NA), px_sy, ex_mv), c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE)) &&
     identical(est_maladie_valide(c("C189", "T781", "A46", "R5210", "R104", "M545", "M511", "Z853", "W19", "U071", NA, ""), px_sy, ex_mv), c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE)) &&
     identical(est_symptome("M545"), FALSE) && identical(est_maladie_valide("M545"), TRUE) && identical(est_symptome("R5210", px_sy), TRUE) && identical(est_maladie_valide("R5210", px_sy), FALSE))
ok("complément — LISTES EN RÉFÉRENTIEL, pas en dur : z_admis_en_dr.csv (Z80, Z85, Z8670, Z88, Z901, Z910, Z94 — formes ATIH sans point, un préfixe = le code et ses subdivisions) et symptomes_maladie_valide.csv (R521) déclarés en config (chemins + versions), versionnés, lus et validés ; lire_doctrine_z rend le lot des quatre référentiels et sa trace (version + empreinte par fichier) ; la règle SUIT le CSV (un Z retiré de la liste n'est plus admis, une exception retirée redevient symptôme) ; plus aucune liste en dur dans helpers.R ; erreurs explicites",
   { d <- file.path(tempdir(), "z_listes"); dir.create(d, showWarnings = FALSE); ecr <- function(df, n){ f <- file.path(d, n); utils::write.csv(df, f, row.names = FALSE, fileEncoding = "UTF-8"); f }
     e_ <- function(f) tryCatch({ f(); "" }, error = function(e) conditionMessage(e)); px <- function(v) data.frame(prefixe = v, libelle = "x", justification = "y")
     ch2 <- CHEMINS_DOCTRINE_Z; ch2[["z_admis_en_dr"]] <- ecr(px(c("Z85", "Z90.1")), "za.csv"); ch2[["symptomes_maladie_valide"]] <- ecr(px("R07"), "mv.csv"); doc2 <- lire_doctrine_z(ch2)
     r1 <- construire_mdp_diag2(c("Z511", "Z511", "Z511", "Z511"), c("Z940", "Z853", "R5210", "R074"), doc_z); r2 <- construire_mdp_diag2(c("Z511", "Z511", "Z511", "Z511"), c("Z940", "Z853", "R5210", "R074"), doc2)
     ch3 <- CHEMINS_DOCTRINE_Z; ch3[["symptomes_maladie_valide"]] <- ecr(px("C18"), "mv2.csv"); src <- paste(readLines(file.path(racine, "helpers.R"), encoding = "UTF-8"), collapse = "\n")
     identical(doc_z$z_admis_en_dr, c("Z80", "Z85", "Z8670", "Z88", "Z901", "Z910", "Z94")) && identical(ex_mv, "R521") && identical(doc_z$prefixes_symptomes, px_sy) && identical(doc_z$z_ref$action, z_ref$action) &&
       identical(names(CHEMINS_DOCTRINE_Z), REFERENTIELS_DOCTRINE_Z) && identical(names(VERSIONS_DOCTRINE_Z), REFERENTIELS_DOCTRINE_Z) && all(file.exists(CHEMINS_DOCTRINE_Z)) && all(nzchar(VERSIONS_DOCTRINE_Z)) &&
       identical(names(doc_z$trace$empreintes), REFERENTIELS_DOCTRINE_Z) && all(grepl("^[0-9a-f]{16}$", unlist(doc_z$trace$empreintes))) && identical(doc_z$trace$versions$z_admis_en_dr, VERSION_Z_ADMIS_EN_DR) && identical(doc_z$trace$empreintes$z_sans_dr, attr(z_ref, "empreinte")) &&
       !identical(doc2$trace$empreintes$z_admis_en_dr, doc_z$trace$empreintes$z_admis_en_dr) && identical(doc2$z_admis_en_dr, c("Z85", "Z901")) &&
       identical(r1$cas, c("conforme", "conforme", "conforme", "ecarte")) && identical(r2$cas, c("ecarte", "conforme", "ecarte", "conforme")) && identical(r2$motif_ecart[c(1, 3)], unname(MOTIFS_ECART_Z[c("double_z", "dr_symptome")])) &&
       !grepl("Z_ADMIS_EN_DR <-|EXCEPTION_SYMPTOME_MALADIE", src) && !grepl("\"Z8670\"|\"R521\"", src) &&
       grepl("préfixe inattendu", e_(function() lire_z_admis_en_dr(ecr(px(c("Z85", "C50")), "e1.csv")))) && grepl("préfixe dupliqué : Z85", e_(function() lire_z_admis_en_dr(ecr(px(c("Z85", "Z85")), "e2.csv")))) &&
       grepl("n'est pas un symptôme", e_(function() lire_doctrine_z(ch3))) && grepl("chemin non déclaré pour z_admis_en_dr", e_(function() lire_doctrine_z(CHEMINS_DOCTRINE_Z[1:2]))) &&
       grepl("doctrine incomplète", e_(function() construire_mdp_diag2("Z511", "C189", list(z_ref = z_ref)))) })
regle <- function(dp, dr, ...){ r <- construire_mdp_diag2(dp, dr, doc_z, ...); paste(r$mdp, r$diag2, r$requalif, r$das_obligatoire, r$cas, sep = "|") }
motif <- function(dp, dr) construire_mdp_diag2(dp, dr, doc_z)$motif_ecart
ok("règle — DP hors Z : inchangé (mdp = 'DP', diag2 = le DP), DR rempli perdu comme avant mais COMPTÉ (dr_perdu, mesure Q-a) ; DR vide = NA ou chaîne vide ; codes normalisés",
   identical(regle(c("J449", "J449", "J44.9"), c(NA, "I10", "")), rep("DP|J449|NA|NA|conforme", 3)) && identical(construire_mdp_diag2(c("J449", "J449", "Z511"), c(NA, "I10", "C189"), doc_z)$dr_perdu, c(FALSE, TRUE, FALSE)))
ok("règle — action SANS_DR : DR vide -> Z AUTONOME (mdp = le Z, diag2 VIDE) ; DR maladie valide -> gardé (mdp = le Z, diag2 = le DR) ; DR en Z admis (Z85.3) -> gardé ; DR en Z non admis -> écarté (double Z) ; DR symptôme -> écarté",
   identical(regle(c("Z000", "Z000", "Z000", "Z431", "Z940"), c(NA, "C189", "Z853", NA, "N180")), c("Z000|NA|NA|NA|z_autonome", "Z000|C189|NA|NA|conforme", "Z000|Z853|NA|NA|conforme", "Z431|NA|NA|NA|z_autonome", "Z940|N180|NA|NA|conforme")) &&
     identical(regle(c("Z000", "Z000"), c("Z720", "R104")), rep("NA|NA|NA|NA|ecarte", 2)) && identical(motif(c("Z000", "Z000"), c("Z720", "R104")), unname(MOTIFS_ECART_Z[c("double_z", "dr_symptome")])))
ok("règle — action DR_REQUIS : DR maladie valide -> conforme (mdp = le Z, diag2 = le DR ; R52.1x compte comme maladie) ; DR vide, DR symptôme du chapitre XVIII, DR symptôme hors chapitre XVIII (M54.5) -> ÉCARTÉ, motif tracé",
   identical(regle(c("Z511", "Z511"), c("C189", "R5210")), c("Z511|C189|NA|NA|conforme", "Z511|R5210|NA|NA|conforme")) && identical(regle(rep("Z511", 3), c(NA, "R53", "M545")), rep("NA|NA|NA|NA|ecarte", 3)) &&
     identical(motif(rep("Z511", 3), c(NA, "R53", "M545")), unname(MOTIFS_ECART_Z[c("dr_absent", "dr_symptome", "dr_symptome")])))
ok("règle — action REQUALIFIER : DR maladie -> la maladie prend le DP (mdp = 'DP', diag2 = le DR), requalif = le code Z d'origine ; Z35.x : le Z35.x devient DAS OBLIGATOIRE ; DR vide ou symptôme : Z03 / Z04 -> Z autonome (« suspicion infirmée »), les autres -> écarté (Z35 : paramètre z35_sans_dr_ecarte, Q122)",
   identical(regle(c("Z038", "Z350", "Z04880"), c("I10", "O244", "K359")), c("DP|I10|Z038|NA|requalifie", "DP|O244|Z350|Z350|requalifie", "DP|K359|Z04880|NA|requalifie")) &&
     identical(regle(c("Z038", "Z038", "Z040"), c(NA, "R074", "")), c("Z038|NA|NA|NA|z_autonome", "Z038|NA|NA|NA|z_autonome", "Z040|NA|NA|NA|z_autonome")) &&
     identical(regle(c("Z350", "Z359"), c(NA, "R10")), rep("NA|NA|NA|NA|ecarte", 2)) && identical(motif("Z350", NA), unname(MOTIFS_ECART_Z["requalif_sans_maladie"])) &&
     identical(regle(c("Z350", "Z038"), c(NA, NA), z35_sans_dr_ecarte = FALSE), c("Z350|NA|NA|NA|z_autonome", "Z038|NA|NA|NA|z_autonome")))
ok("règle — QUARANTAINE / A_ARBITRER : écarté quel que soit le DR, compté par motif ; verdict ambigu non mappé (Z450, Z420, Z718) = à arbitrer ; DP en Z ABSENT du référentiel = écarté, motif propre (Q126) ; aucun arbitrage en dur",
   identical(regle(c("Z712", "Z710", "Z450", "Z420", "Z718", "Z370"), c("C189", NA, "I495", "C509", NA, NA)), rep("NA|NA|NA|NA|ecarte", 6)) &&
     identical(motif(c("Z712", "Z710", "Z450", "Z370"), c("C189", NA, "I495", NA)), unname(MOTIFS_ECART_Z[c("quarantaine", "a_arbitrer", "a_arbitrer", "hors_referentiel")])) && !"Z370" %in% z_ref$code)
ok("règle — DOUBLES Z : DR dans la liste des Z admis (Z80.*, Z85.*, Z86.70, Z88.*, Z90.1, Z91.0, Z94.*) -> gardé (T5 : Z42.1 × Z85.3 / Z90.1) ; DP en Z08 / Z09 et DR en Z94 -> REQUALIFIÉ, le Z94 prend le DP (mdp = le Z94, diag2 VIDE, requalif = le Z d'origine ; cas spécifique testé AVANT la liste, Q125) ; Z51.2 × Z94 gardé (Q125) ; sinon écarté",
   identical(regle(c("Z421", "Z421", "Z511", "Z511", "Z511", "Z511", "Z511"), c("Z853", "Z901", "Z800", "Z8670", "Z880", "Z910", "Z512")), c("Z421|Z853|NA|NA|conforme", "Z421|Z901|NA|NA|conforme", "Z511|Z800|NA|NA|conforme", "Z511|Z8670|NA|NA|conforme", "Z511|Z880|NA|NA|conforme", "Z511|Z910|NA|NA|conforme", "NA|NA|NA|NA|ecarte")) &&
     identical(regle(c("Z090", "Z080", "Z512"), c("Z940", "Z944", "Z940")), c("Z940|NA|Z090|NA|requalifie", "Z944|NA|Z080|NA|requalifie", "Z512|Z940|NA|NA|conforme")) &&
     identical(regle(c("Z511", "Z511"), c("Z8671", "Z900")), rep("NA|NA|NA|NA|ecarte", 2)) && identical(motif("Z511", "Z8671"), unname(MOTIFS_ECART_Z["double_z"])))
ok("règle — DR hors champ (chapitres XX et XXII : ni maladie, ni symptôme, ni Z) -> écarté et compté (Q127) ; toute ligne reçoit une décision (cas jamais NA) ; vecteurs vides ; longueurs différentes -> stop",
   identical(regle(c("Z511", "Z000"), c("W19", "U071")), rep("NA|NA|NA|NA|ecarte", 2)) && identical(motif("Z511", "W19"), unname(MOTIFS_ECART_Z["dr_hors_champ"])) && nrow(construire_mdp_diag2(character(0), character(0), doc_z)) == 0 &&
     grepl("longueurs différentes", tryCatch({ construire_mdp_diag2("Z511", c("C189", "I10"), doc_z); "" }, error = function(e) conditionMessage(e))) &&
     { g <- expand.grid(dp = c(z_ref$code, "J449", "Z370", NA), dr = c(NA, "", "C189", "R104", "M545", "R5210", "Z853", "Z940", "Z720", "W19"), stringsAsFactors = FALSE); r <- construire_mdp_diag2(g$dp, g$dr, doc_z)
       !anyNA(r$cas) && all(r$cas %in% c("conforme", "z_autonome", "requalifie", "ecarte")) && all(is.na(r$motif_ecart) == (r$cas != "ecarte")) && all(is.na(r$mdp) == (r$cas == "ecarte")) && all(is.na(r$diag2[r$cas == "z_autonome"])) && all(!is.na(r$requalif[r$cas == "requalifie"])) &&
         all(startsWith(r$das_obligatoire[!is.na(r$das_obligatoire)], "Z35") | r$action[!is.na(r$das_obligatoire)] == "Z_IMPOSE_DAS") && !any(r$cas[r$action %in% c("Z_IMPOSE", "Z_IMPOSE_DAS")] == "requalifie") })
# ---- §32 — action Z_IMPOSE (guide méthodologique, règle D3) et version 2 du référentiel (arbitrages des 25 et 28/12) ----
ok("§32, v2 de z_sans_dr.csv — verdicts EXACTS des décisions du doc de revue : Z04800, Z04801, Z015 = « Z imposé (guide D3) » -> Z_IMPOSE ; Z04802 = « Z imposé (guide D3) — affection en DAS » -> Z_IMPOSE_DAS ; les 26 codes Z11 / Z12 / Z13 (et eux seuls) = « quarantaine (dépistage = collectivités … guide, N.B. du 1.1.3) » -> QUARANTAINE ; justifications citant le guide ; TOUT LE RESTE inchangé : Z03 toujours REQUALIFIER, Z040 à Z046 et Z04880 aussi, Z80 toujours Z autonomes (D4), quarantaines existantes en l'état ; version déclarée INCRÉMENTÉE (la clé doctrine_z des magasins change)",
   { v <- function(cd) z_ref$verdict[match(cd, z_ref$code)]; a <- function(cd) z_ref$action[match(cd, z_ref$code)]; dep <- grepl("^Z1[123]", z_ref$code); vq <- "quarantaine (dépistage = collectivités ; ne s'emploie pas pour un problème personnel de santé — guide, N.B. du 1.1.3)"
     identical(v(c("Z04800", "Z04801", "Z015")), rep("Z imposé (guide D3)", 3)) && identical(a(c("Z04800", "Z04801", "Z015")), rep("Z_IMPOSE", 3)) && identical(v("Z04802"), "Z imposé (guide D3) — affection en DAS") && identical(a("Z04802"), "Z_IMPOSE_DAS") &&
       sum(dep) == 26 && all(z_ref$verdict[dep] == vq) && identical(z_ref$code[z_ref$verdict == vq], z_ref$code[dep]) && all(z_ref$action[dep] == "QUARANTAINE") && all(grepl("guide méthodologique", z_ref$justification[dep | z_ref$code %in% c("Z04800", "Z04801", "Z015", "Z04802")])) &&
       all(grepl("règle D3", z_ref$justification[z_ref$code %in% c("Z04800", "Z04801", "Z015", "Z04802")])) && all(a(z_ref$code[grepl("^Z03", z_ref$code)]) == "REQUALIFIER") && all(a(c("Z040", "Z041", "Z046", "Z04880")) == "REQUALIFIER") &&
       all(a(z_ref$code[grepl("^Z80", z_ref$code)]) == "SANS_DR") && identical(a(c("Z718", "Z298", "Z299", "Z712")), c("A_ARBITRER", "QUARANTAINE", "QUARANTAINE", "QUARANTAINE")) && sum(z_ref$action %in% c("Z_IMPOSE", "Z_IMPOSE_DAS")) == 4 &&
       VERSION_Z_SANS_DR != "2026-12" && grepl(VERSION_Z_SANS_DR, signature_doctrine_z(doc_z), fixed = TRUE) })
ok("§32, Z_IMPOSE standard (Z04801 polysomnographie ; de même Z04800, Z015) — les QUATRE sorts : DR maladie -> le Z garde le mdp, la maladie en diag2 ; DR SYMPTÔME (ronflements R06.83, lombalgie M54.5) -> gardé AUSSI, le symptôme en diag2 (exception propre à cette action : partout ailleurs un DR symptôme écarte) ; DR vide -> Z autonome, GARDÉ ; DR en Z -> règle des doubles Z : antécédent Z80 admis (D4), Z72 non admis écarté ; DR hors champ écarté ; JAMAIS requalifié (requalif toujours vide)",
   { g <- construire_mdp_diag2(rep(c("Z04801", "Z04800", "Z015"), each = 8), rep(c(NA, "", "G473", "R0683", "M545", "Z803", "Z720", "W19"), 3), doc_z)
     identical(regle(rep("Z04801", 4), c("G473", "R0683", NA, "Z803")), c("Z04801|G473|NA|NA|conforme", "Z04801|R0683|NA|NA|conforme", "Z04801|NA|NA|NA|z_autonome", "Z04801|Z803|NA|NA|conforme")) &&
       identical(regle(c("Z04801", "Z04800", "Z015"), c("M545", "G409", "R21")), c("Z04801|M545|NA|NA|conforme", "Z04800|G409|NA|NA|conforme", "Z015|R21|NA|NA|conforme")) &&
       identical(regle(rep("Z04801", 2), c("Z720", "W19")), rep("NA|NA|NA|NA|ecarte", 2)) && identical(motif(rep("Z04801", 2), c("Z720", "W19")), unname(MOTIFS_ECART_Z[c("double_z", "dr_hors_champ")])) &&
       identical(g$cas, rep(c("z_autonome", "z_autonome", "conforme", "conforme", "conforme", "conforme", "ecarte", "ecarte"), 3)) && all(is.na(g$requalif)) && all(is.na(g$das_obligatoire)) && all(g$action == "Z_IMPOSE") && !any(g$cas == "requalifie") &&
       identical(regle("Z511", "R0683"), "NA|NA|NA|NA|ecarte") && identical(regle("Z000", "R0683"), "NA|NA|NA|NA|ecarte") })
ok("§32, Z_IMPOSE « affection en DAS » (Z04802 bilan préopératoire) : mdp = le Z, TOUJOURS ; diag2 TOUJOURS VIDE ; tout DR — maladie valide ou symptôme — devient un DAS du séjour par la mécanique das_obligatoire : ajouté s'il n'y est pas, DÉDUPLIQUÉ s'il y figure déjà, validé contre le kit avec repli vers l'ancêtre codable (§28), non ajouté et compté faute d'ancêtre ; DR vide -> Z autonome, gardé ; jamais requalifié ; DR en Z : cas non prévu par la règle D3 -> écarté, motif propre (Q163)",
   { d <- tibble::tibble(diagnostic_associes = c("I10 E785", "I10 E785", "I10 N390", "I10", "I10", "I10"), nb_das = c(2L, 2L, 2L, 1L, 1L, 1L), dp = "Z04802", dr = c("N390", "R104", "N390", NA, "N3900", "K359"))
     r <- construire_mdp_diag2(d$dp, d$dr, doc_z); d$das_obligatoire <- r$das_obligatoire; ik_d <- list(dp_ok = "Z04802", das_ok = c("I10", "E785", "N390", "R104")); a <- appliquer_das_obligatoire(d, ik_d)
     identical(regle(rep("Z04802", 3), c("N390", "R104", NA)), c("Z04802|NA|NA|N390|z_autonome", "Z04802|NA|NA|R104|z_autonome", "Z04802|NA|NA|NA|z_autonome")) && all(r$cas == "z_autonome") && all(is.na(r$diag2)) && all(r$mdp == "Z04802") && all(is.na(r$requalif)) && all(r$action == "Z_IMPOSE_DAS") &&
       identical(a$df$diagnostic_associes, c("I10 E785 N390", "I10 E785 R104", "I10 N390", "I10", "I10 N390", "I10")) && identical(a$df$nb_das, c(3L, 3L, 2L, 1L, 2L, 1L)) && identical(a$df$das_obligatoire, c("N390", "R104", "N390", NA, "N390", NA)) &&
       a$n_deja_presents == 1 && a$n_ajouts == 3 && a$n_replies == 1 && a$n_sans_repli == 1 && controle_das_obligatoire(a$df)$manquants == 0 &&
       identical(regle(rep("Z04802", 2), c("Z803", "Z720")), rep("NA|NA|NA|NA|ecarte", 2)) && identical(motif(rep("Z04802", 2), c("Z803", "Z720")), rep(MOTIFS_ECART_Z[["z_impose_das_dr_z"]], 2)) && identical(motif("Z04802", "W19"), MOTIFS_ECART_Z[["dr_hors_champ"]]) })
ok("§32 — typologie INCHANGÉE, classe « Séance polysomno » CONSERVÉE : sous Z_IMPOSE le Z04801 reste dans mdp quel que soit le DR (maladie, symptôme, antécédent Z80, vide), et la règle des séances lit le mdp (Q145) ; le méta du livrable prévient que diag2 peut porter un SYMPTÔME sur ces lignes ; das_obligatoire documente l'affection d'un bilan préopératoire",
   { r <- construire_mdp_diag2(rep("Z04801", 4), c("G473", "R0683", "Z803", NA), doc_z); x <- tibble::tibble(ghm2 = "28Z07Z", diag2 = r$diag2, mdp = r$mdp, age = "ge_18", mode_hospit = "HC")
     identical(typologie_sejour(x, typo, duree_defaut = 3)$DPEC, rep("Séance polysomno", 4)) && grepl("diag2 peut porter un SYMPTÔME", NOTE_DIAG2_NULLABLE) && grepl("Z04802", NOTES_COLONNES_REGLE_Z$das_obligatoire) && grepl("Z04802", NOTE_DIAG2_NULLABLE) })
ok("effectifs_regle_z : par cas (conformes / Z autonomes / requalifiés / écartés), écartés par motif et par code DP, compteur Q-a (DP hors Z à DR rempli), pondération ; sur le seul motif de la base fictive (Z511 + C189) la nouvelle règle rend EXACTEMENT l'ancienne (aucune fixture ne bougerait)",
   { dp <- c("J449", "J449", "Z000", "Z511", "Z511", "Z038", "Z712", "Z712"); dr <- c(NA, "I10", NA, "C189", NA, "I10", NA, NA); r <- construire_mdp_diag2(dp, dr, doc_z); e <- effectifs_regle_z(r, dp); ew <- effectifs_regle_z(r, dp, poids = c(10, 1, 1, 1, 1, 1, 1, 5))
     anc <- function(dp, dr) paste(ifelse(is.na(dr), "DP", ifelse(substr(dp, 1, 1) == "Z", dp, "DP")), ifelse(is.na(dr), dp, ifelse(substr(dp, 1, 1) == "Z", dr, dp)))
     identical(unname(e$par_cas), c(3, 1, 1, 3)) && e$total == 8 && e$conformes_dont_dp_en_z == 1 && e$dr_perdu == 1 && identical(names(e$ecartes_par_motif)[1], unname(MOTIFS_ECART_Z["quarantaine"])) && e$ecartes_par_motif[[1]] == 2 &&
       e$ecartes_par_code$n[e$ecartes_par_code$dp == "Z712"] == 2 && ew$total == 21 && ew$par_cas[["conforme"]] == 12 && ew$par_cas[["ecarte"]] == 7 &&
       { r0 <- construire_mdp_diag2(c("Z511", "J449", "E6690"), c("C189", NA, NA), doc_z); identical(paste(r0$mdp, r0$diag2), anc(c("Z511", "J449", "E6690"), c("C189", NA, NA))) } })

cat("\n# §29 — branchement et arbitrages du 2026-12-24 : Q3 (écart à l'extraction), Q1 (Z posé à la sélection), Q2 (tenue d'habillage)\n")
qz <- doc_z$z_ref$code[doc_z$z_ref$action == "QUARANTAINE"][1:2]; mq <- unname(MOTIFS_ECART_Z["quarantaine"])
cz <- tibble::tibble(dp = c("J449", "Z511", "Z511", qz[1], qz[1], qz[2], "Z000", "Z038", "Z350"), dr = c("I10", "C189", NA, NA, "", NA, NA, "K359", "O244"), n = c(5, 4, 3, 2, 1, 9, 7, 6, 8))
dz <- decisions_regle_z(cz, doc_z); tz <- dz$table; mz <- meta_effectifs_regle_z(dz$effectifs)
ok("Q3 — decisions_regle_z : table de décision des seuls DP en Z, clé (dp, dr_cle) sans NA ni doublon (DR NULL et DR vide : même clé) ; gardé / écarté par couple ; requalifié Z35 (mdp = DP, diag2 = la maladie, requalif et das_obligatoire = le Z35), requalifié Z03 (sans DAS obligatoire), Z autonome (mdp = le Z, diag2 vide) ; colonnes manquantes -> arrêt",
   nrow(tz) == 7 && !"J449" %in% tz$dp && !anyNA(tz$dr_cle) && !any(duplicated(tz[, c("dp", "dr_cle")])) &&
     identical(tz$regle_garde[match(c("Z511|C189", "Z511|", paste0(qz, "|"), "Z000|", "Z038|K359", "Z350|O244"), paste(tz$dp, tz$dr_cle, sep = "|"))], c(1L, 0L, 0L, 0L, 1L, 1L, 1L)) &&
     { r <- tz[tz$dp == "Z350", ]; r$mdp_z == MDP_SANS_CODE && r$diag2_z == "O244" && r$requalif == "Z350" && r$das_obligatoire == "Z350" } &&
     { r <- tz[tz$dp == "Z038", ]; r$mdp_z == MDP_SANS_CODE && r$diag2_z == "K359" && r$requalif == "Z038" && is.na(r$das_obligatoire) } &&
     { r <- tz[tz$dp == "Z000", ]; r$mdp_z == "Z000" && is.na(r$diag2_z) && is.na(r$requalif) } &&
     grepl("colonnes manquantes : n", e_(function() decisions_regle_z(cz[, c("dp", "dr")], doc_z))))
ok("Q3 — méta d'extraction : comptes EXACTS par cas, par motif et par MOTIF × CODE DP, pondérés par les effectifs des couples ; motifs et codes TRIÉS PAR VOLUME décroissant (liste de travail du DIM) ; compteur Q-a ; aucun seuil au méta interne (un effectif de 3 y figure tel quel) ; lignes de console",
   mz$sejours == 45 && mz$conformes == 9 && mz$conformes_dont_dp_en_z == 4 && mz$z_autonomes == 7 && mz$requalifies == 14 && mz$ecartes == 15 && mz$dp_hors_z_avec_dr_perdu == 5 &&
     identical(unname(unlist(mz$ecartes_par_motif)), c(12, 3)) && identical(names(mz$ecartes_par_motif)[1], mq) && identical(names(mz$ecartes_par_code), names(mz$ecartes_par_motif)) &&
     identical(mz$ecartes_par_code[[mq]], stats::setNames(list(9, 3), c(qz[2], qz[1]))) && identical(mz$ecartes_par_code[[2]], list(Z511 = 3)) && sum(unlist(mz$ecartes_par_code)) == mz$ecartes &&
     { l <- lignes_effectifs_regle_z("26", dz$effectifs); length(l) == 2 && grepl("2026 : 45 séjours ; conformes = 9 \\(dont DP en Z = 4\\) ; Z autonomes = 7 ; requalifiés = 14 ; ÉCARTÉS = 15 ; .* = 5$", l[1]) && grepl("écartés par motif", l[2]) })
# Q1 — deux séjours fictifs de la MÊME strate, Z différents : deux lignes, deux groupes de quota, deux empreintes
ik_z <- list(dp_ok = c("J449", "Z431", "Z940"), das_ok = c("E785", "I10", "Z350"))
pv <- tibble::tibble(mode_hospit = "HC", sexe = c("1", "1", "2"), cage = "[60-70[", ghm2 = "23M201", diag2 = c("J449", NA, NA), duree = 1L, nb = c(40, 10, 6))
rz <- tibble::tibble(branche = c("court", "court", "court", "long"), mode_hospit = "HC", sexe = "1", age = "ge_18", cage = "[60-70[", racine = "23M20", ghm2 = "23M201", duree = c(1L, 1L, 1L, NA), mdp = c("Z431", "Z940", "Z999", "Z768"), n = c(30, 10, 60, 5))
pz <- poser_z_autonomes(pv, rz, "court", ik_z, col_poids = "nb"); pz0 <- poser_z_autonomes(pv, rz, "court", NULL, col_poids = "nb")
ok("Q1 — poser_z_autonomes : le profil sans diag2 est éclaté en UNE ligne par code Z de sa strate (ref_z_autonomes de SA branche), poids réparti au prorata des effectifs réels ; mdp_pose = dp_quota = le Z, diag2 reste vide ; profil à diag2 intact (dp_quota = diag2) ; un Z NON CODABLE au kit n'est JAMAIS posé (listé) ; profil sans aucun Z connu : non sélectionnable (compté) ; référence sans ses colonnes -> arrêt nommant FORCER_REFS",
   identical(pz$d$mdp_pose, c(NA, "Z431", "Z940")) && identical(pz$d$dp_quota, c("J449", "Z431", "Z940")) && identical(pz$d$diag2, c("J449", NA, NA)) && isTRUE(all.equal(pz$d$nb, c(40, 7.5, 2.5))) && identical(names(pz$d), c(names(pv), "mdp_pose", "dp_quota")) &&
     pz$n_profils == 2 && pz$n_sans_z == 1 && identical(pz$codes, c("Z431", "Z940")) && identical(pz$codes_hors_kit, "Z999") && !"Z999" %in% pz$d$mdp_pose && !"Z768" %in% pz0$d$mdp_pose &&
     identical(pz0$d$mdp_pose, c(NA, "Z431", "Z940", "Z999")) && isTRUE(all.equal(pz0$d$nb, c(40, 3, 1, 6))) && isTRUE(all.equal(sum(pz0$d$nb[-1]), 10)) &&
     { p1 <- poser_z_autonomes(pv[1, ], rz, "court", ik_z, col_poids = "nb"); p1$n_profils == 0 && is.na(p1$d$mdp_pose) && p1$d$dp_quota == "J449" } &&
     grepl("FORCER_REFS", e_(function() poser_z_autonomes(pv, rz[, setdiff(names(rz), "n")], "court", ik_z, col_poids = "nb"))) &&
     grepl("codes? Z posé|code Z posé", texte_z_autonomes(pz)) && grepl("Z999", texte_z_autonomes(pz)) && grepl("non sélectionnables", texte_z_autonomes(pz)))
cat_z <- tibble::tibble(diag2 = c("J449", "J449", NA), ghm2 = "23M201", racine = "23M20", type_unite = "HC", poids = c(5, 3, 8), cage = "[60-70[", age = "ge_18", sexe = "1", mode_hospit = "HC", DPEC = "x", diagnostic_associes = c("I10", "E785", "I10"))
pl <- poser_z_autonomes(cat_z, rz[c(1, 2), ] |> dplyr::mutate(branche = "long", duree = NA_integer_, n = c(3, 1)), "long", ik_z)
set.seed(1); rq <- selection_quota_dp_fixe_lettre(pl$d, X = 4L, k = 1L, col_dp = "dp_quota")
ok("Q1 — quota PAR CODE Z : à la sélection chaque code Z posé est un DP à part entière (un groupe de quota par Z, X variantes chacun, comme le DP J449) ; les deux scénarios restent sans diag2",
   identical(sort(rq$stats$dp), c("J449", "Z431", "Z940")) && all(rq$stats$X_dp == 4) && all(rq$stats$variantes == 4) && isTRUE(all.equal(pl$d$poids[!is.na(pl$d$mdp_pose)], c(6, 2))) &&
     identical(sort(rq$selection$mdp_pose[is.na(rq$selection$diag2)]), c("Z431", "Z940")) && sum(rq$selection$n_var) == 12)
ok("Q1 — empreinte anti-doublon : hash_das d'un Z autonome = hash(code Z + DAS triés) — deux Z, mêmes DAS : deux empreintes (valeurs FIGÉES, calculées à part : sha256 de « mdp:<Z>|<DAS triés> ») ; sans mdp posé (NULL, NA, vide) la recette est INCHANGÉE (valeur figée du sha256 de « E785 I10 ») ; variantes d'un id_profil partagé : plages disjointes",
   identical(hash_das_de("I10 E785"), "2fecf145309ac0f0") && identical(hash_das_de(c("I10 E785", "E785 I10"), c("Z431", "Z940")), c("04a5b441035f06c4", "1369e46b6704f4b8")) &&
     identical(hash_das_de(c("I10 E785", "I10 E785"), c(NA, "")), rep("2fecf145309ac0f0", 2)) && identical(hash_das_de("I10 E785", NULL), "2fecf145309ac0f0") &&
     { p <- decaler_variantes_partagees(tibble::tibble(id_profil = c("a", "a", "b"), variante_debut = c(1L, 1L, 5L), nb_tirages = c(3, 2, 4)), "nb_tirages")
       identical(p$variante_debut, c(1L, 4L, 5L)) && !any(duplicated(unlist(Map(function(i, d, n) paste(i, d + seq_len(n) - 1L), p$id_profil, p$variante_debut, p$nb_tirages)))) } &&
     { d <- tibble::tibble(diag2 = c(NA, NA, "J449"), mdp = c("Z431", "Z940", "DP"), diagnostic_associes = "I10 E785 Z350", hash_das = c("04a5b441035f06c4", NA, "2fecf145309ac0f0"))   # registre : hash porté gardé (jamais recalculé sur les DAS livrés) ; absent -> recalcul étendu au Z
       identical(hash_das_tire(d), c("04a5b441035f06c4", hash_das_de("I10 E785 Z350", "Z940"), "2fecf145309ac0f0")) && identical(hash_das_tire(d[3, c("diag2", "diagnostic_associes")]), hash_das_de("I10 E785 Z350")) })
v_z <- tibble::tibble(mode_hospit = "HC", mode_entree = c("8", "7", "8", "6"), mode_sortie = "8", sexe = "1", cage = "[60-70[", ghm2 = "23M201", diag2 = c(NA, NA, "O244", "O244"), duree = 1L, mdp = c("Z431", "Z940", "DP", "DP"), type_unite = "HC",
                      requalif = c(NA, NA, NA, "Z350"), das_obligatoire = c(NA, NA, NA, "Z350"), n = c(1, 1000, 3, 1))
d_z <- tibble::tibble(mode_hospit = "HC", sexe = "1", cage = "[60-70[", ghm2 = "23M201", diag2 = NA_character_, duree = 1L, variante = 1:2, mdp_pose = c("Z431", "Z940"), diagnostic_associes = "I10 E785", nb_das = 2L)
hab_z <- function(d, seed, ...){ set.seed(seed); habiller_admin(d, v_z, list(PIVOTS_COURTS), COLS_ADMIN_COURTS, 1L, 1L, "courts", ...) }
ok("Q1 — habillage : les tenues candidates sont FILTRÉES sur le mdp déjà posé — la tenue du Z940 (poids 1 000) n'habille JAMAIS le scénario Z431 (poids 1), sur 30 graines ; mdp = le Z posé, diag2 vide, colonne interne mdp_pose retirée ; scénario sans diag2 et sans mdp posé -> arrêt ; Z posé sans aucune tenue -> arrêt (jamais de tenue d'un autre Z)",
   all(vapply(1:30, function(g){ h <- hab_z(d_z, g); identical(h$mdp, c("Z431", "Z940")) && identical(h$mode_entree, c("8", "7")) && all(is.na(h$diag2)) && !"mdp_pose" %in% names(h) && all(is.na(h$requalif)) && identical(h$diagnostic_associes, d_z$diagnostic_associes) }, logical(1))) &&
     grepl("sans mdp posé", e_(function() hab_z(d_z[, setdiff(names(d_z), "mdp_pose")], 1))) && grepl("AUCUN niveau de repli", e_(function() hab_z(dplyr::mutate(d_z[1, ], mdp_pose = "Z038"), 1))))
d_o <- tibble::tibble(mode_hospit = "HC", sexe = "1", cage = "[60-70[", ghm2 = "23M201", diag2 = "O244", duree = 1L, variante = 1:4000, diagnostic_associes = "I10 E785", nb_das = 2L, hash_das = hash_das_de("I10 E785"))
h_o <- hab_z(d_o, 29); rq_o <- !is.na(h_o$requalif)
ok("Q2 — requalif et das_obligatoire sont tirés AVEC la tenue, au poids réel : la part de requalifiés de la fixture (1 séjour sur 4) est retrouvée dans les scénarios sous graine (25 % ± 3 points sur 4 000) ; Z35 ajouté aux DAS à l'habillage -> présent au livrable, nb_das incrémenté (2 -> 3), hash_das INCHANGÉ (valeur figée du tirage, différente du hash des DAS livrés) ; tenue non requalifiée : DAS, nb_das et hash intacts ; contrôle du livrable : tout das_obligatoire figure dans diagnostic_associes",
   abs(mean(rq_o) - 0.25) < 0.03 && all(h_o$das_obligatoire[rq_o] == "Z350") && all(h_o$requalif[rq_o] == "Z350") && all(h_o$mode_entree[rq_o] == "6") && all(h_o$diagnostic_associes[rq_o] == "I10 E785 Z350") && all(h_o$nb_das[rq_o] == 3L) && is.integer(h_o$nb_das) &&
     all(h_o$hash_das == "2fecf145309ac0f0") && all(hash_das_de(h_o$diagnostic_associes[rq_o]) != "2fecf145309ac0f0") && all(h_o$diagnostic_associes[!rq_o] == "I10 E785") && all(h_o$nb_das[!rq_o] == 2L) && all(is.na(h_o$das_obligatoire[!rq_o])) &&
     controle_das_obligatoire(h_o)$manquants == 0 && controle_das_obligatoire(h_o)$lignes == sum(rq_o) &&
     { h_n <- hab_z(d_o, 29, das_obligatoires = FALSE); identical(h_n$requalif, h_o$requalif) && all(h_n$diagnostic_associes == "I10 E785") && controle_das_obligatoire(h_n)$manquants == sum(rq_o) } &&
     controle_das_obligatoire(d_o)$lignes == 0 && controle_das_obligatoire(d_o)$manquants == 0)
ok("Q2 — appliquer_das_obligatoire (mécanique générique) : code ajouté en queue s'il manque, jamais dupliqué s'il est déjà tiré, plusieurs codes possibles (séparés par une espace), nb_das recalculé ; kit fourni : un code obligatoire non admis en DAS n'est pas ajouté (compté) ; sans colonne ou sans ligne concernée : rien",
   { d <- tibble::tibble(diagnostic_associes = c("I10", "Z350 I10", "I10", "E785"), das_obligatoire = c("Z350", "Z350", NA, "Z350 Z351"), nb_das = c(1L, 2L, 1L, 1L)); a <- appliquer_das_obligatoire(d); ak <- appliquer_das_obligatoire(d, ik_z)
     identical(a$df$diagnostic_associes, c("I10 Z350", "Z350 I10", "I10", "E785 Z350 Z351")) && identical(a$df$nb_das, c(2L, 2L, 1L, 3L)) && a$n_lignes == 3 && a$n_ajouts == 3 && a$n_deja_presents == 1 && a$n_hors_kit == 0 && identical(a$codes, c(Z350 = 2L, Z351 = 1L)) &&
       identical(ak$df$diagnostic_associes, c("I10 Z350", "Z350 I10", "I10", "E785 Z350")) && ak$n_hors_kit == 1 && ak$n_ajouts == 2 && identical(appliquer_das_obligatoire(d[, 1])$df, d[, 1]) && appliquer_das_obligatoire(d[3, ])$n_lignes == 0 })
ok("Q2 / Q141 actée (§30) — dictionnaire des colonnes : requalif en famille AUDIT (provenance de fabrication ; jamais dans un prompt de génération : note au méta), plus en traçabilité ; das_obligatoire avec l'habillage (mécanique générique, note au méta) ; ni l'une ni l'autre dans les pivots ni dans les recettes d'identifiants",
   "requalif" %in% FAMILLES_COLONNES$audit && !"requalif" %in% FAMILLES_COLONNES$tracabilite && grepl("AUDIT", NOTES_COLONNES_REGLE_Z$requalif) && !"requalif" %in% FAMILLES_COLONNES$habillage_admin && "das_obligatoire" %in% FAMILLES_COLONNES$habillage_admin && !any(COLS_REGLE_Z %in% c(PIVOTS_LONGS, PIVOTS_COURTS)) &&
     grepl("JAMAIS", NOTES_COLONNES_REGLE_Z$requalif) && grepl("prompt", NOTES_COLONNES_REGLE_Z$requalif) && grepl("générique", NOTES_COLONNES_REGLE_Z$das_obligatoire) && identical(names(NOTES_COLONNES_REGLE_Z), COLS_REGLE_Z))

# ---- §30 — arbitrages du 2026-12-25 sur le compte rendu §29 (Q139 à Q146) ----
cat("\n# §30 : arbitrages du 2026-12-25 (Q140, Q142, Q145, Q146)\n")
ok("Q142 actée — le DAS obligatoire se valide contre le kit AVANT ajout : admis -> ajouté tel quel ; non admis -> REPLI vers l'ancêtre codable (règle du §28), c'est l'ancêtre qui est imposé (ajouté une seule fois, jamais dupliqué s'il est déjà tiré) et la colonne das_obligatoire porte le code réellement imposé ; SANS ancêtre codable -> non ajouté, COMPTÉ, colonne vidée ; nb_das recalculé ; le contrôle du livrable « tout das_obligatoire figure dans les DAS » reste vert ; sans kit : comportement d'avant",
   { d <- tibble::tibble(diagnostic_associes = c("I10", "I10 Z350", "I10", "E785", "I10"), das_obligatoire = c("Z3500", "Z3501", "Z359", "Z350 Z3502 Z359", NA), nb_das = c(1L, 2L, 1L, 1L, 1L))
     a <- appliquer_das_obligatoire(d, ik_z); s0 <- appliquer_das_obligatoire(d)
     identical(a$df$diagnostic_associes, c("I10 Z350", "I10 Z350", "I10", "E785 Z350", "I10")) && identical(a$df$das_obligatoire, c("Z350", "Z350", NA, "Z350", NA)) && identical(a$df$nb_das, c(2L, 2L, 1L, 2L, 1L)) &&
       a$n_lignes == 4 && a$n_hors_kit == 5 && a$n_replies == 3 && a$n_sans_repli == 2 && a$n_ajouts == 2 && a$n_deja_presents == 1 && identical(a$codes, c(Z350 = 2L)) &&
       identical(a$replis$repli[match(c("Z3500", "Z3501", "Z3502", "Z359"), a$replis$code)], c("Z350", "Z350", "Z350", NA)) && a$replis$n[a$replis$code == "Z359"] == 2L &&
       controle_das_obligatoire(a$df)$manquants == 0 && controle_das_obligatoire(a$df)$lignes == 3 && grepl("repliés vers l'ancêtre codable = 3 ; SANS repli, non ajoutés = 2", texte_das_obligatoire_kit(a)) && length(texte_das_obligatoire_kit(s0)) == 0 &&
       identical(s0$df$diagnostic_associes, c("I10 Z3500", "I10 Z350 Z3501", "I10 Z359", "E785 Z350 Z3502 Z359", "I10")) && identical(s0$df$das_obligatoire, d$das_obligatoire) && s0$n_hors_kit == 0 })
ok("Q142 actée — à l'habillage : le kit est passé à habiller_admin (ik) ; un Z35 non admis en DAS et sans ancêtre codable n'est PAS ajouté (das_obligatoire vidé, requalif gardé : le code d'origine reste lisible), compté sur la console ; hash_das inchangé",
   { ik_s <- list(dp_ok = ik_z$dp_ok, das_ok = c("E785", "I10")); o <- utils::capture.output(h <- { set.seed(29); habiller_admin(d_o[1:200, ], v_z, niveaux = list(PIVOTS_COURTS), cols_apport = COLS_ADMIN_COURTS, nb_variantes = 1L, etiquette = "courts", ik = ik_s) })
     rq <- !is.na(h$requalif); any(rq) && all(h$requalif[rq] == "Z350") && all(is.na(h$das_obligatoire)) && all(h$diagnostic_associes == "I10 E785") && all(h$nb_das == 2L) && all(h$hash_das == "2fecf145309ac0f0") &&
       any(grepl("DAS obligatoires \\(courts\\) : " %+% sum(rq) %+% " code\\(s\\) non admis en DAS au kit — repliés vers l'ancêtre codable = 0 ; SANS repli, non ajoutés = " %+% sum(rq), o)) && controle_das_obligatoire(h)$manquants == 0 })
ok("Q145 actée — typologie : les règles qui visent un code Z lisent le mdp quand il PORTE un code, diag2 sinon. NOUVELLE génération : Z511 + cancer (mdp = Z511, diag2 = C189) adulte -> « Séance chimiothérapie simple adulte », enfant -> « Séances simples » ; Z autonome (mdp ou mdp_pose = Z04801, diag2 vide) -> « Séance polysomno » ; ANCIENNE génération : mdp = 'DP' (ou absent, ou vide), diag2 = le Z -> mêmes classes qu'avant ; mdp = 'DP' et diag2 = maladie -> « Séances simples » ; hors CMD 28 : rien ne change ; un requalifié (mdp = 'DP', requalif = Z04801) n'est PAS une séance polysomno (la règle lit mdp / diag2, pas requalif)",
   { ty <- function(...) typologie_sejour(tibble::tibble(...), typo, duree_defaut = 3)$DPEC; g <- "28Z07Z"
     identical(ty(ghm2 = g, diag2 = "C189", mdp = "Z511", age = c("ge_18", "lt_18"), mode_hospit = "HC"), c("Séance chimiothérapie simple adulte", "Séances simples")) &&
       identical(ty(ghm2 = g, diag2 = NA_character_, mdp = c("Z04801", "Z431"), age = "ge_18", mode_hospit = "HC"), c("Séance polysomno", "Séances simples")) &&
       identical(ty(ghm2 = g, diag2 = NA_character_, mdp_pose = c("Z04801", "Z511", NA), age = "ge_18", mode_hospit = "HC"), c("Séance polysomno", "Séance chimiothérapie simple adulte", "Séances simples")) &&
       identical(ty(ghm2 = g, diag2 = c("Z511", "Z04801", "C189"), mdp = c("DP", NA, ""), age = "ge_18", mode_hospit = "HC"), c("Séance chimiothérapie simple adulte", "Séance polysomno", "Séances simples")) &&
       identical(ty(ghm2 = g, diag2 = c("Z511", "Z04801"), age = "ge_18", mode_hospit = "HC"), c("Séance chimiothérapie simple adulte", "Séance polysomno")) &&
       identical(ty(ghm2 = g, diag2 = "G473", mdp = "DP", requalif = "Z04801", age = "ge_18", mode_hospit = "HC"), "Séances simples") &&
       identical(ty(ghm2 = g, diag2 = "Z511", mdp = "Z04801", mdp_pose = "Z511", age = "ge_18", mode_hospit = "HC"), "Séance polysomno") &&
       identical(ty(ghm2 = "04M05B", diag2 = "C189", mdp = "Z511", age = "ge_18", mode_hospit = "HC"), ty(ghm2 = "04M05B", diag2 = "C189", mdp = "DP", age = "ge_18", mode_hospit = "HC")) })
ok("Q140 actée — note du contrat diag2 (méta du livrable) : pour les Z autonomes le code Z se lit dans mdp, PAS dans l'identifiant (id_profil commun aux Z d'une strate, hash_das incluant le Z) ; Q146 actée — utils.R ne définit plus prep_data (fonction morte supprimée, fichier gardé) ; Q139 actée — config.R dit que seule la sélection nominale garantit les quotas par code Z",
   grepl("le code Z se lit dans mdp, PAS dans l'identifiant", NOTE_DIAG2_NULLABLE) && grepl("hash_das inclut le Z", NOTE_DIAG2_NULLABLE) &&
     { u <- readLines(file.path(racine, "utils.R"), warn = FALSE); !any(grepl("^prep_data *<-", u)) && any(grepl("^retro_code_diabete|^lire_codes_diabete", u)) } &&
     any(grepl("SEULE la sélection nominale \\(quota_dp_fixe\\) garantit les quotas par code Z", readLines(file.path(racine, "config.R"), warn = FALSE))))

ok("§32, Q149 / Q152 — bilan de la règle Z à l'habillage, remonté au rapport de finalisation : DAS obligatoires (lignes, ajouts, déjà présents, non admis au kit, repliés, NON AJOUTÉS) et lignes dont la classe DPEC du livrable diffère de celle de la sélection, par couple de classes ; les bilans des lots se cumulent ; habiller_admin dépose ses comptes dans l'environnement `bilan` ; modes secondaires : classe non relue (Q151), dit en clair",
   { b1 <- bilan_regle_z_habillage(c("Séances simples", "Séances simples", "A", NA), c("Séance polysomno", "Séances simples", "A", NA), list(n_lignes = 2L, n_ajouts = 1L, n_deja_presents = 1L, n_hors_kit = 1L, n_replies = 0L, n_sans_repli = 1L))
     b2 <- bilan_regle_z_habillage(c("Séances simples", "B"), c("Séance polysomno", "C")); b <- cumuler_bilans_regle_z(cumuler_bilans_regle_z(NULL, b1), b2); b0 <- bilan_regle_z_habillage(ro = NULL); e <- new.env()
     h <- { set.seed(29); utils::capture.output(hh <- habiller_admin(d_o[1:50, ], v_z, niveaux = list(PIVOTS_COURTS), cols_apport = COLS_ADMIN_COURTS, nb_variantes = 1L, etiquette = "courts", ik = ik_z, bilan = e)); hh }
     b1$typologie$divergences == 1 && b1$typologie$lignes == 4 && identical(b1$typologie$par_classe, list("Séances simples -> Séance polysomno" = 1L)) && b$typologie$divergences == 3 && b$typologie$lignes == 6 && b$typologie$par_classe[["Séances simples -> Séance polysomno"]] == 2L &&
       b$typologie$par_classe[["B -> C"]] == 1L && b$das_obligatoire$n_sans_repli == 1L && b$das_obligatoire$n_lignes == 2L && is.na(b0$typologie$divergences) && b0$das_obligatoire$n_lignes == 0L &&
       grepl("NON AJOUTÉS faute d'ancêtre = 1$", ligne_das_obligatoire_regle_z("sejours_courts", b$das_obligatoire)) && grepl("3 ligne\\(s\\) divergente\\(s\\) sur 6 — ", ligne_typologie_regle_z("longs adulte", b$typologie)) && grepl("non relue après l'habillage", ligne_typologie_regle_z("sejours_longs", b0$typologie)) &&
       identical(names(e$das_obligatoire), c(COMPTES_DAS_OBLIGATOIRE, "par_code")) && e$das_obligatoire$n_lignes == sum(!is.na(h$das_obligatoire)) && is.null(attr(h, "das_obligatoire")) })
ok("Q172 actée (§34) — campagnes NOUVELLES : le détail PAR CODE des DAS obligatoires dont le code voulu n'est pas celui du livrable remonte au rapport de finalisation (« code voulu X -> devenu Y : n ligne(s) » ; « devenu (rien : non ajouté) » sans ancêtre codable) ; trié par volume ; cumulé entre lots ; aucune ligne quand tout est imposé tel quel ; un bilan d'avant ce lot (sans par_code) se lit sans erreur ; AUCUNE colonne nouvelle au livrable",
   { ik <- list(dp_ok = "Z04802", das_ok = c("I10", "N39")); d <- tibble::tibble(diagnostic_associes = c("I10", "I10", "I10", "I10"), nb_das = 1L, das_obligatoire = c("N390", "N390", "D649", NA))
     ro <- appliquer_das_obligatoire(d, ik); pc <- par_code_das_obligatoire(ro$replis); b1 <- bilan_regle_z_habillage(ro = c(ro[COMPTES_DAS_OBLIGATOIRE], list(par_code = pc))); b <- cumuler_bilans_regle_z(b1, b1)
     l <- lignes_codes_das_obligatoire_regle_z("sejours_courts", b$das_obligatoire); ok0 <- appliquer_das_obligatoire(d, list(dp_ok = "Z04802", das_ok = c("I10", "N390", "D649"))); vieux <- b1$das_obligatoire; vieux$par_code <- NULL
     identical(pc, list("N390 -> N39" = 2L, "D649 -> (rien : non ajouté)" = 1L)) && identical(b$das_obligatoire$par_code, list("N390 -> N39" = 4L, "D649 -> (rien : non ajouté)" = 2L)) && length(l) == 2 &&
       grepl("^sejours_courts +code voulu N390 -> devenu N39 : 4 ligne\\(s\\)$", l[1]) && grepl("code voulu D649 -> devenu \\(rien : non ajouté\\) : 2 ligne\\(s\\)$", l[2]) &&
       length(par_code_das_obligatoire(ok0$replis)) == 0 && length(lignes_codes_das_obligatoire_regle_z("x", bilan_regle_z_habillage(ro = NULL)$das_obligatoire)) == 0 && length(lignes_codes_das_obligatoire_regle_z("x", vieux)) == 0 &&
       identical(names(ro$df), names(d)) && identical(ro$df$das_obligatoire, c("N39", "N39", NA, NA)) })
# ---- §31 / §32 — redressement d'une campagne d'ancienne génération sous la nouvelle nomenclature Z (briques pures) ----
cat("\n# §31 / §32 : redressement de C1 (redresser_livrable_z, extraits, complément de registre, liste de revue)\n")
# FIXTURE « C1 ancienne règle » : UN cas de chaque verdict dans CHAQUE branche (même strate), au format du livrable unifié (âge en texte).
CAS_REDR <- tibble::tribble(~cas, ~mdp, ~diag2, ~statut,
  "hors_z",            "DP",     "J449",  "conforme",              # DP hors Z : la règle est l'identité
  "z_avec_dr",         "Z511",   "C189",  "conforme",              # DR requis, DR maladie
  "double_z_admis",    "Z421",   "Z853",  "conforme",              # double Z admis
  "z_impose_maladie",  "Z04801", "G473",  "conforme",              # Z imposé (§32) : le Z garde le mdp, la maladie reste en diag2 — plus jamais requalifié
  "z_impose_symptome", "Z04801", "R0683", "conforme",              # Z imposé : un SYMPTÔME en diag2 est légitime (guide : Z04.801 + ronflements)
  "z_impose_z80",      "Z04801", "Z803",  "conforme",              # Z imposé × antécédent Z80 (règle D4) : double Z admis
  "z_autonome",        "DP",     "Z431",  "redresse_z_autonome",   # sans DR : mdp = le Z, diag2 vide
  "z03_autonome",      "DP",     "Z038",  "redresse_z_autonome",   # Z03 sans DR : suspicion infirmée
  "s2",                "Z090",   "Z940",  "redresse_z_autonome",   # surveillance d'un transplanté : le Z94 prend le mdp, requalif = Z090
  "z_impose_das",      "Z04802", "N390",  "redresse_z_autonome",   # bilan préopératoire (§32) : diag2 vide, l'affection passe en DAS
  "z_impose_das_vide", "DP",     "Z04802","redresse_z_autonome",   # bilan préopératoire sans affection : Z autonome
  "requalif_z03",      "Z038",   "K359",  "requalifie",            # la maladie prend le DP
  "requalif_z35",      "Z350",   "O244",  "requalifie",            # + Z350 en DAS obligatoire
  "dr_requis_absent",  "DP",     "Z511",  "retire",
  "dr_symptome",       "Z511",   "R53",   "retire",
  "double_z_ecarte",   "Z511",   "Z512",  "retire",
  "quarantaine",       "DP",     "Z712",  "retire",
  "depistage",         "DP",     "Z123",  "retire",                # v2 du référentiel (§32) : dépistage Z11-Z13 en quarantaine
  "a_arbitrer",        "DP",     "Z450",  "retire",
  "sans_verdict",      "DP",     "Z370",  "retire",                # code Z absent du référentiel : quarantaine du redressement
  "dr_hors_champ",     "Z511",   "W19",   "retire",
  "z35_sans_maladie",  "DP",     "Z350",  "retire",
  "z_hors_kit",        "DP",     "Z000",  "retire")                # Q159 (b) : Z autonome non admis au kit en DP
ik_r <- list(dp_ok = c("J449", "Z431", "Z940", "Z038", "Z04801", "Z04802"), das_ok = c("E785", "I10", "Z350", "N189", "N390"))
fx_redr <- local({
  base <- function(n) tibble::tibble(mode_hospit = rep("HC", n), sexe = "1", cage = "[60-70[", ghm2 = "23M201", racine = "23M20", diabete = "N", hta = "N", nbda = 2, type_unite = "HC", prep_sc = 0,
                                     diagnostic_associes = "I10 E785", nb_das = 2, variante = 1L, population = "adulte", campagne = "C1", mode_entree = "8", mode_sortie = "8", repli_admin = 0, poids = 1)
  l <- dplyr::bind_cols(CAS_REDR[, c("cas", "mdp", "diag2")], base(nrow(CAS_REDR))); l$branche <- "long"; l$age <- "ge_18"; l$duree <- 5; l$graine <- "I10"; l$lettre <- NA_character_
  l$diagnostic_associes[l$cas == "z_impose_das_vide"] <- "I10 N189"   # sinon même nouvelle identité ET même jeu de DAS que z_impose_das (doublon)
  l <- dplyr::bind_rows(l, dplyr::mutate(l[l$cas == "z_autonome", ], cas = "non_reconstituable", mdp = NA_character_, variante = 2L, diagnostic_associes = "I10 N189"),
                           dplyr::mutate(l[l$cas == "z_autonome", ], cas = "doublon", variante = 3L))                              # Q161 : autre scénario (variante 3), même Z, même jeu de DAS que la variante 1
  l$id_profil <- id_profil_de(dplyr::mutate(l, diagnostic_associes = graine)); l <- typologie_sejour(l, typo, col_age = "age", col_duree = "duree")
  k <- dplyr::bind_cols(CAS_REDR[, c("cas", "mdp", "diag2")], base(nrow(CAS_REDR))); k$branche <- "court"; k$age <- "65"; k$duree <- 1; k$graine <- NA_character_
  k$diagnostic_associes[k$cas == "z_impose_das_vide"] <- "I10 N189"
  k <- dplyr::bind_rows(k, dplyr::mutate(k[k$cas == "z_impose_das_vide", ], cas = "non_reconstituable", mdp = NA_character_),      # 2e tenue du MÊME id_scenario (convention v7.1.2), retirée -> Q158 : l'identifiant ENTIER est retiré
                           dplyr::mutate(k[k$cas == "z03_autonome", ], cas = "z03_autonome_tenue2", mode_entree = "7"),          # 2e tenue du même id_scenario, même sort
                           dplyr::mutate(k[k$cas == "z03_autonome", ], cas = "doublon", variante = 5L),                          # Q161 : autre scénario (variante 5), même Z, même jeu de DAS
                           dplyr::mutate(k[k$cas == "z_autonome", ], cas = "polysomno", ghm2 = "28Z07Z", diag2 = "Z04801"),      # CMD 28 : polysomnographie sans DR -> Z autonome, reste « Séance polysomno » (Q145 : lu dans mdp)
                           dplyr::mutate(k[k$cas == "z_impose_symptome", ], cas = "polysomno_symptome", ghm2 = "28Z07Z"),        # CMD 28 : polysomnographie + ronflements, conforme -> RETYPÉE (Q157)
                           dplyr::mutate(k[k$cas == "z_avec_dr", ], cas = "chimio_conforme", ghm2 = "28Z07Z"))                  # CMD 28 : chimiothérapie + cancer, conforme -> RETYPÉE (Q157)
  k$lettre <- lettre_de(k$diag2); k$id_profil <- id_profil_courts_de(k); k$.a <- as.numeric(k$age); k <- typologie_sejour(k, typo, col_age = ".a", col_duree = "duree"); k$.a <- NULL
  k$DPEC[k$cas %in% c("chimio_conforme", "polysomno_symptome")] <- "Séances simples"   # la classe que portait l'ancienne génération (la typologie lisait diag2 : C189, R0683)
  d <- dplyr::bind_rows(k, l); d$hash_das <- hash_das_de(d$diagnostic_associes); d$id_scenario <- id_scenario_de(d$id_profil, d$variante); d })
rd <- redresser_livrable_z(fx_redr[, setdiff(names(fx_redr), "cas")], doc_z, ik_r, typo); tr_r <- rd$tracage; ap_r <- rd$apres; cas_r <- fx_redr$cas; cp_r <- comptes_redressement(tr_r)
lg <- function(b, cs) which(fx_redr$branche == b & cas_r == cs)
ok("redressement — reconstitution du couple (DP, DR) d'origine, l'inverse exact de l'ancienne règle : mdp = 'DP' -> (diag2, vide) ; mdp = un code -> (mdp, diag2) ; mdp vide sur un diag2 en Z : NON reconstituable (jamais deviné), sur un diag2 hors Z : comme 'DP'",
   { o <- dp_dr_ancienne_regle(c("DP", "Z511", "Z090", NA, "", NA), c("Z431", "C189", "Z940", "Z431", "J449", "I10"))
     identical(o$dp, c("Z431", "Z511", "Z090", "Z431", "J449", "I10")) && identical(o$dr, c(NA, "C189", "Z940", NA, NA, NA)) && identical(o$reconstituable, c(TRUE, TRUE, TRUE, FALSE, TRUE, TRUE)) })
ok("redressement — GARDE-FOU DE GÉNÉRATION : la fixture d'ancienne règle passe ; un livrable de la nouvelle règle est refusé, motif nommé (diag2 vide ; requalif renseignée ; contrat_diag2 au méta ; mdp en code hors chapitre XXI) ; le livrable RÉPARÉ lui-même est refusé (on ne redresse pas deux fois : le rejeu part de l'archive)",
   generation_livrable_z(fx_redr)$ancienne && generation_livrable_z(fx_redr, list(origine = "adoption"))$ancienne &&
     grepl("diag2 vide", generation_livrable_z(dplyr::mutate(fx_redr, diag2 = replace(diag2, 1, NA)))$motifs) && any(grepl("requalif renseignée", generation_livrable_z(dplyr::mutate(fx_redr, requalif = "Z038"))$motifs)) &&
     any(grepl("contrat_diag2", generation_livrable_z(fx_redr, list(contrat_diag2 = list(nullable = TRUE)))$motifs)) && any(grepl("hors chapitre XXI", generation_livrable_z(dplyr::mutate(fx_redr, mdp = replace(mdp, 1, "I10")))$motifs)) &&
     !generation_livrable_z(ap_r[tr_r$statut != "retire", ])$ancienne && generation_livrable_z(dplyr::mutate(fx_redr, requalif = NA_character_))$ancienne)
att_r <- local({ a <- CAS_REDR$statut[match(cas_r, CAS_REDR$cas)]; a[cas_r %in% c("non_reconstituable", "doublon")] <- "retire"; a[cas_r %in% c("z03_autonome_tenue2", "polysomno")] <- "redresse_z_autonome"
  a[cas_r %in% c("chimio_conforme", "polysomno_symptome")] <- "retype"; a[cas_r == "z_impose_das_vide" & fx_redr$branche == "court"] <- "retire"; a })
ok("redressement — un cas de chaque verdict dans chaque branche, COMPTES EXACTS (ordre : conformes, retypées, redressées Z autonome, requalifiées, retirées) : longs 25 lignes = 6 + 0 + 5 + 2 + 12 ; courts 29 lignes = 6 + 2 + 6 + 2 + 13 ; statut attendu ligne à ligne ; union SANS RECOUVREMENT (chaque ligne a exactement un statut, somme = tout C1) ; statut CRH : valide / valide (retypé, contenu inchangé) / à refaire / à retirer",
   { n <- function(b) as.integer(table(factor(tr_r$statut[tr_r$branche == b], STATUTS_REDRESSEMENT)))
     identical(STATUTS_REDRESSEMENT, c("conforme", "retype", "redresse_z_autonome", "requalifie", "retire")) && identical(tr_r$statut, att_r) && identical(n("long"), c(6L, 0L, 5L, 2L, 12L)) && identical(n("court"), c(6L, 2L, 6L, 2L, 13L)) && nrow(tr_r) == nrow(fx_redr) && nrow(ap_r) == nrow(fx_redr) &&
       all(tr_r$statut %in% STATUTS_REDRESSEMENT) && sum(cp_r$par_statut$n) == nrow(fx_redr) && cp_r$lignes == 54 && identical(unname(tr_r$statut_crh), unname(STATUT_CRH_REDRESSEMENT[tr_r$statut])) &&
       setequal(tr_r$statut_crh, c("CRH valide", "CRH valide (retypé, contenu inchangé)", "CRH à refaire", "CRH à retirer")) })
ok("redressement — CONFORMES inchangées bit à bit (toutes colonnes) ; identifiants et hash_das ENREGISTRÉS inchangés PARTOUT (toutes lignes, retirées comprises) ; Z IMPOSÉ (§32) : Z04801 + maladie, + symptôme (ronflements), + antécédent Z80 restent conformes — le Z garde le mdp, le diag2 d'époque est gardé, RIEN n'est requalifié",
   { cf <- tr_r$statut == "conforme"; cols <- setdiff(names(fx_redr), "cas"); zi <- cas_r %in% c("z_impose_maladie", "z_impose_symptome", "z_impose_z80")
     identical(as.data.frame(ap_r[cf, cols]), as.data.frame(fx_redr[cf, cols])) && all(is.na(ap_r$requalif[cf])) && identical(ap_r$id_profil, fx_redr$id_profil) && identical(ap_r$id_scenario, fx_redr$id_scenario) && identical(ap_r$hash_das, fx_redr$hash_das) &&
       identical(ap_r$variante, fx_redr$variante) && identical(tr_r$id_profil, fx_redr$id_profil) && identical(tr_r$hash_das, fx_redr$hash_das) && identical(tr_r$variante, as.character(fx_redr$variante)) &&
       all(tr_r$statut[zi] == "conforme") && all(tr_r$action[zi] == "Z_IMPOSE") && all(ap_r$mdp[zi] == "Z04801") && identical(ap_r$diag2[zi], fx_redr$diag2[zi]) && !any(tr_r$statut[tr_r$action %in% c("Z_IMPOSE", "Z_IMPOSE_DAS")] == "requalifie") })
ok("redressement — Q157, RETYPÉES : une conforme dont SEULE la classe change sous la typologie Q145 (CMD 28 : chimiothérapie Z511 + cancer -> « Séance chimiothérapie simple adulte » ; polysomnographie Z04801 + ronflements -> « Séance polysomno ») prend le statut retype — DPEC / TPEC relus, AUCUNE autre colonne touchée, CRH valide, absente de l'extrait à refabriquer ; hors CMD 28 un mdp en code ne retype rien",
   { rt <- which(tr_r$statut == "retype"); cols <- setdiff(names(fx_redr), c("cas", "DPEC", "TPEC"))
     identical(cas_r[rt], c("polysomno_symptome", "chimio_conforme")) && identical(ap_r$DPEC[rt], c("Séance polysomno", "Séance chimiothérapie simple adulte")) && identical(tr_r$DPEC_avant[rt], rep("Séances simples", 2)) && identical(tr_r$DPEC_apres[rt], ap_r$DPEC[rt]) &&
       identical(as.data.frame(ap_r[rt, cols]), as.data.frame(fx_redr[rt, cols])) && all(grepl("contenu inchangé", tr_r$statut_crh[rt])) && !any(rt %in% lignes_comp_redressement(tr_r)) && cp_r$retypees == 2 &&
       all(tr_r$statut[cas_r %in% c("z_avec_dr", "double_z_admis", "z_impose_maladie")] == "conforme") })
ok("redressement — Z AUTONOMES redressés : mdp = le Z, diag2 VIDE, lettre « 0 » là où elle est portée (courts) ; règle S2 (Z090 × Z940) : mdp = Z940, diag2 vide, requalif = Z090, comptée à part sans statut propre (Q156) ; Z IMPOSÉ « affection en DAS » (bilan préopératoire Z04802 + N390) : mdp = Z04802, diag2 VIDE, l'affection AJOUTÉE aux DAS (I10 E785 -> I10 E785 N390, nb_das 2 -> 3, das_obligatoire = N390), jamais requalifié ; typologie Q145 : la séance polysomno (mdp = Z04801) reste « Séance polysomno »",
   { i <- which(tr_r$statut == "redresse_z_autonome"); s2 <- cas_r[i] == "s2"; zd <- cas_r[i] == "z_impose_das"; std <- !s2 & !zd
     all(is.na(ap_r$diag2[i])) && identical(ap_r$mdp[i][std], fx_redr$diag2[i][std]) && all(ap_r$mdp[i][s2] == "Z940") && all(ap_r$requalif[i][s2] == "Z090") && all(is.na(ap_r$requalif[i][!s2])) && all(is.na(ap_r$das_obligatoire[i][!zd])) &&
       sum(zd) == 2 && all(ap_r$mdp[i][zd] == "Z04802") && all(ap_r$das_obligatoire[i][zd] == "N390") && all(ap_r$diagnostic_associes[i][zd] == "I10 E785 N390") && all(ap_r$nb_das[i][zd] == 3) && all(ap_r$hash_das[i][zd] == "2fecf145309ac0f0") &&
       all(ap_r$lettre[i][fx_redr$branche[i] == "court"] == LETTRE_SANS_DIAG) && all(is.na(ap_r$lettre[i][fx_redr$branche[i] == "long"])) && identical(ap_r$diagnostic_associes[i][!zd], fx_redr$diagnostic_associes[i][!zd]) && identical(ap_r$nb_das[i][!zd], fx_redr$nb_das[i][!zd]) &&
       ap_r$DPEC[lg("court", "polysomno")] == "Séance polysomno" && fx_redr$DPEC[lg("court", "polysomno")] == "Séance polysomno" && identical(ap_r$DPEC[i], fx_redr$DPEC[i]) && identical(ap_r$TPEC[i], fx_redr$TPEC[i]) &&
       identical(tr_r$mdp_avant[i], fx_redr$mdp[i]) && identical(tr_r$diag2_avant[i], fx_redr$diag2[i]) && identical(tr_r$mdp_apres[i], ap_r$mdp[i]) && all(is.na(tr_r$diag2_apres[i])) &&
       identical(which(tr_r$surveillance_transplante), which(cas_r == "s2")) && cp_r$surveillance_transplante == 2 })
ok("redressement — Q169 actée (§33) : le code d'origine d'un DAS obligatoire n'est JAMAIS invisible. Kit de la fixture : tout est imposé tel quel, aucun code perdu (comptes vides). Affection du bilan préopératoire (N390) non admise en DAS : ancêtre codable N39 -> REPLIÉE (livrable : N39 ; traçage : code voulu N390, sort « replié ») ; sans ancêtre -> NON AJOUTÉE (das_obligatoire vide, le scénario reste un bilan sans affection ; traçage : code voulu N390, sort « non ajouté ») ; comptés PAR CODE et par branche (1 ligne chacune) ; le code voulu reste lisible sur une ligne retirée",
   { S <- SORTS_DAS_OBLIGATOIRE; fx0 <- fx_redr[, setdiff(names(fx_redr), "cas")]; i <- which(cas_r == "z_impose_das"); z35 <- which(cas_r == "requalif_z35")
     ik_a <- ik_r; ik_a$das_ok <- c(setdiff(ik_r$das_ok, "N390"), "N39"); ra <- redresser_livrable_z(fx0, doc_z, ik_a, typo); ca <- comptes_redressement(ra$tracage)$codes_origine_perdus
     ik_b <- ik_r; ik_b$das_ok <- setdiff(ik_r$das_ok, "N390"); rb <- redresser_livrable_z(fx0, doc_z, ik_b, typo); cb <- comptes_redressement(rb$tracage)$codes_origine_perdus
     all(c("das_obligatoire_regle", "das_obligatoire_sort") %in% names(tr_r)) && all(tr_r$das_obligatoire_regle[i] == "N390") && all(tr_r$das_obligatoire_sort[i] == S[["impose"]]) && all(tr_r$das_obligatoire_sort[z35] == S[["impose"]]) &&
       nrow(cp_r$codes_origine_perdus) == 0 && identical(is.na(tr_r$das_obligatoire_regle), !(seq_len(nrow(tr_r)) %in% c(i, z35))) &&
       all(ra$apres$das_obligatoire[i] == "N39") && all(ra$apres$diagnostic_associes[i] == "I10 E785 N39") && all(ra$tracage$das_obligatoire_regle[i] == "N390") && all(ra$tracage$das_obligatoire_sort[i] == S[["replie"]]) &&
       nrow(ca) == 2 && setequal(ca$branche, c("long", "court")) && all(ca$das_obligatoire_regle == "N390") && all(ca$das_obligatoire == "N39") && all(ca$n == 1) && all(ca$das_obligatoire_sort == S[["replie"]]) &&
       all(is.na(rb$apres$das_obligatoire[i])) && all(rb$apres$diagnostic_associes[i] == "I10 E785") && all(rb$apres$mdp[i] == "Z04802") && all(rb$tracage$statut[i] == "redresse_z_autonome") &&
       all(rb$tracage$das_obligatoire_regle[i] == "N390") && all(rb$tracage$das_obligatoire_sort[i] == S[["non_ajoute"]]) && nrow(cb) == 2 && all(cb$das_obligatoire_regle == "N390") && all(is.na(cb$das_obligatoire)) && all(cb$n == 1) &&
       all(is.na(tr_r$das_obligatoire_sort[tr_r$statut == "retire"])) })
ok("redressement — REQUALIFIÉS : mdp = 'DP', diag2 = la maladie (inchangé), requalif = le Z d'origine ; Z35 : das_obligatoire validé contre le kit puis AJOUTÉ à la liste livrée (I10 E785 -> I10 E785 Z350), nb_das recalculé (2 -> 3), hash_das INCHANGÉ (hash au tiré, §28) ; Z03 : aucun DAS ajouté ; contrôle « tout das_obligatoire figure dans les DAS » vert (Z35 et affections de bilan : 4 lignes)",
   { i <- which(tr_r$statut == "requalifie"); z35 <- cas_r[i] == "requalif_z35"
     all(ap_r$mdp[i] == MDP_SANS_CODE) && identical(ap_r$diag2[i], fx_redr$diag2[i]) && identical(ap_r$requalif[i], fx_redr$mdp[i]) && all(ap_r$das_obligatoire[i][z35] == "Z350") && all(is.na(ap_r$das_obligatoire[i][!z35])) &&
       all(ap_r$diagnostic_associes[i][z35] == "I10 E785 Z350") && all(ap_r$nb_das[i][z35] == 3) && all(ap_r$diagnostic_associes[i][!z35] == "I10 E785") && all(ap_r$nb_das[i][!z35] == 2) && all(ap_r$hash_das[i] == "2fecf145309ac0f0") &&
       controle_das_obligatoire(ap_r)$manquants == 0 && controle_das_obligatoire(ap_r)$lignes == 4 && rd$das_obligatoire$n_ajouts == 4 && rd$das_obligatoire$n_hors_kit == 0 && all(is.na(tr_r$id_profil_reinscrit[i])) })
ok("redressement — RETIRÉES, motif par motif (les motifs de LA règle, jamais devinés) : DR requis absent, DR symptôme, double Z non admis, quarantaine (dont le dépistage Z123 de la v2 du référentiel), à arbitrer, DR hors champ, requalification sans maladie ; code Z SANS verdict (Z370) et mdp vide sur un diag2 en Z : quarantaine du redressement, comptés à part ; Q159 (b) : Z autonome NON ADMIS AU KIT en DP (Z000) -> retiré, motif propre, compté",
   { mo <- function(cs, b = c("long", "court")) unique(tr_r$motif[cas_r == cs & fx_redr$branche %in% b]); M <- MOTIFS_ECART_Z
     identical(mo("dr_requis_absent"), M[["dr_absent"]]) && identical(mo("dr_symptome"), M[["dr_symptome"]]) && identical(mo("double_z_ecarte"), M[["double_z"]]) && identical(mo("quarantaine"), M[["quarantaine"]]) && identical(mo("depistage"), M[["quarantaine"]]) && identical(mo("a_arbitrer"), M[["a_arbitrer"]]) &&
       identical(mo("sans_verdict"), M[["hors_referentiel"]]) && identical(mo("dr_hors_champ"), M[["dr_hors_champ"]]) && identical(mo("z35_sans_maladie"), M[["requalif_sans_maladie"]]) && identical(mo("non_reconstituable"), MOTIF_NON_RECONSTITUABLE) &&
       identical(mo("z_hors_kit"), MOTIF_Z_HORS_KIT) && cp_r$z_hors_kit == 2 && all(redresser_livrable_z(fx_redr[, setdiff(names(fx_redr), "cas")], doc_z, NULL, typo)$tracage$statut[cas_r == "z_hors_kit"] == "redresse_z_autonome") &&
       all(is.na(tr_r$motif[tr_r$statut != "retire"])) && identical(cp_r$sans_verdict$code_z, c("Z370", "Z370")) && identical(cp_r$sans_verdict$n, c(1L, 1L)) && cp_r$non_reconstituables == 2 && all(is.na(tr_r$mdp_apres[tr_r$statut == "retire"])) &&
       sum(cp_r$retires_par_motif$n) == 25 && all(tr_r$motif[tr_r$statut == "retire"] %in% c(unname(M), MOTIFS_REDRESSEMENT)) })
ok("redressement — Q158, RETRAIT CONSERVATEUR : chez les courts historiques deux tenues partagent un id_scenario ; dès qu'UNE est retirée (ici la 2e, non reconstituable) l'identifiant ENTIER l'est — l'autre tenue, qui aurait été redressée, sort avec le motif « retrait conservateur », comptée ; aucun identifiant n'est jamais retiré en partie (deux tenues de même sort : toutes deux gardées)",
   { i1 <- lg("court", "z_impose_das_vide"); i2 <- lg("court", "non_reconstituable"); par_id <- tapply(tr_r$statut == "retire", paste(tr_r$branche, tr_r$id_scenario), function(v) length(unique(v)))
     fx_redr$id_scenario[i1] == fx_redr$id_scenario[i2] && tr_r$statut[i1] == "retire" && tr_r$motif[i1] == MOTIF_RETRAIT_CONSERVATEUR && tr_r$motif[i2] == MOTIF_NON_RECONSTITUABLE && cp_r$retraits_conservateurs == 1 && all(par_id == 1) &&
       is.na(tr_r$id_profil_reinscrit[i1]) && tr_r$statut[lg("long", "z_impose_das_vide")] == "redresse_z_autonome" && all(tr_r$statut[cas_r %in% c("z03_autonome", "z03_autonome_tenue2")] == "redresse_z_autonome") &&
       identical(tr_r$tenue[fx_redr$branche == "court" & cas_r %in% c("non_reconstituable", "z03_autonome_tenue2")], c(2L, 2L)) && all(tr_r$tenue[fx_redr$branche == "long"] == 1L) })
ok("redressement — Q161, DOUBLON NÉ DU REDRESSEMENT : deux scénarios d'identifiants différents (variantes 1 et 3 chez les longs, 1 et 5 chez les courts) qui, redressés, portent la même nouvelle identité et le même jeu de DAS : UNE seule ligne reste, celle de plus petit numéro de variante ; l'autre est retirée (motif propre, comptée) et n'est pas ré-inscrite ; les deux tenues du scénario gardé restent",
   { dl <- lg("long", "doublon"); dc <- lg("court", "doublon")
     tr_r$statut[dl] == "retire" && tr_r$motif[dl] == MOTIF_DOUBLON_REDRESSEMENT && tr_r$statut[lg("long", "z_autonome")] == "redresse_z_autonome" && fx_redr$variante[dl] == 3L && fx_redr$id_scenario[dl] != fx_redr$id_scenario[lg("long", "z_autonome")] &&
       tr_r$statut[dc] == "retire" && tr_r$motif[dc] == MOTIF_DOUBLON_REDRESSEMENT && cp_r$doublons_du_redressement == 2 && is.na(tr_r$id_profil_reinscrit[dl]) && is.na(tr_r$hash_das_reinscrit[dc]) &&
       { t <- tr_r[tr_r$statut == "redresse_z_autonome", ]; !anyDuplicated(unique(t[, c("branche", "id_scenario", "id_profil_reinscrit", "hash_das_reinscrit")])[, c("id_profil_reinscrit", "hash_das_reinscrit")]) } })
ok("redressement — NOUVELLE IDENTITÉ des lignes redressées, VALEURS FIGÉES (calculées hors R, sha256) : recettes INCHANGÉES avec diag2 vide — longs id_v1 : 70c14b3c46564242 (diag2 = Z431) et 6078c7938febd822 (Z940) -> 4d10f12df41fcd35 ; courts id_courts_v1 : kac29f23191476b4 (Z431) -> kef7e4c8ae5b0cab ; hash_das recalculé AVEC le Z, sur les DAS livrés d'avant : 04a5b441035f06c4 (Z431), f251beeba6cf27e9 (Z038), 1369e46b6704f4b8 (Z940), 1f1f806bae9b1cfb (Z04802 — l'affection ajoutée n'entre PAS dans le hash), 96cbf1b0ffadbe4c (Z04802, DAS I10 N189) ; la recette redonne d'abord l'id enregistré (garde) ; rien pour les autres statuts",
   { r <- function(b, cs) c(tr_r$id_profil[lg(b, cs)], tr_r$id_profil_reinscrit[lg(b, cs)], tr_r$hash_das_reinscrit[lg(b, cs)])
     identical(r("long", "z_autonome"), c("70c14b3c46564242", "4d10f12df41fcd35", "04a5b441035f06c4")) && identical(r("long", "z03_autonome")[2:3], c("4d10f12df41fcd35", "f251beeba6cf27e9")) && identical(r("long", "s2"), c("6078c7938febd822", "4d10f12df41fcd35", "1369e46b6704f4b8")) &&
       identical(r("court", "z_autonome"), c("kac29f23191476b4", "kef7e4c8ae5b0cab", "04a5b441035f06c4")) && identical(r("court", "s2")[2:3], c("kef7e4c8ae5b0cab", "1369e46b6704f4b8")) && rd$n_id_non_reproduits == 0 &&
       identical(r("long", "z_impose_das")[2:3], c("4d10f12df41fcd35", "1f1f806bae9b1cfb")) && identical(r("court", "z_impose_das")[2:3], c("kef7e4c8ae5b0cab", "1f1f806bae9b1cfb")) && identical(r("long", "z_impose_das_vide")[2:3], c("4d10f12df41fcd35", "96cbf1b0ffadbe4c")) &&
       all(is.na(tr_r$id_profil_reinscrit[tr_r$statut != "redresse_z_autonome"])) && all(is.na(tr_r$hash_das_reinscrit[tr_r$statut != "redresse_z_autonome"])) && all(tr_r$hash_das %in% c("2fecf145309ac0f0", "73d3d9e6bf025fe4")) &&
       redresser_livrable_z(dplyr::mutate(fx_redr, id_profil = replace(id_profil, lg("long", "z_autonome"), "0000000000000000")), doc_z, ik_r, typo)$n_id_non_reproduits == 1 })
reg_r <- dplyr::transmute(fx_redr[!duplicated(fx_redr$id_scenario), ], id_profil, variante, id_scenario, hash_das, campagne = "C1", population, diag2, DPEC, date = "2026-09-16", branche)
cr_r <- complement_registre_redressement(tr_r, ap_r, reg_r, "C1_redressement_z", "2026-12-28")
ok("redressement — COMPLÉMENT DE REGISTRE : chaque scénario Z redressé ré-inscrit sous sa nouvelle identité, étiquette C1_redressement_z ; longs : 5 scénarios sous l'id_profil commun 4d10f12df41fcd35 (Q140 : les Z d'une strate partagent l'identifiant), variantes 1 à 5 DISJOINTES (jamais deux fois le même id_scenario), hash par Z ; courts : 5 scénarios (les 2 tenues d'un même id_scenario n'en font qu'un) ; diag2 vide au registre ; les retirés (doublons et retraits conservateurs compris), les requalifiés, les retypés et les conformes ne sont PAS ré-inscrits ; inscriptions d'époque intactes ; plus aucun doublon interne (Q161)",
   { L <- cr_r$lignes; ll <- L[L$branche == "long", ]; lc <- L[L$branche == "court", ]
     nrow(L) == 10 && cr_r$n_nouvelles == 10 && cr_r$n_precedentes == 0 && cr_r$n_deja_ailleurs == 0 && cr_r$n_doublons_internes == 0 && all(L$campagne == "C1_redressement_z") && all(is.na(L$diag2)) && all(L$date == "2026-12-28") &&
       all(ll$id_profil == "4d10f12df41fcd35") && identical(sort(ll$variante), 1:5) && identical(ll$id_scenario[order(ll$variante)], paste0("4d10f12df41fcd35-00", 1:5)) && identical(ll$hash_das[order(ll$variante)][c(1, 4, 5)], c("f251beeba6cf27e9", "04a5b441035f06c4", "1369e46b6704f4b8")) &&
       setequal(ll$hash_das[order(ll$variante)][2:3], c("1f1f806bae9b1cfb", "96cbf1b0ffadbe4c")) && nrow(lc) == 5 && sum(lc$id_profil == "kef7e4c8ae5b0cab") == 4 && identical(sort(lc$variante[lc$id_profil == "kef7e4c8ae5b0cab"]), 1:4) && all(grepl("^k", lc$id_profil)) &&
       !anyDuplicated(L$id_scenario) && !anyDuplicated(L[, c("id_profil", "hash_das")]) && !any(L$id_scenario %in% reg_r$id_scenario) && !any(L$id_profil %in% reg_r$id_profil) && lc$DPEC[lc$id_profil != "kef7e4c8ae5b0cab"] == "Séance polysomno" })
ok("redressement — §32, partie 4 : le complément est RÉGÉNÉRÉ EN BLOC — rejoué sur le registre qui porte déjà un complément, il est recalculé sans le lire (mêmes scénarios, mêmes variantes, date du jour ; le précédent est compté, jamais reconduit tel quel) ; un scénario redressé en moins (nouvelle version du référentiel) : son inscription DISPARAÎT du complément ; un couple déjà inscrit par une AUTRE campagne n'est pas ré-inscrit (compté), la numérotation repart APRÈS la variante maximale du profil ; Q155 : la correspondance époque <-> ré-inscrite est COMPLÈTE (elle pointe alors l'inscription de l'autre campagne)",
   { c2 <- complement_registre_redressement(tr_r, ap_r, dplyr::bind_rows(reg_r, cr_r$lignes), "C1_redressement_z", "2027-01-01")
     autre <- tibble::tibble(id_profil = "4d10f12df41fcd35", variante = 7L, id_scenario = "4d10f12df41fcd35-007", hash_das = "04a5b441035f06c4", campagne = "C2", population = "adulte", diag2 = NA_character_, DPEC = "x", date = "2026-12-01", branche = "long")
     c3 <- complement_registre_redressement(tr_r, ap_r, dplyr::bind_rows(reg_r, autre), "C1_redressement_z", "2026-12-28"); l3 <- c3$lignes[c3$lignes$branche == "long", ]
     c4 <- complement_registre_redressement(tr_r[cas_r != "s2", ], ap_r[cas_r != "s2", ], dplyr::bind_rows(reg_r, cr_r$lignes), "C1_redressement_z", "2027-01-01")
     cle <- function(x) paste(x$id_profil, x$hash_das); t <- tr_r[tr_r$statut == "redresse_z_autonome", ]; t <- tibble::tibble(id_profil = t$id_profil_reinscrit, hash_das = t$hash_das_reinscrit)
     c2$n_nouvelles == 10 && c2$n_precedentes == 10 && c2$n_reconduites == 10 && all(c2$lignes$date == "2027-01-01") && identical(as.data.frame(c2$lignes[, setdiff(COLONNES_REGISTRE, "date")]), as.data.frame(cr_r$lignes[, setdiff(COLONNES_REGISTRE, "date")])) &&
       c4$n_nouvelles == 8 && c4$n_precedentes == 10 && c4$n_reconduites == 8 && !"1369e46b6704f4b8" %in% c4$lignes$hash_das &&
       c3$n_deja_ailleurs == 1 && c3$n_nouvelles == 9 && identical(sort(l3$variante), 8:11) && !"04a5b441035f06c4" %in% l3$hash_das && nrow(c3$correspondance) == 10 && all(cle(t) %in% cle(c3$correspondance)) &&
       { x <- c3$correspondance[c3$correspondance$campagne == "C2", ]; nrow(x) == 1 && x$id_scenario == "4d10f12df41fcd35-007" && x$variante == 7L } && all(cle(t) %in% cle(cr_r$correspondance)) && all(cr_r$correspondance$campagne == "C1_redressement_z") })
ok("redressement — les DEUX EXTRAITS pour l'aval sont EXACTEMENT des extraits de la table de traçage : lignes à refabriquer = redressées + requalifiées (15, version corrigée ; les retypées n'y sont pas) ; retraits = un identifiant par scénario retiré (24 identifiants pour 25 lignes), TOUJOURS en entier, avec motif et avertissement DANS le fichier pour les courts (2 tenues par id_scenario, convention v7.1.2) ; conformes + retypées + à refabriquer + retirées = tout C1, sans recouvrement ; un retrait partiel arrête la fonction",
   { ic <- lignes_comp_redressement(tr_r); rt <- retraits_redressement(tr_r)
     identical(ic, which(tr_r$statut %in% c("redresse_z_autonome", "requalifie"))) && length(ic) == 15 && length(ic) + sum(tr_r$statut == "retire") + sum(tr_r$statut %in% c("conforme", "retype")) == nrow(tr_r) &&
       setequal(paste(rt$branche, rt$id_scenario), unique(paste(tr_r$branche, tr_r$id_scenario)[tr_r$statut == "retire"])) && sum(rt$lignes_retirees) == 25 && nrow(rt) == 24 && !anyDuplicated(rt[, c("branche", "id_scenario")]) && identical(rt$lignes_retirees, rt$lignes_identifiant) &&
       all(grepl("2 tenues partagent un id_scenario", rt$note[rt$branche == "court"])) && all(rt$note[rt$branche == "long"] == "") && all(nzchar(rt$motif)) && !"retrait" %in% names(rt) &&
       grepl("non reconstituable.* \\| retrait conservateur|retrait conservateur.* \\| .*non reconstituable", rt$motif[rt$id_scenario == fx_redr$id_scenario[lg("court", "non_reconstituable")] & rt$branche == "court"]) &&
       grepl("retiré qu'en partie", tryCatch({ retraits_redressement(dplyr::mutate(tr_r, statut = replace(statut, lg("court", "z_impose_das_vide"), "conforme"))); "" }, error = function(e) conditionMessage(e))) })
ok("§32, partie 5 — LISTE DE TRAVAIL des arbitrages futurs (revue_verdicts_z) : une ligne par code Z du référentiel (638) + les codes rencontrés hors référentiel (Z370, au_referentiel = FALSE), avec libellé, verdict, action machine et volume dans le livrable — lignes où le code est en diag2 / en mdp, par branche — triée par volume décroissant ; aucun verdict modifié",
   { rv <- revue_verdicts_z(fx_redr, doc_z); z <- function(cd) as.list(rv[rv$code == cd, ])
     nrow(rv) == 639 && !anyDuplicated(rv$code) && all(z_ref$code %in% rv$code) && identical(rv$code[!rv$au_referentiel], "Z370") && is.na(z("Z370")$verdict) && z("Z370")$n_total == 2 && !is.unsorted(-rv$n_total) &&
       identical(names(rv), c("code", "libelle", "verdict", "action", "au_referentiel", "n_diag2_long", "n_mdp_long", "n_diag2_court", "n_mdp_court", "n_total")) && identical(rv$verdict[rv$au_referentiel], z_ref$verdict[match(rv$code[rv$au_referentiel], z_ref$code)]) &&
       z("Z04801")$n_mdp_long == 3 && z("Z04801")$n_mdp_court == 4 && z("Z04801")$n_diag2_court == 1 && z("Z04801")$n_diag2_long == 0 && z("Z04801")$action == "Z_IMPOSE" && z("Z431")$n_diag2_long == 3 && z("Z431")$n_diag2_court == 1 &&
       z("Z511")$n_total == sum(fx_redr$mdp %in% "Z511") + sum(fx_redr$diag2 == "Z511") && rv$code[1] == "Z511" && sum(rv$n_total) == sum(startsWith(fx_redr$diag2, "Z")) + sum(startsWith(fx_redr$mdp, "Z"), na.rm = TRUE) && z("Z123")$action == "QUARANTAINE" && z("Z000")$n_total == 2 })

cat("\nTOUS LES TESTS SONT VERTS :", n_ok, "assertions\n")
