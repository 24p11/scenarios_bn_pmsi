###############################################################################
# tests/test_chaines_sqlite.R — les SCRIPTS RÉELS du v8 sur une base SQLite FICHIER
#
# Objet : exécuter extraction.R puis tirage.R tels
# quels, dans un projet temporaire (config/helpers/scripts copiés, utils.R et referentiels.R
# remplacés par des stubs sans Excel ni base), avec un faux paquet `pRatihque` dont
# atihble = dplyr::tbl et connection_database = nouvelle connexion SQLite sur un fichier :
# les tables sources persistent entre « sessions », les tables temporaires disparaissent
# à la déconnexion. Vérifie : traduction/exécution des chaînes dbplyr (dont §5.9a, B1-10),
# résolution des besoins en sessions multiples, cache des partiels, reprise, FORCER_REFS,
# garde-fou partiels_meta, phase tirage sans base (mock interdit), reprise des chunks,
# identité parquet, livrables. Ne valide PAS le dialecte ni les colonnes de la base réelle.
#
# Prérequis : dbplyr, DBI, RSQLite, yaml (arrow : mock RDS de repli si absent). Exécution : Rscript tests/test_chaines_sqlite.R
# [R_LIBS_TEST=<lib supplémentaire>]. Le faux paquet, les stubs et le générateur de données fictives sont
# sourcés depuis demo/ (source unique partagée avec le mode démo : demo/mock_pratihque.R,
# demo/generateur_donnees_fictives.R).
###############################################################################
lib_test <- Sys.getenv("R_LIBS_TEST", unset = "")
if(nzchar(lib_test)) .libPaths(c(lib_test, .libPaths()))
for(p in c("dbplyr", "DBI", "RSQLite", "yaml", "tidyr", "readr")) if(!requireNamespace(p, quietly = TRUE)) stop("Paquet manquant : ", p)
# Environnement hors plateforme (source unique, chantier « packaging + démo ») : faux paquets pRatihque
# et arrow (repli RDS, tests/démo uniquement), stubs utils/referentiels, générateur de données fictives.
racine <- normalizePath(c(".", "..")[file.exists(c("config.R", "../config.R"))][1])
`%+%` <- function(x, y) paste0(x, y)
source(file.path(racine, "demo", "mock_pratihque.R"))
source(file.path(racine, "demo", "generateur_donnees_fictives.R"))
ARROW_MOCK <- !requireNamespace("arrow", quietly = TRUE)
if(ARROW_MOCK) installer_mock_arrow()
suppressPackageStartupMessages({library(dplyr); library(tibble); library(stringr); library(dbplyr)})
for(loc in c("fr_FR.UTF-8", "en_US.UTF-8", "C.UTF-8")) if(!is.na(suppressWarnings(Sys.setlocale("LC_CTYPE", loc))) && Sys.getlocale("LC_CTYPE") == loc) break
n_ok <- 0
ok <- function(nom, expr){ if(!isTRUE(expr)) stop("ECHEC : " %+% nom); n_ok <<- n_ok + 1; cat("  ok  ", nom, "\n") }

# ------------------------------------------------ faux paquet pRatihque (fichier) --
installer_mock_pratihque()   # demo/mock_pratihque.R

# ------------------------------------------------ projet temporaire --
creer_projet <- function(nom) creer_projet_stub(nom, racine)   # demo/mock_pratihque.R : copie du code + stubs utils/referentiels
proj <- creer_projet("projet_v8")
db_file <- file.path(tempdir(), "mock_v8.sqlite"); unlink(db_file)
options(pmsi_mock_db = db_file, pmsi_mock_interdit = FALSE)
Sys.setenv(SCENARIOS_PMSI_PATH = proj, SCENARIOS_PMSI_PROFIL = "diagnostic")
# CHUNK_SIZE_FIXE = 40 : force des cas multi-chunks sur les petites fixtures (reprise et garde-fou
# réellement exercés) ; CHUNK_SIZE <- 40L n'est lu que par les anciens scripts d'entrée (référence d'identité).
# NB_CRH_CIBLE = 120 (nouveau nom) ; BUDGET_TOTAL_LONGS = 120 n'est lu que par les anciens scripts d'entrée.
SURCHARGE_BASE <- c("SEUIL_PIVOT <- 1", "SEUIL_REF_PAIRES <- 5", "NB_CRH_CIBLE <- 120L", "BUDGET_TOTAL_LONGS <- 120L", "CHUNK_SIZE_FIXE <- 40L", "CHUNK_SIZE <- 40L",
                    'PAIRES_RECOUVREMENT <- list(c("CHR/U", 17, 26), c("CH", 24, 25))')
surcharger <- function(...){
  f <- file.path(tempdir(), "surcharge.R"); writeLines(c(SURCHARGE_BASE, ...), f); Sys.setenv(SCENARIOS_PMSI_SURCHARGE = f)
}
temp_tables <- function(conn){ x <- DBI::dbGetQuery(conn, "SELECT name FROM sqlite_temp_master WHERE type = 'table'")$name; x[!grepl("^sqlite_", x)] }
fermer <- function(){ if(exists("conn", envir = globalenv()) && DBI::dbIsValid(get("conn", envir = globalenv()))) DBI::dbDisconnect(get("conn", envir = globalenv())) }
lancer <- function(script, ...){ source(file.path(Sys.getenv("SCENARIOS_PMSI_PATH"), script), local = FALSE, ...) }
lire_cat <- function(dir) arrange(as_tibble(arrow::read_parquet(file.path(dir, "catalogue_longs_seuil.parquet"))), across(everything()))
lire_longs <- function() lire_corpus_final(CAMPAGNE, branche = "long")   # branche longs du livrable unique de la campagne courante
# compare un ancien frame (schéma historique) aux lignes du livrable unifié : mêmes colonnes, types de l'ancien
meme_contenu <- function(a, b){ a <- as.data.frame(a); b <- as.data.frame(b); identical(names(a), names(b)) && identical(a[do.call(order, c(a, list(method = "radix"))), , drop = FALSE] |> `rownames<-`(NULL), b[do.call(order, c(b, list(method = "radix"))), , drop = FALSE] |> `rownames<-`(NULL)) }   # même contenu, ordre des lignes indifférent (dataset arrow)
meme_modulo_schema <- function(ancien, nouveau){ n <- nouveau[, names(ancien), drop = FALSE]; for(cc in names(ancien)) n[[cc]] <- coercer(n[[cc]], class(ancien[[cc]])[1]); identical(as.data.frame(ancien), as.data.frame(n)) }

# ------------------------------------------------ tables factices (base fichier) --
# demo/generateur_donnees_fictives.R (source unique) : N = 4000 par millésime (17, 20, 26), graine 20260907,
# fixtures B1-10 (IDENT_B110) et fusion E669 (IDENT_FUSION, GHM 88M991) sur le millésime 26.
fx <- generer_donnees_fictives(db_file); IDENT_B110 <- fx$IDENT_B110; IDENT_FUSION <- fx$IDENT_FUSION
# Kit ATIH FIXTURE (chantier « doctrine kit courant », §27) : kit NEUTRE pour toutes les sessions historiques (tous les codes de
# la base fictive codables, aucun interdit : la doctrine kit ne change rien — identité avec les anciens scripts et empreinte
# canonique des longs intactes) ; importé automatiquement par etape_refs (SCENARIOS_PMSI_KIT_CSV). Le kit RÉDUIT (collisions du
# kit 2025) est exercé dans un projet dédié, en fin de suite.
codes_base <- local({ cb <- DBI::dbConnect(RSQLite::SQLite(), db_file); on.exit(DBI::dbDisconnect(cb))
  unique(unlist(lapply(grep("\\.diag$", DBI::dbListTables(cb), value = TRUE), function(t) DBI::dbGetQuery(cb, sprintf('SELECT DISTINCT diag FROM "%s"', t))$diag))) })
KIT_NEUTRE <- file.path(tempdir(), "kit_neutre", "codes.csv"); KIT_REDUIT <- file.path(tempdir(), "kit_reduit", "codes.csv")
generer_kit_fixture(KIT_NEUTRE, "neutre", codes_plus = codes_base); generer_kit_fixture(KIT_REDUIT, "reduit")
Sys.setenv(SCENARIOS_PMSI_KIT_CSV = KIT_NEUTRE)
sortie <- function(expr) utils::capture.output(expr, type = "output")

# =============================================================== SESSION 1 ==
cat("\n# session 1 : extraction partielle (années 17 et 26, CHR/U et CH)\n")
surcharger("ANS_HISTORIQUE <- c(17L, 26L)")
log1 <- sortie(lancer("extraction.R"))
ok("plan session 1 : 4 itérations, 10 refs, années 17 et 26, prep_das_chronique",
   sum(ETAPES_ENV$plan$iterations$a_faire) == 4 && all(ETAPES_ENV$plan$refs$a_faire) && identical(ETAPES_ENV$plan$annees_a_preparer, c(17L, 26L)) && ETAPES_ENV$plan$prep_das_chronique)
tt <- temp_tables(conn)
ok("tables temporaires créées : prep_data_17, prep_data_26, prep_das_chro_26 ; pas de prep_data_20",
   all(c("prep_data_17", "prep_data_26", "prep_das_chro_26") %in% tt) && !"prep_data_20" %in% tt)
pd <- pRatihque::atihble(conn, "prep_data_26") |> dplyr::collect()
ok("prep_data_26 : colonnes attendues, GHM 90 exclus, flags", all(c("anonyme","ident","mode_hospit","mode_entree","mode_sortie","sexe","categ_pmsi","age","cage2","cage","racine","ghm2",
   "diabete","hta","diag2","mdp","rumdudp","nbda","duree","type_unite","prep_sc","raac") %in% names(pd)) && !any(substr(pd$ghm2,1,2) == "90") &&
   all(pd$diabete %in% c("N","E10","E11i","E11ni")) && all(pd$hta %in% c("N","I10")))
ok("B1-10 : un ident = une ligne ; §5.9a : une ligne par (anonyme, ghm2)", !any(duplicated(pd$ident)) && !any(duplicated(pd[, c("anonyme","ghm2")])))
b110 <- pd |> dplyr::filter(ident %in% IDENT_B110) |> dplyr::arrange(ident)
ok("B1-10 : HC+SC -> SC/prep_sc 1 ; HC+UHCD -> HC ; UHCD seul -> UHCD ; GERIATRIE+SC -> SC",
   identical(b110$ident, unname(IDENT_B110)) && identical(b110$type_unite, c("SC", "HC", "UHCD", "SC")) && identical(b110$prep_sc, c(1, 0, 0, 1)))
ok("règle cage2 : mineur > 14 ans en GHM C -> ge_18", { p <- pd |> dplyr::filter(age == "lt_18", substr(ghm2,3,3) == "C", cage == "[15-18["); nrow(p) == 0 || all(p$cage2 == "ge_18") })
# Chantier « refonte mdp / diag2 — référentiel Z sans DR » (journal §29) : l'ancienne assertion (« diag2 = DR quand DP en Z », vraie
# de TOUT prep_data) ne vaut plus que pour les séjours aléatoires (Z511 + C189, cas conforme) ; les fixtures FIXTURES_Z du
# générateur exercent chaque branche de la règle.
IDENT_Z <- fx$IDENT_Z; pd_alea <- pd[!pd$ident %in% unlist(IDENT_Z), ]
ok("règle mdp / diag2 — séjours aléatoires : Z511 + C189 -> mdp = Z511, diag2 = C189 (cas conforme : identique à l'ancienne règle) ; aucun diag2 vide, aucune requalification",
   all(pd_alea$diag2[pd_alea$mdp != "DP"] == "C189") && all(pd_alea$mdp %in% c("DP", "Z511")) && !anyNA(pd_alea$diag2) && all(is.na(pd_alea$requalif)) && all(is.na(pd_alea$das_obligatoire)))
ok("règle mdp / diag2 — fixtures GARDÉES, une par branche (8 séjours chacune : 4 longs + 4 courts) : Z autonome (mdp = le Z, diag2 VIDE) ; SANS_DR + maladie ; requalifié Z03 (la maladie prend le DP, requalif = le Z) ; requalifié Z35 (+ Z350 en das_obligatoire) ; Z03 sans DR -> Z autonome ; double Z admis ; Z09 × Z94 -> le Z94 prend le mdp, diag2 vide, requalif = Z090 ; DP hors Z à DR rempli : inchangé",
   { u <- function(cas){ f <- pd[pd$ident %in% IDENT_Z[[cas]], ]; c(nrow(f), unique(paste(f$mdp, f$diag2, f$requalif, f$das_obligatoire, sep = "|"))) }
     identical(u("sans_dr_autonome"), c("8", "Z431|NA|NA|NA")) && identical(u("sans_dr_avec_maladie"), c("8", "Z940|N185|NA|NA")) && identical(u("requalif_z03"), c("8", "DP|K359|Z038|NA")) &&
       identical(u("requalif_z35"), c("8", "DP|O244|Z350|Z350")) && identical(u("requalif_z03_autonome"), c("8", "Z038|NA|NA|NA")) && identical(u("double_z_admis"), c("8", "Z421|Z853|NA|NA")) &&
       identical(u("double_z_s2"), c("8", "Z940|NA|Z090|NA")) && identical(u("dp_hors_z_dr_perdu"), c("1", "DP|J449|NA|NA")) &&
       # §35 (Q165) — Z imposé : le Z garde le mdp (jamais requalifié), le symptôme reste en diag2 ; bilan préopératoire : diag2 vide, l'affection en DAS obligatoire
       identical(u("z_impose_maladie"), c("8", "Z04801|G473|NA|NA")) && identical(u("z_impose_symptome"), c("8", "Z04801|R0683|NA|NA")) && identical(u("z_impose_das"), c("8", "Z04802|NA|NA|N390")) })
CAS_ECARTES <- c("dr_requis_absent", "dr_requis_symptome", "requalif_z35_sans_dr", "double_z_ecarte", "quarantaine", "a_arbitrer", "hors_referentiel", "dr_hors_champ", "z_impose_das_dr_z")
ok("Q3 actée — écart À L'EXTRACTION : AUCUN séjour écarté dans prep_data transmise (une fixture par motif d'écart, dont le motif « Z imposé affection en DAS × DR en Z » depuis le §35) ; comptes EXACTS au méta d'extraction (00_partiels/_meta.yaml, champ regle_z, par année) par MOTIF × CODE DP ; Z autonomes, requalifiés, conformes en Z et compteur Q-a (DP hors Z à DR rempli) exacts ; années sans fixture : zéro écarté",
   { m <- yaml::read_yaml(FICHIER_PARTIELS_META())$regle_z; m26 <- m[["2026"]]; pc <- m26$ecartes_par_code; M <- MOTIFS_ECART_Z
     !any(pd$ident %in% unlist(IDENT_Z[CAS_ECARTES])) && setequal(names(IDENT_Z), fx$FIXTURES_Z$cas) && length(unlist(IDENT_Z[CAS_ECARTES])) == 18 &&
       m26$sejours == nrow(pd) + 18 && m26$ecartes == 18 && m26$z_autonomes == 24 && m26$requalifies == 24 && m26$dp_hors_z_avec_dr_perdu == 1 && m26$conformes == nrow(pd) - 48 &&
       m26$conformes_dont_dp_en_z == sum(pd_alea$mdp == "Z511") + 32 && setequal(names(m26$ecartes_par_motif), unname(M)) && all(unlist(m26$ecartes_par_motif) == 2) &&
       identical(pc[[M[["dr_absent"]]]], list(Z511 = 2)) && identical(pc[[M[["dr_symptome"]]]], list(Z511 = 2)) && identical(pc[[M[["requalif_sans_maladie"]]]], list(Z350 = 2)) && identical(pc[[M[["double_z"]]]], list(Z511 = 2)) &&
       identical(pc[[M[["quarantaine"]]]], list(Z712 = 2)) && identical(pc[[M[["a_arbitrer"]]]], list(Z450 = 2)) && identical(pc[[M[["hors_referentiel"]]]], list(Z370 = 2)) && identical(pc[[M[["dr_hors_champ"]]]], list(Z511 = 2)) && identical(pc[[M[["z_impose_das_dr_z"]]]], list(Z04802 = 2)) &&
       all(vapply(m[setdiff(names(m), "2026")], function(x) x$ecartes == 0 && x$z_autonomes == 0 && x$requalifies == 0, logical(1))) })
pd17 <- pRatihque::atihble(conn, "prep_data_17") |> dplyr::collect()
ok("millésime 17 : mêmes colonnes, raac NA, une ligne par ident", identical(names(pd17), names(pd)) && all(is.na(pd17$raac)) && !any(duplicated(pd17$ident)))
ok("magasin 00_partiels : 4 parquet + _meta.yaml (clés bloquantes)",
   setequal(list.files(DIR_PARTIELS), c("catalogue_partiel_CHRU_17.parquet", "catalogue_partiel_CHRU_26.parquet", "catalogue_partiel_CH_17.parquet", "catalogue_partiel_CH_26.parquet", "_meta.yaml")) && yaml::read_yaml(FICHIER_PARTIELS_META())$magasin == "partiels")
ok("arborescence par étapes : 10_references (9 ref_* + _meta.yaml + la référence importée ref_codes_kit et son méta), 30_courts (le tirable ref_pivots_courts + _meta.yaml), 20_catalogue (monofichier + méta + rapport), 90_diagnostics (apports, recouvrement, mémoire par profil)",
   setequal(list.files(DIR_REFERENCES), c(nom_ref(setdiff(NOMS_REFS, "ref_pivots_courts")), "_meta.yaml", nom_ref(NOM_REF_KIT), NOM_REF_KIT %+% "_meta.yaml")) && setequal(list.files(DIR_COURTS), c("ref_pivots_courts.parquet", "_meta.yaml")) && all(grepl("^ref_", nom_ref(NOMS_REFS))) && yaml::read_yaml(FICHIER_REFERENCES_META())$magasin == "references" &&
     all(c("catalogue_longs_seuil.parquet", "catalogue_longs_seuil_meta.yaml", "rapport_extraction.txt") %in% list.files(DIR_CATALOGUE_M)) &&
     all(c("diagnostic_apports.csv", "recouvrement.csv", "diagnostic_memoire_diagnostic.csv") %in% list.files(DIR_DIAGNOSTICS)) &&
     basename(sub("/$", "", DIR_PARTIELS)) == "00_partiels" && basename(sub("/$", "", DIR_REFERENCES)) == "10_references" && basename(sub("/$", "", DIR_CATALOGUE_M)) == "20_catalogue" && basename(sub("/$", "", DIR_COURTS)) == "30_courts")
ap1 <- utils::read.csv(FICHIER_APPORTS())
ok("diagnostic_apports : 4 lignes calculées, stats du partiel seul (sans colonnes cumul), ordre types × années",
   nrow(ap1) == 4 && all(ap1$statut == "calculé") && identical(names(ap1), c("etbs", "an", "statut", "nb_lignes_partiel", "sum_n_partiel", "nb_diag2_partiel", "nb_diag2_nouveaux")) &&
     identical(ap1$etbs, c("CHR/U", "CHR/U", "CH", "CH")) && identical(ap1$an, c(17L, 26L, 17L, 26L)) && ap1$nb_diag2_nouveaux[1] == ap1$nb_diag2_partiel[1] && all(ap1$sum_n_partiel >= ap1$nb_lignes_partiel))
# refs : contrôles de contenu
df_das_ref <- arrow::read_parquet(file.path(DIR_REFERENCES, "ref_das_aigu.parquet"))
ok("ref_das_aigu : strate + das + n, sans diabète/I10/astérisques", all(c("mode_hospit","sexe","cage","racine","ghm2","diag2","das","n") %in% names(df_das_ref)) && nrow(df_das_ref) > 0 &&
     !any(df_das_ref$das %in% c(code_did, code_dnid, code_dnid_ins, codes_astrisques_diabete, "I10")))
df_chro <- arrow::read_parquet(file.path(DIR_REFERENCES, "ref_das_chronique.parquet"))
ok("ref_das_chronique : Patho_chro, néo-codes appliqués", all(df_chro$type_liste == "Patho_chro") && !any(df_chro$das %in% c(code_did, code_dnid, code_dnid_ins)) && any(df_chro$das %in% neo_codes_diabete))
df_nbc <- arrow::read_parquet(file.path(DIR_REFERENCES, "ref_nb_chroniques.parquet"))
ok("ref_nb_chroniques : zéros inclus, total = séjours longs distincts", any(df_nbc$nb_chro == 0) && sum(df_nbc$nb) == nrow(dplyr::distinct(pd |> dplyr::filter(duree > DUREE_MIN_REF), ident, cage, sexe)))
df_imp <- arrow::read_parquet(file.path(DIR_REFERENCES, "ref_substitution_imprecis.parquet"))
ok("§7.5 : catégories imprécises, niveau joint, seuil", all(df_imp$cat %in% c("I50","J44","N18")) && all(c("cat","code","cage","sexe","nb","niveau","imprecis") %in% names(df_imp)) && all(df_imp$nb >= SEUIL_REF_IMPRECIS) && any(df_imp$code == "N185"))
df_pair <- arrow::read_parquet(file.path(DIR_REFERENCES, "ref_paires_chroniques.parquet"))
ok("§7.6 : paires das_a < das_b, seuil", nrow(df_pair) > 0 && all(df_pair$das_a < df_pair$das_b) && all(df_pair$nb >= SEUIL_REF_PAIRES))
df_pc <- arrow::read_parquet(FICHIER_PIVOTS_COURTS())
ok("pivots_courts : pivots + nb > seuil ; le TIRABLE vit dans 30_courts (+ _meta.yaml : ANS_COURTS, seuils), pas dans 10_references",
   all(c(PIVOTS_COURTS, "nb") %in% names(df_pc)) && all(df_pc$nb > SEUIL_PIVOT) && nrow(df_pc) > 0 && grepl("/30_courts/ref_pivots_courts\\.parquet$", FICHIER_PIVOTS_COURTS()) &&
     !file.exists(file.path(DIR_REFERENCES, "ref_pivots_courts.parquet")) && file.exists(FICHIER_COURTS_META()) && identical(unlist(yaml::read_yaml(FICHIER_COURTS_META())$ANS_COURTS), 26L) && yaml::read_yaml(FICHIER_COURTS_META())$n_pivots == nrow(df_pc))
ok("ref_v_admin_longs : photographie SANS nbda (décision revue clinique), colonnes = clés CLES_ADMIN_LONGS + admin + duree + effectif n ; méta des références porte CLES_ADMIN_LONGS, ANS_COURTS, DUREE_LONGS / DUREE_COURTS",
   { va <- arrow::read_parquet(file.path(DIR_REFERENCES, "ref_v_admin_longs.parquet")); mr <- yaml::read_yaml(FICHIER_REFERENCES_META())
     !"nbda" %in% names(va) && setequal(names(va), c(CLES_ADMIN_LONGS, COLS_ADMIN, COLS_REGLE_Z, "duree", "n")) && !anyDuplicated(va[, setdiff(names(va), "n")]) && all(va$n >= 1) && identical(unlist(mr$CLES_ADMIN_LONGS), CLES_ADMIN_LONGS) && identical(unlist(mr$ANS_COURTS), 26L) &&
       identical(as.integer(unlist(mr$DUREE_LONGS)), as.integer(DUREE_LONGS)) && identical(as.integer(unlist(mr$DUREE_COURTS)), as.integer(DUREE_COURTS)) })
ok("Q72 : aucun candidat admin hors du périmètre de durée de sa branche (longs : DUREE_LONGS ; courts : DUREE_COURTS), la base contenant des séjours des deux durées pour un même profil ; effectifs n = séjours (somme == séjours du périmètre)",
   { va <- arrow::read_parquet(file.path(DIR_REFERENCES, "ref_v_admin_longs.parquet")); vc <- arrow::read_parquet(file.path(DIR_REFERENCES, "ref_v_admin_courts.parquet"))
     pd <- dplyr::collect(dplyr::tbl(conn, "prep_data_26")); prof <- do.call(paste, pd[, CLES_ADMIN_LONGS])
     all(va$duree %in% DUREE_LONGS) && all(vc$duree %in% DUREE_COURTS) && sum(va$n) == sum(pd$duree %in% DUREE_LONGS) && sum(vc$n) == sum(pd$duree %in% DUREE_COURTS) &&
       length(intersect(unique(prof[pd$duree %in% DUREE_COURTS]), unique(prof[pd$duree %in% DUREE_LONGS]))) > 0 })
ok("type_unite côté courts (§26) : ref_v_admin_courts photographié AVEC type_unite (doctrine UHCD de prep_data), ref_v_admin_longs sans ; effectifs par (strate × type_unite) == séjours courts de prep_data (hors E66x convertis) ; des strates portent UHCD ET HC ; filtre de durée et somme des effectifs inchangés ; méta des références porte COLS_ADMIN_COURTS",
   { vc <- arrow::read_parquet(file.path(DIR_REFERENCES, "ref_v_admin_courts.parquet")); va <- arrow::read_parquet(file.path(DIR_REFERENCES, "ref_v_admin_longs.parquet")); mr <- yaml::read_yaml(FICHIER_REFERENCES_META())
     pd <- dplyr::collect(dplyr::tbl(conn, "prep_data_26")); pdc <- pd[pd$duree %in% DUREE_COURTS & !grepl("^E66", pd$diag2), ]; cles <- c("mode_hospit", "sexe", "cage", "ghm2", "diag2", "duree", "type_unite")
     att <- pdc |> dplyr::count(dplyr::across(dplyr::all_of(cles)), name = "n_att"); obs <- vc[!grepl("^E66", vc$diag2), ] |> dplyr::summarise(n_obs = sum(n), .by = dplyr::all_of(cles))
     j <- dplyr::full_join(att, obs, by = cles); multi <- vc |> dplyr::summarise(k = dplyr::n_distinct(type_unite), .by = dplyr::all_of(c("mode_hospit", "sexe", "cage", "ghm2", "diag2", "duree")))
     cat("   photographie courts :", nrow(vc), "combinaisons ;", sum(multi$k >= 2), "strates avec plusieurs types d'unité ; UHCD :", sum(vc$n[vc$type_unite == "UHCD"]), "séjours\n")
     "type_unite" %in% names(vc) && !"type_unite" %in% names(va) && setequal(names(vc), c(PIVOTS_COURTS, COLS_ADMIN_COURTS, COLS_REGLE_Z, "n")) && all(!is.na(vc$type_unite)) && all(vc$duree %in% DUREE_COURTS) &&
       nrow(j) == nrow(att) && !any(is.na(j$n_obs)) && all(j$n_att == j$n_obs) && any(multi$k >= 2) && "UHCD" %in% vc$type_unite && sum(vc$n) == sum(pd$duree %in% DUREE_COURTS) &&
       identical(unlist(mr$COLS_ADMIN_COURTS), COLS_ADMIN_COURTS) && !"type_unite" %in% PIVOTS_COURTS })
ok("statut des références au méta du magasin 10_references (Q88, Q93 actées, §26.7) : un statut par référence ; ref_substitution_imprecis et ref_paires_chroniques exportables (8 internes — dont ref_z_autonomes, §29 — / 2 exportables) ; photographies v_admin (non seuillées) internes ; toutes les autres internes par défaut",
   { mr <- yaml::read_yaml(FICHIER_REFERENCES_META()); st <- unlist(mr$statut)
     setequal(names(st), setdiff(NOMS_REFS, "ref_pivots_courts")) && st[["ref_substitution_imprecis"]] == "exportable" && st[["ref_paires_chroniques"]] == "exportable" && st[["ref_v_admin_courts"]] == "interne" && st[["ref_v_admin_longs"]] == "interne" &&
       sum(st == "exportable") == 2 && sum(st == "interne") == 8 && st[["ref_z_autonomes"]] == "interne" && all(st %in% c("exportable", "interne")) })
ok("ref_comp_diabete : effectifs bruts (pas de pénalisation côté extraction)", { r <- arrow::read_parquet(file.path(DIR_REFERENCES, "ref_comp_diabete.parquet")); all(r$nb == round(r$nb)) && all(c("cage","diabete","comp","nb") %in% names(r)) })
cat1 <- lire_cat(DIR_CATALOGUE_M)
ok("catalogue seuil : poids > SEUIL_PIVOT, pas de colonne n, graine <= K sans diabète/I10",
   all(cat1$poids > SEUIL_PIVOT) && !"n" %in% names(cat1) && all(lengths(split_das(cat1$diagnostic_associes)) <= K_GRAINE_LONGS) &&
     !any(unlist(split_das(cat1$diagnostic_associes)) %in% c(code_did, code_dnid, code_dnid_ins, "I10")))
meta1 <- yaml::read_yaml(FICHIER_CATALOGUE_MONO_META())
ok("meta.yaml cohérent avec le profil et la surcharge", meta1$PROFIL == "diagnostic" && identical(unlist(meta1$ANS_HISTORIQUE), c(17L, 26L)) && meta1$SEUIL_PIVOT == 1 &&
     meta1$nb_lignes == nrow(cat1) && meta1$MODE_SELECTION == "quota_dp" && meta1$K_GRAINE_LONGS == K_GRAINE_LONGS && meta1$plan_iterations_calculees == 4)
# --- conversion E669 -> E660 (CONVERSION_E669 = TRUE par défaut)
sans_e669 <- function(df, cols) compter_e669(df, cols) == 0
ok("conversion : aucun ^E669 dans le catalogue (diag2, graines)", CONVERSION_E669 && sans_e669(cat1, c("diag2", "diagnostic_associes")) && any(grepl("^E660", cat1$diag2)))
ok("conversion : aucun ^E669 dans les refs (aigu, chronique, paires, imprécis, pivots, v_admin)",
   sans_e669(df_das_ref, c("diag2", "das")) && sans_e669(df_chro, c("diag2", "das")) && sans_e669(df_pair, c("das_a", "das_b")) &&
     sans_e669(df_imp, "code") && sans_e669(df_pc, "diag2") &&
     sans_e669(arrow::read_parquet(file.path(DIR_REFERENCES, "ref_v_admin_courts.parquet")), "diag2") && sans_e669(arrow::read_parquet(file.path(DIR_REFERENCES, "ref_v_admin_longs.parquet")), "diag2"))
ok("conversion : somme des n inchangée sur le catalogue agrégé, distribution E660x exportée",
   ETAPES_ENV$impact_e669$n_total_avant == ETAPES_ENV$impact_e669$n_total_apres && ETAPES_ENV$impact_e669$e669_diag2_suffixe + ETAPES_ENV$impact_e669$e669_graine_suffixe > 0 &&
     file.exists(file.path(DIR_REFERENCES, "ref_distribution_e660.parquet")) && nrow(arrow::read_parquet(file.path(DIR_REFERENCES, "ref_distribution_e660.parquet"))) > 0)
ok("conversion : les partiels restent en codes BRUTS (E669 présents)",
   any(vapply(list.files(DIR_PARTIELS, pattern = "_26\\.parquet$", full.names = TRUE), function(f){ d <- arrow::read_parquet(f); compter_e669(d, c("diag2", "diagnostic_associes")) > 0 }, logical(1))))
ok("conversion : cas de fusion sous-seuil -> au-dessus (GHM 88M991, DP E6690 + E6600 -> E6600, n = 2 > 1)",
   { f <- cat1[cat1$ghm2 == "88M991", ]; nrow(f) == 1 && f$diag2 == "E6600" && f$poids == 2 && ETAPES_ENV$impact_e669$profils_entres >= 1 })
ok("conversion : paires das_a < das_b, aucune paire identique", all(df_pair$das_a < df_pair$das_b))
ok("conversion : meta.yaml porte CONVERSION_E669 et BARE_E669_DEFAUT, rapport d'extraction écrit",
   isTRUE(meta1$CONVERSION_E669) && meta1$BARE_E669_DEFAUT == "0" && file.exists(FICHIER_RAPPORT_EXTRACTION()) &&
     any(grepl("ENTRÉS par fusion", readLines(FICHIER_RAPPORT_EXTRACTION()))))
ok("aucune ligne niveau séjour exportée (pas de colonne ident dans les parquets des magasins)",
   !any(vapply(c(list.files(DIR_REFERENCES, pattern = "\\.parquet$", full.names = TRUE), list.files(DIR_CATALOGUE_M, pattern = "\\.parquet$", full.names = TRUE)), function(f) "ident" %in% names(arrow::read_parquet(f, as_data_frame = FALSE)), logical(1))))
# --- chantier mémoire : P1 équivalence, P2 catalogue deux étages, P3 libération
cat("\n# mémoire : équivalence P1, catalogue deux étages, recouvrement, libération\n")
prep_scenarios2_ancien_20260912<-function(an,type_etbs,nb_journees_aut,nbda_aut,nb_assoc_das,pivots){
  
  anseqta = anseqta_de(an)
  
  
  pRatihque::atihble(conn, 'prep_data_' %+% an ) |>
    dplyr::filter(prep_sc==1) |> 
    dplyr::distinct(ident,prep_sc) |> dplyr::rename(sc= prep_sc) |> 
    dplyr::full_join(pRatihque::atihble(conn, 'prep_data_' %+% an )) |>
    dplyr::mutate(sc = ifelse(is.na(sc),0,1)) |> 
    dplyr::filter(! (prep_sc==0 & sc==1)) |>
    dplyr::filter(categ_pmsi %in% type_etbs,nbda%in%1:nbda_aut,duree %in%nb_journees_aut) |> 
    dplyr::rename(rum =  rumdudp) |> 
    dplyr::left_join(pRatihque::atihble(conn, "PRD_VUE_MCOBL_20" %+% an %+% '.diag') |> 
                       dplyr::filter(typ_diag==5,!diag%in%c(code_dnid_ins,code_dnid,code_did,
                                                            codes_astrisques_diabete,"I10")) |> 
                       dplyr::rename(das = diag) ) |> 
    dplyr::distinct_at(c("ident",pivots,"das")) |>
    
                    
    dplyr::left_join( pRatihque::atihble(conn, 'prd_vue_nompmsi.mco_diag_niveau') |> dplyr::filter(!!dplyr::sym("v20"%+% anseqta)>1) |>   # §5.8 (ex v2025>1)
                        dplyr::select(dplyr::all_of(c("code","v20"%+% anseqta))) |> 
                        dplyr::rename(das = code,niveau = !!dplyr::sym("v20"%+% anseqta))
    ) |> 
    
    dplyr::collect() -> df_das
  
  
  df_das |> 
    dplyr::mutate(niveau = ifelse(is.na(niveau),"0",niveau)) |> 
    dplyr::mutate(nb_das = dplyr::n(),.by= dplyr::all_of(c(pivots,"das"))) -> df_das
  
  df_das |> 
    dplyr::arrange(ident,dplyr::desc(niveau),dplyr::desc(nb_das),das) |>   # §5.9 : `das` en dernier critère (ordre total)
    dplyr::group_by(ident) |> 
    dplyr::slice(1:nb_assoc_das) -> df_das
  
  df_das |> 
    dplyr::group_by_at(c("ident",pivots)) |> 
    dplyr::arrange(das) |> 
    dplyr::summarise(diagnostic_associes = paste0(das,collapse = " "),.groups="drop") |> 
    dplyr::ungroup() |> 
    dplyr::summarise(n = dplyr::n(),.by=dplyr::all_of(c(pivots,"diagnostic_associes"))) -> df_cases
  
  return(df_cases)
  
  
}

comparer <- function(a, b) identical(as.data.frame(dplyr::arrange(tibble::as_tibble(a), dplyr::across(dplyr::everything()))),
                                     as.data.frame(dplyr::arrange(tibble::as_tibble(b), dplyr::across(dplyr::everything()))))
for(cas in list(list("CHR/U", 26L, 2L), list("CH", 17L, 2L), list("CHR/U", 26L, 3L))){
  anc <- prep_scenarios2_ancien_20260912(cas[[2]], cas[[1]], DUREE_LONGS, NBDA_MAX, cas[[3]], PIVOTS_LONGS)
  nv_m <- prep_scenarios2(cas[[2]], cas[[1]], DUREE_LONGS, NBDA_MAX, cas[[3]], PIVOTS_LONGS, TRUE)
  nv_u <- prep_scenarios2(cas[[2]], cas[[1]], DUREE_LONGS, NBDA_MAX, cas[[3]], PIVOTS_LONGS, FALSE)
  ok(sprintf("P1 équivalence %s %s k=%d : nouvelle chaîne (morceaux) == ancienne", cas[[1]], cas[[2]], cas[[3]]), comparer(anc, nv_m) && nrow(anc) > 0)
  ok(sprintf("P1 équivalence %s %s k=%d : collect unique == ancienne", cas[[1]], cas[[2]], cas[[3]]), comparer(anc, nv_u))
}
ok("partiel écrit par le run == ancienne chaîne (partiels antérieurs valides)",
   comparer(arrow::read_parquet(file.path(DIR_PARTIELS, "catalogue_partiel_CH_17.parquet")), prep_scenarios2_ancien_20260912(17L, "CH", DUREE_LONGS, NBDA_MAX, K_GRAINE_LONGS, PIVOTS_LONGS)))
tk <- pRatihque::atihble(conn, "prep_topk_tmp") |> dplyr::collect()
ok("prep_topk_tmp : au plus k lignes par ident, colonnes étroites (ident, pivots, das)",
   max(table(tk$ident)) <= 3 && identical(names(tk), c("ident", PIVOTS_LONGS, "das")))
ok("invariant morceaux : un ident n'apparaît que dans une seule cage", all((tk |> dplyr::distinct(ident, cage) |> dplyr::count(ident))$n == 1))
ok("prep_topk_tmp : une seule table (pas d'empilement), écrasée par la dernière itération (CHR/U 26 k=3 ci-dessus)",
   sum(temp_tables(conn) == "prep_topk_tmp") == 1 && all(tk$ident %in% (pRatihque::atihble(conn, "prep_data_26") |> dplyr::filter(categ_pmsi == "CHR/U") |> dplyr::distinct(ident) |> dplyr::collect())$ident))
# catalogue deux étages == ancien flux (bind_rows global -> conversion -> ré-agrégation -> seuil)
ancien_flux <- function(fichiers, conversion){
  d <- dplyr::bind_rows(lapply(fichiers, arrow::read_parquet)) |> dplyr::summarise(n = sum(n), .by = dplyr::all_of(c(PIVOTS_LONGS, "diagnostic_associes")))
  if(conversion){
    dist <- arrow::read_parquet(file.path(DIR_REFERENCES, "ref_distribution_e660.parquet"))
    d <- d |> convertir_e669_comptes("diag2", c(setdiff(PIVOTS_LONGS, "diag2"), "diagnostic_associes"), "n", dist, BARE_E669_DEFAUT) |>
      convertir_e669_combo("diagnostic_associes", PIVOTS_LONGS, "n", dist, BARE_E669_DEFAUT)
  }
  d |> dplyr::inner_join(d |> dplyr::summarise(nb = sum(n), .by = dplyr::all_of(PIVOTS_LONGS_SEUIL)), by = PIVOTS_LONGS_SEUIL) |>
    dplyr::filter(nb > SEUIL_PIVOT) |> dplyr::select(-n) |> dplyr::rename(poids = nb)
}
ok("P2 catalogue deux étages == ancien flux (conversion TRUE, fixture de fusion E669 incluse)",
   comparer(cat1, ancien_flux(file.path(DIR_PARTIELS, ETAPES_ENV$plan$iterations$fichier), TRUE)) && any(cat1$ghm2 == "88M991"))
ok("recouvrement.csv : (CHR/U 17->26) ok avec parts dans [0,1], (CH 24->25) non calculable",
   { r <- utils::read.csv(FICHIER_RECOUVREMENT()); nrow(r) == 2 && r$statut[1] == "ok" && r$part_combos_B_vues[1] >= 0 && r$part_combos_B_vues[1] <= 1 &&
     r$nb_B[1] == ap1$nb_lignes_partiel[2] && grepl("non calculable", r$statut[2]) })
ok("diagnostic_memoire.csv : schéma, mesures par morceau / partiel / ref / étage",
   { m <- utils::read.csv(FICHIER_DIAG_MEMOIRE()); all(c("etiquette", "horodatage", "taille_objet_mo", "memoire_utilisee_go", "pic_go", "alerte") %in% names(m)) &&
     any(grepl("morceau", m$etiquette)) && any(grepl("^partiel ", m$etiquette)) && any(grepl("^ref ref_v_admin_longs", m$etiquette)) && any(grepl("étage 1", m$etiquette)) && any(grepl("catalogue final", m$etiquette)) })
ok("P3 : aucun objet ref ni cache brut vivant après l'extraction", !exists("df_ref") && !exists("brute", envir = CACHE_E669) && !exists("pivots_bruts") && !exists("combos") && !exists("df_prep_scenarios") && !exists("df_prep_scenarios_seuil"))
fermer()

# =============================================================== SESSION 2 ==
cat("\n# session 2 : reconnexion, année 20 ajoutée -> seules les itérations manquantes ; catalogue régénéré (périmètre étendu : FORCER_CATALOGUE)\n")
surcharger("ANS_HISTORIQUE <- c(17L, 20L, 26L)")
err <- tryCatch({ invisible(sortie(lancer("extraction.R"))); NULL }, error = function(e) conditionMessage(e))
plan2 <- ETAPES_ENV$plan; tt2 <- temp_tables(conn); ap2 <- utils::read.csv(FICHIER_APPORTS()); fermer()   # prep_data, refs et partiels ont tourné ; la garde du catalogue a stoppé ensuite
ok("garde du magasin catalogue : périmètre étendu sans FORCER_CATALOGUE -> stop nommant ANS_HISTORIQUE, le drapeau, la soupape et l'alignement", !is.null(err) && grepl("magasin partagé catalogue", err) && grepl("ANS_HISTORIQUE : magasin = 17,26 ; courant = 17,20,26", err) && grepl("FORCER_CATALOGUE", err) && grepl("CHEMINS_SURCHARGES", err) && grepl("aligner ANS_HISTORIQUE", err))
ok("plan session 2 : 2 itérations (CHR/U 20, CH 20), 0 ref, année 20 seule, pas de prep_das_chronique",
   sum(plan2$iterations$a_faire) == 2 && all(plan2$iterations$an[plan2$iterations$a_faire] == 20) && !any(plan2$refs$a_faire) && identical(plan2$annees_a_preparer, 20L) && !plan2$prep_das_chronique)
ok("seule prep_data_20 recréée (plus la table top-k unique de l'itération, et les deux tables uniques de la règle mdp / diag2 : prep_brut_tmp, regle_z_tmp — §29)", setequal(tt2, c("prep_data_20", "prep_topk_tmp", "prep_brut_tmp", "regle_z_tmp")))
surcharger("ANS_HISTORIQUE <- c(17L, 20L, 26L)", "FORCER_CATALOGUE <- TRUE")
log2 <- sortie(lancer("extraction.R"))
ok("FORCER_CATALOGUE : magasin régénéré (message), méta du magasin au nouveau périmètre ; partiels et refs déjà là (rien à faire)", any(grepl("FORCER_CATALOGUE : magasin partagé régénéré", log2)) && identical(unlist(yaml::read_yaml(FICHIER_CATALOGUE_MONO_META())$ANS_HISTORIQUE), c(17L, 20L, 26L)) && ETAPES_ENV$plan$rien_a_faire)
ok("refs sautées (message)", any(grepl("ref ref_das_aigu : présente, sautée", log2)))
surcharger("ANS_HISTORIQUE <- c(17L, 20L, 26L)")   # le drapeau FORCER_CATALOGUE ne vaut que pour la régénération de la session 2
ok("diagnostic_apports : 6 lignes, relu pour 17/26 et calculé pour 20 (première tentative de la session 2)",
   nrow(ap2) == 6 && identical(ap2$statut[ap2$an == 20], c("calculé", "calculé")) && all(ap2$statut[ap2$an != 20] == "relu"))
cat_multi <- lire_cat(DIR_CATALOGUE_M)
ok("catalogue étendu (3 années > 2 années)", nrow(cat_multi) > nrow(cat1))
fermer()

# ------------------------------------------------ run mono-session (projet 2) --
cat("\n# run mono-session (3 années d'un coup) : identité du catalogue\n")
proj2 <- creer_projet("projet_v8_mono"); Sys.setenv(SCENARIOS_PMSI_PATH = proj2)
log_mono <- sortie(lancer("extraction.R"))
ok("mono-session : 6 itérations calculées", sum(ETAPES_ENV$plan$iterations$a_faire) == 6)
cat_mono <- lire_cat(DIR_CATALOGUE_M)
ok("identité du catalogue final multi-sessions == mono-session", identical(cat_multi, cat_mono))
ok("identité des partiels (CH, 20)", identical(arrow::read_parquet(file.path(DIR_PARTIELS, "catalogue_partiel_CH_20.parquet")),
                                                arrow::read_parquet(file.path(proj, "results", "00_partiels", "catalogue_partiel_CH_20.parquet"))))
fermer()
Sys.setenv(SCENARIOS_PMSI_PATH = proj)

# =============================================================== SESSION 3 ==
cat("\n# session 3 : tout présent -> rien à faire\n")
log3 <- sortie(lancer("extraction.R"))
ok("plan : rien à faire, message explicite", ETAPES_ENV$plan$rien_a_faire && any(grepl("TOUT EST A JOUR", log3)))
ok("aucune table temporaire créée", length(temp_tables(conn)) == 0)
ok("catalogue sauté (magasin à jour, mêmes paramètres) et identique", any(grepl("catalogue déjà à jour", log3)) && identical(lire_cat(DIR_CATALOGUE_M), cat_multi))
fermer()

# ------------------------------------------------ FORCER_REFS --
cat("\n# FORCER_REFS\n")
mt_avant <- file.info(vapply(NOMS_REFS, FICHIER_REF, character(1)))$mtime; Sys.sleep(1.1)
surcharger("ANS_HISTORIQUE <- c(17L, 20L, 26L)", "FORCER_REFS <- TRUE")
invisible(sortie(lancer("extraction.R")))
ok("FORCER_REFS : 9 refs recalculées, 0 itération, année AN_REF seule, prep_das_chronique",
   all(ETAPES_ENV$plan$refs$a_faire) && !any(ETAPES_ENV$plan$iterations$a_faire) && identical(ETAPES_ENV$plan$annees_a_preparer, 26L) && ETAPES_ENV$plan$prep_das_chronique)
ok("tables temporaires : prep_data_26 et prep_das_chro_26 uniquement (plus les deux tables uniques de la règle mdp / diag2 : prep_brut_tmp, regle_z_tmp — §29)", setequal(temp_tables(conn), c("prep_data_26", "prep_das_chro_26", "prep_brut_tmp", "regle_z_tmp")))
ok("refs réécrites (mtime), tirable courts compris", all(file.info(vapply(NOMS_REFS, FICHIER_REF, character(1)))$mtime > mt_avant))
fermer()

# ------------------------------------------------ garde-fou partiels_meta --
cat("\n# garde-fou partiels_meta\n")
surcharger("ANS_HISTORIQUE <- c(17L, 20L, 26L)", "K_GRAINE_LONGS <- 3L")
err <- tryCatch({ invisible(sortie(lancer("extraction.R"))); NULL }, error = function(e) conditionMessage(e))
ok("K_GRAINE_LONGS différent -> stop() de la garde du magasin 00_partiels (drapeau FORCER_PARTIELS)", !is.null(err) && grepl("K_GRAINE_LONGS", err) && grepl("00_partiels", err) && grepl("FORCER_PARTIELS", err))
fermer()

# ------------------------------------------------ reprise des partiels --
cat("\n# reprise des partiels\n")
unlink(file.path(DIR_PARTIELS, "catalogue_partiel_CH_20.parquet"))
surcharger("ANS_HISTORIQUE <- c(17L, 20L, 26L)")
invisible(sortie(lancer("extraction.R")))
ok("un partiel supprimé -> 1 itération, année 20", sum(ETAPES_ENV$plan$iterations$a_faire) == 1 && identical(ETAPES_ENV$plan$annees_a_preparer, 20L))
ok("catalogue identique après reprise", identical(lire_cat(DIR_CATALOGUE_M), cat_multi))
fermer()

# ------------------------------------------------ CONVERSION_E669 = FALSE (toggle effectif) --
cat("\n# CONVERSION_E669 = FALSE : E669 présents, partiels bruts identiques\n")
proj3 <- creer_projet("projet_v8_noconv"); Sys.setenv(SCENARIOS_PMSI_PATH = proj3)
surcharger("ANS_HISTORIQUE <- c(17L, 26L)", "CONVERSION_E669 <- FALSE")
invisible(sortie(lancer("extraction.R")))
cat_nc <- lire_cat(DIR_CATALOGUE_M)
ok("toggle FALSE : ^E669 présents dans le catalogue et les refs", compter_e669(cat_nc, c("diag2", "diagnostic_associes")) > 0 &&
     compter_e669(arrow::read_parquet(file.path(DIR_REFERENCES, "ref_das_chronique.parquet")), "das") > 0 && !isTRUE(yaml::read_yaml(FICHIER_CATALOGUE_MONO_META())$CONVERSION_E669))
ok("toggle FALSE : le cas de fusion n'entre pas au catalogue (deux profils n = 1 <= seuil)", !any(cat_nc$ghm2 == "88M991"))
ok("P2 catalogue deux étages == ancien flux (conversion FALSE)", comparer(cat_nc, ancien_flux(file.path(DIR_PARTIELS, ETAPES_ENV$plan$iterations$fichier), FALSE)))
ok("toggle FALSE : partiels bruts identiques à ceux du projet converti (cache indépendant du toggle)",
   identical(arrow::read_parquet(file.path(DIR_PARTIELS, "catalogue_partiel_CHRU_26.parquet")),
             arrow::read_parquet(file.path(proj, "results", "00_partiels", "catalogue_partiel_CHRU_26.parquet"))) &&
     compter_e669(arrow::read_parquet(file.path(DIR_PARTIELS, "catalogue_partiel_CHRU_26.parquet")), c("diag2", "diagnostic_associes")) > 0)
fermer()
Sys.setenv(SCENARIOS_PMSI_PATH = proj)
surcharger("ANS_HISTORIQUE <- c(17L, 20L, 26L)")
invisible(sortie(lancer("extraction.R")))   # replace la config du projet principal (plan : rien à faire)
fermer()

# =============================================================== TIRAGE (sans base) ==
cat("\n# tirage : phase sans base (mock interdit)\n")
options(pmsi_mock_interdit = TRUE)
ok("aucun appel pRatihque:: dans tirage.R", !any(grepl("pRatihque::", readLines(file.path(proj, "tirage.R")))))
log_t <- sortie(lancer("tirage.R"))
f_courts <- FICHIER_COURTS_CAMPAGNE(); f_longs <- FICHIER_LIVRABLE()
ok("sorties du tirage présentes aux emplacements par étapes : courts DE LA campagne (diagnostic/40_campagnes/C1/habille/courts + _meta), sélection (+ _meta.yaml), diagnostic/60_export_final (livrable + méta + revue + top30 + rapport)",
   all(file.exists(c(f_courts, FICHIER_COURTS_CAMPAGNE_META(), f_longs, FICHIER_LIVRABLE_META(), file.path(DIR_SELECTION(), c("selection_longs.parquet", "selection_longs_effectifs.csv", "_meta.yaml")), FICHIER_REVUE(), FICHIER_TOP30(), FICHIER_RAPPORT()))) &&
     grepl("/diagnostic/40_campagnes/C1/selection$", DIR_SELECTION()) && grepl("/diagnostic/60_export_final/scenarios_C1.parquet$", f_longs) && grepl("/diagnostic/40_campagnes/C1/habille/courts/scenarios_courts.parquet$", f_courts) &&
     !file.exists(file.path(DIR_COURTS, "scenarios_courts.parquet")) && length(list.files(DIR_COURTS)) == 2)
ok("chunks courts (40_campagnes/C1/chunks_courts) et longs (40_campagnes/C1/chunks) écrits", length(list.files(DIR_CHUNKS_COURTS(), pattern = "^courts_chunk_")) >= 1 && length(list.files(DIR_CHUNKS_LONGS(), pattern = "^longs_chunk_")) >= 1 && grepl("/40_campagnes/C1/chunks_courts$", DIR_CHUNKS_COURTS()))
ok("courts de campagne : ordre sélection -> courts dans tirage.R ; budget = RATIO_COURTS × volume longs attendu (ratio 1 : == 120 — §35 : 15 groupes × quota 8 = ceiling(120 / 15) depuis les fixtures « Z imposé » — mode quota_dp : les Z autonomes forment UN groupe, le bilan préopératoire le rejoint ; §29 : 13 × 10 = 130 ; avant : 8 DP × 15 = 120), source « ratio » en bannière ; scénarios gardés <= demandés ; méta du tirage courts",
   { mc <- yaml::read_yaml(FICHIER_COURTS_CAMPAGNE_META()); i_sel <- grep("\\[etape_selection_longs\\] début", log_t); i_c <- grep("\\[etape_tirage_courts\\] début", log_t)
     length(i_sel) == 1 && length(i_c) == 1 && i_sel < i_c && mc$budget == 120 && mc$source_budget == "ratio" && mc$scenarios_demandes == 120 && mc$scenarios_gardes <= 120 && yaml::read_yaml(FICHIER_SELECTION_META())$quota_par_dp == 8 && mc$scenarios_gardes > 0 && mc$campagne == "C1" &&
       any(grepl("budget courts = 120 \\(source : ratio", log_t)) && mc$n_pivots_tires <= mc$n_pivots_tirable && identical(unlist(mc$ANS_COURTS), 26L) })
ok("nommage : aucun nom daté ni _v8_ dans l'arborescence produite (la date vit dans les métas)", !any(grepl("_v8_|[0-9]{8}", list.files(PATH_RESULTS, recursive = TRUE))) && !is.null(yaml::read_yaml(FICHIER_LIVRABLE_META())$date) && !is.null(yaml::read_yaml(FICHIER_COURTS_META())$date))
sc_courts <- arrow::read_parquet(f_courts); sc_longs <- lire_longs()
ok("identité parquet relu / objet mémoire (volumétrie du rapport) ; livrable = courts embarqués + longs", nrow(sc_courts) == ETAPES_ENV$rapport$courts$n && nrow(sc_longs) == ETAPES_ENV$rapport$longs$n && nrow(sc_courts) > 0 && nrow(sc_longs) > 0 &&
     { liv <- lire_corpus_final(CAMPAGNE); nrow(liv) == nrow(sc_courts) + nrow(sc_longs) && names(liv)[1] == "branche" && meme_modulo_schema(as.data.frame(sc_courts), liv[liv$branche == "court", ]) })
ok("aucun objet df_scenarios vivant en fin de script", !exists("df_scenarios"))
sel <- arrow::read_parquet(file.path(DIR_SELECTION(), "selection_longs.parquet"))
mt <- yaml::read_yaml(FICHIER_SELECTION_META())
ok("quota_dp : quota exact par diag2, origine renseignée", all(table(sel$diag2) == mt$quota_par_dp) && all(grepl("^plancher_|^libre$", sel$origine)) && nrow(sel) == mt$volume_attendu)
ok("meta_tirage.yaml cohérent avec le profil", mt$PROFIL == "diagnostic" && mt$MODE_SELECTION == "quota_dp" && mt$BUDGET_TOTAL_LONGS == 120 && mt$CHUNK_SIZE_FIXE == 40 && mt$NB_CHUNKS_MAX == NB_CHUNKS_MAX && mt$nrow_catalogue == nrow(cat_multi))
ok("tirage longs indexé (quota_dp) : identique au tirage historique (comparé plus bas aux anciens scripts)", file.exists(f_longs))
ok("sidecars de chunking présents pour les deux branches, cohérents (chunk_size = 40, nb_chunks = fichiers)",
   { sc_c <- yaml::read_yaml(file.path(DIR_CHUNKS_COURTS(), "courts_chunks_meta.yaml")); sc_l <- yaml::read_yaml(file.path(DIR_CHUNKS_LONGS(), "longs_chunks_meta.yaml"))
     sc_c$chunk_size == 40 && sc_l$chunk_size == 40 && sc_c$nb_chunks == length(list.files(DIR_CHUNKS_COURTS(), pattern = "^courts_chunk_")) &&
       sc_l$nb_chunks == length(list.files(DIR_CHUNKS_LONGS(), pattern = "^longs_chunk_")) && sc_l$n == nrow(sel) && sc_c$nb_chunks > 1 && sc_l$nb_chunks > 1 })
ok("tirage : aucun ^E669 dans les sorties (diag2, graine, DAS), effectifs E660x au rapport",
   ETAPES_ENV$rapport$courts$e669_residuels == 0 && ETAPES_ENV$rapport$longs$e669_residuels == 0 && sans_e669(sc_courts, c("diag2", "diagnostic_associes")) &&
     sans_e669(sc_longs, c("diag2", "graine", "diagnostic_associes")) && any(grepl("effectifs E660x par classe", rap <- readLines(FICHIER_RAPPORT()))))
ok("contrôles §8.2 à zéro sur les deux branches", { cc <- ETAPES_ENV$rapport$courts$controles; cl <- ETAPES_ENV$rapport$longs$controles
   cc$doublons_categorie == 0 && cc$diabete_hors_flag == 0 && cc$i10_avec_hta_autres == 0 && cc$poids_sous_seuil == 0 &&
     cl$doublons_categorie == 0 && cl$diabete_hors_flag == 0 && cl$i10_avec_hta_autres == 0 && cl$poids_sous_seuil == 0 })
ok("longs : graine conservée (hors doublon de catégorie interne), HTA et diabète cohérents",
   all(mapply(function(g, d){ g <- setdiff(g, "NA"); all(g %in% d) || (any(duplicated(substr(g, 1, 3))) && g[1] %in% d) }, split_das(sc_longs$graine), split_das(sc_longs$diagnostic_associes))) &&   # §27 : la graine vide (« NA ») n'est plus recopiée dans les DAS
     all(mapply(function(h, d) h == "N" || "I10" %in% d || any(d %in% hta_autres), sc_longs$hta, split_das(sc_longs$diagnostic_associes))) &&
     all(mapply(function(f, d) f == "N" || any(substr(d,1,3) %in% c("E10","E11")), sc_longs$diabete_scenario, split_das(sc_longs$diagnostic_associes))))
# §29 : avec les fixtures Z la session « diagnostic » compte 15 groupes à quota 8 (§35 ; 13 à quota 10 au §29 ; 8 à quota 15 avant) et ne tire plus de profil à graine
# vide (17 profils sur 1 054 au catalogue) : la précondition « des profils à graine vide sont tirés » est exercée au BRAS TÉMOIN
# (plus bas, même sélection qu'avant le chantier), où elle reste vraie.
ok("doctrine kit §5 : plus aucun token « NA » dans diagnostic_associes (les deux branches) ; chaque token épouse le motif des codes (profils à graine vide réellement tirés : bras témoin §29)",
   !any(unlist(split_das(sc_longs$diagnostic_associes)) %in% c("NA", "")) && !any(unlist(split_das(sc_courts$diagnostic_associes)) %in% c("NA", "")) &&
     all(grepl(MOTIF_CODE_DAS, unlist(split_das(c(sc_longs$diagnostic_associes, sc_courts$diagnostic_associes))))) && !grepl(MOTIF_CODE_DAS, "NA") && grepl(MOTIF_CODE_DAS, "B24+0"))
rev <- readr::read_csv2(FICHIER_REVUE(), show_col_types = FALSE)
ok("courts : id_profil (k + 15 hex, recette id_courts_v1), id_scenario = id_profil-variante unique, hash_das ; recalculables ; variantes numérotées par pivot ; DPEC/TPEC/population/campagne/repli_admin portés",
   all(c("id_profil", "id_scenario", "hash_das") %in% names(sc_courts)) && all(grepl("^k[0-9a-f]{15}$", sc_courts$id_profil)) && identical(sc_courts$id_profil, id_profil_courts_de(sc_courts)) &&
     identical(sc_courts$id_scenario, id_scenario_de(sc_courts$id_profil, sc_courts$variante)) && !anyDuplicated(dplyr::distinct(sc_courts, id_scenario, mode_entree, mode_sortie, mdp)) &&
     { # §29 : hash_das = empreinte du jeu de DAS TIRÉ — étendue au code Z posé pour les Z autonomes (diag2 vide : hash du Z + DAS), et calculée AVANT l'ajout d'un DAS obligatoire à l'habillage (Z350 : « hash au tiré »)
       zc <- is.na(sc_courts$diag2); ob <- !is.na(sc_courts$das_obligatoire); sans_obl <- mapply(function(d, o) paste(setdiff(d, o), collapse = " "), split_das(sc_courts$diagnostic_associes), split_das(sc_courts$das_obligatoire))
       identical(sc_courts$hash_das[!zc & !ob], hash_das_de(sc_courts$diagnostic_associes[!zc & !ob])) && any(zc & !ob) && identical(sc_courts$hash_das[zc & !ob], hash_das_de(sc_courts$diagnostic_associes[zc & !ob], sc_courts$mdp[zc & !ob])) && !any(sc_courts$hash_das[zc] == hash_das_de(sc_courts$diagnostic_associes[zc])) &&
         any(ob & !zc) && identical(sc_courts$hash_das[ob & !zc], hash_das_de(sans_obl[ob & !zc])) && !any(sc_courts$hash_das[ob] == hash_das_de(sc_courts$diagnostic_associes[ob])) &&
         # §35 (Q165, Q171 actée) — bilan préopératoire Z04802 : Z autonome ET DAS obligatoire ; hash = le Z + les DAS TIRÉS, l'affection ajoutée après le tirage n'y entre pas
         identical(sc_courts$hash_das[zc & ob], hash_das_de(sans_obl[zc & ob], sc_courts$mdp[zc & ob])) && all(sc_courts$mdp[zc & ob] == "Z04802") } && !any(sc_courts$id_profil %in% sc_longs$id_profil) &&
     all(c("DPEC", "TPEC", "population", "campagne", "lettre", "repli_admin", "nb_variantes_demandees") %in% names(sc_courts)) && all(sc_courts$campagne == "C1") && all(sc_courts$repli_admin == 0) && !any(is.na(sc_courts$mode_entree)) &&
     !anyDuplicated(dplyr::distinct(sc_courts, id_profil, hash_das)) && all(sc_courts$variante >= 1))
ok("echantillon_revue.csv : <= 50 lignes, deux branches, libellés et [G] chez les longs",
   nrow(rev) <= 50 && setequal(unique(rev$branche), c("court", "long")) && any(grepl("\\[G\\]", rev$das_libelles[rev$branche == "long"])) &&
     all(c("dp_libelle", "das_libelles", "cmd", "type_unite") %in% names(rev)) && any(grepl("BPCO", rev$dp_libelle)))
ok("revue : id_scenario renseigné pour les courts (k…) comme pour les longs", all(grepl("^k[0-9a-f]{15}-[0-9]{3}$", rev$id_scenario[rev$branche == "court"])))
rap <- readLines(FICHIER_RAPPORT())
ok("rapport : meta en tête, table diag2 × type_unite, top 30, anomalies = 0", any(grepl("^== 0\\. Meta du catalogue", rap)) && any(grepl("PROFIL: diagnostic", rap)) &&
     any(grepl("effectifs sélectionnés diag2", rap)) && any(grepl("== 3\\. Top 30 DAS par CMD", rap)) && any(grepl("TOTAL anomalies = 0", rap)))
# reprise des chunks : identité bit à bit
ch_longs <- sort(list.files(DIR_CHUNKS_LONGS(), pattern = "^longs_chunk_", full.names = TRUE))
unlink(ch_longs[min(2, length(ch_longs))]); unlink(sort(list.files(DIR_CHUNKS_COURTS(), pattern = "^courts_chunk_", full.names = TRUE))[1])
log_t2 <- sortie(lancer("tirage.R"))
ok("reprise : sélection relue, chunks présents sautés", any(grepl("relue depuis", log_t2)) && any(grepl("déjà présent, sauté", log_t2)))
ok("reprise après suppression d'un chunk : courts de la campagne et livrable identiques bit à bit", identical(arrow::read_parquet(f_courts), sc_courts) && identical(lire_longs(), sc_longs))
# courts : parité avec les longs — plages disjointes (parallélisme simulé) == run complet, reprise après suppression d'un chunk d'une plage
ch_c <- sort(list.files(DIR_CHUNKS_COURTS(), pattern = "^courts_chunk_.*\\.parquet$", full.names = TRUE)); nc <- length(ch_c)
unlink(ch_c); unlink(f_courts)
log_c1 <- sortie(etape_tirage_courts(chunk_range = c(1, 1))); log_c2 <- sortie(etape_tirage_courts(chunk_range = c(2, nc)))
ok("courts : chunk_range — plages disjointes 1..1 + 2..n = tous les chunks, aucune écriture tant qu'une plage est demandée",
   nc > 1 && length(list.files(DIR_CHUNKS_COURTS(), pattern = "^courts_chunk_.*\\.parquet$")) == nc && !file.exists(f_courts) && any(grepl("plage traitée : 1\\.\\.1", log_c1)) &&
     any(grepl("plage 1\\.\\.1 \\(session parallèle\\)", log_c1)) && any(grepl("relancer etape_tirage_courts\\(\\) sans plage", log_c2)))
unlink(ch_c[2]); log_c3 <- sortie(etape_tirage_courts())
ok("courts : run complet après plages (un chunk d'une plage supprimé, retiré) == run initial bit à bit ; débit par chunk imprimé",
   identical(as.data.frame(arrow::read_parquet(f_courts)), as.data.frame(sc_courts)) && sum(grepl("déjà présent, sauté", log_c3)) == nc - 1 && any(grepl("débit [0-9]+ scénarios/s", log_c3)))
# =============================================================== ORCHESTRATION ==
# (a) identité bit à bit avec les ANCIENS scripts d'entrée (instantanés tests/ancien_20260914),
#     mêmes fixtures, même seed, même surcharge : extraction puis tirage dans un projet dédié.
cat("\n# orchestration (a) : nouveau flux == anciens scripts d'entrée (bit à bit)\n")
options(pmsi_mock_interdit = FALSE)
proj_anc <- creer_projet("projet_v8_ancien")
# Instantanés FIGÉS (anciens noms de fichiers) : copiés sous leur nom d'origine ; shims config_v8.R / helpers_v8.R
# (sourcent config.R / helpers.R) pour que les instantanés restent intacts après le renommage des fichiers de code.
for(f in c("extraction_associations_codes_v8.R", "tirage_scenarios_v8.R")) file.copy(file.path(racine, "tests", "ancien_20260914", f), file.path(proj_anc, f), overwrite = TRUE)
writeLines(c('source(file.path(PATH_PROJET, "config.R"))',
             '# compat instantanés figés : anciens noms de refs, dossiers plats, DATE_TAG (retirés du code courant)',
             'NOMS_REFS <- c("ref_das_chronique", "distribution_e660", "ref_das_aigu", "ref_nb_chroniques", "ref_comp_diabete", "pivots_courts", "v_admin_courts", "v_admin_longs", "referentiel_substitution_imprecis", "referentiel_paires_chroniques")',
             'REFS_CHRONIQUES <- c("ref_das_chronique", "distribution_e660", "ref_nb_chroniques", "referentiel_paires_chroniques")',
             'EXPORTS_DIR <- paste0(PATH_RESULTS, "exports_ancien/"); PARTIELS_DIR <- paste0(PATH_RESULTS, "partiels_ancien/"); CHUNKS_DIR <- paste0(EXPORTS_DIR, "chunks/")',
             'DATE_TAG <- format(Sys.Date(), "%Y%m%d")',
             'NB_VARIANTES_ADMIN_LONGS <- NA   # comportement v7.2 des instantanés figés (toutes les variantes admin) ; défaut courant = 1L (Q74)',
             'NB_VARIANTES_ADMIN_COURTS <- 2   # comportement v7.1.2 des instantanés figés (2 tenues par scénario court) ; défaut courant = 1L (Q76)'), file.path(proj_anc, "config_v8.R"))
writeLines('source(file.path(PATH_PROJET, "helpers.R"))', file.path(proj_anc, "helpers_v8.R"))
# §29 — BRAS TÉMOIN « base sans fixtures Z ». Les instantanés figés portent l'ANCIENNE règle mdp / diag2 (trois copies en ligne) :
# sur les séjours FIXTURES_Z (Z autonomes, requalifiés, écartés, doubles Z) l'ancien et le nouveau flux divergent PAR DÉCISION
# (journal §29). L'identité bit à bit avec les anciens scripts se prouve donc là où la règle ne mord pas : sur une copie de la
# base privée des séjours FIXTURES_Z (= la base fictive d'AVANT le chantier, table pour table), où le seul DP en Z est le cas
# conforme Z511 + C189. Ancien flux ET nouveau flux (projet dédié) y sont rejoués, mêmes seeds, même surcharge.
cat_plein <- as.data.frame(arrow::read_parquet(MONO_CATALOGUE())); piv_plein <- as.data.frame(arrow::read_parquet(FICHIER_PIVOTS_COURTS()))   # projet principal, base complète
db_temoin <- file.path(tempdir(), "mock_v8_temoin.sqlite"); unlink(db_temoin); invisible(file.copy(db_file, db_temoin))
n_retires_temoin <- local({ cb <- DBI::dbConnect(RSQLite::SQLite(), db_temoin); on.exit(DBI::dbDisconnect(cb))
  sum(vapply(DBI::dbListTables(cb), function(t) if("ident" %in% DBI::dbListFields(cb, t)) DBI::dbExecute(cb, sprintf("DELETE FROM %s WHERE ident IN (%s)", DBI::dbQuoteIdentifier(cb, t), paste(unlist(IDENT_Z), collapse = ", "))) else 0L, numeric(1))) })
options(pmsi_mock_db = db_temoin)
Sys.setenv(SCENARIOS_PMSI_PATH = proj_anc); surcharger("ANS_HISTORIQUE <- c(17L, 20L, 26L)")
invisible(sortie(lancer("extraction_associations_codes_v8.R"))); fermer()
options(pmsi_mock_interdit = TRUE)
invisible(sortie(lancer("tirage_scenarios_v8.R")))
EXPORTS_ANC <- EXPORTS_DIR
proj_tem <- creer_projet("projet_v8_temoin"); options(pmsi_mock_interdit = FALSE)
Sys.setenv(SCENARIOS_PMSI_PATH = proj_tem); surcharger("ANS_HISTORIQUE <- c(17L, 20L, 26L)")
log_tem <- sortie(lancer("extraction.R")); fermer(); options(pmsi_mock_interdit = TRUE)
invisible(sortie(lancer("tirage.R")))
ok("bras témoin (§29) — doctrine kit §5 : des profils à graine vide (graine == « NA », inchangée) sont tirés et aucun token « NA » n'entre dans diagnostic_associes ; le volume de la sélection est celui d'AVANT le chantier (8 DP × quota 15 = 120)",
   { lt <- lire_longs(); mtt <- yaml::read_yaml(FICHIER_SELECTION_META()); any(lt$graine == "NA") && !any(unlist(split_das(lt$diagnostic_associes)) %in% c("NA", "")) && mtt$volume_attendu == 120 && mtt$quota_par_dp == 15 })
ok("bras témoin (§29) : base privée des seuls séjours FIXTURES_Z (lignes retirées > 0 dans chaque table à ident) ; la règle n'y écarte, ne requalifie et ne rend autonome AUCUN séjour (tout conforme) ; hors de la strate des fixtures (ghm2 23M201), le catalogue et le tirable courts de la base complète sont EXACTEMENT ceux du témoin (les fixtures ne touchent que leur strate)",
   n_retires_temoin > 0 && grepl("/projet_v8_temoin/", MONO_CATALOGUE()) && any(grepl("Z autonomes = 0 ; requalifiés = 0 ; ÉCARTÉS = 0", log_tem)) && !any(grepl("ÉCARTÉS = [1-9]", log_tem)) &&
     { ct <- as.data.frame(arrow::read_parquet(MONO_CATALOGUE())); pt <- as.data.frame(arrow::read_parquet(FICHIER_PIVOTS_COURTS()))
       !any(ct$ghm2 == "23M201") && !anyNA(ct$diag2) && any(cat_plein$ghm2 == "23M201") && anyNA(cat_plein$diag2) && meme_contenu(cat_plein[cat_plein$ghm2 != "23M201", ], ct) && meme_contenu(piv_plein[piv_plein$ghm2 != "23M201", ], pt) })
meme_parquet <- function(a, b) identical(as.data.frame(arrow::read_parquet(a)), as.data.frame(arrow::read_parquet(b)))
# Chantier « courts en campagnes + habillage robuste » : l'identité avec les anciens scripts se limite DÉSORMAIS, par décision,
# à l'extraction (catalogue, refs hors v_admin_longs), au tirable courts, à la sélection et au tirage des DAS longs (chunks) ;
# l'habillage (nbda retiré, repli) et les courts (par campagne, budget, registre) divergent des instantanés figés.
ok("(a) [bras témoin §29] catalogue, 7 refs et le tirable courts identiques aux anciens scripts (anciens noms -> ref_* ; pivots déplacés dans 30_courts) ; photographies admin == anciennes (distinct) SANS nbda, restreintes aux durées de leur branche, + effectifs n",
   meme_parquet(file.path(EXPORTS_ANC, "catalogue_longs_seuil.parquet"), MONO_CATALOGUE()) &&
     all(vapply(setdiff(names(ANCIENS_NOMS_REFS), c("v_admin_longs", "v_admin_courts")), function(o) meme_parquet(file.path(EXPORTS_ANC, o %+% ".parquet"), FICHIER_REF(ANCIENS_NOMS_REFS[[o]])), logical(1))) &&
     { va <- as.data.frame(arrow::read_parquet(file.path(EXPORTS_ANC, "v_admin_longs.parquet"))); vn <- as.data.frame(arrow::read_parquet(FICHIER_REF("ref_v_admin_longs"))); va2 <- unique(va[va$duree %in% DUREE_LONGS, setdiff(names(va), "nbda"), drop = FALSE])
       "nbda" %in% names(va) && !"nbda" %in% names(vn) && any(!va$duree %in% DUREE_LONGS) && nrow(vn) < nrow(va) && "n" %in% names(vn) && meme_contenu(va2, unique(vn[, names(va2), drop = FALSE])) } &&   # §29 : la photographie porte requalif / das_obligatoire en plus (combinaisons éclatées) : identité modulo ces colonnes, comme type_unite côté courts
     { vc <- as.data.frame(arrow::read_parquet(file.path(EXPORTS_ANC, "v_admin_courts.parquet"))); vcn <- as.data.frame(arrow::read_parquet(FICHIER_REF("ref_v_admin_courts"))); vc2 <- unique(vc[vc$duree %in% DUREE_COURTS, , drop = FALSE])
       # §26 : la photographie courts porte type_unite en plus (combinaisons éclatées par type d'unité) : identité modulo cette colonne (distinct des anciennes colonnes)
       any(!vc$duree %in% DUREE_COURTS) && "n" %in% names(vcn) && "type_unite" %in% names(vcn) && !"type_unite" %in% names(vc) && meme_contenu(vc2, unique(vcn[, names(vc2), drop = FALSE])) })
COLS_ID_COURTS <- c("id_profil", "id_scenario", "hash_das")
f_courts_anc <- file.path(EXPORTS_ANC, "scenarios_courts_v8_" %+% format(Sys.Date(), "%Y%m%d") %+% ".parquet"); f_longs_anc <- file.path(EXPORTS_ANC, "scenarios_longs_tirage_v8_" %+% format(Sys.Date(), "%Y%m%d") %+% ".parquet")
lire_chunks_longs <- function(d) purrr::map(sort(list.files(d, pattern = "^longs_chunk_[0-9]{4}\\.parquet$", full.names = TRUE)), function(f) as.data.frame(arrow::read_parquet(f))) |> purrr::list_rbind()
ok("(a) [bras témoin §29] sélection et tirage des DAS longs identiques bit à bit aux anciens scripts (chunks) : doctrine de tirage inchangée ; scénarios longs (pivots, graine, variante, DAS) identiques hors habillage",
   meme_parquet(file.path(EXPORTS_ANC, "selection_longs.parquet"), file.path(DIR_SELECTION(), "selection_longs.parquet")) &&
     identical(lire_chunks_longs(file.path(EXPORTS_ANC, "chunks")), lire_chunks_longs(DIR_CHUNKS_LONGS())) && nrow(lire_chunks_longs(DIR_CHUNKS_LONGS())) > 0 &&
     { cols <- c(PIVOTS_LONGS, "graine", "variante", "diagnostic_associes"); a <- unique(as.data.frame(arrow::read_parquet(f_longs_anc))[, cols]); n <- unique(as.data.frame(lire_longs()[, cols]))
       for(cc in cols) n[[cc]] <- coercer(n[[cc]], class(a[[cc]])[1]); meme_contenu(a, n) })
# fin du bras témoin : retour à la base complète et au projet principal
options(pmsi_mock_db = db_file); Sys.setenv(SCENARIOS_PMSI_PATH = proj); surcharger("ANS_HISTORIQUE <- c(17L, 20L, 26L)"); source(file.path(proj, "config.R"))
ok("(a) DIVERGENCES PAR DÉCISION : anciens longs habillés sur 7 clés dont nbda (lignes différentes) ; anciens courts = corpus FIXE (3 variantes × 2 admin par pivot, sans identifiant) vs courts DE campagne (budget, ids, registre)",
   { la <- as.data.frame(arrow::read_parquet(f_longs_anc)); ca <- as.data.frame(arrow::read_parquet(f_courts_anc)); cn <- as.data.frame(arrow::read_parquet(f_courts))
     !identical(nrow(la), nrow(lire_longs())) || !"repli_admin" %in% names(la) } &&
     !any(COLS_ID_COURTS %in% names(arrow::read_parquet(f_courts_anc))) && all(COLS_ID_COURTS %in% names(arrow::read_parquet(f_courts))) && max(arrow::read_parquet(f_courts_anc)$variante) == NB_TIRAGES_COURTS &&
     { rv <- readr::read_csv2(FICHIER_REVUE(), show_col_types = FALSE); t30 <- utils::read.csv(FICHIER_TOP30()); nrow(rv) == NB_REVUE && sum(rv$branche == "court") == round(NB_REVUE * PART_REVUE_COURTS) && setequal(unique(t30$branche), c("court", "long")) })

# (d) étapes hors ordre -> erreur actionnable ; (e) etat_pipeline avant ; (b) étape par étape
cat("\n# orchestration (b)(d)(e) : étape par étape, hors ordre, tableau de bord\n")
proj_et <- creer_projet("projet_v8_etapes"); Sys.setenv(SCENARIOS_PMSI_PATH = proj_et, SCENARIOS_PMSI_ETAPES_SEULEMENT = "1")
options(pmsi_mock_interdit = FALSE)
invisible(sortie(lancer("extraction.R")))   # session chargée sans exécution
etat0 <- etat_pipeline()
ok("(e) avant toute étape : refs, partiels, catalogue, courts, sélection, finalisation À FAIRE",
   all(etat0$statut[etat0$etape %in% c("etape_refs", "etape_partiels_longs", "etape_catalogue", "etape_tirage_courts", "etape_selection_longs", "etape_tirage_das_longs", "etape_finalisation")] == "À FAIRE"))
err <- tryCatch({ invisible(sortie(etape_refs())); NULL }, error = function(e) conditionMessage(e))
ok("(d) etape_refs() sans prep_data -> erreur actionnable", !is.null(err) && grepl("etape_prep_data", err))
err <- tryCatch({ invisible(sortie(etape_tirage_das_longs())); NULL }, error = function(e) conditionMessage(e))
ok("(d) etape_tirage_das_longs() sans sélection -> erreur actionnable", !is.null(err) && grepl("etape_selection_longs|manquant", err))
invisible(sortie(etape_prep_data())); invisible(sortie(etape_refs()))
ok("(b) après etape_refs : refs FAIT, partiels À FAIRE", { e <- etat_pipeline(); e$statut[e$etape == "etape_refs"] == "FAIT" && e$statut[e$etape == "etape_partiels_longs"] == "À FAIRE" })
fermer()   # déconnexion entre etape_refs et etape_partiels_longs
invisible(sortie(lancer("extraction.R")))   # reconnexion (session chargée sans exécution)
err <- tryCatch({ invisible(sortie(etape_partiels_longs())); NULL }, error = function(e) conditionMessage(e))
ok("(b) etape_partiels_longs() après reconnexion sans prep_data -> erreur actionnable", !is.null(err) && grepl("etape_prep_data", err))
invisible(sortie(etape_prep_data()))
ok("(b) reconnexion : seules les années des partiels sont préparées, refs sautées", identical(ETAPES_ENV$plan$annees_a_preparer, c(17L, 20L, 26L)) && !any(ETAPES_ENV$plan$refs$a_faire))
invisible(sortie(etape_partiels_longs())); invisible(sortie(etape_catalogue()))
ref_proj <- function(nom, res) file.path(res, if(nom == "ref_pivots_courts") "30_courts" else "10_references", nom_ref(nom))
ok("(b) catalogue et refs par étapes == bout-en-bout (tirable courts dans 30_courts)",
   meme_parquet(MONO_CATALOGUE(), file.path(proj, "results", "20_catalogue", "catalogue_longs_seuil.parquet")) &&
     all(vapply(NOMS_REFS, function(nom) meme_parquet(FICHIER_REF(nom), ref_proj(nom, file.path(proj, "results"))), logical(1))))
fermer(); rm(conn)
ok("(e) sans connexion : tables temporaires « inconnu hors connexion », catalogue FAIT", { e <- etat_pipeline(); grepl("inconnu hors connexion", e$preuve[e$etape == "etape_prep_data"]) && e$statut[e$etape == "etape_catalogue"] == "FAIT" })
options(pmsi_mock_interdit = TRUE)
invisible(sortie(lancer("tirage.R")))   # session tirage chargée sans exécution
err <- tryCatch({ invisible(sortie(etape_tirage_courts())); NULL }, error = function(e) conditionMessage(e))
ok("(d) etape_tirage_courts() sans sélection (budget par ratio) -> erreur actionnable", !is.null(err) && grepl("etape_selection_longs", err) && grepl("NB_CRH_CIBLE_COURTS", err))
invisible(sortie(etape_selection_longs())); invisible(sortie(etape_tirage_courts()))
invisible(sortie(lancer("tirage.R")))   # nouvelle session : la sélection et les chunks doivent être relus
ok("(b) nouvelle session : état de tirage vide", is.null(etat_tirage("selection")) && is.null(etat_tirage("df_tirage_longs")))
invisible(sortie(etape_tirage_das_longs())); invisible(sortie(etape_habillage_longs())); invisible(sortie(etape_finalisation()))
ok("(b) sorties du tirage par étapes (sessions séparées) == bout-en-bout, bit à bit (courts de la campagne, livrable, revue)",
   meme_parquet(FICHIER_COURTS_CAMPAGNE(), file.path(proj, "results", "diagnostic", "40_campagnes", "C1", "habille", "courts", "scenarios_courts.parquet")) && meme_parquet(FICHIER_LIVRABLE(), file.path(proj, "results", "diagnostic", "60_export_final", "scenarios_C1.parquet")) &&
     identical(readLines(FICHIER_REVUE()), readLines(file.path(proj, "results", "diagnostic", "60_export_final", "echantillon_revue_C1.csv"))))
ok("(e) après finalisation : tout FAIT", { e <- etat_pipeline(); all(e$statut[e$etape %in% c("etape_refs", "etape_partiels_longs", "etape_catalogue", "etape_tirage_courts", "etape_selection_longs", "etape_tirage_das_longs", "etape_finalisation")] == "FAIT") })
# (c) etape_catalogue à périmètre restreint : le magasin existe avec un autre périmètre -> FORCER_CATALOGUE requis ; avertissement périmètre != config
err <- tryCatch({ invisible(sortie(etape_catalogue(ans = c(17L, 26L), etbs = "CHR/U"))); NULL }, error = function(e) conditionMessage(e))
ok("(c) périmètre restreint sur un magasin existant sans FORCER_CATALOGUE -> stop de la garde", !is.null(err) && grepl("magasin partagé catalogue", err) && grepl("FORCER_CATALOGUE", err))
assign("FORCER_CATALOGUE", TRUE, envir = globalenv())
log_c <- sortie(etape_catalogue(ans = c(17L, 26L), etbs = "CHR/U"))
mres <- yaml::read_yaml(FICHIER_CATALOGUE_MONO_META())
ok("(c) etape_catalogue(ans, etbs) forcé : catalogue restreint au périmètre passé, méta cohérent, avertissement « périmètre différent de la config »",
   identical(unlist(mres$ANS_HISTORIQUE), c(17L, 26L)) && identical(unlist(mres$TYPES_ETBS_LONGS), "CHR/U") && identical(unlist(mres$perimetre_ans), c(17L, 26L)) && any(grepl("différent de la config", log_c)) &&
     comparer(lire_cat(DIR_CATALOGUE_M), ancien_flux(file.path(DIR_PARTIELS, nom_partiel("CHR/U", c(17L, 26L))), TRUE)))
invisible(sortie(etape_catalogue()))   # retour au périmètre de la config (forcé) : le magasin partagé sert les tests suivants
assign("FORCER_CATALOGUE", FALSE, envir = globalenv())
ok("(c) magasin ramené au périmètre de la config : chargeable sans garde (config d'extraction : avec la signature de la doctrine des Z en DP, clé du magasin — §29)", verifier_magasin("catalogue", yaml::read_yaml(FICHIER_CATALOGUE_MONO_META()), config_extraction())$ok && !verifier_magasin("catalogue", yaml::read_yaml(FICHIER_CATALOGUE_MONO_META()), valeurs_effectives_config())$ok)
Sys.unsetenv("SCENARIOS_PMSI_ETAPES_SEULEMENT")
Sys.setenv(SCENARIOS_PMSI_PATH = proj); surcharger("ANS_HISTORIQUE <- c(17L, 20L, 26L)"); source(file.path(proj, "config.R"))
invisible(sortie(lancer("tirage.R")))   # rétablit l'état de session du projet principal (chunks présents : reprise)

# =============================================================== AVAL PRODUCTION ==
cat("\n# aval production : repartitionnement, quota_dp_fixe, tirage indexé par population, flux\n")
proj_pr <- creer_projet("projet_v8_prod"); Sys.setenv(SCENARIOS_PMSI_PATH = proj_pr, SCENARIOS_PMSI_ETAPES_SEULEMENT = "1", SCENARIOS_PMSI_PROFIL = "production")   # profil production : dossiers production/ distincts du diagnostic
options(pmsi_mock_interdit = FALSE)
# PARTAGE MAXIMAL : le profil production travaille sur le MÊME PATH_RESULTS que le profil diagnostic (projet principal) :
# partiels, refs, catalogue et courts sont réutilisés SANS recalcul (magasins partagés, gardés par leur _meta.yaml).
# (CHUNK_SIZE_FIXE reste à 40 comme en diagnostic : le chunking définit le contenu des courts — seeds par chunk —, un profil qui en
#  changerait ne pourrait pas partager le magasin 30_courts, la garde le dit)
SURCHARGE_PROD_ISOLE <- c("ANS_HISTORIQUE <- c(17L, 20L, 26L)", "MODE_SELECTION <- 'quota_dp_fixe'", "NB_CRH_CIBLE <- 200L", "NB_LIGNES_PAR_DP <- 1L", "LOT_CHUNKS_FINALISATION <- 2L",
                          'PLAFONDS_DPEC <- list("Accouchement normal mère" = 3L)')
SURCHARGE_PROD <- c(SURCHARGE_PROD_ISOLE, "PATH_RESULTS <- '" %+% file.path(proj, "results") %+% "/'")
surcharger(SURCHARGE_PROD, "CAMPAGNE <- 'C1'", "REGISTRE_ACTIF <- FALSE")
invisible(sortie(lancer("extraction.R")))
mt_mag <- file.info(c(list.files(DIR_PARTIELS, full.names = TRUE), list.files(DIR_REFERENCES, full.names = TRUE), MONO_CATALOGUE(), FICHIER_PIVOTS_COURTS(), FICHIER_COURTS_META()))$mtime
log_pr <- c(sortie(etape_prep_data()), sortie(etape_refs()), sortie(etape_partiels_longs()), sortie(etape_catalogue()))
ok("partage maximal : second profil sur le même PATH_RESULTS -> partiels, refs, catalogue relus SANS recalcul (rien à faire, sauté, à jour), aucun fichier recréé, dossiers par profil distincts",
   PATH_RESULTS == file.path(proj, "results") %+% "/" && DIR_PROFIL == file.path(proj, "results", "production") %+% "/" && ETAPES_ENV$plan$rien_a_faire &&
     any(grepl("catalogue déjà à jour", log_pr)) && any(grepl("présente, sautée", log_pr)) && any(grepl("\\[relu", log_pr)) &&
     identical(file.info(c(list.files(DIR_PARTIELS, full.names = TRUE), list.files(DIR_REFERENCES, full.names = TRUE), MONO_CATALOGUE(), FICHIER_PIVOTS_COURTS(), FICHIER_COURTS_META()))$mtime, mt_mag))
fermer(); rm(conn); options(pmsi_mock_interdit = TRUE)
invisible(sortie(lancer("tirage.R")))
ok("diagnostic_memoire.csv écrit en fin d'etape_refs / etape_partiels_longs (avant etape_catalogue) et listé par etat_pipeline",
   { proj_m <- creer_projet("projet_v8_mem"); Sys.setenv(SCENARIOS_PMSI_PATH = proj_m); options(pmsi_mock_interdit = FALSE)
     surcharger(SURCHARGE_PROD_ISOLE, "CAMPAGNE <- 'C1'", "REGISTRE_ACTIF <- FALSE")   # résultats propres (pas de partage) : magasins vides
     invisible(sortie(lancer("extraction.R"))); invisible(sortie(etape_prep_data())); invisible(sortie(etape_refs()))
     a <- file.exists(FICHIER_DIAG_MEMOIRE()); n1 <- nrow(utils::read.csv(FICHIER_DIAG_MEMOIRE()))
     invisible(sortie(etape_partiels_longs())); n2 <- nrow(utils::read.csv(FICHIER_DIAG_MEMOIRE()))
     e <- etat_pipeline(); fermer(); rm(conn); options(pmsi_mock_interdit = TRUE)
     # message à trois branches quand le catalogue est absent (etape_catalogue non lancée dans ce projet)
     invisible(sortie(lancer("tirage.R")))
     msg <- tryCatch({ invisible(sortie(etape_repartitionner_catalogue())); "" }, error = function(e) conditionMessage(e))
     msg2 <- tryCatch({ invisible(sortie(etape_selection_longs())); "" }, error = function(e) conditionMessage(e))
     Sys.setenv(SCENARIOS_PMSI_PATH = proj_pr); surcharger(SURCHARGE_PROD, "CAMPAGNE <- 'C1'", "REGISTRE_ACTIF <- FALSE"); invisible(sortie(lancer("tirage.R")))
     a && n2 > n1 && grepl("diagnostic_memoire_production.csv : présent", e$preuve[e$etape == "etape_partiels_longs"]) &&
       grepl("magasin partagé", msg) && grepl("20_catalogue", msg) && grepl("etape_catalogue\\(\\)", msg) && grepl("etape_repartitionner_catalogue", msg) && grepl("magasin partagé", msg2) })
mono_avant <- as.data.frame(arrow::read_parquet(MONO_CATALOGUE()))
invisible(sortie(etape_repartitionner_catalogue()))
side <- yaml::read_yaml(FICHIER_CATALOGUE_META())
parts <- lire_catalogue(DIR_CATALOGUE())
ok("repartitionnement : parts recomposées == monofichier d'origine + colonnes lettre/DPEC/TPEC ; monofichier renommé .ancien",
   nrow(parts) == nrow(mono_avant) && identical(as.data.frame(dplyr::arrange(parts[, names(mono_avant)], dplyr::across(dplyr::everything()))), as.data.frame(dplyr::arrange(mono_avant, dplyr::across(dplyr::everything())))) &&
     all(c("lettre", "DPEC", "TPEC") %in% names(parts)) && all(parts$lettre == lettre_de(parts$diag2)) && all(parts$lettre[!is.na(parts$diag2)] == substr(parts$diag2[!is.na(parts$diag2)], 1, 1)) && any(is.na(parts$diag2)) && all(parts$lettre[is.na(parts$diag2)] == LETTRE_SANS_DIAG) &&   # §29 : profils sans diag2 (Z autonomes) dans la part « 0 »
      !file.exists(MONO_CATALOGUE()) && file.exists(MONO_CATALOGUE() %+% ".ancien"))
ok("repartitionnement : id_profil posé (recette id_v1), unique, recalculable ; sidecar version_recette_id",
   "id_profil" %in% names(parts) && !anyDuplicated(parts$id_profil) && identical(parts$id_profil, id_profil_de(parts)) && side$version_recette_id == RECETTE_ID)
ok("repartitionnement : sidecar (nb lignes par part == méta, sum poids, effectifs DPEC, version typologie)",
   side$nb_lignes_total == yaml::read_yaml(FICHIER_CATALOGUE_MONO_META())$nb_lignes && sum(unlist(side$sum_poids_par_part)) == sum(parts$poids) &&
     side$version_typologie == charger_typo()$version && sum(unlist(side$effectifs_dpec)) == nrow(parts) && all(parts$DPEC[substr(parts$ghm2, 3, 3) == "C"] == "Chirurgie adultes > 3 nuits"))
ok("repartitionnement : idempotent (sauté)", { o <- sortie(etape_repartitionner_catalogue()); any(grepl("sauté", o)) })
ok("repartitionnement : garde-fou version typologie", { assign("typo", modifyList(charger_typo(), list(version = "autre")), envir = ETAPES_ENV)
   e <- tryCatch({ invisible(sortie(etape_repartitionner_catalogue())); NULL }, error = function(e) conditionMessage(e)); rm("typo", envir = ETAPES_ENV); !is.null(e) && grepl("re-repartitionner", e) })
ok("etat_pipeline : repartitionnement FAIT", { e <- etat_pipeline(); e$statut[e$etape == "etape_repartitionner_catalogue"] == "FAIT" })
ok("catalogue_complet retiré : stop renvoyant vers quota_dp_fixe", grepl("quota_dp_fixe", tryCatch({ invisible(sortie(etape_selection_longs(budget = 10L, mode = "catalogue_complet"))); "" }, error = function(e) conditionMessage(e))))
invisible(sortie(etape_selection_longs()))
log_cc1 <- sortie(etape_tirage_courts())
mt_f <- yaml::read_yaml(FICHIER_SELECTION_META())
sel_pops <- lapply(names(POPULATIONS), function(pp) lire_catalogue(DIR_SELECTION(pp))); names(sel_pops) <- names(POPULATIONS)
ok("quota_dp_fixe : sélection par population, budget au prorata des DP, volume total == annoncé",
   mt_f$MODE_SELECTION == "quota_dp_fixe" && sum(vapply(mt_f$par_population, function(m) m$budget_population, numeric(1))) == 200 &&
     sum(vapply(sel_pops, function(d) if(is.null(d)) 0L else sum(d$n_var), integer(1))) == mt_f$volume_attendu && mt_f$volume_attendu > 0)
ok("quota_dp_fixe : k = 1 -> une ligne par (DP × groupe) et X_dp variantes ; sans remise ; DPEC/TPEC/id_selection présents",
   all(vapply(sel_pops, function(d){ if(is.null(d)) return(TRUE); st <- utils::read.csv(file.path(DIR_SELECTION(d$population[1]), "selection_longs_stats_dp.csv"))
     all(st$k_eff <= 1) && all(st$variantes == st$X_dp) && !any(duplicated(d[, c(PIVOTS_LONGS, "diagnostic_associes", "mdp_pose")])) && all(c("DPEC", "TPEC", "id_selection", "n_var") %in% names(d)) }, logical(1))))
ok("quota_dp_fixe : X cohérent avec nb_dp et budget de la population", all(vapply(mt_f$par_population, function(m) m$X == ceiling(m$budget_population / max(m$nb_dp, 1)), logical(1))))
sel_c1 <- purrr::list_rbind(purrr::compact(sel_pops))
ok("plafond de CLASSE (Accouchement normal mère, plafond 3) : 1 représentant par DP prime, dépassement consigné, une ligne × 1 variante par DP de la classe",
   { cl <- sel_c1[sel_c1$DPEC == "Accouchement normal mère", ]
     all(vapply(names(POPULATIONS), function(pp){
       m <- yaml::read_yaml(FICHIER_SELECTION_POP_META(pp))$classes_plafonnees; if(length(m) == 0) return(TRUE)
       m <- m[[1]]; cp <- cl[cl$population == pp, ]
       if(m$nb_dp == 0) return(nrow(cp) == 0)
       !anyDuplicated(cp$diag2) && nrow(cp) == m$nb_dp && sum(cp$n_var) == m$total_retenu &&
         (if(m$nb_dp >= m$plafond) all(cp$n_var == 1) && m$total_retenu == m$nb_dp && m$depassement == m$nb_dp - m$plafond else m$total_retenu == m$plafond && m$depassement == 0) }, logical(1))) &&
       nrow(cl) > 3 && sum(vapply(names(POPULATIONS), function(pp){ m <- yaml::read_yaml(FICHIER_SELECTION_POP_META(pp))$classes_plafonnees; if(length(m)) m[[1]]$depassement else 0 }, numeric(1))) > 0 })
ok("C1 sans registre : origine vierge partout, campagne tracée, id_profil dans la sélection", all(sel_c1$origine_profil == "vierge") && all(sel_c1$campagne == "C1") && all(nchar(sel_c1$id_profil) == 16))
mcc1 <- yaml::read_yaml(FICHIER_COURTS_CAMPAGNE_META()); sc_c1 <- arrow::read_parquet(FICHIER_COURTS_CAMPAGNE())
ok("courts C1 (production, sans registre) : budget = ratio × volume longs attendu de la sélection (== 200 attendu), tous pivots vierges, demandés == budget, chunks sous 40_campagnes/C1/chunks_courts, plage puis run complet identiques",
   mcc1$budget == round(RATIO_COURTS * mt_f$volume_attendu) && mcc1$source_budget == "ratio" && mcc1$n_pivots_recycles == 0 && mcc1$scenarios_demandes == mcc1$budget && mcc1$scenarios_gardes <= mcc1$budget &&
     sum(sc_c1$nb_variantes_demandees[!duplicated(paste(sc_c1$id_profil, ifelse(is.na(sc_c1$diag2), sc_c1$mdp, "")))]) == mcc1$budget &&   # §29 : un pivot sans diag2 éclaté en plusieurs Z partage son id_profil — une demande par (pivot, Z posé)
     grepl("/production/40_campagnes/C1/chunks_courts$", DIR_CHUNKS_COURTS()) && any(grepl("vierges = [0-9]+, recyclés = 0", log_cc1)) &&
     { ch <- sort(list.files(DIR_CHUNKS_COURTS(), pattern = "^courts_chunk_.*\\.parquet$", full.names = TRUE)); unlink(ch); unlink(FICHIER_COURTS_CAMPAGNE())
       invisible(sortie(etape_tirage_courts(chunk_range = c(1, 1)))); invisible(sortie(etape_tirage_courts())); identical(as.data.frame(arrow::read_parquet(FICHIER_COURTS_CAMPAGNE())), as.data.frame(sc_c1)) })
ok("courts C1 : budget ABSOLU imposé à l'appel (budget = 37) -> 37 demandés, source « absolu » ; retour au ratio identique bit à bit",
   { unlink(DIR_CHUNKS_COURTS(), recursive = TRUE); unlink(DIR_HABILLE_COURTS(), recursive = TRUE); o <- sortie(etape_tirage_courts(budget = 37L)); m37 <- yaml::read_yaml(FICHIER_COURTS_CAMPAGNE_META())
     unlink(DIR_CHUNKS_COURTS(), recursive = TRUE); unlink(DIR_HABILLE_COURTS(), recursive = TRUE); invisible(sortie(etape_tirage_courts()))
     m37$budget == 37 && m37$source_budget == "absolu" && m37$scenarios_demandes == 37 && any(grepl("source : absolu", o)) && identical(as.data.frame(arrow::read_parquet(FICHIER_COURTS_CAMPAGNE())), as.data.frame(sc_c1)) })
ok("quota_dp_fixe : sélection relue à l'identique (idempotence)", { o <- sortie(etape_selection_longs()); any(grepl("relue", o)) })
# tirage par plages disjointes (parallélisme simulé) puis run complet : identité bit à bit
invisible(sortie(etape_tirage_das_longs(chunk_range = c(1, 1))))
invisible(sortie(etape_tirage_das_longs()))
ch_pops <- lapply(names(POPULATIONS), function(pp) sort(list.files(DIR_CHUNKS_POP(pp), pattern = "^longs_chunk_.*\\.parquet$", full.names = TRUE)))
ok("tirage fixe : chunks par population avec sidecar, nb complet", all(vapply(seq_along(ch_pops), function(i){ pp <- names(POPULATIONS)[i]; f <- file.path(DIR_CHUNKS_POP(pp), "longs_chunks_meta.yaml")
   !file.exists(f) || length(ch_pops[[i]]) == yaml::read_yaml(f)$nb_chunks }, logical(1))))
lu <- function(fs) purrr::map(fs, function(f) as.data.frame(arrow::read_parquet(f))) |> purrr::list_rbind()
tir_A <- lapply(ch_pops, lu)
unlink(unlist(ch_pops)); invisible(sortie(etape_tirage_das_longs()))
ok("tirage fixe : run complet après suppression des chunks == run par plages, bit à bit", identical(tir_A, lapply(ch_pops, lu)))
tir_all <- purrr::list_rbind(tir_A)
ok("unicité souple : variantes dédoublonnées, colonne nb_variantes_demandees, aucun ^E669", !any(duplicated(tir_all[, c(PIVOTS_LONGS, "graine", "diagnostic_associes", intersect("mdp_pose", names(tir_all)))])) && all(tir_all$nb_variantes_demandees >= 1) && sans_e669(tir_all, c("diag2", "graine", "diagnostic_associes")))
ok("une ligne et ses variantes dans le même chunk (aucune clé pivots × graine dans deux fichiers)",
   { cles_par_fichier <- lapply(unlist(ch_pops), function(f){ d <- arrow::read_parquet(f); unique(do.call(paste, c(lapply(c(PIVOTS_LONGS, "graine"), function(cc) as.character(d[[cc]])), sep = "\r"))) })
     toutes <- unlist(cles_par_fichier); length(cles_par_fichier) >= 2 && !any(duplicated(toutes)) && length(toutes) > 0 })
invisible(sortie(etape_habillage_longs()))
ok("habillage fixe : lots habillés par population avec DPEC/TPEC", all(vapply(names(POPULATIONS), function(pp){ fs <- list.files(DIR_HABILLE(pp), pattern = "^lot_", full.names = TRUE); length(fs) == 0 || all(c("DPEC", "TPEC", "mode_entree", "population") %in% names(arrow::read_parquet(fs[1]))) }, logical(1))) && sum(vapply(names(POPULATIONS), function(pp) length(list.files(DIR_HABILLE(pp), pattern = "^lot_")), integer(1))) > 0)
invisible(sortie(lancer("tirage.R")))   # session neuve : finalisation en flux depuis les fichiers
invisible(sortie(etape_finalisation()))
rap_f <- readLines(FICHIER_RAPPORT())
finaux <- lire_corpus_final("C1", branche = "long"); liv1 <- lire_corpus_final("C1"); ml1 <- yaml::read_yaml(FICHIER_LIVRABLE_META())
ok("C1 : UN livrable production/60_export_final/scenarios_C1.parquet + scenarios_C1_meta.yaml (campagne, date, populations, volumes) ; etat_pipeline le liste",
   basename(FICHIER_LIVRABLE()) == "scenarios_C1.parquet" && grepl("/production/60_export_final/", FICHIER_LIVRABLE()) && file.exists(FICHIER_LIVRABLE()) && ml1$campagne == "C1" && !is.null(ml1$date) &&
     setequal(unlist(ml1$populations), names(POPULATIONS)) && ml1$n_long == nrow(finaux) && ml1$total == nrow(liv1) && ml1$forme == "monofichier" &&
     { e <- sortie(ep <- etat_pipeline()); grepl("campagne courante C1 : scenarios_C1.parquet", ep$preuve[ep$etape == "etape_finalisation"]) && ep$statut[ep$etape == "etape_finalisation"] == "FAIT" && ep$partage[ep$etape == "etape_finalisation"] == "[profil]" && ep$partage[ep$etape == "etape_refs"] == "[partagé]" })
ok("livrable unique C1 : longs (toutes populations) == lots habillés, DPEC/TPEC ; courts DE LA campagne == 40_campagnes/C1/habille/courts ; branche en tête ; volumes == méta == rapport ; méta : volumes par branche (lignes, scénarios), ratio réalisé",
   nrow(finaux) == sum(vapply(names(POPULATIONS), function(pp) sum(vapply(list.files(DIR_HABILLE(pp), full.names = TRUE), function(f) nrow(arrow::read_parquet(f)), integer(1))), integer(1))) &&
     all(c("DPEC", "TPEC", "population") %in% names(finaux)) && names(liv1)[1] == "branche" && setequal(unique(liv1$branche), c("long", "court")) &&
     sum(liv1$branche == "court") == nrow(arrow::read_parquet(FICHIER_COURTS_CAMPAGNE())) && meme_modulo_schema(as.data.frame(arrow::read_parquet(FICHIER_COURTS_CAMPAGNE())), liv1[liv1$branche == "court", ]) &&
     ml1$n_court == sum(liv1$branche == "court") && any(grepl("branche long = " %+% ml1$n_long %+% " ; branche court = " %+% ml1$n_court, rap_f)) && ml1$courts$source == FICHIER_COURTS_CAMPAGNE() &&
     ml1$volumes$court$scenarios == dplyr::n_distinct(liv1$id_scenario[liv1$branche == "court"]) && ml1$volumes$long$scenarios == dplyr::n_distinct(liv1$id_scenario[liv1$branche == "long"]) &&
     abs(ml1$ratio_courts_realise - ml1$volumes$court$scenarios / ml1$volumes$long$scenarios) < 1e-3 && ml1$ratio_courts_cible == 1 && any(grepl("ratio courts réalisé", rap_f)) && any(grepl("== C\\. Séjours courts de la campagne", rap_f)) &&
     all(c("identite_livrable", "profil_clinique", "diagnostics", "typologie", "tracabilite", "habillage_admin") %in% names(ml1$familles_colonnes)) && setequal(unlist(ml1$familles_colonnes), names(liv1)) && "repli_admin" %in% ml1$familles_colonnes$habillage_admin)
ok("livrable unique : union de schémas — NA typés croisés (graine, racine, nbda NA chez les courts ; nb_cible, source_ref NA chez les longs) ; population, DPEC/TPEC, campagne renseignés sur les DEUX branches (même statut) ; types unifiés (age texte), id_scenario partout",
   all(is.na(liv1$graine[liv1$branche == "court"])) && all(is.na(liv1$racine[liv1$branche == "court"])) && all(is.na(liv1$nbda[liv1$branche == "court"])) &&
     all(!is.na(liv1$population[liv1$branche == "court"])) && all(!is.na(liv1$DPEC[liv1$branche == "court"])) && all(!is.na(liv1$campagne)) && all(liv1$campagne == "C1") &&
     all(!is.na(liv1$graine[liv1$branche == "long"])) && all(!is.na(liv1$population[liv1$branche == "long"])) && all(is.na(liv1$nb_cible[liv1$branche == "long"])) && all(!is.na(liv1$nb_cible[liv1$branche == "court"])) &&
     is.character(liv1$age) && all(!is.na(liv1$id_scenario)) && all(grepl("^k[0-9a-f]{15}-[0-9]{3}$", liv1$id_scenario[liv1$branche == "court"])) && all(grepl("^[0-9a-f]{16}-[0-9]{3}$", liv1$id_scenario[liv1$branche == "long"])) &&
     all(!is.na(liv1$poids)))
ok("habillage robuste : zéro NA (durée, modes) sur les longs ET les courts du livrable ; plus aucune ligne longue à durée < 3 ni courte hors 0-2 (Q72) ; repli_admin porté (0/1/2) ; rapport §5b (na_habillage = 0, duree_hors_perimetre = 0, distribution du repli) ; anomalies = 0",
   !any(is.na(liv1$duree)) && !any(is.na(liv1$mode_entree)) && !any(is.na(liv1$mode_sortie)) && !any(is.na(liv1$mdp)) && all(liv1$repli_admin %in% 0:2) &&
     all(liv1$duree[liv1$branche == "long"] %in% DUREE_LONGS) && all(liv1$duree[liv1$branche == "court"] %in% DUREE_COURTS) && sum(grepl("duree_hors_perimetre \\(hors [0-9]+-[0-9]+\\) = 0", rap_f)) == 3 &&
     NB_VARIANTES_ADMIN_LONGS == 1L && sum(liv1$branche == "long") == dplyr::n_distinct(liv1$id_scenario[liv1$branche == "long"]) && !any(grepl("-a[0-9]+$", liv1$id_scenario)) && sum(grepl("tenues admin N = 1 : .* lignes_hors_multiplication = 0$", rap_f)) == 3 &&
     ml1$habillage_longs$NB_VARIANTES_ADMIN_LONGS == 1L && ml1$habillage_longs$lignes_attendues == ml1$n_long && is.numeric(liv1$poids) && all(!is.na(liv1$poids)) && all(liv1$poids > 0) && grepl("ré-échantillonnage", ml1$notes_familles$audit) &&
     NB_VARIANTES_ADMIN_COURTS == 1L && sum(liv1$branche == "court") == dplyr::n_distinct(liv1$id_scenario[liv1$branche == "court"]) && !anyDuplicated(liv1$id_scenario) && ml1$id_scenario_dupliques == 0 && any(grepl("id_scenario dupliqués dans le livrable \\(toutes branches\\) = 0$", rap_f)) &&
     ml1$habillage_courts$NB_VARIANTES_ADMIN_COURTS == 1L && ml1$habillage_courts$lignes_attendues == ml1$n_court && sum(grepl("tenues admin N = 1 : .* lignes_hors_multiplication = 0$", rap_f)) == 3 &&
     any(grepl("== 5b\\. Habillage admin", rap_f)) && all(grepl("na_habillage = 0", grep("na_habillage", rap_f, value = TRUE))) && sum(grepl("na_habillage", rap_f)) == 3 && ml1$habillage_longs$na_habillage == 0 && any(grepl("TOTAL anomalies = 0", rap_f)))
# ---- §29 — arbitrages du 2026-12-24 exercés DE BOUT EN BOUT sur la campagne C1 (production, base complète avec FIXTURES_Z) ----
vl_z <- as.data.frame(arrow::read_parquet(FICHIER_REF("ref_v_admin_longs"))); vc_z <- as.data.frame(arrow::read_parquet(FICHIER_REF("ref_v_admin_courts"))); ref_za <- as.data.frame(arrow::read_parquet(FICHIER_REF("ref_z_autonomes")))
tup_z <- function(d) sort(unique(paste(d$mdp, d$diag2, d$requalif, d$das_obligatoire, sep = "|")), method = "radix")
ok("v_admin applique la MÊME règle (test dédié, §29) : dans la strate des fixtures, les tenues photographiées (mdp, diag2, requalif, das_obligatoire) sont exactement celles de prep_data, branche par branche (durées) ; Z autonomes (mdp = le Z, diag2 vide), requalifiés (mdp = DP, requalif), Z35 (das_obligatoire), doubles Z ; AUCUNE tenue d'un séjour écarté (ni Z712, Z450, Z370, ni Z350 / Z090 en mdp, ni Z511 hors C189) ; aucun mdp vide ; hors fixtures, requalif et das_obligatoire vides",
   { pz <- pd[pd$ghm2 == "23M201", ]; mdps <- c(vl_z$mdp, vc_z$mdp); d2 <- c(vl_z$diag2, vc_z$diag2)
     identical(tup_z(vl_z[vl_z$ghm2 == "23M201", ]), tup_z(pz[pz$duree %in% DUREE_LONGS, ])) && identical(tup_z(vc_z[vc_z$ghm2 == "23M201", ]), tup_z(pz[pz$duree %in% DUREE_COURTS, ])) &&
       all(c("Z431|NA|NA|NA", "Z038|NA|NA|NA", "DP|K359|Z038|NA", "DP|O244|Z350|Z350", "Z940|N185|NA|NA", "Z421|Z853|NA|NA", "Z940|NA|Z090|NA") %in% tup_z(vl_z)) &&
       !any(mdps %in% c("Z712", "Z450", "Z370", "Z350", "Z090")) && all(d2[mdps == "Z511"] %in% "C189") && !anyNA(mdps) && all(nzchar(mdps)) &&
       all(is.na(vl_z$requalif[vl_z$ghm2 != "23M201"])) && all(is.na(vc_z$das_obligatoire[vc_z$ghm2 != "23M201"])) && all(COLS_REGLE_Z %in% names(vl_z)) && all(COLS_REGLE_Z %in% names(vc_z)) })
ok("Q1 de bout en bout (C1) : ref_z_autonomes = strate × code Z × effectif réel des séjours sans diag2, les deux branches (Z038, Z431, Z940 : 4 séjours chacun par branche) ; à la SÉLECTION le profil sans diag2 est éclaté en un groupe de quota PAR CODE Z (même id_profil — recette id_v1 inchangée —, même quota X que tout DP, plages de variantes disjointes), mdp_pose vide pour tout profil à diag2 ; au LIVRABLE (deux branches) : diag2 vide <=> mdp = le Z posé (jamais « DP »), lettre « 0 » (courts : la branche longs du livrable ne porte pas de lettre), hash_das = hash(code Z + DAS triés) différent du hash des seuls DAS ; la tenue tirée est celle du Z posé",
   { sz <- sel_c1[is.na(sel_c1$diag2), ]; lz <- liv1[is.na(liv1$diag2), ]; Z3 <- c("Z038", "Z04802", "Z431", "Z940")   # §35 : + le bilan préopératoire Z04802
     identical(sort(unique(ref_za$mdp)), Z3) && setequal(ref_za$branche, c("long", "court")) && all(ref_za$n == 4) && nrow(ref_za) == 8 &&
       nrow(sz) == 4 && setequal(sz$mdp_pose, Z3) && dplyr::n_distinct(sz$id_profil) == 1 && length(unique(sz$n_var)) == 1 && all(sz$n_var == max(sel_c1$n_var[sel_c1$population == sz$population[1]])) && all(is.na(sel_c1$mdp_pose[!is.na(sel_c1$diag2)])) &&
       !any(duplicated(unlist(Map(function(d, n) d + seq_len(n) - 1L, sz$variante_debut, sz$n_var)))) &&
       setequal(lz$mdp[lz$branche == "long"], Z3) && setequal(lz$mdp[lz$branche == "court"], Z3) && all(lz$lettre[lz$branche == "court"] == LETTRE_SANS_DIAG) && !any(liv1$mdp == MDP_SANS_CODE & is.na(liv1$diag2)) &&
       { tires <- mapply(function(d, o) paste(setdiff(d, o), collapse = " "), split_das(lz$diagnostic_associes), split_das(lz$das_obligatoire)); all(lz$hash_das == hash_das_de(tires, lz$mdp)) } &&   # §35 : DAS TIRÉS (l'affection d'un Z04802, ajoutée après, n'entre pas dans le hash)
        all(lz$hash_das != hash_das_de(lz$diagnostic_associes)) && !any(duplicated(lz[, c("id_profil", "hash_das")])) && !anyDuplicated(liv1$id_scenario) &&
       "id_scenario" %in% names(tir_all) && { t <- tir_all[!is.na(tir_all$mdp_pose), ]; nrow(t) > 0 && all(liv1$mdp[match(t$id_scenario, liv1$id_scenario)] == t$mdp_pose) } })
ok("Q2 de bout en bout (C1) : requalif et das_obligatoire arrivent AVEC la tenue — O244 (obstétrique requalifiée) : mdp = DP, requalif = Z350, Z350 présent dans diagnostic_associes, nb_das = nombre de DAS livrés, hash_das = hash des DAS TIRÉS (sans le Z350, donc différent du hash des DAS livrés) ; K359 : requalif = Z038 sans DAS obligatoire ; Z940 autonome issu du double Z S2 : requalif = Z090 ; hors fixtures : colonnes vides ; ASSERTION DU LIVRABLE : tout das_obligatoire figure dans diagnostic_associes (contrôle au rapport, compté au TOTAL anomalies = 0) ; méta : notes des deux colonnes (requalif JAMAIS dans un prompt), contrat diag2 nullable",
   { ob <- liv1$das_obligatoire %in% "Z350"; bp <- liv1$das_obligatoire %in% "N390"; das_bp <- split_das(liv1$diagnostic_associes[bp]); das_ob <- split_das(liv1$diagnostic_associes[ob]); sans <- vapply(das_ob, function(d) paste(setdiff(d, "Z350"), collapse = " "), character(1))
     any(ob & liv1$branche == "long") && any(ob & liv1$branche == "court") && all(liv1$das_obligatoire[ob] == "Z350") && all(liv1$requalif[ob] == "Z350") && all(liv1$diag2[ob] == "O244") && all(liv1$mdp[ob] == MDP_SANS_CODE) &&
       all(vapply(das_ob, function(d) "Z350" %in% d, logical(1))) && all(liv1$nb_das[ob] == lengths(das_ob)) && all(liv1$hash_das[ob] == hash_das_de(sans)) && all(liv1$hash_das[ob] != hash_das_de(liv1$diagnostic_associes[ob])) &&
       controle_das_obligatoire(liv1)$manquants == 0 && controle_das_obligatoire(liv1)$lignes == sum(ob) + sum(bp) && sum(ob) + sum(bp) == sum(!is.na(liv1$das_obligatoire)) &&
       # §35 (Q165) — bilan préopératoire Z04802 : diag2 vide, mdp = le Z, jamais de requalif, N390 présent dans les DAS livrés, hash au tiré (le Z + les DAS sans N390, Q171)
       any(bp & liv1$branche == "long") && any(bp & liv1$branche == "court") && all(liv1$mdp[bp] == "Z04802") && all(is.na(liv1$diag2[bp])) && all(is.na(liv1$requalif[bp])) && all(vapply(das_bp, function(d) "N390" %in% d, logical(1))) && all(liv1$nb_das[bp] == lengths(das_bp)) &&
       all(liv1$hash_das[bp] == hash_das_de(vapply(das_bp, function(d) paste(setdiff(d, "N390"), collapse = " "), character(1)), liv1$mdp[bp])) && all(bp[liv1$mdp %in% "Z04802" & liv1$repli_admin == 0]) &&
       # Z imposé standard : jamais requalifié, le symptôme en diag2
       any(liv1$diag2 %in% "G473") && any(liv1$diag2 %in% "R0683") && all(liv1$mdp[liv1$diag2 %in% c("G473", "R0683") & liv1$repli_admin == 0] == "Z04801") && all(is.na(liv1$requalif[liv1$diag2 %in% c("G473", "R0683")])) && all(liv1$diag2[liv1$diag2 %in% "O244"] == "O244") && all(ob[liv1$diag2 %in% "O244" & liv1$repli_admin == 0]) &&
       any(liv1$diag2 %in% "K359") && all(liv1$requalif[liv1$diag2 %in% "K359" & liv1$repli_admin == 0] == "Z038") && all(is.na(liv1$das_obligatoire[liv1$diag2 %in% "K359"])) &&
       all(liv1$requalif[is.na(liv1$diag2) & liv1$mdp == "Z940"] == "Z090") && all(is.na(liv1$requalif[is.na(liv1$diag2) & liv1$mdp != "Z940"])) && all(is.na(liv1$requalif[liv1$ghm2 != "23M201"])) && all(is.na(liv1$das_obligatoire[liv1$ghm2 != "23M201"])) &&
       sum(grepl("das_obligatoire manquants = 0", rap_f)) >= 2 && !any(grepl("das_obligatoire manquants = [1-9]", rap_f)) && any(grepl("TOTAL anomalies = 0", rap_f)) &&
       identical(names(ml1$notes_colonnes), COLS_REGLE_Z) && grepl("JAMAIS dans un prompt", ml1$notes_colonnes$requalif) && grepl("générique", ml1$notes_colonnes$das_obligatoire) && isTRUE(ml1$contrat_diag2$nullable) && grepl("NULLABLE", ml1$notes_familles$diagnostics) })
ok("type_unite côté courts (livrable C1, §26) : courts peuplés (valeurs de la photographie, zéro NA, tirés AVEC la tenue : (pivots, modes, mdp, type_unite) observés ensemble dans la photographie au niveau fin) ; longs = pivot du profil ; méta : provenance par branche (notes_familles$contexte_sejour), colonnes_na_par_branche sans type_unite côté courts ; revue : colonne remplie sur les deux branches ; rapport na_habillage = 0 avec la colonne",
   { vc <- arrow::read_parquet(FICHIER_REF("ref_v_admin_courts")); lc <- liv1[liv1$branche == "court", ]; ll <- liv1[liv1$branche == "long", ]
     cle_v <- do.call(paste, c(lapply(vc[, c(PIVOTS_COURTS, COLS_ADMIN_COURTS)], as.character), sep = "|")); cle_l <- do.call(paste, c(lapply(lc[, c(PIVOTS_COURTS, COLS_ADMIN_COURTS)], as.character), sep = "|"))
     rv <- utils::read.csv2(FICHIER_REVUE(), stringsAsFactors = FALSE); cat_tu <- unique(lire_catalogue(DIR_CATALOGUE(), colonnes = "type_unite")$type_unite)
     all(!is.na(lc$type_unite)) && all(lc$type_unite %in% vc$type_unite) && all(cle_l[lc$repli_admin == 0] %in% cle_v) && all(!is.na(ll$type_unite)) && all(ll$type_unite %in% cat_tu) &&
       grepl("provenance PAR BRANCHE", ml1$notes_familles$contexte_sejour) && !"type_unite" %in% unlist(ml1$colonnes_na_par_branche$court) && all(c("court", "long") %in% names(ml1$colonnes_na_par_branche)) &&
       "type_unite" %in% names(rv) && all(!is.na(rv$type_unite) & nzchar(rv$type_unite)) && all(c("court", "long") %in% rv$branche) && "type_unite" %in% ml1$habillage_courts$colonnes_controlees })
ok("repli parts au-delà de SEUIL_MONOFICHIER : scenarios_C1/part_*.parquet + méta (forme parts) ; lire_corpus_final identique ; retour au monofichier (idempotence)",
   { assign("SEUIL_MONOFICHIER", 10L, envir = globalenv()); invisible(sortie(etape_finalisation())); mlp <- yaml::read_yaml(FICHIER_LIVRABLE_META()); lp <- lire_corpus_final("C1")
     etat_parts <- !file.exists(FICHIER_LIVRABLE()) && dir.exists(DIR_LIVRABLE_PARTS()) && length(list.files(DIR_LIVRABLE_PARTS(), pattern = "^part_")) >= 2
     assign("SEUIL_MONOFICHIER", 5000000L, envir = globalenv()); invisible(sortie(etape_finalisation())); lm <- lire_corpus_final("C1")
     mlp$forme == "parts" && etat_parts && meme_contenu(lp, liv1) && meme_contenu(lm, liv1) && file.exists(FICHIER_LIVRABLE()) && !dir.exists(DIR_LIVRABLE_PARTS()) })
ok("multiplication admin N = 3 (paramètre de campagne) : lignes longues == scénarios × 3 (moins les strates à moins de 3 combinaisons), suffixes -a2 / -a3 uniques, contrôle §8.2 au rapport ; retour à N = 1 : livrable identique bit à bit",
   { assign("NB_VARIANTES_ADMIN_LONGS", 3L, envir = globalenv()); invisible(sortie(etape_habillage_longs())); invisible(sortie(etape_finalisation())); l3 <- lire_corpus_final("C1", branche = "long"); r3 <- readLines(FICHIER_RAPPORT()); m3 <- yaml::read_yaml(FICHIER_LIVRABLE_META())
     assign("NB_VARIANTES_ADMIN_LONGS", 1L, envir = globalenv()); invisible(sortie(etape_habillage_longs())); invisible(sortie(etape_finalisation()))
     n_sc <- dplyr::n_distinct(id_scenario_base(l3$id_scenario))
     nrow(l3) > n_sc && nrow(l3) <= 3 * n_sc && !anyDuplicated(l3$id_scenario) && any(grepl("-a2$", l3$id_scenario)) && setequal(unique(id_scenario_base(l3$id_scenario)), unique(finaux$id_scenario)) &&
       m3$habillage_longs$NB_VARIANTES_ADMIN_LONGS == 3L && any(grepl("tenues admin N = 3", r3)) && meme_contenu(lire_corpus_final("C1"), liv1) })
ok("Q76 : courts N = 2 (paramètre de campagne) : 2 tenues pondérées sans remise par scénario, id_scenario suffixé -a2, lignes = scénarios × 2 au rapport (strates à une combinaison chiffrées à part), unicité toutes branches ; retour à N = 1 identique bit à bit",
   { assign("NB_VARIANTES_ADMIN_COURTS", 2L, envir = globalenv()); unlink(DIR_HABILLE_COURTS(), recursive = TRUE); invisible(sortie(etape_tirage_courts())); c2t <- arrow::read_parquet(FICHIER_COURTS_CAMPAGNE()); m2t <- yaml::read_yaml(FICHIER_COURTS_CAMPAGNE_META())
     invisible(sortie(etape_finalisation())); r2t <- readLines(FICHIER_RAPPORT()); liv2t <- lire_corpus_final("C1")
     assign("NB_VARIANTES_ADMIN_COURTS", 1L, envir = globalenv()); unlink(DIR_HABILLE_COURTS(), recursive = TRUE); invisible(sortie(etape_tirage_courts())); invisible(sortie(etape_finalisation()))
     n_sc <- dplyr::n_distinct(id_scenario_base(c2t$id_scenario))
     nrow(c2t) > n_sc && nrow(c2t) <= 2 * n_sc && !anyDuplicated(c2t$id_scenario) && any(grepl("-a2$", c2t$id_scenario)) && setequal(unique(id_scenario_base(c2t$id_scenario)), unique(sc_c1$id_scenario)) && m2t$lignes_attendues == 2 * m2t$scenarios_gardes &&
       any(grepl("tenues admin N = 2 : lignes = " %+% nrow(c2t), r2t)) && any(grepl("id_scenario dupliqués dans le livrable \\(toutes branches\\) = 0$", r2t)) && !anyDuplicated(liv2t$id_scenario) &&
       identical(as.data.frame(arrow::read_parquet(FICHIER_COURTS_CAMPAGNE())), as.data.frame(sc_c1)) && meme_contenu(lire_corpus_final("C1"), liv1) })
ok("finalisation relancée sans lots habillés ni scénarios courts habillés : reconstruction depuis les chunks des DEUX branches (aucun re-tirage), livrable identique",
   { unlink(file.path(DIR_CAMPAGNE(), "habille"), recursive = TRUE); o <- sortie(etape_finalisation()); any(grepl("reconstruction via etape_habillage_longs", o)) && any(grepl("reconstruction via etape_tirage_courts", o)) && any(grepl("déjà présent, sauté", o)) && meme_contenu(lire_corpus_final("C1"), liv1) })
ok("finalisation sans aucun courts de campagne (chunks_courts absents) -> message actionnable (étape de campagne après la sélection), rien écrasé",
   { d_c <- DIR_CHUNKS_COURTS(); d_tmp <- d_c %+% ".bak"; file.rename(d_c, d_tmp); unlink(DIR_HABILLE_COURTS(), recursive = TRUE)
     err <- tryCatch({ invisible(sortie(etape_finalisation())); NULL }, error = function(e) conditionMessage(e)); file.rename(d_tmp, d_c); invisible(sortie(etape_tirage_courts()))
     !is.null(err) && grepl("scénarios courts de la campagne absents", err) && grepl("étape DE CAMPAGNE", err) && meme_contenu(lire_corpus_final("C1"), liv1) })
ok("rapport fixe : réalisé vs cible, doublons éliminés, manque à gagner, anomalies = 0",
   any(grepl("réalisé vs cible", rap_f)) && any(grepl("Doublons éliminés par DP", rap_f)) && any(grepl("manque à gagner", rap_f)) && any(grepl("TOTAL anomalies = 0", rap_f)))
ok("finalisation en flux == statistiques globales (contrôles, taux) sur les mêmes lignes",
   { st <- stats_branche(finaux, PIVOTS_LONGS, ETAPES_ENV$ctx$codes_imprecis, c("diag2", "graine", "diagnostic_associes")); r <- ETAPES_ENV$rapport$longs_fixe
     cles <- c("doublons_categorie", "diabete_hors_flag", "i10_avec_hta_autres", "poids_sous_seuil")
     tot <- Reduce(`+`, lapply(r, function(x) unlist(x$stats$controles[cles]))); identical(unname(as.integer(tot)), unname(as.integer(unlist(st$controles[cles])))) && sum(vapply(r, function(x) x$stats$n, integer(1))) == st$n })
ok("etat_pipeline (fixe) : sélection, chunks par population, habillage, finalisation FAIT", { e <- etat_pipeline(); all(e$statut[e$etape %in% c("etape_selection_longs", "etape_tirage_das_longs", "etape_habillage_longs", "etape_finalisation")] == "FAIT") })
ok("echantillon_revue : tiré du livrable unifié, branches court et long, id_scenario partout", { rv <- readr::read_csv2(FICHIER_REVUE(), show_col_types = FALSE); "court" %in% rv$branche && "long" %in% rv$branche && "id_scenario" %in% names(rv) && all(!is.na(rv$id_scenario[grepl("^longs_", rv$branche)])) })
ok("C1 sans registre : aucun registre écrit ; chunks porteurs d'id_scenario", !dir.exists(DIR_REGISTRE()) && "id_scenario" %in% names(finaux) && !anyDuplicated(finaux$id_scenario[!duplicated(finaux[, c("id_scenario")])]))
# ---- rétro-inscription de C1 (campagne tirée sans registre), puis campagne C2 SOUS registre
cat("\n# campagnes : rétro-inscription de C1, campagne C2 sous registre\n")
invisible(sortie(etape_retro_inscrire(DIR_SELECTION(), DIR_CHUNKS_LONGS(), "C1")))
reg1 <- lire_registre(DIR_REGISTRE())
ok("rétro-inscription : registre_C1 == scénarios réellement tirés (id recalculés sur pivots + graine, DPEC via sélection)",
   reg1$nb_campagnes == 1 && reg1$nb_scenarios == nrow(dplyr::distinct(finaux, id_scenario)) && setequal(reg1$lignes$id_scenario, unique(finaux$id_scenario)) && all(!is.na(reg1$lignes$DPEC)) && setequal(reg1$lignes$id_profil, sel_c1$id_profil[sel_c1$id_profil %in% reg1$lignes$id_profil]))
ok("rétro-inscription idempotente", identical(sortie(etape_retro_inscrire(DIR_SELECTION(), DIR_CHUNKS_LONGS(), "C1")) |> length() > 0, TRUE) && reg1$nb_scenarios == lire_registre(DIR_REGISTRE())$nb_scenarios)
ok("registre : réinscrire une campagne divergente -> stop append-only", grepl("append-only", tryCatch(ecrire_registre_campagne(dplyr::mutate(reg1$lignes, hash_das = "x"), "C1", DIR_REGISTRE()), error = function(e) conditionMessage(e))))
# rétro-inscription des COURTS de C1 (corpus courts tiré sans registre) : EXTENSION append-only du registre_C1 (branche court ajoutée, longs intacts)
log_rc <- sortie(etape_retro_inscrire_courts("C1", FICHIER_COURTS_CAMPAGNE("C1")))
reg1 <- lire_registre(DIR_REGISTRE()); sc_c1 <- arrow::read_parquet(FICHIER_COURTS_CAMPAGNE("C1"))
ok("rétro-inscription courts : registre_C1 étendu (branche court), scénarios inscrits == scénarios distincts du corpus courts (lignes = variantes admin), longs intacts, ids k…, DPEC renseignés, idempotente",
   any(grepl("étendu \\(append-only\\) — branche court ajoutée", log_rc)) && any(grepl("\\(égaux\\)", log_rc)) && reg1$nb_campagnes == 1 && sum(reg1$lignes$branche == "court") == dplyr::n_distinct(sc_c1$id_scenario) &&
     sum(reg1$lignes$branche == "long") == nrow(dplyr::distinct(finaux, id_scenario)) && setequal(reg1$lignes$id_scenario[reg1$lignes$branche == "court"], unique(sc_c1$id_scenario)) && all(grepl("^k", reg1$lignes$id_profil[reg1$lignes$branche == "court"])) &&
     all(!is.na(reg1$lignes$DPEC)) && reg1$par_campagne$nb_courts == dplyr::n_distinct(sc_c1$id_scenario) && { invisible(sortie(etape_retro_inscrire_courts("C1", FICHIER_COURTS_CAMPAGNE("C1")))); lire_registre(DIR_REGISTRE())$nb_scenarios == reg1$nb_scenarios })
ok("etat_pipeline : ligne registre", { e <- etat_pipeline(); e$statut[e$etape == "registre_tirages"] == "FAIT" && grepl("1 campagne", e$preuve[e$etape == "registre_tirages"]) })
# Épuisement déterministe d'un DP (registre synthétique C1b) pour exercer le recyclage en C2 : toutes les lignes
# adultes du DP le moins fourni (hors classe plafonnée) sont marquées consommées.
parts$pop <- population_de(parts$cage, POPULATIONS)
cand <- parts[parts$pop == "adulte" & !parts$DPEC %in% names(PLAFONDS_DPEC), ] |> dplyr::count(diag2) |> dplyr::arrange(n, diag2)
dp_epuise <- cand$diag2[1]; lig_ep <- parts[parts$pop == "adulte" & parts$diag2 == dp_epuise, ]
reg_c1b <- tibble::tibble(id_profil = lig_ep$id_profil, variante = 1L, id_scenario = id_scenario_de(lig_ep$id_profil, 1L), hash_das = paste0("synth", seq_len(nrow(lig_ep))),
                          campagne = "C1b", population = "adulte", diag2 = dp_epuise, DPEC = lig_ep$DPEC, date = "2026-09-16")
reg_c1b <- reg_c1b[!reg_c1b$id_scenario %in% reg1$lignes$id_scenario, ]   # ne pas dupliquer les id_scenario déjà tirés en C1
if(nrow(reg_c1b) > 0) ecrire_registre_campagne(reg_c1b, "C1b", DIR_REGISTRE())   # sans colonne branche : long implicite
reg1 <- lire_registre(DIR_REGISTRE())
ok("registre synthétique C1b : DP " %+% dp_epuise %+% " entièrement consommé chez les adultes", all(lig_ep$id_profil %in% reg1$par_profil$id_profil) && reg1$nb_campagnes == 2)
# changement de campagne : vider chunks + sélection + méta + habillé (le registre ne se vide JAMAIS)
# arborescence par campagne : 40_campagnes/C2/ est un dossier neuf, rien à vider (C1 reste intact et sera comparé plus bas)
surcharger(SURCHARGE_PROD, "CAMPAGNE <- 'C2'", "REGISTRE_ACTIF <- TRUE"); source(file.path(proj_pr, "config.R"))
invisible(sortie(lancer("tirage.R")))
invisible(sortie(etape_selection_longs()))
sel_c2 <- purrr::list_rbind(purrr::compact(lapply(names(POPULATIONS), function(pp) lire_catalogue(DIR_SELECTION(pp)))))
vierges_c2 <- sel_c2[sel_c2$origine_profil == "vierge", ]; recycles_c2 <- sel_c2[sel_c2$origine_profil == "recycle", ]
ok("C2 : anti-jointure effective (lignes vierges hors registre C1), recyclage seulement quand le DP n'a plus de ligne vierge",
   !any(vierges_c2$id_profil %in% reg1$lignes$id_profil) && all(recycles_c2$id_profil %in% reg1$lignes$id_profil) && nrow(recycles_c2) > 0 &&
     { grp <- function(d) ifelse(d$DPEC %in% names(PLAFONDS_DPEC), d$DPEC, ".reste"); parts$pop <- population_de(parts$cage, POPULATIONS); parts$grp <- grp(parts); recycles_c2$grp <- grp(recycles_c2)
       all(vapply(seq_len(nrow(recycles_c2)), function(i){ lig <- parts[parts$diag2 == recycles_c2$diag2[i] & parts$pop == recycles_c2$population[i] & parts$grp == recycles_c2$grp[i], ]; all(lig$id_profil %in% reg1$lignes$id_profil) }, logical(1))) })
ok("C2 : recyclage numéroté après variante_max de C1, hash_das de C1 exclus",
   { # §29 : un profil sans diag2 éclaté en plusieurs codes Z partage son id_profil entre plusieurs lignes : plages de variantes DISJOINTES (decaler_variantes_partagees), la première après variante_max
       vm <- reg1$par_profil$variante_max[match(recycles_c2$id_profil, reg1$par_profil$id_profil)]; part <- recycles_c2$id_profil %in% recycles_c2$id_profil[duplicated(recycles_c2$id_profil)]
       dec <- stats::ave(as.numeric(recycles_c2$n_var), recycles_c2$id_profil, FUN = function(v) cumsum(v) - v)
       all(recycles_c2$variante_debut == vm + 1L + dec) && all(recycles_c2$variante_debut[!part] == vm[!part] + 1L) && all(nzchar(recycles_c2$hash_exclus)) && all(vierges_c2$variante_debut == 1L + stats::ave(as.numeric(vierges_c2$n_var), vierges_c2$id_profil, FUN = function(v) cumsum(v) - v)) })
ok("C2 : plancher automatique — chaque DP du catalogue de la population sélectionné", all(unique(paste(population_de(parts$cage, POPULATIONS), parts$diag2)) %in% unique(paste(sel_c2$population, sel_c2$diag2))))
mt2 <- yaml::read_yaml(FICHIER_SELECTION_META())
ok("meta_tirage C2 : campagne, registre actif, recette tracés ; garde-fou sur CAMPAGNE", mt2$CAMPAGNE == "C2" && isTRUE(mt2$REGISTRE_ACTIF) && mt2$RECETTE_ID == RECETTE_ID && grepl("CAMPAGNE", verifier_meta_tirage(mt2, modifyList(mt2, list(CAMPAGNE = "C3")), c("CAMPAGNE"))))
# courts C2 SOUS registre : recyclage = variantes nouvelles directement (pivots peu nombreux, destinés à resservir)
log_cc2 <- sortie(etape_tirage_courts()); mcc2 <- yaml::read_yaml(FICHIER_COURTS_CAMPAGNE_META()); sc_c2 <- arrow::read_parquet(FICHIER_COURTS_CAMPAGNE())
ok("courts C2 sous registre : pivots déjà tirés en C1 recyclés (variantes numérotées après variante_max de C1, hash_das de C1 exclus), pivots nouveaux vierges ; budget == ratio × volume attendu C2 ; déterminisme par campagne (C2 != C1)",
   { vm1 <- reg1$par_profil; rec <- sc_c2[sc_c2$id_profil %in% vm1$id_profil, ]; vie <- sc_c2[!sc_c2$id_profil %in% vm1$id_profil, ]
     mcc2$n_pivots_recycles > 0 && nrow(rec) > 0 && all(rec$variante > vm1$variante_max[match(rec$id_profil, vm1$id_profil)]) && all(vie$variante >= 1) &&
       !any(paste(rec$id_profil, rec$hash_das) %in% paste(reg1$lignes$id_profil, reg1$lignes$hash_das)) && mcc2$budget == round(RATIO_COURTS * mt2$volume_attendu) && mcc2$seed_base != mcc1$seed_base &&
       any(grepl("recyclés = " %+% mcc2$n_pivots_recycles, log_cc2)) && !anyDuplicated(c(unique(sc_c1$id_scenario), unique(sc_c2$id_scenario))) })
invisible(sortie(etape_tirage_das_longs())); invisible(sortie(etape_habillage_longs())); invisible(sortie(etape_finalisation()))
reg2 <- lire_registre(DIR_REGISTRE())
finaux2 <- lire_corpus_final("C2", branche = "long"); liv2 <- lire_corpus_final("C2")
# ---- identité de la branche LONGS (chantier « type_unite côté courts ») : empreinte canonique de la branche longs de C2 (fixture figée,
# seeds figés), FIGÉE AVANT le chantier — toute modification des longs (sélection, tirage, habillage, livrable) la ferait changer.
# INVARIANT SACRÉ (Q86 actée, CLAUDE.md §3, journal §26.7) : cette valeur, au même titre que les recettes id_v1 et id_courts_v1, ne se
# modifie JAMAIS sans décision utilisateur explicite consignée au journal. Un chantier qui la fait légitimement changer le DIT et le
# JUSTIFIE AVANT de proposer la nouvelle valeur — jamais l'inverse (on ne « constate » pas une nouvelle empreinte pour la recopier).
digest_branche <- function(d){ d <- as.data.frame(d); d <- d[, sort(names(d)), drop = FALSE]; for(cc in names(d)){ v <- as.character(d[[cc]]); v[is.na(v)] <- ""; d[[cc]] <- v }
  d <- d[do.call(order, c(d, list(method = "radix"))), , drop = FALSE]; substr(sha256_vec(paste(c(paste(names(d), collapse = "\t"), do.call(paste, c(d, sep = "\t"))), collapse = "\n")), 1, 16) }
dig_longs_c2 <- digest_branche(finaux2); cat("   empreinte canonique de la branche longs C2 :", dig_longs_c2, "(", nrow(finaux2), "lignes,", ncol(finaux2), "colonnes )\n")
# §29 (chantier « Z sans DR ») : la valeur change LÉGITIMEMENT — changement DIT et JUSTIFIÉ au journal (§29.12) AVANT la nouvelle valeur :
#   (1) deux colonnes de plus dans la branche (requalif, das_obligatoire : 36 -> 38) ; (2) les FIXTURES_Z ajoutent 7 groupes de quota en population
#   adulte (4 DP + 3 codes Z posés) : NB_CRH_CIBLE se répartit sur davantage de groupes, moins de variantes par DP, donc moins de scénarios nouveaux
#   gardés en C2 sous registre (54 -> 39 lignes). CONTRE-ÉPREUVE (journal §29.16) : la suite entière rejouée sur la base privée des séjours FIXTURES_Z
#   rend, pour cette branche privée des deux colonnes nouvelles, EXACTEMENT l'ancienne valeur a54029641743361a (54 lignes) — rien d'autre ne l'a fait bouger.
#   Valeur d'avant le chantier : a54029641743361a (54 lignes, 36 colonnes). Nouvelle valeur PROPOSÉE, soumise à décision explicite (Q144).
# §35 (micro-lot Q165, séjours « Z imposé » dans la base fictive) : la valeur change LÉGITIMEMENT — changement DIT et JUSTIFIÉ au journal (§35.2) AVANT la
#   nouvelle valeur : 3 cas gardés de plus dans la strate des fixtures (2 DP + 1 code Z posé = 3 groupes de quota en population adulte), donc le mécanisme (2)
#   ci-dessus, et lui seul ; aucune colonne en plus (38) ; AUCUNE ligne de code du pipeline modifiée. CONTRE-ÉPREUVE : même code, base sans ces cas = la passe
#   du §34.4, qui rend 52ba5b921d0d9c90 (39 lignes). Valeur d'avant ce lot : 52ba5b921d0d9c90 (39 × 38, Q144). Nouvelle valeur PROPOSÉE, soumise à décision (Q173).
ok("identité de la branche LONGS : empreinte canonique de la branche longs de C2 == valeur figée (8c631f0de499f7dc, 40 lignes × 38 colonnes, identique avec et sans arrow — PROPOSÉE, Q173 ; avant le micro-lot Q165 « Z imposé dans la base de test » : 52ba5b921d0d9c90, 39 × 38 — changement justifié au journal §35.2 ; avant le chantier « Z sans DR » : a54029641743361a, 54 × 36 — §29.12, contre-épreuve §29.16)",
   identical(dig_longs_c2, "8c631f0de499f7dc") && nrow(finaux2) == 40 && ncol(finaux2) == 38 && all(COLS_REGLE_Z %in% names(finaux2)))
# Garde de la doctrine kit (§27) : le kit ne touche NI les graines NI le catalogue NI les pivots courts — empreintes du catalogue, des
# id_profil, du tirable courts et des identifiants courts == valeurs figées sur le commit b56a7cc, AVANT le chantier (même fonction d'empreinte).
EMPREINTES_AVANT_KIT <- c(catalogue = "a396c5fb7de23ada", id_profil = "18d3332291bb9cac", pivots = "51e8e8ba359cd8e0", id_courts = "18386489d3546c0a")
empreintes_ids <- function(cat_, piv_) c(catalogue = digest_branche(cat_), id_profil = substr(sha256_vec(paste(sort(cat_$id_profil, method = "radix"), collapse = "\n")), 1, 16),
                                         pivots = digest_branche(piv_), id_courts = substr(sha256_vec(paste(sort(id_profil_courts_de(piv_), method = "radix"), collapse = "\n")), 1, 16))
cat_n <- lire_catalogue(DIR_CATALOGUE()); piv_n <- arrow::read_parquet(FICHIER_PIVOTS_COURTS())
# §29 : les fixtures Z ajoutent 5 profils au catalogue et 5 pivots au tirable, tous dans LEUR strate (ghm2 23M201 : K359, N185, O244, Z853 et
# le profil sans diag2). Les valeurs figées ne sont PAS recopiées : elles sont affirmées, inchangées, sur le catalogue et le tirable HORS de cette
# strate — les 1 047 profils et 165 pivots d'avant le chantier, mêmes lignes, mêmes identifiants (recettes id_v1 / id_courts_v1 intactes).
FZ <- "23M201"; cat_h <- cat_n[cat_n$ghm2 != FZ, , drop = FALSE]; piv_h <- piv_n[piv_n$ghm2 != FZ, , drop = FALSE]
ok("doctrine kit, garde (kit neutre) : HORS de la strate des fixtures Z (§29), catalogue (1047 profils), id_profil, tirable courts (165 pivots) et identifiants courts == empreintes figées AVANT le chantier doctrine kit — valeurs INCHANGÉES ; les fixtures Z n'ajoutent que 7 profils (dont 1 sans diag2, part « 0 » ; §35 : + G473 et R0683, le bilan préopératoire rejoint le profil sans diag2) et 7 pivots (dont 1 sans diag2), aux identifiants distincts de tous les autres",
   identical(empreintes_ids(cat_h, piv_h), EMPREINTES_AVANT_KIT) && nrow(cat_h) == 1047 && nrow(piv_h) == 165 && sum(cat_h$diagnostic_associes == "NA") == 17 &&
     nrow(cat_n) == 1054 && nrow(piv_n) == 172 && sum(is.na(cat_n$diag2)) == 1 && sum(is.na(piv_n$diag2)) == 1 && all(cat_n$lettre[is.na(cat_n$diag2)] == LETTRE_SANS_DIAG) &&
     !anyDuplicated(cat_n$id_profil) && !anyDuplicated(id_profil_courts_de(piv_n)) && setequal(cat_n$diag2[cat_n$ghm2 == FZ], c("K359", "N185", "O244", "Z853", "G473", "R0683", NA)))
ok("C2 : registre_C2 (deux branches) écrit automatiquement en fin de finalisation ; 3 campagnes (C1, C1b, C2) ; scénarios C2 == corpus C2 (longs ET courts) ; agrégats par branche",
   reg2$nb_campagnes == 3 && setequal(reg2$lignes$id_scenario[reg2$lignes$campagne == "C2"], unique(liv2$id_scenario)) && setequal(reg2$lignes$id_scenario[reg2$lignes$campagne == "C2" & reg2$lignes$branche == "long"], unique(finaux2$id_scenario)) &&
     reg2$par_campagne$nb_courts[reg2$par_campagne$campagne == "C2"] == dplyr::n_distinct(sc_c2$id_scenario) && reg2$par_campagne$nb_courts[reg2$par_campagne$campagne == "C1b"] == 0 && nrow(reg2$par_branche) == 2 &&
     !anyDuplicated(liv2$id_scenario) && yaml::read_yaml(FICHIER_LIVRABLE_META())$id_scenario_dupliques == 0 &&
     yaml::read_yaml(FICHIER_LIVRABLE_META())$volumes$court$scenarios == dplyr::n_distinct(sc_c2$id_scenario))
ok("C2 : le DP épuisé est recyclé (variantes numérotées après C1/C1b) et retenu par le plancher", dp_epuise %in% recycles_c2$diag2 && dp_epuise %in% sel_c2$diag2)
ok("bout-en-bout : aucun id_scenario dupliqué dans l'union C1 ∪ C2 toutes branches ; aucun hash_das réutilisé pour un même profil (long ou pivot court) entre campagnes",
   !anyDuplicated(reg2$lignes$id_scenario) && !anyDuplicated(reg2$lignes[, c("id_profil", "hash_das")]) && !anyDuplicated(c(unique(finaux$id_scenario), unique(finaux2$id_scenario))) && !anyDuplicated(c(unique(liv1$id_scenario), unique(liv2$id_scenario))))
ok("courts C2 : campagne inscrite côté courts = close (chunks_courts absents -> stop, aucun re-tirage) ; chunks présents -> relecture sûre",
   { d_c <- DIR_CHUNKS_COURTS(); d_tmp <- d_c %+% ".bak"; file.rename(d_c, d_tmp)
     err <- tryCatch({ invisible(sortie(etape_tirage_courts())); NULL }, error = function(e) conditionMessage(e)); file.rename(d_tmp, d_c); o <- sortie(etape_tirage_courts())
     !is.null(err) && grepl("campagne CLOSE côté courts", err) && grepl("Aucun re-tirage", err) && any(grepl("courts déjà inscrits au registre", o)) && any(grepl("déjà présent, sauté", o)) && identical(as.data.frame(arrow::read_parquet(FICHIER_COURTS_CAMPAGNE())), as.data.frame(sc_c2)) })
dp_cat <- unique(parts$diag2)
# Strates de référence vides (sample_das_long renvoie NULL : aucun candidat hors graine) : seules
# causes admises d'absence d'un DP dans un corpus, avec les recyclages entièrement éliminés en C2.
idx_t <- indexer_ref_das(arrow::read_parquet(file.path(DIR_REFERENCES, nom_ref("ref_das_aigu"))))
strate_vide <- function(sel) vapply(seq_len(nrow(sel)), function(i){ tmp <- idx_t[[cle_strate(sel$diag2[i], sel$mode_hospit[i], sel$sexe[i], sel$cage[i], sel$ghm2[i])]]
  is.null(tmp) || nrow(tmp[!tmp$das %in% split_das(sel$diagnostic_associes[i])[[1]], , drop = FALSE]) == 0 }, logical(1))
dp_vides <- function(sel){ v <- strate_vide(sel); setdiff(unique(sel$diag2), unique(sel$diag2[!v])) }
ok("plancher : chaque DP du catalogue sélectionné en C1 comme en C2", all(dp_cat %in% sel_c1$diag2) && all(dp_cat %in% sel_c2$diag2))
ok("chaque DP présent dans le corpus C1 sauf strates de référence vides ; dans C2 sauf strates vides et recyclages entièrement éliminés (souplesse actée, comptés)",
   { m1 <- setdiff(dp_cat, unique(reg2$lignes$diag2[reg2$lignes$campagne == "C1"])); m2 <- setdiff(dp_cat, unique(reg2$lignes$diag2[reg2$lignes$campagne == "C2"]))
     cat("   DP absents : C1 =", length(m1), "(strates vides", length(dp_vides(sel_c1)), ") ; C2 =", length(m2), "\n")
     all(m1 %in% dp_vides(sel_c1)) && all(m2 %in% c(dp_vides(sel_c2), recycles_c2$diag2)) && length(m2) < length(dp_cat) })
ok("classe plafonnée aux volumes attendus dans les deux campagnes (1 par DP de la classe)",
   { c1 <- reg2$lignes[reg2$lignes$campagne == "C1" & reg2$lignes$branche == "long" & reg2$lignes$DPEC == "Accouchement normal mère", ]; c2 <- reg2$lignes[reg2$lignes$campagne == "C2" & reg2$lignes$branche == "long" & reg2$lignes$DPEC == "Accouchement normal mère", ]
     nrow(c1) == dplyr::n_distinct(paste(c1$population, c1$diag2)) && nrow(c2) <= dplyr::n_distinct(paste(sel_c2$population[sel_c2$DPEC == "Accouchement normal mère"], sel_c2$diag2[sel_c2$DPEC == "Accouchement normal mère"])) && nrow(c1) > 3 })
ok("rapport C2 : section campagne (vierges / recyclés), consommation cumulée par DPEC, DP proches de l'épuisement",
   { r2 <- readLines(FICHIER_RAPPORT()); any(grepl("Campagne C2 \\(registre actif\\)", r2)) && any(grepl("consommation cumulée du catalogue par DPEC", r2)) && any(grepl("épuisement total", r2)) && any(grepl("Classes DPEC plafonnées", r2)) })
ok("corpus C2 : id_scenario, origine des profils et DPEC/TPEC en sortie", all(c("id_scenario", "id_profil", "hash_das", "DPEC", "TPEC") %in% names(finaux2)) && "recycle" %in% sel_c2$origine_profil)
# --- lot « notebook campagnes » : deux corpus le même jour, garde-fous, relecture datée inter-sessions
ok("C1 puis C2 : deux livrables (scenarios_C1, scenarios_C2) et deux dossiers 40_campagnes/<C>/, annexes et livrable de C1 intacts (mêmes id_scenario, rapport_C1 présent)",
   all(file.exists(file.path(DIR_EXPORT_FINAL, c("scenarios_C1.parquet", "scenarios_C1_meta.yaml", "rapport_C1.txt", "echantillon_revue_C1.csv", "scenarios_C2.parquet", "rapport_C2.txt")))) && basename(FICHIER_LIVRABLE()) == "scenarios_C2.parquet" &&
     dir.exists(file.path(DIR_CAMPAGNES, "C1", "selection")) && dir.exists(file.path(DIR_CAMPAGNES, "C2", "selection")) && yaml::read_yaml(file.path(DIR_EXPORT_FINAL, "scenarios_C1_meta.yaml"))$campagne == "C1" &&
     setequal(lire_corpus_final("C1", branche = "long")$id_scenario, finaux$id_scenario) && !identical(sort(unique(finaux2$id_scenario)), sort(unique(finaux$id_scenario))))
# Q49 ACTÉE : campagne inscrite = close ; sélection présente de la même campagne -> relecture (reprise sûre) ; sinon stop
ok("Q49 (a) : reprise complète du lanceur après finalisation + registre -> no-op sûr (sélection relue, chunks sautés, corpus repris, registre inchangé)",
   { reg_avant <- lire_registre(DIR_REGISTRE())$nb_scenarios; Sys.unsetenv("SCENARIOS_PMSI_ETAPES_SEULEMENT")
     log_rep <- sortie(lancer("tirage.R")); Sys.setenv(SCENARIOS_PMSI_ETAPES_SEULEMENT = "1")
     any(grepl("déjà inscrite au registre .* sélection relue, aucune nouvelle sélection", log_rep)) && any(grepl("déjà présent, sauté", log_rep)) && any(grepl("même campagne", log_rep)) && any(grepl("courts déjà inscrits au registre", log_rep)) &&
       lire_registre(DIR_REGISTRE())$nb_scenarios == reg_avant && setequal(lire_corpus_final("C2", branche = "long")$id_scenario, finaux2$id_scenario) && setequal(lire_corpus_final("C2", branche = "court")$id_scenario, sc_c2$id_scenario) })
ok("Q49 (b) : campagne inscrite SANS sélection sur disque -> stop « campagne close », renvoi au chunk ouvrir_campagne de 02_campagne.Rmd, aucun fichier touché",
   { f_mt <- FICHIER_SELECTION_META(); f_bak <- f_mt %+% ".bak"; file.rename(f_mt, f_bak)
     avant <- file.info(list.files(DIR_SELECTION(), recursive = TRUE, full.names = TRUE))$mtime
     err <- tryCatch({ invisible(sortie(etape_selection_longs())); NULL }, error = function(e) conditionMessage(e)); file.rename(f_bak, f_mt)
     !is.null(err) && grepl("campagne CLOSE \\(aucune sélection sur disque\\)", err) && grepl("chunk ouvrir_campagne de 02_campagne.Rmd", err) && identical(avant, file.info(list.files(DIR_SELECTION(), recursive = TRUE, full.names = TRUE))$mtime) })
ok("Q49 (c) : sélection présente d'une AUTRE campagne -> stop « campagne close », aucun re-tirage",
   { f_mt <- FICHIER_SELECTION_META(); orig <- readLines(f_mt); mt_x <- yaml::read_yaml(f_mt); mt_x$CAMPAGNE <- "C1"; yaml::write_yaml(mt_x, f_mt)
     err <- tryCatch({ invisible(sortie(etape_selection_longs())); NULL }, error = function(e) conditionMessage(e)); writeLines(orig, f_mt)
     !is.null(err) && grepl("la sélection présente porte la campagne C1", err) && grepl("Aucun re-tirage possible", err) })
ok("Q53 : etape_registre_campagne refuse de s'exécuter sous PALIER_ACTIF (une mesure n'écrit jamais au registre)",
   { assign("PALIER_ACTIF", TRUE, envir = globalenv()); err <- tryCatch({ invisible(sortie(etape_registre_campagne("C2"))); NULL }, error = function(e) conditionMessage(e)); rm("PALIER_ACTIF", envir = globalenv())
     !is.null(err) && grepl("PALIER active", err) && grepl("jamais au registre", err) })
ok("chunk `rapport` de 02_campagne.Rmd exécuté AVANT la finalisation (dossier d'exports vide) -> message actionnable, aucune erreur R",
   { l <- readLines(file.path(racine, "02_campagne.Rmd"), warn = FALSE); i <- grep("^```\\{r rapport\\}", l); j <- i + which(grepl("^```\\s*$", l[(i + 1):length(l)]))[1]
     ex_sauve <- DIR_EXPORT_FINAL; d_vide <- file.path(tempdir(), "export_vide"); dir.create(d_vide, showWarnings = FALSE); assign("DIR_EXPORT_FINAL", d_vide %+% "/", envir = globalenv())
     out <- tryCatch(sortie(eval(parse(text = l[(i + 1):(j - 1)]), envir = globalenv())), error = function(e) "ERREUR : " %+% conditionMessage(e)); assign("DIR_EXPORT_FINAL", ex_sauve, envir = globalenv())
     !any(grepl("^ERREUR", out)) && any(grepl("rapport_C2.txt absent — produit par etape_finalisation\\(\\)", out)) })
ok("garde-fou du corpus : dossier de la campagne courante portant le _meta.yaml d'une AUTRE campagne -> stop, rien écrasé",
   { meta_orig <- readLines(FICHIER_LIVRABLE_META()); yaml::write_yaml(list(campagne = "C1", date = "2000-01-01"), FICHIER_LIVRABLE_META()); n_avant <- length(list.files(DIR_EXPORT_FINAL, recursive = TRUE)); mt_liv <- file.info(FICHIER_LIVRABLE())$mtime
     err <- tryCatch({ invisible(sortie(etape_finalisation())); NULL }, error = function(e) conditionMessage(e))
     writeLines(meta_orig, FICHIER_LIVRABLE_META())
     !is.null(err) && grepl("AUTRE campagne \\(C1, du 2000-01-01\\)", err) && length(list.files(DIR_EXPORT_FINAL, recursive = TRUE)) == n_avant && file.info(FICHIER_LIVRABLE())$mtime == mt_liv })
ok("nom stable, date dans le méta : finalisation relancée dans une session neuve -> mêmes noms (aucun fichier daté), livrable C2 réécrit à l'identique, méta et rapport datés du jour",
   { invisible(sortie(lancer("tirage.R"))); log_f <- sortie(etape_finalisation()); ml <- yaml::read_yaml(FICHIER_LIVRABLE_META())
     any(grepl("même campagne", log_f)) && !any(grepl("[0-9]{8}", list.files(DIR_EXPORT_FINAL))) && ml$date == as.character(Sys.Date()) && grepl(as.character(Sys.Date()), readLines(FICHIER_RAPPORT())[1]) &&
       setequal(lire_corpus_final("C2", branche = "long")$id_scenario, finaux2$id_scenario) })
ok("courts de la campagne absents -> message (étape de campagne après la sélection ; tirable partagé, refs)", { m <- message_courts_absent(DIR_HABILLE_COURTS()); grepl("etape_tirage_courts", m) && grepl("magasin partagé", m) && grepl("etape_selection_longs", m) })
ok("garde des magasins (§26) : méta des références ANTÉRIEUR au chantier type_unite (sans COLS_ADMIN_COURTS) -> etape_tirage_courts stoppe en nommant COLS_ADMIN_COURTS et FORCER_REFS ; méta restauré",
   { f_m <- FICHIER_REFERENCES_META(); orig <- readLines(f_m); m <- yaml::read_yaml(f_m); m$COLS_ADMIN_COURTS <- NULL; yaml::write_yaml(m, f_m)
     err <- tryCatch({ invisible(sortie(etape_tirage_courts())); NULL }, error = function(e) conditionMessage(e)); writeLines(orig, f_m)
     !is.null(err) && grepl("COLS_ADMIN_COURTS : magasin =  ; courant = mode_entree,mode_sortie,mdp,type_unite", err) && grepl("FORCER_REFS <- TRUE", err) })
ok("garde des magasins : clé des références en écart (SEUIL_REF_DAS) -> stop nommant la clé, le drapeau FORCER_REFS et la soupape CHEMINS_SURCHARGES",
   { surcharger(SURCHARGE_PROD, "CAMPAGNE <- 'C2'", "REGISTRE_ACTIF <- TRUE", "SEUIL_REF_DAS <- 21"); invisible(sortie(lancer("tirage.R")))
     err <- tryCatch({ invisible(sortie(etape_tirage_courts())); NULL }, error = function(e) conditionMessage(e))
     !is.null(err) && grepl("magasin partagé references", err) && grepl("SEUIL_REF_DAS : magasin = 20 ; courant = 21", err) && grepl("FORCER_REFS <- TRUE", err) && grepl("CHEMINS_SURCHARGES\\$references", err) })
ok("soupape : chemin du magasin surchargé pour ce profil -> divergence autorisée (la garde ne s'applique plus ; magasin vide -> refs manquantes)",
   { surcharger(SURCHARGE_PROD, "CAMPAGNE <- 'C2'", "REGISTRE_ACTIF <- TRUE", "SEUIL_REF_DAS <- 21", "CHEMINS_SURCHARGES$references <- '" %+% file.path(tempdir(), "refs_prod_seules") %+% "'"); invisible(sortie(lancer("tirage.R")))
     err <- tryCatch({ invisible(sortie(etape_tirage_courts())); NULL }, error = function(e) conditionMessage(e)); ok_dir <- DIR_REFERENCES == file.path(tempdir(), "refs_prod_seules") %+% "/"
     surcharger(SURCHARGE_PROD, "CAMPAGNE <- 'C2'", "REGISTRE_ACTIF <- TRUE"); invisible(sortie(lancer("tirage.R")))
     !is.null(err) && grepl("manquant", err) && !grepl("magasin partagé references", err) && ok_dir })
# ---- §30 — INSTRUCTION EXIGÉE (arbitrage du 2026-12-25) : « aucun scénario des fixtures Z dans la branche longs de C2 » est INSTRUIT, pas consigné.
# La C2 de la suite est REJOUÉE SUR REGISTRE VIERGE (même campagne, mêmes seeds ; registre, dossier de campagne et exports de C2 mis de côté,
# puis restaurés à l'identique). Attendu : les scénarios Z des fixtures APPARAISSENT — un par groupe de quota de la strate — et chacun de leurs
# jeux de DAS (id_profil, hash_das) est DÉJÀ au registre de C1 : la cause « jeux de DAS épuisés par C1 » est prouvée (les profils des fixtures
# n'admettent qu'un jeu de DAS ; sous registre ils sont tous recyclés, leurs variantes nouvelles retombent sur les hash exclus et sont éliminées).
ok("INSTRUCTION §30 — C2 rejouée sur REGISTRE VIERGE : les scénarios Z des fixtures apparaissent dans la branche longs (un par groupe de quota : 6 DP + 4 codes Z posés — §35 —, mêmes (mdp, diag2, requalif) qu'en C1) ; chacun de leurs (id_profil, hash_das) est déjà au registre de C1 (jeux de DAS épuisés par C1 : cause prouvée) ; sous registre : profils des fixtures tous recyclés, hash exclus renseignés, zéro scénario gardé ; registre, sélection et livrable C2 restaurés à l'identique",
   { tupl <- function(d) sort(paste(d$mdp, d$diag2, d$requalif, sep = "|"), method = "radix"); nu <- function(x) sub("/+$", "", x)
     sous_reg <- all(sel_c2$origine_profil[sel_c2$ghm2 == FZ] == "recycle") && all(nzchar(sel_c2$hash_exclus[sel_c2$ghm2 == FZ])) && sum(sel_c2$ghm2 == FZ) == 10 && sum(finaux2$ghm2 == FZ) == 0
     d_reg <- nu(DIR_REGISTRE()); d_c2 <- nu(DIR_CAMPAGNE()); f_c2 <- list.files(DIR_EXPORT_FINAL, pattern = "C2", full.names = TRUE)
     cote <- file.path(tempdir(), "c2_registre_vierge_cote"); unlink(cote, recursive = TRUE); dir.create(cote)
     stopifnot(file.rename(d_reg, file.path(cote, "registre")), file.rename(d_c2, file.path(cote, "C2")), all(file.rename(f_c2, file.path(cote, basename(f_c2)))))
     invisible(sortie(lancer("tirage.R"))); invisible(sortie(etape_selection_longs())); invisible(sortie(etape_tirage_courts())); invisible(sortie(etape_tirage_das_longs())); invisible(sortie(etape_habillage_longs())); invisible(sortie(etape_finalisation()))
     selv <- purrr::list_rbind(purrr::compact(lapply(names(POPULATIONS), function(pp) lire_catalogue(DIR_SELECTION(pp))))); f2v <- lire_corpus_final("C2", branche = "long"); regv <- lire_registre(DIR_REGISTRE())
     zv <- f2v[f2v$ghm2 == FZ, ]; z1 <- liv1[liv1$branche == "long" & liv1$ghm2 == FZ, ]; r1l <- reg1$lignes[reg1$lignes$campagne == "C1" & reg1$lignes$branche == "long", ]
     cat("   C2 sur registre vierge :", nrow(f2v), "longs, dont", nrow(zv), "des fixtures Z (", paste(tupl(zv), collapse = " ; "), ") ; sous registre :", nrow(finaux2), "longs, dont", sum(finaux2$ghm2 == FZ), "\n")
     vierge <- regv$nb_campagnes == 1 && all(selv$origine_profil == "vierge") && nrow(zv) == 10 && identical(tupl(zv), tupl(z1)) &&
       identical(tupl(zv), sort(c("DP|K359|Z038", "DP|O244|Z350", "Z940|N185|NA", "Z421|Z853|NA", "Z038|NA|NA", "Z431|NA|NA", "Z940|NA|Z090", "Z04801|G473|NA", "Z04801|R0683|NA", "Z04802|NA|NA"), method = "radix")) &&
       all(paste(zv$id_profil, zv$hash_das) %in% paste(r1l$id_profil, r1l$hash_das)) && setequal(paste(zv$id_profil, zv$hash_das), paste(z1$id_profil, z1$hash_das))
     unlink(d_reg, recursive = TRUE); unlink(d_c2, recursive = TRUE); unlink(list.files(DIR_EXPORT_FINAL, pattern = "C2", full.names = TRUE), recursive = TRUE)
     stopifnot(file.rename(file.path(cote, "registre"), d_reg), file.rename(file.path(cote, "C2"), d_c2), all(file.rename(file.path(cote, basename(f_c2)), f_c2)))
     invisible(sortie(lancer("tirage.R")))
     sous_reg && vierge && lire_registre(DIR_REGISTRE())$nb_scenarios == reg2$nb_scenarios && identical(digest_branche(lire_corpus_final("C2", branche = "long")), dig_longs_c2) && setequal(lire_corpus_final("C2")$id_scenario, liv2$id_scenario) })
# ---- §31 — REDRESSEMENT d'une campagne d'ANCIENNE génération (etape_redresser_campagne), de bout en bout, sans base ----
# Fixture « ancienne règle » : le livrable C1 de la suite (tiré sous la NOUVELLE règle, base complète avec FIXTURES_Z : un cas de chaque verdict
# gardé dans chaque branche) est RAMENÉ à l'ancienne règle — l'inverse exact de la règle d'avant le §29 : Z autonome -> mdp 'DP', diag2 = le Z ;
# requalifié -> mdp = le Z d'origine, Z35 retiré des DAS ; surveillance S2 -> mdp = Z090, diag2 = Z940 ; identités d'ÉPOQUE recalculées par les
# recettes inchangées (diag2 = le Z), hash sans le Z ; colonnes requalif / das_obligatoire retirées. S'y ajoutent, dans chaque branche, une ligne
# par motif d'écart et une ligne non reconstituable. Dossier d'exports et registre ISOLÉS (ceux de la suite ne sont pas touchés).
# PROPRIÉTÉ ATTENDUE (aller-retour) : le redressement redonne, ligne à ligne, le contenu que la nouvelle règle produit NATIVEMENT, et le complément
# de registre porte EXACTEMENT les identités (id_profil, hash_das) que la nouvelle règle donne à ces scénarios — celles sous lesquelles une
# campagne future les tirerait : c'est ce qui empêche C2 de reproduire les scénarios Z de C1.
cat("\n# redressement d'une campagne d'ancienne génération (CR) : livrable réparé, archive, traçage, extraits, complément de registre\n")
exp_sauve <- DIR_EXPORT_FINAL; regm_sauve <- DIR_REGISTRE_M
d_redr <- file.path(tempdir(), "redressement"); unlink(d_redr, recursive = TRUE); dir.create(file.path(d_redr, "exports"), recursive = TRUE); dir.create(file.path(d_redr, "registre"))
assign("DIR_EXPORT_FINAL", file.path(d_redr, "exports") %+% "/", envir = globalenv()); assign("DIR_REGISTRE_M", file.path(d_redr, "registre") %+% "/", envir = globalenv())
anc <- as.data.frame(liv1); n1 <- nrow(anc); crt <- anc$branche == "court"
za <- is.na(liv1$diag2) & is.na(liv1$requalif); s2 <- is.na(liv1$diag2) & !is.na(liv1$requalif); rq <- !is.na(liv1$diag2) & !is.na(liv1$requalif)
anc$diag2[za] <- liv1$mdp[za]; anc$mdp[za] <- "DP"; anc$diag2[s2] <- liv1$mdp[s2]; anc$mdp[s2] <- liv1$requalif[s2]; anc$mdp[rq] <- liv1$requalif[rq]
zd <- za & !is.na(liv1$das_obligatoire); anc$mdp[zd] <- liv1$mdp[zd]; anc$diag2[zd] <- liv1$das_obligatoire[zd]   # §35 : bilan préopératoire Z04802 + affection — sous l'ancienne règle, mdp = le Z, diag2 = l'affection (le DR)
ob <- which(!is.na(liv1$das_obligatoire)); anc$diagnostic_associes[ob] <- vapply(seq_along(ob), function(j) paste(setdiff(split_das(liv1$diagnostic_associes[ob[j]])[[1]], split_das(liv1$das_obligatoire[ob[j]])[[1]]), collapse = " "), character(1))
anc$nb_das[ob] <- lengths(split_das(anc$diagnostic_associes[ob])); anc$lettre[crt] <- lettre_de(anc$diag2[crt]); anc$requalif <- NULL; anc$das_obligatoire <- NULL
ECARTS_REDR <- list(c("DP", "Z511"), c("Z511", "R53"), c("Z511", "Z512"), c("DP", "Z712"), c("DP", "Z450"), c("DP", "Z370"), c("Z511", "W19"), c("DP", "Z350"), c(NA, "Z431"), c("DP", "Z123"))   # + Z123 (§32) : dépistage, en quarantaine depuis la v2 du référentiel
plus <- do.call(rbind, lapply(c("long", "court"), function(b){ t0_ <- anc[which(anc$branche == b & anc$mdp == "DP" & anc$ghm2 != FZ)[1], , drop = FALSE]
  do.call(rbind, lapply(seq_along(ECARTS_REDR), function(i){ x <- t0_; x$mdp <- ECARTS_REDR[[i]][1]; x$diag2 <- ECARTS_REDR[[i]][2]; x$variante <- 900 + i; if(b == "court") x$lettre <- lettre_de(x$diag2); x })) }))
anc <- rbind(anc, plus); crt <- anc$branche == "court"; chgd <- c(za | s2, rep(TRUE, nrow(plus)))
anc$id_profil[chgd & crt] <- id_profil_courts_de(anc[chgd & crt, ]); anc$id_profil[chgd & !crt] <- id_profil_de(dplyr::mutate(anc[chgd & !crt, ], diagnostic_associes = graine))
anc$hash_das[c(za | s2, rep(FALSE, nrow(plus)))] <- hash_das_de(anc$diagnostic_associes[c(za | s2, rep(FALSE, nrow(plus)))]); anc$id_scenario <- id_scenario_de(anc$id_profil, anc$variante); anc$campagne <- "CR"
anc <- tibble::as_tibble(anc)
invisible(ecrire_livrable(anc[anc$branche == "court", ], list(anc[anc$branche == "long", ]), NULL, "CR"))
yaml::write_yaml(list(livrable = "scenarios_CR.parquet", forme = "monofichier", campagne = "CR", date = "2026-09-16", origine = "adoption", sources = list(longs = "fixture", courts = "fixture"), total = nrow(anc), habillage_longs = list(seed = 1L)), FICHIER_LIVRABLE_META("CR"))
invisible(ecrire_registre_campagne(dplyr::transmute(anc, id_profil, variante = as.integer(variante), id_scenario, hash_das, campagne = "CR", population, diag2, DPEC, date = "2026-09-16", branche), "CR", DIR_REGISTRE()))
src_cr <- lire_corpus_final("CR"); md5_src <- unname(tools::md5sum(FICHIER_LIVRABLE("CR"))); reg_cr_avant <- as.data.frame(arrow::read_parquet(file.path(DIR_REGISTRE(), "registre_CR.parquet")))
ok("redressement, fixture : le livrable CR est bien de l'ANCIENNE génération (aucun diag2 vide, pas de colonne requalif, Z autonomes portés par diag2) et porte un cas de chaque verdict dans CHAQUE branche ; identités d'époque DIFFÉRENTES de celles de la nouvelle règle pour les profils Z",
   generation_livrable_z(src_cr, yaml::read_yaml(FICHIER_LIVRABLE_META("CR")))$ancienne && !anyNA(src_cr$diag2) && !any(COLS_REGLE_Z %in% names(src_cr)) && nrow(src_cr) == n1 + 20 &&
     all(vapply(c("long", "court"), function(b) sum(za & liv1$branche == b) >= 2 && sum(s2 & liv1$branche == b) >= 1 && sum(rq & liv1$branche == b) >= 2 && any(liv1$das_obligatoire[liv1$branche == b] %in% "Z350") && any(liv1$mdp[liv1$branche == b] == "Z421"), logical(1))) &&
     !any(anc$id_profil[seq_len(n1)][za | s2] %in% liv1$id_profil) && identical(anc$id_profil[seq_len(n1)][!(za | s2)], liv1$id_profil[!(za | s2)]))
log_rd <- sortie(etape_redresser_campagne("CR"))
rep_cr <- lire_corpus_final("CR"); arc_cr <- lire_corpus_final("CR_avant_redressement_z"); m_cr <- yaml::read_yaml(FICHIER_LIVRABLE_META("CR")); rap_cr <- readLines(FICHIER_RAPPORT_REDRESSEMENT("CR"))
tr_cr <- as.data.frame(arrow::read_parquet(FICHIER_TRACAGE_REDRESSEMENT("CR"))); comp_cr <- as.data.frame(arrow::read_parquet(FICHIER_LIVRABLE("CR_comp")))
ret_cr <- as.data.frame(arrow::read_parquet(FICHIER_RETRAITS_REDRESSEMENT("CR"))); f_regc <- file.path(DIR_REGISTRE(), "registre_CR_redressement_z.parquet"); regc <- as.data.frame(arrow::read_parquet(f_regc))
n_att <- function(b) c(conforme = sum(!(za | s2 | rq) & liv1$branche == b), retype = 0L, redresse_z_autonome = sum((za | s2) & liv1$branche == b), requalifie = sum(rq & liv1$branche == b), retire = 10L)   # retype : la base fictive n'a pas de CMD 28
ok("redressement — ARCHIVE écrite AVANT toute modification : scenarios_CR_avant_redressement_z.parquet + son méta == l'existant bit à bit (même empreinte de fichier, méta d'adoption conservé) ; un seul fichier fait foi (scenarios_CR.parquet, méta origine = redressement, archive référencée « comparaison et audit uniquement — ne jamais livrer ni ré-inscrire », rappel de la reproductibilité par le méta d'adoption)",
   unname(tools::md5sum(FICHIER_LIVRABLE("CR_avant_redressement_z"))) == md5_src && identical(as.data.frame(arc_cr), as.data.frame(src_cr)) && yaml::read_yaml(FICHIER_LIVRABLE_META("CR_avant_redressement_z"))$origine == "adoption" &&
     m_cr$origine == "redressement" && m_cr$origine_avant_redressement == "adoption" && m_cr$redressement_z$archive$livrable == "scenarios_CR_avant_redressement_z.parquet" && grepl("comparaison et audit UNIQUEMENT — ne jamais livrer ni ré-inscrire", m_cr$redressement_z$archive$note) &&
     grepl("reproductible à l'identique \\(seed et sources au méta d'adoption", m_cr$redressement_z$archive$note) && m_cr$redressement_z$doctrine_z == signature_doctrine_z(doctrine_z_courante()) && all(REFERENTIELS_DOCTRINE_Z %in% names(m_cr$redressement_z$referentiels$empreintes)) &&
     any(grepl("ARCHIVE écrite AVANT toute modification", log_rd)) && isTRUE(m_cr$contrat_diag2$nullable) && identical(names(m_cr$notes_colonnes), COLS_REGLE_Z))
ok("redressement — COMPTES EXACTS par nature et par branche (méta, rapport, table de traçage) : conformes, redressées Z autonome, requalifiées = ceux du livrable natif ; retirées = 10 par branche (une par motif, dont le dépistage Z123 de la v2 du référentiel, + une non reconstituable) ; retypées = 0 (pas de CMD 28 dans la base fictive) ; union SANS RECOUVREMENT : conformes + retypées + redressées + requalifiées + retirées = tout CR ; livrable réparé = tout sauf les retirées",
   { cm <- m_cr$redressement_z$comptes
     all(vapply(c("long", "court"), function(b) identical(unlist(cm[[b]][STATUTS_REDRESSEMENT]), n_att(b)) && identical(as.integer(table(factor(tr_cr$statut[tr_cr$branche == b], STATUTS_REDRESSEMENT))), unname(as.integer(n_att(b)))), logical(1))) &&
       nrow(tr_cr) == nrow(src_cr) && sum(unlist(cm$total[STATUTS_REDRESSEMENT])) == nrow(src_cr) && cm$total$lignes == nrow(src_cr) && all(tr_cr$statut %in% STATUTS_REDRESSEMENT) && nrow(rep_cr) == n1 && m_cr$total == n1 && m_cr$n_long == sum(liv1$branche == "long") &&
       any(grepl("union sans recouvrement : .* : VERT$", rap_cr)) && any(grepl("^long +lignes = " %+% (sum(liv1$branche == "long") + 10) %+% " ; conformes \\(inchangées\\) = " %+% n_att("long")[["conforme"]], rap_cr)) &&
       identical(tr_cr$id_scenario, src_cr$id_scenario) && identical(tr_cr$statut_crh, unname(STATUT_CRH_REDRESSEMENT[tr_cr$statut])) })
ok("redressement — ALLER-RETOUR : le livrable réparé redonne, ligne à ligne, le contenu que la nouvelle règle produit NATIVEMENT (livrable C1 de la suite) : mdp, diag2 (vide pour les Z autonomes), requalif, das_obligatoire, liste de DAS (Z350 rajouté), nb_das, lettre, DPEC / TPEC (typologie recalculée, âge texte des courts compris), et toutes les autres colonnes de contenu ; identifiants et hash_das ENREGISTRÉS inchangés partout (ceux d'époque)",
   { k <- match(rep_cr$id_scenario, anc$id_scenario); nat <- as.data.frame(liv1)[k, ]; cols <- setdiff(names(liv1), c("id_profil", "id_scenario", "hash_das", "campagne"))
     !anyNA(k) && all(k <= n1) && !anyDuplicated(k) && setequal(names(rep_cr), names(liv1)) && all(vapply(cols, function(cc) identical(as.character(rep_cr[[cc]]), as.character(nat[[cc]])), logical(1))) &&
       identical(rep_cr$id_profil, anc$id_profil[k]) && identical(rep_cr$hash_das, anc$hash_das[k]) && all(rep_cr$campagne == "CR") && sum(is.na(rep_cr$diag2)) == sum(za | s2) && all(rep_cr$lettre[is.na(rep_cr$diag2) & rep_cr$branche == "court"] == LETTRE_SANS_DIAG) })
ok("redressement — livrable réparé conforme aux ASSERTIONS EXISTANTES : zéro code hors kit sur les DAS, zéro NA d'habillage (deux branches), tout das_obligatoire dans les DAS, mdp jamais vide, aucun mdp 'DP' sur un diag2 vide, durées dans le périmètre de la branche ; rapport : zéro DAS hors kit VERT, TOTAL anomalies = 0",
   { ikr <- charger_kit("test"); cl <- controle_kit(rep_cr[rep_cr$branche == "long", ], ikr); cc <- controle_kit(rep_cr[rep_cr$branche == "court", ], ikr)
     cl$das_hors_kit == 0 && cc$das_hors_kit == 0 && cl$das_obligatoire_manquants == 0 && cc$das_obligatoire_manquants == 0 && cl$tokens_non_code == 0 && cc$tokens_non_code == 0 && cl$mdp_hors_kit == 0 && cc$mdp_hors_kit == 0 &&
       controle_habillage(rep_cr[rep_cr$branche == "long", ], c(COLS_ADMIN, "duree"), DUREE_LONGS)$na_habillage == 0 && controle_habillage(rep_cr[rep_cr$branche == "court", ], COLS_ADMIN_COURTS, DUREE_COURTS)$na_habillage == 0 &&
       !anyNA(rep_cr$mdp) && !any(rep_cr$mdp == MDP_SANS_CODE & is.na(rep_cr$diag2)) && all(rep_cr$duree[rep_cr$branche == "long"] %in% DUREE_LONGS) && all(rep_cr$duree[rep_cr$branche == "court"] %in% DUREE_COURTS) &&
       any(grepl("^zéro DAS hors kit : VERT$", rap_cr)) && any(grepl("^TOTAL anomalies \\(DAS hors kit après redressement\\) = 0$", rap_cr)) && m_cr$redressement_z$controles$das_hors_kit == 0 && m_cr$redressement_z$controles$na_habillage$long$apres == 0 && m_cr$redressement_z$controles$na_habillage$court$apres == 0 })
ok("redressement — COMPLÉMENT DE REGISTRE sous les BONNES identités : chaque scénario redressé en Z autonome est ré-inscrit (fichier à part registre_CR_redressement_z.parquet, étiquette CR_redressement_z) sous EXACTEMENT l'(id_profil, hash_das) que la nouvelle règle lui donne nativement (ceux du livrable C1 de la suite : recettes inchangées à diag2 vide, hash incluant le Z) ; id_scenario uniques, variantes disjointes par profil ; inscriptions d'époque (registre_CR.parquet) INTACTES, retirés et requalifiés non ré-inscrits ; table de traçage : nouvelle identité portée ligne à ligne",
   { i <- which(za | s2); natif <- unique(paste(liv1$id_profil[i], liv1$hash_das[i])); t <- tr_cr[tr_cr$statut == "redresse_z_autonome", ]
     setequal(paste(regc$id_profil, regc$hash_das), natif) && nrow(regc) == length(natif) && all(regc$campagne == "CR_redressement_z") && all(is.na(regc$diag2)) && !anyDuplicated(regc$id_scenario) && !any(regc$id_scenario %in% reg_cr_avant$id_scenario) &&
       identical(as.data.frame(arrow::read_parquet(file.path(DIR_REGISTRE(), "registre_CR.parquet"))), reg_cr_avant) && setequal(regc$branche, c("long", "court")) && !any(regc$id_profil %in% reg_cr_avant$id_profil) &&
       identical(paste(t$id_profil_reinscrit, t$hash_das_reinscrit), paste(liv1$id_profil, liv1$hash_das)[match(t$id_scenario, anc$id_scenario)]) && all(t$id_scenario_reinscrit %in% regc$id_scenario) && all(is.na(tr_cr$id_scenario_reinscrit[tr_cr$statut != "redresse_z_autonome"])) &&
       !anyNA(t$id_scenario_reinscrit) && !anyNA(t$id_profil_reinscrit) && !anyNA(t$id_profil) && all(t$campagne_reinscription == "CR_redressement_z") && all(t$id_scenario %in% reg_cr_avant$id_scenario) && m_cr$redressement_z$registre$lignes_redressees_sans_correspondance == 0 &&   # Q155 : correspondance époque <-> ré-inscrite complète (id_profil ET id_scenario)
       { lr <- lire_registre(DIR_REGISTRE()); lr$nb_campagnes == 2 && !anyDuplicated(lr$lignes$id_scenario) && !anyDuplicated(lr$lignes[, c("id_profil", "hash_das")]) && all(natif %in% paste(lr$lignes$id_profil, lr$lignes$hash_das)) } &&
       m_cr$redressement_z$registre$scenarios_reinscrits == nrow(regc) && m_cr$redressement_z$registre$scenarios_du_livrable_absents_du_registre_d_epoque == 0 && any(grepl("scénarios ré-inscrits sous leur nouvelle identité = " %+% nrow(regc), rap_cr)) })
ok("redressement — les DEUX EXTRAITS pour l'aval sont exactement les extraits de la table de traçage : scenarios_CR_comp.parquet = UNIQUEMENT les lignes redressées + requalifiées, version corrigée, au format EXACT du livrable (mêmes colonnes, même ordre, mêmes lignes que dans le livrable réparé), méta « extrait du redressement, pas une campagne — aucune inscription propre au registre » ; retraits_CR.parquet = les id_scenario retirés avec motif, toujours en entier, avertissement courts DANS le fichier ; Q162 révisée : table de traçage et retraits en PARQUET avec leur méta (plus aucun CSV) ; rapport : volumes par code Z, quarantaine du redressement (Z370 sans verdict, comptée, jamais devinée)",
   { chg <- tr_cr$statut %in% c("redresse_z_autonome", "requalifie"); mc <- yaml::read_yaml(FICHIER_LIVRABLE_META("CR_comp")); lr <- rep_cr[rep_cr$id_scenario %in% tr_cr$id_scenario[chg], ]
     identical(names(comp_cr), names(rep_cr)) && identical(comp_cr$id_scenario, tr_cr$id_scenario[chg]) && nrow(comp_cr) == sum(za | s2 | rq) && meme_contenu(comp_cr, lr) && grepl("EXTRAIT du redressement, PAS une campagne — aucune inscription propre au registre", mc$note) && mc$lignes == nrow(comp_cr) &&
       setequal(paste(ret_cr$branche, ret_cr$id_scenario), paste(tr_cr$branche, tr_cr$id_scenario)[tr_cr$statut == "retire"]) && nrow(ret_cr) == 20 && all(!is.na(ret_cr$motif)) && identical(ret_cr$lignes_retirees, ret_cr$lignes_identifiant) &&
       grepl("\\.parquet$", FICHIER_TRACAGE_REDRESSEMENT("CR")) && grepl("\\.parquet$", FICHIER_RETRAITS_REDRESSEMENT("CR")) && length(list.files(DIR_EXPORT_FINAL, pattern = "\\.csv$")) == 0 &&
       { mt_ <- yaml::read_yaml(FICHIER_META_TABLE(FICHIER_TRACAGE_REDRESSEMENT("CR"))); mr_ <- yaml::read_yaml(FICHIER_META_TABLE(FICHIER_RETRAITS_REDRESSEMENT("CR")))
         mt_$lignes == nrow(tr_cr) && identical(unlist(mt_$colonnes), names(tr_cr)) && mt_$campagne == "CR" && grepl("correspondance COMPLÈTE", mt_$note) && mr_$lignes == nrow(ret_cr) && mr_$lignes_retirees == 20 && grepl("EN ENTIER", mr_$note) } && all(grepl("2 tenues partagent un id_scenario", ret_cr$note[ret_cr$branche == "court"])) &&
       setequal(unique(ret_cr$motif), c(unname(MOTIFS_ECART_Z[names(MOTIFS_ECART_Z) != "z_impose_das_dr_z"]), MOTIF_NON_RECONSTITUABLE)) && !any(ret_cr$id_scenario %in% rep_cr$id_scenario) && !any(comp_cr$id_scenario %in% ret_cr$id_scenario) &&
       length(m_cr$redressement_z$quarantaine_du_redressement$codes_z_sans_verdict) == 2 && m_cr$redressement_z$quarantaine_du_redressement$couples_non_reconstituables == 2 && any(grepl("Z370", rap_cr)) && any(grepl("== D. Par code Z, verdict et branche ==", rap_cr)) &&
       any(grepl("Z431 +redresse_z_autonome", rap_cr)) && !any(grepl("ROUGE|ANOMALIE", rap_cr)) })
ok("redressement — IDEMPOTENCE et §32 partie 4 : rejoué, TOUTES les sorties sont remplacées et identiques (livrable réparé, extrait, retraits, table de traçage, liste de revue, complément de registre RÉGÉNÉRÉ EN BLOC : mêmes empreintes de fichiers, fichier réécrit) ; l'archive n'est PAS ré-écrasée (même fichier, même date) ; le rejeu part de l'archive ; une sortie PÉRIMÉE d'avant le lot (CSV) est supprimée ; tableau de bord : archive et extrait ne sont pas des campagnes, le complément est affiché « complément de ré-inscription, pas une campagne » (Q153)",
   { fs <- c(FICHIER_LIVRABLE("CR"), FICHIER_LIVRABLE("CR_comp"), FICHIER_RETRAITS_REDRESSEMENT("CR"), FICHIER_TRACAGE_REDRESSEMENT("CR"), FICHIER_LIVRABLE("CR_avant_redressement_z"), FICHIER_LIVRABLE_META("CR_avant_redressement_z"), FICHIER_REVUE_VERDICTS_Z(), f_regc)
     a <- tools::md5sum(fs); mt <- file.info(c(FICHIER_LIVRABLE("CR_avant_redressement_z"), f_regc))$mtime; Sys.sleep(1.1)
     perime <- file.path(DIR_EXPORT_FINAL, c("tracage_redressement_z_CR.csv", "retraits_CR.csv")); for(f in perime) writeLines("sortie d'avant le lot", f)
     o <- sortie(etape_redresser_campagne("CR")); e <- sortie(et <- etat_pipeline()); liv_e <- et$preuve[et$etape == "etape_finalisation"]; reg_e <- et$preuve[et$etape == "registre_tirages"]; mt2 <- file.info(c(FICHIER_LIVRABLE("CR_avant_redressement_z"), f_regc))$mtime
     identical(unname(a[c(2:8)]), unname(tools::md5sum(fs)[c(2:8)])) && meme_contenu(lire_corpus_final("CR"), rep_cr) && identical(mt2[1], mt[1]) && mt2[2] > mt[2] && any(grepl("REJEU depuis l'archive", o)) && any(grepl("TOUTES les sorties du redressement précédent sont remplacées", o)) &&
       any(grepl("régénéré en bloc.*complément précédent = " %+% nrow(regc) %+% " ligne\\(s\\), dont reconduites = " %+% nrow(regc), o)) && identical(as.data.frame(arrow::read_parquet(f_regc)), regc) && !any(file.exists(perime)) && any(grepl("sorties périmées d'un redressement précédent supprimées", o)) &&
       grepl("CR", liv_e) && !grepl("avant_redressement_z|CR_comp", liv_e) && grepl("^1 campagne\\(s\\) : CR ;", reg_e) && grepl("dont complément de ré-inscription, pas une campagne : CR_redressement_z \\(" %+% nrow(regc) %+% " scénarios\\)", reg_e) })
ok("redressement — §32 partie 4, GARDE-FOU DU COMPLÉMENT : une campagne inscrite au registre APRÈS le complément précédent a été tirée contre lui -> stop explicite qui pose la question (re-tirage ou maintien ?), RIEN n'est réécrit (complément, livrable, table de traçage intacts) ; Q166 actée (§33) : une campagne inscrite LE MÊME JOUR arrête TOUJOURS, quelle que soit la date d'écriture de son fichier ; la même campagne inscrite un jour AVANT le complément ne bloque pas ; partie 5 : revue_verdicts_z.parquet (+ méta) liste chaque code Z du référentiel et son volume dans l'ARCHIVE, triée par volume décroissant, rejouable seule (etape_revue_verdicts_z)",
   { fs <- c(f_regc, FICHIER_LIVRABLE("CR"), FICHIER_TRACAGE_REDRESSEMENT("CR")); a <- tools::md5sum(fs); f_cy <- file.path(DIR_REGISTRE(), "registre_CY.parquet")
     ecr_cy <- function(date){ arrow::write_parquet(tibble::tibble(id_profil = "ffffffffffffffff", variante = 1L, id_scenario = "ffffffffffffffff-001", hash_das = "0000000000000000", campagne = "CY", population = "adulte", diag2 = "J449", DPEC = "x", date = date, branche = "long"), f_cy) }
     ecr_cy(as.character(Sys.Date() + 1)); e6 <- tryCatch({ invisible(sortie(etape_redresser_campagne("CR"))); NULL }, error = function(e) conditionMessage(e)); intact <- identical(unname(a), unname(tools::md5sum(fs)))
     ecr_cy(as.character(Sys.Date())); e7 <- tryCatch({ invisible(sortie(etape_redresser_campagne("CR"))); NULL }, error = function(e) conditionMessage(e)); intact7 <- identical(unname(a), unname(tools::md5sum(fs)))   # même jour, fichier écrit APRÈS le complément
     Sys.setFileTime(f_cy, Sys.time() - 86400); e7b <- tryCatch({ invisible(sortie(etape_redresser_campagne("CR"))); NULL }, error = function(e) conditionMessage(e)); intact7b <- identical(unname(a), unname(tools::md5sum(fs)))   # Q166 actée (§33) : même jour, fichier daté d'AVANT le complément -> arrêt quand même (le même jour, l'ordre ne se devine pas)
     ecr_cy("2026-01-01"); Sys.setFileTime(f_cy, Sys.time() - 86400); e8 <- tryCatch({ invisible(sortie(etape_redresser_campagne("CR"))); NULL }, error = function(e) conditionMessage(e)); unlink(f_cy)
     invisible(sortie(etape_redresser_campagne("CR")))
     rv <- as.data.frame(arrow::read_parquet(FICHIER_REVUE_VERDICTS_Z())); mrv <- yaml::read_yaml(FICHIER_META_TABLE(FICHIER_REVUE_VERDICTS_Z())); zr <- lire_z_sans_dr(PATH_Z_SANS_DR)
     n_z <- function(cd) sum(src_cr$diag2 %in% cd) + sum(src_cr$mdp %in% cd); rv2 <- { o <- sortie(x <- etape_revue_verdicts_z("CR")); x }
     !is.null(e6) && grepl("CY", e6) && grepl("LE MÊME JOUR que le complément de ré-inscription précédent, ou APRÈS lui", e6) && grepl("QUESTION à trancher", e6) && grepl("Rien n'est écrit", e6) && intact && !is.null(e7) && grepl("APRÈS", e7) && intact7 && !is.null(e7b) && grepl("arrêt systématique, Q166", e7b) && intact7b && is.null(e8) &&
       identical(as.data.frame(arrow::read_parquet(f_regc)), regc) && meme_contenu(lire_corpus_final("CR"), rep_cr) &&
       all(zr$code %in% rv$code) && identical(rv$code[!rv$au_referentiel], "Z370") && !is.unsorted(-rv$n_total) && rv$n_total[rv$code == "Z431"] == n_z("Z431") && rv$n_total[rv$code == "Z123"] == 2 && rv$n_total[rv$code == "Z370"] == 2 &&
       sum(rv$n_total) == sum(startsWith(src_cr$diag2, "Z")) + sum(startsWith(src_cr$mdp, "Z"), na.rm = TRUE) && mrv$source == "scenarios_CR_avant_redressement_z.parquet" && mrv$codes == nrow(rv) && grepl("effectifs < 11", mrv$note_diffusion) &&
       identical(as.data.frame(rv2), rv) && m_cr$redressement_z$fichiers$revue_verdicts == "revue_verdicts_z.parquet" && any(grepl("liste de travail des arbitrages \\(revue_verdicts_z.parquet\\)", rap_cr)) })
ok("redressement — GARDE-FOUS : livrable de la NOUVELLE génération -> stop explicite nommant le motif (diag2 vide), rien écrit (ni archive, ni registre) ; campagne déjà redressée dont l'archive manque -> stop ; campagne non inscrite au registre -> stop ; livrable absent -> stop ; l'adoption refuse d'écraser un livrable redressé",
   { invisible(ecrire_livrable(liv1[liv1$branche == "court", ], list(liv1[liv1$branche == "long", ]), NULL, "CN")); yaml::write_yaml(list(campagne = "CN", origine = "adoption"), FICHIER_LIVRABLE_META("CN"))
     e1 <- tryCatch({ invisible(sortie(etape_redresser_campagne("CN"))); NULL }, error = function(e) conditionMessage(e))
     f_a <- FICHIER_LIVRABLE("CR_avant_redressement_z"); file.rename(f_a, f_a %+% ".bak"); e2 <- tryCatch({ invisible(sortie(etape_redresser_campagne("CR"))); NULL }, error = function(e) conditionMessage(e)); file.rename(f_a %+% ".bak", f_a)
     invisible(ecrire_livrable(anc[anc$branche == "court", ], list(anc[anc$branche == "long", ]), NULL, "CS")); yaml::write_yaml(list(campagne = "CS", origine = "adoption"), FICHIER_LIVRABLE_META("CS"))
     e3 <- tryCatch({ invisible(sortie(etape_redresser_campagne("CS"))); NULL }, error = function(e) conditionMessage(e)); e4 <- tryCatch({ invisible(sortie(etape_redresser_campagne("CX"))); NULL }, error = function(e) conditionMessage(e))
     e5 <- tryCatch({ invisible(sortie(etape_adopter_campagne("CR", source_longs = FICHIER_LIVRABLE("CR"), fichier_courts = FICHIER_LIVRABLE("CR")))); NULL }, error = function(e) conditionMessage(e))
     !is.null(e1) && grepl("n'est PAS de la génération attendue", e1) && grepl("diag2 vide", e1) && grepl("rien n'est écrit", e1) && !livrable_present("CN_avant_redressement_z") && !file.exists(file.path(DIR_REGISTRE(), "registre_CN_redressement_z.parquet")) &&
       !is.null(e2) && grepl("déjà redressée", e2) && grepl("archive", e2) && !is.null(e3) && grepl("n'est pas inscrite au registre", e3) && !file.exists(FICHIER_TRACAGE_REDRESSEMENT("CS")) && !livrable_present("CS_avant_redressement_z") && !is.null(e4) && grepl("introuvable", e4) &&
       !is.null(e5) && grepl("n'est pas une adoption", e5) && meme_contenu(lire_corpus_final("CR"), rep_cr) })
assign("DIR_EXPORT_FINAL", exp_sauve, envir = globalenv()); assign("DIR_REGISTRE_M", regm_sauve, envir = globalenv()); unlink(d_redr, recursive = TRUE)
# =============================================================== RÉORGANISATION SUR PLACE ==
cat("\n# réorganisation sur place : ancien results/ ENCOMBRÉ copié dans _a_reorganiser/, plan, executer, pipeline sans re-extraction\n")
proj_reo <- creer_projet("projet_v8_reorg"); Sys.setenv(SCENARIOS_PMSI_PATH = proj_reo, SCENARIOS_PMSI_ETAPES_SEULEMENT = "1")
surcharger(SURCHARGE_PROD_ISOLE, "CAMPAGNE <- 'C3'", "REGISTRE_ACTIF <- TRUE")
src <- file.path(proj, "results")   # les magasins du projet principal servent de matière (ancienne disposition reconstituée)
old <- file.path(proj_reo, "results", "_a_reorganiser")
for(d in c("partiels", "exports/chunks/adulte", "exports_diagnostic", "exports/catalogue_longs_seuil", "exports/registre_tirages", "exports/selection_longs/adulte", "exports/habille/adulte")) dir.create(file.path(old, d), recursive = TRUE, showWarnings = FALSE)
cp <- function(a, b) invisible(file.copy(a, b, overwrite = TRUE))
for(f in list.files(file.path(src, "00_partiels"), pattern = "\\.parquet$")) cp(file.path(src, "00_partiels", f), file.path(old, "partiels", f))
yaml::write_yaml(yaml::read_yaml(file.path(src, "00_partiels", "_meta.yaml"))[c("K_GRAINE_LONGS", "NBDA_MAX", "DUREE_LONGS", "PIVOTS_LONGS", "VERSION_SCRIPT", "date")], file.path(old, "partiels", "partiels_meta.yaml"))
for(o in names(ANCIENS_NOMS_REFS)){ cp(ref_proj(ANCIENS_NOMS_REFS[[o]], src), file.path(old, "exports", o %+% ".parquet")); cp(ref_proj(ANCIENS_NOMS_REFS[[o]], src), file.path(old, "exports_diagnostic", o %+% ".parquet")) }
invisible(Sys.setFileTime(file.path(old, "exports_diagnostic", names(ANCIENS_NOMS_REFS) %+% ".parquet"), as.POSIXct("2026-01-01 00:00:00")))   # doublons inter-profils plus anciens
for(f in list.files(file.path(src, "20_catalogue", "catalogue_longs_seuil"), pattern = "^part_")) cp(file.path(src, "20_catalogue", "catalogue_longs_seuil", f), file.path(old, "exports", "catalogue_longs_seuil", f))
side_src <- yaml::read_yaml(file.path(src, "20_catalogue", "catalogue_longs_seuil", "_meta.yaml")); yaml::write_yaml(side_src[setdiff(names(side_src), c("magasin", CLES_MAGASINS$catalogue))], file.path(old, "exports", "catalogue_longs_seuil", "_sidecar.yaml"))
# §29 : un dossier ANTÉRIEUR au chantier ne porte ni la clé doctrine_z ni ref_z_autonomes (pas d'ancien nom) : le méta du catalogue d'origine est recopié SANS la clé
{ cm_src <- yaml::read_yaml(file.path(src, "20_catalogue", "catalogue_longs_seuil_meta.yaml")); yaml::write_yaml(cm_src[setdiff(names(cm_src), CLE_DOCTRINE_Z)], file.path(old, "exports", "catalogue_longs_seuil_meta.yaml")) }
cp(file.path(src, "20_catalogue", "catalogue_longs_seuil.parquet.ancien"), file.path(old, "exports", "catalogue_longs_seuil.parquet.ancien"))
# corpus courts HISTORIQUE et corpus longs daté = les sorties RÉELLES des anciens scripts d'entrée (projet_v8_ancien) ; chunks courts anciens (ignorés)
cp(f_courts_anc, file.path(old, "exports", "scenarios_courts_v8_20260918.parquet")); cp(f_courts_anc, file.path(old, "exports", "scenarios_courts_v8_20260101.parquet"))
invisible(Sys.setFileTime(file.path(old, "exports", "scenarios_courts_v8_20260101.parquet"), as.POSIXct("2026-01-01 00:00:00")))
arrow::write_parquet(tibble::tibble(x = 1), file.path(old, "exports", "chunks", "courts_chunk_0001.parquet")); writeLines("n: 1", file.path(old, "exports", "chunks", "courts_chunks_meta.yaml"))
cp(f_longs_anc, file.path(old, "exports", "scenarios_longs_tirage_v8_20260918.parquet"))   # forme fichier (quota_dp)
la_anc <- tibble::as_tibble(arrow::read_parquet(f_longs_anc)); la_anc$.pop <- population_de(as.character(la_anc$cage), POPULATIONS)
for(pp in names(POPULATIONS)){ dir.create(file.path(old, "exports", "scenarios_longs_tirage_v8_20260101", pp), recursive = TRUE, showWarnings = FALSE); d_pp <- la_anc[la_anc$.pop == pp, setdiff(names(la_anc), ".pop")]; if(nrow(d_pp)) arrow::write_parquet(d_pp, file.path(old, "exports", "scenarios_longs_tirage_v8_20260101", pp, "part_0001.parquet")) }   # forme dossier <population>/
writeLines(c("rapport ancien", "x"), file.path(old, "exports", "rapport_v8_20260101.txt"))
for(f in c("diagnostic_apports.csv", "recouvrement.csv")) cp(file.path(src, "90_diagnostics", f), file.path(old, "exports", f)); cp(file.path(src, "90_diagnostics", "diagnostic_memoire_production.csv"), file.path(old, "exports", "diagnostic_memoire.csv"))
for(f in list.files(file.path(src, "production", "50_registre", "registre_tirages"))) cp(file.path(src, "production", "50_registre", "registre_tirages", f), file.path(old, "exports", "registre_tirages", f))
arrow::write_parquet(tibble::tibble(x = 1), file.path(old, "exports", "chunks", "adulte", "longs_chunk_0001.parquet")); arrow::write_parquet(tibble::tibble(x = 1), file.path(old, "exports", "selection_longs", "adulte", "part_J.parquet")); arrow::write_parquet(tibble::tibble(x = 1), file.path(old, "exports", "habille", "adulte", "lot_0001.parquet"))
writeLines("x", file.path(old, "exports", "rapport_v8_20260918.txt")); writeLines("x", file.path(old, "exports", "meta_tirage.yaml")); writeLines("notes", file.path(old, "notes.txt")); arrow::write_parquet(tibble::tibble(x = 1), file.path(old, "exports", "bizarre.parquet"))
options(pmsi_mock_interdit = TRUE); invisible(sortie(lancer("tirage.R")))
avant <- list.files(file.path(proj_reo, "results"), recursive = TRUE)
plan_reo <- etape_reorganiser(mode = "plan", migrer_registre = TRUE)
ok("réorganisation (plan) : rien déplacé, tout classé (3 tables), 2 non reconnus listés, doublons datés et inter-profils ignorés, registre reconnu (migrer_registre)",
   identical(avant, list.files(file.path(proj_reo, "results"), recursive = TRUE)) && all(plan_reo$categorie %in% c("reconnu", "ignore", "inconnu")) && sum(plan_reo$categorie == "inconnu") == 2 &&
     all(c("notes.txt", "exports/bizarre.parquet") %in% plan_reo$source[plan_reo$categorie == "inconnu"]) && plan_reo$categorie[plan_reo$source == "exports/scenarios_courts_v8_20260101.parquet"] == "ignore" &&
     all(plan_reo$categorie[grepl("^exports_diagnostic/", plan_reo$source)] == "ignore") && any(grepl("^production/50_registre/", plan_reo$destination[plan_reo$categorie == "reconnu"])))
invisible(sortie(etape_reorganiser(mode = "executer", migrer_registre = TRUE)))
ok("réorganisation (executer) == plan : magasins peuplés (partiels, 9 refs ref_* + tirable courts dans 30_courts + _meta.yaml, catalogue parts + _meta.yaml, corpus courts historique + scenarios_courts_meta.yaml, diagnostics), registre migré, _a_reorganiser intact, inconnus jamais déplacés",
   all(file.exists(file.path(proj_reo, "results", plan_reo$destination[plan_reo$categorie == "reconnu"]))) && file.exists(FICHIER_REFERENCES_META()) && file.exists(FICHIER_COURTS_META()) && file.exists(FICHIER_CATALOGUE_META()) &&
     file.exists(FICHIER_COURTS_HISTORIQUE()) && file.exists(FICHIER_COURTS_HISTORIQUE_META()) && yaml::read_yaml(FICHIER_COURTS_HISTORIQUE_META())$date_origine == "20260918" && yaml::read_yaml(FICHIER_COURTS_META())$magasin == "courts" &&
     !any(grepl("^30_courts/chunks", plan_reo$destination[plan_reo$categorie == "reconnu"])) && plan_reo$categorie[plan_reo$source == "exports/chunks/courts_chunk_0001.parquet"] == "ignore" &&
     length(list.files(DIR_PARTIELS, pattern = "\\.parquet$")) == 6 && all(file.exists(vapply(setdiff(NOMS_REFS, "ref_z_autonomes"), FICHIER_REF, character(1)))) && !file.exists(FICHIER_REF("ref_z_autonomes")) && !file.exists(file.path(DIR_REFERENCES, "ref_pivots_courts.parquet")) && yaml::read_yaml(FICHIER_CATALOGUE_META())$magasin == "catalogue" &&
     lire_registre(DIR_REGISTRE())$nb_campagnes == 3 && dir.exists(old) && length(list.files(old, recursive = TRUE)) == nrow(plan_reo) && !file.exists(file.path(proj_reo, "results", "notes.txt")) && !file.exists(file.path(proj_reo, "results", "10_references", "bizarre.parquet")))
o2 <- sortie(etape_reorganiser(mode = "executer", migrer_registre = TRUE))
ok("réorganisation idempotente (relance : tout déjà présent, rien recopié)", any(grepl("0 fichiers copiés", o2)))
ok("réorganisation : garde-fou magasin différent déjà présent -> stop", { m <- yaml::read_yaml(file.path(old, "partiels", "partiels_meta.yaml")); m$K_GRAINE_LONGS <- 9L; yaml::write_yaml(m, file.path(old, "partiels", "partiels_meta.yaml"))
   err <- tryCatch({ invisible(sortie(etape_reorganiser(mode = "executer"))); NULL }, error = function(e) conditionMessage(e)); !is.null(err) && grepl("magasin différent déjà présent", err) })
ok("après réorganisation d'un dossier ANTÉRIEUR au chantier §29 : etat_pipeline FAIT pour partiels, catalogue (partitionné), tirable courts ; références PARTIEL (ref_z_autonomes manquante : elle n'existait pas) ; courts de la campagne C3 À FAIRE ; gardes en écart : les références (empreinte_codes_diabete, §28, et doctrine_z), et hors références la SEULE clé doctrine_z (FORCER_*, voulu : coût de bascule) ; mention [partagé]",
   { e <- etat_pipeline(); all(e$statut[e$etape %in% c("etape_partiels_longs", "etape_catalogue", "etape_repartitionner_catalogue", "tirable_courts")] == "FAIT") && e$statut[e$etape == "etape_refs"] == "PARTIEL" && grepl("manquantes : ref_z_autonomes", e$preuve[e$etape == "etape_refs"]) && e$statut[e$etape == "etape_tirage_courts"] == "À FAIRE" &&
     all(grepl("GARDE EN ÉCART : doctrine_z$", grep("GARDE EN ÉCART", e$preuve[e$etape != "etape_refs"], value = TRUE))) && any(grepl("GARDE EN ÉCART", e$preuve[e$etape != "etape_refs"])) && grepl("GARDE EN ÉCART : empreinte_codes_diabete, doctrine_z", e$preuve[e$etape == "etape_refs"]) && all(e$partage[e$etape %in% c("etape_refs", "etape_catalogue", "tirable_courts")] == "[partagé]") && e$partage[e$etape == "etape_tirage_courts"] == "[profil]" && grepl("corpus courts historique présent", e$preuve[e$etape == "tirable_courts"]) == FALSE })
# ---- §29 — COÛT DE BASCULE exercé : les quatre magasins d'un dossier antérieur au chantier sont REFUSÉS par leur garde (clé doctrine_z absente du méta),
# chacun nommant son drapeau FORCER_* ; ref_z_autonomes absente -> message actionnable. Puis la suite se déroule « sans re-extraction » : la matière de ces
# magasins est celle du projet principal, CONSTRUITE sous la doctrine courante — le test déclare donc la clé à leur méta et y dépose ref_z_autonomes (ce que
# FORCER_PARTIELS / FORCER_REFS / FORCER_CATALOGUE / FORCER_COURTS feraient en les régénérant).
metas_reo <- c(partiels = FICHIER_PARTIELS_META(), references = FICHIER_REFERENCES_META(), catalogue = FICHIER_CATALOGUE_META(), courts = FICHIER_COURTS_META())
ok("coût de bascule (§29) : dossier antérieur au chantier, réorganisé -> les QUATRE magasins partagés en écart sur doctrine_z (méta sans la clé ; courant = signature des quatre référentiels), message nommant FORCER_PARTIELS / FORCER_REFS / FORCER_CATALOGUE / FORCER_COURTS ; ref_z_autonomes absente -> arrêt actionnable (FORCER_REFS)",
   { v <- lapply(names(metas_reo), function(mg) verifier_magasin(mg, yaml::read_yaml(metas_reo[[mg]]), config_magasins()))
     all(file.exists(metas_reo)) && all(vapply(v, function(x) !x$ok && CLE_DOCTRINE_Z %in% x$differences && grepl("doctrine_z : magasin =  ; courant = z_sans_dr ", x$message), logical(1))) &&
       all(mapply(function(x, d) grepl(d %+% " <- TRUE", x$message), v, c("FORCER_PARTIELS", "FORCER_REFS", "FORCER_CATALOGUE", "FORCER_COURTS"))) &&
       { err <- tryCatch({ lire_ref_z_autonomes("test"); NULL }, error = function(e) conditionMessage(e)); !is.null(err) && grepl("ref_z_autonomes absente", err) && grepl("FORCER_REFS <- TRUE", err) } })
for(f in c(metas_reo, FICHIER_CATALOGUE_MONO_META())) if(file.exists(f)){ m_z <- yaml::read_yaml(f); m_z[[CLE_DOCTRINE_Z]] <- signature_doctrine_z(doctrine_z_courante()); yaml::write_yaml(m_z, f) }
cp(ref_proj("ref_z_autonomes", src), FICHIER_REF("ref_z_autonomes"))
# ---- Doctrine kit (§27) sur un magasin de références ANTÉRIEUR au kit (réorganisé) : kit absent -> arrêt actionnable ; kit importé ->
# références en écart (clés millesime_kit / version_livraison) -> FORCER_REFS ; l'adoption exige les deux (re-habillage sur la photographie courante)
ok("kit absent (magasin réorganisé) : etat_pipeline l'annonce ; adoption, sélection et références gardées s'arrêtent sur le message actionnable « importer d'abord : 03, chunk importer_codes_kit »",
   { e <- etat_pipeline(); errs <- lapply(list(function() etape_adopter_campagne("C0", source_longs = file.path(old, "exports", "scenarios_longs_tirage_v8_20260101")), function() etape_selection_longs(), function() garder_magasin("references", FICHIER_REFERENCES_META(), "test")),
                                         function(f) tryCatch({ invisible(sortie(f())); NULL }, error = function(e) conditionMessage(e)))
     !kit_present() && grepl("KIT ABSENT", e$preuve[e$etape == "etape_refs"]) && all(vapply(errs, function(m) !is.null(m) && grepl("ref_codes_kit absente", m) && grepl("03_outils_maintenance.Rmd, chunk importer_codes_kit", m), logical(1))) && !file.exists(FICHIER_LIVRABLE("C0")) })
o_imp <- sortie(mk <- importer_codes_kit(KIT_NEUTRE))
ok("importer_codes_kit : ref_codes_kit.parquet + ref_codes_kit_meta.yaml (provenance : millésime, livraison, date d'import, chemin source ; type importée, statut exportable) ; références antérieures au kit -> magasin EN ÉCART signalé à l'import, au tableau de bord et à l'adoption (FORCER_REFS)",
   { pk <- yaml::read_yaml(FICHIER_KIT_META()); kk <- arrow::read_parquet(FICHIER_KIT()); e <- etat_pipeline()
     err <- tryCatch({ invisible(sortie(etape_adopter_campagne("C0", source_longs = file.path(old, "exports", "scenarios_longs_tirage_v8_20260101")))); NULL }, error = function(e) conditionMessage(e))
     kit_present() && pk$millesime_kit == "2025" && pk$version_livraison == "fixture-neutre" && pk$type == "importee" && pk$statut == "exportable" && pk$date_import == as.character(Sys.Date()) && basename(pk$chemin_source) == "codes.csv" && pk$n_codes == nrow(kk) &&
       identical(names(kk), COLONNES_KIT) && is.logical(kk$codable_mco) && statut_ref("ref_codes_kit") == "exportable" && !"ref_codes_kit" %in% NOMS_REFS && any(grepl("magasin 10_references EN ÉCART", o_imp)) && any(grepl("FORCER_REFS <- TRUE", o_imp)) &&
       grepl("GARDE EN ÉCART : millesime_kit, version_livraison", e$preuve[e$etape == "etape_refs"]) && grepl("kit ATIH millésime 2025, livraison fixture-neutre", e$preuve[e$etape == "etape_refs"]) &&
       !is.null(err) && grepl("millesime_kit : magasin =  ; courant = 2025", err) && grepl("FORCER_REFS", err) && grepl("antérieures à la doctrine kit", err) && !file.exists(FICHIER_LIVRABLE("C0")) })
# La suite se déroule « sans re-extraction » : les références réorganisées sont celles du projet principal, CONSTRUITES sous ce même
# kit neutre et sous ces mêmes codes du diabète — le test déclare donc les clés du kit et l'empreinte des codes du diabète (§28) à leur
# méta (ce que FORCER_REFS ferait en les régénérant).
{ m_r <- yaml::read_yaml(FICHIER_REFERENCES_META()); m_r$millesime_kit <- "2025"; m_r$version_livraison <- "fixture-neutre"; m_r[[CLE_CODES_DIABETE]] <- empreinte_codes_diab(codes_diab); yaml::write_yaml(m_r, FICHIER_REFERENCES_META()) }
ok("références déclarées sous le kit courant : plus aucune garde en écart", { e <- etat_pipeline(); !any(grepl("GARDE EN ÉCART", e$preuve)) })
# ---- ADOPTION (chantier « courts en campagnes » §4) : longs + courts historiques (sorties réelles des anciens scripts), SANS re-tirage
cat("\n# adoption d'une campagne historique : longs datés + corpus courts historique, registre deux branches, livrable adopté\n")
ok("adoption : plusieurs corpus longs datés dans _a_reorganiser/exports -> stop « jamais de choix silencieux » (rien écrit)",
   { err <- tryCatch({ invisible(sortie(etape_adopter_campagne("C0"))); NULL }, error = function(e) conditionMessage(e)); !is.null(err) && grepl("jamais de choix silencieux", err) && grepl("scenarios_longs_tirage_v8_20260101", err) && !file.exists(FICHIER_LIVRABLE("C0")) })
src_dir <- file.path(old, "exports", "scenarios_longs_tirage_v8_20260101")
log_ad <- sortie(etape_adopter_campagne("C0", source_longs = src_dir))
liv0 <- lire_corpus_final("C0"); ml0 <- yaml::read_yaml(FICHIER_LIVRABLE_META("C0")); reg0 <- lire_registre(DIR_REGISTRE())
c0 <- reg0$lignes[reg0$lignes$campagne == "C0", ]; hist_c <- arrow::read_parquet(FICHIER_COURTS_HISTORIQUE())
# §27.1 (adoption réparée) : les longs sont RE-HABILLÉS — une ligne par scénario (le corpus des anciens scripts porte plusieurs tenues par scénario, dont des lignes à NA)
ok("adoption C0 (forme dossier <population>/) : livrable scenarios_C0 (longs RE-HABILLÉS : une ligne par scénario du registre + courts historiques, branche en tête, méta origine = adoption, sources et dates), registre_C0 deux branches, vérification livrable == registre, annexe rapport renommée",
   file.exists(FICHIER_LIVRABLE("C0")) && ml0$origine == "adoption" && ml0$sources$longs == src_dir && ml0$sources$courts == FICHIER_COURTS_HISTORIQUE() && ml0$sources$courts_date_origine == "20260918" && !is.null(ml0$sources$longs_date) &&
     setequal(unique(liv0$branche), c("long", "court")) && sum(liv0$branche == "court") == nrow(hist_c) && sum(liv0$branche == "long") == sum(c0$branche == "long") && sum(liv0$branche == "long") < nrow(la_anc) && setequal(unique(liv0$population[liv0$branche == "long"]), unique(la_anc$.pop)) &&
     reg0$nb_campagnes == 4 && nrow(c0) == dplyr::n_distinct(liv0$id_scenario) && sum(c0$branche == "court") == dplyr::n_distinct(id_scenario_de(id_profil_courts_de(hist_c), hist_c$variante)) && all(grepl("^k", c0$id_profil[c0$branche == "court"])) &&
     isTRUE(ml0$verification_registre$ok) && any(grepl("vérifications livrable / registre : long : .* \\(égaux\\) ; court : .* \\(égaux\\)", log_ad)) && ml0$volumes$court$scenarios == sum(c0$branche == "court") &&
     file.exists(FICHIER_RAPPORT("C0")) && readLines(FICHIER_RAPPORT("C0"))[1] == "rapport ancien" && all(!is.na(liv0$DPEC)) && all(!is.na(c0$DPEC)) && all(liv0$campagne == "C0") &&
     ml0$id_scenario_dupliques_courts_historiques > 0 && anyDuplicated(liv0$id_scenario[liv0$branche == "court"]) > 0 && grepl("convention v7.1.2", ml0$notes_familles$tracabilite) && any(grepl("adopté tel quel, hors contrôle d'unicité", log_ad)))
ok("adoption C0 (§26) : courts historiques sans type_unite -> NA assumé, listé au méta (colonnes_na_par_branche$court), provenance par branche notée (règle aval par défaut) ; longs adoptés : type_unite du pivot ; AUCUNE re-fabrication",
   all(is.na(liv0$type_unite[liv0$branche == "court"])) && all(!is.na(liv0$type_unite[liv0$branche == "long"])) && "type_unite" %in% unlist(ml0$colonnes_na_par_branche$court) && !"type_unite" %in% unlist(ml0$colonnes_na_par_branche$long) &&
     grepl("campagnes adoptées", ml0$notes_familles$contexte_sejour) && !"type_unite" %in% names(hist_c))
ok("adoption C0 : idempotente (mêmes sources -> réécriture identique, registre inchangé) ; autres sources -> stop « différent, rien n'est écrasé » ; autre campagne depuis la forme FICHIER (population reconstituée par cage) == même contenu longs",
   { o2 <- sortie(etape_adopter_campagne("C0", source_longs = src_dir)); liv0b <- lire_corpus_final("C0")
     err <- tryCatch({ invisible(sortie(etape_adopter_campagne("C0", source_longs = file.path(old, "exports", "scenarios_longs_tirage_v8_20260918.parquet")))); NULL }, error = function(e) conditionMessage(e))
     invisible(sortie(etape_adopter_campagne("C0f", source_longs = file.path(old, "exports", "scenarios_longs_tirage_v8_20260918.parquet")))); livf <- lire_corpus_final("C0f", branche = "long")
     any(grepl("réécriture idempotente", o2)) && meme_contenu(liv0b, liv0) && lire_registre(DIR_REGISTRE())$nb_scenarios == reg0$nb_scenarios + nrow(c0) && !is.null(err) && grepl("différent, rien n'est écrasé", err) &&
       setequal(livf$id_scenario, liv0$id_scenario[liv0$branche == "long"]) && setequal(unique(livf$population), unique(la_anc$.pop)) })
ok("adoption : un livrable de la même campagne NON issu d'une adoption -> stop, rien écrasé",
   { yaml::write_yaml(list(campagne = "C1", date = "2026-01-01"), FICHIER_LIVRABLE_META("C1")); arrow::write_parquet(tibble::tibble(x = 1), FICHIER_LIVRABLE("C1"))
     err <- tryCatch({ invisible(sortie(etape_adopter_campagne("C1", source_longs = src_dir))); NULL }, error = function(e) conditionMessage(e)); unlink(c(FICHIER_LIVRABLE_META("C1"), FICHIER_LIVRABLE("C1")))
     !is.null(err) && grepl("n'est pas une adoption : différent, rien n'est écrasé", err) })
Sys.unsetenv("SCENARIOS_PMSI_ETAPES_SEULEMENT"); log_reo <- sortie(lancer("tirage.R")); Sys.setenv(SCENARIOS_PMSI_ETAPES_SEULEMENT = "1")
ok("pipeline déroulé SANS re-extraction sur le répertoire réorganisé (mock interdit) : campagne C3 sous registre migré + adopté (C0, C0f, C1, C1b, C2, C3), courts C3 recyclent les pivots du corpus historique (variantes après l'ancienne variante_max), livrable scenarios_C3 (catalogue identique au méta près)",
   isTRUE(getOption("pmsi_mock_interdit")) && any(grepl("campagne C3 \\(courts\\) : jamais inscrite", log_reo)) && file.exists(FICHIER_LIVRABLE()) && basename(FICHIER_LIVRABLE()) == "scenarios_C3.parquet" && lire_registre(DIR_REGISTRE())$nb_campagnes == 6 &&
     nrow(lire_corpus_final("C3", branche = "court")) == nrow(arrow::read_parquet(FICHIER_COURTS_CAMPAGNE())) && nrow(lire_catalogue(DIR_CATALOGUE())) == yaml::read_yaml(FICHIER_CATALOGUE_META())$nb_lignes_total &&
     { sc3 <- arrow::read_parquet(FICHIER_COURTS_CAMPAGNE()); rec3 <- sc3[sc3$id_profil %in% c0$id_profil, ]; lr <- lire_registre(DIR_REGISTRE())$lignes
       # C0 / C0f (adoption des mêmes sources) et C1 (tirée SANS registre sur les mêmes pivots, puis rétro-inscrite) partagent des id_scenario : artefact
       # de la fixture ; la propriété attendue = les campagnes tirées SOUS registre (C2, C3) ne réutilisent aucun id_scenario ni (profil, hash) des autres
       nrow(rec3) > 0 && all(rec3$variante > NB_TIRAGES_COURTS) && yaml::read_yaml(FICHIER_COURTS_CAMPAGNE_META())$n_pivots_recycles > 0 &&
         !any(lr$id_scenario[lr$campagne == "C3"] %in% lr$id_scenario[lr$campagne != "C3"]) && !anyDuplicated(lr$id_scenario[lr$campagne %in% c("C2", "C3")]) &&
         !any(paste(lr$id_profil, lr$hash_das)[lr$campagne == "C3"] %in% paste(lr$id_profil, lr$hash_das)[lr$campagne != "C3"]) })

# ---- OUBLI d'une campagne au registre (chantier « notebooks par parcours ») : contrepartie de l'inscription dans le fil nominal de 02
cat("\n# oubli d'une campagne : confirmation exigée, les deux branches retirées, livrable intact, identifiants de nouveau tirables, idempotence\n")
reg_av <- lire_registre(DIR_REGISTRE()); c3 <- reg_av$lignes[reg_av$lignes$campagne == "C3", ]; liv3 <- lire_corpus_final("C3"); mt_liv3 <- file.info(FICHIER_LIVRABLE("C3"))$mtime; f_reg3 <- file.path(DIR_REGISTRE(), nom_registre("C3"))
o_non <- sortie(etape_oublier_campagne("C3"))
ok("oubli SANS confirmation : le compte est affiché (longs et courts ; livrable annoncé non touché), rien n'est fait, registre_C3 intact",
   any(grepl(sprintf("campagne C3 : %d scénarios au registre \\(%d longs, %d courts\\)", nrow(c3), sum(c3$branche == "long"), sum(c3$branche == "court")), o_non)) && any(grepl("Rien fait", o_non)) && any(grepl("ne sont PAS touchés", o_non)) &&
     file.exists(f_reg3) && lire_registre(DIR_REGISTRE())$nb_scenarios == reg_av$nb_scenarios && sum(c3$branche == "court") > 0 && sum(c3$branche == "long") > 0)
o_oui <- sortie(etape_oublier_campagne("C3", JE_CONFIRME_OUBLI = TRUE)); reg_ap <- lire_registre(DIR_REGISTRE())
ok("oubli CONFIRMÉ : registre_C3 supprimé, les deux branches retirées, les cinq autres campagnes intactes, livrable et annexes de C3 intacts, statut « jamais inscrite »",
   any(grepl("campagne C3 OUBLIÉE", o_oui)) && !file.exists(f_reg3) && !any(reg_ap$lignes$campagne == "C3") && reg_ap$nb_campagnes == 5 && reg_ap$nb_scenarios == reg_av$nb_scenarios - nrow(c3) &&
     meme_contenu(reg_ap$lignes, reg_av$lignes[reg_av$lignes$campagne != "C3", ]) && file.exists(FICHIER_LIVRABLE("C3")) && file.info(FICHIER_LIVRABLE("C3"))$mtime == mt_liv3 && file.exists(FICHIER_LIVRABLE_META("C3")) && file.exists(FICHIER_RAPPORT("C3")) &&
     meme_contenu(lire_corpus_final("C3"), liv3) && !statut_campagne_registre("C3", reg_ap)$inscrite)
ok("oubli idempotent : campagne absente -> « rien à oublier », aucune erreur, registre inchangé", { o3 <- sortie(etape_oublier_campagne("C3", JE_CONFIRME_OUBLI = TRUE)); any(grepl("rien à oublier", o3)) && lire_registre(DIR_REGISTRE())$nb_scenarios == reg_ap$nb_scenarios })
# les identifiants redeviennent tirables : une campagne C4 ouverte après l'oubli retrouve VIERGES les profils et pivots que seule C3 avait consommés
seuls_c3 <- setdiff(unique(c3$id_profil), reg_ap$lignes$id_profil)
surcharger(SURCHARGE_PROD_ISOLE, "CAMPAGNE <- 'C4'", "REGISTRE_ACTIF <- TRUE"); invisible(sortie(lancer("tirage.R")))
invisible(sortie(etape_selection_longs())); sel_c4 <- purrr::list_rbind(purrr::compact(lapply(names(POPULATIONS), function(pp) lire_catalogue(DIR_SELECTION(pp)))))
invisible(sortie(etape_tirage_courts())); sc_c4 <- arrow::read_parquet(FICHIER_COURTS_CAMPAGNE())
ok("après l'oubli, C4 re-tire les identifiants libérés : profils longs que seule C3 avait consommés -> sélectionnés VIERGES (variante_debut = 1, non recyclés) ; pivots courts libérés -> variantes reprises à 1 ; C3 absente du registre",
   { v4 <- sel_c4[sel_c4$id_profil %in% seuls_c3, ]; p4 <- sc_c4[sc_c4$id_profil %in% seuls_c3, ]
     cat("   profils libérés par l'oubli :", length(seuls_c3), "; re-sélectionnés en C4 :", nrow(v4), "; pivots courts libérés re-tirés :", dplyr::n_distinct(p4$id_profil), "\n")
     length(seuls_c3) > 0 && nrow(v4) > 0 && all(v4$origine_profil == "vierge") && all(v4$variante_debut == 1L) && (nrow(p4) == 0 || all(tapply(p4$variante, p4$id_profil, min) == 1L)) &&
       !"C3" %in% lire_registre(DIR_REGISTRE())$lignes$campagne })

# ---- ADOPTION RÉPARÉE (§27.1) : ancien corpus longs aux défauts de l'audit (tenues multiples sans suffixe, durée + modes NA, durées < 3,
# token « NA » collé dans les DAS) -> RE-HABILLAGE : une ligne par scénario, zéro NA, durées du périmètre ; identifiants et registre intacts
cat("\n# adoption réparée : ancien corpus longs à tenues multiples + NA + durées courtes -> re-habillage, identifiants et registre bit-identiques\n")
vieux <- la_anc[, setdiff(names(la_anc), ".pop")]
vieux$diagnostic_associes <- ifelse(vieux$graine == "NA", paste("NA", vieux$diagnostic_associes), vieux$diagnostic_associes)   # le token « NA » de l'ancien assemblage
vieux <- dplyr::bind_rows(vieux, vieux, vieux)                                                                               # 3 tenues par scénario, SANS suffixe (ancienne convention)
n1 <- nrow(vieux) / 3L; n_scen_v <- dplyr::n_distinct(preparer_longs_adoptes(vieux, "C0r", charger_typo())$df$id_scenario); vieux$duree[seq_len(n1)] <- NA; for(cc in COLS_ADMIN) vieux[[cc]][seq_len(n1)] <- NA                # 1re tenue : durée + modes NA
vieux$duree[n1 + seq_len(n1)] <- rep(c(1L, 2L), length.out = n1)                                                             # 2e tenue : durées < 3 (hors périmètre des longs)
f_vieux <- file.path(tempdir(), "corpus_vieux", "scenarios_longs_tirage_v8_20260919.parquet"); dir.create(dirname(f_vieux), showWarnings = FALSE); arrow::write_parquet(vieux, f_vieux)
att <- preparer_longs_adoptes(vieux, "C0r", charger_typo())   # référence PURE : identifiants, hash et registre tels que l'ancien corpus les porte
log_r <- sortie(etape_adopter_campagne("C0r", source_longs = f_vieux)); livr <- lire_corpus_final("C0r"); lr_l <- livr[livr$branche == "long", ]; mlr <- yaml::read_yaml(FICHIER_LIVRABLE_META("C0r"))
regr <- lire_registre(DIR_REGISTRE())$lignes; regr <- regr[regr$campagne == "C0r" & regr$branche == "long", ]; rap_ad <- readLines(FICHIER_RAPPORT_ADOPTION("C0r"))
ok("adoption réparée : le corpus source porte bien les défauts de l'audit (3 tenues par scénario sans suffixe, lignes à durée + modes NA, durées < 3, tokens « NA ») et le rapport les chiffre « avant »",
   { av <- controle_habillage(att$df, c(COLS_ADMIN, "duree"), DUREE_LONGS)
     nrow(vieux) >= 3L * n_scen_v && sum(is.na(vieux$duree)) >= n1 && sum(vieux$duree %in% 1:2) >= n1 && any(grepl("(^| )NA( |$)", vieux$diagnostic_associes)) && av$na_habillage >= n1 && av$duree_hors_perimetre >= n1 &&
       mlr$habillage_longs$avant$lignes == nrow(vieux) && mlr$habillage_longs$avant$scenarios == n_scen_v && mlr$habillage_longs$avant$tenues_par_scenario >= 3 && mlr$habillage_longs$avant$na_habillage == av$na_habillage && mlr$habillage_longs$avant$duree_hors_perimetre == av$duree_hors_perimetre &&
       any(grepl(sprintf("^avant  : %d lignes ; %d scénarios", nrow(vieux), n_scen_v), rap_ad)) })
ok("adoption réparée : UNE ligne par scénario (N = NB_VARIANTES_ADMIN_LONGS = 1), ZÉRO NA d'habillage, durées dans DUREE_LONGS, repli_admin distribué au rapport et au méta, DPEC / TPEC renseignés, TOTAL anomalies (habillage) = 0",
   nrow(lr_l) == dplyr::n_distinct(lr_l$id_scenario) && nrow(lr_l) == n_scen_v && nrow(regr) == n_scen_v && !anyNA(lr_l[, c(COLS_ADMIN, "duree")]) && all(as.numeric(lr_l$duree) %in% DUREE_LONGS) && all(!is.na(lr_l$repli_admin)) && all(!is.na(lr_l$DPEC)) && all(!is.na(lr_l$TPEC)) &&
     isTRUE(mlr$habillage_longs$rehabillage) && mlr$habillage_longs$na_habillage == 0 && mlr$habillage_longs$duree_hors_perimetre == 0 && mlr$habillage_longs$lignes_hors_multiplication == 0 && mlr$habillage_longs$lignes == n_scen_v &&
     sum(unlist(mlr$habillage_longs$repli_admin)) == n_scen_v && any(grepl("^repli_admin \\(0 = strate fine", rap_ad)) && any(grepl("TOTAL anomalies \\(habillage des longs\\) = 0", rap_ad)) && any(grepl("longs RE-HABILLÉS : avant = ", log_r)))
ok("adoption réparée : identifiants et registre BIT-IDENTIQUES à ceux de l'ancien corpus (id_profil, id_scenario, hash_das, graine, variante ; registre == recette pure) ; DAS inchangés au token « NA » près (retiré, compté) ; mêmes identifiants que l'adoption C0",
   { o <- order(lr_l$id_scenario); a <- att$df[!duplicated(att$df$id_scenario), ]; a <- a[order(a$id_scenario), ]; l <- lr_l[o, ]
     identical(l$id_scenario, a$id_scenario) && identical(l$id_profil, a$id_profil) && identical(l$hash_das, a$hash_das) && identical(l$graine, a$graine) && identical(as.integer(l$variante), as.integer(a$variante)) &&
       identical(l$diagnostic_associes, nettoyer_das_colle(a$diagnostic_associes)) && !any(unlist(split_das(l$diagnostic_associes)) %in% c("NA", "")) && mlr$tokens_na_retires$long == sum(a$graine == "NA") && mlr$tokens_na_retires$long > 0 &&
       meme_contenu(regr[, setdiff(names(regr), "date")], att$registre[, setdiff(names(regr), "date")]) && setequal(l$id_scenario, liv0$id_scenario[liv0$branche == "long"]) && isTRUE(mlr$verification_registre$ok) })
ok("adoption réparée : contrôles du kit au rapport (section D) et au méta doctrine_kit — DAS au kit (contrôle, §28), DP et tokens non-code INFORMATIFS (non comptés au total) ; courts historiques adoptés sans re-habillage ; déterministe (relance == même livrable)",
   { o2 <- sortie(etape_adopter_campagne("C0r", source_longs = f_vieux)); isTRUE(mlr$doctrine_kit$dp_informatif) && isTRUE(mlr$doctrine_kit$das_au_kit) && mlr$doctrine_kit$version_livraison == "fixture-neutre" && mlr$doctrine_kit$long$das_hors_kit == 0 && mlr$doctrine_kit$long$tokens_non_code == 0 &&
       any(grepl("== D\\. Doctrine kit courant .* DP INFORMATIF", rap_ad)) && any(grepl("doctrine kit — DP hors kit et tokens non-code \\(informatif, non compté\\) = 0", rap_ad)) && any(grepl("^TOTAL anomalies \\(DAS hors kit après repli\\) = 0$", rap_ad)) && sum(livr$branche == "court") == nrow(hist_c) && meme_contenu(lire_corpus_final("C0r"), livr) })

# ---- REPLI DES DAS HORS KIT À L'ADOPTION (micro-lot « repli des codes hors kit », journal §28) : livrable au kit, hash au tiré.
# Corpus historiques FABRIQUÉS (copies des sources de C0r) portant des DAS hors kit — kit neutre de la session : M1426 / M1427 absents à père M142
# codable ; Z9999 absent sans aucun ancêtre au kit. Longs : 3 scénarios « + M1427 » (remplacé), 2 « + M142 M1426 » (père déjà dans la liste : dédup),
# 1 « + M1426 M1427 » (un remplacé, l'autre dédupliqué), 2 « + Z9999 » (retiré). Courts : un scénario « + M1427 », un « + Z9999 » (toutes ses tenues).
cat("\n# adoption : repli des DAS hors kit vers l'ancêtre codable — DAS livrés au kit, hash_das / identifiants / registre tels que tirés\n")
vk <- vieux[2L * n1 + seq_len(n1), ]; ajouter_das <- function(x, plus) trimws(paste(x, plus))
cand_k <- which(!duplicated(preparer_longs_adoptes(vk, "C0k", charger_typo())$df$id_scenario) & !grepl("M14|Z99", vk$diagnostic_associes)); stopifnot(length(cand_k) >= 8)
i_rempl <- cand_k[1:3]; i_dedup <- cand_k[4:5]; i_mixte <- cand_k[6]; i_ret <- cand_k[7:8]; i_tous <- c(i_rempl, i_dedup, i_mixte, i_ret)
vk$diagnostic_associes[i_rempl] <- ajouter_das(vk$diagnostic_associes[i_rempl], "M1427"); vk$diagnostic_associes[i_dedup] <- ajouter_das(vk$diagnostic_associes[i_dedup], "M142 M1426")
vk$diagnostic_associes[i_mixte] <- ajouter_das(vk$diagnostic_associes[i_mixte], "M1426 M1427"); vk$diagnostic_associes[i_ret] <- ajouter_das(vk$diagnostic_associes[i_ret], "Z9999")
if("nb_das" %in% names(vk)) vk$nb_das <- lengths(split_das(vk$diagnostic_associes))
f_vk <- file.path(tempdir(), "corpus_repli", "scenarios_longs_tirage_v8_20260920.parquet"); dir.create(dirname(f_vk), showWarnings = FALSE); arrow::write_parquet(vk, f_vk)
hk <- tibble::as_tibble(hist_c); ids_hk <- preparer_courts_adoptes(hk, "C0k", charger_typo())$df$id_scenario; libres_hk <- unique(ids_hk[!grepl("M14|Z99", hk$diagnostic_associes)]); stopifnot(length(libres_hk) >= 2)
c_rempl <- which(ids_hk == libres_hk[1]); c_ret <- which(ids_hk == libres_hk[2])
hk$diagnostic_associes[c_rempl] <- ajouter_das(hk$diagnostic_associes[c_rempl], "M1427"); hk$diagnostic_associes[c_ret] <- ajouter_das(hk$diagnostic_associes[c_ret], "Z9999")
if("nb_das" %in% names(hk)) hk$nb_das <- lengths(split_das(hk$diagnostic_associes))
f_hk <- file.path(dirname(f_vk), "scenarios_courts_historique_repli.parquet"); arrow::write_parquet(hk, f_hk)
att_k <- preparer_longs_adoptes(vk, "C0k", charger_typo()); att_kc <- preparer_courts_adoptes(hk, "C0k", charger_typo())   # références PURES : identifiants, hash et registre tels que TIRÉS (DAS hors kit compris)
log_k <- sortie(etape_adopter_campagne("C0k", source_longs = f_vk, fichier_courts = f_hk)); livk <- lire_corpus_final("C0k"); lk_l <- livk[livk$branche == "long", ]; lk_c <- livk[livk$branche == "court", ]
mlk <- yaml::read_yaml(FICHIER_LIVRABLE_META("C0k")); rap_k <- readLines(FICHIER_RAPPORT_ADOPTION("C0k")); regk <- lire_registre(DIR_REGISTRE())$lignes; regk <- regk[regk$campagne == "C0k", ]
a_k <- att_k$df[!duplicated(att_k$df$id_scenario), ]; a_k <- a_k[order(a_k$id_scenario), ]; l_k <- lk_l[order(lk_l$id_scenario), ]; mod_k <- a_k$id_scenario %in% att_k$df$id_scenario[i_tous]
das_k <- split_das(l_k$diagnostic_associes); tire_k <- nettoyer_das_colle(a_k$diagnostic_associes); sc <- function(i) match(att_k$df$id_scenario[i], l_k$id_scenario)
ok("adoption + repli (longs) : DAS supprimé à père codable -> REMPLACÉ par le père (M1427 -> M142, à sa place) ; père déjà dans la liste -> DÉDUP (M142 une seule fois) ; aucun ancêtre codable -> RETIRÉ (Z9999) ; les scénarios sans DAS hors kit gardent leurs DAS tels que tirés (au token « NA » près)",
   nrow(l_k) == nrow(a_k) && identical(l_k$id_scenario, a_k$id_scenario) && sum(mod_k) == 8 && identical(l_k$diagnostic_associes[!mod_k], tire_k[!mod_k]) &&
     identical(l_k$diagnostic_associes[sc(i_rempl)], sub("M1427$", "M142", tire_k[sc(i_rempl)])) && identical(l_k$diagnostic_associes[sc(i_dedup)], sub(" M1426$", "", tire_k[sc(i_dedup)])) &&
     identical(l_k$diagnostic_associes[sc(i_mixte)], sub("M1426 M1427$", "M142", tire_k[sc(i_mixte)])) && identical(l_k$diagnostic_associes[sc(i_ret)], trimws(sub("Z9999$", "", tire_k[sc(i_ret)]))) &&
     all(vapply(das_k[sc(c(i_rempl, i_dedup, i_mixte))], function(v) sum(v == "M142"), integer(1)) == 1L) && !any(unlist(das_k) %in% c("M1426", "M1427", "Z9999", "NA", "")))
ok("adoption + repli : table des replis au MÉTA (repli_das : code -> repli, n remplacés, n dédupliqués, n retirés faute d'ancêtre, par branche) et au RAPPORT (section D) ; comptes attendus — longs : 4 remplacés, 3 dédupliqués, 2 retirés sur 8 lignes ; courts : les tenues des 2 scénarios fabriqués",
   { tl <- do.call(rbind, lapply(mlk$repli_das$long$table, function(e) data.frame(code = e$code, repli = if(is.null(e$repli) || is.na(e$repli)) NA_character_ else e$repli, r = e$n_remplaces, d = e$n_dedupliques, x = e$n_retires)))
     tl <- tl[order(tl$code), ]; mc <- mlk$repli_das$court
     mlk$repli_das$long$n_remplaces == 4 && mlk$repli_das$long$n_dedupliques == 3 && mlk$repli_das$long$n_retires == 2 && mlk$repli_das$long$lignes_modifiees == 8 &&
       identical(tl$code, c("M1426", "M1427", "Z9999")) && identical(tl$repli, c("M142", "M142", NA)) && identical(as.integer(tl$r), c(1L, 3L, 0L)) && identical(as.integer(tl$d), c(2L, 1L, 0L)) && identical(as.integer(tl$x), c(0L, 0L, 2L)) &&
       mc$n_remplaces == length(c_rempl) && mc$n_dedupliques == 0 && mc$n_retires == length(c_ret) && mc$lignes_modifiees == length(c_rempl) + length(c_ret) && grepl("ancêtre codable le plus proche", mlk$repli_das$regle) &&
       any(grepl("^== D\\. Doctrine kit courant \\(ref_codes_kit : millésime 2025, livraison fixture-neutre\\) — DAS repliés au kit \\(contrôle\\) ; DP INFORMATIF", rap_k)) &&
       any(grepl("^sejours_longs +DAS hors kit repliés : remplacés par l'ancêtre codable = 4 ; dédupliqués \\(ancêtre déjà dans la liste\\) = 3 ; retirés faute d'ancêtre codable = 2 ; lignes modifiées = 8$", rap_k)) &&
       any(grepl("^   M1427 +-> M142 +\\(absent du kit\\) : remplacés = 3 ; dédupliqués = 1 ; retirés = 0$", rap_k)) && any(grepl("^   Z9999 +-> \\(aucun\\) +\\(absent du kit\\) : remplacés = 0 ; dédupliqués = 0 ; retirés = 2$", rap_k)) &&
       any(grepl("^sejours_courts +DAS hors kit repliés : remplacés par l'ancêtre codable = " %+% length(c_rempl) %+% " ;", rap_k)) && any(grepl("DAS hors kit repliés", log_k)) })
ok("adoption + repli : hash_das INCHANGÉ BIT À BIT (valeur du tiré, DAS hors kit compris — il diffère du hash recalculé sur la liste livrée exactement là où un code a été replié) ; id_profil, id_scenario, variante, graine intouchés ; note hash_das du méta à jour",
   { cc <- lk_c[order(lk_c$id_scenario, lk_c$diagnostic_associes), ]; ac <- att_kc$df; ids_mod_c <- unique(ids_hk[c(c_rempl, c_ret)])
     identical(l_k$hash_das, a_k$hash_das) && identical(l_k$id_profil, a_k$id_profil) && identical(as.integer(l_k$variante), as.integer(a_k$variante)) && identical(l_k$graine, a_k$graine) &&
       identical(l_k$hash_das, hash_das_de(a_k$diagnostic_associes)) && all((hash_das_de(l_k$diagnostic_associes) != l_k$hash_das)[mod_k]) &&
       setequal(lk_c$id_scenario, ac$id_scenario) && nrow(lk_c) == nrow(ac) && identical(sort(lk_c$hash_das), sort(ac$hash_das)) && identical(sort(lk_c$id_profil), sort(ac$id_profil)) &&
       all(lk_c$hash_das[lk_c$id_scenario %in% ids_mod_c] != hash_das_de(lk_c$diagnostic_associes[lk_c$id_scenario %in% ids_mod_c])) &&
       grepl("tels que tirés", mlk$hash_das) && grepl("avant repli des DAS hors kit", mlk$hash_das) && grepl("livrable au kit, hash au tiré", mlk$hash_das) })
ok("adoption + repli : REGISTRE INCHANGÉ — les lignes de la campagne sont celles de la recette pure sur les DAS tels que tirés (hash_das du tiré inscrit, deux branches) ; vérification livrable / registre verte",
   meme_contenu(regk[regk$branche == "long", setdiff(names(regk), "date")], att_k$registre[, setdiff(names(regk), "date")]) && meme_contenu(regk[regk$branche == "court", setdiff(names(regk), "date")], att_kc$registre[, setdiff(names(regk), "date")]) &&
     all(a_k$hash_das[mod_k] %in% regk$hash_das) && isTRUE(mlk$verification_registre$ok))
ok("adoption + repli : ZÉRO DAS hors kit sur le livrable adopté (controle_kit, deux branches ; méta doctrine_kit$das_au_kit ; rapport « VERT », TOTAL anomalies (DAS hors kit après repli) = 0) ; le DP n'est jamais substitué (diag2 du tiré) ; nb_das recalculé = nombre de DAS de la liste livrée (décrémenté par la dédup et le retrait)",
   { ikk <- charger_kit("test"); ckk <- controle_kit(livk, ikk); nb_ok <- function(d) !"nb_das" %in% names(d) || identical(as.integer(d$nb_das), lengths(split_das(d$diagnostic_associes)))
     ckk$das_hors_kit == 0 && isTRUE(mlk$doctrine_kit$das_au_kit) && mlk$doctrine_kit$das_hors_kit_apres_repli == 0 && isTRUE(mlk$doctrine_kit$dp_informatif) && mlk$doctrine_kit$long$das_hors_kit == 0 && mlk$doctrine_kit$court$das_hors_kit == 0 &&
       any(grepl("^zéro DAS hors kit après repli : VERT$", rap_k)) && any(grepl("^TOTAL anomalies \\(DAS hors kit après repli\\) = 0$", rap_k)) && any(grepl("zéro DAS hors kit après repli : VERT", log_k)) &&
       identical(as.character(l_k$diag2), as.character(a_k$diag2)) && nb_ok(lk_l) && nb_ok(lk_c) && (!"nb_das" %in% names(lk_c) || mlk$repli_das$nb_das_recalcule$court >= length(c_ret)) })
ok("adoption + repli : déterministe et idempotente (relance == même livrable, mêmes comptes) ; sans DAS hors kit (C0r) le repli ne touche à rien (table vide, zéro remplacé / dédupliqué / retiré)",
   { o2 <- sortie(etape_adopter_campagne("C0k", source_longs = f_vk, fichier_courts = f_hk)); m2 <- yaml::read_yaml(FICHIER_LIVRABLE_META("C0k")); mr <- yaml::read_yaml(FICHIER_LIVRABLE_META("C0r"))
     meme_contenu(lire_corpus_final("C0k"), livk) && identical(m2$repli_das, mlk$repli_das) && mr$repli_das$long$n_remplaces + mr$repli_das$long$n_dedupliques + mr$repli_das$long$n_retires + mr$repli_das$court$n_remplaces + mr$repli_das$court$n_dedupliques + mr$repli_das$court$n_retires == 0 &&
       length(mr$repli_das$long$table) == 0 && isTRUE(mr$doctrine_kit$das_au_kit) })

# ---- DOCTRINE KIT COURANT (§27) : projet ISOLÉ sous le kit RÉDUIT ALLÉGÉ (Q109, §27.16 — un cas réel par chemin : K802 interdit en DP
# seulement, I500 / E669 pères interdits, E6601-2 supprimés, E1198 absent, N083 interdit en DAS seulement). Même déroulé que le projet
# principal : extraction sous le profil diagnostic, puis campagne K1 sous le profil production sur les mêmes magasins.
cat("\n# doctrine kit courant : projet isolé sous le kit RÉDUIT — références filtrées, cibles E669, DP interdits, contrôles du livrable, identifiants intacts\n")
proj_kit <- creer_projet("projet_v8_kit"); Sys.unsetenv("SCENARIOS_PMSI_ETAPES_SEULEMENT")
Sys.setenv(SCENARIOS_PMSI_PATH = proj_kit, SCENARIOS_PMSI_PROFIL = "diagnostic", SCENARIOS_PMSI_KIT_CSV = KIT_REDUIT); surcharger("ANS_HISTORIQUE <- c(17L, 20L, 26L)"); options(pmsi_mock_interdit = FALSE)
log_kx <- sortie(lancer("extraction.R")); invisible(sortie(etape_repartitionner_catalogue())); fermer(); rm(conn); options(pmsi_mock_interdit = TRUE)
ikr <- charger_kit("test"); mrk <- yaml::read_yaml(FICHIER_REFERENCES_META()); lire_r <- function(n) arrow::read_parquet(FICHIER_REF(n))
das_refs <- list(aigu = lire_r("ref_das_aigu")$das, chro = lire_r("ref_das_chronique")$das, paires = c(lire_r("ref_paires_chroniques")$das_a, lire_r("ref_paires_chroniques")$das_b))
HORS_DAS <- c("E6601", "E6602", "E669", "E6690", "E6691", "E6692", "I500", "E1198", "N083", "H360"); DP_INTERDITS <- c("I500", "K802")   # kit réduit ALLÉGÉ (Q109, §27.16)
ok("kit réduit : importé automatiquement par etape_refs (SCENARIOS_PMSI_KIT_CSV), annoncé en bannière ; millesime_kit + version_livraison au méta du magasin des références ; référence importée exportable ; cibles E669 du kit consignées",
   yaml::read_yaml(FICHIER_KIT_META())$version_livraison == "fixture-reduit" && mrk$millesime_kit == "2025" && mrk$version_livraison == "fixture-reduit" && mrk$references_importees$ref_codes_kit == "exportable" &&
     identical(unlist(mrk$doctrine_kit$cibles_e660), paste0("E660", c(0, 3:9))) && any(grepl("kit absent : import automatique", log_kx)) && any(grepl("doctrine kit courant : kit ATIH millésime 2025, livraison fixture-reduit", log_kx)))
ok("filtre des références pourvoyeuses (aigu, chronique, paires) : plus aucun code absent du kit, non codable ou interdit en DAS ; néo-codes diabète exemptés ; K802 (interdit en DP seulement) conservé en DAS ; exclusions imprimées par référence (« N codes exclus par la doctrine kit : … ») et consignées au méta",
   all(das_admis_kit(das_refs$aigu, ikr)) && all(das_admis_kit(das_refs$chro, ikr, exempts = neo_codes_diabete)) && any(das_refs$chro %in% neo_codes_diabete) && all(das_admis_kit(das_refs$paires, ikr, exempts = neo_codes_diabete)) && !any(unlist(das_refs) %in% HORS_DAS) && "K802" %in% das_refs$aigu &&
     any(grepl("^  ref_das_aigu : [0-9]+ codes exclus par la doctrine kit", log_kx)) && any(grepl("^  ref_das_chronique : [0-9]+ codes exclus par la doctrine kit", log_kx)) && any(grepl("^  ref_comp_diabete : ", log_kx)) && any(grepl("^  ref_paires_chroniques : ", log_kx)) &&
     any(grepl("E1198 \\([0-9]+, absent du kit\\)", log_kx)) && any(grepl("I500 \\([0-9]+, non codable\\)", log_kx)) && any(grepl("E6602 \\([0-9]+, non codable\\)", log_kx)) &&
     mrk$doctrine_kit$filtre$ref_das_aigu$codes_exclus == 2 && mrk$doctrine_kit$filtre$ref_das_chronique$codes_exclus == 2 && mrk$doctrine_kit$filtre$ref_comp_diabete$codes_exclus == 1 && all(c("E6602", "I500") %in% names(mrk$doctrine_kit$filtre$ref_das_chronique$premiers)) && setequal(names(mrk$doctrine_kit$filtre), c("ref_das_chronique", "ref_das_aigu", "ref_comp_diabete", "ref_paires_chroniques")))
ok("E669 -> E660x : cibles dérivées du kit — E6601 / E6602 (supprimés) ne sont JAMAIS une cible : les E660x des colonnes pourvoyeuses sont tous parmi E6600, E6603..E6609 (E6602, classe observée, n'est plus pourvu), aucun ^E669 résiduel ; les colonnes de strate (diag2) ne sont pas filtrées",
   { e <- grep("^E66[09]", unlist(das_refs), value = TRUE); cat("   E660x pourvus par les références sous kit réduit :", paste(names(table(e)), table(e), sep = " = ", collapse = " ; "), "\n")
     length(e) > 0 && all(e %in% paste0("E660", c(0, 3:9))) && !"E6602" %in% e && "E6602" %in% lire_r("ref_distribution_e660")$code && "E6600" %in% lire_r("ref_das_aigu")$diag2 && "E6600" %in% lire_r("ref_v_admin_longs")$diag2 })
cat_k <- lire_catalogue(DIR_CATALOGUE()); piv_k <- arrow::read_parquet(FICHIER_PIVOTS_COURTS())
ok("garde : sous kit RÉDUIT aussi, HORS de la strate des fixtures Z (§29), catalogue, id_profil, tirable courts et identifiants courts == empreintes figées AVANT le chantier doctrine kit, valeurs inchangées (graines et catalogue jamais filtrés : les codes hors kit et les DP interdits y demeurent)",
   identical(empreintes_ids(cat_k[cat_k$ghm2 != FZ, , drop = FALSE], piv_k[piv_k$ghm2 != FZ, , drop = FALSE]), EMPREINTES_AVANT_KIT) && nrow(cat_k) == 1054 && nrow(piv_k) == 172 && all(DP_INTERDITS %in% cat_k$diag2) && all(DP_INTERDITS %in% piv_k$diag2) && any(grepl("(^| )E6602( |$)", cat_k$diagnostic_associes)) && any(grepl("(^| )I500( |$)", cat_k$diagnostic_associes)) && identical(cat_k$id_profil, id_profil_de(cat_k)))
Sys.setenv(SCENARIOS_PMSI_PROFIL = "production"); surcharger(SURCHARGE_PROD_ISOLE, "PATH_RESULTS <- '" %+% file.path(proj_kit, "results") %+% "/'", "CAMPAGNE <- 'K1'", "REGISTRE_ACTIF <- TRUE")
log_kt <- sortie(lancer("tirage.R"))
msel <- yaml::read_yaml(FICHIER_SELECTION_META()); sel_k <- purrr::list_rbind(purrr::compact(lapply(names(POPULATIONS), function(pp) lire_catalogue(DIR_SELECTION(pp)))))
ok("sélection des longs : les profils dont le DP est non codable (I500, père interdit) ou interdit en DP (K802) sont exclus AVANT les quotas, comptés et imprimés (« N profils exclus, M scénarios potentiels : doctrine kit, DP interdit »), codes au méta de sélection ; catalogue intact",
   { n_ex <- sum(cat_k$diag2 %in% DP_INTERDITS); dk <- msel$doctrine_kit
     setequal(unlist(dk$dp_exclus), DP_INTERDITS) && dk$profils_exclus_dp_interdit == n_ex && n_ex > 0 && dk$scenarios_potentiels > 0 && dk$version_livraison == "fixture-reduit" && !any(sel_k$diag2 %in% DP_INTERDITS) && nrow(sel_k) > 0 &&
       any(grepl(sprintf("^%d profils exclus, %d scénarios potentiels : doctrine kit, DP interdit", n_ex, dk$scenarios_potentiels), log_kt)) && # §29 : « DP » des quotas = diag2, ou le code Z posé pour le profil sans diag2 (un groupe par Z : Z038, Z04802, Z431, Z940, tous au kit réduit)
       sum(vapply(msel$par_population, function(m) as.integer(m$nb_dp), integer(1))) == nrow(dplyr::distinct(dplyr::mutate(cat_k[!is.na(cat_k$diag2) & !cat_k$diag2 %in% DP_INTERDITS & graine_admise_kit(cat_k$diagnostic_associes, ikr), ], population = population_de(cage, POPULATIONS)), population, diag2)) + length(msel$z_autonomes$codes_z_poses) &&
       identical(sort(unlist(msel$z_autonomes$codes_z_poses)), c("Z038", "Z04802", "Z431", "Z940")) &&   # §35 : + le bilan préopératoire
       grepl("PAS un nombre de scénarios perdus", dk$legende_scenarios_potentiels) })
ok("Q98 — sélection des longs : un profil dont la GRAINE porte un code hors kit (sous le kit réduit allégé : I500, père interdit ; E6602, supprimé) n'est PAS sélectionné (exclusion à la lecture, avant les quotas, parmi les profils à DP admis) ; compté et imprimé (« N profils exclus : doctrine kit, graine hors kit »), codes et comptes par population au méta de sélection ; la graine vide (« NA ») reste admise ; catalogue intact (empreintes ci-dessus)",
   { dk <- msel$doctrine_kit; gk <- !cat_k$diag2 %in% DP_INTERDITS & !graine_admise_kit(cat_k$diagnostic_associes, ikr); n_gr <- sum(gk); cg <- codes_graine_hors_kit(cat_k$diagnostic_associes[gk], ikr)
     cat("   profils à graine hors kit exclus :", n_gr, "—", paste(names(cg), cg, sep = " = ", collapse = " ; "), "\n")
     n_gr > 0 && dk$profils_exclus_graine_hors_kit == n_gr && identical(unlist(dk$codes_graine_hors_kit)[names(cg)], cg[names(cg)]) && setequal(names(cg), c("E6602", "I500")) && n_gr < 0.15 * nrow(cat_k) && !any(das_admis_kit(names(cg), ikr)) &&
       sum(vapply(dk$par_population, function(m) as.integer(m$profils_exclus_graine), integer(1))) == n_gr && any(grepl(sprintf("^%d profils exclus : doctrine kit, graine hors kit \\(", n_gr), log_kt)) &&
       all(graine_admise_kit(sel_k$diagnostic_associes, ikr)) && nrow(sel_k) > 0 && all(graine_admise_kit(c("NA", "I10"), ikr)) })
mck <- yaml::read_yaml(FICHIER_COURTS_CAMPAGNE_META()); livk <- lire_corpus_final("K1"); mlk <- yaml::read_yaml(FICHIER_LIVRABLE_META()); rapk <- readLines(FICHIER_RAPPORT()); lk <- livk[livk$branche == "long", ]; ck_ <- livk[livk$branche == "court", ]
ok("courts : un pivot dont le DP est interdit n'est pas tiré (compté, imprimé, codes au méta) ; le tirable reste intact",
   mck$doctrine_kit$pivots_exclus_dp_interdit == sum(piv_k$diag2 %in% DP_INTERDITS) && mck$doctrine_kit$pivots_exclus_dp_interdit > 0 && mck$doctrine_kit$scenarios_potentiels > 0 && setequal(unlist(mck$doctrine_kit$dp_exclus), DP_INTERDITS) &&
     !any(ck_$diag2 %in% DP_INTERDITS) && nrow(ck_) > 0 && mck$n_pivots_tirable == nrow(piv_k) && any(grepl(sprintf("^%d profils exclus, %d scénarios potentiels : doctrine kit, DP interdit \\(", mck$doctrine_kit$pivots_exclus_dp_interdit, mck$doctrine_kit$scenarios_potentiels), log_kt)))
ok("Q98 — livrable sous kit réduit : (a) aucun DP hors kit ni interdit ; (b) ZÉRO DAS hors kit sur les DEUX branches (les profils à graine hors kit n'étant plus sélectionnés, plus aucun reste « porté par la graine ») ; (c) aucun token non-code ; rapport 5c : anomalies = 0, exclusions à la sélection et légende de M écrites ; « TOTAL anomalies = 0 » redevient vrai sous kit réduit",
   { tok_l <- unlist(split_das(lk$diagnostic_associes)); dk <- mlk$doctrine_kit
     all(dp_admis_kit(livk$diag2, ikr)) && all(grepl(MOTIF_CODE_DAS, unlist(split_das(livk$diagnostic_associes)))) && all(das_admis_kit(unlist(split_das(ck_$diagnostic_associes)), ikr)) && nrow(lk) > 0 &&
       all(das_admis_kit(tok_l, ikr)) && all(graine_admise_kit(lk$graine, ikr)) && dk$long$das_hors_kit == 0 && dk$long$das_hors_kit_graine == 0 && dk$long$dp_hors_kit == 0 && dk$long$tokens_non_code == 0 &&
       dk$court$das_hors_kit == 0 && dk$court$dp_hors_kit == 0 && dk$court$tokens_non_code == 0 && dk$version_livraison == "fixture-reduit" && length(dk$long$par_code) == 0 &&
       any(grepl("== 5c\\. Doctrine kit courant : zéro code hors kit attendu \\(ref_codes_kit : millésime 2025, livraison fixture-reduit\\)", rapk)) &&
       any(grepl(sprintf("^   longs  : %d profils exclus : doctrine kit, graine hors kit \\(", msel$doctrine_kit$profils_exclus_graine_hors_kit), rapk)) && any(grepl("^   courts : .*graine hors kit : sans objet", rapk)) &&
       any(grepl("^   légende : M scénarios potentiels = ", rapk)) && mck$doctrine_kit$pivots_exclus_graine_hors_kit == 0 &&
       any(grepl("^doctrine kit : anomalies = 0 \\(dont portées par la graine des profils longs = 0\\)$", rapk)) && any(grepl("^TOTAL anomalies = 0$", rapk)) })
ok("changement de kit : un autre kit importé -> magasin des références EN ÉCART (version_livraison) : gardes des étapes et etape_refs s'arrêtent (FORCER_REFS), tableau de bord en écart ; le kit d'origine réimporté lève la garde ; kit ABSENT -> etape_refs s'arrête sur le message actionnable (sans SCENARIOS_PMSI_KIT_CSV)",
   { e_ <- function(f) tryCatch({ invisible(sortie(f())); "" }, error = function(e) conditionMessage(e))
     o <- sortie(importer_codes_kit(KIT_NEUTRE)); err1 <- e_(function() garder_magasin("references", FICHIER_REFERENCES_META(), "test")); err2 <- e_(function() etape_refs()); err3 <- e_(function() etape_tirage_courts()); e1 <- etat_pipeline()   # une étape qui LIT les références (la sélection ne lit que le catalogue et le kit)
     invisible(sortie(importer_codes_kit(KIT_REDUIT))); v2 <- verifier_magasin("references", yaml::read_yaml(FICHIER_REFERENCES_META()), config_magasins())
     tmp <- file.path(tempdir(), "kit_ecarte"); dir.create(tmp, showWarnings = FALSE); file.rename(c(FICHIER_KIT(), FICHIER_KIT_META()), file.path(tmp, c("k.parquet", "k.yaml"))); Sys.unsetenv("SCENARIOS_PMSI_KIT_CSV")
     err4 <- e_(function() etape_refs()); file.rename(file.path(tmp, c("k.parquet", "k.yaml")), c(FICHIER_KIT(), FICHIER_KIT_META())); Sys.setenv(SCENARIOS_PMSI_KIT_CSV = KIT_NEUTRE)
     any(grepl("kit REMPLACÉ : précédent = millésime 2025, livraison fixture-reduit", o)) && any(grepl("magasin 10_references EN ÉCART", o)) && grepl("version_livraison : magasin = fixture-reduit ; courant = fixture-neutre", err1) && grepl("FORCER_REFS", err1) &&
       grepl("^etape_refs : magasin partagé references", err2) && grepl("FORCER_REFS <- TRUE", err2) && grepl("version_livraison", err3) && grepl("GARDE EN ÉCART : version_livraison", e1$preuve[e1$etape == "etape_refs"]) && v2$ok &&
       grepl("^etape_refs : référence importée ref_codes_kit absente", err4) && grepl("Importer d'abord : 03_outils_maintenance.Rmd, chunk importer_codes_kit", err4) && kit_present() })
Sys.setenv(SCENARIOS_PMSI_KIT_CSV = KIT_NEUTRE)

Sys.unsetenv("SCENARIOS_PMSI_ETAPES_SEULEMENT")
Sys.setenv(SCENARIOS_PMSI_PATH = proj, SCENARIOS_PMSI_PROFIL = "diagnostic"); surcharger("ANS_HISTORIQUE <- c(17L, 20L, 26L)"); source(file.path(proj, "config.R"))
options(pmsi_mock_interdit = TRUE)
invisible(sortie(lancer("tirage.R")))   # rétablit l'état de session du projet principal

# changement de paramètres -> garde-fou meta_tirage, puis mode catalogue_complet
surcharger("ANS_HISTORIQUE <- c(17L, 20L, 26L)", "MODE_SELECTION <- 'catalogue_complet'", "NB_CRH_CIBLE <- " %+% (3 * nrow(cat_multi)) %+% "L", "BUDGET_TOTAL_LONGS <- " %+% (3 * nrow(cat_multi)) %+% "L")
err <- tryCatch({ invisible(sortie(lancer("tirage.R"))); NULL }, error = function(e) conditionMessage(e))
ok("selection/_meta.yaml : paramètres différents -> stop() renvoyant vers une nouvelle campagne ou le vidage de 40_campagnes/<C>/", !is.null(err) && grepl("selection/_meta.yaml", err) && grepl("40_campagnes", err))
unlink(DIR_CAMPAGNE(), recursive = TRUE)   # vidage de la campagne diagnostic C1 (sélection, chunks, habillé) : le livrable et le registre ne sont pas touchés
log_t3 <- sortie(lancer("tirage.R"))
mt3 <- yaml::read_yaml(FICHIER_SELECTION_META())
ok("catalogue_complet : NB_VARIANTES = 3, volume attendu = nrow × 3, variante max = 3",
   mt3$NB_VARIANTES == 3 && mt3$volume_attendu == 3 * nrow(cat_multi) && max(lire_longs()$variante) == 3 && ETAPES_ENV$rapport$longs_tirage_n <= mt3$volume_attendu)
ok("rapport catalogue_complet : ligne nrow / NB_VARIANTES / volume", any(grepl("mode catalogue_complet : nrow catalogue", readLines(FICHIER_RAPPORT()))))
# ---- trois niveaux de paramètres : écriture des surcharges depuis le notebook, exclusivité palier / campagne (fichiers en tempdir)
surch_test <- Sys.getenv("SCENARIOS_PMSI_SURCHARGE"); d_s <- file.path(tempdir(), "surcharges"); dir.create(d_s, showWarnings = FALSE)
ok("ecrire_surcharge_campagne : campagne.R écrit (contenu attendu), SCENARIOS_PMSI_SURCHARGE posée, message « Restart R puis chunk session »",
   { Sys.setenv(SCENARIOS_PMSI_SURCHARGE = ""); o <- sortie(f <- ecrire_surcharge_campagne("C7", 1234L, 2L, TRUE, fichier = file.path(d_s, "campagne.R")))
     identical(readLines(f), contenu_surcharge_campagne("C7", 1234L, 2L, TRUE)) && Sys.getenv("SCENARIOS_PMSI_SURCHARGE") == normalizePath(f) && any(grepl("Restart R puis chunk `session`", o)) })
ok("exclusivité : palier refusé tant que campagne.R est active (message : Sys.setenv + Restart R) ; campagne réécrite sur elle-même acceptée",
   { err <- tryCatch({ ecrire_surcharge_palier(100L, fichier = file.path(d_s, "palier.R")); NULL }, error = function(e) conditionMessage(e))
     !is.null(err) && grepl("surcharge palier refusée : la CAMPAGNE", err) && grepl("Sys.setenv", err) && !file.exists(file.path(d_s, "palier.R")) &&
       { invisible(sortie(ecrire_surcharge_campagne("C8", 99L, 1L, FALSE, fichier = file.path(d_s, "campagne.R")))); any(grepl('CAMPAGNE <- "C8"', readLines(file.path(d_s, "campagne.R")))) } })
ok("exclusivité : surcharge retirée -> palier accepté ; puis campagne refusée sous palier (message : chunk vider_palier) ; palier retiré -> campagne acceptée",
   { Sys.setenv(SCENARIOS_PMSI_SURCHARGE = ""); invisible(sortie(ecrire_surcharge_palier(100L, fichier = file.path(d_s, "palier.R"))))
     err <- tryCatch({ ecrire_surcharge_campagne("C9", 10L, fichier = file.path(d_s, "campagne.R")); NULL }, error = function(e) conditionMessage(e))
     Sys.setenv(SCENARIOS_PMSI_SURCHARGE = ""); unlink(file.path(d_s, "palier.R")); invisible(sortie(ecrire_surcharge_campagne("C9", 10L, fichier = file.path(d_s, "campagne.R"))))
     file.exists(file.path(d_s, "palier.R")) == FALSE && !is.null(err) && grepl("surcharge campagne refusée : le PALIER", err) && grepl("vider_palier", err) && any(grepl('CAMPAGNE <- "C9"', readLines(file.path(d_s, "campagne.R")))) })
ok("source des paramètres en session : campagne.R active -> CAMPAGNE et NB_CRH_CIBLE « surcharge campagne », PLAFONDS_DPEC « défaut config » ; sans surcharge -> défaut config",
   { Sys.setenv(SCENARIOS_PMSI_SURCHARGE = file.path(d_s, "campagne.R")); source(file.path(proj, "config.R")); o1 <- sortie(s1 <- afficher_sources_campagne())
     Sys.setenv(SCENARIOS_PMSI_SURCHARGE = ""); source(file.path(proj, "config.R")); s0 <- afficher_sources_campagne()
     CAMPAGNE == "C1" && s1[["CAMPAGNE"]] == "surcharge campagne (campagne.R)" && s1[["NB_CRH_CIBLE"]] == "surcharge campagne (campagne.R)" && s1[["PLAFONDS_DPEC"]] == "défaut config" && any(grepl("C9", o1)) && all(s0 == "défaut config") })
Sys.setenv(SCENARIOS_PMSI_SURCHARGE = surch_test); source(file.path(proj, "config.R"))   # rétablit la surcharge de test
ok("la phase tirage n'a jamais touché la base (mock interdit resté silencieux)", isTRUE(getOption("pmsi_mock_interdit")))
options(pmsi_mock_interdit = FALSE)

cat("\nSIMULATION SQLITE (scripts réels, sessions multiples) VERTE :", n_ok, "assertions ; arrow =", if(ARROW_MOCK) "mock RDS" else "réel", "\n")
