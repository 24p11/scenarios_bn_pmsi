# MODIFICATIONS_V8.md — journal des écarts de `extraction_associations_codes_v8.R`

Journal exigé par SPEC_V8.md §0.4. Pour chaque bloc dbplyr repris : provenance (fichier +
lignes), lignes du v8, et liste exhaustive des caractères modifiés avec la référence §5 /
config qui l'autorise. Les blocs ont été comparés par `diff` avec leur source (commandes
en fin de document). Tout écart non listé ici est une violation du spec.

**Renommage des fichiers de code (chantier « livrable unique + nommage + arborescence », section 22)** :
`config_v8.R` → `config.R`, `helpers_v8.R` → `helpers.R`, `etapes_v8.R` → `etapes.R`,
`extraction_associations_codes_v8.R` → `extraction.R`, `tirage_scenarios_v8.R` → `tirage.R`. Les sections
antérieures de ce journal citent les anciens noms (historique conservé tel quel).

Conventions : `v7.1.2` = `extraction_associations_codes_v7.1.2.R`, `v7.2` =
`extraction_associations_codes_v7.2.R` (retirés de l'arbre au chantier « packaging », section 19 ;
relus par `git show e9f70c7:<fichier>`, dernier commit les contenant). Depuis le chantier « industrialisation » (section 10),
le v8 est scindé en quatre fichiers : `extraction` = `extraction_associations_codes_v8.R`,
`tirage` = `tirage_scenarios_v8.R`, `helpers` = `helpers_v8.R`, `config` = `config_v8.R`.
Les numéros de lignes sont ceux des fichiers livrés (recalés à chaque évolution).

---

## 1. Blocs dbplyr repris (copies + écarts autorisés)

### B1 — `prep_data(an)` — extraction l.70-348
**Source :** v7.2 l.24-275 (version riche : `type_unite`, `prep_sc`, flags `diabete`/`hta`,
branches `an>22` / `18-22` / `<=17`). Copie caractère par caractère, sauf :

| # | v7.2 | v8 | Autorisation |
|---|------|----|--------------|
| 1 | `prep_data<-function(an,type_etbs){` | `prep_data<-function(an){` | §3.2 (`prep_data(an)`) ; `type_etbs` était inutilisé |
| 2 | `dplyr::distinct(ident,type_unite,.keep_all = TRUE)` (×3, l.42, 117, 196) | `dplyr::group_by(ident,type_unite) \|> dplyr::filter(dplyr::row_number(mode_hospit) == 1L) \|> dplyr::ungroup()` | §5.9a (règle d'ordre explicite ; voir Q3) |
| 3 | `dplyr::distinct(anonyme,ghm2,.keep_all = TRUE)` (×3, l.49, 122, 201) | `dplyr::group_by(anonyme,ghm2) \|> dplyr::filter(dplyr::row_number(ident) == 1L) \|> dplyr::ungroup()` | §5.9a (séjour de plus petit `ident` par patient × GHM ; voir Q3) |
| 4 | `dplyr::select(ident,diabete) \|> dplyr::distinct(ident,.keep_all = TRUE)` (×3, l.92-93, 171-172, 250-251) | `... \|> dplyr::group_by(ident) \|> dplyr::filter(dplyr::row_number(diabete) == 1L) \|> dplyr::ungroup()` | §5.9a (néo-code le plus petit : E10 < E11i < E11ni) |
| 5 | `dplyr::distinct(ident,.keep_all = TRUE)` du sous-bloc HTA (×3, l.98, 177, 256) | **inchangé**, commentaire ajouté | §8.3 : `hta` est une constante `"I10"` → la ligne est déjà déterministe |
| 6 | l.48 `...ghm2,passage_urg,nbrum)` | `...ghm2,passage_urg,nbrum,raac)` | §3.2 + §6.1 : `raac` était un pivot de la chirurgie ambulatoire (v7.1.2 l.30) — branche supprimée depuis, colonne **inerte conservée** (voir note sous le tableau) |
| 7 | (absent, branches 18-22 et <=17) | `dplyr::mutate(raac = NA) \|>` inséré après le `inner_join(.rgp)` (extraction l.226, 314) | idem 6 : colonne requise par le `select` final ; `raac` n'existe pas dans les millésimes anciens (Q4) |
| 8 | (absent) | `dplyr::mutate(cage2 = ifelse(cage3=="lt_18" & substr(ghm2,3,3)=="C" & age>14,"ge_18",cage3)) \|>` avant le `select` final (extraction l.336) | §4 (règle `cage2` v7.1.2 l.68 conservée) + §6.1 — colonne **inerte conservée** |
| 9 | `dplyr::select(anonyme,...,cage3,cage,...,type_unite,prep_sc)` (l.264-265) | `... cage3,cage2,cage, ... ,type_unite,prep_sc,raac)` | idem 6, 8 |
| 10 | (absent ; grain `(ident, type_unite)`) | Bloc de 8 lignes inséré dans les **trois** branches immédiatement après le dédoublonnage `(ident, type_unite)` de l'écart 2 (extraction l.89-96, 172-179, 260-267), marqué `# écart B1-10` : `dplyr::mutate(prep_sc = max(prep_sc), .by = ident)` puis `rang_unite` par `case_when` littéral (SC 1, SC-NEONAT 2, NEONAT 3, GERIATRIE 4, HC 5, HP 6, autres/UHCD 7), `group_by(ident) \|> filter(row_number(rang_unite) == 1L) \|> ungroup() \|> select(-rang_unite)` | **Relecture, 2e évolution** : grain réduit à **une ligne par séjour** (`ident`), unité la plus prioritaire, `prep_sc` = max par séjour. Motivation : intention d'origine du v7.2 (cf. la ligne orpheline `mutate(sc = max(prep_sc), .by = ident)` v7.2 l.458) ; résout Q5. L'ordre est documenté par `PRIORITE_TYPE_UNITE` (config l.79-80) et reste littéral dans la chaîne. UHCD dernier : sinon un séjour multi-RUM passé par l'UHCD serait réduit à sa ligne UHCD puis supprimé par le filtre `(nbrum == 1 & type_unite == "UHCD") \| type_unite != "UHCD"`. |

**Conséquences de l'écart 10 en aval (aucun changement de code) :** le mécanisme `sc` de
`prep_scenarios2` (B8 : `full_join` + `filter(!(prep_sc==0 & sc==1))`, conservé verbatim) devient
sans effet, `prep_sc` étant désormais constant par séjour ; `distinct(ident,...)` dans N1 et N2
est sans effet ; un séjour compte une seule fois dans le catalogue longs et dans le seuil
`PIVOTS_LONGS_SEUIL` (test SQLite : `sum(n)` = nombre de séjours éligibles). `PIVOTS_LONGS` inchangés.

**Relecture (branche chirurgie ambulatoire supprimée) :** les écarts 6 à 9 (`raac`, `cage2`) avaient
été faits pour servir les pivots ambulatoires. Ils n'ont plus de consommateur mais sont **conservés
volontairement** : les retirer reviendrait à rééditer la plus grosse chaîne base pour un gain nul,
exactement le type de retouche interdit par §0.1. Colonnes inertes dans `prep_data_<an>`.

Le `dplyr::rename(age = cage3)` de v7.2 l.267 est conservé : la colonne `age` de
`prep_data` reste la classe `ge_18`/`lt_18` (pivot des séjours longs), `cage2` est la
même classe avec la règle « mineur >14 ans en GHM C ».

### B2 — `ref_das_aigu(an)` — extraction l.354-366 (ex `df_das_ref`)
**Source :** v7.2 l.444-453. Écarts :
- `dplyr::filter(duree>3)` → `dplyr::filter(duree>DUREE_MIN_REF)` (config, `DUREE_MIN_REF = 3`).
- `all_of(` → `dplyr::all_of(` (§1, appels namespacés).
- `dplyr::collect()-> df_das_ref` → `dplyr::collect()` (valeur de retour de la fonction ; §0.2 « nom de la variable de sortie »). Appel via `FABRIQUES_REFS$ref_das_aigu` (extraction l.561-571), export `ref_das_aigu.parquet`.
- `comp_sat_diab` (non défini dans le dépôt) : la chaîne est **inchangée** ; un alias
  `comp_sat_diab <- codes_comp_sat_diab` est ajouté dans `referentiels.R` (Q2).

### B3 — `prep_das_chronique(an)` + `ref_das_chronique(an)` — extraction l.372-405
**Source :** v7.1.2 l.88-112 (`prep_das`). Écarts :
- nom de fonction `prep_das` → `prep_das_chronique` ; nom de table `"prep_das" %+% an` → `"prep_das_chro_" %+% an`.
- `anseqta = anseqta_de(an)` ajouté en tête ; `dplyr::filter(v2025>1)` → `dplyr::filter(!!dplyr::sym("v20"%+% anseqta)>1)` ; `"v20"%+% an` (×2) → `"v20"%+% anseqta` (§5.8 : même millésime dynamique partout ; pour `an = 26`, `v2026` n'existe pas, `anseqta` donne `"25"`).
- `dplyr::filter(duree>DUREE_MIN_REF) |>` inséré après `atihble(...)` (§6.2 : prévalence estimée sur les séjours longs).
- `all_of(` → `dplyr::all_of(`.
- La ligne `dplyr::summarise(nb_das = dplyr::n(),.by= c(diag2,das,sexe,cage,niveau,type_liste,caract))` (v7.1.2 l.108) est **déplacée à l'identique** dans `ref_das_chronique()` (extraction l.401-405), appliquée sur la table calculée ; le `compute` garde le niveau séjour (`ident`) pour alimenter B4 (§3.3d) et N3 (§7.6). Résultat identique à v7.1.2 l.223 (`collect()` de la table).
- `|> invisible()` après le `compute` (pas d'impression au niveau supérieur).

### B4 — `ref_comp_diabete(an)` — extraction l.411-423 (ex `df_res_epi_diabete_chu`)
**Source :** v7.1.2 l.195-205 (chaîne valide). La version v7.2 l.456-467, au pipe cassé
(`mutate(sc = max(prep_sc), .by = ident)` sans `|>`), est abandonnée ; le `mutate(sc=...)`
orphelin, vestigial, est supprimé (§5.3). Écarts :
- `categ_pmsi=="CHR/U"` → `categ_pmsi==TYPE_ETBS_REF_DIABETE` (config).
- `dplyr::collect() ->df_res_epi_diabete_chu` → `dplyr::collect()`.
- Post-collect (R, v7.1.2 l.207-214), désormais côté tirage dans `penaliser_comp_diabete()` (helpers l.559-567 ; l'export `ref_comp_diabete.parquet` contient les effectifs bruts) : `cage_ped`/`cage_ages` → `CAGE_PED`/`CAGE_AGES`, `0.2`/`0.5` → `PENALITE_9_AGES`/`PENALITE_9_AUTRES` (config).

### B5 — Sélection chirurgie ambulatoire — **supprimé à la relecture**
Bloc v7.1.2 l.261-269 initialement repris en v8 (section 5). Retiré avec toute la branche :
partie obsolète et seul consommateur de `df_dp_das`, référentiel absent du dépôt. Détail en
section 5 (« non repris ») ; Q1 résolue. La construction de `REFS` (commune aux deux branches) est désormais dans tirage l.54-57.

### B6 — Pivots séjours courts — extraction l.543-547 (`fabrique_pivots_courts`)
**Source :** v7.1.2 l.219-221. Écarts : `an` → `AN_REF` ; `duree<3` → `duree%in%DUREE_COURTS`
(config `0:2`, équivalent pour une durée entière) ; `all_of(pivots)` → `dplyr::all_of(PIVOTS_COURTS)` ;
`nb>10` → `nb>SEUIL_PIVOT` (même valeur) ; `-> df_cases` → `df_cases_courts <-`.
Chantier « courts en campagnes » (§24.2) : `an` redevient un paramètre (défaut `AN_REF`, chaîne intacte) ; pour
`ANS_COURTS` multi-années, une chaîne NOUVELLE `fabrique_pivots_courts_cumul(ans)` cumule les comptes EN BASE
(`union_all` des sommes par année, `sum(nb)` par pivot, seuil `nb>SEUIL_PIVOT` rejugé sur le cumul, `collect`).

### B7 — `df_v_admin_courts` — extraction l.549-553 (`fabrique_v_admin_courts`)
**Source :** v7.1.2 l.232-234. Écarts : `an` (25 en dur) → `AN_REF` ; nom `df_v_admin` → `df_v_admin_courts`.
Chantier « courts en campagnes » (§24.2) : `an` paramétré (défaut `AN_REF`, chaîne intacte) ; multi-années =
chaîne par année puis addition en R (`fabrique_v_admin_courts_cumul`).
Micro-lot « v_admin : périmètre de durée + pondération » (§24.11) : `dplyr::filter(duree%in%DUREE_COURTS)` ajouté (Q72 :
symétrie avec les longs ; aucun débordement n'était possible, `duree` étant une clé de la jointure courts, mais la table
rétrécit) ; `distinct(...)` → `summarise(n = n(), .by = ...)` (Q70 : compte par combinaison, agrégat seuillable).

### B8 — `prep_scenarios2(...)` — extraction l.488-547 (écart P1 depuis le chantier mémoire, section 13)
**Source :** v7.2 l.278-327. Écarts :
- `anseqta = dplyr::case_when(...)` (3 lignes) → `anseqta = anseqta_de(an)` (même table de correspondance, déplacée en config §3.0).
- `dplyr::filter(v2025>1)` → `dplyr::filter(!!dplyr::sym("v20"%+% anseqta)>1)` (§5.8).
- `all_of(` → `dplyr::all_of(` (×3).
- Post-collect (R) : `dplyr::arrange(ident,desc(niveau),desc(nb_das))` → `dplyr::arrange(ident,dplyr::desc(niveau),dplyr::desc(nb_das),das)` (§5.9 : ordre total, les ex æquo de niveau/fréquence étaient tranchés par l'ordre de collecte).

### B9 — Catalogue séjours longs — extraction l.696-727 (`construire_catalogue_longs`) et l.752-801 (catalogue deux étages + seuil ; section 13)
**Source :** v7.2 l.483-534. Le code de boucle (R, post-collect) est encapsulé dans
`construire_catalogue_longs()` : deux boucles `TYPES_ETBS_LONGS × ANS_HISTORIQUE` reproduisent
CHR/U (26 puis 17-25) puis CH (17-26) ; la somme étant commutative, l'ordre des années est
sans effet. `an` n'est plus réassigné au niveau supérieur (§5.12, variable de boucle `an_`).
Constantes → config (`DUREE_LONGS`, `NBDA_MAX`, `K_GRAINE_LONGS`, `PIVOTS_LONGS`).
Seuil (v7.2 l.526-530) : `.by = c("mode_hospit",...,"diag2")` → `.by = dplyr::all_of(PIVOTS_LONGS_SEUIL)`
(= `PIVOTS_LONGS` sans `nbda`, même liste + `type_unite`, `prep_sc`, cf. Q5) ; `nb>9` → `nb>SEUIL_PIVOT`
(§2.2) ; `select(-n)` conservé (§2.2) ; `dplyr::rename(poids = nb)` ajouté (§6.3).
Supprimés : `print("- Noombre ...")` (§5.14), l.537-540 (`sample_n(3000)`, `nb>5000` : §2.5).

### B10 — `df_v_admin_longs` — extraction l.555-559 (`fabrique_v_admin_longs`)
**Source :** v7.2 l.551-553. Écarts : `an` (25 en dur) → `AN_REF` ; nom → `df_v_admin_longs`.
**Chantier « habillage robuste » (§24.6), DÉCISION UTILISATEUR : `nbda` retiré du `distinct()`** (défaut trouvé en
revue clinique : NA durée + modes) — la photographie rétrécit, les variantes se cumulent entre valeurs de `nbda` ;
la jointure d'habillage porte 6 clés (`CLES_ADMIN_LONGS`). Seule modification de contenu d'une chaîne depuis la
règle d'or ; clé du magasin `10_references` (`CLES_ADMIN_LONGS`) : un magasin antérieur est en écart de lui-même.
Micro-lot « v_admin : périmètre de durée + pondération » (§24.11) : `dplyr::filter(duree%in%DUREE_LONGS)` ajouté (Q72
actée : la photographie des longs ne contient plus que les durées du périmètre catalogue 3-100, constante existante ; un
scénario long ne peut plus recevoir la durée d'un séjour court) ; `distinct(...)` → `summarise(n = n(), .by = ...)`
(Q70 actée : effectif par combinaison). Clés du magasin `10_references` complétées par `DUREE_LONGS`, `DUREE_COURTS`.

### B11 — `cma` dans `referentiels.R` l.32
`dplyr::filter(v2025>1)` → `dplyr::filter(!!dplyr::sym("v20" %+% ANSEQTA_REF)>1)` (§5.8) avec
`if(!exists("ANSEQTA_REF")) ANSEQTA_REF <- "25"` pour la compatibilité des scripts v7.

---

## 2. Blocs dbplyr nouveaux (exigés par le spec, pas de source v7)

Écrits dans le style des chaînes existantes, sur les tables produites par B1/B3.

| Bloc | v8 | Exigence | Description |
|------|----|----------|-------------|
| N1 `ref_nb_chroniques(an)` | extraction l.428-438 | §3.3d, §6.2 | `prep_data_<an>` (durée > `DUREE_MIN_REF`), `distinct(ident,cage,sexe)`, left_join du nb de DAS chroniques distincts par séjour (`prep_das_chro_<an>`), NA → 0, comptage par `(cage, sexe, nb_chro)`. |
| N2 `ref_substitution_imprecis(an, codes_imprecis)` | extraction l.444-462 | §7.5 | effectifs de **tous** les codes de `.diag` par `(cat, code, cage, sexe)`, seuil `nb >= SEUIL_REF_IMPRECIS`, jointure niveau (`anseqta`), puis **après collect** filtre sur les catégories contenant un code « sans précision » (évite une liste `IN` de plusieurs centaines de valeurs côté base) et colonne `imprecis`. |
| N3 `ref_paires_chroniques(an)` | extraction l.465-474 | §7.6 | auto-jointure de `prep_das_chro_<an>` distinct `(ident,cage,sexe,das)` sur `(ident,cage,sexe)`, `das_a < das_b`, comptage, seuil `nb >= SEUIL_REF_PAIRES`. |

---

## 3. Correspondance des corrections §5

| §5 | Correction | Où (v8) |
|----|-----------|---------|
| 1 | `sexe_ ==sexe_` → `sexe == sexe_` | `sample_das_long`, helpers l.280 ; tests « sexe respecté » (helpers + SQLite) |
| 2 | `age_` non défini → argument `age` ; aucune globale implicite (`refs`, tables en argument) ; `df_tmp_sav<<-` supprimé | `sample_das_long`, `sample_das_court`, `construire_refs` |
| 3 | bloc `df_res_epi_diabete_chu` au pipe cassé | B4 (version v7.1.2 valide, `mutate(sc=...)` supprimé) |
| 4 | `filter_chap` (1 caractère) → `dedup_categorie` (3 caractères + YAML) | helpers l.55-75 ; `filter_cat` (2 caractères, v7.1.2) également remplacé |
| 5 | `complications_diab` → `codes_diab` en argument | `get_codes_diabete_from_neo(…, codes_diab, …)` |
| 6 | `sample_age` par ligne, bornes semi-ouvertes (`[1-5[` → 1:4, `[80-[` → 80:`AGE_MAX_OUVERT`) | `sample_age_ligne`, `sample_age` (vapply, plus de consommateur dans le v8 depuis la suppression de la branche chir ambu, conservé et testé) ; tests 1000 tirages/classe + régression vectorisation |
| 7 | bloc v7.1.2 l.224-228 mort et cassé | **supprimé** (`niveau` ne servait qu'au filtre commenté l.134-136) |
| 8 | `filter(v2025 > 1)` en dur | B3, B8, N2 (`!!dplyr::sym("v20"%+% anseqta)`), B11 (`ANSEQTA_REF`) ; grep `v2025` : plus aucune occurrence hors commentaires |
| 9 | (a) `distinct(.keep_all=TRUE)` côté base → window `row_number` (B1) ; (b) `slice(1:2)` → `dplyr::slice_sample(n = NB_VARIANTES_ADMIN_COURTS)` sous le seed global (tirage l.79-83) ; tiebreak `das` dans B8 | B1, B8, section 6 |
| 10 | `neo_codes_diabete` défini dans `sample_das` | `referentiels.R` (définition unique) ; passé en argument `refs$neo_codes` |
| 11 | extension `.parquet` | `chemin_export()` tirage l.62 ; exports d'extraction nommés `<produit>.parquet` |
| 12 | `an` réassigné | plus aucune affectation de `an` ; `AN_REF`, `ANS_HISTORIQUE`, boucles `an_` |
| 13 | `PATH_PROJET` via `SCENARIOS_PMSI_PATH` avec défaut | config l.11-13 (et bootstrap des deux scripts) ; alias `path_projet` pour `referentiels.R` |
| 14 | `Noombre`, code commenté mort | supprimés ; v7.1.2 l.289-315 (liste de libellés) non repris |

---

## 4. Écarts hors liste §5 (à valider par le relecteur — chacun est réversible en une ligne)

Tous dans les **helpers purs** (§0.3 : « là où tu peux écrire du code neuf »), aucun dans une chaîne base.

- **H1 — `retro_code_diabete` : 5e caractère inversé dans utils.R l.338-340.** utils.R produisait
  `E11i → "E11"+comp+"8"` et `E11ni → "E11"+comp+"0"`, alors que `code_dnid_ins` (insulinotraité)
  = `E1120, E1130…` (5e caractère **0**) et `code_dnid` = `E1128…` (**8**) — cf. aussi les libellés
  v7.1.2 l.293-294. helpers l.89-94 : `E11i → …0`, `E11ni → …8`. Test : « rétro-codes E11 appartiennent
  aux listes code_dnid_ins / code_dnid ». Pour revenir à l'ancien comportement : échanger `"0"` et `"8"`.
- **H2 — filtre GHM en C (v7.1.2 l.132) : `substr(das,1,2)!="F10"`** compare 2 caractères à
  une chaîne de 3 → toujours vrai, F1x jamais exclu. Le spec (§6.2 « F10 sauf F17 ») décrit
  l'intention. helpers `filtre_das_ghm_c` l.194-199 (utilisé par la branche courts) : `substr(das,1,2)!="F1"`. Pour revenir : remettre `"F10"`.
- **H3 — `get_codes_diabete_from_neo` (utils.R l.361-377)** : pour une complication hors 2:6
  (ex. E10 comp "1", acidocétose) le `case_when` renvoyait `NA` qui était ajouté aux DAS. v8 :
  astérisque uniquement pour comp ∈ {2,…,6} (`CHEMINS_ASTERISQUES_DIABETE`). Strate `(diabete, cage)`
  vide dans `ref_comp_diabete` (ex. `[0-1[` × E11) : v7 échouait sur `sample(character(0))` ;
  v8 replie sur toutes les classes d'âge, puis sur comp "9".
- **H4 — ordre final des codes** : inchangé par rapport à v7.2 (astérisques, code diabète, I10,
  graine, tirés). Un `dedup_categorie` supplémentaire est appliqué **après** l'insertion des codes
  diabète (graine en tête) pour garantir §8.2 « aucun scénario avec deux codes de même catégorie »
  (v7.2 ne dédoublonnait pas après insertion, ex. astérisque N083 + N089 tiré).
- **H5 — `relationship = "many-to-many"`** ajouté aux deux `left_join(df_v_admin_*)` (post-collect,
  R) : dplyr ≥ 1.1 émet sinon un avertissement ; le comportement est identique.
- **H6 — colonnes de sortie enrichies** (R, post-tirage) : `poids`, `variante`, `nb_das`,
  `diabete_scenario` (néo-code effectif, DP compris), `hta_scenario` (courts), `graine` (longs),
  `source_ref` / `nb_cible` (courts). La colonne `diabete` des longs reste la valeur du pivot.
- **H7 — `dplyr::all_of` / `dplyr::desc`** namespacés (§1) : `all_of` est réexporté par dplyr, sans effet.

---

## 5. Code v7 volontairement non repris

| Source | Contenu | Raison |
|--------|---------|--------|
| v7.1.2 l.224-228 | forçage `niveau` cassé | §5.7 |
| v7.1.2 l.259-272 | **branche chirurgie ambulatoire** (durée 0, pivots avec `raac`/`cage2`, jointures `df_dp_das` et `df_ref_specialite`, sortie `scenarios_chir_ambu_v3_`) | **supprimée à la relecture** : partie obsolète, seul consommateur de `df_dp_das` (référentiel absent du dépôt). Retirés avec elle : le `stop()` sur `df_dp_das`, l'export `scenarios_chir_ambu_*`, ses lignes du rapport §9, et les constantes orphelines `GHM_CHIR_AMBU_LISTE`, `PIVOTS_CHIR_AMBU`, `DUREE_CHIR_AMBU`, `CMD_OBSTETRIQUE`, `FILE_VERSION_SPE`. Non touchés : `prep_data` (B1, colonnes `raac`/`cage2` inertes), `filtre_das_ghm_c` (utilisé par les courts), `sample_age` (helper testé). |
| v7.1.2 l.12-13 | chargement `df_ref_specialite` (`referentiel_spe_racine_30_2.xlsx`) | plus de consommateur : non chargé |
| v7.1.2 l.278-287 | second bloc chir ambu `duree<3` (`age2`), sortie `scenarios_chir_ambu_` | doublon hors §6.1 |
| v7.1.2 l.289-315 | libellés E11x en commentaires | §5.14 |
| v7.1.2 l.166-176, v7.2 l.424-434 | `filter_cat`, `filter_chap` | §5.4 |
| v7.2 l.13-14, 16-19 | `cma.csv` commenté ; `TYPEAUT_SC`/`TYPEAUT_SC_NEONAT` écrasés l.21 | mort |
| v7.2 l.512-516, 532, 557 | commentaires de volumétrie, `Noombre` | §5.14 (remplacés par des `print` et le rapport §9) |
| v7.2 l.537-540 | `sample_n(3000)` obstétrique + `nb>5000` | §2.5 |
| v7.2 l.546-547 | contrôle commenté | mort |
| v7.2 l.561-580 | « Séjours courts » v7.2 (appelle `prep_scenarios` inexistant, `nbda_sup=5`) | cassé ; la branche courts suit §6.2 / v7.1.2 |
| v7.2 l.585-757 | second `prep_data` (sans type_unite) | écrasé par le premier dans v7.2 lui-même |
| v7.2 l.763-843 | « Gériatrie, réan » : `df_das_ref` à `nb_das_sej`, `distinct_das` | expérimental, hors spec |
| v7.2 l.847-885 | « Tirage et randomness » (`df_stat`, `sample_vars`) | hors spec (§6.3 : habillage par `df_v_admin`) |
| v7.2 l.891-925 | « Autres variables » (`View()`, `hist()`) | exploration interactive |
| v7.2 l.930-934 | lecture parquet commentée | mort |
| utils.R l.21-191 | `prep_data(an,type_etbs)` ancien | **laissé en place** (masqué par le `prep_data` v8, toujours utilisé potentiellement par des scripts tiers) ; contient 6 `distinct(.keep_all)` hors périmètre v8 |
| utils.R l.336-382 | `retro_code_diabete`, `get_codes_diabete_from_neo` (globales) | laissés en place, **masqués** par les versions de helpers_v8.R (partie A) |

---

## 6. Fichiers annexes modifiés / créés

- `referentiels.R` : B11 ; `comp_sat_diab <- codes_comp_sat_diab` ; `neo_codes_diabete` (§5.10). Rien d'autre.
- `referentiels/exclusions_paires.yaml` : créé (§6.4), 4 paires évidentes, structure `- [A, B]`.
- `tests/test_helpers.R` : §8.1 + briefs industrialisation §8, conversion §7, mémoire, orchestration, chunking dynamique et aval production, finitions exploitation et campagnes, 303 assertions (`stopifnot`, sans testthat). Source `config_v8.R` puis `helpers_v8.R`. Repli arrow par paquet mock (section 11).
- `tests/test_chaines_sqlite.R` : les **scripts réels** (extraction puis tirage) sur SQLite **fichier**
  avec un faux paquet `pRatihque` (mock interdit pendant le tirage), 140 assertions : chaînes dbplyr
  (§5.9a, B1-10, refs, §7.5/§7.6), sessions multiples et résolution des besoins, cache des partiels,
  reprise, FORCER_REFS, garde-fou `partiels_meta`, tirage sans base, reprise des chunks, identité
  parquet, livrables, mode `catalogue_complet`. Ne valide PAS le dialecte ni les colonnes réelles.
- `RUN.md` : séquence opérationnelle et règles de cache (section 10).
- `utils.R`, `exclusions.R`, scripts v7 : inchangés.

---

## 7. Questions (doutes consignés, aucune action prise — §0.5)

- **Q1 — `df_dp_das` (RÉSOLUE à la relecture)** : il n'était défini nulle part et n'avait qu'un
  consommateur, la branche chirurgie ambulatoire. La branche est supprimée (section 5) ; plus aucune
  dépendance à `df_dp_das` ni à `df_ref_specialite`.
- **Q2 — `comp_sat_diab`** (v7.2 l.448) n'existe pas ; `referentiels.R` définit `codes_comp_sat_diab`
  (codes « satellites » du yaml). Alias ajouté sans toucher à la chaîne. Si une autre liste était visée,
  redéfinir l'alias.
- **Q3 — règle d'ordre §5.9a.** Le spec propose « garder le RUM du DP, sinon min(rum) ; pour .fixe :
  garder la ligne de rumdudp ». (a) Le RUM du DP (`rumdudp`) n'est connu qu'après la jointure `.fixe`,
  postérieure au `distinct` de `.um` : l'appliquer imposerait de réordonner les jointures (interdit §0.1).
  (b) L'existence d'une colonne `rum` dans `.um` n'est pas vérifiable hors base. v8 ordonne donc sur des
  colonnes **présentes dans le `select`** : `.um` → `mode_hospit` (HC avant HP ; les lignes restantes
  d'un même `(ident, type_unite)` ne diffèrent que par `finessgeo`, cas multi-sites ; depuis l'écart
  B1-10 cette étape est suivie de la réduction à une ligne par `ident`), `.fixe` →
  `ident` (plus petit séjour par patient × GHM ; `.fixe` étant à une ligne par séjour, « ligne de
  rumdudp » n'a pas d'objet), diabète → `diabete`. Si la base n'accepte pas les fonctions fenêtre
  (`ROW_NUMBER() OVER`), remplacer par l'ancien `distinct` (3 lignes × 3 branches, repérées `# §5.9a`).
- **Q4 — `raac`** (colonne désormais inerte, B1) : sélectionné dans `.fixe` pour `an > 22` (comme v7.1.2 sur 2025) ; `NA` pour
  `an <= 22`. Si la colonne existe aussi avant 2023, on peut la sélectionner dans ces branches.
- **Q5 — `type_unite`/`prep_sc` dans `PIVOTS_LONGS` (RÉSOLUE, 2e évolution)** : le grain de
  `prep_data` est réduit à une ligne par séjour (écart B1-10, unité la plus prioritaire selon
  `PRIORITE_TYPE_UNITE`). Un séjour multi-unités n'est plus compté qu'une fois dans le catalogue et
  le seuil ; `PIVOTS_LONGS` inchangés.
- **Q6 — graine à deux codes de même catégorie** (ex. `J440 J449`, `N185 N189`) : `prep_scenarios2`
  (v7.2, conservé) peut produire une telle graine ; `dedup_categorie` élimine alors le second code
  (§6.4 et §8.2 priment sur « graine jamais éliminée »). Si l'on préfère une graine de deux
  catégories distinctes, modifier le `slice(1:nb_assoc_das)` de B8 (R, post-collect).
- **Q7 — taille de la complétion longs** : `min(nbda, candidats)` DAS tirés **en plus** de la graine
  (v7.2 et §6.3 littéral) ; `nbda - K_GRAINE_LONGS` serait plus cohérent avec le nombre réel de DAS.
- **Q8 — DP diabète** : comme en v7.2, quand le DP est un code diabète, un code diabète rétro-codé est
  aussi inséré dans les DAS (`diabete_` recalculé depuis `diag`). Conservé tel quel.
- **Q9 — millésime unique `AN_REF = 26`** : v7.2 utilisait 26 pour le catalogue mais **25** pour
  `df_das_ref`, `df_res_epi_diabete_chu` et `df_v_admin` ; v7.1.2 utilisait 25 partout. v8 utilise
  `AN_REF` partout (§5.12). Si 2026 est incomplet à l'exécution, mettre `AN_REF <- 25L`.
- **Q10 — codes du yaml avec point** (`lire_codes_diabete` accepte `E11.20`) : `codes_astrisques_diabete`
  est utilisé tel quel dans les filtres base (v7 idem). Si le yaml contient des points, ces codes ne
  matchent pas les codes PMSI. Non modifié (hors §5). N2 normalise les codes de `cim_2024.xlsx`
  (`gsub(".", "")`), et suppose des colonnes `code` et `libelle` (`stopifnot`).
- **Q11 — jointure `.diag` sur `(ident, rum = rumdudp)`** (B2, B3, B4, v7 idem) : seuls les DAS du
  RUM du DP sont vus par les tables de référence. Comportement v7 conservé, signalé.
- **Q12 — `duree > 3`** (B2, B3 : `DUREE_MIN_REF = 3`, strict comme v7.2 l.445) alors que
  `DUREE_LONGS` commence à 3. Conservé tel quel.

---

## 8. Vérifications effectuées hors base

```
Rscript -e 'parse("extraction_associations_codes_v8.R")'        # syntaxe OK
Rscript -e 'for(f in c("config_v8.R","helpers_v8.R","extraction_associations_codes_v8.R","tirage_scenarios_v8.R")) parse(f)'
Rscript tests/test_helpers.R                                     # 303 assertions vertes (300 sans arrow : chemin (a) non testé)
R_LIBS_TEST=<lib avec dbplyr/DBI/RSQLite[/arrow]> Rscript tests/test_chaines_sqlite.R   # 140 assertions vertes (avec ou sans arrow)
grep -n 'filter_chap\|sexe_ ==sexe_\|v2025\|slice(1:2)\|<<-\|distinct(.*\.keep_all' config_v8.R helpers_v8.R extraction_associations_codes_v8.R tirage_scenarios_v8.R
grep -c 'pRatihque::' tirage_scenarios_v8.R                       # 0 attendu
#  -> uniquement des commentaires, plus l'unique distinct(.keep_all) HTA commenté « déterministe » (B1 #5)
```

Diff des blocs (à rejouer par le relecteur ; les scripts v7 ne sont plus dans l'arbre, ils sont
relus depuis le dernier commit les contenant, e9f70c7) :
```
git show e9f70c7:extraction_associations_codes_v7.2.R   | sed -n '24,275p'  > /tmp/b1_src.R
awk '/^prep_data<-function/{f=1} f{print} /^## ---- 3\. Tables/{exit}' extraction_associations_codes_v8.R | sed '$d' > /tmp/b1_v8.R
diff /tmp/b1_src.R /tmp/b1_v8.R          # attendu : exactement les 9 écarts de B1
git show e9f70c7:extraction_associations_codes_v7.2.R   | sed -n '278,327p' > /tmp/b8_src.R
awk '/^prep_scenarios2<-function/{f=1} f{print} f&&/^}/{exit}' extraction_associations_codes_v8.R > /tmp/b8_v8.R
diff /tmp/b8_src.R /tmp/b8_v8.R          # attendu : anseqta_de, §5.8, dplyr::all_of ×3, tiebreak das
git show e9f70c7:extraction_associations_codes_v7.1.2.R | sed -n '88,112p'  > /tmp/b3_src.R
awk '/^prep_das_chronique<-function/{f=1} f{print} f&&/^}/{exit}' extraction_associations_codes_v8.R > /tmp/b3_v8.R
diff /tmp/b3_src.R /tmp/b3_v8.R          # attendu : les écarts de B3
```

## 9. Points à surveiller à la première exécution en espace sécurisé

1. (Q1 résolue : plus de dépendance à `df_dp_das`.)
2. Q3 — support des fonctions fenêtre par la base (B1 : 9 lignes marquées `# §5.9a`, plus les blocs `# écart B1-10` qui utilisent `max() OVER (PARTITION BY ident)` et `ROW_NUMBER()`).
3. `raac` et `nbrum` dans `.fixe` (an > 22) : `raac` vient de v7.1.2, `nbrum` de v7.2, tous deux sur 2025. `raac` est inerte mais toujours sélectionné : si la colonne manquait, retirer `,raac` du `select` (B1 #6) et le `mutate(raac = NA)` (B1 #7).
4. Volume du tirage longs : piloté par `MODE_SELECTION` / `BUDGET_TOTAL_LONGS` (section 10) ;
   `NB_VARIANTES_ADMIN_LONGS` limite éventuellement l'habillage admin (v7.2 gardait toutes les variantes).
5. Colonnes `code`/`libelle` de `cim_2024.xlsx` (N2, `stopifnot`).

---

## 10. Chantier « industrialisation » (scission en quatre fichiers)

Point de départ : v8 mono-fichier avec l'écart B1-10 (commit `c4bd020`). Règle d'or §0
inchangée : les chaînes dbplyr sont **déplacées en blocs entiers, jamais modifiées** (diff
vide bloc à bloc, commandes en 10.3) ; les `compute(temporary = TRUE)` restent temporaires.

### 10.1 Mapping ancien -> nouveau

| v8 mono-fichier (c4bd020) | Nouveau | Notes |
|---|---|---|
| section 0 Config (l.21-118) | `config_v8.R` | + bloc PROFIL, surcharges, dérivés, `valeurs_effectives_config()` |
| section 1 Sources et connexion (l.119-136) | extraction section 0 (l.21-40) ; tirage section 0 (l.13-29) | tirage : sans `conn`, `referentiels.R` sourcé avec ses deux appels base gardés par `exists("conn")` |
| (nouveau) | extraction section 1 « Résolution des besoins » (l.42-59) | `resoudre_besoins()`, `imprimer_plan()`, garde-fou `partiels_meta.yaml` |
| section 2 prep_data (l.137-425) | extraction section 2 (l.61-348) | bloc déplacé, diff vide |
| section 3 défs 3a-3e (l.426-552) | extraction section 3 (l.350-475) | bloc déplacé, diff vide |
| section 3f exécution (l.553-570) | extraction section 5a-5b (l.529-585) | `prep_data` pour `plan$annees_a_preparer` seulement ; refs via `FABRIQUES_REFS`, chacune sautée si son parquet existe ; pénalisation .9 déplacée côté tirage |
| section 4 Helpers purs (l.571-928) | `helpers_v8.R` partie A (l.14-366) | bloc déplacé, diff vide (hors ligne vide finale) |
| (nouveau) | `helpers_v8.R` partie B (l.368-fin) | `pmap_chunks`, sélection (`selection_catalogue_complet`, `selection_quota_dp`, `repartir_equitable`, `tirer_avec_remise`, `effectifs_selection`), résolution des besoins, méta/apports des partiels, `penaliser_comp_diabete`, `fichiers_manquants`, `verifier_meta_tirage`, livrables (`libelles_cim`, `echantillonner_revue`, `formater_revue`, `top_das_par_cmd`) |
| section 5 (REFS) (l.929-939) | tirage l.54-57 | |
| section 6 Séjours courts (l.941-969) | chaînes `df_cases_courts`, `df_v_admin_courts` -> extraction `fabrique_pivots_courts`, `fabrique_v_admin_courts` (l.543-553, diff vide, indentation +2) ; tirage section 2 (l.66-94) | tirage par `pmap_chunks`, habillage sous seed dédié |
| section 7 prep_scenarios2 (l.976-1025) | extraction section 4 (l.477-527) | bloc déplacé, diff vide |
| section 7 `construire_catalogue_longs` (l.1029-1041) | extraction 5c (l.588-618) | enrobage R : partiels (checkpoint), instrumentation ; la chaîne `prep_scenarios2` et la summarise d'agrégation inchangées |
| section 7 seuil (l.1046-1050) | extraction section 6 (l.625-629) | identique, renommé |
| section 7 tirage longs + `df_v_admin_longs` (l.1054-1077) | chaîne -> extraction `fabrique_v_admin_longs` (l.555-559, diff vide) ; tirage section 3 (l.96-173) | sélection figée + chunks |
| section 8 Exports (l.1083-1098) | extraction section 6 ; tirage sections 2-3 | voir 10.4 |
| section 9 Rapport (l.1100-fin) | tirage section 4 (l.175-fin) | + meta.yaml en tête, top 30 DAS par CMD, table diag2 × type_unite, `echantillon_revue.csv` |

### 10.2 Renommages et noms uniques
- `df_catalogue_brut` -> `df_prep_scenarios` ; `df_catalogue_longs` -> `df_prep_scenarios_seuil` (extraction).
- Tirage : un seul nom `df_scenarios` par branche (courts puis longs), écrasé ; `df_tirage` pour le résultat brut des chunks ;
  `suppressWarnings(rm(df_scenarios, df_tirage))` en tête de chaque branche ; `write_parquet` immédiatement après création ;
  `rm()` + `gc()` après le calcul des petits agrégats du rapport (jamais deux branches vivantes).
- Noms de fichiers de tirage inchangés : `scenarios_courts_v8_<date>.parquet`, `scenarios_longs_tirage_v8_<date>.parquet`,
  `rapport_v8_<date>.txt`. `scenarios_longs_catalogue_v8_<date>.parquet` devient `catalogue_longs_seuil.parquet`
  (+ `_meta.yaml`) ; les référentiels §7.5/§7.6 deviennent `referentiel_substitution_imprecis.parquet` /
  `referentiel_paires_chroniques.parquet` (sans date : ce sont des produits cachés par existence).

### 10.3 Blocs base déplacés — diff vide attendu
```
OLD=$(mktemp); git show c4bd020:extraction_associations_codes_v8.R > $OLD ; NEW=extraction_associations_codes_v8.R
diff <(awk '/^## ---- 2\. prep_data/{f=1} /^## ---- 3\. Tables/{f=0} f' $OLD) <(awk '/^## ---- 2\. prep_data/{f=1} /^## ---- 3\. Tables/{f=0} f' $NEW)
diff <(awk '/^## ---- 3\. Tables/{f=1} /^# 3f\. Exécution/{f=0} f' $OLD) <(awk '/^## ---- 3\. Tables/{f=1} /^## ---- 4\. prep_scenarios2/{f=0} f' $NEW)
diff <(awk '/^#----------------------------- Prépa DAS/{f=1} /^# Catalogue : agrégation/{f=0} f' $OLD) <(awk '/^#----------------------------- Prépa DAS/{f=1} /^## ---- 5\. Exécution/{f=0} f' $NEW)
for v in df_cases_courts df_v_admin_courts df_v_admin_longs; do
  diff <(awk -v v="^$v <- " '$0 ~ v {f=1} f{print} f&&/dplyr::collect\(\)/{exit}' $OLD) <(awk -v v="^  $v <- " '$0 ~ v {f=1} f{sub(/^  /,""); print} f&&/dplyr::collect\(\)/{exit}' $NEW)
done
diff <(awk '/^## ---- 4\. Helpers purs/{f=1;c=0} f{c++; if(c>5) print} /^## ---- 5\. Branche/{exit}' $OLD | sed '$d') <(awk '/^## ---- A\. Helpers de tirage/{f=1;next} /^## ---- B\. Industrialisation/{exit} f' helpers_v8.R | sed '$d')
```
Résultat au moment de la livraison : tous vides (helpers : une ligne vide finale près).
Seules retouches hors chaînes : `prep_das_chronique` inchangé ; `referentiels.R` : `if(exists("conn"))`
devant `copy_to(...)` et devant `cma <- ...` (les chaînes elles-mêmes ne changent pas).

### 10.4 Config nouvelle (config_v8.R)
| Constante | Rôle |
|---|---|
| `PROFIL` (`SCENARIOS_PMSI_PROFIL`, défaut `diagnostic`) | sélectionne le bloc PROFIL : `ANS_HISTORIQUE`, `TYPES_ETBS_LONGS`, `MODE_SELECTION`, `BUDGET_TOTAL_LONGS`, `CHUNK_SIZE`, `EXPORTS_DIR` ; chaque valeur surchargeable après le bloc |
| `MODE_SELECTION` | `quota_dp` (diagnostic) / `catalogue_complet` (production) |
| `BUDGET_TOTAL_LONGS` | 1 000 (diagnostic) / 10 000 000 (production) |
| `QUOTA_MIN_PAR_UNITE` = 5 | plancher par `type_unite` en mode `quota_dp` |
| `CHUNK_SIZE` | 200 / 2 000 ; `GARDER_CHUNKS` = TRUE |
| `EXPORTS_DIR` | `results/exports_diagnostic/` ou `results/exports/` ; `CHUNKS_DIR` = `EXPORTS_DIR/chunks/` |
| `PARTIELS_DIR` = `results/partiels/` | partagé entre profils |
| `FORCER_REFS` = FALSE | TRUE : recalcul des refs malgré leur existence |
| `SCENARIOS_PMSI_SURCHARGE` | fichier R optionnel évalué après le bloc PROFIL (paliers, tests) |
| `NOMS_REFS`, `REFS_CHRONIQUES`, `VERSION_SCRIPT`, `NOMS_CONFIG_META`, `valeurs_effectives_config()` | produits de référence, méta |
Supprimés : `NB_TIRAGES_LONGS` (remplacé par `NB_VARIANTES` calculé en mode `catalogue_complet`,
1 en mode `quota_dp`) et `MAX_SCENARIOS_LONGS` (remplacé par `MODE_SELECTION`/`BUDGET_TOTAL_LONGS`).
`MODE_REPRISE` n'existait pas.

### 10.5 Résolution des besoins et cache
`resoudre_besoins()` (pure, testée) calcule : `iterations_manquantes` = (etbs, an) sans
`PARTIELS_DIR/catalogue_partiel_<etbs>_<an>.parquet` (`<etbs>` = `etbs_label()`, ex. `CHRU`) ;
`refs_manquantes` = `NOMS_REFS` sans parquet dans `EXPORTS_DIR` (ou toutes si `FORCER_REFS`) ;
`annees_a_preparer` = années des itérations manquantes ∪ {`AN_REF`} si une ref manque ;
`prep_das_chronique` requis si une `REFS_CHRONIQUES` manque. `prep_data(an)` n'est appelée que
pour `annees_a_preparer` ; tout-à-jour -> message et passage direct à l'agrégation. Les tables
temporaires ne sont consommées que par des produits dont l'absence a déclenché leur création
(vérifié par le test : session 2 ne crée que `prep_data_20`, session 3 aucune table).
`partiels_meta.yaml` : K différent -> `stop()` ; `NBDA_MAX`/`DUREE_LONGS`/`PIVOTS_LONGS`/
`VERSION_SCRIPT` différents -> avertissement (rendus bloquants sauf `VERSION_SCRIPT` par les finitions, section 11).
`diagnostic_apports.csv` : une ligne par itération dans l'ordre d'exécution (statut `calculé`/`relu`).

### 10.6 Tirage
Sélection figée sous seed avant le premier chunk : `selection_longs.parquet` (quota_dp) ou
`NB_VARIANTES` dans `meta_tirage.yaml` (catalogue_complet) ; `verifier_meta_tirage()` refuse de
reprendre des chunks tirés avec d'autres paramètres (`MODE_SELECTION`, `BUDGET_TOTAL_LONGS`,
`QUOTA_MIN_PAR_UNITE`, `CHUNK_SIZE`, `SEED`, `nrow_catalogue`). `pmap_chunks` : seed par chunk
(`seed_base + i`, `seed_base` = `SEED` pour les courts, `SEED + 1e5` pour les longs), chunk présent
sauté. Habillage admin et échantillons de revue sous seeds dédiés (`SEED + 1e6 …`), pour que la
reprise reste bit à bit identique. Ordre v7.2 conservé dans `sample_das_*`.

### 10.7 Questions (industrialisation)
- **Q13 — refs propres au profil (TRAITÉE, finitions)** : `EXPORTS_DIR` distincts ⇒ les 9 refs sont
  recalculées une fois par profil. Copier les parquets `ref_*`, `pivots_courts`, `v_admin_*`, `referentiel_*`
  de `exports_diagnostic/` vers `exports/` évite la requête, **si et seulement si** `AN_REF`, `SEUIL_REF_DAS`,
  `SEUIL_REF_IMPRECIS` et `SEUIL_REF_PAIRES` sont identiques entre les deux profils ; sinon
  `FORCER_REFS <- TRUE` et recalcul. Règle reportée dans RUN.md (étape 3.1).
- **Q14 — `quota_dp` avec remise** : le brief impose le tirage avec remise ; pour des DP à gros catalogue
  cela produit des doublons de pivots (complétions différentes par le seed). Sans remise quand
  `nrow >= quota` serait plus divers ; non fait.
- **Q15 — `partiels_meta` (SOLDÉE, finitions)** : `NBDA_MAX`, `DUREE_LONGS`, `PIVOTS_LONGS` sont désormais
  bloquants au même titre que `K_GRAINE_LONGS` (`CLES_PARTIELS_BLOQUANTES`, helpers l.522) ; seule
  `VERSION_SCRIPT` reste en avertissement (`CLES_PARTIELS_AVERTISSEMENT`, l.523).
- **Q16 — `top_das_par_cmd` et `echantillon_revue`** portent sur les scénarios habillés (après
  habillage admin), donc pondérés par le nombre de variantes admin. Mesure indicative.

---

## 11. Finitions avant espace sécurisé (relecture)

Aucun changement fonctionnel des scripts de production ; aucune chaîne base touchée.

1. **Repli arrow dans les tests** (`tests/test_chaines_sqlite.R`, `tests/test_helpers.R`) : si
   `requireNamespace("arrow")` échoue, un paquet mock `arrow` est construit et installé à la volée
   dans `tempdir()` (même mécanique que le mock `pRatihque`), exposant `write_parquet = saveRDS`
   et `read_parquet = readRDS`, puis placé en tête de `.libPaths()`. Limite documentée en
   commentaire : les fichiers du mock sont des RDS nommés `.parquet`, valables parce que relus par
   le même mock. Les scripts de production continuent d'exiger le vrai arrow. L'ancien
   `stop("Paquet manquant : arrow")` et le repli `ecrire/lire` de test_helpers.R sont retirés.
   Les deux suites ont été lancées AVEC arrow (`R_LIBS_TEST` = bibliothèque contenant arrow) et
   SANS arrow (`R_LIBS_TEST` = bibliothèque ne contenant que dbplyr/DBI/RSQLite et leurs
   dépendances) : 150 et 55 assertions vertes dans les quatre cas ; la ligne finale du test SQLite
   indique `arrow = mock RDS` ou `arrow = réel`.
2. **`verifier_partiels_meta` bloquant** (helpers l.517-547) : `NBDA_MAX`, `DUREE_LONGS`,
   `PIVOTS_LONGS` promus bloquants (`stop()` demandant de vider `PARTIELS_DIR`, toutes les clés
   divergentes listées dans le message) au même titre que `K_GRAINE_LONGS` ; `VERSION_SCRIPT` reste
   en avertissement. Motif : ces paramètres agissent en amont de l'écriture des partiels (filtres
   des séjours, grain des comptes). Tests : un cas bloquant par clé promue, un cas multi-clés, le
   cas `VERSION_SCRIPT` non bloquant. RUN.md (règles de cache) mis à jour. Q15 soldée.
3. **RUN.md, étape 3.1** : condition de validité de la copie des refs diagnostic → production
   (`AN_REF`, `SEUIL_REF_DAS`, `SEUIL_REF_IMPRECIS`, `SEUIL_REF_PAIRES` identiques, sinon
   `FORCER_REFS <- TRUE`). Q13 traitée.

---

## 12. Chantier « conversion E669 -> E660 »

**Doctrine et périmètre.** Les codes E669x (obésité/surpoids « sans précision ») de la base
nationale sont tenus pour des erreurs de codage et convertis en E660x (« dus à un excès
calorique ») sur toutes les surfaces : diag2 (DP/DR pivot), graines, DAS de complétion,
référentiels. Périmètre STRICT `^E669` ; E661, E662, E668 intacts. Toggle `CONVERSION_E669`
(config l.102, TRUE dans les deux profils), `BARE_E669_DEFAUT = "0"` (l.103) ; les deux sont
écrits dans les meta.yaml (`NOMS_CONFIG_META`).

**Zéro écart chaîne base.** Conversion entièrement post-collect, côté R : dans les fabriques de
refs (extraction l.580-642, chaque fabrique = chaîne verbatim puis `if(!CONVERSION_E669) return`)
et sur le catalogue agrégé (extraction 5d, l.692-709). Les diffs bloc à bloc de la section 10.3
restent vides.

**Règles (helpers section C, l.635-834, tous purs et testés).**
- `convertir_e669` : E669 à suffixe → E660 + suffixe conservé (E6692 → E6602, E66920 → E66020),
  jamais re-tiré ; E669 nu inchangé à ce niveau ; NA-sûre ; tout autre code intact.
- `distribution_e660` : table (cage, sexe, code, n, part) par strate + lignes globales
  (cage = sexe = NA), calculée UNE fois par exécution sur les comptes BRUTS de `ref_das_chronique`
  (avant sa propre conversion) et exportée comme ref `distribution_e660.parquet`
  (ajoutée à `NOMS_REFS`, en 2e position après `ref_das_chronique`, et à `REFS_CHRONIQUES`).
- `repartir_e669_nu` : cascade strate (cage, sexe) → globale → `"E660" + BARE_E669_DEFAUT`,
  répartition d'effectifs aux plus forts restes (`repartir_proportionnel`, sum(n) conservé
  exactement, aucun aléa).
- `convertir_e669_comptes` : conversion → répartition du nu → ré-agrégation sum(col_n) par
  (cols_strate, col_code), schéma préservé.
- `convertir_e669_combo` (graines) : conversion de chaque code, nu réparti par la même cascade
  (ligne éclatée), codes re-triés en ordre C (comme `arrange(das)` de prep_scenarios2) et
  dédoublonnés, ré-agrégation.
- `convertir_e669_distinct` (v_admin, sans effectif) : nu remplacé par chaque classe de la cascade.
- Mesure : `compter_e669`, `effectifs_e660`, `impact_conversion_catalogue`, `impact_niveau_cma`.

**Ordre impératif partout : conversion → ré-agrégation → seuil.**

| Surface | Application | Note |
|---|---|---|
| catalogue longs | 5d : diag2 (`comptes`, strate = autres pivots + graine) puis graines (`combo`, strate = pivots), sum(n), PUIS seuil (section 6) | partiels relus en codes BRUTS |
| pivots_courts | conversion diag2 + ré-agrégation sum(nb) sur le collecté | **seuil déjà appliqué EN BASE** par la chaîne v7.1.2 (non modifiée) : pas de re-seuil possible ; perte conservatrice, les classes E669 sous le seuil individuellement ne sont jamais vues |
| ref_das_chronique | diag2 puis das (`comptes`, strate incl. niveau/type_liste/caract) ; `distribution_e660` calculée AVANT | niveau/type_liste/caract conservés comme attributs du code brut (Q18) |
| ref_das_aigu | diag2 puis das (`comptes`, strate mode_hospit, sexe, cage, racine, ghm2) | |
| ref_nb_chroniques, ref_comp_diabete | intacts (aucun code E66) | |
| referentiel_paires_chroniques | das_a puis das_b, `das_a < das_b` ré-imposé (`pmin`/`pmax`), paires identiques retirées, ré-agrégation, seuil `>= SEUIL_REF_PAIRES` | |
| referentiel_substitution_imprecis | conversion sur `code` (strate cat, cage, sexe, niveau), `imprecis` recalculé ; E669 retiré de la détection des codes imprécis (`codes_imprecis_extraction`), aussi côté tirage quand le meta porte `CONVERSION_E669: TRUE` | |
| v_admin_courts / v_admin_longs | `convertir_e669_distinct` sur diag2, `distinct()` | |
| tirage | aucune conversion ; contrôle : `^E669` résiduels comptés (diag2, graine, DAS) → anomalie si > 0 quand le meta porte TRUE ; effectifs E660x par classe au rapport | |

**Cache des partiels.** Les partiels restent en codes bruts ; la conversion n'est PAS une clé
de `verifier_partiels_meta` (commentaire helpers section C, config, RUN.md). Basculer le toggle
n'invalide pas `PARTIELS_DIR` mais impose `FORCER_REFS` et le vidage des chunks du tirage.

**Mesure d'impact (rapport d'extraction `rapport_extraction_v8_<date>.txt`, section 3).**
Distribution E660x de référence ; effectif E669 converti (diag2 / graine, suffixé / nu) ;
sum(n) avant/après (conservé) ; lignes fusionnées ; profils (pivots) > seuil avant / après,
ENTRÉS par fusion (clés > seuil après sans clé > seuil avant, clés avant exprimées avec diag2
converti par suffixe) et sortis — **écart de volumétrie assumé par doctrine** ; conversions
changeant le niveau CMA (niveau observé par code dans `ref_das_chronique` brute ; « non mesuré »
si la ref a été relue déjà convertie). Résumé (`conversion_e669_lignes_fusionnees`,
`conversion_e669_profils_entres`) dans `catalogue_longs_seuil_meta.yaml`.

**Tests.** test_helpers.R : 31 assertions (convertir_e669, repartir_proportionnel,
distribution/classes, repartir_e669_nu avec proportionnalité exacte et cascade, comptes, combo
avec tri/éclatement/totaux, distinct, compteurs, impact). test_chaines_sqlite.R : pool enrichi
(E6690, E6602, E6600, E669 nu, DP E6690), aucun ^E669 dans catalogue/refs/sorties tirage, sum(n)
conservée, fixture de fusion sous-seuil → au-dessus (GHM 88M991, DP E6690 + E6600, n = 1 + 1 > 1),
toggle FALSE dans un projet dédié (E669 présents, fusion absente), partiels bruts identiques dans
les deux cas.

### 12.1 Questions
- **Q17 — pivots courts** : le seuil `nb > SEUIL_PIVOT` est dans la chaîne v7.1.2 (en base).
  Pour un seuil après conversion, il faudrait déplacer le filtre post-collect (modification de
  chaîne, interdite). Perte conservatrice consignée ; non fait.
- **Q18 — attributs de code après conversion** : dans `ref_das_chronique` et
  `referentiel_substitution_imprecis`, `niveau` (et type_liste/caract) restent ceux du code brut
  E669x, portés par la strate ; une même clé (diag2, das, sexe, cage) peut donc apparaître avec
  deux niveaux. Sans effet sur le tirage (`prep_ref_chronique` somme par diag2/das/sexe/cage).
  Alternative : réassigner les attributs de la cible E660x observée.
- **Q19 — distribution unique** : la cascade utilise la distribution E660x de `ref_das_chronique`
  (DAS chroniques des séjours longs, AN_REF) pour toutes les surfaces, y compris diag2 et le
  catalogue multi-années. Choix de simplicité (une distribution par exécution, §2c du brief).
- **Q20 — partiels d'un run antérieur** : un `distribution_e660.parquet` absent d'un `EXPORTS_DIR`
  ancien force le recalcul de `ref_das_chronique` (résolution des besoins) : une requête base
  supplémentaire au premier lancement après ce chantier.

---

## 13. Chantier « mémoire 15 GiB »

Plateforme sécurisée limitée à 15 GiB. Doctrine : ne collecter que des agrégats, le plus tard
possible, libérer immédiatement ; le niveau séjour ne quitte JAMAIS la base (tables temporaires
autorisées, parquet interdit pour ce grain). Un run est en cours avec des partiels déjà écrits :
les correctifs ne changent pas le contenu des partiels (preuve d'équivalence P1.5), qui restent
valides et mélangeables.

### 13.1 Écart P1 — `prep_scenarios2` : top-k en base, table temporaire unique, collect minimal
Premier écart de chaîne base depuis B1-10, autorisé nominativement. La chaîne jusqu'au
`left_join(mco_diag_niveau)` inclus est **inchangée**. Avant (v7.2 l.305-322, v8 jusqu'au
commit `4d07aaf`) / après (extraction l.513-520) :

```
AVANT
    dplyr::collect() -> df_das
  df_das |> 
    dplyr::mutate(niveau = ifelse(is.na(niveau),"0",niveau)) |> 
    dplyr::mutate(nb_das = dplyr::n(),.by= dplyr::all_of(c(pivots,"das"))) -> df_das
  df_das |> 
    dplyr::arrange(ident,dplyr::desc(niveau),dplyr::desc(nb_das),das) |>
    dplyr::group_by(ident) |> 
    dplyr::slice(1:nb_assoc_das) -> df_das
  df_das |> 
    dplyr::group_by_at(c("ident",pivots)) |> 
    dplyr::arrange(das) |> 
    dplyr::summarise(diagnostic_associes = paste0(das,collapse = " "),.groups="drop") |> 
    dplyr::ungroup() |> 
    dplyr::summarise(n = dplyr::n(),.by=dplyr::all_of(c(pivots,"diagnostic_associes"))) -> df_cases

APRÈS (en base)
    dplyr::mutate(niveau = ifelse(is.na(niveau), "0", niveau)) |>
    dplyr::mutate(nb_das = dplyr::n(), .by = dplyr::all_of(c(pivots, "das"))) |>      # COUNT() OVER (PARTITION BY pivots, das)
    dplyr::group_by(ident) |>
    dbplyr::window_order(desc(niveau), desc(nb_das), das) |>                           # = arrange(ident, desc(niveau), desc(nb_das), das)
    dplyr::filter(dplyr::row_number() <= nb_assoc_das) |>                             # = slice(1:k) ; ROW_NUMBER() OVER
    dplyr::ungroup() |>
    dplyr::select(dplyr::all_of(c("ident", pivots, "das"))) |>
    dplyr::compute("prep_topk_tmp", temporary = TRUE, overwrite = TRUE)
APRÈS (en R, extraction l.526-545) : collect depuis prep_topk_tmp — par morceaux de cage
  (COLLECT_PAR_MORCEAUX, config l.107, défaut TRUE : un collect par modalité, filtre en lecture
  seule sur la table figée, chaque morceau collapsé puis libéré, df_cases partiels concaténés) ou
  collect unique (FALSE) — puis collapse_graine() (helpers l.846-872) : k = 2 vectorisé
  (arrange(ident, das), !duplicated, match, paste), sinon repli générique summarise + paste0.
```
- Les fenêtres (`COUNT OVER`, `ROW_NUMBER OVER`) sont celles déjà validées par `prep_data` sur la
  base de production. `desc` non namespacé dans `window_order` : dbplyr 2.5 échoue à traduire
  `dplyr::desc(...)` (test SQLite) ; `desc` est la forme documentée.
- `prep_topk_tmp` : UN SEUL nom, écrasé à chaque itération (`overwrite = TRUE`), jamais
  d'empilement ; temporaire de session, pas de DROP nécessaire ; jamais de parquet pour ce grain.
- Signature : `+ collect_par_morceaux = TRUE, noter = NULL` (fonction d'instrumentation optionnelle).
- Collapse par séjour sain en mode morceaux : un ident a une seule cage (cage est un pivot), le
  morcelage ne coupe jamais un séjour (assertion « invariant morceaux » du test SQLite).
- `gc()` après chaque morceau et chaque itération ; intermédiaires libérés sitôt df_cases construit.
- **Preuve d'équivalence (test_chaines_sqlite.R)** : ancienne version conservée en fonction privée
  datée `prep_scenarios2_ancien_20260912` ; sur les fixtures, `nouvelle == ancienne` (mêmes lignes,
  ordre indifférent) pour (CHR/U, 26, k=2), (CH, 17, k=2), (CHR/U, 26, k=3), morceaux TRUE et FALSE,
  et `partiel écrit par le run == ancienne`. Les partiels antérieurs au chantier restent valides.

### 13.2 P2 — boucle sans accumulateur, recouvrement, catalogue final en deux étages
- `construire_catalogue_longs` (extraction l.696-727) ne maintient plus de `df_cases` cumulé :
  calcule/relit, écrit, imprime les stats DU PARTIEL SEUL (`apports_partiel`, helpers l.550 :
  nb_lignes_partiel, sum_n_partiel = séjours éligibles, nb_diag2_partiel, nb_diag2_nouveaux —
  seul cumul conservé : le set des diag2 vus), libère. `diagnostic_apports.csv` perd les colonnes
  `nb_lignes_cumul` / `nb_diag2_cumul` (sans sens sans accumulateur). `apports_iteration` supprimé.
- **Recouvrement** (`PAIRES_RECOUVREMENT`, config l.111, défaut `list(c("CHR/U", 24, 25))` ;
  `mesurer_recouvrement` extraction l.730-749 ; `recouvrement_partiels` helpers l.959) : pour
  chaque paire (etbs, anA, anB) dont les deux partiels existent, relecture des DEUX partiels
  seulement : combinaisons (nb_A, nb_B, nb_communes, part des combinaisons de B déjà vues en A,
  part des séjours de B), même chose au niveau pivots, diag2 nouveaux, séjours uniques nouveaux ;
  `recouvrement.csv` + impression lisible ; partiel manquant -> ligne « non calculable ».
- **Catalogue final** (extraction l.752-801), construit UNE FOIS après la boucle, hors RAM R :
  Étage 1 : `agreger_partiels(fichiers, PIVOTS_LONGS_SEUIL, "n")` -> conversion E669 des comptes
  pivots -> seuil > SEUIL_PIVOT -> pivots retenus (convertis). Étage 2 : `cles_brutes_retenues`
  (helpers l.917 : identité ; E669 suffixé -> sa cible ; E669 nu -> retenu si AU MOINS une cible
  de la cascade est retenue) -> `agreger_partiels(..., filtre_cles = clés brutes)` (semi-jointure)
  -> pipeline existant `convertir_e669_comptes` + `convertir_e669_combo` -> ré-agrégation ->
  **seuil re-appliqué exactement** (l'étage 2 sur-matérialise les autres cibles des E669 nus ;
  le seuil final fait foi ; ordre conversion -> ré-agrégation -> seuil et fusions sous-seuil
  préservés). Preuve : test SQLite « catalogue deux étages == ancien flux » (conversion TRUE avec
  la fixture de fusion E669, et FALSE).
- `agreger_partiels` (helpers l.902) : (a) `arrow::open_dataset` + dplyr (production, mémoire
  bornée par arrow ; repli automatique sur (b) en cas d'échec avec avertissement) ; (b) pur R
  incrémental, un partiel à la fois, fusion successive (référence sémantique ; utilisé quand arrow
  est le mock des tests). Sélection auto : (a) si `open_dataset` est exporté par arrow. Tests :
  (b) == bind_rows + summarise global, avec et sans filtre ; (a) == (b) quand arrow est réel.
- Mesure d'impact E669 recalculée sur les tables PIVOT des deux étages (`impact_conversion_pivots`,
  helpers l.944 ; `effectif_e669_combos` sur l'étage 2 borné) ; plus jamais de copie `avant` du
  catalogue complet. `df_prep_scenarios` (brut intégral) disparaît du flux.

### 13.3 P3 — libération et instrumentation
- Boucle des refs : `rm(df_ref); gc()` après chaque écriture (déjà) + mesure mémoire ; aucune ref
  n'est liée à une variable globale après sa fabrique (test « P3 : aucun objet ref ni cache brut
  vivant »).
- `CACHE_E669` : `brute` purgé dans la fabrique `distribution_e660` sitôt la distribution et
  l'impact niveau CMA calculés (l'impact, petit, est conservé dans le cache) ; purge de sécurité
  après la boucle des refs (l.689).
- `mesurer_memoire` (helpers l.978) : étiquette, horodatage, taille de l'objet (Mo), mémoire
  utilisée et pic gc() depuis la mesure précédente (Go, `gc(reset = TRUE)`, dernière colonne
  « max used (Mb) » — la colonne « limit » présente sur certains R décale les indices), alerte si
  pic > SEUIL_ALERTE_GO (config l.108, défaut 10) : avertissement visible + colonne `alerte`.
  Journal accumulé dans `MEMOIRE_ENV` (extraction l.570-574, `noter_memoire`, pas de `<<-`) après
  chaque morceau, partiel, ref, étage du catalogue ; exporté en `diagnostic_memoire.csv` et repris
  en section 6 du rapport d'extraction. Livrable de calibration de la passe diagnostic.
- `v_admin_longs` : inchangé sur le fond (grain en arbitrage), écrit puis libéré, taille mesurée.

### 13.4 Questions
- **Q21 — dialecte `window_order`** : validé sur SQLite ; en production, `ROW_NUMBER() OVER
  (PARTITION BY ident ORDER BY ...)` et `COUNT(*) OVER (PARTITION BY ...)` sont ceux de
  `prep_data`. Si la base refuse `desc` sur `niveau` (type texte), le tri reste celui de
  l'ancienne version R (desc sur caractère).
- **Q22 — NULLs dans `ORDER BY das`** : un séjour sans DAS a une seule ligne (das NULL) : l'ordre
  des NULL n'a pas d'incidence ; la graine vaut "NA" comme avant (paste). Conservé tel quel.
- **Q23 — morcelage par cage** : 12 morceaux par itération ; si un morceau reste trop gros, la
  clé de morcelage pourrait être (cage, sexe) — même invariant (un ident, une strate).
- **Q24 — `PAIRES_RECOUVREMENT`** par défaut (CHR/U 24 -> 25) : à étendre selon les partiels
  disponibles ; le recouvrement pivots ignore `nbda` ? Non : il utilise `PIVOTS_LONGS` complets
  (nbda inclus), comme les combinaisons.

---

## 14. Chantier « orchestration par étapes »

Pur ré-enrobage : mêmes calculs, mêmes fichiers, mêmes noms d'exports ; aucune chaîne base
modifiée (diffs vides, commandes en 14.3). Les deux scripts d'entrée n'appellent plus que des
étapes ; `RUN.Rmd` appelle une étape par chunk.

### 14.1 Nouveau fichier `etapes_v8.R` — mapping ancien -> nouveau

| Ancien (extraction c2a7e0a / tirage c2a7e0a) | Nouveau (`etapes_v8.R`) | Contenu |
|---|---|---|
| extraction section 2 (`prep_data`, l.61-348) | l.23-310, bloc déplacé | diff vide |
| extraction section 3 (refs 3a-3e, l.350-475) | l.312-437, bloc déplacé | diff vide |
| extraction section 4 (`prep_scenarios2`, l.477-547) | l.439-509, bloc déplacé | diff vide (ligne vide finale près) |
| extraction 5b : `CACHE_E669`, `MEMOIRE_ENV`, `noter_memoire`, `purger_cache_e669`, `charger_dist_e660`, `ref_das_chronique_brute`, `codes_imprecis_extraction`, fabriques pivots/v_admin, `FABRIQUES_REFS` (l.567-663) | section 0b, l.511-623, bloc déplacé | diff vide |
| extraction 5a (prep_data des années du plan, garde-fou partiels_meta, plan) | `etape_prep_data(ans = NULL)` l.672 | plan stocké dans `ETAPES_ENV$plan` |
| extraction 5b (boucle des refs) | `etape_refs(forcer = FORCER_REFS)` l.699 | boucle déplacée ; prérequis `prep_data_<AN_REF>` (crée `prep_das_chro` si une ref chronique manque) |
| extraction 5c (`construire_catalogue_longs`) + 5d (`mesurer_recouvrement`) | `etape_partiels_longs(iterations = NULL)` l.729 + `mesurer_recouvrement` l.772 | sans agrégation finale |
| extraction section 6 (catalogue deux étages, meta, rapport d'extraction) | `etape_catalogue(ans, etbs)` l.796 | périmètre en ARGUMENT, tracé dans le meta (`ANS_HISTORIQUE`/`TYPES_ETBS_LONGS` = valeurs passées, + `perimetre_ans`/`perimetre_etbs`) ; ne touche pas la base |
| tirage section 1 (lecture des produits, REFS, codes imprécis, libellés) | `charger_contexte_tirage(requis, etape)` l.909 | chargé une fois par session (`ETAPES_ENV$ctx`), prérequis par étape |
| tirage section 2 (courts) | `etape_tirage_courts()` l.948 | bannière « AN_REF uniquement » |
| tirage 3a (sélection figée, meta_tirage) | `etape_selection_longs(budget, mode)` l.985 + `relire_selection_longs` l.1042 | reprise de session : sélection relue depuis les fichiers |
| tirage 3b (pmap_chunks longs) | `etape_tirage_das_longs()` l.1062 | assemblé en mémoire de session |
| tirage 3c (habillage) | `etape_habillage_longs()` l.1082 | jointure `v_admin_longs.parquet` relu (frontière tirage / base réaffirmée : jamais `prep_data` en direct) |
| tirage 3c export + section 4 (livrables, rapport) | `etape_finalisation()` l.1108 | reconstruit ce qui manque en session (chunks via habillage, stats des courts depuis leur parquet) |
| (nouveau) | `etat_pipeline()` l.1195 | FAIT / PARTIEL / À FAIRE avec preuves, fichiers seulement |

Infrastructure (l.624-665) : `ETAPES_ENV` (état de session : plan, impact_e669, rapport, revue,
sélection, df longs), `banniere_debut/fin` (durée, fichiers produits), `exiger_conn`,
`exiger_fichiers` (« lancez etape_X d'abord »), `table_temporaire_existe` / `exiger_table`,
`plan_courant`, `fmt_df`, `chemin_export`. Signatures : voir tableau de RUN.md.

### 14.2 Scripts d'entrée et notebook
- `extraction_associations_codes_v8.R` (46 lignes) : bootstrap puis `etape_prep_data(); etape_refs();
  etape_partiels_longs(); etape_catalogue()`. `tirage_scenarios_v8.R` (32 lignes) : bootstrap puis
  `etape_tirage_courts(); etape_selection_longs(); etape_tirage_das_longs(); etape_habillage_longs();
  etape_finalisation()`. Variable d'environnement `SCENARIOS_PMSI_ETAPES_SEULEMENT=1` : charge la
  session (config, sources, connexion pour l'extraction) sans exécuter d'étape — utilisée par
  RUN.Rmd (chunk « session ») et les tests.
- Ordre des seeds inchangé : chaque tirage est précédé de son `set.seed` explicite (`SEED + i` par
  chunk, `SEED + 1e6 … 5e6`), donc l'ordre d'appel des étapes est sans effet sur les résultats.
- `RUN.md` réécrit autour des étapes (tableau nom / produit / quand relancer / cache ; séquence
  utilisateur 1 prep_data, 2 courts, 3 longs avec DÉCISION de périmètre -> `etape_catalogue(ans=, etbs=)`) ;
  `RUN.Rmd` synchronisé (un chunk par étape, chunk `etat_pipeline()` réutilisable, chunk de décision
  avec `ANS_CHOISIES` / `ETBS_CHOISIS` en clair, protections `eval = FALSE` et `JE_CONFIRME` conservées).

### 14.3 Aucune chaîne base touchée — commandes de vérification
```
OLD=tests/ancien_20260914/extraction_associations_codes_v8.R ; NEW=etapes_v8.R
diff <(awk '/^## ---- 2\. prep_data/{f=1} /^## ---- 3\. Tables/{f=0} f' $OLD) <(awk '/^## ---- 2\. prep_data/{f=1} /^## ---- 3\. Tables/{f=0} f' $NEW)
diff <(awk '/^## ---- 3\. Tables/{f=1} /^## ---- 4\. prep_scenarios2/{f=0} f' $OLD) <(awk '/^## ---- 3\. Tables/{f=1} /^## ---- 4\. prep_scenarios2/{f=0} f' $NEW)
diff <(awk '/^## ---- 4\. prep_scenarios2/{f=1} /^## ---- 5\. Exécution/{f=0} f' $OLD) <(awk '/^## ---- 4\. prep_scenarios2/{f=1} /^## ---- 0b\. Infrastructure/{f=0} f' $NEW | sed '$d')
diff <(awk '/^CACHE_E669 <- new\.env\(\)/{f=1} /^stopifnot\(setequal/{f=0} f' $OLD) <(awk '/^CACHE_E669 <- new\.env\(\)/{f=1} /^stopifnot\(setequal/{f=0} f' $NEW)
```
Tous vides à la livraison. Les instantanés `tests/ancien_20260914/` (deux scripts d'entrée avant
le chantier) servent de référence d'identité aux tests.

### 14.4 Tests
- test_chaines_sqlite.R (96 assertions) : (a) bout-en-bout par les scripts d'entrée == résultats
  antérieurs (assertions existantes inchangées ; état de session lu dans `ETAPES_ENV`) ET identité
  bit à bit avec les anciens scripts d'entrée (catalogue, 10 refs, sélection, scenarios_courts,
  scenarios_longs_tirage, echantillon_revue, top30) ; (b) étape par étape avec déconnexion /
  reconnexion entre `etape_refs` et `etape_partiels_longs`, puis tirage par étapes en sessions
  séparées (sélection et chunks relus) == bout-en-bout ; (c) `etape_catalogue(ans = c(17, 26),
  etbs = "CHR/U")` : catalogue restreint == ancien flux sur ces partiels, méta cohérent ; (d) hors
  ordre : `etape_refs()` sans prep_data, `etape_tirage_das_longs()` sans sélection,
  `etape_partiels_longs()` après reconnexion sans prep_data -> erreurs actionnables ;
  (e) `etat_pipeline()` avant / après chaque phase, y compris sans connexion.
- test_helpers.R (207) : inchangé sauf le chemin arrow d'`agreger_partiels`, désormais testé
  SANS repli (voir 14.5).

### 14.5 Correctif révélé par le chantier
`agreger_partiels_arrow` échouait silencieusement (avertissement puis repli incrémental) : arrow
ne traduit ni le pronom `.data[[col]]` ni `across(all_of(cols))`. Remplacés par `!!dplyr::sym(col)`
et `!!!dplyr::syms(cols)` ; le test du chemin (a) exige maintenant l'absence de repli. Sans ce
correctif, la production aurait utilisé le chemin incrémental (résultats identiques, mémoire non
bornée par arrow).

### 14.6 Questions
- **Q25 — `etape_refs` et `prep_das_chronique`** : si une ref chronique est à calculer et que la
  table `prep_das_chro_<AN_REF>` manque, l'étape la crée elle-même (au lieu d'échouer), pour rester
  idempotente en session neuve ; `prep_data_<AN_REF>` reste un prérequis strict.
- **Q26 — bannière « AN_REF uniquement » des courts** : les pivots courts sont extraits sur
  l'année de référence (chaîne v7.1.2) ; une extension multi-années des courts changerait la
  chaîne (hors périmètre).
- **Q27 — `etape_catalogue` sans plan de session** : appelée seule (session neuve), le meta porte
  `plan_* = NA` (le plan n'est connu que d'`etape_prep_data`) ; le périmètre passé reste tracé.
- **Q28 — `etat_pipeline` et tables temporaires** : avec une connexion ouverte, teste
  `prep_data_<AN_REF>` / `prep_das_chro_<AN_REF>` par `atihble()` dans un `tryCatch` ; « inconnu
  hors connexion » sinon.

---

## 15. Chantier « chunking dynamique »

**Motivation.** 390 chunks constatés sur les séjours courts en diagnostic avec `CHUNK_SIZE = 200` ;
en production, les longs en produiraient des milliers. Cible : au plus `NB_CHUNKS_MAX` runs par
tirage. Aucune chaîne base concernée : helpers, config, points d'appel, documentation.

**Config (config_v8.R).** `CHUNK_SIZE` supprimé (des deux blocs profil : le calcul s'adapte au
volume) ; remplacé par `NB_CHUNKS_MAX = 50L` (borne haute du nombre de chunks), `CHUNK_SIZE_MIN = 500L`
(plancher), `CHUNK_SIZE_FIXE = NA_integer_` (surcharge manuelle qui court-circuite le calcul). Les
trois entrent dans `NOMS_CONFIG_META`, dans `meta_tirage.yaml` et dans ses clés de garde-fou
(`CLES_META_TIRAGE`, à la place de `CHUNK_SIZE`).

**Formule (helpers `taille_chunk`, pure, testée).** `CHUNK_SIZE_FIXE` si non-NA, sinon
`max(CHUNK_SIZE_MIN, ceiling(n / NB_CHUNKS_MAX))` : jamais plus de `NB_CHUNKS_MAX` chunks, jamais de
chunks minuscules, n petit -> un seul chunk. `pmap_chunks(chunk_size = NULL)` (nouveau défaut) calcule
`taille_chunk(nrow(df))` et imprime n, chunk_size retenu et nombre de chunks. `etape_tirage_courts`
et `etape_tirage_das_longs` passent `chunk_size = NULL` ; `etat_pipeline` calcule les chunks attendus
avec la même formule.

**Garde-fou de reprise (sidecar).** `pmap_chunks` écrit `<dossier>/<prefixe>_chunks_meta.yaml`
(n, chunk_size, seed_base, nb_chunks, date) AVANT le premier chunk (un sidecar par préfixe : les
branches courts et longs partagent `CHUNKS_DIR`). À la reprise (chunks du préfixe présents), si n,
chunk_size ou seed_base diffèrent -> `stop()` explicite « découpage incompatible avec les chunks
existants ; videz <dossier> ou restaurez les paramètres : attendu … ; reçu … ». Pourquoi : les index
de chunks désignent des PLAGES DE LIGNES de df ; reprendre sur un autre découpage ferait sauter des
lignes ou en tirerait deux fois, sans erreur (corruption silencieuse). Chunks présents sans sidecar
(dossiers antérieurs au chantier) -> même stop, en l'expliquant (`verifier_chunks_meta`).

**Migration.** Les dossiers de chunks existants (sans sidecar) doivent être vidés ; le stop l'explique.
`meta_tirage.yaml` antérieurs : la clé `CHUNK_SIZE` n'est plus vérifiée, les nouvelles clés le sont ->
un `meta_tirage.yaml` antérieur diffère (`NB_CHUNKS_MAX` absent) et déclenche le garde-fou existant :
vider chunks + sélection + méta du tirage avant de rejouer.

**Tests.** test_helpers.R (220 assertions, 217 sans arrow) : `taille_chunk` (n petit -> 1 chunk, plancher actif,
n grand -> exactement NB_CHUNKS_MAX chunks, `CHUNK_SIZE_FIXE` prioritaire, défauts config) ;
`pmap_chunks` auto (<= NB_CHUNKS_MAX), sidecar écrit avant le premier chunk (présent même si le
chunk 1 échoue) et complet, reprise mêmes paramètres == run complet bit à bit, n / chunk_size /
seed_base modifiés -> stop, chunks sans sidecar -> stop, deux préfixes dans un dossier -> sidecars
distincts, déterminisme inchangé. test_chaines_sqlite.R (97) : fixtures petites -> cas multi-chunks
forcés par `CHUNK_SIZE_FIXE <- 40L` en surcharge (reprise et garde-fou réellement exercés) ;
assertions de résultat inchangées ; sidecars des deux branches présents et cohérents ; identité
avec les anciens scripts conservée (`CHUNK_SIZE <- 40L` ajouté à la surcharge de test pour eux seuls).

### 15.1 Questions
- **Q29 — un sidecar par préfixe** : le brief nomme `chunks_meta.yaml` ; les deux branches
  partageant `CHUNKS_DIR`, le sidecar est `courts_chunks_meta.yaml` / `longs_chunks_meta.yaml`.
- **Q30 — `garder_chunks = FALSE`** : les chunks sont supprimés à la fin mais le sidecar reste ;
  sans chunk présent, il est simplement réécrit au run suivant (pas de garde-fou déclenché).
- **Q31 — `CHUNK_SIZE_MIN = 500` en diagnostic** : les courts (~78 000 pivots) donnent 50 chunks
  de ~1 560 ; le tirage longs de 1 000 lignes donne 2 chunks de 500 (au lieu de 5 de 200).

---

## 16. Chantier « aval production »

Contexte : le catalogue longs de production existe (21 607 117 lignes, `catalogue_longs_seuil.parquet`,
produit en dépassement RAM toléré) et ne doit **jamais** être reconstruit sur ce périmètre. Goulots
aval : RAM de tout ce qui lit le catalogue, temps du tirage. Production par campagnes itératives ;
`NB_CRH_CIBLE` est un ordre de grandeur. Doctrine : représentativité des DIAGNOSTICS (DP) avant celle
des situations cliniques, la diversité des contextes se reconstituant ENTRE les campagnes. Aucune
chaîne base concernée : tout est post-parquets (helpers section E, étapes, config, doc).

### 16.1 Typologie DPEC / TPEC
- `referentiels/typologie_sejours.yaml` (version `2026-09-16-b`) : listes et libellés DPEC / TPEC recopiés
  TELS QUELS du code STREAM `with_typologie` (fourni après la première livraison ; la version `-a`,
  incomplète, est remplacée), y compris le chevauchement BB_MED / BB_CHIR sur 15M10/11/13/14
  (inoffensif : l'ordre prime) et le commentaire « critère à confirmer (CMD 22) ». `typologie_sejour()`
  (helpers) est une traduction fidèle de l'ordre des `.when()` ; `racine` = substr(ghm2, 1, 5) (identique à la
  colonne de prep_data) ; `col_age` accepte l'âge numérique (`agean >= 18`) ou la classe `ge_18`/`lt_18`
  (pivot age des longs) ; `duree_defaut = 3` pour les longs (périmètre 3-100 : classes < 3 nuits / HDJ /
  séances inaccessibles, attendu) ; les courts seront typés avec leur vraie durée. Vérifications contre le
  STREAM : un cas par classe, précédences (15M10, 14Z13T, 14Z13A, 14Z10 IMG_FC avant ACC_PATHO, Z511 âge 15,
  CMD 28 avant M/Z), défaut TPEC « Autre ».
### 16.2 Repartitionnement one-shot du catalogue
`etape_repartitionner_catalogue()` : lecture par morceaux de lettres (jamais tout en RAM), ajout de
`lettre`, `DPEC`, `TPEC`, écriture `EXPORTS_DIR/catalogue_longs_seuil/part_<L>.parquet` + `_sidecar.yaml`
(nb lignes par part, sum(poids), effectifs DPEC, version de typologie, date, provenance), vérification
nb_lignes == méta, monofichier renommé `.ancien` (jamais supprimé). Idempotente ; version de typologie
différente du sidecar → stop proposant de re-repartitionner. Lecteur unique `lire_catalogue(lettres,
colonnes)` (dataset arrow filtré ; mock : rbind des parts ; monofichier : message de dépréciation, schéma
inchangé) ; `lettres_catalogue()`. Toutes les lectures (sélection, tirage, `etat_pipeline`) passent par lui.
### 16.3 Sélection `quota_dp_fixe` (production) — `catalogue_complet` retiré
Config : `NB_CRH_CIBLE` (remplace `BUDGET_TOTAL_LONGS`, alias de compatibilité conservé pour les anciens
scripts / surcharges), `NB_LIGNES_PAR_DP = 1`, `POPULATIONS` (partition exacte des cages, vérifiée),
`PLAFONDS_DPEC`, `MODE_SELECTION = "quota_dp_fixe"` en production (`quota_dp` conservé pour le diagnostic).
Politique, par population (budget au prorata du nb de DP, `repartir_budget_populations`) : X =
ceiling(budget_pop / nb_dp) ; par DP, plafond par (DP × DPEC plafonné) — X_dp = min(X, plafond), le reste
du DP suit X ; k lignes DISTINCTES au poids sans remise (`choisir_lignes_dp`) ; n_var = ceiling(X_dp / k)
variantes par ligne, dernière tronquée pour totaliser X_dp (`variantes_par_ligne`) ; planchers par type
d'unité seulement si k >= nb de types (sinon désactivés, comptés au méta / rapport). Exécution lettre par
lettre (pic RAM = une lettre), seed stable `SEED + 7e6 + 1e4 × index(population) + utf8ToInt(lettre)`.
Sorties `selection_longs/<population>/part_<L>.parquet`, `selection_longs_effectifs.csv`,
`selection_longs_stats_dp.csv`, `meta_tirage.yaml` par population + global (garde-fou sur MODE, NB_CRH_CIBLE,
k, chunking, SEED, version typologie). Manque à gagner (sélection) = Σ max(0, X_dp − lignes disponibles)
(slots servis par des variantes de lignes déjà utilisées : risque de doublons) ; 30 DP les plus pauvres au
rapport. `catalogue_complet` : stop() si budget < nb lignes du catalogue, renvoyant vers quota_dp_fixe.
### 16.4 Tirage : index, unicité souple, plages, atomicité, populations
- `indexer_ref_das` (split par la clé exacte du filtre de `sample_das_long`) construit une fois à l'entrée
  d'`etape_tirage_das_longs` ; `sample_das_long` accepte l'index (accès direct) ; identité avec le filtre
  prouvée sous seed. Idem `indexer_ref_chronique` / `candidats_chroniques` pour les courts (identité prouvée ;
  non branché dans `etape_tirage_courts`, Q34). Débit imprimé par chunk.
- Unicité souple : `sample_das_long(dedoublonner = TRUE)` — les n_var variantes d'une ligne sont tirées
  groupées puis dédoublonnées sur le jeu complet de DAS (ordre indifférent), AUCUN re-tirage, colonne
  `nb_variantes_demandees` ; doublons éliminés chiffrés par DP au rapport ; le réalisé peut être < cible.
- `pmap_chunks(chunk_range = c(i, j), assembler)` : plages disjointes pour des sessions parallèles sur le
  même dossier (sidecar partagé, vérifié, pas réécrit s'il concorde) ; écriture atomique `.tmp` +
  `file.rename` (un `.tmp` orphelin est ignoré et recalculé) ; le découpage est par LIGNES de sélection,
  une ligne et ses variantes vivent dans le même chunk. Mode fixe : chunks par population
  (`chunks/<population>/`, seed `SEED + 1e5 + 1e4 × index(population)`), rien d'assemblé en RAM.
- `etape_habillage_longs` (fixe) : relecture des chunks par lots (`lire_chunks_par_lots`,
  `LOT_CHUNKS_FINALISATION`), jointure `v_admin_longs.parquet`, slice_sample par lot (seed dérivé), DPEC/TPEC
  recalculés (duree = 3, comme le catalogue), lots `habille/<population>/`. Complétude des chunks exigée.
- `etape_finalisation` (fixe) : relecture des lots en flux, contrôles §8.2 et statistiques agrégés par lot
  (`acc_stats_*`, égalité avec les statistiques globales prouvée), export
  `scenarios_longs_tirage_v8_<date>/<population>/part_*.parquet` + monofichier fusionné si volume ≤
  `SEUIL_EXPORT_MONOFICHIER` ou `fusionner = TRUE` ; rapport : réalisé vs cible par population, lignes
  plafonnées par DPEC, 30 DP au plus fort manque à gagner, doublons éliminés par DP ; DPEC/TPEC jusqu'aux
  sorties finales. Modes historiques (quota_dp, catalogue_complet autorisé) : flux inchangé.
### 16.4b Notebook dédié
`RUN_aval.Rmd` : notebook de la phase aval (session sans base, paramètres effectifs, repartitionnement,
sélection, palier 100 k avec extrapolation du débit, campagne parallèle par plages, habillage, finalisation,
lecture du corpus en flux, mémo de cache) ; `RUN.Rmd` reste le notebook de l'amont et le référence.

### 16.5 Hygiène mémoire
`memoire_session()` (objets par taille dans globalenv / ETAPES_ENV / CACHE_E669, puis gc()) ; discipline
« Restart R avant chaque étape lourde » dans RUN.md / RUN.Rmd.
### 16.6 Tests
test_helpers.R : typologie (un cas par classe, ordres 15M10 / 14Z13T / 14Z13A / Z511 âge 15 / CMD 28 avant
M-Z, défaut TPEC, classe d'âge + durée constante), `lire_catalogue` (parts, colonnes, monofichier déprécié,
dataset arrow si réel), sélection (partition, prorata, `variantes_par_ligne`, k = 1, plafond 14Z13A vs
14Z13B, sans remise, planchers désactivés, manque à gagner, k = 3 avec planchers actifs, DP pauvre,
déterminisme, seeds), `dedoublonner_variantes`, index (long et court : identité), unicité souple (strate
riche / pauvre, déterminisme), `pmap_chunks` (variantes dans le même chunk, plages disjointes == complet,
assemblage refusé si chunk manquant, sidecar partagé, atomicité), `lire_chunks_par_lots`, `acc_stats`,
`memoire_session`. test_chaines_sqlite.R : projet de production (quota_dp_fixe, `CHUNK_SIZE_FIXE` petit,
lots de 2) : repartitionnement (recomposition == monofichier + colonnes, sidecar, idempotence, garde-fou
version), catalogue_complet refusé, sélection (prorata, volume annoncé, k = 1, sans remise, idempotence),
tirage par plages puis complet == bit à bit, unicité, chunks par population, habillage et finalisation en
flux (== statistiques globales), rapport, `etat_pipeline`, revue par population. Identité avec les anciens
scripts conservée (mode quota_dp).
### 16.7 Questions
- **Q32 — listes STREAM (RÉSOLUE)** : le code STREAM a été fourni après la première livraison ; listes et
  libellés recopiés tels quels (version `2026-09-16-b`). Un catalogue repartitionné avec la version `-a`
  doit être re-repartitionné (le garde-fou de version l'impose).
- **Q33 — plafond par (DP × DPEC plafonné) (REMPLACÉE, section 18)** : l'interprétation initiale (groupe
  séparé du DP, X_dp = min(X, plafond)) s'est révélée inopérante en réel sur les classes standardisées :
  25 000 accouchements normaux et 15 000 bébés normaux sélectionnés au lieu de quelques centaines (chaque DP
  de la classe recevait min(X, plafond)). Remplacée par le plafond du TOTAL de la classe par population.
- **Q34 — index des courts** : `indexer_ref_chronique` est disponible et prouvé mais `etape_tirage_courts`
  garde le filtre (identité bit à bit avec les anciens scripts conservée par le test) ; à brancher si le
  temps des courts devient un goulot.
- **Q35 — manque à gagner** : défini à la sélection comme Σ max(0, X_dp − lignes disponibles) ; le vrai
  écart réalisé est le compteur de doublons éliminés (finalisation).
- **Q36 — revue longs** : un échantillon par population (`longs_<population>`), tiré par lots puis
  ré-échantillonné (25 par population).

---

## 17. Lot « finitions exploitation » (premières exécutions réelles en espace sécurisé)

Aucune chaîne base, aucune logique de calcul modifiée.

| Item | Statut | Où |
|---|---|---|
| 1. Chunk de MIGRATION inter-profils en tête de RUN_aval.Rmd (après le setup, avant le repartitionnement) : présence du catalogue dans `EXPORTS_DIR`, sinon `localiser_catalogue()` dans les autres `exports*/` du même `PATH_RESULTS`, copie (catalogue + méta + 10 refs) derrière `JE_CONFIRME_COPIE`, condition Q13 affichée (`condition_q13`) — refs non copiées si Q13 non satisfaite ; chemins absolus uniquement | fait | RUN_aval.Rmd chunk `migration_catalogue` ; helpers section F (`localiser_catalogue`, `condition_q13`, `fichiers_migration_catalogue`, `CLES_Q13`) |
| 2. Message à trois branches quand le catalogue est absent (chemin effectif cherché ; copie inter-profils avec les dossiers où il a été trouvé et la condition Q13 ; sinon `etape_catalogue()` coûteux) | fait | `message_catalogue_absent()` (helpers F), utilisé par `etape_repartitionner_catalogue`, `charger_contexte_tirage` (toute étape aval exigeant le catalogue) et `lire_catalogue` |
| 3. En-tête de RUN_aval.Rmd : session sans connexion base par conception, extraction dans RUN.Rmd, chemins absolus | fait | RUN_aval.Rmd |
| 4a. `diagnostic_memoire.csv` écrit en fin d'`etape_refs` ET d'`etape_partiels_longs` (mêmes lignes qu'`etape_catalogue`, idempotent : `ecrire_diagnostic_memoire()`), garde `file.exists()` dans RUN.Rmd, listé par `etat_pipeline()` | fait (non traité antérieurement : le lot « finitions avant espace sécurisé », section 11, ne le couvrait pas) | etapes_v8.R, RUN.Rmd chunk `apports`, `etat_pipeline` (preuve de la ligne partiels) |
| 4b. Bannière d'`etape_selection_longs` : phrase explicite quand X × nb_DP > budget (« minimum X par DP … volume final = … ») et quand les planchers d'unités sont inactifs au quota courant (k < 2) | fait | etapes_v8.R (mode quota_dp_fixe) |
| 4c. RUN.md + RUN.Rmd : documentation de chaque valeur des lignes de log de la sélection ; chunk `couverture_dp` (DP distincts des partiels agrégés via `nom_partiel` / `agreger_partiels`, chemins absolus, conversion E669 appliquée avant comparaison, vs catalogue, DP perdus triés par effectif) | fait | RUN.md (séquence production 1b, sélection), RUN.Rmd chunk `couverture_dp` |
| 5. Tests : message à trois branches (contenu, chemin effectif, dossier trouvé) ; helpers de migration purs (`localiser_catalogue` avec dossier courant exclu et dataset partitionné, `condition_q13` satisfaite / non satisfaite, `fichiers_migration_catalogue`) ; `diagnostic_memoire.csv` après `etape_refs` et `etape_partiels_longs` + `etat_pipeline` (projet SQLite dédié) | fait | test_helpers.R (10 assertions), test_chaines_sqlite.R (1 assertion composite) |

Tests : 278 (helpers, 275 sans arrow) + 119 (SQLite) assertions vertes.

---

## 18. Chantier « campagnes » (comptabilité inter-campagnes)

Aucune chaîne base concernée. Helpers section G, étapes, config, tests, RUN_aval.Rmd / RUN.md.

### 18.1 Identifiants stables — RECETTE FIGÉE `id_v1`
`id_profil` = sha256 (openssl, sinon digest ; Q37) de la concaténation, séparateur `"\r"`, des valeurs
`as.character` (NA → `""`) de, DANS CET ORDRE : `mode_hospit, sexe, age, cage, racine, ghm2, diabete, hta,
diag2, nbda, type_unite, prep_sc` (= `PIVOTS_LONGS`) puis `diagnostic_associes` ; hex tronqué à 16
caractères. Déterministe, indépendant de l'ordre des lignes, recalculable sur tout fichier (`id_profil_de`).
Test à valeur EN DUR (détecte tout changement involontaire). `id_scenario = id_profil-%03d(variante)` ;
`hash_das` = sha256 tronqué des codes du jeu complet tiré, triés (ordre indifférent). Posés :
`id_profil` par `etape_repartitionner_catalogue` (colonne des parts, `version_recette_id` au sidecar,
garde-fou comme la typologie, unicité vérifiée par lettre puis entre lettres — stop explicite en cas de
collision), `id_scenario` / `hash_das` au tirage (`sample_das_long(id_profil, variante_debut, hash_exclus)`,
colonnes absentes si `id_profil` n'est pas fourni : schéma antérieur et identité avec les anciens scripts
conservés), jusqu'aux sorties finales et à `echantillon_revue.csv`.
### 18.2 Plafonds DPEC redéfinis (Q33 remplacée)
`PLAFONDS_DPEC` = plafond du TOTAL de la classe DPEC, par population (défauts inchangés : 100 / 100).
`allocation_classe_plafonnee` : chaque DP de la classe reçoit d'abord 1 ligne × 1 variante (le
représentant prime : si nb_dp > plafond, total = nb_dp, dépassement consigné), le surplus est réparti au
poids (plus forts restes). Un DP multi-DPEC : ses lignes des GHM de la classe suivent la règle de classe
(groupe `(DP × classe)`, 1 ligne, variantes = quota), ses autres lignes suivent X. Rapport : par classe —
nb_dp, plafond, total retenu, dépassement (section 1e). Pré-passe légère par population sur les colonnes
`(diag2, cage, DPEC, poids)` de toutes les lettres.
### 18.3 Registre des tirages
`EXPORTS_DIR/registre_tirages/registre_<campagne>.parquet`, APPEND-ONLY (`ecrire_registre_campagne` :
stop si le fichier existe avec un contenu différent hors date, idempotent sinon), colonnes
`id_profil, variante, id_scenario, hash_das, campagne, population, diag2, DPEC, date`. `lire_registre()` :
lecteur unique (dataset arrow ; mock : rbind) + agrégats par profil (variante_max, nb, hash_das), par diag2,
par DPEC, par campagne. `etape_registre_campagne(campagne)` : écrit depuis les chunks (id_scenario réellement
produits, après dédoublonnage) et la sélection (population, DPEC) ; appelée automatiquement en fin
d'`etape_finalisation` quand `REGISTRE_ACTIF`. `etat_pipeline()` : ligne registre.
### 18.4 Sélection sous registre (config `CAMPAGNE`, `REGISTRE_ACTIF`)
a. Plancher par campagne : automatique (X ≥ 1 et règle de classe) — documenté, pas de mécanisme séparé.
b. Fraîcheur d'abord : `choisir_lignes_dp_registre` tire les k lignes au poids parmi les lignes dont
   `id_profil` est absent du registre (anti-jointure).
c. Recyclage à variantes nouvelles (arbitrage acté) : si < k lignes vierges, complément par des lignes déjà
   utilisées au poids ; `variante_debut = variante_max + 1` ; `hash_exclus` = hash_das déjà enregistrés pour ce
   profil, éliminés au tirage comme un doublon intra-ligne, sans re-tirage. Colonne `origine_profil`
   (`vierge` / `recycle`) dans la sélection, le corpus (via id) et le rapport.
d. Rapport : DP vierges / partiellement consommés / recyclés par population (section 1f) ; consommation
   cumulée du catalogue par DPEC (scénarios tirés toutes campagnes / lignes disponibles du sidecar) ; 30 DP
   les plus proches de l'épuisement total (vierges restantes / lignes disponibles).
e. Seeds : base = `seed_campagne(SEED, CAMPAGNE)` = SEED + 1000 × (Σ codes UTF-8 de CAMPAGNE mod 100000)
   quand `REGISTRE_ACTIF`, sinon SEED (comportement antérieur) ; dérivations (population, lettre) inchangées.
`meta_tirage.yaml` : `CAMPAGNE`, `REGISTRE_ACTIF`, `RECETTE_ID` ajoutés au garde-fou. `REGISTRE_ACTIF = FALSE`
== comportement antérieur hors plafonds de classe (équivalence testée).
### 18.5 Rétro-inscription
`etape_retro_inscrire(dossier_selection, dossier_chunks, campagne)` : relit sélection et chunks d'une
campagne tirée avant ce chantier, recalcule `id_profil` (pivots + graine) et `hash_das` (DAS tirés),
conserve la numérotation des variantes, écrit le registre (idempotente). Vérifications imprimées :
scénarios inscrits == lignes des chunks, DP couverts, DPEC renseignés. Chunk dédié dans RUN_aval.Rmd
(chemins absolus en clair). Note : la sélection actuellement sur disque (palier 100 k) sera vraisemblablement
re-tirée sous registre ; la rétro-inscription est le filet si elle est conservée.
### 18.6 Tests
test_helpers.R : recette figée (valeur en dur), déterminisme, sensibilité, NA, types ; plafonds de classe
(5 DP / plafond 3 → 5 et dépassement 2 ; plafond 12 → 5 + 7 au poids ; DP multi-DPEC) ; registre
(append-only, idempotence, agrégats) ; sélection sous registre (vierges d'abord, DP épuisé → recyclage numéroté
après variante_max, hash exclus, origine ; REGISTRE_ACTIF = FALSE == antérieur ; déterminisme) ; tirage avec
identifiants (variante_debut, collision volontaire éliminée sans re-tirage, schéma antérieur sans id) ;
`registre_depuis_chunks`. test_chaines_sqlite.R (projet de production, fixture 14Z13A pour la classe
« Accouchement normal mère », plafond 3) : id_profil posé et unique au repartitionnement ; C1 SANS registre
(classe plafonnée : 1 par DP, dépassement) ; rétro-inscription de C1 (== scénarios tirés, idempotente,
append-only, etat_pipeline) ; C2 SOUS registre : anti-jointure effective, recyclage numéroté après C1,
plancher (chaque DP sélectionné), registre_C2 automatique, aucun id_scenario dupliqué dans C1 ∪ C2, aucun
hash_das réutilisé par profil, classe plafonnée aux volumes attendus, rapport de campagne.
### 18.7 Questions
- **Q37 — hachage** : `openssl::sha256` si disponible, sinon `digest` (sha256, vectorisé) ; les deux
  donnent la même empreinte (vérifié). Aucun des deux n'est une nouvelle dépendance lourde ; à défaut, stop.
- **Q38 — unicité globale des id_profil au repartitionnement** : vérifiée en mémoire sur l'ensemble des
  identifiants (≈ 21,6 M chaînes de 16 caractères, ~1,5 Go transitoires, libérés aussitôt) ; mesurée par
  `noter_memoire`. Une collision du hash tronqué à 64 bits est théoriquement possible mais improbable.
- **Q39 — plancher en campagne recyclée** : si TOUTES les variantes d'un profil recyclé sont éliminées par
  les hash déjà enregistrés (strate pauvre), le DP peut manquer à la campagne (souplesse actée, sans
  re-tirage) ; le test l'admet et le compte. Une garantie stricte imposerait un re-tirage ou un profil
  de secours.
- **Q40 — `dp_partiellement_consommes`** : DP dont certaines lignes sont au registre mais qui a encore des
  lignes vierges (compté à la sélection, rapport 1f).

## 19. Chantier « packaging GitHub + mode démo »

Objet : dépôt public présentable et exécutable en démonstration hors plateforme. **Aucun fichier
de code existant déplacé** (notebooks, tests et `SCENARIOS_PMSI_PATH` dépendent des chemins à la
racine) ; aucune chaîne base touchée ; `tests/ancien_20260914/` intact.

### 19.1 Suppressions et ajouts

- **Retirés de l'arbre** (`git rm`) : `extraction_associations_codes_v7.1.2.R`,
  `extraction_associations_codes_v7.2.R` (contenaient des chemins personnels l.1-6). Dernier commit
  les contenant : **e9f70c7** ; les commandes de diff de la section 8 relisent désormais
  `git show e9f70c7:<fichier>`. Les conventions d'en-tête le rappellent.
- **Ajoutés** : `LICENSE` (MIT, © 2026 Rémi Flicoteaux / AP-HP) ; `CITATION.cff` (auteur Rémi
  Flicoteaux, AP-HP ; Claude Code cité dans `message`/`abstract` comme outil d'assistance au
  développement, PAS comme auteur ; ORCID en commentaire à compléter, `date-released` = date du
  chantier à ajuster à la première release) ; `.gitignore` ; `README.md` et `VISITE_GUIDEE.md`
  (fournis par l'utilisateur, complétés, cf. 19.3) ; `referentiels/codes_diabete.yaml` (cf. 19.2) ;
  `demo/` (5 fichiers, cf. 19.4) ; `.github/workflows/tests.yml` (cf. 19.5).
- `.gitignore` : sorties de `config_v8.R` (`results/`, `exports*/`, `partiels/`, `chunks/`,
  `registre_tirages/`, `habille/`, `selection_longs/`, `catalogue_longs_seuil/`), formats de données
  (`*.parquet`, `*.rds`, `*.sqlite`, `*.sqlite-journal`, et au-delà du brief `*.csv`, `*.xlsx`,
  `*.xls` : aucun fichier de ces types n'est ni ne doit être versionné), `demo/base_demo*`,
  `demo/resultats/`, `palier.R`, `campagne.R`, `.Rhistory`, `.RData`, `.Rproj.user/`, `*.Rproj`,
  `nohup.out`, `*.log`, `.DS_Store` (présent non suivi à la racine : désormais ignoré, jamais commité).

### 19.2 `codes_diabete.yaml` versionné

- Contenu vérifié avant commit : clés `meta` (version 2026-08-19, sources, règle générale),
  `socle`, `axes_complications`, `comorbidites`, `evenements_aigus`, `contraintes`, `a_valider_dim`
  — uniquement des listes de codes CIM-10 avec libellés et des règles de doctrine (documents
  publics) ; **aucune donnée**, aucun effectif.
- `referentiels.R` (seule modification hors chemin : aucune) : `PATH_CODES_DIABETE <-
  file.path(path_projet, "referentiels", "codes_diabete.yaml")` + `stop()` explicite si absent
  (« vérifier SCENARIOS_PMSI_PATH / path_projet, qui doit pointer sur la racine du dépôt »). Au
  passage, l'ancien `path_projet %+% "referentiels/..."` (sans `/`) ne fonctionnait qu'avec un
  `path_projet` terminé par `/` ; `file.path` lève cette dépendance. Les autres lectures
  (`cim_2024.xlsx`, `Affections chroniques.xls`, cancer, `icr.tsv`) restent externes, inchangées.
- Les tests et la démo ne passent PAS par `referentiels.R` (stubs) : le `stop()` est exercé
  manuellement uniquement (chaîne de message vérifiée par lecture).

### 19.3 README, VISITE_GUIDEE

- README : badge CI inséré ; licence et citation renseignées ; section « Mode démo » ajoutée
  entre « Démarrage » et « Carte du dépôt » (trois commandes, avertissement en gras) ; carte du
  dépôt : ligne des scripts v7 remplacée par `demo/` et `.github/workflows/tests.yml`, mention
  `git show e9f70c7:<fichier>` ; prérequis : `codes_diabete.yaml` n'est plus « non distribué ».
  Liens relatifs vérifiés (tous résolus).
- VISITE_GUIDEE : références corrigées d'après le code courant — `indexer_ref` →
  `indexer_ref_das` / `indexer_ref_chronique` ; `part-<lettre>` → `part_<lettre>` (helpers
  `nom_part_lettre`) ; `final/<population>/` → `scenarios_longs_tirage_v8_<date>/<population>/`
  (`DIR_FINAL`). Ligne `demo/` ajoutée au tableau §2 ; deux lignes « démo » ajoutées en §8.
  Les autres `fichier :: fonction` (prep_data, prep_scenarios2, étapes, sections A→G) correspondent.
- RUN.md : une ligne « mode démo » sous les commandes de tests (§ prérequis inchangés).

### 19.4 Mode démo (`demo/`) — source unique, extraction depuis les tests

Provenance (numéros de lignes de `tests/test_chaines_sqlite.R` au commit e9f70c7) :

| Extrait | Origine | Destination |
|---|---|---|
| mock `arrow` (RDS) | sqlite l.25-42 ; `test_helpers.R` l.16-27 | `demo/mock_pratihque.R :: installer_mock_arrow()` |
| faux paquet `pRatihque` | sqlite l.44-61 | `demo/mock_pratihque.R :: installer_mock_pratihque()` |
| stubs `utils.R` / `referentiels.R`, `creer_projet` | sqlite l.65-91 | `demo/mock_pratihque.R :: STUB_UTILS, STUB_REFERENTIELS, creer_projet_stub(nom, racine, dossier)` |
| tables factices, fixtures B1-10 et fusion E669 | sqlite l.109-172 | `demo/generateur_donnees_fictives.R :: generer_donnees_fictives(db_file, n_sejours = 4000, annees = c(17,20,26), graine = 20260907)` |

- Code des extraits copié à l'identique (mêmes pools, même ordre des tirages aléatoires, mêmes
  fixtures) ; paramétrage ajouté : `n_sejours`, `annees`, `graine` ; les fixtures sont posées sur
  `max(annees)` avec `ident = an × 100000 + 99001…` (= 2699001… pour 26, valeurs des tests). Les
  deux suites sourcent `demo/` (`creer_projet <- function(nom) creer_projet_stub(nom, racine)` ;
  `fx <- generer_donnees_fictives(db_file)`) : **aucune assertion modifiée**, comptes inchangés
  (303 / 300 helpers, 140 / 140 SQLite, avec / sans arrow).
- `demo/creer_base_demo.R` : options `--n`, `--annees`, `--graine`, `--sortie` ; affiche le schéma.
  Mesuré : 0,8 s, 2,3 Mo.
- `demo/lancer_demo.R` : profil « démo » = **profil production surchargé** (`SCENARIOS_PMSI_PROFIL
  = production`, fichier `demo/resultats/surcharge_demo.R` écrit par le lanceur) : `ANS_HISTORIQUE`
  = millésimes lus dans la base, `AN_REF = max`, `SEUIL_PIVOT = 1`, `SEUIL_REF_* = 5`, `NB_CRH_CIBLE
  = 2000`, `NB_LIGNES_PAR_DP = 1`, `quota_dp_fixe`, `CAMPAGNE = DEMO`, `REGISTRE_ACTIF = TRUE`,
  `PATH_RESULTS / EXPORTS_DIR / PARTIELS_DIR` sous `demo/resultats/`. Séquence : extraction (script
  d'entrée, 4 étapes) → `etape_repartitionner_catalogue()` → déconnexion + `pmsi_mock_interdit` →
  tirage (script d'entrée, 5 étapes) → résumé. `demo/resultats/` vidé au départ. Le projet démo est
  une copie (`demo/resultats/projet_demo/`) avec stubs : `utils.R` réel (`library(tidyverse)`,
  `openxlsx`) et `referentiels.R` réel (Excel externes) ne sont pas utilisables hors plateforme.
- Mesuré (macOS, arrow réel) : **31 s**, pic RSS **386 Mo** ; 320 scénarios longs (pédiatrie 63,
  adulte 257), 879 courts ; TPEC : Médecine 54 %, Chirurgie et interventionnel 31 %, Obstétrique 15 %.
  Le volume long est borné par le catalogue (8 DP × variantes), pas par `NB_CRH_CIBLE` (Q45).
- Chemins des scripts : racine du dépôt localisée par `--file=` de `Rscript` (fonction
  `racine_depot`, dupliquée dans les deux lanceurs pour qu'ils se suffisent).

### 19.5 CI (`.github/workflows/tests.yml`)

- Déclencheurs `push` et `pull_request` ; un job ubuntu-latest, `timeout-minutes: 90` ;
  `r-lib/actions/setup-r@v2` (RSPM binaires) puis `install.packages` des dépendances (arrow inclus,
  binaire RSPM : sans surcoût ; s'il manquait, tests et démo basculent seuls sur le mock RDS) ;
  étapes séquentielles `tests/test_helpers.R`, `tests/test_chaines_sqlite.R`,
  `demo/creer_base_demo.R`, `demo/lancer_demo.R`. Chaque suite termine par `stop()` en cas d'échec
  → code de sortie non nul → job rouge.
- Limites : la suite SQLite dure > 10 min en local (sessions multiples) ; la démo 31 s / 386 Mo.
  Aucun dépassement attendu (runner 7 Go, 6 h). Le workflow **n'a pas encore été exécuté sur
  GitHub** (il le sera au premier push) : à vérifier au premier passage ; si la suite SQLite
  s'avérait trop longue, scinder en job séparé sur `push main` seulement, sans réduire les fixtures.

### 19.6 Balayage (chemins personnels, données, identifiants)

- Historique git : aucun fichier `.parquet/.rds/.sqlite/.csv/.xlsx/.xls` dans aucun commit
  (`git log --all --name-only`). Rien à réécrire.
- Corrigé (défaut inerte) : `utils.R :: write_xlsx` — `path_out` devient un paramètre obligatoire
  sans défaut (`~/perso/data` retiré) ; fonction non appelée par le v8.
- Signalé, NON touché (décision utilisateur, Q41-Q42) : chemin par défaut de `SCENARIOS_PMSI_PATH`
  (`~/commun/projets_communs/DIM_siege/divers_projets/Scenario_crh_fictifs/`) dans `config_v8.R`
  l.12, `extraction_associations_codes_v8.R` l.17, `tirage_scenarios_v8.R` l.14 (et les instantanés
  `tests/ancien_20260914/`, intouchables) ; identifiant `pschema = "rflicoteaux-1578."` dans
  `utils.R` l.2 (jamais utilisé par le v8).
- Dépôt GitHub : description et topics (`pmsi`, `icd-10`, `cim-10`, `synthetic-data`, `r`,
  `health-data`, `aphp`) posés via `gh repo edit` (§5 du brief).
- Messages d'erreur relus pour cohérence avec RUN.md / VISITE_GUIDEE / demo/README : le `stop()`
  de `codes_diabete.yaml` nomme le fichier et la variable à vérifier ; les lanceurs démo indiquent
  la commande précédente à exécuter (base absente → `Rscript demo/creer_base_demo.R`) et la racine
  attendue.

### 19.7 Questions (aucune action non autorisée)

- **Q41** — Chemin personnel par défaut de `SCENARIOS_PMSI_PATH` (3 fichiers, cf. 19.6) : le
  remplacer par un `stop()` explicite quand la variable n'est pas définie (dépôt public), ou le
  conserver (confort plateforme, hors périmètre « ne pas toucher au code existant ») ? Non modifié.
- **Q42** — `pschema` dans `utils.R` : identifiant personnel inutilisé ; le retirer ? Non modifié
  (`utils.R` hors périmètre au-delà du défaut inerte de `write_xlsx`).
- **Q43** — `CITATION.cff` : ORCID (commenté) et `date-released` (date du chantier) à confirmer ;
  `version: v8` à aligner sur un tag de release si souhaité.
- **Q44** — CI sur chaque push : la suite SQLite (> 10 min) allonge chaque passage ; acceptable, ou
  la reléguer à `push main` seulement (job séparé) ? Défaut retenu : tout sur chaque push.
- **Q45** — Démo : `NB_CRH_CIBLE = 2000` n'est qu'un plafond ; 320 longs produits (catalogue de 8
  DP fictifs × variantes). Garder 2000 (fidèle au brief) ou afficher le budget « théorique » vs
  produit dans le résumé ? Résumé actuel : produit seulement.
- **Q46** — `.gitignore` : `*.csv`, `*.xlsx`, `*.xls` ajoutés au-delà du brief (aucun fichier de ce
  type n'est versionné ; `referentiels/icr.tsv` externe n'est pas concerné). Confirmer.
- **Q47** — Description/topics GitHub posés ; le README ne mentionne pas les statuts « issue »
  autrement que « Contact : ouvrir une issue ». Ajouter un CONTRIBUTING ? Non fait.

## 20. Lot « notebook campagnes + config locale + démo dans les notebooks »

Défauts constatés en exploitation réelle et suites du packaging. Aucun changement de logique de calcul
hors §7 (identifiants des séjours courts, additif) ; aucune chaîne base touchée ; instantanés
`tests/ancien_20260914/` intacts (les anciens scripts d'entrée gardent leur chemin personnel par
défaut : fixtures figées, jamais exécutées hors test).

### 20.1 Défauts constatés

1. **Vidage remonté à la main** : le chunk `JE_CONFIRME_NOUVELLE_CAMPAGNE` était en §5b, après le
   tirage ; l'ordre réel (poser `CAMPAGNE`, Restart, vider, sélectionner) n'apparaissait nulle part.
2. **Tirage involontaire par `palier_tirage`** : le chunk tirait quel que soit l'état de la surcharge.
3. **Nommage par date** : `scenarios_longs_tirage_v8_<date>/` — deux campagnes le même jour
   s'écrasaient.
4. **Fichiers datés inter-sessions** : `chemin_export()` date au jour de la session ; la finalisation
   relue un autre jour ne trouvait plus `scenarios_courts` de la veille.
5. **Chemins personnels versionnés** (Q41-Q42) : défaut de `SCENARIOS_PMSI_PATH` dans trois fichiers,
   `pschema` dans `utils.R`.

### 20.2 Changements (code)

- **§1 nommage par campagne** — `etapes_v8.R` : `DIR_FINAL()` = `scenarios_longs_tirage_v8_<CAMPAGNE>/`
  (+ `FICHIER_META_FINAL()` = `_meta.yaml` : campagne, date, PROFIL, populations, lignes, total,
  REGISTRE_ACTIF, recette d'id). `finalisation_fixe` : garde-fou `verifier_dossier_final` (helpers H2)
  AVANT toute écriture — dossier absent → créé ; présent sans méta (antérieur) ou même campagne →
  reprise (parts réécrites) ; méta d'une AUTRE campagne → stop, rien écrasé. `etat_pipeline` : ligne
  finalisation = « corpus par campagne : C1, C2 (dont la campagne courante …) ; monofichier(s) : … »,
  FAIT si le corpus de la campagne courante existe (mode fixe) ou un monofichier (modes historiques).
  Les monofichiers (`scenarios_longs_tirage_v8_<date>.parquet`, modes historiques et fusion) restent
  datés (écriture). Tests SQLite : C1 puis C2 le même jour → deux dossiers, C1 intact (mêmes
  `id_scenario`), méta ; garde-fou exercé (méta C1 posé sous le dossier C2 → stop, aucun fichier touché).
- **§1bis fichiers datés** — helpers H1 `resoudre_export_date(fichiers, nom, date_tag)` (fichier du jour,
  sinon le plus récent au motif strict `^<nom>_v8_[0-9]{8}\.parquet$`, sinon NULL) ; `etapes_v8.R ::
  chemin_export_lecture(nom)` (annonce « relu depuis <fichier> (session antérieure …) »). Inventaire des
  points de lecture via `chemin_export` : `etape_finalisation` (mode historique) et `finalisation_fixe`
  (courts) — les deux passent par `chemin_export_lecture` ; `RUN_aval.Rmd` chunk `corpus` (commentaire).
  Toutes les autres occurrences sont des ÉCRITURES (courts, monofichier, rapports) et gardent le jour.
  Absence totale → `message_courts_absent` (trois branches, cf. §3). Test SQLite : `DATE_TAG` surchargé
  à un autre jour, session neuve, finalisation → « relu depuis scenarios_courts_v8_<jour> », corpus C2
  repris (mêmes id), `rapport_v8_20000102.txt`, méta datée du jour de session. Tests helpers : les trois cas.
- **§3 message « courts absent »** — `message_courts_absent(exports_dir)` : (1) refaire
  `etape_tirage_courts()` ; (2) NE PAS copier depuis l'autre profil (les sorties de tirage ne se migrent
  pas) ; (3) `etape_refs()` si les refs manquent. Remplace `exiger_fichiers` sur ce point.
- **§4 palier explicite** — `etapes_v8.R :: palier_actif()` (= `SCENARIOS_PMSI_SURCHARGE` non vide ET
  marqueur `PALIER_ACTIF` posé par `palier.R`) et `surcharge_active()` (« aucune » / chemin, suffixe
  « PALIER de mesure »). Bannière d'`etape_tirage_das_longs` : première ligne `CAMPAGNE`, `NB_CRH_CIBLE`
  effectif, surcharge active. Notebooks : `palier_surcharge` écrit les deux lignes ; `palier_tirage` ne
  tire que si `palier_actif()`, sinon marche à suivre ; `tirage_complet` refuse de tirer sous palier.
- **§5 campagne** — helpers H3 `statut_campagne_registre(campagne, registre)` (« jamais inscrite » /
  « déjà N scénarios le <date> — changez d'identifiant ») ; chunk session de `RUN_aval.Rmd` l'affiche
  avec `CAMPAGNE` et la surcharge active ; `etape_selection_longs` (quota_dp_fixe sous
  `REGISTRE_ACTIF`) : stop précoce si la campagne est inscrite, placé AVANT `charger_contexte_tirage`
  et tout calcul (message : changer d'identifiant, Restart, chunk de vidage ; le registre ne se vide
  jamais). Test SQLite : après C2 finalisée, `etape_selection_longs()` stoppe sans toucher aucun fichier
  (mtimes identiques).
- **§6 config locale** — `config_v8.R` : plus de défaut personnel ; `PATH_PROJET` = env
  `SCENARIOS_PMSI_PATH`, sinon `config_locale.R` (cherché sous `PATH_PROJET` si connu, sinon dans le
  répertoire courant) sourcé AVANT le bloc PROFIL et pouvant définir `SCENARIOS_PMSI_PATH` (variable R),
  `pschema` et toute valeur propre au poste ; sinon `stop()` nommant les deux mécanismes
  (`MESSAGE_PATH_PROJET_ABSENT`). Les deux lanceurs font le même bootstrap (config_locale.R du répertoire
  courant → `Sys.setenv`) avant de sourcer la config. `utils.R` : `pschema` retiré (commentaire ; aucune
  utilisation dans le v8). `config_locale.exemple.R` versionné (valeurs factices commentées) ;
  `config_locale.R` ajouté au `.gitignore`. Vérifié : tests (`test_helpers.R` pose désormais
  `SCENARIOS_PMSI_PATH` ; la suite SQLite et la démo passaient déjà par `creer_projet_stub` + env) et démo
  n'ont pas besoin de `config_locale.R`. Notebooks : commentaire `Sys.setenv(SCENARIOS_PMSI_PATH = "~/…")`
  remplacé par la règle. **Q41-Q42 soldées.**
- **§7 identifiants courts** — helpers G1 : `RECETTE_ID_COURTS = "id_courts_v1"`,
  `COLONNES_RECETTE_ID_COURTS = PIVOTS_COURTS` (mode_hospit, sexe, cage, ghm2, diag2, duree — ordre figé),
  `id_profil_courts_de(df)` = `"c"` + 15 hex du sha256 (concaténation `\r`, NA → "") ; `id_scenario_de`,
  `hash_das_de` communs. `etape_tirage_courts` : colonnes posées après `pmap_chunks` (avant habillage
  admin : les variantes d'habillage partagent l'`id_scenario`, comme les longs), jusqu'aux exports et à
  la revue (`formater_revue` reprend `id_scenario`). PAS d'inscription au registre. Tests helpers :
  valeur EN DUR `ce3839ff42c0f1ca`, préfixe, unicité, déterminisme, équivalence 2 / 2L, colonne
  manquante ; SQLite : export courts recalculable, `id_scenario` unique par (profil, variante) hors
  habillage, domaine disjoint des longs, revue renseignée. Identité bit à bit avec les anciens scripts
  d'entrée conservée (ils appellent l'étape courante).

- **Fuite d'état de session corrigée (découverte par le test d'identité)** — `etapes_v8.R :: etat_tirage()`
  utilisait `exists()` / `get()` avec héritage : un objet global homonyme (`rapport`, `revue`, laissés dans
  globalenv par l'ancien script d'entrée inline du test d'identité, ou par toute session précédente)
  était pris pour l'état de session — invisible tant que les deux flux produisaient la même revue,
  révélé par les identifiants courts (revue avec `id_scenario` NA). `inherits = FALSE` sur `etat_tirage`,
  `ctx` et `typo`. L'état de session ne passe plus que par `poser_tirage`.

### 20.3 Notebooks et démo

- **§2 `RUN_aval.Rmd` restructuré** (cycle de vie) : 0 session (CAMPAGNE + statut registre + surcharge)
  — carte des dossiers — 1 migration — 2 repartitionnement — 3 OUVRIR UNE CAMPAGNE (rappel `CAMPAGNE`
  + Restart, chunk de vidage déplacé ici, puis sélection) — 4 tirage — 5 palier OPTIONNEL gardé — 6
  habillage, finalisation, registre, rapport — 7 revue — 8 outils (rétro-inscription, registre,
  couverture DP, mémoire). Chaque chunk destructeur ou optionnel : en-tête « touche / ne touche
  JAMAIS / quand / quand pas ».
- **§3 carte des dossiers** : bloc « Architecture des fichiers d'une campagne » (PERMANENT vs PAR
  CAMPAGNE, écrit par / lu par, durée de vie) + encadré « Pourquoi deux répertoires d'exports » dans
  `RUN_aval.Rmd`, `RUN.md` et `VISITE_GUIDEE.md` (§3, style du document) ; le chunk de migration affiche
  le rappel.
- **§8 démo dans les notebooks** : `demo/session_demo.R` (mock pRatihque, base créée si absente,
  projet démo, surcharge « démo », env `SCENARIOS_PMSI_DEMO = 1`, campagne `SCENARIOS_PMSI_DEMO_CAMPAGNE`
  ; ne vide `demo/resultats/` que sous `SCENARIOS_PMSI_DEMO_RAZ`) ; `lancer_demo.R` réécrit dessus.
  Chunk `mode_demo` (eval=FALSE) en tête des deux Rmd ; chunks `session` : bannière « MODE DÉMO » quand
  actif, profil/surcharge posés seulement hors démo. Chunks non pertinents en démo marqués `demo=FALSE`
  avec en-tête explicite : `RUN.Rmd` sections 3.3-3.7 et tests (le cycle de campagne complet est
  `RUN_aval.Rmd`), `RUN_aval.Rmd` migration et palier. Corrections au passage : `ANS_CHOISIES <-
  ANS_HISTORIQUE` (le littéral `17:26` ne correspond à aucun périmètre réduit), `revue` lue en
  `read.csv2` (le fichier est écrit en csv2), `rapport` lu par `DATE_TAG`.
- `demo/executer_notebook.R [--raz] <Rmd>` : exécute les chunks dans l'ordre dans globalenv (chunk
  `opts` sauté, `mode_demo` exécuté, `demo=FALSE` sautés, `View` remplacé, graphiques vers `pdf(NULL)`),
  première erreur = code de sortie non nul. Pas de `rmarkdown::render` : les notebooks posent
  `eval = FALSE` globalement (un Knit ne doit jamais lancer le pipeline) et pandoc n'est pas requis.
  Mesuré : `RUN.Rmd` 11 chunks exécutés / 9 sautés en 0,4 min ; `RUN_aval.Rmd` 20 / 5 en 0,1 min ;
  corpus `scenarios_longs_tirage_v8_DEMO/`, registre `DEMO`, couverture 8 DP / 8.
- CI : deux étapes ajoutées après la démo (`--raz RUN.Rmd`, puis `RUN_aval.Rmd`). `demo/README.md` :
  section « Dérouler les notebooks en mode démo ».

### 20.4 Vérifications

| Passe | Résultat |
|---|---|
| `tests/test_helpers.R` avec / sans arrow | 312 / 309 |
| `tests/test_chaines_sqlite.R` avec / sans arrow | 148 / 148 (test d'identité avec les anciens scripts : hors colonnes d'identifiants courts, additives) |
| `demo/lancer_demo.R` | 0,5 min ; 320 longs, 879 courts |
| `demo/executer_notebook.R --raz RUN.Rmd` puis `RUN_aval.Rmd` | verts (mode démo) |

### 20.5 Questions (aucune action non autorisée)

- **Q48** — `DIR_FINAL` par campagne : les corpus produits AVANT ce lot (dossiers datés
  `scenarios_longs_tirage_v8_<date>/`) ne sont ni renommés ni reconnus par `etat_pipeline` (listés comme
  corpus de campagne « <date> ») ; les renommer à la main en `_<Cn>` et y poser un `_meta.yaml` ? Non fait.
- **Q49** (ACTÉE, section 21) — Stop précoce de la sélection : il bloque aussi la simple reprise d'une campagne déjà
  finalisée (relancer `tirage_scenarios_v8.R` après finalisation stoppe à la sélection). Comportement
  voulu (une campagne inscrite est close) ; sinon assouplir en « relecture autorisée si la sélection
  présente porte la même campagne ».
- **Q50** — Identifiants courts : `id_scenario` est partagé par les `NB_VARIANTES_ADMIN_COURTS` variantes
  d'habillage d'un même tirage (même convention que les longs) ; faut-il un suffixe d'habillage ?
- **Q51** — `config_locale.R` est cherché dans le répertoire courant quand `SCENARIOS_PMSI_PATH` est
  absent : depuis un autre répertoire (`Rscript /chemin/extraction…`), seul l'environnement fonctionne.
  Documenté ; alternative : localiser via `--file=` comme les scripts de la démo. Non fait.
- **Q52** — `RUN.Rmd` sections 3.3-3.7 : doublon raccourci de `RUN_aval.Rmd` (profil diagnostic) ; les
  retirer de `RUN.Rmd` au profit d'un renvoi ? Conservées, marquées `demo=FALSE`.
- **Q53** (ACTÉE, section 21) — Palier : `palier.R` conserve `REGISTRE_ACTIF` de la config (TRUE en production) ; une
  mesure inscrirait la campagne au registre si elle allait jusqu'à la finalisation. L'en-tête du chunk
  le dit (poser `REGISTRE_ACTIF <- FALSE` dans `palier.R`) ; faut-il l'imposer dans `palier_surcharge` ?

## 21. Lot « correctifs post-contrôle + robustesse lecture + parité courts »

Aucun changement de logique de calcul ; aucune chaîne base touchée.

### 21.1 Défaut arrow (constat d'environnement)

- `RUN_aval.Rmd`, chunk `corpus` : appel direct à `arrow::open_dataset` → « 'open_dataset' is not an
  exported object from 'namespace:arrow' » sous le repli mock (arrow partiel, sans datasets), constaté en
  exécutant `demo/executer_notebook.R` sans arrow réel (`RUN.Rmd` passait, `RUN_aval.Rmd` non). La CI
  installait toujours arrow : le chemin de repli n'était jamais exercé sur les notebooks.
- Remède : helpers H4 `lire_corpus_final(campagne = CAMPAGNE, populations = NULL, colonnes = NULL,
  dir_corpus = …)` — lecteur unique du corpus final, même mécanique de repli que `lire_catalogue`
  (dataset arrow si `arrow_dataset_disponible()`, rbind des parts sinon ; NULL si absent). Les deux
  notebooks balayés : plus aucun appel direct `arrow::open_dataset` / `write_dataset` (garde dans
  `tests/test_helpers.R` : grep sur les deux Rmd).
- CI : matrice `arrow: [avec-arrow, sans-arrow]` sur le job unique — les deux jobs enchaînent les deux
  suites, la démo et les deux notebooks ; le job sans arrow vérifie qu'arrow est bien absent.

### 21.2 Q49 actée — reprise d'une campagne close

`etape_selection_longs` (quota_dp_fixe sous `REGISTRE_ACTIF`), campagne déjà au registre : si une
sélection est présente sur disque ET que `meta_tirage.yaml` porte la même campagne (méta par
population présentes) → relecture normale, message « déjà inscrite au registre (N scénarios le
<date>) ; sélection relue, aucune nouvelle sélection (reprise sûre) » ; sinon (aucune sélection, ou
sélection d'une autre campagne) → stop « campagne CLOSE (…) ; ouvrez une nouvelle campagne — section 3
du notebook ». Aucun re-tirage possible dans les deux cas (la sélection relue ne re-tire jamais).
Tests SQLite : (a) relance complète de `tirage_scenarios_v8.R` après finalisation + registre → vert,
no-op (sélection relue, chunks sautés, corpus repris, registre inchangé) ; (b) campagne inscrite sans
sélection → stop ; (c) sélection d'une autre campagne → stop.

### 21.3 Q53 actée — le palier n'écrit jamais au registre

Chunk `palier_surcharge` : `palier.R` généré contient d'office `REGISTRE_ACTIF <- FALSE` (plus une
suggestion). Défense en profondeur : `etape_registre_campagne()` stoppe si `palier_actif()`. En-têtes
des chunks de palier mis à jour. Tests : grep du chunk (helpers) ; `etape_registre_campagne` sous
`PALIER_ACTIF` → stop (SQLite).

### 21.4 Chunks de lecture robustes

Helpers H4 : `lire_si_present(chemin, produit_par, mode = "auto", nom)` — absent → « <fichier> absent
— produit par <étape>, pas encore exécutée dans ce profil (voir etat_pipeline()) », NULL invisible ;
présent → lecture selon l'extension (txt lignes ; csv avec détection `;` → read.csv2 ; parquet ; yaml),
`mode = "chemin"` rend le chemin résolu ; `dernier_fichier(dossier, motif)` pour les motifs datés (le
plus récent, NA sinon). Chunks passés au helper : `RUN.Rmd` — `apports` (diagnostic_apports,
recouvrement, diagnostic_memoire), `catalogue` (rapport d'extraction, le plus récent), `couverture_dp`
(partiels manquants signalés, distribution_e660), `revue` (echantillon_revue csv2, top30) ;
`RUN_aval.Rmd` — `verif_repartitionnement` (sidecar), `verif_selection` (meta_tirage, stats par
population), `rapport` (rapport le plus récent), `revue`, `corpus` (`_meta.yaml` + `lire_corpus_final`).
Non modifiés car déjà sûrs : `migration_catalogue` (méta lue après localisation), `tirage_parallele`
(sidecars testés), `session`/`registre_etat` (`lire_registre` vide-safe), `lire_catalogue` (stop
actionnable). Tests : helper sur absent / NA / chaque mode ; le chunk `rapport` réel de `RUN_aval.Rmd`
évalué avant finalisation (dossier vide) → message, aucune erreur (SQLite).

### 21.5 Branche courts : parité de performance

- `etape_tirage_courts(chunk_range = NULL)` : plage passée à `pmap_chunks` (`assembler` = FALSE en
  plage) ; message « plage i..j tirée ; assemblage, habillage et export à la fin : relancer sans plage » ;
  la bannière affiche la plage. Mode d'emploi identique aux longs (RUN.md, RUN.Rmd chunk `courts`).
- `pmap_chunks` : débit par chunk déjà imprimé pour tout préfixe ; ajout de l'extrapolation tous les 10
  chunks traités dans la session (« restant dans la plage : n ≈ x min au débit moyen ») — bénéficie aux
  deux branches.
- Tests SQLite : plages 1..1 + 2..n = tous les chunks, aucun export en plage ; run complet après
  suppression d'un chunk d'une plage == run initial bit à bit ; débit imprimé. Helpers : 25 chunks →
  2 bannières d'extrapolation (restant 15 puis 5).
- Profilage rapide non réalisé (pas d'environnement réel ici) : la piste évidente est consignée en Q54.

### 21.5b Défaut latent révélé par le test Q49 (a)

`finalisation_fixe`, rapport, bloc « 30 DP les plus proches de l'épuisement » : `sf$stats` est NULL
quand `etape_selection_longs()` a RELU la sélection dans la même session que la finalisation sous
registre (stats de sélection non recalculées à la relecture) → `dplyr::filter` sur NULL, erreur R
brute. Jamais atteint auparavant (les tests relisaient sous registre inactif, ou via
`relire_selection_longs` qui laisse `selection_fixe` vide et saute tout le bloc). Correctif : note
explicite dans le rapport à la place de la table (les stats restent disponibles dans
`selection_longs/<population>/selection_longs_stats_dp.csv`).

### 21.6 Vérifications

| Passe | Résultat |
|---|---|
| `tests/test_helpers.R` avec / sans arrow | 320 / 317 |
| `tests/test_chaines_sqlite.R` avec / sans arrow | 154 / 154 |
| démo + notebooks AVEC arrow ; notebooks + démo SANS arrow (repli mock RDS) | verts (le défaut 21.1 est reproduit puis corrigé sur ce chemin) |

### 21.7 Questions

- **Q54** — Point chaud probable de `sample_das_court` (hors tirages) : `candidats_chroniques` puis
  `filtre_das_ghm_c` sont recalculés à chaque pivot alors que la strate (diag2, sexe, cage) se répète
  entre pivots (mode_hospit, ghm2, duree différents) ; un cache par strate (comme `indexer_ref_chronique`
  pour les longs) amortirait le coût fixe. Non fait : cœur doctrine, décision attendue.
- **Q55** — `lire_corpus_final` charge le corpus en RAM (500 000 lignes attendues : acceptable ;
  `colonnes = c("population", "DPEC")` dans le chunk `corpus`). Faut-il une variante en flux par parts
  pour des corpus plus grands ?
- **Q56** — CI : la matrice double le temps machine (~9 min par job) ; conserver les deux jobs sur chaque
  push, ou le job sans arrow sur `push main` seulement ?

## 22. Chantier « livrable unique + nommage + arborescence par étapes »

Décisions utilisateur actées : livrable unique par campagne ; règle « nom stable, date dans le méta » ;
renommage des fichiers de code ; NOUVEAU répertoire de travail (vide au départ) ; arborescence calquée
sur les étapes ; PARTAGE MAXIMAL entre profils ; réorganisation SUR PLACE de l'existant. Aucun changement
de logique de tirage ; aucune chaîne base touchée ; `tests/ancien_20260914/` intact (shims de test).

### 22.1 Renommage des fichiers de code (commit dédié 7eb0823)

`config_v8.R` → `config.R`, `helpers_v8.R` → `helpers.R`, `etapes_v8.R` → `etapes.R`,
`extraction_associations_codes_v8.R` → `extraction.R`, `tirage_scenarios_v8.R` → `tirage.R` (`git mv`) ;
toutes les références mises à jour (sources, notebooks, tests, démo, CI, README, VISITE_GUIDEE, RUN.md,
messages, `config_locale.exemple.R`) ; `MODIFICATIONS_V8.md` garde son nom ; préfixes des chunks
inchangés. Le test d'identité copie les instantanés figés sous leur nom d'origine et écrit des shims
`config_v8.R` / `helpers_v8.R` (qui sourcent les nouveaux noms) dans son projet temporaire. 4 passes vertes
(helpers 320 / 317, SQLite 154 / 154), démo et notebooks verts au commit.

### 22.2 Arborescence par étapes, partage maximal (§1)

- Bloc UNIQUE de chemins dans `config.R`, après les surcharges : `PATH_RESULTS` (posable par `config_locale.R`
  ou une surcharge ; jamais hérité d'un source précédent), magasins partagés `DIR_PARTIELS` (`00_partiels/`),
  `DIR_REFERENCES` (`10_references/`), `DIR_CATALOGUE_M` (`20_catalogue/`), `DIR_COURTS` (`30_courts/`),
  `DIR_DIAGNOSTICS` (`90_diagnostics/`) — chacun surchargeable par profil via `CHEMINS_SURCHARGES$<magasin>`
  (soupape, non utilisée par défaut) ; par profil `DIR_PROFIL`, `DIR_CAMPAGNES` (`40_campagnes/`),
  `DIR_REGISTRE_M` (`50_registre/`), `DIR_EXPORT_FINAL` (`60_export_final/`). `EXPORTS_DIR`, `PARTIELS_DIR`,
  `CHUNKS_DIR` supprimés. Accesseurs dérivés dans `etapes.R` (`DIR_*()` / `FICHIER_*()`) : aucune autre
  concaténation de chemin.
- Justification : lisibilité par étapes (le numéro = l'ordre du flux) ; doctrine du partage = « partagé tout
  objet qui ne dépend que de paramètres, pas du profil ; la garde à chaque chargement ».
- `etat_pipeline()` : colonne [partagé] / [profil] / [session], gardes en écart signalées, livrables listés ;
  carte des dossiers dans `RUN.md`, `RUN_aval.Rmd` (§0), `VISITE_GUIDEE.md` (§3).

### 22.3 Gardes des magasins partagés (§1bis)

Helpers I1 : `CLES_MAGASINS` (partiels : clés bloquantes historiques ; références : les 6 clés ex-Q13 ;
catalogue : périmètre `ANS_HISTORIQUE` / `TYPES_ETBS_LONGS` + `SEUIL_PIVOT` + conversion + clés amont ;
courts : `AN_REF` + paramètres courts + seed + chunking), `meta_magasin()`, `verifier_magasin()` (message :
clés en écart magasin / courant, drapeau `FORCER_*`, soupape `CHEMINS_SURCHARGES`, et pour le catalogue
l'issue « aligner ANS_HISTORIQUE / TYPES_ETBS_LONGS sur la décision de périmètre »). Appliquée à chaque
chargement (`garder_magasin` dans `etapes.R` : refs, catalogue, courts) et à chaque écriture ; régénération
seulement sous `FORCER_PARTIELS` / `FORCER_REFS` / `FORCER_CATALOGUE` / `FORCER_COURTS` (config).
`etape_catalogue` devient idempotente (magasin à jour ⇒ sauté). La machinerie de migration inter-profils
(`localiser_catalogue`, `condition_q13`, `fichiers_migration_catalogue`, chunk `migration_catalogue`) est
RETIRÉE ; `verifier_partiels_meta` passe par `verifier_magasin` ; `message_catalogue_absent` simplifié.

### 22.4 Livrable unique par campagne (§2)

`etape_finalisation` → `<profil>/60_export_final/scenarios_<C>.parquet` + `scenarios_<C>_meta.yaml` : longs
(toutes populations, colonne `population`) ET courts (relus depuis `30_courts/` avec garde, embarqués ;
provenance et méta du magasin au méta du livrable) en union de schémas (helpers I2 : `modele_schema`,
`harmoniser`, `type_commun` — colonne présente dans les deux branches avec des types différents ⇒
numeric si integer/numeric, sinon texte : `age` est un entier chez les courts et une classe lt_18/ge_18
chez les longs ; documenté au méta), `branche` = long / court en tête, ordre des colonnes par familles
(`FAMILLES_COLONNES` : identité, profil clinique, contexte, diagnostics, habillage, typologie, traçabilité,
audit, autres). Repli parts `scenarios_<C>/part_XXXX.parquet` au-delà de `SEUIL_MONOFICHIER` (5e6) ;
`lire_corpus_final` (H4) lit les deux formes, filtre branche / population / colonnes (repli mock inclus).
Garde-fous conservés (`verifier_dossier_final` sur le méta du livrable) ; relancée sans lots habillés,
reconstruit depuis les chunks (habillage relancé, aucun re-tirage). Revue tirée du livrable unifié
(`echantillonner_livrable`, `NB_REVUE` = 50, `PART_REVUE_COURTS` = 0,5 : deux branches, proportion
configurable) ; rapport `rapport_<C>.txt` avec section « L. Livrable unique » (volumes par branche,
familles) ; `top30_das_par_cmd_<C>.csv` ; `SEUIL_EXPORT_MONOFICHIER` remplacé par `SEUIL_MONOFICHIER`.
Le mode historique (quota_dp / catalogue_complet) produit le même livrable (longs de session + courts).

### 22.5 Nommage (§3) — table ancien → nouveau

| Ancien | Nouveau |
|---|---|
| `results/partiels/`, `partiels_meta.yaml` | `00_partiels/`, `_meta.yaml` |
| `exports*/<ref>.parquet` : `distribution_e660`, `pivots_courts`, `v_admin_courts`, `v_admin_longs`, `referentiel_substitution_imprecis`, `referentiel_paires_chroniques` | `10_references/ref_distribution_e660`, `ref_pivots_courts`, `ref_v_admin_courts`, `ref_v_admin_longs`, `ref_substitution_imprecis`, `ref_paires_chroniques` (+ `_meta.yaml`) |
| `exports*/catalogue_longs_seuil.parquet` (+ `_meta.yaml`), `catalogue_longs_seuil/` + `_sidecar.yaml`, `rapport_extraction_v8_<date>.txt` | `20_catalogue/catalogue_longs_seuil.parquet` (+ méta), `catalogue_longs_seuil/` + `_meta.yaml`, `rapport_extraction.txt` |
| `exports*/chunks/courts_chunk_*`, `scenarios_courts_v8_<date>.parquet` | `30_courts/chunks/…`, `30_courts/scenarios_courts.parquet` + `_meta.yaml` |
| `exports*/diagnostic_apports.csv`, `recouvrement.csv`, `diagnostic_memoire.csv` | `90_diagnostics/…`, `diagnostic_memoire_<profil>.csv` |
| `exports*/selection_longs/`, `meta_tirage.yaml`, `chunks/<pop>/`, `habille/` | `<profil>/40_campagnes/<C>/selection/` (+ `_meta.yaml`, `<pop>/_meta.yaml`), `chunks/`, `habille/` |
| `exports/registre_tirages/` | `<profil>/50_registre/registre_tirages/` |
| `scenarios_longs_tirage_v8_<C>/<pop>/part_*` (+ monofichier daté), `scenarios_courts` séparés, `rapport_v8_<date>.txt`, `echantillon_revue.csv`, `top30_das_par_cmd.csv` | `<profil>/60_export_final/scenarios_<C>.parquet` + `_meta.yaml` (livrable unique), `rapport_<C>.txt`, `echantillon_revue_<C>.csv`, `top30_das_par_cmd_<C>.csv` |

`DATE_TAG` supprimé de la config ; `chemin_export`, `chemin_export_lecture`, `resoudre_export_date`
RETIRÉS (la date vit dans les métas et en première ligne des `.txt`) ; `message_courts_absent` réécrit
(magasin partagé). Le code ne lit QUE les nouveaux noms : les anciens sont convertis une fois par la
réorganisation.

### 22.6 Réorganisation sur place (§4)

Helpers I3 `planifier_reorganisation(inventaire, migrer_registre)` (plan pur : reconnus → destination et
action, ignorés avec motif, non reconnus ; doublons datés ou inter-profils : le plus récent retenu ;
registre reconnu seulement si `migrer_registre`, jamais depuis `exports_diagnostic/`), `ANCIENS_NOMS_REFS`,
`imprimer_plan_reorganisation`. `etapes.R :: etape_reorganiser(dossier = PATH_RESULTS/_a_reorganiser,
mode = "plan" | "executer", migrer_registre = FALSE)` : plan = rien déplacé ; executer = copie depuis
`_a_reorganiser/` (intact), conversion des métas (partiels ; catalogue : sidecar + clés du magasin reprises
du méta d'origine ; références et courts : méta reconstruit depuis le méta du catalogue d'origine ou la
config, date d'origine conservée), vérifications imprimées, idempotente, garde-fou magasin différent déjà
présent ⇒ stop. `RUN_aval.Rmd` §1 : deux chunks (plan ; executer derrière `JE_CONFIRME_REORGANISATION`,
en-tête sur `migrer_registre`) ; `RUN.md` : procédure complète de changement de répertoire.

### 22.7 Tests

- Helpers : `verifier_magasin` (ok / écart / message / vecteurs), `meta_magasin`, messages, plan de
  réorganisation sur un inventaire encombré (doublons datés et inter-profils, transitoires, inconnus,
  `migrer_registre`), `lire_corpus_final` monofichier et parts, `modele_schema` / `harmoniser` /
  `familles_colonnes` / `echantillonner_livrable`, garde « aucune résolution de dates ni DATE_TAG ».
- SQLite : chaque étape écrit / lit aux emplacements §1 ; garde du catalogue à l'extension du périmètre
  (stop puis `FORCER_CATALOGUE`) ; catalogue sauté à paramètres identiques ; **deux profils sur le MÊME
  `PATH_RESULTS`** (production surchargeant `PATH_RESULTS` du projet diagnostic) : partiels, refs, catalogue
  relus sans recalcul, aucun fichier recréé ; divergence simulée d'une clé ex-Q13 (`SEUIL_REF_DAS`) ⇒ stop
  nommant la clé ; soupape `CHEMINS_SURCHARGES$references` ⇒ divergence autorisée ; livrable unique
  (deux branches, union de schémas, NA typés, volumes == méta == rapport, repli parts + relecture identique,
  idempotence, reconstruction depuis les chunks, C1 puis C2 intacts) ; nommage sans date ; identité avec
  les anciens scripts d'entrée (refs anciens noms → `ref_*`, courts hors identifiants, longs hors colonnes
  d'union, sélection, top30 ; la revue, désormais tirée du livrable unifié, n'est plus comparable) ;
  réorganisation sur une copie ENCOMBRÉE (plan : 3 tables, rien déplacé ; executer == plan ; idempotence ;
  garde-fou ; pipeline déroulé ensuite SANS re-extraction sous mock interdit, campagne C3 sous registre
  migré).

### 22.8 Vérifications

| Passe | Résultat |
|---|---|
| `tests/test_helpers.R` avec / sans arrow | 329 / 326 |
| `tests/test_chaines_sqlite.R` avec / sans arrow | 171 / 171 |
| démo + notebooks (`RUN.Rmd`, `RUN_aval.Rmd`) avec / sans arrow | verts (arborescence par étapes sous `demo/resultats/`, livrable `production/60_export_final/scenarios_DEMO.parquet`) |

### 22.9 Questions (aucune action non autorisée)

- **Q57** — Garde du catalogue sur le périmètre : `etape_catalogue(ans, etbs)` avec un périmètre différent
  de la config est accepté (avertissement) mais le catalogue n'est chargeable qu'avec une config alignée.
  Voulu (la décision de périmètre doit être portée dans la config du profil) ; sinon assouplir en
  « périmètre = décision, non gardé ».
- **Q58** — `age` : entier chez les courts, classe lt_18 / ge_18 chez les longs ; unifié en texte dans le
  livrable. Renommer la colonne des longs (`age_classe`) changerait la recette d'identifiant `id_v1` :
  non fait.
- **Q59** — Livrable en mémoire : le monofichier est construit en RAM (courts + tous les lots) ; en parts,
  chaque part est écrite au fil de l'eau mais les lots restent en liste jusqu'à l'écriture. Pour un corpus
  bien au-delà de `SEUIL_MONOFICHIER`, une écriture en flux stricte serait à prévoir.
- **Q60** — Réorganisation : le méta des références est reconstruit depuis le méta du catalogue d'origine
  (6 clés), celui des courts depuis la config courante ; si les courts avaient été tirés sous d'autres
  paramètres, le méta ne le sait pas (date d'origine conservée). `FORCER_COURTS` au moindre doute ?
- **Q61** — Anciens corpus (`scenarios_longs_tirage_v8_*`) volontairement ignorés par la réorganisation
  (ancienne génération) : faut-il un convertisseur vers le livrable unique pour les campagnes passées ?
- **Q62** — `SEUIL_EXPORT_MONOFICHIER` remplacé par `SEUIL_MONOFICHIER` (défaut 5e6) ; les surcharges
  personnelles qui posaient l'ancien nom sont sans effet (variable ignorée). À vérifier dans `palier.R` /
  `campagne.R` locaux.
- **Q63** — Préfixe `c` des identifiants courts : `c` est aussi un chiffre hexadécimal, un `id_profil` long peut
  commencer par `c` ; le préfixe n'est donc pas un discriminant à lui seul (la colonne `branche` du livrable l'est).
  Constaté en écrivant les tests du livrable ; changer le préfixe (ex. `k`) changerait la recette `id_courts_v1`.
  **Actée (lot « trois niveaux de paramètres + préfixe courts », §23.4)** : préfixe `k`, corrigé avant toute circulation.

## 23. Lot « trois niveaux de paramètres + préfixe courts »

Deux compléments au chantier arborescence (§22) : la séparation stricte des paramètres (doctrine / poste /
campagne) et la correction du préfixe des identifiants courts (Q63) tant qu'aucun livrable n'a circulé. Aucun
changement de logique de tirage hors la recette `id_courts_v1` ; les chaînes dbplyr sont intactes.

### 23.1 Trois niveaux de paramètres (§1)

| Niveau | Fichier | Contenu | Fréquence de changement | Versionné |
|---|---|---|---|---|
| 1 doctrine | `config.R` | seuils, profils, DÉFAUTS documentés de `CAMPAGNE`, `NB_CRH_CIBLE`, `NB_LIGNES_PAR_DP`, `REGISTRE_ACTIF`, `PLAFONDS_DPEC` | par chantier | oui |
| 2 poste | `config_locale.R` | racine du dépôt (`SCENARIOS_PMSI_PATH`), `PATH_RESULTS`, `pschema` | à l'installation | non |
| 3 exploitation | `campagne.R` OU `palier.R` | identifiant, budget, k, registre / budget de palier | par campagne, par palier | non |

Ordre de chargement (en tête de `config.R`) : défauts → `config_locale.R` (avant le bloc PROFIL) → surcharge
`SCENARIOS_PMSI_SURCHARGE` (`campagne.R` OU `palier.R`, après le bloc PROFIL ; surcharge démo = troisième cas) →
dérivés → vérifications → `set.seed`.

- **Helpers, section J** (purs) : `PARAMETRES_CAMPAGNE` ; `contenu_surcharge_campagne(campagne, nb_crh_cible,
  nb_lignes_par_dp, registre_actif, plafonds_dpec)` (entiers écrits avec `L`, identifiant validé
  `[A-Za-z0-9_-]`, marqueur `SURCHARGE_CAMPAGNE_ACTIVE <- TRUE`, `PLAFONDS_DPEC` seulement s'il est ajusté) ;
  `contenu_surcharge_palier(nb_crh_cible)` (marqueur `PALIER_ACTIF <- TRUE`, `REGISTRE_ACTIF <- FALSE` imposé, Q53) ;
  `type_surcharge(lignes)` → `palier` / `campagne` / `autre` (démo) / `aucune`, sur les lignes hors commentaires ;
  `verifier_exclusivite_surcharges(type_demande, chemin_actif, lignes_actives)` → refus avec message disant lequel
  retirer et comment (`vider_palier` ou `Sys.setenv(SCENARIOS_PMSI_SURCHARGE = "")` + Restart R) ;
  `sources_parametres(noms, lignes_surcharge, chemin)` → `défaut config` / `surcharge <type> (<fichier>)`.
- **Étapes** : `ecrire_surcharge_campagne(...)` et `ecrire_surcharge_palier(...)` (même mécanique : écriture du
  fichier, `Sys.setenv(SCENARIOS_PMSI_SURCHARGE)`, message « surcharge écrite — Restart R puis chunk session ») ;
  réécrire la surcharge active sur elle-même est accepté (corriger un budget) ; `campagne_active()` ;
  `surcharge_active()` qualifie désormais aussi la campagne ; `afficher_sources_campagne()` (valeur effective
  et source de chaque paramètre), appelé par le chunk `session`.
- **Notebook `RUN_aval.Rmd`** : chunk `ouvrir_campagne` en tête du §3 (paramètres EN CLAIR : `CAMPAGNE_A_OUVRIR`,
  `NB_CRH_CIBLE_CAMP`, `NB_LIGNES_PAR_DP_CAMP`, `REGISTRE_ACTIF_CAMP`, `PLAFONDS_DPEC_CAMP` optionnel) ; le
  chunk `session` ne pose plus `SCENARIOS_PMSI_SURCHARGE = ""` (la surcharge posée par `ouvrir_campagne` ou
  `palier_surcharge` survit au Restart R ; remise à vide documentée en commentaire) ; `palier_surcharge` passe par
  `ecrire_surcharge_palier(100000L)`. Le cycle de campagne documenté commence par `ouvrir_campagne`.

### 23.2 Frontière de `config.R` (§2)

Balayage : aucun chemin personnel, pschema ou identifiant ; les valeurs de campagne y sont explicitement
marquées `DÉFAUT` et renvoient à `campagne.R`. Garde dans la suite helpers : les lignes hors commentaires de
`config.R` ne contiennent ni `~/`, `/home/`, `/Users/`, `commun/`, ni `pschema`. `config_locale.exemple.R`
réécrit : une ligne par clé (`SCENARIOS_PMSI_PATH`, `PATH_RESULTS`, `pschema`) — rôle, exemple factice, qui la
fournit — et la ligne multi-utilisateurs (chacun son `config_locale.R`, magasins partagés communs, tables
temporaires disjointes par `pschema`).

### 23.3 Exclusivité palier / campagne

Un seul fichier de surcharge à la fois : `ecrire_surcharge_campagne` s'arrête si la surcharge active est un palier
(message : chunk `vider_palier`), `ecrire_surcharge_palier` s'arrête si c'est une campagne (message : `Sys.setenv`
+ Restart R ; `campagne.R` peut rester sur disque, il n'est actif que par la variable). La surcharge démo
(`demo/resultats/surcharge_demo.R`, type `autre`) est hors exclusivité : les notebooks en mode démo restent verts.

### 23.4 Préfixe des identifiants courts (Q63 actée)

`id_courts_v1` : `id_profil` = `k` + 15 hex (`k` hors alphabet hexadécimal : l'identifiant dit sa branche à lui
seul ; aucun identifiant long, 16 hex, ne peut commencer par `k`). Justification : corrigé avant toute circulation
d'un livrable. Recette, commentaire figé, valeur de test en dur (`ke3839ff42c0f1ca` pour la ligne de référence),
conventions documentées (RUN.md, VISITE_GUIDEE.md) mis à jour ; `id_v1` longs inchangés.

### 23.5 Tests

- Helpers (+6) : contenu de `campagne.R` (marqueur, entiers `L`, rechargement par `sys.source` donnant des entiers),
  contenu de `palier.R`, `type_surcharge` (dont marqueur en commentaire = `autre`), exclusivité dans les deux sens et
  cas neutres (même type, démo, aucune), `sources_parametres` dans les trois cas, garde grep de `config.R` ;
  assertion notebook mise à jour (`palier_surcharge` via `ecrire_surcharge_palier`, `ouvrir_campagne` en clair,
  aucun `CAMPAGNE <-` en dur dans le notebook) ; préfixe `k` : valeur en dur, tout id court commence par `k`,
  aucun id long ne le peut (alphabet strict).
- SQLite (+4, fichiers en tempdir) : écriture de `campagne.R` par `ecrire_surcharge_campagne` (contenu attendu,
  variable posée, message) ; palier refusé sous campagne active ; surcharge retirée → palier accepté → campagne
  refusée → palier retiré → campagne acceptée ; sources affichées en session (`campagne.R` active vs aucune) ;
  motifs `^k[0-9a-f]{15}` sur le livrable et la revue.
- Démo et notebooks (`executer_notebook.R`, ± arrow) : le chunk `ouvrir_campagne` est marqué `demo=FALSE` comme
  `palier_surcharge` (Q64) ; le chunk `session` appelle `afficher_sources_campagne()` sous la surcharge démo
  (type `autre` : `CAMPAGNE` et `NB_CRH_CIBLE` affichés `surcharge autre (surcharge_demo.R)`, le reste `défaut config`).

### 23.6 Vérifications

Voir le compte rendu de livraison (passes helpers ± arrow, SQLite ± arrow, démo, notebooks ± arrow).

### 23.7 Questions (aucune action non autorisée)

- **Q64** — En mode démo, le chunk `ouvrir_campagne` écrirait `campagne.R` dans la copie du projet démo et poserait
  `SCENARIOS_PMSI_SURCHARGE` par-dessus la surcharge démo (perte de `PATH_RESULTS` démo). Il est donc marqué
  `demo=FALSE` comme `palier_surcharge` ; la démo reste pilotée par `SCENARIOS_PMSI_DEMO_CAMPAGNE`. À confirmer.
- **Q65** — `PLAFONDS_DPEC` dans `campagne.R` est écrit par `deparse` (liste nommée) ; les autres ajustements de
  doctrine (seuils, `CHUNK_SIZE_FIXE`, `SEUIL_MONOFICHIER`) restent hors du chunk `ouvrir_campagne` : une surcharge
  manuelle de `campagne.R` est possible mais non documentée comme voie officielle.
- **Q66** — La variable `SCENARIOS_PMSI_SURCHARGE` survit au Restart R mais pas à une nouvelle session RStudio :
  après réouverture, relancer `ouvrir_campagne` (réécriture identique, acceptée) ou poser la variable à la main ;
  la session affiche `défaut config` partout dans ce cas, ce qui est le signal.

## 24. Chantier « courts en campagnes + habillage robuste »

Décisions actées : les séjours courts ont le MÊME STATUT que les longs dans le corpus (leur traitement diffère —
saturation des DAS sous-codés en routine — pas leur rôle) ; ils entrent dans l'économie des campagnes ; adoption de C1
= longs + courts historiques SANS re-tirage ; tirable courts extensible multi-années ; correctif du défaut d'habillage
TROUVÉ EN REVUE CLINIQUE. Aucun changement des doctrines de tirage (saturation, diabète, I10, dedup de catégorie) ni
des recettes d'identifiants (`id_v1`, `id_courts_v1`).

### 24.1 Modèle : les pivots courts = le catalogue des courts (§1)

- `30_courts/` = le magasin du TIRABLE : `ref_pivots_courts.parquet` (écrit par `etape_refs`, accesseur `FICHIER_REF` :
  le seul `ref_*` hors `10_references`) + `_meta.yaml` (clés `ANS_COURTS`, `SEUIL_PIVOT`, `DUREE_COURTS`, `PIVOTS_COURTS`,
  conversion ; `FORCER_COURTS` régénère les pivots) ; plus un corpus tiré. `scenarios_courts.parquet` y reste comme
  corpus courts HISTORIQUE (dé-daté par la réorganisation, méta `scenarios_courts_meta.yaml` avec la date d'origine),
  matière de l'adoption, jamais re-tiré.
- `etape_tirage_courts(chunk_range, budget = NB_CRH_CIBLE_COURTS, ratio = RATIO_COURTS)` devient une ÉTAPE DE CAMPAGNE
  (après `etape_selection_longs`) : budget = `NB_CRH_CIBLE_COURTS` (absolu) ou `RATIO_COURTS` × volume longs attendu de la
  sélection (`budget_courts`), réparti sur les pivots AU POIDS `n` aux plus forts restes (`repartir_budget_pivots`, remise
  au niveau pivot : un pivot reçoit `nb_tirages` variantes) ; variantes numérotées PAR PIVOT (`pivots_sous_registre` :
  `variante_debut` = `variante_max` + 1, `hash_exclus`) ; dédoublonnage souple et exclusion des hash du registre dans
  `sample_das_court` (mêmes mécaniques que `sample_das_long`, doctrine de tirage intacte) ; typologie DPEC/TPEC (vraie
  durée, âge tiré), population, lettre, campagne ; habillage admin par `habiller_admin` (strate = les 6 pivots, stop
  nominatif) ; sorties `40_campagnes/<C>/chunks_courts/` (transitoires) et `habille/courts/scenarios_courts.parquet` +
  `_meta.yaml` (budget, source, gardés / demandés, pivots vierges / recyclés, seed). Seed des courts dérivé de la
  campagne (`seed_courts`). Bannière : campagne, budget courts, source (ratio / absolu), surcharge active.
- `RATIO_COURTS <- 1.0` (config, commenté « provisoire — à calibrer avec l'équipe apprentissage », point ouvert du
  consortium, Q67) ; `NB_CRH_CIBLE_COURTS <- NULL` (NULL = ratio). Les deux exposés dans le chunk `ouvrir_campagne`
  (`contenu_surcharge_campagne` : écrits seulement s'ils sont posés) et dans `PARAMETRES_CAMPAGNE` (sources affichées).
- `NB_TIRAGES_COURTS` conservé (héritage : corpus courts FIXE adopté en C1), inutilisé par le tirage par campagne.

### 24.2 Tirable courts multi-années (§1bis)

- `ANS_COURTS <- NULL` (config ; NULL = `AN_REF`, résolu après les surcharges) ou vecteur d'années : `ref_pivots_courts`
  ET les refs de saturation courts (`ref_das_chronique` → `ref_distribution_e660`, `ref_nb_chroniques`) et
  `ref_v_admin_courts` (`REFS_COURTS`) sont construits sur le CUMUL des années — pivots cumulés EN BASE (chaîne nouvelle,
  seuil rejugé sur le cumul, écart B6) ; refs chroniques et v_admin = chaînes v7 par année puis addition (`reagreger`) /
  `distinct` en R (tables agrégées, résultat identique à une addition en base ; les chaînes restent intactes).
  `ref_comp_diabete`, `ref_das_aigu`, `ref_paires_chroniques`, `ref_substitution_imprecis`, `ref_v_admin_longs`
  restent sur `AN_REF` (Q68).
- Résolution des besoins : `resoudre_besoins(..., ans_courts, refs_courts)` → `annees_a_preparer` inclut `ANS_COURTS`
  quand une ref du tirable manque, `annees_das_chronique` (vecteur) remplace le booléen unique ; `etape_prep_data` et
  `etape_refs` préparent `prep_data` / `prep_das_chro` des années nécessaires.
- Métas : `ANS_COURTS` clé des magasins `courts` et `references` ; les ids des pivots sont des hash de contenu
  (`id_courts_v1`) : stables sous extension — pivots existants inchangés au registre, nouveaux pivots vierges.

### 24.3 Registre commun, mêmes règles (§2)

- `COLONNES_REGISTRE` + `branche` ("long" / "court") ; `normaliser_registre` : les registres écrits avant sont relus avec
  `branche = "long"` implicite (`lire_registre` fichier par fichier, plus de dataset arrow : schémas hétérogènes) ;
  agrégats `par_branche`, `par_campagne` (`nb_longs`, `nb_courts`) ; `statut_campagne_registre(…, branche)`.
- `ecrire_registre_campagne` : idempotent si identique (hors date) ; EXTENSION append-only acceptée seulement si toutes les
  lignes existantes sont conservées à l'identique et que les ajouts sont d'une branche absente du fichier (courts adoptés
  après une rétro-inscription des longs) ; toute autre différence → stop, rien réécrit.
- Recyclage courts = variantes nouvelles directement (pas de notion de « pivot vierge d'abord » : les pivots sont peu
  nombreux et destinés à resservir) — numérotation après `variante_max`, hash déjà enregistrés exclus, aucun re-tirage.
- `etape_registre_campagne` inscrit les deux branches (courts via `registre_depuis_courts` : un scénario par
  `id_scenario`, variantes d'habillage repliées) ; une branche absente est signalée ; `etat_pipeline` agrège par branche.

### 24.4 Séquence de campagne et livrable (§3)

- `tirage.R` : sélection → courts → DAS longs → habillage → finalisation (les courts ont besoin du volume attendu).
- `etape_finalisation` embarque les courts DE LA campagne (`charger_courts_campagne` : absents mais chunks présents →
  reconstruction sans re-tirage ; rien → message actionnable) ; méta : `volumes` par branche (lignes, scénarios),
  `ratio_courts_realise` (scénarios courts / scénarios longs), `ratio_courts_cible`, `habillage_longs` ; rapport :
  section « C. Séjours courts de la campagne » et « 5b. Habillage admin ».
- Le vidage d'ouverture de campagne (`nouvelle_campagne`) couvre `chunks_courts/` et `habille/courts/` (tout
  `40_campagnes/<Cn>/`) ; le registre, jamais. Chunk `ouvrir_campagne` : `RATIO_COURTS_CAMP`, `NB_CRH_CIBLE_COURTS_CAMP`.
  RUN_aval.Rmd §4b (chunk `tirage_courts`), carte des dossiers, RUN.Rmd (Étape 2 = références dont le tirable ; chunk
  `courts` retiré), RUN.md, demo (résumé) mis à jour.

### 24.5 Adoption de C1 (§4)

- `etape_retro_inscrire_courts(campagne, fichier_courts)` : corpus courts historique → `id_profil` (k + 15 hex sur les
  pivots), `hash_das`, variantes telles que tirées, branche "court" ; vérification : inscrits == scénarios distincts du
  corpus (une ligne du corpus par variante d'habillage admin : le « nb lignes » du brief est interprété en scénarios
  distincts, Q69) ; idempotente.
- `etape_adopter_campagne(campagne = "C1", source_longs, fichier_courts, dossier_recherche, annexes)` : relit l'ancien
  corpus longs (`lire_corpus_longs_historique` : dossier `scenarios_longs_tirage_v8_<AAAAMMJJ>/` avec sous-dossiers
  `<population>/`, sinon tous les parquets avec population reconstituée par cage, ou fichier), `preparer_longs_adoptes`
  (DPEC/TPEC, `id_profil` id_v1 sur pivots + graine, hash, `id_scenario`), `preparer_courts_adoptes`, registre des deux
  branches (extension acceptée), `ecrire_livrable(…, campagne)` → `scenarios_<C>.parquet` + méta (`origine =
  "adoption"`, chemins sources, dates dont `date_origine` des courts, volumes, ratio, `verification_registre`), annexes
  datées (`rapport_v8_<d>.txt`, revue, top30) copiées et renommées par campagne. Garde-fous : livrable de la même campagne
  présent et non issu d'une adoption ou d'autres sources → stop ; plusieurs corpus datés → `source_longs` explicite ;
  cohérence livrable / registre (`verifier_adoption`) signalée. Accesseurs `FICHIER_LIVRABLE(campagne)` etc.
  paramétrés par campagne.
- Réorganisation : `pivots_courts` → `30_courts/ref_pivots_courts.parquet` ; chunks courts anciens IGNORÉS (motif) ;
  métas reconstruits : tirable (`_meta.yaml`) et corpus historique (`scenarios_courts_meta.yaml`).

### 24.6 Habillage robuste — DÉFAUT TROUVÉ EN REVUE CLINIQUE (§5)

La revue humaine de l'échantillon a détecté des longs sans durée ni modes (NA) — validation du processus de revue :
les contrôles automatiques auraient dû le voir, le contrôle manquant existe désormais. Cause établie : jointure
naturelle sur 7 clés dont l'âge EXACT et `nbda`, `ref_v_admin_longs` photographié sur `AN_REF` seule → profils du
catalogue multi-années sans candidat → NA sur les 4 colonnes apportées, ensemble.
- DÉCISION UTILISATEUR : `nbda` SORT des clés (`fabrique_v_admin_longs` sans `nbda`, écart B10 ; `CLES_ADMIN_LONGS` en
  config, clé du magasin `10_references` : un magasin antérieur est en écart de lui-même → `FORCER_REFS`, une requête
  distinct, documenté RUN.md / RUN.Rmd). `v_admin_courts` ne contenait pas `nbda` : rien à faire (vérifié).
- `habiller_admin(d, v_admin, niveaux, cols_apport, nb_variantes, nb_repli)` (helpers K2) : (0) strate fine 6 clés,
  toutes les variantes (`NB_VARIANTES_ADMIN_LONGS = NA`) → (1) `cage` au lieu de l'âge exact → (2) `mode_hospit × cage ×
  racine` ; `NB_VARIANTES_ADMIN_REPLI` (2) variantes tirées au premier niveau non vide, uniformément entre candidats
  distincts (Q70) ; colonne `repli_admin` (0/1/2) tracée jusqu'au corpus (famille `habillage_admin`) ; tous niveaux vides
  → stop nominatif. Appliqué aux deux flux (lots et modes historiques) et, avec une seule strate, aux courts.
- Contrôle : `controle_habillage` → « zéro NA sur les colonnes d'habillage » compté dans `TOTAL anomalies` (longs et
  courts) et distribution de `repli_admin` au rapport (§5b) et au méta du livrable.

### 24.7 Écarts et identité avec les anciens scripts

Chaînes : B6 (`an` paramétré + chaîne cumul nouvelle), B7 (`an` paramétré), B10 (`nbda` retiré — décision). Identité
avec `tests/ancien_20260914` désormais limitée par décision à l'extraction (catalogue, 8 refs, tirable), la sélection et
le tirage des DAS longs (chunks bit à bit ; scénarios longs identiques hors habillage) ; `ref_v_admin_longs` ==
ancienne photographie sans `nbda` ; l'habillage et les courts (par campagne) divergent, prouvé par le test.

### 24.8 Tests

- Helpers (+31, 363) : budget (absolu / ratio / stop), répartition au poids, pivots sous registre, `sample_das_court`
  sous registre (numérotation, dedup, hash exclus sans re-tirage, schéma antérieur conservé) ; registre deux branches
  (relecture implicite d'un fichier ancien sans `branche`, extension append-only acceptée / refusée, statut par branche,
  `registre_depuis_courts` avec et sans typologie) ; habillage (nbda hors des clés, niveaux 0/1/2, premier niveau non
  vide, déterminisme, stop nominatif, courts, contrôle NA) ; adoption (choix de la source, préparation longs / courts,
  vérification) ; plan des besoins avec `ANS_COURTS` ; paramètres courts de `campagne.R` ; notebooks.
- SQLite (+14, 189) : tirable dans `30_courts` (+ méta), `ref_v_admin_longs` sans `nbda` ; courts de campagne (ordre,
  budget ratio / absolu, chunks sous `40_campagnes`, plage puis run complet, reprise) ; identité avec les anciens
  scripts recadrée ; `etape_tirage_courts` sans sélection → erreur actionnable ; livrable (volumes, ratio, familles),
  union de schémas (population / DPEC sur les deux branches), zéro NA d'habillage ; finalisation reconstruisant les deux
  branches ; rétro-inscription des courts de C1 (extension du registre) ; C2 : recyclage numéroté après C1, hash exclus,
  registre deux branches, campagne close côté courts ; réorganisation (pivots → `30_courts`, chunks courts ignorés,
  corpus courts historique = sortie réelle des anciens scripts) ; adoption C0 (ambiguïté → stop, forme dossier et forme
  fichier, idempotence, autres sources → stop, livrable non-adoption → stop) ; C3 recyclant les pivots historiques.
- Démo et notebooks ± arrow.

### 24.9 Vérifications

helpers 363 (avec arrow) / 360 (sans arrow) ; SQLite 189 / 189 ; démo + RUN.Rmd + RUN_aval.Rmd verts avec et sans arrow
(chunks `ouvrir_campagne`, `adoption_c1`, paliers sautés en démo). Identité avec les anciens scripts recadrée (24.7).

### 24.10 Questions (aucune action non autorisée)

- **Q67** — `RATIO_COURTS = 1.0` provisoire : point ouvert du consortium (équipe apprentissage) ; le ratio s'applique au
  volume longs ATTENDU de la sélection (les courts sont tirés avant les DAS longs) — le réalisé, chiffré au méta et au
  rapport (`ratio_courts_realise`), s'en écarte quand des strates de référence sont vides (fixtures) ou après
  dédoublonnage (pivots pédiatriques sans DAS : une seule variante possible par pivot → gardés < demandés).
- **Q68** — `ref_comp_diabete`, `ref_das_aigu`, `ref_v_admin_longs` restent photographiés sur `AN_REF` (partagés avec
  les longs) ; élargir la photographie `v_admin` aux années du catalogue (`ANS` au lieu de `AN_REF`) est une décision de
  doctrine ultérieure — le repli suffit d'abord (§5 du brief, b).
- **Q69** — Vérification de la rétro-inscription des courts : « nb inscrits == nb lignes du corpus » est interprété en
  scénarios DISTINCTS (le corpus porte `NB_VARIANTES_ADMIN_COURTS` lignes par scénario) ; les deux nombres sont imprimés.
- **Q70** — « Tirage pondéré » aux niveaux de repli : `v_admin` est une table `distinct` sans effectifs, le tirage est
  uniforme entre candidats distincts ; pondérer par les effectifs exigerait un `count` dans la fabrique (chaîne B10).
  **Actée (§24.11)** : compte par combinaison, tirage pondéré par `n` à tous les niveaux.
- **Q71** — Si la revue clinique constate des durées incohérentes avec la charge en comorbidités : réintroduire `nbda`
  EN CLASSES (0-3 / 4-7 / 8+) dans les clés — décision après revue (§5 du brief, a).
- **Q72** — `ref_v_admin_longs` n'est pas filtré sur `DUREE_LONGS` : un scénario long peut recevoir la durée d'un séjour
  court de même profil (pré-existant, visible depuis le retrait de `nbda`) — à trancher avec Q71.
  **Actée (§24.11)** : filtre de durée par branche (`DUREE_LONGS` / `DUREE_COURTS`) ; Q71 reste ouverte.
- **Q73** — Chunk `adoption_c1` marqué `demo=FALSE` (pas de corpus historique en démo) ; `NB_TIRAGES_COURTS` conservé en
  config comme héritage documenté (le supprimer casserait les instantanés figés des anciens scripts).

### 24.11 Micro-lot « v_admin : périmètre de durée + pondération » (Q72, Q70 actées)

Une seule fabrique rouverte par branche, une seule régénération de magasin.
- **Q72 actée — filtre de durée par branche** : `fabrique_v_admin_longs` filtre `duree %in% DUREE_LONGS` (le périmètre
  du catalogue, 3-100, constante existante : borne haute incluse, aucun littéral) ; `fabrique_v_admin_courts` filtre
  `duree %in% DUREE_COURTS` symétriquement — vérifié : aucun débordement n'était possible côté courts (`duree` est une clé
  de leur jointure), la table rétrécit seulement. Un scénario ne peut plus recevoir la durée de l'autre branche ;
  l'incohérence DPEC / durée (typologie à `duree = 3` conventionnelle vs durée habillée courte) disparaît par
  construction. Contrôle §8.2 ajouté : `duree_hors_perimetre` par branche (`controle_habillage(…, duree_perimetre)`),
  compté dans `TOTAL anomalies` ; assertion « plus aucune ligne longue à durée < 3 » sur le livrable.
- **Q70 actée — pondération par effectifs** : les deux fabriques passent de `distinct()` à un compte par combinaison
  (colonne `n`) ; `habiller_admin` tire les variantes admin PONDÉRÉES par `n` (`slice_sample(weight_by)`) au niveau fin
  comme à chaque niveau de repli (aux replis, `n` sommés sur les strates fusionnées). Motivation : l'uniforme entre
  combinaisons distinctes sur-représente les issues rares qui diversifient les combinaisons (ex. décès : 2 % des séjours,
  bien plus des combinaisons distinctes) — la pondération restitue les proportions réelles de la strate. La photographie
  reste un agrégat seuillable (combinaison × n) : aucune donnée au grain séjour. Photographie sans colonne `n` → stop
  nominatif (magasin à régénérer).
  Conversion E669 des photographies : par COMPTES (`convertir_e669_comptes`, `n` répartis aux plus forts restes puis
  ré-agrégés — la conversion par `distinct` dupliquait les lignes E669 nues sans partager `n`).
- Conséquences : régénération des deux magasins imposée par le méta (clés `DUREE_LONGS`, `DUREE_COURTS` ajoutées aux
  références ; `FORCER_REFS`, une requête `count` par branche, quelques minutes — RUN.md) ; `repli_admin`, assertion zéro
  NA et le reste du chantier inchangés ; Q71 reste ouverte (nbda en classes : après revue clinique).
- Tests : helpers (+4, 367) — photographie sans `n` refusée, proportions 90 / 10 sous seed au niveau fin (400 tirages) et
  à un niveau de repli (n sommés), périmètre de durée dans `controle_habillage` ; SQLite (+1, 190) — aucun candidat hors du
  périmètre de sa branche sur les deux tables régénérées (base contenant des séjours des deux durées pour un même
  profil), `sum(n)` == séjours du périmètre, identité avec l'ancienne photographie recadrée (filtrée), livrable sans ligne
  longue < 3 ni courte hors 0-2, rapport `duree_hors_perimetre = 0`.
  Vérifications : helpers 367 / 364, SQLite 190 / 190, démo et notebooks ± arrow verts.
- **Q74** — Au niveau fin avec `NB_VARIANTES_ADMIN_LONGS = NA` (défaut v7.2 : toutes les variantes conservées), aucun
  tirage n'a lieu : chaque combinaison distincte donne une ligne, sans pondération. La pondération ne joue qu'où l'on tire
  (`NB_VARIANTES_ADMIN_LONGS` non-NA, `NB_VARIANTES_ADMIN_COURTS`, replis). Poser un nombre de variantes au niveau fin
  serait le prolongement naturel de Q70 — décision d'exploitation, non prise ici.
  **Actée (§24.12)** : défaut `1L`, bouton de campagne pour l'équipe apprentissage.

### 24.12 Micro-lot « Q74 + poids documenté »

- **Q74 actée** : `NB_VARIANTES_ADMIN_LONGS <- 1L` en défaut — dans le modèle campagnes, les variantes d'un scénario sont
  des variantes de DAS (`id_scenario`, `hash_das`), pas d'habillage : un scénario = UNE tenue admin, tirée pondérée par
  `n` (Q70 s'applique désormais au niveau fin, le cas majoritaire). `NA` reste accepté et documenté (comportement v7.2 :
  toutes les combinaisons) ; les tests d'identité avec les anciens scripts le posent en surcharge dans leur shim
  (`config_v8.R` du projet ancien — ajouté, assertions inchangées). `NB_VARIANTES_ADMIN_REPLI` ABSORBÉ : le nombre de
  tenues aux niveaux de repli est aligné sur le niveau fin (`nb_repli = NULL` dans `habiller_admin` ; 1 quand le niveau
  fin est NA) — au plus simple, une seule constante.
- **Multiplication admin = paramètre de campagne assumé** : `NB_VARIANTES_ADMIN_LONGS` exposé dans `ouvrir_campagne`
  (`contenu_surcharge_campagne(…, nb_variantes_admin)`, `PARAMETRES_CAMPAGNE`) ; pour N > 1, chaque scénario sort en N
  tenues tirées PONDÉRÉES sans remise parmi les combinaisons de la strate (toutes si moins) et `id_scenario` est suffixé
  `-a2`..`-aN` à partir de la 2e tenue (`suffixer_id`, unicité préservée ; aucun suffixe à N = 1 — aucun changement pour
  l'existant ; `id_scenario_base` retire le suffixe). Le registre est inchangé : il compte les jeux de DAS (base des ids),
  les tenues admin sont un raffinement en dessous (note `tracabilite` au méta). Rapport et méta : N, lignes attendues =
  scénarios × N ; contrôle §8.2 `lignes_hors_multiplication` = lignes EN TROP (toute multiplication non demandée devient
  impossible ; les strates à moins de N combinaisons donnent moins de tenues, chiffrées à part comme information).
  Les courts gardent `NB_VARIANTES_ADMIN_COURTS` (2, sans suffixe : inchangé, Q76).
- **Poids documenté** : `NOTE_POIDS` (helpers I2) au méta du livrable (`notes_familles$audit`, finalisation et adoption),
  dans VISITE_GUIDEE.md (§5a, § livrable) et au README (section corpus) : « effectif réel du profil dans la base sur le
  périmètre du catalogue — la colonne de ré-échantillonnage : le corpus est construit à couverture équitable (quota par
  DP), l'entraînement peut restituer la distribution réelle en échantillonnant ∝ poids (ou poids^alpha, curseur réalisme /
  couverture — décision équipe apprentissage) ». Vérifié : `poids` est peuplé pour les DEUX branches (longs : effectif du
  profil au catalogue ; courts : `n` du pivot, déjà posé par `sample_das_court`), numérique, jamais NA (assertion).
- Tests : helpers — pondération au niveau fin (fixture 90 / 10, déjà en place), N = 1 sans suffixe, N = 3 suffixes `-a2`,
  `-a3` uniques et sans remise, `nb_repli` aligné, `contenu_surcharge_campagne` avec N et NA ; SQLite — lignes longues ==
  scénarios × N au rapport (N = 1 puis N = 3 sur les lots de C1 : suffixes uniques, contrôle vert, retour à N = 1
  identique), identité anciens scripts sous leur surcharge NA, `poids` numérique non-NA sur les deux branches.
  Vérifications : helpers 372 / 369, SQLite 191 / 191, démo et notebooks ± arrow verts.
- **Q75 (consortium)** — les trois curseurs de composition du matériau d'apprentissage restent des décisions de
  l'équipe apprentissage : le ré-échantillonnage ∝ `poids^alpha` (réalisme / couverture), le ratio courts / longs
  (`RATIO_COURTS`, Q67) et le vecteur de variation narrative (tenues admin `NB_VARIANTES_ADMIN_LONGS`, variantes de DAS
  par profil).
- **Q76** — Les courts conservent 2 tenues admin par scénario (`NB_VARIANTES_ADMIN_COURTS`, héritage) SANS suffixe
  d'`id_scenario` (deux lignes partagent l'identifiant du jeu de DAS, comme avant) ; aligner les courts sur le modèle « un
  scénario = une tenue » serait la suite naturelle de Q74 — non fait ici.
  **Actée (§24.13)** : courts alignés, défaut 1 tenue, même mécanique.

### 24.13 Micro-lot « Q76 actée — courts alignés sur un scénario = une tenue »

- `NB_VARIANTES_ADMIN_COURTS <- 1L` en défaut (doctrine unifiée entre branches) ; même mécanique que les longs :
  paramètre de campagne exposé dans `ouvrir_campagne` (`nb_variantes_admin_courts`, `PARAMETRES_CAMPAGNE`), N > 1 = N
  tenues tirées pondérées sans remise, `id_scenario` suffixé `-a2`..`-aN` (`suffixer_id = TRUE` dans
  `etape_tirage_courts`) ; `2` accepté et documenté comme comportement v7.1.2 (posé dans le shim des anciens scripts,
  comme Q74). Le budget courts (`NB_CRH_CIBLE_COURTS` / `RATIO_COURTS`) compte des SCÉNARIOS (= lignes à N = 1) ; méta
  du tirage courts : `lignes_attendues`.
- Contrôles §8.2 étendus : `controle_habillage(…, N)` porte désormais lignes / scénarios / attendu / en trop / manquantes
  pour les deux branches ; `controle_unicite_ids` : identifiant unique par ligne du livrable, toutes branches
  (`id_scenario_dupliques` au rapport et au méta, anomalie) — campagnes NOUVELLES seulement.
- Adoption de C1 inchangée : le corpus courts historique (2 tenues, id partagés) est adopté TEL QUEL ; le méta le note
  (`notes_familles$tracabilite` : « courts historiques : 2 tenues par scénario sans suffixe, convention v7.1.2 »,
  `id_scenario_dupliques_courts_historiques`) ; l'unicité ne s'applique pas au livrable adopté (garde conditionnelle :
  le contrôle vit dans `etape_finalisation`, l'adoption ne fait qu'informer).
- Aucune régénération de magasin (paramètre de tirage, pas de photographie). Tests : unicité toutes branches sur C2 ;
  courts N = 2 -> suffixes `-a2`, lignes = scénarios × 2 au rapport, retour à N = 1 identique ; adoption C1 inchangée
  (doublons historiques informés, méta noté) ; helpers : surcharge et suffixe courts.
  Vérifications : helpers 373 / 370, SQLite 192 / 192, démo et notebooks ± arrow verts (zéro identifiant dupliqué au rapport).

## 25. Chantier « notebooks par parcours utilisateur »

**Constat d'exploitation réelle.** L'utilisateur du projet (médecin DIM, pas développeur) n'a pas pu déterminer seul,
dans `RUN.Rmd` et `RUN_aval.Rmd`, quels chunks exécuter pour sa tâche : 28 chunks dont 4 utiles à sa session, outils
d'exception mêlés au cycle courant ; il a fallu une assistance extérieure pour lister les chunks à passer. Objectif du
chantier : des utilisateurs AUTONOMES, sans assistance.

**Principe directeur** (gravé en tête de chaque notebook, dans le README, RUN.md et VISITE_GUIDEE.md §8) : **un notebook =
UN parcours utilisateur, exécutable DE HAUT EN BAS sans rien sauter — le déroulé complet est le mode d'emploi.** Tout chunk
qui ne fait pas partie du parcours nominal n'a pas sa place dans le notebook. Aucun changement de logique de calcul :
réorganisation de l'existant, en-têtes, documentation, plus UN outil nouveau (`etape_oublier_campagne`) et une fonction
d'affichage (`empreinte_version`). Les autres fonctions d'étape ne bougent pas ; aucune chaîne base touchée ;
`tests/ancien_20260914/` intact ; recettes d'identifiants intactes.

### 25.1 Les trois notebooks (remplacent `RUN.Rmd` et `RUN_aval.Rmd`, supprimés par `git rm`)

- **`01_preparation_donnees.Rmd`** — « à lancer rarement : première installation, extension du périmètre, régénération
  demandée par un garde-fou ». Tout s'exécute, dans l'ordre : `session` (connexion base, `PROFIL_01` en tête, empreinte de
  version, `etat_pipeline`) → `prep_data` → `partiels` → `apports` (lecture des trois diagnostics) → `references` → `catalogue`
  (décision de périmètre en tête du chunk, défaut = config) → `repartitionner` → `verif_catalogue` (sidecar + couverture des
  DP perdus au seuil) → `tirable_courts` (vérification par le méta) → `etat_final`. L'idempotence est écrite en tête (« relancer
  ENTIER est toujours sûr ») ; les `FORCER_*` sont documentés dans un encadré unique (« quand un garde-fou vous le demande —
  et seulement lui »), avec le coût de chaque régénération. Aucun chunk `demo=FALSE`.
  **Écart au brief, imposé par le code** : le brief plaçait les références APRÈS le repartitionnement ; or `etape_catalogue`
  exige `ref_distribution_e660` (produite par `etape_refs`) dès que `CONVERSION_E669` est vrai (`exiger_fichiers`, etapes.R).
  L'ordre retenu est donc prep_data → partiels → **références** → catalogue → repartitionnement → vérifications → tirable, la
  dépendance étant expliquée dans la prose du chunk `references` et garantie par un test (Q77).
- **`02_campagne.Rmd`** — « le cycle courant : produire une campagne ». Tout s'exécute, AUCUN chunk optionnel : `session`
  (sans base, campagne + statut au registre + surcharge + sources + empreinte) → `ouvrir_campagne` (paramètres EN CLAIR :
  identifiant, budgets longs et courts, ratio, k, registre, tenues admin ; écrit `campagne.R` ; **intègre le vidage** des
  transitoires des campagnes précédentes derrière `JE_CONFIRME_NOUVELLE_CAMPAGNE`, en-tête « touche / ne touche jamais » ;
  en mode démo, branche explicite : la campagne est pilotée par la surcharge démo et `campagne.R` n'est pas écrit — Q64
  conservée, mais le chunk s'exécute dans le fil au lieu d'être sauté) → « Restart R » documenté → `session_campagne` (même
  code que `session`, à rejouer après le Restart) → `selection` → `verif_selection` → `tirage_longs` (mono-session par défaut ;
  `chunk_range` documenté en commentaire pour le parallélisme ; refus sous palier conservé) → `tirage_courts` → `habillage` →
  `finalisation` → **`registre`** (`etape_registre_campagne()` DANS le fil nominal, juste après la finalisation, gardé par
  `REGISTRE_ACTIF` : sous `FALSE` il affiche « registre inactif — rien à inscrire ») → `rapport` → `revue` (ouvre l'échantillon ;
  **grille de lecture** en cinq points dans la prose) → `etat_final` (livrable compté + tableau de bord).
- **`03_outils_maintenance.Rmd`** — « exceptions et réparations : n'ouvrez ce fichier que si une situation précise vous y
  envoie ». Table « symptôme → chunk » en tête (fonction inconnue → version du code ; garde-fou de magasin → 01, FORCER ;
  campagne close → 02, ouvrir_campagne ; paramètres différents → vider_campagne_courante ; mesurer sans consommer → palier ;
  revue défavorable → oublier la campagne ; nouveau répertoire → réorganisation ; campagne ancienne → adoption ; registre
  perdu → rétro-inscription). Chunks TOUS en `eval=FALSE`, chacun avec « QUAND s'en servir / quand SURTOUT PAS » : `session`
  (empreinte de version + dernier commit git si connu), `reorganisation_plan` / `reorganisation_executer`, `adoption` (appel
  ACTIF derrière l'`eval=FALSE`, arguments en tête, plus de lignes à décommenter ; en-tête : l'inscription des courts est
  incluse), `retro_inscription_longs` et `retro_inscription_courts` (appels actifs), `palier_surcharge` / `palier_tirage` /
  `vider_palier`, `vider_campagne_courante` (ex `vider_chunks`, refusé si la campagne est inscrite), **`oublier_campagne`**
  (nouveau), `registre_etat`, `couverture_dp`, `memoire`. Hors démo : `demo/executer_notebook.R` le refuse explicitement.

### 25.2 Registre dans le fil + outil d'oubli : l'asymétrie des risques

Décision : l'inscription au registre est un chunk du parcours nominal, distinct et visible, avec un en-tête qui dit ce qu'il
grave. Raisonnement : une campagne finalisée mais **non inscrite** est un poison silencieux (ses scénarios sont re-tirés à la
campagne suivante sans que rien ne l'indique — constaté en réel) ; une campagne **inscrite à tort** est une sur-prudence
réversible. Inscrire par défaut n'est sain que si la marche arrière existe, bruyante et confirmée : c'est
`etape_oublier_campagne(campagne, JE_CONFIRME_OUBLI = FALSE)` (etapes.R, section 6) — retire du registre TOUTES les lignes
de la campagne nommée (les deux branches). Mécanique : le registre étant en fichiers par campagne, l'oubli = suppression de
`registre_<C>.parquet` (et de tout autre fichier du registre qui ne contiendrait QUE cette campagne), APRÈS affichage du
compte (scénarios, longs, courts, profils, DP, date, fichiers) et confirmation explicite ; un fichier mêlant plusieurs
campagnes ⇒ stop (le registre ne se réécrit jamais partiellement). Le livrable et les annexes ne sont PAS touchés (on oublie
la comptabilité, pas les fichiers — leur sort est une décision séparée, dit l'en-tête). Idempotent (campagne absente =
« rien à oublier »). Note : `etape_finalisation` écrit déjà le registre en fin de course quand le registre est actif ; le
chunk `registre` le confirme (append-only : même contenu = rien réécrit) et l'écrit s'il manquait (Q81).

### 25.3 En-têtes, autonomie, empreinte de version

- Chaque notebook commence par le principe, puis le bloc « À QUI, QUAND, PRÉREQUIS, CE QUE VOUS AUREZ À LA FIN » en français
  courant (public : médecin DIM / data manager, pas développeur), puis la liste de ses chunks avec une ligne chacun.
- Chaque chunk ouvre sur un en-tête en commentaires (2 à 6 lignes) : ce qu'il fait, ce qu'on verra s'afficher si tout va
  bien, combien de temps ça prend ; les chunks à décision portent leurs paramètres EN TÊTE, un commentaire par paramètre,
  avec un exemple chiffré dans la prose (budget 500 000 / 20 000 pour un essai ; k = 5 recommandé, leçon du premier tirage réel).
- Niveau d'explication « nouveau collègue » : chaque terme du projet est défini à sa première apparition dans chaque notebook
  (catalogue = « la liste de tous les profils possibles avec le nombre de fois où chacun a été vu dans la vraie base, comme un
  catalogue de vente par correspondance » ; registre = livre de comptes ; magasin ; campagne ; pivot ; variante ; habillage ;
  garde-fou ; paquet / plage ; session / Restart R) ; les messages d'erreur prévus sont ANNONCÉS (« si vous voyez <message>,
  c'est normal dans tel cas, faites ceci ») avec leur libellé réel ; le jargon R est évité ou expliqué entre parenthèses.
- **Empreinte de version** (`helpers.R`, section L, `empreinte_version(racine, fichiers = FICHIERS_CODE, env)`) : nombre de
  fonctions `etape_*` chargées + hash court (8 hex, sha256) de la concaténation des huit fichiers de code ; affichée par le
  chunk `session` de chaque notebook (« code : empreinte 2c1d1e3c (8 fichiers) ; 16 fonctions etape_* chargées ») — le cas
  réel « notebook à jour + etapes.R ancien = fonction inconnue » se lit d'un coup d'œil ; la table des symptômes de 03 y renvoie.

### 25.4 Épreuve du nouveau collègue (faite, consignée)

Relecture de chaque notebook, chunk par chunk, avec la question « un nouveau collègue qui ne peut interroger personne
saurait-il quoi faire, quoi attendre, et quoi faire si ça s'arrête ? ». Verdict « oui » sur les 11 chunks de 01, les 15 de 02
et les 15 de 03 après correction des défauts trouvés à la relecture : (a) trois messages annoncés dans la prose de 02 ne
reprenaient pas le libellé réel du code — « sidecar … attendu / reçu » (réel : « découpage incompatible avec les chunks
existants … attendu … ; reçu … »), « etape_tirage_courts : … aucune sélection » (réel : « budget courts : NB_CRH_CIBLE_COURTS
est NULL et le volume longs attendu de la campagne est inconnu ») et « jeu de chunks incomplet » (réel : « population … :
n / N chunks présents. Lancez etape_tirage_das_longs() ») — corrigés, chaque annonce dit désormais ce que l'utilisateur
lira ; (b) le message d'exclusivité des surcharges citait `JE_CONFIRME` alors que le chunk `vider_palier` de 03 s'appelle
désormais `JE_CONFIRME_VIDAGE_PALIER` (drapeaux distincts par chunk destructeur, pour qu'un `TRUE` oublié dans un chunk ne
serve jamais un autre) — corrigé ; (c) une coquille d'affichage (« Rien vidé . ») — corrigée. Points restés « à surveiller »
en exploitation réelle : les durées annoncées sur la base réelle sont des ordres de grandeur (les seules mesures disponibles
ici sont celles de la démo), à ajuster après une première campagne sur plateforme (Q78).

### 25.5 Documentation et outillage alignés

README (section « Par où commencer » = la table « vous voulez… → ouvrez tel notebook » ; ligne « historique » sur la
suppression des anciens notebooks ; carte du dépôt) ; `RUN.md` refondu en référence des trois parcours (même découpage, même
ordre : Parcours 01 / 02 / 03, plus les tables de référence : étapes — avec `etape_registre_campagne`, `etape_oublier_campagne`,
les rétro-inscriptions —, arborescence, règles de cache) ; `VISITE_GUIDEE.md` (§2 table des fichiers, §4H, §8 « se repérer »
avec le principe et les nouvelles entrées « quel notebook ouvrir », « fonction inconnue », « revue défavorable », §9
chronologie, section L) ; `demo/README.md`, `demo/session_demo.R`, `demo/lancer_demo.R` ; `demo/executer_notebook.R`
(nouveaux noms, refus de 03, message d'usage) ; CI : exécute `01` puis `02` en mode démo DE HAUT EN BAS, avec et sans arrow —
la promesse « tout s'exécute dans l'ordre » est testée à chaque push ; `CLAUDE.md` (commandes des passes) ; messages du code
qui citaient un notebook (`etapes.R` : campagne close côté longs et côté courts, palier sous registre ; `helpers.R` :
`message_courts_absent`, en-têtes de `campagne.R` / `palier.R`, exclusivité ; `config.R`, `extraction.R`, `tirage.R`).
Balayage garanti par un test : plus aucune occurrence de `RUN.Rmd` / `RUN_aval.Rmd` hors journal, instantanés et ligne
« historique » du README.

### 25.6 Correspondance complète ancien chunk → nouveau notebook / chunk

`RUN.Rmd` (20 chunks) :

| Ancien chunk | Nouveau |
|---|---|
| `opts`, `mode_demo` | `01` `opts`, `mode_demo` |
| `session` | `01` `session` (+ `PROFIL_01` en tête, empreinte de version) |
| `etat` | fusionné : `etat_pipeline()` en fin de `session` et chunk `etat_final` |
| `prep_data` | `01` `prep_data` |
| `refs` | `01` `references` (déplacé après `partiels`, avant `catalogue`) |
| `tirable_courts` | `01` `tirable_courts` (vérification par le méta ; plus de `source("tirage.R")`) |
| `partiels` | `01` `partiels` |
| `apports` | `01` `apports` |
| `catalogue` | `01` `catalogue` |
| `couverture_dp` | `01` `verif_catalogue` (fusionné avec `verif_repartitionnement`) |
| `repartitionner` | `01` `repartitionner` |
| `selection`, `tirage_das`, `habillage`, `finalisation`, `revue` (`demo=FALSE`, doublon raccourci du cycle) | `02` `selection`, `tirage_longs`, `habillage`, `finalisation`, `revue` — le doublon disparaît (Q52 soldée) |
| `palier_100k` (`demo=FALSE`) | `03` `palier_surcharge` / `palier_tirage` / `vider_palier` |
| `vider_chunks` (`demo=FALSE`) | `03` `vider_campagne_courante` (`JE_CONFIRME_VIDAGE_CAMPAGNE`, refusé si inscrite) |
| `tests` (`demo=FALSE`) | supprimé : les suites se lancent par `Rscript` (RUN.md « Tests hors base ») |

`RUN_aval.Rmd` (29 chunks) :

| Ancien chunk | Nouveau |
|---|---|
| `opts`, `mode_demo` | `02` `opts`, `mode_demo` |
| `session` | `02` `session` et `02` `session_campagne` (après le Restart R) ; `03` `session` |
| `etat` | `02` `etat_final` (+ `etat_pipeline()` en fin de session) |
| `parametres` | `02` `session` (`afficher_sources_campagne` : paramètres de campagne et leur source) ; les constantes de doctrine se lisent dans `config.R` — supprimé |
| `reorganisation_plan`, `reorganisation_executer` (`demo=FALSE`) | `03` mêmes noms |
| `repartitionner`, `verif_repartitionnement` | `01` `repartitionner`, `verif_catalogue` (une fois, après le catalogue : retirés du cycle de campagne) |
| `ouvrir_campagne` (`demo=FALSE`) + `nouvelle_campagne` | `02` `ouvrir_campagne` (fusionnés : décision + vidage confirmé ; branche démo au lieu de `demo=FALSE`) |
| `selection`, `verif_selection` | `02` mêmes noms |
| `tirage_complet` | `02` `tirage_longs` |
| `tirage_parallele` | `02` `tirage_longs` (mode d'emploi des plages en commentaire ; le nombre de chunks se lit dans `longs_chunks_meta.yaml`) — supprimé comme chunk |
| `tirage_courts` | `02` `tirage_courts` |
| `palier_surcharge`, `palier_tirage`, `vider_palier` (`demo=FALSE`) | `03` mêmes noms (`vider_palier` : `JE_CONFIRME_VIDAGE_PALIER`) |
| `habillage`, `finalisation` | `02` mêmes noms |
| — (registre écrit automatiquement en fin de finalisation, sans chunk) | `02` `registre` — NOUVEAU chunk dans le fil |
| `rapport` | `02` `rapport` (code identique ; test SQLite conservé) |
| `revue` | `02` `revue` (+ grille de lecture) |
| `corpus` | `02` `etat_final` |
| `adoption_c1` (`demo=FALSE`, appel commenté) | `03` `adoption` (appel actif, arguments en tête) |
| `retro_inscription` (appel commenté) | `03` `retro_inscription_longs` (actif) + `03` `retro_inscription_courts` (nouveau : `etape_retro_inscrire_courts`) |
| `registre_etat`, `couverture_dp`, `memoire` | `03` mêmes noms (`memoire_session()` aussi en fin de `01`) |
| — | `03` `oublier_campagne` — NOUVEAU (`etape_oublier_campagne`) |

### 25.7 Tests

- Helpers (+9, 382 avec arrow / 379 sans) : existence des trois notebooks et absence des anciens, principe gravé, noms de
  chunks uniques, bloc « À qui » ; 01 et 02 sans `demo=FALSE`, `eval=FALSE` seulement sur `opts` / `mode_demo`, en-tête de
  deux lignes de commentaire minimum par chunk ; 03 tout en `eval=FALSE` avec QUAND / QUAND PAS et la table des symptômes ;
  ordre nominal de 02 et chunk `registre` gardé par `REGISTRE_ACTIF` ; `ouvrir_campagne` (paramètres en clair, tenues = 1L,
  `JE_CONFIRME_NOUVELLE_CAMPAGNE <- FALSE`, branche démo, aucun `CAMPAGNE <-` en dur) ; 03 (palier via
  `ecrire_surcharge_palier`, adoption active, oubli derrière `JE_CONFIRME_OUBLI <- FALSE`, rétro-inscriptions actives) ; 01
  (partiels → références → catalogue, `tirable_courts`, encadré FORCER, empreinte affichée par chaque `session`) ; balayage des
  anciens noms ; `empreinte_version` (hash 8 hex déterministe, sensible au contenu, comptage des `etape_*`, absents listés) et
  sur le dépôt (8 fichiers présents). Assertions antérieures sur les notebooks réécrites sur les nouveaux fichiers.
- SQLite (+4, 196 / 196) : `etape_oublier_campagne("C3")` sans confirmation → compte affiché (longs et courts), rien fait ;
  confirmé → `registre_C3.parquet` supprimé, les deux branches retirées, les cinq autres campagnes intactes (contenu comparé),
  livrable et annexes de C3 intacts (mtime et contenu), statut « jamais inscrite » ; idempotence (« rien à oublier ») ; puis
  campagne C4 ouverte après l'oubli : les profils que seule C3 avait consommés sont sélectionnés VIERGES (`variante_debut = 1`,
  non recyclés : 18 profils libérés, 1 re-sélectionné sur la fixture) — les identifiants redeviennent tirables ; les pivots
  courts libérés repartent de la variante 1 (aucun pivot n'était propre à C3 sur la fixture : assertion conditionnelle, Q85) ;
  message « campagne close » recadré sur `ouvrir_campagne de 02_campagne.Rmd` ; test du chunk `rapport` porté sur 02.
- Démo et notebooks : 01 puis 02 déroulés de haut en bas en mode démo, avec et sans arrow (01 : 11 chunks exécutés, 1 sauté
  — `opts` ; 02 : 14 exécutés, 1 sauté — `opts`) ; `executer_notebook.R` refuse 03. **Épreuve d'autonomie** : le déroulé
  nominal de 02 en démo ne requiert AUCUNE décision hors `ouvrir_campagne` (tous les `JE_CONFIRME…` à `FALSE`, aucun chunk
  sauté hors `opts`), vérifié par l'exécution CI top-to-bottom.

### 25.8 Vérifications

| Passe | Résultat |
|---|---|
| `tests/test_helpers.R` avec / sans arrow | 382 / 379 |
| `tests/test_chaines_sqlite.R` avec / sans arrow | 196 / 196 |
| `demo/lancer_demo.R` avec / sans arrow | verts : 277 longs (35 pédiatrie, 242 adulte), 1963 courts |
| `demo/executer_notebook.R --raz 01_preparation_donnees.Rmd` puis `02_campagne.Rmd`, avec / sans arrow | verts, de haut en bas (01 : 11 chunks exécutés / 1 sauté ; 02 : 14 / 1) |

### 25.9 Questions (aucune action non autorisée)

- **Q77** — Ordre de 01 : le brief plaçait les références après le repartitionnement ; `etape_catalogue` exige
  `ref_distribution_e660` (conversion E669) — les références sont donc avant le catalogue (après les partiels). À confirmer ;
  l'alternative (catalogue sans conversion puis conversion différée) toucherait la logique de calcul, hors brief.
- **Q78** — Les durées annoncées dans les en-têtes pour la base réelle sont des ordres de grandeur (secondes en démo, heures
  pour les partiels et le tirage de 500 000) ; à ajuster après une première campagne réelle sous les nouveaux notebooks.
- **Q79** — `session_campagne` duplique le code de `session` (deux copies à garder synchrones) : c'est le prix de la séquence
  « ouvrir_campagne → Restart R → session » lisible de haut en bas ; une alternative serait un unique chunk `session` que la
  prose demande de rejouer, au détriment du « sans rien sauter ». Non tranché.
- **Q80** — En mode démo, `ouvrir_campagne` n'écrit pas `campagne.R` (Q64 conservée) : la branche réelle
  (`ecrire_surcharge_campagne` + Restart) est couverte par la suite SQLite, pas par l'exécution CI du notebook.
- **Q81** — `etape_finalisation` écrit toujours le registre en fin de course (inchangé, « les autres fonctions ne bougent
  pas ») ; le chunk `registre` est donc une confirmation visible et idempotente, et le filet quand la finalisation ne l'a pas
  écrit (méta de sélection sous `REGISTRE_ACTIF = FALSE`, ou reprise). Faut-il à terme que le chunk soit le SEUL point
  d'inscription (retirer l'écriture automatique de la finalisation) ? Non fait.
- **Q82** — Le chunk `parametres` (constantes de doctrine affichées) n'a pas de successeur : `session` affiche les paramètres
  de campagne et leur source ; les constantes se lisent dans `config.R`. Au passage : `SEUIL_EXPORT_MONOFICHIER` y subsiste
  à côté de `SEUIL_MONOFICHIER` (résidu Q62), non touché.
- **Q83** — `PROFIL_01` vaut `"production"` par défaut dans 01 (`RUN.Rmd` posait `diagnostic`) : les magasins sont partagés
  et identiques sous les deux profils (seul le nom de `diagnostic_memoire_<profil>.csv` change) ; le profil diagnostic reste
  disponible pour l'étude de périmètre. À confirmer.
- **Q84** — `demo/executer_notebook.R` refuse `03_outils_maintenance.Rmd` (interprétation mécanique de « 03 hors démo,
  documenté ») ; le lanceur reconnaît toujours `demo=FALSE` bien qu'aucun chunk de 01 / 02 ne le porte plus.
- **Q85** — Test « les pivots courts libérés repartent de la variante 1 » : sur la fixture, C3 n'avait recyclé que des pivots
  du corpus historique (aucun pivot propre à C3), l'assertion courts est donc vacuité ; la mécanique est commune aux deux
  branches (`pivots_sous_registre` relit le registre). Un test avec un pivot propre à la campagne oubliée exigerait une
  fixture dédiée — non fait.

## 26. Chantier « type_unite côté courts, via l'habillage »

**Besoin aval.** La règle de substitution des DP imprécis (aval Python) exempte les séjours UHCD ; or `type_unite` est un
pivot des LONGS (`PIVOTS_LONGS`, recette `id_v1`) mais n'existe pas dans la branche courts — où vivent pourtant la plupart
des séjours UHCD. Le livrable unifié portait donc `type_unite` = NA pour tous les courts.

**Décision d'architecture actée : `type_unite` N'ENTRE PAS dans les pivots courts.** `PIVOTS_COURTS` et la recette
`id_courts_v1` sont FIGÉS : un pivot de plus changerait tous les identifiants `k…`, orphelinerait les inscriptions courts
de C1 au registre (rétro-inscrites et adoptées sur les six pivots) et casserait le recyclage à variantes nouvelles (la
continuité inter-campagnes repose sur l'identité des pivots). Il entre dans **l'habillage** des courts, comme les modes
d'entrée / sortie et le mode de prise en charge : une colonne de plus dans la photographie `ref_v_admin_courts`, tirée
pondérée par strate AVEC la tenue admin. Aucun autre changement de logique : doctrines de tirage, sélection, longs,
identifiants intacts ; `tests/ancien_20260914/` intact.

### 26.1 La photographie (écart B7, consigné)

- `fabrique_v_admin_courts` (chaîne B7) : `type_unite` ajouté aux colonnes du compte en base
  (`summarise(n = n(), .by = c(mode_hospit, mode_entree, mode_sortie, sexe, cage, ghm2, diag2, mdp, duree, type_unite))`) ;
  `prep_data` le porte déjà, doctrine UHCD de l'extraction comprise (filtre `(nbrum == 1 & type_unite == "UHCD") | type_unite
  != "UHCD"` : seuls les séjours entièrement UHCD sont « UHCD »). `fabrique_v_admin_courts_cumul` (multi-années) ré-agrège sur
  les mêmes clés. Le filtre de durée `DUREE_COURTS` (Q72) et la conversion E669 par comptes (`convertir_e669_comptes`, strates =
  toutes les colonnes hors `diag2` et `n` : `type_unite` est pris en compte sans modification) s'appliquent comme avant.
- Config : `COLS_ADMIN_COURTS <- c(COLS_ADMIN, "type_unite")` (doctrine : colonnes apportées à l'habillage des courts ; les
  longs gardent `COLS_ADMIN` + `duree`). Clé du magasin `10_references` (`CLES_MAGASINS$references`, `NOMS_CONFIG_META`) :
  un magasin photographié avant ce chantier n'a pas la clé ⇒ écart nommant `COLS_ADMIN_COURTS` ⇒ `FORCER_REFS` (une requête
  `count` côté courts). Noté dans `01_preparation_donnees.Rmd` (encadré FORCER_*, prose du chunk `references`, message
  annoncé) et dans RUN.md.

### 26.2 Le tirage (habillage des courts)

`etape_tirage_courts` : `habiller_admin(df_tirage, df_v_admin_courts, niveaux = list(PIVOTS_COURTS), cols_apport =
COLS_ADMIN_COURTS, …)` — `type_unite` est tiré AVEC la tenue admin : même tirage pondéré par `n`, même repli, même colonne
`repli_admin` ; pas de tirage séparé (la tenue est cohérente en bloc : une unité UHCD vient avec les modes et le mdp observés
avec elle). `habiller_admin` et `controle_habillage` sont inchangés (la colonne apportée est un paramètre) — les longs ne
passent pas par ce code avec cette liste. Finalisation : le contrôle « zéro NA sur les colonnes d'habillage » des courts
porte désormais `COLS_ADMIN_COURTS` (campagnes nouvelles) ; `controle_habillage(df_c, COLS_ADMIN_COURTS, DUREE_COURTS, N)`.

### 26.3 Le livrable

- `type_unite` existait déjà dans l'union de schémas (pivot des longs, famille `contexte_sejour`) : les courts la remplissent
  désormais au lieu de NA ; aucun changement de schéma ni de type (texte).
- **Provenance par branche** documentée au méta (`notes_familles$contexte_sejour`, constante `NOTE_TYPE_UNITE`) : « longs :
  pivot du profil (tiré du réel avec la graine) ; courts : tiré à l'habillage sur les effectifs réels de la strate, avec la
  tenue admin ; campagnes adoptées (courts historiques) : NA — la règle aval par défaut (substituer les DP imprécis) s'y
  applique ». Nuance épistémique que l'aval doit connaître.
- **Colonnes entièrement NA par branche** listées au méta (`colonnes_na_par_branche`, calculé par `ecrire_livrable` sur les
  frames harmonisés) : pour une campagne nouvelle, `type_unite` n'y figure plus côté courts ; pour C1 ADOPTÉE, le corpus courts
  historique n'a pas de `type_unite` → NA assumé, listé ; AUCUNE re-fabrication de C1.
- L'échantillon de revue montre la colonne pour les deux branches (`formater_revue` la portait déjà, NA chez les courts
  jusqu'ici).

### 26.4 Tests

- Helpers (+3, 385 avec arrow / 382 sans) : doctrine (`COLS_ADMIN_COURTS` = `COLS_ADMIN` + `type_unite` ; `type_unite` hors de
  `PIVOTS_COURTS` et de `COLONNES_RECETTE_ID_COURTS` ; **valeur en dur de la recette `id_courts_v1` INCHANGÉE** (`ke3839ff42c0f1ca`
  sur la ligne de référence — la preuve que les identifiants n'ont pas bougé) ; clé du magasin `10_references` ; un méta antérieur
  sans la clé est en écart, nommant `COLS_ADMIN_COURTS` et `FORCER_REFS` ; `NOTE_TYPE_UNITE` documente les deux branches et les
  adoptées) ; habillage courts sur une fixture 90 HC / 10 UHCD dans la même strate : `type_unite` tiré AVEC la tenue (UHCD ⇔
  URGENCES, jamais de mélange), proportions sous graine (13 % d'UHCD sur 400 tirages, borne 4-18 %), zéro NA avec
  `COLS_ADMIN_COURTS` (colonnes contrôlées = les quatre), `repli_admin` = 0, déterminisme ; au repli (niveau 1), la colonne suit la
  tenue ; photographie sans `type_unite` → stop « colonnes apportées absentes » ; habillage des longs inchangé (`cols_apport` par
  défaut = `COLS_ADMIN` + `duree`, fixture longs sans `type_unite`).
- SQLite (+5, 201 / 201) : photographie — `type_unite` présent dans `ref_v_admin_courts`, absent de `ref_v_admin_longs` ;
  effectifs par (strate × type_unite) == séjours courts de `prep_data` (hors codes E66x convertis) ; sur la fixture, 1308
  combinaisons, 132 strates portant plusieurs types d'unité, 116 séjours UHCD ; filtre de durée et somme des effectifs inchangés ;
  méta des références porte `COLS_ADMIN_COURTS` ; identité avec les anciens scripts recadrée (photographie courts == ancienne
  modulo `type_unite` : distinct des anciennes colonnes) ; livrable C1 — courts peuplés (valeurs de la photographie, tenue
  cohérente au niveau fin : (pivots, modes, mdp, type_unite) observés ensemble), longs = pivot du profil, méta (provenance par
  branche, `colonnes_na_par_branche` sans `type_unite` côté courts, `habillage_courts$colonnes_controlees` avec), revue remplie
  sur les deux branches ; adoption C0 — courts historiques NA, listé au méta, note « campagnes adoptées », longs du pivot ; garde —
  un méta des références ANTÉRIEUR au chantier (clé retirée) fait stopper `etape_tirage_courts` en nommant `COLS_ADMIN_COURTS` et
  `FORCER_REFS`, méta restauré ; **identité de la branche longs avant / après** : empreinte canonique (sha256 des lignes triées,
  toutes colonnes, NA → "") de la branche longs de la campagne fixture C2 (54 lignes, 36 colonnes) FIGÉE AVANT le chantier sur
  le commit f02ea8a — `a54029641743361a`, identique avec et sans arrow — et assertée après : inchangée.
- Démo et notebooks 01 / 02 déroulés de haut en bas, avec et sans arrow : livrable démo avec `type_unite` peuplé sur les deux
  branches, `colonnes_na_par_branche` au méta, colonne remplie dans l'échantillon de revue.

### 26.5 Vérifications

| Passe | Résultat |
|---|---|
| `tests/test_helpers.R` avec / sans arrow | 385 / 382 |
| `tests/test_chaines_sqlite.R` avec / sans arrow | 201 / 201 (empreinte longs C2 = `a54029641743361a` dans les deux modes, avant comme après) |
| `demo/lancer_demo.R` avec / sans arrow | verts : 277 longs (35 pédiatrie, 242 adulte), 1963 courts |
| `01_preparation_donnees.Rmd` puis `02_campagne.Rmd` en mode démo, avec / sans arrow | verts, de haut en bas (11 chunks / 1 sauté ; 14 / 1) |

### 26.6 Questions (aucune action non autorisée)

- **Q86** — L'empreinte figée de la branche longs (`a54029641743361a`) est propre à la fixture, aux graines et au schéma du
  livrable : tout chantier futur qui touche légitimement les longs (ou le générateur de données fictives, ou une colonne du
  livrable) devra la re-figer explicitement, avec la décision consignée. C'est voulu (une identité qui ne casse jamais ne prouve
  rien) ; à confirmer comme discipline.
  **Actée (§26.7)** : troisième invariant sacré (CLAUDE.md §3), justification AVANT toute nouvelle valeur.

- **Q87** — Doctrine UHCD héritée de `prep_data` : seuls les séjours ENTIÈREMENT en UHCD (un seul RUM, UHCD) sont typés « UHCD » ;
  un séjour passé par l'UHCD puis hospitalisé est typé par son autre unité. La règle aval de substitution exempte donc les
  seuls séjours entièrement UHCD — à confirmer avec l'équipe aval que c'est bien l'intention.
  **Actée (§26.7)** : doctrine confirmée comme critère de la règle de substitution aval (décision inter-projets).

- **Q88** — La photographie des courts n'est pas seuillée (agrégat de comptes, jamais de grain séjour) ; l'ajout de `type_unite`
  éclate les combinaisons (plus de combinaisons à petit `n`). Elle ne quitte pas la plateforme (magasin partagé) ; le livrable
  n'en porte que des tirages. À confirmer qu'aucune règle de divulgation ne s'y applique.
  **Actée (§26.7)** : pas de seuillage ; statut « interne » / « exportable » par référence, écrit au méta.

- **Q89** — `FORCER_REFS` régénère les neuf références du magasin `10_references`, pas seulement la photographie des courts
  (une clé de magasin est globale) : quelques minutes de requêtes sur la plateforme, une fois. Une régénération ciblée par
  référence exigerait des clés par référence — non fait.
  **Actée (§26.7)** : conservé (FORCER_REFS global).

- **Q90** — « Listé au méta comme aujourd'hui » : le méta ne listait pas les colonnes NA par branche (seule la note générique
  « NA typés où une colonne ne s'applique pas ») ; `colonnes_na_par_branche` est ajouté aux métas de finalisation ET d'adoption
  (calcul sans copie sur les frames bruts). À confirmer.
  **Actée (§26.7)** : conservé.

- **Q91** — `habillage_courts$colonnes_controlees` et `na_habillage` ajoutés au méta du livrable (traçabilité du contrôle « zéro
  NA » étendu à `type_unite`) : petite extension au-delà du brief, à confirmer.
  **Actée (§26.7)** : conservé.

- **Q92** — Dans l'échantillon de revue d'une campagne ADOPTÉE, la colonne `type_unite` des courts reste vide (NA assumé) ; la
  grille de lecture de 02 le dit. Faut-il un marqueur explicite (« non renseigné : corpus historique ») plutôt qu'une case vide ?
  **Actée (§26.7)** : conservé (case vide, la grille de lecture le dit).

### 26.7 Micro-lot « arbitrages Q86-Q92 » (actées)

Essentiellement documentaire ; un seul contenu nouveau (le statut des références, Q88). Aucun changement de contenu des
fichiers produits, aucune logique de calcul touchée.

- **Q86 actée — l'empreinte longs devient le troisième invariant sacré.** L'empreinte canonique de la branche longs (valeur figée
  du test, `a54029641743361a`) rejoint `id_v1` et `id_courts_v1` dans la liste des intangibles de `CLAUDE.md` (§3) : elle ne se
  modifie jamais sans décision utilisateur explicite consignée au journal ; un chantier qui la fait légitimement changer le dit et
  le justifie AVANT de proposer la nouvelle valeur, jamais l'inverse. Commentaire du test mis à jour en ce sens.
- **Q87 actée — doctrine UHCD confirmée pour l'aval (décision inter-projets).** « Seuls les séjours entièrement UHCD sont typés
  UHCD » est confirmé comme critère de la règle de substitution aval : le patient resté aux urgences ; un multi-RUM passé par
  l'UHCD puis hospitalisé aura un CRH de service et est typé par son unité d'hospitalisation. VISITE_GUIDEE.md (§3, ligne
  `prep_data`) le mentionne d'une phrase.
- **Q88 actée — pas de seuillage des `v_admin` ; statut des références.** Les photographies restent NON seuillées (le seuillage
  casserait la couverture de l'habillage). Doctrine gravée : chaque référence a un STATUT — « exportable » (agrégat seuillé pouvant
  quitter la plateforme sécurisée : `ref_substitution_imprecis` ; le livrable lui-même) ou « interne » (consommée par le pipeline
  SUR la plateforme, jamais exportée : `ref_v_admin_longs`, `ref_v_admin_courts`, et par défaut toute référence non explicitement
  marquée exportable). Mise en œuvre : `REFS_EXPORTABLES`, `statut_ref`, `statuts_refs` (config.R) ; champ `statut` par référence
  au méta du magasin `10_references` (écrit par `etape_refs` et par la réorganisation ; hors clés de garde : un méta antérieur sans
  le champ n'est pas en écart, le champ apparaît à la prochaine régénération) ; tableau des références avec statut dans
  VISITE_GUIDEE.md §5b ; une ligne dans `01_preparation_donnees.Rmd` (prose du chunk `references`). Tests : helpers (statut par
  défaut, exportables ⊂ `NOMS_REFS`, liste nommée) ; SQLite (méta : un statut par référence, valeurs attendues).
- **Q89 actée — conservé.** `FORCER_REFS` reste global (les neuf références régénérées) ; pas de clé par référence.
- **Q90 actée — conservé.** `colonnes_na_par_branche` confirmé aux métas de finalisation et d'adoption.
- **Q91 actée — conservé.** `habillage_courts$colonnes_controlees` et `na_habillage` confirmés au méta du livrable.
- **Q92 actée — conservé.** Case vide en revue pour les courts d'une campagne adoptée (NA assumé), la grille de lecture de 02 le dit.
- **Q93** — `ref_paires_chroniques` est décrit dans VISITE_GUIDEE §5b comme « référentiel de mesure pour l'aval Python » ; par la
  règle de défaut il est « interne » (seul `ref_substitution_imprecis` est marqué exportable, conformément au brief). S'il doit
  circuler un jour, une ligne dans `REFS_EXPORTABLES` suffit — décision non prise ici.
  **Actée (micro-lot Q93)** : `ref_paires_chroniques` rejoint `REFS_EXPORTABLES` (agrégat seuillé par `SEUIL_REF_PAIRES`, usage aval
  déclaré : mesure de vraisemblance des paires) ; assertions de statut ajustées (démo : 7 internes / 2 exportables), tableau de la
  visite guidée et ligne du notebook 01 mis à jour. Vérifications : helpers 386 / 383, SQLite 202 / 202, démo et notebooks ± arrow verts.

Vérifications du micro-lot : helpers 386 (avec arrow) / 383 (sans), SQLite 202 / 202 (empreinte longs inchangée), démo et notebooks
01 / 02 verts avec et sans arrow ; méta des références de la démo : 8 références « interne », `ref_substitution_imprecis` « exportable ».

---

## 27. Chantier « doctrine kit courant + adoption réparée »

**Objectif.** Plus aucun code hors du kit ATIH 2025 dans les campagnes nouvelles, et une adoption qui produit un livrable aux
standards courants — **sans toucher aux identifiants** : recettes `id_v1` / `id_courts_v1` et graines intactes, catalogue et
tirable courts intacts (empreintes figées avant le chantier, §27.9). Commit de base : `b56a7cc`.

### 27.1 L'audit (les chiffres qui motivent le chantier)

Audit du corpus réel, 474 077 scénarios distincts :

| Constat | Chiffre |
|---|---|
| DAS M1426 / M1427 / M1467 (codes supprimés par l'ATIH, absents du kit) | 9 846 DAS dans 4 834 scénarios — jamais dans une graine ni en DP (ils viennent des références) |
| DAS littéral « NA » (le mot, écrit comme un code) | 5 534 DAS dans 3 020 scénarios, 100 profils |
| DAS I500 (père non codable ; I5000 est le code codable) | 210 |
| DAS E6600 (supprimé ; cibles codables : E6603 et suivants) | 7 |
| Lignes dont le DP est interdit en position de DP (I693, I694, I690, I691, T918) | 313 lignes, 36 profils |
| Livrable ADOPTÉ du 2026-12-03 : longs à durée + modes d'entrée / sortie NA | 97 034 |
| idem : durées < 3 nuits dans une classe « > 3 nuits » | 38 923 |
| idem : tenues admin par scénario, sans suffixe | 2,97 en moyenne |

Le kit réel (livraison `recode-icd_fiches_generation_70ff953_atih-2025/codes.csv`, lu en lecture seule pour caler le format) :
42 897 codes, millésime 2025, livraison `70ff953` ; `statut_mco` : cause_externe 26 536 (codables, interdits en DP), codable
13 366, pere_interdit 2 077, interdit_dp_dr 441, supprime 401, interdit_dp 76 ; `codable_mco = false` ⇔ `interdit_das = true`
(2 478 codes) ; 360 codes portent une extension « + » (B24+0, C189+0…). M1426 / M1427 / M1467 en sont ABSENTS (M142 codable) ;
I500 père interdit, I5000 codable ; E6600 / E6601 / E6602 supprimés, E6603…E6607 et E6609 codables ; E669 père interdit,
E6690…E6692 supprimés ; I693, T918 interdits en DP.

### 27.2 Référence IMPORTÉE `ref_codes_kit` (un nouveau type de référence)

**Doctrine « référence importée ».** Jusqu'ici toute référence était EXTRAITE de la base (`NOMS_REFS`, `etape_refs`) ou de
DOCTRINE (yaml versionnés). Troisième type : la référence **importée**, fournie par un autre projet sous forme de fichier
livré. Règles : (1) elle est déposée dans `10_references/` par un OUTIL D'IMPORT du notebook 03, jamais par `etape_refs`, et
`FORCER_REFS` ne l'efface pas ; (2) elle porte son propre méta de provenance `<nom>_meta.yaml` (pas `_meta.yaml`, qui est
celui du magasin) : millésime, version de livraison, date d'import, chemin source ; (3) elle a un statut (§26.7) ; (4) son
fichier source n'est pas versionné ici ; (5) sa provenance est une CLÉ du magasin qu'elle conditionne. La CCAM suivra ce schéma.

**Ce qui est fait.**
- `config.R` : `REFS_IMPORTEES`, `NOM_REF_KIT`, `MOTIF_CODE_DAS` ; `ref_codes_kit` ajoutée à `REFS_EXPORTABLES` (données ATIH
  publiques). Elle n'entre PAS dans `NOMS_REFS` (rien à extraire).
- `helpers.R` section M1 : `lire_csv_kit`, `preparer_kit` (validation bloquante : colonnes attendues, drapeaux booléens, clé
  unique, UNE provenance, CSV non vide), `indexer_kit`, `das_admis_kit` / `dp_admis_kit`, `motif_das_kit` / `motif_dp_kit`.
  Jointure sur **`code_atih`** (format PMSI sans point ; la colonne `code` porte le point), normalisée des deux côtés.
- `etapes.R` : `importer_codes_kit(chemin_csv)` (écrit `ref_codes_kit.parquet` + `ref_codes_kit_meta.yaml`, imprime le
  résumé, signale un kit remplacé et un magasin de références passé en écart), `charger_kit` (index en session), 
  `config_magasins()` (valeurs effectives + provenance du kit), `message_kit_absent`.
- **Garde.** `CLES_MAGASINS$references` reçoit `millesime_kit` et `version_livraison` (`CLES_KIT`) : un changement de kit met
  les références en écart → `FORCER_REFS` ; des références antérieures à la doctrine kit (méta sans ces clés) sont en écart
  dès qu'un kit est présent. **Kit absent** → `etape_refs` et toute étape qui garde les références s'arrêtent sur :
  « … référence importée ref_codes_kit absente … Importer d'abord : 03_outils_maintenance.Rmd, chunk importer_codes_kit ».
  `etat_pipeline` affiche le kit (ou « KIT ABSENT ») sur la ligne `etape_refs`.
- **Kit fixture.** `demo/generateur_donnees_fictives.R` : `generer_kit_fixture(chemin, variante)` — aucun tirage aléatoire,
  la base fictive n'en dépend pas. Variante « neutre » (tout codable : bras témoin) et « reduit » (collisions du kit 2025
  reproduites sur les codes fictifs : E6600-2 supprimés, I500 et E669 pères interdits, M199 ABSENT, K802 interdit en DP
  seulement, D649 interdit en DAS seulement, H360 supprimé).

**Écarts.**
- *Import automatique pour les tests et la démo* : quand le kit est absent ET que la variable d'environnement
  `SCENARIOS_PMSI_KIT_CSV` est posée, `etape_refs` importe ce CSV (c'est ainsi que la démo et les tests, qui n'ont pas de
  notebook 03, reçoivent leur kit fixture). Sans la variable : arrêt actionnable. Non prévu au brief → Q105.
- La provenance du kit n'est PAS une clé de la config (`NOMS_CONFIG_META` inchangé) : elle est lue dans le méta du kit.

### 27.3 Filtre des références pourvoyeuses de codes

À la construction (`etape_refs`, après chaque fabrique : `appliquer_doctrine_kit`), les références qui FOURNISSENT des codes
aux tirages perdent les lignes dont un code est absent du kit, non codable ou interdit en DAS :

| Référence | Colonne(s) filtrée(s) | Remarque |
|---|---|---|
| `ref_das_aigu` | `das` | complétion des longs |
| `ref_das_chronique` | `das` | saturation des courts ; néo-codes diabète (`E10`, `E11i`, `E11ni`) EXEMPTÉS : marqueurs internes, jamais au livrable |
| `ref_paires_chroniques` | `das_a`, `das_b` | une paire dont l'un des codes est hors kit est retirée |
| `ref_comp_diabete` | le code ENGENDRÉ (néo-code × complication, 8 → 9 comme au tirage) | `filtrer_comp_diabete_kit` |
| astérisques du diabète (`codes_diab`, doctrine yaml) | `code` | filtrés au chargement du contexte de tirage |

Imprimé par référence : « N codes exclus par la doctrine kit (L lignes, effectif E) : <10 premiers avec effectif et motif> »,
consigné au méta du magasin (`doctrine_kit$filtre`, conservé pour les références sautées). **AUCUN filtre sur les graines ni
sur le catalogue** ; les colonnes `diag2` des références (clés de strate, qui doivent épouser le catalogue) ne sont pas
filtrées. Non filtrées non plus : `ref_distribution_e660` (ne fournit pas de codes : elle pondère les cibles, restreintes
par ailleurs), `ref_nb_chroniques` (aucun code), `ref_v_admin_*` et `ref_pivots_courts` (`diag2` = clé / DP, traité à la
sélection), `ref_substitution_imprecis` (aval, inchangée — brief (c)).

### 27.4 E669 → E660x : cibles dérivées du kit

`convertir_e669`, `classes_e660`, `repartir_e669_nu`, `convertir_e669_comptes` reçoivent un argument `cibles` (défaut `NULL`
= comportement d'origine, inchangé). Les fabriques passent `cibles_e660_kit(kit)` — les E660x codables du kit — sur les
colonnes POURVOYEUSES seulement (`das` de `ref_das_chronique` et `ref_das_aigu`, `das_a` / `das_b` des paires). Mécanique de
répartition (plus forts restes) inchangée. Un E669x dont l'image E660x est supprimée redevient un E669 « nu », réparti sur
les cibles ; la distribution observée est restreinte aux cibles.

**Écarts (consignés).**
- *Périmètre* : la conversion des clés `diag2`, du catalogue, des pivots courts, des `v_admin` et de
  `ref_substitution_imprecis` garde ses cibles d'origine. Y toucher changerait les graines et les `diag2` du catalogue, donc
  les `id_profil` — interdit par le brief. Conséquence : un profil dont le DP est E6600 reste au catalogue et est écarté à
  la sélection comme DP non codable (§27.5) → Q100.
- *Repli* : si AUCUNE classe observée n'est parmi les cibles, la cible est `E660<BARE_E669_DEFAUT>` si elle est codable,
  sinon la DERNIÈRE cible du kit (E6609 au kit 2025) → Q99.
- Un E6600 / E6601 / E6602 codé TEL QUEL dans la base n'est pas re-ciblé : il est retiré par le filtre §27.3 (compté).
- `convertir_e669_combo` et `convertir_e669_distinct` (graines du catalogue, usage historique) ne sont PAS modifiées.

### 27.5 DP interdits

`etape_selection_longs` : les profils dont `diag2` est interdit en DP ou non codable sont écartés à la LECTURE du catalogue,
avant le compte des DP et les quotas (les trois modes ; le catalogue reste intact, `nrow_catalogue` du méta reste le
catalogue entier). Imprimé : « N profils exclus, M scénarios potentiels : doctrine kit, DP interdit (codes) » ; au méta de
sélection : `doctrine_kit` (kit, codes, motifs, par population). `etape_tirage_courts` : un pivot dont le DP est interdit
n'est pas tiré (même ligne imprimée, `doctrine_kit` au méta des courts, tirable intact).

**Définition de M (écart : le brief ne la fixe pas).** Longs `quota_dp_fixe` : X de la population pour chaque DP exclu (ce que
le quota lui aurait donné) ; `quota_dp` : DP exclus × quota par DP ; `catalogue_complet` : profils × variantes. Courts : la
part du budget que ces pivots auraient reçue au poids → Q107. La version du kit est consignée au méta de sélection mais n'en
est pas une clé bloquante → Q102.

### 27.6 Le token « NA »

Cause : `collapse_graine` rend le texte `"NA"` pour une graine vide ; l'assemblage le collait dans `diagnostic_associes`.
Correctif : `nettoyer_tokens_das` (filtre NA, `"NA"`, vide) AVANT le collage dans `sample_das_long` et `sample_das_court`,
et `nettoyer_das_colle` à l'adoption (les deux branches). **Les graines restent telles quelles** : la colonne `graine` de
sortie vaut toujours `"NA"`, le catalogue et les identifiants ne bougent pas (la recette `id_v1` porte sur la graine).

**Écart (motif).** Le brief propose l'assertion `^[A-Z][0-9A-Z]+$` — qui ACCEPTE « NA » et refuse les 360 codes à « + » du
kit. Motif retenu : `MOTIF_CODE_DAS = ^[A-Z][0-9]{2}[0-9A-Z+]*$` (une lettre, deux chiffres, puis chiffres / lettres / +) → Q97.

### 27.7 Contrôles « zéro code hors kit » du livrable

`controle_kit` (helpers M5), appliqué aux deux branches dans `etape_finalisation` : (a) `dp_hors_kit` — DP absent du kit, non
codable ou interdit en DP ; (b) `das_hors_kit` — DAS absent, non codable ou interdit en DAS ; (c) `tokens_non_code`. Section
« 5c. Doctrine kit courant » du rapport (une ligne par branche / population, restes par code), **comptés au TOTAL anomalies**,
méta du livrable `doctrine_kit`. À l'adoption : mêmes contrôles, INFORMATIFS (rapport d'adoption section D, méta ; non comptés).

**Décision utilisateur du 2026-12-03 (consignée).** Un profil long dont la GRAINE porte un code hors kit : *aucune action,
compter*. Le profil est tiré, le code apparaît au livrable, le contrôle le compte et le marque « porté par la graine »
(`das_hors_kit_graine`, colonne `dont_graine`). Un `TOTAL anomalies > 0` est donc possible sous un kit qui supprime un code
présent dans des graines → Q98. **Décision REMPLACÉE le 2026-12-04 (Q98 actée, §27.15)** : le profil à graine hors kit
n'est plus sélectionné ; le critère « TOTAL anomalies = 0 » redevient vrai pour les campagnes nouvelles. Le marquage « porté
par la graine » subsiste au contrôle (il ne doit plus rien compter hors adoption, où il reste informatif).

### 27.8 Adoption : re-habillage des longs

**Défaut confirmé sur pièces** : l'adoption recopiait l'habillage de l'ancien corpus (tenues multiples sans suffixe, durée +
modes NA, durées < 3). L'habillage est la couche rejouable : `etape_adopter_campagne` (1) prépare l'ancien corpus comme avant
(`preparer_longs_adoptes` : identifiants, `hash_das`, registre — écrits AVANT le re-habillage, donc inchangés) ; (2)
`rehabiller_longs_adoptes` retire `COLS_ADMIN` + `duree` (+ `repli_admin`), garde UNE ligne par `id_scenario`, rejoue
`habiller_admin` (photographie courante pondérée par n, périmètre de durée, repli hiérarchique, `NB_VARIANTES_ADMIN_LONGS`,
suffixe -aN si N > 1) et recalcule DPEC / TPEC avec la durée re-tirée ; (3) retire les tokens « NA » des deux branches ;
(4) applique les contrôles de la finalisation (zéro NA d'habillage, lignes = scénarios × N, durées dans `DUREE_LONGS`,
distribution de `repli_admin`) et les contrôles du kit à titre informatif ; (5) écrit `rapport_adoption_<C>.txt` (le
`rapport_<C>.txt` reste l'annexe d'origine) et le méta (`habillage_longs` avant / après, `tokens_na_retires`, `doctrine_kit`).
Seed : `seed_campagne(SEED, campagne) + 4e6` (déterministe : relance = même livrable). Courts historiques adoptés tels quels.

**Points à connaître.** L'adoption exige désormais le kit et un magasin de références à jour (garde standard : elle lit
`ref_v_admin_longs`). `hash_das` du livrable adopté porte sur les DAS tels que tirés, AVANT retrait des tokens « NA »
(c'est la valeur du registre). `verifier_adoption` compte les scénarios sans le suffixe -aN. Une campagne déjà adoptée se
ré-adopte en relançant l'outil sur les mêmes sources (réécriture idempotente, registre inchangé) → Q104.

### 27.9 Empreinte canonique de la branche longs : justification AVANT, et constat

**Justification préalable (procédure CLAUDE.md §3).** Deux mécanismes du chantier peuvent légitimement changer la branche
longs d'une campagne : (i) le filtre des tokens « NA » (un scénario dont la graine est vide perd le DAS « NA ») ; (ii) le
kit (références filtrées, cibles E669, profils à DP interdit exclus). Ni l'un ni l'autre ne touche la graine, les pivots ou
la recette : **les `id_profil` de la fixture doivent être identiques avant et après**.

**Preuve d'identité des identifiants.** Empreintes calculées sur le commit `b56a7cc` AVANT toute modification (copie de
travail de la suite, hors dépôt), puis figées dans `tests/test_chaines_sqlite.R` et vérifiées après, sous kit neutre ET sous
kit réduit : catalogue complet `a396c5fb7de23ada` (1 047 profils, 18 colonnes), `id_profil` `18d3332291bb9cac`, tirable
courts `51e8e8ba359cd8e0` (165 pivots), identifiants courts `18386489d3546c0a`.

**Constat — écart au brief §7 : pas de re-figeage.** La campagne fixture C2 ne tire aucun profil à graine vide, et la suite
historique tourne sous le kit fixture NEUTRE (tous les codes fictifs codables) : l'empreinte canonique reste
**`a54029641743361a`** (54 lignes, 36 colonnes), inchangée. Aucune nouvelle valeur n'est donc proposée. Le kit neutre est le
bras témoin : il prouve que la doctrine ne change rien quand le kit n'exclut rien. Le kit réduit est exercé dans un projet
dédié (`projet_v8_kit`), par des propriétés et non par une empreinte figée → Q101.

**Tests d'identité avec les anciens scripts (`tests/ancien_20260914/`, INTACT) : périmètre recadré.** Ces instantanés
sourcent les helpers courants : ils héritent du filtre « NA » et restent identiques au nouveau flux. Assertions recadrées :
(1) « graine conservée » — la graine vide n'est plus attendue dans les DAS ; (2) liste des fichiers de `10_references`
(+ kit et son méta) ; (3) adoption C0 — longs = une ligne par scénario du registre (et non plus les lignes du corpus source) ;
(4) statuts — `REFS_EXPORTABLES` ⊂ `NOMS_REFS` ∪ `REFS_IMPORTEES` ; (5) projet réorganisé — ses références, antérieures au
kit, sont en écart : la suite l'affirme, puis déclare les clés du kit à leur méta pour dérouler la suite sans re-extraction.

### 27.10 Mode démo : garde « poste réel »

`refuser_poste_reel(racine)` (demo/mock_pratihque.R), appelée par `demo/session_demo.R` avant tout effet : si
`config_locale.R` existe à la racine du dépôt → stop « poste réel détecté — le mode démo est réservé aux environnements de
test ; supprimez config_locale.R si c'est vraiment voulu ». Chunks `mode_demo` de 01 et 02 : en-tête mis à jour. La démo
écrit son kit fixture (`demo/resultats/kit_fixture/codes.csv`, variante « reduit ») et pose `SCENARIOS_PMSI_KIT_CSV`.

### 27.11 Documentation

`VISITE_GUIDEE.md` : §5f (trois types de références, doctrine kit), §5g (l'adoption rejoue l'habillage), tableau des statuts,
chronologie. `01_preparation_donnees.Rmd` : encadré FORCER_* (nouveau kit, kit absent), chunk `references`, chunk `mode_demo`.
`02_campagne.Rmd` : chunk `mode_demo`, chunk `finalisation` (section 5c). `03_outils_maintenance.Rmd` : section 0b et chunk
`importer_codes_kit`, en-tête et chunk `adoption`, trois lignes à la table des symptômes. `README.md` : une ligne. `RUN.md` :
une ligne à la table des étapes, deux aux outils.

### 27.12 Tests

`tests/test_helpers.R` (+17) : kit fixture, `preparer_kit` et ses validations, index et motifs, `filtrer_ref_kit` (une et deux
colonnes, exemptions), `filtrer_comp_diabete_kit`, cibles E669 (`convertir_e669`, `classes_e660`, `convertir_e669_comptes` :
E6600 jamais cible, effectif conservé, kit neutre == sans cibles), token « NA », `sample_das_long` à graine vide,
`controle_kit` et fusion, clés du magasin, `rehabiller_longs_adoptes`, `verifier_adoption`, garde du mode démo (avec / sans
`config_locale.R`).

`tests/test_chaines_sqlite.R` : kit neutre pour les sessions historiques ; garde figée des empreintes ; plus de token « NA »
au livrable ; magasin réorganisé (kit absent → arrêt actionnable ; kit importé → écart → FORCER_REFS) ; **adoption réparée**
(ancien corpus à tenues multiples + NA + durées courtes + tokens « NA » → une ligne par scénario, zéro NA, durées du
périmètre, identifiants et registre bit-identiques, contrôles kit informatifs, déterminisme) ; **projet sous kit réduit**
(références filtrées, E6600 jamais cible, catalogue et identifiants == empreintes figées, DP interdits exclus et comptés à
la sélection et aux courts, livrable : zéro DP hors kit, zéro token non-code, zéro DAS hors kit côté courts, restes des
longs tous portés par la graine et égaux au TOTAL anomalies ; changement de kit → écart ; kit absent → arrêt actionnable).

### 27.13 Vérifications

Base verte établie AVANT le chantier sur `b56a7cc` : helpers 386 / 383, SQLite 202 / 202, démo (277 longs, 1 963 courts,
TOTAL anomalies = 0) et notebooks 01 / 02 verts avec et sans arrow.

| Passe | Résultat |
|---|---|
| `tests/test_helpers.R` avec / sans arrow | 403 / 400 (+17) |
| `tests/test_chaines_sqlite.R` avec / sans arrow | 219 / 219 (+17 ; empreinte longs C2 = `a54029641743361a` inchangée dans les deux modes ; empreintes catalogue / `id_profil` / tirable courts / identifiants courts == valeurs figées avant le chantier, sous kit neutre et sous kit réduit) |
| `demo/creer_base_demo.R` + `demo/lancer_demo.R` avec / sans arrow | verts, sous le kit fixture « reduit » : 113 longs (34 pédiatrie, 79 adulte), 1 760 courts |
| `01_preparation_donnees.Rmd` (`--raz`) puis `02_campagne.Rmd` en mode démo, avec / sans arrow | verts, de haut en bas (11 chunks / 1 sauté ; 14 / 1) |

Volumes de la démo sous kit réduit (identiques avec et sans arrow) : sélection des longs — « 391 profils exclus, 1200 scénarios
potentiels : doctrine kit, DP interdit (3 DP : E6600, I500, K802) » ; courts — « 65 profils exclus, 819 scénarios potentiels » ;
rapport — « doctrine kit : anomalies = 129 (dont portées par la graine des profils longs = 129) », `TOTAL anomalies = 129` :
uniquement des restes portés par la graine (Q98, Q103) ; zéro DP hors kit, zéro token non-code, zéro DAS hors kit côté courts.
La baisse des longs de la démo (277 → 113) est l'effet attendu de l'exclusion de 3 DP fictifs sur 8.

Projet de test sous kit réduit (`projet_v8_kit`) : références — 4 codes exclus de `ref_das_chronique` (E6600, I500, E6602,
M199), 5 de `ref_das_aigu` (+ D649), 4 des paires, 0 de `ref_comp_diabete` ; E660x pourvus : E6609 seul (repli, Q99) ;
livrable K1 : 10 DAS hors kit, tous portés par la graine, `TOTAL anomalies = 10`.

Adoption (fixture) : l'ancien corpus longs des anciens scripts porte 108 lignes pour 86 scénarios (30 lignes à NA d'habillage,
5 durées hors 3-100) → 86 lignes après re-habillage, zéro NA, toutes au niveau de repli 0.

`tests/ancien_20260914/` : intact (aucune modification). Recettes `id_v1` / `id_courts_v1` et leurs valeurs de test : intactes.

### 27.14 Questions (aucune action non autorisée)

- **Q94** (brief a) — *Consignée sans action le 2026-12-04 (filtre v2 si l'ATIH livre des listes sexe / âge).* Résidus de cohérence sexe / âge au corpus : 56 DAS du chapitre O (grossesse) chez des hommes ; 132 codes
  P (périnatal) hors de la classe [0-1[, dont 31 chez des mères. Non traités ici (le kit ne porte pas ces contraintes).
- **Q95** (brief b) — *Consignée sans action le 2026-12-04 (typologie pédiatrique : à porter au consortium).* Environ 103 000 scénarios longs `lt_18` sont rangés dans des classes DPEC libellées « adultes ».
  Typologie non modifiée.
- **Q96** (brief c) — *Consignée sans action le 2026-12-04 (substitution des imprécis : reste à l'aval).* Les DAS imprécis et la substitution des DP imprécis restent à l'aval ; `ref_substitution_imprecis`
  n'est ni filtrée par le kit ni modifiée.
- **Q97** — *CONFIRMÉE le 2026-12-04 (§27.15).* Motif des tokens : `^[A-Z][0-9]{2}[0-9A-Z+]*$` retenu au lieu du `^[A-Z][0-9A-Z]+$` du brief (qui accepte « NA »
  et refuse les codes à « + »). À confirmer.
- **Q98** — *ACTÉE le 2026-12-04 : exclusion à la sélection des profils à graine hors kit, implémentée (§27.15).* Restes portés par la graine (décision du 2026-12-03 : compter, ne pas corriger) : ils entrent au TOTAL anomalies,
  dont le critère affiché en 02 reste « = 0 ». Faut-il un critère à deux étages (« anomalies hors graine = 0 ») ou, à terme,
  écarter à la sélection les profils dont la graine porte un code hors kit ? L'audit situe M1426 / M1427 / M1467 hors des
  graines ; I500 (210) et E6600 (7) sont à situer sur le corpus réel.
- **Q99** — *ACTÉE le 2026-12-04 : repli E6609 confirmé, justifié sémantiquement (§27.15).* Repli des cibles E669 quand aucune classe observée n'est codable : dernière cible du kit (E6609). À confirmer
  (alternative : proportionnel uniforme sur les cibles, ou une cible nommée en config).
- **Q100** — *ACTÉE le 2026-12-04 : NON ; décision différée à la prochaine régénération de périmètre (§27.15).* Conversion E669 du catalogue et des clés `diag2` non re-ciblée (identifiants intacts) : les profils à DP E6600
  sont exclus à la sélection. Les re-cibler à la prochaine régénération du catalogue changerait leurs `id_profil` : décision
  à prendre avec une régénération, pas ici.
- **Q101** — *ACTÉE le 2026-12-04 : NON, une seule empreinte sacrée, sous kit neutre (§27.15).* Empreinte canonique des longs inchangée (`a54029641743361a`) sous kit neutre : pas de re-figeage. Souhaitez-vous
  une SECONDE empreinte figée, sous kit réduit (procédure §3 : justification, puis valeur) ?
- **Q102** — *ACTÉE le 2026-12-04 : suffisant (§27.15).* La version du kit est consignée au méta de sélection sans en être une clé : un changement de kit en cours de
  campagne est arrêté par la garde des références, pas par celle de la sélection. Suffisant ?
- **Q103** — *ACTÉE le 2026-12-04 : la démo RESTE sous kit réduit ; son total retombe à 0 par Q98 (§27.15).* La démo tourne sous le kit fixture « reduit » : elle montre la doctrine à l'œuvre mais affiche un
  `TOTAL anomalies > 0` (restes portés par la graine), signalé dans le chunk `finalisation` de 02. Préférez-vous le kit neutre
  en démo (total à 0, doctrine invisible) ?
- **Q104** — *ACTÉE le 2026-12-04 : garde standard conservée (§27.15).* Sur le poste réel, l'ordre imposé est : importer le kit (03), `FORCER_REFS` en 01 (connexion base), puis
  relancer l'adoption de C1 pour réparer son livrable. L'adoption pourrait ne garder QUE la photographie admin (elle n'utilise
  pas les références filtrées) et s'éviter la régénération : garde standard conservée ici, à arbitrer.
- **Q105** — *ACTÉE le 2026-12-04 : acceptée, commodité tests / démo uniquement, documentée (§27.15).* `SCENARIOS_PMSI_KIT_CSV` (import automatique du kit fixture pour les tests et la démo) : acceptable, ou
  préférez-vous un appel explicite `importer_codes_kit` dans `lancer_demo.R` et un chunk démo en 01 ?
- **Q106** — *ACTÉE le 2026-12-04 : les deux comportements confirmés (§27.15).* `ref_paires_chroniques` est filtrée (le brief la nomme) alors qu'elle est exportable et sert une mesure aval :
  les paires historiques impliquant un code supprimé n'y figurent plus. `ref_distribution_e660` garde ses classes E6600-2
  observées (inoffensives : restreintes aux cibles à l'usage). À confirmer.
- **Q107** — *ACTÉE le 2026-12-04 : définition retenue, formule écrite en légende du rapport (§27.15).* Définition de « M scénarios potentiels » (§27.5) : à confirmer.
- **Q108** — *PRISE EN NOTE le 2026-12-04 : compte réel examiné à la première sélection C2 (§27.15).* Sur le kit réel, 26 536 codes « cause externe » sont interdits en DP et 76 + 441 autres : tout profil du catalogue
  dont le DP en fait partie sera exclu à la prochaine sélection (l'audit en compte 36). Le compte exact sera imprimé à la
  première sélection réelle ; rien n'est retiré du catalogue.

### 27.15 Arbitrages du 2026-12-04 sur le compte rendu (`e570f8f`) — Q98 implémentée

Réponse de l'utilisateur au compte rendu du chantier : les deux écarts sont acceptés (empreinte longs non re-figée ; motif
`^[A-Z][0-9]{2}[0-9A-Z+]*$`, Q97 confirmée), Q98 est actée et à implémenter avant le push, les autres questions sont
arbitrées ci-dessous. Accord de push donné pour l'ensemble, après passes complètes.

**Q98 — exclusion à la sélection des profils à graine hors kit (implémentée).** Pas de critère à deux étages : les codes hors
kit portés par la GRAINE rejoignent la doctrine des DP interdits (§27.5). Un profil long dont la graine (colonne
`diagnostic_associes` du catalogue) porte un code absent du kit, non codable ou interdit en DAS n'est pas sélectionné.
- Helpers purs (section M2) : `graine_admise_kit(graines, ik)` (logique par ligne ; la graine vide, texte « NA », est
  admise), `codes_graine_hors_kit` (occurrences par code), `additionner_codes`, `texte_graine_hors_kit` ;
  `exclure_dp_interdits` (déplacée d'`etapes.R` vers `helpers.R`, pour être testée par la suite helpers) écarte désormais
  les DP interdits PUIS les graines hors kit et rend en plus `n_graine` et `codes_graine`. Un profil n'est compté qu'à UN
  titre : la graine n'est examinée que parmi les profils dont le DP est admis.
- `etape_selection_longs`, mode `quota_dp_fixe` : exclusion à la lecture, AVANT les quotas — la pré-passe par lettre lit
  aussi la graine ; un DP dont tous les profils sont écartés ne compte plus au nombre de DP de sa population (liste au
  méta : `dp_sans_profil_tirable`) ; la pré-passe des plafonds et la boucle par lettre appliquent la même exclusion. Modes
  historiques (`quota_dp`, `catalogue_complet`) et `relire_selection_longs` : même exclusion, par la même fonction.
- Imprimé à la sélection : « N profils exclus : doctrine kit, graine hors kit (codes = occurrences) ». Méta de sélection
  (`doctrine_kit`) : `profils_exclus_graine_hors_kit`, `codes_graine_hors_kit`, `profils_exclus_graine` par population.
- Rapport de finalisation, section 5c : sous-bloc « exclusions à la sélection » (longs : DP interdit, graine hors kit ;
  courts : DP interdit) et légende de M (Q107).
- **Courts : cas inexistant.** Les pivots courts n'ont pas de graine (leurs DAS sont entièrement tirés dans des références
  filtrées) : la garde est sans objet ; le méta du tirage courts le dit (`pivots_exclus_graine_hors_kit = 0`, `note_graine`).
- Catalogue, tirable, `id_profil`, registre : INTACTS (empreintes figées vérifiées sous kit neutre et sous kit réduit).
- Le critère « TOTAL anomalies = 0 » redevient vrai partout pour les campagnes nouvelles, démo comprise (Q103). L'adoption
  reste la seule exception, en informatif. Le marquage « porté par la graine » du contrôle est conservé (il sert l'adoption).

**Empreinte canonique des longs (procédure CLAUDE.md §3) : justification AVANT.** Q98 n'écarte un profil que si sa graine
porte un code hors kit ; la suite historique tourne sous kit NEUTRE, où toute graine est admise (assertion
`all(graine_admise_kit(g, ikn))`) : la sélection de C2 ne peut pas changer. Constat après : `a54029641743361a` inchangée
(54 lignes, 36 colonnes), avec et sans arrow. Aucune nouvelle valeur proposée.

**Autres arbitrages.**
- **Q99** — repli E6609 confirmé, avec sa justification SÉMANTIQUE au commentaire de `classes_e660` : E6609 est « obésité
  due à un excès calorique, sans précision » de la classe d'IMC, et non « la dernière du kit ». Le code le dit désormais
  explicitement (E660<défaut> s'il est codable, sinon E6609, à défaut seulement la dernière cible) ; résultat inchangé.
- **Q100** — NON : la conversion E669 du catalogue n'est pas re-ciblée. **Décision différée, échéance : la prochaine
  régénération de PÉRIMÈTRE (ajout d'une année)**, où les `id_profil` bougent de toute façon. À rappeler à ce moment-là.
- **Q101** — NON : une seule empreinte sacrée, sous kit neutre. — **Q102** — suffisant. — **Q104** — garde standard conservée.
- **Q103** — la démo RESTE sous kit réduit ; son total d'anomalies retombe à 0 par Q98. Phrase du notebook 02 corrigée.
- **Q105** — `SCENARIOS_PMSI_KIT_CSV` acceptée, documentée comme commodité des tests et de la démo UNIQUEMENT (commentaire
  d'`etapes.R`, notebook 03, `RUN.md`) ; poste réel = import explicite.
- **Q106** — les deux comportements confirmés (`ref_paires_chroniques` filtrée ; `ref_distribution_e660` garde ses classes).
- **Q107** — définition de M retenue, **formule écrite en légende** (`LEGENDE_SCENARIOS_POTENTIELS` : rapport 5c, métas de
  sélection et du tirage courts).
- **Q108** — pris en note : compte réel examiné à la première sélection C2.
- **`hash_das` du livrable adopté** : calculé sur les DAS tels que tirés (avant retrait des tokens « NA ») — une ligne
  explicite au méta du livrable adopté (`hash_das`).
- **Q94, Q95, Q96** — consignées sans action (résidus sexe / âge → filtre v2 si l'ATIH livre des listes ; typologie
  pédiatrique → consortium ; substitution des imprécis → aval).

**Écarts.**
- `exclure_dp_interdits` change de fichier (`etapes.R` → `helpers.R`) : fonction pure, déplacée pour être testable sans
  base ; aucun changement de comportement hors Q98.
- Une première version du test SQLite exigeait qu'un profil à graine vide figure dans la sélection du projet sous kit
  réduit : condition fragile (15 lignes sélectionnées), retirée ; la graine vide admise est prouvée au niveau du helper.
  De même, un code d'exemple (E119) absent du kit fixture avait été pris pour « admis » dans le test : remplacé.
- Correctif en cours de chantier : `graine_admise_kit` rend `logical(0)` sur un vecteur vide (`split_das` ne le supporte
  pas) — cas d'une lettre sans profil dans la pré-passe des plafonds, vu en démo.

**Tests.** Helpers : +1 assertion (graine admise / codes / exclusion disjointe DP puis graine / sans colonne de graine /
textes / légende). SQLite, projet sous kit réduit : +1 assertion (sélection : profils à graine hors kit exclus, comptés,
imprimés, codes et comptes par population au méta) ; l'assertion « livrable sous kit réduit » est réécrite : ZÉRO DAS hors
kit sur les deux branches, `TOTAL anomalies = 0`, exclusions et légende au rapport.

#### Vérifications (2026-12-04)

| Passe | Résultat |
|---|---|
| `tests/test_helpers.R` avec / sans arrow | 404 / 401 (+1) |
| `tests/test_chaines_sqlite.R` avec / sans arrow | 220 / 220 (+1 ; empreinte longs C2 = `a54029641743361a` inchangée dans les deux modes ; empreintes catalogue / `id_profil` / tirable courts / identifiants courts == valeurs figées, sous kit neutre et sous kit réduit) |
| `demo/creer_base_demo.R` + `demo/lancer_demo.R` avec / sans arrow | verts, sous le kit fixture « reduit » : 42 longs (1 pédiatrie, 41 adulte), 1 760 courts, **`TOTAL anomalies = 0`** |
| `01_preparation_donnees.Rmd` (`--raz`) puis `02_campagne.Rmd` en mode démo, avec / sans arrow | verts, de haut en bas (11 chunks / 1 sauté ; 14 / 1), `TOTAL anomalies = 0` |

Volumes de la démo (identiques avec et sans arrow) : « 391 profils exclus, 1200 scénarios potentiels : doctrine kit, DP
interdit (3 DP : E6600, I500, K802) » ; « 287 profils exclus : doctrine kit, graine hors kit (E6600 = 144, E6602 = 49,
M199 = 47, D649 = 43, I500 = 25 ; occurrences dans les graines exclues) » ; courts : « 65 profils exclus, 819 scénarios
potentiels » ; rapport : « doctrine kit : anomalies = 0 (dont portées par la graine des profils longs = 0) ». Les longs de la
démo passent de 113 à 42 (→ Q109). Projet de test sous kit réduit (même base fictive) : mêmes 287 profils exclus pour graine
hors kit ; livrable K1 : zéro DAS hors kit, `TOTAL anomalies = 0`.

`tests/ancien_20260914/` : intact. Recettes `id_v1` / `id_courts_v1` et leurs valeurs de test : intactes.

#### Questions (aucune action non autorisée)

- **Q109** — *ACTÉE le 2026-12-04 : alléger le kit fixture, ne pas toucher la base fictive (§27.16).* La démo sous kit réduit ne produit plus que 42 scénarios longs (1 en pédiatrie, 41 en adulte ; 113 avant
  Q98) : dans la base fictive, 287 profils sur les 656 à DP admis portent en graine un des cinq codes que le kit fixture
  réduit retire (E6600, E6602, M199, D649, I500). La démo reste verte et montre la doctrine, mais sa branche longs est
  devenue maigre. Faut-il alléger le kit fixture réduit de la démo (retirer moins de codes fréquents en graine) ou enrichir
  la base fictive ? Rien n'est modifié.
- **Q110** — *ACTÉE le 2026-12-04 : consigne permanente, même régime que Q108 (§27.16).* Sur le corpus réel, le nombre de profils exclus pour graine hors kit n'est pas connu d'avance (l'audit situe
  I500 à 210 occurrences et E6600 à 7, à situer entre graines et DAS tirés). Comme pour Q108, le compte exact et la liste des
  codes seront imprimés à la première sélection de C2 et consignés au méta ; à examiner à ce moment-là.

### 27.16 Q109 actée — kit fixture réduit ALLÉGÉ ; Q110 actée — consigne permanente

**Décision (2026-12-04).** Q109 : alléger le kit fixture, NE PAS toucher la base fictive (le générateur est la source unique
des tests et de la démo : l'enrichir ferait onduler toutes les fixtures SQLite et leurs valeurs figées). Recomposer la liste
des codes retirés avec des codes rares en graine, chaque chemin de filtre restant exercé par au moins un cas réel. Cible :
une branche longs de la démo représentative (ordre de la centaine, plusieurs scénarios dans chaque population).

**Mesure préalable (catalogue fictif : 1 047 profils, 8 DP).** Le pool de DAS de la base fictive est tiré UNIFORMÉMENT : il
n'y a pas de code rare en graine. Profils portant le code en graine : E6600 = 231, K802 = 113, F172 = 107, J449 = 103,
J440 = 101, I48 = 99, C189 = 95, E6602 = 90, F050 = 86, F102 = 85, G20 = 82, Z511 = 79, D649 = 74, N185 = 70, R2630 = 68,
I110 = 66, E785 = 64, M199 = 62, N189 = 61, I509 = 53, **I500 = 41** (le plus rare). Les codes du diabète (E102, E1120,
E1128, E1198, N083) et I10 ne sont jamais en graine. DP : K802 = 169, J449 = 151, E102 = 136, E1120 = 129, I10 = 122,
C189 = 118, I500 = 115, E6600 = 107.

**Liste retenue (variante « reduit » de `generer_kit_fixture`) et motif de chaque choix.**

| Code | Statut au kit réduit | Chemin exercé (cas réel) | Coût |
|---|---|---|---|
| K802 | interdit en DP seulement (codable, admis en DAS) | un DP interdit ; reste pourvu en DAS | 169 profils (DP), aucune graine |
| I500 | père interdit (fils I5000 codable) | un père interdit ; DP non codable ; graine hors kit ; DAS filtré de `ref_das_chronique` (complétion), `ref_das_aigu` (saturation) et des paires | 115 profils (DP) + les graines : c'est le code le plus rare en graine |
| E6602 | supprimé | un E660x supprimé : cibles E669 = E6600, E6603..E6609 (E6602, classe observée, n'est plus pourvue) ; DAS filtré ; graine hors kit | seul E660x supprimable hors E6600 (231 graines + 107 DP) |
| E1198 | ABSENT du kit | « absent du kit » : filtre de `ref_comp_diabete` | jamais en graine |
| N083 | interdit en DAS seulement | drapeau porté au kit (codes de saturation du diabète) | jamais en graine ni dans les références : sans cas dans la chaîne |
| E669 (père interdit), E6601, E6690..E6692, H360 (supprimés) | inchangés | cibles E669 ; astérisque du diabète | aucun (absents du catalogue converti) |

Retirés de la liste d'origine : **E6600** supprimé (338 profils touchés), **M199** absent (62 graines), **D649** interdit en
DAS (74 graines). Deux compositions ont été essayées sur la démo : sans K802 (367 longs) et avec K802 (278 longs) ; la seconde
est retenue, parce qu'elle garde un cas réel du chemin « interdit en DP mais admis en DAS » et retrouve le volume d'avant la
doctrine kit (277).

**Écarts.**
- *« Un seul profil à graine hors kit » est inatteignable sans toucher la base fictive* : le code le plus rare en graine y
  figure dans 41 profils, et l'exigence « un E660x supprimé » impose E6602 (90 graines). Résultat : 88 profils exclus pour
  graine hors kit (8 % du catalogue ; 287 auparavant). → Q111.
- *Variante « collisions » ajoutée au générateur* : la composition d'origine est conservée sous ce nom pour les tests
  UNITAIRES de `tests/test_helpers.R` (elle réunit tous les genres de collision sur des codes fréquents : absent, interdit en
  DAS seulement, E6600 supprimé → repli E6609). Ces assertions unitaires restent donc inchangées ; seule la ligne qui
  fabrique leur kit change (`"reduit"` → `"collisions"`). Non demandé au brief → Q112.
- Chemins qui n'ont plus de cas réel dans la CHAÎNE (ils restent prouvés en unitaire) : « interdit en DAS seulement » sur un
  code pourvu, et le repli E6609 (aucune classe observée codable).

**Tests.** Suite SQLite, projet sous kit réduit : listes `HORS_DAS` / `DP_INTERDITS` recomposées ; cibles E669 attendues =
E6600, E6603..E6609 ; exclusions des références : 2 codes (I500, E6602) en chronique et en aigu, 1 (E1198) en complications du
diabète ; graines exclues = {E6602, I500}, moins de 15 % du catalogue. Aucune assertion ajoutée ni retirée. Empreintes sous kit
neutre : inchangées par construction (le kit neutre n'est pas touché).

**Q110 — consigne permanente (même régime que Q108).** À la première sélection RÉELLE de C2, les comptes imprimés (profils
exclus pour DP interdit ET pour graine hors kit, avec les codes) sont EXAMINÉS avant de poursuivre la campagne : montrés à
l'utilisateur et revus ensemble. Aucun changement de code.

#### Vérifications (2026-12-04)

Base verte avant : `0247448` (helpers 404 / 401, SQLite 220 / 220, démo et notebooks verts).

| Passe | Résultat |
|---|---|
| `tests/test_helpers.R` avec / sans arrow | 404 / 401 (inchangé ; l'assertion « kit fixture du générateur » vérifie désormais les deux variantes) |
| `tests/test_chaines_sqlite.R` avec / sans arrow | 220 / 220 (inchangé ; empreinte longs C2 = `a54029641743361a` inchangée dans les deux modes ; empreintes catalogue / `id_profil` / tirable courts / identifiants courts == valeurs figées, sous kit neutre et sous kit réduit) |
| `demo/creer_base_demo.R` + `demo/lancer_demo.R` avec / sans arrow | verts : **278 longs (31 pédiatrie, 247 adulte)**, 1 833 courts, `TOTAL anomalies = 0` |
| `01_preparation_donnees.Rmd` (`--raz`) puis `02_campagne.Rmd` en mode démo, avec / sans arrow | verts, de haut en bas (11 chunks / 1 sauté ; 14 / 1), `TOTAL anomalies = 0` |

Volumes de la démo (identiques avec et sans arrow) : références — 2 codes exclus de `ref_das_chronique`, de `ref_das_aigu` et
des paires (I500, E6602), 1 de `ref_comp_diabete` (E1198, absent du kit) ; sélection — « 284 profils exclus, 668 scénarios
potentiels : doctrine kit, DP interdit (2 DP : I500, K802) », « 88 profils exclus : doctrine kit, graine hors kit (E6602 = 60,
I500 = 30) » ; courts — « 29 profils exclus, 376 scénarios potentiels ». Projet de test sous kit réduit : mêmes 88 profils ;
E660x pourvus par les références : E6600 seul ; livrable K1 : `TOTAL anomalies = 0`.

`tests/ancien_20260914/` : intact. Recettes `id_v1` / `id_courts_v1` et leurs valeurs de test : intactes. Base fictive
(`generer_donnees_fictives`) : non modifiée.

#### Questions (aucune action non autorisée)

- **Q111** — La cible « un seul profil à graine hors kit » n'est pas atteignable avec la base fictive actuelle (pool uniforme :
  88 profils exclus au mieux en gardant un E660x supprimé et un père interdit). Est-ce acceptable, ou souhaitez-vous qu'un
  futur chantier sur le générateur introduise un code rare (au prix de la régénération des fixtures) ?
- **Q112** — La variante « collisions » du kit fixture (composition d'origine, pour les tests unitaires) : acceptable, ou
  préférez-vous une seule variante réduite et des assertions unitaires réécrites sur la liste allégée ?

---

## 28. Micro-lot « repli des codes hors kit : yaml diabète + adoption »

**Constat inter-projets (recode-icd, 2026-12-08), vérifié sur pièces par l'utilisateur.** Les codes M1426 / M1427 / M1467
(supprimés du kit 2025) sont encore DANS le livrable C1 adopté (6 970 DAS) : le filtre des références (§27.3) ne protège
que les tirages FUTURS, pas un corpus déjà tiré. Ils figurent AUSSI dans `referentiels/codes_diabete.yaml` (axe
arthropathie, astérisques de la complication 6), où le filtre du kit les neutralise — au prix d'une amputation
silencieuse de l'axe : zéro candidat après filtre, donc une dague E1x.6 tirée SANS astérisque. Leurs pères sont codables
au kit 2025 (M142, M146). **Décision : repli vers le père codable, partout.** Commit de base : `cd81cad`.

Vérifié de mon côté dans le `codes.csv` de la livraison recode-icd `0715ee4` (kit 2025, 42 897 codes) : M14 = père
interdit ; M142 « Arthropathie diabétique (E10-E14 avec le quatrième chiffre .6) » et M146 « Arthropathie neuropathique »
= codables, admis en DAS ; M1426 / M1427 / M1467 = absents. Paires dague / astérisque (`dagger_asterisk.csv` de
recode-icd) : E10.6† / E11.6† + M14.2* et + M14.6*, niveau `independent` — cohérent.

### 28.1 Yaml diabète : l'axe arthropathie ré-exprimé en codes du kit (§1 du brief)

- `referentiels/codes_diabete.yaml`, `axes_complications/autres_precisees/asterisques_obligatoires` : M1427 et M1426 →
  **M142** (UNE entrée, dédup ; `poids_suggere: dominant` conservé) ; M1467 → **M146**. Version du fichier portée à
  `2026-12-08` (en-tête et `meta.version`) ; un commentaire renvoie à la garde permanente. Fin de fichier : saut de ligne
  final ajouté (il manquait ; `readLines` avertissait).
- **Balayage du reste du yaml contre le kit réel** (81 codes distincts après correction, normalisés à la forme du kit) :
  77 admis en DAS ; **4 hors kit, tous des satellites de l'axe vasculaire périphérique : I70200, I70201, I70210, I70211**
  (absents du kit ; ancêtres codables I7020 et I7021). Signalés, NON corrigés → **Q113**. Aucun candidat DP de la section
  `evenements_aigus` n'est interdit en DP.
- **Garde permanente** (`tests/test_helpers.R`) : le vrai yaml, lu par le vrai lecteur (`lire_codes_diabete` de `utils.R`,
  seule définition évaluée), est validé code à code contre le **kit fixture « diabete »** — nouvelle variante de
  `generer_kit_fixture`, réduite à `CODES_DIABETE_KIT` (constante de `demo/generateur_donnees_fictives.R` : les 77 codes
  du yaml admis en DAS au kit 2025, tenue à la main, indépendante du yaml). Un code du yaml hors de cette liste fait rougir
  la suite ; les 4 satellites de Q113 sont des exceptions NOMMÉES dans le test (liste à vider quand Q113 sera tranchée :
  le test exige que l'ensemble des codes hors kit soit EXACTEMENT cette liste). → **Q117** sur la forme de la garde.
- **Test « l'axe arthropathie présent après filtre »** : après `filtrer_codes_diab_kit`, les candidats de la complication 6
  sont {M142, M146} ; chacun des 5 axes à astérisque garde au moins un candidat ; avec les anciens codes, zéro candidat (il
  avait disparu). De bout en bout : `filtrer_comp_diabete_kit` garde les lignes de complication 6 de `ref_comp_diabete`, et
  `get_codes_diabete_from_neo(…, comp_forcee = "6")` rend la paire E1160† + M142* / M146*.
- **Régénération des références imposée par le méta.** Les astérisques du yaml ne servent pas qu'au tirage : ils sont
  EXCLUS des références de DAS à l'extraction (`ref_das_aigu`, `ref_das_chronique` : un astérisque n'entre dans un scénario
  que par son axe, avec sa dague). Changer le yaml change donc ces références (M142 / M146 désormais exclus des DAS
  libres ; M1426 / M1427 / M1467 ne le sont plus — sans effet, le filtre du kit les retire). Rien ne l'imposait : nouvelle
  clé du magasin `10_references`, **`empreinte_codes_diabete`** (`empreinte_codes_diab` : sha256 tronqué des couples
  chemin / code de `codes_diab`, ordre indifférent ; `CLE_CODES_DIABETE` dans `CLES_MAGASINS$references`, posée par
  `config_magasins()`). Un yaml modifié — ou un magasin antérieur à la clé — met `10_references` en écart : les gardes
  s'arrêtent et renvoient à `FORCER_REFS <- TRUE` (`indications_ecart_refs` : indication propre au yaml, à côté de celle du
  kit). → **Q115** (lecture du brief, et conséquence sur la ré-adoption).

### 28.2 Adoption : repli des DAS hors kit dans le livrable (§2 du brief)

- `helpers.R`, section M7 : `ancetre_codable_kit(codes, ik)` — troncature successive (un caractère à la fois, jusqu'à la
  catégorie à 3 caractères) jusqu'à un code admis en DAS (`das_ok` de l'index : codable_mco et non interdit_das ; la relation
  `descendants_codables` de recode-icd lue du fils vers le père) ; jamais le code lui-même ; `NA` faute d'ancêtre.
  `replier_das_kit(x, ik)` — par ligne, dans l'ordre des tokens : ancêtre absent de la liste → code REMPLACÉ à sa place ;
  ancêtre déjà dans la liste (ou entré par un repli précédent de la même ligne) → DÉDUP ; aucun ancêtre → RETIRÉ, compté à
  part. Rend la liste repliée, la table `code → repli` (motif, n remplacés, n dédupliqués, n retirés) et les totaux.
  `recalculer_nb_das`, `lignes_repli_das`, `meta_repli_das`.
- `etape_adopter_campagne` : le repli est appliqué aux `diagnostic_associes` des DEUX branches, APRÈS le retrait des tokens
  « NA » ; `nb_das` recalculé sur la liste livrée. **`hash_das` INCHANGÉ** : calculé avant (par `preparer_longs_adoptes` /
  `preparer_courts_adoptes`), il porte sur les DAS tels que tirés — c'est la valeur du registre (doctrine du token « NA »
  étendue : « livrable au kit, hash au tiré »). `id_profil`, `id_scenario`, `variante`, colonne `graine`, registre :
  intouchés (le registre est écrit depuis les préparateurs, avant le repli).
- **Le DP n'est PAS substitué** (c'est un pivot : l'identité du profil). Les DP interdits du corpus adopté (C1 : 313 lignes
  I69x / T918) restent chiffrés en INFORMATIF ; leur sort est une décision aval.
- **Rapport d'adoption, section D** (réécrite) : table des replis par branche, `nb_das` recalculé, contrôles APRÈS repli,
  ligne « zéro DAS hors kit après repli : VERT » ; au total : « TOTAL anomalies (DAS hors kit après repli) = 0 » (nouveau,
  un vrai contrôle) et « doctrine kit — DP hors kit et tokens non-code (informatif, non compté) = n ».
- **Méta du livrable adopté** : `repli_das` (règle, table et comptes par branche, `nb_das_recalcule`) ; `doctrine_kit`
  porte `das_au_kit`, `das_hors_kit_apres_repli`, `dp_informatif` (la clé `informatif` disparaît : seul le DP l'est
  encore) ; notes `hash_das` et `note` mises à jour. Dictionnaire des colonnes (`colonnes`, `types`, `familles_colonnes`,
  `notes_familles`) : inchangé.

### 28.3 Écarts et effets de bord

- **Le test demandé « axe arthropathie présent dans `ref_comp_diabete` après filtre »** : `ref_comp_diabete` ne porte que
  le 4e caractère (la complication) ; l'astérisque de l'axe vit dans `codes_diab` (le yaml), filtré au chargement du
  contexte. C'est là que l'axe disparaissait. Le test couvre les deux (lignes de complication 6 de `ref_comp_diabete`
  conservées ET astérisque présent au tirage).
- **Tests et démo n'utilisent pas le vrai yaml** : leur `codes_diab` est un stub (`demo/mock_pratihque.R`), qui portait déjà
  M142. Aucun tirage de test ne change : **l'empreinte canonique de la branche longs (`a54029641743361a`) est inchangée
  par construction**, comme les valeurs figées des recettes `id_v1` / `id_courts_v1`.
- **Répartition M142 / M146** : le tirage de l'astérisque est UNIFORME sur les candidats de l'axe (`poids_suggere` est un
  placeholder du yaml, jamais lu par le code). Avec trois entrées, « arthropathie diabétique » pesait 2/3 et Charcot 1/3 ;
  avec deux, 1/2 – 1/2. → **Q118**.
- **`nb_das` recalculé sur TOUTES les lignes** du livrable adopté (définition unique : le nombre de DAS de la liste
  livrée), pas seulement sur les lignes repliées : une ligne dont seul le token « NA » avait été retiré (§27.6) voit donc
  aussi son `nb_das` corrigé. Le nombre de lignes modifiées est imprimé et consigné au méta.
- **Tokens non-code** : non touchés par le repli (ils relèvent du contrôle « tokens non-code », resté informatif). **Code
  codable mais interdit en DAS** : traité comme les autres (ancêtre admis en DAS, sinon retiré) ; sans cas au kit 2025, où
  `codable_mco = false ⇔ interdit_das = true` (§27.1).
- **Comptes en occurrences de LIGNES du livrable** (un scénario court historique à 2 tenues compte 2).
- **Clé `doctrine_kit$informatif` du méta d'adoption supprimée** (remplacée par `dp_informatif` + `das_au_kit`) : aucun
  lecteur dans le dépôt hors le test, mis à jour.
- **Magasin de références réorganisé (test de la chaîne)** : des références reprises de l'ancienne arborescence n'ont pas la
  clé `empreinte_codes_diabete` ; elles sont donc en écart dès la réorganisation (et non plus seulement à l'import du kit).
  C'est le comportement voulu pour un magasin antérieur ; l'assertion « après réorganisation … aucune garde en écart »
  devient « seule garde en écart : les références, sur cette clé », et le test qui déclarait les clés du kit au méta
  réorganisé y déclare aussi l'empreinte (ce que `FORCER_REFS` ferait).
- **Catalogue et partiels NON touchés** : voir **Q114** (les astérisques du yaml filtrent aussi les graines à
  l'extraction ; aucune clé ajoutée à ces magasins, aucun identifiant ne bouge).
- Documentation alignée au-delà de la VISITE_GUIDEE citée au brief : la description de l'adoption dans `RUN.md` (tableau
  des étapes, outils d'exception) et dans la prose et les commentaires du chunk `adoption` de `03_outils_maintenance.Rmd`
  (aucune ligne de code de notebook modifiée).

### 28.4 Documentation

`VISITE_GUIDEE.md` : § identifiants (`hash_das_de` : doctrine « livrable au kit, hash au tiré ») ; §5f (clé
`empreinte_codes_diabete`, garde du yaml, paragraphe « Le repli des DAS hors kit à l'adoption ») ; §5g (adoption : DAS
livrés au kit, contrôle DAS vert, DP informatif) ; chronologie (21). `RUN.md`, `03_outils_maintenance.Rmd` : cf. 28.3.

### 28.5 Tests

- `tests/test_helpers.R` (+9) : garde permanente du yaml ; axe arthropathie exprimé en codes du kit ; axe présent après
  filtre, de bout en bout ; `empreinte_codes_diab` et clé du magasin ; `ancetre_codable_kit` ; `replier_das_kit` (remplacé /
  dédup / retiré, table) ; zéro DAS hors kit après repli, idempotence, kit neutre ; « hash au tiré » et `nb_das` ; compte
  rendu (rapport, méta).
- `tests/test_chaines_sqlite.R` (+6, 3 modifiées — dont les deux de la réorganisation, cf. 28.3) : adoption `C0k` de corpus FABRIQUÉS (copies des sources de `C0r` portant
  M1427 à père codable, « M142 M1426 » père déjà présent, « M1426 M1427 », Z9999 sans ancêtre ; un scénario court de chaque
  genre) — DAS repliés ; table des replis au méta et au rapport (longs : 4 remplacés, 3 dédupliqués, 2 retirés sur 8
  lignes) ; `hash_das` inchangé bit à bit, identifiants et graines intouchés ; registre == recette pure sur les DAS tels que
  tirés ; zéro DAS hors kit (`controle_kit` sur le livrable, méta, rapport), DP non substitué, `nb_das` recalculé ;
  idempotence, et `C0r` (sans DAS hors kit) : table vide. Assertion « adoption réparée : contrôles du kit » adaptée à la
  section D réécrite et aux clés `dp_informatif` / `das_au_kit`.

### 28.6 Vérifications

Base verte avant (`cd81cad`, 2026-12-08) : helpers 404 / 401, SQLite 220 / 220.

| Passe | Résultat |
|---|---|
| `tests/test_helpers.R` avec / sans arrow | **413 / 410** (+9) |
| `tests/test_chaines_sqlite.R` avec / sans arrow | **226 / 226** (+6 ; empreinte longs C2 = `a54029641743361a` inchangée dans les deux modes ; empreintes catalogue / `id_profil` / tirable courts / identifiants courts == valeurs figées) |
| `demo/creer_base_demo.R` + `demo/lancer_demo.R` avec / sans arrow | verts : 278 longs, 1 833 courts (2 111 lignes), `TOTAL anomalies = 0` — inchangé |
| `01_preparation_donnees.Rmd` (`--raz`) puis `02_campagne.Rmd` en mode démo, avec / sans arrow | verts, de haut en bas (11 chunks / 1 sauté ; 14 / 1), `TOTAL anomalies = 0` |

Volumes de la démo inchangés (exclusions des références : I500, E6602, E1198 ; 284 profils exclus pour DP interdit, 88 pour
graine hors kit ; courts : 29). La démo n'adopte aucune campagne : le repli n'y est pas exercé (il l'est par la chaîne SQLite,
adoption `C0k`).

`tests/ancien_20260914/` : intact. Recettes `id_v1` / `id_courts_v1` et leurs valeurs de test : intactes. Base fictive et
variantes existantes du kit fixture (`reduit`, `neutre`, `collisions`) : non modifiées.

### 28.7 Questions (aucune action non autorisée)

- **Q113** — Quatre satellites de l'axe vasculaire périphérique du yaml sont absents du kit 2025 : **I70200, I70201,
  I70210, I70211** (ancêtres codables : I7020 « sans gangrène », I7021 « avec gangrène »). Ils ne fournissent aucun code
  aux scénarios, mais servent à deux endroits : ils sont exclus de `ref_das_aigu` à l'extraction, et leur présence dans un
  séjour force la complication « 7 » du diabète. Écrits sous une forme que le kit ne connaît pas, ils ne reconnaissent
  plus rien sur les données codées au kit courant. Repli vers I7020 / I7021 (deux entrées, comme pour M142), ou autre
  décision ? Non corrigé ; exceptions nommées dans la garde permanente.
- **Q114** — Les astérisques du yaml filtrent aussi les **graines** à l'extraction des partiels (`prep_scenarios2`,
  `etapes.R` : les DAS astérisques du diabète n'entrent pas dans une graine). Le yaml corrigé y changerait donc la liste
  (M142 / M146 exclus, M1426 / M1427 / M1467 ne le sont plus) — mais seulement si les partiels étaient ré-extraits. Je n'ai
  PAS ajouté l'empreinte du yaml aux clés des magasins `00_partiels` et `20_catalogue` : cela imposerait de régénérer le
  catalogue, donc de faire bouger des `id_profil`. Le catalogue en place reste construit sous l'ancienne liste (une graine
  peut y porter M142 en DAS libre ; une graine portant M1426 / M1427 / M1467 écarte déjà son profil à la sélection, Q98).
  Statu quo accepté, ou décision à prendre sur le catalogue ?
- **Q115** — « Régénération des refs imposée par le méta » : je l'ai lu comme « le méta doit l'imposer » et ajouté la clé
  `empreinte_codes_diabete` au magasin `10_references`. Conséquence sur le poste réel : le magasin est en écart dès ce
  commit ; il faut `FORCER_REFS <- TRUE` (extraction, base requise) AVANT toute étape qui garde les références — y compris
  la ré-adoption de C1, qui lit `ref_v_admin_longs` sous cette garde, bien que cette référence-là ne dépende pas du yaml.
  Est-ce bien la lecture voulue ? (Variante : ne pas poser de clé, le filtre des astérisques au chargement suffisant pour
  le tirage — mais M142 resterait tirable en DAS libre depuis `ref_das_chronique` jusqu'à la prochaine régénération.)
- **Q116** — Au chargement du contexte de tirage, `filtrer_codes_diab_kit` compare au kit les codes du yaml TELS
  QU'ÉCRITS : les 53 codes écrits avec un point (E78.0, E11.90… — socle, comorbidités, événements aigus, jamais des
  astérisques) sont donc tous annoncés « astérisque du diabète exclu (hors kit) ». Sans effet sur le tirage (seuls les
  chemins d'astérisques sont lus, et ils sont écrits sans point), mais le message est faux et bruyant : c'est dans ce bruit
  que la perte des trois M14 est passée inaperçue. Normaliser les codes (ou limiter le filtre et le message aux
  astérisques) ? Non modifié.
- **Q117** — Forme de la garde permanente : le vrai `codes.csv` n'est pas versionné (`.gitignore` : `*.csv`), la garde
  s'appuie donc sur `CODES_DIABETE_KIT`, liste tenue à la main dans le générateur (vérité du kit 2025, livraison
  `0715ee4`), à re-vérifier à chaque millésime. Acceptable, ou préférez-vous versionner un extrait du kit réel (les 37
  catégories du yaml : 477 lignes, données ATIH publiques) ?
- **Q118** — Répartition des astérisques de l'axe arthropathie : uniforme sur les candidats, donc 1/2 M142 – 1/2 M146
  depuis la fusion des deux entrées M142 (2/3 – 1/3 avant, si les codes avaient été au kit). Le `poids_suggere: dominant`
  est conservé au yaml mais n'est lu par aucun code. Laisser uniforme, ou faire lire les poids (chantier à part) ?
- **Q119** — Ré-adoption de C1 sur le poste réel : non faite ici (ni base ni corpus sur cette machine). Séquence :
  `FORCER_REFS` (Q115) puis chunk `adoption` de 03 sur les mêmes sources (réécriture idempotente, registre inchangé). Je
  propose le même régime que Q108 / Q110 : la table des replis du rapport réel (attendu : M1426 / M1427 → M142, M1467 →
  M146, 6 970 DAS ; tout autre code replié ou RETIRÉ faute d'ancêtre) est examinée ensemble avant de livrer. D'accord ?

---

## 29. Chantier « refonte de la construction mdp / diag2 — référentiel Z sans DR »

**Objet.** Remplacer la règle de construction de `mdp` / `diag2` (six copies : `utils.R` ×3, anciennes ; `etapes.R` ×3,
dans `prep_data`) par une règle pilotée par le référentiel `referentiels/z_sans_dr.csv` (doctrine des codes Z en DP, issue
de la revue qualité des CRH générés). Commit de base : `5035c67`. **État de cette section : chantier LIVRÉ en local** (non poussé) —
ouverture (29.1 à 29.6 : vérifications, mapping proposé AVANT implémentation, inventaire, briques pures, mesure), puis
complément au brief (29.7), arbitrages d'architecture du 2026-12-24 (29.8), branchement de bout en bout (29.9 à 29.11),
valeurs figées (29.12), écarts (29.13), coût de bascule (29.14), tests (29.15), vérifications (29.16), questions (29.17).

### 29.1 Ouverture : vérification des référentiels

| Fichier | Constat |
|---|---|
| `referentiels/z_sans_dr.csv` | présent ; **638 lignes** (+ en-tête) ; colonnes `code, libelle, verdict, justification` ; 0 code dupliqué, 0 verdict vide ; tous les codes au motif `Z..` (2 à 3 caractères : Z21, Z33 ; 496 à 4 ; 94 à 5 ; 46 à 6, dont 6 à extension « + ») ; **29 verdicts distincts** |
| `referentiels/symptomes_hors_r.csv` | présent ; 4 préfixes (M54, M255, M796, M791) ; colonnes `prefixe, libelle, justification` |
| `referentiels/z_sans_dr.md` | présent, relu : cohérent avec le brief (cinq actions, règle T7, Z admis en DR, R52.1x, « personne n'arbitre dans le code ») |

**Constat bloquant pour le versionnement** : `.gitignore` porte `*.csv` (l.16) — les deux CSV déposés étaient donc IGNORÉS
par git (seul `z_sans_dr.md` apparaissait non suivi). Un référentiel déclaré dans `config.R` doit être versionné (la CI
le lit). Exception ajoutée : `!referentiels/*.csv` → **Q137**.

Déclarés dans le bloc des chemins de `config.R` : `PATH_Z_SANS_DR`, `PATH_SYMPTOMES_HORS_R`. Version : cf. 29.5 et Q128.

### 29.2 ÉTAPE 1 — Proposition de mapping verdict → action (AVANT implémentation)

Actions machine : `DR_REQUIS`, `SANS_DR`, `REQUALIFIER`, `QUARANTAINE`, `A_ARBITRER` (traité comme `QUARANTAINE`).
Principe tenu dans le code (`MAPPING_VERDICTS_Z`, helpers) : **seuls les verdicts sans ambiguïté reçoivent leur action ;
tout verdict ambigu est `A_ARBITRER` tant que sa question n'est pas tranchée** (aucune interprétation silencieuse). La
colonne « proposition » ci-dessous est ce que je propose de retenir une fois la question levée.

| # | Verdict (texte du CSV, abrégé) | Codes | Action posée | Proposition / question |
|---|---|---|---|---|
| 1 | sans DR (Z autonome) | 458 | `SANS_DR` | — |
| 2 | DR requis | 59 | `DR_REQUIS` | — |
| 3 | quarantaine | 14 | `QUARANTAINE` | — |
| 4 | quarantaine — pas clair pour l'instant | 2 (Z298, Z299) | `QUARANTAINE` | — |
| 5 | à arbitrer (non tranché) | 2 (Z710, Z717) | `A_ARBITRER` | — |
| 6 | Z autonome admis (conseil génétique, couple sain) | 1 (Z315) | `SANS_DR` | — |
| 7 | catégorie suspicion non confirmée : jamais de DR ; maladie établie → requalifier | 16 (Z03x, Z04x) | `REQUALIFIER` | — (brief : Z03 / Z04) |
| 8 | requalifier si maladie établie ; Z autonome « suspicion infirmée » si symptôme | 3 (Z04800, Z04801, Z04880) | `REQUALIFIER` | — (Z04 : même règle) |
| 9 | requalifier : la maladie passe en DP, contexte « bilan préopératoire » dans le narratif | 1 (Z04802) | `REQUALIFIER` | — ; sans DR, la règle Z04 en fait un Z autonome « suspicion infirmée » : libellé impropre pour un bilan préopératoire → Q124 |
| 10 | requalifier (FFRSP) : pathologie O → DP + Z35 en DAS obligatoire ; terrain pur → Z autonome sans DR | 10 (Z35x) | `REQUALIFIER` | action claire (brief : Z35) ; MAIS le sort du « DR vide » diverge entre verdict et brief → **Q122** |
| 11 | DR requis (la maladie étudiée par le protocole) ; volontaire sain = enrichissement futur | 1 (Z006) | `DR_REQUIS` | — |
| 12 | DR obligatoire = la maladie qui motivait l'acte ; lignes sans maladie → écartées du tirage | 5 (Z53x) | `DR_REQUIS` | — |
| 13 | DR requis : cancer controlatéral actif, anomalie génétique, ou Z80.x en DR | 6 (Z40x) | `DR_REQUIS` | — (Z80 admis par la règle des doubles Z) |
| 14 | DR requis = l'infertilité (N97/N46) ; diag2 C1 → requalifier vers mdp | 8 (Z31x) | `DR_REQUIS` | — ; clause « N97/N46 » non contrôlée → Q124 |
| 15 | mdp en Z confirmé (règle T7) ; DR = maladie causale persistante ; guérie → Z autonome sans DR | 9 (Z43x) | `SANS_DR` | le comportement décrit (DR maladie → gardé ; DR vide → Z autonome) est exactement celui de `SANS_DR` |
| 16 | Z94 s'impose en DP (S2) ; Z autonome admis ; DR = maladie d'origine si elle persiste ; doubles Z (Z09.x / Z51.2 × Z94) → requalifier DP = Z94 | 16 (Z94x) | `SANS_DR` | idem ; la clause « doubles Z » concerne Z94 en DR → **Q125** |
| 17 | DR requis (extension doctrine famille Z45/Z46 — à confirmer) \| T7 : maladie causale guérie → Z autonome sans DR ; pose initiale → DP = la maladie (à instruire en P4) — et ses 7 variantes par code (Z450, Z453, Z4580, Z4584, Z4588, Z466, Z468) | 18 | **`A_ARBITRER`** | **Q120** : `DR_REQUIS` (un séjour sans DR est écarté) ou `SANS_DR` (sans DR = Z autonome, lecture T7 du `.md`) ? Les deux moitiés du verdict se contredisent sur le « DR vide » |
| 18 | règle T5 : lésion actuelle réparée → requalifier DP = la lésion ; vrai soin de contrôle → DP Z42 + DR | 6 (Z420, Z422-4, Z428-9) | **`A_ARBITRER`** | **Q121** : `REQUALIFIER` ou `DR_REQUIS` ? Le couple (DP, DR) seul ne dit pas lequel des deux cas on a |
| 19 | DR requis (T5) : Z85.3 si mastectomie pour tumeur, Z90.1 hors tumeur ; C50 actif → requalifier / filtrer | 1 (Z421) | `DR_REQUIS` | Z85.3 / Z90.1 admis par les doubles Z ; clause « C50 actif » non exprimable → Q124 |
| 20 | DR requis : maladie allergique chronique, ou Z88.x / Z91.0 en DR ; filtre amont des T78.x | 1 (Z516) | `DR_REQUIS` | clause « filtre des T78.x » non exprimable (T78 est une maladie valide au sens des définitions) → Q124 |
| 21 | mis de côté — statu quo, à investiguer au national (GHM / actes) | 1 (Z718) | **`A_ARBITRER`** | **Q123** : « statu quo » = l'ancienne règle, ou quarantaine ? |

Total : 638 codes — `SANS_DR` 484, `DR_REQUIS` 81, `REQUALIFIER` 30, `QUARANTAINE` 16, `A_ARBITRER` 27 (2 du CSV + 25
verdicts ambigus en attente : Q120, Q121, Q123).

### 29.3 Inventaire des consommateurs de `diag2` (ce que « diag2 nullable » touche)

Lecture du code, avant tout changement — 124 occurrences de `diag2` dans `helpers.R` / `etapes.R` / `tirage.R` / `config.R`.

| Consommateur | Usage de `diag2` | Effet d'un `diag2` vide |
|---|---|---|
| `prep_data` (SQL, 3 copies) | colonne construite | la règle doit vivre en SQL (dbplyr : Teradata réel, SQLite en test) : le référentiel doit être joint en base, ou la règle écrite en `case_when` traduisible |
| Identité : `PIVOTS_LONGS`, `PIVOTS_COURTS` (recettes `id_v1`, `id_courts_v1`) | `diag2` est un pivot ; `mdp` n'en est PAS un | la recette colle `""` pour NA : tous les Z autonomes d'une même strate deviennent UN profil, quel que soit le Z → **Q129** |
| Habillage : `COLS_ADMIN = mode_entree, mode_sortie, mdp` ; `ref_v_admin_*` par strate incluant `diag2` | **`mdp` est TIRÉ avec la tenue**, après le tirage des DAS | « les quotas par DP des Z autonomes portent sur le mdp » : le `mdp` n'existe pas encore à la sélection → **Q129** |
| Catalogue partitionné : `lettre = substr(diag2, 1, 1)`, `part_<L>.parquet`, sélection lettre par lettre | clé de partition | une part « NA » à créer et à lire partout |
| Sélection : quotas par `diag2` (`quota_dp`, `quota_dp_fixe` par lettre, plafonds DPEC), `dp_admis_kit(diag2)` | clé de quota ; contrôle du DP au kit | NA n'est pas « admis en DP » : le profil serait exclu comme DP interdit |
| Typologie DPEC / TPEC (`typologie_sejour`) | `dp <- diag2` dans les règles | règles sur le DP muettes pour un Z autonome |
| Références de DAS : `ref_das_aigu`, `ref_das_chronique` (strates par `diag2`), `filter(diag2 == diag)` au tirage | clé de strate | `NA == NA` vaut NA : aucune complétion trouvée ; en SQL une jointure sur NULL n'apparie rien |
| Conversion E669, `ref_substitution_imprecis` | portent sur `diag2` | sans objet si vide |
| Registre (`par_diag2`), livrable (`diag2`, `lettre`), rapports (`n_distinct(diag2)`, top par DP), `controle_kit` (DP) | colonnes et agrégats | « DP hors kit » compterait les vides |

### 29.4 Mesure demandée Q-b — `mdp` vides : hors de ce dépôt

**Résolue autrement (complément au brief, 2026-12-24).** Le livrable C1 certifié (8/12, patché) contient ZÉRO `mdp` vide,
mesuré le 24/12 sur les deux branches. Les 2 847 lignes observées viennent d'un fichier aval (pool GenProfile) ou antérieur
au re-habillage : **hors de ce dépôt, fichier d'origine à identifier côté aval.** Aucune investigation de l'habillage des
courts n'est menée ici. (Une première rédaction de cette sous-section avançait une hypothèse sur les courts historiques de
C1 ; elle est retirée : la mesure la contredit.)

### 29.5 Ce qui a été fait à l'ouverture (avant branchement — état historique, complété par 29.7 à 29.9)

- `.gitignore` : exception `!referentiels/*.csv` (Q137) ; les deux CSV et `z_sans_dr.md` entrent au dépôt.
- `config.R`, bloc des chemins : `PATH_Z_SANS_DR`, `PATH_SYMPTOMES_HORS_R`, `VERSION_Z_SANS_DR`, `VERSION_SYMPTOMES_HORS_R`
  (« 2026-12 », version déclarée — Q128). Rien n'est lu au chargement de la config.
- `helpers.R`, section N (pure, sans base) :
  - `lire_z_sans_dr`, `lire_symptomes_hors_r` : lecture validée (colonnes, codes Z uniques, verdict non vide ; arrêt explicite
    sinon), codes normalisés à la forme PMSI, colonne `action` dérivée par `MAPPING_VERDICTS_Z` (les 18 verdicts sans
    ambiguïté de 29.2, au texte exact) ; **tout verdict absent du mapping vaut `A_ARBITRER`** et est listé
    (`verdicts_non_mappes`) — y compris un verdict nouveau d'une future version du CSV ; `empreinte_doctrine` (empreinte de
    contenu, ordre indifférent).
  - `est_symptome`, `est_maladie_valide` : les DÉFINITIONS du brief (chapitre XVIII ou préfixe de `symptomes_hors_r.csv` ;
    exception R52.1x ; maladie valide = chapitres I à XIX hors symptômes).
  - **`construire_mdp_diag2(dp, dr, z_ref, prefixes_symptomes)`** : LA fonction unique de la règle (ÉTAPE 2 du brief), qui
    rend par séjour `mdp`, `diag2`, `requalif`, `das_obligatoire`, `cas` (conforme / z_autonome / requalifie / ecarte),
    `motif_ecart`, `action`, `dr_perdu` (mesure Q-a). Chaque ligne reçoit une décision, sinon arrêt.
  - `effectifs_regle_z` : effectifs par cas, écartés par motif et par code, compteur Q-a, pondération.
- Documentation : `referentiels/z_sans_dr.md` lié depuis la carte du dépôt de `VISITE_GUIDEE.md` et depuis la table du
  `README.md` (ligne `referentiels/`).
- Tests (`tests/test_helpers.R`, +12) : présence / forme / versionnement des référentiels et liens de doc ; mapping et ses
  effectifs ; lecture (erreurs, verdict inconnu, empreinte) ; définitions ; la règle, branche par branche (DP hors Z,
  `SANS_DR`, `DR_REQUIS`, `REQUALIFIER` dont Z35 et Z03 / Z04, quarantaine / à arbitrer / hors référentiel, doubles Z, DR hors
  champ, décision exhaustive sur la grille de tous les codes du référentiel × 10 formes de DR) ; effectifs.

**Écarts au brief à l'ouverture (levés depuis par les arbitrages : 29.8, 29.9).**
- **La règle n'est PAS branchée dans l'extraction** : les six copies de l'ancienne règle sont intactes, aucune colonne
  nouvelle ne circule, aucun sidecar ne trace encore la version. Motif : Q129 à Q133 (identité des profils, place de `mdp`).
  La fonction est écrite en R vectorisé ; son passage dans `prep_data` (SQL) se fera par jointure du référentiel en base ou
  par collecte, selon la réponse à Q131.
- Choix faits DANS la fonction là où le brief se tait ou se contredit, chacun porté en question et isolé dans le code :
  ordre des doubles Z (Q125), Z absent du référentiel (Q126), DR hors champ (Q127), Z35 sans DR (Q122, paramètre).
- Un séjour `SANS_DR` dont le DR est un symptôme est ÉCARTÉ (lecture littérale : « sinon appliquer la règle des doubles
  Z », qui écarte ce qui n'est pas un Z admis) — et non rendu Z autonome.

### 29.6 Mesure sur la base démo À L'OUVERTURE (avant les fixtures Z ; tableau courant : 29.11)

La règle appliquée aux tables `fixe` de la base démo (`demo/creer_base_demo.R`, 3 millésimes, 12 006 séjours), SANS
branchement — lecture seule, base générée hors dépôt :

| Branche | Séjours | Conformes | dont DP en Z | Z autonomes | Requalifiés | Écartés |
|---|---|---|---|---|---|---|
| longs (durée ≥ 3) | 7 211 | 7 211 | — | 0 | 0 | 0 |
| courts (durée 0–2) | 4 795 | 4 795 | — | 0 | 0 | 0 |
| **total** | **12 006** | **12 006** | 1 517 (Z511 + C189) | **0** | **0** | **0** |

Écartés par motif : aucun. Compteur Q-a (DP hors Z à DR rempli) : 0. `mdp` et `diag2` rendus par la nouvelle règle :
IDENTIQUES à l'ancienne sur les 12 006 séjours. **La base fictive n'exerce donc aucune des branches nouvelles** (son seul
DP en Z est Z511, toujours avec DR = C189) : le tableau demandé est vide de sens tant que Q132 n'est pas tranchée.

### 29.7 Complément au brief (2026-12-24) : listes en référentiel, consommateurs nommés, fixtures

- **Listes en référentiel, pas en dur.** Deux fichiers créés, sur le modèle de `symptomes_hors_r.csv` (colonnes `prefixe,
  libelle, justification`) : `referentiels/z_admis_en_dr.csv` (Z80, Z85, Z8670, Z88, Z901, Z910, Z94 — un préfixe vaut le
  code et ses subdivisions) et `referentiels/symptomes_maladie_valide.csv` (R521). Déclarés en config (`PATH_*`,
  `VERSION_*`, regroupés dans `CHEMINS_DOCTRINE_Z` / `VERSIONS_DOCTRINE_Z`), lus et validés par `lire_doctrine_z`, qui rend
  LE lot de doctrine (les quatre référentiels + leur trace : version déclarée et empreinte de contenu). `construire_mdp_diag2`
  ne reçoit plus que ce lot : plus aucune liste de codes dans le code. Restent en constantes nommées les CATÉGORIES que le
  brief cite lui-même dans l'énoncé de la règle (Z03 / Z04 « suspicion infirmée », Z35 « DAS obligatoire », Z08 / Z09 × Z94).
- **Q-b** : hors de ce dépôt (29.4), rien d'autre.
- **Consommateurs de `diag2` nullable** : traités un à un, 29.10.
- **Générateur fictif** : enrichi (29.11) — c'est la réponse à Q132.

### 29.8 Contexte de doctrine et arbitrages du 2026-12-24 (Q129, Q130, Q131 tranchées)

**Contexte (à garder en tête pour tout chantier ultérieur).** Sous l'ancienne règle, le code Z d'un séjour « Z sans DR »
était dans `diag2` : il faisait partie de l'IDENTITÉ du profil (pivot, recette `id_v1`). La nouvelle règle le déplace vers
`mdp`, qui est une colonne d'habillage : il sortait de l'identité **par accident**. Or ce Z est le SUJET du séjour (une
stomie à soigner n'est pas un bilan de greffe). **Principe général : l'identité suit le sujet clinique du document ;
l'habillage suit la tenue.** Les recettes `id_v1` et `id_courts_v1` restent INCHANGÉES (aucun impact rétroactif) : c'est la
sélection et l'empreinte anti-doublon qui rendent au Z son rôle discriminant.

**Q1 (Q129) — OPTION 2 ACTÉE : le `mdp` d'un Z autonome est tiré dès la sélection.**
- *Table de comptage dédiée* `ref_z_autonomes` : strate × code Z × effectif réel, fabriquée depuis `prep_data` (ce n'est
  pas un champ de `v_admin`). Référence à part entière du magasin `10_references` (`NOMS_REFS`, méta, garde de version,
  statut **interne**), seuillée comme les autres (`n > SEUIL_PIVOT` → Q138). Longs : `AN_REF`, `DUREE_LONGS`, strate
  `mode_hospit × sexe × age × cage × racine × ghm2` ; courts : `ANS_COURTS`, `DUREE_COURTS`, strate
  `mode_hospit × sexe × cage × ghm2 × duree` — les périmètres des photographies admin.
- *À la sélection* (`poser_z_autonomes`) : chaque profil sans `diag2` est éclaté en UNE ligne par code Z de sa strate,
  son poids réparti au prorata des effectifs réels ; la ligne porte `mdp_pose` (le Z) et `dp_quota` (le Z ; `diag2` pour
  les autres profils). Les quotas « par DP » de `quota_dp_fixe` portent sur `dp_quota` : **chaque code Z est un DP à part
  entière**. `diag2` reste vide. Un Z non admis au kit (`ref_codes_kit` : codable et non interdit en DP) n'est jamais posé ;
  un profil dont la strate ne connaît aucun Z n'est pas sélectionnable (compté, imprimé). Courts : même pose, AVANT la
  répartition du budget au poids.
- *À l'habillage* (`habiller_admin`) : les tenues candidates sont filtrées sur le `mdp` déjà posé (clé interne à tous les
  niveaux de repli) ; une tenue d'un autre Z n'est jamais tirée ; un scénario sans `diag2` et sans `mdp` posé arrête
  l'étape.
- *Empreinte anti-doublon* : pour un Z autonome, `hash_das` = hash(« `mdp:<Z>|` » + DAS triés) ; inchangé pour tout autre
  scénario. Les lignes d'un même `id_profil` (même profil, Z différents) reçoivent des plages de variantes disjointes
  (`decaler_variantes_partagees`) : `id_scenario = id_profil-variante` reste unique.
- Le `mdp` en code se valide contre le kit au contrôle du livrable (`mdp_hors_kit`, compté au TOTAL anomalies).

**Q2 (Q130) — OPTION 1 ACTÉE : tenue d'habillage.** `requalif` et `das_obligatoire` sont photographiés dans
`ref_v_admin_*` et tirés AVEC la tenue, au poids réel (comme `mdp`). Le code de `das_obligatoire` (Z35.x) est ajouté aux
DAS à l'habillage s'il n'y est pas ; `nb_das` est recalculé ; **`hash_das` reste celui du tirage** (« livrable au kit, hash
au tiré », §28). Contrôle du livrable : tout `das_obligatoire` figure dans `diagnostic_associes` (ligne au rapport §5c,
compté au TOTAL anomalies). Dictionnaire des colonnes : `requalif` en famille **traçabilité** (→ Q141), note au méta
« JAMAIS dans un prompt de génération » ; `das_obligatoire` avec l'habillage, documenté comme mécanique générique (méta du
livrable : `notes_colonnes`).

**Q3 (Q131) — OPTION 1 ACTÉE : à l'extraction.** `prep_data` ne transmet que les séjours gardés. Les écartés sont comptés
au méta d'extraction par MOTIF × CODE DP avec effectifs, motifs puis codes triés par volume décroissant (liste de travail
du médecin DIM) : `00_partiels/_meta.yaml`, champ `regle_z` par année ; repris au méta des références. Méta interne : pas
de seuil ; **si ce tableau sort un jour de la plateforme, les effectifs < 11 sont à masquer** (note écrite au méta,
`note_diffusion`, et à `RUN.md`). « Recyclable » = ré-extractible sous une version suivante du CSV. Aucune règle
d'arbitrage en dur.

### 29.9 Le branchement : ce qui change

**Extraction (`etapes.R`).**
- Les trois copies de l'ancienne règle sont retirées de `prep_data`. En fin de chaîne : `appliquer_regle_z(an)` — les
  couples (DP, DR) DISTINCTS et leurs effectifs sont collectés (agrégat, aucune donnée au grain séjour), LA fonction pure
  (`construire_mdp_diag2`, via `decisions_regle_z`) décide pour chaque couple, la table de décision des seuls DP en Z est
  déposée en table temporaire (`regle_z_tmp`) et jointe en base sur (dp, DR — chaîne vide si absent) ; les séjours écartés
  sont filtrés. Pour un DP hors Z la règle est l'identité, posée par l'absence d'appariement — et VÉRIFIÉE couple par
  couple (arrêt sinon : la table et la fonction ne peuvent pas diverger). `prep_data` porte deux colonnes de plus
  (`requalif`, `das_obligatoire`). Deux tables temporaires par appel (`prep_brut_tmp`, `regle_z_tmp`).
- Trace : effectifs de la règle par année au méta des partiels et des références ; signature de la doctrine (version
  déclarée + empreinte de chaque CSV) = clé `doctrine_z` des QUATRE magasins (`CLES_MAGASINS`) : un CSV modifié, ou une
  version incrémentée, met les magasins en écart (régénération, 29.14). Tracée aussi au méta du livrable (`contrat_diag2`).
- `utils.R` (ancien `prep_data` d'héritage, masqué par celui d'`etapes.R`, jamais exécuté ni testé) : mêmes trois copies
  retirées, même appel — pour qu'il ne reste AUCUNE copie de l'ancienne règle dans le code vivant (→ Q146).
- Références : `fabrique_z_autonomes` (+ `FABRIQUES_REFS`, `NOMS_REFS`, `REFS_COURTS`) ; photographies `ref_v_admin_*` : +
  `requalif`, `das_obligatoire`.

**Sélection, tirage, habillage.** Voir 29.8 (Q1, Q2). En modes historiques (`quota_dp`, `catalogue_complet`) le Z n'est
pas posé à la sélection : les profils sans diag2 forment UN groupe « sans DP », et un Z est tiré par scénario au poids de
`ref_z_autonomes` juste avant l'habillage (`tirer_z_autonomes`) → Q139.

**Registre.** `registre_depuis_chunks` / `registre_depuis_courts` inscrivent le `hash_das` PORTÉ par le scénario (celui
du tirage) ; ils ne le recalculent plus sur les DAS du livrable que pour un corpus qui n'en porte pas (rétro-inscription),
et alors étendu au Z pour un scénario sans diag2 (`hash_das_tire`). Sans cela le registre recevait un hash sans le Z (deux
Z, mêmes DAS : doublon) ou avec le Z35 ajouté. Défaut trouvé par la suite de bout en bout, corrigé dans ce chantier.

**Catalogue.** Les profils sans diag2 vont dans une part dédiée, `part_0.parquet` (`LETTRE_SANS_DIAG <- "0"`,
`lettre_de(NA)`), reconnue par la réorganisation. Toutes les comparaisons de codes passent par `meme_code` (deux vides
sont égaux, un vide n'égale aucun code — jamais de NA dans un filtre).

**Livrable.** `diag2` NULLABLE (méta : `contrat_diag2`, note de la famille diagnostics) ; deux colonnes de plus dans les
deux branches (`requalif`, `das_obligatoire` ; branche longs : 36 → 38 colonnes) ; contrôles kit étendus (`mdp_hors_kit`,
`das_obligatoire manquants`, « DP vides (Z autonomes) » en information).

### 29.10 Les consommateurs de `diag2` nullable, un à un (complément, point 3)

| Consommateur | Traitement |
|---|---|
| `id_v1`, `id_courts_v1` | INCHANGÉES (elles normalisaient déjà NA → `""`) ; valeurs de test en dur intactes. Un profil sans diag2 par strate ; le Z le distingue à la sélection et dans `hash_das` (Q1) |
| `ref_v_admin_*` | dérivent de `prep_data` : même règle par construction ; test dédié (tenues photographiées = tenues de `prep_data` dans la strate des fixtures, aucune tenue de séjour écarté) |
| Typologie DPEC / TPEC | NA-sûre : un Z autonome n'a pas de DP, les règles sur le DP ne s'appliquent pas, il reçoit la classe par défaut de son GHM (→ Q145) |
| `ref_substitution_imprecis` | porte sur les DAS (catégorie, cage, sexe) : un DP vide n'y entre pas ; rien à sauter |
| Références de DAS (`ref_das_aigu`, `ref_das_chronique`) | la strate « diag2 vide » existe comme une autre (agrégation en base : NULL forme un groupe) ; au tirage, filtre par `meme_code` |
| Kit | DP vide : rien à valider (`dp_admis_kit(NA)` vrai, `motif_dp_kit(NA)` vide), compté en information ; le `mdp` en code se valide contre `ref_codes_kit` (→ Q147) |
| Catalogue partitionné, sélection par lettre | part « 0 » |
| Registre, rapports | agrégats par DP : le groupe « sans DP » apparaît comme tel |
| Méta du livrable | `contrat_diag2` (nullable, note, signature de la doctrine) + note de famille |

### 29.11 Base fictive : `FIXTURES_Z`, et le tableau des effectifs de la démo

`demo/generateur_donnees_fictives.R` : bloc `FIXTURES_Z`, un cas par branche de la règle, dans une strate propre (GHM
`23M201`, femme, 45 ans, dernier millésime), DAS fixes (E785, J449, N189, F172). Cas gardés : 8 séjours chacun (4 longs,
4 courts) ; cas écartés : 2 séjours ; mesure Q-a : 1 séjour. L'état du générateur aléatoire est sauvegardé puis restauré
autour du bloc : **toutes les tables hors fixtures sont identiques à celles d'avant le chantier** (vérifié table par table,
et rejoué dans la suite par le bras témoin, 29.12). Kit fixture : + les codes des fixtures.

Tableau des effectifs de la démo (millésime 2026 ; 2017 et 2020 : tous conformes), relevé au méta d'extraction :

| Branche de la règle | Fixture | Résultat | Séjours 2026 |
|---|---|---|---|
| DP hors Z | (séjours aléatoires) | conforme : `mdp` = DP, `diag2` = le DP | 2 848 |
| — dont DP hors Z à DR rempli (mesure Q-a) | J449 + I10 | conforme, DR non repris (compté) | 1 |
| `DR_REQUIS`, DR maladie | Z511 + C189 (séjours aléatoires) | conforme : `mdp` = Z511, `diag2` = C189 | 431 |
| `SANS_DR`, DR maladie | Z940 + N185 | conforme : `mdp` = Z940, `diag2` = N185 | 8 |
| Double Z, DR dans la liste des Z admis | Z421 + Z853 | conforme : `mdp` = Z421, `diag2` = Z853 | 8 |
| `SANS_DR`, DR vide | Z431 | Z autonome : `mdp` = Z431, `diag2` vide | 8 |
| `REQUALIFIER` Z03 / Z04, DR vide | Z038 | Z autonome « suspicion infirmée » | 8 |
| `REQUALIFIER`, DR maladie | Z038 + K359 | requalifié : `diag2` = K359, `requalif` = Z038 | 8 |
| `REQUALIFIER` Z35, DR maladie | Z350 + O244 | requalifié + `das_obligatoire` = Z350 | 8 |
| Double Z, Z08 / Z09 × Z94 (S2) | Z090 + Z940 | requalifié : `mdp` = Z940, `diag2` vide, `requalif` = Z090 | 8 |
| Écarté — DR requis absent | Z511 | écarté | 2 |
| Écarté — DR symptôme | Z511 + R53 | écarté | 2 |
| Écarté — requalification sans maladie en DR | Z350 | écarté | 2 |
| Écarté — double Z non admis | Z511 + Z512 | écarté | 2 |
| Écarté — quarantaine | Z712 | écarté | 2 |
| Écarté — à arbitrer (verdict non tranché ou non mappé) | Z450 + I495 | écarté | 2 |
| Écarté — DP en Z absent du référentiel | Z370 | écarté | 2 |
| Écarté — DR hors champ | Z511 + W19 | écarté | 2 |
| **Total extrait 2026** | | 3 295 conformes (dont 447 à DP en Z), 16 Z autonomes, 24 requalifiés, 16 écartés | **3 351** |

Toutes les lignes sont > 0. 2017 : 3 248 séjours, 2020 : 3 290, tous conformes (DP en Z : 405 et 396). La ligne « Z511 +
C189 » est obtenue par différence (447 − 8 − 8). Campagne de démonstration : 2 102 scénarios (255 longs, 1 847 courts),
160 profils, `TOTAL anomalies = 0` ; le profil sans diag2 y est posé sous trois codes Z (Z038, Z431, Z940), chacun un groupe
de quota. Avant le chantier : 278 longs, 1 833 courts — l'écart vient des groupes de quota en plus (moins de variantes par
DP à budget constant) et des pivots courts des fixtures.

### 29.12 Valeurs figées de la suite : justification AVANT toute nouvelle valeur (procédure CLAUDE.md §3)

Rédigé AVANT d'avoir lu la moindre nouvelle valeur d'empreinte (la passe qui la calcule tournait encore).

**Ce qui peut légitimement changer, et pourquoi.** Le chantier touche la base fictive (16 cas `FIXTURES_Z`, 73 séjours, tous
dans une strate qui leur est propre : GHM `23M201`, femme, 45 ans, dernier millésime) et le schéma du livrable (deux
colonnes). Trois mécanismes, et trois seulement, peuvent faire bouger une valeur figée :

1. **des profils en plus** : les fixtures gardées créent 5 profils longs (diag2 K359, N185, O244, Z853, et le profil sans
   diag2) et 5 pivots courts. En campagne, chaque DP nouveau — et chaque code Z posé — est un groupe de quota de plus : la
   sélection compte des lignes en plus, le découpage en chunks se décale, donc le tirage des DAS de TOUS les profils change
   (les graines de tirage dépendent du rang du chunk) ;
2. **deux colonnes en plus** dans les deux branches du livrable (`requalif`, `das_obligatoire`) : toute empreinte de
   contenu qui inclut les noms de colonnes change, même à lignes identiques ;
3. **un DAS en plus** sur les scénarios habillés par une tenue requalifiée Z35 (`diagnostic_associes`, `nb_das`).

**Ce qui NE doit PAS changer.** Les recettes `id_v1` et `id_courts_v1` (aucune ligne de leur code n'est touchée ; leurs
valeurs de test en dur sont intactes) ; les identifiants, les pivots, les graines et les poids de tout profil hors de la
strate des fixtures ; la doctrine de tirage.

**Preuves posées dans la suite, sans recopier aucune valeur.**

- *Catalogue, `id_profil`, tirable courts, identifiants courts* : les quatre empreintes figées avant le chantier doctrine
  kit (`a396c5fb7de23ada`, `18d3332291bb9cac`, `51e8e8ba359cd8e0`, `18386489d3546c0a`) sont **conservées telles quelles** et
  affirmées sur le catalogue et le tirable HORS de la strate des fixtures (1 047 profils, 165 pivots, 17 graines vides) ; la
  suite affirme en plus que les fixtures n'ajoutent que 5 profils et 5 pivots, aux identifiants distincts.
- *Identité avec les anciens scripts* (`tests/ancien_20260914/`, INTACT — ils portent l'ancienne règle en ligne) : rejouée
  sur un **bras témoin**, copie de la base privée des seuls séjours `FIXTURES_Z` (= la base d'avant le chantier, table pour
  table). Ancien et nouveau flux y sont identiques bit à bit (catalogue, références, tirable, sélection, chunks, scénarios
  longs) : là où la règle ne mord pas, rien ne bouge. Et la suite affirme que, hors de la strate des fixtures, le catalogue
  et le tirable de la base complète sont exactement ceux du témoin.
- *Comptes figés* : volume de la session « diagnostic » 120 → 130 (8 DP × quota 15 → 13 DP × quota 10 : les 4 DP des fixtures
  et le groupe sans diag2) — valeur DÉDUITE de la règle des quotas, pas constatée ; le bras témoin garde 120.

**Empreinte canonique de la branche longs (C2, `a54029641743361a`, 54 lignes × 36 colonnes).** Elle DOIT changer : la
campagne C2 de la fixture reçoit les mécanismes 1 et 2 (colonnes : 36 → 38 ; quotas : des groupes en plus en population
adulte). Elle ne peut pas être affirmée « hors fixtures » comme le catalogue, parce que le tirage dépend du rang des chunks.
**Preuve que rien d'autre ne la fait changer** : la suite complète est rejouée une fois, hors dépôt, sur la base du bras
témoin ; l'empreinte de la branche longs de C2, privée des deux colonnes nouvelles, doit y valoir exactement
`a54029641743361a`. Résultat de cette contre-épreuve et nouvelle valeur proposée : 29.16 — la nouvelle valeur n'entre dans
la suite qu'après cette contre-épreuve, et reste soumise à décision explicite (**Q144**).

### 29.13 Écarts (au brief, aux scripts d'origine, aux comportements antérieurs)

**Au brief et à ses compléments.**
- Les verdicts ambigus du CSV restent `A_ARBITRER` (écartés, comptés) tant que Q120, Q121 et Q123 ne sont pas tranchées :
  25 codes. Les clauses propres à un code (Q124) sont ignorées. Choix isolés dans la fonction et portés en question :
  ordre des doubles Z (Q125), Z absent du référentiel (Q126), DR hors champ (Q127), Z35 sans DR écarté (Q122).
- Un séjour `SANS_DR` dont le DR est un symptôme est ÉCARTÉ (lecture littérale du brief), non rendu Z autonome.
- Modes historiques de sélection : pas de quota par code Z (Q139).
- `requalif` est rangée en famille « traçabilité » (l'arbitrage dit « traçabilité / audit » : Q141).
- Un DAS obligatoire est ajouté sans consulter le kit ; s'il était hors kit, le contrôle du livrable le compterait en
  anomalie (Q142). Les longs RE-HABILLÉS à l'adoption d'un corpus historique portent les deux colonnes mais ne reçoivent
  pas le DAS obligatoire (on ne touche pas aux DAS d'un corpus adopté) : contrôle informatif à l'adoption (Q143).

**Aux scripts d'origine (règle d'or, `VISITE_GUIDEE.md` §7).** C'est L'ÉCART du chantier, nommé et tracé : la construction
de `mdp` / `diag2` de `prep_data` ne copie plus les scripts v7 — trois `case_when` remplacés par une jointure sur une
table de décision calculée par une fonction pure ; un filtre des séjours écartés ; deux colonnes. Tout le reste de la
chaîne `prep_data` est inchangé (le filtre des GHM 90 est remonté avant la règle, sans effet sur le résultat). Sur une base
sans cas nouveau, ancien et nouveau flux sont identiques bit à bit (bras témoin).

**Aux comportements antérieurs.**
- `diag2` peut être vide dans le livrable, le catalogue, les références de DAS, le tirable courts, le registre.
- Un DP en Z sans DR n'est plus `diag2` : il est `mdp` (SANS_DR, Z03 / Z04) ou le séjour est écarté.
- Les profils dont `diag2` était un Z disparaissent ; les requalifiés rejoignent le profil de leur maladie.
- Le registre inscrit le hash porté par le scénario (voir 29.9).
- Typologie : les deux règles de séances qui lisent le DP dans `diag2` (`Z04801` → « Séance polysomno », `Z511` adulte →
  « Séance chimiothérapie simple adulte ») ne peuvent plus s'appliquer — sous l'ancienne règle elles ne valaient que pour
  un Z SANS DR, qui était alors dans `diag2` ; il est désormais dans `mdp` (Z04801) ou écarté (Z511). Ces séjours tombent
  en « Séances simples ». **Effet de bord possible sur les plafonds de classe du poste réel → Q145.**
- Deux tables temporaires de plus par appel de `prep_data`.
- Session « diagnostic » de la suite : 13 DP à quota 10 (130) au lieu de 8 à quota 15 (120).

### 29.14 Coût de bascule (écrit aussi à `RUN.md`, « Règles de cache »)

À payer une fois, à la première session sur le poste réel après ce chantier — puis à chaque nouvelle version d'un des
quatre CSV de doctrine :

1. Les quatre magasins partagés sont REFUSÉS par leur garde (clé `doctrine_z` absente de leur méta) : il faut
   `FORCER_PARTIELS` (ré-extraction de tous les partiels : l'étape la plus longue), `FORCER_REFS` (toutes les références
   fabriquées, dont `ref_z_autonomes` et les photographies admin à deux colonnes de plus), `FORCER_CATALOGUE` puis
   `etape_repartitionner_catalogue()` (une part de plus, `part_0.parquet`), `FORCER_COURTS`. `ref_codes_kit` (importée)
   n'est pas touchée.
2. Les campagnes livrées (C1) et le registre ne sont pas modifiés. Les profils dont `diag2` était un Z (41 719 lignes en
   C1, mesure du brief) n'existent plus au catalogue : leurs `id_profil` restent au registre sans descendance, et les
   campagnes suivantes voient ces séjours comme des profils NEUFS (sans diag2 pour un Z autonome, sous leur maladie pour
   un requalifié) — pas de recyclage, pas de hash exclu hérité pour eux. Les recettes ne changent pas.
3. Les volumes par DP changent : chaque code Z autonome devient un groupe de quota ; les séjours écartés sortent.
4. Aval : `diag2` nullable (`contrat_diag2` au méta du livrable) ; deux colonnes de plus ; `requalif` ne doit entrer dans
   aucun prompt.
5. Dossier antérieur passé par `etape_reorganiser` : ses magasins sont en écart sur `doctrine_z` et `ref_z_autonomes`
   manque — même régénération (exercé par la suite).

### 29.15 Tests

`tests/test_helpers.R` (+22 depuis `5035c67`) : référentiels (présence, forme, versionnement, liens de doc), mapping,
lecture et empreinte, définitions, la règle branche par branche, listes en référentiel ; puis les tests demandés par
l'arbitrage — **Q3** : table de décision, comptes exacts par motif × code triés par volume ; **Q1** : deux séjours de la
même strate à Z différents → deux lignes, deux groupes de quota (quota par code Z exercé sur
`selection_quota_dp_fixe_lettre`), deux empreintes (valeurs figées calculées à part, hors R : `sha256` de la clé) ; Z non
codable jamais posé ; tenue incompatible jamais tirée (30 graines, poids 1 contre 1 000) ; **Q2** : Z35 ajouté, `nb_das`
incrémenté, hash inchangé (valeur figée) ; part de requalifiés de la fixture retrouvée sous graine (25 % ± 3 points sur
4 000) ; contrôle du livrable ; dictionnaire des colonnes.

`tests/test_chaines_sqlite.R` : règle dans `prep_data` (séjours aléatoires, fixtures gardées, aucun écarté transmis, comptes
exacts au méta par motif × code) ; **bras témoin** (base sans fixtures Z : identité bit à bit avec les anciens scripts,
graines vides tirées, catalogue hors strate identique) ; C1 de bout en bout (test dédié `v_admin` ; Q1 : référence,
groupes de quota par Z, hash étendu, tenue du Z posé ; Q2 : Z350 au livrable, hash du tirage, contrôle au rapport, notes au
méta) ; **coût de bascule** (dossier antérieur réorganisé : quatre gardes en écart, `ref_z_autonomes` absente) ; assertions
adaptées, chacune commentée sur place : colonnes des photographies, statuts des références (8 internes), tables
temporaires, part « 0 » du catalogue, plages de variantes d'un `id_profil` partagé, budget de la session diagnostic,
précondition « graine vide » (déplacée au bras témoin), garde des empreintes (hors strate des fixtures, valeurs
inchangées), empreinte canonique (29.12).

`tests/ancien_20260914/` : INTACT. Recettes `id_v1` / `id_courts_v1` et leurs valeurs de test en dur : INTACTES.

### 29.16 Vérifications

Base verte établie sur `5035c67` avant tout changement : helpers 413 (avec arrow) / 410 (sans) ; SQLite 226 / 226.

Passes finales, sur copie figée du dépôt (2026-12-24) :

| Passe | Sans arrow | Avec arrow |
|---|---|---|
| `tests/test_helpers.R` | 432 assertions vertes | 435 assertions vertes |
| `tests/test_chaines_sqlite.R` | 234 assertions vertes | 234 assertions vertes |
| Démo (`creer_base_demo.R`, `lancer_demo.R`) | verte — 2 102 scénarios (255 longs, 1 847 courts), `TOTAL anomalies = 0` | idem |
| Notebooks `01` (`--raz`) et `02` en mode démo | verts, `TOTAL anomalies = 0` | idem |

Effectifs de la règle à l'extraction de la démo : tableau 29.11 (identiques dans les deux modes).

**Contre-épreuve de l'empreinte canonique (29.12), hors dépôt.** La suite SQLite entière rejouée sur la base privée des
séjours `FIXTURES_Z` (455 lignes retirées des tables à `ident`) : branche longs de C2 = 54 lignes, 38 colonnes, `requalif` et
`das_obligatoire` entièrement vides ; son empreinte, privée de ces deux colonnes, vaut **`a54029641743361a`** — l'ancienne
valeur, exactement. Sur la base complète : 39 lignes × 38 colonnes (population adulte : 7 groupes de quota en plus — 4 DP et
3 codes Z —, donc moins de variantes par DP à `NB_CRH_CIBLE` constant et moins de scénarios nouveaux gardés sous registre ;
aucun scénario des fixtures en C2 — constat ; cause probable, non instruite : leurs jeux de DAS, tirés de quatre codes, sont déjà au registre depuis C1), empreinte **`52ba5b921d0d9c90`**, identique avec
et sans arrow. C'est la valeur proposée (Q144).

### 29.17 Questions (aucune action non autorisée)

**Closes par les arbitrages du 2026-12-24 et le complément.** Q129 (→ Q1, option 2), Q130 (→ Q2, option 1), Q131 (→ Q3,
option 1), Q132 (générateur enrichi : complément, point 4), Q133 (coût de bascule : 29.14), Q135 (compteur Q-a posé au
méta d'extraction), Q136 (Q-b : hors de ce dépôt).

**Toujours ouvertes (mapping, version) — texte inchangé ci-dessous.** Q120, Q121, Q122, Q123, Q124, Q125, Q126, Q127,
Q128, Q134, Q137.

- **Q120** — Famille des dispositifs Z45 / Z46 (18 codes, verdict « DR requis … | T7 : maladie causale guérie → Z autonome
  sans DR ») : un séjour SANS DR est-il écarté (`DR_REQUIS`) ou devient-il un Z autonome (`SANS_DR`, lecture T7 du `.md`) ?
  En attendant : `A_ARBITRER` (écartés, comptés, recyclables).
- **Q121** — Z42 hors Z421 (6 codes, « règle T5 : lésion actuelle réparée → requalifier ; vrai soin de contrôle → DP Z42 +
  DR ») : `REQUALIFIER` (la maladie prend le DP) ou `DR_REQUIS` (le Z42 reste le `mdp`) ? Le couple (DP, DR) ne distingue
  pas les deux cas. En attendant : `A_ARBITRER`.
- **Q122** — Z35 avec DR vide ou symptôme : le verdict dit « terrain pur → Z autonome sans DR », le brief dit « pour les
  autres [que Z03 / Z04] : écarté et compté ». Lequel prime ? La fonction suit le BRIEF (écarté) ; c'est un paramètre.
- **Q123** — Z718 « mis de côté — statu quo » : quarantaine, ou maintien de l'ancienne règle pour ce code ? En attendant :
  `A_ARBITRER`.
- **Q124** — Clauses propres à un code, non exprimables par les cinq actions : Z421 « C50 actif → requalifier / filtrer » ;
  Z516 « filtre amont des T78.x » ; Z450 « T82.1 → requalifier DP = T82.1 » ; Z31x « DR = l'infertilité (N97 / N46) » ;
  Z04802 « bilan préopératoire ». Elles sont IGNORÉES par la règle (aucune règle par code en dur) : acceptable, ou
  faut-il une colonne supplémentaire au CSV (ex. DR interdits / DR attendus) ?
- **Q125** — Doubles Z. (a) Ordre : Z94.* figure dans la liste des Z admis en DR, que le brief teste AVANT le cas « DP en
  Z08 / Z09 et DR en Z94 → requalifier » — pris à la lettre, ce second cas ne se produit jamais. La fonction teste le cas
  SPÉCIFIQUE d'abord (Z08 / Z09 × Z94 → requalifié, `mdp` = le Z94). Confirmez-vous ? (b) Le verdict des Z94 cite aussi
  « Z51.2 × Z94 → requalifier » ; le brief ne retient que Z08 / Z09 : Z512 × Z94 est donc GARDÉ (`mdp` = Z512, `diag2` =
  Z94). Voulu ?
- **Q126** — (a) DP en Z ABSENT du référentiel (ex. un Z37, ou une extension non listée) : la fonction le traite comme
  `A_ARBITRER`, motif « hors référentiel ». D'accord ? (b) Appariement : code exact. Faut-il se replier sur le préfixe le
  plus long (un Z5101 à extension non listée héritant de Z5101) ?
- **Q127** — DR ni maladie valide, ni symptôme, ni Z : chapitres XX (V–Y) et XXII (U), ou code mal formé. Le brief ne le
  couvre pas ; la fonction écarte et compte (motif « DR hors champ »). D'accord ?
- **Q128** — Le CSV ne porte pas de champ de version (le YAML de la typologie en porte un). Je propose : une version
  DÉCLARÉE dans `config.R` (`VERSION_Z_SANS_DR`, à incrémenter par le DIM) ET une empreinte du contenu, les deux tracées
  aux sidecars — l'empreinte attrape un CSV remplacé sans que la version ait été incrémentée. Posé ainsi dans la brique de
  lecture ; le traçage aux sidecars est fait (29.9 : clé `doctrine_z` des quatre magasins, méta du livrable).
- **Q134** — Constat de lecture du code (sans rapport avec Q-b) : au dernier niveau de repli de l'habillage des longs
  (`mode_hospit × cage × racine`, sans `diag2`), la tenue — donc le `mdp` — vient d'un séjour d'un AUTRE `diag2` : un `mdp`
  en Z peut habiller un profil dont la maladie n'a rien à voir. Faut-il le mesurer sur le poste (part des lignes à
  `repli_admin = 2` dont le `mdp` est un Z) et le traiter ? Aucune action.
- **Q137** — Exception `!referentiels/*.csv` ajoutée au `.gitignore` pour que les deux référentiels soient versionnés
  (ils étaient ignorés par `*.csv`). D'accord ?

**Nouvelles.**

- **Q138** — Seuil de `ref_z_autonomes` : « seuillée comme les autres » est rendu par `n > SEUIL_PIVOT` (le seuil des
  pivots, puisque la table décide de ce qui est sélectionnable). Est-ce le bon seuil ? Conséquence : un Z autonome trop
  rare dans sa strate n'est jamais posé, et un profil dont AUCUN Z ne passe le seuil n'est pas sélectionnable (compté).
- **Q139** — Modes historiques de sélection (`quota_dp`, `catalogue_complet`) : les profils sans diag2 y forment un seul
  groupe « sans DP » et le Z est tiré au poids juste avant l'habillage (pas de quota par Z). Suffisant pour ces modes
  (diagnostic), ou faut-il y poser le Z à la sélection aussi ?
- **Q140** — Un profil sans diag2 éclaté en plusieurs Z garde UN `id_profil` (recettes inchangées) : au registre, le
  recyclage (variante maximale, hash exclus) est donc commun à tous ses Z. Conforme à « aucun impact sur les recettes »,
  mais un Z jamais tiré hérite du rang de variante de ses voisins. D'accord ?
- **Q141** — `requalif` : rangée en famille « traçabilité » du dictionnaire des colonnes (l'arbitrage dit « traçabilité /
  audit », qui sont deux familles ici). La voulez-vous en « audit » ?
- **Q142** — DAS obligatoire et kit : le Z35.x est ajouté sans consulter `ref_codes_kit`. S'il n'était pas admis en DAS,
  le livrable porterait un DAS hors kit, compté en anomalie. Faut-il plutôt ne pas tirer la tenue, ou ne pas ajouter le
  code (alors l'assertion « tout das_obligatoire figure dans les DAS » rougirait) ?
- **Q143** — Adoption d'un corpus historique : (a) les longs re-habillés portent `requalif` / `das_obligatoire` de leur
  tenue mais leurs DAS ne sont pas complétés ; (b) plus largement, un corpus tiré sous l'ANCIENNE règle (profils à `diag2`
  en Z) adopté sous la nouvelle doctrine n'est pas exercé par la suite (les corpus historiques de test viennent du bras
  témoin). C1 est déjà adoptée et certifiée : faut-il traiter ce cas ?
- **Q144** — **Empreinte canonique de la branche longs** : nouvelle valeur PROPOSÉE `52ba5b921d0d9c90` (39 lignes × 38
  colonnes), justifiée en 29.12 et contre-éprouvée en 29.16. Elle remplace `a54029641743361a` dans la suite pour que les
  passes soient vertes ; `CLAUDE.md` §3 cite encore l'ancienne valeur et n'a PAS été modifié : la décision et la mise à
  jour de `CLAUDE.md` vous reviennent.
- **Q145** — Typologie : les règles « Séance polysomno » (`Z04801`) et « Séance chimiothérapie simple adulte » (`Z511`)
  lisent le DP dans `diag2` et ne s'appliquent plus (29.13). Faut-il que la typologie lise `mdp` quand il porte un code ?
  À mesurer sur le poste réel avant de décider (plafonds de classe).
- **Q146** — `utils.R` : l'ancien `prep_data` d'héritage (masqué, jamais exécuté) a reçu la même modification, sans
  test possible. Le garder aligné, ou le supprimer ?
- **Q147** — Validation du `mdp` contre le kit : faite par `dp_admis_kit` (codable ET non interdit en DP), plus stricte
  que « `codable_mco` » seul cité par l'arbitrage. D'accord ?
- **Q148** — La suite SQLite rejoue désormais l'identité avec les anciens scripts sur un bras témoin (une extraction et
  un tirage de plus : environ une minute). Acceptable ?

## 30. Arbitrages du compte rendu §29 (2026-12-25) : instruction « C2 sur registre vierge », Q138 à Q148

Arbitrages utilisateur du 2026-12-25 sur le compte rendu du §29. Push de `5035c67` et `ac7ae01` accordé, sous une
instruction exigée (30.1). Base de départ : `ac7ae01` (passes du §29.16).

### 30.1 L'instruction exigée : le constat « aucun scénario des fixtures Z dans la branche longs de C2 » est instruit

Consigne : « un comportement inexpliqué est l'endroit où se cache un défaut » — rejouer la C2 de la suite sur REGISTRE
VIERGE ; les scénarios Z des fixtures doivent apparaître, sinon c'est un défaut à corriger avant le push.

**Résultat : ils apparaissent ; la cause « jeux de DAS épuisés par C1 » est prouvée ; aucun défaut.** Test dédié dans
`tests/test_chaines_sqlite.R` (« INSTRUCTION §30 ») : le registre, le dossier `40_campagnes/C2/` et les exports de C2 sont
mis de côté, la C2 est rejouée à l'identique (même campagne, mêmes seeds) sur un registre vide, puis tout est restauré et
vérifié identique (registre, sélection, livrable, empreinte canonique).

| | C2 sous le registre de C1 (la suite) | C2 sur registre vierge |
|---|---|---|
| Branche longs | 39 lignes | 42 lignes |
| dont scénarios de la strate des fixtures Z | 0 | 7 |
| Profils des fixtures à la sélection | 7 lignes, toutes « recyclé », hash exclus renseignés | 7 lignes, toutes « vierge » |

Les 7 scénarios du registre vierge sont exactement un par groupe de quota de la strate (4 DP : K359 requalifié Z038, O244
requalifié Z350, N185 sous Z940, Z853 sous Z421 ; 3 codes Z posés : Z038, Z431, Z940 dont celui requalifié depuis Z090), et
**chacun de leurs couples (`id_profil`, `hash_das`) est déjà au registre de C1** : les séjours de fixture n'admettent qu'un
jeu de DAS par profil (sur 9 variantes demandées, 1 seule est distincte, même sur registre vierge). Sous registre, ces
profils sont donc recyclés, leurs variantes nouvelles retombent toutes sur un hash exclu et sont éliminées : c'est
l'anti-doublon qui fonctionne, pas un trou de la sélection. Le test l'affirme en trois temps : (a) sous registre — profils
des fixtures tous recyclés, zéro scénario gardé ; (b) sur registre vierge — les 7 scénarios, mêmes (`mdp`, `diag2`,
`requalif`) qu'en C1 ; (c) leurs (`id_profil`, `hash_das`) ⊂ registre de C1.

Le push de `ac7ae01` a été fait après ce résultat. **Constat** : `5035c67` était déjà sur `origin/main` (la branche locale
n'avait qu'un commit d'avance) ; seul `ac7ae01` restait à pousser.

### 30.2 Ce qui change, arbitrage par arbitrage

- **Q144 VALIDÉE** — empreinte canonique des longs `52ba5b921d0d9c90` : `CLAUDE.md` §3 mis à jour (l'ancienne valeur y
  reste citée comme repère historique).
- **Q138 ACTÉE** — `SEUIL_PIVOT` pour `ref_z_autonomes` : aucun changement de code.
- **Q139 ACTÉE** — une ligne en `config.R` (bloc PROFIL) et à `RUN.md` : seule la sélection nominale (`quota_dp_fixe`)
  garantit les quotas par code Z ; les modes secondaires ne font d'équité pour aucun code.
- **Q140 ACCORD** — note au méta du livrable (`contrat_diag2$note`, `notes_familles$diagnostics`) : pour les Z autonomes le
  code Z se lit dans `mdp`, pas dans l'identifiant ; `id_profil` commun aux Z d'une strate, `hash_das` incluant le Z.
- **Q141 ACTÉE** — `requalif` passe de la famille « traçabilité » à la famille **audit** (`FAMILLES_COLONNES`, note de
  colonne, `RUN.md`, `VISITE_GUIDEE.md`). Effet : l'ORDRE des colonnes du livrable change (ordre par familles), pas leur
  contenu.
- **Q142 ACTÉE** — `appliquer_das_obligatoire` valide le code contre le kit AVANT ajout : non admis en DAS → repli vers
  l'ancêtre codable (`ancetre_codable_kit`, la règle du §28) ; sans ancêtre → non ajouté et compté. `habiller_admin` reçoit
  le kit (argument `ik`), passé par `etape_habillage_longs` et `etape_tirage_courts` ; une ligne de console chiffre les
  replis et les non-ajouts (`texte_das_obligatoire_kit`).
- **Q143 RÉVISÉE** — C1 ne reste pas sous l'ancienne règle : chantier dédié, §31.
- **Q145 ACTÉE** — `typologie_sejour` : les deux règles qui visent un code Z (« Séance polysomno » Z04801, « Séance
  chimiothérapie simple adulte » Z511) lisent le `mdp` quand il porte un code (`mdp`, à défaut `mdp_pose`), et `diag2`
  sinon — ancienne et nouvelle génération couvertes. La typologie des longs (mode campagne) et des courts est recalculée
  APRÈS l'habillage, puisque c'est la tenue qui apporte le `mdp`.
- **Q146 ACTÉE** — l'ancien `prep_data` de `utils.R` est supprimé (le fichier reste ; note en place ; git garde
  l'historique, dernier état au commit `ac7ae01`).
- **Q147 ACCORD**, **Q148 ACCEPTABLE** — aucun changement.
- **Q120 à Q128, Q134, Q137** — restent ouvertes : les 25 codes en quarantaine attendent les verdicts du médecin DIM, qui
  arriveront par une nouvelle version de `z_sans_dr.csv`, jamais par du code.

### 30.3 Empreinte canonique des longs : dit AVANT, inchangée

Aucun de ces arbitrages ne doit faire bouger `52ba5b921d0d9c90`, et c'est écrit ici avant les passes : (Q145) la base
fictive n'a aucun GHM de la CMD 28 — les deux règles de séance ne s'appliquent à aucune ligne, la typologie recalculée après
l'habillage rend les mêmes classes ; (Q141) seul l'ordre des colonnes change, et l'empreinte trie les colonnes par nom ;
(Q142) le kit fixture neutre admet Z350 en DAS — aucun repli. Les passes le confirment (30.5) : valeur inchangée, 39 lignes
× 38 colonnes, avec et sans arrow.

### 30.4 Écarts

- **Q142, colonne `das_obligatoire`** : quand le code est replié, la colonne porte le code RÉELLEMENT imposé (l'ancêtre) ;
  sans ancêtre elle est vidée. Sans cela le contrôle du livrable « tout `das_obligatoire` figure dans les DAS » rougirait
  sur une décision assumée. Le code d'origine reste lisible dans `requalif`. Le compte des non-ajouts est sur la console de
  l'habillage, pas au rapport (Q152).
- **Q145, périmètre** : la règle est appliquée là où le `mdp` est connu — livrable des longs en mode campagne, courts,
  adoption, redressement. Elle ne l'est PAS (a) à la sélection : le catalogue, les plafonds de classe et le DPEC inscrit au
  registre sont calculés avant l'habillage, donc sans `mdp` (Q149) ; (b) dans les modes historiques de sélection, laissés
  tels quels pour l'identité avec les anciens scripts (Q151).
- **Q145, requalifiés** : un séjour requalifié depuis Z04801 (`mdp` = 'DP', maladie en `diag2`, `requalif` = Z04801) n'est
  plus une « Séance polysomno » : la règle lit `mdp` / `diag2`, pas `requalif` (Q150).

### 30.5 Tests et vérifications

Tests ajoutés. Helpers (+4) : Q142 (repli, non-ajout compté, colonne, contrôle vert) ; Q142 à l'habillage (kit passé,
console) ; Q145 (nouvelle et ancienne génération, hors CMD 28 inchangé, requalifié) ; Q139 / Q140 / Q146. L'assertion du
dictionnaire des colonnes est mise à jour (Q141 : audit). SQLite (+1) : l'instruction 30.1.

Passes sur copie figée du commit `45285bb` (2026-12-25) :

| Passe | Sans arrow | Avec arrow |
|---|---|---|
| `tests/test_helpers.R` | 436 assertions vertes | 439 assertions vertes |
| `tests/test_chaines_sqlite.R` | 235 assertions vertes | 235 assertions vertes |
| Démo (`creer_base_demo.R`, `lancer_demo.R`) | verte — 2 102 scénarios (255 longs, 1 847 courts), `TOTAL anomalies = 0` | idem |
| Notebooks `01` (`--raz`) et `02` en mode démo | verts | idem |

Empreinte canonique des longs : `52ba5b921d0d9c90`, inchangée dans les deux modes. `tests/ancien_20260914/` intact.

### 30.6 Questions (aucune action non autorisée)

- **Q149** — Q145 et la sélection : la classe DPEC du catalogue — celle des plafonds de classe et celle inscrite au
  registre — est calculée avant que la tenue (`mdp`) soit connue. Pour un séjour de CMD 28 dont le `mdp` est Z511 ou Z04801,
  le livrable porte donc la classe Q145 et le registre l'ancienne lecture (« Séances simples »). Faut-il les aligner, et
  comment (le `mdp` n'existe pas à la sélection, sauf pour les Z autonomes) ? À regarder avec la mesure du poste réel.
- **Q150** — Un séjour requalifié depuis Z04801 n'est plus classé « Séance polysomno ». Voulu, ou la typologie doit-elle
  aussi lire `requalif` ?
- **Q151** — Modes historiques de sélection : la typologie n'y est pas recalculée après l'habillage (identité avec les
  anciens scripts). D'accord ?
- **Q152** — Q142 : (a) la colonne `das_obligatoire` réécrite avec le code réellement imposé, vidée sans ancêtre — est-ce
  ce que vous voulez ? (b) le compte des non-ajouts est sur la console de l'habillage : faut-il une ligne au rapport de
  finalisation et au méta ?

## 31. Chantier « redressement de C1 sous la nouvelle nomenclature Z »

Brief du 2026-12-25 (partie 2). Base de départ : `45285bb` (passes du §30.5). Réutilise `construire_mdp_diag2` et les
référentiels du §29 : aucune règle d'arbitrage nouvelle dans le code.

### 31.1 Contexte de doctrine

C1 est une tranche permanente du corpus final : l'union C1 + C2 + … doit être juste et sans doublon. Or (a) ses lignes
« Z traité comme maladie » (de l'ordre de 41 700) sont les exemples fautifs que la revue clinique a condamnés, et (b) les
identités ont déménagé : les profils Z de C1 sont inscrits au registre sous leur identité d'époque (`diag2` = le Z) alors
que les campagnes futures portent la nouvelle (`diag2` vide, le Z dans `mdp`) — sans ré-inscription, C2 pourrait reproduire
les scénarios Z de C1 en doublons invisibles. Le redressement répare le contenu ET rebranche C1 à l'anti-doublon.

Propriété qui rend tout calculable SANS BASE, depuis le livrable seul : sous l'ancienne règle, `mdp` = 'DP' et `diag2` = Z
équivaut à « DP en Z sans DR », et (`mdp` = Z, `diag2` = X) à « DP en Z avec le DR X ». `dp_dr_ancienne_regle` est
l'inverse exact de l'ancienne règle de `prep_data` (relue dans l'historique, commit `5035c67`).

### 31.2 `etape_redresser_campagne(campagne = "C1")` — sans base, idempotente, les deux branches

Briques pures dans `helpers.R` (section O), entrées / sorties dans `etapes.R` (section 3bis). Déroulé :

1. **Garde-fou de génération** (`generation_livrable_z`) : le livrable doit être de l'ancienne règle. Signes de la
   nouvelle : `diag2` vide, `requalif` ou `das_obligatoire` renseignée, `contrat_diag2` au méta ; ou un `mdp` en code hors
   chapitre XXI. Sinon stop explicite nommant le motif ; rien n'est écrit.
2. **Inscription au registre** exigée (la campagne doit y être) ; sinon stop, rien n'est écrit.
3. **Archive, AVANT toute écriture** : `scenarios_C1_avant_redressement_z.parquet` et son méta, copiés à côté (dates
   conservées ; la forme en parts est prévue par le code mais n'est pas exercée par la suite). Jamais ré-écrasée. **Tout rejeu repart de l'archive** — c'est ce qui rend l'étape
   idempotente et rejouable sous une nouvelle version de `z_sans_dr.csv`.
4. **Chaque ligne passée au référentiel des verdicts** (`redresser_livrable_z`) :

| Statut | Cas de la règle | Ce que devient la ligne | Statut CRH |
|---|---|---|---|
| `conforme` | DP hors Z ; DP en Z avec un DR admis (maladie, ou Z admis en DR) | INCHANGÉE, toutes colonnes | CRH valide |
| `redresse_z_autonome` | Z autonome ; Z03 / Z04 sans maladie ; surveillance d'un transplanté (S2) | `mdp` = le Z, `diag2` vide, lettre « 0 » là où elle est portée, typologie recalculée (Q145) ; S2 : `mdp` = le Z94, `requalif` = le Z d'origine | CRH à refaire |
| `requalifie` | requalifiable avec maladie valide | `mdp` = 'DP', `diag2` inchangé, `requalif` = le Z d'origine, `das_obligatoire` validé contre le kit et ajouté à la liste livrée, `nb_das` recalculé, typologie recalculée | CRH à refaire |
| `retire` | écartable (DR requis absent, DR symptôme, double Z non admis, quarantaine, à arbitrer, DR hors champ, requalification sans maladie) ; code Z sans verdict ; couple non reconstituable | RETIRÉE du livrable | CRH à retirer |

   `id_profil`, `id_scenario`, `variante` et `hash_das` tels qu'enregistrés : inchangés partout dans le fichier (hash au
   tiré, §28).
5. **Complément de registre** (31.4).
6. **Livrable réparé** `scenarios_C1.parquet` (le seul qui fasse foi), au schéma du livrable (deux colonnes de plus :
   `requalif`, `das_obligatoire`). Méta : `origine = redressement` (l'origine d'avant gardée dans
   `origine_avant_redressement`), règle, signature et empreintes des référentiels, kit, comptes par nature et par branche,
   retirés par motif, par code Z, quarantaine, registre, contrôles, fichiers ; il référence l'archive (« comparaison et
   audit uniquement — ne jamais livrer ni ré-inscrire ») et rappelle que l'ancienne version est de toute façon reproductible
   à l'identique (seed et sources au méta d'adoption, conservé dans le méta de l'archive).
7. **Table de traçage** `tracage_redressement_z_C1.csv` — le document maître : une ligne par ligne du livrable d'origine
   (`id_scenario`, `branche`, `tenue`), `statut`, `statut_crh`, `motif`, `code_z`, action du référentiel, colonnes avant /
   après (`mdp`, `diag2`, DPEC, TPEC, `nb_das`, liste de DAS, `requalif`, `das_obligatoire`), identité enregistrée et
   identité ré-inscrite (`id_profil_reinscrit`, `hash_das_reinscrit`, `id_scenario_reinscrit`, `variante_reinscrite`).
8. **Deux extraits pour l'aval** (l'équipe génération travaille en delta), exactement des extraits de la table de traçage :
   `scenarios_C1_comp.parquet` — uniquement les lignes redressées et requalifiées, version corrigée, format exact du
   livrable, méta « extrait du redressement, pas une campagne — aucune inscription propre au registre » ;
   `retraits_C1.csv` — les `id_scenario` retirés, motif, code Z, lignes retirées / lignes de l'identifiant, et
   l'avertissement DANS le fichier (colonne `note`) : chez les courts historiques, 2 tenues partagent un `id_scenario`.
9. **Rapport** `rapport_redressement_z_C1.txt` : volumes par verdict et par branche, retirés par motif, par code Z,
   quarantaine du redressement, complément de registre, contrôles.

`etat_pipeline` ne liste pas l'archive ni l'extrait comme des campagnes. `etape_adopter_campagne` refuse déjà d'écraser un
livrable dont l'origine n'est pas « adoption » : un C1 redressé ne peut pas être ré-adopté par mégarde.

### 31.3 Quarantaine du redressement : comptée, jamais devinée

- **Code Z sans verdict au référentiel** : la ligne est retirée, sous le motif de la règle (« DP en Z absent du
  référentiel »), comptée à part au rapport et au méta (`quarantaine_du_redressement`). Un nouvel arbitrage du médecin DIM
  arrive par une nouvelle version de `z_sans_dr.csv` ; le redressement se rejoue alors depuis l'archive.
- **`mdp` vide sur un `diag2` en Z** : le couple (DP, DR) n'est pas reconstituable (DP en Z sans DR, ou DR en Z d'un double
  Z ?). Ligne retirée, motif propre, comptée à part. Sur un `diag2` hors Z, un `mdp` vide se lit comme 'DP' (la règle est
  alors l'identité) et la ligne est conforme, inchangée.

### 31.4 Le complément de registre

Chaque scénario dont le `diag2` devient vide est RÉ-INSCRIT sous sa nouvelle identité : `id_profil` par les recettes
INCHANGÉES (`id_v1` sur pivots + graine, `id_courts_v1` sur les pivots, `diag2` vide normalisé en chaîne vide) ; `hash_das`
recalculé avec le Z inclus (`hash_das_de`, règle du §29). Les retirés, les requalifiés et les conformes ne sont pas
ré-inscrits (les requalifiés gardent leur profil : `diag2` était déjà la maladie).

- **Fichier à part** : `registre_C1_redressement_z.parquet`, étiquette de campagne `C1_redressement_z`. `registre_C1.parquet`
  n'est jamais réécrit : les inscriptions d'époque restent, octet pour octet.
- **Append-only et idempotent** : un couple (`id_profil`, `hash_das`) déjà au complément garde sa ligne (variante, date) ;
  rien n'est jamais retiré du complément, même si une version suivante du référentiel ne redresse plus ce scénario.
- **Variantes** : numérotées après la variante maximale du profil au registre. Les Z d'une même strate partagent un
  `id_profil` (Q140) : garder les numéros d'époque donnerait deux fois le même `id_scenario`.
- **Garde** : avant de calculer une nouvelle identité, la recette doit REDONNER l'`id_profil` enregistré à partir des
  colonnes du livrable ; sinon l'étape s'arrête sans rien écrire.
- **Déjà pris** : un couple déjà inscrit sous une autre campagne n'est pas ré-inscrit (compté : une campagne ultérieure a
  déjà reproduit ce scénario) ; deux lignes de C1 qui retombent sur le même couple ne font qu'une inscription (comptées).

### 31.5 Écarts (au brief)

- **Grain de la table de traçage** : la ligne du livrable, pas l'`id_scenario`. Chez les courts historiques, deux tenues
  partagent un identifiant et peuvent porter des `mdp` différents, donc des verdicts différents. `retraits_C1.csv` reste
  au grain de l'identifiant et signale un retrait PARTIEL quand une tenue du même identifiant reste au livrable (Q158).
- **Surveillance d'un transplanté (S2)** : classée `redresse_z_autonome` (son `diag2` devient vide, son identité déménage,
  elle est ré-inscrite) bien que la règle la nomme « requalifié » ; elle porte `requalif` (Q156).
- **Conformes et typologie** : « conformes inchangées » est pris à la lettre, typologie comprise. Une conforme dont la
  classe différerait sous Q145 (CMD 28, `mdp` = Z511 avec un cancer en `diag2`) garde sa classe d'époque ; elles sont
  comptées au rapport et au méta, à titre informatif (Q157).
- **Hash ré-inscrit** : calculé sur le code Z + les DAS LIVRÉS — seule matière disponible sans base. Pour un scénario dont
  la liste livrée diffère de la liste tirée (token « NA » retiré ou DAS replié au kit à l'adoption, §27 / §28), ce n'est
  pas le hash « au tiré » ; ces scénarios sont comptés (Q154).
- **Lettre** : « 0 » posée sur les lignes redressées là où la colonne est portée (elle dérive de `diag2`).
- **Kit et `mdp`** : le `mdp` d'un Z autonome redressé n'est pas validé contre le kit (à la sélection d'une campagne
  nouvelle il le serait) ; le contrôle du livrable le compte (`mdp_hors_kit`, informatif) (Q159).
- **Noms de fichiers choisis** (le brief ne les fixait pas) : `tracage_redressement_z_<C>.csv`,
  `rapport_redressement_z_<C>.txt`, `registre_<C>_redressement_z.parquet` ; CSV en UTF-8, séparateur virgule (Q162).

### 31.6 Tests

**Helpers (+11), fixture « C1 ancienne règle » construite à la main, un cas de chaque verdict dans chaque branche**
(17 lignes longues, 20 courtes) : reconstitution du couple (DP, DR) ; garde-fou de génération ; comptes exacts (longs 3 / 3
/ 2 / 9, courts 4 / 5 / 2 / 9) et union sans recouvrement ; conformes inchangées bit à bit, identifiants et hash
enregistrés inchangés partout ; Z autonomes redressés (dont S2 et la séance polysomno, Q145) ; requalifiés (Z350 ajouté,
`nb_das` 2 → 3, hash inchangé) ; retirés motif par motif et quarantaine ; **nouvelles identités en valeurs figées,
calculées hors R (sha256)** — longs `70c14b3c46564242` (`diag2` = Z431) et `6078c7938febd822` (Z940) → `4d10f12df41fcd35`,
courts `kac29f23191476b4` → `kef7e4c8ae5b0cab`, hash avec le Z `04a5b441035f06c4` (Z431), `f251beeba6cf27e9` (Z038),
`1369e46b6704f4b8` (Z940) ; complément de registre (variantes disjointes sous l'identifiant commun, 2 tenues = 1
scénario) ; idempotence et append-only du complément ; extraits = extraits de la table de traçage, retrait partiel.

**SQLite (+9), l'étape de bout en bout, sans base.** Fixture : le livrable C1 de la suite — tiré sous la NOUVELLE règle,
avec les fixtures Z dans les deux branches — est ramené à l'ancienne règle (l'inverse exact : Z autonome → `mdp` 'DP',
`diag2` = le Z ; requalifié → `mdp` = le Z d'origine, Z350 retiré des DAS ; S2 → `mdp` = Z090, `diag2` = Z940 ; identités
d'époque recalculées par les recettes), plus une ligne par motif d'écart et une non reconstituable dans chaque branche.
Exports et registre isolés. Assertions : archive identique à l'existant (empreinte de fichier) ; comptes exacts par nature
et par branche ; **aller-retour** — le livrable réparé redonne, ligne à ligne et colonne par colonne, le contenu que la
nouvelle règle produit nativement ; assertions existantes du livrable (zéro DAS hors kit, zéro NA d'habillage, DAS
obligatoires présents) ; **complément de registre sous les bonnes identités** — chaque scénario redressé est ré-inscrit
sous exactement l'(`id_profil`, `hash_das`) que la nouvelle règle lui donne nativement, c'est-à-dire celui sous lequel une
campagne future le tirerait ; extraits ; idempotence (mêmes empreintes de fichiers, archive et complément non réécrits,
tableau de bord) ; garde-fous (nouvelle génération, archive manquante, campagne non inscrite, livrable absent, adoption
refusée sur un livrable redressé).

### 31.7 Vérifications

Passes finales, sur copie figée du dépôt (2026-12-25) :

| Passe | Sans arrow | Avec arrow |
|---|---|---|
| `tests/test_helpers.R` | 447 assertions vertes | 450 assertions vertes |
| `tests/test_chaines_sqlite.R` | 244 assertions vertes | 244 assertions vertes |
| Démo (`creer_base_demo.R`, `lancer_demo.R`) | verte — 2 102 scénarios (255 longs, 1 847 courts), `TOTAL anomalies = 0` | idem |
| Notebooks `01` (`--raz`) et `02` en mode démo | verts | idem |

Empreinte canonique des longs : `52ba5b921d0d9c90`, inchangée (le redressement n'est appelé par aucune étape du tirage ;
dit ici avant les passes, confirmé par elles). Recettes `id_v1` / `id_courts_v1` et leurs valeurs de test : intactes.
`tests/ancien_20260914/` intact. La démo et les notebooks n'exercent pas le redressement (outil d'exception, comme
l'adoption).

**Non vérifié** : l'étape n'a jamais tourné sur le vrai C1 (poste sécurisé). Les volumes réels — dont les « 41 700 » —,
la part des `mdp` vides sur `diag2` en Z, des jeux de DAS livrés différents du tiré et des identifiants de courts à
tenues de sort différent ne seront connus qu'à ce moment-là ; le rapport les chiffre tous.

### 31.8 Questions (aucune action non autorisée)

- **Q153** — Complément de registre dans un fichier À PART, sous l'étiquette `C1_redressement_z` (et non une extension de
  `registre_C1.parquet`) : le registre compte alors une « campagne » de plus au tableau de bord, et
  `etape_oublier_campagne("C1")` n'oublie pas le complément (il s'oublie sous sa propre étiquette). Est-ce la forme voulue ?
- **Q154** — Hash ré-inscrit calculé sur les DAS LIVRÉS (pas tirés). Une campagne future hache ses DAS tirés, tous au kit :
  pour un scénario de C1 dont un DAS a été replié à l'adoption, c'est bien la liste livrée qu'elle pourrait reproduire.
  Confirmez-vous ce choix ?
- **Q155** — Les scénarios ré-inscrits reçoivent une variante nouvelle (après la variante maximale du profil), donc un
  `id_scenario_reinscrit` qui ne reprend pas le numéro d'époque ; le livrable garde l'ancien. D'accord ?
- **Q156** — Surveillance d'un transplanté (Z08 / Z09 × Z94) classée « redressé Z autonome » avec `requalif` renseigné.
  Faut-il un cinquième statut ?
- **Q157** — Conformes dont la classe DPEC différerait sous Q145 : laissées telles quelles et comptées. Faut-il les
  re-typer (elles deviendraient des lignes modifiées, donc des CRH à refaire) ?
- **Q158** — Courts historiques dont les deux tenues n'ont pas le même sort : retrait signalé PARTIEL, une tenue reste au
  livrable. Préférez-vous retirer l'identifiant entier dès qu'une tenue est retirée ?
- **Q159** — (a) `mdp` vide sur un `diag2` en Z : retirée faute de pouvoir reconstituer le couple. D'accord ? (b) Le
  `mdp` d'un Z autonome redressé non admis au kit en position DP : gardé et compté ; faut-il le retirer ?
- **Q160** — L'étape n'a pas de chunk dans `03_outils_maintenance.Rmd` (elle s'appelle à la main, comme indiqué à
  `RUN.md`). En voulez-vous un, à côté de l'adoption ?
- **Q161** — Doublons internes : deux lignes de C1 qui, redressées, portent la même nouvelle identité et le même jeu de
  DAS sont inscrites une fois et comptées, mais restent toutes deux au livrable. Faut-il en retirer une ?
- **Q162** — Noms et format des fichiers nouveaux (31.5) : conviennent-ils à l'équipe aval (séparateur virgule, UTF-8) ?

## 32. Lot « finitions du redressement + action Z imposé + version 2 du référentiel Z »

Brief du 2026-12-28 (arbitrages utilisateur des 25 et 28/12, après relecture du référentiel contre le chapitre VI du guide
méthodologique MCO ; décisions consignées au doc de revue). À livrer AVANT toute exécution du redressement sur le vrai C1.
Base de départ : `82dd8a0` (les commits `45285bb` et `08d9a43` ont été poussés sur accord donné dans ce brief ; `82dd8a0`
— une puce de rappel de la règle d'expression des comptes rendus au §6 de `CLAUDE.md`, consigne utilisateur du même jour,
sans section de journal propre — est local, non poussé). Base verte établie avant tout changement (32.9).

### 32.1 L'erreur de périmètre Z03 / Z04, et sa source

Le brief initial du §29 rangeait ENSEMBLE, sous l'action « requalifier », la catégorie Z03 (mise en observation pour
suspicion) et la catégorie Z04 (examen et mise en observation pour d'autres raisons). C'était une erreur de périmètre :

- **Z03** : une suspicion est infirmée (pas de maladie : Z autonome) ou confirmée (la maladie établie est le vrai
  diagnostic principal : le Z était du mauvais codage). « Requalifier » est juste. **Z03 reste REQUALIFIER.**
- **Z04.800, Z04.801, Z04.802 (et Z01.5)** : ce sont des EXPLORATIONS PROGRAMMÉES. Le **guide méthodologique MCO, chapitre
  VI, règle D3** dit que le code Z de l'examen S'IMPOSE en diagnostic principal — l'exemple du guide est « DP Z04.801
  (polysomnographie), DR ronflements ». Requalifier un tel séjour fabriquait un scénario « maladie » (la maladie en DP,
  l'examen effacé) là où le guide décrit un séjour « examen ». Conséquence visible au §30 (Q150) : un séjour requalifié
  depuis Z04801 perdait sa classe « Séance polysomno ».

Source : guide méthodologique MCO, chapitre VI, règle D3 ; relecture utilisateur du référentiel contre ce chapitre,
décisions du doc de revue datées du 2026-12-28.

### 32.2 Décisions du doc de revue (2026-12-28) : version 2 de `referentiels/z_sans_dr.csv`

Le fichier est édité par ce chantier, sur instruction (« c'est TOI qui édites le fichier, verdicts exactement ceux-ci ») :
30 lignes sur 638, verdict ET justification ; les 608 autres sont intactes à l'octet (`git diff --stat` : 30 insertions,
30 suppressions). `VERSION_Z_SANS_DR` passe de `2026-12` à `2026-12-v2` (`config.R`).

| Codes | Verdict v1 (action) | Verdict v2, texte exact (action) | Justification écrite au CSV |
|---|---|---|---|
| Z04800, Z04801 | requalifier si maladie établie ; Z autonome « suspicion infirmée » si symptôme (`REQUALIFIER`) | `Z imposé (guide D3)` (`Z_IMPOSE`) | guide, chapitre VI, règle D3 ; revue du 28/12/2026 |
| Z015 | sans DR (Z autonome) (`SANS_DR`) | `Z imposé (guide D3)` (`Z_IMPOSE`) | idem (tests allergologiques) |
| Z04802 | requalifier : la maladie passe en DP… (`REQUALIFIER`) | `Z imposé (guide D3) — affection en DAS` (`Z_IMPOSE_DAS`) | règle D3, bilan préopératoire : « une affection découverte au cours du bilan est enregistrée comme un diagnostic associé » |
| 26 codes Z11*, Z12*, Z13* | sans DR (Z autonome) (`SANS_DR`) | `quarantaine (dépistage = collectivités ; ne s'emploie pas pour un problème personnel de santé — guide, N.B. du 1.1.3)` (`QUARANTAINE`) | guide, N.B. du 1.1.3 ; revue du 28/12/2026 |

Tout le reste est inchangé, par décision : les quarantaines existantes restent en l'état (« pour l'instant ») ; les Z80
restent Z autonomes (règle D4, 32.4). Effectifs par action, 638 codes : v1 = `DR_REQUIS` 81, `SANS_DR` 484, `REQUALIFIER`
30, `QUARANTAINE` 16, `A_ARBITRER` 27 ; **v2 = `DR_REQUIS` 81, `SANS_DR` 457, `REQUALIFIER` 27, `QUARANTAINE` 42,
`A_ARBITRER` 27, `Z_IMPOSE` 3, `Z_IMPOSE_DAS` 1.**

Mapping verdict → action (`MAPPING_VERDICTS_Z`, texte exact) : trois lignes ajoutées (les deux verdicts « Z imposé », le
verdict de quarantaine du dépistage) ; une ligne retirée (l'ancien verdict propre à Z04802, qui n'existe plus au CSV — le
test exige que tout verdict mappé soit présent au fichier). Aucun autre verdict n'est modifié par le code (partie 5 du
brief).

**Coût de bascule** : la version déclarée et l'empreinte du CSV changent, donc la signature de la doctrine (clé
`doctrine_z` des quatre magasins partagés) aussi : partiels, références, catalogue et tirable courts sont en écart et se
régénèrent sous `FORCER_*` (procédure de `RUN.md`, « Règles de cache » — inchangée, à payer de nouveau).

### 32.3 Action nouvelle « Z imposé » (`construire_mdp_diag2`, helpers.R section N)

Deux codes d'action (un par verdict du CSV), parce que les deux variantes ne posent pas les mêmes colonnes :

| Action | DR = maladie valide | DR = symptôme | DR vide | DR en Z |
|---|---|---|---|---|
| `Z_IMPOSE` (Z04800, Z04801, Z015) | conforme : `mdp` = le Z, `diag2` = la maladie | conforme : `mdp` = le Z, `diag2` = LE SYMPTÔME (exception propre à l'action) | Z autonome : `mdp` = le Z, `diag2` vide, gardé | règle des doubles Z : Z admis en DR (Z80…) → conforme, `diag2` = ce Z ; sinon écarté « double Z non admis » |
| `Z_IMPOSE_DAS` (Z04802) | Z autonome : `mdp` = le Z, `diag2` vide, `das_obligatoire` = la maladie | idem avec le symptôme | Z autonome, gardé, rien en DAS | écarté, motif propre (Q163) |

- **Jamais requalifié** : aucune branche de ces deux actions ne pose `mdp` = 'DP' ni `requalif`.
- **Symptôme en `diag2`** : seule exception à la règle « un symptôme n'est pas un diagnostic acceptable en `diag2` ».
  Notée au méta du livrable (`NOTE_DIAG2_NULLABLE`, contrat `diag2`) : sur les lignes dont le `mdp` est un Z imposé,
  `diag2` peut porter un symptôme.
- **Variante « affection en DAS »** : réutilise sans la modifier la mécanique générique `das_obligatoire` du §29 / §30
  (`appliquer_das_obligatoire` : ajouté s'il n'est pas déjà tiré, dédupliqué sinon, validé contre le kit avec repli vers
  l'ancêtre codable — règle du §28 —, non ajouté et compté faute d'ancêtre ; `nb_das` recalculé ; `hash_das` au tiré,
  inchangé). Le scénario est un Z autonome pour la sélection (quota par code Z, `ref_z_autonomes`), sans changement de
  code.
- **Z03** : inchangé (`REQUALIFIER`). **Typologie** : inchangée — les règles de séances lisent le `mdp` (Q145) ; comme le
  Z04801 reste désormais toujours dans `mdp`, la classe « Séance polysomno » est conservée quel que soit le DR (Q150 est
  traitée par là).
- Motif d'écart nouveau, `MOTIFS_ECART_Z[["z_impose_das_dr_z"]]` : « Z imposé « affection en DAS » : DR en Z (cas non prévu
  par la règle D3) ».

### 32.4 Règle D4 — CONSIGNÉE pour le futur chantier « symptômes en DP » (aucun code dans ce lot)

Guide méthodologique MCO, chapitre VI, règle D4 : une exploration programmée qui ne débouche sur AUCUN diagnostic a pour
diagnostic principal **la raison de l'exploration** — un antécédent (Z80.x, antécédent familial de tumeur) ou un symptôme.
Deux conséquences déjà en place : (1) un antécédent Z80 qui motive l'exploration est un DR légitime d'un Z imposé (il est
dans `z_admis_en_dr.csv`, la règle des doubles Z l'admet) ; (2) les Z80 restent « Z autonome » au référentiel. Ce qui
reste à faire relève d'un chantier à part, non ouvert : aujourd'hui un séjour dont le DP est un symptôme suit l'ancienne
règle (DP hors Z : `mdp` = 'DP', `diag2` = le symptôme), sans doctrine propre.

### 32.5 Arbitrages Q149 à Q162, un à un

| Q | Arbitrage | Ce qui est fait |
|---|---|---|
| Q149 | pas d'alignement, la classe du livrable fait foi ; compter les divergences | `bilan_regle_z_habillage` compare, à l'habillage, la classe DPEC de la sélection (celle des plafonds et du registre) et celle du livrable ; comptes au méta du livrable (`regle_z_habillage`) et au rapport de finalisation, section nouvelle « 5d. Règle Z à l'habillage (information, hors TOTAL anomalies) », par branche. À revisiter si le volume réel est significatif. |
| Q150 | traitée par l'action Z imposé | 32.3 |
| Q151 | d'accord, documenté | modes secondaires de sélection : typologie non relue après l'habillage (identité avec les anciens scripts) ; écrit à `RUN.md` et dit par la ligne du rapport (« non relue dans ce mode ») |
| Q152 | oui, la ligne au rapport | comptes des DAS obligatoires (lignes, ajoutés, déjà présents, non admis au kit, repliés, non ajoutés) remontés de l'habillage au rapport et au méta : `habiller_admin(..., bilan = <environnement>)`, fichier `40_campagnes/<C>/habille/_regle_z_<pop>.yaml` pour les longs (cumul par lot ; posé À CÔTÉ du dossier des lots, qui ne contient que des parquet), méta du tirage pour les courts |
| Q153 | forme acceptée ; libellé au tableau de bord | `etat_pipeline` : « … ; dont complément de ré-inscription, pas une campagne : C1_redressement_z (n scénarios) » |
| Q154 | confirmé (hash sur les DAS livrés) | inchangé ; cas divergents toujours comptés |
| Q155 | d'accord ; correspondance complète exigée | la table de traçage porte, pour chaque ligne redressée, l'identité d'époque (`id_profil`, `id_scenario`, `variante`, `hash_das`) ET la ré-inscrite (`id_profil_reinscrit`, `id_scenario_reinscrit`, `variante_reinscrite`, `hash_das_reinscrit`, `campagne_reinscription`) — y compris quand le couple était déjà inscrit sous une autre campagne (la colonne nomme alors cette campagne) |
| Q156 | pas de 5e statut ; une ligne de comptage | colonne `surveillance_transplante` au traçage, ligne au rapport, compte au méta |
| Q157 | re-typer les conformes ; pas des CRH à refaire | statut nouveau `retype`, statut CRH « CRH valide (retypé, contenu inchangé) » : seule la colonne DPEC change ; hors de l'extrait « à refabriquer » |
| Q158 | retrait de l'identifiant entier | motif « retrait conservateur… », compté ; plus aucun retrait partiel (l'extrait des retraits s'arrête s'il en voyait un) |
| Q159 | (a) retirée, comptée ; (b) retirée aussi | (a) inchangé ; (b) un Z autonome redressé dont le code n'est pas admis au kit en position de DP est retiré, motif « Z autonome non admis au kit en position de DP (règle de la sélection d'une campagne nouvelle) » |
| Q160 | chunk au notebook 03 | chunk `redressement` (eval=FALSE), section « 2 bis », en-tête « Quand s'en servir / Quand surtout pas », ligne à la table « Symptôme → chunk » |
| Q161 | une seule ligne gardée | plus petit numéro de variante gardé ; l'autre retirée, motif « doublon né du redressement… », comptée |
| Q162 révisée | tout en parquet, méta aux conventions du livrable | `tracage_redressement_z_<C>.parquet`, `retraits_<C>.parquet`, `revue_verdicts_z.parquet`, chacun avec son `_meta.yaml` (fichier, campagne, date, origine, lignes, colonnes, types, note) ; voir l'écart sur le rapport (32.8) |

### 32.6 Le redressement après ce lot (`redresser_livrable_z`, `etape_redresser_campagne`)

**Cinq statuts** (`STATUTS_REDRESSEMENT`) : `conforme` (inchangée, toutes colonnes), `retype` (seule la classe DPEC
change), `redresse_z_autonome`, `requalifie`, `retire`. Ordre des décisions sur chaque ligne :

1. la règle du référentiel (`construire_mdp_diag2`, donc Z imposé compris) sur le couple (DP, DR) reconstitué ;
2. DAS obligatoire validé contre le kit et ajouté, sur les lignes changées (requalifiés Z35 ; Z04802 avec affection) ;
3. Q159 (b) : Z autonome dont le code n'est pas admis au kit en DP → retiré ;
4. Q158 : clôture par (branche, `id_scenario`) — une tenue retirée emporte l'identifiant entier ;
5. nouvelles identités (recettes INCHANGÉES, `diag2` vide), puis Q161 : parmi les lignes gardées qui retombent sur la même
   nouvelle identité et le même jeu de DAS, une seule reste (plus petit numéro de variante, puis identifiant) ;
6. lettre « 0 » et typologie recalculée sur les lignes changées ;
7. Q157 : pour une conforme dont le `mdp` porte un code, la classe est calculée deux fois — `mdp` lu (Q145) et `mdp`
   masqué (lecture d'époque) ; seul cet écart fait une « retypée ». Une conforme dont la classe enregistrée différerait
   pour une autre raison (version de la typologie) n'est pas touchée.

Ce que deviennent, sous la v2, les lignes Z imposé de C1 (ancienne règle : DP en Z avec DR → `mdp` = le Z, `diag2` = le
DR ; sans DR → `mdp` 'DP', `diag2` = le Z) : Z04801 + maladie, + symptôme, + Z80 → conformes (ou retypées en CMD 28) ;
Z04801 sans DR → Z autonome redressé ; Z04802 + affection → Z autonome redressé, l'affection ajoutée aux DAS, ré-inscrit
avec un hash qui porte le Z et les DAS d'avant l'ajout — PAS l'affection (correction du §33 : la première rédaction disait
à tort « le Z et l'affection » ; voir Q171) ; dépistage Z11–Z13 → retiré (quarantaine).

**Partie 4 du brief — toute sortie antérieure est périmée, une exécution remplace tout** :

- le complément de registre `registre_<C>_redressement_z.parquet` est **régénéré en bloc** : recalculé depuis l'archive
  sans lire le complément précédent, puis écrit à sa place (le précédent est compté au rapport : lignes précédentes, dont
  reconduites). L'append-only du §31.4 est abandonné pour ce fichier, sur instruction ; `registre_<C>.parquet` (les
  inscriptions d'époque) n'est toujours jamais réécrit ;
- **garde-fou « campagne tirée après »** : si un fichier du registre d'une AUTRE campagne (hors complément) porte une
  date d'inscription postérieure à celle du complément précédent — ou la même date avec un fichier écrit après lui —,
  l'étape s'arrête avant toute écriture, message « QUESTION à trancher avant de relancer (arbitrage humain) : que
  deviennent ces campagnes — re-tirage, ou maintien du complément précédent ? Rien n'est écrit. » ;
- l'archive `scenarios_<C>_avant_redressement_z.parquet` n'est jamais ré-écrasée ; tout rejeu en repart ;
- les `tracage_redressement_z_<C>.csv` et `retraits_<C>.csv` d'une exécution d'avant ce lot sont supprimés par l'étape
  (remplacés par les parquet), suppression annoncée sur la console.

**Partie 5 — liste de travail** : `revue_verdicts_z(df, doctrine)` (helpers) et `etape_revue_verdicts_z(campagne)`
(etapes), appelée par le redressement : `60_export_final/revue_verdicts_z.parquet` + méta. Une ligne par code Z du
référentiel (638) — `code`, `libelle`, `verdict`, `action`, `au_referentiel`, `n_diag2_long`, `n_mdp_long`,
`n_diag2_court`, `n_mdp_court`, `n_total` — triée par volume décroissant. Lecture seule ; aucun verdict modifié.

**Rapport** `rapport_redressement_z_<C>.txt` : cinq statuts par branche, S2, retraits par motif et par code Z, retraits
conservateurs, doublons, Z hors kit, quarantaine du redressement, complément (nouvelles, déjà ailleurs, précédentes,
reconduites), correspondance, liste de revue, contrôles. Méta du livrable réparé : clé `arbitrages_2026_12_28`.

### 32.7 Empreinte canonique des longs : dit AVANT les passes — elle ne doit PAS changer

Écrit avant de lancer les passes finales (procédure `CLAUDE.md` §3). L'empreinte canonique (campagne fixture C2,
`52ba5b921d0d9c90`) ne doit pas changer, pour trois raisons vérifiables sans la calculer :

1. aucun des 30 codes dont le verdict change (Z04800, Z04801, Z04802, Z015, Z11*, Z12*, Z13*) n'existe dans la base
   fictive de la suite (les séjours Z y sont Z511 aléatoire et les `FIXTURES_Z` : Z431, Z940, Z038, Z350, Z421, Z090,
   Z712, Z450, Z370) : la règle rend, séjour par séjour, exactement ce qu'elle rendait ;
2. les branches ajoutées à `construire_mdp_diag2` ne s'exécutent que pour les deux actions nouvelles ;
3. le reste du lot ajoute des comptes (bilan à l'habillage, lu après coup), des métas, un rapport et des fichiers du
   redressement — rien qui entre dans la sélection, le tirage ou l'habillage d'une ligne.

La signature de la doctrine change (c'est voulu) : elle est une clé de garde des magasins, pas une entrée de l'empreinte.
Recettes `id_v1` / `id_courts_v1` et leurs valeurs de test : non touchées. `tests/ancien_20260914/` : non touché.
Si l'empreinte changeait, ce serait un défaut du lot, à instruire — pas une valeur à recopier.

### 32.8 Écarts (au brief, aux comportements antérieurs)

- **Deux codes d'action** (`Z_IMPOSE`, `Z_IMPOSE_DAS`) là où le brief nomme « une action, deux variantes » : la table
  verdict → action est un texte → un code ; deux verdicts, deux codes.
- **Z04802 avec un DR en Z** : cas que le brief ne couvre pas (« tout dr (maladie valide ou symptôme) ») ; écarté sous un
  motif propre, jamais deviné (Q163).
- **Rapport resté en `.txt`** alors que Q162 révisée dit « TOUS les fichiers » en parquet : il est gardé au format des
  autres rapports du pipeline (texte lisible) ; toutes les TABLES sont en parquet (Q168).
- **Suppression des CSV périmés** par l'étape (deux fichiers nommés, de sa propre production antérieure) : lecture de
  « plus de CSV » et de « la ré-exécution remplace tout ».
- **Complément de registre** : n'est plus append-only (instruction, partie 4) — les tests du §31 qui l'affirmaient sont
  réécrits.
- **Critère « tirée après »** : le brief ne le définit pas ; choisi = date d'inscription au registre, départagée par la
  date d'écriture du fichier à date égale (Q166).
- **Retypage limité à l'effet de Q145** (32.6, point 7).
- **Liste de revue** : lue sur l'ARCHIVE quand elle existe (« le C1 courant » réparé ne contient plus les codes en
  quarantaine : c'est leur volume d'origine qui éclaire l'arbitrage) ; les codes rencontrés mais absents du référentiel y
  figurent aussi (`au_referentiel = FALSE`) ; nom de fichier sans identifiant de campagne, tel que le brief le donne (Q167).
- **Pas de fixture « Z imposé » dans la base fictive** : y ajouter des séjours Z04801 / Z04802 changerait la population
  tirée, donc l'empreinte canonique. L'action est exercée par les tests unitaires et par la fixture du redressement, pas
  de bout en bout depuis l'extraction (Q165). En conséquence le test d'extraction « une fixture par motif d'écart » exclut
  nommément le motif nouveau et vérifie son absence du méta.
- **Test `REQUALIFIER` existant** : l'exemple Z04802 (qui n'est plus requalifié) est remplacé par Z04880.
- **`ids_statuts_mixtes` et `n_conformes_dpec_q145`** (comptes du §31) disparaissent : sans objet après Q158 et Q157.

### 32.9 Tests et vérifications

**Base verte avant tout changement** (copie figée de `82dd8a0`) : helpers 447 / 450 (sans / avec arrow), SQLite 244 / 244,
démo et notebooks 01 et 02 verts dans les deux modes, empreinte `52ba5b921d0d9c90`.

**Helpers** : mapping à sept actions et effectifs v2 ; verdicts exacts du CSV v2 (les 4 codes, les 26 codes et eux
seuls) ; Z04801 × {maladie, symptôme, vide, Z80} — les quatre sorts, jamais requalifié — ; Z04802 × {maladie, symptôme,
déjà en DAS, vide} — affection en DAS, dédup, `diag2` vide — ; classe « Séance polysomno » conservée ; bilan à l'habillage
(Q149 / Q152) ; bloc redressement réécrit sur une fixture de 54 lignes (longs 25 = 6 conformes + 0 retypée + 5 redressées
+ 2 requalifiées + 12 retirées ; courts 29 = 6 + 2 + 6 + 2 + 13), dont Q157, Q158, Q161, complément en bloc, extraits,
liste de revue ; valeurs figées nouvelles calculées hors R (sha256) : `1f1f806bae9b1cfb` (`mdp:Z04802|E785 I10`),
`96cbf1b0ffadbe4c` (`mdp:Z04802|I10 N189`), `73d3d9e6bf025fe4` (`I10 N189`).

**SQLite** : étape de bout en bout — écart ajouté à la fixture (dépistage Z123, quarantaine de la v2 : 10 lignes retirées
par branche), fichiers parquet et leurs métas, correspondance complète, rejeu (tout remplacé, CSV périmés supprimés,
tableau de bord Q153), garde-fou « campagne tirée après » (stop, rien écrit), liste de revue ; rapport de finalisation
(section 5d).

**Passes finales, sur copies figées du dépôt (2026-12-28)** :

| Passe | Sans arrow | Avec arrow |
|---|---|---|
| `tests/test_helpers.R` | 456 assertions vertes | 459 assertions vertes |
| `tests/test_chaines_sqlite.R` | 245 assertions vertes | 245 assertions vertes |
| Démo (`creer_base_demo.R`, `lancer_demo.R`) | verte — 2 102 scénarios (255 longs, 1 847 courts), 160 profils, `TOTAL anomalies = 0` | idem |
| Notebooks `01` (`--raz`) et `02` en mode démo | verts | idem |

Par rapport à la base verte : helpers +9 (447 → 456, 450 → 459), SQLite +1 (244 → 245) ; volumes de la démo inchangés.
Empreinte canonique des longs : `52ba5b921d0d9c90` (39 lignes × 38 colonnes), INCHANGÉE dans les deux modes, comme dit en
32.7. Recettes d'identifiants et leurs valeurs de test : intactes. `tests/ancien_20260914/` : intact (`git diff` vide).

Déroulé exact : une première passe complète a rendu SQLite, démo et notebooks verts et la suite helpers rouge sur un seul
test (structure du notebook 03 : les lignes « QUAND » du nouveau chunk n'étaient pas dans ses six premières lignes). Seul
`03_outils_maintenance.Rmd` a été modifié ensuite (comparaison de dossiers à l'appui) ; la suite helpers a été rejouée
dans les deux modes sur l'état final. SQLite, démo et notebooks 01 / 02 ne lisent pas ce fichier et n'ont pas été rejoués.

Trois défauts trouvés par les essais intermédiaires et corrigés avant ces passes : (1) le test d'extraction « une fixture
par motif d'écart » (32.8) ; (2) le bilan de l'habillage était d'abord écrit DANS le dossier des lots habillés, que la
suite lit comme un jeu de parquet — déplacé à côté ; (3) le méta de la liste de travail nommait le livrable au lieu de
l'archive quand elle est produite par le redressement — `etape_revue_verdicts_z` reçoit désormais le nom de sa source.

**Non vérifié** : l'étape n'a jamais tourné sur le vrai C1 (poste sécurisé) — les volumes réels par statut, le nombre de
retraits conservateurs, de doublons et de retypées ne seront connus qu'à ce moment-là. L'action Z imposé n'est pas
exercée depuis l'extraction (pas de fixture dans la base fictive, Q165). Le coût réel de la régénération des quatre
magasins sous la v2 n'est pas mesuré.

### 32.10 Questions (aucune action non autorisée)

- **Q163** — Bilan préopératoire (Z04802) dont le DR est lui-même un code Z. *Situation* : la règle dictée dit « tout DR,
  maladie ou symptôme, passe en DAS » et ne dit rien d'un DR en Z. *Exemple* : DP Z04802, DR Z95.0 (porteur d'un
  stimulateur cardiaque) ou DR Z80.3 (antécédent familial de cancer du sein). *Aujourd'hui* : le séjour est écarté et
  compté sous un motif à son nom. *Options* : (A) laisser écarté — aucun scénario de ce type, le compte dira si le cas
  existe ; (B) passer aussi le Z en DAS — le scénario existe, avec un état (porteur de stimulateur) en diagnostic associé,
  ce qui est cliniquement naturel pour un bilan préopératoire ; (C) n'admettre que les Z de la liste « admis en DR ».
  *Recommandation* : A jusqu'à la mesure sur le poste réel, puis B si le volume le justifie.
- **Q164** — Les autres codes Z04 restent « requalifier ». *Situation* : la v2 corrige Z04800, Z04801, Z04802 ; les huit
  autres codes de la catégorie (Z040 à Z046, Z04880) sont inchangés, comme demandé. *Exemple* : Z04880 (« autres examens
  et mises en observation pour d'autres raisons précisées ») avec un DR d'épilepsie est requalifié — l'épilepsie devient
  le diagnostic principal — alors que le même séjour codé Z04800 garde l'examen en tête. *Options* : (A) rien — Z040–Z046
  sont des examens médico-légaux ou après accident, où « la lésion constatée devient le DP » se défend ; (B) le médecin
  DIM statue sur Z04880 dans une version suivante du CSV. *Recommandation* : B pour le seul Z04880, à partir de son volume
  dans `revue_verdicts_z.parquet`.
- **Q165** — L'action Z imposé n'est pas exercée de bout en bout par la base fictive. *Situation* : la base de test ne
  contient aucun séjour Z04801 / Z04802 ; en ajouter modifie la population tirée, donc l'empreinte canonique des longs
  (troisième invariant). *Exemple* : huit séjours Z04802 + I10 ajoutés au millésime 26 feraient apparaître, dans la
  campagne de test, des scénarios « bilan préopératoire avec HTA en DAS » — et changeraient `52ba5b921d0d9c90`. *Options* :
  (A) rester ainsi — l'action est couverte par les tests unitaires et par le redressement ; (B) ajouter les fixtures et
  proposer une nouvelle empreinte, justifiée d'avance au journal, par un chantier dédié. *Recommandation* : B, dans un
  micro-lot séparé, avant le premier tirage réel sous la v2.
- **Q166** — Comment reconnaître « une campagne tirée après le complément ». *Situation* : le garde-fou compare la date
  d'inscription au registre de chaque autre campagne à celle du complément précédent ; à date égale, il compare la date
  d'écriture des fichiers. *Exemple* : C1 redressé le matin du 5 janvier, C2 finalisée l'après-midi du même jour — c'est
  l'heure d'écriture des deux fichiers qui tranche ; si le dossier a été recopié entre-temps sans conserver les dates, le
  garde-fou peut se tromper dans les deux sens. *Options* : (A) garder ce critère ; (B) plus strict : à date égale, s'arrêter
  toujours et demander ; (C) inscrire l'horodatage complet au registre (changement de schéma du registre). *Recommandation* :
  B — un arrêt de trop coûte une question, un arrêt manqué coûte un anti-doublon.
- **Q167** — Liste de travail des verdicts : source, périmètre et nom. *Situation* : le brief demande « le volume dans le
  C1 courant » ; après redressement, le C1 courant ne contient plus les codes en quarantaine. *Exemple* : Z123 (dépistage
  du cancer du sein) compte 0 dans le livrable réparé, mais son volume d'origine est justement ce qu'il faut pour décider
  de le sortir de quarantaine. *Fait* : la liste lit l'archive d'avant redressement ; elle ajoute les codes rencontrés
  absents du référentiel ; le fichier s'appelle `revue_verdicts_z.parquet`, sans nom de campagne (une seconde campagne
  redressée l'écraserait). *Options* : (A) valider ; (B) lire le livrable réparé ; (C) deux jeux de colonnes (avant /
  après) ; et suffixer ou non le nom par la campagne. *Recommandation* : A, avec le suffixe de campagne le jour où une
  seconde campagne est redressée.
- **Q168** — Le rapport du redressement reste un fichier texte. *Situation* : Q162 révisée dit « tous les fichiers en
  parquet » ; les tables le sont, le rapport non. *Exemple* : `rapport_redressement_z_C1.txt` se lit à l'écran comme les
  rapports d'extraction, d'adoption et de finalisation ; ses chiffres sont aussi dans le méta du livrable (yaml).
  *Options* : (A) le garder en texte ; (B) y ajouter une table parquet des comptes (statut × branche × motif).
  *Recommandation* : A.
- **Q169** — Affection d'un bilan préopératoire absente du kit de codage. *Situation* : l'affection du DR est validée
  contre le kit avant d'entrer en DAS ; non admise, elle est remplacée par son ancêtre codable ; sans ancêtre, elle n'est
  pas ajoutée (comptée). *Exemple* : DP Z04802, DR K35.8 non admis en DAS au kit → remplacé par K35 s'il est codable ;
  sinon le scénario devient un bilan préopératoire SANS affection, et le code d'origine n'est plus lisible nulle part dans
  le livrable (pour un requalifié il reste dans `requalif` ; ici non). *Options* : (A) accepter — le cas est compté au
  rapport ; (B) écarter le séjour plutôt que de livrer un bilan amputé de son affection ; (C) garder le code d'origine
  dans une colonne d'audit. *Recommandation* : A tant que le compte « non ajoutés » reste à zéro ou marginal sur le poste
  réel, B sinon.
- **Q170** — Les lignes « retypées » ne sont dans aucun extrait pour l'aval. *Situation* : leur contenu ne change pas,
  seule la classe de typologie change ; elles ne sont donc ni « à refabriquer » ni « à supprimer ». *Exemple* : une
  chimiothérapie Z511 + cancer en CMD 28 passe de « Séances simples » à « Séance chimiothérapie simple adulte » dans
  `scenarios_C1.parquet` ; l'équipe génération, qui travaille en delta, garde l'ancienne classe dans ses propres tables
  tant qu'elle ne recharge pas le livrable entier. *Options* : (A) rien — la table de traçage les liste (statut
  `retype`) ; (B) un troisième extrait « classe à mettre à jour » (identifiant, ancienne classe, nouvelle classe).
  *Recommandation* : B si l'aval stocke la classe, A sinon — à demander à l'équipe génération.

Questions toujours ouvertes des sections précédentes : Q120 à Q128, Q134, Q137.

## 33. Arbitrages du compte rendu §32 (2026-12-28) : Q163 à Q170

Réponses utilisateur du 2026-12-28 aux questions du §32.10. Base de départ : `b746faa` (poussé sur accord du même jour, avec
`82dd8a0`) ; base verte = les passes du §32.9, faites sur cet état exact. Deux arbitrages demandent du code (Q166, Q169),
tous deux dans le seul redressement ; les autres sont consignés.

### 33.1 Arbitrage par arbitrage

| Q | Arbitrage | Ce qui est fait |
|---|---|---|
| Q163 | ACTÉE, option A : bilan préopératoire (Z04802) à DR en Z écarté et compté, jusqu'à la mesure réelle ; si le volume le justifie, option B (le Z du DR passe en DAS) dans un micro-lot, avec la liste des Z admis en DAS validée par le DIM | rien à coder : c'est le comportement livré. Le micro-lot B n'est PAS ouvert (il attend la mesure du poste sécurisé et la liste du DIM). |
| Q164 | arbitrage DIM EN ATTENTE sur le seul Z04880 (la règle D3 ne cite que Z04.800 / 801 / 802 ; « requalifier » reste défendable) | aucun changement. Reste ouverte. |
| Q165 | ACTÉE : micro-lot SÉPARÉ ajoutant des séjours « Z imposé » à la base de test, justification de l'empreinte écrite AVANT la nouvelle valeur (doctrine Q86), à livrer AVANT le premier tirage réel sous la version 2 | pas dans cette section : chantier suivant, section propre (il change l'empreinte canonique des longs). |
| Q166 | ACTÉE : s'arrêter systématiquement le même jour | codé (33.2) |
| Q167 | ACTÉE : la liste de travail lit l'archive ; suffixe par campagne le jour où une seconde campagne est redressée | rien à coder aujourd'hui ; le suffixe reste à faire ce jour-là. |
| Q168 | ACTÉE : écart accepté, le rapport reste un texte ; Q162 visait les tables | rien à coder. |
| Q169 | ACTÉE : accepter tant que marginal, avec une exigence — le code d'origine perdu est compté PAR CODE au rapport et tracé dans la table de traçage ; si le volume réel n'est pas marginal, écarter le séjour | codé (33.3). L'option « écarter » n'est pas codée : elle attend le volume réel. |
| Q170 | SUSPENDUE à la réponse de l'équipe génération (leur chaîne stocke-t-elle la classe DPEC ?) | aucun changement. Reste ouverte. |

### 33.2 Q166 — garde-fou « campagne tirée après » : arrêt systématique le même jour

`etape_redresser_campagne`, garde-fou du complément de registre : le critère devient « date d'inscription de l'autre
campagne ≥ date du complément précédent ». La comparaison des dates d'écriture des fichiers à date égale est SUPPRIMÉE
(elle ne survit pas à une recopie du dossier). Le message dit « LE MÊME JOUR que le complément de ré-inscription précédent,
ou APRÈS lui » et précise que, le même jour, l'ordre ne se devine pas. Conséquence pratique : redresser C1 puis finaliser
une autre campagne le même jour, puis vouloir rejouer le redressement, donne toujours l'arrêt et la question.

### 33.3 Q169 — le code d'origine d'un DAS obligatoire n'est jamais invisible (redressement)

Un DAS obligatoire (l'affection d'un bilan préopératoire Z04802 ; le Z35 d'une obstétrique requalifiée) est validé contre
le kit avant d'entrer dans la liste livrée : replié vers son ancêtre codable, ou non ajouté faute d'ancêtre. Dans les deux
cas le code voulu par la règle n'est plus dans le livrable. Désormais :

- **table de traçage**, deux colonnes de plus : `das_obligatoire_regle` (le code VOULU par la règle, avant validation ;
  il reste lisible même sur une ligne retirée) et `das_obligatoire_sort` (`SORTS_DAS_OBLIGATOIRE` : « imposé tel quel »,
  « replié vers l'ancêtre codable du kit (code d'origine absent du livrable) », « non ajouté : hors kit, sans ancêtre
  codable (code d'origine absent du livrable) ») ; la colonne `das_obligatoire` existante porte toujours le code
  réellement imposé ;
- **comptes** (`comptes_redressement()$codes_origine_perdus`) : par branche × code voulu × code imposé × sort, sur les
  lignes du livrable réparé ;
- **rapport** du redressement, section des contrôles : une ligne par code (« code voulu N390 -> N39 : n ligne(s) —
  replié… »), ou « aucun » ; **méta** du livrable réparé : `arbitrages_2026_12_28$codes_origine_das_obligatoire_absents_du_livrable`.

### 33.4 Empreinte canonique des longs : dit AVANT les passes — elle ne doit PAS changer

Les deux changements sont dans le redressement (garde-fou d'une étape d'exception ; colonnes de sa table de traçage et
lignes de son rapport). Rien ne touche l'extraction, la sélection, le tirage ni l'habillage d'une campagne : l'empreinte
`52ba5b921d0d9c90` doit rester identique. Recettes d'identifiants et `tests/ancien_20260914/` : non touchés.

### 33.5 Écarts et correction

- **Périmètre de Q169** : l'exigence nomme « le rapport » et « la table de traçage », qui n'existent ensemble que dans le
  redressement ; elle est codée là. Pour une campagne NOUVELLE, le rapport de finalisation (section 5d) donne les totaux
  (repliés, non ajoutés) mais pas le détail par code, et il n'y a pas de table de traçage (Q172).
- **Correction du §32.6** : la phrase « ré-inscrit avec un hash qui porte le Z et l'affection » était fausse et est
  corrigée sur place. L'empreinte du jeu de DAS est calculée « au tiré » : elle porte le Z et les DAS d'avant l'ajout de
  l'affection, dans le redressement comme dans une campagne nouvelle. Le code et les tests étaient justes (valeur figée
  `1f1f806bae9b1cfb` = `mdp:Z04802|E785 I10`, l'affection N390 n'y est pas) ; seule la phrase du journal ne l'était pas.
  La conséquence mérite un arbitrage (Q171).

### 33.6 Tests et vérifications

- Helpers (+1) : Q169 — kit de la fixture : tout imposé tel quel, aucun code perdu ; N390 non admis avec ancêtre N39 →
  replié, tracé, compté par code et par branche ; sans ancêtre → non ajouté, `das_obligatoire` vide, tracé, compté.
- SQLite (assertion du garde-fou complétée) : une campagne inscrite le même jour dont le fichier est daté d'AVANT le
  complément arrête quand même, rien n'est réécrit ; message vérifié.

**Passes finales, sur copie figée de l'état final du dépôt (2026-12-28)** :

| Passe | Sans arrow | Avec arrow |
|---|---|---|
| `tests/test_helpers.R` | 457 assertions vertes | 460 assertions vertes |
| `tests/test_chaines_sqlite.R` | 245 assertions vertes | 245 assertions vertes |
| Démo (`creer_base_demo.R`, `lancer_demo.R`) | verte — 2 102 scénarios (255 longs, 1 847 courts), 160 profils, `TOTAL anomalies = 0` | idem |
| Notebooks `01` (`--raz`) et `02` en mode démo | verts | idem |

Par rapport au §32.9 : helpers +1 (456 → 457, 459 → 460) ; SQLite inchangée en nombre (245, une assertion complétée) ;
volumes de la démo inchangés. Empreinte canonique des longs : `52ba5b921d0d9c90` (39 × 38), INCHANGÉE dans les deux modes,
comme dit en 33.4. `tests/ancien_20260914/` intact (`git diff` vide). Copie testée identique au dépôt commité
(comparaison de dossiers vide), journal mis à part (ce tableau).

**Non vérifié** : toujours aucune exécution sur le vrai C1.

### 33.7 Questions (aucune action non autorisée)

- **Q171** — Deux bilans préopératoires qui ne diffèrent que par leur affection sont le même scénario pour l'anti-doublon.
  *Situation* : l'identité d'un scénario Z autonome est (profil, empreinte du Z + des DAS tirés) ; l'affection d'un Z04802
  est ajoutée APRÈS, comme tout DAS obligatoire, et n'entre pas dans l'empreinte. *Exemple* : même profil, mêmes DAS « I10
  E785 », l'un avec une infection urinaire (N390) découverte au bilan, l'autre avec une anémie (D649) : même identité. Au
  redressement de C1 le second est retiré comme « doublon né du redressement » ; dans une campagne future, le second ne
  pourra jamais être tiré. *Options* : (A) garder — règle uniforme « empreinte au tiré », et deux bilans de même profil et
  mêmes DAS restent proches ; (B) faire entrer l'affection dans l'empreinte des seuls Z04802 — plus de scénarios distincts,
  mais une exception à la recette du hash (à décider avant toute inscription réelle sous la v2) ; (C) seulement ne pas
  retirer ces lignes au redressement. *Recommandation* : A, et regarder au rapport du vrai C1 combien de « doublons nés du
  redressement » portent le code Z04802 avant de rouvrir.
- **Q172** — Q169 pour les campagnes nouvelles. *Situation* : l'exigence « compté par code, jamais invisible » est tenue au
  redressement ; à l'habillage d'une campagne nouvelle, la colonne `das_obligatoire` est réécrite avec le code réellement
  imposé (ou vidée), et le rapport de finalisation ne donne que des totaux. *Exemple* : dans C3, un bilan préopératoire
  dont l'affection K358 serait repliée en K35 : le livrable porte K35, le rapport dit « repliés = 1 », K358 n'est écrit
  nulle part. *Options* : (A) rien ; (B) détail par code au rapport de finalisation et au méta du livrable ; (C) B + une
  colonne d'audit `das_obligatoire_regle` dans le livrable (changement de schéma du livrable). *Recommandation* : B.

Restent ouvertes : Q164 (arbitrage DIM sur Z04880), Q170 (réponse de l'équipe génération), Q120 à Q128, Q134, Q137.
Restent à faire, sur arbitrage déjà donné : le micro-lot Q165 (fixtures « Z imposé », avant le premier tirage réel sous la
v2) ; le suffixe de campagne de la liste de travail (Q167, le jour d'une seconde campagne redressée) ; l'option B de Q163
et l'option « écarter » de Q169, conditionnées aux volumes du poste sécurisé.

## 34. Arbitrages du compte rendu §33 (2026-12-29) : Q171, Q172

Réponses utilisateur du 2026-12-29. Base de départ : `5baf665` (poussé sur accord du même jour) ; base verte = les passes
du §33.6, faites sur cet état exact.

### 34.1 Arbitrage par arbitrage

- **Q171 ACTÉE, option A** — règle uniforme : l'affection découverte au cours d'un bilan préopératoire reste HORS de
  l'empreinte du jeu de DAS, comme tout ajout postérieur au tirage (doctrine §28 / Q74 : la diversité du corpus vient des
  jeux de DAS tirés, pas des attributs d'accompagnement). Rien à coder. Le rapport du redressement réel chiffre les
  doublons portant Z04802 (tableau par code Z × statut, motif « doublon né du redressement » à la table de traçage) ;
  réouverture seulement si ce chiffre surprend.
- **Q172 ACTÉE, option B** — campagnes nouvelles : le détail par code au rapport de finalisation, sans colonne nouvelle au
  livrable. Codé (34.2).
- **Rappels de séquence, inchangés** : micro-lot Q165 (séjours « Z imposé » dans la base de test, justification d'empreinte
  écrite avant la valeur) à livrer avant le premier tirage réel sous la v2 — section suivante ; Q164 (Z04880) en attente de
  l'utilisateur ; Q170 (extrait « retypés ») en attente de l'équipe génération.

### 34.2 Q172 — « code voulu X -> devenu Y : n lignes » au rapport de finalisation

`appliquer_das_obligatoire` rendait déjà la table des replis (code voulu, code imposé, effectif) ; elle s'arrêtait à la
console de l'habillage. Elle remonte désormais par le même chemin que les totaux du §32 (Q152) :

- `par_code_das_obligatoire(replis)` : liste nommée « code voulu -> devenu » = lignes, triée par volume (« -> (rien : non
  ajouté) » quand le code n'a pas d'ancêtre codable) ; déposée par `habiller_admin` dans l'environnement `bilan`, portée
  par `bilan_regle_z_habillage`, cumulée entre lots par `cumuler_bilans_regle_z` ;
- rapport de finalisation, section « 5d » : sous la ligne des totaux de chaque branche / population, une ligne par code
  (`lignes_codes_das_obligatoire_regle_z`) ; aucune ligne quand tout est imposé tel quel ;
- méta du livrable (`regle_z_habillage$<branche>$das_obligatoire$par_code`) et fichiers intermédiaires
  (`habille/_regle_z_<pop>.yaml`, méta du tirage des courts) : même détail. Un bilan écrit avant ce lot (sans `par_code`)
  se lit sans erreur.

Pas de colonne nouvelle au livrable : le code voulu d'un DAS obligatoire replié n'est écrit QUE dans ce rapport et ce
méta (agrégé par code, pas par scénario).

### 34.3 Empreinte canonique des longs : dit AVANT les passes — elle ne doit PAS changer

Le lot ajoute un compte au bilan de l'habillage (lu après coup) et des lignes au rapport ; aucune ligne tirée ou habillée
ne change, et la base de test n'a aucun DAS obligatoire hors kit. `52ba5b921d0d9c90` doit rester identique.

### 34.4 Tests et vérifications

Helpers (+1) : Q172 — détail par code, tri, cumul, absence de ligne quand rien n'est replié, lecture d'un bilan ancien,
aucune colonne ajoutée ; l'assertion du §32 sur le contenu de `bilan` est complétée (`par_code`).

**Passes finales, sur copie figée (2026-12-29)** — bibliothèques R de test réinstallées au préalable (purgées pendant la nuit) :

| Passe | Sans arrow | Avec arrow |
|---|---|---|
| `tests/test_helpers.R` | 458 assertions vertes | 461 assertions vertes |
| `tests/test_chaines_sqlite.R` | 245 assertions vertes | 245 assertions vertes |
| Démo (`creer_base_demo.R`, `lancer_demo.R`) | verte — 2 102 scénarios (255 longs, 1 847 courts), 160 profils, `TOTAL anomalies = 0` | idem |
| Notebooks `01` (`--raz`) et `02` en mode démo | verts | idem |

Helpers +1 par rapport au §33.6 ; le reste inchangé. Empreinte canonique des longs : `52ba5b921d0d9c90` (39 × 38),
INCHANGÉE dans les deux modes, comme dit en 34.3. `tests/ancien_20260914/` intact. Seule différence entre la copie testée
et le commit : `RUN.md` (une phrase sur Q172) et ce tableau.

**Non vérifié** : dans la démo comme dans la suite, aucun DAS obligatoire n'est hors kit — les lignes par code ne
s'affichent donc pas de bout en bout ; elles sont prouvées par le test unitaire seulement.

### 34.5 Questions (aucune action non autorisée)

Aucune question nouvelle. Restent ouvertes : Q164, Q170, Q120 à Q128, Q134, Q137.

## 35. Micro-lot Q165 : séjours « Z imposé » dans la base de test

Arbitrage Q165 (acté le 2026-12-28, rappelé le 2026-12-29) : ajouter des séjours « Z imposé » à la base fictive, la
justification de l'empreinte étant écrite AVANT la nouvelle valeur (doctrine Q86, `CLAUDE.md` §3), à livrer avant le
premier tirage réel sous la version 2 du référentiel. Base de départ : `66ecf27` ; base verte = les passes du §34.4.

### 35.1 Ce qui change : quatre cas ajoutés à `FIXTURES_Z`

`demo/generateur_donnees_fictives.R`, à la SUITE des seize cas existants (leurs numéros de séjour ne bougent pas), même
strate (GHM `23M201`, femme, 45 ans, dernier millésime), mêmes DAS fixes, sans consommer d'aléa :

| Cas | DP | DR | Séjours | Attendu de la règle |
|---|---|---|---|---|
| `z_impose_maladie` | Z04801 | G473 (apnée du sommeil) | 8 (4 longs, 4 courts) | conforme : `mdp` = Z04801, `diag2` = G473 — JAMAIS requalifié |
| `z_impose_symptome` | Z04801 | R0683 (ronflements) | 8 | conforme : `mdp` = Z04801, `diag2` = R0683 — le symptôme en `diag2`, exception propre à l'action |
| `z_impose_das` | Z04802 | N390 (infection urinaire) | 8 | Z autonome : `mdp` = Z04802, `diag2` vide, `das_obligatoire` = N390, ajouté aux DAS |
| `z_impose_das_dr_z` | Z04802 | Z950 | 2 | écarté, motif « Z imposé affection en DAS : DR en Z » (Q163, option A) |

Non ajoutés (dit ici) : Z04801 sans DR (un Z autonome comme les trois déjà présents) et Z04801 × Z80 (un double Z admis
comme Z421 × Z853) — ils n'exercent aucune branche de code que la base n'exerce déjà, et chaque cas gardé de plus déplace
davantage la campagne de test. Kit fixture : + Z04801, Z04802, G473, R0683, N390.

Avec le quatrième cas, CHAQUE motif d'écart a de nouveau sa fixture : l'exclusion nommée du test d'extraction (§32.8)
est retirée.

### 35.2 Justification, écrite AVANT toute exécution avec ces séjours (aucune valeur nouvelle n'a été lue)

**Ce qui doit changer, et pourquoi — valeurs DÉDUITES, pas constatées.**

1. *Extraction, millésime 2026* : 26 séjours de plus (3 351 → 3 377) ; écartés 16 → 18 (le motif nouveau : 2, code
   Z04802) ; Z autonomes 16 → 24 ; conformes +16, tous à DP en Z ; requalifiés 24, inchangé.
2. *Catalogue* : 2 profils de plus (`diag2` G473 et R0683) — 1 052 → 1 054 ; le bilan préopératoire rejoint le profil
   sans `diag2` DÉJÀ présent dans la strate (mêmes pivots, mêmes DAS : son poids augmente, il n'y a toujours qu'UN profil
   sans `diag2`). *Tirable courts* : 2 pivots de plus, 170 → 172. *Référence des Z autonomes* : un quatrième code
   (Z04802), 4 séjours par branche — 6 → 8 lignes.
3. *Sélection*. En mode nominal de campagne (`quota_dp_fixe`) : 3 groupes de quota de plus en population adulte (2 DP + 1
   code Z posé). Session « diagnostic » de la suite (mode `quota_dp`, où tous les Z autonomes forment UN seul groupe
   « sans DP ») : 13 → 15 groupes (les deux DP ; le bilan préopératoire rejoint le groupe sans DP) ; quota par groupe =
   `ceiling(120 / 15)` = 8, donc un volume de 15 × 8 = **120** (contre 13 × 10 = 130) ; le budget des courts par ratio
   suit (120). *Correction consignée* : la première rédaction de ce point annonçait 16 groupes et 128 ; le premier essai
   l'a contredite (assertion rouge) — j'avais appliqué à cette session la règle du mode nominal. Le raisonnement est
   corrigé ici, la valeur 120 est déduite de la règle du mode `quota_dp` (`selection_quota_dp`), pas recopiée de l'essai.
4. *Livrables de la suite et de la démo* : des scénarios des trois cas gardés apparaissent ; les volumes de la démo
   changent (non déductibles à la main : ils seront relevés et rapportés comme des constats).
5. *Rejeu de C2 sur registre vierge* (instruction §30) : 10 scénarios de la strate des fixtures au lieu de 7 (un par
   groupe de quota).

**Empreinte canonique de la branche longs (C2, `52ba5b921d0d9c90`, 39 lignes × 38 colonnes) : elle DOIT changer.** Par le
mécanisme 1 du §29.12, et lui seul : des groupes de quota en plus répartissent `NB_CRH_CIBLE` sur davantage de groupes
(moins de variantes par DP), la sélection change de taille, le découpage en chunks se décale, donc le tirage des DAS de
tous les profils change (les graines de tirage dépendent du rang du chunk). Le nombre de colonnes reste 38 (aucune colonne
ajoutée par ce lot) ; le nombre de lignes peut changer. Les scénarios des fixtures eux-mêmes ne devraient pas figurer dans
la branche longs de C2 (leur unique jeu de DAS est épuisé par C1, comme démontré au §30.1) : le changement vient du
déplacement des autres profils.

**Ce qui NE doit PAS changer.** Les recettes `id_v1` / `id_courts_v1` et leurs valeurs de test ; `tests/ancien_20260914/` ;
tout profil, pivot, identifiant et poids HORS de la strate `23M201` ; AUCUNE ligne de code du pipeline (`helpers.R`,
`etapes.R`, `utils.R`, `config.R`, référentiels) — ce lot ne touche que le générateur de la base fictive et les tests.

**Preuves que rien d'autre ne fait bouger l'empreinte.**

- *Contre-épreuve, déjà faite* : le code du pipeline étant strictement celui du §34, la suite entière sur la base SANS les
  quatre cas est exactement la passe du §34.4 — empreinte `52ba5b921d0d9c90`, dans les deux modes. Le seul écart entre
  cette passe et celle de ce lot est donc les 26 séjours ajoutés (`git diff` du commit : générateur et tests seulement).
- *Dans la suite, sans recopier de valeur* : la garde « hors de la strate des fixtures » conserve TELLES QUELLES les quatre
  empreintes figées avant le chantier doctrine kit (catalogue, `id_profil`, tirable courts, identifiants courts) sur les
  1 047 profils et 165 pivots hors strate ; le bras témoin (base privée de tous les `FIXTURES_Z`) reste identique bit à bit
  aux anciens scripts et garde son volume de 120.

La nouvelle valeur n'entre dans la suite qu'après ces preuves, et reste PROPOSÉE : soumise à décision explicite (Q173).

### 35.3 Écarts et points de méthode

- **Le pipeline n'est pas modifié** : `git diff` de ce lot = le générateur de la base fictive (4 cas, 5 codes au kit
  fixture), `tests/test_chaines_sqlite.R`, le journal et la documentation. Aucune ligne de `helpers.R`, `etapes.R`,
  `utils.R`, `config.R` ni des référentiels.
- **Ordre réel des preuves** : la contre-épreuve (passe du §34.4) et le bras témoin (vert au premier essai) précédaient
  la lecture de la nouvelle valeur. La garde « hors de la strate des fixtures » est placée APRÈS l'assertion d'empreinte
  dans le fichier de test : elle n'a pu être constatée verte qu'une fois la valeur proposée inscrite (essai suivant). Elle
  l'est — les quatre empreintes d'avant le chantier doctrine kit sont inchangées sur les 1 047 profils et 165 pivots hors
  strate, sous kit neutre et sous kit réduit.
- **Une déduction erronée, corrigée** (35.2, point 3) : 128 annoncé, 120 réel — la session « diagnostic » est en mode
  `quota_dp`, où les Z autonomes forment un seul groupe.
- **Assertions adaptées parce qu'un cas nouveau existe** (aucune n'est affaiblie) : un scénario peut désormais être À LA
  FOIS Z autonome et porteur d'un DAS obligatoire (bilan préopératoire) ; les assertions d'empreinte du jeu de DAS
  distinguent les trois cas (Z seul : le Z + les DAS ; DAS obligatoire seul : les DAS tirés ; les deux : le Z + les DAS
  tirés — Q171 actée). L'assertion « tout DAS obligatoire vaut Z350 » devient « Z350 pour l'obstétrique requalifiée,
  N390 pour le bilan préopératoire, et rien d'autre ».
- **Fixture du redressement de bout en bout** : l'inverse de l'ancienne règle est complété pour le bilan préopératoire
  avec affection (ancienne règle : `mdp` = Z04802, `diag2` = l'affection). L'aller-retour reste exact : le redressement
  redonne le contenu natif, et le complément de registre porte l'identité native.
- **`CLAUDE.md` §3 n'est PAS modifié** : il cite toujours `52ba5b921d0d9c90` comme valeur validée (Q144). La nouvelle
  valeur est PROPOSÉE ; la mise à jour de `CLAUDE.md` attend la décision (Q173), comme au §29 → §30.
- **Démo** : `demo/creer_base_demo.R` utilise le même générateur ; ses volumes changent (constatés en 35.5, non déduits).

### 35.4 Tests

SQLite, nombre d'assertions inchangé (245), contenu étendu : les trois cas gardés à l'extraction (tuples `mdp` / `diag2` /
`requalif` / `das_obligatoire`) ; comptes exacts du méta d'extraction (18 écartés dont 2 sous le motif nouveau, code
Z04802 ; 24 Z autonomes ; 24 requalifiés) — l'exclusion du motif sans fixture est retirée ; volume de la session
« diagnostic » 120 à quota 8 ; référence des Z autonomes à quatre codes ; de bout en bout sur C1 : bilan préopératoire
(`diag2` vide, N390 dans les DAS, empreinte au tiré), Z imposé standard jamais requalifié, symptôme en `diag2` ; catalogue
1 054 profils, 172 pivots, hors strate inchangé ; C2 sur registre vierge : 10 scénarios de la strate ; projet « kit
réduit » : quatre codes Z posés. Helpers : inchangée.

### 35.5 Vérifications

Passes finales, sur copie figée de l'état commité (2026-12-29 ; comparaison de dossiers vide, journal mis à part) :

| Passe | Sans arrow | Avec arrow |
|---|---|---|
| `tests/test_helpers.R` | 458 assertions vertes | 461 assertions vertes |
| `tests/test_chaines_sqlite.R` | 245 assertions vertes | 245 assertions vertes |
| Démo (`creer_base_demo.R`, `lancer_demo.R`) | verte — 2 110 scénarios (246 longs, 1 864 courts), 164 profils, 13 DP, `TOTAL anomalies = 0` | idem |
| Notebooks `01` (`--raz`) et `02` en mode démo | verts | idem |

- **Déductions du 35.2 confirmées** : extraction 2026 = 3 377 séjours (3 351 + 26), 24 Z autonomes, 24 requalifiés, 18
  écartés, 463 conformes à DP en Z (447 + 16) ; catalogue 1 054 profils, tirable 172 pivots ; session « diagnostic » 120 à
  quota 8 (après correction du raisonnement) ; C2 sur registre vierge : 10 scénarios de la strate des fixtures, 0 sous
  registre.
- **Constats (non déduits)** : démo 2 102 → 2 110 scénarios (longs 255 → 246, courts 1 847 → 1 864), 160 → 164 profils,
  11 → 13 DP ; le rapport de la démo affiche désormais des DAS obligatoires chez les longs adultes (2 lignes) et 4 « DP
  vides (Z autonomes) ». C2 de la suite : 40 lignes au lieu de 39.
- **Empreinte canonique des longs** : `8c631f0de499f7dc` (40 lignes × 38 colonnes), identique avec et sans arrow —
  changée, comme dit en 35.2 ; valeur PROPOSÉE (Q173). Recettes `id_v1` / `id_courts_v1` et leurs valeurs de test :
  intactes. `tests/ancien_20260914/` : intact (`git diff` vide). Empreintes hors strate d'avant le chantier doctrine kit :
  inchangées.

**Non vérifié** : Z04801 sans DR, Z04801 × Z80, Z04800 et Z015 ne sont pas dans la base de test (tests unitaires
seulement) ; aucun séjour de CMD 28 n'y est non plus (la classe « Séance polysomno » reste prouvée par les tests
unitaires).

### 35.6 Questions (aucune action non autorisée)

- **Q173** — Empreinte canonique de la branche longs : nouvelle valeur PROPOSÉE `8c631f0de499f7dc` (40 lignes × 38
  colonnes), à la place de `52ba5b921d0d9c90` (39 × 38). *Situation* : l'ajout de séjours « Z imposé » à la base de test
  (Q165 actée) déplace la campagne de test, donc sa signature figée ; la justification est au 35.2, écrite avant la
  valeur. *Exemple* : trois groupes de quota de plus en population adulte (apnée du sommeil, ronflements, bilan
  préopératoire) — la campagne C2 de test garde 40 scénarios longs au lieu de 39, et aucune ligne de code du pipeline n'a
  changé. *Options* : (A) valider — `CLAUDE.md` §3 est alors mis à jour avec la nouvelle valeur (l'ancienne citée comme
  précédente), comme pour Q144 ; (B) refuser — les quatre cas sont retirés de la base de test et l'action « Z imposé »
  redevient couverte par les seuls tests unitaires. *Recommandation* : A.

Restent ouvertes : Q164 (Z04880, arbitrage utilisateur), Q170 (équipe génération), Q120 à Q128, Q134, Q137.

## 36. Arbitrage du compte rendu §35 (2026-12-30) : Q173 validée

- **Q173 VALIDÉE** (réponse utilisateur du 2026-12-30) — nouvelle empreinte canonique de la branche longs
  `8c631f0de499f7dc` (40 lignes × 38 colonnes) acceptée : « la justification écrite avant la valeur et la cohérence des
  effectifs (trois groupes de quota de plus, 40 longs) sont conformes à la doctrine ».
- **Fait** : `CLAUDE.md` §3 mis à jour — la nouvelle valeur, sa référence (Q173, §35 et §36), et les deux valeurs
  précédentes citées comme telles (`52ba5b921d0d9c90`, Q144 ; `a54029641743361a`).
- **Non modifié** : `tests/test_chaines_sqlite.R` — la valeur figée y est déjà `8c631f0de499f7dc` ; le libellé de
  l'assertion dit encore « PROPOSÉE, Q173 ». Le corriger demanderait de rejouer les passes pour un mot : laissé au prochain
  chantier qui touche ce fichier. Aucun code, aucun test, aucun référentiel modifié par cette section : les passes du
  §35.5 valent pour l'état commité (seuls `CLAUDE.md` et ce journal diffèrent).
- **Push** : accord donné dans la même réponse pour les commits `66ecf27` (§34) et `5249775` (§35), après mise à jour de
  `CLAUDE.md` et commit.

Questions : aucune nouvelle. Restent ouvertes : Q164 (Z04880), Q170 (équipe génération), Q120 à Q128, Q134, Q137.
