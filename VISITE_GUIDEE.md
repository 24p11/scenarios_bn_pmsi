# Visite guidée du pipeline scenarios_bn_pmsi (v8)

Document d'orientation : *où* se trouve chaque chose, et surtout *pourquoi*
elle est construite ainsi. Les renvois sont de la forme
`fichier :: fonction`. Le journal (`MODIFICATIONS_V8.md`) reste la référence
exhaustive des modifications ; ce document est le récit qui les relie.

---

## 1. Les deux mondes, et le contrat entre eux

Tout le pipeline repose sur une frontière posée très tôt et jamais franchie :

- **Le monde EXTRACTION** a besoin de la base nationale. La connexion est
  ouverte à un seul endroit : le début d'`extraction.R`.
  Ce monde ne produit que des **fichiers de comptes agrégés** (parquet) —
  jamais de données au niveau du séjour sur le disque. Les tables au niveau
  séjour (`prep_data_<an>`…) vivent en tables temporaires dans la base : elles
  disparaissent quand on se déconnecte et sont recréées à la demande.
- **Le monde AVAL** (sélection, tirage des DAS, habillage, finalisation,
  registre) n'ouvre **jamais** de connexion. Il ne lit que les parquets
  produits par l'extraction. C'est vérifié par un test qui coupe la connexion
  avant la phase de tirage pour prouver qu'elle ne sert plus.

Le « contrat » entre les deux mondes, c'est le contenu des magasins partagés
`10_references/` et `20_catalogue/` : les dix tables de référence, le catalogue.
Tous ces fichiers sont des comptes agrégés, seuillés ou massifs — c'est aussi ce
qui permettrait un jour de faire tourner l'aval en dehors de la plateforme.

## 2. Les fichiers et leur rôle (une phrase chacun)

| Fichier | Rôle |
|---|---|
| `config.R` | Tous les paramètres ; bloc PROFIL (diagnostic / production), surcharge par fichier externe, vérifications de cohérence. |
| `helpers.R` | Les fonctions « pures » (calcul seul, pas d'accès base), testables sur ordinateur — sections A à G, voir §4. |
| `etapes.R` | Le cœur : les requêtes base recopiées des v7 + les fonctions d'étape (`etape_...`) + le tableau de bord `etat_pipeline()`. |
| `extraction.R` | Lanceur du monde extraction (46 lignes : config, chargements, connexion, 4 appels d'étapes). |
| `tirage.R` | Lanceur du monde aval (32 lignes, aucune connexion). |
| `utils.R`, `referentiels.R`, `exclusions.R` | Héritage v7 toujours chargé (opérateur `%+%`, codes diabète, listes d'exclusion). |
| `01_preparation_donnees.Rmd` | Parcours « préparer les données » (rare : installation, extension du périmètre, régénération demandée par un garde-fou ; avec base). |
| `02_campagne.Rmd` | Parcours « produire une campagne » (le cycle courant ; sans base ; aucun chunk optionnel). |
| `03_outils_maintenance.Rmd` | Les outils d'exception (réorganisation, adoption, rétro-inscription, palier, oubli d'une campagne…), tous en `eval=FALSE`, table « symptôme → chunk » en tête. |
| `RUN.md` | La référence texte des trois parcours + les tables de référence (étapes, arborescence, règles de cache). |
| `MODIFICATIONS_V8.md` | Le journal : d'où vient chaque bloc de code, chaque écart autorisé, les questions Q1…Q40 (les cas limites déjà tranchés). |
| `referentiels/*.yaml` | La doctrine externalisée : codes diabète, exclusions de paires, typologie des séjours. |
| `referentiels/z_sans_dr.csv`, `symptomes_hors_r.csv`, `z_admis_en_dr.csv`, `symptomes_maladie_valide.csv` | La doctrine des codes Z en position de diagnostic principal (que faire d'un DP en Z : exiger un DR, l'admettre seul, requalifier, écarter), la liste des symptômes hors chapitre XVIII, celle des Z admis en DR (doubles Z) et l'exception « symptôme valant maladie » (R52.1). Verdicts et listes arbitrés par le médecin DIM, jamais dans le code ; à lire d'abord : [referentiels/z_sans_dr.md](referentiels/z_sans_dr.md) (origine des verdicts, sens de chaque action, mise à jour). La règle est appliquée à l'EXTRACTION (`appliquer_regle_z`, fin de `prep_data`) par une fonction unique (`construire_mdp_diag2`) ; version déclarée + empreinte de contenu des quatre fichiers = clé `doctrine_z` des quatre magasins partagés (un CSV modifié impose la régénération). Journal §29. |
| `tests/test_helpers.R` | ~300 vérifications des fonctions pures. |
| `tests/test_chaines_sqlite.R` | ~140 vérifications : les scripts réels exécutés sur une fausse base SQLite (avec un faux paquet `pRatihque`), y compris sessions coupées et campagnes C1/C2. |
| `demo/` | Le mode démo hors plateforme : générateur de données fictives et faux paquet `pRatihque` (source unique, aussi utilisés par les tests), base SQLite, lanceur du pipeline complet ; `demo/README.md`. |

## 3. Le flux de données de bout en bout

```
BASE NATIONALE (vues PMSI .fixe / .um / .diag / .rgp)
   │  etape_prep_data()          [etapes.R :: prep_data]
   ▼
prep_data_<an>   table TEMPORAIRE en base — UNE ligne par séjour,
   │             unité la plus « prioritaire » retenue (réa d'abord),
   │             indicateurs diabète / HTA
   │
   ├── etape_refs() ───────────► 10_references/ref_*.parquet + _meta.yaml   [partagé] (§5b)
   │                              30_courts/ref_pivots_courts.parquet + _meta.yaml  LE TIRABLE COURTS [partagé]
   │
   │  etape_partiels_longs()     [prep_scenarios2 : pour chaque séjour long,
   ▼                              les 2 DAS les plus sévères = la « graine »]
00_partiels/catalogue_partiel_<etbs>_<an>.parquet + _meta.yaml            [partagé]
   │             un fichier de comptes par (établissements × année) :
   │             c'est à la fois une sauvegarde de reprise et un cache
   │
   │  etape_catalogue(ans, etbs) [agrégation en 2 temps + conversion E669
   ▼                              + seuil de confidentialité > 10 ; sauté si le magasin est à jour]
20_catalogue/catalogue_longs_seuil.parquet   21,6 M de lignes : 12 pivots × graine × poids
   │  etape_repartitionner_catalogue()  [+ lettre du DP, DPEC/TPEC, id_profil]
   ▼
20_catalogue/catalogue_longs_seuil/part_<lettre>.parquet + _meta.yaml    LE RÉFÉRENTIEL PERMANENT [partagé]
   │  etape_selection_longs()    [quota par DP, k lignes, variantes ;
   ▼                              plafonds de classe ; registre]
<profil>/40_campagnes/<C>/selection/<population>/  (+ _meta.yaml : le contrat du tirage)
   │  etape_tirage_courts()      [COURTS DE LA CAMPAGNE : budget = ratio × volume longs,
   ▼                              variantes nouvelles par pivot, registre]
<profil>/40_campagnes/<C>/chunks_courts/ + habille/courts/scenarios_courts.parquet
   │  etape_tirage_das_longs()   [ajout des DAS de complétion, par paquets]
   ▼
<profil>/40_campagnes/<C>/chunks/<population>/longs_chunk_XXXX.parquet  (reprise fichier par fichier)
   │  etape_habillage_longs()    [modes d'entrée/sortie et durée, depuis le parquet
   ▼                              ref_v_admin_longs — 6 clés, repli hiérarchique, jamais de NA]
   │  etape_finalisation()       [contrôles, rapport, échantillon de revue ;
   ▼                              courts DE LA campagne relus depuis 40_campagnes/<C>/]
<profil>/60_export_final/scenarios_<C>.parquet + scenarios_<C>_meta.yaml   UN LIVRABLE PAR CAMPAGNE
   +  <profil>/50_registre/registre_tirages/registre_<C>.parquet   (deux branches : long / court)
```

La branche **séjours courts** a le **même statut** que les longs dans le corpus
(décision actée : leur traitement diffère — saturation des DAS sous-codés en
routine — pas leur rôle). **Les pivots courts sont le catalogue des courts** :
`30_courts/ref_pivots_courts.parquet` (seuil appliqué en base, cumul des années
`ANS_COURTS`) est le *tirable*, magasin partagé ; chaque campagne y puise son
tirage — `etape_tirage_courts()` : budget = `RATIO_COURTS` × volume longs attendu
(ratio provisoire 1.0) ou `NB_CRH_CIBLE_COURTS`, réparti sur les pivots au poids,
nombre de pathologies chroniques tiré dans la distribution observée chez les
séjours longs (§5b), variantes numérotées par pivot après celles déjà au
registre (recyclage = variantes nouvelles, aucun re-tirage) → typologie →
habillage → `40_campagnes/<C>/habille/courts/scenarios_courts.parquet`, embarqué
dans le livrable de la campagne et inscrit au registre (branche `court`).

### Les objets intermédiaires (ce que chaque étape laisse derrière elle)

| Objet | Produit par | Ce que c'est | Consommé par |
|---|---|---|---|
| `prep_data_<an>` (table temporaire) | `etape_prep_data` | une ligne par séjour : unité prioritaire, DP, GHM, âge, indicateurs diabète / HTA, modes. Doctrine UHCD (Q87 actée, décision inter-projets) : seuls les séjours ENTIÈREMENT en UHCD sont typés « UHCD » (le patient resté aux urgences) ; un multi-RUM passé par l'UHCD puis hospitalisé est typé par son unité d'hospitalisation (il aura un CRH de service) — c'est le critère de la règle de substitution aval | refs, partiels, photographies admin |
| `00_partiels/catalogue_partiel_<etbs>_<an>.parquet` | `etape_partiels_longs` | les **comptes** par profil × graine d'UNE catégorie d'établissements × UNE année, codes bruts | catalogue |
| `20_catalogue/catalogue_longs_seuil/` | `etape_catalogue` puis `etape_repartitionner_catalogue` | le catalogue des longs : **concaténation** des partiels du périmètre, puis **fusion** (ré-agrégation des comptes des mêmes profils entre années et catégories, conversion E669 avant, seuil de confidentialité après — voir §5a) ; parts par lettre du DP, typologie, `id_profil` | sélection, rétro-inscription |
| `30_courts/ref_pivots_courts.parquet` | `etape_refs` | le catalogue des courts : les pivots (6 clés) et leur effectif, cumul de `ANS_COURTS`, seuil en base | tirage courts de chaque campagne |
| `10_references/ref_*.parquet` | `etape_refs` | les dix tables de référence moins le tirable (§5b) ; `ref_v_admin_longs` sans `nbda` ; `ref_v_admin_courts` avec `type_unite` (§5e) | tirage, habillage |
| `40_campagnes/<C>/selection/` | `etape_selection_longs` | le contrat du tirage : lignes retenues, variantes attendues, origine (vierge / recyclée) | tirage des DAS, registre |
| `40_campagnes/<C>/chunks/`, `chunks_courts/` | tirages | les scénarios (DAS complets) par paquets, reprise fichier par fichier | habillage, registre |
| `40_campagnes/<C>/habille/` | `etape_habillage_longs`, `etape_tirage_courts` | les lignes habillées (modes, durée, `repli_admin`) | finalisation |
| `60_export_final/scenarios_<C>.parquet` | `etape_finalisation`, `etape_adopter_campagne` | LE livrable de la campagne, deux branches, union de schémas | livraison, revue |
| `50_registre/registre_<C>.parquet` | finalisation, rétro-inscription, adoption | la mémoire : un scénario par ligne, deux branches | sélection et tirage courts des campagnes suivantes |
| `60_export_final/scenarios_<C>_avant_redressement_z.parquet`, `tracage_redressement_z_<C>.parquet`, `scenarios_<C>_comp.parquet`, `retraits_<C>.parquet`, `revue_verdicts_z.parquet` (chacun avec son `_meta.yaml`), `50_registre/registre_<C>_redressement_z.parquet` | `etape_redresser_campagne` (la revue seule : `etape_revue_verdicts_z`) | redressement d'une campagne d'ancienne génération sous la nouvelle nomenclature Z (§31) : archive (audit seulement), table de traçage (document maître), extraits à refabriquer / à supprimer, complément de registre (nouvelle identité des scénarios Z) | aval (génération en delta), campagnes suivantes (anti-doublon) |

### Où vit quoi : la carte des dossiers

L'arborescence est calquée sur les étapes, avec une doctrine simple : **est
partagé tout objet qui ne dépend que de paramètres, pas du profil** ; chaque
magasin partagé porte un `_meta.yaml` avec les paramètres qui le définissent,
vérifié à chaque chargement (écart ⇒ arrêt qui nomme les clés et les issues :
régénérer avec un drapeau `FORCER_*` — le magasin sert tous les profils — ou
détourner son chemin pour ce profil, soupape prévue mais non utilisée).

- **Partagé** — `00_partiels/` (cache d'extraction), `10_references/` (les dix
  `ref_*`), `20_catalogue/` (le catalogue en parts, avec son méta : périmètre,
  seuil, conversion, versions de typologie et de recette d'identifiant),
  `30_courts/` (le TIRABLE courts : les pivots + leur méta ; et le corpus courts
  historique, adopté en C1), `90_diagnostics/` (apports, recouvrement ; mémoire
  par profil).
- **Par profil** (`production/`, `diagnostic/`) — `40_campagnes/<C>/` (sélection,
  paquets longs et courts, habillé : transitoires, un dossier par campagne),
  `50_registre/` (le registre, deux branches, jamais vidé ; en pratique
  production seule), `60_export_final/` (un livrable par campagne :
  `scenarios_<C>.parquet` + méta, rapport, revue, top 30).

Règle de nommage : nom stable, date dans le méta. Aucun fichier daté, aucune
migration entre profils : deux profils travaillent sur le même répertoire et se
partagent les magasins.

## 4. `helpers.R` : les sections A→G racontent l'histoire du projet

Les sections sont chronologiques — chacune correspond à un chantier. Voici ce
que fait chacune, étape par étape.

### A. Les helpers de tirage (le cœur historique)

- `sample_das_court` / `sample_das_long` : le tirage au sort des DAS. Pour un
  scénario donné, on regarde la table de référence de sa strate (même DP,
  sexe, classe d'âge…), et on tire des codes au hasard, chaque code ayant une
  probabilité proportionnelle à sa fréquence réelle dans la base.
- `tirer_nb_chroniques` : combien de pathologies chroniques donner à un
  séjour court ? On tire ce nombre dans la distribution observée chez les
  patients de même âge et sexe hospitalisés **longtemps** (là où le codage
  est complet), zéros compris.
- `dedup_categorie` : après tirage, on ne garde qu'un code par catégorie de
  3 caractères (pas deux variantes d'insuffisance cardiaque), plus quelques
  exclusions explicites listées dans un fichier yaml.
- Le rétro-codage diabète : dans les tables de référence, tous les codes
  diabète sont repliés en trois « néo-codes » (E10, E11 insulinotraité, E11
  non insulinotraité) pour que le diabète compte comme UNE maladie. Quand un
  néo-code est tiré, on le re-déplie en codes réels : le chiffre de
  complication est tiré dans une table où les « sans complication » (.9) ont
  été volontairement pénalisés.

### B. Industrialisation (paquets, reprise, plan de travail)

Cette section répond à un problème simple : les calculs durent des heures et
la plateforme peut planter — il ne faut jamais perdre le travail déjà fait.

- `pmap_chunks` : découpe un gros tirage en **paquets** (« chunks »). Chaque
  paquet est calculé puis immédiatement sauvegardé dans son propre fichier
  parquet. À la relance, les fichiers déjà présents sont **sautés** : on ne
  refait que ce qui manque. Trois précautions rendent ça sûr :
  1. *Un tirage aléatoire propre à chaque paquet* (graine = SEED + numéro du
     paquet) : une exécution interrompue puis reprise donne exactement le
     même résultat qu'une exécution d'une traite, au caractère près.
  2. *Un fichier compagnon* (`..._chunks_meta.yaml`, posé à côté des paquets)
     mémorise le découpage : nombre de lignes, taille des paquets, graine. À
     la reprise, si ces valeurs ne correspondent plus (par exemple parce
     qu'on a changé le budget), le programme **s'arrête** en l'expliquant —
     car le paquet n°12 de l'ancien découpage ne contient pas les mêmes
     lignes que le n°12 du nouveau, et les mélanger fausserait tout sans
     bruit.
  3. *Une écriture en deux temps* (fichier `.tmp` puis renommage) : un
     plantage en pleine écriture ne peut pas laisser un paquet à moitié plein
     qui serait pris pour complet.
  Le paramètre `chunk_range = c(i, j)` permet de ne traiter qu'une plage de
  paquets : c'est ce qui autorise le **parallélisme** — plusieurs sessions R,
  chacune sur sa plage, écrivant dans le même dossier.
- `taille_chunk` : la taille des paquets n'est plus fixe, elle se calcule à
  partir du volume à traiter, avec une règle simple : jamais plus de 50
  paquets (`NB_CHUNKS_MAX`), jamais de paquets minuscules.
- La *résolution des besoins* (début de l'extraction) : le script commence
  par dresser le **plan** de ce qui manque — quels fichiers de comptes
  partiels, quelles tables de référence — et n'exécute que ça. Comme les
  tables temporaires en base meurent entre deux sessions, seules les années
  dont on a réellement besoin sont re-préparées. Quand tout est déjà là, le
  script l'annonce et ne lance aucune requête.
- Le *recouvrement* : compare deux fichiers de comptes partiels (par exemple
  CHR/U 2024 et 2025) et répond à la question « qu'apporte une année de
  plus ? » — pourcentage de combinaisons déjà vues, nombre de DP nouveaux.
  C'est l'outil de décision du périmètre (combien d'années, quels
  établissements).
- `memoire_session` : liste les objets présents en mémoire, du plus gros au
  plus petit, dans tous les recoins du programme — pour trouver le coupable
  quand la RAM monte.

### C. Conversion E669 → E660 (une doctrine de codage)

Position de doctrine : dans la base nationale, les codes E669x (obésité
« sans précision ») sont des erreurs de codage — en France, avec un dossier
complet, on connaît la cause. Ils sont donc convertis en E660x (« dus à un
excès calorique »).

- `convertir_e669` : le cas simple. Un E669 **avec** classe d'IMC garde sa
  classe : E6692 devient E6602. Aucun tirage, aucune perte d'information.
- `repartir_e669_nu` : le cas difficile. Un E669 **nu** (sans classe d'IMC,
  fréquent dans les vieux millésimes) ne dit pas quelle classe donner. On ne
  l'invente pas : on **répartit ses effectifs** proportionnellement à la
  distribution des classes réellement observées, en cascade — d'abord la
  distribution de sa strate (âge × sexe) ; si la strate n'a aucun E660x
  observé, la distribution nationale toutes strates ; en tout dernier
  recours, la classe la plus basse (E6600). La répartition utilise la
  méthode des « plus forts restes » : un arrondi qui garantit que la somme
  des effectifs est conservée exactement.
- Où et quand : la conversion se fait **après** le rapatriement des données
  en R — les requêtes base ne sont jamais modifiées, et les fichiers de
  comptes partiels restent stockés en codes bruts (le cache reste valable,
  on peut activer ou désactiver la conversion sans tout recalculer). L'ordre
  est impératif : **convertir → re-sommer → appliquer le seuil**. Ainsi deux
  profils identiques à l'orthographe E669/E660 près fusionnent et comptent
  ensemble face au seuil de confidentialité — deux profils à 7 et 6 séjours,
  éliminés séparément, passent ensemble à 13.

### D. Mémoire 15 GiB (tenir dans la limite de la plateforme)

La plateforme limite la mémoire à 15 GiB. Deux points du code dépassaient ;
cette section contient les remèdes.

- Le premier coupable était `prep_scenarios2` : il rapatriait en R **toutes**
  les lignes séjour × DAS d'une année (des millions) pour ne garder au final
  que 2 DAS par séjour. Le remède : le tri et la sélection des 2 meilleurs
  DAS sont désormais faits **dans la base** (fenêtres SQL, les mêmes que
  celles de `prep_data`), et seules 2 lignes étroites par séjour reviennent
  en R. `collapse_graine` fait ensuite l'assemblage « das1 das2 » avec une
  astuce vectorielle (un seul appariement d'ensemble au lieu d'un collage
  par séjour) — rapide et économe.
- `agreger_partiels` : additionne la pile des fichiers de comptes partiels.
  Deux chemins pour le même résultat : le chemin **arrow** (production — le
  moteur arrow lit et agrège les fichiers avec une mémoire bornée, seul le
  résultat final entre en R) et un chemin **incrémental** en R pur (les
  fichiers lus un par un, le cumul tenu au fil de l'eau) utilisé par les
  tests et comme référence. Le bon chemin est choisi automatiquement.
- `mesurer_memoire` : après chaque rapatriement important, note la taille de
  l'objet et le pic mémoire dans `diagnostic_memoire.csv`, avec un
  avertissement au-dessus de 10 Go. C'est l'instrument de calibration : il
  dit si une étape s'approche de la limite avant qu'elle ne la crève.
- La discipline associée, documentée dans RUN.md : **Restart R avant chaque
  étape lourde**. R ne rend presque jamais la mémoire au système ; l'état
  utile étant sur disque, redémarrer ne coûte rien et repart avec les
  15 GiB entiers.

### E. Aval production (du catalogue au tirage de masse)

- `typologie_sejour` : classe chaque séjour dans la typologie STREAM
  (DPEC, le détail : « Accouchement normal mère », « Chirurgie adultes
  > 3 nuits »… ; TPEC, le regroupement : Médecine, Chirurgie, Obstétrique…).
  C'est la traduction fidèle du code Python de STREAM, avec une propriété à
  connaître absolument : **l'ordre des conditions fait la priorité**. Un
  séjour qui correspond à plusieurs règles reçoit la PREMIÈRE — les cas
  particuliers (greffes, obstétrique, néonatalogie, séances) sont testés
  avant le tout-venant médecine/chirurgie, sinon ils seraient avalés par
  lui. Pour le catalogue des longs, la durée est fixée à 3 (tous les séjours
  y font plus de 3 nuits par construction).
- `lire_catalogue` : le **lecteur unique** du catalogue. Depuis le
  découpage en parts par lettre de DP, plus personne ne charge le catalogue
  entier par accident : toute lecture passe par cette fonction, qui permet
  de ne demander que certaines lettres et certaines colonnes. (Un
  chargement direct du fichier de 21,6 M de lignes, c'est plusieurs Go d'un
  coup — l'accident est déjà arrivé.)
- La sélection `quota_dp_fixe` : décrite en détail au §5c.
- `indexer_ref_das` / `indexer_ref_chronique` : le remède au problème de vitesse du tirage. Avant, chaque
  scénario refiltrait la table de référence entière (des millions de
  lignes) pour trouver sa strate — quelques millisecondes × des millions de
  scénarios = des jours perdus. Désormais la table est découpée **une seule
  fois**, au démarrage, en une liste nommée par strate ; chaque scénario
  fait un accès direct par sa clé, sans parcourir la table. Résultat prouvé
  strictement identique (même graine aléatoire → mêmes tirages), vitesse
  multipliée par 50 à 100.

### F. Finitions exploitation (leçons des premières exécutions réelles)

- La migration entre profils (historique) : le catalogue avait été produit en
  profil « diagnostic » et la session de production le cherchait ailleurs.
  D'où, à l'époque, une aide de localisation et la « condition Q13 » (six
  paramètres identiques pour copier les références : l'année de référence, les
  trois seuils, les deux paramètres de la conversion E669). Depuis le chantier
  « arborescence par étapes », la migration est retirée : les magasins sont
  partagés entre profils et la condition Q13 est devenue `verifier_magasin`,
  la garde générale des magasins (§3, carte des dossiers).
- Les messages « actionnables » : une erreur du type « catalogue absent »
  indique désormais le dossier exactement cherché, les endroits où un
  catalogue a été trouvé, et les options dans l'ordre du moins coûteux
  (copier) au plus coûteux (relancer l'extraction). Le principe général :
  un message d'erreur doit dire quoi faire, pas seulement ce qui manque.

### G. Campagnes (la mémoire entre les tirages successifs)

Le corpus se construit par campagnes de quelques centaines de milliers de
scénarios. Cette section donne au pipeline une mémoire de ce qui a déjà
servi.

- `id_profil_de` : donne à chaque ligne du catalogue un **identifiant
  stable**. La recette (baptisée `id_v1` et FIGÉE — la changer invaliderait
  toute la comptabilité) : concaténer les 12 pivots puis la graine, dans un
  ordre fixe, avec un séparateur invisible ; calculer l'empreinte sha256 de
  cette chaîne ; garder les 16 premiers caractères. Propriétés qui comptent :
  le même contenu donne le même identifiant, partout, pour toujours, quel
  que soit l'ordre des lignes du fichier — on peut donc **recalculer** les
  identifiants sur n'importe quel fichier ancien. Un test contient la valeur
  attendue en dur : si quelqu'un modifie la recette par mégarde, le test
  casse immédiatement.
- `hash_das_de` : l'empreinte du **jeu de DAS complet réellement tiré**
  (graine + complétions + codes de doctrine), les codes étant triés avant le
  calcul pour que l'ordre ne compte pas. Deux scénarios portant les mêmes
  codes ont la même empreinte — c'est l'outil de détection des doublons.
  **Doctrine « livrable au kit, hash au tiré »** : `hash_das` porte sur les DAS
  *tels que tirés*, et c'est cette valeur qui est inscrite au registre. Quand
  l'adoption d'un corpus historique nettoie la liste livrée (mot « NA »
  retiré, DAS hors kit repliés vers leur ancêtre codable, §5f), `hash_das`
  n'est PAS recalculé : sur un livrable adopté, recalculer l'empreinte depuis
  `diagnostic_associes` peut donc donner une autre valeur — c'est voulu, la
  compatibilité du registre prime. Pour les campagnes nouvelles, tirées au
  kit, les deux coïncident.
- Le **registre** (`registre_tirages/`) : un fichier parquet par campagne,
  listant chaque scénario produit (identifiant de profil, numéro de
  variante, empreinte du jeu de DAS, campagne, population, DP, classe DPEC).
  Règle stricte : **on ne fait qu'ajouter, jamais réécrire** — tenter de
  réécrire un fichier de campagne avec un contenu différent provoque un
  arrêt. `lire_registre` fournit les agrégats utiles : pour chaque profil,
  le plus grand numéro de variante déjà utilisé et les empreintes déjà
  produites ; par DP et par classe, la consommation cumulée.
- La sélection **sous registre**, en deux temps : (1) *la fraîcheur
  d'abord* — les lignes du DP sont tirées parmi celles jamais utilisées
  (leur identifiant est absent du registre) ; (2) si le DP n'a plus assez de
  lignes vierges, le *recyclage à variantes nouvelles* — on reprend des
  lignes déjà utilisées, mais la numérotation des variantes reprend après le
  dernier numéro du registre, et les jeux de DAS déjà enregistrés pour ce
  profil sont écartés (via leur empreinte). Un DP épuisé reste ainsi présent
  à chaque campagne, avec des scénarios réellement nouveaux. Chaque campagne
  a sa graine aléatoire propre, dérivée de (SEED, nom de campagne).
- `etape_retro_inscrire` : reconstruit le registre d'une campagne tirée
  AVANT l'existence du registre — possible précisément parce que les
  identifiants se recalculent sur les fichiers.

### H. Notebook campagnes, config locale (leçons des premières campagnes réelles)

Quatre défauts d'exploitation et leurs remèdes : le corpus final était nommé par
date (deux campagnes le même jour s'écrasaient) → nommé par campagne, avec un
`_meta.yaml` et un garde-fou (`verifier_dossier_final`) ; les fichiers datés
cassaient la relecture un autre jour → une résolution du plus récent, elle-même
retirée ensuite au profit de la règle « nom stable, date dans le méta » (§3) ; le chunk de palier pouvait tirer par inadvertance → `palier_actif()`
et une bannière qui affiche campagne, budget effectif et surcharge active ; une
campagne déjà inscrite pouvait être resélectionnée → `statut_campagne_registre`,
affiché en session ; une campagne inscrite est close : sa sélection présente est
relue (relancer la même commande reste sûr), toute autre situation s'arrête avant
calcul, et jamais de re-tirage. Enfin les chemins personnels ont
quitté le code versionné : `config_locale.R` (ignoré par git) ou la variable
d'environnement, sinon arrêt explicite. Les séjours courts reçoivent leurs
identifiants (recette `id_courts_v1`, préfixe `k`, hors alphabet hexadécimal :
aucun identifiant long ne peut commencer ainsi), sans registre.

Trois niveaux de paramètres, strictement séparés : `config.R` porte la doctrine
et les défauts (versionné, sans chemin personnel ni valeur « courante ») ;
`config_locale.R` porte le poste (racine, `PATH_RESULTS`, `pschema` ; une ligne
par clé dans `config_locale.exemple.R`) ; la décision d'exploitation d'une
campagne (identifiant, budget, k, registre) s'écrit dans `campagne.R` depuis le
chunk `ouvrir_campagne` de `02_campagne.Rmd`, activé par `SCENARIOS_PMSI_SURCHARGE`,
exactement comme `palier.R` — les deux sont exclusifs, et le chunk `session`
affiche la source de chaque paramètre à côté de sa valeur effective.

Correctifs post-contrôle : un notebook appelait directement un dataset arrow,
ce qui échoue sous le repli mock (arrow partiel) — d'où `lire_corpus_final`,
lecteur unique du corpus final à repli comme `lire_catalogue` et `lire_registre`,
et une CI qui exécute tout aussi **sans** arrow. Les chunks de lecture passent par
`lire_si_present` (fichier absent = message « produit par telle étape », jamais
une erreur R brute). Le palier ne peut plus écrire au registre (imposé dans
`palier.R`, refusé par `etape_registre_campagne`). La branche courts a la parité
des longs : plages `chunk_range` parallélisables, débit par chunk, extrapolation.

## 5. Les décisions de conception à connaître pour lire le code

### 5a. Le catalogue des longs
- **Graine k=2 réelle** : chaque profil du catalogue porte les 2 DAS les plus
  sévères d'un vrai séjour — le noyau du scénario vient du réel ; seule la
  complétion est tirée au sort. (Une complétion tenant compte des
  co-occurrences a été étudiée puis écartée : trop de complexité pour le
  bénéfice, vu l'objectif texte → codes.)
- **Le seuil de confidentialité (> 10) se juge au niveau du PROFIL** (les 11
  pivots hors nombre de DAS), pas au niveau profil × graine. Décision DIM
  assumée : la paire de DAS agrégée sur ~10 ans n'est pas identifiante, et
  exiger > 10 par paire détruirait la couverture (les combinaisons sont vite
  quasi uniques). C'est ce qui explique **l'agrégation en deux temps**
  d'`etape_catalogue` : d'abord une petite table des totaux par profil (pour
  appliquer le seuil), ensuite seulement les combinaisons des profils
  retenus — les profils sous le seuil ne sont jamais chargés en mémoire.
- **La conversion E669 se fait avant le seuil** (voir §4C).
- **La colonne `poids`** = l'effectif du PROFIL, répété sur toutes les lignes
  d'un même profil. Additionner `poids` sur le catalogue n'a donc aucun
  sens ; il faut d'abord dédupliquer au profil. Dans le **livrable**, `poids`
  (famille audit, les deux branches : effectif du profil au catalogue pour les
  longs, `n` du pivot pour les courts) est **la colonne de ré-échantillonnage** :
  le corpus est construit à couverture équitable (quota par DP), l'entraînement
  peut restituer la distribution réelle en échantillonnant ∝ `poids` (ou
  `poids^alpha`, curseur réalisme / couverture — décision de l'équipe
  apprentissage). La même note vit au méta du livrable (`notes_familles`).

### 5b. Les dix tables de référence (ce que le tirage consomme)
(Ce sont les références EXTRAITES de la base ; les références IMPORTÉES — le kit ATIH — sont au §5f.)
`ref_das_aigu` (les candidats de complétion des longs, par strate fine),
`ref_das_chronique` + `ref_nb_chroniques` (les courts : la prévalence ET le
nombre de pathologies chroniques sont estimés sur les séjours LONGS — les
maladies chroniques appartiennent au patient, pas au séjour, et le
sous-codage des séjours courts ne doit pas être reproduit),
`ref_comp_diabete` (complications du diabète, .9 pénalisés),
`distribution_e660` (les classes d'IMC observées, pour répartir les E669
nus), `pivots_courts` — **le tirable, rangé dans `30_courts/`** —,
`v_admin_courts` / `v_admin_longs` (modes d'entrée, de sortie, mode de prise en
charge, durée ; `v_admin_longs` photographié SANS `nbda` depuis le chantier
« habillage robuste » ; `v_admin_courts` photographié AVEC `type_unite` depuis le
chantier « type_unite côté courts », §5e), et deux référentiels de mesure pour l'aval Python :
`referentiel_substitution_imprecis` (la future substitution des codes « sans
précision » — elle ne se fait PAS ici) et `referentiel_paires_chroniques`.
Le tirable courts et ses refs de saturation (`ref_das_chronique`,
`ref_nb_chroniques`, `v_admin_courts`) se construisent sur le cumul des années
`ANS_COURTS` (défaut : l'année de référence) — même périmètre, cohérence du
magasin.

**Statut de chaque référence** (Q88 actée, journal §26.7) : « exportable » =
agrégat seuillé pouvant quitter la plateforme sécurisée ; « interne » =
consommée par le pipeline SUR la plateforme, jamais exportée — le défaut de
toute référence non explicitement marquée exportable. Les photographies
`v_admin` restent NON seuillées (un seuillage casserait la couverture de
l'habillage) : c'est leur statut interne qui rend cela sûr. Le statut est
écrit au méta du magasin `10_references/` (champ `statut`, par référence,
`REFS_EXPORTABLES` dans `config.R`). Le livrable lui-même est exportable.

| Référence | Rôle | Statut |
|---|---|---|
| `ref_das_aigu` | candidats de complétion des longs | interne |
| `ref_das_chronique`, `ref_nb_chroniques` | saturation des courts (prévalence, nombre de chroniques) | interne |
| `ref_comp_diabete` | complications du diabète | interne |
| `ref_distribution_e660` | classes d'IMC pour répartir les E669 nus | interne |
| `ref_pivots_courts` (`30_courts/`) | le tirable courts (pivots seuillés) | interne (défaut) |
| `ref_v_admin_courts`, `ref_v_admin_longs` | photographies admin, NON seuillées ; portent aussi `requalif` et `das_obligatoire` (attributs du séjour photographié, tirés AVEC la tenue — §29) | interne |
| `ref_z_autonomes` | séjours SANS diagnostic principal (« Z autonomes », §29) : strate × code Z × effectif réel, les deux branches, seuillée (`SEUIL_PIVOT`) ; c'est elle qui pose le code Z à la sélection (`mdp`), chaque Z comptant comme un DP dans les quotas | interne |
| `ref_paires_chroniques` | référentiel de mesure de vraisemblance des paires (agrégat seuillé par `SEUIL_REF_PAIRES`, usage aval déclaré — Q93 actée) | **exportable** |
| `ref_substitution_imprecis` | référentiel de la substitution aval des codes « sans précision » | **exportable** |
| `ref_codes_kit` (référence IMPORTÉE, §5f) | le kit ATIH courant : codes codables, interdits en DP / en DAS | **exportable** |

### 5c. La sélection de campagne (quota_dp_fixe)
Priorité de doctrine : **la représentativité des diagnostics passe avant
celle des situations cliniques.**
- `X = budget de la population / nombre de DP` scénarios par DP ;
- `k = NB_LIGNES_PAR_DP` lignes distinctes tirées (probabilité
  proportionnelle au poids, sans remise), chacune déclinée en `X/k`
  variantes de complétion. Leçon du premier tirage d'essai (263 k produits
  pour 500 k visés) : à k=1, on demande trop de variantes à une seule
  strate et l'unicité en élimine la moitié — k=5 recommandé ;
- **plafonds par CLASSE** (accouchement normal, bébé normal — activités très
  standardisées) : chaque DP de la classe garde d'abord 1 représentant (ce
  principe prime sur le plafond), le surplus est réparti au poids ;
- **sous registre** : voir §4G.

### 5d. L'unicité souple
Les variantes d'une même ligne doivent porter des jeux de DAS différents. On
élimine les doublons **sans re-tirer** : le volume visé est un ordre de
grandeur, pas un engagement — le réalisé peut être en dessous, et le rapport
le chiffre. Conséquence pratique : une ligne et toutes ses variantes vivent
dans le MÊME paquet de tirage (le découpage se fait par lignes de sélection).

### 5e. L'habillage admin robuste (un défaut trouvé en revue clinique)
La revue humaine de l'échantillon a détecté des scénarios longs sans durée ni
modes d'entrée / sortie — ce que les contrôles automatiques auraient dû voir.
Cause : la jointure d'habillage était « naturelle », sur 7 clés dont l'âge
exact et `nbda`, contre une photographie `v_admin` prise sur l'année de
référence seule ; un profil du catalogue multi-années sans candidat recevait
NA sur les 4 colonnes apportées, ensemble, en silence. Décisions : `nbda` sort
des clés (la photographie rétrécit, les variantes se cumulent entre valeurs
de `nbda`) ; jointure explicite sur 6 clés ; **repli hiérarchique** — strate
fine → la classe d'âge à la place de l'âge exact → mode d'hospitalisation ×
classe d'âge × racine de GHM —, tirage au premier niveau non vide, colonne
`repli_admin` (0 / 1 / 2) tracée jusqu'au corpus ; tous niveaux vides ⇒ arrêt
nominatif. Deux arbitrages ont suivi : chaque photographie admin est filtrée
sur le périmètre de durée de sa branche (un scénario long ne reçoit jamais la
durée d'un séjour court), et elle compte les séjours par combinaison, le tirage
des variantes étant pondéré par cet effectif (l'uniforme entre combinaisons
distinctes sur-représentait les issues rares, comme le décès). Enfin (Q74) un
scénario = UNE tenue admin par défaut : dans le modèle campagnes les variantes
sont des variantes de DAS, pas d'habillage ; la multiplication admin est un
bouton de campagne (`NB_VARIANTES_ADMIN_LONGS`, N tenues et suffixe `-aN`). Le
rapport ajoute les contrôles « zéro NA d'habillage », « durée dans le
périmètre », « lignes = scénarios × N » et la distribution du repli. La leçon de processus : la revue clinique a validé son
rôle, et le contrôle qui manquait existe désormais.

**`type_unite` côté courts, via l'habillage** (besoin aval : la règle de
substitution des DP imprécis exempte les séjours UHCD, qui vivent surtout dans
la branche courts). Décision d'architecture : `type_unite` est un pivot des
longs mais N'ENTRE PAS dans les pivots courts — `PIVOTS_COURTS` et la recette
`id_courts_v1` sont figés ; un pivot de plus changerait tous les identifiants,
orphelinerait les inscriptions courts de C1 au registre et casserait le
recyclage. Il entre dans l'**habillage** des courts, comme les modes d'entrée
et de sortie : une colonne de plus dans la photographie `ref_v_admin_courts`
(le compte en base l'inclut ; `prep_data` le porte déjà avec la doctrine UHCD
de l'extraction — seuls les séjours entièrement UHCD sont « UHCD »), tirée
**avec** la tenue admin (même tirage pondéré par `n`, même repli, même
`repli_admin`) : une unité UHCD vient avec les modes et le mode de prise en
charge observés avec elle, jamais un tirage séparé. Conséquence épistémique
documentée au méta du livrable (« provenance par branche ») : chez les longs,
`type_unite` est un pivot du profil, tiré du réel avec la graine ; chez les
courts, il est tiré à l'habillage sur les effectifs réels de la strate. Les
courts historiques adoptés (C1) n'en ont pas : NA assumé, listé au méta
(`colonnes_na_par_branche`), et la règle aval par défaut (substituer) s'y applique.

## 6. La robustesse : pourquoi « relancer la même commande » marche toujours

Quatre mécanismes, tous couverts par les tests :
1. **La reprise par fichiers** : chaque étape saute ce qui existe déjà sur le
   disque (comptes partiels, références, parts du catalogue, paquets de
   tirage, sélection). Après un plantage, on relance la même commande : seul
   le manquant est refait.
2. **Les garde-fous de compatibilité** : les fichiers compagnons (yaml)
   mémorisent les paramètres sous lesquels chaque produit a été fabriqué, et
   toute relance sous des paramètres différents s'arrête avec un message
   explicite. Jamais de mélange silencieux d'anciens et de nouveaux
   résultats. (C'est la famille d'erreurs « paramètres différents de la
   section figée » : le garde-fou fait son travail.)
3. **La reproductibilité** : une graine aléatoire globale, et des graines
   dérivées par paquet, par (population, lettre), par campagne. Une reprise
   partielle, ou un tirage réparti sur plusieurs sessions parallèles, donne
   strictement le même résultat qu'une exécution d'une traite.
4. **La discipline mémoire** : ne rapatrier que des comptes agrégés, le plus
   tard possible ; libérer aussitôt ; mesurer (`diagnostic_memoire.csv`) ;
   Restart R avant chaque étape lourde.

## 7. La règle d'or (pourquoi le code a cette allure)

Les requêtes vers la base (tout ce qui va d'un `atihble()` à un `collect()`
ou `compute()`) sont des **copies** des scripts v7, modifiées uniquement par
des écarts nommés et tracés au journal — parce que ce code n'est pas testable
en dehors de l'espace sécurisé, et qu'une réécriture « plus propre » non
testée est un risque, pas un progrès. C'est pourquoi on trouve du code v7
perfectible mais fonctionnel recopié tel quel, et pourquoi chaque écart a son
avant/après au journal. Tout le code **neuf** vit dans les helpers, testés.

Écart majeur à connaître : la construction de `mdp` / `diag2` en fin de `prep_data` (journal §29). Les trois `case_when`
des scripts v7 y sont remplacés par une jointure sur une table de décision que calcule une fonction PURE et testée
(`construire_mdp_diag2`, pilotée par `referentiels/z_sans_dr.csv`), suivie du filtre des séjours écartés. Les instantanés
figés de `tests/ancien_20260914/` portent encore l'ancienne règle : la suite prouve l'identité bit à bit sur un « bras
témoin » (base sans cas nouveau), et la divergence par des fixtures dédiées.

## 8. Se repérer en pratique

**Un notebook = un parcours utilisateur.** Constat d'exploitation réelle : un médecin DIM n'a pas pu
déterminer seul, dans les deux anciens notebooks, quels chunks exécuter pour sa tâche (28 chunks dont 4
utiles à sa session, outils d'exception mêlés au cycle courant). Depuis le chantier « notebooks par
parcours », chaque notebook est UN parcours exécutable de haut en bas sans rien sauter — le déroulé
complet est le mode d'emploi — et tout ce qui n'est pas le parcours nominal en est sorti :
`01_preparation_donnees.Rmd` (préparer les données, rarement), `02_campagne.Rmd` (produire une campagne,
le cycle courant, aucun chunk optionnel, le registre inscrit dans le fil), `03_outils_maintenance.Rmd`
(les exceptions, chunks tous en `eval=FALSE`, table « symptôme → chunk » en tête). La prose des
notebooks est écrite pour un nouveau collègue qui ne peut interroger personne : chaque terme du projet
y est défini à sa première apparition, chaque chunk dit ce qu'il fait, ce qu'il affiche et combien de
temps il prend, et chaque arrêt prévu est annoncé avant d'arriver.

- **Quel notebook ouvrir ?** → installer, étendre le périmètre, régénérer un magasin : `01` ;
  produire une campagne : `02` ; un message d'erreur, une revue défavorable, un changement de
  poste : `03` (sa table « symptôme → chunk »). Le README le résume (« Par où commencer »).
- **Où en suis-je ?** → `etat_pipeline()` (l'état de chaque étape, fichiers
  présents / attendus, mention [partagé] / [profil], gardes en écart, sans connexion).
- **« Fonction inconnue »** (could not find function "etape_…") → le chunk `session` de
  chaque notebook affiche l'**empreinte de version** du code (`empreinte_version` : nombre de
  fonctions `etape_*` chargées + hash court des sources) ; deux postes à jour affichent la même ;
  un déploiement par copie manuelle avec un `etapes.R` ancien se voit d'un coup d'œil.
- **Changer de répertoire de travail** → `config_locale.R` (`PATH_RESULTS`), copie
  manuelle des trois anciens dossiers dans `_a_reorganiser/`, `etape_reorganiser()`
  (plan puis executer) — `03_outils_maintenance.Rmd`, procédure complète dans RUN.md.
- **Les courts d'une campagne** → `etape_tirage_courts()` après la sélection
  (`02_campagne.Rmd`, chunk `tirage_courts`) ; budget en bannière (ratio / absolu) ; méta dans
  `40_campagnes/<C>/habille/courts/_meta.yaml`.
- **La revue clinique disqualifie une campagne** → `etape_oublier_campagne(campagne, JE_CONFIRME_OUBLI = TRUE)`
  (`03`, chunk `oublier_campagne`) retire ses lignes du registre, les deux branches, après affichage du
  compte et confirmation ; le livrable n'est pas touché. C'est la contrepartie de l'inscription
  systématique dans le fil de `02` (asymétrie des risques : une campagne non inscrite est un poison
  silencieux, une campagne inscrite à tort est une sur-prudence réversible).
- **Adopter C1** (longs + courts historiques, sans re-tirage) →
  `etape_adopter_campagne("C1", source_longs = …)` une fois ; plusieurs corpus
  datés ⇒ le chemin est obligatoire.
- **« aucun candidat admin à AUCUN niveau »** → la photographie `v_admin` ne
  couvre pas ce profil : élargir les années (`ANS`) ou les niveaux de repli ;
  jamais de NA silencieux.
- **Qui définit ce paramètre ?** → le chunk `session` affiche la source de chaque
  paramètre de campagne (`défaut config` / `surcharge campagne (campagne.R)` /
  `surcharge palier (palier.R)`) ; pour le reste, `grep -n "NOM_PARAM" config.R`
  (doctrine et défauts), `config_locale.R` (poste).
- **Ouvrir une campagne** → chunk `ouvrir_campagne` de `02_campagne.Rmd` (paramètres en
  clair, écrit `campagne.R`, vidage confirmé des transitoires des campagnes précédentes),
  Restart R, `session_campagne` ; jamais en éditant `config.R`.
- **« surcharge … refusée »** → un palier et une campagne ne cohabitent pas : le
  message dit lequel retirer (`vider_palier`, ou `Sys.setenv(SCENARIOS_PMSI_SURCHARGE = "")`
  puis Restart R).
- **Que contient ce fichier de sortie ?** → chaque parquet a son fichier
  compagnon yaml à côté ; commencer par le lire.
- **Ça a cassé** → le message des garde-fous dit quoi faire ; sinon la
  section correspondante de `MODIFICATIONS_V8.md` ; les questions Q1…Q40
  sont l'inventaire des cas limites déjà tranchés.
- **La RAM monte** → `memoire_session()`, puis Restart R.
- **« Objet introuvable »** → la session ne charge pas la bonne version du
  code : l'empreinte de version du chunk `session`, `git -C <PATH_PROJET> log --oneline -1`,
  puis Restart R.
- **Voir tourner le pipeline sans la base** → `Rscript demo/creer_base_demo.R`
  puis `Rscript demo/lancer_demo.R` (base SQLite fictive, sorties sous `demo/resultats/`) ;
  ou les notebooks `01` puis `02` eux-mêmes, chunk « Mode démo » en tête (`demo/session_demo.R`),
  déroulés de haut en bas en CI par `demo/executer_notebook.R` (`03` est hors démo).
- **« Racine du projet inconnue »** → `SCENARIOS_PMSI_PATH` dans l'environnement,
  ou `config_locale.R` à la racine (copier `config_locale.exemple.R`).
- **Données de la démo** → aléatoires, sans aucune validité épidémiologique :
  utiles pour lire les étapes et les livrables, jamais pour une conclusion.

### 5f. Trois types de références, et la doctrine « kit courant »

Le dossier `10_references/` porte désormais trois types de références, à ne pas confondre :

| Type | D'où elle vient | Qui l'écrit | Exemples |
|---|---|---|---|
| **extraite** | de la base PMSI, par une requête | `etape_refs` (régénérable : `FORCER_REFS`) | les dix tables du §5b |
| **importée** | d'un AUTRE projet, sous forme de fichier livré | un outil d'import de `03_outils_maintenance.Rmd` ; jamais `etape_refs`, jamais effacée par `FORCER_REFS` | `ref_codes_kit` (la CCAM suivra ce schéma) |
| **de doctrine** | du dépôt lui-même (`referentiels/*.yaml`, versionnés) | personne à l'exécution | codes diabète, exclusions de paires, typologie |

Une référence importée a son propre fichier compagnon de provenance (`<nom>_meta.yaml` : millésime, version de
livraison, date d'import, chemin source) et un statut (§5b) : `ref_codes_kit` — données ATIH publiques — est
**exportable**. Son fichier source (`codes.csv` de la livraison `recode-icd`) n'est PAS versionné ici ; la démo et les
tests utilisent un kit fixture fictif écrit par le générateur (`generer_kit_fixture`).

**La doctrine kit courant** (journal §27) : plus aucun code diagnostique hors du kit ATIH courant dans les campagnes
nouvelles. Un audit du livrable réel avait montré des codes supprimés par l'ATIH, des pères non codables, des DP
interdits en position de DP et le mot « NA » écrit comme un diagnostic. Le kit agit à **quatre endroits, et jamais sur
les graines ni sur le catalogue** — c'est ce qui garantit qu'aucun identifiant ne bouge :

1. **à la construction des références qui fournissent des codes** (`ref_das_aigu`, `ref_das_chronique`,
   `ref_paires_chroniques`, `ref_comp_diabete`, et les astérisques du diabète au chargement) : les codes absents du kit,
   non codables ou interdits en DAS en sont retirés (`filtrer_ref_kit`), avec un compte imprimé et consigné au méta ;
   les colonnes `diag2` de ces tables, qui sont des CLÉS de strate et doivent épouser le catalogue, ne sont pas filtrées ;
2. **aux cibles de la conversion E669 → E660x** : ce sont les E660x codables du kit (`cibles_e660_kit`), plus une liste figée ;
3. **à la sélection** : un profil long (ou un pivot court) dont le DP est interdit en DP ou non codable est écarté à la
   LECTURE, avant les quotas (`exclure_dp_interdits`) — le catalogue et le tirable restent intacts, l'exclusion est comptée ;
   de même un profil long dont la **graine** porte un code absent du kit, non codable ou interdit en DAS
   (`graine_admise_kit` ; « N profils exclus : doctrine kit, graine hors kit », codes au méta de sélection). Les pivots
   courts n'ont pas de graine : cette garde y est sans objet ;
4. **au contrôle du livrable** (`controle_kit`, section 5c du rapport) : DP, DAS et « tokens non-code » hors kit sont
   comptés au total des anomalies et chiffrés par code.

La graine fait partie de l'identité du profil : elle n'est jamais corrigée. C'est donc le PROFIL qui est écarté quand sa
graine porte un code hors kit (Q98 actée le 2026-12-04, qui remplace la décision « compter, ne pas corriger » de la
veille) : le critère « TOTAL anomalies = 0 » est vrai pour toute campagne nouvelle, démo comprise. Seule l'adoption d'un
corpus historique rencontre encore des DAS hors kit : elle les REPLIE (ci-dessous). La provenance du kit (`millesime_kit`, `version_livraison`) est une clé du magasin
des références : changer de kit met les références filtrées « en écart » (`FORCER_REFS`) ; sans kit, les étapes
s'arrêtent sur un message qui renvoie au chunk `importer_codes_kit`. Même régime pour les codes de doctrine du diabète
(`referentiels/codes_diabete.yaml`) : ses astérisques sont exclus des références de DAS à l'extraction (ils n'entrent
dans un scénario que par leur axe, avec leur dague), si bien qu'un yaml modifié change les références — son empreinte
(`empreinte_codes_diabete`) est une clé du magasin, et un yaml modifié impose `FORCER_REFS`. Le yaml lui-même ne peut
plus porter de code hors kit : `tests/test_helpers.R` valide chacun de ses codes contre le kit fixture « diabete »
(`CODES_DIABETE_KIT` du générateur, la vérité du kit pour ces codes) — depuis le micro-lot « repli des codes hors kit »
(journal §28), l'axe arthropathie y est exprimé par M142 et M146, pères codables des M1426 / M1427 / M1467 supprimés
(avant, le filtre du kit neutralisait ces trois codes et l'axe perdait silencieusement son astérisque).

**Le mot « NA » dans les diagnostics.** Un profil à graine vide arrive du catalogue avec le texte `"NA"` ; l'assemblage
des DAS le recopiait comme un code. Il est désormais écarté au moment du collage (`nettoyer_tokens_das`), dans les deux
branches, au tirage comme à l'adoption ; la colonne `graine` et le catalogue restent tels quels.

**Le repli des DAS hors kit à l'adoption** (journal §28). Le filtre des références ne protège que les tirages FUTURS :
un corpus adopté porte les DAS tirés avant la doctrine kit (C1 : M1426, M1427, M1467…). `etape_adopter_campagne`,
après le retrait du mot « NA », remplace donc dans `diagnostic_associes` des deux branches tout DAS absent du kit, non
codable ou interdit en DAS par son **ancêtre codable le plus proche** (`replier_das_kit` : on tronque le code un
caractère à la fois jusqu'à trouver un code admis en DAS — M1427 → M142). Si cet ancêtre est déjà dans la liste, le
code disparaît (dédup) ; s'il n'existe aucun ancêtre codable, le code est retiré et compté à part. `nb_das` est
recalculé sur la liste livrée. C'est la doctrine **« livrable au kit, hash au tiré »** : `hash_das`, `id_profil`,
`id_scenario`, `variante`, la colonne `graine` et le registre ne bougent pas (§ identifiants ci-dessus). Le **DP n'est
jamais substitué** — c'est un pivot, l'identité du profil : les DP interdits d'un corpus adopté (C1 : I69x, T918)
restent chiffrés à titre informatif, et leur sort est une décision de l'aval. Le rapport et le méta de l'adoption
portent la table des replis (code → repli, remplacés, dédupliqués, retirés) et le contrôle « zéro DAS hors kit », vert.

### 5g. L'adoption rejoue l'habillage

L'adoption d'une campagne historique (§K) ne re-tire rien, mais elle recopiait aussi l'**habillage** de l'ancien corpus —
avec ses défauts : plusieurs tenues administratives par scénario, des durées et des modes vides, des durées inférieures
à 3 nuits chez des longs. Or l'habillage est précisément la couche rejouable (§5e). `etape_adopter_campagne` retire donc
les colonnes d'habillage, ramène le corpus à une ligne par `id_scenario`, rejoue l'habillage courant
(`rehabiller_longs_adoptes` : photographie pondérée, périmètre de durée, repli hiérarchique, `NB_VARIANTES_ADMIN_LONGS`)
et recalcule DPEC / TPEC avec la durée re-tirée. Les graines, `id_profil`, `id_scenario`, `hash_das` et le
registre sont inchangés ; les DAS ne sont pas re-tirés, mais la liste LIVRÉE est mise au kit (mot « NA » retiré, DAS
hors kit repliés vers leur ancêtre codable, `nb_das` recalculé — §5f, « livrable au kit, hash au tiré ») ; les courts
historiques sont adoptés sans re-habillage, avec le même repli. Les contrôles sont ceux de la finalisation
(zéro NA d'habillage, lignes = scénarios × N, durées du périmètre, distribution du repli), écrits dans
`rapport_adoption_<C>.txt` avec la table des replis ; le contrôle « zéro DAS hors kit » y est un vrai contrôle (vert
attendu, compté au total), seuls les DP hors kit — jamais substitués — y restent à titre **informatif**.

## 9. Chronologie des chantiers (pour lire le journal)

1. v8 fusionné (courts + longs, 14 corrections des v7) → 2. une ligne par
séjour dans prep_data (écart B1-10) → 3. suppression de la branche
ambulatoire → 4. scission extraction / tirage, profils, comptes partiels,
paquets → 5. taille de paquets dynamique → 6. conversion E669 → 7. mémoire
15 GiB → 8. orchestration par étapes → 9. aval production (typologie,
catalogue en parts, quota par DP, index de tirage) → 10. finitions
exploitation → 11. campagnes (identifiants, registre, plafonds de classe,
recyclage) → 12. packaging GitHub + mode démo → 13. notebook campagnes, config
locale, démo dans les notebooks → 14. correctifs post-contrôle (lecture robuste,
parité courts) → 15. livrable unique, nommage, arborescence par étapes → 16. trois
niveaux de paramètres, préfixe `k` → 17. courts en campagnes + habillage robuste →
18. notebooks par parcours utilisateur (trois notebooks, registre dans le fil, outil d'oubli) →
19. `type_unite` côté courts, via l'habillage → 20. doctrine kit courant (référence importée `ref_codes_kit`) + adoption
réparée (re-habillage des longs) → 21. repli des codes hors kit (yaml diabète exprimé en codes du kit ; à l'adoption,
DAS hors kit repliés vers l'ancêtre codable — « livrable au kit, hash au tiré ») → 22. règle `mdp` / `diag2` pilotée par le
référentiel Z sans DR (`diag2` NULLABLE : un « Z autonome » n'a pas de diagnostic principal, son code Z est dans `mdp`, posé
à la sélection ; colonnes `requalif` — famille audit, jamais dans un prompt — et `das_obligatoire` ; séjours écartés à
l'extraction, comptés par motif × code) → 23. arbitrages du compte rendu (typologie lisant le `mdp`, DAS obligatoire validé
contre le kit, C2 rejouée sur registre vierge) → 24. redressement de C1 sous la nouvelle nomenclature Z
(`etape_redresser_campagne` : livrable réparé depuis le livrable seul, archive, table de traçage, extraits pour l'aval,
complément de registre — C1 est une tranche permanente du corpus final : son contenu est réparé ET ses scénarios Z sont
rebranchés à l'anti-doublon) → 25. finitions du redressement, action « Z imposé » et version 2 du référentiel
(guide méthodologique, règle D3 : le Z d'une exploration programmée reste en `mdp`, jamais requalifié — Z04800, Z04801,
Z015 ; bilan préopératoire Z04802 : `diag2` vide, l'affection en DAS obligatoire ; dépistages Z11–Z13 en quarantaine ;
redressement : statut « retypé », retrait de l'identifiant entier, doublons retirés, sorties en parquet, complément de
registre régénéré en bloc avec garde-fou « campagne tirée après », liste de travail `revue_verdicts_z.parquet`).
Chaque chantier = une section du journal, avec ses questions.

### I. Livrable unique, nommage, arborescence par étapes

Décisions actées : un seul fichier livrable par campagne (longs de toutes les
populations et courts embarqués, colonne `branche` en tête, union de schémas
typée, familles de colonnes documentées au méta, parts au-delà d'un seuil) ;
la règle « nom stable, date dans le méta » (fin des noms datés, de la
résolution inter-sessions et du `DATE_TAG`) ; les fichiers de code renommés
(`config.R`, `helpers.R`, `etapes.R`, `extraction.R`, `tirage.R`) ; un nouveau
répertoire de travail à l'arborescence calquée sur les étapes, avec partage
maximal entre profils gardé par `verifier_magasin` ; et `etape_reorganiser`,
qui range un ancien `results/` copié à la main dans `_a_reorganiser/` — d'abord
un plan (trois tables : reconnus, ignorés, non reconnus), puis l'exécution
derrière confirmation, jamais un fichier déplacé en silence.

### K. Courts en campagnes, habillage robuste

Décisions actées : les séjours courts ont le même statut que les longs dans le
corpus et entrent dans l'économie des campagnes — tirage par campagne à
variantes nouvelles (`repartir_budget_pivots`, `pivots_sous_registre`,
`sample_das_court` sous registre), registre commun (colonne `branche`,
`registre_depuis_courts`, extension append-only par branche), composition
pilotée par un ratio provisoire ; les pivots courts sont le catalogue des
courts (`30_courts/`, cumul `ANS_COURTS`) ; adoption de C1 = longs + courts
historiques sans re-tirage (`preparer_longs_adoptes`, `preparer_courts_adoptes`,
`verifier_adoption`, `etape_adopter_campagne`) ; et l'habillage robuste
(`habiller_admin`, `controle_habillage`) né d'un défaut trouvé en revue
clinique (§5e).

### L. Notebooks par parcours utilisateur

Décisions actées : les deux notebooks historiques sont remplacés par trois
parcours (`01_preparation_donnees.Rmd`, `02_campagne.Rmd`,
`03_outils_maintenance.Rmd`), chacun exécutable de haut en bas sans rien sauter,
écrit pour un nouveau collègue qui ne peut interroger personne (§8) ; l'inscription
au registre entre dans le fil nominal de `02` (chunk `registre`, distinct et
visible, juste après la finalisation), et sa contrepartie existe : `etape_oublier_campagne`,
qui retire du registre les deux branches d'une campagne disqualifiée, après
affichage du compte et confirmation, sans toucher le livrable ; le chunk `session`
de chaque notebook affiche l'empreinte de version du code (`empreinte_version`) ;
la CI déroule `01` puis `02` de haut en bas, avec et sans arrow — la promesse
« tout s'exécute dans l'ordre » est testée, pas déclarée. Aucune logique de
calcul modifiée : les fonctions d'étape existantes sont inchangées.
