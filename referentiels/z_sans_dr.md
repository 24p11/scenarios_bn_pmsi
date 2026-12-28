# Référentiel « z_sans_dr » — doctrine des codes Z en position de diagnostic principal

*Fichier compagnon de `referentiels/z_sans_dr.csv`. Version initiale : décembre 2026.
Version 2 : 28 décembre 2026 (`VERSION_Z_SANS_DR = "2026-12-v2"` dans `config.R`) — voir « Ce que la version 2 change ».*

## Ce que c'est

Ce référentiel dit, pour chaque code Z de la CIM-10 observé en position de diagnostic
principal (DP), ce que le pipeline doit en faire : exiger un diagnostic relié (DR),
l'admettre seul (« Z autonome »), requalifier le séjour, ou l'écarter en attente
d'arbitrage. Il est consommé à l'extraction, au moment où les colonnes `mdp` (mode de
prise en charge) et `diag2` (la maladie) sont construites depuis les champs DP/DR de la
base nationale.

## D'où viennent les verdicts

Trois sources, croisées fin 2026 :

1. **Une revue médicale** de comptes rendus hospitaliers générés (revue « mistral100k »,
   20 cas arbitrés un à un), qui a montré que les codes Z étaient la première source
   d'erreurs de génération ;
2. **Une étude sur la base nationale** : pour chaque code Z utilisé en DP, l'effectif
   national et la part des séjours codés sans DR (les statistiques restent hors dépôt,
   conformément à sa politique « aucune donnée » ; elles ont servi de contrôle de
   cohérence, pas de règle) ;
3. **Le guide méthodologique MCO et les fiches de codage** : chaque verdict est adossé à
   une règle quand elle existe — notamment XXI-10 (Z03/Z04 : pas de DR), XXI-11 (Z08/Z09 :
   la maladie surveillée en DR), XXI-49 (antécédents Z80–Z92 : jamais de DR), règle S2
   (Z94/Z95 s'imposent en DP pour la surveillance négative des greffés et porteurs
   d'implants), règle T5 (chirurgie plastique réparatrice : DR Z85.3 après mastectomie
   pour tumeur, Z90.1 hors tumeur), règle T7 (soins de stomies et dispositifs : DP en
   Z43–Z47/Z49.0 ; une affection causale guérie n'entre pas au RUM), et les fiches de
   codage en périnatalité de la FFRSP (pathologie obstétricale en DP, Z35 en DAS
   obligatoire, pas de DR anténatal). Depuis la version 2 : **règle D3** du chapitre VI
   (explorations programmées et bilans — le code Z de l'examen s'impose en DP) et le
   **N.B. du 1.1.3** (les codes de dépistage visent les actions de collectivité et ne
   s'emploient pas pour un problème personnel de santé).

La question posée à chaque libellé était : **« est-il crédible de coder une maladie en
DR ? »** — une question normative, tranchée par le médecin DIM, la pratique nationale
servant seulement de signal d'alerte en cas de forte divergence.

## Les colonnes

| Colonne | Contenu |
|---|---|
| `code` | le code Z, sans point (ex. `Z4580`) |
| `libelle` | le libellé CIM-10 |
| `verdict` | le verdict d'arbitrage, en texte libre (voir ci-dessous) |
| `justification` | la raison médicale ou la référence du guide, en une ligne |

## Lire les verdicts

Le verdict est un texte riche ; le pipeline en dérive une action parmi sept
(le mapping texte → action est journalisé dans MODIFICATIONS_V8) :

- **DR requis** — une maladie sous-jacente existe par construction (séances, surveillance
  après traitement, dialyse, dispositifs, stomies…). Un séjour national sans DR, ou dont
  le DR est un symptôme, est du mauvais codage : il est écarté avant le tirage (exclusion
  comptée, magasin intact). Nuance de la règle T7 pour les familles de dispositifs
  (Z43–Z47, Z49.0) : le DR est la maladie causale **quand elle persiste** ; quand elle est
  guérie, le séjour est légitime **sans DR**.
- **sans DR (Z autonome)** — sujet sain ou état sans maladie active (vaccinations, donneurs, antécédents, post-accident sans lésion…). Le scénario n'a pas
  de maladie : `diag2` est vide, le motif de séjour sera rédigé seul.
- **requalifier** — le Z en DP était du mauvais codage quand une maladie établie existe
  (mises en observation Z03/Z04, surveillance de grossesse Z35, cas particuliers comme
  Z09.x × Z94 → DP Z94). La maladie prend le DP, le scénario porte un drapeau d'origine
  (`requalif`), et pour l'obstétrique le Z35 devient un DAS obligatoire.
- **Z imposé (guide D3)** — exploration programmée (Z04.800 électroencéphalogramme de
  longue durée, Z04.801 polysomnographie, Z01.5 tests allergologiques). Le Z de l'examen
  reste le mode de prise en charge (`mdp`), **toujours** : le séjour n'est jamais
  requalifié, même si le DR porte une maladie établie. Le DR devient le `diag2`, qu'il
  soit une maladie **ou un symptôme** (exemple du guide : une polysomnographie pour
  ronflements) — c'est la seule action qui admet un symptôme en `diag2`. Sans DR, le
  scénario est un Z autonome (`diag2` vide). Un DR lui-même en Z suit la règle des doubles
  Z (ci-dessous).
- **Z imposé (guide D3) — affection en DAS** — bilan préopératoire (Z04.802). Le Z reste
  le `mdp` et le `diag2` est **toujours vide** : l'affection portée par le DR (maladie ou
  symptôme) est ajoutée aux diagnostics associés du scénario (« une affection découverte
  au cours du bilan est enregistrée comme DAS »), après validation contre le kit de codage.
- **quarantaine** — situation jugée peu claire ou peu réaliste : séjours écartés et
  comptés, jamais supprimés, recyclables après un arbitrage futur. Depuis la version 2,
  les 26 codes de dépistage (Z11, Z12, Z13) y sont : le dépistage vise les collectivités
  et ne s'emploie pas pour un problème personnel de santé (guide, N.B. du 1.1.3).
- **à arbitrer (non tranché)** — le médecin DIM n'a pas encore statué sur ce code ;
  traité comme quarantaine en attendant.

## Ce que la version 2 change (28 décembre 2026)

La version initiale rangeait toute la catégorie Z04 avec Z03 sous « requalifier ». C'était
une **erreur de périmètre** : Z03 (mise en observation pour suspicion, infirmée ou
confirmée) et les explorations programmées de Z04.8 ne relèvent pas de la même règle du
guide. Pour ces dernières, la règle D3 impose le code Z de l'examen en DP : le requalifier
revenait à fabriquer un séjour « maladie » là où le guide décrit un séjour « examen ».

| Codes | Verdict v1 | Verdict v2 |
|---|---|---|
| Z04800, Z04801 | requalifier si maladie établie ; Z autonome si symptôme | Z imposé (guide D3) |
| Z015 | sans DR (Z autonome) | Z imposé (guide D3) |
| Z04802 | requalifier : la maladie passe en DP | Z imposé (guide D3) — affection en DAS |
| 26 codes Z11*, Z12*, Z13* | sans DR (Z autonome) | quarantaine (dépistage = collectivités) |

Z03 reste « requalifier ». Tous les autres verdicts (608 codes sur 638) sont inchangés.

## Règles transversales

- **Un code Z est admis en DR** quand il porte l'information médicale juste : Z80.x,
  Z85.x, Z86.70, Z88.x, Z90.1, Z91.0, Z94.x (ex. T5 : DP Z42.1 + DR Z85.3 après
  mastectomie pour tumeur).
- **Les symptômes (chapitre XVIII, R00–R99) ne sont pas des diagnostics** acceptables en
  `diag2`, à deux exceptions près : R52.1 et ses extensions (douleur chronique
  irréductible), diagnostic reconnu de la médecine de la douleur ; et le DR d'un « Z
  imposé » (règle D3), où le symptôme est le motif légitime de l'exploration.
- **Personne n'arbitre dans le code.** Les verdicts vivent dans ce référentiel et sont de
  la responsabilité du médecin DIM. Un arbitrage nouveau ou révisé = une nouvelle version
  du CSV (et de ce document si la doctrine change), jamais une règle en dur.

## Mettre à jour le référentiel

1. Le médecin DIM révise les verdicts (typiquement : trancher des « à arbitrer », ou
   intégrer une évolution du guide méthodologique) ;
2. Le CSV est remplacé **sous le même nom**, la version est incrémentée dans le
   méta/sidecar, comme pour `typologie_sejours.yaml` ;
3. Le changement de version impose la régénération des magasins concernés — c'est le
   mécanisme standard du dépôt qui l'impose, pas une discipline à retenir.
