# Assistant agricole - Burkina Faso

Chatbot Shiny (R) qui répond à des questions sur l'agriculture au Burkina Faso : production par culture, météo, contexte macro-économique, disponibilité alimentaire régionale, et savoir-faire agronomique (itinéraires techniques). Construit autour de **[ellmer](https://ellmer.tidyverse.org/)** (interface LLM), **R6** (le système orienté objet sous-jacent) et d'un pipeline **RAG** ([ragnar](https://ragnar.tidyverse.org/)) pour ancrer les réponses dans de vraies fiches techniques plutôt que dans la mémoire du modèle.

## Sommaire

- [Introduction](#introduction)
- [Aperçu](#aperçu)
- [Concepts clés](#concepts-clés)
  - [ellmer](#ellmer)
  - [R6](#r6)
  - [RAG](#rag)
- [Le chatbot](#le-chatbot)
  - [Fonctionnalités](#fonctionnalités)
  - [Architecture](#architecture)
  - [Sources de données](#sources-de-données)
- [Installation](#installation)
- [Lancement](#lancement)
- [Limites connues](#limites-connues)

## Introduction

Ce projet répond à une question précise : un modèle de langage seul invente des chiffres dès qu'on lui demande une statistique agricole. Ici, le modèle ne fait jamais de calcul ni de rappel de mémoire pour une donnée chiffrée ou un conseil technique - il passe systématiquement par un outil (appel d'API, lecture d'un fichier, recherche documentaire) et cite sa source. Le rôle du modèle se limite à comprendre la question, choisir le bon outil, et mettre en forme la réponse.

L'interface reprend les codes d'un chatbot moderne (discussions multiples, édition de message, thème clair/sombre, export) mais reste un projet R "from scratch" : aucun framework de chat pré-construit, tout le rendu HTML/CSS/JS est écrit à la main pour un contrôle total.

## Aperçu

<p align="center">
  <img src="docs/screenshots/apercu-clair.png" alt="Écran d'accueil, thème clair" width="48%">
  <img src="docs/screenshots/apercu-sombre.png" alt="Écran d'accueil, thème sombre" width="48%">
</p>

## Concepts clés

### ellmer

[`ellmer`](https://ellmer.tidyverse.org/) est le package R (Posit/tidyverse) qui fournit une interface unifiée vers différents fournisseurs de LLM (Google Gemini, OpenAI, Anthropic, Ollama...). Sans lui, il faudrait réimplémenter à la main l'appel HTTP, le format des messages, la boucle d'appel d'outils, et le streaming pour chaque fournisseur séparément.

Ce que `ellmer` apporte concrètement à ce projet :

- `chat_google_gemini(system_prompt = ...)` crée un objet `Chat` connecté à l'API Gemini avec la clé `GOOGLE_API_KEY`.
- `chat$register_tool(...)` enregistre une fonction R comme outil que le modèle peut décider d'appeler (voir [RAG](#rag) et la section outils ci-dessous) - c'est le mécanisme de *tool calling*/*function calling*.
- `chat$chat(texte)` envoie un message et gère toute la boucle : si le modèle demande un outil, `ellmer` exécute la fonction R correspondante, renvoie le résultat au modèle, et recommence jusqu'à obtenir une réponse texte finale.
- `chat$chat_structured(texte, type = ...)` force une sortie structurée selon un schéma défini avec `type_object()`/`type_string()`/etc., utilisé ici pour extraire des fiches techniques à partir de texte libre.

### R6

[`R6`](https://r6.r-lib.org/) est le système de programmation orientée objet qu'utilise `ellmer` pour son objet `Chat`. C'est important à comprendre pour ce projet car R6 se comporte différemment de la sémantique habituelle de R :

- Les objets R "classiques" (vecteurs, data frames, listes...) sont **copiés** à chaque modification (`x <- y` puis modifier `x` ne change pas `y`).
- Un objet **R6** est une **référence mutable** : `chat$chat("...")` ne renvoie pas un nouvel objet, il **modifie `chat` sur place** (son historique de tours de conversation grandit à chaque appel).

Conséquence directe sur l'architecture de l'app : chaque discussion possède son **propre objet `Chat`** (créé dans `creer_conversation()`), pour que l'historique d'une discussion ne se mélange jamais avec celui d'une autre. C'est aussi ce qui permet des méthodes comme `chat$get_turns()` / `chat$set_turns()` (relire/remplacer l'historique - utilisé pour l'édition de message et la [troncature du contexte](#limites-connues)) et `chat$get_tokens()` (consommation réelle facturée par l'API, tour par tour).

### RAG

Le *Retrieval-Augmented Generation* consiste à donner au modèle un accès à des documents externes au moment de répondre, plutôt que de compter sur ce qu'il a mémorisé pendant son entraînement. Le principe général :

1. Des documents sources sont découpés en extraits (*chunks*).
2. Chaque extrait est converti en vecteur numérique (*embedding*) qui capture son sens.
3. À la question de l'utilisateur, on calcule le vecteur de la question et on cherche les extraits les plus proches par similarité.
4. Ces extraits sont transmis au modèle comme contexte, à partir duquel il rédige sa réponse (et cite sa source).

Implémentation ici avec [`ragnar`](https://ragnar.tidyverse.org/) (Posit) :

- `read_as_markdown()` télécharge et convertit chaque document (PDF ou URL) en Markdown.
- `markdown_chunk()` découpe en extraits d'environ 1600 caractères, 50 % de chevauchement, avec des coupes "aimantées" vers la frontière la plus proche (titre > paragraphe > phrase > mot).
- `embed_google_gemini()` calcule les embeddings (modèle `gemini-embedding-001`, gratuit sur le palier gratuit de l'API Gemini).
- Le tout est stocké dans une base **DuckDB** locale (`rag_store.duckdb`), interrogée par similarité vectorielle + score BM25 texte via `ragnar_retrieve()`.
- `ragnar_register_tool_retrieve()` enregistre cette recherche comme un outil `ellmer` que le modèle appelle quand la question porte sur un savoir-faire agronomique.

Corpus actuel : 8 fiches techniques (sorgho, mil, maïs, riz, coton, conservation des eaux et des sols - technique du Zaï, stockage post-récolte, lutte contre la chenille légionnaire d'automne), interrogées par l'outil `rechercher_fiche_technique`.

Un second corpus, plus large, alimente un second outil (`rechercher_etude_agricole`) : 18 études/rapports de politique agricole sur le Burkina Faso (engrais, exportations, innovation agricole, riziculture, transformation agricole, maraîchage urbain, chenille légionnaire, Zaï - FAO, CGIAR, HAL, PRECEL Burkina). Ce corpus est fourni déjà découpé en extraits (JSON), pas en PDF brut : `06_rag_corpus.R` construit donc un second store RAG en **version 1** (chunks plats), car `ragnar_store_ingest()` - utilisé par `05_rag.R` - ne prend en charge que les stores en version 2 (documents entiers + positions), incompatibles avec des extraits déjà découpés sans document source. Voir les commentaires en tête de `06_rag_corpus.R` pour le détail (dont 3 documents du corpus source volontairement écartés : un document générique en anglais, un document propre au Sénégal, un document hors périmètre agronomique).

## Le chatbot

### Fonctionnalités

- Discussions multiples, avec historique, recherche et export (`.txt`).
- Édition d'un message envoyé (régénère la réponse à partir de ce point, tronque proprement l'historique).
- Copie d'un message en un clic.
- Génération de graphiques (barres, lignes, points, histogramme, boîte à moustaches, nuage de points) à la demande.
- Thème clair/sombre (interrupteur à glissière), interface responsive (sidebar repliable sur mobile), contrastes conformes WCAG AA.
- Suggestions de questions sur l'écran d'accueil, pour rendre visibles les capacités réelles de l'assistant.

### Architecture

```
app.R                  Interface Shiny (UI + serveur), assemble tout le reste
01_donnees_api.R       Accès aux données : USDA FAS PSD, Banque Mondiale, Open-Meteo, CSV INSD
02_extraction.R        Extraction structurée de fiches techniques depuis du texte libre
03_tool_calling.R      Outils ellmer (analyse chiffrée, graphique) + prompt système
04_assemblage.R        Assemblage/tests manuels de bout en bout du Chat complet
05_rag.R               Pipeline RAG (ragnar) : fiches techniques, construction et connexion du store
06_rag_corpus.R        Second pipeline RAG : corpus d'études pré-découpé (JSON), store séparé (version 1)
www/styles.css         Styles (thèmes clair/sombre, responsive)
www/script.js          Interactions côté client (thème, édition, copie, export, recherche)
data/                  Fichier statique INSD
corpus_rag/            Fiches techniques locales + corpus.json (voir Installation)
```

Le modèle dispose de 8 outils : `analyser_production`, `generer_graphique_production` (USDA FAS PSD, niveau national), `obtenir_meteo` (Open-Meteo), `obtenir_indicateur_banque_mondiale` (contexte macro), `obtenir_donnees_insd` (seule source désagrégée par région/province, fichier statique), `rechercher_fiche_technique` (RAG, itinéraires techniques), `rechercher_etude_agricole` (RAG, études/rapports de politique agricole) et `extraire_fiche_technique` (structuration de texte libre). Le prompt système précise à chaque outil son rôle, sa source à citer, et interdit explicitement d'inventer un chiffre.

### Sources de données

| Source | Couverture | Fraîcheur |
|---|---|---|
| USDA FAS PSD | Production/rendement/superficie par culture, national | Mise à jour par l'USDA |
| Banque Mondiale | Indicateurs macro-agricoles, national | Mise à jour par la Banque Mondiale |
| Open-Meteo | Météo actuelle et prévisions | Temps réel |
| INSD | Disponibilité/pertes/ventes, national + région/province | Fichier statique 2023 (Enquête Permanente Agricole) |
| Fiches techniques (RAG) | Itinéraire cultural, doses d'engrais, ravageurs... | Statique (documents PDF sources) |
| Études agricoles (RAG) | Politique agricole, engrais, exportations, innovation, riziculture... | Statique (corpus JSON pré-découpé, 18 documents FAO/CGIAR/HAL/PRECEL Burkina) |

## Installation

Prérequis : R, et les paquets utilisés par l'app :

```r
install.packages(c(
  "shiny", "bslib", "ellmer", "htmltools", "later",
  "httr2", "dplyr", "tibble", "purrr", "ggplot2",
  "ragnar", "duckdb", "jsonlite"
))
```

Variables d'environnement requises (jamais en dur dans le code) :

- `GOOGLE_API_KEY` - clé Gemini (gratuite sur [aistudio.google.com/apikey](https://aistudio.google.com/apikey)), utilisée pour le chat, l'extraction structurée et les embeddings RAG.
- `FAS_API_KEY` - clé USDA FAS PSD (gratuite sur [api.data.gov/signup](https://api.data.gov/signup/)).

À définir par exemple dans `~/.Renviron` :

```
GOOGLE_API_KEY=votre_cle
FAS_API_KEY=votre_cle
```

Corpus RAG - 6 des 8 sources sont récupérées automatiquement par `ragnar` depuis leur URL au premier lancement. Deux (**mil** et **maïs**) doivent être déposées manuellement dans `corpus_rag/`, leur hébergeur d'origine bloquant les requêtes automatisées :

| Culture | URL à télécharger (clic droit → Enregistrer sous) | Nom de fichier exact attendu |
|---|---|---|
| Mil | [Fiche technique mil](https://agrivisionsahel.org/images/pub/Fiche-technique-de-production-et-post-production-du-mil.pdf) | `corpus_rag/Fiche-technique-de-production-et-post-production-du-mil.pdf` |
| Maïs | [Fiche technique maïs](https://agrivisionsahel.org/images/pub/Fiche-technique-Ma%C3%AFs-conventionnel.pdf) | `corpus_rag/Fiche-technique-Maïs-conventionnel.pdf` |

Corpus RAG (études) - `06_rag_corpus.R` a besoin d'un fichier `corpus_rag/corpus.json` (extraits déjà découpés, champs `chunk_id`/`text`/`source`/`source_institution`/`chunk_index`/`source_url`), non fourni dans ce dépôt (fichier volumineux, source externe). Sans ce fichier, `obtenir_store_rag_corpus()` renvoie `NULL` et l'app démarre sans l'outil `rechercher_etude_agricole`, comme pour tout store RAG indisponible.

## Lancement

Depuis la racine du projet :

```r
shiny::runApp()
```

Au premier lancement, les stores RAG se construisent automatiquement : `rag_store.duckdb` (téléchargement + découpage + embeddings des 8 fiches techniques, 1-2 minutes) et, si `corpus_rag/corpus.json` est présent, `rag_store_corpus.duckdb` (embeddings d'environ 4 500 extraits déjà découpés, par lots - plusieurs minutes). Les lancements suivants se connectent directement aux stores déjà construits. Si `ragnar`/`duckdb` est absent ou qu'une construction échoue, l'app démarre quand même, simplement sans l'outil de recherche documentaire correspondant pour la session (voir la console pour le diagnostic).

## Limites connues

- Aucun test automatisé dans ce dépôt.
- Données INSD figées sur l'Enquête Permanente Agricole 2023, sans mécanisme de rafraîchissement automatique.
- Les fiches mil et maïs sont des copies locales figées (voir [Installation](#installation)) : si la source d'origine est mise à jour, la copie locale ne suit pas automatiquement.
- Le corpus d'études (`06_rag_corpus.R`) écarte volontairement 3 des 21 documents du fichier source (un document générique en anglais, un document propre au Sénégal, un document hors périmètre agronomique) - voir `EXCLUSIONS_PAR_DEFAUT` dans le fichier pour la liste exacte et le raisonnement.
- Aucun déploiement à ce stade - l'app tourne en local via `shiny::runApp()`.
- Pas de bouton d'arrêt/régénération de réponse (l'appel au modèle est synchrone et bloquant), pas de saisie vocale, pas de retour utilisateur (pouce haut/bas).
