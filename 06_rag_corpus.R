# =========================================================================
# RAG (corpus complementaire) : ingestion d'un corpus DEJA decoupe (JSON,
# champs chunk_id/text/source/source_institution/chunk_index/source_url),
# distinct du corpus de 05_rag.R (fiches techniques telechargees et
# decoupees par ragnar lui-meme depuis des PDF/URL bruts).
#
# == Pourquoi un store separe (et pas un ajout au store de 05_rag.R) ==
# ragnar_store_create() cree par defaut un store version 2 (documents +
# plages de chunks), qui attend des chunks produits par markdown_chunk() a
# partir d'un MarkdownDocument COMPLET (avec positions reelles dans le
# texte source). Un JSON deja decoupe n'a pas cette structure (pas de
# document source entier, pas de positions). A l'inverse, un store
# version = 1 (chunks plats) accepte directement un data.frame avec une
# colonne text (+ colonnes libres via extra_cols) - c'est exactement le
# format de ce JSON. Verifie sur la doc officielle :
#   ragnar.tidyverse.org/reference/ragnar_store_create.html
#   ragnar.tidyverse.org/reference/ragnar_store_insert.html
# Consequence : ragnar_store_ingest() (utilise par 05_rag.R) ne supporte
# QUE les stores version 2 - impossible de reutiliser telle quelle la
# fonction d'ingestion existante ici. D'ou un second fichier, un second
# store (rag_store_corpus.duckdb) et un second outil ellmer, plutot qu'un
# ajout au store existant.
#
# == Curation ==
# Le corpus source (21 documents, 4671 extraits, institutions : FAO,
# CGIAR, HAL, PRECEL Burkina, African Scientific Journal, Univ. de Liege)
# est tres majoritairement pertinent et specifique au Burkina Faso, mais
# 3 documents sont ecartes PAR DEFAUT du perimetre de ce chatbot (choix
# valide avec l'utilisateur) :
#   - "Gender-smart agriculture" (CGIAR, 321 extraits) : document
#     generique (pas specifique au Burkina Faso), entierement en ANGLAIS -
#     dans un chatbot qui repond en francais, ses extraits degraderaient
#     la coherence linguistique du contexte transmis au modele.
#   - "Adaptation au climat de mil/sorgho" (HAL, 172 extraits) : porte sur
#     le NORD-EST DU SENEGAL, pas le Burkina Faso - risque de generaliser
#     a tort des resultats senegalais (pluviometrie, varietes locales
#     differentes) a un contexte burkinabe.
#   - "Microcredit et inegalite de revenus au Burkina Faso" (African
#     Scientific Journal, 140 extraits) : sujet economie/finance, hors
#     perimetre agronomique du chatbot (aucun outil ne traite le credit).
# Modifier EXCLUSIONS_PAR_DEFAUT ci-dessous pour changer ce choix.
#
# Nettoyage supplementaire applique : 31 doublons de texte EXACTS constates
# dans le JSON source sont retires (memes extraits presents deux fois).
#
# == Risque signale (pas suppose) ==
# La documentation officielle des limites du palier gratuit Gemini
# (ai.google.dev/gemini-api/docs/rate-limits) renvoie vers un tableau
# variable par projet/compte plutot qu'un chiffre fixe pour le modele
# d'embedding : impossible de garantir un debit precis. L'insertion se
# fait donc par LOTS avec pause, et chaque lot est isole dans son propre
# tryCatch (meme logique de resilience que 05_rag.R), plutot que de
# supposer une limite optimiste et risquer un echec total sur 4671
# extraits.
#
# == Piege reel rencontre ==
# ragnar_store_create(extra_cols = ...) refuse une colonne nommee
# "chunk_id" : ce nom est reserve en interne par ragnar pour son propre
# schema de stockage des chunks (erreur constatee en conditions reelles :
# "schema must not contain a column called chunk_id", pas documentee sur
# ragnar.tidyverse.org). L'identifiant d'origine du JSON est donc conserve
# sous le nom id_extrait, jamais chunk_id.
#
# == Dependance ==
# jsonlite pour lire le fichier JSON (voir install.packages() du README).
#
# A executer par l'utilisateur (necessite GOOGLE_API_KEY, reseau, et un
# temps de construction plus long que 05_rag.R : ~4600 extraits a
# embedder, meme avec des lots de 100 et une pause de 2s entre lots, soit
# plusieurs minutes).
# =========================================================================

RAGNAR_DISPONIBLE <- requireNamespace("ragnar", quietly = TRUE) &&
  requireNamespace("duckdb", quietly = TRUE)
if (RAGNAR_DISPONIBLE) library(ragnar)

CHEMIN_CORPUS_JSON <- "corpus_rag/corpus.json"
CHEMIN_STORE_RAG_CORPUS <- "rag_store_corpus.duckdb"

EXCLUSIONS_PAR_DEFAUT <- c(
  "126_24400c65.pdf", # Gender-smart agriculture (CGIAR, anglais, generique)
  "136_1018b3c4.pdf", # Adaptation climat mil/sorgho (Senegal, pas Burkina)
  "131_13ca466f.pdf"  # Microcredit et inegalite de revenus (hors agronomie)
)

# --- Chargement + nettoyage du JSON pre-decoupe ---------------------------
.charger_corpus_json <- function(chemin = CHEMIN_CORPUS_JSON,
                                  exclusions = EXCLUSIONS_PAR_DEFAUT) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Le paquet 'jsonlite' est requis (install.packages(\"jsonlite\")).")
  }
  if (!file.exists(chemin)) {
    stop("Corpus JSON introuvable : ", chemin)
  }

  brut <- jsonlite::fromJSON(chemin, simplifyDataFrame = TRUE)
  chunks <- as.data.frame(brut, stringsAsFactors = FALSE)

  avant <- nrow(chunks)
  chunks <- chunks[!(chunks$source %in% exclusions), ]
  chunks <- chunks[!duplicated(chunks$text), ]
  chunks <- chunks[nchar(trimws(chunks$text)) >= 20, ]
  message(
    "Corpus JSON : ", avant, " extraits charges, ", nrow(chunks),
    " retenus apres exclusions/dedoublonnage/nettoyage."
  )

  data.frame(
    text                = chunks$text,
    origin              = chunks$source,
    source_institution  = chunks$source_institution,
    source_url          = chunks$source_url,
    id_extrait          = chunks$chunk_id, # "chunk_id" est reserve par ragnar, voir "Piege reel rencontre"
    stringsAsFactors    = FALSE
  )
}

# --- Construction du store (version 1 : chunks plats deja prets) ---------
# Insertion par lots (pas un seul appel groupe sur ~4600 extraits) : voir
# "Risque signale" en tete de fichier. Chaque lot est isole dans son
# propre tryCatch, meme logique de resilience que construire_store_rag()
# dans 05_rag.R (un echec partiel ne doit pas faire perdre tout le corpus).
construire_store_rag_corpus <- function(taille_lot = 100, pause_secondes = 2) {
  chunks <- .charger_corpus_json()

  store <- ragnar_store_create(
    CHEMIN_STORE_RAG_CORPUS,
    # Meme remarque que dans 05_rag.R : embed_google_gemini() lit par
    # defaut GEMINI_API_KEY (convention ragnar), on repasse explicitement
    # GOOGLE_API_KEY (convention ellmer/projet) pour n'avoir qu'une cle.
    embed = \(x) embed_google_gemini(x, api_key = Sys.getenv("GOOGLE_API_KEY")),
    version = 1,
    extra_cols = data.frame(
      source_institution = character(),
      source_url          = character(),
      id_extrait           = character(), # jamais "chunk_id" (reserve par ragnar)
      stringsAsFactors     = FALSE
    ),
    name = "publications_agricoles",
    title = "Etudes et rapports agricoles/socio-economiques sur le Burkina Faso (FAO, CGIAR, HAL, PRECEL Burkina)",
    overwrite = TRUE
  )

  n <- nrow(chunks)
  if (n == 0) stop("Aucun extrait a inserer apres nettoyage - store non construit.")

  bornes <- seq(1, n, by = taille_lot)
  echecs <- 0L
  for (debut in bornes) {
    fin <- min(debut + taille_lot - 1, n)
    lot <- chunks[debut:fin, ]
    ok <- tryCatch(
      { ragnar_store_insert(store, lot); TRUE },
      error = function(e) {
        message("Lot ", debut, "-", fin, " ignore : ", conditionMessage(e))
        FALSE
      }
    )
    if (!ok) echecs <- echecs + 1L
    Sys.sleep(pause_secondes)
  }
  if (echecs == length(bornes)) {
    stop("Aucun lot n'a pu etre insere - store corpus vide.")
  }
  if (echecs > 0) {
    message(echecs, "/", length(bornes), " lot(s) ignore(s) sur erreur (voir messages ci-dessus).")
  }
  ragnar_store_build_index(store)
  store
}

# --- Connexion en lecture seule (utilisee par app.R a chaque lancement) --
# Bug reel rencontre : si construire_store_rag_corpus() echoue APRES avoir
# cree le fichier .duckdb (schema pose mais donnees non inserees, ex :
# nom de colonne invalide, coupure reseau en cours d'insertion...),
# file.exists() renvoie quand meme TRUE au lancement suivant -> la
# reconstruction est sautee a tort, et ragnar_store_connect() echoue avec
# une erreur peu explicite ("Store must be created with
# ragnar_store_create()") sur ce fichier partiel. On supprime donc le
# fichier partiel des qu'une erreur est attrapee ici, pour que le PROCHAIN
# lancement retente une construction complete au lieu de rester bloque
# indefiniment sur le meme fichier casse.
obtenir_store_rag_corpus <- function() {
  if (!RAGNAR_DISPONIBLE) {
    message("RAG corpus desactive : paquet 'ragnar' ou 'duckdb' non installe.")
    return(NULL)
  }
  tryCatch(
    {
      if (!file.exists(CHEMIN_STORE_RAG_CORPUS)) construire_store_rag_corpus()
      ragnar_store_connect(CHEMIN_STORE_RAG_CORPUS, read_only = TRUE)
    },
    error = function(e) {
      message("RAG corpus desactive : echec de construction/connexion - ", conditionMessage(e))
      if (file.exists(CHEMIN_STORE_RAG_CORPUS)) {
        message("Fichier store partiel/corrompu supprime : reconstruction au prochain lancement.")
        unlink(CHEMIN_STORE_RAG_CORPUS)
        unlink(paste0(CHEMIN_STORE_RAG_CORPUS, ".wal"))
      }
      NULL
    }
  )
}

# --- Test manuel : construit le store si absent, teste une recherche -----
if (!exists("EXECUTER_TESTS")) EXECUTER_TESTS <- TRUE

if (EXECUTER_TESTS) {
  store_rag_corpus <- obtenir_store_rag_corpus()
  if (is.null(store_rag_corpus)) {
    message("Test RAG corpus saute (store indisponible - voir message ci-dessus).")
  } else {
    print(ragnar_retrieve(store_rag_corpus, "prix des engrais chimiques pour les producteurs"))
  }
}
