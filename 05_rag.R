# =========================================================================
# RAG : recherche documentaire dans 8 fiches techniques agricoles (5
# cultures + conservation eau/sol + stockage post-recolte + ravageur du
# mais), remplace l'ancien manuel statique.
#
# CAS PARTICULIER Mil et Mais : leur source la plus pertinente
# (agrivisionsahel.org) bloque systematiquement les requetes de ragnar
# (RemoteDisconnected/403 confirmes le 2026-07-25), alors que le contenu est
# lisible par un navigateur classique - blocage anti-bot cote serveur (User-
# Agent probablement), pas un lien mort. read_as_markdown() n'expose pas de
# parametre pour personnaliser les en-tetes de requete (verifie sur la doc).
# Solution retenue : les 2 PDF sont telecharges MANUELLEMENT (navigateur) et
# deposes dans corpus_rag/, puis SOURCES_RAG pointe vers ces fichiers locaux
# au lieu de l'URL. ragnar continue de faire tout le travail de lecture/
# conversion/decoupage lui-meme (read_as_markdown accepte un chemin local
# aussi bien qu'une URL) - seul le transport reseau initial est contourne.
#
# ragnar telecharge et convertit chaque document (URL ou fichier local) via
# read_as_markdown() (pas de copie/paraphrase manuelle du contenu par mes
# soins). ragnar_store_ingest() fait en une passe : lecture + decoupage +
# insertion + index, pour toutes les sources a la fois.
#
# Decoupage (markdown_chunk, appele par ragnar_store_ingest) : ~1600
# caracteres par extrait (environ 400 tokens / 1 page), chevauchement de
# 50% entre extraits consecutifs, points de coupe "aimantes" vers la
# frontiere la plus proche dans cet ordre de preference : titre > paragraphe
# > phrase > ligne > mot > caractere. Ni un decoupage brut par nombre de
# tokens, ni un decoupage purement semantique : un compromis taille/sens.
#
# Embeddings Google Gemini (meme cle que le chat, GOOGLE_API_KEY).
#
# A executer UNE FOIS pour construire rag_store.duckdb (relancer seulement
# si le corpus change, en supprimant d'abord le fichier .duckdb existant).
#
# ATTENTION : API verifiee sur la doc en ligne (ragnar 0.3.0) le jour de
# l'ecriture, mais pas testee en conditions reelles - a confirmer en
# lancant ce fichier. La source "chenille légionnaire" (FAO) n'a en plus
# pas pu etre relue par moi (PDF non extrait par mon outil) : si son
# ingestion echoue specifiquement, ce sera sans doute la cause.
#
# Le RAG est OPTIONNEL au demarrage de l'app : si le paquet ragnar/duckdb
# est absent, ou si la construction echoue (pas de reseau, cle API,
# document source injoignable...), obtenir_store_rag() renvoie NULL plutot
# que de faire planter toute l'application - voir app.R, qui desactive
# alors juste l'outil rechercher_fiche_technique pour la session.
# =========================================================================
RAGNAR_DISPONIBLE <- requireNamespace("ragnar", quietly = TRUE) &&
  requireNamespace("duckdb", quietly = TRUE)
if (RAGNAR_DISPONIBLE) library(ragnar)

SOURCES_RAG <- c(
  "Sorgho"              = "https://ag.purdue.edu/department/agecon/_docs/international-programs/ipim-sahel-french/fiche-technique-sorgo.pdf",
  # Fichiers locaux (voir explication en tete de fichier) : a telecharger
  # manuellement depuis les URL d'origine ci-dessous et deposer tel quel
  # (meme PDF, non modifie) dans corpus_rag/ avant de construire le store.
  #   Mil  -> https://agrivisionsahel.org/images/pub/Fiche-technique-de-production-et-post-production-du-mil.pdf
  #   Mais -> https://agrivisionsahel.org/images/pub/Fiche-technique-Ma%C3%AFs-conventionnel.pdf
  "Mil"                 = "corpus_rag/Fiche-technique-de-production-et-post-production-du-mil.pdf",
  "Mais"                = "corpus_rag/Fiche-technique-Maïs-conventionnel.pdf",
  "Riz"                 = "https://louvaincooperation.org/sites/default/files/2019-03/89k-Fiche%20Techniques%20Agricole%20(production%20riz).pdf",
  "Coton"               = "https://www.slire.net/download/1825/guide-coton-bio-afrique_helvetas_08_1_.pdf",
  "Conservation_eau_sol_zai" = "https://projet.oss-online.org/LCD/images/Fiche_za%C3%AF_manuel_Burkina.pdf",
  "Stockage_post_recolte_mais" = "https://ifdc.org/wp-content/uploads/2019/07/FICHES-TECHNIQUE-2-STOCKAGE-ET-CONSERVATION-DU-MAI%CC%88S-STORAGE-AND-CONSERVATION-OF-MAIZE.pdf",
  # Ancienne URL FAO abandonnee (403 Forbidden confirme en conditions
  # reelles le 2026-07-25) : remplacee par un rapport de la Direction de la
  # Protection des Vegetaux du Burkina Faso, specifique au pays, verifie
  # accessible et pertinent (methodes de lutte mecanique/chimique).
  "Ravageur_chenille_legionnaire" = "https://www.ippc.int/static/media/files/cn_publication/2019/05/15/Rapport_chenille_2018_vf.pdf"
)

CHEMIN_STORE_RAG <- "rag_store.duckdb"

# --- Construction du store (telechargement + decoupage + embeddings) -----
# Ingestion source par source (pas un seul appel groupe sur les 8 URL) : le
# comportement de ragnar_store_ingest() quand UN worker echoue parmi
# plusieurs n'est pas documente (voir ragnar.tidyverse.org). On isole donc
# chaque source dans son propre tryCatch pour ne pas perdre tout le corpus
# a cause d'un seul document injoignable (ex : la fiche FAO, non relue au
# prealable - voir avertissement en tete de fichier) ; l'index n'est
# construit qu'une fois, a la fin, sur tout ce qui a pu etre ingere.
construire_store_rag <- function() {
  store <- ragnar_store_create(
    CHEMIN_STORE_RAG,
    # embed_google_gemini() lit par defaut la variable GEMINI_API_KEY (nom
    # impose par ragnar), alors que le reste du projet utilise GOOGLE_API_KEY
    # (nom impose par ellmer/chat_google_gemini) : meme cle, meme API
    # (generativelanguage.googleapis.com), juste un nom de variable
    # differant d'un paquet a l'autre. On la repasse donc explicitement pour
    # ne pas avoir a dupliquer la cle sous deux noms.
    embed = \(x) embed_google_gemini(x, api_key = Sys.getenv("GOOGLE_API_KEY")),
    name = "fiches_agricoles",
    title = "Fiches techniques agricoles Burkina Faso/Sahel (5 cultures, conservation eau/sol, stockage, ravageurs)",
    overwrite = TRUE
  )

  echecs <- character(0)
  for (nom in names(SOURCES_RAG)) {
    reussi <- tryCatch(
      { ragnar_store_ingest(store, SOURCES_RAG[[nom]], build_index = FALSE); TRUE },
      error = function(e) {
        message("Source RAG ignoree (", nom, ") : ", conditionMessage(e))
        FALSE
      }
    )
    if (!reussi) echecs <- c(echecs, nom)
  }
  if (length(echecs) == length(SOURCES_RAG)) {
    stop("Aucune des ", length(SOURCES_RAG), " sources n'a pu etre ingeree - store RAG vide.")
  }
  if (length(echecs) > 0) {
    message(
      length(echecs), "/", length(SOURCES_RAG), " source(s) ignoree(s) : ",
      paste(echecs, collapse = ", "), ". Le store est construit avec les autres."
    )
  }
  ragnar_store_build_index(store)
  store
}

# --- Connexion en lecture seule (utilisee par app.R a chaque lancement) --
# Renvoie NULL (au lieu de stopper l'app) si ragnar/duckdb est absent, ou
# si la construction/connexion echoue pour toute autre raison (pas de
# reseau, cle API manquante, etc.).
obtenir_store_rag <- function() {
  if (!RAGNAR_DISPONIBLE) {
    message("RAG desactive : paquet 'ragnar' ou 'duckdb' non installe (install.packages(c(\"ragnar\", \"duckdb\"))).")
    return(NULL)
  }
  tryCatch(
    {
      if (!file.exists(CHEMIN_STORE_RAG)) construire_store_rag()
      ragnar_store_connect(CHEMIN_STORE_RAG, read_only = TRUE)
    },
    error = function(e) {
      message("RAG desactive : echec de construction/connexion du store - ", conditionMessage(e))
      NULL
    }
  )
}

# --- Test manuel : construit le store si absent, teste une recherche -----
if (!exists("EXECUTER_TESTS")) EXECUTER_TESTS <- TRUE

if (EXECUTER_TESTS) {
  store_rag <- obtenir_store_rag()
  if (is.null(store_rag)) {
    message("Test RAG saute (store indisponible - voir message ci-dessus).")
  } else {
    print(ragnar_retrieve(store_rag, "dose d'engrais pour le mais"))
  }
}
