# =========================================================================
# Application Shiny : chatbot agricole Burkina Faso
# Interface personnalisee facon ChatGPT (noir/blanc, plusieurs discussions,
# edition d'un message, copie, bascule clair/sombre). Affichage entierement
# gere par nous-memes (pas shinychat::chat_ui()) a partir du tableau
# "echanges" tenu a jour dans server() - controle total sur le HTML produit,
# au prix du streaming caractere par caractere (chat_obj$chat() est
# synchrone : la session bloque pendant qu'une reponse se genere).
#
# Cles requises (variables d'environnement, jamais en dur) :
#   GOOGLE_API_KEY - modele Gemini (chat_google_gemini)
#   FAS_API_KEY    - donnees USDA FAS PSD (voir 01_donnees_api.R)
# =========================================================================

library(shiny)
library(bslib)
library(ellmer)
library(htmltools)
library(later)

EXECUTER_TESTS <- FALSE
source("02_extraction.R")      # chat_extraction, outil_extraire_fiche
source("03_tool_calling.R")    # outils + prompt_systeme_principal (source aussi 01_donnees_api.R)
source("05_rag.R")             # RAG fiches techniques (obtenir_store_rag), remplace l'ancien manuel statique
source("06_rag_corpus.R")      # RAG etudes/rapports (obtenir_store_rag_corpus), corpus pre-decoupe distinct

# Stores RAG connectes une seule fois au demarrage de l'app (lecture seule,
# partages entre toutes les discussions - pas besoin d'une copie par chat).
# Peuvent etre NULL (paquet manquant, pas de reseau...) : l'app doit
# demarrer quand meme, juste sans l'outil de recherche documentaire
# correspondant pour la session.
store_rag <- obtenir_store_rag()
store_rag_corpus <- obtenir_store_rag_corpus()

prompt_final <- prompt_systeme_principal

# Protection contre une fenetre de contexte qui grossirait indefiniment.
# gemini-3.5-flash accepte jusqu'a ~1 000 000 tokens (verifie sur la doc
# Google le 2026-07-25) : le risque n'est pas tant de heurter cette limite
# (il faudrait une discussion enorme) que de voir le COUT et la LATENCE
# grimper a chaque tour, puisque tout l'historique est renvoye a chaque
# appel. Seuil choisi avec une marge large, pour agir bien avant que ça ne
# devienne genant, pas juste avant la limite dure.
LIMITE_TOKENS_HISTORIQUE <- 200000
NB_ECHANGES_A_GARDER_APRES_TRONCATURE <- 6

# =========================================================================
# UI
# =========================================================================
ui <- page_sidebar(
  title = NULL,
  window_title = "Assistant agricole - Burkina Faso",
  fillable = TRUE,
  sidebar = sidebar(
    id = "barre_laterale_id",
    open = "desktop",  # ouverte sur ordinateur, fermee sur mobile (comportement natif bslib)
    width = 280,
    tags$div(
      class = "barre-laterale",
      tags$div(
        class = "conteneur-bascule-theme",
        tags$span(class = "libelle-bascule-theme", "Mode sombre"),
        tags$button(
          id = "bouton-bascule-theme", class = "interrupteur-theme",
          role = "switch", `aria-checked` = "true",
          tags$span(class = "curseur-interrupteur")
        )
      ),
      tags$button(
        id = "bouton-nouvelle-discussion", class = "bouton-nouvelle-discussion",
        onclick = "Shiny.setInputValue('nouvelle_discussion_demandee', Date.now(), {priority:'event'});",
        HTML("&#43;&nbsp;Nouvelle discussion")
      ),
      tags$input(
        type = "text", id = "recherche-discussions", class = "recherche-discussions",
        placeholder = "Rechercher une discussion..."
      ),
      uiOutput("liste_discussions"),
      tags$div(
        class = "pied-sidebar",
        tags$button(
          id = "bouton-exporter-discussion", class = "bouton-exporter-discussion",
          "Exporter cette discussion (.txt)"
        )
      )
    )
  ),
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css"),
    tags$script(src = "script.js")
  ),
  tags$div(
    class = "zone-conversation",
    uiOutput("zone_messages"),
    tags$div(
      class = "barre-saisie-conteneur",
      tags$div(
        class = "barre-saisie",
        tags$textarea(
          id = "zone-saisie", class = "champ-saisie", rows = 1,
          placeholder = "Ecrivez un message..."
        ),
        tags$button(
          id = "bouton-envoyer", class = "bouton-envoyer",
          HTML('<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2.2" stroke-linecap="round" stroke-linejoin="round"><line x1="22" y1="2" x2="11" y2="13"></line><polygon points="22 2 15 22 11 13 2 9 22 2"></polygon></svg>')
        )
      ),
      tags$div(
        class = "note-pied",
        "Reponses generees par un modele de langage : verifiez les informations importantes."
      )
    )
  )
)

# =========================================================================
# SERVER
# =========================================================================
server <- function(input, output, session) {

  # --- Etat : plusieurs discussions possibles dans la meme session -------
  # (barre laterale). Un objet Chat ellmer distinct PAR DISCUSSION : le
  # point de vigilance historique (un Chat par utilisateur, pas partage)
  # est donc respecte, et pousse un cran plus loin (un Chat par onglet de
  # discussion, pas seulement par utilisateur).
  conversations <- reactiveValues()
  ordre_discussions <- reactiveVal(character(0))
  id_actif <- reactiveVal(NULL)
  en_train_d_ecrire <- reactiveVal(FALSE)

  nouvel_identifiant <- function() {
    paste0("d", as.integer(Sys.time()), "_", sample(1000:9999, 1))
  }

  creer_conversation <- function() {
    depot_carte <- new.env(parent = emptyenv())
    depot_carte$html <- NULL

    chat_obj <- chat_google_gemini(system_prompt = prompt_final)
    chat_obj$register_tool(outil_analyser_production)
    chat_obj$register_tool(construire_outil_graphique(depot_carte))
    chat_obj$register_tool(outil_meteo)
    chat_obj$register_tool(outil_contexte_macro)
    chat_obj$register_tool(outil_securite_alimentaire)
    chat_obj$register_tool(outil_extraire_fiche)
    if (!is.null(store_rag)) {
      ragnar_register_tool_retrieve(
        chat_obj, store_rag,
        name = "rechercher_fiche_technique",
        store_description = paste(
          "fiches techniques agricoles (sorgho, mil, mais, riz, coton) :",
          "itineraire cultural, semis, engrais, maladies, recolte, couts de",
          "production ; + conservation des eaux et des sols (technique du",
          "Zai) ; + stockage et conservation post-recolte (maïs, sacs PICS) ;",
          "+ lutte contre la chenille legionnaire d'automne (maïs). A",
          "utiliser pour toute question de savoir-faire agronomique (PAS",
          "pour des chiffres de production/meteo/securite alimentaire : voir",
          "les autres outils)."
        )
      )
    }
    if (!is.null(store_rag_corpus)) {
      ragnar_register_tool_retrieve(
        chat_obj, store_rag_corpus,
        name = "rechercher_etude_agricole",
        store_description = paste(
          "etudes, rapports et analyses de politique agricole sur le",
          "Burkina Faso (engrais, exportations, innovation agricole,",
          "riziculture, transformation agricole, chenille legionnaire,",
          "maraichage urbain, technique du Zai) - a distinguer de",
          "rechercher_fiche_technique qui couvre l'itineraire cultural",
          "pratique (semis, doses, recolte)."
        )
      )
    }

    list(
      id = nouvel_identifiant(),
      titre = "Nouvelle discussion",
      chat_obj = chat_obj,
      depot_carte = depot_carte,
      # Chaque element : list(user_texte=, assistant_texte=, carte_html=,
      # n_turns_avant=). n_turns_avant = nombre de tours ellmer existant
      # juste avant cet echange ; sert a tronquer proprement l'historique
      # quand l'utilisateur modifie ce message plus tard.
      echanges = list()
    )
  }

  demarrer_nouvelle_discussion <- function() {
    conv <- creer_conversation()
    conversations[[conv$id]] <- conv
    ordre_discussions(c(conv$id, ordre_discussions()))
    id_actif(conv$id)
  }

  # Discussion initiale au chargement de l'appli. isolate() est indispensable
  # ici : ordre_discussions() (lecture d'un reactiveVal) refuse de s'executer
  # hors d'un contexte reactif actif (observer, render...), or ce premier
  # appel a lieu directement dans le corps de server(), avant toute
  # invalidation - isolate() permet cette lecture sans creer de dependance.
  isolate(demarrer_nouvelle_discussion())

  observeEvent(input$nouvelle_discussion_demandee, {
    demarrer_nouvelle_discussion()
  })

  observeEvent(input$conversation_selectionnee, {
    id <- input$conversation_selectionnee$id
    req(id, !is.null(conversations[[id]]))
    id_actif(id)
  })

  observeEvent(input$conversation_supprimee, {
    id <- input$conversation_supprimee$id
    req(id, !is.null(conversations[[id]]))
    conversations[[id]] <- NULL
    ordre_discussions(setdiff(ordre_discussions(), id))
    if (identical(id_actif(), id)) {
      restantes <- ordre_discussions()
      if (length(restantes) == 0) {
        demarrer_nouvelle_discussion()
      } else {
        id_actif(restantes[1])
      }
    }
  })

  # --- Barre laterale : liste des discussions -----------------------------
  output$liste_discussions <- renderUI({
    ids <- ordre_discussions()
    actif <- id_actif()
    items <- lapply(ids, function(id) {
      conv <- conversations[[id]]
      if (is.null(conv)) return(NULL)
      tags$div(
        class = paste("item-discussion", if (identical(id, actif)) "actif" else ""),
        `data-id` = id,
        tags$span(class = "titre-discussion", conv$titre),
        tags$button(class = "supprimer-discussion", title = "Supprimer cette discussion", HTML("&times;"))
      )
    })
    tags$div(class = "liste-discussions", items)
  })

  # --- Construction du HTML d'un message utilisateur (avec edition) -------
  bloc_message_utilisateur <- function(idx, texte) {
    tags$div(
      class = "bloc-message role-user",
      tags$div(
        class = "groupe-bulle", `data-idx` = idx,
        tags$div(
          class = "vue-affichage", `data-copy-text` = texte,
          tags$div(class = "bulle-message", texte),
          tags$div(
            class = "barre-actions-message",
            tags$button(
              class = "bouton-action-message", `data-action` = "copier",
              tags$span(class = "libelle-action", "Copier")
            ),
            tags$button(
              class = "bouton-action-message", `data-action` = "editer", `data-idx` = idx,
              tags$span(class = "libelle-action", "Modifier")
            )
          )
        ),
        tags$div(
          class = "zone-edition-message", style = "display:none;",
          tags$textarea(texte),
          tags$div(
            class = "actions-edition",
            tags$button(class = "btn-annuler-edition", `data-idx` = idx, "Annuler"),
            tags$button(class = "btn-enregistrer-edition", `data-idx` = idx, "Enregistrer")
          )
        )
      )
    )
  }

  # --- Construction du HTML d'un message assistant (texte + graphique) ---
  bloc_message_assistant <- function(texte, carte_html) {
    contenu_markdown <- tryCatch(
      HTML(shiny::markdown(texte)),
      error = function(e) tags$p(style = "white-space: pre-wrap;", texte)
    )
    carte <- if (!is.null(carte_html)) HTML(carte_html) else NULL
    tags$div(
      class = "bloc-message role-assistant",
      tags$div(
        class = "groupe-bulle", `data-copy-text` = texte,
        tags$div(class = "bulle-message", contenu_markdown, carte),
        tags$div(
          class = "barre-actions-message",
          tags$button(
            class = "bouton-action-message", `data-action` = "copier",
            tags$span(class = "libelle-action", "Copier")
          )
        )
      )
    )
  }

  # --- Rendu du fil de messages de la discussion active -------------------
  output$zone_messages <- renderUI({
    id <- id_actif()
    req(id)
    conv <- conversations[[id]]
    req(conv)
    echanges <- conv$echanges

    if (length(echanges) == 0 && !en_train_d_ecrire()) {
      # Suggestions cliquables : rendent visibles les capacites reelles de
      # l'assistant (outils production/meteo/securite alimentaire/fiches
      # techniques) au lieu de laisser l'utilisateur deviner quoi demander.
      suggestions <- c(
        "Quelle a ete la production de sorgho au Burkina Faso ces 5 dernieres annees ?",
        "Quelle est la meteo prevue a Ouagadougou cette semaine ?",
        "Quel engrais et quelle dose pour la culture du mais ?",
        "Quelles sont les pertes post-recolte de mais dans les Hauts-Bassins ?"
      )
      return(tags$div(
        id = "fil-messages", class = "fil-messages",
        tags$div(
          class = "accueil-vide",
          "Comment puis-je vous aider aujourd'hui ?",
          tags$div(
            class = "grille-suggestions",
            lapply(suggestions, function(q) {
              tags$button(class = "suggestion-question", `data-question` = q, q)
            })
          )
        )
      ))
    }

    blocs <- list()
    for (k in seq_along(echanges)) {
      if (!is.null(conv$contexte_tronque_a) && k == conv$contexte_tronque_a) {
        blocs[[length(blocs) + 1]] <- tags$div(
          class = "repere-troncature",
          "Messages plus anciens retires du contexte transmis au modele (toujours visibles ici)"
        )
      }
      ech <- echanges[[k]]
      blocs[[length(blocs) + 1]] <- bloc_message_utilisateur(k, ech$user_texte)
      if (!is.null(ech$assistant_texte)) {
        blocs[[length(blocs) + 1]] <- bloc_message_assistant(ech$assistant_texte, ech$carte_html)
      }
    }
    if (en_train_d_ecrire()) {
      blocs[[length(blocs) + 1]] <- tags$div(
        class = "bloc-message role-assistant",
        tags$div(
          class = "indicateur-frappe",
          tags$div(class = "points-frappe", tags$span(), tags$span(), tags$span())
        )
      )
    }
    tags$div(id = "fil-messages", class = "fil-messages", blocs)
  })

  # --- Envoi d'un message : affichage optimiste puis appel differe -------
  # (differe d'un tick via later() pour que Shiny ait le temps d'afficher
  # la bulle utilisateur + l'indicateur de frappe AVANT l'appel bloquant
  # a chat_obj$chat()).
  traiter_nouveau_message <- function(id, texte) {
    conv <- conversations[[id]]
    req(conv)

    if (length(conv$echanges) == 0) {
      titre <- substr(texte, 1, 42)
      if (nchar(texte) > 42) titre <- paste0(titre, "...")
      conv$titre <- titre
    }
    conv$echanges <- c(conv$echanges, list(list(
      user_texte = texte, assistant_texte = NULL, carte_html = NULL, n_turns_avant = NA
    )))
    conversations[[id]] <- conv
    en_train_d_ecrire(TRUE)

    later::later(function() {
      isolate(repondre_maintenant(id, texte))
    }, delay = 0.05)
  }

  # --- Troncature de l'historique quand le contexte devient trop lourd ---
  # Chat$get_tokens() (ellmer) renvoie une ligne par tour assistant, avec le
  # nombre de tokens d'entree REELLEMENT factures par l'API pour ce tour -
  # c'est la mesure la plus fiable de la taille actuelle du contexte (pas
  # une estimation approximative cote R). On tronque par EXCHANGE complet
  # (pas par tour ellmer isole), en reutilisant n_turns_avant - le meme
  # decoupage deja etabli par la fonctionnalite d'edition de message plus
  # bas - pour ne jamais couper un enchainement d'appels d'outils en deux.
  # L'historique AFFICHE a l'ecran n'est pas touche : seul ce que le modele
  # voit encore dans son contexte retrecit. conv$contexte_tronque_a retient
  # l'indice du premier echange encore visible par le modele, pour afficher
  # un repere discret dans le fil (voir output$zone_messages).
  tronquer_historique_si_necessaire <- function(conv) {
    jetons <- conv$chat_obj$get_tokens()
    if (nrow(jetons) == 0) return(conv)
    dernier_input <- utils::tail(jetons$input, 1)
    if (is.na(dernier_input) || dernier_input < LIMITE_TOKENS_HISTORIQUE) return(conv)

    echanges <- conv$echanges
    n <- length(echanges)
    if (n <= NB_ECHANGES_A_GARDER_APRES_TRONCATURE) return(conv)  # pas assez d'echanges pour que ça vaille le coup

    premier_a_garder <- n - NB_ECHANGES_A_GARDER_APRES_TRONCATURE + 1
    n_avant <- echanges[[premier_a_garder]]$n_turns_avant
    if (is.null(n_avant) || is.na(n_avant)) return(conv)  # securite : limite non renseignee, on ne touche a rien

    tours_actuels <- conv$chat_obj$get_turns()
    limite <- min(n_avant, length(tours_actuels))
    conv$chat_obj$set_turns(if (limite >= length(tours_actuels)) list() else tours_actuels[(limite + 1):length(tours_actuels)])
    conv$contexte_tronque_a <- premier_a_garder
    conv
  }

  repondre_maintenant <- function(id, texte) {
    conv <- conversations[[id]]
    if (is.null(conv)) { en_train_d_ecrire(FALSE); return(invisible(NULL)) }

    n_avant <- length(conv$chat_obj$get_turns())
    reponse <- tryCatch(
      conv$chat_obj$chat(texte),
      error = function(e) {
        paste(
          "Desole, une erreur est survenue lors de l'appel au modele :",
          conditionMessage(e)
        )
      }
    )

    carte_html <- conv$depot_carte$html
    conv$depot_carte$html <- NULL  # on consomme le depot, pour ne pas le reutiliser au tour suivant

    echanges <- conv$echanges
    dernier <- length(echanges)
    if (dernier > 0) {
      echanges[[dernier]]$assistant_texte <- reponse
      echanges[[dernier]]$carte_html <- carte_html
      echanges[[dernier]]$n_turns_avant <- n_avant
      conv$echanges <- echanges
    }
    conv <- tronquer_historique_si_necessaire(conv)
    conversations[[id]] <- conv
    en_train_d_ecrire(FALSE)
  }

  observeEvent(input$message_envoye, {
    req(!en_train_d_ecrire())  # evite un second envoi pendant qu'une reponse est en cours
    texte <- trimws(input$message_envoye$texte)
    req(nchar(texte) > 0)
    id <- id_actif()
    req(id)
    traiter_nouveau_message(id, texte)
  })

  # --- Modification d'un message passe : tronque puis regenere -----------
  observeEvent(input$message_edite, {
    req(!en_train_d_ecrire())  # on ne modifie pas un message tant qu'une reponse est en cours
    idx <- suppressWarnings(as.integer(input$message_edite$index))
    nouveau_texte <- trimws(input$message_edite$texte)
    req(!is.na(idx), nchar(nouveau_texte) > 0)

    id <- id_actif()
    req(id)
    conv <- conversations[[id]]
    req(conv, idx >= 1, idx <= length(conv$echanges))
    # L'echange edite doit etre complet (n_turns_avant renseigne) : on ne
    # modifie jamais l'echange en cours de generation.
    req(!is.na(conv$echanges[[idx]]$n_turns_avant))

    n_avant <- conv$echanges[[idx]]$n_turns_avant
    tours_actuels <- conv$chat_obj$get_turns()
    limite <- if (is.na(n_avant)) 0 else min(n_avant, length(tours_actuels))
    conv$chat_obj$set_turns(if (limite == 0) list() else tours_actuels[seq_len(limite)])

    conv$echanges <- conv$echanges[seq_len(idx - 1)]
    conversations[[id]] <- conv

    traiter_nouveau_message(id, nouveau_texte)
  })
}

shinyApp(ui, server)
