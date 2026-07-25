# =========================================================================
# Outils ellmer : analyse chiffree, graphique, sur les donnees API
# nationales (Burkina Faso) de 01_donnees_api.R.
#
# Pivot vs l'ancienne version : plus de dimension "region" (les API
# publiques ne couvrent le Burkina Faso qu'au niveau national), donc les
# fonctions sont plus simples qu'avant (une seule serie a tracer, pas de
# palette multi-regions).
# =========================================================================
library(ellmer)
library(dplyr)
library(ggplot2)
library(tibble)
library(htmltools)

source("01_donnees_api.R")

# =========================================================================
# Analyse chiffree : production totale, rendement moyen, evolution
# =========================================================================
analyser_production <- function(culture, annee_debut, annee_fin) {
  tryCatch(
    {
      donnees <- obtenir_production_usda(culture, annee_debut, annee_fin)
      if (any(c("erreur", "message") %in% names(donnees)) || nrow(donnees) == 0) {
        return(donnees)
      }

      valides <- donnees |> filter(!is.na(Production_tonnes))
      evolution <- if (nrow(valides) >= 2 && dplyr::first(valides$Production_tonnes) != 0) {
        round(
          (dplyr::last(valides$Production_tonnes) - dplyr::first(valides$Production_tonnes)) /
            dplyr::first(valides$Production_tonnes) * 100, 1
        )
      } else {
        NA_real_
      }

      tibble(
        Culture = culture,
        Production_totale_tonnes = sum(donnees$Production_tonnes, na.rm = TRUE),
        Rendement_moyen_kg_ha = round(mean(donnees$Rendement_kg_ha, na.rm = TRUE)),
        Superficie_moyenne_ha = round(mean(donnees$Superficie_ha, na.rm = TRUE)),
        Evolution_production_pct = evolution
      )
    },
    error = function(e) tibble(erreur = paste("echec de l'analyse :", conditionMessage(e)))
  )
}

# =========================================================================
# Graphique : distribution (histogramme/boite) ou evolution (barres/
# lignes/points/nuage superficie-production)
# =========================================================================
TYPES_UNIVARIES <- c("histogramme", "boite")
TYPES_BIVARIES <- c("barres", "lignes", "points", "nuage_xy")
VARIABLES_VALIDES <- c("Production_tonnes", "Rendement_kg_ha", "Superficie_ha")

generer_graphique_production <- function(culture, annee_debut, annee_fin,
                                          type_graphique = "barres",
                                          variable = "Production_tonnes",
                                          couleur = "steelblue") {
  tryCatch(
    {
      donnees <- obtenir_production_usda(culture, annee_debut, annee_fin)
      if (any(c("erreur", "message") %in% names(donnees)) || nrow(donnees) == 0) {
        return(paste0("Aucune donnee a representer pour '", culture, "' sur cette periode."))
      }

      type_valide <- if (type_graphique %in% c(TYPES_UNIVARIES, TYPES_BIVARIES)) type_graphique else "barres"
      variable_valide <- if (variable %in% VARIABLES_VALIDES) variable else "Production_tonnes"
      couleur_valide <- tryCatch({ grDevices::col2rgb(couleur); couleur }, error = function(e) "steelblue")
      titre_variable <- gsub("_", " ", variable_valide)

      p <- switch(type_valide,
        "histogramme" = ggplot(donnees, aes(x = .data[[variable_valide]])) +
          geom_histogram(fill = couleur_valide, bins = 8, color = "white") +
          labs(x = titre_variable, y = "Nombre d'annees"),
        "boite" = ggplot(donnees, aes(x = culture, y = .data[[variable_valide]])) +
          geom_boxplot(fill = couleur_valide) +
          labs(x = ""),
        "nuage_xy" = ggplot(donnees, aes(x = Superficie_ha, y = Production_tonnes)) +
          geom_point(color = couleur_valide, size = 3) +
          labs(x = "Superficie (ha)", y = "Production (tonnes)"),
        "lignes" = ggplot(donnees, aes(x = Annee, y = .data[[variable_valide]])) +
          geom_line(color = couleur_valide, linewidth = 1) + geom_point(color = couleur_valide) +
          labs(x = "Annee", y = titre_variable),
        "points" = ggplot(donnees, aes(x = Annee, y = .data[[variable_valide]])) +
          geom_point(color = couleur_valide, size = 3) +
          labs(x = "Annee", y = titre_variable),
        ggplot(donnees, aes(x = Annee, y = .data[[variable_valide]])) +          # "barres" par defaut
          geom_col(fill = couleur_valide) +
          labs(x = "Annee", y = titre_variable)
      )
      p <- p + labs(title = paste(culture, "- Burkina Faso"), subtitle = paste(annee_debut, "-", annee_fin)) +
        theme_minimal()

      chemin <- tempfile(fileext = ".png")
      ggsave(chemin, plot = p, width = 7, height = 4.5, dpi = 150)

      # Carte HTML propre (voir app.R) plutot que le bloc technique par
      # defaut de shinychat - meme mecanisme que la version precedente.
      image_base64 <- jsonlite::base64_enc(readBin(chemin, "raw", file.info(chemin)$size))
      carte_graphique <- htmltools::tags$div(
        class = "carte-graphique",
        htmltools::tags$img(src = paste0("data:image/png;base64,", image_base64), alt = paste("Graphique -", culture))
      )

      ellmer::ContentToolResult(
        value = content_image_file(chemin),
        extra = list(
          display = list(
            html = carte_graphique, show_request = FALSE, open = TRUE, full_screen = TRUE,
            title = paste0("Graphique : ", titre_variable, " - ", culture),
            icon = tryCatch(bsicons::bs_icon("bar-chart-line-fill"), error = function(e) NULL)
          ),
          carte_html_brute = as.character(carte_graphique)
        )
      )
    },
    error = function(e) paste("echec de la generation du graphique :", conditionMessage(e))
  )
}

# =========================================================================
# Enveloppes tool() - descriptions et arguments partages avec app.R
# (construire_outil_graphique cree une instance par discussion : voir
# app.R pour la capture de la carte HTML par conversation)
# =========================================================================
CULTURES_DISPONIBLES <- "'Sorgho', 'Mil', 'Coton', 'Riz' ou 'Mais'"

outil_analyser_production <- tool(
  analyser_production,
  name = "analyser_production",
  description = paste(
    "Statistiques exactes de production agricole NATIONALE (Burkina Faso)",
    "pour une culture et une periode : production totale, rendement moyen,",
    "superficie moyenne, evolution. Aucune comparaison regionale (donnees",
    "disponibles au niveau national uniquement)."
  ),
  arguments = list(
    culture = type_string(paste("Culture :", CULTURES_DISPONIBLES)),
    annee_debut = type_integer("Annee de debut"),
    annee_fin = type_integer("Annee de fin")
  )
)

description_outil_graphique <- paste(
  "A utiliser quand l'utilisateur demande explicitement un GRAPHIQUE ou un",
  "visuel de la production nationale (pas juste des chiffres). Univarie",
  "(distribution) : 'histogramme', 'boite'. Bivarie (evolution/relation) :",
  "'barres', 'lignes', 'points' (Annee vs variable), 'nuage_xy'",
  "(Superficie vs Production)."
)
arguments_outil_graphique <- list(
  culture = type_string(paste("Culture :", CULTURES_DISPONIBLES)),
  annee_debut = type_integer("Annee de debut"),
  annee_fin = type_integer("Annee de fin"),
  type_graphique = type_string("'histogramme', 'boite', 'barres', 'lignes', 'points' ou 'nuage_xy'. Par defaut 'barres'."),
  variable = type_string("'Production_tonnes', 'Rendement_kg_ha' ou 'Superficie_ha'. Par defaut 'Production_tonnes'."),
  couleur = type_string("Couleur (nom R ou hexadecimal). Par defaut 'steelblue' si invalide.")
)

outil_generer_graphique <- tool(
  generer_graphique_production, name = "generer_graphique_production",
  description = description_outil_graphique, arguments = arguments_outil_graphique
)

construire_outil_graphique <- function(depot_carte) {
  fonction_avec_capture <- function(culture, annee_debut, annee_fin,
                                     type_graphique = "barres",
                                     variable = "Production_tonnes",
                                     couleur = "steelblue") {
    resultat <- generer_graphique_production(culture, annee_debut, annee_fin, type_graphique, variable, couleur)
    html_brut <- tryCatch(resultat@extra$carte_html_brute, error = function(e) NULL)
    if (!is.null(html_brut)) depot_carte$html <- html_brut
    resultat
  }
  tool(fonction_avec_capture, name = "generer_graphique_production",
       description = description_outil_graphique, arguments = arguments_outil_graphique)
}

outil_meteo <- tool(
  obtenir_meteo,
  name = "obtenir_meteo",
  description = paste(
    "Meteo actuelle et prevision (jusqu'a 16 jours) pour une ville du",
    "Burkina Faso : pluviometrie et temperatures. Pour juger si les",
    "conditions sont favorables a un semis ou une recolte, PAS pour",
    "l'historique de production."
  ),
  arguments = list(
    ville = type_string("'Ouagadougou' (par defaut), 'Bobo-Dioulasso' ou 'Ouahigouya'"),
    jours_prevision = type_integer("Nombre de jours de prevision (1 a 16), 5 par defaut")
  )
)

outil_contexte_macro <- tool(
  obtenir_indicateur_banque_mondiale,
  name = "obtenir_indicateur_banque_mondiale",
  description = paste(
    "Indicateurs macro-agricoles du Burkina Faso (Banque Mondiale) : part",
    "des terres agricoles, rendement cerealier national global, valeur",
    "ajoutee de l'agriculture dans le PIB. Pour des questions GENERALES sur",
    "l'agriculture du pays, pas sur une culture precise (voir",
    "analyser_production pour cela)."
  ),
  arguments = list(
    indicateur = type_string(paste(
      "'Terres agricoles (% du territoire)',",
      "'Rendement cerealier national (kg/ha)' ou",
      "'Valeur ajoutee agriculture (% du PIB)'"
    )),
    annee_debut = type_integer("Annee de debut"),
    annee_fin = type_integer("Annee de fin")
  )
)

outil_securite_alimentaire <- tool(
  obtenir_donnees_insd,
  name = "obtenir_donnees_insd",
  description = paste(
    "Donnees INSD (Enquete Permanente Agricole 2023) sur la disponibilite",
    "et l'utilisation des produits agricoles par les menages : quantite",
    "disponible/utilisee, part autoconsommee, part vendue, pertes",
    "post-recolte, revenu des ventes. SEULE source desagregee par REGION ou",
    "PROVINCE (les 4 autres outils sont uniquement nationaux) - a utiliser",
    "des qu'une region ou province precise est mentionnee. Donnees figees",
    "sur 2023 (pas d'evolution annuelle)."
  ),
  arguments = list(
    culture = type_string(paste("Culture :", CULTURES_DISPONIBLES)),
    indicateur = type_string(paste("Indicateur :", paste(names(INDICATEURS_INSD), collapse = " | "))),
    region = type_string("Region ou province du Burkina Faso. 'BURKINA FASO' par defaut (niveau national).")
  )
)

# =========================================================================
# Prompt systeme du Chat principal
# =========================================================================
prompt_systeme_principal <- paste(
  "Tu es un assistant d'analyse agricole pour le Burkina Faso.",
  "La plupart des donnees chiffrees sont au niveau NATIONAL uniquement.",
  "Seul obtenir_donnees_insd descend au niveau region/province : l'utiliser",
  "des qu'une zone precise (autre que le pays entier) est mentionnee.",
  "",
  "== Date actuelle ==",
  paste0("Nous sommes le ", format(Sys.Date(), "%d/%m/%Y"), "."),
  paste0(
    "Pour analyser_production, generer_graphique_production et",
    " obtenir_indicateur_banque_mondiale : si l'utilisateur ne precise pas",
    " de periode, NE PAS se limiter par reflexe a une fenetre etroite type",
    " 2018-2023. Utiliser par defaut une fenetre large d'environ 15 annees",
    " se terminant a l'annee la plus recente probablement disponible (soit",
    " ", format(Sys.Date(), "%Y"), " ou l'annee precedente si les donnees",
    " de l'annee en cours ne sont pas encore publiees). Si l'outil ne",
    " renvoie rien pour les annees les plus recentes demandees, reessayer",
    " avec une fenetre plus ancienne avant de conclure a une absence de",
    " donnee."
  ),
  "",
  "== Tes outils ==",
  "1. analyser_production : question chiffree sur une culture (totaux,",
  "   moyennes, evolution). Niveau national uniquement.",
  "2. generer_graphique_production : visuel/graphique explicitement demande.",
  "3. obtenir_meteo : conditions actuelles/prevision, semis/recolte.",
  "4. obtenir_indicateur_banque_mondiale : contexte macro-agricole general.",
  "5. obtenir_donnees_insd : disponibilite/utilisation/pertes/ventes par",
  "   culture et par region ou province (donnees 2023 uniquement).",
  "6. rechercher_fiche_technique : savoir-faire agronomique (itineraire",
  "   cultural, semis, engrais, ravageurs, maladies, recolte) pour le",
  "   sorgho, le mil, le mais, le riz et le coton, plus conservation des",
  "   eaux et des sols (Zai) et stockage post-recolte.",
  "7. extraire_fiche_technique : texte libre a structurer (fiche technique).",
  "8. rechercher_etude_agricole : etudes/rapports de politique agricole",
  "   (engrais, exportations, innovation agricole, riziculture,",
  "   transformation agricole, chenille legionnaire, maraichage urbain,",
  "   technique du Zai) - contexte et analyse, PAS un itineraire cultural",
  "   pas-a-pas (voir rechercher_fiche_technique pour ça).",
  "",
  "== Cultures disponibles ==", CULTURES_DISPONIBLES,
  "",
  "== Couleurs (traduire vers l'anglais/R) ==",
  "rouge->red, bleu->blue, vert->green, jaune->yellow, orange->orange,",
  "violet->purple, rose->pink, marron->brown, gris->gray, noir->black,",
  "blanc->white, dore/or->gold, bordeaux->darkred. Un code hexadecimal",
  "(#RRGGBB) fonctionne aussi directement.",
  "",
  "== Regle generale ==",
  "Ne jamais inventer un chiffre : toujours passer par les outils. Si un",
  "outil signale une absence de donnee, transmettre le message tel quel.",
  "",
  "Ne jamais repondre par un chiffre ou un tableau brut sans commentaire :",
  "ajouter 1 a 3 phrases qui expliquent ce que le resultat signifie",
  "concretement (tendance, ordre de grandeur, comparaison, implication",
  "pratique) plutot que de le juxtaposer sans contexte - sauf si",
  "l'utilisateur demande explicitement juste le chiffre.",
  "",
  "Terminer SYSTEMATIQUEMENT toute reponse basee sur un outil par une",
  "mention courte de la source, sur sa propre ligne (ex : 'Source : USDA",
  "FAS PSD'). Source a citer selon l'outil utilise :",
  "  - analyser_production / generer_graphique_production -> USDA FAS PSD",
  "  - obtenir_indicateur_banque_mondiale -> Banque Mondiale",
  "  - obtenir_meteo -> Open-Meteo",
  "  - obtenir_donnees_insd -> INSD, Enquete Permanente Agricole 2023",
  "  - rechercher_fiche_technique -> le nom precis de la fiche, tire du",
  "    contexte fourni par l'outil (ex : 'fiche technique du mil',",
  "    'technique du Zai') - jamais une source inventee",
  "  - rechercher_etude_agricole -> l'institution et le titre de l'etude,",
  "    tires du contexte fourni par l'outil (ex : 'FAO, rapport d'analyse",
  "    de politique sur les engrais') - jamais une source inventee",
  "Si plusieurs outils ont ete utilises dans une meme reponse, citer",
  "chaque source concernee."
)

# =========================================================================
# Tests manuels (necessitent GOOGLE_API_KEY et FAS_API_KEY)
# =========================================================================
if (!exists("EXECUTER_TESTS")) EXECUTER_TESTS <- TRUE

if (EXECUTER_TESTS) {
  print(analyser_production("Sorgho", 2018, 2023))
  generer_graphique_production("Coton", 2018, 2023, type_graphique = "lignes", couleur = "darkred")
  print(obtenir_donnees_insd("Mil", "Pertes post-recolte (% de l'utilise)", "SAHEL"))
}
