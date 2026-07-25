# =========================================================================
# Donnees agricoles - Burkina Faso, en direct depuis 3 API (USDA, Banque
# Mondiale, Open-Meteo) + 1 fichier statique (INSD). 
# =========================================================================

library(httr2)
library(dplyr)
library(tibble)
library(purrr)

# --- Constantes ------------------------------------------------
CODE_PAYS_BF <- "UV"

# list() et non c() pour ces 4 tables de correspondance : x[["cle_absente"]]
# renvoie NULL sur une liste (utilise par le is.null(...) juste apres pour
# detecter une culture/indicateur inconnu), mais LEVE UNE ERREUR ("subscript
# out of bounds") sur un vecteur nomme atomique - bug reel detecte par les
# tests le 2026-07-25 : la validation "culture inconnue" n'etait jamais
# atteinte, l'erreur brute remontait via le tryCatch generique a la place.
CODES_CULTURES_USDA <- list(
  "Sorgho" = "0459200", "Mil" = "0459100", "Coton" = "2631000",
  "Riz" = "0422110", "Mais" = "0440000"
)
ATTRIBUT_SUPERFICIE <- 4
ATTRIBUT_PRODUCTION <- 28
ATTRIBUT_RENDEMENT <- 184

CODES_INDICATEURS_BM <- list(
  "Terres agricoles (% du territoire)"    = "AG.LND.AGRI.ZS",
  "Rendement cerealier national (kg/ha)"  = "AG.YLD.CREL.KG",
  "Valeur ajoutee agriculture (% du PIB)" = "NV.AGR.TOTL.ZS"
)

COORDONNEES_VILLES <- list(
  "Ouagadougou"    = c(lat = 12.37, lon = -1.52),
  "Bobo-Dioulasso" = c(lat = 11.18, lon = -4.30),
  "Ouahigouya"     = c(lat = 13.58, lon = -2.42)
)


CORRESPONDANCE_CULTURES_INSD <- list(
  "Sorgho" = "SORGHO", "Mil" = "Mil", "Coton" = "Coton",
  "Riz" = "Riz décortiqué", "Mais" = "Maïs"
)


INDICATEURS_INSD <- list(
  "Disponibilite totale (tonnes)"          = "Quantité totale disponible (Tonne)",
  "Utilisation totale (tonnes)"            = "Quantité totale utilisée (Tonne)",
  "Autoconsommation (% de la production)"  = "Part de la production de la campagne passée consommée (%)",
  "Commercialisation (% de la production)" = "Part de la production de la campagne passée vendue (%)",
  "Pertes post-recolte (% de l'utilise)"   = "Part des pertes dans les quantités utilisées (%)",
  "Revenu total des ventes (FCFA)"         = "Montant total des ventes des ménages (FCFA)"
)
CHEMIN_CSV_INSD <- "data/donnees_insd_disponibilite.csv"

# Cache memoire 
.cache_usda <- new.env(parent = emptyenv())
.cache_bm <- new.env(parent = emptyenv())
.cache_insd <- new.env(parent = emptyenv())

# --- Utilitaire
.get_json <- function(url, chemin, query = list()) {
  request(url) |>
    req_url_path_append(chemin) |>
    req_url_query(!!!query) |>
    req_timeout(20) |>
    req_retry(max_tries = 2) |>
    req_perform() |>
    resp_body_json()
}


# 1) USDA FAS PSD : production / superficie / rendement par culture

obtenir_production_usda <- function(culture, annee_debut, annee_fin) {
  tryCatch(
    {
      culture <- as.character(culture)[1]
      code_culture <- CODES_CULTURES_USDA[[culture]]
      if (is.null(code_culture)) {
        return(tibble(message = paste0(
          "Culture inconnue : '", culture, "'. Disponibles : ",
          paste(names(CODES_CULTURES_USDA), collapse = ", ")
        )))
      }

      annee_debut <- as.integer(annee_debut)
      annee_fin <- as.integer(annee_fin)
      if (is.na(annee_debut) || is.na(annee_fin)) stop("Annees invalides.")
      if (annee_debut > annee_fin) {
        tmp <- annee_debut; annee_debut <- annee_fin; annee_fin <- tmp
      }

      cle_cache <- paste("usda", code_culture, annee_debut, annee_fin, sep = "_")
      if (exists(cle_cache, envir = .cache_usda, inherits = FALSE)) {
        return(get(cle_cache, envir = .cache_usda, inherits = FALSE))
      }

      cle_api <- Sys.getenv("FAS_API_KEY")
      if (identical(cle_api, "")) {
        stop("FAS_API_KEY absente (cle gratuite : https://api.data.gov/signup/).")
      }

      donnees_brutes <- map_dfr(annee_debut:annee_fin, function(annee) {
        chemin <- paste0("api/psd/commodity/", code_culture, "/country/", CODE_PAYS_BF, "/year/", annee)
        corps <- .get_json("https://api.fas.usda.gov", chemin, list(api_key = cle_api))
        if (length(corps) == 0) tibble() else bind_rows(corps)
      })

      if (nrow(donnees_brutes) == 0) {
        resultat <- tibble(message = paste0(
          "Aucune donnee USDA pour '", culture, "' entre ", annee_debut, " et ", annee_fin, "."
        ))
        assign(cle_cache, resultat, envir = .cache_usda)
        return(resultat)
      }

      resultat <- .mettre_en_forme_usda(donnees_brutes, culture)
      assign(cle_cache, resultat, envir = .cache_usda)
      resultat
    },
    error = function(e) tibble(erreur = paste("echec USDA FAS PSD :", conditionMessage(e)))
  )
}

# L'USDA revise parfois une meme annee plusieurs fois (calendarYear/month
# differents) : on garde la revision la plus recente par (annee, attribut).
.mettre_en_forme_usda <- function(donnees_brutes, culture) {
  lignes <- donnees_brutes |>
    mutate(
      marketYear = as.integer(marketYear), attributeId = as.integer(attributeId),
      calendarYear = as.integer(calendarYear), month = as.integer(month), value = as.numeric(value)
    ) |>
    group_by(marketYear, attributeId) |>
    slice_max(order_by = calendarYear * 100 + month, n = 1, with_ties = FALSE) |>
    ungroup()

  extraire <- function(id_attribut, nom_colonne, facteur) {
    lignes |>
      filter(attributeId == id_attribut) |>
      transmute(Annee = marketYear, !!nom_colonne := value * facteur)
  }

  extraire(ATTRIBUT_SUPERFICIE, "Superficie_ha", 1000) |>
    full_join(extraire(ATTRIBUT_PRODUCTION, "Production_tonnes", 1000), by = "Annee") |>
    full_join(extraire(ATTRIBUT_RENDEMENT, "Rendement_kg_ha", 1000), by = "Annee") |>
    mutate(Culture = culture) |>
    select(Culture, Annee, Superficie_ha, Production_tonnes, Rendement_kg_ha) |>
    arrange(Annee)
}


# 2) Banque Mondiale : indicateurs macro-agricoles
obtenir_indicateur_banque_mondiale <- function(indicateur, annee_debut, annee_fin) {
  tryCatch(
    {
      indicateur <- as.character(indicateur)[1]
      code_indicateur <- CODES_INDICATEURS_BM[[indicateur]]
      if (is.null(code_indicateur)) {
        return(tibble(message = paste0(
          "Indicateur inconnu : '", indicateur, "'. Disponibles : ",
          paste(names(CODES_INDICATEURS_BM), collapse = " | ")
        )))
      }

      annee_debut <- as.integer(annee_debut)
      annee_fin <- as.integer(annee_fin)
      if (is.na(annee_debut) || is.na(annee_fin)) stop("Annees invalides.")
      if (annee_debut > annee_fin) {
        tmp <- annee_debut; annee_debut <- annee_fin; annee_fin <- tmp
      }

      cle_cache <- paste("bm", code_indicateur, annee_debut, annee_fin, sep = "_")
      if (exists(cle_cache, envir = .cache_bm, inherits = FALSE)) {
        return(get(cle_cache, envir = .cache_bm, inherits = FALSE))
      }

      corps <- .get_json(
        "https://api.worldbank.org/v2/country/BFA/indicator", code_indicateur,
        list(format = "json", per_page = 100, date = paste0(annee_debut, ":", annee_fin))
      )
      lignes <- corps[[2]]

      resultat <- if (is.null(lignes) || length(lignes) == 0) {
        tibble(message = paste0("Aucune donnee Banque Mondiale pour '", indicateur, "'."))
      } else {
        map_dfr(lignes, function(l) {
          tibble(Annee = as.integer(l$date), Indicateur = indicateur,
                 Valeur = if (is.null(l$value)) NA_real_ else as.numeric(l$value))
        }) |> arrange(Annee)
      }

      assign(cle_cache, resultat, envir = .cache_bm)
      resultat
    },
    error = function(e) tibble(erreur = paste("echec Banque Mondiale :", conditionMessage(e)))
  )
}


# 3) Open-Meteo : meteo (pas de cache, previsions changeantes)
#
# La resolution de ville/jours est extraite en fonctions pures (.resoudre_
# ville, .clamper_jours_prevision) : contrairement aux 4 autres fonctions
# de ce fichier, une ville inconnue ne doit PAS etre rejetee (bascule
# volontaire sur Ouagadougou plutot que refuser la question - meilleure
# UX), donc obtenir_meteo() appelle systematiquement le reseau et ne peut
# pas etre testee hors ligne dans son ensemble. Extraire cette logique de
# validation/repli permet de la tester quand meme, sans rien appeler.

.resoudre_ville <- function(ville) {
  ville_demandee <- as.character(ville)[1]
  coords <- COORDONNEES_VILLES[[ville_demandee]]
  if (is.null(coords)) {
    coords <- COORDONNEES_VILLES[["Ouagadougou"]]
    ville_demandee <- paste0(
      "Ouagadougou (ville '", ville_demandee, "' non reconnue ; disponibles : ",
      paste(names(COORDONNEES_VILLES), collapse = ", "), ")"
    )
  }
  list(coords = coords, libelle = ville_demandee)
}

.clamper_jours_prevision <- function(jours_prevision) {
  max(1L, min(as.integer(jours_prevision), 16L))
}

obtenir_meteo <- function(ville = "Ouagadougou", jours_prevision = 5) {
  tryCatch(
    {
      resolue <- .resoudre_ville(ville)
      coords <- resolue$coords
      ville_demandee <- resolue$libelle
      jours_prevision <- .clamper_jours_prevision(jours_prevision)

      corps <- .get_json(
        "https://api.open-meteo.com", "v1/forecast",
        list(
          latitude = coords[["lat"]], longitude = coords[["lon"]],
          daily = "precipitation_sum,temperature_2m_max,temperature_2m_min",
          timezone = "Africa/Ouagadougou", forecast_days = jours_prevision
        )
      )
      quotidien <- corps$daily
      if (is.null(quotidien)) {
        return(tibble(message = "Reponse meteo inattendue : aucune donnee journaliere recue."))
      }

      tibble(
        Ville = ville_demandee,
        Date = as.character(unlist(quotidien$time)),
        Precipitations_mm = as.numeric(unlist(quotidien$precipitation_sum)),
        Temperature_max_C = as.numeric(unlist(quotidien$temperature_2m_max)),
        Temperature_min_C = as.numeric(unlist(quotidien$temperature_2m_min))
      )
    },
    error = function(e) tibble(erreur = paste("echec Open-Meteo :", conditionMessage(e)))
  )
}


# 4) INSD : disponibilite/utilisation des produits agricoles, par culture
# et par region OU province (fichier statique, voir en-tete du fichier)

.charger_insd <- function() {
  if (!exists("table", envir = .cache_insd, inherits = FALSE)) {
    brut <- utils::read.csv(CHEMIN_CSV_INSD, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
    assign("table", tibble::as_tibble(brut), envir = .cache_insd)
  }
  get("table", envir = .cache_insd, inherits = FALSE)
}

obtenir_donnees_insd <- function(culture, indicateur, region = "BURKINA FASO") {
  tryCatch(
    {
      culture <- as.character(culture)[1]
      libelle_culture <- CORRESPONDANCE_CULTURES_INSD[[culture]]
      if (is.null(libelle_culture)) {
        return(tibble(message = paste0(
          "Culture inconnue : '", culture, "'. Disponibles : ",
          paste(names(CORRESPONDANCE_CULTURES_INSD), collapse = ", ")
        )))
      }

      indicateur <- as.character(indicateur)[1]
      libelle_indicateur <- INDICATEURS_INSD[[indicateur]]
      if (is.null(libelle_indicateur)) {
        return(tibble(message = paste0(
          "Indicateur inconnu : '", indicateur, "'. Disponibles : ",
          paste(names(INDICATEURS_INSD), collapse = " | ")
        )))
      }

      region_demandee <- toupper(trimws(as.character(region)[1]))

      resultat <- .charger_insd() |>
        filter(cultures == libelle_culture, indicateurs == libelle_indicateur, toupper(regions) == region_demandee)

      if (nrow(resultat) == 0) {
        return(tibble(message = paste0(
          "Aucune donnee pour la region/province '", region, "'. Valeur nationale : region = 'BURKINA FASO'."
        )))
      }

      tibble(
        Culture = culture, Region = resultat$regions[1], Indicateur = indicateur,
        Valeur = resultat$Value[1], Unite = resultat$Unit[1], Annee = resultat$Date[1]
      )
    },
    error = function(e) tibble(erreur = paste("echec lecture INSD :", conditionMessage(e)))
  )
}

