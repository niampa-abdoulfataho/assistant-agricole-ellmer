# -----------------------------------------------------------------------
# Extraction structuree de fiches techniques agricoles
# -----------------------------------------------------------------------

library(ellmer)
library(tibble)

# le texte source, deux colonnes dans la sortie).
type_fiche <- type_object(
  "Fiche technique d'une culture agricole",
  Culture = type_string("Nom de la culture concernee"),
  Besoin_Eau_mm_min = type_number("Besoin en eau minimum, en mm de pluie"),
  Besoin_Eau_mm_max = type_number("Besoin en eau maximum, en mm de pluie"),
  Periode_Semis = type_string("Periode de semis, ex. 'Juin-Juillet'"),
  Ravageur = type_string("Principal ravageur mentionne, si present", required = FALSE),
  Impact_Rendement_pct = type_number(
    "Pourcentage de reduction du rendement du au ravageur, si mentionne",
    required = FALSE
  )
)

chat_extraction <- chat_google_gemini(
  system_prompt = paste(
    "Tu extrais des donnees structurees a partir de fiches techniques",
    "agricoles ecrites en langage libre (une ou deux phrases decrivant",
    "une culture).",
    "",
    "Regles strictes :",
    "1. N'utilise QUE l'information presente dans le texte fourni.",
    "   N'invente jamais une valeur qui n'y figure pas.",
    "2. Si le texte donne une plage (ex. '300 a 500 mm'), remplis",
    "   Besoin_Eau_mm_min et Besoin_Eau_mm_max avec les deux bornes.",
    "3. Si aucun ravageur n'est mentionne, laisse Ravageur et",
    "   Impact_Rendement_pct vides plutot que de deviner une valeur.",
    "4. Reponds uniquement avec les champs demandes par le schema, sans",
    "   phrase d'introduction, de commentaire ou de reformulation."
  )
)

extraire_fiche_technique <- function(texte) {
  if (!is.character(texte) || length(texte) != 1 || nchar(trimws(texte)) == 0) {
    return(tibble(erreur = "texte vide ou invalide, aucune extraction possible"))
  }

  tryCatch(
    {
      resultat <- chat_extraction$chat_structured(texte, type = type_fiche)
      if (is.null(resultat$Ravageur)) resultat$Ravageur <- NA_character_
      if (is.null(resultat$Impact_Rendement_pct)) resultat$Impact_Rendement_pct <- NA_real_

      as_tibble(resultat)
    },
    error = function(e) {
      tibble(erreur = paste("echec de l'extraction :", conditionMessage(e)))
    }
  )
}

# Création du Tool 
outil_extraire_fiche <- tool(
  extraire_fiche_technique,
  name = "extraire_fiche_technique",
  description = paste(
    "A utiliser UNIQUEMENT quand l'utilisateur fournit un texte brut a structurer",
    "(ex. une fiche technique agricole). Ne jamais utiliser pour repondre a une",
    "question chiffree ou comparative sur l'historique de production : voir",
    "analyser_production pour cela."
  ),
  arguments = list(
    texte = type_string("Texte brut de la fiche technique agricole a structurer")
  )
)
