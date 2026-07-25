# =========================================================================
# Assemblage du Chat principal : les outils, sur un seul objet Chat.
# Necessite GOOGLE_API_KEY et FAS_API_KEY (voir 01_donnees_api.R) : a
# lancer toi-meme, je ne peux pas executer ce fichier.
#
# 8 outils : production/graphique (USDA, national), meteo (Open-Meteo),
# contexte macro (Banque Mondiale, national), securite alimentaire (INSD,
# region/province), extraction de fiche technique, recherche documentaire
# dans les fiches techniques (RAG, 05_rag.R) et recherche documentaire
# dans les etudes/rapports de politique agricole (RAG, 06_rag_corpus.R).
# =========================================================================
source("02_extraction.R")   # chat_extraction, outil_extraire_fiche
source("03_tool_calling.R") # tous les autres outils + prompt_systeme_principal
source("05_rag.R")          # obtenir_store_rag
source("06_rag_corpus.R")   # obtenir_store_rag_corpus

store_rag <- obtenir_store_rag()
store_rag_corpus <- obtenir_store_rag_corpus()
chat_principal <- chat_google_gemini(system_prompt = prompt_systeme_principal)

chat_principal$register_tool(outil_analyser_production)
chat_principal$register_tool(outil_generer_graphique)
chat_principal$register_tool(outil_meteo)
chat_principal$register_tool(outil_contexte_macro)
chat_principal$register_tool(outil_securite_alimentaire)
chat_principal$register_tool(outil_extraire_fiche)
if (!is.null(store_rag)) {
  ragnar_register_tool_retrieve(
    chat_principal, store_rag,
    name = "rechercher_fiche_technique",
    store_description = "fiches techniques agricoles (5 cultures, conservation eau/sol, stockage post-recolte, ravageurs)."
  )
} else {
  message("RAG (fiches techniques) indisponible : le test 6 ci-dessous echouera (outil non enregistre).")
}
if (!is.null(store_rag_corpus)) {
  ragnar_register_tool_retrieve(
    chat_principal, store_rag_corpus,
    name = "rechercher_etude_agricole",
    store_description = "etudes et rapports de politique agricole sur le Burkina Faso (engrais, exportations, innovation, riziculture, chenille legionnaire, maraichage urbain, Zai)."
  )
} else {
  message("RAG (etudes) indisponible : le test 8 ci-dessous echouera (outil non enregistre).")
}

# =========================================================================
# Un test par capacite - imprime le Chat apres chaque question pour
# verifier que le bon outil (ou aucun) a ete utilise.
# =========================================================================

# 1) analyser_production
chat_principal$chat("Quelle a ete la production de sorgho au Burkina Faso entre 2018 et 2023 ?")
print(chat_principal)

# 2) generer_graphique_production
chat_principal$chat("Fais-moi un graphique en lignes du rendement du coton entre 2018 et 2023, en rouge.")
print(chat_principal)

# 3) obtenir_meteo
chat_principal$chat("Quelles sont les previsions de pluie a Ouagadougou pour les 5 prochains jours ?")
print(chat_principal)

# 4) obtenir_indicateur_banque_mondiale
chat_principal$chat("Quelle part du territoire est agricole au Burkina Faso ces dernieres annees ?")
print(chat_principal)

# 5) obtenir_donnees_insd
chat_principal$chat("Quelle part de la production de mil est perdue apres recolte dans le Sahel ?")
print(chat_principal)

# 6) rechercher_fiche_technique
chat_principal$chat("Quel engrais et quelle dose faut-il apporter pour la culture du mil ?")
print(chat_principal)

# 7) extraire_fiche_technique
chat_principal$chat(
  "Voici une fiche : le maïs necessite 500 a 800 mm de pluie, semis en mai-juin. Aucun ravageur signale."
)
print(chat_principal)

# 8) rechercher_etude_agricole
chat_principal$chat("Quelles politiques pourraient reduire le prix des engrais chimiques pour les producteurs au Burkina Faso ?")
print(chat_principal)
