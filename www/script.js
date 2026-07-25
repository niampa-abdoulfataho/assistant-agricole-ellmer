/* =========================================================================
   Interactions cote client de l'interface facon ChatGPT.
   Tout ce qui n'a pas besoin d'un aller-retour serveur (theme, ouverture
   de l'edition, redimensionnement du textarea, defilement, copie) est
   traite ici en JS pur. Seuls trois evenements remontent vers R, chacun
   via un identifiant Shiny STABLE (pas d'identifiant genere dynamiquement
   par message, pour eviter d'avoir a recreer un observeur par ligne) :
     - conversation_selectionnee
     - conversation_supprimee
     - message_envoye
     - message_edite
   ========================================================================= */

(function () {
  "use strict";

  var CLE_THEME = "assistant_agricole_theme";
  var interrupteurEnGlissement = false;  // evite un double-declenchement clic+glissement

  function appliquerTheme(theme) {
    document.documentElement.setAttribute("data-theme", theme);
    var interrupteur = document.getElementById("bouton-bascule-theme");
    if (interrupteur) interrupteur.setAttribute("aria-checked", theme === "sombre" ? "true" : "false");
  }

  function enregistrerTheme(theme) {
    appliquerTheme(theme);
    try { localStorage.setItem(CLE_THEME, theme); } catch (e) { /* stockage indisponible */ }
  }

  function initTheme() {
    var enregistre = null;
    try { enregistre = localStorage.getItem(CLE_THEME); } catch (e) { /* stockage indisponible */ }
    appliquerTheme(enregistre === "clair" ? "clair" : "sombre");
  }

  function basculerTheme() {
    var actuel = document.documentElement.getAttribute("data-theme") === "clair" ? "clair" : "sombre";
    enregistrerTheme(actuel === "clair" ? "sombre" : "clair");
  }

  // --- Interrupteur de theme glissable (en plus du simple clic) : on tire
  //     le curseur a gauche (clair) ou a droite (sombre) pour basculer -----
  function initInterrupteurGlissable() {
    var interrupteur = document.getElementById("bouton-bascule-theme");
    if (!interrupteur) return;
    var xDepart = null;

    interrupteur.addEventListener("pointerdown", function (e) {
      xDepart = e.clientX;
      interrupteurEnGlissement = false;
    });
    interrupteur.addEventListener("pointermove", function (e) {
      if (xDepart === null) return;
      if (Math.abs(e.clientX - xDepart) > 8) interrupteurEnGlissement = true;
    });
    interrupteur.addEventListener("pointerup", function (e) {
      if (xDepart === null) return;
      var delta = e.clientX - xDepart;
      if (Math.abs(delta) > 8) enregistrerTheme(delta > 0 ? "sombre" : "clair");
      xDepart = null;
    });
  }

  // --- Zone de saisie : auto-resize, activation du bouton, envoi -------
  function ajusterHauteurSaisie(zone) {
    zone.style.height = "auto";
    zone.style.height = Math.min(zone.scrollHeight, 200) + "px";
  }

  function envoyerMessageCourant() {
    var zone = document.getElementById("zone-saisie");
    if (!zone) return;
    var texte = zone.value.trim();
    if (texte.length === 0) return;
    Shiny.setInputValue("message_envoye", { texte: texte, nonce: Date.now() }, { priority: "event" });
    zone.value = "";
    ajusterHauteurSaisie(zone);
    majBoutonEnvoyer();
    zone.focus();
  }

  function majBoutonEnvoyer() {
    var zone = document.getElementById("zone-saisie");
    var bouton = document.getElementById("bouton-envoyer");
    if (!zone || !bouton) return;
    if (zone.value.trim().length > 0) {
      bouton.classList.add("actif");
    } else {
      bouton.classList.remove("actif");
    }
  }

  // --- Defilement automatique vers le bas quand de nouveaux messages
  //     apparaissent (le conteneur est re-rendu par Shiny a chaque tour) --
  function defilerVersLeBas() {
    var fil = document.getElementById("fil-messages");
    if (fil) fil.scrollTop = fil.scrollHeight;
  }

  // --- Lightbox simple pour agrandir un graphique -------------------------
  function ouvrirLightbox(src, alt) {
    var superposition = document.createElement("div");
    superposition.className = "lightbox-graphique";
    superposition.style.cssText =
      "position:fixed;inset:0;background:rgba(0,0,0,0.85);z-index:9999;" +
      "display:flex;align-items:center;justify-content:center;cursor:zoom-out;padding:2rem;";
    var img = document.createElement("img");
    img.src = src;
    img.alt = alt || "Graphique";
    img.style.cssText = "max-width:100%;max-height:100%;border-radius:12px;box-shadow:0 10px 40px rgba(0,0,0,0.5);";
    superposition.appendChild(img);
    superposition.addEventListener("click", function () { superposition.remove(); });
    document.addEventListener(
      "keydown",
      function gestionEchap(e) {
        if (e.key === "Escape") { superposition.remove(); document.removeEventListener("keydown", gestionEchap); }
      }
    );
    document.body.appendChild(superposition);
  }

  // --- Recherche dans l'historique des discussions (filtre cote client,
  //     aucun aller-retour serveur) ----------------------------------------
  function filtrerDiscussions(terme) {
    var recherche = (terme || "").trim().toLowerCase();
    var items = document.querySelectorAll(".item-discussion");
    items.forEach(function (item) {
      var titre = item.querySelector(".titre-discussion");
      var texte = titre ? titre.textContent.toLowerCase() : "";
      var correspond = recherche.length === 0 || texte.indexOf(recherche) !== -1;
      item.classList.toggle("masque-recherche", !correspond);
    });
  }

  // --- Export de la discussion active en fichier texte --------------------
  function exporterDiscussion() {
    var fil = document.getElementById("fil-messages");
    if (!fil) return;
    var lignes = [];
    fil.querySelectorAll(".bloc-message").forEach(function (bloc) {
      var estUtilisateur = bloc.classList.contains("role-user");
      var conteneur = bloc.querySelector("[data-copy-text]");
      var texte = conteneur ? conteneur.getAttribute("data-copy-text") : "";
      if (!texte) return;
      lignes.push((estUtilisateur ? "Vous : " : "Assistant : ") + texte);
      lignes.push("");
    });
    if (lignes.length === 0) return;

    var contenu = lignes.join("\n");
    var blob = new Blob([contenu], { type: "text/plain;charset=utf-8" });
    var url = URL.createObjectURL(blob);
    var lien = document.createElement("a");
    lien.href = url;
    lien.download = "discussion-assistant-agricole-" + Date.now() + ".txt";
    document.body.appendChild(lien);
    lien.click();
    document.body.removeChild(lien);
    URL.revokeObjectURL(url);
  }

  // --- Copier le texte d'un message dans le presse-papiers ---------------
  function copierTexte(bouton) {
    var conteneur = bouton.closest("[data-copy-text]");
    var texte = conteneur ? conteneur.getAttribute("data-copy-text") : "";
    if (!texte) return;
    var reussite = function () {
      var libelle = bouton.querySelector(".libelle-action");
      var original = libelle ? libelle.textContent : null;
      bouton.classList.add("copie-effectuee");
      if (libelle) libelle.textContent = "Copié";
      setTimeout(function () {
        bouton.classList.remove("copie-effectuee");
        if (libelle && original) libelle.textContent = original;
      }, 1500);
    };
    if (navigator.clipboard && navigator.clipboard.writeText) {
      navigator.clipboard.writeText(texte).then(reussite).catch(function () { repliCopie(texte, reussite); });
    } else {
      repliCopie(texte, reussite);
    }
  }

  function repliCopie(texte, callback) {
    var zone = document.createElement("textarea");
    zone.value = texte;
    zone.style.position = "fixed";
    zone.style.opacity = "0";
    document.body.appendChild(zone);
    zone.select();
    try { document.execCommand("copy"); } catch (e) { /* ignore */ }
    document.body.removeChild(zone);
    if (callback) callback();
  }

  // --- Edition d'un message utilisateur (ouverture/fermeture cote client,
  //     seule la validation remonte au serveur) ---------------------------
  function ouvrirEdition(idx) {
    var bulle = document.querySelector('.groupe-bulle[data-idx="' + idx + '"]');
    if (!bulle) return;
    var affichage = bulle.querySelector(".vue-affichage");
    var edition = bulle.querySelector(".zone-edition-message");
    if (affichage) affichage.style.display = "none";
    if (edition) {
      edition.style.display = "flex";
      var champ = edition.querySelector("textarea");
      if (champ) {
        champ.focus();
        champ.selectionStart = champ.value.length;
        ajusterHauteurSaisie(champ);
      }
    }
  }

  function fermerEdition(idx) {
    var bulle = document.querySelector('.groupe-bulle[data-idx="' + idx + '"]');
    if (!bulle) return;
    var affichage = bulle.querySelector(".vue-affichage");
    var edition = bulle.querySelector(".zone-edition-message");
    if (affichage) affichage.style.display = "";
    if (edition) edition.style.display = "none";
  }

  function validerEdition(idx) {
    var bulle = document.querySelector('.groupe-bulle[data-idx="' + idx + '"]');
    if (!bulle) return;
    var champ = bulle.querySelector(".zone-edition-message textarea");
    if (!champ) return;
    var texte = champ.value.trim();
    if (texte.length === 0) return;
    Shiny.setInputValue("message_edite", { index: idx, texte: texte, nonce: Date.now() }, { priority: "event" });
  }

  // --- Delegation globale des clics ---------------------------------------
  document.addEventListener("click", function (evenement) {
    var cible = evenement.target;

    if (cible.closest("#bouton-bascule-theme")) {
      if (!interrupteurEnGlissement) basculerTheme();
      interrupteurEnGlissement = false;
      return;
    }

    if (cible.closest("#bouton-envoyer")) {
      envoyerMessageCourant();
      return;
    }

    if (cible.closest("#bouton-exporter-discussion")) {
      exporterDiscussion();
      return;
    }

    var boutonSuggestion = cible.closest(".suggestion-question");
    if (boutonSuggestion) {
      var zoneSaisie = document.getElementById("zone-saisie");
      if (zoneSaisie) zoneSaisie.value = boutonSuggestion.getAttribute("data-question") || "";
      envoyerMessageCourant();
      return;
    }

    var itemDiscussion = cible.closest(".item-discussion");
    var boutonSupprimer = cible.closest(".supprimer-discussion");
    if (boutonSupprimer && itemDiscussion) {
      evenement.stopPropagation();
      Shiny.setInputValue(
        "conversation_supprimee",
        { id: itemDiscussion.getAttribute("data-id"), nonce: Date.now() },
        { priority: "event" }
      );
      return;
    }
    if (itemDiscussion) {
      Shiny.setInputValue(
        "conversation_selectionnee",
        { id: itemDiscussion.getAttribute("data-id"), nonce: Date.now() },
        { priority: "event" }
      );
      return;
    }

    var boutonCopier = cible.closest('.bouton-action-message[data-action="copier"]');
    if (boutonCopier) { copierTexte(boutonCopier); return; }

    var boutonEditer = cible.closest('.bouton-action-message[data-action="editer"]');
    if (boutonEditer) { ouvrirEdition(boutonEditer.getAttribute("data-idx")); return; }

    var boutonAnnuler = cible.closest(".btn-annuler-edition");
    if (boutonAnnuler) { fermerEdition(boutonAnnuler.getAttribute("data-idx")); return; }

    var boutonEnregistrer = cible.closest(".btn-enregistrer-edition");
    if (boutonEnregistrer) { validerEdition(boutonEnregistrer.getAttribute("data-idx")); return; }

    var image = cible.closest(".carte-graphique img");
    if (image) { ouvrirLightbox(image.getAttribute("src"), image.getAttribute("alt")); return; }
  });

  document.addEventListener("input", function (evenement) {
    if (evenement.target && evenement.target.id === "zone-saisie") {
      ajusterHauteurSaisie(evenement.target);
      majBoutonEnvoyer();
    }
    if (evenement.target && evenement.target.id === "recherche-discussions") {
      filtrerDiscussions(evenement.target.value);
    }
  });

  document.addEventListener("keydown", function (evenement) {
    if (evenement.target && evenement.target.id === "zone-saisie") {
      if (evenement.key === "Enter" && !evenement.shiftKey) {
        evenement.preventDefault();
        envoyerMessageCourant();
      }
    }
  });

  // Le fil de messages est regenere par Shiny (renderUI) : on observe ses
  // mutations pour re-defiler vers le bas a chaque nouvel echange.
  function observerFilMessages() {
    var fil = document.getElementById("fil-messages");
    if (!fil) { setTimeout(observerFilMessages, 300); return; }
    var observateur = new MutationObserver(function () { defilerVersLeBas(); });
    observateur.observe(fil, { childList: true, subtree: true });
    defilerVersLeBas();
  }

  // La liste des discussions est aussi regeneree par Shiny a chaque
  // changement (nouvelle/suppression/selection) : on reapplique le filtre
  // de recherche en cours apres chaque re-rendu, sinon il serait perdu.
  function observerListeDiscussions() {
    var conteneur = document.getElementById("liste_discussions");
    if (!conteneur) { setTimeout(observerListeDiscussions, 300); return; }
    var observateur = new MutationObserver(function () {
      var champ = document.getElementById("recherche-discussions");
      if (champ && champ.value.trim().length > 0) filtrerDiscussions(champ.value);
    });
    observateur.observe(conteneur, { childList: true, subtree: true });
  }

  document.addEventListener("DOMContentLoaded", function () {
    initTheme();
    initInterrupteurGlissable();
    observerFilMessages();
    observerListeDiscussions();
    majBoutonEnvoyer();
  });

  // Shiny peut re-render #fil-messages avant meme que shiny:connected ne se
  // declenche une seconde fois ; on relance aussi apres chaque sortie Shiny.
  document.addEventListener("shiny:value", function (evenement) {
    if (evenement.target && evenement.target.id === "zone_messages") {
      setTimeout(defilerVersLeBas, 30);
    }
  });
})();
