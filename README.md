# 🧠 Effet de l'Estime de Soi et de l'Anonymat sur la Désirabilité Sociale

![Méthode](https://img.shields.io/badge/Méthode-Quasi--Expérimentale-blueviolet) ![Stats](https://img.shields.io/badge/Stats-Test_t_de_Student-blue) ![Échelle](https://img.shields.io/badge/Échelle-Marlowe--Crowne_&_Rosenberg-red) ![Traitement](https://img.shields.io/badge/Traitement-R-green)

## 📌 Présentation du Projet

Cette étude quasi-expérimentale examine dans quelle mesure **l'anonymat** et le **niveau d'estime de soi** influencent la tendance des étudiants à répondre de manière socialement désirable (hétéroduperie) lors de questionnaires d'auto-évaluation.

**Résultat majeur :** Aucune des trois hypothèses n'a atteint le seuil de significativité statistique. Toutefois, l'anonymat présente un **effet pratique modéré** ($d = -0{,}46$), et une interaction inattendue a été détectée : l'anonymat réduit davantage la désirabilité sociale chez les individus à **haute estime de soi**, à l'inverse de la prédiction initiale.

---

## 🚀 Objectifs de la Recherche

* **H1 :** L'anonymat réduit la tendance des étudiants à répondre de manière socialement désirable.
* **H2 :** Une estime de soi élevée diminue la désirabilité sociale.
* **H3 :** L'effet réducteur de l'anonymat est plus marqué chez les étudiants à **faible** estime de soi (hypothèse infirmée — l'effet est en réalité plus fort chez les étudiants à **haute** estime de soi).

---

## 🛠️ Stack Technique & Méthodologie

* **Outils :** Langage **R** — packages `car`, `psych`, `effsize`.
* **Plan expérimental :** Plan factoriel quasi-expérimental **2×2 inter-sujets** (Anonymat × Estime de soi).
* **Instruments :**
  * **Variable Indépendante 1 (provoquée) :** Condition d'anonymat — *Anonyme* vs *Identifié* (recueil de l'adresse e-mail).
  * **Variable Indépendante 2 (invoquée) :** Estime de soi mesurée par l'**Échelle de Rosenberg (RSES)**, opérationnalisée par split médian.
  * **Variable Dépendante :** Désirabilité sociale mesurée par l'**Échelle de Marlowe-Crowne (Forme C, 13 items)**.
* **Échantillon :** $N = 60$ étudiants universitaires (âge moyen : 20,15 ans ; 65 % de femmes).

---

## 📊 Analyses Clés & Insights

### 1. Test H1 — Effet de l'Anonymat

* Groupe Anonyme : $M = 4{,}73$ (ÉT = 2,80) vs Groupe Identifié : $M = 6{,}00$ (ÉT = 2,90).
* Test t non significatif : $t(58) = -1{,}78$, $p = .081$ — mais taille d'effet **modérée** : $d = -0{,}46$.
* Interprétation : la non-significativité s'explique probablement par un **manque de puissance statistique** (N = 60), non par une absence d'effet réel.

### 2. Test H2 — Effet de l'Estime de Soi

* Aucune différence significative : $t(58) = 0{,}11$, $p = .914$, $d = 0{,}03$.
* Ce résultat corrobore la distinction théorique de Paulhus & John (1998) : l'échelle de Marlowe-Crowne mesure l'**hétéroduperie** (gestion de l'impression), indépendante du niveau d'estime de soi.

### 3. Test H3 — Effet d'Interaction (Analyse Canonique)

| | Estime Faible | Estime Haute |
|---|---|---|
| **Condition Anonyme** | $M = 4{,}95$ | $M = 4{,}30$ |
| **Condition Identifiée** | $M = 6{,}00$ | $M = 6{,}00$ |

* Effet d'interaction détecté : **5 % > seuil de 4 %** → interaction confirmée.
* Direction **inverse** à la prédiction : l'anonymat réduit davantage la désirabilité chez les étudiants à **forte** estime de soi (−1,70 point vs −1,05 point).

---

## 📂 Structure du Repository

* `data/` : Données brutes au format CSV (`RESULTAT_COMBINATION.csv`, N = 60).
* `Script/` : Script R complet (nettoyage, encodage, tests d'hypothèses, tailles d'effet).
* `Rapport_complet.pdf` : Rapport détaillant le cadre théorique, la méthodologie et la discussion.

---

## 💡 Apprentissages

Ce projet illustre l'importance de la **taille d'effet** comme complément indispensable à la valeur p : une absence de significativité statistique ne signifie pas une absence d'effet pratique. Il démontre également l'intérêt de l'**analyse canonique des moyennes** pour explorer les effets d'interaction lorsque l'ANOVA n'est pas accessible.

---

*Réalisé par **Lê, H. T. A** et al. — Mars 2026*
