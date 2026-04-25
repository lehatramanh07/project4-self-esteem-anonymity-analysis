# Avant de travailler sur RStudio
  ## Créer un nouveau fichier Excel pour : Fusionner les fichiers (créer la colonne identifié + anonyme => condition)
  ## Supprimer les colonnes mail, heure et consentement
  ## Supprimer les lettres "ans" dans la colonne "age"
  ## Supprimer la question qui contient la valeur 5 (erreur de format)

# Librairies nécessaires
library(car)
library(psych)
library(effsize)

# Visualiser la structure des données
  ## Ouvrir le fichier
data <- read.csv("RESULTAT_COMBINATION.csv")

  ## Renommer les colonnes des questions en Q1, Q2, ..., Q22
noms_nets <- c(
  "condition",
  paste0("Q", 1:22),
  "age",
  "sexe"
)
names(data) <- noms_nets

# Encodage des données
  ## Encodage de la variable sexe
data$sexe <- trimws(as.character(data$sexe)) # Supprimer les espaces superflus en début et fin (certains participants ont ajouté des espaces par erreur)
data$sexe <- car::recode(data$sexe, "'Masculin'='1'; 'Féminin'='2'; 'Je ne préfère pas répondre'='NA'") # Une seule personne a choisi "Je ne préfère pas répondre", on la met en NA pour simplifier
table(data$sexe) # Vérifier le résultat
  ## Encodage des échelles
    ### Encodage de l'échelle d'estime de soi Rosenberg (9 premières colonnes après condition)
data$Q3 <- recode(data$Q3, "1=4; 2=3; 3=2; 4=1")
data$Q5 <- recode(data$Q5, "1=4; 2=3; 3=2; 4=1")
data$Q8 <- recode(data$Q8, "1=4; 2=3; 3=2; 4=1")
data$Q9 <- recode(data$Q9, "1=4; 2=3; 3=2; 4=1")

    ### Encodage de l'échelle de désirabilité sociale Marlowe-Crowne (13 colonnes suivantes)
      # Items où "FAUX" = 1
data$Q10 <- recode(data$Q10, "'FAUX'=1; 'VRAI'=0")
data$Q11 <- recode(data$Q11, "'FAUX'=1; 'VRAI'=0")
data$Q12 <- recode(data$Q12, "'FAUX'=1; 'VRAI'=0")
data$Q13 <- recode(data$Q13, "'FAUX'=1; 'VRAI'=0")
data$Q15 <- recode(data$Q15, "'FAUX'=1; 'VRAI'=0")
data$Q17 <- recode(data$Q17, "'FAUX'=1; 'VRAI'=0")
data$Q20 <- recode(data$Q20, "'FAUX'=1; 'VRAI'=0")
data$Q21 <- recode(data$Q21, "'FAUX'=1; 'VRAI'=0")

      # Items où "VRAI" = 1
data$Q14 <- recode(data$Q14, "'VRAI'=1; 'FAUX'=0")
data$Q16 <- recode(data$Q16, "'VRAI'=1; 'FAUX'=0")
data$Q18 <- recode(data$Q18, "'VRAI'=1; 'FAUX'=0")
data$Q19 <- recode(data$Q19, "'VRAI'=1; 'FAUX'=0")
data$Q22 <- recode(data$Q22, "'VRAI'=1; 'FAUX'=0")

# Vérification de la consistance interne (fiabilité) des échelles
  ## Échelle d'estime de soi Rosenberg (9 items après recodage)
alpha(data[, c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9")])
  ## Échelle de désirabilité sociale Marlowe-Crowne (13 items après recodage)
alpha(data[, c("Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20", "Q21", "Q22")])

# Création des variables dépendantes (VD)
  ## Calcul du score total Marlowe-Crowne (Q10 à Q22)
data$VD1_Marlowe <- rowSums(data[, c("Q10", "Q11", "Q12", "Q13", "Q14", "Q15", "Q16", "Q17", "Q18", "Q19", "Q20", "Q21", "Q22")], na.rm = TRUE)

  ## Calcul du score total Rosenberg (Q1 à Q9)
data$VD2_Rosenberg <- rowSums(data[, c("Q1", "Q2", "Q3", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9")], na.rm = TRUE)

# Création de la variable indépendante VI2 (groupes d'estime de soi)
  ## Lors du questionnaire, personne n'a déclaré directement "estime haute" ou "basse" → on utilise ifelse pour classer en deux groupes "Haute" et "Faible" selon la médiane
  ## Pas besoin de créer VI1 (anonymat) car la colonne "condition" a déjà été créée lors de la fusion des fichiers
mediane_rosenberg <- median(data$VD2_Rosenberg, na.rm = TRUE) # Calcul de la médiane du score Rosenberg
data$VI2_Estime <- ifelse(data$VD2_Rosenberg > mediane_rosenberg, "Haute", "Faible") # Création de la nouvelle colonne VI2_Estime : > médiane = Haute, sinon Faible
  ## Obligatoire : convertir en facteur pour les graphiques
data$VI2_Estime <- as.factor(data$VI2_Estime)
data$condition <- as.factor(data$condition) # Note : on utilise "condition" (minuscule) pour cohérence

# Statistiques descriptives
# Exploration des variables sociodémographiques
  ## Vérification de la distribution initiale du sexe et de l'âge
# Vérification du sexe (variable qualitative/nominale)
table(data$sexe)
prop.table(table(data$sexe)) * 100 # Pour voir les pourcentages

# Vérification de l'âge (variable quantitative)
library(psych)
describe(data$age) # Moyenne (mean), écart-type (sd), min, max de l'âge

# Comparaison de l'estime de soi entre hommes et femmes → Le sexe est-il une variable confondante ?
  ## Cette étape permet de vérifier si l'âge est une variable confondante
data_clean <- subset(data, sexe == 1 | sexe == 2) ## On nettoie avant car une personne a choisi "autre"
data_clean$sexe <- as.factor(data_clean$sexe)

## Test t pour échantillons indépendants
t.test(VD2_Rosenberg ~ sexe, data = data_clean, var.equal = TRUE)
  ## p-value : Groupe 1 (m=27.35) un peu plus élevé que Groupe 2 (m=25.13)
  ## Conclusion : Cependant, p=0.07 > 0.05, la différence n'est pas significative statistiquement → Le sexe n'influence pas le niveau d'estime de soi des participants

t.test(VD1_Marlowe ~ sexe, data = data_clean, var.equal = TRUE)
  ## Groupe 1 (m=5.15) et Groupe 2 (m=5.41) ont des moyennes très proches
  ## Avec p=0.74 >> 0.05, aucune différence significative entre les sexes pour la désirabilité sociale

# L'âge est-il une source de confusion ?
  ## Âge et estime de soi
    ## Graphique de dispersion (Scatterplot)
plot(data$age, data$VD2_Rosenberg,
     main = "Relation entre l'âge et l'estime de soi",
     xlab = "Âge", ylab = "Score d'estime de soi")
    ## Test de corrélation de Pearson → L'âge est quantitatif, Rosenberg aussi → on utilise la corrélation (coefficient de Bravais-Pearson)
cor.test(data$age, data$VD2_Rosenberg)

## Âge et anonymat
plot(data$age, data$VD1_Marlowe,
     main = "Relation entre l'âge et l'anonymat",
     xlab = "Âge", ylab = "Score de désirabilité sociale")
cor.test(data$age, data$VD1_Marlowe)
  ## Pour l'estime de soi : p-value = 0.3218. Comme p > 0.05 et r = 0.13 (très faible) → Pas de lien significatif entre âge et estime de soi
  ## Pour l'anonymat : p-value = 0.1018. De même, p > 0.05 et r = 0.21. Même s'il y a une légère tendance positive, elle est due au hasard et non significative dans la population

# Graphiques pour les deux variables indépendantes
  ## Boxplot pour détecter les valeurs aberrantes (outliers)
boxplot(VD1_Marlowe ~ condition * VI2_Estime, data = data,
        main = "Désirabilité sociale selon l'anonymat et l'estime de soi")
    ## Les deux petits cercles isolés à 12 points sur le boxplot sont des valeurs aberrantes (outliers / données aberrantes)
    ## Sur les 60 participants, 2 ont obtenu 12 points sur l'échelle Marlowe-Crowne. Selon leur groupe (anonyme ou identifié)
  ## Tableau descriptif (pour extraire moyennes et écarts-types pour le rapport)
describeBy(data$VD1_Marlowe, group = list(data$condition, data$VI2_Estime))
  ## Cette commande calcule les statistiques descriptives de base pour chaque sous-groupe
  ## data$VD1_Marlowe : indique qu'on calcule sur le score total Marlowe-Crowne (désirabilité sociale)
  ## group = list(data$condition, data$VI2_Estime) : divise les données selon la combinaison des deux variables indépendantes (VI1 et VI2)
    ## Groupe Anonyme + Estime Faible
    ## Groupe Identifié + Estime Faible
    ## Groupe Anonyme + Estime Haute
    ## Groupe Identifié + Estime Haute

# Conditions d'application
## Avant d'exécuter le test t pour échantillons indépendants, il faut vérifier 2 conditions obligatoires
## Normalité : test de Shapiro-Wilk
  ## Si la distribution d'un groupe n'est pas normale (ex. : asymétrie forte ou bimodale), la moyenne n'est plus représentative → on préférerait alors la médiane
  ## La violation de normalité n'est pas critique si les échantillons sont >10, mais il faut vérifier et rapporter honnêtement selon les normes scientifiques
## Homogénéité des variances : test de Levene
  ## La variance mesure la dispersion autour de la moyenne. Pour comparer deux groupes équitablement, leurs dispersions doivent être similaires
  ## Si variances homogènes (p > 0.05) : test t standard
  ## Si variances non homogènes (p < 0.05) : passer au test t de Welch (correction automatique)

## VÉRIFICATION DES CONDITIONS POUR H1 (VI1 : Anonymat)
by(data$VD1_Marlowe, data$condition, shapiro.test) # Normalité
leveneTest(data$VD1_Marlowe ~ data$condition) # Homogénéité des variances

## VÉRIFICATION DES CONDITIONS POUR H2 (VI2 : Estime de soi)
by(data$VD1_Marlowe, data$VI2_Estime, shapiro.test)
leveneTest(data$VD1_Marlowe ~ data$VI2_Estime)

## Conclusion : Interprétation des résultats
  ## Test de Shapiro-Wilk : H0 = la distribution est normale
    ## VI1 (anonymat) : Anonyme (p = 0.4123) ; Identifié (p = 0.7833)
    ## VI2 (estime) : Faible (p = 0.8133) ; Haute (p = 0.8098)
  ## Test de Levene : compare les variances entre groupes
  ## Question : "La variance du groupe Anonyme est-elle égale à celle du groupe Identifié ?" (Variance 1 = Variance 2)
  ## Résultat unique pour chaque test (groupes comparés 2 à 2)
    ## VI1 (anonymat) : p = 0.4632 > 0.05 → variances homogènes
    ## VI2 (estime) : p = 0.6599 > 0.05 → variances homogènes
    ## H0 : variances égales. p > 0.05 → on ne rejette pas H0 → variances homogènes

# Tests d'hypothèses
## TEST D'HYPOTHÈSE POUR H1 (VI1 - Anonymat)
t.test(data$VD1_Marlowe ~ data$condition, var.equal = TRUE)

## TEST D'HYPOTHÈSE POUR H2 (VI2 - Estime de soi)
t.test(data$VD1_Marlowe ~ data$VI2_Estime, var.equal = TRUE)

## Interprétation des résultats
  ## H1 (anonymat)
  ## H0 : Pas de différence de désirabilité sociale entre Anonyme et Identifié
  ## H1 : Il y a une différence
  ## Résultat : t = -1.7774, df = 58, p = 0.08075. p > 0.05 → on ne rejette pas H0
  ## Conclusion : Pas de différence significative entre Anonyme et Identifié

## H2 (estime de soi)
  ## H0 : Pas de différence entre Estime Faible et Haute
  ## H1 : Il y a une différence
  ## Résultat : t = 0.1078, df = 58, p = 0.9145
  ## Conclusion : p > 0.05 → on ne rejette pas H0

# Taille d'effet (Taille d'effet - Cohen's d)
  ## Taille d'effet pour H1
cohen.d(data$VD1_Marlowe ~ data$condition)
  ## Taille d'effet pour H2
cohen.d(data$VD1_Marlowe ~ data$VI2_Estime)
  ## Interprétation
  ## H1 : d = -0.4589 (small) → valeur absolue 0.46, entre petit (0.20) et moyen (0.50) selon Cohen
    ### p = 0.081 > 0.05 (non significatif statistiquement). Cependant, d = 0.46 indique une différence réelle notable entre Anonyme et Identifié. Comme l'a souligné le professeur : p > 0.05 peut être dû à un échantillon petit (N=60), donc puissance statistique faible, mais l'effet de taille montre que l'anonymat a un impact pratique sur la désirabilité sociale
  ## H2 : d = 0.0282 (negligible) → valeur 0.03 très faible (bien en dessous de 0.20). RStudio l'appelle "negligible" (négligeable)
    ### Cela correspond parfaitement à p = 0.914 → la variable estime de soi n'a aucun effet sur la désirabilité sociale dans cet échantillon