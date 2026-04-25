# =============================================================================
# Script d'analyse statistique - Étude sur l'effet de l'anonymat et de l'estime 
# de soi sur la désirabilité sociale (Marlowe-Crowne)
# =============================================================================
# Date: Mars 2026
# Objectif: Nettoyage des données, encodage, calcul des scores, descriptives, 
# vérification des conditions d'application et tests d'hypothèses
# Données source: RESULTAT_COMBINATION.csv (N=60)
# =============================================================================

# ────────────────────────────────────────────────
# 1. Chargement des packages
# ────────────────────────────────────────────────
library(car)
library(psych)
library(effsize)

# ────────────────────────────────────────────────
# 2. Importation et renommage des colonnes
# ────────────────────────────────────────────────
data <- read.csv("RESULTAT_COMBINATION.csv")

noms_nets <- c(
  "condition",
  paste0("Q", 1:22),
  "age",
  "sexe"
)
names(data) <- noms_nets

# ────────────────────────────────────────────────
# 3. Encodage des variables
# ────────────────────────────────────────────────
# Variable sexe
# NOTE MÉTHODOLOGIQUE : La modalité "Je ne préfère pas répondre" est recodée en NA 
# afin d'obtenir une variable strictement dichotomique (Hommes/Femmes). 
# Cela entraîne une légère perte d'information sur la diversité de genre, 
# mais c'est statistiquement indispensable pour la réalisation du test t de Student.
data$sexe <- trimws(as.character(data$sexe))
data$sexe <- car::recode(data$sexe, "'Masculin'='1'; 'Féminin'='2'; 'Je ne préfère pas répondre'='NA'")
table(data$sexe)  # Vérification

# Encodage des items inversés Rosenberg
data$Q3 <- recode(data$Q3, "1=4; 2=3; 3=2; 4=1")
data$Q5 <- recode(data$Q5, "1=4; 2=3; 3=2; 4=1")
data$Q8 <- recode(data$Q8, "1=4; 2=3; 3=2; 4=1")
data$Q9 <- recode(data$Q9, "1=4; 2=3; 3=2; 4=1")

# Encodage Marlowe-Crowne
  # Items FAUX = 1
data$Q10 <- recode(data$Q10, "'FAUX'=1; 'VRAI'=0")
data$Q11 <- recode(data$Q11, "'FAUX'=1; 'VRAI'=0")
data$Q12 <- recode(data$Q12, "'FAUX'=1; 'VRAI'=0")
data$Q13 <- recode(data$Q13, "'FAUX'=1; 'VRAI'=0")
data$Q15 <- recode(data$Q15, "'FAUX'=1; 'VRAI'=0")
data$Q17 <- recode(data$Q17, "'FAUX'=1; 'VRAI'=0")
data$Q20 <- recode(data$Q20, "'FAUX'=1; 'VRAI'=0")
data$Q21 <- recode(data$Q21, "'FAUX'=1; 'VRAI'=0")

  # Items VRAI = 1
data$Q14 <- recode(data$Q14, "'VRAI'=1; 'FAUX'=0")
data$Q16 <- recode(data$Q16, "'VRAI'=1; 'FAUX'=0")
data$Q18 <- recode(data$Q18, "'VRAI'=1; 'FAUX'=0")
data$Q19 <- recode(data$Q19, "'VRAI'=1; 'FAUX'=0")
data$Q22 <- recode(data$Q22, "'VRAI'=1; 'FAUX'=0")

# ────────────────────────────────────────────────
# 4. Calcul des scores totaux
# ────────────────────────────────────────────────
data$VD1_Marlowe <- rowSums(data[, c("Q10","Q11","Q12","Q13","Q14","Q15","Q16","Q17","Q18","Q19","Q20","Q21","Q22")], na.rm = TRUE)
data$VD2_Rosenberg <- rowSums(data[, c("Q1","Q2","Q3","Q4","Q5","Q6","Q7","Q8","Q9")], na.rm = TRUE)

# ───────────────────────────────────────────────────────────────────────────
# 5. Création du groupe estime de soi (split par médiane)
# ───────────────────────────────────────────────────────────────────────────
# NOTE MÉTHODOLOGIQUE : Le score continu de Rosenberg (VD2) est transformé en 
# une variable catégorielle dichotomique (VI2 : Haute vs Faible) via la méthode 
# du "split par médiane". Ce choix permet de constituer deux groupes indépendants 
# pour tester l'hypothèse H2 avec un test t de Student 
mediane_rosenberg <- median(data$VD2_Rosenberg, na.rm = TRUE)
data$VI2_Estime <- ifelse(data$VD2_Rosenberg > mediane_rosenberg, "Haute", "Faible")
data$VI2_Estime <- as.factor(data$VI2_Estime)
data$condition <- as.factor(data$condition)

# ──────────────────────────────────────────────────────────────────────────
# 6. Statistiques descriptives et vérification des variables confondantes
# ──────────────────────────────────────────────────────────────────────────
# Sociodémographiques
table(data$sexe)
prop.table(table(data$sexe)) * 100
describe(data$age)

# Tests préliminaires (sexe et âge)
data_clean <- subset(data, sexe == 1 | sexe == 2)
data_clean$sexe <- as.factor(data_clean$sexe)

  # Vérification des conditions d'application pour les tests préliminaires (sexe)
      # Rosenberg
by(data_clean$VD2_Rosenberg, data_clean$sexe, shapiro.test)
leveneTest(data_clean$VD2_Rosenberg ~ data_clean$sexe, center = mean)
      # Marlowe
leveneTest(data_clean$VD1_Marlowe ~ data_clean$sexe, center = mean)
by(data_clean$VD1_Marlowe, data_clean$sexe, shapiro.test)
  
  # T-test pour le sexe
t.test(VD2_Rosenberg ~ sexe, data = data_clean, var.equal = TRUE)
t.test(VD1_Marlowe ~ sexe, data = data_clean, var.equal = TRUE)

# L'âge est-il une source de confusion ?
    # Rosenberg
plot(data$age, data$VD2_Rosenberg, main = "Relation entre l'âge et l'estime de soi", xlab = "Âge", ylab = "Score estime de soi")
cor.test(data$age, data$VD2_Rosenberg)
    # Marlowe
plot(data$age, data$VD1_Marlowe, main = "Relation entre l'âge et la désirabilité sociale", xlab = "Âge", ylab = "Score Marlowe-Crowne")
cor.test(data$age, data$VD1_Marlowe)

# Fiabilité (Cronbach)
    # Rosenberg
alpha(data[, c("Q1","Q2","Q3","Q4","Q5","Q6","Q7","Q8","Q9")])    
    # Marlowe-Crowne
alpha(data[, c("Q10","Q11","Q12","Q13","Q14","Q15","Q16","Q17","Q18","Q19","Q20","Q21","Q22")])  

# Descriptives par groupes
describeBy(data$VD1_Marlowe, group = list(data$condition, data$VI2_Estime))

# Visualisation
boxplot(VD1_Marlowe ~ condition * VI2_Estime, data = data,
        main = "Désirabilité sociale selon l'anonymat et l'estime de soi")

# ──────────────────────────────────────────────────────────────────────────
# 7. Conditions d'application des t-tests
# ──────────────────────────────────────────────────────────────────────────
# NOTE STATISTIQUE : Le sexe et l'âge n'étant pas des variables confondantes 
# (p > .05), nous reprenons les 'data' originales (N=60) pour les analyses 
# principales (H1, H2) afin de ne pas perdre d'information et de maximiser 
# la puissance statistique.

by(data$VD1_Marlowe, data$condition, shapiro.test)
leveneTest(data$VD1_Marlowe ~ data$condition)

by(data$VD1_Marlowe, data$VI2_Estime, shapiro.test)
leveneTest(data$VD1_Marlowe ~ data$VI2_Estime)

# ──────────────────────────────────────────────────────────────────────────
# 8. Tests d'hypothèses
# ──────────────────────────────────────────────────────────────────────────
  # H1 - Anonymat
t.test(data$VD1_Marlowe ~ data$condition, var.equal = TRUE)   
  # H2 - Estime de soi
t.test(data$VD1_Marlowe ~ data$VI2_Estime, var.equal = TRUE)  
  # H3 - Interaction : Évaluée manuellement via l'analyse canonique des moyennes (cf. Tableau 1 du rapport)

# ──────────────────────────────────────────────────────────────────────────
# 9. Tailles d'effet
# ──────────────────────────────────────────────────────────────────────────
cohen.d(data$VD1_Marlowe ~ data$condition)   # H1
cohen.d(data$VD1_Marlowe ~ data$VI2_Estime)  # H2

# =============================================================================
# Fin du script - Pour reproduction complète, exécuter séquentiellement
# =============================================================================

par(mfrow = c(1, 2))
hist(data$age,
     main = "Histogramme de l'âge",
     xlab = "Âge",
     col = "lightcoral",
     border = "white")

hist(data$VD1_Marlowe,
     main = "Histogramme du score Marlowe-Crowne",
     xlab = "Score Marlowe-Crowne",
     col = "red",
     border = "white")