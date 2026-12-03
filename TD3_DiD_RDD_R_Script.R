
install.packages(c(
  "haven",
  "ggplot2",
  "rddensity",
  "rdrobust",
  "dplyr",
  "tidyr",
  "lmtest",
  "sandwich",
  "car"
))

library(haven)
death <- read_dta("C:/Users/akouandou/Downloads/ENSAI-RENNES/TD_Econométrie/death.dta")
View(death)
#===========================================================
# Construction des variables de traitement et de post
#===========================================================

library(dplyr)
library(tidyr)

# Variable de traitement
death$traite <- as.integer(
  death$st %in% c("IA", "NY", "VT", "WV")
)

# Variable temporelle post-r?forme
death$after <- as.integer(death$year >= 1965)

# Interaction DiD
death$did <- death$traite * death$after


#===========================================================
# Garder uniquement les années 1964 et 1965
#===========================================================

death <- death %>%
  filter(year %in% c(1964, 1965))


#===========================================================
# Visualiser les groupes
#===========================================================

table(death$traite, death$year)
str(death)


#===========================================================
# Question (a) : calcul manuel de l'estimateur DiD
#===========================================================

# Sauvegarder la base initiale pour les transformations
# temporaires (équivalent de preserve sous Stata)

death_temp <- death


#-----------------------------------------------------------
# Calcul des moyennes par groupe et par année
# ?quivalent de : collapse (mean) pc_mur, by(traite year)
#-----------------------------------------------------------

moyennes <- death_temp %>%
  group_by(traite, year) %>%
  summarise(
    pc_mur = mean(pc_mur, na.rm = TRUE),
    .groups = "drop"
  )


#-----------------------------------------------------------
# Passage du format long au format wide
# équivalent de : reshape wide pc_mur, i(traite) j(year)
#-----------------------------------------------------------

moyennes_wide <- moyennes %>%
  pivot_wider(
    names_from = year,
    values_from = pc_mur,
    names_prefix = "pc_mur"
  )


#-----------------------------------------------------------
# Calcul de la variation entre 1964 et 1965
#-----------------------------------------------------------

moyennes_wide <- moyennes_wide %>%
  mutate(
    change = pc_mur1965 - pc_mur1964
  )


#-----------------------------------------------------------
# Vérification des variations
#-----------------------------------------------------------

print(
  moyennes_wide %>%
    select(traite, pc_mur1964, pc_mur1965, change)
)


#-----------------------------------------------------------
# Calcul des variations par groupe
#-----------------------------------------------------------

variation_controle <- moyennes_wide$change[
  moyennes_wide$traite == 0
]

variation_traite <- moyennes_wide$change[
  moyennes_wide$traite == 1
]


#-----------------------------------------------------------
# Calcul de l'estimateur Difference-in-Differences
#-----------------------------------------------------------

did <- variation_traite - variation_controle


#-----------------------------------------------------------
# Affichage des résultats
#-----------------------------------------------------------

cat("Variation groupe controle = ",
    variation_controle, "\n")

cat("Variation groupe trait?   = ",
    variation_traite, "\n")

cat("Estimateur DiD             = ",
 
       did, "\n")
#-----------------------------------------------------------
# Estimation du modèle DiD: Question 1(b)(i)
#-----------------------------------------------------------

modele_did <- lm(
  pc_mur ~ traite + after + did,
  data = death_temp
)

# Affichage de toutes les statistiques
summary(modele_did)

#-----------------------------------------------------------
# Estimation du mod?le DiD: 1(b)(ii) - observations r?p?t?es
#-----------------------------------------------------------

# R?sultats avec erreurs-types clusteris?es au niveau de l'?tat
library(lmtest)
library(sandwich)

coeftest(modele_did, vcov. = vcovCL(modele_did, cluster = ~ st))








#-----------------------------------------------------------------------------
# Estimation du mod?le DiD: Correction 1(b)(iii) et (iv) - première différence
#-----------------------------------------------------------------------------

# Installer les packages si nécessaire
# install.packages(c("dplyr", "tidyr", "lmtest", "sandwich"))

library(dplyr)
library(tidyr)
library(lmtest)
library(sandwich)

# 1. Conserver les deux années étudiées
death_temp <- death %>%
  filter(year %in% c(1964, 1965))

# 2. Ne garder que les variables nécessaires
death_temp <- death_temp %>%
  select(st, year, pc_mur, traite)

# 3. Vérifier l'unicité? des observations Etat-année
stopifnot(
  !anyDuplicated(death_temp[c("st", "year")])
)

# 4. Passage du format long au format wide
death_wide <- death_temp %>%
  pivot_wider(
    id_cols = st,
    names_from = year,
    values_from = pc_mur,
    names_prefix = "pc_mur"
  )

# 5. Calcul de la première différence
death_wide <- death_wide %>%
  mutate(
    delta_pc_mur = pc_mur1965 - pc_mur1964
  )

# 6. Récupérer la variable de traitement au niveau de l'Etat
death_treat <- death_temp %>%
  group_by(st) %>%
  summarise(
    traite = first(traite),
    .groups = "drop"
  )

death_wide <- death_wide %>%
  left_join(death_treat, by = "st")

# 7. Estimation de la régression en premières différences
modele_fd <- lm(
  delta_pc_mur ~ traite,
  data = death_wide
)

# Erreurs-types robustes clusterisées par Etat
resultats_fd <- coeftest(
  modele_fd,
  vcov. = vcovCL(modele_fd, cluster = ~ st)
)

print(resultats_fd)

# 8. Statistiques descriptives par groupe
statistiques <- death_wide %>%
  group_by(traite) %>%
  summarise(
    n = sum(!is.na(delta_pc_mur)),
    mean = mean(delta_pc_mur, na.rm = TRUE),
    sd = sd(delta_pc_mur, na.rm = TRUE),
    min = min(delta_pc_mur, na.rm = TRUE),
    max = max(delta_pc_mur, na.rm = TRUE),
    .groups = "drop"
  )

print(statistiques)



#-----------------------------------------------------------------------------
# Estimation du modèle DiD: Correction: Question (1)(c)
#-----------------------------------------------------------------------------

library(haven)
death <- read_dta("C:/Users/akouandou/Downloads/ENSAI-RENNES/TD_Econométrie/death.dta")
View(death)
# Packages nécessaires
library(dplyr)
library(lmtest)
library(sandwich)

# 1. Construire les variables de traitement et de p?riode
death <- death %>%
  mutate(
    traite = as.integer(st %in% c("IA", "NY", "VT", "WV")),
    after  = as.integer(year >= 1965),
    did    = traite * after
  )

# 2. Conserver les observations avant 1965
death_pre <- death %>%
  filter(year < 1965) %>%
  mutate(time = year - 1960)

# 3. Régression avec tendance temporelle différenciée
modele_trends <- lm(
  pc_mur ~ traite * time,
  data = death_pre
)

# Afficher les r?sultats
summary(modele_trends)

# 4. Tester l'égalité des tendances temporelles
# H0 : coefficient de l'interaction traite:time = 0

linearHypothesis <- car::linearHypothesis(
  modele_trends,
  "traite:time = 0"
)

print(linearHypothesis)



#-----------------------------------------------------------------------------
# Partie RD: Correction 2(c) - manipulation du score
#-----------------------------------------------------------------------------

library(haven)
TUTO_RD <- read_dta("C:/Users/akouandou/Downloads/ENSAI-RENNES/TD_Econom?trie/TUTO_RD.dta")
View(TUTO_RD)

# 1. Installer le package (une seule fois)
install.packages("rddensity")

# 2. Charger le package (? chaque nouvelle session R)
library(rddensity)

# 3. Effectuer le test de densit? au seuil de 70
test_density <- rddensity(
  X = TUTO_RD$entrance_exam,
  c = 70
)

# 4. Tracer la densit? autour du seuil
library(rddensity)
rdplotdensity(
  rdd = test_density,
  X = TUTO_RD$entrance_exam
)


# 5. R?sultats d?taill?s du test
summary(test_density)


#-----------------------------------------------------------------------------
# Partie RD: Correction 2(d) - manipulation du score
#-----------------------------------------------------------------------------

ggplot(TUTO_RD, aes(x = entrance_exam, y = exit_exam)) +
  geom_point(alpha = 0.25) +
  geom_smooth(
    data = subset(TUTO_RD, entrance_exam < 70),
    method = "lm",
    formula = y ~ x,
    se = TRUE,
    color = "blue"
  ) +
  geom_smooth(
    data = subset(TUTO_RD, entrance_exam >= 70),
    method = "lm",
    formula = y ~ x,
    se = TRUE,
    color = "darkgreen"
  ) +
  geom_vline(
    xintercept = 70,
    linetype = "dashed",
    color = "red"
  ) +
  labs(
    title = "Regression Discontinuity Design",
    subtitle = "Linear trends on both sides of the cutoff",
    x = "Entrance exam score",
    y = "Exit exam score"
  ) +
  theme_minimal()








#-----------------------------------------------------------------------------
# Partie RD: Correction 2(e) - manipulation du score
#-----------------------------------------------------------------------------

# V?rifier les modalit?s de la variable
table(TUTO_RD$tutoring, useNA = "ifany")

# V?rifier les modalit?s de la variable descriptive
table(TUTO_RD$tutoring_text, useNA = "ifany")


#Centrer la variable d'assignation: On commence par centrer le score d'entr?e autour du seuil 

TUTO_RD$score_centered <- TUTO_RD$entrance_exam - 70

#Estimer le modèle linéaire demandé

modele1 <- lm(
  exit_exam ~ score_centered + tutoring,
  data = TUTO_RD
)

summary(modele1)

#Estimer le modèle linéaire demand?
# Mod?le quadratique
modele2 <- lm(
  exit_exam ~ score_centered +
    I(score_centered^2) + tutoring,
  data = TUTO_RD
)

summary(modele2)

# Mod?le cubique
modele3 <- lm(
  exit_exam ~ score_centered +
    I(score_centered^2) +
    I(score_centered^3) + tutoring,
  data = TUTO_RD
)

summary(modele3)

# Mod?le quartique
modele4 <- lm(
  exit_exam ~ score_centered +
    I(score_centered^2) +
    I(score_centered^3) +
    I(score_centered^4) + tutoring,
  data = TUTO_RD
)

summary(modele4)

#Estimer les modèles avec différentes bandes passantes

# Bande passante de +/- 20 points
TUTO_RD_bw20 <- subset(TUTO_RD, abs(score_centered) <= 20)

# Bande passante de +/- 10 points
TUTO_RD_bw10 <- subset(TUTO_RD, abs(score_centered) <= 10)

# Bande passante de +/- 5 points
TUTO_RD_bw5 <- subset(TUTO_RD, abs(score_centered) <= 5)

# R?gressions
modele_bw20 <- lm(
  exit_exam ~ score_centered + tutoring,
  data = TUTO_RD_bw20
)
summary(modele_bw20)


modele_bw10 <- lm(
  exit_exam ~ score_centered + tutoring,
  data = TUTO_RD_bw10
)
summary(modele_bw10)

modele_bw5 <- lm(
  exit_exam ~ score_centered + tutoring,
  data = TUTO_RD_bw5
)
summary(modele_bw5)


#Comparer simultanément tous les modèles

install.packages("modelsummary") 
library(modelsummary)

modelsummary(
  list(
    "Lin?aire" = modele1,
    "Quadratique" = modele2,
    "Cubique" = modele3,
    "Quartique" = modele4,
    "Bande +/- 20" = modele_bw20,
    "Bande +/- 10" = modele_bw10,
    "Bande +/- 5" = modele_bw5
  ),
  statistic = "({std.error})",
  stars = TRUE,
  gof_map = c("nobs", "r.squared", "adj.r.squared"),
  title = "Estimation de l'effet du programme de tutorat"
)


#-----------------------------------------------------------------------------
# Partie RD: Correction 2(f) - Estimation non paramétrique
#-----------------------------------------------------------------------------

install.packages("rdrobust")  
library(rdrobust)

#répartition du tutorat de part et d'autre du seuil

table(
  TUTO_RD$tutoring,
  TUTO_RD$entrance_exam >= 70
)

#Estimer le Fuzzy RDD

TUTO_RD$tutoring_num <- ifelse(
  TUTO_RD$tutoring == TRUE,
  1,
  0
)

table(TUTO_RD$tutoring_num, useNA = "ifany")


library(rdrobust)

rd_est <- rdrobust(
  y = TUTO_RD$exit_exam,
  x = TUTO_RD$entrance_exam,
  c = 70,
  fuzzy = TUTO_RD$tutoring_num
)

summary(rd_est)


# Bande passante de 5 points
rd_bw5 <- rdrobust(
  y = TUTO_RD$exit_exam,
  x = TUTO_RD$entrance_exam,
  c = 70,
  fuzzy = TUTO_RD$tutoring_num,
  h = c(5, 5)
)

# Bande passante de 10 points
rd_bw10 <- rdrobust(
  y = TUTO_RD$exit_exam,
  x = TUTO_RD$entrance_exam,
  c = 70,
  fuzzy = TUTO_RD$tutoring_num,
  h = c(10, 10)
)

# Bande passante de 20 points
rd_bw20 <- rdrobust(
  y = TUTO_RD$exit_exam,
  x = TUTO_RD$entrance_exam,
  c = 70,
  fuzzy = TUTO_RD$tutoring_num,
  h = c(20, 20)
)

summary(rd_bw5)
summary(rd_bw10)
summary(rd_bw20)
