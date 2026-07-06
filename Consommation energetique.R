# =============================================================================
# PROJET SOMMATIF UA3 — Prédiction de la Consommation Énergétique des Bâtiments
# EcoConseil+ pour l'ADEME
# =============================================================================

# VARIABLES :
#   conso_energie       kWh/m²/an
#   surface             m²
#   hauteur_plafond     mètres
#   isolation           score 1 (très mauvaise) à 10 (excellente)
#   nbr_occupants       nombre entier
#   temperature_moy     °C (température extérieure annuelle moyenne)
#   orientation         indice 1=Nord à 10=Sud 
#   age_batiment        années
#   type_energie        1=Électrique  2=Gaz  3=Renouvelable


# --- Packages -----------------------------------------------------------------

# install.packages(c("GGally", "car", "performance", "lmtest", "MASS",
#                    "leaps", "lm.beta", "ggplot2", "dplyr",
#                    "nortest", "corrplot", "reshape2", psych))

library(GGally)       # ggpairs()            
library(car)          # scatterplotMatrix(), vif(), influencePlot() 
library(performance)  # check_model(), check_collinearity() 
library(lmtest)       # bptest(), harvtest(), dwtest() 
library(MASS)         # stepAIC(), boxcox()  
library(leaps)        # regsubsets()        
library(lm.beta)      # lm.beta()           
library(ggplot2)      # visualisations
library(dplyr)        # manipulation données
library(nortest)      # lillie.test()        
library(corrplot)     # corrplot()
library(reshape2)     # melt()
library(psych)        # describe()




# --------------------------------------- PARTIE 1 — ANALYSE EXPLORATOIRE DES DONNÉES -------------------------------------



# --- 1.0 Chargement et préparation -------------------------------------------


donnees <- read.csv("C:/Users/lenev/Downloads/Projet_20261/Projet_2026/energy_data.csv")

cat("Dimensions :", nrow(donnees), "lignes x", ncol(donnees), "colonnes\n")
#notre jeu de donnée comporte 1208 lignes et 9 colonnes

#apercu du jeu de données
head(donnees)

#structure des données
str(donnees)

#exploration préalable des données
describe(donnees)

# Conversion en facteur pour type_energie et nombre_occupants

donnees$type_energie <- factor(donnees$type_energie,
                               levels = 1:3,
                               labels = c("Electrique", "Gaz", "Renouvelable"))

donnees$occupation_batiment <- cut(
  donnees$nbr_occupants,
  breaks = c(0, 2, 4, 6, 8),
  labels = c("faible", "moyen_faible", "moyen_élevé", "élevé"),
  right = TRUE)



# --- 1.1 Statistiques descriptives -------------------------------------------

summary(donnees)
describe(donnees)

# Statistiques par type d'énergie
# Les moyennes par groupe sont souvent révélatrices dans un contexte métier.
#par type d'energie
res_type_energie <- donnees %>%
  group_by(type_energie) %>%
  summarise(
    n           = n(),
    conso_moy   = round(mean(conso_energie), 1),
    conso_sd    = round(sd(conso_energie), 1),
    surface_moy = round(mean(surface), 1),
    age_moy     = round(mean(age_batiment), 1),
    iso_moy     = round(mean(isolation), 2)
  )

# Observations: Électrique=255.6, Gaz=215.2, Renouvelable=171.1 kWh/m²/an
# L'écart de 84.5 kWh/m²/an entre électrique et renouvelable est frappant.

#par nombre niveau d'occupation
donnees %>%
  group_by(occupation_batiment) %>%
  summarise(
    n           = n(),
    conso_moy   = round(mean(conso_energie), 1),
    conso_sd    = round(sd(conso_energie), 1),
    surface_moy = round(mean(surface), 1),
    age_moy     = round(mean(age_batiment), 1),
    iso_moy     = round(mean(isolation), 2)
  )

# --- 1.2 Matrice de corrélation ------------------------------------
#données numeriques
donnees.num <- dplyr::select(
  donnees,
  conso_energie, surface, hauteur_plafond, isolation,
  temperature_moy, orientation, age_batiment)

#matrice de correlation
cor_mat <- cor(donnees.num, use = "complete.obs")
print(round(cor_mat, 3))

# Visualisation avec corrplot
corrplot(cor_mat,
         method      = "color",
         type        = "upper",
         addCoef.col = "black",
         number.cex  = 0.75,
         tl.col      = "black",
         tl.srt      = 45,
         col         = colorRampPalette(c("#1C7293","white","#E76F51"))(200),
         title       = "Matrice de corrélation — Consommation énergétique",
         mar         = c(0, 0, 2, 0))

# Matrice complète avec ggpairs
ggpairs(donnees.num,
        title = "Corrélations et distributions — Variables numériques",
        upper = list(continuous = wrap("cor", size = 3.5, color = "navy")),
        lower = list(continuous = wrap("points", alpha = 0.2, size = 0.6)),
        diag  = list(continuous = wrap("densityDiag",
                                       fill = "#1C7293", alpha = 0.4)))
# Résultats clés (corrélations avec conso_energie, calculées sur les données) :
#   surface         r = +0.428   corrélation positive modérée 
#   age_batiment    r = +0.289   bâtiments anciens plus énergivores 
#   temperature_moy r = -0.245   plus chaud = moins de chauffage 
#   nbr_occupants   r = +0.139   effet faible
#   orientation     r = -0.120   très faible
#   hauteur_plafond r = +0.089   positif mais faible
#   isolation       r = -0.078   négatif 
#                                 
#
# Entre prédicteurs : aucune corrélation forte (max |r| < 0.15)
# implique un Faible risque de multicolinéarité a priori. À confirmer avec le VIF.

# --- 1.3 Étude de la linéarité -------------------------------------

#scatterplotMatrix()
scatterplotMatrix(
  donnees.num,
  smooth   = FALSE,
  pch      = 19,
  col      = "#1C7293",
  regLine  = list(col = "red"),
  main     = "Linéarité : conso_energie vs variables numériques"
)

# Graphiques individuels avec courbe LOWESS
# La courbe orange (LOWESS) est non-paramétrique et  a pour but de reveler les relations  non-linéaires.
var_cont <- c("surface", "hauteur_plafond", "isolation",
              "temperature_moy", "orientation", "age_batiment")
par(mfrow = c(2, 4))
for (v in var_cont) {
  plot(donnees[[v]], donnees$conso_energie,
       xlab = v, ylab = "conso_energie",
       main = paste("conso ~", v),
       pch  = 19, col = rgb(0.11, 0.45, 0.57, 0.3), cex = 0.7)
  abline(lm(donnees$conso_energie ~ donnees[[v]]),
         col = "red", lwd = 2)
  lines(lowess(donnees[[v]], donnees$conso_energie),
        col = "orange", lwd = 2, lty = 2)
}
par(mfrow = c(1, 1))

# Graphique pour identifier les effets polynomiaux

ggplot(melt(donnees.num, id.vars = "conso_energie"), aes(value, conso_energie)) +
  geom_point(alpha = 0.25, size = 0.6) +
  geom_smooth(method = "lm",    se = FALSE,
              color = "blue", linetype = "dashed") +
  geom_smooth(method = "loess", se = FALSE, color = "red") +
  facet_wrap(~ variable, scales = "free_x") +
  labs(title    = "Détection des effets non-linéaires",
       subtitle = "Rouge = loess (non-paramétrique) | Bleu = régression linéaire",
       x = "Valeur du prédicteur", y = "conso_energie") +
  theme_bw()
# Observation : la courbe loess pour "surface" s'incurve légèrement pour les
# très grandes surfaces (>180 m²), ce qui suggère un effet polynomial possible.



# Boxplot par type d'énergie
ggplot(donnees, aes(x = type_energie, y = conso_energie,
                    fill = type_energie)) +
  geom_boxplot(alpha = 0.7, outlier.colour = "red", outlier.size = 1.5) +
  scale_fill_manual(values = c("#E76F51", "#1C7293", "#02C39A")) +
  labs(title    = "Consommation énergétique par type d'énergie",
       subtitle = "Électrique > Gaz > Renouvelable — différences importantes",
       x = "Type d'énergie", y = "kWh/m²/an") +
  theme_minimal() +
  theme(legend.position = "none")

# Boxplot par categorie d'occupation de batiment

ggplot(donnees, aes(x = occupation_batiment, y = conso_energie,
                    fill = occupation_batiment)) +
  geom_boxplot(alpha = 0.7, outlier.colour = "red", outlier.size = 1.5) +
  scale_fill_manual(values = c("#E76F51", "#1C7293", "#02C39A", "grey60")) +
  labs(title    = "Consommation énergétique par catégorie d'occupation des batiments",
       subtitle = "",
       x = "occupation batiments", y = "kWh/m²/an") +
  theme_minimal() +
  theme(legend.position = "none")



# ------------------ PARTIE 2 — CONSTRUCTION DU MODÈLE COMPLET ET VÉRIFICATION DES CONDITIONS D'APPLICATION--------------------------------------





# --- 2.1 Ajustement du modèle complet (cours 9) ------------------------------
# modele de base

modele_complet <- lm(conso_energie ~ surface + hauteur_plafond + isolation + temperature_moy + orientation +
                       age_batiment + type_energie + occupation_batiment,
                     data = donnees)

summary(modele_complet)

# Intervalles de confiance à 95%

confint(modele_complet, level = 0.95)


# Interprétation (toutes les autres variables constantes — ceteris paribus) :
# β(surface)      > 0 : chaque m² supplémentaire augmente la consommation
# β(isolation)    :  (=meilleure isolation = moins de consosommation
# β(age_batiment) > 0 : plus ancien = moins bien isolé, donc plus énergivore 
# β(temperature_moy) < 0 : plus chaud = moins de chauffage requis 
# β(Gaz)          < 0 vs Électrique : le gaz consomme moins en kWh 
# β(Renouvelable) << 0 vs Électrique : renouvelable = le plus sobre 
#


# Verification des conditions d'applications du modeles -------------------


# ---  Diagnostic visuel global ----------------------------------

check_model(modele_complet)



# ---  Normalité des résidus -----------------------------------------------

residus <- residuals(modele_complet)

# Q-Q plot
qqnorm(residus,
       main = "Q-Q Plot des résidus — Modèle complet",
       pch  = 19, col = rgb(0.11, 0.45, 0.57, 0.4))
qqline(residus, col = "red", lwd = 2)


# Histogramme avec courbe normale théorique
hist(residus,
     breaks      = 40,
     col         = "#1C7293",
     probability = TRUE,
     main        = "Distribution des résidus",
     xlab        = "Résidus")
curve(dnorm(x, mean = mean(residus), sd = sd(residus)),
      add = TRUE, col = "red", lwd = 2)


# Test de Lilliefors pour la normalité
#H0 : la distribution des residus suit une loi normale
#H1 : la distribution des résidus ne suit pas une loi normale

print(lillie.test(residus))

#on garde H0

# ---  Homoscédasticité -------------------


# Graphique résidus vs valeurs ajustées
plot(fitted(modele_complet), residus,
     xlab = "Valeurs ajustées", ylab = "Résidus",
     main = "Résidus vs Valeurs ajustées — Homoscédasticité",
     pch  = 19, col = rgb(0.11, 0.45, 0.57, 0.3), cex = 0.7)
abline(h = 0, col = "red", lwd = 2, lty = 2)
lines(lowess(fitted(modele_complet), residus), col = "orange", lwd = 2)


# Résidus standardisés vs valeurs ajustées 
plot(modele_complet, which = 3)

# Test de Breusch-Pagan 

#H0: variance des résidus est constante
#H1: variance des résidus n'est pas constante

bp_res <- bptest(modele_complet)
print(bp_res)

#on garde H0

# ---  Multicolinéarité ------------------------------------
# Un VIF inférieur à 5 indique une faible corrélation.
#  Entre 5 et 10 : modérée. Supérieur à 10 : non tolérable.


print(vif(modele_complet))
check_collinearity(modele_complet)
#faible correlation entre les variables explicatives

# ---  Indépendance des résidus --------------------------------
#autocorrelation
#H0: absence d'autocorrelation
#H1: presence d'autocorrelation
print(dwtest(modele_complet))
#on garde H0





#----------------------------------------- PARTIE 3 — SÉLECTION DES VARIABLES --------------------------------------




# ---  Best Subset Selection ----------------------
# Toutes les combinaisons possibles sont évaluées. On retient le meilleur
# modèle pour chaque taille selon R²adj, Cp de Mallows et BIC.



# On crée la matrice de design pour que les dummies de type_energie soient incluses correctement dans la recherche exhaustive.
X_mat <- model.matrix(conso_energie ~ surface + hauteur_plafond + isolation +
                        temperature_moy + orientation +
                        age_batiment + type_energie + occupation_batiment,
                      data = donnees)[, -1]
donnees_bs <- data.frame(conso_energie = donnees$conso_energie, X_mat)

choix <- regsubsets(conso_energie ~ .,
                    data   = donnees_bs,
                    nbest  = 1,
                    nvmax  = 13,
                    method = "exhaustive")
sc = summary(choix)
sc
# Tableau de synthèse 

print(cbind(sc$which,
            round(cbind(AdjR2 = sc$adjr2,
                        Cp    = sc$cp,
                        BIC   = sc$bic), 3)))

# Modèle optimal selon chaque critère
n_bic   <- which.min(sc$bic)
n_adjr2 <- which.max(sc$adjr2)
n_cp    <- which.min(abs(sc$cp - (seq_along(sc$cp) + 1)))

#le meilleur modele selon tous les criteres est celui qui comprend toutes les variables explicatives

# Graphiques des critères
par(mfrow = c(1, 3))
plot(sc$adjr2, type = "b", pch = 19, col = "#1C7293",
     xlab = "Nb variables", ylab = "R² ajusté", main = "R² ajusté")
points(n_adjr2, sc$adjr2[n_adjr2], pch = 8, cex = 2.5, col = "red")

plot(sc$bic, type = "b", pch = 19, col = "#1C7293",
     xlab = "Nb variables", ylab = "BIC", main = "BIC (min = meilleur)")
points(n_bic, sc$bic[n_bic], pch = 8, cex = 2.5, col = "red")

plot(sc$cp, type = "b", pch = 19, col = "#028090",
     xlab = "Nb variables", ylab = "Cp", main = "Cp de Mallows")
abline(a = 1, b = 1, col = "red", lty = 2)
par(mfrow = c(1, 1))


# ---  Stepwise AIC  -------------------------



modele_null <- lm(conso_energie ~ surface + hauteur_plafond + isolation + temperature_moy + orientation +
                    age_batiment + type_energie + occupation_batiment,
                  data = donnees)

modele_step_AIC <- stepAIC(modele_null,
                           scope     = list(lower = modele_null,
                                            upper = modele_complet),
                           direction = "both",
                           trace     = TRUE)

summary(modele_step_AIC)

# Stepwise BIC (pénalisation plus stricte, k = log(n))

modele_step_BIC <- stepAIC(modele_null,
                           scope     = list(lower = modele_null,
                                            upper = modele_complet),
                           direction = "both",
                           k         = log(nrow(donnees)),
                           trace     = FALSE)

summary(modele_step_BIC)

#les differentes methodes de selection de variables confirment l'inclusion de toutes les variables explicatives dans le modele



# de ce fait nous pouvont partir sur n'importe lequel des modeles comme modele de reference pour la suite pour la suite 
modele_ref <- modele_step_AIC

# ---  Variables les plus importantes ---------------
# Les coefficients standardisés permettent de comparer l'importance relative
# des variables indépendamment de leurs unités de mesure.


std_coef <- lm.beta(modele_ref)
print(std_coef)

# Tri par importance absolue
beta_df <- data.frame(
  variable = names(std_coef$standardized.coefficients[-1]),
  beta_std = as.numeric(std_coef$standardized.coefficients[-1])
) %>%
  filter(!is.na(beta_std)) %>%
  arrange(desc(abs(beta_std)))


print(beta_df)

# Visualisation
ggplot(beta_df,
       aes(x = reorder(variable, abs(beta_std)),
           y = beta_std, fill = beta_std > 0)) +
  geom_col(alpha = 0.85) +
  coord_flip() +
  scale_fill_manual(values = c("#E76F51", "#1C7293"),
                    labels  = c("Réduit la conso", "Augmente la conso")) +
  labs(title    = "Importance relative des variables",
       subtitle = paste(""),
       x = NULL, y = "coef standardisé", fill = "") +
  theme_minimal(base_size = 13)

# ANOVA : contribution de chaque variable à la variance totale

anova(modele_ref)




# ------------------------------------------PARTIE 4 — AMÉLIORATION DU MODÈLE ---------------------------------------




# ---  Terme polynomial ------------------------------
#


# Modèle polynomial
modele_poly <- lm(conso_energie ~ surface + I(surface^2) + hauteur_plafond + isolation +
                    temperature_moy + orientation + age_batiment +
                    type_energie + occupation_batiment,
                  data = donnees)

summary(modele_poly)

# Test de Fisher 
#H0: l'ajout du terme polynomial n'ameliore pas le modele

#H1: l'ajout du terme polynomial ameliore le modele

anova_poly <- anova(modele_ref, modele_poly)
print(anova_poly)

# on garde H0



# ---  Effet d'interaction : surface × type_energie ------------
#


# Visualisation de l'interaction 

coplot(conso_energie ~ surface | type_energie,
       panel = function(x, y, ...) {
         points(x, y, pch = 16, col = rgb(0.1, 0.4, 0.6, 0.3), cex = 0.7)
         abline(lm(y ~ x), col = "red", lwd = 2)
       },
       data = donnees,
       ylab = "conso_energie (kWh/m²/an)",
       xlab = "Surface (m²)")


ggplot(donnees, aes(x = surface, y = conso_energie,
                    color = type_energie)) +
  geom_point(alpha = 0.15, size = 0.8) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 1.3) +
  scale_color_manual(values = c("#E76F51", "#1C7293", "#02C39A")) +
  labs(title    = "Visualisation de l'interaction surface × type_energie",
       subtitle = paste(""),
       x     = "Surface (m²)", y = "conso_energie (kWh/m²/an)",
       color = "Type d'énergie") +
  theme_minimal(base_size = 13)



# Modèle avec interaction 
modele_inter <- lm(conso_energie ~ surface * type_energie +
                     hauteur_plafond + isolation +
                     temperature_moy + orientation + age_batiment +
                     type_energie + occupation_batiment,
                   data = donnees)


summary(modele_inter)

# Test ANOVA 
#H0: l'ajout de l'interaction n'ameliore pas le modele

#H1: l'ajout de l'interaction ameliore le modele

anova_inter <- anova(modele_ref, modele_inter)
print(anova_inter)

#l'ajout de l'interaction améliore le modele 



#  ------------------------------ CHOIX DU MODELE FINAL PREDICTIONS ET RECOMMANDATIONS --------------------


# On compare tous les modèles construits et on choisit le modèle final.
# Puis on produit les recommandations pour l'ADEME.

# --- Tableau comparatif des modèles --------------------------------------

modeles <- list(
  "Complet"        = modele_complet,
  "Step AIC"       = modele_step_AIC,
  "Step BIC"       = modele_step_BIC,
  "Polynomial"     = modele_poly,
  "Interaction"    = modele_inter
)

tableau <- do.call(rbind, lapply(names(modeles), function(nom) {
  m <- modeles[[nom]]
  data.frame(
    Modele   = nom,
    N_coefs  = length(coef(m)) - 1,
    R2       = round(summary(m)$r.squared, 4),
    R2_adj   = round(summary(m)$adj.r.squared, 4),
    RMSE     = round(sqrt(mean(residuals(m)^2)), 2),
    AIC      = round(AIC(m), 1),
    BIC      = round(BIC(m), 1),
    RSE      = round(summary(m)$sigma, 3),
    row.names = NULL
  )
}))
print(tableau)

# Choix du modèle final : le meilleur modele selon  les criteres AIC,BIC est le modele polynomial 

# ---  Vérification finale des hypothèses sur le modèle retenu -------------
# On refait les diagnostiques sur le modèle final.

modele_final <- modele_poly  

summary(modele_final)

#variables importantes

std_final <- lm.beta(modele_final)
print(std_final)

final_df <- data.frame(
  variable = names(std_final$standardized.coefficients[-1]),
  final_std = as.numeric(std_final$standardized.coefficients[-1])
) %>%
  filter(!is.na(final_std)) %>%
  arrange(desc(abs(final_std)))


print(final_df)

# Visualisation de l'importance des variables du modele final
ggplot(final_df,
       aes(x = reorder(variable, abs(final_std)),
           y = final_std, fill = final_std > 0)) +
  geom_col(alpha = 0.85) +
  coord_flip() +
  scale_fill_manual(values = c("#E76F51", "#1C7293"),
                    labels  = c("Réduit la conso", "Augmente la conso")) +
  labs(title    = "Importance relative des variables",
       subtitle = paste(""),
       x = NULL, y = "coef standardisé", fill = "") +
  theme_minimal(base_size = 13)


# --- Prédictions pour l'ADEME  -----------------------------
# La valeur prédite est de peu d'intérêt sans l'intervalle de prédiction

#nouvelles données

profils_ademe <- data.frame(
  surface             = c(80,   120,  120,  120,  200),
  hauteur_plafond     = mean(donnees$hauteur_plafond),
  isolation           = mean(donnees$isolation),
  temperature_moy     = c(10.0, 10.0, 10.0, 10.0, 10.0),
  orientation         = mean(donnees$orientation),
  age_batiment        = c(50,   30,   30,   30,   15),
  type_energie        = factor(
    c("Electrique", "Electrique", "Gaz", "Renouvelable", "Electrique"),
    levels = levels(donnees$type_energie)
  ),
  occupation_batiment = factor(
    c("faible", "moyen_élevé", "moyen_faible", "moyen_élevé", "élevé"),
    levels = levels(donnees$occupation_batiment)
  )
)

#prédiction
pred_ademe <- predict(modele_poly, newdata = profils_ademe, interval = "prediction", level = 0.95)
print(pred_ademe)


#



