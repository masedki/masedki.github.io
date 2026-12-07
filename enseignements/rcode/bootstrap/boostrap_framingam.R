rm(list=ls())
# 1. Chargement des packages nécessaires
if (!require("riskCommunicator")) install.packages("riskCommunicator")
if (!require("boot")) install.packages("boot")

library(riskCommunicator)
library(boot)

# 2. Préparation des données Framingham
data("framingham")

# Sélection des variables classiques : 
# TenYearCHD (événement coronarien à 10 ans : 0/1) ou CVD, 
# AGE (âge), SEX (1=Homme, 2=Femme), TOTCHOL (cholestérol), SYSBP (tension systolique), CURSMOKE (fumeur 0/1)
df <- framingham[, c("CVD", "AGE", "SEX", "TOTCHOL", "SYSBP", "CURSMOKE")]

# Suppression des valeurs manquantes (indispensable pour garder la même taille dans le bootstrap)
df <- na.omit(df)
# Recodage de SEX en facteur (0 = Femme, 1 = Homme par exemple)
df$MALE <- ifelse(df$SEX == 1, 1, 0)

# 3. Modèle de régression logistique initial
formule <- CVD ~ AGE + MALE + TOTCHOL + SYSBP + CURSMOKE
modele_init <- glm(formule, data = df, family = binomial(link = "logit"))
summary_init <- summary(modele_init)$coefficients
summary(modele_init)

# 4. Définition de la fonction de rééchantillonnage pour boot()
# 'data' est le dataframe, 'indices' est le vecteur des lignes tirées avec remise
boot_logit <- function(data, indices) {
  d_boot <- data[indices, ] # Échantillon bootstrap
  fit <- glm(formule, data = d_boot, family = binomial(link = "logit"))
  return(coef(fit))         # Retourne le vecteur des coefficients Beta
}


# exemple d'un bootstrap fait à la main 
n = nrow(df)
index = sample(n, size =n, rep=TRUE)
df_star = df[index,]
# 5. Exécution du Bootstrap (ex: B = 1000 réplications)
set.seed(123) # Pour la reproductibilité
B <- 1000
res_boot <- boot(data = df, statistic = boot_logit, R = B)

# Affichage standard de l'objet boot (Original, Bias, Std. Error)
print(res_boot)

# 6. Calcul détaillé : Biais, Écart-type et P-values (Normale vs Empirique)
# res_boot$t0 contient les coefficients originaux (taille p)
# res_boot$t contient la matrice B x p des coefficients bootstrapés

beta_orig <- res_boot$t0
mat_boot  <- res_boot$t
dim(mat_boot)
# Calculs vectoriels sur chaque colonne (chaque coefficient)
moyenne_boot <- colMeans(mat_boot, na.rm = TRUE)
biais_boot   <- moyenne_boot - beta_orig
se_boot      <- apply(mat_boot, 2, sd, na.rm = TRUE)

# A. P-value par approximation normale (Wald avec SE bootstrap)
z_boot    <- beta_orig / se_boot
pval_norm <- 2 * (1 - pnorm(abs(z_boot)))

# B. P-value empirique (basée sur la distribution percentile de H0)
pval_emp <- apply(mat_boot, 2, function(col) {
  2 * min(mean(col <= 0, na.rm = TRUE), mean(col >= 0, na.rm = TRUE))
})

# 7. Tableau récapitulatif final (Comparaison GLM Classique vs Bootstrap)
tableau_resultats <- data.frame(
  Coef_Original = round(beta_orig, 5),
  Biais_Boot    = round(biais_boot, 5),
  Coef_Corrige  = round(beta_orig - biais_boot, 5),
  SE_Classique  = round(summary_init[, "Std. Error"], 5),
  SE_Bootstrap  = round(se_boot, 5),
  Pval_GLM      = signif(summary_init[, "Pr(>|z|)"], 3),
  Pval_Boot_Z   = signif(pval_norm, 3),
  Pval_Boot_Emp = signif(pval_emp, 3)
)

print(tableau_resultats)


?confint
confint(modele_init)
colnames(mat_boot) = names(beta_orig)
IC_boot = apply(mat_boot, 2, function(x){quantile(x, prob=c(0.025, 0.975))})
t(IC_boot)
# Choix de l'indice du coefficient (6 = CURSMOKE)
idx <- 6
nom_var <- names(beta_orig)[idx]

hist(mat_boot[, idx], breaks = 40, probability = TRUE,
     main = paste("Distribution Bootstrap de", nom_var),
     xlab = "Valeur du coefficient (Log-Odds)", col = "lightblue", border = "white")

# Courbe de densité empirique
lines(density(mat_boot[, idx]), col = "darkblue", lwd = 2)

# Ligne verticale : Estimation originale (rouge) vs Moyenne Bootstrap (bleue pointillée)
abline(v = beta_orig[idx], col = "red", lwd = 2)
abline(v = moyenne_boot[idx], col = "blue", lwd = 2, lty = 2)

# Ligne verticale : Hypothèse nulle Beta = 0 (noir)
#abline(v = 0, col = "black", lwd = 2, lty = 3)

legend("topright", 
       legend = c("Beta original", "Moyenne Boot (Biais = écart)"),
       col = c("red", "blue"), lwd = 2, lty = c(1, 2), cex = 0.8)

