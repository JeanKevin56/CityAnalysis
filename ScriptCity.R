# Charger la base CSV
library(FactoMineR)
library(factoextra)

donnees <- read.csv("C:/Users/paulf/Documents/Perso/Cours/Proejt d'analyse/infoclimat_csv/villes_france.csv", sep = ",", dec = ".", header = TRUE, stringsAsFactors = FALSE)


donnees_impute <- donnees  # copie
donnees_impute[] <- lapply(donnees_impute, function(x) {
  ifelse(is.na(x), mean(x, na.rm = TRUE), x)
})

donnees <- donnees_impute
# Supprimer la colonne Département
donnees <- donnees[ , -1]

# Utiliser les noms des villes comme noms de lignes
rownames(donnees) <- donnees$Ville

# Supprimer la colonne Ville (elle est maintenant dans les rownames)
donnees <- donnees[ , -1]

# Supprimer les lignes avec NA (option simple et sûre pour l'ACP)


# ACP avec imputation automatique des valeurs manquantes

fviz_pca_var(res_pca, col.var = "contrib") +
  ggtitle("Cercle des corrélations (FactoMineR)")




donnees_std <- scale(donnees)

cor_matrix <- cor(donnees_std)
View(cor_matrix)  # ou afficher dans la console :
print(round(cor_matrix, 2))
corrplot(cor_matrix, method = "color", tl.cex = 0.8)
res_acp <- prcomp(donnees_std)

summary(res_acp)

# install.packages("factoextra")
library(factoextra)

fviz_pca_var(res_acp, col.var = "contrib", repel = TRUE,  axes = c(1, 2)) +
  ggtitle("Cercle des corrélations")

fviz_pca_ind(res_acp, label = "all", repel = TRUE) +
  ggtitle("ACP des villes")

fviz_contrib(res_acp, choice = "var", axes = 1)  # Axe 1
fviz_contrib(res_acp, choice = "var", axes = 4)  # Axe 2




donnees[which.max(donnees$Superficie), ]


# Filtrer les villes avec au moins 20 000 habitants
sous_ensemble <- donnees[donnees$Habitants >= 20000, ]

fviz_pca_ind(sous_ensemble, label = "all", repel = TRUE) +
  ggtitle("ACP des villes")

# Trouver la ville avec le revenu moyen max dans ce sous-ensemble
sous_ensemble[which.max(sous_ensemble$MÉLENCHON_1), ]

classement <- donnees[order(-donnees$ZEMMOUR_1), ]
head(classement, 10)  # Top 10

