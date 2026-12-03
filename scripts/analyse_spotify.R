# ---------------------------------------------------------
# 1. PACKAGES
# ---------------------------------------------------------

library(tidyverse)
library(ggplot2)
library(FactoMineR)
library(factoextra)
library(corrplot)
library(cluster)
library(car)
library(lmtest)

# ---------------------------------------------------------
# 2. IMPORTATION DES DONNEES
# ---------------------------------------------------------

# Travailler depuis la racine du projet, que le script soit lancé
# depuis la racine (.Rproj) ou depuis le dossier scripts/
if (basename(getwd()) == "scripts") setwd("..")
dir.create("outputs/plots", recursive = TRUE, showWarnings = FALSE)

spotify <- read.csv("data/genres_v2.csv")

head(spotify)
str(spotify)
summary(spotify)

# ---------------------------------------------------------
# 3. SELECTION DES VARIABLES
# ---------------------------------------------------------

spotify_data <- spotify[, c(
  "danceability",
  "energy",
  "loudness",
  "speechiness",
  "acousticness",
  "instrumentalness",
  "liveness",
  "valence",
  "tempo",
  "duration_ms",
  "genre",
  "mode"
)]

# ---------------------------------------------------------
# 4. NETTOYAGE DES DONNEES
# ---------------------------------------------------------

# Valeurs manquantes
colSums(is.na(spotify_data))

# Suppression des NA
spotify_data <- na.omit(spotify_data)

# ---------------------------------------------------------
# 5. CREATION DE LA VARIABLE MOOD
# ---------------------------------------------------------

spotify_data$mood <- ifelse(
  spotify_data$energy >= 0.6 &
    spotify_data$valence >= 0.6,
  
  "Happy",
  
  ifelse(
    spotify_data$energy >= 0.6 &
      spotify_data$valence < 0.6,
    
    "Energetic",
    
    ifelse(
      spotify_data$energy < 0.6 &
        spotify_data$valence >= 0.6,
      
      "Relax",
      
      "Sad"
    )
  )
)

# ---------------------------------------------------------
# 6. ANALYSE DESCRIPTIVE
# ---------------------------------------------------------

summary(spotify_data)

# Répartition des moods
p1 <- ggplot(spotify_data,
             aes(x = mood, fill = mood)) +
  geom_bar() +
  theme_minimal() +
  labs(title = "Répartition des moods")

print(p1)

ggsave(
  "outputs/plots/moods_distribution.png",
  plot = p1,
  width = 8,
  height = 5
)

# ---------------------------------------------------------
# HISTOGRAMME ENERGY
# ---------------------------------------------------------

p2 <- ggplot(spotify_data,
             aes(x = energy)) +
  geom_histogram(
    bins = 30,
    fill = "skyblue",
    color = "black"
  ) +
  theme_minimal() +
  labs(title = "Distribution de l'énergie")

print(p2)

ggsave(
  "outputs/plots/energy_histogram.png",
  plot = p2,
  width = 8,
  height = 5
)

# ---------------------------------------------------------
# SCATTER PLOT ENERGY / VALENCE
# ---------------------------------------------------------

p3 <- ggplot(spotify_data,
             aes(x = energy,
                 y = valence,
                 color = mood)) +
  geom_point(alpha = 0.5) +
  theme_minimal() +
  labs(title = "Energy vs Valence")

print(p3)

ggsave(
  "outputs/plots/energy_valence.png",
  plot = p3,
  width = 8,
  height = 5
)

# ---------------------------------------------------------
# 7. MATRICE DE CORRELATION
# ---------------------------------------------------------

numeric_data <- spotify_data[, c(
  "danceability",
  "energy",
  "loudness",
  "speechiness",
  "acousticness",
  "instrumentalness",
  "liveness",
  "valence",
  "tempo",
  "duration_ms"
)]

cor_matrix <- cor(numeric_data)
round(cor_matrix, 2)
png("outputs/plots/correlation_matrix.png",
    width = 900,
    height = 700)

corrplot(
  cor_matrix,
  method = "color",
  type = "upper"
)

dev.off()

# ---------------------------------------------------------
# 8. NORMALISATION
# ---------------------------------------------------------

spotify_scaled <- scale(numeric_data)

# ---------------------------------------------------------
# 9. ACP
# ---------------------------------------------------------

res.pca <- PCA(
  spotify_scaled,
  graph = FALSE
)

# Valeurs propres
p4 <- fviz_eig(res.pca)

print(p4)

ggsave(
  "outputs/plots/pca_variance.png",
  plot = p4,
  width = 8,
  height = 5
)

# Cercle des corrélations
p5 <- fviz_pca_var(
  res.pca,
  col.var = "contrib"
)

print(p5)

ggsave(
  "outputs/plots/pca_variables.png",
  plot = p5,
  width = 8,
  height = 6
)

# ---------------------------------------------------------
# CONTRIBUTION DES VARIABLES ACP
# ---------------------------------------------------------

p12 <- fviz_contrib(
  res.pca,
  choice = "var",
  axes = 1
)

print(p12)

ggsave(
  "outputs/plots/pca_contributions_axis1.png",
  plot = p12,
  width = 8,
  height = 5
)

# Individus
p6 <- fviz_pca_ind(
  res.pca,
  habillage = spotify_data$mood,
  addEllipses = TRUE
)

print(p6)

ggsave(
  "outputs/plots/pca_individuals.png",
  plot = p6,
  width = 8,
  height = 6
)

# ---------------------------------------------------------
# 10. CHOIX DU NOMBRE DE CLUSTERS
# ---------------------------------------------------------


# ---------------------------------------------------------
# ECHANTILLON POUR LE CLUSTERING
# ---------------------------------------------------------

set.seed(123)

sample_index <- sample(
  1:nrow(spotify_scaled),
  5000
)

spotify_sample <- spotify_scaled[sample_index, ]

# ---------------------------------------------------------
# METHODE DU COUDE
# ---------------------------------------------------------

p7 <- fviz_nbclust(
  spotify_sample,
  kmeans,
  method = "wss"
)

print(p7)

ggsave(
  "outputs/plots/elbow_method.png",
  plot = p7,
  width = 8,
  height = 5
)

# ---------------------------------------------------------
# 11. K-MEANS
# ---------------------------------------------------------

set.seed(123)

clusters <- kmeans(
  spotify_sample,
  centers = 4
)

spotify_sample_df <- as.data.frame(
  spotify_sample
)

spotify_sample_df$cluster <- as.factor(
  clusters$cluster
)

# Visualisation clustering

p8 <- fviz_cluster(
  clusters,
  data = spotify_sample
)

print(p8)

ggsave(
  "outputs/plots/kmeans_clusters.png",
  plot = p8,
  width = 8,
  height = 6
)
# ---------------------------------------------------------
# 11.1 DISTRIBUTION DES CLUSTERS
# ---------------------------------------------------------

table(spotify_sample_df$cluster)

p10 <- ggplot(
  spotify_sample_df,
  aes(x = cluster,
      fill = cluster)
) +
  geom_bar() +
  theme_minimal() +
  labs(
    title = "Répartition des clusters"
  )

print(p10)

ggsave(
  "outputs/plots/clusters_distribution.png",
  plot = p10,
  width = 8,
  height = 5
)

# ---------------------------------------------------------
# 11.2 PROFILS MOYENS DES CLUSTERS
# ---------------------------------------------------------

spotify_sample_df$genre <- spotify_data$genre[sample_index]
spotify_sample_df$mood <- spotify_data$mood[sample_index]

cluster_profiles <- spotify_sample_df %>%
  group_by(cluster) %>%
  summarise(
    danceability = mean(danceability),
    energy = mean(energy),
    acousticness = mean(acousticness),
    valence = mean(valence),
    tempo = mean(tempo)
  )

print(cluster_profiles)

# ---------------------------------------------------------
# 11.3 HEATMAP DES CLUSTERS
# ---------------------------------------------------------

library(reshape2)

cluster_profiles_melt <- melt(
  cluster_profiles,
  id.vars = "cluster"
)

p11 <- ggplot(
  cluster_profiles_melt,
  aes(
    x = variable,
    y = cluster,
    fill = value
  )
) +
  geom_tile() +
  theme_minimal() +
  labs(
    title = "Profils moyens des clusters"
  )

print(p11)

ggsave(
  "outputs/plots/cluster_profiles_heatmap.png",
  plot = p11,
  width = 8,
  height = 5
)

# ---------------------------------------------------------
# 12. AFC
# ---------------------------------------------------------

table_genre_mood <- table(
  spotify_data$genre,
  spotify_data$mood
)

res.ca <- CA(
  table_genre_mood,
  graph = FALSE
)

p9 <- fviz_ca_biplot(res.ca)

print(p9)

ggsave(
  "outputs/plots/afc_genre_mood.png",
  plot = p9,
  width = 8,
  height = 6
)

# ---------------------------------------------------------
# 13. REGRESSION MULTIPLE
# ---------------------------------------------------------

model1 <- lm(
  valence ~ danceability +
    energy +
    loudness +
    speechiness +
    acousticness +
    tempo,
  data = spotify_data
)

summary(model1)

# ---------------------------------------------------------
# 14. VALIDATION DES HYPOTHESES
# ---------------------------------------------------------

png(
  "outputs/plots/regression_diagnostics.png",
  width = 1000,
  height = 800
)

par(mfrow = c(2,2))
plot(model1)

dev.off()

# Multicolinéarité
vif(model1)

# Autocorrélation
dwtest(model1)
