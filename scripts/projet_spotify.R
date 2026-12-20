setwd("C:/Users/elias/OneDrive/Documents/CY Tech/ING 1/Semestre 1/Data Exploration/Projet Data Explo/Code_dataexplo")
# Chargement du package pour l'ACP
library(FactoMineR)

# Lecture des donnees nettoyees
data1 = read.csv("spotify_clean.csv")
data1$mode = as.factor(data1$mode)
data1$collab = as.factor(data1$collab)
data1$epoque = factor(data1$epoque, levels = c("Avant 2020", "2020-2022", "2023"))
dim(data1)
str(data1)
summary(data1)

# ANALYSE UNIVARIEE QUANTITATIVE
# Nombre de classes (Sturges) et histogramme des streams
n = nrow(data1)
k = floor(1 + 10*log10(n)/3)
k
summary(data1$streams)
sd(data1$streams)
quantile(data1$streams, probs = seq(0, 1, 0.1))
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2))
hist(data1$streams/1e9, breaks = k, col = "lightblue", main = "Histogramme des streams", xlab = "Streams (milliards)", ylab = "Effectif")
summary(data1$log_streams)
# Tableau resume des variables quantitatives
vars = c("streams", "log_streams", "bpm", "danceability_.", "valence_.", "energy_.", "acousticness_.", "liveness_.", "speechiness_.")
res = sapply(data1[, vars], summary)
res = rbind(res, "Ecart-type" = sapply(data1[, vars], sd))
round(res, 1)
# Boites de Tukey des streams et de log(streams)
par(mfrow = c(1, 2), mar = c(5, 4, 4, 2))
boxplot(data1$streams/1e9, col = "lightblue", main = "Boîte de Tukey des streams", ylab = "Streams (milliards)")
boxplot(data1$log_streams, col = "lightblue", main = "Boîte de Tukey de log(streams)", ylab = "log(streams)")
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2))
# Seuil des valeurs atypiques et part du top 10 %
q = quantile(data1$streams, c(0.25, 0.75))
seuil = q[2] + 1.5*(q[2] - q[1])
seuil
sum(data1$streams > seuil)
table(data1$epoque[data1$streams > seuil])
boxplot.stats(data1$log_streams)$out
d9 = quantile(data1$streams, 0.9)
sum(data1$streams[data1$streams >= d9])/sum(data1$streams)
# Histogramme de log(streams)
hist(data1$log_streams, breaks = k, col = "lightblue", main = "Histogramme de log(streams)", xlab = "log(streams)", ylab = "Effectif")
# Histogramme des annees de sortie
summary(data1$released_year)
sum(data1$released_year < 2000)
hist(data1$released_year[data1$released_year >= 2000], breaks = seq(1999.5, 2023.5, 1), col = "lightblue",
     main = "Année de sortie (depuis 2000)", xlab = "Année", ylab = "Effectif")
top50 = data1$released_year[order(data1$streams, decreasing = TRUE)][1:50]
median(top50)

# Boxplot des variables musicales centrees-reduites
summary(data1[, c("bpm", "danceability_.", "valence_.", "energy_.", "acousticness_.", "liveness_.", "speechiness_.")])
par(mar = c(7, 4, 4, 2))
boxplot(scale(data1[, c("bpm", "danceability_.", "valence_.", "energy_.", "acousticness_.", "liveness_.", "speechiness_.")]), las = 2, col = "orange",
        names = c("tempo", "dansabilite", "positivite", "energie", "acoustique", "live", "paroles"), main = "Variables musicales centrées-réduites")
par(mar = c(5, 4, 4, 2))

# ANALYSE UNIVARIEE QUALITATIVE
# Tableaux et camemberts du mode, collab et epoque
tab = table(data1$mode)
tab
prop.table(tab)
tab2 = table(data1$collab)
tab2
prop.table(tab2)
tab3 = table(data1$epoque)
tab3
prop.table(tab3)
par(mfrow = c(2, 2), mar = c(1, 4, 3, 4))
pie(tab, labels = c("Majeur", "Mineur"), col = c("gold", "purple"), radius = 0.85, main = "Mode")
pie(tab2, labels = c("Collab", "Solo"), col = c("tomato", "skyblue"), radius = 0.85, main = "Solo / collaboration")
pie(tab3, col = c("lightgray", "lightblue", "lightgreen"), radius = 0.85, main = "Époque")
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2))
# Barplots des frequences du mode, collab et epoque
par(mfrow = c(1, 3), mar = c(5, 4, 4, 2))
barplot(100*prop.table(tab), names.arg = c("Majeur", "Mineur"), col = c("gold", "purple"), ylim = c(0, 100), main = "Mode", ylab = "%")
barplot(100*prop.table(tab2), names.arg = c("Collab", "Solo"), col = c("tomato", "skyblue"), ylim = c(0, 100), main = "Solo / collaboration", ylab = "%")
barplot(100*prop.table(tab3), col = c("lightgray", "lightblue", "lightgreen"), ylim = c(0, 100), main = "Époque", ylab = "%", cex.names = 0.9)
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2))

# Top 10 des titres
top = data1[order(data1$streams, decreasing = TRUE), ][1:10, ]
top[, c("track_name", "artist.s._name", "released_year", "streams")]
par(mar = c(5, 12, 4, 2))
barplot(rev(top$streams)/1e9, names.arg = substr(rev(top$track_name), 1, 25), horiz = TRUE, las = 1,
        col = "lightgreen", main = "Top 10 des titres", xlab = "Streams (milliards)")

par(mar = c(5, 4, 4, 2))

# ANALYSE BIVARIEE QUANTI / QUANTI
# Matrice des correlations
quanti = c("streams", "in_spotify_playlists", "in_apple_playlists", "in_deezer_playlists", "bpm",
           "danceability_.", "valence_.", "energy_.", "acousticness_.", "liveness_.", "speechiness_.")
round(cor(data1[, quanti]), 2)

# Nuages de points deux a deux
data1$log_playlists = log(data1$in_spotify_playlists)
data5 = data1[, c("log_streams", "log_playlists", "danceability_.", "valence_.", "energy_.", "acousticness_.")]
names(data5) = c("log_streams", "log_playlists", "dansabilite", "positivite", "energie", "acoustique")
pairs(data5, pch = 19, cex = 0.3)
round(cor(data5), 2)
cor(data1$log_playlists, data1$log_streams)
# Regression log(streams) ~ log(playlists) et residus
modele = lm(log_streams ~ log_playlists, data = data1)
summary(modele)
par(mfrow = c(1, 2), mar = c(5, 4, 4, 2))
plot(data1$log_playlists, data1$log_streams, pch = 19, cex = 0.5, xlab = "log(playlists Spotify)", ylab = "log(streams)",
     main = "Streams et playlists (log)")
abline(modele, col = "red", lwd = 2)
plot(data1$log_playlists, modele$residuals, pch = 19, cex = 0.5, xlab = "log(playlists Spotify)", ylab = "Résidus",
     main = "Résidus du modèle")
abline(h = 0, col = "red", lwd = 2)
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2))
# Droite de Henry des residus (normalite)
par(mfrow = c(1, 2), mar = c(5, 4, 4, 2))
qqnorm(modele$residuals, pch = 19, cex = 0.5, main = "Résidus streams ~ playlists")
qqline(modele$residuals, col = "red", lwd = 2)
qqnorm(lm(log_streams ~ epoque, data = data1)$residuals, pch = 19, cex = 0.5, main = "Résidus streams ~ époque")
qqline(lm(log_streams ~ epoque, data = data1)$residuals, col = "red", lwd = 2)
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2))
tapply(data1$log_streams, data1$epoque, sd)
# Nuage streams / playlists colore selon l'epoque
plot(data1$log_playlists, data1$log_streams, pch = 19, cex = 0.5, col = c("blue", "orange", "red")[data1$epoque],
     xlab = "log(playlists Spotify)", ylab = "log(streams)", main = "Streams et playlists selon l'époque")
legend("topleft", legend = levels(data1$epoque), col = c("blue", "orange", "red"), pch = 19, bty = "n")

# Regression energie ~ acoustique
modele2 = lm(energy_. ~ acousticness_., data = data1)
summary(modele2)
cor(data1$energy_., data1$acousticness_.)
plot(data1$acousticness_., data1$energy_., pch = 19, cex = 0.5, xlab = "Acoustique (%)", ylab = "Énergie (%)", main = "Énergie et acoustique")
abline(modele2, col = "red", lwd = 2)

# ANALYSE BIVARIEE QUANTI / QUALI
# Boxplot et anova streams selon l'epoque
boxplot(log_streams ~ epoque, data = data1, col = "lightblue", main = "log(streams) selon l'époque", xlab = "Époque", ylab = "log(streams)")
modele3 = lm(log_streams ~ epoque, data = data1)
summary(modele3)
anova(modele3)
tapply(data1$streams, data1$epoque, median)

# Boxplots et anova selon le mode
modele4 = lm(danceability_. ~ mode, data = data1)
summary(modele4)
anova(modele4)
par(mfrow = c(1, 2), mar = c(5, 4, 4, 2))
boxplot(log_streams ~ mode, data = data1, col = "lightblue", main = "log(streams) selon le mode", xlab = "", ylab = "log(streams)", names = c("Majeur", "Mineur"))
boxplot(danceability_. ~ mode, data = data1, col = "orange", main = "Dansabilité selon le mode", xlab = "", ylab = "Dansabilité (%)", names = c("Majeur", "Mineur"))
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2))
modele8 = lm(log_streams ~ mode, data = data1)
summary(modele8)
anova(modele8)
tapply(data1$streams, data1$mode, median)

# Boxplot et anova streams selon solo / collab
boxplot(log_streams ~ collab, data = data1, col = "lightblue", main = "log(streams) solo / collab", xlab = "", ylab = "log(streams)")
modele5 = lm(log_streams ~ collab, data = data1)
summary(modele5)
anova(modele5)
# Effet de collab a epoque egale
modele10 = lm(log_streams ~ collab + epoque, data = data1)
summary(modele10)
anova(modele10)

# ANALYSE BIVARIEE QUALI / QUALI
# Epoque x collab : profils et khi-deux
tab = table(data1$epoque, data1$collab)
addmargins(tab)
prop.table(tab, margin = 1)
prop.table(tab, margin = 2)
chisq.test(tab)
chisq.test(tab)$expected

# Mode x collab : khi-deux
tab2 = table(data1$mode, data1$collab)
addmargins(tab2)
prop.table(tab2, margin = 1)
chisq.test(tab2, correct = FALSE)

# ACP
# ACP normee avec log(streams) en supplementaire
data2 = data1[, c("log_streams", "in_spotify_playlists", "in_apple_playlists", "in_deezer_playlists", "bpm",
                  "danceability_.", "valence_.", "energy_.", "acousticness_.", "liveness_.", "speechiness_.")]
names(data2) = c("log_streams", "spotify", "apple", "deezer", "tempo",
                 "dansabilite", "positivite", "energie", "acoustique", "live", "paroles")
acp = PCA(data2, scale.unit = TRUE, quanti.sup = 1, ncp = 10, graph = FALSE)
acp$eig
round(acp$eig[, 3], 1)
# Eboulis (Kaiser) et inertie cumulee
par(mfrow = c(1, 2), mar = c(5, 4, 4, 2))
barplot(acp$eig[, 1], names.arg = 1:10, cex.names = 0.8, col = "lightblue", main = "Éboulis des valeurs propres", xlab = "Axe", ylab = "Valeur propre")
abline(h = 1, col = "red", lty = 2, lwd = 2)
plot(1:10, acp$eig[, 3], type = "b", pch = 19, ylim = c(0, 100), main = "Inertie cumulée", xlab = "Nombre d'axes", ylab = "% d'inertie cumulée")
abline(h = 70, col = "red", lty = 2, lwd = 2)
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2))
# Cercle des correlations
set.seed(123)
print(plot.PCA(acp, choix = "var", axes = c(1, 2), title = "Cercle des corrélations"))
round(acp$var$coord, 2)
round(acp$var$cos2, 2)
round(acp$var$contrib, 1)
round(acp$quanti.sup$coord, 2)
# Graphe des individus selon l'epoque
data4 = data.frame(data2, epoque = data1$epoque)
acp2 = PCA(data4, scale.unit = TRUE, quanti.sup = 1, quali.sup = 12, ncp = 10, graph = FALSE)
round(acp2$quali.sup$coord[, 1:2], 2)
print(plot.PCA(acp2, choix = "ind", habillage = 12, label = "quali", cex = 0.6, title = "Individus selon l'époque"))

# CLUSTERING
# Methode du coude pour les k-means
data3 = scale(data1[, c("bpm", "danceability_.", "valence_.", "energy_.", "acousticness_.", "liveness_.", "speechiness_.")])
set.seed(123)
R2 = c()
for (i in 1:10) {
  classif = kmeans(data3, centers = i, nstart = 5)
  R2[i] = classif$betweenss/classif$totss
}
round(R2, 3)
plot(1:10, R2, type = "b", pch = 19, xlab = "Nombre de classes k", ylab = "R2", main = "R2 en fonction du nombre de classes")

# K-means a 5 classes et description des classes
set.seed(123)
classif = kmeans(data3, centers = 5, nstart = 5)
classif$size
classif$betweenss/classif$totss
round(aggregate(data1[, c("bpm", "danceability_.", "valence_.", "energy_.", "acousticness_.", "liveness_.", "speechiness_.")],
                by = list(classe = classif$cluster), FUN = mean), 1)
tapply(data1$streams, classif$cluster, median)
data1$classe = as.factor(classif$cluster)
# Classes sur le premier plan factoriel
data6 = data.frame(data3, classe = factor(classif$cluster, labels = c("Acoustique", "Energique", "Live", "Dansant", "Rap")))
acp3 = PCA(data6, scale.unit = TRUE, quali.sup = 8, graph = FALSE)
round(acp3$eig[1:2, ], 1)
print(plot.PCA(acp3, choix = "ind", habillage = 8, label = "quali", cex = 0.6, title = "Classes sur le premier plan factoriel"))
# Boxplot et anova streams selon la classe
boxplot(log_streams ~ classe, data = data1, col = "lightgreen", main = "log(streams) selon la famille de musique", xlab = "",
        names = c("Acoustique", "Énergique", "Live", "Dansant", "Rap"), ylab = "log(streams)")
modele6 = lm(log_streams ~ classe, data = data1)
summary(modele6)
anova(modele6)
# Regression multiple sur les 7 variables musicales
modele7 = lm(log_streams ~ bpm + danceability_. + valence_. + energy_. + acousticness_. + liveness_. + speechiness_., data = data1)
summary(modele7)
# Regression playlists + epoque
modele9 = lm(log_streams ~ log_playlists + epoque, data = data1)
summary(modele9)
# Barplot des R2 de tous les modeles
tabR2 = 100*c(summary(modele6)$r.squared, summary(modele8)$r.squared, summary(modele5)$r.squared, summary(modele7)$r.squared,
              summary(modele3)$r.squared, summary(modele)$r.squared, summary(modele9)$r.squared)
names(tabR2) = c("Famille de musique", "Mode", "Solo / collab", "7 variables musicales", "Epoque", "Playlists", "Playlists + epoque")
round(tabR2, 1)
par(mar = c(5, 10, 4, 2))
barplot(tabR2, horiz = TRUE, las = 1, col = "lightgreen", xlim = c(0, 100), main = "Part de log(streams) expliquée", xlab = "R² (%)")
par(mar = c(5, 4, 4, 2))

# CAH : dendrogramme et hauteurs de fusion
d = dist(data3, "euclidian")
cah = hclust(d, "ward.D2")
plot(cah, labels = FALSE, hang = -1, main = "Dendrogramme", xlab = "", ylab = "Hauteur", sub = "")
rect.hclust(cah, k = 5)
rev(cah$height)[1:10]
plot(rev(cah$height)[1:15], type = "b", pch = 19, xlab = "Rang de la fusion", ylab = "Hauteur", main = "Hauteurs de fusion de la CAH")
classif2 = cutree(cah, k = 5)
table(classif2)
table(classif$cluster, classif2)
