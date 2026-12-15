setwd("C:/Users/elias/OneDrive/Documents/CY Tech/ING 1/Semestre 1/Data Exploration/Projet Data Explo/Code_dataexplo")
library(FactoMineR)

data1 = read.csv("spotify_clean.csv")
data1$mode = as.factor(data1$mode)
data1$collab = as.factor(data1$collab)
data1$epoque = factor(data1$epoque, levels = c("Avant 2020", "2020-2022", "2023"))
dim(data1)
str(data1)
summary(data1)

n = nrow(data1)
k = floor(1 + 10*log10(n)/3)
k
summary(data1$streams)
sd(data1$streams)
quantile(data1$streams, probs = seq(0, 1, 0.1))
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2))
hist(data1$streams/1e9, breaks = k, col = "lightblue", main = "Histogramme des streams", xlab = "Streams (milliards)", ylab = "Effectif")
summary(data1$log_streams)

summary(data1[, c("bpm", "danceability_.", "valence_.", "energy_.", "acousticness_.", "liveness_.", "speechiness_.")])
par(mfrow = c(2, 2), mar = c(4, 4, 3, 1))
hist(data1$bpm, breaks = k, col = "orange", main = "Tempo", xlab = "bpm", ylab = "Effectif")
hist(data1$danceability_., breaks = k, col = "orange", main = "Dansabilité", xlab = "%", ylab = "Effectif")
hist(data1$energy_., breaks = k, col = "orange", main = "Énergie", xlab = "%", ylab = "Effectif")
hist(data1$acousticness_., breaks = k, col = "orange", main = "Caractère acoustique", xlab = "%", ylab = "Effectif")
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2))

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

top = data1[order(data1$streams, decreasing = TRUE), ][1:10, ]
top[, c("track_name", "artist.s._name", "released_year", "streams")]
par(mar = c(5, 12, 4, 2))
barplot(rev(top$streams)/1e9, names.arg = substr(rev(top$track_name), 1, 25), horiz = TRUE, las = 1,
        col = "lightgreen", main = "Top 10 des titres", xlab = "Streams (milliards)")

artistes = strsplit(data1$artist.s._name, ", ")
total = tapply(rep(data1$streams, lengths(artistes)), unlist(artistes), sum)
top2 = sort(total, decreasing = TRUE)[1:10]
top2
table(unlist(artistes))[names(top2)]
barplot(rev(top2)/1e9, horiz = TRUE, las = 1, col = "orange", main = "Top 10 des artistes", xlab = "Streams (milliards)")
par(mar = c(5, 4, 4, 2))

quanti = c("streams", "in_spotify_playlists", "in_apple_playlists", "in_deezer_playlists", "bpm",
           "danceability_.", "valence_.", "energy_.", "acousticness_.", "liveness_.", "speechiness_.")
round(cor(data1[, quanti]), 2)

data1$log_playlists = log(data1$in_spotify_playlists)
cor(data1$log_playlists, data1$log_streams)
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

modele2 = lm(energy_. ~ acousticness_., data = data1)
summary(modele2)

boxplot(log_streams ~ epoque, data = data1, col = "lightblue", main = "log(streams) selon l'époque", xlab = "Époque", ylab = "log(streams)")
modele3 = lm(log_streams ~ epoque, data = data1)
summary(modele3)
anova(modele3)
tapply(data1$streams, data1$epoque, median)

modele4 = lm(danceability_. ~ mode, data = data1)
summary(modele4)
anova(modele4)

modele5 = lm(log_streams ~ collab, data = data1)
summary(modele5)
anova(modele5)

tab = table(data1$epoque, data1$collab)
addmargins(tab)
prop.table(tab, margin = 1)
prop.table(tab, margin = 2)
chisq.test(tab)
chisq.test(tab)$expected

tab2 = table(data1$mode, data1$collab)
addmargins(tab2)
prop.table(tab2, margin = 1)
chisq.test(tab2, correct = FALSE)

data2 = data1[, c("log_streams", "in_spotify_playlists", "in_apple_playlists", "in_deezer_playlists", "bpm",
                  "danceability_.", "valence_.", "energy_.", "acousticness_.", "liveness_.", "speechiness_.")]
names(data2) = c("log_streams", "spotify", "apple", "deezer", "tempo",
                 "dansabilite", "positivite", "energie", "acoustique", "live", "paroles")
acp = PCA(data2, scale.unit = TRUE, quanti.sup = 1, ncp = 10, graph = FALSE)
acp$eig
set.seed(123)
print(plot.PCA(acp, choix = "var", axes = c(1, 2), title = "Cercle des corrélations"))
round(acp$var$coord, 2)
round(acp$var$cos2, 2)
round(acp$var$contrib, 1)
round(acp$quanti.sup$coord, 2)

data3 = scale(data1[, c("bpm", "danceability_.", "valence_.", "energy_.", "acousticness_.", "liveness_.", "speechiness_.")])
set.seed(123)
R2 = c()
for (i in 1:10) {
  classif = kmeans(data3, centers = i, nstart = 5)
  R2[i] = classif$betweenss/classif$totss
}
round(R2, 3)
plot(1:10, R2, type = "b", pch = 19, xlab = "Nombre de classes k", ylab = "R2", main = "R2 en fonction du nombre de classes")

set.seed(123)
classif = kmeans(data3, centers = 5, nstart = 5)
classif$size
classif$betweenss/classif$totss
round(aggregate(data1[, c("bpm", "danceability_.", "valence_.", "energy_.", "acousticness_.", "liveness_.", "speechiness_.")],
                by = list(classe = classif$cluster), FUN = mean), 1)
tapply(data1$streams, classif$cluster, median)
data1$classe = as.factor(classif$cluster)
modele6 = lm(log_streams ~ classe, data = data1)
summary(modele6)
anova(modele6)

d = dist(data3, "euclidian")
cah = hclust(d, "ward.D2")
plot(cah, labels = FALSE, hang = -1, main = "Dendrogramme", xlab = "", ylab = "Hauteur", sub = "")
rect.hclust(cah, k = 5)
rev(cah$height)[1:10]
classif2 = cutree(cah, k = 5)
table(classif2)
table(classif$cluster, classif2)
