# Nettoyage du jeu de donnees Spotify 2023

spotify = read.csv("data/spotify-2023.csv", fileEncoding = "latin1")

dim(spotify)
str(spotify)

# Etape 2 : ligne 575 corrompue
spotify[575, c("track_name", "artist.s._name", "streams")]
spotify = spotify[-575, ]

# streams en numerique
spotify$streams = as.numeric(spotify$streams)
spotify = spotify[spotify$streams >= 5000000, ]
summary(spotify$streams)

# On garde seulement les variables utiles
garder = c("track_name", "artist.s._name", "artist_count", "released_year",
           "streams", "in_spotify_playlists", "in_apple_playlists",
           "in_deezer_playlists", "bpm", "mode",
           "danceability_.", "valence_.", "energy_.",
           "acousticness_.", "liveness_.", "speechiness_.")
spotify = spotify[, garder]
dim(spotify)

# Etape 3 : virgules des milliers dans in_deezer_playlists ("2,445" -> 2445)
spotify$in_deezer_playlists = gsub(",", "", spotify$in_deezer_playlists)
spotify$in_deezer_playlists = as.numeric(spotify$in_deezer_playlists)
summary(spotify$in_deezer_playlists)
str(spotify)

# Etape 4 : nouvelles variables
# log des streams (streams tres asymetrique)
spotify$log_streams = log(spotify$streams)
summary(spotify$log_streams)

# collab : Solo si un seul artiste, sinon Collaboration
spotify$collab = ifelse(spotify$artist_count == 1, "Solo", "Collaboration")
spotify$collab = as.factor(spotify$collab)
table(spotify$collab)

# epoque a partir de l'annee de sortie
spotify$epoque = ifelse(spotify$released_year < 2020, "Avant 2020",
                        ifelse(spotify$released_year == 2023, "2023", "2020-2022"))
spotify$epoque = factor(spotify$epoque, levels = c("Avant 2020", "2020-2022", "2023"))
table(spotify$epoque)

# mode en facteur
spotify$mode = as.factor(spotify$mode)
table(spotify$mode)

# Etape 5 : doublons (meme titre + meme artiste)
doublon = duplicated(spotify[, c("track_name", "artist.s._name")])
sum(doublon)
spotify[doublon, c("track_name", "artist.s._name", "streams")]
# on garde la premiere apparition de chaque morceau
spotify = spotify[!doublon, ]
dim(spotify)

# Etape 6 : enregistrement du fichier propre
write.csv(spotify, "data/spotify_clean.csv", row.names = FALSE)

# verification : on relit le fichier
verif = read.csv("data/spotify_clean.csv")
dim(verif)
str(verif)
