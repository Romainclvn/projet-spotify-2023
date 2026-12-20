# projet-spotify-2023

Projet Data Exploration (ING1) : analyse des titres les plus streamés sur Spotify en 2023 (jeu de données Kaggle « Most Streamed Spotify Songs 2023 »).

## Contenu du dépôt

- `data/spotify-2023.csv` : fichier Kaggle brut
- `data/spotify_clean.csv` : fichier nettoyé (946 titres, 19 variables)
- `scripts/nettoyage.R` : nettoyage du fichier brut, crée `spotify_clean.csv`
- `scripts/projet_spotify.R` : toutes les analyses (univarié, bivarié, ACP, clustering)
- `Résultats/` : les graphes en PDF

## Importer les données (important)

Le script travaille sur un tableau qui s'appelle **data1**. Il faut donc que les données soient importées sous ce nom, sinon rien ne marche.

Importer avec RStudio (Import Dataset > From Text (base)) en choisissant `data/spotify_clean.csv`. Dans la case **Name**, remplacer `spotify_clean` par **data1**. Ensuite lancer le script à partir de la ligne `data1$mode = as.factor(data1$mode)`.

Si le tableau a un autre nom (par exemple `spotify_clean`), on peut aussi juste taper `data1 = spotify_clean` avant de lancer le script.

## Packages

Seulement FactoMineR (pour l'ACP) : `install.packages("FactoMineR")`. Le reste est en R de base.

## Ordre

Le fichier nettoyé est déjà dans `data/`, donc pas besoin de relancer `nettoyage.R`. Si on veut le refaire, il lit `data/spotify-2023.csv` et réécrit `data/spotify_clean.csv`.
