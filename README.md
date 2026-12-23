# Song-Archetypen für Playlist- und Katalogstrategie

Unüberwachtes Lernen in R: Aus den Audio-Merkmalen von **28.356 Songs** werden mit **PCA** und **k-Means-Clustering** sechs Klang-Archetypen abgeleitet. Daraus ergeben sich Empfehlungen für die Playlist- und Katalogstrategie eines fiktiven Musik-Streamingdienstes (soundFHlow).

Fallstudie im Modul *Advanced Data Science* an der FH Münster (2026)

---

## Fragestellung

Welche typischen „Klangprofile“ gibt es im Songkatalog, und wie lassen sie sich für Playlists und Katalogsteuerung nutzen? Wichtig dabei: Die Gruppen sollen **allein aus den Audio-Merkmalen** entstehen und nicht aus vorgegebenen Genres.

## Vorgehen

| Schritt | Inhalt |
|---|---|
| 1. Explorative Analyse | Verteilungen, Ausreißer (IQR), Korrelationen der 10 Audio-Merkmale |
| 2. Datenaufbereitung | 32.833 Playlist-Einträge auf 28.356 eindeutige Songs reduziert (Dubletten entstehen, weil Songs in mehreren Playlists vorkommen), anschließend z-Standardisierung |
| 3. PCA | Reduktion auf **6 Hauptkomponenten**, die zusammen **77,8 %** der Varianz erklären, Interpretation über Ladungen und Extrem-Songs |
| 4. Clusteranalyse | k-Means auf den PCA-Scores. Clusteranzahl über Elbow, Silhouette und Gap-Statistik geprüft, gewählt **k = 6** |
| 5. Profilierung | Audio-Profile, Genre- und Subgenre-Verteilung, Popularität und repräsentative Songs je Cluster, danach Benennung und Strategieableitung |

**Verwendete Merkmale:** danceability, energy, loudness, speechiness, acousticness, instrumentalness, liveness, valence, tempo, duration_ms

## Ergebnisse

### Sechs Klang-Archetypen

| Cluster | Archetyp | Songs | Ø Popularität | Kernmerkmale | Strategische Nutzung |
|---|---|---:|---:|---|---|
| 1 | Energetic Mixed Genre & Live-Feeling | 2.197 | 35,0 | Hohe Energy, höchste Liveness, gemischte Genres | Hype-, Festival- und Workout-Playlists |
| 2 | High-Energy Rock/EDM Crossover | 7.109 | 39,0 | Höchste Energy und Loudness | Training-, Motivations- und Party-Playlists |
| 3 | Instrumental EDM & Club Sounds | 2.268 | 29,2 | Sehr hohe Instrumentalness | Club-, Fokus- und Discovery-Playlists |
| 4 | Ruhige Soul-, R&B- und Alternative-Sounds | 4.259 | 41,4 | Niedrigste Energy, höchste Acousticness | Chill-, Late-Night- und Acoustic-Playlists |
| 5 | Urban Rap & Hip-Hop | 3.250 | 42,6 | Höchste Speechiness | Rap- und Urban-Playlists, Mainstream-Einstieg |
| 6 | Feel-Good Latin, Pop & R&B | 9.273 | 41,0 | Höchste Danceability und Valence | Sommer-, Gute-Laune- und Pre-Party-Playlists |

![Clusterlösung mit Archetypen](song_clustering_files/figure-gfm/archetypen.png)

### Cluster-Profile

Die Heatmap zeigt für jedes Cluster, welche Audio-Merkmale über- (rot) oder unterdurchschnittlich (blau) ausgeprägt sind.

![Heatmap der Cluster-Profile](song_clustering_files/figure-gfm/heatmap_cluster_profile.png)

### Popularität je Cluster

Rap/Hip-Hop und ruhige Soul-Sounds sind im Schnitt am populärsten. Instrumentale Club-Tracks liegen deutlich darunter und eignen sich daher eher für Nischen- und Discovery-Playlists als für Reichweite.

![Popularität je Cluster](song_clustering_files/figure-gfm/popularitaet_je_cluster.png)

### Wahl der Komponenten und der Clusteranzahl

| Screeplot (PCA) | Silhouette-Kriterium |
|---|---|
| ![Screeplot](song_clustering_files/figure-gfm/screeplot.png) | ![Silhouette](song_clustering_files/figure-gfm/silhouette_kriterium.png) |

Die höchste Silhouette liegt bei k = 2 (0,21). Diese Lösung ist für Playlist-Entscheidungen aber zu grob. Bei k = 6 ist die Silhouette mit 0,18 nur leicht niedriger, dafür sind die Cluster klar interpretierbar.

## Grenzen der Analyse

- **Schwache Clusterstruktur:** Eine Silhouette von 0,18 bedeutet, dass sich die Cluster überlappen. Musik ist ein Kontinuum mit fließenden Übergängen, deshalb ist das erwartbar.
- **Gap-Statistik ohne klares Optimum:** Sie steigt mit k stetig an und bestätigt keine bestimmte Clusteranzahl. Die Wahl von k = 6 beruht daher vor allem auf der Interpretierbarkeit.
- **Unscharfe Ränder:** In drei Clustern (1, 4, 5) haben über 20 % der Songs einen negativen Silhouette-Wert, passen also fast genauso gut zu einem anderen Cluster.
- **Genre-Information auf Playlist-Ebene:** Die Genres stammen aus den Playlists, nicht aus den Songs selbst. Sie dienen nur zur Beschreibung, nicht zum Clustering.
- **k-Means-Annahmen:** k-Means geht von kugelförmigen, ähnlich großen Clustern aus. Alternativen wie hierarchisches Clustering oder Gaussian Mixture Models wurden nicht getestet.

## Dateien

| Datei | Inhalt |
|---|---|
| `song_clustering.R` | Vollständiges Analyse-Skript |
| `song_clustering.md` | Gerenderte Auswertung mit Code, Ausgaben und allen Grafiken |
| `soundfhlow_songs.csv` | Datensatz (32.833 Playlist-Einträge, 23 Variablen) |

Das Skript liest den Datensatz direkt aus dem Projektordner ein und kann ohne Anpassungen ausgeführt werden.

## Technologien

R · tidyverse · ggplot2 · cluster · psych · plotly
