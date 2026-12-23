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
| 4 | Ruhige Soul-, R&B- und Alternative-Sounds | 4.259 | 41,4 | Niedrigste Energy,
