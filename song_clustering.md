song_clustering.R
================
phiwi
2026-12-23

``` r
# ============================================================================
# Song-Archetypen für Playlist- und Katalogstrategie (soundFHlow)
# Fallstudie Unsupervised Machine Learning im Modul Advanced Data Science,
# FH Münster (2026)
# ============================================================================

library(tidyverse)
```

    ## Warning: package 'ggplot2' was built under R version 4.5.2

    ## Warning: package 'tibble' was built under R version 4.5.2

    ## Warning: package 'tidyr' was built under R version 4.5.2

    ## Warning: package 'readr' was built under R version 4.5.2

    ## Warning: package 'purrr' was built under R version 4.5.2

    ## Warning: package 'dplyr' was built under R version 4.5.2

    ## Warning: package 'lubridate' was built under R version 4.5.2

    ## ── Attaching core tidyverse packages ──────────────────────────────────────────────────────────────────────────────────────────────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.2.1     ✔ readr     2.2.0
    ## ✔ forcats   1.0.1     ✔ stringr   1.6.0
    ## ✔ ggplot2   4.0.5     ✔ tibble    3.3.1
    ## ✔ lubridate 1.9.5     ✔ tidyr     1.3.2
    ## ✔ purrr     1.2.2     
    ## ── Conflicts ────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
library(psych)
```

    ## Warning: package 'psych' was built under R version 4.5.2

    ## 
    ## Attaching package: 'psych'
    ## 
    ## The following objects are masked from 'package:ggplot2':
    ## 
    ##     %+%, alpha

``` r
library(cluster)
library(plotly)
```

    ## Warning: package 'plotly' was built under R version 4.5.2

    ## 
    ## Attaching package: 'plotly'
    ## 
    ## The following object is masked from 'package:ggplot2':
    ## 
    ##     last_plot
    ## 
    ## The following object is masked from 'package:stats':
    ## 
    ##     filter
    ## 
    ## The following object is masked from 'package:graphics':
    ## 
    ##     layout

``` r
# ============================================================================
# Explorative Analyse der Audio-Struktur
# ============================================================================

# Daten einlesen
df_songs <- read.csv("soundfhlow_songs.csv")
```

``` r
# Überblick über die Rohdatenstruktur
```

``` r
dim(df_songs)
```

    ## [1] 32833    23

``` r
names(df_songs)
```

    ##  [1] "track_id"                 "track_name"              
    ##  [3] "track_artist"             "track_popularity"        
    ##  [5] "track_album_id"           "track_album_name"        
    ##  [7] "track_album_release_date" "playlist_name"           
    ##  [9] "playlist_id"              "playlist_genre"          
    ## [11] "playlist_subgenre"        "danceability"            
    ## [13] "energy"                   "key"                     
    ## [15] "loudness"                 "mode"                    
    ## [17] "speechiness"              "acousticness"            
    ## [19] "instrumentalness"         "liveness"                
    ## [21] "valence"                  "tempo"                   
    ## [23] "duration_ms"

``` r
str(df_songs)
```

    ## 'data.frame':    32833 obs. of  23 variables:
    ##  $ track_id                : chr  "6f807x0ima9a1j3VPbc7VN" "0r7CVbZTWZgbTCYdfa2P31" "1z1Hg7Vb0AhHDiEmnDE79l" "75FpbthrwQmzHlBJLuGdC7" ...
    ##  $ track_name              : chr  "I Don't Care (with Justin Bieber) - Loud Luxury Remix" "Memories - Dillon Francis Remix" "All the Time - Don Diablo Remix" "Call You Mine - Keanu Silva Remix" ...
    ##  $ track_artist            : chr  "Ed Sheeran" "Maroon 5" "Zara Larsson" "The Chainsmokers" ...
    ##  $ track_popularity        : int  66 67 70 60 69 67 62 69 68 67 ...
    ##  $ track_album_id          : chr  "2oCs0DGTsRO98Gh5ZSl2Cx" "63rPSO264uRjW1X5E6cWv6" "1HoSmj2eLcsrR0vE9gThr4" "1nqYsOef1yKKuGOVchbsk6" ...
    ##  $ track_album_name        : chr  "I Don't Care (with Justin Bieber) [Loud Luxury Remix]" "Memories (Dillon Francis Remix)" "All the Time (Don Diablo Remix)" "Call You Mine - The Remixes" ...
    ##  $ track_album_release_date: chr  "2019-06-14" "2019-12-13" "2019-07-05" "2019-07-19" ...
    ##  $ playlist_name           : chr  "Pop Remix" "Pop Remix" "Pop Remix" "Pop Remix" ...
    ##  $ playlist_id             : chr  "37i9dQZF1DXcZDD7cfEKhW" "37i9dQZF1DXcZDD7cfEKhW" "37i9dQZF1DXcZDD7cfEKhW" "37i9dQZF1DXcZDD7cfEKhW" ...
    ##  $ playlist_genre          : chr  "pop" "pop" "pop" "pop" ...
    ##  $ playlist_subgenre       : chr  "dance pop" "dance pop" "dance pop" "dance pop" ...
    ##  $ danceability            : num  0.748 0.726 0.675 0.718 0.65 0.675 0.449 0.542 0.594 0.642 ...
    ##  $ energy                  : num  0.916 0.815 0.931 0.93 0.833 0.919 0.856 0.903 0.935 0.818 ...
    ##  $ key                     : int  6 11 1 7 1 8 5 4 8 2 ...
    ##  $ loudness                : num  -2.63 -4.97 -3.43 -3.78 -4.67 ...
    ##  $ mode                    : int  1 1 0 1 1 1 0 0 1 1 ...
    ##  $ speechiness             : num  0.0583 0.0373 0.0742 0.102 0.0359 0.127 0.0623 0.0434 0.0565 0.032 ...
    ##  $ acousticness            : num  0.102 0.0724 0.0794 0.0287 0.0803 0.0799 0.187 0.0335 0.0249 0.0567 ...
    ##  $ instrumentalness        : num  0.00 4.21e-03 2.33e-05 9.43e-06 0.00 0.00 0.00 4.83e-06 3.97e-06 0.00 ...
    ##  $ liveness                : num  0.0653 0.357 0.11 0.204 0.0833 0.143 0.176 0.111 0.637 0.0919 ...
    ##  $ valence                 : num  0.518 0.693 0.613 0.277 0.725 0.585 0.152 0.367 0.366 0.59 ...
    ##  $ tempo                   : num  122 100 124 122 124 ...
    ##  $ duration_ms             : int  194754 162600 176616 169093 189052 163049 187675 207619 193187 253040 ...

``` r
summary(df_songs)
```

    ##    track_id          track_name        track_artist       track_popularity
    ##  Length:32833       Length:32833       Length:32833       Min.   :  0.00  
    ##  Class :character   Class :character   Class :character   1st Qu.: 24.00  
    ##  Mode  :character   Mode  :character   Mode  :character   Median : 45.00  
    ##                                                           Mean   : 42.48  
    ##                                                           3rd Qu.: 62.00  
    ##                                                           Max.   :100.00  
    ##  track_album_id     track_album_name   track_album_release_date
    ##  Length:32833       Length:32833       Length:32833            
    ##  Class :character   Class :character   Class :character        
    ##  Mode  :character   Mode  :character   Mode  :character        
    ##                                                                
    ##                                                                
    ##                                                                
    ##  playlist_name      playlist_id        playlist_genre     playlist_subgenre 
    ##  Length:32833       Length:32833       Length:32833       Length:32833      
    ##  Class :character   Class :character   Class :character   Class :character  
    ##  Mode  :character   Mode  :character   Mode  :character   Mode  :character  
    ##                                                                             
    ##                                                                             
    ##                                                                             
    ##   danceability        energy              key            loudness      
    ##  Min.   :0.0000   Min.   :0.000175   Min.   : 0.000   Min.   :-46.448  
    ##  1st Qu.:0.5630   1st Qu.:0.581000   1st Qu.: 2.000   1st Qu.: -8.171  
    ##  Median :0.6720   Median :0.721000   Median : 6.000   Median : -6.166  
    ##  Mean   :0.6548   Mean   :0.698619   Mean   : 5.374   Mean   : -6.719  
    ##  3rd Qu.:0.7610   3rd Qu.:0.840000   3rd Qu.: 9.000   3rd Qu.: -4.645  
    ##  Max.   :0.9830   Max.   :1.000000   Max.   :11.000   Max.   :  1.275  
    ##       mode         speechiness      acousticness    instrumentalness   
    ##  Min.   :0.0000   Min.   :0.0000   Min.   :0.0000   Min.   :0.0000000  
    ##  1st Qu.:0.0000   1st Qu.:0.0410   1st Qu.:0.0151   1st Qu.:0.0000000  
    ##  Median :1.0000   Median :0.0625   Median :0.0804   Median :0.0000161  
    ##  Mean   :0.5657   Mean   :0.1071   Mean   :0.1753   Mean   :0.0847472  
    ##  3rd Qu.:1.0000   3rd Qu.:0.1320   3rd Qu.:0.2550   3rd Qu.:0.0048300  
    ##  Max.   :1.0000   Max.   :0.9180   Max.   :0.9940   Max.   :0.9940000  
    ##     liveness         valence           tempo         duration_ms    
    ##  Min.   :0.0000   Min.   :0.0000   Min.   :  0.00   Min.   :  4000  
    ##  1st Qu.:0.0927   1st Qu.:0.3310   1st Qu.: 99.96   1st Qu.:187819  
    ##  Median :0.1270   Median :0.5120   Median :121.98   Median :216000  
    ##  Mean   :0.1902   Mean   :0.5106   Mean   :120.88   Mean   :225800  
    ##  3rd Qu.:0.2480   3rd Qu.:0.6930   3rd Qu.:133.92   3rd Qu.:253585  
    ##  Max.   :0.9960   Max.   :0.9910   Max.   :239.44   Max.   :517810

``` r
# 1) Eindeutige Songs / Redundanzen
```

``` r
# Anzahl eindeutiger Songs
n_eindeutige_songs <- n_distinct(df_songs$track_id)
n_eindeutige_songs
```

    ## [1] 28356

``` r
# Häufigkeit der track_id
track_id_haeufigkeit <- df_songs %>%
  count(track_id, sort = TRUE)
count(track_id_haeufigkeit)
```

    ##       n
    ## 1 28356

``` r
# Anzahl der track_ids, die mehrfach vorkommen
anzahl_mehrfache_track_ids <- track_id_haeufigkeit %>%
  filter(n > 1) %>%
  nrow()
anzahl_mehrfache_track_ids
```

    ## [1] 3166

``` r
# Anzahl redundanter Einträge
anzahl_redundanter_eintraege <- nrow(df_songs) - n_eindeutige_songs
anzahl_redundanter_eintraege
```

    ## [1] 4477

``` r
# Eine beispielhafte track_id auswählen, die mehrfach vorkommt
beispiel_track_id <- df_songs %>%
  count(track_id) %>%
  filter(n > 1) %>%
  slice(1)
beispiel_track_id
```

    ##                 track_id n
    ## 1 00Gu3RMpDW2vO9PjlMVFDL 2

``` r
# Alle Zeilen zu dieser mehrfach vorkommenden track_id anzeigen
df_songs %>%
  filter(track_id == beispiel_track_id$track_id) %>%
  select(track_id, track_name, playlist_id, playlist_name)
```

    ##                 track_id                    track_name            playlist_id
    ## 1 00Gu3RMpDW2vO9PjlMVFDL Hide Away (feat. Envy Monroe) 7xWdFCrU5Gka6qp1ODrSdK
    ## 2 00Gu3RMpDW2vO9PjlMVFDL Hide Away (feat. Envy Monroe) 4IS7o1utOzhimFEFnj9gmu
    ##                        playlist_name
    ## 1 Big Room EDM - by Spinnin' Records
    ## 2 Epic Bass Drops | Best House Mixes

``` r
# Das Ergebnis verdeutlicht, dass ein Song mit derselben track_id
# in mehreren unterschiedlichen Playlists enthalten sein kann.
# Die Dubletten sind daher playlistbedingt und keine Datenfehler.
```

``` r
# Deduplizierung auf Song-Ebene
```

``` r
# Jeder Song soll für die weitere Analyse nur einmal vorkommen.
# Gleichzeitig wird gespeichert, in wie vielen Playlist-Einträgen der Song vorkam.

playlist_count <- df_songs %>%
  count(track_id, name = "playlist_count")

df_songs_eindeutig <- df_songs %>%
  select(-playlist_id) %>%
  distinct(track_id, .keep_all = TRUE) %>%
  left_join(playlist_count, by = "track_id")

# Kontrolle der Reduktion auf eindeutige Songs
cat("Rohdatensatz:", nrow(df_songs), "Zeilen\n")
```

    ## Rohdatensatz: 32833 Zeilen

``` r
cat("Nach Deduplikation:", nrow(df_songs_eindeutig), "eindeutige Songs\n")
```

    ## Nach Deduplikation: 28356 eindeutige Songs

``` r
df_songs_eindeutig %>%
  count(track_id) %>%
  filter(n > 1)
```

    ## [1] track_id n       
    ## <0 rows> (or 0-length row.names)

``` r
# 2) Relevante Audio-Variablen auswählen
```

``` r
audio_vars <- c(
  "danceability", "energy", "loudness", "speechiness",
  "acousticness", "instrumentalness", "liveness",
  "valence", "tempo", "duration_ms"
)

df_audio <- df_songs_eindeutig %>%
  select(all_of(audio_vars))
```

``` r
# 3) Deskriptive Analyse
```

``` r
summary(df_audio)
```

    ##   danceability        energy            loudness        speechiness    
    ##  Min.   :0.0000   Min.   :0.000175   Min.   :-46.448   Min.   :0.0000  
    ##  1st Qu.:0.5610   1st Qu.:0.579000   1st Qu.: -8.309   1st Qu.:0.0410  
    ##  Median :0.6700   Median :0.722000   Median : -6.261   Median :0.0626  
    ##  Mean   :0.6534   Mean   :0.698388   Mean   : -6.818   Mean   :0.1080  
    ##  3rd Qu.:0.7600   3rd Qu.:0.843000   3rd Qu.: -4.709   3rd Qu.:0.1330  
    ##  Max.   :0.9830   Max.   :1.000000   Max.   :  1.275   Max.   :0.9180  
    ##   acousticness     instrumentalness       liveness         valence      
    ##  Min.   :0.00000   Min.   :0.0000000   Min.   :0.0000   Min.   :0.0000  
    ##  1st Qu.:0.01438   1st Qu.:0.0000000   1st Qu.:0.0926   1st Qu.:0.3290  
    ##  Median :0.07970   Median :0.0000206   Median :0.1270   Median :0.5120  
    ##  Mean   :0.17718   Mean   :0.0911168   Mean   :0.1910   Mean   :0.5104  
    ##  3rd Qu.:0.26000   3rd Qu.:0.0065700   3rd Qu.:0.2490   3rd Qu.:0.6950  
    ##  Max.   :0.99400   Max.   :0.9940000   Max.   :0.9960   Max.   :0.9910  
    ##      tempo         duration_ms    
    ##  Min.   :  0.00   Min.   :  4000  
    ##  1st Qu.: 99.97   1st Qu.:187742  
    ##  Median :121.99   Median :216933  
    ##  Mean   :120.96   Mean   :226576  
    ##  3rd Qu.:134.00   3rd Qu.:254975  
    ##  Max.   :239.44   Max.   :517810

``` r
# Übersichtliche deskriptive Tabelle
deskriptiv_tabelle <- data.frame(
  Variable = names(df_audio),
  Minimum = sapply(df_audio, min, na.rm = TRUE),
  Q25 = sapply(df_audio, quantile, probs = 0.25, na.rm = TRUE),
  Median = sapply(df_audio, median, na.rm = TRUE),
  Mittelwert = sapply(df_audio, mean, na.rm = TRUE),
  Q75 = sapply(df_audio, quantile, probs = 0.75, na.rm = TRUE),
  Maximum = sapply(df_audio, max, na.rm = TRUE),
  Standardabweichung = sapply(df_audio, sd, na.rm = TRUE)
)
rownames(deskriptiv_tabelle) <- NULL
deskriptiv_tabelle
```

    ##            Variable     Minimum          Q25       Median    Mittelwert
    ## 1      danceability    0.000000  5.61000e-01  6.70000e-01  6.533723e-01
    ## 2            energy    0.000175  5.79000e-01  7.22000e-01  6.983875e-01
    ## 3          loudness  -46.448000 -8.30925e+00 -6.26100e+00 -6.817696e+00
    ## 4       speechiness    0.000000  4.10000e-02  6.26000e-02  1.079536e-01
    ## 5      acousticness    0.000000  1.43750e-02  7.97000e-02  1.771759e-01
    ## 6  instrumentalness    0.000000  0.00000e+00  2.06000e-05  9.111682e-02
    ## 7          liveness    0.000000  9.26000e-02  1.27000e-01  1.909582e-01
    ## 8           valence    0.000000  3.29000e-01  5.12000e-01  5.103866e-01
    ## 9             tempo    0.000000  9.99720e+01  1.21993e+02  1.209562e+02
    ## 10      duration_ms 4000.000000  1.87742e+05  2.16933e+05  2.265760e+05
    ##             Q75    Maximum Standardabweichung
    ## 1       0.76000      0.983       1.457853e-01
    ## 2       0.84300      1.000       1.835030e-01
    ## 3      -4.70900      1.275       3.036243e+00
    ## 4       0.13300      0.918       1.025562e-01
    ## 5       0.26000      0.994       2.228029e-01
    ## 6       0.00657      0.994       2.325484e-01
    ## 7       0.24900      0.996       1.558943e-01
    ## 8       0.69500      0.991       2.343399e-01
    ## 9     133.99900    239.440       2.695456e+01
    ## 10 254975.25000 517810.000       6.107845e+04

``` r
# 4) Boxplots / potenzielle Ausreißer
```

``` r
df_audio_long <- df_audio %>%
  pivot_longer(
    cols = everything(),
    names_to = "merkmal",
    values_to = "wert"
  )

ggplot(df_audio_long, aes(y = wert)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  facet_wrap(~ merkmal, scales = "free") +
  theme_minimal() +
  labs(
    title = "Boxplots der Audio-Merkmale",
    y = "Wert"
  )
```

![](song_clustering_files/figure-gfm/unnamed-chunk-13-1.png)<!-- -->

``` r
# IQR-Methode zur Identifikation potenzieller Ausreißer
outlier_summary <- df_audio_long %>%
  group_by(merkmal) %>%
  summarise(
    Q1 = quantile(wert, 0.25, na.rm = TRUE),
    Q3 = quantile(wert, 0.75, na.rm = TRUE),
    IQR = Q3 - Q1,
    anzahl_ausreisser = sum(
      wert < (Q1 - 1.5 * IQR) | wert > (Q3 + 1.5 * IQR),
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  select(merkmal, anzahl_ausreisser)

outlier_summary
```

    ## # A tibble: 10 × 2
    ##    merkmal          anzahl_ausreisser
    ##    <chr>                        <int>
    ##  1 acousticness                  1911
    ##  2 danceability                   257
    ##  3 duration_ms                   1197
    ##  4 energy                         222
    ##  5 instrumentalness              6085
    ##  6 liveness                      1623
    ##  7 loudness                       837
    ##  8 speechiness                   2725
    ##  9 tempo                          494
    ## 10 valence                          0

``` r
# 5) Verteilungen
```

``` r
ggplot(df_audio_long, aes(x = wert)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "white", alpha = 0.8) +
  facet_wrap(~ merkmal, scales = "free") +
  theme_minimal() +
  labs(
    title = "Verteilungen der Audio-Merkmale",
    x = "Wert",
    y = "Häufigkeit"
  )
```

![](song_clustering_files/figure-gfm/unnamed-chunk-15-1.png)<!-- -->

``` r
# 6) Korrelationen
```

``` r
# Prüfen, ob NA-Werte vorhanden sind
cat("Anzahl fehlender Werte:", sum(is.na(df_audio)), "\n")
```

    ## Anzahl fehlender Werte: 0

``` r
# Korrelationsmatrix berechnen
cor_matrix <- cor(df_audio)

# Obere Dreieckshälfte entfernen für übersichtliche Darstellung
cor_matrix_plot <- cor_matrix
cor_matrix_plot[upper.tri(cor_matrix_plot)] <- NA

cor_df <- as.data.frame(as.table(cor_matrix_plot)) %>%
  filter(!is.na(Freq))

# Heatmap der Korrelationsmatrix
ggplot(cor_df, aes(x = Var1, y = Var2, fill = Freq)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(Freq, 2)), size = 2.5) +
  scale_x_discrete(limits = rev) +
  scale_fill_gradient2(
    low = "blue", mid = "white", high = "red",
    midpoint = 0, limits = c(-1, 1),
    name = "Korrelation"
  ) +
  theme_minimal() +
  labs(
    title = "Korrelationsmatrix der Audio-Merkmale",
    x = NULL, y = NULL
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
```

![](song_clustering_files/figure-gfm/unnamed-chunk-17-1.png)<!-- -->

``` r
# 7) Erste Visualisierung zweier Merkmale
```

``` r
ggplot(df_songs_eindeutig, aes(x = energy, y = loudness)) +
  geom_point(alpha = 0.2, color = "steelblue") +
  geom_smooth(method = "lm", se = FALSE, color = "red", linewidth = 0.8) +
  theme_minimal() +
  labs(
    title = "Zusammenhang zwischen Energy und Loudness",
    subtitle = paste("Korrelation r =", round(cor(df_audio$energy, df_audio$loudness), 2)),
    x = "Energy",
    y = "Loudness"
  )
```

    ## `geom_smooth()` using formula = 'y ~ x'

![](song_clustering_files/figure-gfm/unnamed-chunk-19-1.png)<!-- -->

``` r
# ============================================================================
# Datenaufbereitung und Deduplikation
# ============================================================================

# Audio-Merkmale für die Modellierung
modell_vars <- c(
  "danceability", "energy", "loudness", "speechiness",
  "acousticness", "instrumentalness", "liveness",
  "valence", "tempo", "duration_ms"
)

# Playlist-Informationen in separater Hilfstabelle speichern
# Diese werden später für die Profilierung benötigt.
playlist_info <- df_songs %>%
  select(track_id, track_name, track_artist,
         playlist_id, playlist_name,
         playlist_genre, playlist_subgenre)

# Anzahl der Playlist-Zuordnungen je Song berechnen
playlist_count <- playlist_info %>%
  count(track_id, name = "playlist_count")

# Modellierungstabelle auf Song-Ebene erstellen
df_model <- df_songs %>%
  select(track_id, track_name, track_artist, all_of(modell_vars)) %>%
  distinct(track_id, .keep_all = TRUE) %>%
  left_join(playlist_count, by = "track_id")

# Kontrolle: jede track_id kommt nur einmal vor
stopifnot(nrow(df_model %>% count(track_id) %>% filter(n > 1)) == 0)
cat("Modellierungstabelle:", nrow(df_model), "Songs\n")
```

    ## Modellierungstabelle: 28356 Songs

``` r
# Modellierungsvariablen auswählen
df_model_audio <- df_model %>%
  select(all_of(modell_vars))

# Standardisierung der Modellierungsvariablen (z-Standardisierung)
df_model_scaled <- as.data.frame(scale(df_model_audio))

# track_id wieder ergänzen
df_model_scaled <- df_model %>%
  select(track_id) %>%
  bind_cols(df_model_scaled)

# Prüfung: Mittelwerte ~ 0, Standardabweichungen ~ 1
cat("\nMittelwerte nach Standardisierung:\n")
```

    ## 
    ## Mittelwerte nach Standardisierung:

``` r
round(colMeans(df_model_scaled %>% select(-track_id)), 4)
```

    ##     danceability           energy         loudness      speechiness 
    ##                0                0                0                0 
    ##     acousticness instrumentalness         liveness          valence 
    ##                0                0                0                0 
    ##            tempo      duration_ms 
    ##                0                0

``` r
cat("\nStandardabweichungen nach Standardisierung:\n")
```

    ## 
    ## Standardabweichungen nach Standardisierung:

``` r
round(sapply(df_model_scaled %>% select(-track_id), sd), 4)
```

    ##     danceability           energy         loudness      speechiness 
    ##                1                1                1                1 
    ##     acousticness instrumentalness         liveness          valence 
    ##                1                1                1                1 
    ##            tempo      duration_ms 
    ##                1                1

``` r
# ============================================================================
# Dimensionsreduktion: Hauptkomponentenanalyse (PCA)
# ============================================================================
```

``` r
# PCA durchführen
```

``` r
# Die PCA wird auf den standardisierten Audio-Merkmalen durchgeführt.
df_pca_input <- df_model_scaled %>%
  select(-track_id)

pca_model <- prcomp(df_pca_input, center = FALSE, scale. = FALSE)

summary(pca_model)
```

    ## Importance of components:
    ##                           PC1    PC2    PC3     PC4     PC5     PC6     PC7
    ## Standard deviation     1.4726 1.2425 1.0645 0.99606 0.99016 0.97917 0.92155
    ## Proportion of Variance 0.2168 0.1544 0.1133 0.09921 0.09804 0.09588 0.08493
    ## Cumulative Proportion  0.2168 0.3712 0.4845 0.58376 0.68180 0.77768 0.86260
    ##                            PC8     PC9    PC10
    ## Standard deviation     0.77957 0.73720 0.47201
    ## Proportion of Variance 0.06077 0.05435 0.02228
    ## Cumulative Proportion  0.92337 0.97772 1.00000

``` r
# Eigenwerte und Screeplot
```

``` r
# Die Eigenwerte zeigen, wie viel Varianz jede Hauptkomponente erklärt.
# Der Screeplot hilft bei der Wahl der Komponentenanzahl (Ellbogen-Kriterium).

eigenwerte <- pca_model$sdev^2
varianzanteil <- eigenwerte / sum(eigenwerte)
kumulierte_varianz <- cumsum(varianzanteil)

pca_varianz <- data.frame(
  Komponente = paste0("PC", 1:length(varianzanteil)),
  Nummer = 1:length(varianzanteil),
  Eigenwert = round(eigenwerte, 4),
  Varianzanteil_Prozent = round(varianzanteil * 100, 2),
  Kumulierte_Varianz_Prozent = round(kumulierte_varianz * 100, 2)
)

pca_varianz
```

    ##    Komponente Nummer Eigenwert Varianzanteil_Prozent Kumulierte_Varianz_Prozent
    ## 1         PC1      1    2.1684                 21.68                      21.68
    ## 2         PC2      2    1.5438                 15.44                      37.12
    ## 3         PC3      3    1.1332                 11.33                      48.45
    ## 4         PC4      4    0.9921                  9.92                      58.38
    ## 5         PC5      5    0.9804                  9.80                      68.18
    ## 6         PC6      6    0.9588                  9.59                      77.77
    ## 7         PC7      7    0.8493                  8.49                      86.26
    ## 8         PC8      8    0.6077                  6.08                      92.34
    ## 9         PC9      9    0.5435                  5.43                      97.77
    ## 10       PC10     10    0.2228                  2.23                     100.00

``` r
# Festlegung der Komponentenanzahl
# Der Screeplot zeigt ab PC7 nur noch marginale Varianzgewinne.
# Wir wählen 6 Komponenten als Kompromiss zwischen Informationserhalt
# und Dimensionsreduktion.
anzahl_komponenten <- 6

cat("Gewählte Anzahl Komponenten:", anzahl_komponenten, "\n")
```

    ## Gewählte Anzahl Komponenten: 6

``` r
cat("Erklärte Gesamtvarianz:",
    round(kumulierte_varianz[anzahl_komponenten] * 100, 2), "%\n")
```

    ## Erklärte Gesamtvarianz: 77.77 %

``` r
# Screeplot mit Markierung der gewählten Komponentenanzahl
ggplot(pca_varianz, aes(x = Nummer)) +
  geom_col(aes(y = Varianzanteil_Prozent), fill = "grey70") +
  geom_line(aes(y = Kumulierte_Varianz_Prozent), linewidth = 1) +
  geom_point(aes(y = Kumulierte_Varianz_Prozent), size = 2) +
  geom_vline(xintercept = anzahl_komponenten + 0.5, linetype = "dashed", color = "darkblue") +
  annotate("text", x = anzahl_komponenten + 0.7, y = 50,
           label = paste0("Gewählt: ", anzahl_komponenten, " Komponenten"),
           hjust = 0, size = 3.5, color = "darkblue") +
  scale_x_continuous(breaks = pca_varianz$Nummer, labels = pca_varianz$Komponente) +
  theme_minimal() +
  labs(
    title = "Screeplot: Erklärte Varianz je Hauptkomponente",
    subtitle = paste0("Gewählt: ", anzahl_komponenten,
                      " Komponenten (",
                      round(kumulierte_varianz[anzahl_komponenten] * 100, 2), "% Varianz)"),
    x = "Hauptkomponente",
    y = "Erklärte Varianz in Prozent"
  )
```

![](song_clustering_files/figure-gfm/unnamed-chunk-23-1.png)<!-- -->

``` r
# PCA-Scores speichern
```

``` r
pca_scores <- as.data.frame(pca_model$x[, 1:anzahl_komponenten])

df_pca_scores <- df_model %>%
  select(track_id, track_name, track_artist, playlist_count) %>%
  bind_cols(pca_scores)
```

``` r
# Ladungen und Interpretation der Komponenten
```

``` r
pca_loadings <- as.data.frame(pca_model$rotation[, 1:anzahl_komponenten])
pca_loadings$Variable <- rownames(pca_loadings)
rownames(pca_loadings) <- NULL
pca_loadings <- pca_loadings %>%
  select(Variable, everything())

pca_loadings
```

    ##            Variable           PC1         PC2         PC3         PC4
    ## 1      danceability -0.0394010738 -0.59917628 -0.31534978 -0.04305707
    ## 2            energy  0.6132211088  0.02665176 -0.09263531 -0.01836675
    ## 3          loudness  0.5541197587 -0.08321214  0.06215523 -0.14146865
    ## 4       speechiness  0.0002866881 -0.34895882  0.44479795  0.11836118
    ## 5      acousticness -0.4908217909 -0.04607882  0.24032804 -0.01572191
    ## 6  instrumentalness -0.0727742640  0.30244116 -0.38706942 -0.22138497
    ## 7          liveness  0.1625038897  0.13118893  0.36727570  0.68393954
    ## 8           valence  0.1031215477 -0.53535823 -0.18283332  0.15333865
    ## 9             tempo  0.1791677682  0.22590538  0.31843825 -0.33931240
    ## 10      duration_ms -0.0037224978  0.25126644 -0.46147811  0.55507529
    ##            PC5         PC6
    ## 1  -0.28940740  0.06527542
    ## 2  -0.05294535 -0.05598262
    ## 3   0.07397447 -0.21976186
    ## 4  -0.42408269  0.37017791
    ## 5   0.10260651 -0.08735494
    ## 6  -0.73212185  0.04307679
    ## 7  -0.32669934 -0.17649574
    ## 8   0.19491990  0.22326720
    ## 9   0.06108274  0.70455871
    ## 10  0.18202739  0.46945675

``` r
# Ladungen in langes Format bringen
pca_loadings_long <- pca_loadings %>%
  pivot_longer(
    cols = starts_with("PC"),
    names_to = "Komponente",
    values_to = "Ladung"
  )

# Drei stärkste Ladungen je Hauptkomponente
starke_ladungen <- pca_loadings_long %>%
  mutate(abs_ladung = abs(Ladung)) %>%
  group_by(Komponente) %>%
  arrange(desc(abs_ladung), .by_group = TRUE) %>%
  slice_head(n = 3)

starke_ladungen
```

    ## # A tibble: 18 × 4
    ## # Groups:   Komponente [6]
    ##    Variable         Komponente Ladung abs_ladung
    ##    <chr>            <chr>       <dbl>      <dbl>
    ##  1 energy           PC1         0.613      0.613
    ##  2 loudness         PC1         0.554      0.554
    ##  3 acousticness     PC1        -0.491      0.491
    ##  4 danceability     PC2        -0.599      0.599
    ##  5 valence          PC2        -0.535      0.535
    ##  6 speechiness      PC2        -0.349      0.349
    ##  7 duration_ms      PC3        -0.461      0.461
    ##  8 speechiness      PC3         0.445      0.445
    ##  9 instrumentalness PC3        -0.387      0.387
    ## 10 liveness         PC4         0.684      0.684
    ## 11 duration_ms      PC4         0.555      0.555
    ## 12 tempo            PC4        -0.339      0.339
    ## 13 instrumentalness PC5        -0.732      0.732
    ## 14 speechiness      PC5        -0.424      0.424
    ## 15 liveness         PC5        -0.327      0.327
    ## 16 tempo            PC6         0.705      0.705
    ## 17 duration_ms      PC6         0.469      0.469
    ## 18 speechiness      PC6         0.370      0.370

``` r
# Grafische Darstellung der drei wichtigsten Variablen je Hauptkomponente
ggplot(starke_ladungen, aes(x = reorder(Variable, abs_ladung), y = Ladung, fill = Ladung > 0)) +
  geom_col() +
  coord_flip() +
  facet_wrap(~ Komponente, scales = "free_y") +
  scale_fill_manual(
    values = c("FALSE" = "#E74C3C", "TRUE" = "#27AE60"),
    labels = c("negative Ladung", "positive Ladung")
  ) +
  theme_minimal() +
  labs(
    title = "Drei wichtigste Variablen je Hauptkomponente",
    subtitle = "Positive und negative Ladungen werden unterschieden",
    x = "Variable",
    y = "Ladung",
    fill = "Ladungsrichtung"
  )
```

![](song_clustering_files/figure-gfm/unnamed-chunk-27-1.png)<!-- -->

``` r
# Songs mit hohen und niedrigen Scores je Hauptkomponente
```

``` r
# Die Interpretation der Komponenten erfolgt nicht nur über die Ladungen,
# sondern ergänzend über Songs mit besonders hohen und niedrigen Scores.

songs_scores <- data.frame()

for (pc in paste0("PC", 1:anzahl_komponenten)) {

  songs_hoch <- df_pca_scores %>%
    arrange(desc(.data[[pc]])) %>%
    select(track_id, track_name, track_artist, all_of(pc)) %>%
    slice(1:5) %>%
    mutate(Komponente = pc, Score = .data[[pc]], Pol = "hoher Score") %>%
    select(track_id, track_name, track_artist, Komponente, Score, Pol)

  songs_niedrig <- df_pca_scores %>%
    arrange(.data[[pc]]) %>%
    select(track_id, track_name, track_artist, all_of(pc)) %>%
    slice(1:5) %>%
    mutate(Komponente = pc, Score = .data[[pc]], Pol = "niedriger Score") %>%
    select(track_id, track_name, track_artist, Komponente, Score, Pol)

  songs_scores <- bind_rows(songs_scores, songs_hoch, songs_niedrig)
}

songs_scores
```

    ##                  track_id                                track_name
    ## 1  5uhHKLiF6IlWs0NA7hIO2Z                      This Is Now We Do It
    ## 2  6nTiIhLmQ3FWhvrGafw2zj                            American Idiot
    ## 3  5n8Y78Pl5q8lqS7sJP61qw                  Relógio Parado (Ao Vivo)
    ## 4  0XRjftXFxSo0ZEC0ZdSxWQ                       ATTENTION ATTENTION
    ## 5  6ItQEfwYvHRHABIiPBL5N1                                Me and You
    ## 6  28ilcqErfNjitJ7T3byHoX                           Peaceful Forest
    ## 7  7EIBlyjSzRXbTCFrW2wZ01              No Guarantee - Remix Version
    ## 8  0X2IqXRelEA6nYthvvJaqA             Tropical Rainforest at Dawn 6
    ## 9  2nH0gsXkSo8hsMv992jbTm                                     Small
    ## 10 5iAB4tlYseBES4MKqgY4KG           Relaxing Crickets And Waterfall
    ## 11 5iAB4tlYseBES4MKqgY4KG           Relaxing Crickets And Waterfall
    ## 12 5CwOUooch74h0XarhDfAQK      Rain Forest and Tropical Beach Sound
    ## 13 0XhxyzxCoJ15QH3J4HnCfW                    Caribbean Thunderstorm
    ## 14 6ADPydLM8fmi6fjO9ZXAb8                               Forest Rain
    ## 15 0OeBUQzpwf7PYIvGtSPGAE                                Battlement
    ## 16 3xrTr8ALJBHOomX6Dt9Nz4                                       LAX
    ## 17 1igeI0Dv9OWFjshEH05A1R                                   Village
    ## 18 2V9u4CoNKwP7WV7gJme2LC                                  4 [bump]
    ## 19 3ngpmF7yiqVMesqqGuepX1                                   BIRDBOY
    ## 20 2dRnGmGZa6rBEjryEQjS9W                                    Espejo
    ## 21 5yVj39dpZ4jThGXf2mEhYI                            fortune cookie
    ## 22 5qXDMDeaGVoWIRAIQ7aCcd                       True Colors/It's On
    ## 23 5GR1vgM7Pppp888xQ0Db63                 I'm Going to Live My Life
    ## 24 4eaXSrScP9VdnF4G0KaeDh        MustBeARealDragWakingUpAndBeingYou
    ## 25 2K1mELiqdNYk5cl6LNwqCp                               Kranichstil
    ## 26 1xRCGC0OUcavUYX6T4oDqH                                     Chase
    ## 27 5jpe3La1qz7jKxTRv85JE9                                   Retrida
    ## 28 1mHdnrcPMlhwFqMrsS9Kbx Too Much Information - Laolu Remix (Edit)
    ## 29 3xN4zbuUZvGev7c9D0BbTM          Be Sharp Say Nowt - Original Mix
    ## 30 4uVrL4P0nnH8QcRAQaCndD                      Untitled 1 - Version
    ## 31 5YoKhHQoQS6Nwn7rKc0qii           Tonight Is the Night (Pts. 1&2)
    ## 32 40DlQgMasTSTNt06AyjLa9                         Al Andalus - Live
    ## 33 7GNf8GN66LzBmENFQWxBKb                        Rocky Mountain Way
    ## 34 4fG5viBmXibOWwN119zORo                  Slow Ride - Live Version
    ## 35 0RVeadY2MbHz4Pe4MreLNw                                    Rocket
    ## 36 3lz8akHskRyiSkvfwK0gqk                                Sleep Deep
    ## 37 6gT6ZGqtaFWnFnuWTVx5us                               Long Island
    ## 38 444KztZ7hPaz6fpZHYOSdD                              Episode VIII
    ## 39 5qQf5CL5g0MBV4wqNes6f8                                 Follow Me
    ## 40 31odRcgnwvGaIOiqTERaHQ                             Fuck the Game
    ## 41 1ni7sP45dNxWgh9eUs8jRn                            Tuesday's Gone
    ## 42 7fLCvzXRYVJWbxQ0q55kFN                            Tuesday's Gone
    ## 43 1N0tGBaY1qyZ7GLBoggpNi                                 Frequency
    ## 44 7sZi8RCDaoMw9T0AU0iah4                       Hasta Que Te Conocí
    ## 45 1TO1KYnFeSUqyRWuprjmZz                                    Echoes
    ## 46 13SKaktrtIUyqwWcHvwnIO                                     Float
    ## 47 6pTDjJzSJaciuxfx9lW8hg                                   Calypso
    ## 48 5GR1vgM7Pppp888xQ0Db63                 I'm Going to Live My Life
    ## 49 4gRpmZ5dO3q08seSb4t5w2                                    Energy
    ## 50 39qhip6s8ha3ed1jRsQV83                 The Viking (Original Mix)
    ## 51 63Ly2sEzloc9s0yAXlMi6r              Warm Water - Snakehips Remix
    ## 52 3enjxX3aOAsFyaKeH1O9jO                        Sound Bwoy Bureill
    ## 53 5uLZgToTLTRBXXcekii3Yo                               Intoxicated
    ## 54 2mvOTgcGE2RagkpO0ETdAK                          Kick In The Door
    ## 55 0dcf0L6F1LUA1nE2zWH4J2               The Party & The After Party
    ## 56 51w6nRCU68klqNfYaaVP2j                     Hi, How're You Doin'?
    ## 57 6xPVnZ5WcK9sh9FyYIkiW3                                   Knowing
    ## 58 1IoQsA58Sj2odO1pp2dEVe                               Wake + Bake
    ## 59 2RORNOS5sDvSXwHbOOh1xV                              Resurrection
    ## 60 7jn2nokiUvPr350Sds0xjo                               Scientology
    ##                       track_artist Komponente     Score             Pol
    ## 1                    Montel Jordan        PC1  3.763447     hoher Score
    ## 2                        Green Day        PC1  3.066397     hoher Score
    ## 3                  Diego & Arnaldo        PC1  3.024760     hoher Score
    ## 4                        Shinedown        PC1  3.002102     hoher Score
    ## 5                     Laura Marano        PC1  2.954822     hoher Score
    ## 6             The Sleep Specialist        PC1 -9.989168 niedriger Score
    ## 7                    Chico DeBarge        PC1 -8.907191 niedriger Score
    ## 8                    Nature Sounds        PC1 -8.526495 niedriger Score
    ## 9                   chloe moriondo        PC1 -7.837546 niedriger Score
    ## 10            Natural Sound Makers        PC1 -7.660316 niedriger Score
    ## 11            Natural Sound Makers        PC2  5.990314     hoher Score
    ## 12      Nature Sounds Nature Music        PC2  5.507598     hoher Score
    ## 13          Mother Nature Sound FX        PC2  5.452248     hoher Score
    ## 14                 Rain Recordings        PC2  5.310295     hoher Score
    ## 15                  Neuschwanstein        PC2  5.117324     hoher Score
    ## 16                           B0nds        PC2 -4.640939 niedriger Score
    ## 17                         Wun Two        PC2 -4.549613 niedriger Score
    ## 18                         [bsd.u]        PC2 -3.989464 niedriger Score
    ## 19                      NLE Choppa        PC2 -3.784033 niedriger Score
    ## 20                    Bipo Montana        PC2 -3.713568 niedriger Score
    ## 21                           B0nds        PC3  5.226970     hoher Score
    ## 22                        The Game        PC3  4.931584     hoher Score
    ## 23 DJ Screw & The Screwed Up Click        PC3  4.620738     hoher Score
    ## 24                           BONES        PC3  4.606894     hoher Score
    ## 25                         Olexesh        PC3  4.602077     hoher Score
    ## 26                 Giorgio Moroder        PC3 -4.594113 niedriger Score
    ## 27                         Angelov        PC3 -4.390042 niedriger Score
    ## 28  Dele Sosimi Afrobeat Orchestra        PC3 -4.365637 niedriger Score
    ## 29                 Patrick Topping        PC3 -4.346437 niedriger Score
    ## 30                  Unknown Artist        PC3 -4.307202 niedriger Score
    ## 31                    Betty Wright        PC4  6.299148     hoher Score
    ## 32                     Miguel Rios        PC4  6.239194     hoher Score
    ## 33                       Joe Walsh        PC4  6.208774     hoher Score
    ## 34                          Foghat        PC4  6.024400     hoher Score
    ## 35                     Def Leppard        PC4  5.330307     hoher Score
    ## 36                          Omaure        PC4 -3.294527 niedriger Score
    ## 37                    Rob Stepwart        PC4 -3.271669 niedriger Score
    ## 38                          Madlib        PC4 -3.029147 niedriger Score
    ## 39                        Levianth        PC4 -3.021249 niedriger Score
    ## 40                    Rob Stepwart        PC4 -2.977971 niedriger Score
    ## 41                  Lynyrd Skynyrd        PC5  2.300150     hoher Score
    ## 42                  Lynyrd Skynyrd        PC5  2.285755     hoher Score
    ## 43                              IQ        PC5  2.256262     hoher Score
    ## 44                    Juan Gabriel        PC5  2.249478     hoher Score
    ## 45                           Camel        PC5  2.181888     hoher Score
    ## 46                      SPEECHLESS        PC5 -5.063171 niedriger Score
    ## 47             Round Table Knights        PC5 -5.058500 niedriger Score
    ## 48 DJ Screw & The Screwed Up Click        PC5 -5.032339 niedriger Score
    ## 49                    Rob Stepwart        PC5 -5.007683 niedriger Score
    ## 50                     Will Sparks        PC5 -4.918889 niedriger Score
    ## 51                           BANKS        PC6  5.249902     hoher Score
    ## 52                   Smif-N-Wessun        PC6  5.096463     hoher Score
    ## 53                Hitman Sammy Sam        PC6  4.910233     hoher Score
    ## 54            The Notorious B.I.G.        PC6  4.595108     hoher Score
    ## 55                      The Weeknd        PC6  4.591579     hoher Score
    ## 56                DREAMS COME TRUE        PC6 -4.260423 niedriger Score
    ## 57                    Davina Leone        PC6 -3.701149 niedriger Score
    ## 58               Machine Gun Kelly        PC6 -3.444014 niedriger Score
    ## 59                            YZKN        PC6 -3.206687 niedriger Score
    ## 60                       Rick Ross        PC6 -3.073249 niedriger Score

``` r
# Visualisierung der Songs mit hohen und niedrigen Scores
for (pc in paste0("PC", 1:anzahl_komponenten)) {

  songs_plot <- df_pca_scores %>%
    arrange(desc(.data[[pc]])) %>%
    slice(1:5) %>%
    mutate(Richtung = "hoher Score") %>%
    bind_rows(
      df_pca_scores %>%
        arrange(.data[[pc]]) %>%
        slice(1:5) %>%
        mutate(Richtung = "niedriger Score")
    ) %>%
    mutate(
      Song = paste(track_name, "-", track_artist),
      Score = .data[[pc]]
    )

  print(
    ggplot(songs_plot, aes(x = reorder(Song, Score), y = Score, fill = Richtung)) +
      geom_col() +
      coord_flip() +
      scale_fill_manual(values = c("niedriger Score" = "#E74C3C", "hoher Score" = "#27AE60")) +
      theme_minimal() +
      labs(
        title = paste("Songs mit hohen und niedrigen", pc, "-Scores"),
        x = "Song",
        y = paste(pc, "-Score"),
        fill = "Richtung"
      )
  )
}
```

![](song_clustering_files/figure-gfm/unnamed-chunk-29-1.png)<!-- -->![](song_clustering_files/figure-gfm/unnamed-chunk-29-2.png)<!-- -->![](song_clustering_files/figure-gfm/unnamed-chunk-29-3.png)<!-- -->![](song_clustering_files/figure-gfm/unnamed-chunk-29-4.png)<!-- -->![](song_clustering_files/figure-gfm/unnamed-chunk-29-5.png)<!-- -->![](song_clustering_files/figure-gfm/unnamed-chunk-29-6.png)<!-- -->

``` r
# ============================================================================
# Clusteranalyse
# ============================================================================

# PCA-Scores als Grundlage für die Clusteranalyse
df_cluster_input <- df_pca_scores %>%
  select(PC1:PC6)

summary(df_cluster_input)
```

    ##       PC1               PC2                PC3                PC4         
    ##  Min.   :-9.9892   Min.   :-4.64094   Min.   :-4.59411   Min.   :-3.2945  
    ##  1st Qu.:-0.7660   1st Qu.:-0.90705   1st Qu.:-0.64088   1st Qu.:-0.6581  
    ##  Median : 0.2644   Median :-0.08342   Median :-0.01553   Median :-0.1352  
    ##  Mean   : 0.0000   Mean   : 0.00000   Mean   : 0.00000   Mean   : 0.0000  
    ##  3rd Qu.: 1.0602   3rd Qu.: 0.83707   3rd Qu.: 0.65056   3rd Qu.: 0.5142  
    ##  Max.   : 3.7634   Max.   : 5.99031   Max.   : 5.22697   Max.   : 6.2991  
    ##       PC5               PC6         
    ##  Min.   :-5.0632   Min.   :-4.2604  
    ##  1st Qu.:-0.4453   1st Qu.:-0.6844  
    ##  Median : 0.2422   Median :-0.1140  
    ##  Mean   : 0.0000   Mean   : 0.0000  
    ##  3rd Qu.: 0.6869   3rd Qu.: 0.5623  
    ##  Max.   : 2.3001   Max.   : 5.2499

``` r
# Elbow-Methode: WSS für verschiedene Clusteranzahlen
```

``` r
set.seed(123)
wss <- numeric(10)
for (k in 1:10) {
  # Der Lloyd-Algorithmus wird verwendet, da bei der Standardmethode
  # (Hartigan-Wong) Konvergenzwarnungen auftraten. Mit iter.max = 1000
  # wird sichergestellt, dass der Algorithmus ausreichend Schritte hat.
  km <- kmeans(df_cluster_input, centers = k, nstart = 25,
               iter.max = 1000, algorithm = "Lloyd")
  wss[k] <- km$tot.withinss
}

elbow_tabelle <- data.frame(Clusteranzahl = 1:10, WSS = wss)
elbow_tabelle
```

    ##    Clusteranzahl       WSS
    ## 1              1 220509.77
    ## 2              2 181276.09
    ## 3              3 157564.28
    ## 4              4 140190.00
    ## 5              5 127206.93
    ## 6              6 117658.73
    ## 7              7 110240.80
    ## 8              8 104123.83
    ## 9              9  99124.06
    ## 10            10  94531.41

``` r
ggplot(elbow_tabelle, aes(x = Clusteranzahl, y = WSS)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_vline(xintercept = 6, linetype = "dashed", color = "darkblue") +
  annotate("text", x = 6.3, y = max(wss) * 0.8,
           label = "k = 6", color = "darkblue", size = 4) +
  theme_minimal() +
  scale_x_continuous(breaks = 1:10) +
  labs(
    title = "Elbow-Methode zur Bestimmung der Clusteranzahl",
    x = "Anzahl der Cluster",
    y = "Within-Cluster Sum of Squares (WSS)"
  )
```

![](song_clustering_files/figure-gfm/unnamed-chunk-31-1.png)<!-- -->

``` r
# Silhouette-Kriterium für k = 2 bis 10
```

``` r
distanz_matrix <- dist(df_cluster_input, method = "euclidean")

set.seed(123)
silhouette_values <- numeric(10)
for (k in 2:10) {
  km <- kmeans(df_cluster_input, centers = k, nstart = 25,
               iter.max = 1000, algorithm = "Lloyd")
  sil <- silhouette(km$cluster, distanz_matrix)
  silhouette_values[k] <- mean(sil[, 3])
}

silhouette_df <- data.frame(
  k = 2:10,
  silhouette = silhouette_values[2:10]
)
silhouette_df
```

    ##    k silhouette
    ## 1  2  0.2128209
    ## 2  3  0.1685337
    ## 3  4  0.1808598
    ## 4  5  0.1807482
    ## 5  6  0.1843019
    ## 6  7  0.1761302
    ## 7  8  0.1704200
    ## 8  9  0.1700966
    ## 9 10  0.1715537

``` r
ggplot(silhouette_df, aes(x = k, y = silhouette)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_vline(xintercept = 6, linetype = "dashed", color = "darkblue") +
  annotate("text", x = 6.3, y = max(silhouette_df$silhouette),
           label = "k = 6", color = "darkblue", size = 4) +
  theme_minimal() +
  scale_x_continuous(breaks = 2:10) +
  labs(
    title = "Silhouette-Kriterium zur Wahl der Clusteranzahl",
    x = "Anzahl der Cluster",
    y = "Durchschnittlicher Silhouette-Wert"
  )
```

![](song_clustering_files/figure-gfm/unnamed-chunk-33-1.png)<!-- -->

``` r
# Die Silhouette-Werte liegen insgesamt auf einem moderaten Niveau.
# Dies ist bei kontinuierlichen Musikmerkmalen erwartbar, da Songs häufig
# fließende Übergänge zwischen verschiedenen Stilrichtungen aufweisen.
# Obwohl die höchste Silhouette bei k = 2 erreicht wird, wurde diese Lösung
# verworfen, da sie inhaltlich zu grob ist.
# k = 6 wird gewählt, da hier ein sinnvoller Kompromiss zwischen
# Clusterqualität und Interpretierbarkeit besteht.
```

``` r
# Gap-Statistik (ergänzende Validierung)
```

``` r
# Die Gap-Statistik vergleicht die WSS der beobachteten Daten mit der WSS
# einer zufälligen Referenzverteilung. Eine hohe Gap-Statistik deutet auf
# eine reale Clusterstruktur hin.

set.seed(123)
gap_stat <- clusGap(
  df_cluster_input,
  FUNcluster = function(x, k) {
    list(cluster = kmeans(x, centers = k, nstart = 25,
                          iter.max = 1000, algorithm = "Lloyd")$cluster)
  },
  K.max = 10,
  B = 50
)

print(gap_stat, method = "firstSEmax")
```

    ## Clustering Gap statistic ["clusGap"] from call:
    ## clusGap(x = df_cluster_input, FUNcluster = function(x, k) {     list(cluster = kmeans(x, centers = k, nstart = 25, iter.max = 1000, algorithm = "Lloyd")$cluster) }, K.max = 10, B = 50)
    ## B=50 simulated reference sets, k = 1..10; spaceH0="scaledPCA"
    ##  --> Number of clusters (method 'firstSEmax', SE.factor=1): 1
    ##            logW   E.logW       gap      SE.sim
    ##  [1,] 10.167474 11.16191 0.9944386 0.001211801
    ##  [2,] 10.068968 11.03720 0.9682356 0.001299615
    ##  [3,]  9.993266 10.98459 0.9913227 0.001285388
    ##  [4,]  9.936247 10.94077 1.0045263 0.001232886
    ##  [5,]  9.885436 10.90964 1.0242054 0.001235504
    ##  [6,]  9.848418 10.88063 1.0322109 0.001152155
    ##  [7,]  9.815387 10.85589 1.0404986 0.001219034
    ##  [8,]  9.786085 10.83122 1.0451389 0.001230351
    ##  [9,]  9.765455 10.81152 1.0460677 0.001193357
    ## [10,]  9.739937 10.79209 1.0521570 0.001177477

``` r
# Gap-Statistik visualisieren
gap_df <- as.data.frame(gap_stat$Tab)
gap_df$k <- 1:nrow(gap_df)

ggplot(gap_df, aes(x = k, y = gap)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = gap - SE.sim, ymax = gap + SE.sim), width = 0.3) +
  geom_vline(xintercept = 6, linetype = "dashed", color = "darkblue") +
  theme_minimal() +
  scale_x_continuous(breaks = 1:10) +
  labs(
    title = "Gap-Statistik zur Validierung der Clusteranzahl",
    x = "Anzahl der Cluster",
    y = "Gap-Statistik"
  )
```

![](song_clustering_files/figure-gfm/unnamed-chunk-35-1.png)<!-- -->

``` r
# Finale Clusterlösung mit k = 6
```

``` r
anzahl_cluster <- 6

set.seed(123)
kmeans_model <- kmeans(
  df_cluster_input,
  centers = anzahl_cluster,
  nstart = 25,
  iter.max = 1000,
  algorithm = "Lloyd"
)

# Clusterzuordnung an Songdaten anhängen
df_cluster_final <- df_pca_scores %>%
  mutate(cluster = as.factor(kmeans_model$cluster))

# Clustergrößen
df_cluster_final %>% count(cluster)
```

    ##   cluster    n
    ## 1       1 2197
    ## 2       2 7109
    ## 3       3 2268
    ## 4       4 4259
    ## 5       5 3250
    ## 6       6 9273

``` r
# Silhouette-Plot für die finale Lösung (k = 6)
```

``` r
# Der Silhouette-Plot zeigt für jeden einzelnen Song, wie gut er
# zu seinem zugewiesenen Cluster passt. Positive Werte bedeuten eine
# gute Zuordnung, negative Werte deuten auf eine mögliche Fehlzuordnung hin.

sil_final <- silhouette(kmeans_model$cluster, distanz_matrix)
cat("\nDurchschnittlicher Silhouette-Wert (k=6):",
    round(mean(sil_final[, 3]), 4), "\n")
```

    ## 
    ## Durchschnittlicher Silhouette-Wert (k=6): 0.1843

``` r
# Silhouette-Werte je Cluster
sil_df <- data.frame(
  cluster = as.factor(sil_final[, 1]),
  silhouette_width = sil_final[, 3]
)

sil_cluster_summary <- sil_df %>%
  group_by(cluster) %>%
  summarise(
    mittlerer_sil = round(mean(silhouette_width), 4),
    anteil_negativ = round(mean(silhouette_width < 0) * 100, 1),
    .groups = "drop"
  )
sil_cluster_summary
```

    ## # A tibble: 6 × 3
    ##   cluster mittlerer_sil anteil_negativ
    ##   <fct>           <dbl>          <dbl>
    ## 1 1               0.108           25.4
    ## 2 2               0.197            3.9
    ## 3 3               0.192            9.2
    ## 4 4               0.133           23.7
    ## 5 5               0.110           22.2
    ## 6 6               0.240            0

``` r
# Silhouette-Plot
plot(sil_final, col = 1:anzahl_cluster, border = NA,
     main = "Silhouette-Plot der finalen Clusterlösung (k = 6)")
```

![](song_clustering_files/figure-gfm/unnamed-chunk-39-1.png)<!-- -->

``` r
# Durchschnittliche PCA-Scores je Cluster
```

``` r
cluster_profile_pca <- df_cluster_final %>%
  group_by(cluster) %>%
  summarise(across(PC1:PC6, mean))

cluster_profile_pca
```

    ## # A tibble: 6 × 7
    ##   cluster    PC1    PC2    PC3      PC4    PC5     PC6
    ##   <fct>    <dbl>  <dbl>  <dbl>    <dbl>  <dbl>   <dbl>
    ## 1 1        0.984  0.420  0.969  1.88    -0.728 -0.472 
    ## 2 2        0.953  0.826  0.265 -0.353    0.523 -0.0285
    ## 3 3        0.212  1.38  -1.55  -0.629   -1.98   0.250 
    ## 4 4       -2.50   0.495  0.245  0.00202  0.310 -0.219 
    ## 5 5       -0.131 -1.15   1.12  -0.184   -0.579  1.13  
    ## 6 6        0.179 -0.896 -0.557  0.0426   0.316 -0.223

``` r
# 2D-Visualisierungen der Clusterlösung
```

``` r
# PC1 vs. PC2: Standardplot, da PC1 und PC2 den größten Varianzanteil erklären
ggplot(df_cluster_final, aes(x = PC1, y = PC2, color = cluster)) +
  geom_point(alpha = 0.4, size = 1) +
  theme_minimal() +
  labs(
    title = "Clusterlösung: PC1 vs. PC2",
    x = "PC1", y = "PC2", color = "Cluster"
  )
```

![](song_clustering_files/figure-gfm/unnamed-chunk-43-1.png)<!-- -->

``` r
# PC1 vs. PC3
ggplot(df_cluster_final, aes(x = PC1, y = PC3, color = cluster)) +
  geom_point(alpha = 0.4, size = 1) +
  theme_minimal() +
  labs(title = "Clusterlösung: PC1 vs. PC3", x = "PC1", y = "PC3", color = "Cluster")
```

![](song_clustering_files/figure-gfm/unnamed-chunk-43-2.png)<!-- -->

``` r
# PC4 vs. PC5
ggplot(df_cluster_final, aes(x = PC4, y = PC5, color = cluster)) +
  geom_point(alpha = 0.4, size = 1) +
  theme_minimal() +
  labs(title = "Clusterlösung: PC4 vs. PC5", x = "PC4", y = "PC5", color = "Cluster")
```

![](song_clustering_files/figure-gfm/unnamed-chunk-43-3.png)<!-- -->

``` r
# 3D-Visualisierung (interaktiv, nur in RStudio)
if (interactive()) {
  plot_ly(
    data = df_cluster_final,
    x = ~PC1, y = ~PC2, z = ~PC3,
    color = ~cluster,
    type = "scatter3d",
    mode = "markers",
    marker = list(size = 2, opacity = 0.5)
  ) %>%
    layout(
      title = "Clusterlösung im dreidimensionalen PCA-Raum",
      scene = list(
        xaxis = list(title = "PC1"),
        yaxis = list(title = "PC2"),
        zaxis = list(title = "PC3")
      ),
      legend = list(title = list(text = "Cluster"))
    )
}
# ============================================================================
# Profilierung und strategische Interpretation der Cluster
# ============================================================================
```

``` r
# Profilierung über Audio-Merkmale
```

``` r
# Clusterlabels an den Modelldatensatz anhängen
df_model_cluster <- df_model %>%
  mutate(cluster = as.factor(kmeans_model$cluster))

df_model_cluster %>% count(cluster)
```

    ##   cluster    n
    ## 1       1 2197
    ## 2       2 7109
    ## 3       3 2268
    ## 4       4 4259
    ## 5       5 3250
    ## 6       6 9273

``` r
# Cluster-Mittelwerte der Audio-Merkmale berechnen
cluster_profile_audio <- df_model_cluster %>%
  select(cluster, all_of(modell_vars)) %>%
  group_by(cluster) %>%
  summarise(across(everything(), ~ mean(.x, na.rm = TRUE)))

cluster_profile_audio
```

    ## # A tibble: 6 × 11
    ##   cluster danceability energy loudness speechiness acousticness instrumentalness
    ##   <fct>          <dbl>  <dbl>    <dbl>       <dbl>        <dbl>            <dbl>
    ## 1 1              0.604  0.788    -5.91      0.142        0.109            0.0483
    ## 2 2              0.543  0.803    -5.24      0.0693       0.0706           0.0244
    ## 3 3              0.668  0.781    -7.07      0.0703       0.0667           0.743 
    ## 4 4              0.602  0.422   -10.7       0.0751       0.505            0.101 
    ## 5 5              0.727  0.650    -7.05      0.295        0.208            0.0134
    ## 6 6              0.743  0.721    -6.32      0.0882       0.141            0.0156
    ## # ℹ 4 more variables: liveness <dbl>, valence <dbl>, tempo <dbl>,
    ## #   duration_ms <dbl>

``` r
# Heatmap der z-standardisierten Cluster-Profile
```

``` r
# Für die visuelle Vergleichbarkeit werden die Cluster-Mittelwerte
# pro Variable z-standardisiert. Dadurch sind alle Merkmale auf
# derselben Skala und Unterschiede sofort erkennbar.

cluster_profile_long <- cluster_profile_audio %>%
  pivot_longer(cols = -cluster, names_to = "merkmal", values_to = "mittelwert") %>%
  group_by(merkmal) %>%
  mutate(z_mittelwert = (mittelwert - mean(mittelwert)) / sd(mittelwert)) %>%
  ungroup()

ggplot(cluster_profile_long, aes(x = merkmal, y = cluster, fill = z_mittelwert)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = round(z_mittelwert, 1)), size = 3) +
  scale_fill_gradient2(
    low = "#2166AC", mid = "white", high = "#B2182B",
    midpoint = 0, name = "z-Wert"
  ) +
  theme_minimal() +
  labs(
    title = "Heatmap der Cluster-Profile (z-standardisiert)",
    subtitle = "Positive Werte = überdurchschnittlich | Negative Werte = unterdurchschnittlich",
    x = "Audio-Merkmal",
    y = "Cluster"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
```

![](song_clustering_files/figure-gfm/unnamed-chunk-47-1.png)<!-- -->

``` r
# Profilierung über Kontextvariablen
```

``` r
# Hilfstabelle mit track_id und Clusterzuordnung
cluster_zuordnung <- df_model_cluster %>%
  select(track_id, cluster)

# Playlist-Informationen mit Clusterzuordnung verbinden
playlist_cluster <- playlist_info %>%
  left_join(cluster_zuordnung, by = "track_id")

# Verteilung der Playlist-Genres je Cluster
genre_verteilung <- playlist_cluster %>%
  group_by(cluster, playlist_genre) %>%
  summarise(anzahl = n(), .groups = "drop") %>%
  group_by(cluster) %>%
  mutate(anteil = anzahl / sum(anzahl)) %>%
  arrange(cluster, desc(anteil))

genre_verteilung
```

    ## # A tibble: 36 × 4
    ## # Groups:   cluster [6]
    ##    cluster playlist_genre anzahl anteil
    ##    <fct>   <chr>           <int>  <dbl>
    ##  1 1       edm               593 0.238 
    ##  2 1       rap               520 0.208 
    ##  3 1       rock              412 0.165 
    ##  4 1       r&b               339 0.136 
    ##  5 1       latin             324 0.130 
    ##  6 1       pop               307 0.123 
    ##  7 2       edm              2355 0.282 
    ##  8 2       rock             2269 0.271 
    ##  9 2       pop              1766 0.211 
    ## 10 2       rap               694 0.0830
    ## # ℹ 26 more rows

``` r
ggplot(genre_verteilung, aes(x = playlist_genre, y = anteil, fill = cluster)) +
  geom_col(position = "dodge") +
  theme_minimal() +
  labs(
    title = "Verteilung der Playlist-Genres je Cluster",
    x = "Playlist-Genre",
    y = "Anteil innerhalb des Clusters",
    fill = "Cluster"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
```

![](song_clustering_files/figure-gfm/unnamed-chunk-49-1.png)<!-- -->

``` r
# Verteilung der Playlist-Subgenres je Cluster
subgenre_verteilung <- playlist_cluster %>%
  group_by(cluster, playlist_subgenre) %>%
  summarise(anzahl = n(), .groups = "drop") %>%
  group_by(cluster) %>%
  mutate(anteil = anzahl / sum(anzahl)) %>%
  arrange(cluster, desc(anteil))

# Top 5 Subgenres je Cluster
top_subgenres <- subgenre_verteilung %>%
  group_by(cluster) %>%
  slice_max(anteil, n = 5)

top_subgenres
```

    ## # A tibble: 30 × 4
    ## # Groups:   cluster [6]
    ##    cluster playlist_subgenre         anzahl anteil
    ##    <fct>   <chr>                      <int>  <dbl>
    ##  1 1       southern hip hop             209 0.0838
    ##  2 1       gangster rap                 194 0.0778
    ##  3 1       progressive electro house    185 0.0741
    ##  4 1       big room                     171 0.0685
    ##  5 1       hard rock                    139 0.0557
    ##  6 2       hard rock                    979 0.117 
    ##  7 2       progressive electro house    767 0.0918
    ##  8 2       pop edm                      640 0.0766
    ##  9 2       big room                     546 0.0653
    ## 10 2       classic rock                 477 0.0571
    ## # ℹ 20 more rows

``` r
ggplot(top_subgenres, aes(x = reorder(playlist_subgenre, anteil), y = anteil, fill = cluster)) +
  geom_col() +
  coord_flip() +
  facet_wrap(~ cluster, scales = "free_y") +
  theme_minimal() +
  labs(
    title = "Top 5 Playlist-Subgenres je Cluster",
    x = "Playlist-Subgenre",
    y = "Anteil innerhalb des Clusters",
    fill = "Cluster"
  )
```

![](song_clustering_files/figure-gfm/unnamed-chunk-49-2.png)<!-- -->

``` r
# Durchschnittliche Track-Popularity je Cluster
popularitaet_cluster <- df_songs %>%
  select(track_id, track_popularity) %>%
  distinct(track_id, .keep_all = TRUE) %>%
  left_join(cluster_zuordnung, by = "track_id")

popularitaetsprofil <- popularitaet_cluster %>%
  group_by(cluster) %>%
  summarise(
    anzahl_songs = n(),
    durchschnittliche_popularitaet = round(mean(track_popularity, na.rm = TRUE), 2),
    median_popularitaet = median(track_popularity, na.rm = TRUE),
    standardabweichung_popularitaet = round(sd(track_popularity, na.rm = TRUE), 2),
    .groups = "drop"
  )

popularitaetsprofil
```

    ## # A tibble: 6 × 5
    ##   cluster anzahl_songs durchschnittliche_popularitaet median_popularitaet
    ##   <fct>          <int>                          <dbl>               <dbl>
    ## 1 1               2197                           35.0                  37
    ## 2 2               7109                           39.0                  42
    ## 3 3               2268                           29.2                  31
    ## 4 4               4259                           41.4                  45
    ## 5 5               3250                           42.6                  46
    ## 6 6               9273                           41.0                  44
    ## # ℹ 1 more variable: standardabweichung_popularitaet <dbl>

``` r
ggplot(popularitaet_cluster, aes(x = cluster, y = track_popularity, fill = cluster)) +
  geom_boxplot(alpha = 0.7) +
  theme_minimal() +
  labs(
    title = "Track-Popularity je Cluster",
    x = "Cluster",
    y = "Track-Popularity",
    fill = "Cluster"
  )
```

![](song_clustering_files/figure-gfm/unnamed-chunk-49-3.png)<!-- -->

``` r
# Repräsentative Songs je Cluster
```

``` r
pc_variablen <- paste0("PC", 1:anzahl_komponenten)

# Clusterzentren aus dem K-Means-Modell
cluster_zentren <- as.data.frame(kmeans_model$centers)
cluster_zentren$cluster <- 1:nrow(cluster_zentren)

# Clusterzentren an die Songs anhängen
songs_mit_zentren <- df_cluster_final %>%
  mutate(cluster = as.integer(as.character(cluster))) %>%
  left_join(cluster_zentren, by = "cluster", suffix = c("", "_zentrum"))

# Euklidische Distanz jedes Songs zum eigenen Clusterzentrum berechnen
song_scores <- as.matrix(songs_mit_zentren[, pc_variablen])
zentrum_scores <- as.matrix(songs_mit_zentren[, paste0(pc_variablen, "_zentrum")])
songs_mit_zentren$distanz_zum_zentrum <- sqrt(rowSums((song_scores - zentrum_scores)^2))

# Zusatzinformationen ergänzen
track_popularitaet <- df_songs %>%
  select(track_id, track_popularity) %>%
  distinct(track_id, .keep_all = TRUE)

playlist_kontext <- playlist_info %>%
  select(track_id, playlist_genre, playlist_subgenre) %>%
  distinct(track_id, .keep_all = TRUE)

songs_mit_zentren <- songs_mit_zentren %>%
  left_join(track_popularitaet, by = "track_id") %>%
  left_join(playlist_kontext, by = "track_id")

# Je Cluster die drei nächsten Songs zum Zentrum
repraesentative_songs <- songs_mit_zentren %>%
  group_by(cluster) %>%
  arrange(distanz_zum_zentrum, .by_group = TRUE) %>%
  mutate(cluster_rang = row_number()) %>%
  slice_head(n = 3) %>%
  ungroup() %>%
  mutate(distanz_zum_zentrum = round(distanz_zum_zentrum, 3)) %>%
  select(
    cluster, cluster_rang, track_id, track_name, track_artist,
    track_popularity, playlist_count, playlist_genre,
    playlist_subgenre, distanz_zum_zentrum
  )

repraesentative_songs
```

    ## # A tibble: 18 × 10
    ##    cluster cluster_rang track_id        track_name track_artist track_popularity
    ##      <int>        <int> <chr>           <chr>      <chr>                   <int>
    ##  1       1            1 6ksMjdec8b6C45… Crash Int… Steve Aoki                 37
    ##  2       1            2 6hEX91iLDiAN9c… Like a Hu… Basixx                      4
    ##  3       1            3 2ezQ7Qe2itIl6H… Never Let… Kygo                       43
    ##  4       2            1 1D00XtwJIPy2k4… Love Me A… John Newman                 0
    ##  5       2            2 6wic8Jj7oLRmj0… Save You   Richard Dur…               47
    ##  6       2            3 3decfgk2pFkvCz… I'm Yours  Influencers…                0
    ##  7       3            1 6R9MD6OD2EGOTn… Your Mind… Adam Beyer                 50
    ##  8       3            2 0n7Qqb6srcdrfJ… Aquiver    Le Youth                   57
    ##  9       3            3 57hO2DGhBI2Bbq… Ever After dvine                      48
    ## 10       4            1 6QcrReLyoun4xr… Lie        Shallou                    41
    ## 11       4            2 16XhecupmndkdY… Detune     Kaleida                     0
    ## 12       4            3 5QgFvAiE7oGCBL… Hopelessl… Olivia Newt…               28
    ## 13       5            1 3vWtNiug49adde… Stimulated Tyga                        0
    ## 14       5            2 3ZpTL6e7kJq5AK… Meros übe… Sero El Mero               46
    ## 15       5            3 3FmAUR4SPWa3P1… Roxanne -… The Police                 22
    ## 16       6            1 4hrp3GSWf0Jd8I… Arroyito   Fonseca                    36
    ## 17       6            2 1g89JASxN75856… Light      SIRUP                      53
    ## 18       6            3 1MtUq6Wp1eQ8PC… I Took A … Mike Posner                73
    ## # ℹ 4 more variables: playlist_count <int>, playlist_genre <chr>,
    ## #   playlist_subgenre <chr>, distanz_zum_zentrum <dbl>

``` r
# Benennung und strategische Ableitung
```

``` r
# Auf Grundlage der Audio-Profile, der Genre- und Subgenre-Verteilungen,
# der durchschnittlichen Track-Popularity sowie der repräsentativen Songs
# wurden die sechs Cluster als musikalische Archetypen interpretiert und benannt.

cluster_namen <- data.frame(
  cluster = 1:6,
  archetyp = c(
    "Energetic Mixed Genre & Live-Feeling",
    "High-Energy Rock/EDM Crossover",
    "Instrumental EDM & Club Sounds",
    "Ruhige Soul-, R&B- und Alternative-Sounds",
    "Urban Rap & Hip-Hop",
    "Feel-Good Latin, Pop & R&B"
  ),
  kernmerkmale = c(
    "Hohe Energy, höchster Liveness-Wert, gemischte Genres",
    "Höchste Energy und Loudness, EDM/Rock/Pop",
    "Sehr hohe Instrumentalness, niedrige Acousticness, EDM",
    "Niedrigste Energy/Loudness, höchste Acousticness, Soul/R&B",
    "Höchste Speechiness, starker Rap-Anteil, höchste Popularität",
    "Höchste Danceability und Valence, Latin/Pop/R&B"
  ),
  strategie = c(
    "Dynamische Mixed-Genre-Playlists (Hype, Festival, Workout)",
    "Training-, Motivations-, Party- und High-Energy-Playlists",
    "Elektronische Club-, Fokus-, Workout- und Discovery-Playlists",
    "Chill-, Late-Night-, Soulful-, Acoustic- und Relaxed-Playlists",
    "Rap-, Hip-Hop- und Urban-Playlists, Mainstream-Einstieg",
    "Sommer-, Latin-Pop-, Gute-Laune- und Pre-Party-Playlists"
  )
)

cluster_namen
```

    ##   cluster                                  archetyp
    ## 1       1      Energetic Mixed Genre & Live-Feeling
    ## 2       2            High-Energy Rock/EDM Crossover
    ## 3       3            Instrumental EDM & Club Sounds
    ## 4       4 Ruhige Soul-, R&B- und Alternative-Sounds
    ## 5       5                       Urban Rap & Hip-Hop
    ## 6       6                Feel-Good Latin, Pop & R&B
    ##                                                   kernmerkmale
    ## 1        Hohe Energy, höchster Liveness-Wert, gemischte Genres
    ## 2                    Höchste Energy und Loudness, EDM/Rock/Pop
    ## 3       Sehr hohe Instrumentalness, niedrige Acousticness, EDM
    ## 4   Niedrigste Energy/Loudness, höchste Acousticness, Soul/R&B
    ## 5 Höchste Speechiness, starker Rap-Anteil, höchste Popularität
    ## 6              Höchste Danceability und Valence, Latin/Pop/R&B
    ##                                                        strategie
    ## 1     Dynamische Mixed-Genre-Playlists (Hype, Festival, Workout)
    ## 2      Training-, Motivations-, Party- und High-Energy-Playlists
    ## 3  Elektronische Club-, Fokus-, Workout- und Discovery-Playlists
    ## 4 Chill-, Late-Night-, Soulful-, Acoustic- und Relaxed-Playlists
    ## 5        Rap-, Hip-Hop- und Urban-Playlists, Mainstream-Einstieg
    ## 6       Sommer-, Latin-Pop-, Gute-Laune- und Pre-Party-Playlists

``` r
# Cluster-Namen in die finale Tabelle integrieren
df_cluster_final <- df_cluster_final %>%
  mutate(cluster_int = as.integer(as.character(cluster))) %>%
  left_join(cluster_namen %>% select(cluster, archetyp),
            by = c("cluster_int" = "cluster")) %>%
  select(-cluster_int)

# Übersicht der finalen Clusterlösung mit Archetyp-Namen
df_cluster_final %>%
  count(cluster, archetyp)
```

    ##   cluster                                  archetyp    n
    ## 1       1      Energetic Mixed Genre & Live-Feeling 2197
    ## 2       2            High-Energy Rock/EDM Crossover 7109
    ## 3       3            Instrumental EDM & Club Sounds 2268
    ## 4       4 Ruhige Soul-, R&B- und Alternative-Sounds 4259
    ## 5       5                       Urban Rap & Hip-Hop 3250
    ## 6       6                Feel-Good Latin, Pop & R&B 9273

``` r
# Visualisierung der Clusterlösung mit Archetyp-Namen
ggplot(df_cluster_final, aes(x = PC1, y = PC2, color = archetyp)) +
  geom_point(alpha = 0.3, size = 1) +
  theme_minimal() +
  labs(
    title = "Clusterlösung mit Archetyp-Benennung",
    x = "PC1", y = "PC2", color = "Archetyp"
  ) +
  theme(legend.position = "bottom",
        legend.text = element_text(size = 7)) +
  guides(color = guide_legend(nrow = 3))
```

![](song_clustering_files/figure-gfm/unnamed-chunk-53-1.png)<!-- -->

``` r
cat("\n=== Analyse abgeschlossen ===\n")
```

    ## 
    ## === Analyse abgeschlossen ===

``` r
cat("Explorative Analyse der Audio-Struktur\n")
```

    ## Explorative Analyse der Audio-Struktur

``` r
cat("Datenaufbereitung und Deduplikation\n")
```

    ## Datenaufbereitung und Deduplikation

``` r
cat("Dimensionsreduktion (PCA mit Screeplot)\n")
```

    ## Dimensionsreduktion (PCA mit Screeplot)

``` r
cat("Clusteranalyse (Elbow, Silhouette, Gap-Statistik, k-Means)\n")
```

    ## Clusteranalyse (Elbow, Silhouette, Gap-Statistik, k-Means)

``` r
cat("Profilierung und strategische Interpretation\n")
```

    ## Profilierung und strategische Interpretation
