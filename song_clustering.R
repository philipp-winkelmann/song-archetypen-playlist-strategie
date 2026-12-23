# ============================================================================
# Song-Archetypen für Playlist- und Katalogstrategie (soundFHlow)
# Fallstudie Unsupervised Machine Learning im Modul Advanced Data Science,
# FH Münster (2026)
# ============================================================================

library(tidyverse)
library(psych)
library(cluster)
library(plotly)

# ============================================================================
# Explorative Analyse der Audio-Struktur
# ============================================================================

# Daten einlesen
df_songs <- read.csv("soundfhlow_songs.csv")

# ---------------------------
# Überblick über die Rohdatenstruktur
# ---------------------------
dim(df_songs)
names(df_songs)
str(df_songs)
summary(df_songs)

# ---------------------------
# 1) Eindeutige Songs / Redundanzen
# ---------------------------

# Anzahl eindeutiger Songs
n_eindeutige_songs <- n_distinct(df_songs$track_id)
n_eindeutige_songs

# Häufigkeit der track_id
track_id_haeufigkeit <- df_songs %>%
  count(track_id, sort = TRUE)
count(track_id_haeufigkeit)

# Anzahl der track_ids, die mehrfach vorkommen
anzahl_mehrfache_track_ids <- track_id_haeufigkeit %>%
  filter(n > 1) %>%
  nrow()
anzahl_mehrfache_track_ids

# Anzahl redundanter Einträge
anzahl_redundanter_eintraege <- nrow(df_songs) - n_eindeutige_songs
anzahl_redundanter_eintraege

# Eine beispielhafte track_id auswählen, die mehrfach vorkommt
beispiel_track_id <- df_songs %>%
  count(track_id) %>%
  filter(n > 1) %>%
  slice(1)
beispiel_track_id

# Alle Zeilen zu dieser mehrfach vorkommenden track_id anzeigen
df_songs %>%
  filter(track_id == beispiel_track_id$track_id) %>%
  select(track_id, track_name, playlist_id, playlist_name)

# Das Ergebnis verdeutlicht, dass ein Song mit derselben track_id
# in mehreren unterschiedlichen Playlists enthalten sein kann.
# Die Dubletten sind daher playlistbedingt und keine Datenfehler.

# ---------------------------
# Deduplizierung auf Song-Ebene
# ---------------------------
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
cat("Nach Deduplikation:", nrow(df_songs_eindeutig), "eindeutige Songs\n")

df_songs_eindeutig %>%
  count(track_id) %>%
  filter(n > 1)

# ---------------------------
# 2) Relevante Audio-Variablen auswählen
# ---------------------------
audio_vars <- c(
  "danceability", "energy", "loudness", "speechiness",
  "acousticness", "instrumentalness", "liveness",
  "valence", "tempo", "duration_ms"
)

df_audio <- df_songs_eindeutig %>%
  select(all_of(audio_vars))

# ---------------------------
# 3) Deskriptive Analyse
# ---------------------------

summary(df_audio)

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

# ---------------------------
# 4) Boxplots / potenzielle Ausreißer
# ---------------------------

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

# ---------------------------
# 5) Verteilungen
# ---------------------------

ggplot(df_audio_long, aes(x = wert)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "white", alpha = 0.8) +
  facet_wrap(~ merkmal, scales = "free") +
  theme_minimal() +
  labs(
    title = "Verteilungen der Audio-Merkmale",
    x = "Wert",
    y = "Häufigkeit"
  )

# ---------------------------
# 6) Korrelationen
# ---------------------------

# Prüfen, ob NA-Werte vorhanden sind
cat("Anzahl fehlender Werte:", sum(is.na(df_audio)), "\n")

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

# ---------------------------
# 7) Erste Visualisierung zweier Merkmale
# ---------------------------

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
round(colMeans(df_model_scaled %>% select(-track_id)), 4)
cat("\nStandardabweichungen nach Standardisierung:\n")
round(sapply(df_model_scaled %>% select(-track_id), sd), 4)

# ============================================================================
# Dimensionsreduktion: Hauptkomponentenanalyse (PCA)
# ============================================================================

# ---------------------------
# PCA durchführen
# ---------------------------
# Die PCA wird auf den standardisierten Audio-Merkmalen durchgeführt.
df_pca_input <- df_model_scaled %>%
  select(-track_id)

pca_model <- prcomp(df_pca_input, center = FALSE, scale. = FALSE)

summary(pca_model)

# ---------------------------
# Eigenwerte und Screeplot
# ---------------------------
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

# Festlegung der Komponentenanzahl
# Der Screeplot zeigt ab PC7 nur noch marginale Varianzgewinne.
# Wir wählen 6 Komponenten als Kompromiss zwischen Informationserhalt
# und Dimensionsreduktion.
anzahl_komponenten <- 6

cat("Gewählte Anzahl Komponenten:", anzahl_komponenten, "\n")
cat("Erklärte Gesamtvarianz:",
    round(kumulierte_varianz[anzahl_komponenten] * 100, 2), "%\n")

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

# ---------------------------
# PCA-Scores speichern
# ---------------------------
pca_scores <- as.data.frame(pca_model$x[, 1:anzahl_komponenten])

df_pca_scores <- df_model %>%
  select(track_id, track_name, track_artist, playlist_count) %>%
  bind_cols(pca_scores)

# ---------------------------
# Ladungen und Interpretation der Komponenten
# ---------------------------
pca_loadings <- as.data.frame(pca_model$rotation[, 1:anzahl_komponenten])
pca_loadings$Variable <- rownames(pca_loadings)
rownames(pca_loadings) <- NULL
pca_loadings <- pca_loadings %>%
  select(Variable, everything())

pca_loadings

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

# ---------------------------
# Songs mit hohen und niedrigen Scores je Hauptkomponente
# ---------------------------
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

# ============================================================================
# Clusteranalyse
# ============================================================================

# PCA-Scores als Grundlage für die Clusteranalyse
df_cluster_input <- df_pca_scores %>%
  select(PC1:PC6)

summary(df_cluster_input)

# ---------------------------
# Elbow-Methode: WSS für verschiedene Clusteranzahlen
# ---------------------------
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

# ---------------------------
# Silhouette-Kriterium für k = 2 bis 10
# ---------------------------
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

# Die Silhouette-Werte liegen insgesamt auf einem moderaten Niveau.
# Dies ist bei kontinuierlichen Musikmerkmalen erwartbar, da Songs häufig
# fließende Übergänge zwischen verschiedenen Stilrichtungen aufweisen.
# Obwohl die höchste Silhouette bei k = 2 erreicht wird, wurde diese Lösung
# verworfen, da sie inhaltlich zu grob ist.
# k = 6 wird gewählt, da hier ein sinnvoller Kompromiss zwischen
# Clusterqualität und Interpretierbarkeit besteht.

# ---------------------------
# Gap-Statistik (ergänzende Validierung)
# ---------------------------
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

# ---------------------------
# Finale Clusterlösung mit k = 6
# ---------------------------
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

# ---------------------------
# Silhouette-Plot für die finale Lösung (k = 6)
# ---------------------------
# Der Silhouette-Plot zeigt für jeden einzelnen Song, wie gut er
# zu seinem zugewiesenen Cluster passt. Positive Werte bedeuten eine
# gute Zuordnung, negative Werte deuten auf eine mögliche Fehlzuordnung hin.

sil_final <- silhouette(kmeans_model$cluster, distanz_matrix)
cat("\nDurchschnittlicher Silhouette-Wert (k=6):",
    round(mean(sil_final[, 3]), 4), "\n")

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

# Silhouette-Plot
plot(sil_final, col = 1:anzahl_cluster, border = NA,
     main = "Silhouette-Plot der finalen Clusterlösung (k = 6)")

# ---------------------------
# Durchschnittliche PCA-Scores je Cluster
# ---------------------------
cluster_profile_pca <- df_cluster_final %>%
  group_by(cluster) %>%
  summarise(across(PC1:PC6, mean))

cluster_profile_pca

# ---------------------------
# 2D-Visualisierungen der Clusterlösung
# ---------------------------

# PC1 vs. PC2: Standardplot, da PC1 und PC2 den größten Varianzanteil erklären
ggplot(df_cluster_final, aes(x = PC1, y = PC2, color = cluster)) +
  geom_point(alpha = 0.4, size = 1) +
  theme_minimal() +
  labs(
    title = "Clusterlösung: PC1 vs. PC2",
    x = "PC1", y = "PC2", color = "Cluster"
  )

# PC1 vs. PC3
ggplot(df_cluster_final, aes(x = PC1, y = PC3, color = cluster)) +
  geom_point(alpha = 0.4, size = 1) +
  theme_minimal() +
  labs(title = "Clusterlösung: PC1 vs. PC3", x = "PC1", y = "PC3", color = "Cluster")

# PC4 vs. PC5
ggplot(df_cluster_final, aes(x = PC4, y = PC5, color = cluster)) +
  geom_point(alpha = 0.4, size = 1) +
  theme_minimal() +
  labs(title = "Clusterlösung: PC4 vs. PC5", x = "PC4", y = "PC5", color = "Cluster")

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

# ---------------------------
# Profilierung über Audio-Merkmale
# ---------------------------

# Clusterlabels an den Modelldatensatz anhängen
df_model_cluster <- df_model %>%
  mutate(cluster = as.factor(kmeans_model$cluster))

df_model_cluster %>% count(cluster)

# Cluster-Mittelwerte der Audio-Merkmale berechnen
cluster_profile_audio <- df_model_cluster %>%
  select(cluster, all_of(modell_vars)) %>%
  group_by(cluster) %>%
  summarise(across(everything(), ~ mean(.x, na.rm = TRUE)))

cluster_profile_audio

# ---------------------------
# Heatmap der z-standardisierten Cluster-Profile
# ---------------------------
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

# ---------------------------
# Profilierung über Kontextvariablen
# ---------------------------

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

ggplot(popularitaet_cluster, aes(x = cluster, y = track_popularity, fill = cluster)) +
  geom_boxplot(alpha = 0.7) +
  theme_minimal() +
  labs(
    title = "Track-Popularity je Cluster",
    x = "Cluster",
    y = "Track-Popularity",
    fill = "Cluster"
  )

# ---------------------------
# Repräsentative Songs je Cluster
# ---------------------------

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

# ---------------------------
# Benennung und strategische Ableitung
# ---------------------------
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

# Cluster-Namen in die finale Tabelle integrieren
df_cluster_final <- df_cluster_final %>%
  mutate(cluster_int = as.integer(as.character(cluster))) %>%
  left_join(cluster_namen %>% select(cluster, archetyp),
            by = c("cluster_int" = "cluster")) %>%
  select(-cluster_int)

# Übersicht der finalen Clusterlösung mit Archetyp-Namen
df_cluster_final %>%
  count(cluster, archetyp)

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

cat("\n=== Analyse abgeschlossen ===\n")
cat("Explorative Analyse der Audio-Struktur\n")
cat("Datenaufbereitung und Deduplikation\n")
cat("Dimensionsreduktion (PCA mit Screeplot)\n")
cat("Clusteranalyse (Elbow, Silhouette, Gap-Statistik, k-Means)\n")
cat("Profilierung und strategische Interpretation\n")
