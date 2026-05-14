install.packages("plotly")
library(tidyverse)
library(plotly)

data <- read_csv("/Users/sevvalasi/Desktop/datavisualization/data_clean.csv")

data_s2 <- read_csv("/Users/sevvalasi/Desktop/datavisualization/dataset.csv") %>%
  filter(!is.na(track_name), !is.na(artists)) %>%
  filter(popularity > 0) %>%
  filter(track_genre %in% c("pop", "rock", "hip-hop", "edm", "classical"))


# ── PLOT 1: Energy vs Loudness (geom_point) ─────────────────
# Q1: Is there a positive relationship between energy and loudness?

p1 <- ggplot(data %>% sample_n(5000),
             aes(x = energy, y = loudness, color = popularity)) +
  geom_point(alpha = 0.5, size = 1.2) +
  scale_color_gradient(low = "#d3d3d3", high = "#1DB954", name = "Popularity") +
  labs(
    title = "Relationship Between Energy and Loudness",
    subtitle = "Colors represent the popularity score of each track",
    x = "Energy",
    y = "Loudness (dB)",
    caption = "Source: Spotify Tracks Dataset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5)
  )

p1
ggplotly(p1)


# ── PLOT 2: Genre Danceability (geom_boxplot) ───────────────
# Q2: How is danceability distributed across 5 music genres?

p2 <- ggplot(data_s2, aes(x = reorder(track_genre, danceability, median),
                          y = danceability, fill = track_genre)) +
  geom_boxplot(alpha = 0.8, outlier.size = 0.8, outlier.alpha = 0.4) +
  scale_fill_manual(values = c(
    "classical" = "#A8D8EA",
    "rock"      = "#FF6B6B",
    "pop"       = "#FFD93D",
    "edm"       = "#C77DFF",
    "hip-hop"   = "#1DB954"
  )) +
  scale_x_discrete(labels = c(
    "classical" = "Classical",
    "rock"      = "Rock",
    "pop"       = "Pop",
    "edm"       = "EDM",
    "hip-hop"   = "Hip-Hop"
  )) +
  labs(
    title = "Danceability Distribution by Music Genre",
    subtitle = "Boxes show median and interquartile range",
    x = "Genre",
    y = "Danceability",
    caption = "Source: Spotify Tracks Dataset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title    = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    legend.position = "none"
  )

p2
ggplotly(p2)


# ── PLOT 3: Explicit vs Popularity by Genre (geom_col + facet_wrap) ──
# Q3: Do explicit tracks have higher popularity across different genres?

p3 <- data_s2 %>%
  mutate(explicit_label = if_else(explicit, "Explicit", "Clean")) %>%
  group_by(track_genre, explicit_label) %>%
  summarise(avg_popularity = mean(popularity), .groups = "drop") %>%
  ggplot(aes(x = explicit_label, y = avg_popularity, fill = explicit_label)) +
  geom_col(width = 0.6, alpha = 0.9) +
  facet_wrap(~track_genre, ncol = 5,
             labeller = as_labeller(c(
               "classical" = "Classical",
               "rock"      = "Rock",
               "pop"       = "Pop",
               "edm"       = "EDM",
               "hip-hop"   = "Hip-Hop"
             ))) +
  scale_fill_manual(values = c("Explicit" = "#6C63FF", "Clean" = "#43BFA8")) +
  labs(
    title = "Average Popularity of Explicit vs Clean Tracks by Genre",
    subtitle = "Each panel shows one genre",
    x = "Track Type",
    y = "Average Popularity",
    fill = "Track Type",
    caption = "Source: Spotify Tracks Dataset"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title      = element_text(face = "bold", hjust = 0.5, size = 14),
    plot.subtitle   = element_text(hjust = 0.5, color = "gray50"),
    plot.caption    = element_text(color = "gray60"),
    strip.text      = element_text(face = "bold", size = 11),
    axis.text.x     = element_text(size = 9),
    panel.grid.major.x = element_blank(),
    legend.position = "bottom"
  )

p3
ggplotly(p3)


# ── PLOT 4: Acousticness Density (geom_density + facet_wrap) ─
# Q4: How does popularity differ between organic and electronic tracks?
p4 <- data %>%
  filter(!is.na(akustik_grup), akustik_grup != "Orta") %>%
  mutate(acoustic_group = if_else(akustik_grup == "Organik", "Organic", "Electronic")) %>%
  ggplot(aes(x = popularity, fill = acoustic_group, color = acoustic_group)) +
  geom_density(alpha = 0.4, linewidth = 1) +
  scale_fill_manual(values = c("Organic" = "#8B6914", "Electronic" = "#1565C0")) +
  scale_color_manual(values = c("Organic" = "#8B6914", "Electronic" = "#1565C0")) +
  labs(
    title = "Popularity Distribution",
    subtitle = "Acousticness > 0.7 = Organic  |  < 0.3 = Electronic",
    x = "Popularity", y = "Density",
    fill = "Group", color = "Group"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5))
p4b <- data %>%
  filter(!is.na(akustik_grup), akustik_grup != "Orta") %>%
  mutate(acoustic_group = if_else(akustik_grup == "Organik", "Organic", "Electronic")) %>%
  group_by(track_genre, acoustic_group) %>%
  summarise(avg_popularity = mean(popularity), .groups = "drop") %>%
  group_by(track_genre) %>%
  filter(n() == 2) %>%
  ungroup() %>%
  group_by(track_genre) %>%
  mutate(total_avg = mean(avg_popularity)) %>%
  ungroup() %>%
  slice_max(total_avg, n = 30) %>%   # en popüler 15 tür (her türden 2 satır var)
  ggplot(aes(x = reorder(track_genre, avg_popularity),
             y = avg_popularity,
             fill = acoustic_group)) +
  geom_col(position = "dodge", alpha = 0.9, width = 0.7) +
  scale_fill_manual(values = c("Organic" = "#8B6914", "Electronic" = "#1565C0")) +
  coord_flip() +
  labs(
    title = "Avg Popularity by Genre",
    subtitle = "Organic vs Electronic per genre",
    x = "Genre", y = "Average Popularity",
    fill = "Group"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5, color = "gray50"))

subplot(
  ggplotly(p4) %>% layout(showlegend = TRUE),
  ggplotly(p4b) %>% layout(showlegend = FALSE),  # legend sadece solda
  nrows = 1,
  shareY = FALSE,
  titleX = TRUE,
  titleY = TRUE
)
# ── PLOT 5: Duration vs Tempo (geom_point + facet_wrap) ─────
# Q5: Do tracks cluster around a specific duration and tempo range?

p5 <- data %>%
  sample_n(5000) %>%
  mutate(tempo_group = case_when(
    tempo < 90                ~ "Slow (< 90 BPM)",
    tempo >= 90 & tempo < 140 ~ "Medium (90-140 BPM)",
    tempo >= 140              ~ "Fast (> 140 BPM)"
  ),
  tempo_group = factor(tempo_group,
                       levels = c("Slow (< 90 BPM)",
                                  "Medium (90-140 BPM)",
                                  "Fast (> 140 BPM)"))) %>%
  ggplot(aes(x = duration_min, y = tempo, color = tempo_group)) +
  geom_point(alpha = 0.4, size = 1) +
  facet_wrap(~tempo_group) +
  scale_x_continuous(limits = c(1, 8), breaks = seq(1, 8, by = 1)) +
  scale_color_manual(values = c(
    "Slow (< 90 BPM)"    = "#A8D8EA",
    "Medium (90-140 BPM)" = "#1DB954",
    "Fast (> 140 BPM)"   = "#FF6B6B"
  )) +
  labs(
    title = "Track Duration vs Tempo Distribution",
    subtitle = "Faceted by tempo group",
    x = "Duration (minutes)",
    y = "Tempo (BPM)",
    color = "Tempo Group",
    caption = "Source: Spotify Tracks Dataset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    legend.position = "bottom"
  )

p5
ggplotly(p5)