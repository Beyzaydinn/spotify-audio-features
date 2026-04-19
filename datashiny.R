install.packages("shiny")
library(shiny)
library(tidyverse)
library(plotly)

# ── VERİYİ OKU ──────────────────────────────────────────────
data <- read_csv("/Users/sevvalasi/Desktop/datavisualization/data_clean.csv")

data_s2 <- read_csv("/Users/sevvalasi/Desktop/datavisualization/dataset.csv") %>%
  filter(!is.na(track_name), !is.na(artists)) %>%
  filter(popularity > 0) %>%
  filter(track_genre %in% c("pop", "rock", "hip-hop", "edm", "classical"))

# ── UI ──────────────────────────────────────────────────────
ui <- fluidPage(
  titlePanel("Spotify Tracks Dashboard"),
  
  tabsetPanel(
    
    # ── TAB 1: Energy vs Loudness ────────────────────────────
    tabPanel("Energy vs Loudness",
             sidebarLayout(
               sidebarPanel(
                 sliderInput("popularity_range",
                             label = "Popularity Range:",
                             min = 1, max = 100,
                             value = c(1, 100)),
                 sliderInput("sample_size",
                             label = "Number of Tracks:",
                             min = 500, max = 5000,
                             value = 2000, step = 500)
               ),
               mainPanel(
                 plotlyOutput("plot1")
               )
             )
    ),
    
    # ── TAB 2: Danceability by Genre ─────────────────────────
    tabPanel("Danceability by Genre",
             sidebarLayout(
               sidebarPanel(
                 checkboxGroupInput("selected_genres",
                                    label = "Select Genres:",
                                    choices = c("Classical" = "classical",
                                                "Rock"      = "rock",
                                                "Pop"       = "pop",
                                                "EDM"       = "edm",
                                                "Hip-Hop"   = "hip-hop"),
                                    selected = c("classical", "rock", "pop",
                                                 "edm", "hip-hop"))
               ),
               mainPanel(
                 plotlyOutput("plot2")
               )
             )
    ),
    
    # ── TAB 3: Explicit vs Popularity ────────────────────────
    tabPanel("Explicit vs Popularity",
             sidebarLayout(
               sidebarPanel(
                 checkboxGroupInput("selected_genres3",
                                    label = "Select Genres:",
                                    choices = c("Classical" = "classical",
                                                "Rock"      = "rock",
                                                "Pop"       = "pop",
                                                "EDM"       = "edm",
                                                "Hip-Hop"   = "hip-hop"),
                                    selected = c("classical", "rock", "pop",
                                                 "edm", "hip-hop"))
               ),
               mainPanel(
                 plotlyOutput("plot3")
               )
             )
    ),
    
    # ── TAB 4: Acousticness Density ──────────────────────────
    tabPanel("Acousticness Density",
             sidebarLayout(
               sidebarPanel(
                 sliderInput("acousticness_high",
                             label = "Organic threshold (acousticness ≥):",
                             min = 0.5, max = 0.9,
                             value = 0.7, step = 0.05),
                 sliderInput("acousticness_low",
                             label = "Electronic threshold (acousticness ≤):",
                             min = 0.1, max = 0.5,
                             value = 0.3, step = 0.05)
               ),
               mainPanel(
                 plotlyOutput("plot4")
               )
             )
    ),
    
    # ── TAB 5: Duration vs Tempo ─────────────────────────────
    tabPanel("Duration vs Tempo",
             sidebarLayout(
               sidebarPanel(
                 sliderInput("duration_range",
                             label = "Duration Range (minutes):",
                             min = 1, max = 10,
                             value = c(1, 8), step = 0.5),
                 sliderInput("tempo_range",
                             label = "Tempo Range (BPM):",
                             min = 40, max = 220,
                             value = c(40, 220), step = 10)
               ),
               mainPanel(
                 plotlyOutput("plot5")
               )
             )
    )
  )
)

# ── SERVER ──────────────────────────────────────────────────
server <- function(input, output) {
  
  # Plot 1
  output$plot1 <- renderPlotly({
    filtered <- data %>%
      filter(popularity >= input$popularity_range[1],
             popularity <= input$popularity_range[2]) %>%
      sample_n(min(input$sample_size, n()))
    
    p <- ggplot(filtered, aes(x = energy, y = loudness, color = popularity)) +
      geom_point(alpha = 0.5, size = 1.2) +
      scale_color_gradient(low = "#d3d3d3", high = "#1DB954", name = "Popularity") +
      labs(title = "Relationship Between Energy and Loudness",
           x = "Energy", y = "Loudness (dB)") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # Plot 2
  output$plot2 <- renderPlotly({
    filtered <- data_s2 %>%
      filter(track_genre %in% input$selected_genres)
    
    p <- ggplot(filtered,
                aes(x = reorder(track_genre, danceability, median),
                    y = danceability, fill = track_genre)) +
      geom_boxplot(alpha = 0.8, outlier.size = 0.8) +
      scale_fill_manual(values = c(
        "classical" = "#A8D8EA", "rock" = "#FF6B6B",
        "pop" = "#FFD93D", "edm" = "#C77DFF", "hip-hop" = "#1DB954")) +
      labs(title = "Danceability Distribution by Genre",
           x = "Genre", y = "Danceability") +
      theme_minimal() +
      theme(legend.position = "none")
    
    ggplotly(p)
  })
  
  # Plot 3
  output$plot3 <- renderPlotly({
    filtered <- data_s2 %>%
      filter(track_genre %in% input$selected_genres3) %>%
      mutate(explicit_label = if_else(explicit, "Explicit", "Clean")) %>%
      group_by(track_genre, explicit_label) %>%
      summarise(avg_popularity = mean(popularity), .groups = "drop")
    
    p <- ggplot(filtered,
                aes(x = explicit_label, y = avg_popularity, fill = explicit_label)) +
      geom_col(width = 0.6, alpha = 0.9) +
      facet_wrap(~track_genre, ncol = 5) +
      scale_fill_manual(values = c("Explicit" = "#6C63FF", "Clean" = "#43BFA8")) +
      labs(title = "Average Popularity: Explicit vs Clean by Genre",
           x = "Track Type", y = "Average Popularity", fill = "Track Type") +
      theme_minimal() +
      theme(legend.position = "bottom")
    
    ggplotly(p)
  })
  
  # Plot 4
  output$plot4 <- renderPlotly({
    filtered <- data %>%
      filter(!is.na(akustik_grup)) %>%
      mutate(acoustic_group = case_when(
        acousticness >= input$acousticness_high ~ "Organic",
        acousticness <= input$acousticness_low  ~ "Electronic",
        TRUE ~ NA_character_
      )) %>%
      filter(!is.na(acoustic_group))
    
    p <- ggplot(filtered,
                aes(x = popularity, fill = acoustic_group, color = acoustic_group)) +
      geom_density(alpha = 0.4, linewidth = 1) +
      scale_fill_manual(values  = c("Organic" = "#8B6914", "Electronic" = "#1565C0")) +
      scale_color_manual(values = c("Organic" = "#8B6914", "Electronic" = "#1565C0")) +
      labs(title = "Popularity Density: Organic vs Electronic",
           x = "Popularity", y = "Density",
           fill = "Group", color = "Group") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # Plot 5
  output$plot5 <- renderPlotly({
    filtered <- data %>%
      filter(duration_min >= input$duration_range[1],
             duration_min <= input$duration_range[2],
             tempo >= input$tempo_range[1],
             tempo <= input$tempo_range[2]) %>%
      sample_n(min(3000, n())) %>%
      mutate(tempo_group = case_when(
        tempo < 90                ~ "Slow (< 90 BPM)",
        tempo >= 90 & tempo < 140 ~ "Medium (90-140 BPM)",
        tempo >= 140              ~ "Fast (> 140 BPM)"
      ),
      tempo_group = factor(tempo_group,
                           levels = c("Slow (< 90 BPM)",
                                      "Medium (90-140 BPM)",
                                      "Fast (> 140 BPM)")))
    
    p <- ggplot(filtered, aes(x = duration_min, y = tempo, color = tempo_group)) +
      geom_point(alpha = 0.4, size = 1) +
      facet_wrap(~tempo_group) +
      scale_color_manual(values = c(
        "Slow (< 90 BPM)"     = "#A8D8EA",
        "Medium (90-140 BPM)" = "#1DB954",
        "Fast (> 140 BPM)"    = "#FF6B6B")) +
      labs(title = "Track Duration vs Tempo Distribution",
           x = "Duration (minutes)", y = "Tempo (BPM)", color = "Tempo Group") +
      theme_minimal() +
      theme(legend.position = "right")
    
    ggplotly(p)
  })
}

# ── UYGULAMAYI ÇALIŞTIR ─────────────────────────────────────
shinyApp(ui = ui, server = server)