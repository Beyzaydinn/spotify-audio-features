# ── PAKETLER ────────────────────────────────────────────────
# install.packages(c("shiny", "shinydashboard", "tidyverse", "plotly"))
library(shiny)
library(shinydashboard)
library(tidyverse)
library(plotly)

# ── VERİYİ OKU ──────────────────────────────────────────────
data <- read_csv("C:/Users/Useres/Desktop/spotify-audio-features/data_clean.csv")

data_s2 <- read_csv("C:/Users/Useres/Desktop/spotify-audio-features/dataset.csv") %>%
  filter(!is.na(track_name), !is.na(artists)) %>%
  filter(popularity > 0) %>%
  filter(track_genre %in% c("pop", "rock", "hip-hop", "edm", "classical"))

# ── ÖZET İSTATİSTİKLER ──────────────────────────────────────
total_tracks  <- nrow(data)
total_genres  <- n_distinct(data$track_genre)
avg_pop       <- round(mean(data$popularity), 1)
avg_tempo     <- round(mean(data$tempo), 1)

# ── UI ──────────────────────────────────────────────────────
ui <- dashboardPage(
  skin = "black",
  
  # ── HEADER ────────────────────────────────────────────────
  dashboardHeader(
    title = tags$span(
      tags$img(src = "https://upload.wikimedia.org/wikipedia/commons/thumb/1/19/Spotify_logo_without_text.svg/168px-Spotify_logo_without_text.svg.png",
               height = "28px", style = "margin-right:8px; vertical-align:middle;"),
      "Spotify Tracks Dashboard"
    ),
    titleWidth = 320
  ),
  
  # ── SIDEBAR ───────────────────────────────────────────────
  dashboardSidebar(
    width = 220,
    tags$style(HTML("
      .skin-black .main-sidebar { background-color: #121212; }
      .skin-black .sidebar a    { color: #b3b3b3 !important; }
      .skin-black .sidebar .active a { color: #1DB954 !important; border-left: 3px solid #1DB954; }
    ")),
    sidebarMenu(id = "tabs",
                menuItem("Overview",              tabName = "overview",   icon = icon("chart-bar")),
                menuItem("Energy vs Loudness",    tabName = "tab1",       icon = icon("bolt")),
                menuItem("Danceability by Genre", tabName = "tab2",       icon = icon("music")),
                menuItem("Explicit vs Popularity",tabName = "tab3",       icon = icon("fire")),
                menuItem("Acousticness",          tabName = "tab4",       icon = icon("wave-square")),
                menuItem("Duration vs Tempo",     tabName = "tab5",       icon = icon("clock"))
    )
  ),
  
  # ── BODY ──────────────────────────────────────────────────
  dashboardBody(
    tags$head(tags$style(HTML("
      body, .content-wrapper, .right-side { background-color: #181818; color: #e0e0e0; }
      .box { background-color: #282828; border: none; border-radius: 10px; }
      .box-header { color: #1DB954 !important; }
      .box-title  { font-size: 15px; font-weight: 600; }
      .nav-tabs-custom > .nav-tabs > li.active { border-top-color: #1DB954; }
      .small-box {
        border-radius: 10px;
        transition: transform 0.2s ease, box-shadow 0.2s ease;
        cursor: default;
      }
      .small-box:hover {
        transform: scale(1.06);
        box-shadow: 0 10px 28px rgba(0,0,0,0.45);
        z-index: 10;
      }
      .small-box h3 { font-size: 28px; }
      .research-question {
        background: #282828;
        border-left: 4px solid #1DB954;
        padding: 10px 15px;
        border-radius: 6px;
        margin-bottom: 15px;
        color: #b3b3b3;
        font-size: 13px;
      }
      .research-question strong { color: #1DB954; }

      /* ── Dinamik Q Kartları ── */
      .q-cards-grid {
        display: grid;
        grid-template-columns: repeat(auto-fit, minmax(260px, 1fr));
        gap: 16px;
        margin-top: 8px;
      }
      .q-card {
        background: linear-gradient(135deg, #1e1e1e 0%, #2a2a2a 100%);
        border: 1px solid #333;
        border-radius: 12px;
        padding: 18px 20px;
        cursor: pointer;
        transition: all 0.25s ease;
        position: relative;
        overflow: hidden;
      }
      .q-card::before {
        content: '';
        position: absolute;
        top: 0; left: 0;
        width: 4px; height: 100%;
        background: #1DB954;
        border-radius: 12px 0 0 12px;
        transition: width 0.25s ease;
      }
      .q-card:hover {
        border-color: #1DB954;
        transform: translateY(-3px);
        box-shadow: 0 8px 24px rgba(29,185,84,0.18);
        background: linear-gradient(135deg, #1a2e1f 0%, #1e3322 100%);
      }
      .q-card:hover::before { width: 6px; }
      .q-card-header {
        display: flex;
        align-items: center;
        gap: 10px;
        margin-bottom: 10px;
      }
      .q-badge {
        background: #1DB954;
        color: #000;
        font-size: 11px;
        font-weight: 700;
        padding: 3px 9px;
        border-radius: 20px;
        letter-spacing: 0.5px;
        flex-shrink: 0;
      }
      .q-icon {
        font-size: 18px;
        margin-left: auto;
        opacity: 0.6;
      }
      .q-text {
        color: #c8c8c8;
        font-size: 13px;
        line-height: 1.55;
        margin-bottom: 14px;
      }
      .q-footer {
        display: flex;
        align-items: center;
        justify-content: space-between;
      }
      .q-tag {
        font-size: 10px;
        color: #1DB954;
        background: rgba(29,185,84,0.12);
        padding: 3px 8px;
        border-radius: 10px;
        letter-spacing: 0.3px;
      }
      .q-arrow {
        color: #1DB954;
        font-size: 16px;
        opacity: 0;
        transition: opacity 0.2s, transform 0.2s;
        transform: translateX(-6px);
      }
      .q-card:hover .q-arrow {
        opacity: 1;
        transform: translateX(0);
      }

      h4.section-title {
        color: #1DB954;
        font-size: 14px;
        text-transform: uppercase;
        letter-spacing: 1px;
        margin-bottom: 12px;
      }
      .irs--shiny .irs-bar       { background: #1DB954; border-color: #1DB954; }
      .irs--shiny .irs-handle    { background: #1DB954; border-color: #1DB954; }
      .irs--shiny .irs-from,
      .irs--shiny .irs-to,
      .irs--shiny .irs-single    { background: #1DB954; }
      .checkbox input[type=checkbox]:checked + span:before { color: #1DB954; }
    "))),
    
    tabItems(
      
      # ── OVERVIEW ──────────────────────────────────────────
      tabItem(tabName = "overview",
              fluidRow(
                valueBox(format(total_tracks, big.mark = ","), "Total Tracks",
                         icon = icon("music"),      color = "green",  width = 3),
                valueBox(total_genres,              "Unique Genres",
                         icon = icon("list"),       color = "purple", width = 3),
                valueBox(avg_pop,                   "Avg Popularity",
                         icon = icon("star"),       color = "yellow", width = 3),
                valueBox(paste0(avg_tempo, " BPM"), "Avg Tempo",
                         icon = icon("drum"),       color = "blue",   width = 3)
              ),
              fluidRow(
                box(width = 12, title = "About this Dashboard",
                    tags$p(style = "color:#b3b3b3; font-size:14px; line-height:1.8;",
                           "This dashboard explores ", tags$strong(style="color:#1DB954;", "79,647 Spotify tracks"),
                           " across 114 genres. Five research questions are examined through interactive visualizations.",
                           " Use the sidebar to navigate between analyses."
                    ),
                    tags$hr(style = "border-color:#333;"),
                    
                    # JavaScript: kart tıklanınca sidebar menü sekmesine git
                    tags$script(HTML("
                      function goToTab(tabName) {
                        // AdminLTE sidebar menü linkini bul ve tıkla
                        var links = document.querySelectorAll('.sidebar-menu a[data-value]');
                        links.forEach(function(link) {
                          if (link.getAttribute('data-value') === tabName) {
                            link.click();
                          }
                        });
                        // Alternatif: shiny input üzerinden
                        Shiny.setInputValue('nav_to', tabName, {priority: 'event'});
                      }
                    ")),
                    
                    tags$div(class = "q-cards-grid",
                             
                             # Q1
                             tags$div(class = "q-card", onclick = "goToTab('tab1')",
                                      tags$div(class = "q-card-header",
                                               tags$span(class = "q-badge", "Q1")
                                      ),
                                      tags$p(class = "q-text",
                                             "Is there a positive relationship between energy and loudness? Do more popular tracks tend to be louder?"
                                      ),
                                      tags$div(class = "q-footer",
                                               tags$span(class = "q-tag", "Energy · Loudness"),
                                               tags$span(class = "q-arrow", "→")
                                      )
                             ),
                             
                             # Q2
                             tags$div(class = "q-card", onclick = "goToTab('tab2')",
                                      tags$div(class = "q-card-header",
                                               tags$span(class = "q-badge", "Q2")
                                      ),
                                      tags$p(class = "q-text",
                                             "How is danceability distributed across 5 music genres? Which genre has the highest and most consistent danceability?"
                                      ),
                                      tags$div(class = "q-footer",
                                               tags$span(class = "q-tag", "Danceability · Genre"),
                                               tags$span(class = "q-arrow", "→")
                                      )
                             ),
                             
                             # Q3
                             tags$div(class = "q-card", onclick = "goToTab('tab3')",
                                      tags$div(class = "q-card-header",
                                               tags$span(class = "q-badge", "Q3")
                                      ),
                                      tags$p(class = "q-text",
                                             "Do explicit tracks achieve higher popularity scores than clean tracks? Does this effect vary by genre?"
                                      ),
                                      tags$div(class = "q-footer",
                                               tags$span(class = "q-tag", "Explicit · Popularity"),
                                               tags$span(class = "q-arrow", "→")
                                      )
                             ),
                             
                             # Q4
                             tags$div(class = "q-card", onclick = "goToTab('tab4')",
                                      tags$div(class = "q-card-header",
                                               tags$span(class = "q-badge", "Q4")
                                      ),
                                      tags$p(class = "q-text",
                                             "How does popularity differ between organic (high acousticness) and electronic (low acousticness) tracks?"
                                      ),
                                      tags$div(class = "q-footer",
                                               tags$span(class = "q-tag", "Acousticness · Organic"),
                                               tags$span(class = "q-arrow", "→")
                                      )
                             ),
                             
                             # Q5
                             tags$div(class = "q-card", onclick = "goToTab('tab5')",
                                      tags$div(class = "q-card-header",
                                               tags$span(class = "q-badge", "Q5")
                                      ),
                                      tags$p(class = "q-text",
                                             "Do tracks cluster around a specific duration and tempo range? How are tempo groups distributed across different song lengths?"
                                      ),
                                      tags$div(class = "q-footer",
                                               tags$span(class = "q-tag", "Duration · Tempo"),
                                               tags$span(class = "q-arrow", "→")
                                      )
                             )
                    )
                )
              )
      ),
      
      # ── TAB 1: Energy vs Loudness ──────────────────────────
      tabItem(tabName = "tab1",
              tags$div(class = "research-question",
                       tags$strong("Research Question: "),
                       "Is there a positive relationship between energy and loudness? Do more popular tracks tend to be louder and more energetic?"
              ),
              fluidRow(
                box(width = 3, title = "Controls",
                    h4(class = "section-title", "Filters"),
                    sliderInput("popularity_range", "Popularity Range:",
                                min = 1, max = 100, value = c(1, 100)),
                    sliderInput("sample_size", "Number of Tracks:",
                                min = 500, max = 5000, value = 2000, step = 500)
                ),
                box(width = 9, title = "Energy vs Loudness",
                    plotlyOutput("plot1", height = "460px")
                )
              )
      ),
      
      # ── TAB 2: Danceability ────────────────────────────────
      tabItem(tabName = "tab2",
              tags$div(class = "research-question",
                       tags$strong("Research Question: "),
                       "How is danceability distributed across 5 music genres? Which genre has the highest and most consistent danceability?"
              ),
              fluidRow(
                box(width = 3, title = "Controls",
                    h4(class = "section-title", "Select Genres"),
                    checkboxGroupInput("selected_genres", label = NULL,
                                       choices  = c("Classical" = "classical", "Rock" = "rock",
                                                    "Pop" = "pop", "EDM" = "edm", "Hip-Hop" = "hip-hop"),
                                       selected = c("classical","rock","pop","edm","hip-hop"))
                ),
                box(width = 9, title = "Danceability by Genre",
                    plotlyOutput("plot2", height = "460px")
                )
              )
      ),
      
      # ── TAB 3: Explicit vs Popularity ─────────────────────
      tabItem(tabName = "tab3",
              tags$div(class = "research-question",
                       tags$strong("Research Question: "),
                       "Do explicit tracks achieve higher popularity scores than clean tracks? Does this effect vary by genre?"
              ),
              fluidRow(
                box(width = 3, title = "Controls",
                    h4(class = "section-title", "Select Genres"),
                    checkboxGroupInput("selected_genres3", label = NULL,
                                       choices  = c("Classical" = "classical", "Rock" = "rock",
                                                    "Pop" = "pop", "EDM" = "edm", "Hip-Hop" = "hip-hop"),
                                       selected = c("classical","rock","pop","edm","hip-hop"))
                ),
                box(width = 9, title = "Explicit vs Clean Popularity by Genre",
                    plotlyOutput("plot3", height = "460px")
                )
              )
      ),
      
      # ── TAB 4: Acousticness (2 grafik) ────────────────────
      tabItem(tabName = "tab4",
              tags$div(class = "research-question",
                       tags$strong("Research Question: "),
                       "How does popularity differ between organic (high acousticness) and electronic (low acousticness) tracks? Which genres show the strongest contrast?"
              ),
              fluidRow(
                box(width = 3, title = "Controls",
                    h4(class = "section-title", "Thresholds"),
                    sliderInput("acousticness_high", "Organic threshold (acousticness ≥):",
                                min = 0.5, max = 0.9, value = 0.7, step = 0.05),
                    sliderInput("acousticness_low",  "Electronic threshold (acousticness ≤):",
                                min = 0.1, max = 0.5, value = 0.3, step = 0.05),
                    tags$hr(style = "border-color:#444;"),
                    tags$p(style = "color:#888; font-size:12px;",
                           "Left chart shows the overall popularity distribution.",
                           " Right chart shows genre-level averages for the top 15 genres.")
                ),
                box(width = 9, title = "Organic vs Electronic: Distribution & Genre Breakdown",
                    plotlyOutput("plot4_combined", height = "460px")
                )
              )
      ),
      
      # ── TAB 5: Duration vs Tempo ───────────────────────────
      tabItem(tabName = "tab5",
              tags$div(class = "research-question",
                       tags$strong("Research Question: "),
                       "Do tracks cluster around a specific duration and tempo range? How are tempo groups distributed across different song lengths?"
              ),
              fluidRow(
                box(width = 3, title = "Controls",
                    h4(class = "section-title", "Filters"),
                    sliderInput("duration_range", "Duration Range (minutes):",
                                min = 1, max = 10, value = c(1, 8), step = 0.5),
                    sliderInput("tempo_range", "Tempo Range (BPM):",
                                min = 40, max = 220, value = c(40, 220), step = 10)
                ),
                box(width = 9, title = "Duration vs Tempo Distribution",
                    plotlyOutput("plot5", height = "460px")
                )
              )
      )
    )
  )
)

# ── SERVER ──────────────────────────────────────────────────
server <- function(input, output, session) {
  
  # Kart tıklanınca ilgili sekmeye yönlendir
  observeEvent(input$nav_to, {
    updateTabItems(session, "tabs", selected = input$nav_to)
  })
  
  # Plot 1
  output$plot1 <- renderPlotly({
    filtered <- data %>%
      filter(popularity >= input$popularity_range[1],
             popularity <= input$popularity_range[2]) %>%
      sample_n(min(input$sample_size, n()))
    
    p <- ggplot(filtered, aes(x = energy, y = loudness, color = popularity,
                              text = paste0("Track: ", track_name, "<br>Artist: ", artists))) +
      geom_point(alpha = 0.5, size = 1.2) +
      scale_color_gradient(low = "#d3d3d3", high = "#1DB954", name = "Popularity") +
      labs(title = "Relationship Between Energy and Loudness",
           x = "Energy", y = "Loudness (dB)") +
      theme_minimal(base_size = 13) +
      theme(plot.background  = element_rect(fill = "#282828", color = NA),
            panel.background = element_rect(fill = "#282828", color = NA),
            text             = element_text(color = "#e0e0e0"),
            axis.text        = element_text(color = "#b3b3b3"),
            panel.grid       = element_line(color = "#333333"),
            plot.title       = element_text(face = "bold", hjust = 0.5, color = "#ffffff"))
    
    ggplotly(p, tooltip = "text")
  })
  
  # Plot 2
  output$plot2 <- renderPlotly({
    filtered <- data_s2 %>%
      filter(track_genre %in% input$selected_genres)
    
    p <- ggplot(filtered,
                aes(x = reorder(track_genre, danceability, median),
                    y = danceability, fill = track_genre)) +
      geom_boxplot(alpha = 0.8, outlier.size = 0.8, outlier.alpha = 0.4) +
      scale_fill_manual(values = c("classical" = "#A8D8EA", "rock" = "#FF6B6B",
                                   "pop" = "#FFD93D", "edm" = "#C77DFF", "hip-hop" = "#1DB954")) +
      labs(title = "Danceability Distribution by Genre", x = "Genre", y = "Danceability") +
      theme_minimal(base_size = 13) +
      theme(plot.background  = element_rect(fill = "#282828", color = NA),
            panel.background = element_rect(fill = "#282828", color = NA),
            text             = element_text(color = "#e0e0e0"),
            axis.text        = element_text(color = "#b3b3b3"),
            panel.grid       = element_line(color = "#333333"),
            legend.position  = "none",
            plot.title       = element_text(face = "bold", hjust = 0.5, color = "#ffffff"))
    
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
      theme_minimal(base_size = 12) +
      theme(plot.background  = element_rect(fill = "#282828", color = NA),
            panel.background = element_rect(fill = "#282828", color = NA),
            strip.background = element_rect(fill = "#333333", color = NA),
            strip.text       = element_text(color = "#1DB954", face = "bold"),
            text             = element_text(color = "#e0e0e0"),
            axis.text        = element_text(color = "#b3b3b3"),
            panel.grid       = element_line(color = "#333333"),
            legend.position  = "bottom",
            plot.title       = element_text(face = "bold", hjust = 0.5, color = "#ffffff"))
    
    ggplotly(p)
  })
  
  # Plot 4 — iki grafik yan yana (subplot)
  output$plot4_combined <- renderPlotly({
    
    filtered <- data %>%
      filter(!is.na(akustik_grup)) %>%
      mutate(acoustic_group = case_when(
        acousticness >= input$acousticness_high ~ "Organic",
        acousticness <= input$acousticness_low  ~ "Electronic",
        TRUE ~ NA_character_
      )) %>%
      filter(!is.na(acoustic_group))
    
    # Grafik 4a — density
    p4a <- ggplot(filtered,
                  aes(x = popularity, fill = acoustic_group, color = acoustic_group)) +
      geom_density(alpha = 0.4, linewidth = 1) +
      scale_fill_manual(values  = c("Organic" = "#8B6914", "Electronic" = "#1565C0")) +
      scale_color_manual(values = c("Organic" = "#8B6914", "Electronic" = "#1565C0")) +
      labs(title = "Popularity Distribution", x = "Popularity", y = "Density",
           fill = "Group", color = "Group") +
      theme_minimal(base_size = 12) +
      theme(plot.background  = element_rect(fill = "#282828", color = NA),
            panel.background = element_rect(fill = "#282828", color = NA),
            text             = element_text(color = "#e0e0e0"),
            axis.text        = element_text(color = "#b3b3b3"),
            panel.grid       = element_line(color = "#333333"),
            plot.title       = element_text(face = "bold", hjust = 0.5, color = "#ffffff"),
            legend.position  = "bottom")
    
    # Grafik 4b — genre bar chart (top 15)
    p4b <- filtered %>%
      group_by(track_genre, acoustic_group) %>%
      summarise(avg_popularity = mean(popularity), .groups = "drop") %>%
      group_by(track_genre) %>%
      filter(n() == 2) %>%
      mutate(total_avg = mean(avg_popularity)) %>%
      ungroup() %>%
      slice_max(total_avg, n = 30) %>%
      ggplot(aes(x = reorder(track_genre, avg_popularity),
                 y = avg_popularity, fill = acoustic_group)) +
      geom_col(position = "dodge", alpha = 0.9, width = 0.7) +
      scale_fill_manual(values = c("Organic" = "#8B6914", "Electronic" = "#1565C0")) +
      coord_flip() +
      labs(title = "Avg Popularity by Genre", x = "Genre", y = "Avg Popularity", fill = "Group") +
      theme_minimal(base_size = 12) +
      theme(plot.background  = element_rect(fill = "#282828", color = NA),
            panel.background = element_rect(fill = "#282828", color = NA),
            text             = element_text(color = "#e0e0e0"),
            axis.text        = element_text(color = "#b3b3b3"),
            panel.grid       = element_line(color = "#333333"),
            plot.title       = element_text(face = "bold", hjust = 0.5, color = "#ffffff"),
            legend.position  = "none")
    
    subplot(
      ggplotly(p4a),
      ggplotly(p4b) %>% layout(showlegend = FALSE),
      nrows    = 1,
      shareY   = FALSE,
      titleX   = TRUE,
      titleY   = TRUE,
      widths   = c(0.42, 0.58)
    )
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
                           levels = c("Slow (< 90 BPM)", "Medium (90-140 BPM)", "Fast (> 140 BPM)")))
    
    p <- ggplot(filtered,
                aes(x = duration_min, y = tempo, color = tempo_group,
                    text = paste0("Track: ", track_name, "<br>", round(duration_min,2), " min | ", round(tempo), " BPM"))) +
      geom_point(alpha = 0.4, size = 1) +
      facet_wrap(~tempo_group) +
      scale_color_manual(values = c("Slow (< 90 BPM)" = "#A8D8EA",
                                    "Medium (90-140 BPM)" = "#1DB954",
                                    "Fast (> 140 BPM)"    = "#FF6B6B")) +
      labs(title = "Track Duration vs Tempo Distribution",
           x = "Duration (minutes)", y = "Tempo (BPM)", color = "Tempo Group") +
      theme_minimal(base_size = 12) +
      theme(plot.background  = element_rect(fill = "#282828", color = NA),
            panel.background = element_rect(fill = "#282828", color = NA),
            strip.background = element_rect(fill = "#333333", color = NA),
            strip.text       = element_text(color = "#1DB954", face = "bold"),
            text             = element_text(color = "#e0e0e0"),
            axis.text        = element_text(color = "#b3b3b3"),
            panel.grid       = element_line(color = "#333333"),
            legend.position  = "right",
            plot.title       = element_text(face = "bold", hjust = 0.5, color = "#ffffff"))
    
    ggplotly(p, tooltip = "text")
  })
}

# ── UYGULAMAYI ÇALIŞTIR ─────────────────────────────────────
shinyApp(ui = ui, server = server)