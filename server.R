##########################
# Life Science Fyn - App #
##########################

# Maintainer: @jfkaps
# Description: This is the Shiny app for Life Science Fyn.
library(dplyr)
library(ggplot2)
library(plotly)
library(stringr)
library(tidyr)



server <- function(input, output, session) {
  
  # Define theme
  # my_theme <- bs_theme(
  #   version = 5,
  #   primary = "#5aab4b",    # Main green accent
  #   secondary = "#75c461",  # Secondary accent
  #   success = "#89d772",    # For KPIs / value boxes
  #   base_font = font_google("Roboto")
  # )
  
  # Load data
  CompData <- read.csv("data/companies_cleaned_20250923.csv")  # use your data folder
  
  
  # ----------------
  # Forside Tab
  # ----------------
  # Render image
  output$image <- renderImage({ 
    list(src = "LSF_logo.png",
         height = "100%",
         # width = "100%",
         alt = "Life Science Fyn Logo") 
  }, deleteFile = FALSE) 
  
  # ----------------
  # Oversigt Tab
  # ----------------
  
  # Calculate cumulative companies by start year ----
  CompDataYear <- CompData %>%
    mutate(StartYear = as.integer(str_sub(Startdato, -4, -1))) %>%
    group_by(StartYear) %>%
    summarise(Count = n()) %>%
    arrange(StartYear) %>%
    mutate(CumulativeCount = cumsum(Count))  # cumulative sum
  
  # Render as Plotly line chart ----
  output$company_start_year_chart <- renderPlotly({
    ggplotly(
      ggplot(CompDataYear, aes(x = StartYear, y = CumulativeCount)) +
        geom_line(color = "#5aab4b", linewidth = 1.5) +
        geom_point(color = "#5aab4b", size = 2) +
        theme_bw() +
        labs(title = "Cumulative Number of Companies Founded",
             x = "Year Founded",
             y = "Cumulative Number of Companies") +
        scale_x_continuous(breaks = seq(min(CompDataYear$StartYear), max(CompDataYear$StartYear), by = 1)) +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
    )
  })
  
  # Histogram of company types ----
  output$company_type_hist <- renderPlotly({
    ggplotly(
      ggplot(CompData, aes(x = Selskabsform)) +
        geom_bar(fill = "#5aab4b") +
        theme_bw() +
        labs(title = "Distribution of Company Types",
             x = "Company Type",
             y = "Number of Companies") +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
    )
  })
  
  # Histogram of branches (split multiple branches per company) ----
  branche_long <- data %>%
    filter(!is.na(Brancher)) %>%                     # remove missing values
    mutate(Brancher = str_split(Brancher, ",\\s*")) %>% # split by comma + optional space
    unnest(Brancher)                                  # unnest the list into separate rows
  
  branche_counts <- branche_long %>%
    group_by(Brancher) %>%
    summarise(Count = n()) %>%
    arrange(desc(Count))
  
  output$branch_hist <- renderPlotly({
    ggplotly(
      ggplot(branche_counts, aes(x = reorder(Brancher, Count), y = Count)) +
        geom_col(fill = "#5aab4b") +
        coord_flip() +   # flip axes for readability
        theme_bw() +
        labs(title = "Distribution of Branches",
             x = "Branch",
             y = "Number of Companies") +
        theme(axis.text.y = element_text(size = 8))
    )
  })
  
  # Histogram of NACE branches ----
  output$NACE_branch_hist <- renderPlotly({
    ggplotly(
      ggplot(CompData, aes(x = NACE_desc)) +
        geom_bar(fill = "#5aab4b") +
        theme_bw() +
        coord_flip() +
        labs(title = "Distribution of NACE Branches",
             x = "NACE Branch",
             y = "Number of Companies") +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
    )
  })
  
  # Histogram of number of employees per company ----
  output$employees_per_company_hist <- renderPlotly({
    ggplotly(
      ggplot(CompData %>% filter(!is.na(Antal.ansatte)),
             aes(x = reorder(Juridisk.navn, Antal.ansatte), 
                 y = Antal.ansatte)) +
        geom_col(fill = "#5aab4b") +
        coord_flip() +
        theme_bw() +
        labs(title = "Number of Employees per Company",
             x = "Company",
             y = "Number of Employees")
    )
  })
  
  # Data table of companies on this page ----
  output$data_table_overview <- DT::renderDT({
    CompData %>%
      select(Juridisk.navn, Startdato, Selskabsform, Antal.ansatte, NACE_desc, Brancher) %>%
      DT::datatable(
        options = list(
          scrollX = TRUE,
          pageLength = 10,
          lengthChange = FALSE
        ),
        class = 'stripe hover'
      )
  })
  
  # ----------------
  # Regnskab Tab
  # ----------------
  
  # ----------------
  # Nøgletal Tab
  # ----------------
  metric_table <- data %>%
    select(Juridisk.navn,
           Nuværende.Likviditet.rating, Nuværende.Likviditet.value,
           Førhenværende.Likviditet.rating, Førhenværende.Likviditet.value,
           Nuværende.Afkastning.rating, Nuværende.Afkastning.value,
           Førhenværende.Afkastning.rating, Førhenværende.Afkastning.value,
           Nuværende.Soliditet.rating, Nuværende.Soliditet.value,
           Førhenværende.Soliditet.rating, Førhenværende.Soliditet.value
    )
  
  # Reshape to long
  df_long <- metric_table %>%
    pivot_longer(
      cols = -Juridisk.navn,
      names_to = c("Tidspunkt", "Kategori", ".value"),
      names_pattern = "(Førhenværende|Nuværende)\\.(Likviditet|Afkastning|Soliditet)\\.(rating|value)"
    )
  
  # Order for ratings
  rating_levels <- c("Meget god", "God", "Tilfredsst.", "Ikke tilfredsst.", "Svag")
  df_long$rating <- factor(df_long$rating, levels = rating_levels)
  
  # Colors for ratings
  rating_colors <- c(
    "Meget god" = "#1a9850",   # green
    "God" = "#66bd63",         # light green
    "Tilfredsst." = "#fee08b", # yellow
    "Ikke tilfredsst." = "#f46d43", # orange
    "Svag" = "#d73027"         # red
  )
  
  # Create combined column for plotting
  df_long <- df_long %>%
    mutate(ColName = paste(Tidspunkt, Kategori, sep = "_"))
  
  # Pivot wider to align values/ratings
  df_plot <- df_long %>%
    select(Juridisk.navn, ColName, value, rating) %>%
    pivot_wider(names_from = ColName, values_from = c(value, rating))
  
  # Melt again for ggplot
  df_plot_long <- df_plot %>%
    pivot_longer(
      cols = -Juridisk.navn,
      names_to = c(".value", "ColName"),
      names_pattern = "(value|rating)_(.*)"
    )
  
  # Extract Kategori and Tidspunkt for hierarchical x-axis
  df_plot_long <- df_plot_long %>%
    mutate(
      Kategori = sub(".*_(Likviditet|Afkastning|Soliditet)$", "\\1", ColName),
      Tidspunkt = sub("(Nuværende|Førhenværende)_.*", "\\1", ColName)
    )
  
  # Heatmap with two-level headers
  output$metrics_heatmap <- renderPlotly({
    ggplot(df_plot_long, aes(x = Tidspunkt, y = Juridisk.navn, fill = rating)) +
      geom_tile(color = "white") +
      geom_text(aes(label = round(value, 1)), size = 3) +
      scale_fill_manual(values = rating_colors, na.value = "grey90") +
      facet_grid(~Kategori, scales = "free_x", space = "free_x", switch = "x") +
      theme_minimal() +
      theme(
        strip.placement = "outside",     # put facet labels on top
        strip.text = element_text(face = "bold"),
        axis.text.x = element_text(angle = 0, hjust = 0.5),
        axis.title = element_blank(),
        panel.spacing = unit(0.5, "lines")
      ) +
      labs(title = "Heatmap of Ratings & Values")
  })
  
  # Data table of companies key metrics ---- 
  output$data_table_keymetrics <- DT::renderDT({
    CompData %>%
      select(Juridisk.navn,
             Nuværende.Likviditet.rating, Nuværende.Likviditet.value,
             Førhenværende.Likviditet.rating, Førhenværende.Likviditet.value,
             Nuværende.Afkastning.rating, Nuværende.Afkastning.value,
             Førhenværende.Afkastning.rating, Førhenværende.Afkastning.value,
             Nuværende.Soliditet.rating, Nuværende.Soliditet.value,
             Førhenværende.Soliditet.rating, Førhenværende.Soliditet.value) %>%
      DT::datatable(
        options = list(
          scrollX = TRUE,
          pageLength = 10,
          lengthChange = FALSE
        ),
        class = 'stripe hover'
      )
  })
  
  # ----------------
  # Data Tab
  # ----------------
  
  # Render data table
  output$data_table_forside <- DT::renderDT({
    DT::datatable(
      CompData,
      options = list(
        scrollX = TRUE,     # horizontal scrollbar
        pageLength = 10,    # rows per page
        lengthChange = FALSE
      ),
      class = 'stripe hover'
    )
  })
  
  
  #### more here
}
