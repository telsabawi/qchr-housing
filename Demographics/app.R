
# =========================
# Participant Demographics Dashboard (Google Sheets -> Shiny)
# =========================

library(shiny)
library(googlesheets4)
library(dplyr)
library(tidyr)

# ---- Google Sheets access ----
# Use ONLY if the sheet is public (recommended for easy deployment)
gs4_deauth()

sheet_url <- "https://docs.google.com/spreadsheets/d/1PIJjdUFSI5MpYYNijPTzJzhMDaXAVClxnli8l1x6nQY/edit"

# Bright palette helper (consistent look across charts)
bright_pal <- function(n) grDevices::hcl.colors(n, palette = "Set 3")

# ---- UI ----
ui <- fluidPage(
  titlePanel("Participant Demographics"),
  
  fluidRow(
    column(6, plotOutput("race_bar", height = "260px")),
    column(6, plotOutput("ethnicity_pie", height = "260px"))
  ),
  
  fluidRow(
    column(6, plotOutput("age_bar", height = "280px")),
    column(6, plotOutput("gender_bar", height = "280px"))
  )
)


# ---- Server ----
server <- function(input, output, session) {
  
  # Pull latest data each session (refresh browser = new session = new data)
  load_data <- reactive({
    read_sheet(sheet_url)
  })
  
  # ---- Race (multi-select) summary: % of participants selecting each category ----
  race_summary <- reactive({
    df <- load_data() %>%
      mutate(resp_id = row_number()) %>%   # ideally replace with a true unique ID column
      filter(!is.na(Race), Race != "")
    
    total_people <- n_distinct(df$resp_id)
    
    df %>%
      select(resp_id, Race) %>%
      separate_rows(Race, sep = ",\\s*") %>%
      mutate(Race = trimws(Race)) %>%
      distinct(resp_id, Race) %>%          # prevents double counting within person
      count(Race, name = "n_people") %>%
      mutate(pct = 100 * n_people / total_people) %>%
      arrange(desc(pct))
  })
  
  # ---- Ethnicity summary (single-select) ----
  ethnicity_summary <- reactive({
    load_data() %>%
      filter(!is.na(Ethnicity), Ethnicity != "") %>%
      count(Ethnicity, name = "n_people") %>%
      mutate(pct = 100 * n_people / sum(n_people)) %>%
      arrange(desc(pct))
  })
  
  # ---- Age Range summary (ordered) ----
  age_levels <- c("under 18", "18-25", "26-40", "41-64", "65 or older")
  
  age_summary <- reactive({
    load_data() %>%
      filter(!is.na(`Age Range`), `Age Range` != "") %>%
      mutate(`Age Range` = factor(`Age Range`, levels = age_levels)) %>%
      count(`Age Range`, name = "n_people") %>%
      mutate(pct = 100 * n_people / sum(n_people))
  })
  
  # ---- Gender summary (single-select) ----
  gender_summary <- reactive({
    load_data() %>%
      filter(!is.na(Gender), Gender != "") %>%
      count(Gender, name = "n_people") %>%
      mutate(pct = 100 * n_people / sum(n_people)) %>%
      arrange(pct)
  })
  
  # ---- Outputs ----
  
  # Race: bar chart + legend (legend fixed for Shiny clipping)
  output$race_bar <- renderPlot({
    rs <- race_summary()
    
    # Compact margins for a small plot
    par(mar = c(4, 4, 3, 1))
    
    bar_cols <- bright_pal(nrow(rs))
    
    bar_pos <- barplot(
      height = rs$pct,
      col = bar_cols,
      space = 0,          # <-- bars touch (no gaps)
      width = 0.35,       # <-- thinner bars
      border = NA,
      main = "Race",
      ylab = "Percent of Participants",
      ylim = c(0, max(rs$pct) * 1.2)
    )
    
    # Percent labels
    text(
      x = bar_pos,
      y = rs$pct,
      labels = paste0(round(rs$pct, 1), "%"),
      pos = 3,
      cex = 0.75
    )
    
    # Legend (inside plot so it never disappears in Shiny)
    legend(
      "topright",
      legend = rs$Race,
      fill = bar_cols,
      bty = "n",
      cex = 0.7
    )
  })
  

  
  # Ethnicity: pie chart (bright palette)
  output$ethnicity_pie <- renderPlot({
    es <- ethnicity_summary()
    
    pie_cols <- bright_pal(nrow(es))
    
    # Give pie a bit more room + keep it big
    par(mar = c(2, 2, 3, 2))
    
    pie(
      es$n_people,
      labels = rep("", nrow(es)),  # <-- remove slice labels (use legend instead)
      col = pie_cols,
      radius = 1.0,                # <-- bigger pie
      main = "Ethnicity"
    )
    
    legend(
      "topright",
      legend = paste0(es$Ethnicity, " (", round(es$pct, 1), "%)"),
      fill = pie_cols,
      bty = "n",
      cex = 0.8
    )
  })
  
  
  # Age Range: bar chart (skinnier bars + labels on top)
  output$age_bar <- renderPlot({
    as <- age_summary()
    
    bar_cols <- bright_pal(nrow(as))
    par(mar = c(4, 4, 3, 1))
    
    bar_pos <- barplot(
      height = as$pct,
      names.arg = as$`Age Range`,
      col = bar_cols,
      space = 0,        # <-- bars touch
      width = 0.6,      # optional: slightly thinner bars
      border = NA,
      main = "Age",
      ylab = "Perecent of Participants",
      ylim = c(0, max(as$pct) * 1.15),
      las = 1
    )
    
    # labels on top
    text(
      x = bar_pos,
      y = as$pct,
      labels = paste0(round(as$pct, 1), "%"),
      pos = 3,
      cex = 0.8
    )
  })
  
  
  # Gender: horizontal bar chart (bright palette + labels)
  output$gender_bar <- renderPlot({
    gs <- gender_summary()
    
    par(mar = c(5, 10, 4, 2))  # left margin for labels
    bar_cols <- bright_pal(nrow(gs))
    
    bar_pos <- barplot(
      height = gs$pct,
      names.arg = gs$Gender,
      horiz = TRUE,
      col = bar_cols,
      main = "Gender",
      xlab = "Percent of Participants",
      xlim = c(0, max(gs$pct) * 1.15)
    )
    
    text(
      x = gs$pct,
      y = bar_pos,
      labels = paste0(round(gs$pct, 1), "%"),
      pos = 4,
      cex = 0.85
    )
  })
  
}

# ---- Run app ----
shinyApp(ui, server)

