library(shiny)
library(googlesheets4)
library(dplyr)
library(tidyr)
library(stringr)

gs4_deauth()

# ---------------------------
# URLs you provided
# ---------------------------
baseline_url <- "https://docs.google.com/spreadsheets/d/1PIJjdUFSI5MpYYNijPTzJzhMDaXAVClxnli8l1x6nQY/edit?usp=sharing"
recent_url   <- "https://docs.google.com/spreadsheets/d/1od2vCzHAJu0iCfWJ5RF9ILnji9KUtdcpnhRG7WU6Egs/edit?usp=share_link"
cti_url      <- "https://docs.google.com/spreadsheets/d/1GKtCNXY9M074a4HXYMXrCgHGfCFqnESWhLixJCuMkIM/edit?usp=sharing"

sheet_name <- "Form Responses 1"

# Bright palette (2 slices only, keep consistent)
bright_pal <- function(n) grDevices::hcl.colors(n, palette = "Set 3")
pie_cols <- bright_pal(2)


# ---------------------------
# Column names for outcomes sheet (match exactly)
# ---------------------------
COL_BEN_MEDICAID   <- "Medicaid"
COL_BEN_SNAP       <- "SNAP"
COL_BEN_DISABILITY <- "Disability"

COL_SUD_REF        <- "SUD Referral"
COL_EMPLOYMENT     <- "Employment Status"

# Responses (match exactly)
VAL_APP_SUB   <- "Application Submitted"
VAL_BEN_RECV  <- "Benefits Received After Start"
VAL_REFERRED  <- "Referred"
VAL_NEW_EMP   <- "New Employed"

# ---------------------------
# Columns for baseline/recent/CTI tracker (match exactly)
# ---------------------------
COL_BASE_ID       <- "Member ID Number"
COL_BASE_DAYS_USE <- "In the last week, how many days would you say you used a substance?"
COL_BASE_OD       <- "When was your most recent overdose?"

COL_REC_ID        <- "Participant ID"
COL_REC_DATE      <- "Date of Meeting"
COL_REC_DAYS_USE  <- "In the last week, how many days has the participant used substances?"
COL_REC_EVENTS    <- "Since last meeting has the participant experienced any of the following:"

COL_CTI_ID        <- "Member ID Number"
COL_CTI_PHASE     <- "Current CTI phase"
VAL_COMPLETED     <- "Completed"

# ---------------------------
# UI
# ---------------------------
ui <- fluidPage(
  titlePanel("Program Outcomes"),
  
  fluidRow(
    column(6, plotOutput("overdose_pie", height = "280px")),
    column(6, plotOutput("subuse_decrease_completed_pie", height = "280px"))
  ),
  
  hr(),
  
  fluidRow(
    column(4,
           h3("Benefits"),
           tableOutput("benefits_table")
    ),
    column(4,
           h3("SUD Treatment"),
           tableOutput("sud_table")
    ),
    column(4,
           h3("New Employment"),
           tableOutput("employment_table")
    )
  )
  
)

# ---------------------------
# Server
# ---------------------------
server <- function(input, output, session) {
  
  # Read each dataset (refresh browser = new session = fresh data)
  baseline_data <- reactive({
    read_sheet(baseline_url, sheet = sheet_name)
  })
  
  recent_data <- reactive({
    read_sheet(recent_url, sheet = sheet_name)
  })
  
  cti_tracker <- reactive({
    read_sheet(cti_url)  # add sheet="..." if CTI tracker is on a specific tab
  })
  
  outcomes_data <- reactive({
    read_sheet(cti_url)  # this is the same as cti_tracker if your outcomes live here
  })
  
  # ---------------------------
  # Helper: exact-match counting with trimming
  # ---------------------------
  count_val <- function(vec, value) sum(trimws(vec) == value, na.rm = TRUE)
  
  # ---------------------------
  # Benefits table
  # ---------------------------
  benefits_tbl <- reactive({
    df <- outcomes_data()
    req(all(c(COL_BEN_MEDICAID, COL_BEN_SNAP, COL_BEN_DISABILITY) %in% names(df)))
    
    tibble::tibble(
      `Benefit Name` = c("Medicaid", "SNAP", "Disability"),
      `Benefits Received After Start` = c(
        count_val(df[[COL_BEN_MEDICAID]],   VAL_BEN_RECV),
        count_val(df[[COL_BEN_SNAP]],       VAL_BEN_RECV),
        count_val(df[[COL_BEN_DISABILITY]], VAL_BEN_RECV)
      ),
      `Application Submitted` = c(
        count_val(df[[COL_BEN_MEDICAID]],   VAL_APP_SUB),
        count_val(df[[COL_BEN_SNAP]],       VAL_APP_SUB),
        count_val(df[[COL_BEN_DISABILITY]], VAL_APP_SUB)
      )
    )
  })
  
  output$benefits_table <- renderTable({
    benefits_tbl()
  }, striped = TRUE, bordered = TRUE, spacing = "s", width = "100%")
  
  # ---------------------------
  # SUD table
  # You asked: count "Referred" and count "Benefits Received After Start"
  # but label that second count as "Attended SUD Treatment"
  # ---------------------------
  sud_tbl <- reactive({
    df <- outcomes_data()
    req(COL_SUD_REF %in% names(df))
    
    data.frame(
      Item = c("Referred", "Attended SUD Treatment"),
      Count = c(
        count_val(df[[COL_SUD_REF]], VAL_REFERRED),
        count_val(df[[COL_SUD_REF]], VAL_BEN_RECV)
      )
    )
  })
  
  output$sud_table <- renderTable(
    sud_tbl(),
    striped = TRUE, bordered = TRUE, spacing = "s", width = "100%",
    colnames = FALSE
  )
  
  
  # ---------------------------
  # Employment table
  # ---------------------------
  employment_tbl <- reactive({
    df <- outcomes_data()
    req(COL_EMPLOYMENT %in% names(df))
    
    data.frame(
      Item = "Newly employed during program participation",
      Count = count_val(df[[COL_EMPLOYMENT]], VAL_NEW_EMP)
    )
  })
  
  output$employment_table <- renderTable(
    employment_tbl(),
    striped = TRUE, bordered = TRUE, spacing = "s", width = "100%",
    colnames = FALSE
  )
  
  
  # ---------------------------
  # Metric 1: Decrease in overdoses (among baseline overdose participants)
  # ---------------------------
  overdose_summary <- reactive({
    b <- baseline_data()
    r <- recent_data()
    
    req(all(c(COL_BASE_ID, COL_BASE_OD) %in% names(b)))
    req(all(c(COL_REC_ID, COL_REC_EVENTS) %in% names(r)))
    
    b2 <- b %>%
      mutate(
        Member_ID = as.character(.data[[COL_BASE_ID]]),
        overdose_baseline = !(.data[[COL_BASE_OD]] %in% c("N/A", NA, ""))
      ) %>%
      select(Member_ID, overdose_baseline)
    
    r2 <- r %>%
      mutate(
        Member_ID = as.character(.data[[COL_REC_ID]]),
        overdose_recent = str_detect(
          .data[[COL_REC_EVENTS]],
          regex("\\bOverdose\\b", ignore_case = TRUE)
        )
      ) %>%
      group_by(Member_ID) %>%
      summarise(overdose_recent = any(overdose_recent, na.rm = TRUE), .groups = "drop")
    
    comp <- b2 %>%
      left_join(r2, by = "Member_ID") %>%
      mutate(overdose_recent = ifelse(is.na(overdose_recent), FALSE, overdose_recent))
    
    total <- sum(comp$overdose_baseline, na.rm = TRUE)
    if (total == 0) return(data.frame(status = c("Decrease", "No Decrease/Unknown"), n = c(0, 0)))
    
    dec_n <- sum(comp$overdose_baseline & !comp$overdose_recent, na.rm = TRUE)
    other_n <- total - dec_n
    
    data.frame(status = c("Decrease", "No Decrease/Unknown"), n = c(dec_n, other_n))
  })
  
  output$overdose_pie <- renderPlot({
    os <- overdose_summary()
    total <- sum(os$n)
    
    pct <- if (total > 0) round(100 * os$n / total, 1) else rep(0, nrow(os))
    slice_labels <- paste0(pct, "%")
    
    par(mar = c(2, 2, 4, 6))  # extra right margin for legend
    
    pie(
      os$n,
      labels = slice_labels,
      col = pie_cols[seq_len(nrow(os))],
      radius = 1.0,
      main = "Decrease in Overdoses"
    )
    
    legend(
      "right",
      inset = 0.02,
      legend = os$status,     # <-- labels only
      fill = pie_cols[seq_len(nrow(os))],
      bty = "n",
      cex = 0.9
    )
  })
  
  
  # ---------------------------
  # Metric 2: Completed participants w/ decrease in days of substance use
  # ---------------------------
  substance_use_completed_summary <- reactive({
    b <- baseline_data()
    r <- recent_data()
    cti <- cti_tracker()
    
    req(all(c(COL_BASE_ID, COL_BASE_DAYS_USE) %in% names(b)))
    req(all(c(COL_REC_ID, COL_REC_DATE, COL_REC_DAYS_USE) %in% names(r)))
    req(all(c(COL_CTI_ID, COL_CTI_PHASE) %in% names(cti)))
    
    b2 <- b %>%
      mutate(
        Member_ID = as.character(.data[[COL_BASE_ID]]),
        Baseline_Substance_Use = as.character(.data[[COL_BASE_DAYS_USE]]),
        Baseline_Substance_Use = ifelse(Baseline_Substance_Use == "N/A", NA, Baseline_Substance_Use),
        Baseline_Substance_Use = as.numeric(Baseline_Substance_Use)
      ) %>%
      select(Member_ID, Baseline_Substance_Use)
    
    r2 <- r %>%
      mutate(
        Member_ID = as.character(.data[[COL_REC_ID]]),
        Recent_Substance_Use = as.character(.data[[COL_REC_DAYS_USE]]),
        Recent_Substance_Use = ifelse(Recent_Substance_Use == "N/A", NA, Recent_Substance_Use),
        Recent_Substance_Use = as.numeric(Recent_Substance_Use),
        Recent_Date = suppressWarnings(as.Date(.data[[COL_REC_DATE]]))
      ) %>%
      select(Member_ID, Recent_Substance_Use, Recent_Date)
    
    merged <- left_join(b2, r2, by = "Member_ID")
    
    # most recent non-NA pair per person
    merged_recent <- merged %>%
      group_by(Member_ID) %>%
      filter(!is.na(Baseline_Substance_Use) & !is.na(Recent_Substance_Use)) %>%
      arrange(desc(Recent_Date)) %>%
      slice(1) %>%
      ungroup()
    
    completed_ids <- cti %>%
      mutate(Member_ID = as.character(.data[[COL_CTI_ID]])) %>%
      filter(trimws(.data[[COL_CTI_PHASE]]) == VAL_COMPLETED) %>%
      distinct(Member_ID)
    
    completed_merged <- merged_recent %>%
      inner_join(completed_ids, by = "Member_ID")
    
    if (nrow(completed_merged) == 0) {
      return(data.frame(status = c("Decrease", "No Decrease/Unknown"), n = c(0, 0)))
    }
    
    dec_n <- sum(completed_merged$Baseline_Substance_Use > completed_merged$Recent_Substance_Use, na.rm = TRUE)
    other_n <- nrow(completed_merged) - dec_n
    
    data.frame(status = c("Decrease", "No Decrease/Unknown"), n = c(dec_n, other_n))
  })
  
  output$subuse_decrease_completed_pie <- renderPlot({
    ss <- substance_use_completed_summary()
    total <- sum(ss$n)
    
    pct <- if (total > 0) round(100 * ss$n / total, 1) else rep(0, nrow(ss))
    slice_labels <- paste0(pct, "%")
    
    par(mar = c(2, 2, 4, 6))  # extra right margin for legend
    
    pie(
      ss$n,
      labels = slice_labels,
      col = pie_cols[seq_len(nrow(ss))],
      radius = 1.0,
      main = "Decrease in Days of Substance Use\n(Completed Participants)"
    )
    
    legend(
      "right",
      inset = 0.02,
      legend = ss$status,     # <-- labels only
      fill = pie_cols[seq_len(nrow(ss))],
      bty = "n",
      cex = 0.9
    )
  })
  
}

shinyApp(ui, server)
