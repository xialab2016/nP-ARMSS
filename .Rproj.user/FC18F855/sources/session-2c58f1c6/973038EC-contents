library(shiny)
library(dplyr)
library(readr)

# Load PDDS-by-age reference matrix
pd_table <- read_csv(
  "matrix.csv",
  col_types = cols(
    age = col_integer(),
    pdds = col_integer(),
    score = col_double()
  )
)

Median <- 5

# ============================
# nP-ARMSS calculation function
# ============================
calculate_nPDDS_per_participant <- function(df) {
  
  df <- df %>%
    mutate(
      id = as.character(id),
      age = as.integer(age),
      pdds = as.integer(pdds)
    ) %>%
    arrange(id, age)
  
  df$nP_ARMSS <- NA_real_
  
  df %>%
    group_by(id) %>%
    group_modify(~ {
      
      full <- .x
      valid <- full %>% filter(!is.na(p_ARMSS))
      
      if (nrow(valid) < 2) return(full)
      
      age_1 <- min(valid$age)
      age_n <- max(valid$age)
      
      if ((age_n - age_1) == 0) return(full)
      
      pdds_integral <- cumsum(c(
        0,
        diff(valid$age) *
          (head(valid$p_ARMSS, -1) + tail(valid$p_ARMSS, -1)) / 2
      ))
      
      baseline_area <- (valid$age - age_1) * Median
      
      valid$nP_ARMSS <-
        (pdds_integral - baseline_area) / (valid$age - age_1)
      
      full$nP_ARMSS[match(valid$age, full$age)] <- valid$nP_ARMSS
      full
    }) %>%
    ungroup() %>%
    mutate(
      id = as.character(id),
      age = as.integer(age),
      pdds = as.integer(pdds)
    )
}

# ============================
# UI
# ============================
ui <- fluidPage(
  
  titlePanel("Normalized Patient-Reported Age-Related Multiple Sclerosis Severity (nP-ARMSS) Score Calculator"),
  
  tabsetPanel(
    
    tabPanel(
      "Manual Entry",
      sidebarLayout(
        sidebarPanel(
          helpText("At least two distinct age-years are required for nP-ARMSS."),
          uiOutput("dynamic_rows"),
          actionButton("add_row", "Add Row"),
          actionButton("remove_row", "Remove Row"),
          br(), br(),
          actionButton("calc_manual", "Calculate"),
          br(), br(),
          downloadButton("download_manual", "Download CSV")
        ),
        mainPanel(
          tableOutput("manual_results"),
          br(),
          uiOutput("manual_interpretation")
        )
      )
    ),
    
    tabPanel(
      "Batch Upload",
      sidebarLayout(
        sidebarPanel(
          fileInput("batch_file", "Upload CSV (id, age, pdds)", accept = ".csv"),
          actionButton("calc_batch", "Calculate"),
          br(), br(),
          downloadButton("download_batch", "Download CSV")
        ),
        mainPanel(
          tableOutput("batch_results"),
          br(),
          uiOutput("batch_interpretation")
        )
      )
    )
  ),
  
  tags$footer(
    "For questions or additional information, please contact Zongqi Xia at ",
    tags$a(href = "mailto:msstudy2@pitt.edu", "msstudy2@pitt.edu"),
    style = "text-align:center; padding:10px; font-size:0.9em; color:gray;"
  )
)

# ============================
# SERVER
# ============================
server <- function(input, output, session) {
  
  rv <- reactiveValues(n = 2)
  
  output$dynamic_rows <- renderUI({
    lapply(1:rv$n, function(i) {
      fluidRow(
        column(
          6,
          selectInput(paste0("age", i), paste("Age", i),
                      choices = c("NA", 18:89), selected = "NA")
        ),
        column(
          6,
          selectInput(paste0("pdds", i), paste("PDDS", i),
                      choices = c("NA", 0:8), selected = "NA")
        )
      )
    })
  })
  
  observeEvent(input$add_row, { rv$n <- rv$n + 1 })
  observeEvent(input$remove_row, { if (rv$n > 2) rv$n <- rv$n - 1 })
  
  # ------------------------
  # Manual calculation
  # ------------------------
  manual_results <- eventReactive(input$calc_manual, {
    
    ages <- sapply(1:rv$n, function(i) input[[paste0("age", i)]])
    pdds <- sapply(1:rv$n, function(i) input[[paste0("pdds", i)]])
    
    df <- tibble(
      id = "Manual",
      age = as.integer(ifelse(ages == "NA", NA, ages)),
      pdds = as.integer(ifelse(pdds == "NA", NA, pdds))
    )
    
    df <- df %>%
      left_join(pd_table, by = c("age", "pdds")) %>%
      rename(p_ARMSS = score)
    
    calculate_nPDDS_per_participant(df)
  })
  
  output$manual_results <- renderTable(manual_results())
  
  output$manual_interpretation <- renderUI({
    req(manual_results())
    tagList(
      tags$em(
        "Interpretation: P-ARMSS provides a percentile ranking between 0 and 10 of patient-reported disability ",
        "severity compared to others with MS of similar age and is best used at one point in time. nP-ARMSS ranges ",
        "from -5 to +5 and is best for contextualizing disability severity over time. A value of 0 represents ",
        "the median value for the average patient with similar disease timings. Positive values indicate a ",
        "more severe disease course and negative values indicate a less severe disease course."
      ),
      br(), br(),
      tags$em(
        "Note: NA in the P-ARMSS column indicates no P-ARMSS score is available for this age and PDDS ",
        "combination. This can be interpreted as 10 (i.e., the highest percentile) due to the absence ",
        "of any sample with a score this high. NA in the nP-ARMSS column indicates there is not sufficient ",
        "data to calculate nP-ARMSS (i.e., there are not at least two valid P-ARMSS scores available ",
        "in two separate age years)."
      )
    )
  })
  
  output$download_manual <- downloadHandler(
    filename = function() paste0("nparmss_manual_", Sys.Date(), ".csv"),
    content = function(file) write_csv(manual_results(), file)
  )
  
  # ------------------------
  # Batch calculation
  # ------------------------
  batch_results <- eventReactive(input$calc_batch, {
    
    req(input$batch_file)
    
    df <- read_csv(
      input$batch_file$datapath,
      col_types = cols(
        id = col_character(),
        age = col_integer(),
        pdds = col_integer()
      )
    )
    
    df <- df %>%
      left_join(pd_table, by = c("age", "pdds")) %>%
      rename(p_ARMSS = score)
    
    calculate_nPDDS_per_participant(df)
  })
  
  output$batch_results <- renderTable(batch_results())
  
  output$batch_interpretation <- renderUI({
    req(batch_results())
    tagList(
      tags$em(
        "Interpretation: P-ARMSS provides a percentile ranking between 0 and 10 of patient-reported disability ",
        "severity compared to others with MS of similar age and is best used at one point in time. nP-ARMSS ranges ",
        "from -5 to +5 and is best for contextualizing disability severity over time. A value of 0 represents ",
        "the median value for the average patient with similar disease timings. Positive values indicate a ",
        "more severe disease course and negative values indicate a less severe disease course."
      ),
      br(), br(),
      tags$em(
        "Note: NA in the P-ARMSS column indicates no P-ARMSS score is available for this age and PDDS ",
        "combination. This can be interpreted as 10 (i.e., the highest percentile) due to the absence ",
        "of any sample with a score this high. NA in the nP-ARMSS column indicates there is not sufficient ",
        "data to calculate nP-ARMSS (i.e., there are not at least two valid P-ARMSS scores available ",
        "in two separate age years)."
      )
    )
  })
  
  output$download_batch <- downloadHandler(
    filename = function() paste0("nparmss_batch_", Sys.Date(), ".csv"),
    content = function(file) write_csv(batch_results(), file)
  )
}

shinyApp(ui, server)
