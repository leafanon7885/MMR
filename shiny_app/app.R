# shiny_app/app.R
# Minimal Shiny dashboard for the maternal mortality project.
# Run:
#   install.packages(c("shiny","dplyr","tidyr","readr","ggplot2","scales"))
#   shiny::runApp("shiny_app")

suppressPackageStartupMessages({
  library(shiny)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
  library(scales)
})

# Load data (expects you ran 01_pull_wdi.R and 02_modeling.R)
# ---- Load data (expects you ran 01_pull_wdi.R and 02_modeling.R) ----
metrics_path <- "outputs/model_metrics.csv"
preds_path <- "outputs/predictions_sample.csv"
preds <- if (file.exists(preds_path)) readr::read_csv(preds_path, show_col_types = FALSE) else NULL

print("DEBUG: preds columns")
print(names(preds))
metrics <- if (file.exists(metrics_path)) readr::read_csv(metrics_path, show_col_types = FALSE) else NULL


panel_path   <- "data/wdi_panel.csv"


# Read panel (required)
if (!file.exists(panel_path)) {
  stop("Missing file: ", panel_path, "\nRun R/01_pull_wdi.R from the project root.")
}
panel <- readr::read_csv(panel_path, show_col_types = FALSE)

# Read metrics
metrics <- if (file.exists(metrics_path)) {
  readr::read_csv(metrics_path, show_col_types = FALSE)
} else {
  NULL
}

# Read predictions (sample)
preds_sample <- if (file.exists(preds_path)) {
  readr::read_csv(preds_path, show_col_types = FALSE)
} else {
  NULL
}

imp_cc_path  <- "outputs/feature_importance_cc.csv"
imp_imp_path <- "outputs/feature_importance_imputed.csv"

imp_cc <- if (file.exists(imp_cc_path)) readr::read_csv(imp_cc_path, show_col_types = FALSE) else NULL
imp_imp <- if (file.exists(imp_imp_path)) readr::read_csv(imp_imp_path, show_col_types = FALSE) else NULL



ui <- fluidPage(
  titlePanel("Maternal Mortality Dashboard (WDI)"),
  sidebarLayout(
    sidebarPanel(
      selectInput("country", "Country", choices = sort(unique(panel$country))),
      sliderInput("year_range", "Years", min = min(panel$year, na.rm=TRUE),
                  max = max(panel$year, na.rm=TRUE),
                  value = c(max(min(panel$year, na.rm=TRUE), 2000), max(panel$year, na.rm=TRUE)),
                  step = 1, sep = ""),
      selectInput("pred_set", "Predictions to show",
                  choices = c("Complete-case" = "cc", "Imputed (if available)" = "imp"),
                  selected = "cc")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Trends",
          plotOutput("mmrTrend", height = 340),
          br(),
          plotOutput("drivers", height = 340)
        ),
        tabPanel("Predictions (sample)",
          conditionalPanel(
            condition = "output.hasPreds == true",
            plotOutput("predPlot", height = 360)
          ),
          conditionalPanel(
            condition = "output.hasPreds == false",
            p("Run 02_modeling.R to generate predictions_sample.csv")
          )
        ),
        tabPanel("Feature Importance",
          conditionalPanel(
            condition = "output.hasImp == true",
            plotOutput("impPlot", height = 420)
          ),
          conditionalPanel(
            condition = "output.hasImp == false",
            p("Run 02_modeling.R to generate feature_importance.csv")
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {

  output$hasPreds <- reactive({ !is.null(preds_sample) })
  outputOptions(output, "hasPreds", suspendWhenHidden = FALSE)

  output$hasImp <- reactive({ !is.null(imp_cc) || !is.null(imp_imp) })
  outputOptions(output, "hasImp", suspendWhenHidden = FALSE)

  df_country <- reactive({
    panel %>%
      filter(country == input$country,
             year >= input$year_range[1],
             year <= input$year_range[2]) %>%
      arrange(year)
  })

  output$mmrTrend <- renderPlot({
    d <- df_country()
    ggplot(d, aes(x = year, y = mmr)) +
      geom_line() +
      geom_point(size = 1.2) +
      scale_y_log10(labels = comma) +
      labs(x = NULL, y = "Maternal mortality ratio (log scale)",
           subtitle = "WDI: SH.STA.MMRT (modeled estimate)") +
      theme_minimal()
  })

  output$drivers <- renderPlot({
    d <- df_country() %>%
      select(year, skilled_birth, anc4, health_exp_pc_usd, adolescent_fertility_15_19, hiv_prev_15_49) %>%
      pivot_longer(-year, names_to = "indicator", values_to = "value")

    ggplot(d, aes(x = year, y = value)) +
      geom_line() +
      facet_wrap(~ indicator, scales = "free_y", ncol = 2) +
      labs(x = NULL, y = NULL,
           subtitle = "Selected predictors (WDI)") +
      theme_minimal()
  })

  output$predPlot <- renderPlot({
    req(preds)
    
    cols <- if (input$pred_set == "imp") {
      c("mmr_actual","mmr_pred_lm_imp","mmr_pred_xgb_imp")
    } else {
      c("mmr_actual","mmr_pred_lm_cc","mmr_pred_xgb_cc")
    }
    
    d0 <- preds_sample
    
    # ensure we can filter by country
    if (!("country" %in% names(d0)) && ("iso2c" %in% names(d0))) {
      d0 <- d0 %>% left_join(panel %>% distinct(iso2c, country), by = "iso2c")
    }
    if (!("iso2c" %in% names(d0)) && ("country" %in% names(d0))) {
      d0 <- d0 %>% left_join(panel %>% distinct(country, iso2c), by = "country")
    }
    
    validate(need("country" %in% names(d0), "Predictions data has no country/iso2c to match on."))
    
    # if the chosen pred_set columns don't exist, tell you
    missing_cols <- setdiff(cols, names(d0))
    validate(need(length(missing_cols) == 0,
                  paste("Missing columns for this prediction set:", paste(missing_cols, collapse = ", "))))
    
    d <- d0 %>%
      filter(country == input$country,
             year >= input$year_range[1],
             year <= input$year_range[2]) %>%
      select(year, any_of(cols)) %>%
      pivot_longer(cols = -year, names_to = "series", values_to = "value") %>%
      filter(!is.na(value), is.finite(value))
    
    validate(need(nrow(d) > 0, "No prediction data for this country/year range (or all values are NA)."))
    
    ggplot(d, aes(x = year, y = value, color = series)) +
      geom_line() +
      geom_point(size = 1.2) +
      scale_y_log10(labels = comma) +
      labs(x = NULL, y = "MMR (log scale)", color = NULL,
           subtitle = "Actual vs model predictions (sample)") +
      theme_minimal()
  })
  
  

  output$impPlot <- renderPlot({
    imp_use <- if (input$pred_set == "imp" && !is.null(imp_imp)) imp_imp else imp_cc
    req(imp_use)
    top <- imp_use %>%
      arrange(desc(Gain)) %>%
      slice_head(n = 12) %>%
      mutate(Feature = factor(Feature, levels = rev(Feature)))

    ggplot(top, aes(x = Feature, y = Gain)) +
      geom_col() +
      coord_flip() +
      labs(x = NULL, y = "Gain",
           subtitle = if (input$pred_set == "imp") "XGBoost feature importance (imputed predictors, top 12)" else "XGBoost feature importance (complete-case, top 12)") +
      theme_minimal()
  })
}

shinyApp(ui, server)
