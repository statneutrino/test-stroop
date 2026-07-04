# ---------------------------
# Project: PSI Schools
# Task: Stroop App
# UI Definition
# ---------------------------

# Source your module files
rm(list = ls())
source("utils/packages.R")
source("utils/cm-buttonStyle.R")
source("utils/cm-PSIbrand.R")

# Add resources (logo, CSS, etc)
addResourcePath("assets", "www")

## Define UI segments for tab 1
patpag_ui <- page_fillable(
  
  div(
    
    class = "custom-box1",
    
    layout_columns(
      
      col_widths = c(4,8), 
      
      div(
        
        # class = "custom-box1",
        
        div("Set-up", class = "section-title"),
        
        br(),
        
        div(
          numericInput(
            "num_subjects", 
            "Number of participants:",
            value = 2,
            min = 1,
            max = 10
          )
        ),
        
        div(
          class = "custom-box2",
          div("Study Design:", class = "body-style"),
          checkboxInput("crossover", "Crossover", value = TRUE, width = '50%')
        ),
        
        div(
          actionButton("randomise", "Randomise", class = "stroop-btn")
        )
      ),
      
      div(
        class = "table_fmt-table",
        tableOutput("randomisation_table")
      )
    )
  )
)

## Define UI segments for tab 2
analytics_ui1 <- page_fillable(
  
  div(
    
    class = "custom-box1",
    
    div("Experiment", class = "section-title"),
    
    div(
      
      class = "body-line",
      
      div(
        textOutput("subject_ui"),
        textOutput("sequence_ui"),
        textOutput("treatment_ui"),
        
        br(),
        
        actionButton("start", "Start Test", class = "stroop_start-btn"),
        actionButton("stop", "Stop Test", class = "stroop_stop-btn")
      ),
      
      div(
        div(
          br(),
          uiOutput("color_matrix")
        )
      )
    )
  )
)

## Define UI segments for tab 3
analytics_ui2 <- page_fillable(
  
  div(
    
    class = "custom-box1",
    
    layout_columns(
      
      col_widths = c(5,7), 
      
      div(
        div("Results", class = "section-title"),
        
        br(),
        
        div(
          class = "table_fmt-table",
          
          div("Raw Data:", class = "body-style"),
          
          tableOutput("results_table")
        )
      ),
      
      div(
        div(plotOutput("analysis_hist", height = "250px")),
        br(),
        div(plotOutput("analysis_boxplot", height = "250px")),
        br(),
        div("Summary Table:", class = "body-style"),
        div(class = "summary-table", uiOutput("summary_table"))
      )
    )
  )
)

## Combine UI segments for all tabs
page_config <- list(
  
  list(
    id = "setup",
    label = "Set-Up",
    header = div(
      "Stroop Test",
      style = "font-weight: bold;"
    ),
    ui = tagList(patpag_ui)
  ),
  
  list(
    id = "experiment",
    label = "Experiment",
    header = "Stroop Test",
    ui = tagList(analytics_ui1)
  ),
  
  list(
    id = "results",
    label = "Results",
    header = "Stroop Test",
    ui = tagList(analytics_ui2)
  )
)

# Extract necessary info from page_config (no need to edit)
button_names <- sapply(page_config, `[[`, "id")
button_defs <- setNames(sapply(page_config, `[[`, "label"), button_names)

# Pass UI elements in page_config to the PSIbrandUI module.
ui <- fluidPage(
  
  shinyjs::useShinyjs(),
  
  theme = bslib::bs_theme(
    # bootswatch = "flatly"
  ),
  
  tags$head(
    tags$link(
      rel = "stylesheet", 
      type = "text/css", 
      href = "assets/styles.css"
    ),
    
    tags$script(HTML("
    Shiny.addCustomMessageHandler('setActivePlotButton', function(ids) {

      document.getElementById(ids[0]).classList.add('plot-btn-active');

      for(var i = 1; i < ids.length; i++) {
        document.getElementById(ids[i]).classList.remove('plot-btn-active');
      }

    });
  "))
  ),
  
  # Include button styles to generate CSS style
  # --- NOTE, cm_ prefix indicates a Custom Module ---
  cm_buttonStyle("nav_buttons", button_names = button_names),
  
  cm_PSIbrandUI("app1", pages = page_config)
)
