library(shiny)
library(ggplot2)
library(shinyjs)  # For disabling input during test

ui <- fluidPage(
  useShinyjs(),  # Initialize shinyjs
  titlePanel("Crossover Study Timer with Stroop Task"),
  
  sidebarLayout(
    sidebarPanel(
      actionButton("btn_stroop", "Stroop Test", width = "100%"),
      br(), br(),
      actionButton("btn_analysis", "Analysis", width = "100%"),
      hr(),
      textOutput("screen_label"),
      width = 2
    ),
    
    mainPanel(
      uiOutput("main_screen")
    )
  )
)

server <- function(input, output, session) {
  
  rv <- reactiveValues(
    screen = "stroop",
    max_subjects = 4,
    current_subject = 1,
    subjects = data.frame(),
    current_period = 1,
    start_time = NULL,
    show_matrix = FALSE,
    matrix_words = NULL,
    matrix_colors = NULL,
    results = data.frame(
      Subject = integer(),
      Sequence = character(),
      Period = integer(),
      Treatment = character(),
      Time_sec = numeric(),
      stringsAsFactors = FALSE
    ),
    finished = FALSE
  )
  
  colors <- c("RED","BLUE","GREEN","YELLOW","ORANGE","PURPLE")
  
  # Sidebar navigation
  observeEvent(input$btn_stroop, { rv$screen <- "stroop" })
  observeEvent(input$btn_analysis, { rv$screen <- "analysis" })
  
  output$screen_label <- renderText({
    paste("Current screen:", ifelse(rv$screen=="stroop","Stroop Test","Analysis"))
  })
  
  # Main screen UI
  output$main_screen <- renderUI({
    if(rv$screen=="stroop"){
      if(rv$finished){
        fluidPage(
          h3("All subjects completed"),
          h4("Timing results"),
          tableOutput("results")
        )
      } else {
        fluidPage(
          fluidRow(
            column(4,
                   numericInput("num_subjects","Number of subjects", value=rv$max_subjects, min=1),
                   hr(),
                   textOutput("subject_ui"),
                   textOutput("sequence_ui"),
                   textOutput("treatment_ui"),
                   br(),
                   actionButton("start", "Start Test", class="btn-success"),
                   actionButton("stop", "Stop Test", class="btn-danger")
            ),
            column(8,
                   uiOutput("color_matrix")
            )
          ),
          hr(),
          h4("Timing results"),
          tableOutput("results")
        )
      }
      
    } else {
      # Analysis screen with menu
      fluidPage(
        h3("Analysis"),
        selectInput("plot_type", "Select plot type:",
                    choices = c("Boxplot","Histogram")),
        plotOutput("analysis_plot", height = "400px")
      )
    }
  })
  
  # Update max subjects when numeric input changes (only if not running test)
  observeEvent(input$num_subjects, {
    if(!rv$show_matrix){
      rv$max_subjects <- input$num_subjects
      rv$subjects <- data.frame()
      rv$current_subject <- 1
      rv$current_period <- 1
      rv$results <- rv$results[0,]
      rv$finished <- FALSE
    }
  })
  
  # Disable input during test
  observe({
    if(rv$show_matrix){
      shinyjs::disable("num_subjects")
    } else {
      shinyjs::enable("num_subjects")
    }
  })
  
  # Initialize subject sequences
  observe({
    for(i in 1:rv$max_subjects){
      if(!(i %in% rv$subjects$Subject)){
        seq <- sample(c("AB","BA"),1)
        rv$subjects <- rbind(rv$subjects,
                             data.frame(Subject=i, Sequence=seq, stringsAsFactors=FALSE))
      }
    }
  })
  
  # Display current subject info
  output$subject_ui <- renderText({
    req(rv$current_subject <= rv$max_subjects)
    paste("Current subject ID:", rv$current_subject)
  })
  
  output$sequence_ui <- renderText({
    seq <- rv$subjects$Sequence[rv$subjects$Subject==rv$current_subject]
    paste("Sequence:", seq)
  })
  
  output$treatment_ui <- renderText({
    if(rv$current_subject>rv$max_subjects) return("All subjects completed")
    seq <- rv$subjects$Sequence[rv$subjects$Subject==rv$current_subject]
    treatment <- if(seq=="AB"){if(rv$current_period==1) "A" else "B"} else {if(rv$current_period==1) "B" else "A"}
    paste("Current treatment:", treatment,"(Period", rv$current_period,")")
  })
  
  current_treatment <- reactive({
    req(rv$current_subject <= rv$max_subjects)
    seq <- rv$subjects$Sequence[rv$subjects$Subject==rv$current_subject]
    if(seq=="AB"){if(rv$current_period==1) "A" else "B"} else {if(rv$current_period==1) "B" else "A"}
  })
  
  # Start Stroop test
  observeEvent(input$start, {
    req(rv$current_subject <= rv$max_subjects)
    rv$start_time <- Sys.time()
    rv$show_matrix <- TRUE
    words <- sample(colors,36,replace=TRUE)
    treatment <- current_treatment()
    if(treatment=="A"){
      text_colors <- words
    } else {
      text_colors <- sapply(words,function(w) sample(setdiff(colors,w),1))
    }
    rv$matrix_words <- matrix(words,6,6)
    rv$matrix_colors <- matrix(text_colors,6,6)
  })
  
  # Stop Stroop test
  observeEvent(input$stop, {
    req(rv$start_time)
    subj <- rv$current_subject
    period <- rv$current_period
    seq <- rv$subjects$Sequence[rv$subjects$Subject==subj]
    treatment <- current_treatment()
    elapsed <- as.numeric(difftime(Sys.time(), rv$start_time, units="secs"))
    rv$results <- rbind(rv$results,
                        data.frame(Subject=subj, Sequence=seq,
                                   Period=period, Treatment=treatment,
                                   Time_sec=round(elapsed,2),
                                   stringsAsFactors=FALSE))
    rv$show_matrix <- FALSE
    rv$start_time <- NULL
    
    # Move to next period or next subject
    if(rv$current_period==1){
      rv$current_period <- 2
    } else {
      rv$current_subject <- rv$current_subject + 1
      rv$current_period <- 1
    }
    
    if(rv$current_subject>rv$max_subjects){
      rv$finished <- TRUE
    }
  })
  
  # Render Stroop matrix
  output$color_matrix <- renderUI({
    req(rv$show_matrix)
    tags$table(
      style="border-collapse:collapse;font-size:22px;text-align:center;background-color:lightgrey;",
      lapply(1:6,function(i){
        tags$tr(
          lapply(1:6,function(j){
            tags$td(
              rv$matrix_words[i,j],
              style=paste0(
                "border:1px solid black;padding:10px;width:60px;",
                "color:",tolower(rv$matrix_colors[i,j]),";"
              )
            )
          })
        )
      })
    )
  })
  
  # Analysis plot: Boxplot or Histogram
  output$analysis_plot <- renderPlot({
    req(nrow(rv$results) > 0)
    
    if(input$plot_type == "Boxplot"){
      ggplot(rv$results, aes(x = Treatment, y = Time_sec)) +
        geom_boxplot(fill = "lightblue", width = 0.6) +
        geom_jitter(width = 0.15, alpha = 0.5) +
        labs(title = "Duration by Treatment", x = "Treatment", y = "Duration (seconds)") +
        theme_minimal(base_size = 14)
      
    } else if(input$plot_type == "Histogram"){
      
      # Ensure Treatment factor with levels A above B
      rv$results$Treatment <- factor(rv$results$Treatment, levels = c("A","B"))
      
      ggplot(rv$results, aes(x = Time_sec, fill = Treatment)) +
        geom_histogram(binwidth = 1, alpha = 0.7, color = "black") +
        facet_grid(Treatment ~ ., scales = "free_y") +  # separate panels by Treatment
        labs(title = "Histogram of Duration by Treatment", x = "Duration (seconds)", y = "Count") +
        theme_minimal(base_size = 14) +
        theme(legend.position = "none")
    }
  })
  
  
  # Timing table
  output$results <- renderTable({
    req(rv$screen=="stroop")
    rv$results
  })
  
}

shinyApp(ui, server)
