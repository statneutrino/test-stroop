# ---------------------------
# Project: PSI Schools
# Task: Stroop App
# Server Definition
# ---------------------------

server <- function(input, output, session) {
  
  # ---------------------------
  # Constants
  # ---------------------------
  page_ids <- c("setup", "experiment", "results")
  colors <- c("RED", "BLUE", "GREEN", "YELLOW", "ORANGE", "PURPLE")
  
  # ---------------------------
  # Initialization
  # ---------------------------
  rv <- reactiveValues(
    page = "setup",
    max_subjects = 2,
    subjects = data.frame(),
    current_subject = 1,
    current_period = 1,
    start_time = NULL,
    show_matrix = FALSE,
    matrix_words = NULL,
    matrix_colors = NULL,
    results = data.frame(
      Participant = integer(),
      Period = integer(),
      Group = character(),
      Time_sec = numeric(),
      stringsAsFactors = FALSE
    ),
    finished = FALSE
  )
  
  # ---------------------------
  # Randomisation
  # ---------------------------
  observeEvent(input$randomise, {
    
    shinyjs::enable("start")
    shinyjs::enable("stop")
    
    rv$max_subjects <- as.numeric(input$num_subjects)
    
    # ---------------------------
    # Crossover design
    # Each participant receives both A and B
    # across two periods: AB or BA
    # ---------------------------
    if (isTRUE(input$crossover)) {
      
      base_seq <- sample(c("AB", "BA"), rv$max_subjects, replace = TRUE)
      
      rv$subjects <- do.call(
        rbind,
        lapply(seq_len(rv$max_subjects), function(i) {
          
          if (base_seq[i] == "AB") {
            groups <- c("A", "B")
          } else {
            groups <- c("B", "A")
          }
          
          data.frame(
            Participant = c(i, i),
            Period = c(1, 2),
            Group = groups,
            Sequence = base_seq[i],
            stringsAsFactors = FALSE
          )
        })
      )
      
    } else {
      
      # ---------------------------
      # Parallel / non-crossover design
      # Each participant receives only one group
      # in one period
      # ---------------------------
      groups <- sample(c("A", "B"), rv$max_subjects, replace = TRUE)
      
      rv$subjects <- data.frame(
        Participant = seq_len(rv$max_subjects),
        Period = 1,
        Group = groups,
        Sequence = groups,
        stringsAsFactors = FALSE
      )
    }
    
    rv$current_subject <- 1
    rv$current_period <- 1
    rv$results <- rv$results[0, ]
    rv$show_matrix <- FALSE
    rv$start_time <- NULL
    rv$finished <- FALSE
  })
  
  # default randomization on launch
  observeEvent(TRUE, {
    isolate({
      if (nrow(rv$subjects) == 0) {
        rv$max_subjects <- 2
        
        rv$subjects <- data.frame(
          Participant = c(1,1,2,2),
          Period = c(1,2,1,2),
          Group = c("A","B","B","A"),
          Sequence = c("AB","AB","BA","BA"),
          stringsAsFactors = FALSE
        )
      }
    })
  }, once = TRUE)
  
  # ---------------------------
  # Helpers
  # ---------------------------
  current_row <- reactive({
    req(nrow(rv$subjects) > 0)
    
    rv$subjects[
      rv$subjects$Participant == rv$current_subject &
        rv$subjects$Period == rv$current_period,
    ]
  })
  
  current_group <- reactive({
    req(nrow(current_row()) > 0)
    current_row()$Group[1]
  })
  
  current_sequence <- reactive({
    req(nrow(current_row()) > 0)
    current_row()$Sequence[1]
  })
  
  # ---------------------------
  # Outputs: setup
  # ---------------------------
  output$randomisation_table <- renderTable({
    
    req(nrow(rv$subjects) > 0)
    
    tbl <- rv$subjects[, c("Participant", "Period", "Group")]
    
    tbl$Participant <- as.character(tbl$Participant)
    tbl$Period <- as.character(tbl$Period)
    
    tbl
    
  },
  rownames = FALSE,
  width = "100%",
  align = "ccc"
  )
  
  # ---------------------------
  # Start test - start
  # ---------------------------
  observeEvent(input$start, {
    req(nrow(rv$subjects) > 0)
    req(!rv$finished)
    req(!rv$show_matrix)
    
    rv$start_time <- Sys.time()
    rv$show_matrix <- TRUE
    
    words <- sample(colors, 20, replace = TRUE)
    group <- current_group()
    
    if (group == "A") {
      text_colors <- words
    } else {
      text_colors <- sapply(
        words,
        function(w) sample(setdiff(colors, w), 1)
      )
    }
    
    rv$matrix_words <- matrix(words, nrow = 4, ncol = 5)
    rv$matrix_colors <- matrix(text_colors, nrow = 4, ncol = 5)
  })
  
  # ---------------------------
  # Stop test - stop
  # ---------------------------
  observeEvent(input$stop, {
    req(rv$start_time)
    req(!rv$finished)
    
    elapsed <- as.numeric(
      difftime(Sys.time(), rv$start_time, units = "secs")
    )
    
    rv$results <- rbind(
      rv$results,
      data.frame(
        Participant = rv$current_subject,
        Period = rv$current_period,
        Group = current_group(),
        Time_sec = round(elapsed, 1),
        stringsAsFactors = FALSE
      )
    )
    
    rv$show_matrix <- FALSE
    rv$start_time <- NULL
    
    if (isTRUE(input$crossover)) {
      
      if (rv$current_period == 1) {
        rv$current_period <- 2
      } else {
        if (rv$current_subject < rv$max_subjects) {
          rv$current_subject <- rv$current_subject + 1
          rv$current_period <- 1
        } else {
          rv$finished <- TRUE
        }
      }
      
    } else {
      
      if (rv$current_subject < rv$max_subjects) {
        rv$current_subject <- rv$current_subject + 1
        rv$current_period <- 1
      } else {
        rv$finished <- TRUE
      }
    }
  })
  
  # ---------------------------
  # Subject Counter
  # ---------------------------
  output$subject_ui <- renderText({
    req(rv$current_subject <= rv$max_subjects)
    
    if (rv$finished) {return("All subjects completed! Go to 'Results' tab to view results, or 'Set-Up' to start over by clicking the 'Randomise' button.")}
    
    paste("Current subject ID:", rv$current_subject)
  })
  
  output$sequence_ui <- renderText({

    if (rv$finished) {return("")}
    
    seq <- rv$subjects$Sequence[rv$subjects$Participant == rv$current_subject]
    
    paste("Sequence:", seq[1])
  })
  
  output$group_ui <- renderText({

    if (rv$finished) {return("")}
    
    paste(
      "Current Group:", current_group(), "(Period", rv$current_period, ")"
    )
  })
  
  
  observe({
    if (rv$finished) {
      shinyjs::disable("start")
      shinyjs::disable("stop")
    }
  })
  
  # ---------------------------
  # Stroop color matrix
  # ---------------------------
  output$color_matrix <- renderUI({
    
    if (!rv$show_matrix) {
      return(
        div("Click Start Test to display the Stroop words.")
      )
    }
    
    tags$table(
      class = "stroop-table",
      lapply(1:4, function(i) {
        tags$tr(
          lapply(1:5, function(j) {
            tags$td(
              rv$matrix_words[i, j],
              style = paste0(
                "color:", tolower(rv$matrix_colors[i, j]), ";"
              )
            )
          })
        )
      })
    )
  })
  
  # ---------------------------
  # Results table
  # ---------------------------
  output$results_table <- renderTable({
    
    req(nrow(rv$results) > 0)
    
    tbl <- rv$results
    
    tbl$Participant <- as.character(tbl$Participant)
    tbl$Period <- as.character(tbl$Period)
    tbl$Time_sec <- sprintf("%.1f", tbl$Time_sec)
    
    names(tbl)[names(tbl) == "Time_sec"] <- "Time (sec)"
    
    tbl
    
  },
  rownames = FALSE,
  width = "100%",
  align = "cccc"
  )
  
  # ---------------------------
  # Plot (Histogram)
  # ---------------------------
  
  cols <- c("A" = "#E76F51", "B" = "#2A9D8F")
  
  output$analysis_hist <- renderPlot({
    req(nrow(rv$results) > 0)
    
    ggplot(rv$results, aes(x = Time_sec, fill = Group)) +
      geom_histogram(bins = 24, alpha = 0.7, color = "grey35") +
      facet_wrap(~Group, ncol = 1, scales = "fixed") +
      scale_fill_manual(values = cols) +
      labs(title = "Histogram of Duration by Group", x = "Duration (seconds)", y = "Frequency") +
      theme_minimal(base_size = 11) +
      theme(
        legend.position = "none",
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        axis.text = element_text(color = "grey40"),
        plot.margin = margin(5, 10, 0, 10),
        strip.text = element_text(size = 12),
        plot.background = element_rect(
          colour = "#7A7A7A",
          fill = NA,
          linewidth = 1
        ),
        plot.title = element_text(
          hjust = 0.5,      # center
          face = "bold"     # bold
        )
      )
  })
  
  # ---------------------------
  # Plot (Box-plot)
  # ---------------------------
  output$analysis_boxplot <- renderPlot({
    req(nrow(rv$results) > 0)
    
    ggplot(rv$results, aes(x = Group, y = Time_sec)) +
      geom_boxplot(fill = "lightblue", width = 0.6) +
      geom_jitter(width = 0.15, alpha = 0.5) +
      labs(title = "Boxplot of Duration by Group", x = "Group", y = "Duration (seconds)") +
      theme_minimal(base_size = 11) + 
      theme(
        plot.background = element_rect(
          colour = "#7A7A7A",
          fill = NA,
          linewidth = 1
        ),
        # panel.border = element_rect(
        #   colour = "#7A7A7A",
        #   fill = NA,
        #   linewidth = 0.8
        # ),
        strip.text = element_text(size = 12),
        plot.title = element_text(
          hjust = 0.5,      # center
          face = "bold"     # bold
        )
      )
  })
  
  # ---------------------------
  # Summary table
  # ---------------------------
  output$summary_table <- renderUI({
    req(nrow(rv$results) > 0)
    
    dat <- rv$results
    
    make_stats <- function(group) {
      x <- dat$Time_sec[dat$Group == group]
      
      if (length(x) == 0) {
        return(c("-", "-", "-", "-", "-"))
      }
      
      c(
        length(unique(dat$Participant[dat$Group == group])),
        sprintf("%.1f", mean(x)),
        sprintf("%.1f", median(x)),
        sprintf("%.1f", diff(range(x))),
        sprintf("%.1f", IQR(x))
      )
    }
    
    a <- make_stats("A")
    b <- make_stats("B")
    
    tags$table(
      class = "summary-table",
      
      tags$tr(
        tags$th(""),
        tags$th(""),
        tags$th("Group A"),
        tags$th("Group B")
      ),
      
      tags$tr(
        class = "summary-row-line",
        tags$td(colspan = 2, "Number of Participants"),
        tags$td(class = "summary-value", a[1]),
        tags$td(class = "summary-value", b[1])
      ),
      
      tags$tr(
        class = "summary-row-line",
        tags$td("Average"),
        tags$td("Mean"),
        tags$td(a[2]),
        tags$td(b[2])
      ),
      
      tags$tr(
        tags$td(""),
        tags$td("Median"),
        tags$td(a[3]),
        tags$td(b[3])
      ),
      
      tags$tr(
        class = "summary-row-line",
        tags$td("Spread"),
        tags$td("Range"),
        tags$td(a[4]),
        tags$td(b[4])
      ),
      
      tags$tr(
        tags$td(""),
        tags$td("Interquartile Range (IQR)"),
        tags$td(a[5]),
        tags$td(b[5])
      )
    )
  })

  # ---------------------------
  # Interactivity of Tabs
  # ---------------------------
  button_defs <- c(
    setup = "Set-Up",
    experiment = "Experiment",
    results = "Results"
  )
  
  cm_buttonStyleServer(
    id = "nav_buttons", 
    selector = "#app1-custom_button_area",
    button_definitions = button_defs
  )
  
  lapply(names(button_defs), function(page_id) {
    
    observeEvent(input[[paste0("nav_buttons-", page_id)]], {
      
      updateTabsetPanel(
        session, 
        inputId = "app1-main_tabs",
        selected = page_id
      )
      
      session$sendCustomMessage("setActiveNavButton", page_id)
    })
  })
  
  
  observe({
    session$sendCustomMessage("setActiveNavButton", "setup")
  })
}
