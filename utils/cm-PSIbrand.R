# ---------------------------
# Project: PSI Schools
# Task: Stroop App
# PSI Brand
# ---------------------------

cm_PSIbrandUI <- function(id, pages){
  ns <- NS(id)
  
  # Generate nav_panel objects — navset_hidden renders no visible tab strip
  tab_panels <- lapply(pages, function(page) {
    nav_panel(
      title = page$label,
      value = page$id,
      div(
        style = "
        width: 100%;
        height: 70px;
        background-color: #2fbad1; 
        margin:0;
        padding:0;
      ",
        
        div(
          page$header,
          style = "
          background:#39BFD6; /* cyan */
          height:72px;
          display:flex;
          align-items:center;
          justify-content:center;
          color:#ffffff;
          font-size:30px;
          font-weight:300;
          flex-shrink:0;
        "
        )
      ),
      page$ui
    )
  })
  
  # Combine the static 'id' argument with our dynamic list of nav_panels
  tabset_args <- c(list(id = ns("main_tabs")), tab_panels)
  
  tagList(
    div(
      style = "
      display: flex;
      width: 100%;
      min-height: 100vh;
      margin: 0;
      padding: 0;
    ",
      
      # Left sidebar
      div(
        style = "
        width: 16.6667%;
        min-height: 100vh;
        background-color: #00628f;
        display: flex;
        flex-direction: column;
      ",
        
        # Navigation area grows with content
        div(
          style = "
          flex: 1 1 auto;
          display: flex;
          flex-direction: column;
          justify-content: center;
          align-items: center;
          width: 100%;
          padding: 20px 0;
        ",
          div(id = ns("custom_button_area"))
        ),
        
        # Logo area stays at bottom
        div(
          style = "
          flex: 0 0 auto;
          display: flex;
          justify-content: center;
          align-items: center;
          width: 100%;
          padding: 40px;
        ",
          img(
            src = "assets/PSI-logo.png",
            style = "width: 120px; height: 121px;"
          )
        )
      ),
      
      # Main content
      div(
        style = "
        flex: 1 1 auto;
        min-width: 0;
        min-height: 100vh;
        display: flex;
        flex-direction: column;
        overflow: hidden;
      ",
        
        div(
          style = "
          width: 100%;
          min-width: 0;
        ",
          do.call(navset_hidden, tabset_args)
        )
      )
    )
  )
}
