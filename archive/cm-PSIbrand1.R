# ---------------------------
# Project: PSI Schools
# Task: Template App
# PSI Brand
# ---------------------------

cm_PSIbrandUI <- function(id, pages){
  ns <- NS(id)
  
  # Generate nav_panel objects — navset_hidden renders no visible tab strip
  tab_panels <- lapply(pages, function(page) {
    nav_panel(
      title = page$label,
      value = page$id,
      fluidRow(
        div(
          style = "width: 100%; 
                  height: 70px; 
                  background-color: #2fbad1; 
                  margin:0; 
                  padding:0;",
          
          div(
            page$header,
            style = "background:#39BFD6; /* cyan */
        height:72px;
        display:flex;
        align-items:center;
        justify-content:center;
        color:#ffffff;
        font-size:30px;
        font-weight:300;
        flex-shrink:0;"
            
            # style = "text-align:center;
            #         font-size:30px;
            #         font-weight:200;
            #         color:white;
            #         line-height:70px;
            #         margin:0;
            #         padding:0;"
          )
          
          # h4(page$header, style = "text-align: center; font-size: 30px; 
          #    font-weight:200; color: white; line-height: 70px; margin: 0; padding: 0px;")
        )
      ),
      page$ui
    )
  })
  
  # Combine the static 'id' argument with our dynamic list of nav_panels
  tabset_args <- c(list(id = ns("main_tabs")), tab_panels)
  
  tagList(
    div(
      style = "margin-left: 0px;",     
      fluidRow( 
        column(
          2,
          fluidRow(
            div(
              style = "background-color: #00628f; height: 606px; display: flex; flex-direction: column; justify-content: center; align-items: center; width: 100%;",
              div(id = ns("custom_button_area"))
            )
          ),
          fluidRow(
            div(
              style = "background-color: #00628f; height: 168px; display: flex; flex-direction: column; justify-content: center; align-items: center; width: 100%; padding: 40px;",
              img(src = "assets/PSI-logo.png", style = "width: 120px; height: 121px;")
            )
          )
        ),
        column(
          10,
          # navset_hidden: tab content switchable programmatically, no visible tab strip
          do.call(navset_hidden, tabset_args)
        )
      )
    )
  )
}
