# ---------------------------
# Project: PSI Schools
# Task: Stroop App
# Button Styles
# ---------------------------

# This function registers the JS handler that activates the correct button
# when the server sends a "setActiveNavButton" message.

cm_buttonStyle <- function(id, button_names) {
  tags$script(HTML("
    $(document).on('click', '.nav-button', function() {
      $('.nav-button').removeClass('nav-button-active');
      $(this).addClass('nav-button-active');
    });
  "))
}

# Here is the Server component code
cm_buttonStyleServer <- function(id, selector, button_definitions) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Create the UI for the buttons, now correctly namespaced
    ui_to_insert <- tagList()
    for (i in seq_along(button_definitions)) {
      btn_id <- names(button_definitions)[i]
      btn_label <- button_definitions[[i]]
      ui_to_insert <- tagAppendChildren(
        ui_to_insert,
        actionButton(
          ns(btn_id),
          btn_label,
          class = if (i == 1) "nav-button nav-button-active" else "nav-button"
        ),
        br(), br()
      )
    }

    # Insert the namespaced buttons into the specified location
    insertUI(
      selector = selector,
      ui = ui_to_insert
    )
  })
}
