# chem-calc: Shiny web app
#
# Run locally: open this file in RStudio and click "Run App",
# or in the Console: shiny::runApp()
#
# Shiny automatically loads every file in the R/ folder, so the functions
# molar_mass(), count_atoms(), moles(), dilution(), ... are available here.

library(shiny)
library(bslib)


# ---- helpers ---------------------------------------------------------------

# Run `expr`; if it fails, show the error message in the app instead of crashing
show_errors <- function(expr) {
  tryCatch(expr, error = function(e) validate(conditionMessage(e)))
}

# Round for display, e.g. 249.6770000001 -> "249.677"
fmt <- function(x, digits = 4) {
  format(signif(x, digits + 2), big.mark = " ", scientific = FALSE, trim = TRUE)
}

formula_help <- helpText(
  "Examples: C6H12O6, Ca(OH)2, K4[Fe(CN)6], CuSO4·5H2O.",
  "For hydrates use ·, * or a dot."
)


# ---- user interface --------------------------------------------------------

ui <- page_navbar(
  title = "chem-calc",
  theme = bs_theme(bootswatch = "flatly"),

  # 1. molar mass --------------------------------------------------------------
  nav_panel(
    "Molar mass",
    layout_sidebar(
      sidebar = sidebar(
        textInput("mm_formula", "Chemical formula", value = "CuSO4·5H2O"),
        formula_help
      ),
      value_box(
        title = "Molar mass",
        value = textOutput("mm_value"),
        showcase = icon("flask")
      ),
      card(
        card_header("Composition"),
        tableOutput("mm_table")
      )
    )
  ),

  # 2. mass <-> moles ------------------------------------------------------------
  nav_panel(
    "Mass ↔ moles",
    layout_sidebar(
      sidebar = sidebar(
        textInput("mn_formula", "Chemical formula", value = "NaCl"),
        radioButtons("mn_direction", "Calculate",
                     choices = c("moles from mass" = "to_moles",
                                 "mass from moles" = "to_mass")),
        conditionalPanel(
          "input.mn_direction == 'to_moles'",
          numericInput("mn_mass", "Mass m (g)", value = 10, min = 0)
        ),
        conditionalPanel(
          "input.mn_direction == 'to_mass'",
          numericInput("mn_moles", "Amount n (mol)", value = 0.1, min = 0)
        )
      ),
      value_box(
        title = textOutput("mn_title"),
        value = textOutput("mn_value"),
        showcase = icon("scale-balanced")
      ),
      card(card_body(textOutput("mn_detail")))
    )
  ),

  # 3. prepare a solution ----------------------------------------------------------
  nav_panel(
    "Prepare a solution",
    layout_sidebar(
      sidebar = sidebar(
        textInput("sol_formula", "Chemical formula", value = "NaCl"),
        numericInput("sol_c", "Concentration c (mol/L)", value = 0.1, min = 0),
        numericInput("sol_V", "Volume V (mL)", value = 250, min = 0)
      ),
      value_box(
        title = "Weigh out",
        value = textOutput("sol_value"),
        showcase = icon("vial")
      ),
      card(card_body(textOutput("sol_detail")))
    )
  ),

  # 4. dilution ---------------------------------------------------------------------
  nav_panel(
    "Dilution",
    layout_sidebar(
      sidebar = sidebar(
        radioButtons("dil_solve", "Calculate (c₁V₁ = c₂V₂)",
                     choices = c("final volume V₂" = "V2",
                                 "stock volume V₁" = "V1",
                                 "final concentration c₂" = "c2",
                                 "stock concentration c₁" = "c1")),
        conditionalPanel("input.dil_solve != 'c1'",
          numericInput("dil_c1", "Stock concentration c₁", value = 2, min = 0)),
        conditionalPanel("input.dil_solve != 'V1'",
          numericInput("dil_V1", "Stock volume V₁", value = 10, min = 0)),
        conditionalPanel("input.dil_solve != 'c2'",
          numericInput("dil_c2", "Final concentration c₂", value = 0.5, min = 0)),
        conditionalPanel("input.dil_solve != 'V2'",
          numericInput("dil_V2", "Final volume V₂", value = 100, min = 0)),
        helpText("Use the same units for both concentrations and both volumes.")
      ),
      value_box(
        title = textOutput("dil_title"),
        value = textOutput("dil_value"),
        showcase = icon("droplet")
      ),
      card(card_body(textOutput("dil_detail")))
    )
  ),

  nav_spacer(),
  nav_item(tags$a(icon("github"), "Source code",
                  href = "https://github.com/smidovan/chem-calc", target = "_blank"))
)


# ---- server: the calculations ------------------------------------------------

server <- function(input, output, session) {

  # 1. molar mass
  mm_counts <- reactive({
    req(input$mm_formula)
    show_errors({
      molar_mass(input$mm_formula)          # also checks unknown elements
      count_atoms(input$mm_formula)
    })
  })

  output$mm_value <- renderText({
    counts <- mm_counts()
    paste(fmt(sum(atomic_masses[names(counts)] * counts)), "g/mol")
  })

  output$mm_table <- renderTable({
    counts <- mm_counts()
    masses <- atomic_masses[names(counts)] * counts
    data.frame(
      Element = names(counts),
      Atoms = as.integer(counts),
      `Atomic mass (g/mol)` = unname(atomic_masses[names(counts)]),
      `Mass (g/mol)` = unname(masses),
      `Mass fraction (%)` = unname(100 * masses / sum(masses)),
      check.names = FALSE
    )
  }, digits = 3)

  # 2. mass <-> moles
  output$mn_title <- renderText({
    if (input$mn_direction == "to_moles") "Amount of substance n" else "Mass m"
  })

  mn_result <- reactive({
    req(input$mn_formula)
    show_errors(
      if (input$mn_direction == "to_moles") {
        moles(input$mn_mass, input$mn_formula)
      } else {
        mass_from_moles(input$mn_moles, input$mn_formula)
      }
    )
  })

  output$mn_value <- renderText({
    unit <- if (input$mn_direction == "to_moles") "mol" else "g"
    paste(fmt(mn_result()), unit)
  })

  output$mn_detail <- renderText({
    M <- show_errors(molar_mass(input$mn_formula))
    if (input$mn_direction == "to_moles") {
      paste0("n = m / M = ", fmt(input$mn_mass), " g / ", fmt(M), " g/mol = ",
             fmt(mn_result()), " mol")
    } else {
      paste0("m = n · M = ", fmt(input$mn_moles), " mol · ", fmt(M),
             " g/mol = ", fmt(mn_result()), " g")
    }
  })

  # 3. prepare a solution
  sol_mass <- reactive({
    req(input$sol_formula)
    show_errors(
      mass_for_solution(c = input$sol_c, V = input$sol_V / 1000,  # mL -> L
                        M = input$sol_formula)
    )
  })

  output$sol_value <- renderText(paste(fmt(sol_mass()), "g"))

  output$sol_detail <- renderText({
    paste0("Dissolve ", fmt(sol_mass()), " g of ", input$sol_formula,
           " and fill up to ", fmt(input$sol_V), " mL to get a ",
           fmt(input$sol_c), " mol/L solution.")
  })

  # 4. dilution
  dil <- reactive({
    known <- list(c1 = input$dil_c1, V1 = input$dil_V1,
                  c2 = input$dil_c2, V2 = input$dil_V2)
    known[[input$dil_solve]] <- NULL          # this one will be calculated
    warning_text <- NULL
    result <- show_errors(
      withCallingHandlers(
        do.call(dilution, known),
        warning = function(w) {
          warning_text <<- conditionMessage(w)
          invokeRestart("muffleWarning")
        }
      )
    )
    list(value = result, warning = warning_text)
  })

  output$dil_title <- renderText({
    c(V2 = "Final volume V₂", V1 = "Stock volume V₁",
      c2 = "Final concentration c₂", c1 = "Stock concentration c₁")[[input$dil_solve]]
  })

  output$dil_value <- renderText(fmt(dil()$value))

  output$dil_detail <- renderText({
    d <- dil()
    if (!is.null(d$warning)) return(paste("Note:", d$warning))
    if (input$dil_solve == "V1") {
      paste0("Pipette ", fmt(d$value), " of the stock solution and fill up to ",
             fmt(input$dil_V2), ".")
    } else if (input$dil_solve == "V2") {
      paste0("Fill ", fmt(input$dil_V1), " of the stock solution up to ",
             fmt(d$value), ", i.e. add ", fmt(d$value - input$dil_V1), " of solvent.")
    } else {
      "c₁V₁ = c₂V₂"
    }
  })
}

shinyApp(ui, server)
