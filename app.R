library(shiny)
library(haven)
library(psych)

########################################################################


ui <- fluidPage(
  theme = bslib::bs_theme(bootswatch = "darkly"),
  titlePanel("Факторний аналіз"),
  sidebarLayout(
    sidebarPanel(

      fileInput(
        inputId = "file", "Завантажити файл даних SPSS",
        accept = c(".sav"), buttonLabel = "Знайдіть",
        placeholder = "не вказано"
      ),

      conditionalPanel(
        condition = "output.fileUploaded",

        # selectizeInput(
        #   inputId = "variables", "Select Variables for Factor Analysis",
        #   choices = NULL, multiple = TRUE
        # ),
        
        selectInput(
          inputId = "variables", "Оберіть змінні",
          choices = NULL, multiple = TRUE, size = 10, selectize = FALSE
        ),
        
        
        # Number of factors
        numericInput(
          inputId = "nfactors", "Кількість факторів", 
          value = 1, min = 1, max = 20
        ),
        
        # Rotation method
        selectInput(
          inputId = "rotation", "Метод обертання",
          choices = c("varimax", "oblimin", "promax", "none"),
          selected = "oblimin"
        ),
        
        # Method for factor extraction
        selectInput(
          inputId = "method", "Метод екстракції",
          choices = c("minres", "ml", "pa", "wls", "gls", "alpha"),
          selected = "minres"
        ),
        
        # Action button to run analysis
        actionButton(
          inputId = "analyze", "Виконати", 
          class = "btn-primary"
        )
      )
      
    ),

    mainPanel(
      tableOutput("variables"),
      verbatimTextOutput("factorSummary")
    )
  )
)

server <- function(input, output, session) {

  dataset <- reactiveVal(NULL)
  
  # Flag to indicate if file has been uploaded
  output$fileUploaded <- reactive({
    return(!is.null(dataset()))
  })
  
  outputOptions(output, "fileUploaded", suspendWhenHidden = FALSE)
  
  # Load the file when uploaded
  observeEvent(input$file, {
    req(input$file)
    
    # Read the SPSS file
    tryCatch({
      data <- read_spss(input$file$datapath)
      dataset(data)
      
      # Get numeric columns only
      numeric_cols <- names(data)[sapply(data, is.numeric)]

      # Update variable selector with numeric columns
      updateSelectizeInput(session, "variables", choices = numeric_cols)
      
    }, error = function(e) {
      showNotification(paste("Помилка завантаження:", e$message), type = "error")
    })
  })
  
  # Create a reactive expression to store analysis results
  analysisResults <- reactiveVal(NULL)
  
  # Run the factor analysis when the button is clicked
  observeEvent(input$analyze, {
    req(dataset(), input$variables, input$nfactors)
    
    # Validate that at least 2 variables are selected
    if (length(input$variables) < 3) {
      showNotification("Оберіть принаймні три змінні", type = "warning")
      return(NULL)
    }
    
    # Extract selected variables
    selected_data <- dataset()[, input$variables, drop = FALSE]
    
    # Perform factor analysis
    tryCatch({
      fa_result <- fa(
        r = selected_data, 
        nfactors = input$nfactors,
        rotate = input$rotation,
        fm = input$method
      )
      
      analysisResults(fa_result)
      
      showNotification(
        "Факторний аналіз успішно проведений",
        type = "message"
      )
      
    }, error = function(e) {
      showNotification(
        paste("Error in factor analysis:", e$message),
        type = "error"
      )
    })
  })

  # Factor summary output
  output$factorSummary <- renderPrint({
    req(analysisResults())
    print(analysisResults(), cut = 0.25, digits = 2)
  })

}

shinyApp(ui, server)
