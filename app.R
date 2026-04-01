library(shiny)
library(dplyr)
library(googlesheets4)

options(gargle_oauth_email = TRUE)
gs4_deauth()

sheet_id <- "1yFRDR6yFnIcrBSK9xicMOSFcf53drC9oAGzhbZ1b9Hw"

form_link <- "https://docs.google.com/forms/d/e/1FAIpQLSda39Ww6jfuTjGubUGH1l7US1YURY6RAp3ktpy5KBQ2uDoBog/viewform"

ui <- fluidPage(
  
  titlePanel("📚 Campus Resource Exchange System"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      h4("🔍 Filter Notebooks"),
      
      selectInput("filter_course", "Select Course", choices = NULL),
      selectInput("filter_sem", "Select Semester", choices = NULL),
      
      br(),
      
      tags$a(
        href = form_link,
        target = "_blank",
        class = "btn btn-primary",
        "➕ Add Your Notebook"
      )
      
    ),
    
    mainPanel(
      
      h3("📊 Availability"),
      textOutput("count"),
      
      br(),
      h4("📋 Student Details"),
      tableOutput("filtered_table"),
      
      br(),
      plotOutput("plot")
    )
  )
)

server <- function(input, output, session) {
  
  # 🔹 Load data ONCE (no auto refresh)
  data <- reactiveVal()
  
  observe({
    df <- read_sheet(sheet_id, sheet = "Form Responses 3")
    colnames(df) <- trimws(colnames(df))
    data(df)
    
    df <- df %>%
      mutate(Display = paste(`Course code`, "-", Subject))
    
    updateSelectInput(session, "filter_course",
                      choices = setNames(df$`Course code`, df$Display))
    
    updateSelectInput(session, "filter_sem",
                      choices = unique(na.omit(df$Semester)))
  })
  
  # 🔹 Filter
  filtered <- reactive({
    req(input$filter_course, input$filter_sem)
    
    data() %>%
      filter(`Course code` == input$filter_course,
             as.character(Semester) == as.character(input$filter_sem))
  })
  
  # 🔹 Count
  output$count <- renderText({
    paste("Total Available:", nrow(filtered()))
  })
  
  # 🔹 Table
  output$filtered_table <- renderTable({
    
    df <- filtered()
    
    if (nrow(df) == 0) {
      return(data.frame(Message = "No data found"))
    }
    
    df %>%
      select(`Student Name`, `phone number`, `Hostel number`)
  })
  
  # 🔹 Graph
  output$plot <- renderPlot({
    
    df <- filtered()
    
    if (nrow(df) > 0) {
      barplot(
        nrow(df),
        names.arg = input$filter_course,
        main = "Available Notebooks",
        ylab = "Count",
        col = "blue"
      )
    }
  })
}

shinyApp(ui = ui, server = server)