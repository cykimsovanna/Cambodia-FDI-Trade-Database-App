library(shiny)
library(DBI)
library(dplyr)
library(RSQLite)
library(DT)

db_conn <- function() {
  dbConnect(
    RSQLite::SQLite(),
    "khm_fdi.sqlite"
  )
}

ui <- fluidPage(
  titlePanel("FDI Projects in Cambodia"),
  sidebarLayout(
    sidebarPanel(
      selectInput("country_filter", "Investor Country:",
                  choices = c("All"), selected = "All"),
      selectInput("sector_filter", "Economic Sector:",
                  choices = c("All"), selected = "All"),
      actionButton("apply_filters", "Apply Filters")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("All Projects", dataTableOutput("fdi_table")),
        tabPanel("Projects by Country", dataTableOutput("country_projects_table")),
        tabPanel("Projects by Sector", dataTableOutput("sector_projects_table")),
        tabPanel("Projects by Province", dataTableOutput("province_projects_table"))
      )
    )
  )
)

server <- function(input, output, session) {
  con <- db_conn()
  
  observe({
    countries <- dbGetQuery(con, "SELECT DISTINCT country_name FROM investor_country ORDER BY country_name")
    updateSelectInput(session, "country_filter", choices = c("All", countries$country_name))
    
    sectors <- dbGetQuery(con, "SELECT DISTINCT sector FROM fdi_project ORDER BY sector")
    updateSelectInput(session, "sector_filter", choices = c("All", sectors$sector))
  })
  
  filtered_projects <- reactive({
    query <- "
      SELECT 
        f.sector, 
        f.project, 
        f.investment, 
        f.job_creation,
        GROUP_CONCAT(DISTINCT c.company) AS companies,
        GROUP_CONCAT(DISTINCT ic.country_name) AS countries,
        GROUP_CONCAT(DISTINCT p.province) AS provinces
      FROM fdi_project f
      LEFT JOIN project_company pc ON f.fdi_id = pc.fdi_id
      LEFT JOIN company c ON pc.company_id = c.company_id
      LEFT JOIN project_country pco ON f.fdi_id = pco.fdi_id
      LEFT JOIN investor_country ic ON pco.country_id = ic.country_id
      LEFT JOIN project_province pp ON f.fdi_id = pp.fdi_id
      LEFT JOIN province p ON pp.province_id = p.province_id
      GROUP BY f.fdi_id, f.sector, f.project, f.investment, f.job_creation
    "
    df <- dbGetQuery(con, query)
    
    colnames(df) <- c(
      "Economic Sector",
      "Development Project",
      "Amount of Investment (in millions USD)",
      "Job Creation",
      "Companies",
      "Country of Origin",
      "Location of Investment"
    )
    
    if (input$country_filter != "All") {
      df <- df %>% filter(grepl(input$country_filter, `Country of Origin`))
    }
    if (input$sector_filter != "All") {
      df <- df %>% filter(`Economic Sector` == input$sector_filter)
    }
    
    df
  })
  
  # Main Projects Table
  output$fdi_table <- renderDataTable({
    input$apply_filters
    isolate({
      df <- filtered_projects()
      colnames(df) <- c(
        "Economic Sector",
        "Development Project",
        "Amount of Investment (in millions USD)",
        "Job Creation",
        "Companies",
        "Country of Origin",
        "Location of Investment"
      )
      datatable(df, options = list(scrollX = TRUE))
    })
  })
  
  # Projects by Country
  output$country_projects_table <- renderDataTable({
    df <- dbGetQuery(con, "
      SELECT 
        ic.country_name,
        COUNT(DISTINCT pco.fdi_id) AS num_projects
      FROM project_country pco
      LEFT JOIN investor_country ic ON pco.country_id = ic.country_id
      GROUP BY ic.country_name
      ORDER BY num_projects DESC
    ")
    colnames(df) <- c("Country of Origin", "Number of Projects")
    datatable(df, options = list(pageLength = 11))
  })
  
  # Projects by Sector
  output$sector_projects_table <- renderDataTable({
    df <- dbGetQuery(con, "
      SELECT 
        sector,
        COUNT(DISTINCT fdi_id) AS num_projects
      FROM fdi_project
      GROUP BY sector
      ORDER BY num_projects DESC
    ")
    colnames(df) <- c("Economic Sector", "Number of Projects")
    datatable(df, options = list(pageLength = 8))
  })
  
  # Projects by Province
  output$province_projects_table <- renderDataTable({
    df <- dbGetQuery(con, "
      SELECT 
        pr.province,
        COUNT(DISTINCT pp.fdi_id) AS num_projects
      FROM project_province pp
      LEFT JOIN province pr ON pp.province_id = pr.province_id
      GROUP BY pr.province
      ORDER BY num_projects DESC
    ")
    colnames(df) <- c("Province", "Number of Projects")
    datatable(df, options = list(pageLength = 21))
  })
  
  onStop(function() {
    dbDisconnect(con)
  })
}

shinyApp(ui = ui, server = server)