library(shiny)
library(leaflet)
library(dplyr)
library(sf)
library(DBI)
library(RPostgres)
library(ggplot2)
library(base64enc)
library(stringr)
library(forcats)

db_conn <- function() {
  dbConnect(
    RPostgres::Postgres(),
    dbname = "khm_fdi_project",
    host = "localhost",
    port = 5432,
    user = "postgres",
    password = "cyd15"
  )
}

ui <- fluidPage(
  titlePanel("Map of FDI Projects in Cambodia"),
  tags$head(tags$style(HTML("
    .leaflet-popup-content {
      width: 600px !important;
    }
  "))),
  leafletOutput("cambodia_map", height = "800px")
)

server <- function(input, output, session) {
  library(forcats)
  
  con <- db_conn()
  
  provinces_geo <- st_read("geoBoundaries-KHM-ADM1_simplified.geojson", quiet = TRUE)
  provinces_geo$shapeName <- tolower(trimws(provinces_geo$shapeName))
  rename_map <- c(
    "ratanakiri province" = "Ratanak Kiri",
    "bantey meanchey"     = "Banteay Meanchey",
    "mondulkiri"          = "Mondul Kiri",
    "tbong khmum"         = "Tboung Khmum"
  )
  provinces_geo$shapeName <- recode(provinces_geo$shapeName, !!!rename_map)
  provinces_geo$shapeName <- str_to_title(provinces_geo$shapeName)
  
  project_counts <- dbGetQuery(con, "
    SELECT pr.province, COUNT(DISTINCT pp.fdi_id) AS num_projects
    FROM project_province pp
    LEFT JOIN province pr ON pp.province_id = pr.province_id
    GROUP BY pr.province
  ")
  
  sector_dist <- dbGetQuery(con, "
    SELECT pr.province, f.sector, COUNT(*) AS count
    FROM fdi_project f
    JOIN project_province pp ON f.fdi_id = pp.fdi_id
    JOIN province pr ON pp.province_id = pr.province_id
    GROUP BY pr.province, f.sector
  ")
  
  country_dist <- dbGetQuery(con, "
    SELECT pr.province, ic.country_name, COUNT(*) AS count
    FROM fdi_project f
    JOIN project_country pco ON f.fdi_id = pco.fdi_id
    JOIN investor_country ic ON pco.country_id = ic.country_id
    JOIN project_province pp ON f.fdi_id = pp.fdi_id
    JOIN province pr ON pp.province_id = pr.province_id
    GROUP BY pr.province, ic.country_name
  ")
  
  provinces_geo <- provinces_geo %>%
    left_join(project_counts, by = c("shapeName" = "province"))
  
  sector_colors <- c(
    "Agriculture" = "#7AFF41",
    "Commercial Real Estate" = "#8FA6BD",
    "Energy" = "#C6C238",
    "Financial" = "#72A97A",
    "Industrial Development" = "#B2AFA1",
    "Infrastructure" = "#7790AB",
    "Mining Industry" = "#A48F6A",
    "Tourism" = "#FF7192"
  )
  
  country_colors <- c(
    "China" = "#E40120",
    "Thailand" = "#FF77EA",
    "USA" = "#2445FF",
    "Vietnam" = "#FFB744",
    "Hong Kong" = "#00D9C3",
    "Japan" = "#C7BBBE",
    "Taiwan" = "#9E5BFE",
    "Singapore" = "#FFE551",
    "South Korea" = "#CEBAFD",
    "Malaysia" = "#4EA46C",
    "France" = "#7ED2FD",
    "Other" = "#999999"
  )
  
  popup_content <- lapply(provinces_geo$shapeName, function(prov) {
    n_proj <- project_counts$num_projects[match(prov, project_counts$province)]
    if (is.na(n_proj)) n_proj <- 0
    
    # Sector chart
    sector_data <- sector_dist %>%
      filter(province == prov) %>%
      arrange(desc(count))
    sector_data$sector <- factor(sector_data$sector, levels = sector_data$sector)
    
    p1 <- ggplot()
    if (nrow(sector_data) > 0) {
      p1 <- ggplot(sector_data, aes(x = "", y = count, fill = sector)) +
        geom_bar(stat = "identity", width = 1) +
        coord_polar(theta = "y") +
        scale_fill_manual(values = sector_colors) +
        theme_void() +
        theme(
          legend.position = "right",
          legend.title = element_blank(),
          legend.text = element_text(size = 14, face = "bold")
        )
    }
    
    # Country chart
    country_data <- country_dist %>%
      filter(province == prov) %>%
      arrange(desc(count))
    country_data$country_name <- factor(country_data$country_name, levels = country_data$country_name)
    
    p2 <- ggplot()
    if (nrow(country_data) > 0) {
      p2 <- ggplot(country_data, aes(x = "", y = count, fill = country_name)) +
        geom_bar(stat = "identity", width = 1) +
        coord_polar(theta = "y") +
        scale_fill_manual(values = country_colors) +
        theme_void() +
        theme(
          legend.position = "right",
          legend.title = element_blank(),
          legend.text = element_text(size = 14, face = "bold")
        )
    }
    
    # Convert to base64
    p1_file <- tempfile(fileext = ".png")
    ggsave(p1_file, plot = p1, width = 6.5, height = 5, dpi = 120)
    p1_base64 <- base64enc::dataURI(file = p1_file, mime = "image/png")
    
    p2_file <- tempfile(fileext = ".png")
    ggsave(p2_file, plot = p2, width = 6.5, height = 5, dpi = 120)
    p2_base64 <- base64enc::dataURI(file = p2_file, mime = "image/png")
    
    paste0(
      "<b>", prov, "</b><br>",
      "Projects: ", n_proj, "<br>",
      "<div style='display:flex; gap:10px; justify-content:center'>",
      "<img src='", p1_base64, "' width='280'>",
      "<img src='", p2_base64, "' width='280'>",
      "</div>"
    )
  })
  
  output$cambodia_map <- renderLeaflet({
    leaflet(provinces_geo) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addPolygons(
        fillColor = ~colorNumeric("YlGnBu", provinces_geo$num_projects)(num_projects),
        fillOpacity = 0.7,
        weight = 1,
        color = "#666",
        label = ~shapeName,
        popup = popup_content
      )
  })
  
  onStop(function() dbDisconnect(con))
}

shinyApp(ui, server)
