library(shiny)
library(bslib)

# find the csv file (works with . or _ in the file name)
files <- list.files(pattern = "^davao.*rainfall.*\\.csv$")
if (length(files) == 0) {
  stop("CSV not found. Put it in the same folder as app.R")
}

# read the data
data <- read.csv(files[1])

# change period to date
data$period <- as.Date(data$period)

# get the year and month
data$year <- format(data$period, "%Y")
data$month <- format(data$period, "%m")

# total rain per year
yearly <- aggregate(value ~ year, data = data, FUN = sum)

# soft warm colors
reds <- c("#C97064", "#D4877A", "#DE9E8F", "#E6B3A1", "#EDC7B5", "#F3D9C8")

ui <- page_navbar(
  title = "Davao Rainfall Dashboard",
  fillable = FALSE,
  header = tags$style(HTML("
    .navbar { background-color: white !important; border-bottom: 4px solid #C97064; }
    body, .navbar-brand, .nav-link, .card-header { color: black !important; }
  ")),

  # home tab
  nav_panel("Home",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        selectInput("year", "Select Year:", choices = c("All", yearly$year)),
        p("Pick a year to update the three boxes and the monthly chart.
          The selected year is also highlighted in the yearly chart."),
        p("2026 only has data up to November 19.")
      ),
      layout_columns(
        value_box(title = "Average Rain per Day",
                  value = textOutput("average"),
                  theme = value_box_theme(bg = "#E6B3A1", fg = "black")),
        value_box(title = "Highest Rain in One Day",
                  value = textOutput("highest"),
                  theme = value_box_theme(bg = "#EDC7B5", fg = "black")),
        value_box(title = "Rainy Days (1 mm and up)",
                  value = textOutput("rainy"),
                  theme = value_box_theme(bg = "#F3D9C8", fg = "black"))
      ),
      layout_columns(
        card(card_header("Total Rainfall per Year"),
             plotOutput("year_plot", height = "350px"),
             p("A taller bar means more rain in that year. 2026 is incomplete.")),
        card(card_header("Average Daily Rainfall per Month"),
             plotOutput("month_plot", height = "350px"),
             p("This shows the usual rain per day in each month.
               A blank month means there is no data."))
      )
    )
  ),

  # about tab
  nav_panel("About",
    layout_columns(
      col_widths = c(6, 6, 6, 6, 12),
      card(card_header("The Problem"),
           p("Thousands of daily rainfall records are hard to understand by just
             reading a table. Students, farmers and the community need a simple
             way to see when Davao usually gets more or less rain.")),
      card(card_header("The Solution"),
           p("This dashboard turns the records into key numbers and charts, with
             a year filter for comparing years. It shows past rainfall only and
             does not forecast the weather.")),
      card(card_header("Analytical Insights (all years)"),
           tags$ul(
             tags$li("May has the highest average rain, about 12.07 mm per day."),
             tags$li("August has the lowest average rain, about 4.62 mm per day."),
             tags$li("Among complete years, 2022 had the most rain (about 3,836 mm)
                     and 2016 had the least (about 1,468 mm)."),
             tags$li("Yearly rainfall goes up and down. 2025 was much higher than
                     2016, but the increase was not steady."),
             tags$li("2,859 of 3,976 days (about 72%) had at least 1 mm of rain."),
             tags$li("The median day had 3.5 mm while the average was 7.58 mm,
                     because some very rainy days pull the average up. The highest
                     was 126.1 mm on January 16, 2024.")
           )),
      card(card_header("Recommendations"),
           tags$ul(
             tags$li("Check and clean drainage before May, the month with the highest average rain."),
             tags$li("Farmers can plan water storage or irrigation for drier months such as August."),
             tags$li("Outdoor activities may be easier to plan in drier months, but still check the forecast."),
             tags$li("Be prepared for heavy rain at any time of year and follow official PAGASA advisories."),
             tags$li("Compare these results with PAGASA station records before making important decisions.")
           )),
      card(card_header("Data Source"),
           p(a("Open-Meteo Historical Weather API",
               href = "https://open-meteo.com/en/docs/historical-weather-api",
               target = "_blank")),
           p("Daily rainfall for Davao from January 1, 2016 to November 19, 2026.
             The values are modelled estimates, not rain gauge readings.
             mm means millimeters."))
    )
  )
)

server <- function(input, output) {

  # data of the selected year
  selected <- reactive({
    if (input$year == "All") {
      data
    } else {
      data[data$year == input$year, ]
    }
  })

  output$average <- renderText({
    paste(round(mean(selected()$value), 2), "mm")
  })

  output$highest <- renderText({
    paste(max(selected()$value), "mm")
  })

  output$rainy <- renderText({
    sum(selected()$value >= 1)
  })

  output$year_plot <- renderPlot({
    # if a year is selected, only that bar is dark
    if (input$year == "All") {
      colors <- "#C97064"
    } else {
      colors <- ifelse(yearly$year == input$year, "#C97064", "#F3D9C8")
    }
    barplot(yearly$value,
            names.arg = yearly$year,
            col = colors,
            las = 2,
            ylab = "Rainfall (mm)")
  })

  output$month_plot <- renderPlot({
    months <- factor(selected()$month, levels = sprintf("%02d", 1:12))
    monthly <- tapply(selected()$value, months, mean)
    barplot(monthly,
            names.arg = month.abb,
            col = reds,
            las = 2,
            ylab = "mm per day")
  })
}

shinyApp(ui, server)
