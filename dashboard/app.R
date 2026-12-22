library(shiny)
library(ggplot2)
library(DT)

find_data_file <- function() {
  candidates <- c(
    file.path("..", "Cleaned_Dataset", "cleaned_cholera_data.csv"),
    file.path("Cleaned_Dataset", "cleaned_cholera_data.csv")
  )
  existing <- candidates[file.exists(candidates)]

  if (length(existing) == 0) {
    stop(
      "Cleaned dataset not found. Run the app from the dashboard or ",
      "repository directory; expected Cleaned_Dataset/cleaned_cholera_data.csv."
    )
  }

  existing[[1]]
}

data <- read.csv(
  find_data_file(),
  check.names = FALSE,
  stringsAsFactors = FALSE,
  na.strings = c("", "NA")
)

required_columns <- c("Year", "Age", "County", "Sex", "Outcome (A/D)")
missing_columns <- setdiff(required_columns, names(data))
if (length(missing_columns) > 0) {
  stop("Cleaned dataset is missing required columns: ",
       paste(missing_columns, collapse = ", "))
}

data$Year <- suppressWarnings(as.integer(as.numeric(data$Year)))
data$Age <- suppressWarnings(as.numeric(data$Age))
data$County <- tools::toTitleCase(tolower(trimws(as.character(data$County))))

years <- sort(unique(data$Year[!is.na(data$Year)]))
counties <- sort(unique(data$County[!is.na(data$County) & nzchar(data$County)]))
sexes <- sort(unique(as.character(data$Sex[!is.na(data$Sex)])))
outcomes <- sort(unique(as.character(data[["Outcome (A/D)"]][!is.na(data[["Outcome (A/D)"]])])))

ui <- fluidPage(
  titlePanel("Cholera cases dashboard"),
  p(
    "Explore the cleaned, deidentified cholera line list. ",
    "Counts reflect records in the dataset, not population-adjusted rates."
  ),
  sidebarLayout(
    sidebarPanel(
      h4("Filters"),
      selectizeInput("years", "Year", choices = years, selected = years, multiple = TRUE),
      selectizeInput("counties", "County", choices = counties, selected = counties, multiple = TRUE),
      selectizeInput("sexes", "Sex", choices = sexes, selected = sexes, multiple = TRUE),
      selectizeInput("outcomes", "Outcome", choices = outcomes, selected = outcomes, multiple = TRUE)
    ),
    mainPanel(
      fluidRow(
        column(3, wellPanel(h4("Records"), textOutput("record_count"))),
        column(3, wellPanel(h4("Deaths recorded"), textOutput("death_count"), textOutput("death_share"))),
        column(3, wellPanel(h4("Median age"), textOutput("median_age"))),
        column(3, wellPanel(h4("Female share"), textOutput("female_share"),
                            p("Among records marked M or F")))
      ),
      fluidRow(
        column(6, h3("Records by year"), plotOutput("year_plot")),
        column(6, h3("Top counties"), plotOutput("county_plot"))
      ),
      fluidRow(
        column(6, h3("Age distribution"), plotOutput("age_plot")),
        column(6, h3("Recorded outcomes"), plotOutput("outcome_plot"))
      ),
      h3("View filtered records"),
      DTOutput("records_table")
    )
  )
)

server <- function(input, output, session) {
  filtered_data <- reactive({
    data[
      !is.na(data$Year) & data$Year %in% as.integer(input$years) &
        !is.na(data$County) & data$County %in% input$counties &
        !is.na(data$Sex) & as.character(data$Sex) %in% input$sexes &
        !is.na(data[["Outcome (A/D)"]]) &
        as.character(data[["Outcome (A/D)"]]) %in% input$outcomes,
      ,
      drop = FALSE
    ]
  })

  output$record_count <- renderText({
    format(nrow(filtered_data()), big.mark = ",")
  })

  output$death_count <- renderText({
    records <- filtered_data()
    format(sum(records[["Outcome (A/D)"]] == "D", na.rm = TRUE), big.mark = ",")
  })

  output$death_share <- renderText({
    records <- filtered_data()
    share <- if (nrow(records) > 0) {
      sum(records[["Outcome (A/D)"]] == "D", na.rm = TRUE) / nrow(records)
    } else {
      0
    }
    sprintf("%.1f%% of records", 100 * share)
  })

  output$median_age <- renderText({
    age <- median(filtered_data()$Age, na.rm = TRUE)
    if (is.na(age)) "N/A" else sprintf("%.0f years", age)
  })

  output$female_share <- renderText({
    sex <- as.character(filtered_data()$Sex)
    known_sex <- sex[sex %in% c("M", "F")]
    if (length(known_sex) == 0) {
      "N/A"
    } else {
      sprintf("%.1f%%", 100 * sum(known_sex == "F") / length(known_sex))
    }
  })

  output$year_plot <- renderPlot({
    records <- filtered_data()
    validate(need(nrow(records) > 0, "No records match the selected filters."))
    yearly <- as.data.frame(table(records$Year))
    names(yearly) <- c("Year", "Records")
    yearly$Year <- as.integer(as.character(yearly$Year))
    ggplot(yearly, aes(x = Year, y = Records)) +
      geom_line(color = "#2878B5") +
      geom_point(color = "#2878B5") +
      labs(x = "Year", y = "Records") +
      theme_minimal()
  })

  output$county_plot <- renderPlot({
    records <- filtered_data()
    validate(need(nrow(records) > 0, "No records match the selected filters."))
    counts <- sort(table(records$County), decreasing = TRUE)
    counts <- head(counts, 10)
    county_data <- data.frame(
      County = names(counts),
      Records = as.integer(counts),
      row.names = NULL
    )
    ggplot(county_data, aes(x = reorder(County, Records), y = Records)) +
      geom_col(fill = "#2878B5") +
      coord_flip() +
      labs(x = NULL, y = "Records") +
      theme_minimal()
  })

  output$age_plot <- renderPlot({
    records <- filtered_data()
    validate(need(nrow(records) > 0, "No records match the selected filters."))
    age <- records$Age[!is.na(records$Age)]
    validate(need(length(age) > 0, "No age values are available for this selection."))
    age_group <- cut(
      age,
      breaks = seq(0, 120, by = 10),
      right = FALSE,
      labels = paste0(seq(0, 110, by = 10), "-", seq(9, 119, by = 10))
    )
    age_data <- as.data.frame(table(age_group))
    names(age_data) <- c("Age group", "Records")
    ggplot(age_data, aes(x = `Age group`, y = Records)) +
      geom_col(fill = "#2878B5") +
      labs(x = "Age (years)", y = "Records") +
      theme_minimal()
  })

  output$outcome_plot <- renderPlot({
    records <- filtered_data()
    validate(need(nrow(records) > 0, "No records match the selected filters."))
    counts <- sort(table(records[["Outcome (A/D)"]]))
    outcome_data <- data.frame(
      Outcome = names(counts),
      Records = as.integer(counts),
      row.names = NULL
    )
    ggplot(outcome_data, aes(x = reorder(Outcome, Records), y = Records)) +
      geom_col(fill = "#2878B5") +
      coord_flip() +
      labs(x = NULL, y = "Records") +
      theme_minimal()
  })

  output$records_table <- renderDT({
    datatable(
      filtered_data(),
      rownames = FALSE,
      options = list(pageLength = 10, scrollX = TRUE)
    )
  })
}

shinyApp(ui = ui, server = server)
