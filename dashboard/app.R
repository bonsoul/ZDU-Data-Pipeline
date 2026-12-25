library(shiny)
library(bslib)
library(ggplot2)
library(DT)

# Colours ---------------------------------------------------------------------
pal <- list(
  navy = "#12355B", blue = "#1F7A9C", teal = "#1B998B",
  amber = "#F2A541", coral = "#D1495B", plum = "#6A4C93",
  grey = "#8D99AE", bg = "#F3F7F9"
)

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

# Helpers ---------------------------------------------------------------------
filter_input <- function(id, label, values) {
  selectizeInput(id, label, choices = values, selected = values,
                 multiple = TRUE, options = list(plugins = list("remove_button")))
}

stat_box <- function(title, value, colour, ...) {
  value_box(title = title, value = value, ...,
            theme = value_box_theme(bg = colour, fg = "#FFFFFF"))
}

plot_card <- function(title, id) {
  card(full_screen = TRUE, card_header(title), plotOutput(id, height = "320px"))
}

chart_theme <- theme_minimal(base_size = 14) +
  theme(
    panel.grid.minor = element_blank(),
    axis.text = element_text(colour = pal$navy),
    axis.title = element_text(colour = pal$grey)
  )

# UI --------------------------------------------------------------------------
ui <- page_sidebar(
  title = "Cholera cases dashboard",
  fillable = FALSE,
  theme = bs_theme(
    version = 5, bg = "#FFFFFF", fg = pal$navy, primary = pal$blue,
    base_font = font_google("Source Sans 3", local = FALSE),
    heading_font = font_google("Sora", local = FALSE)
  ) |>
    bs_add_rules(sprintf("
      body { background: %s; }
      .navbar { background: linear-gradient(90deg, %s, %s) !important; }
      .navbar .bslib-page-title, .navbar-brand { color: #fff !important; }
      .card-header { font-weight: 700; border-top: 4px solid %s; }
      .selectize-control.multi .selectize-input > div {
        background: #DDF0F3; color: %s; border-radius: 12px; }
    ", pal$bg, pal$navy, pal$teal, pal$amber, pal$navy)),
  sidebar = sidebar(
    title = "Filters",
    width = 290,
    filter_input("years", "Year", years),
    filter_input("counties", "County", counties),
    filter_input("sexes", "Sex", sexes),
    filter_input("outcomes", "Outcome", outcomes)
  ),
  p("Explore the cleaned, deidentified cholera line list. ",
    "Counts reflect records in the dataset, not population-adjusted rates."),
  layout_columns(
    col_widths = breakpoints(sm = 12, md = 6, xl = 3),
    stat_box("Records", textOutput("record_count"), pal$blue),
    stat_box("Deaths recorded", textOutput("death_count"), pal$coral,
             textOutput("death_share")),
    stat_box("Median age", textOutput("median_age"), pal$teal),
    stat_box("Female share", textOutput("female_share"), pal$plum,
             p("Among records marked M or F"))
  ),
  layout_columns(
    col_widths = breakpoints(sm = 12, lg = 6),
    plot_card("Records by year", "year_plot"),
    plot_card("Top 10 counties", "county_plot"),
    plot_card("Age distribution", "age_plot"),
    plot_card("Recorded outcomes", "outcome_plot")
  ),
  card(full_screen = TRUE, card_header("Filtered records"), DTOutput("records_table"))
)

# Server ----------------------------------------------------------------------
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

  records_or_message <- function() {
    records <- filtered_data()
    validate(need(nrow(records) > 0,
                  "No records match. Add more values in the filters."))
    records
  }

  deaths <- reactive(sum(filtered_data()[["Outcome (A/D)"]] == "D", na.rm = TRUE))

  output$record_count <- renderText(format(nrow(filtered_data()), big.mark = ","))
  output$death_count <- renderText(format(deaths(), big.mark = ","))

  output$death_share <- renderText({
    n <- nrow(filtered_data())
    sprintf("%.1f%% of records", if (n > 0) 100 * deaths() / n else 0)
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
      sprintf("%.1f%%", 100 * mean(known_sex == "F"))
    }
  })

  output$year_plot <- renderPlot({
    yearly <- as.data.frame(table(records_or_message()$Year))
    names(yearly) <- c("Year", "Records")
    yearly$Year <- as.integer(as.character(yearly$Year))
    ggplot(yearly, aes(Year, Records)) +
      geom_area(fill = pal$blue, alpha = 0.18) +
      geom_line(colour = pal$blue, linewidth = 1.3) +
      geom_point(colour = pal$amber, size = 3.5) +
      scale_x_continuous(breaks = yearly$Year) +
      labs(x = "Year", y = "Records") +
      chart_theme
  })

  output$county_plot <- renderPlot({
    counts <- head(sort(table(records_or_message()$County), decreasing = TRUE), 10)
    county_data <- data.frame(County = names(counts), Records = as.integer(counts))
    ggplot(county_data, aes(Records, reorder(County, Records), fill = Records)) +
      geom_col() +
      geom_text(aes(label = format(Records, big.mark = ",", trim = TRUE)),
                hjust = -0.15, colour = pal$navy) +
      scale_fill_gradient(low = "#7CC6C0", high = pal$navy, guide = "none") +
      scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(x = "Records", y = NULL) +
      chart_theme
  })

  output$age_plot <- renderPlot({
    age <- records_or_message()$Age
    age <- age[!is.na(age)]
    validate(need(length(age) > 0, "No age values are available for this selection."))
    age_group <- cut(
      age,
      breaks = seq(0, 120, by = 10),
      right = FALSE,
      labels = paste0(seq(0, 110, by = 10), "-", seq(9, 119, by = 10))
    )
    age_data <- as.data.frame(table(age_group))
    ggplot(age_data, aes(age_group, Freq)) +
      geom_col(fill = pal$teal) +
      labs(x = "Age (years)", y = "Records") +
      chart_theme +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })

  output$outcome_plot <- renderPlot({
    counts <- table(records_or_message()[["Outcome (A/D)"]])
    outcome_data <- data.frame(Outcome = names(counts), Records = as.integer(counts))
    outcome_data$Colour <- ifelse(
      outcome_data$Outcome == "D", pal$coral,
      ifelse(outcome_data$Outcome == "A", pal$teal, pal$grey)
    )
    ggplot(outcome_data, aes(Records, reorder(Outcome, Records), fill = Colour)) +
      geom_col(width = 0.6) +
      scale_fill_identity() +
      labs(x = "Records", y = NULL) +
      chart_theme
  })

  output$records_table <- renderDT({
    datatable(
      filtered_data(),
      rownames = FALSE,
      style = "bootstrap5",
      class = "table-striped table-hover",
      options = list(pageLength = 10, scrollX = TRUE)
    )
  })
}

shinyApp(ui = ui, server = server)