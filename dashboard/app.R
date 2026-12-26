library(shiny)
library(bslib)
library(shinyWidgets)
library(forecast)
library(sf)
library(ggplot2)

# Colours ---------------------------------------------------------------------
pal <- list(
  navy = "#12355B", blue = "#1F7A9C", teal = "#1B998B",
  amber = "#F2A541", coral = "#D1495B", plum = "#6A4C93",
  grey = "#8D99AE", bg = "#F3F7F9"
)

official_counties <- c(
  "Baringo", "Bomet", "Bungoma", "Busia", "Elgeyo-Marakwet", "Embu", "Garissa",
  "Homa Bay", "Isiolo", "Kajiado", "Kakamega", "Kericho", "Kiambu", "Kilifi",
  "Kirinyaga", "Kisii", "Kisumu", "Kitui", "Kwale", "Laikipia", "Lamu",
  "Machakos", "Makueni", "Mandera", "Marsabit", "Meru", "Migori", "Mombasa",
  "Murang'a", "Nairobi", "Nakuru", "Nandi", "Narok", "Nyamira", "Nyandarua",
  "Nyeri", "Samburu", "Siaya", "Taita-Taveta", "Tana River", "Tharaka-Nithi",
  "Trans Nzoia", "Turkana", "Uasin Gishu", "Vihiga", "Wajir", "West Pokot"
)
county_key <- function(x) gsub("[^a-z]", "", tolower(x))

# Public demo data is generated locally; the real line list is never bundled.
set.seed(20261226)
synthetic_n <- 6000L
years <- 2008:2023
year_weights <- c(0.2, 0.18, 0.16, 0.14, 0.13, 0.14, 0.17, 0.22,
                  0.3, 0.4, 0.55, 0.75, 1.0, 1.4, 1.9, 2.4)
demo_year <- sample(years, synthetic_n, replace = TRUE, prob = year_weights)
county_weights <- rep(1, length(official_counties))
names(county_weights) <- official_counties
county_weights[c("Nairobi", "Kisumu", "Mombasa", "Nakuru")] <- c(3, 2.3, 1.8, 1.5)
demo_county <- sample(official_counties, synthetic_n, replace = TRUE,
                      prob = county_weights)
demo_age <- pmin(100L, as.integer(round(rgamma(synthetic_n, shape = 2.5, scale = 12))))
demo_sex <- sample(c("M", "F"), synthetic_n, replace = TRUE, prob = c(0.52, 0.48))
demo_outcome <- ifelse(
  runif(synthetic_n) < 0.05,
  NA_character_,
  ifelse(runif(synthetic_n) < 0.03 + (demo_year >= 2017L) * 0.01, "D", "A")
)
year_start <- as.Date(sprintf("%d-01-01", demo_year))
days_in_year <- as.integer(as.Date(sprintf("%d-01-01", demo_year + 1L)) - year_start)
onset_date <- year_start + floor(runif(synthetic_n) * days_in_year)
onset_date[runif(synthetic_n) < 0.04] <- as.Date(NA)

data <- data.frame(
  Year = demo_year,
  Age = demo_age,
  County = demo_county,
  Sex = demo_sex,
  `Outcome (A/D)` = demo_outcome,
  `Dates of Onset` = as.character(onset_date),
  check.names = FALSE,
  stringsAsFactors = FALSE
)
data$outcome_label <- ifelse(
  is.na(data[["Outcome (A/D)"]]),
  "Not recorded",
  ifelse(data[["Outcome (A/D)"]] == "D", "Died", "Alive")
)
date_column <- "Dates of Onset"
data$curve_date <- as.Date(data[[date_column]])

in_counties <- function(selected) data$County %in% selected

# County boundaries (GADM), downloaded once into the map_data folder
kenya_map <- tryCatch({
  shapes <- st_as_sf(geodata::gadm("KEN", level = 1, path = "map_data"))
  shapes$County <- official_counties[
    match(county_key(shapes$NAME_1), county_key(official_counties))]
  shapes
}, error = function(e) {
  message("Map boundaries could not be loaded: ", conditionMessage(e))
  NULL
})

years <- sort(unique(data$Year[!is.na(data$Year)]))
counties <- sort(official_counties)

# Helpers ---------------------------------------------------------------------
filter_input <- function(id, label, values) {
  pickerInput(
    id, label, choices = values, selected = values, multiple = TRUE,
    options = pickerOptions(
      actionsBox = TRUE, liveSearch = TRUE,
      selectedTextFormat = "count > 2", countSelectedText = "{0} of {1} selected",
      noneSelectedText = "None selected"
    )
  )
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
    ", pal$bg, pal$navy, pal$teal, pal$amber)) |>
    bs_add_rules("
      .navbar .container-fluid { justify-content: center; }
      .navbar .bslib-page-title, .navbar-brand {
        width: 100%; margin: 0; text-align: center;
        font-weight: 800; font-size: 1.8rem; }
      .tagline { text-align: center; font-weight: 700; font-size: 1.35rem; }
    "),
  sidebar = sidebar(
    title = "Filters",
    width = 290,
    filter_input("years", "Year", years),
    filter_input("counties", "County", counties),
    checkboxGroupInput("sexes", "Sex", choices = c("Male" = "M", "Female" = "F"),
                       selected = c("M", "F"))
  ),
  tags$head(tags$script(HTML("
    $(document).on('shiny:connected', function() {
      var labels = {years: 'All years', counties: 'All counties'};
      $.each(labels, function(id, label) {
        var picker = $('#' + id).data('selectpicker');
        if (!picker) return;
        picker.options.countSelectedText = function(selected, total) {
          return selected === total ? label : '{0} of {1} selected';
        };
        $('#' + id).selectpicker('render');
      });
    });
  "))),
  p(class = "tagline", "Track cholera. Spot hotspots. Act fast."),
  div(
    class = "alert alert-warning text-center fw-bold",
    "Synthetic demo data only. No real line-list records are included."
  ),
  layout_columns(
    col_widths = breakpoints(sm = 12, md = 6, xl = 3),
    stat_box("Records", textOutput("record_count"), pal$blue),
    stat_box("Deaths recorded", textOutput("death_count"), pal$coral,
             textOutput("death_share")),
    stat_box("Median age", textOutput("median_age"), pal$teal),
    stat_box("Female share", textOutput("female_share"), pal$plum)
  ),
  layout_columns(
    col_widths = breakpoints(sm = 12, lg = 6),
    plot_card("Records by year", "year_plot"),
    plot_card("Top 10 counties", "county_plot"),
    plot_card("Age distribution", "age_plot"),
    plot_card("Recorded outcomes", "outcome_plot")
  ),
  card(full_screen = TRUE, card_header("Cases by county"),
       plotOutput("map_plot", height = "600px")),
  plot_card("Weekly epidemic curve", "epi_plot"),
  plot_card("Case fatality ratio by county (at least 20 known outcomes)", "cfr_plot"),
  card(
    full_screen = TRUE,
    card_header("Yearly forecast"),
    radioButtons("horizon", "Years ahead", choices = c(5, 10), selected = 5, inline = TRUE),
    plotOutput("forecast_plot", height = "360px"),
    p("Illustrative only, not for planning budgets or supplies. Uses the County and ",
      "Sex filters and all years. Outbreaks depend on rainfall, water, sanitation and ",
      "vaccination, which this model does not include.")
  )
)

# Server ----------------------------------------------------------------------
server <- function(input, output, session) {
  filtered_data <- reactive({
    data[
      !is.na(data$Year) & data$Year %in% as.integer(input$years) &
        in_counties(input$counties) &
        data$Sex %in% input$sexes,
      ,
      drop = FALSE
    ]
  })

  records_or_message <- function() {
    records <- filtered_data()
    validate(need(nrow(records) > 0,
                  "No records match. Select more values in the filters."))
    records
  }

  deaths <- reactive(sum(filtered_data()$outcome_label == "Died"))

  output$record_count <- renderText(format(nrow(filtered_data()), big.mark = ","))
  output$death_count <- renderText(format(deaths(), big.mark = ","))

  output$death_share <- renderText({
    labels <- filtered_data()$outcome_label
    known <- sum(labels != "Not recorded")
    if (known == 0) return("Case fatality ratio: N/A")
    sprintf("CFR %.1f%% of %s known outcomes (%s not recorded)",
            100 * deaths() / known, format(known, big.mark = ","),
            format(length(labels) - known, big.mark = ","))
  })

  output$median_age <- renderText({
    age <- median(filtered_data()$Age, na.rm = TRUE)
    if (is.na(age)) "N/A" else sprintf("%.0f years", age)
  })

  output$female_share <- renderText({
    sex <- filtered_data()$Sex
    if (length(sex) == 0) "N/A" else sprintf("%.1f%%", 100 * mean(sex == "F"))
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
      chart_theme +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })

  output$county_plot <- renderPlot({
    county <- records_or_message()$County
    county <- county[county != "Unmatched"]
    validate(need(length(county) > 0, "No matched counties in this selection."))
    counts <- head(sort(table(county), decreasing = TRUE), 10)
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
    counts <- table(records_or_message()$outcome_label)
    outcome_data <- data.frame(Outcome = names(counts), Records = as.integer(counts))
    colours <- c("Alive" = pal$teal, "Died" = pal$coral, "Not recorded" = pal$grey)
    ggplot(outcome_data, aes(Records, reorder(Outcome, Records), fill = Outcome)) +
      geom_col(width = 0.6) +
      scale_fill_manual(values = colours, guide = "none") +
      labs(x = "Records", y = NULL) +
      chart_theme
  })

  output$map_plot <- renderPlot({
    validate(need(!is.null(kenya_map),
                  "The map could not be loaded. Connect to the internet and restart the app."))
    records <- records_or_message()
    counts <- table(factor(records$County, levels = official_counties))
    shapes <- kenya_map
    shapes$Records <- as.integer(counts[shapes$County])

    # Base R drawing; square-root shading keeps smaller counties visible
    ramp <- colorRampPalette(c("#FFF1D6", pal$amber, pal$coral, "#6B1220"))(100)
    biggest <- max(shapes$Records, 1)
    shade <- function(n) ramp[1 + floor(99 * sqrt(n / biggest))]

    old <- par(mar = c(1, 1, 1, 1))
    on.exit(par(old))
    plot(st_geometry(shapes), col = shade(shapes$Records), border = "#6B7A90")

    top <- order(shapes$Records, decreasing = TRUE)[1:5]
    top <- top[shapes$Records[top] > 0]
    if (length(top) > 0) {
      points <- st_coordinates(suppressWarnings(
        st_point_on_surface(st_geometry(shapes)[top])))
      text(points[, 1], points[, 2], font = 2, cex = 0.9, col = pal$navy,
           labels = paste0(shapes$County[top], "\n",
                           format(shapes$Records[top], big.mark = ",", trim = TRUE)))
    }

    keys <- unique(round(biggest * c(0, 0.1, 0.25, 0.5, 1)))
    legend("bottomleft", title = "Records", bty = "n", fill = shade(keys),
           legend = format(keys, big.mark = ",", trim = TRUE))
  })

  output$epi_plot <- renderPlot({
    dates <- records_or_message()$curve_date
    validate(need(!is.na(date_column),
                  "The dataset has no onset or admission date column."))
    missing <- sum(is.na(dates))
    dates <- dates[!is.na(dates)]
    validate(need(length(dates) > 0, "No readable dates for this selection."))
    week_start <- dates - (as.integer(format(dates, "%u")) - 1)
    weekly <- as.data.frame(table(week_start))
    weekly$week_start <- as.Date(as.character(weekly$week_start))
    ggplot(weekly, aes(week_start, Freq)) +
      geom_col(fill = pal$amber, width = 6) +
      labs(x = paste("Week of", date_column), y = "Records",
           caption = sprintf("%d records with no readable date are not shown", missing)) +
      chart_theme
  })

  output$cfr_plot <- renderPlot({
    records <- records_or_message()
    records <- records[records$outcome_label != "Not recorded" &
                         records$County != "Unmatched", ]
    known <- table(records$County)
    known <- known[known >= 20]
    validate(need(length(known) > 0, "No county has 20 or more known outcomes."))
    died <- vapply(names(known), function(x) {
      sum(records$County == x & records$outcome_label == "Died")
    }, numeric(1))
    cfr <- data.frame(County = names(known), Known = as.integer(known), Died = died)
    cfr$CFR <- 100 * cfr$Died / cfr$Known
    cfr <- head(cfr[order(-cfr$CFR), ], 15)
    ggplot(cfr, aes(CFR, reorder(County, CFR))) +
      geom_col(fill = pal$coral) +
      geom_text(aes(label = sprintf("%.1f%% (%d/%d)", CFR, Died, Known)),
                hjust = -0.1, colour = pal$navy) +
      scale_x_continuous(expand = expansion(mult = c(0, 0.3))) +
      labs(x = "Case fatality ratio (%)", y = NULL) +
      chart_theme
  })

  output$forecast_plot <- renderPlot({
    records <- data[!is.na(data$Year) & in_counties(input$counties) &
                      data$Sex %in% input$sexes, ]
    validate(need(nrow(records) > 0, "No records match the County and Sex filters."))
    # Every year in the dataset's range, so gaps are counted as zero cases
    all_years <- seq(min(years), max(years))
    counts <- as.integer(table(factor(records$Year, levels = all_years)))
    validate(need(length(all_years) >= 8, sprintf(
      "A forecast needs at least 8 years of data. This dataset covers %d.",
      length(all_years))))

    horizon <- as.integer(input$horizon)
    fit <- auto.arima(ts(log1p(counts), start = min(all_years)))
    fc <- forecast(fit, h = horizon, level = 80)
    back <- function(x) pmax(expm1(as.numeric(x)), 0)

    history <- data.frame(Year = all_years, Records = counts)
    future <- data.frame(
      Year = max(all_years) + seq_len(horizon),
      Records = back(fc$mean), low = back(fc$lower), high = back(fc$upper)
    )
    ggplot(history, aes(Year, Records)) +
      geom_ribbon(data = future, aes(ymin = low, ymax = high),
                  fill = pal$plum, alpha = 0.18) +
      geom_line(colour = pal$blue, linewidth = 1.2) +
      geom_line(data = future, colour = pal$plum, linewidth = 1.2, linetype = "dashed") +
      coord_cartesian(ylim = c(0, 3 * max(counts))) +
      labs(y = "Records", caption = paste(
        "Dashed line: forecast. Shading: 80% range, cut off at 3 times the highest year.")) +
      chart_theme
  })

}

shinyApp(ui = ui, server = server)