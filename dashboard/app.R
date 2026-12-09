install.packages("shiny")

library(shiny)
library(ggplot2)

# 1. Load and validate project data ------------------------------------------
roots <- c(".", "..")
source_paths <- file.path("data", "processed", c("covid_features.rds", "covid_features.csv"))
root_ok <- vapply(roots, function(p) any(file.exists(file.path(p, source_paths))), logical(1))
if (!any(root_ok)) {
  stop("Cannot find data/processed/covid_features.rds or .csv. Place app.R in dashboard/ inside the project.")
}
project_root <- normalizePath(roots[which(root_ok)[1]], winslash = "/", mustWork = TRUE)
rds_path <- file.path(project_root, source_paths[1])
if (file.exists(rds_path)) {
  covid <- as.data.frame(readRDS(rds_path))
} else {
  covid <- read.csv(file.path(project_root, source_paths[2]), stringsAsFactors = FALSE, check.names = FALSE)
}

required <- c("country", "who_region", "confirmed", "deaths", "recovered", "active",
              "new_cases", "new_deaths", "new_recovered", "confirmed_last_week", "weekly_change")
missing_columns <- setdiff(required, names(covid))
if (length(missing_columns)) stop("Missing required columns: ", paste(missing_columns, collapse = ", "))
if (!nrow(covid) || anyNA(covid[, required]) || anyDuplicated(covid$country)) {
  stop("Expected a non-empty dataset with unique countries and complete core fields.")
}
num_cols <- setdiff(required, c("country", "who_region"))
if (!all(vapply(covid[num_cols], function(x) is.numeric(x) && all(is.finite(x)), logical(1)))) {
  stop("Core numerical columns must contain finite numeric values.")
}
if (any(covid$confirmed <= 0) || any(covid$confirmed_last_week <= 0)) {
  stop("Confirmed and confirmed_last_week must be positive for the rate calculations.")
}
if (any(as.matrix(covid[c("deaths", "recovered", "active")]) < 0)) stop("Negative case status counts detected.")
if (any(!nzchar(trimws(as.character(covid$country)))) || any(!nzchar(trimws(as.character(covid$who_region))))) {
  stop("Blank country or region identifiers detected.")
}

covid$country <- as.character(covid$country)
covid$who_region <- as.character(covid$who_region)
covid$cfr <- 100 * covid$deaths / covid$confirmed
covid$recovery_rate <- 100 * covid$recovered / covid$confirmed
covid$active_case_pct <- 100 * covid$active / covid$confirmed
covid$calculated_change <- covid$confirmed - covid$confirmed_last_week
covid$weekly_growth_pct <- 100 * covid$calculated_change / covid$confirmed_last_week
covid$zero_recovered_flag <- covid$recovered == 0
covid$negative_growth_flag <- covid$calculated_change < 0
covid$death_recovery_ratio <- ifelse(covid$recovered > 0, 100 * covid$deaths / covid$recovered, NA_real_)
regions <- sort(unique(covid$who_region))

read_result <- function(filename, cols = character()) {
  path <- file.path(project_root, "results", filename)
  if (!file.exists(path)) return(NULL)
  x <- tryCatch(read.csv(path, stringsAsFactors = FALSE, check.names = FALSE), error = function(e) NULL)
  if (is.null(x) || !nrow(x) || !all(cols %in% names(x))) return(NULL)
  x
}

# Model outputs are optional. Never silently substitute fabricated results.
cv_raw <- read_result("cross_validation_results.csv", c("fold", "country", "actual_deaths", "linear", "log_naive", "log_smearing"))
cv_models <- c("linear", "log_naive", "log_smearing")
model_labels <- c(linear = "Linear", log_naive = "Log direct", log_smearing = "Log + smearing")
cv_status <- "Cross-validation results unavailable. Run and save script 07 to display them."
cv_data <- NULL
if (!is.null(cv_raw)) {
  cv_candidate <- unique(cv_raw)
  duplicate_count <- nrow(cv_raw) - nrow(cv_candidate)
  cv_numeric <- c("fold", "actual_deaths", cv_models)
  numeric_ok <- all(vapply(cv_candidate[cv_numeric], function(x) is.numeric(x) && all(is.finite(x)), logical(1)))
  if (numeric_ok && !anyNA(cv_candidate$country) &&
      nrow(cv_candidate) == nrow(covid) && !anyDuplicated(cv_candidate$country) &&
      setequal(cv_candidate$country, covid$country) &&
      setequal(cv_candidate$fold, 1:10) &&
      all(cv_candidate$actual_deaths == covid$deaths[match(cv_candidate$country, covid$country)]) &&
      all(as.matrix(cv_candidate[cv_models]) >= 0)) {
    cv_data <- cv_candidate
    cv_status <- if (duplicate_count > 0) {
      paste(duplicate_count, "identical duplicate rows removed for this display only. Re-run and save script 07 before final submission.")
    } else "One out-of-fold prediction per country. Metrics are recalculated from the saved predictions."
  } else {
    cv_status <- "Saved cross-validation rows are inconsistent with the dataset. Re-run and save script 07."
  }
}

cluster_cols <- c("country", "who_region", "cfr", "recovery_rate", "weekly_growth_pct", "cluster", "silhouette_width")
cluster_data <- read_result("clustered_countries.csv", cluster_cols)
cluster_status <- "Saved clustering assignments unavailable. Run and save script 08."
cluster_features <- c("cfr", "recovery_rate", "weekly_growth_pct")
cluster_names <- setNames(paste("Cluster", 1:4), as.character(1:4))
cluster_palette <- c("1" = "#007B80", "2" = "#B45309", "3" = "#3565A6", "4" = "#8356B4")
pca_data <- NULL
pca_var <- NULL
center_data <- NULL
if (!is.null(cluster_data)) {
  numeric_ok <- all(vapply(cluster_data[c(cluster_features, "silhouette_width")], function(x) is.numeric(x) && all(is.finite(x)), logical(1)))
  if (numeric_ok && !anyNA(cluster_data[c("country", "who_region", "cluster")]) &&
      !anyDuplicated(cluster_data$country) && setequal(cluster_data$country, covid$country) &&
      setequal(as.character(cluster_data$cluster), names(cluster_names)) &&
      all(abs(cluster_data$silhouette_width) <= 1)) {
    ii <- match(cluster_data$country, covid$country)
    same_features <- all(vapply(cluster_features, function(f) {
      isTRUE(all.equal(cluster_data[[f]], covid[[f]][ii], tolerance = 1e-7, check.attributes = FALSE))
    }, logical(1)))
    if (!same_features || !all(cluster_data$who_region == covid$who_region[ii])) cluster_data <- NULL
  } else cluster_data <- NULL
  if (is.null(cluster_data)) cluster_status <- "Saved cluster assignments do not match the current dataset. Re-run script 08."
}
if (!is.null(cluster_data)) {
  cluster_data$cluster <- factor(as.character(cluster_data$cluster), levels = names(cluster_names))
  cluster_data$zero_recovered_flag <- cluster_data$recovery_rate == 0
  # Assign descriptive names using the current profiles, not fixed K-means IDs.
  profiles <- aggregate(cluster_data[cluster_features], list(cluster = cluster_data$cluster), mean)
  leaders <- as.character(profiles$cluster[c(which.max(profiles$recovery_rate), which.max(profiles$cfr), which.max(profiles$weekly_growth_pct))])
  if (length(unique(leaders)) == 3) {
    cluster_names[leaders] <- c("Highest mean recovery", "Highest mean reported CFR", "Highest mean weekly growth")
    cluster_names[setdiff(names(cluster_names), leaders)] <- "Remaining country profile"
  }
  cluster_status <- "Four saved clusters. Descriptive profiles, not medical risk categories."
  scaled <- scale(cluster_data[cluster_features])
  if (all(is.finite(scaled))) {
    pca <- prcomp(scaled, center = FALSE, scale. = FALSE)
    pca_var <- 100 * pca$sdev^2 / sum(pca$sdev^2)
    pca_data <- data.frame(country = cluster_data$country, cluster = cluster_data$cluster, pca$x)
    center_data <- do.call(rbind, lapply(levels(cluster_data$cluster), function(g) {
      data.frame(cluster = g, feature = cluster_features,
                 z_score = as.numeric(colMeans(scaled[cluster_data$cluster == g, , drop = FALSE])))
    }))
  }
}
# Check the expected schema of optional sensitivity outputs.
elbow <- read_result("elbow_results.csv", c("k", "wcss"))
silhouette_scores <- read_result("silhouette_results.csv", c("k", "silhouette_score"))
sensitivity <- read_result("cluster_sensitivity.csv", c("scenario", "countries", "best_k", "best_silhouette", "silhouette_k4", "ari_k4"))
stability <- read_result("cluster_stability.csv", c("run", "ari"))
if (!is.null(stability) && (!is.numeric(stability$ari) || any(!is.finite(stability$ari)) || any(abs(stability$ari) > 1))) stability <- NULL

# 2. Helpers and visual system -----------------------------------------------
colors <- c(confirmed = "#306B9D", deaths = "#B84343", recovered = "#21845F", active = "#C47A19", growth = "#7951A6")
fmt <- function(x, digits = 0) formatC(x, format = "f", digits = digits, big.mark = ",")
pct <- function(x) paste0(fmt(x, 2), "%")
comma_axis <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
pct_axis <- function(x) paste0(x, "%")
status_text <- function(text) div(class = "status-note", text)
metric <- function(label, value, note = NULL, accent = "#306B9D") {
  div(class = "metric", style = paste0("--accent:", accent),
      div(class = "metric-label", label), div(class = "metric-value", value),
      if (!is.null(note)) div(class = "metric-note", note))
}
section <- function(title, ..., subtitle = NULL) {
  div(class = "panel-card", h3(title), if (!is.null(subtitle)) p(class = "muted", subtitle), ...)
}
page_title <- function(title, subtitle) div(class = "page-heading", h2(title), p(subtitle))
chart_theme <- function() {
  theme_minimal(base_size = 12) + theme(
    plot.title = element_text(face = "bold", color = "#182B3D"),
    plot.subtitle = element_text(color = "#63758A"),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    axis.title = element_text(color = "#42566A"),
    legend.position = "bottom",
    plot.background = element_rect(fill = "white", colour = NA),
    plot.margin = margin(12, 12, 12, 12)
  )
}
aggregate_regions <- function(d) {
  out <- do.call(rbind, lapply(split(d, d$who_region), function(x) {
    data.frame(region = x$who_region[1], countries = nrow(x), confirmed = sum(x$confirmed),
               deaths = sum(x$deaths), recovered = sum(x$recovered), active = sum(x$active),
               last_week = sum(x$confirmed_last_week), weekly_change = sum(x$calculated_change))
  }))
  rownames(out) <- NULL
  out$cfr <- 100 * out$deaths / out$confirmed
  out$recovery_rate <- 100 * out$recovered / out$confirmed
  out$active_rate <- 100 * out$active / out$confirmed
  out$growth_rate <- 100 * out$weekly_change / out$last_week
  out[order(out$confirmed, decreasing = TRUE), ]
}
rank_bar <- function(d, label, value, title, fill = colors[["confirmed"]], percentage = FALSE) {
  validate(need(nrow(d) > 0, "No records match the selected filters."))
  p <- ggplot(d, aes(x = reorder(.data[[label]], .data[[value]]), y = .data[[value]])) +
    geom_col(fill = fill, width = 0.72) + coord_flip() +
    labs(x = NULL, y = title) + chart_theme()
  if (percentage) p + scale_y_continuous(labels = pct_axis) else p + scale_y_continuous(labels = comma_axis)
}
case_status_plot <- function(d) {
  long <- rbind(data.frame(region = d$region, status = "Recovered", value = d$recovery_rate),
                data.frame(region = d$region, status = "Deaths", value = d$cfr),
                data.frame(region = d$region, status = "Active", value = d$active_rate))
  long$status <- factor(long$status, levels = c("Active", "Deaths", "Recovered"))
  ggplot(long, aes(x = region, y = value, fill = status)) + geom_col(width = .72) + coord_flip() +
    scale_fill_manual(values = c(Recovered = colors[["recovered"]], Deaths = colors[["deaths"]], Active = colors[["active"]])) +
    scale_y_continuous(labels = pct_axis, breaks = seq(0, 100, 25)) +
    labs(x = NULL, y = "Share of confirmed cases", fill = NULL) + chart_theme()
}

# 3. User interface ----------------------------------------------------------
css <- "
  body {background:#f3f6fa;color:#192d40;font-family:system-ui,-apple-system,'Segoe UI',sans-serif;font-size:14px;}
  .container-fluid {max-width:1600px;margin:auto;padding:20px 24px;}
  .masthead {background:#173449;color:white;border-radius:12px;padding:24px 28px;margin-bottom:20px;}
  .masthead h1 {font-size:27px;font-weight:650;margin:0 0 7px;letter-spacing:-.4px;}
  .masthead p {color:#d5e5ee;margin:0;line-height:1.55;}
  .eyebrow {color:#adc9d9;font-size:11px;letter-spacing:1.4px;font-weight:700;margin-bottom:8px;}
  .well {background:white;border:1px solid #dfe7ef;border-radius:10px;box-shadow:none;padding:17px;}
  .well h4 {font-size:15px;font-weight:650;margin:0 0 16px;}
  .nav-tabs {display:flex;flex-wrap:wrap;gap:4px;border-bottom:1px solid #dbe5ed;}
  .nav-tabs>li {float:none;margin-bottom:-1px;}
  .nav-tabs>li>a {font-size:13px;font-weight:600;color:#52677b;border-radius:6px 6px 0 0;padding:10px 12px;}
  .nav-tabs>li.active>a,.nav-tabs>li.active>a:focus,.nav-tabs>li.active>a:hover {color:#15666c;background:white;border-color:#dbe5ed #dbe5ed transparent;}
  .page-heading {margin:20px 0 14px;}
  .page-heading h2 {font-size:23px;margin:0 0 6px;font-weight:650;letter-spacing:-.4px;}
  .page-heading p,.muted {color:#627489;font-size:13px;line-height:1.5;}
  .metric-grid {display:grid;grid-template-columns:repeat(auto-fit,minmax(170px,1fr));gap:12px;margin:0 0 15px;}
  .metric {background:white;border:1px solid #dfe7ef;border-top:3px solid var(--accent);border-radius:8px;padding:15px 14px;min-width:0;}
  .metric-label {font-size:12px;font-weight:600;color:#53687d;}
  .metric-value {font-size:25px;line-height:1.4;font-weight:650;letter-spacing:-.6px;overflow-wrap:anywhere;}
  .metric-note {font-size:11px;color:#627489;margin-top:3px;}
  .panel-card {background:white;border:1px solid #dfe7ef;border-radius:10px;padding:16px;margin:0 0 15px;min-width:0;}
  .panel-card h3 {font-size:17px;font-weight:650;margin:0 0 12px;}
  .status-note {padding:10px 12px;background:#f0f5f8;border-left:3px solid #7998ac;color:#3a5368;font-size:12px;line-height:1.55;margin:10px 0;border-radius:3px;}
  .table-responsive {overflow-x:auto;}
  .shiny-table {width:100%;font-size:12px;}
  .shiny-table th {white-space:nowrap;color:#52677b;}
  .shiny-table td {white-space:nowrap;}
  .control-grid {display:grid;grid-template-columns:repeat(auto-fit,minmax(145px,1fr));gap:10px;align-items:end;}
  .control-grid .form-group {width:100%;}
  .cluster-key {display:flex;flex-wrap:wrap;gap:10px;font-size:12px;color:#52677b;}
  .cluster-key span {display:inline-flex;align-items:center;gap:5px;}
  .cluster-key i {display:inline-block;width:10px;height:10px;border-radius:50%;}
  .btn-default {border-color:#ccd9e3;color:#214b60;}
  footer {font-size:12px;color:#63758a;margin:15px 0;}
  @media(max-width:767px){.container-fluid{padding:10px;}.masthead{padding:18px;}.masthead h1{font-size:22px;}.metric-grid{grid-template-columns:repeat(auto-fit,minmax(135px,1fr));}.metric-value{font-size:21px;}.nav-tabs>li>a{padding:8px;font-size:12px;}}
"

ui <- fluidPage(
  tags$head(tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"), tags$style(HTML(css))),
  div(class = "masthead", div(class = "eyebrow", "DATA SCIENCE PROJECT / HISTORICAL SNAPSHOT"),
      h1("COVID-19 Analytics Dashboard"),
      p("Explore reported cases, outcomes, regional patterns, statistical models and country clusters.")),
  sidebarLayout(
    sidebarPanel(width = 3,
                 h4("Analysis filters"),
                 selectInput("region", "WHO region", choices = c("All regions", regions)),
                 p(class = "muted", "Applies to Overview, Country analysis and Weekly growth. Other pages use the full dataset."),
                 actionButton("reset_region", "Reset region"), tags$hr(),
                 h4("Dataset scope"),
                 textOutput("dataset_scope"),
                 status_text("Historical reported data only. Counts are not adjusted for population, testing or reporting practices."),
                 downloadButton("download_countries", "Export filtered CSV")
    ),
    mainPanel(width = 9,
              tabsetPanel(id = "page",
                          tabPanel("Overview", value = "overview",
                                   page_title("Overview", "Core indicators for the selected region or the entire dataset."),
                                   uiOutput("overview_kpis"),
                                   section("Case status", uiOutput("status_bar"), subtitle = "Reported recovery, deaths and active cases as shares of confirmed cases."),
                                   fluidRow(column(6, section("Confirmed cases by region", plotOutput("overview_regions", height = "280px"))),
                                            column(6, section("Leading countries", plotOutput("overview_top", height = "280px")))),
                                   section("Regional totals", div(class = "table-responsive", tableOutput("overview_table")))
                          ),
                          tabPanel("Countries", value = "countries",
                                   page_title("Country analysis", "Compare absolute counts and relative indicators; explore individual records."),
                                   section("Country rankings",
                                           div(class = "control-grid",
                                               selectInput("country_metric", "Metric", choices = c("Confirmed cases" = "confirmed", "Deaths" = "deaths", "Recovered" = "recovered", "Active cases" = "active", "Case fatality ratio (%)" = "cfr", "Recovery rate (%)" = "recovery_rate", "Active case percentage (%)" = "active_case_pct")),
                                               sliderInput("top_n", "Number of countries", min = 5, max = 25, value = 10, step = 5),
                                               numericInput("country_min", "Minimum confirmed cases", value = 1000, min = 0, step = 100)),
                                           uiOutput("country_threshold_note"), plotOutput("country_rank", height = "450px"),
                                           div(class = "table-responsive", tableOutput("country_rank_table"))),
                                   section("Confirmed case distribution", checkboxInput("distribution_log", "Logarithmic x-axis", value = TRUE), plotOutput("country_distribution", height = "280px")),
                                   section("Country details", selectInput("selected_country", "Country / region", choices = sort(covid$country)), uiOutput("country_detail")),
                                   status_text("The 1,000-case threshold is an exploratory choice for relative rankings, not a medical standard. Zero recorded recoveries may reflect reporting limitations.")
                          ),
                          tabPanel("Regions", value = "regions",
                                   page_title("WHO regional analysis", "Full-dataset comparison across WHO regions."),
                                   fluidRow(column(6, section("Confirmed cases", plotOutput("region_cases", height = "310px"))),
                                            column(6, section("Case fatality ratio", plotOutput("region_cfr", height = "310px")))),
                                   section("Case status composition", plotOutput("region_status", height = "330px")),
                                   section("Regional comparison table", div(class = "table-responsive", tableOutput("region_table"))),
                                   status_text("Regional rates use the sums of counts within each region, not the unweighted mean of country rates.")
                          ),
                          tabPanel("Weekly growth", value = "growth",
                                   page_title("Weekly growth", "Compare cumulative reported cases at two observations one week apart."),
                                   uiOutput("growth_kpis"),
                                   section("Country growth ranking", div(class = "control-grid",
                                                                         radioButtons("growth_metric", "Measure", choices = c("Absolute increase" = "calculated_change", "Relative growth (%)" = "weekly_growth_pct"), selected = "calculated_change"),
                                                                         numericInput("growth_min", "Minimum cases in previous week", value = 1000, min = 0, step = 100)),
                                           uiOutput("growth_threshold_note"), plotOutput("growth_rank", height = "370px"),
                                           div(class = "table-responsive", tableOutput("growth_rank_table"))),
                                   section("Growth by region", plotOutput("growth_regions", height = "300px")),
                                   status_text("Negative net growth may reflect revisions to past records. Two observations cannot establish a time-series trend or support future forecasts.")
                          ),
                          tabPanel("Statistics", value = "statistics",
                                   page_title("Statistical analysis", "Full-dataset correlations, regressions and regional hypothesis tests."),
                                   section("Confirmed cases and deaths", checkboxInput("stat_log", "Use log10(count + 1) scale", value = TRUE),
                                           plotOutput("stat_scatter", height = "380px"), div(class = "table-responsive", tableOutput("correlation_table"))),
                                   section("Correlation matrix", radioButtons("cor_method", "Method", choices = c("Pearson" = "pearson", "Spearman" = "spearman"), inline = TRUE), plotOutput("cor_heatmap", height = "430px")),
                                   section("Regression model comparison", uiOutput("cv_note"), checkboxInput("cv_exclude_us", "Exclude US from evaluation only (no retraining)", FALSE),
                                           plotOutput("cv_plot", height = "310px"), div(class = "table-responsive", tableOutput("cv_table"))),
                                   section("Regional CFR hypothesis tests", plotOutput("regional_boxplot", height = "320px"),
                                           div(class = "table-responsive", tableOutput("regional_test_table")),
                                           div(class = "table-responsive", tableOutput("pairwise_table")),
                                           p(class = "muted", "Pairwise Wilcoxon tests use Holm-adjusted p-values; significance level = 0.05.")),
                                   status_text("Association is not causation. Statistical inference is conditional on model assumptions. Cross-validation estimates historical held-out-country errors, not future deaths.")
                          ),
                          tabPanel("Machine learning", value = "ml",
                                   page_title("Country clustering", "K-means with standardized CFR, recovery rate and weekly growth."),
                                   uiOutput("cluster_note"), uiOutput("cluster_kpis"),
                                   fluidRow(column(6, section("Elbow method", plotOutput("elbow_plot", height = "245px"))),
                                            column(6, section("Silhouette analysis", plotOutput("silhouette_plot", height = "245px")))),
                                   section("PCA visualization", uiOutput("cluster_key"), plotOutput("pca_plot", height = "390px"),
                                           uiOutput("pca_note")),
                                   section("Cluster profiles", plotOutput("cluster_heatmap", height = "300px"),
                                           div(class = "table-responsive", tableOutput("cluster_profile_table"))),
                                   section("WHO region composition", plotOutput("cluster_region_plot", height = "320px")),
                                   section("Explore a cluster", selectInput("cluster_select", "Cluster", choices = names(cluster_names)),
                                           textInput("cluster_search", "Search country", value = ""),
                                           div(class = "table-responsive", tableOutput("cluster_members"))),
                                   section("Sensitivity and stability", uiOutput("sensitivity_note"),
                                           div(class = "table-responsive", tableOutput("sensitivity_table")), uiOutput("stability_note"),
                                           uiOutput("stability_chart_ui")),
                                   status_text("Cluster labels describe recorded characteristics, not medical risk. Small clusters and extreme growth require sensitivity checks.")
                          ),
                          tabPanel("Data quality", value = "quality",
                                   page_title("Data quality", "Full-dataset checks, reporting anomalies and statistical outliers."),
                                   uiOutput("quality_kpis"),
                                   section("Validation checks", div(class = "table-responsive", tableOutput("quality_checks"))),
                                   section("Flagged country records", div(class = "table-responsive", tableOutput("flagged_table"))),
                                   section("Confirmed case outliers", p(class = "muted", "IQR rule on the original count scale. These records are retained, not treated as proven errors."),
                                           div(class = "table-responsive", tableOutput("outliers_table")))
                          )
              )
    )
  ),
  tags$footer("COVID-19 data science project | Local analytical application | Historical dataset, not live surveillance")
)

# 4. Server: reactive analysis -----------------------------------------------
server <- function(input, output, session) {
  observeEvent(input$reset_region, updateSelectInput(session, "region", selected = "All regions"))
  filtered <- reactive({
    req(input$region)
    if (input$region == "All regions") covid else covid[covid$who_region == input$region, , drop = FALSE]
  })
  full_regions <- aggregate_regions(covid)
  filtered_regions <- reactive(aggregate_regions(filtered()))
  output$dataset_scope <- renderText(paste(nrow(covid), "countries / regions |", length(regions), "WHO regions"))
  output$download_countries <- downloadHandler(
    filename = function() paste0("covid-", gsub("[^a-zA-Z0-9]+", "-", input$region), ".csv"),
    content = function(file) write.csv(filtered(), file, row.names = FALSE, na = "")
  )
  observeEvent(input$region, {
    choices <- sort(filtered()$country)
    previous <- isolate(input$selected_country)
    selected <- if (length(previous) && previous %in% choices) previous else choices[1]
    updateSelectInput(session, "selected_country", choices = choices, selected = selected)
  })
  
  # Overview
  output$overview_kpis <- renderUI({
    d <- filtered(); total <- sum(d$confirmed)
    div(class = "metric-grid",
        metric("Confirmed cases", fmt(total), paste(nrow(d), "countries / regions")),
        metric("Reported deaths", fmt(sum(d$deaths)), paste("CFR", pct(100 * sum(d$deaths)/total)), colors[["deaths"]]),
        metric("Recovered", fmt(sum(d$recovered)), pct(100 * sum(d$recovered)/total), colors[["recovered"]]),
        metric("Active cases", fmt(sum(d$active)), pct(100 * sum(d$active)/total), colors[["active"]]))
  })
  output$status_bar <- renderUI({
    d <- filtered(); shares <- 100 * c(Recovered = sum(d$recovered), Deaths = sum(d$deaths), Active = sum(d$active)) / sum(d$confirmed)
    if (abs(sum(shares) - 100) > 1e-6) return(status_text("Case status counts do not sum to confirmed cases. See Data quality."))
    pal <- c(Recovered = colors[["recovered"]], Deaths = colors[["deaths"]], Active = colors[["active"]])
    tagList(div(style = "display:flex;height:24px;border-radius:5px;overflow:hidden;background:#e6edf2;",
                lapply(names(shares), function(n) div(style = paste0("width:", shares[[n]], "%;background:", pal[[n]], ";"), title = paste(n, pct(shares[[n]]))))),
            div(class = "cluster-key", style = "margin-top:12px;", lapply(names(shares), function(n) tags$span(tags$i(style = paste0("background:", pal[[n]])), paste(n, pct(shares[[n]]))))))
  })
  output$overview_regions <- renderPlot(rank_bar(filtered_regions(), "region", "confirmed", "Confirmed cases"), res = 110)
  output$overview_top <- renderPlot({
    d <- filtered(); d <- head(d[order(d$confirmed, decreasing = TRUE), ], 8)
    rank_bar(d, "country", "confirmed", "Confirmed cases")
  }, res = 110)
  output$overview_table <- renderTable({
    d <- filtered_regions(); data.frame(Region = d$region, Countries = d$countries, Confirmed = fmt(d$confirmed), Deaths = fmt(d$deaths), Recovered = fmt(d$recovered), Active = fmt(d$active))
  }, striped = TRUE, spacing = "s")
  
  # Country analysis
  country_rates <- c("cfr", "recovery_rate", "active_case_pct")
  metric_names <- c(confirmed = "Confirmed cases", deaths = "Deaths", recovered = "Recovered", active = "Active cases", cfr = "Case fatality ratio (%)", recovery_rate = "Recovery rate (%)", active_case_pct = "Active case percentage (%)")
  metric_colors <- c(confirmed = colors[["confirmed"]], deaths = colors[["deaths"]], recovered = colors[["recovered"]], active = colors[["active"]], cfr = colors[["deaths"]], recovery_rate = colors[["recovered"]], active_case_pct = colors[["active"]])
  country_ranked <- reactive({
    req(input$country_metric, input$top_n, input$country_min)
    d <- filtered(); m <- input$country_metric
    if (m %in% country_rates) d <- d[d$confirmed >= max(0, input$country_min), , drop = FALSE]
    d <- d[order(-d[[m]], d$country), , drop = FALSE]
    head(d, input$top_n)
  })
  output$country_threshold_note <- renderUI({
    req(input$country_metric, input$country_min)
    status_text(if (input$country_metric %in% country_rates) paste("Relative ranking uses at least", fmt(max(0, input$country_min)), "confirmed cases.") else "Absolute rankings include all countries in the selected region; the minimum-case control is not applied.")
  })
  output$country_rank <- renderPlot({
    m <- input$country_metric; req(m)
    rank_bar(country_ranked(), "country", m, metric_names[[m]], metric_colors[[m]], m %in% country_rates)
  }, res = 110)
  output$country_rank_table <- renderTable({
    d <- country_ranked(); validate(need(nrow(d) > 0, "No countries match the threshold.")); m <- input$country_metric
    data.frame(Country = d$country, Region = d$who_region, Confirmed = fmt(d$confirmed), Value = if (m %in% country_rates) pct(d[[m]]) else fmt(d[[m]]), `Zero recoveries` = ifelse(d$zero_recovered_flag, "Yes", "No"), check.names = FALSE)
  }, striped = TRUE, spacing = "s")
  output$country_distribution <- renderPlot({
    p <- ggplot(filtered(), aes(confirmed)) + geom_histogram(bins = 20, fill = colors[["confirmed"]], color = "white") +
      labs(x = "Confirmed cases", y = "Countries / regions") + chart_theme()
    if (isTRUE(input$distribution_log)) p + scale_x_log10(labels = comma_axis) else p + scale_x_continuous(labels = comma_axis)
  }, res = 110)
  output$country_detail <- renderUI({
    req(input$selected_country); d <- filtered(); d <- d[d$country == input$selected_country, , drop = FALSE]; req(nrow(d) == 1)
    tagList(p(class = "muted", d$who_region), div(class = "metric-grid",
                                                  metric("Confirmed", fmt(d$confirmed)), metric("Deaths", fmt(d$deaths), paste("CFR", pct(d$cfr)), colors[["deaths"]]),
                                                  metric("Recovered", fmt(d$recovered), pct(d$recovery_rate), colors[["recovered"]]),
                                                  metric("Active", fmt(d$active), pct(d$active_case_pct), colors[["active"]]),
                                                  metric("Weekly net change", fmt(d$calculated_change), pct(d$weekly_growth_pct), colors[["growth"]])),
            if (d$zero_recovered_flag) status_text("Zero recoveries recorded. Recovery and active percentages require caution."),
            if (d$negative_growth_flag) status_text("Negative weekly change recorded. The reason is not established by this dataset."))
  })
  
  # Regions
  output$region_cases <- renderPlot(rank_bar(full_regions, "region", "confirmed", "Confirmed cases"), res = 110)
  output$region_cfr <- renderPlot(rank_bar(full_regions, "region", "cfr", "Case fatality ratio", colors[["deaths"]], TRUE), res = 110)
  output$region_status <- renderPlot(case_status_plot(full_regions), res = 110)
  output$region_table <- renderTable({
    d <- full_regions; data.frame(Region = d$region, Countries = d$countries, Confirmed = fmt(d$confirmed), Deaths = fmt(d$deaths), CFR = pct(d$cfr), Recovery = pct(d$recovery_rate), Active = pct(d$active_rate), `Global share` = pct(100*d$confirmed/sum(d$confirmed)), check.names = FALSE)
  }, striped = TRUE, spacing = "s")
  
  # Weekly growth
  output$growth_kpis <- renderUI({
    d <- filtered(); previous <- sum(d$confirmed_last_week); change <- sum(d$calculated_change)
    div(class = "metric-grid", metric("Previous week", fmt(previous)), metric("Current snapshot", fmt(sum(d$confirmed))),
        metric("Net weekly change", fmt(change), pct(100*change/previous), colors[["growth"]]),
        metric("Countries increasing", fmt(sum(d$calculated_change > 0)), paste(sum(d$calculated_change < 0), "decreasing /", sum(d$calculated_change == 0), "unchanged")))
  })
  growth_ranked <- reactive({
    req(input$growth_metric, input$growth_min); d <- filtered()
    if (input$growth_metric == "weekly_growth_pct") d <- d[d$confirmed_last_week >= max(0, input$growth_min), , drop = FALSE]
    head(d[order(-d[[input$growth_metric]], d$country), , drop = FALSE], 10)
  })
  output$growth_threshold_note <- renderUI({
    req(input$growth_metric, input$growth_min)
    status_text(if (input$growth_metric == "weekly_growth_pct") paste("Rate ranking uses at least", fmt(max(0, input$growth_min)), "cases in the previous week.") else "Absolute ranking includes all selected countries.")
  })
  output$growth_rank <- renderPlot({
    req(input$growth_metric); relative <- input$growth_metric == "weekly_growth_pct"
    rank_bar(growth_ranked(), "country", input$growth_metric, if(relative) "Weekly growth (%)" else "Weekly net increase", colors[["growth"]], relative)
  }, res = 110)
  output$growth_rank_table <- renderTable({
    d <- growth_ranked(); validate(need(nrow(d) > 0, "No countries match the threshold."))
    data.frame(Country = d$country, Previous = fmt(d$confirmed_last_week), Current = fmt(d$confirmed), Change = fmt(d$calculated_change), Growth = pct(d$weekly_growth_pct))
  }, striped = TRUE, spacing = "s")
  output$growth_regions <- renderPlot(rank_bar(filtered_regions(), "region", "growth_rate", "Weekly growth rate", colors[["growth"]], TRUE), res = 110)
  
  # Statistics
  output$stat_scatter <- renderPlot({
    req(!is.null(input$stat_log)); d <- covid
    if (isTRUE(input$stat_log)) {d$x <- log10(d$confirmed + 1); d$y <- log10(d$deaths + 1)} else {d$x <- d$confirmed; d$y <- d$deaths}
    ggplot(d, aes(x, y)) + geom_point(color = colors[["confirmed"]], alpha = .7, size = 2) +
      geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = colors[["deaths"]]) +
      labs(x = if(input$stat_log) "log10(Confirmed + 1)" else "Confirmed cases", y = if(input$stat_log) "log10(Deaths + 1)" else "Reported deaths") + chart_theme()
  }, res = 110)
  output$correlation_table <- renderTable({
    methods <- c("pearson", "spearman")
    tests <- lapply(methods, function(m) if (m == "spearman") cor.test(covid$confirmed, covid$deaths, method = m, exact = FALSE) else cor.test(covid$confirmed, covid$deaths, method = m))
    data.frame(Method = c("Pearson", "Spearman"), Correlation = round(vapply(tests, function(t) unname(t$estimate), numeric(1)), 4), `P-value` = vapply(tests, function(t) format.pval(t$p.value, digits = 4, eps = .Machine$double.eps), character(1)), check.names = FALSE)
  }, spacing = "s")
  output$cor_heatmap <- renderPlot({
    req(input$cor_method)
    columns <- c("confirmed", "deaths", "recovered", "active", "new_cases", "new_deaths", "new_recovered", "calculated_change")
    m <- cor(covid[columns], method = input$cor_method)
    long <- as.data.frame(as.table(m), stringsAsFactors = FALSE)
    names(long) <- c("variable_1", "variable_2", "correlation")
    ggplot(long, aes(variable_1, variable_2, fill = correlation)) + geom_tile(color = "white") +
      geom_text(aes(label = sprintf("%.2f", correlation)), size = 3) +
      scale_fill_gradient2(low = "#E7A09A", mid = "white", high = "#8CB8D8", midpoint = 0, limits = c(-1, 1), guide = "none") +
      coord_fixed() + labs(x = NULL, y = NULL) + chart_theme() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  }, res = 110)
  output$cv_note <- renderUI(status_text(cv_status))
  cv_metrics <- reactive({
    validate(need(!is.null(cv_data), cv_status)); d <- cv_data
    if (isTRUE(input$cv_exclude_us)) d <- d[d$country != "US", , drop = FALSE]
    do.call(rbind, lapply(cv_models, function(m) {
      e <- d$actual_deaths - d[[m]]
      data.frame(Model = model_labels[[m]], N = nrow(d), MAE = mean(abs(e)), RMSE = sqrt(mean(e^2)), Mean_error = mean(e))
    }))
  })
  output$cv_table <- renderTable({d <- cv_metrics(); d[order(d$RMSE), ]}, digits = 2, striped = TRUE, spacing = "s")
  output$cv_plot <- renderPlot({
    d <- cv_metrics(); x <- rbind(data.frame(model = d$Model, metric = "MAE", value = d$MAE), data.frame(model = d$Model, metric = "RMSE", value = d$RMSE))
    ggplot(x, aes(model, value, fill = metric)) + geom_col(position = "dodge", width = .72) +
      scale_fill_manual(values = c(MAE = colors[["confirmed"]], RMSE = colors[["active"]])) +
      scale_y_continuous(labels = comma_axis) + labs(x = NULL, y = "Prediction error (deaths)", fill = NULL) + chart_theme()
  }, res = 110)
  output$regional_boxplot <- renderPlot({
    ggplot(covid, aes(who_region, cfr)) + geom_boxplot(fill = "#C9DEE7", outlier.alpha = .6) + coord_flip() +
      scale_y_continuous(labels = pct_axis) + labs(x = NULL, y = "Country CFR (%)") + chart_theme()
  }, res = 110)
  output$regional_test_table <- renderTable({
    small <- covid[covid$confirmed >= 1000, , drop = FALSE]
    tests <- list(kruskal.test(cfr ~ who_region, data = covid), kruskal.test(cfr ~ who_region, data = small))
    data.frame(Sample = c("All countries", "At least 1,000 cases"), N = c(nrow(covid), nrow(small)),
               H = round(vapply(tests, function(t) unname(t$statistic), numeric(1)), 3),
               `P-value` = vapply(tests, function(t) format.pval(t$p.value, digits = 4), character(1)), check.names = FALSE)
  }, spacing = "s")
  output$pairwise_table <- renderTable({
    t <- kruskal.test(cfr ~ who_region, data = covid)
    validate(need(t$p.value < .05, "Overall test is not significant; post-hoc tests are not displayed."))
    p <- pairwise.wilcox.test(covid$cfr, covid$who_region, p.adjust.method = "holm", exact = FALSE)$p.value
    idx <- which(!is.na(p), arr.ind = TRUE)
    data.frame(Region_1 = rownames(p)[idx[,1]], Region_2 = colnames(p)[idx[,2]], Adjusted_p = round(p[idx], 4), Significant = ifelse(p[idx] < .05, "Yes", "No"))
  }, spacing = "s", striped = TRUE, digits = 4)
  
  # Machine learning (saved assignments, no dependency on mclust)
  output$cluster_note <- renderUI(status_text(cluster_status))
  output$cluster_kpis <- renderUI({
    if (is.null(cluster_data)) return(NULL)
    div(class = "metric-grid", lapply(levels(cluster_data$cluster), function(g) {
      n <- sum(cluster_data$cluster == g); metric(paste("Cluster", g), fmt(n), paste(pct(100*n/nrow(cluster_data)), "of countries"), cluster_palette[[g]])
    }))
  })
  output$elbow_plot <- renderPlot({
    validate(need(!is.null(elbow), "Save elbow_results.csv from script 08."))
    ggplot(elbow, aes(k, wcss)) + geom_line(color = colors[["confirmed"]]) + geom_point(color = colors[["confirmed"]], size = 2.5) +
      scale_x_continuous(breaks = sort(unique(elbow$k))) + labs(x = "K", y = "WCSS") + chart_theme()
  }, res = 110)
  output$silhouette_plot <- renderPlot({
    validate(need(!is.null(silhouette_scores), "Save silhouette_results.csv from script 08."))
    ggplot(silhouette_scores, aes(k, silhouette_score)) + geom_line(color = colors[["recovered"]]) + geom_point(color = colors[["recovered"]], size = 2.5) +
      scale_x_continuous(breaks = sort(unique(silhouette_scores$k))) + labs(x = "K", y = "Average silhouette") + chart_theme()
  }, res = 110)
  output$cluster_key <- renderUI({
    if (is.null(cluster_data)) return(NULL)
    div(class = "cluster-key", lapply(names(cluster_names), function(g) tags$span(tags$i(style = paste0("background:", cluster_palette[[g]])), paste(g, cluster_names[[g]]))))
  })
  output$pca_plot <- renderPlot({
    validate(need(!is.null(pca_data), "PCA requires valid saved cluster assignments and nonconstant features."))
    ggplot(pca_data, aes(PC1, PC2, color = cluster)) + geom_point(size = 2.8, alpha = .78) +
      scale_color_manual(values = cluster_palette, guide = "none") +
      labs(x = paste0("PC1 (", pct(pca_var[1]), ")"), y = paste0("PC2 (", pct(pca_var[2]), ")")) + chart_theme()
  }, res = 110)
  output$pca_note <- renderUI({
    if (is.null(pca_var)) return(NULL)
    status_text(paste("PC1 and PC2 retain", pct(sum(pca_var[1:2])), "of standardized feature variance. PCA is recomputed for display; cluster assignments are loaded from script 08."))
  })
  output$cluster_heatmap <- renderPlot({
    validate(need(!is.null(center_data), "Cluster center data unavailable."))
    ggplot(center_data, aes(feature, cluster, fill = z_score)) + geom_tile(color = "white") + geom_text(aes(label = sprintf("%.2f", z_score)), size = 4) +
      scale_fill_gradient2(low = "#AAC8E1", mid = "white", high = "#D77970", midpoint = 0, guide = "none") +
      scale_x_discrete(labels = c(cfr = "CFR", recovery_rate = "Recovery", weekly_growth_pct = "Weekly growth")) +
      labs(x = NULL, y = "Cluster", subtitle = "Standardized centers: negative = below overall mean; positive = above") + chart_theme()
  }, res = 110)
  output$cluster_profile_table <- renderTable({
    validate(need(!is.null(cluster_data), cluster_status))
    do.call(rbind, lapply(split(cluster_data, cluster_data$cluster), function(d) {
      g <- as.character(d$cluster[1]); data.frame(Cluster = g, Countries = nrow(d), CFR = pct(mean(d$cfr)), Recovery = pct(mean(d$recovery_rate)), Growth = pct(mean(d$weekly_growth_pct)), Silhouette = round(mean(d$silhouette_width), 4), Negative = sum(d$silhouette_width < 0), `Zero recoveries` = sum(d$zero_recovered_flag), check.names = FALSE)
    }))
  }, digits = 4, striped = TRUE, spacing = "s")
  output$cluster_region_plot <- renderPlot({
    validate(need(!is.null(cluster_data), cluster_status))
    tab <- as.data.frame(table(cluster_data$cluster, cluster_data$who_region), stringsAsFactors = FALSE)
    names(tab) <- c("cluster", "region", "countries")
    tab$percentage <- 100 * tab$countries / ave(tab$countries, tab$cluster, FUN = sum)
    ggplot(tab, aes(cluster, percentage, fill = region)) + geom_col(width = .7) +
      scale_y_continuous(labels = pct_axis, breaks = seq(0, 100, 25)) +
      labs(x = "Cluster", y = "Percentage of countries", fill = "WHO region") + chart_theme()
  }, res = 110)
  output$cluster_members <- renderTable({
    validate(need(!is.null(cluster_data), cluster_status)); req(input$cluster_select)
    d <- cluster_data[as.character(cluster_data$cluster) == input$cluster_select, , drop = FALSE]
    if (nzchar(trimws(input$cluster_search))) d <- d[grepl(tolower(trimws(input$cluster_search)), tolower(d$country), fixed = TRUE), , drop = FALSE]
    validate(need(nrow(d) > 0, "No matching countries."))
    d <- d[order(d$country), ]; data.frame(Country = d$country, Region = d$who_region, CFR = pct(d$cfr), Recovery = pct(d$recovery_rate), Growth = pct(d$weekly_growth_pct), Silhouette = round(d$silhouette_width, 4))
  }, digits = 4, striped = TRUE, spacing = "s")
  output$sensitivity_note <- renderUI(status_text(if (is.null(sensitivity)) "Sensitivity analysis pending. Install mclust later, run script 08 and save cluster_sensitivity.csv." else "Saved sensitivity results from script 08. Re-run after any changes to the clustering model."))
  output$sensitivity_table <- renderTable({req(!is.null(sensitivity)); sensitivity}, digits = 4, spacing = "s", striped = TRUE)
  output$stability_note <- renderUI(status_text(if (is.null(stability)) "Stability analysis pending; the rest of the dashboard works without it." else paste("Saved stability runs:", nrow(stability), "| Mean ARI:", round(mean(stability$ari), 4), "| Median ARI:", round(median(stability$ari), 4))))
  output$stability_chart_ui <- renderUI(if (!is.null(stability)) plotOutput("stability_plot", height = "260px"))
  output$stability_plot <- renderPlot({req(!is.null(stability)); ggplot(stability, aes(ari)) + geom_histogram(bins = 15, fill = colors[["confirmed"]], color = "white") + labs(x = "Adjusted Rand Index", y = "Runs") + chart_theme()}, res = 110)
  
  # Data quality
  bounds <- quantile(covid$confirmed, c(.25,.75)) + c(-1.5, 1.5) * IQR(covid$confirmed)
  outlier <- covid$confirmed < bounds[1] | covid$confirmed > bounds[2]
  output$quality_kpis <- renderUI(div(class = "metric-grid",
                                      metric("Core missing values", fmt(sum(is.na(covid[required])))), metric("Zero recoveries", fmt(sum(covid$zero_recovered_flag)), "Undefined deaths / recoveries ratio", colors[["active"]]),
                                      metric("Negative weekly changes", fmt(sum(covid$negative_growth_flag)), "Retained as recorded", colors[["active"]]), metric("Confirmed case outliers", fmt(sum(outlier)), "IQR method; retained")))
  output$quality_checks <- renderTable({
    data.frame(Check = c("Duplicate country identifiers", "Missing core fields", "Inconsistent case status totals", "Weekly count discrepancies", "Undefined deaths / recoveries ratios", "Non-finite defined ratios"),
               Count = c(sum(duplicated(covid$country)), sum(is.na(covid[required])), sum(covid$confirmed != covid$deaths + covid$recovered + covid$active), sum(covid$weekly_change != covid$calculated_change), sum(is.na(covid$death_recovery_ratio)), sum(!is.finite(covid$death_recovery_ratio[!is.na(covid$death_recovery_ratio)]))))
  }, spacing = "s")
  output$flagged_table <- renderTable({
    d <- covid[covid$zero_recovered_flag | covid$negative_growth_flag, , drop = FALSE]
    validate(need(nrow(d) > 0, "No flagged records."))
    data.frame(Country = d$country, Region = d$who_region, Confirmed = fmt(d$confirmed), Recovered = fmt(d$recovered), `Weekly change` = fmt(d$calculated_change), `Zero recoveries` = ifelse(d$zero_recovered_flag, "Yes", "No"), `Negative growth` = ifelse(d$negative_growth_flag, "Yes", "No"), check.names = FALSE)
  }, striped = TRUE, spacing = "s")
  output$outliers_table <- renderTable({
    d <- covid[outlier, , drop = FALSE]; validate(need(nrow(d) > 0, "No outliers by the IQR rule.")); d <- d[order(-d$confirmed), ]
    data.frame(Country = d$country, Region = d$who_region, Confirmed = fmt(d$confirmed), `Dataset share` = pct(100*d$confirmed/sum(covid$confirmed)), check.names = FALSE)
  }, striped = TRUE, spacing = "s")
}

# 5. Launch ------------------------------------------------------------------
shinyApp(ui = ui, server = server)

    ),
    
    mainPanel(
      
      h3("Global Overview"),
      
      tableOutput("summary_table")
      
    )
  )
)

# Server
server <- function(input, output) {
  
  filtered_data <- reactive({
    
    if (input$region == "All regions") {
      
      covid
      
    } else {
      
      covid %>%
        filter(who_region == input$region)
      
    }
  })
  
  output$summary_table <- renderTable({
    
    filtered_data() %>%
      summarise(
        Countries = n_distinct(country),
        Confirmed = sum(confirmed),
        Deaths = sum(deaths),
        Recovered = sum(recovered),
        Active = sum(active)
      )
    
  }, digits = 0)
  
}

# Run Application
shinyApp(ui = ui, server = server)