# ============================================================
# TECH PRODUCT SALES DASHBOARD — RESPONSIVE + MODERN THEME
# Data: export_tech_product_sales_data.xlsx.csv (in Downloads)
# ============================================================

library(shiny)
library(shinydashboard)
library(shinydashboardPlus)
library(bslib)
library(plotly)
library(DT)
library(dplyr)
library(lubridate)
library(readr)
library(scales)

# ------------------------------------------------------------
# 1. DATA LOADING
# ------------------------------------------------------------
DATA_FILENAME <- "export_tech_product_sales_data.xlsx.csv"

find_data_file <- function(filename = DATA_FILENAME) {
  candidates <- c(
    file.path(Sys.getenv("USERPROFILE"), "Downloads", filename),
    file.path(Sys.getenv("HOME"), "Downloads", filename),
    file.path(path.expand("~"), "Downloads", filename),
    filename
  )
  candidates <- candidates[nzchar(candidates)]
  for (p in candidates) if (file.exists(p)) return(normalizePath(p))
  NA_character_
}

load_sales <- function(path) {
  df <- read_csv(path, show_col_types = FALSE)
  names(df) <- trimws(names(df))
  df %>% mutate(
    Quantity           = as.numeric(Quantity),
    `Unit Price (INR)` = as.numeric(`Unit Price (INR)`),
    `Total Sale (INR)` = as.numeric(`Total Sale (INR)`),
    SalesDate          = as.Date(`Sales Date`),
    Month              = floor_date(SalesDate, "month"),
    Quarter            = paste0("Q", quarter(SalesDate), "-", year(SalesDate)),
    Year               = year(SalesDate),
    Weekday            = wday(SalesDate, label = TRUE, abbr = TRUE)
  )
}

AUTO_PATH  <- find_data_file()
sales_data <- if (!is.na(AUTO_PATH)) load_sales(AUTO_PATH) else NULL

# ------------------------------------------------------------
# 2. THEME + RESPONSIVE CSS
# ------------------------------------------------------------
app_theme <- bs_theme(
  version      = 5,
  bootswatch   = "flatly",
  primary      = "#6C5CE7",
  secondary    = "#00B894",
  success      = "#00B894",
  info         = "#0984E3",
  warning      = "#FDCB6E",
  danger       = "#D63031",
  base_font    = font_google("Inter"),
  heading_font = font_google("Poppins"),
  "enable-rounded" = TRUE
)

responsive_css <- tags$head(tags$style(HTML("
  body { background:#f4f6fb; font-family:'Inter', sans-serif; }
  .content-wrapper { background:#f4f6fb; }
  .box { border-radius:12px; box-shadow:0 2px 8px rgba(0,0,0,.06); border:none; }
  .box-header .box-title { font-weight:600; }
  .small-box { border-radius:12px; box-shadow:0 2px 8px rgba(0,0,0,.08); }
  .main-sidebar { transition:margin-left .25s ease; }
  @media (max-width: 768px) {
    .main-sidebar { margin-left: -270px; }
    .sidebar-open .main-sidebar { margin-left: 0; }
    .main-header .logo { width:60px; overflow:hidden; }
    .main-header .logo span { display:none; }
    .content-wrapper, .main-footer { margin-left:0 !important; }
    .main-header .navbar { margin-left:60px; }
  }
  @media (max-width: 992px) {
    .col-md-3, .col-md-4, .col-md-6, .col-md-7, .col-md-8, .col-md-12 {
      width: 100% !important; float:none !important;
    }
    .box { margin-bottom:16px; }
  }
  .small-box h3 { font-size:1.8rem; font-weight:700; }
  @media (max-width: 768px) {
    .small-box h3 { font-size:1.3rem; }
    .small-box p { font-size:.8rem; }
  }
  .sidebar .form-group { margin-bottom:12px; padding:0 12px; }
  .sidebar .shiny-input-container { width:100%; }
  .sidebar .selectize-input { min-height:40px; }
  .sidebar .btn { width:calc(100% - 24px); }
  .plotly, .js-plotly-plot { width:100% !important; }
  .nav-tabs { overflow-x:auto; flex-wrap:nowrap; }
  .nav-tabs > li { flex:0 0 auto; }
  @media (max-width: 768px) {
    .dataTables_wrapper { font-size:.8rem; }
    .dataTables_wrapper .dataTables_filter input { width:140px; }
  }
  .main-header .navbar { background:#6C5CE7; }
  .main-header .logo  { background:#5A4FCF; font-weight:700; }
  .main-header .logo:hover { background:#5A4FCF; }
")))

# ------------------------------------------------------------
# 3. UI
# ------------------------------------------------------------
ui <- dashboardPage(
  skin = "purple",
  title = "Tech Sales Dashboard",
  
  dashboardHeader(
    title = tags$span(tags$b("💻"), tags$span(" Tech Sales")),
    titleWidth = 260
  ),
  
  dashboardSidebar(
    width = 270,
    collapsed = TRUE,
    sidebarMenu(
      id = "tabs",
      menuItem("Overview",      tabName = "overview",  icon = icon("gauge-high")),
      menuItem("Products",      tabName = "products",  icon = icon("laptop")),
      menuItem("Geography",     tabName = "geography", icon = icon("location-dot")),
      menuItem("Channel & Pay", tabName = "channel",   icon = icon("credit-card")),
      menuItem("Time Trends",   tabName = "trends",    icon = icon("chart-line")),
      menuItem("Data Explorer", tabName = "explorer",  icon = icon("table"))
    ),
    hr(),
    tags$div(
      style = "padding:0 12px;",
      tags$h5("Data Source", style = "color:#cfd3e8; margin-top:8px;"),
      fileInput("file", NULL, accept = c(".csv", ".xlsx"),
                buttonLabel = "Browse…", placeholder = "No file"),
      tags$small(
        if (!is.null(sales_data))
          paste("Loaded:", basename(AUTO_PATH))
        else "Auto-detect failed — browse to CSV",
        style = "color:#9aa0c0;"
      )
    ),
    hr(),
    tags$div(
      style = "padding:0 12px;",
      tags$h5("Filters", style = "color:#cfd3e8;"),
      uiOutput("filter_ui"),
      actionButton("reset", "Reset Filters",
                   icon = icon("rotate-left"),
                   class = "btn-warning btn-block",
                   style = "margin-top:8px;")
    )
  ),
  
  dashboardBody(
    responsive_css,
    tags$script(HTML("
      function isMobile() { return window.innerWidth < 768; }
      $(document).on('shiny:connected', function() {
        if (isMobile()) $('body').addClass('sidebar-collapse');
      });
    ")),
    
    tabItems(
      tabItem(tabName = "overview",
              fluidRow(
                valueBoxOutput("vb_revenue",  width = 3),
                valueBoxOutput("vb_txns",     width = 3),
                valueBoxOutput("vb_units",    width = 3),
                valueBoxOutput("vb_avg_sale", width = 3)
              ),
              fluidRow(
                box(title = "Monthly Revenue Trend", status = "primary",
                    solidHeader = TRUE, width = 8,
                    plotlyOutput("plot_monthly", height = "360px")),
                box(title = "Revenue by Product", status = "info",
                    solidHeader = TRUE, width = 4,
                    plotlyOutput("plot_product_pie", height = "360px"))
              ),
              fluidRow(
                box(title = "Top States by Revenue", status = "success",
                    solidHeader = TRUE, width = 6,
                    plotlyOutput("plot_states", height = "320px")),
                box(title = "Revenue by Sales Channel", status = "warning",
                    solidHeader = TRUE, width = 6,
                    plotlyOutput("plot_channel_bar", height = "320px"))
              )
      ),
      tabItem(tabName = "products",
              fluidRow(
                box(title = "Revenue vs Units Sold by Product", status = "primary",
                    solidHeader = TRUE, width = 6,
                    plotlyOutput("plot_prod_scatter", height = "400px")),
                box(title = "Top 10 Products by Revenue", status = "success",
                    solidHeader = TRUE, width = 6,
                    plotlyOutput("plot_top_products", height = "400px"))
              ),
              fluidRow(
                box(title = "Product Performance Table", status = "info",
                    solidHeader = TRUE, width = 12,
                    DTOutput("tbl_products"))
              )
      ),
      tabItem(tabName = "geography",
              fluidRow(
                box(title = "Revenue by State (Top 15)", status = "primary",
                    solidHeader = TRUE, width = 7,
                    plotlyOutput("plot_state_bar", height = "420px")),
                box(title = "Top Cities", status = "success",
                    solidHeader = TRUE, width = 5,
                    plotlyOutput("plot_city_bar", height = "420px"))
              ),
              fluidRow(
                box(title = "State Summary", status = "info",
                    solidHeader = TRUE, width = 12,
                    DTOutput("tbl_states"))
              )
      ),
      tabItem(tabName = "channel",
              fluidRow(
                box(title = "Revenue by Sales Channel", status = "primary",
                    solidHeader = TRUE, width = 6,
                    plotlyOutput("plot_channel_donut", height = "360px")),
                box(title = "Revenue by Payment Type", status = "success",
                    solidHeader = TRUE, width = 6,
                    plotlyOutput("plot_payment_pie", height = "360px"))
              ),
              fluidRow(
                box(title = "Channel × Payment Matrix", status = "info",
                    solidHeader = TRUE, width = 12,
                    plotlyOutput("plot_channel_payment", height = "380px"))
              )
      ),
      tabItem(tabName = "trends",
              fluidRow(
                box(title = "Daily Revenue", status = "primary",
                    solidHeader = TRUE, width = 12,
                    plotlyOutput("plot_daily", height = "380px"))
              ),
              fluidRow(
                box(title = "Revenue by Day of Week", status = "info",
                    solidHeader = TRUE, width = 6,
                    plotlyOutput("plot_weekday", height = "340px")),
                box(title = "Quarterly Revenue", status = "success",
                    solidHeader = TRUE, width = 6,
                    plotlyOutput("plot_quarter", height = "340px"))
              )
      ),
      tabItem(tabName = "explorer",
              fluidRow(
                box(title = "Raw Transaction Data", status = "primary",
                    solidHeader = TRUE, width = 12,
                    DTOutput("tbl_raw"))
              )
      )
    )
  )
)

# ------------------------------------------------------------
# 4. SERVER
# ------------------------------------------------------------
server <- function(input, output, session) {
  
  data_rv <- reactiveVal(sales_data)
  
  observeEvent(input$file, {
    req(input$file)
    ext  <- tolower(tools::file_ext(input$file$name))
    path <- input$file$datapath
    df <- tryCatch({
      if (ext == "xlsx") {
        readxl::read_excel(path) %>% as.data.frame() %>% {
          names(.) <- trimws(names(.))
          mutate(.,
                 Quantity           = as.numeric(Quantity),
                 `Unit Price (INR)` = as.numeric(`Unit Price (INR)`),
                 `Total Sale (INR)` = as.numeric(`Total Sale (INR)`),
                 SalesDate          = as.Date(`Sales Date`),
                 Month              = floor_date(SalesDate, "month"),
                 Quarter            = paste0("Q", quarter(SalesDate), "-", year(SalesDate)),
                 Year               = year(SalesDate),
                 Weekday            = wday(SalesDate, label = TRUE, abbr = TRUE))
        }
      } else load_sales(path)
    }, error = function(e) {
      showNotification(paste("Read failed:", e$message), type = "error")
      NULL
    })
    if (!is.null(df)) {
      data_rv(df)
      showNotification(paste("Loaded", nrow(df), "rows"), type = "message")
    }
  })
  
  output$filter_ui <- renderUI({
    df <- data_rv()
    if (is.null(df) || nrow(df) == 0)
      return(tags$p("Load a file first.", style = "color:#9aa0c0;"))
    tagList(
      dateRangeInput("date_range", "Sales Date",
                     start = min(df$SalesDate), end = max(df$SalesDate)),
      selectInput("product", "Product",
                  choices = c("All", sort(unique(df$Product))),
                  selected = "All", multiple = TRUE),
      selectInput("state", "State",
                  choices = c("All", sort(unique(df$State))),
                  selected = "All", multiple = TRUE),
      selectInput("channel", "Sales Channel",
                  choices = c("All", sort(unique(df$`Sales Channel`))),
                  selected = "All", multiple = TRUE),
      selectInput("payment", "Payment Type",
                  choices = c("All", sort(unique(df$`Payment Type`))),
                  selected = "All", multiple = TRUE)
    )
  })
  
  observeEvent(input$reset, {
    df <- data_rv()
    if (is.null(df) || nrow(df) == 0) return()
    updateDateRangeInput(session, "date_range",
                         start = min(df$SalesDate), end = max(df$SalesDate))
    updateSelectInput(session, "product", selected = "All")
    updateSelectInput(session, "state",   selected = "All")
    updateSelectInput(session, "channel", selected = "All")
    updateSelectInput(session, "payment", selected = "All")
  })
  
  filtered <- reactive({
    df <- data_rv()
    req(df, nrow(df) > 0)
    if (!is.null(input$date_range))
      df <- df %>% filter(SalesDate >= input$date_range[1],
                          SalesDate <= input$date_range[2])
    if (!is.null(input$product) && !("All" %in% input$product))
      df <- df %>% filter(Product %in% input$product)
    if (!is.null(input$state) && !("All" %in% input$state))
      df <- df %>% filter(State %in% input$state)
    if (!is.null(input$channel) && !("All" %in% input$channel))
      df <- df %>% filter(`Sales Channel` %in% input$channel)
    if (!is.null(input$payment) && !("All" %in% input$payment))
      df <- df %>% filter(`Payment Type` %in% input$payment)
    df
  })
  
  # ---- KPIs ----
  output$vb_revenue <- renderValueBox({
    val <- sum(filtered()$`Total Sale (INR)`, na.rm = TRUE)
    valueBox(paste0("₹", format(round(val), big.mark = ",")),
             "Total Revenue", icon = icon("indian-rupee-sign"), color = "green")
  })
  output$vb_txns <- renderValueBox({
    valueBox(format(nrow(filtered()), big.mark = ","),
             "Transactions", icon = icon("receipt"), color = "blue")
  })
  output$vb_units <- renderValueBox({
    valueBox(format(sum(filtered()$Quantity, na.rm = TRUE), big.mark = ","),
             "Units Sold", icon = icon("boxes"), color = "purple")
  })
  output$vb_avg_sale <- renderValueBox({
    avg <- mean(filtered()$`Total Sale (INR)`, na.rm = TRUE)
    valueBox(paste0("₹", format(round(avg, 0), big.mark = ",")),
             "Avg Sale / Txn", icon = icon("chart-line"), color = "yellow")
  })
  
  rplot <- function(p) plotly::config(p, responsive = TRUE, displaylogo = FALSE)
  
  # ---- Overview ----
  output$plot_monthly <- renderPlotly({
    df <- filtered() %>% group_by(Month) %>%
      summarise(Revenue = sum(`Total Sale (INR)`, na.rm = TRUE), .groups = "drop") %>%
      arrange(Month)
    rplot(plot_ly(df, x = ~Month, y = ~Revenue, type = "scatter",
                  mode = "lines+markers", fill = "tozeroy",
                  line = list(color = "#6C5CE7", width = 3),
                  fillcolor = "rgba(108,92,231,0.15)") %>%
            layout(xaxis = list(title = "Month"),
                   yaxis = list(title = "Revenue (₹)"),
                   margin = list(l = 60, r = 20, t = 20, b = 50)))
  })
  
  output$plot_product_pie <- renderPlotly({
    df <- filtered() %>% group_by(Product) %>%
      summarise(Revenue = sum(`Total Sale (INR)`, na.rm = TRUE), .groups = "drop")
    rplot(plot_ly(df, labels = ~Product, values = ~Revenue,
                  type = "pie", hole = 0.45) %>%
            layout(legend = list(orientation = "h", y = -0.1),
                   margin = list(l = 10, r = 10, t = 10, b = 40)))
  })
  
  output$plot_states <- renderPlotly({
    df <- filtered() %>% group_by(State) %>%
      summarise(Revenue = sum(`Total Sale (INR)`, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(Revenue)) %>% head(10)
    rplot(plot_ly(df, x = ~Revenue, y = ~reorder(State, Revenue),
                  type = "bar", orientation = "h",
                  marker = list(color = "#00B894"),
                  text = ~paste0("₹", format(round(Revenue), big.mark = ",")),
                  textposition = "outside") %>%
            layout(xaxis = list(title = "Revenue (₹)"),
                   yaxis = list(title = ""),
                   margin = list(l = 130, r = 40, t = 10, b = 40)))
  })
  
  output$plot_channel_bar <- renderPlotly({
    df <- filtered() %>% group_by(`Sales Channel`) %>%
      summarise(Revenue = sum(`Total Sale (INR)`, na.rm = TRUE), .groups = "drop")
    rplot(plot_ly(df, x = ~`Sales Channel`, y = ~Revenue, type = "bar",
                  marker = list(color = "#FDCB6E")) %>%
            layout(xaxis = list(title = "Channel"),
                   yaxis = list(title = "Revenue (₹)"),
                   margin = list(l = 60, r = 20, t = 20, b = 50)))
  })
  
  # ---- Products ----
  output$plot_prod_scatter <- renderPlotly({
    df <- filtered() %>% group_by(Product) %>%
      summarise(Revenue = sum(`Total Sale (INR)`, na.rm = TRUE),
                Units   = sum(Quantity, na.rm = TRUE), .groups = "drop")
    rplot(plot_ly(df, x = ~Units, y = ~Revenue, text = ~Product,
                  type = "scatter", mode = "markers+text",
                  marker = list(size = ~sqrt(Revenue)/8 + 10,
                                color = ~Revenue, colorscale = "Viridis",
                                showscale = TRUE),
                  textposition = "top center") %>%
            layout(xaxis = list(title = "Units Sold"),
                   yaxis = list(title = "Revenue (₹)"),
                   margin = list(l = 60, r = 20, t = 30, b = 50)))
  })
  
  output$plot_top_products <- renderPlotly({
    df <- filtered() %>% group_by(Product) %>%
      summarise(Revenue = sum(`Total Sale (INR)`, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(Revenue)) %>% head(10)
    rplot(plot_ly(df, x = ~Revenue, y = ~reorder(Product, Revenue),
                  type = "bar", orientation = "h",
                  marker = list(color = "#0984E3")) %>%
            layout(xaxis = list(title = "Revenue (₹)"),
                   yaxis = list(title = ""),
                   margin = list(l = 120, r = 20, t = 10, b = 40)))
  })
  
  output$tbl_products <- renderDT({
    df <- filtered() %>% group_by(Product) %>%
      summarise(Transactions = n(),
                Units        = sum(Quantity, na.rm = TRUE),
                Revenue      = round(sum(`Total Sale (INR)`, na.rm = TRUE), 0),
                AvgUnitPrice = round(mean(`Unit Price (INR)`, na.rm = TRUE), 0),
                .groups      = "drop") %>%
      arrange(desc(Revenue))
    datatable(df, rownames = FALSE,
              options = list(pageLength = 10, scrollX = TRUE)) %>%
      formatCurrency(c("Revenue", "AvgUnitPrice"), "₹", digits = 0)
  })
  
  # ---- Geography ----
  output$plot_state_bar <- renderPlotly({
    df <- filtered() %>% group_by(State) %>%
      summarise(Revenue = sum(`Total Sale (INR)`, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(Revenue)) %>% head(15)
    rplot(plot_ly(df, x = ~reorder(State, Revenue), y = ~Revenue,
                  type = "bar", marker = list(color = "#6C5CE7")) %>%
            layout(xaxis = list(title = "State", tickangle = -40),
                   yaxis = list(title = "Revenue (₹)"),
                   margin = list(l = 60, r = 20, t = 10, b = 90)))
  })
  
  output$plot_city_bar <- renderPlotly({
    df <- filtered() %>% group_by(City) %>%
      summarise(Revenue = sum(`Total Sale (INR)`, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(Revenue)) %>% head(10)
    rplot(plot_ly(df, x = ~Revenue, y = ~reorder(City, Revenue),
                  type = "bar", orientation = "h",
                  marker = list(color = "#D63031")) %>%
            layout(xaxis = list(title = "Revenue (₹)"),
                   yaxis = list(title = ""),
                   margin = list(l = 120, r = 20, t = 10, b = 40)))
  })
  
  output$tbl_states <- renderDT({
    df <- filtered() %>% group_by(State) %>%
      summarise(Transactions = n(),
                Units        = sum(Quantity, na.rm = TRUE),
                Revenue      = round(sum(`Total Sale (INR)`, na.rm = TRUE), 0),
                Cities       = n_distinct(City),
                .groups      = "drop") %>%
      arrange(desc(Revenue))
    datatable(df, rownames = FALSE, filter = "top",
              options = list(pageLength = 10, scrollX = TRUE)) %>%
      formatCurrency("Revenue", "₹", digits = 0)
  })
  
  # ---- Channel & Payment ----
  output$plot_channel_donut <- renderPlotly({
    df <- filtered() %>% group_by(`Sales Channel`) %>%
      summarise(Revenue = sum(`Total Sale (INR)`, na.rm = TRUE), .groups = "drop")
    rplot(plot_ly(df, labels = ~`Sales Channel`, values = ~Revenue,
                  type = "pie", hole = 0.5) %>%
            layout(legend = list(orientation = "h", y = -0.1),
                   margin = list(l = 10, r = 10, t = 10, b = 40)))
  })
  
  output$plot_payment_pie <- renderPlotly({
    df <- filtered() %>% group_by(`Payment Type`) %>%
      summarise(Revenue = sum(`Total Sale (INR)`, na.rm = TRUE), .groups = "drop")
    rplot(plot_ly(df, labels = ~`Payment Type`, values = ~Revenue,
                  type = "pie") %>%
            layout(legend = list(orientation = "h", y = -0.1),
                   margin = list(l = 10, r = 10, t = 10, b = 40)))
  })
  
  output$plot_channel_payment <- renderPlotly({
    df <- filtered() %>% group_by(`Sales Channel`, `Payment Type`) %>%
      summarise(Revenue = sum(`Total Sale (INR)`, na.rm = TRUE), .groups = "drop")
    rplot(plot_ly(df, x = ~`Sales Channel`, y = ~`Payment Type`, z = ~Revenue,
                  type = "heatmap", colorscale = "YlGnBu",
                  text = ~paste0("₹", format(round(Revenue), big.mark = ",")),
                  hovertemplate = "%{x} / %{y}<br>Revenue: %{text}<extra></extra>") %>%
            layout(xaxis = list(title = "Sales Channel"),
                   yaxis = list(title = "Payment Type"),
                   margin = list(l = 100, r = 20, t = 10, b = 50)))
  })
  
  # ---- Trends ----
  output$plot_daily <- renderPlotly({
    df <- filtered() %>% group_by(SalesDate) %>%
      summarise(Revenue = sum(`Total Sale (INR)`, na.rm = TRUE), .groups = "drop") %>%
      arrange(SalesDate)
    rplot(plot_ly(df, x = ~SalesDate, y = ~Revenue, type = "scatter",
                  mode = "lines", line = list(color = "#00B894", width = 2)) %>%
            layout(xaxis = list(title = "Date"),
                   yaxis = list(title = "Revenue (₹)"),
                   margin = list(l = 60, r = 20, t = 10, b = 50)))
  })
  
  output$plot_weekday <- renderPlotly({
    df <- filtered() %>% group_by(Weekday) %>%
      summarise(Revenue = sum(`Total Sale (INR)`, na.rm = TRUE), .groups = "drop")
    rplot(plot_ly(df, x = ~Weekday, y = ~Revenue, type = "bar",
                  marker = list(color = "#E17055")) %>%
            layout(xaxis = list(title = "Day of Week"),
                   yaxis = list(title = "Revenue (₹)"),
                   margin = list(l = 60, r = 20, t = 10, b = 50)))
  })
  
  output$plot_quarter <- renderPlotly({
    df <- filtered() %>% group_by(Quarter) %>%
      summarise(Revenue = sum(`Total Sale (INR)`, na.rm = TRUE), .groups = "drop") %>%
      arrange(Quarter)
    rplot(plot_ly(df, x = ~Quarter, y = ~Revenue, type = "bar",
                  marker = list(color = "#00CEC9")) %>%
            layout(xaxis = list(title = "Quarter"),
                   yaxis = list(title = "Revenue (₹)"),
                   margin = list(l = 60, r = 20, t = 10, b = 50)))
  })
  
  # ---- Raw data ----
  output$tbl_raw <- renderDT({
    datatable(filtered(), rownames = FALSE, filter = "top",
              extensions = "Buttons",
              options = list(
                pageLength = 15, scrollX = TRUE,
                dom = "Bfrtip",
                buttons = c("copy", "csv", "excel", "pdf", "print"),
                responsive = TRUE
              )) %>%
      formatCurrency(c("Unit Price (INR)", "Total Sale (INR)"),
                     "₹", digits = 0)
  })
}

# ------------------------------------------------------------
# 5. RUN
# ------------------------------------------------------------
shinyApp(ui, server)


echo "# tech-sales-dashboad-using-r-" >> README.md
git init
git add README.md
git commit -m "first commit"
git branch -M main
git remote add origin https://github.com/nihalnavin-23/tech-sales-dashboad-using-r-.git
git push -u origin main