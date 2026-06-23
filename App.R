# ============================================================
# AnalystLab Africa — Week 4: Superstore Sales Shiny Dashboard
# Author: Zephania|Batch B Intern | Tool: R Shiny + Plotly
# Dataset: Sample Superstore (9,994 transactions, 2014–2017)
# ============================================================

# ── 0. Install & Load Packages ──────────────────────────────
packages <- c("shiny", "shinydashboard", "plotly", "dplyr",
              "lubridate", "DT", "scales", "RColorBrewer", "tidyr")

installed <- rownames(installed.packages())
for (pkg in packages) {
  if (!pkg %in% installed) install.packages(pkg, repos = "https://cran.rstudio.com/")
}
lapply(packages, library, character.only = TRUE)

# ── 1. Load & Prepare Data ──────────────────────────────────
df <- read.csv("Sample - Superstore.csv",
               stringsAsFactors = FALSE,
               fileEncoding = "latin1")

df$Order.Date  <- as.Date(df$Order.Date,  format = "%m/%d/%Y")
df$Ship.Date   <- as.Date(df$Ship.Date,   format = "%m/%d/%Y")
df$Year        <- as.integer(format(df$Order.Date, "%Y"))
df$Month       <- format(df$Order.Date, "%Y-%m")
df$YearMonth   <- as.Date(paste0(df$Month, "-01"))

# Colour palette
PALETTE <- c("#2563EB", "#10B981", "#F59E0B", "#EF4444",
             "#8B5CF6", "#06B6D4", "#EC4899")

# ── 2. UI ────────────────────────────────────────────────────
ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(title = "📊 Superstore Analytics"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("🏠 Overview",         tabName = "overview",  icon = icon("home")),
      menuItem("📈 Sales Trends",      tabName = "trends",    icon = icon("chart-line")),
      menuItem("🗺️ Regional Analysis", tabName = "regional",  icon = icon("map")),
      menuItem("📦 Product Analysis",  tabName = "products",  icon = icon("boxes")),
      menuItem("👥 Customer Segments", tabName = "segments",  icon = icon("users")),
      menuItem("📋 Data Explorer",     tabName = "data",      icon = icon("table"))
    ),
    
    hr(),
    h5("  🔧 Global Filters", style = "color:#ccc; padding-left:15px"),
    
    selectInput("filter_year", "Year",
                choices = c("All", sort(unique(df$Year))),
                selected = "All"),
    
    selectInput("filter_region", "Region",
                choices = c("All", unique(df$Region)),
                selected = "All"),
    
    selectInput("filter_category", "Category",
                choices = c("All", unique(df$Category)),
                selected = "All"),
    
    selectInput("filter_segment", "Segment",
                choices = c("All", unique(df$Segment)),
                selected = "All"),
    
    br(),
    actionButton("reset_filters", "Reset Filters",
                 icon = icon("undo"),
                 style = "margin-left:15px; background:#2563EB; color:white; border:none;")
  ),
  
  dashboardBody(
    # Custom CSS
    tags$head(tags$style(HTML("
      .skin-blue .main-header .logo { background-color: #1E3A5F; font-weight:bold; }
      .skin-blue .main-header .navbar { background-color: #1E3A5F; }
      .skin-blue .main-sidebar { background-color: #1a2942; }
      .skin-blue .sidebar-menu > li.active > a { background-color: #2563EB; }
      .kpi-box { border-radius:12px; padding:20px; color:white; text-align:center; margin-bottom:10px; }
      .kpi-value { font-size:28px; font-weight:700; }
      .kpi-label { font-size:13px; opacity:0.85; margin-top:4px; }
      .kpi-delta { font-size:12px; margin-top:6px; }
      .content-wrapper { background:#F0F4F8; }
      .box { border-radius:10px; box-shadow: 0 2px 8px rgba(0,0,0,0.08); }
    "))),
    
    tabItems(
      
      # ── TAB 1: Overview ──────────────────────────────────
      tabItem(tabName = "overview",
              h2("📊 Executive Dashboard", style="font-weight:700; color:#1E3A5F; margin-bottom:20px"),
              
              fluidRow(
                column(2, div(class="kpi-box", style="background: linear-gradient(135deg,#2563EB,#1E40AF)",
                              div(class="kpi-value", textOutput("kpi_sales")),
                              div(class="kpi-label", "💰 Total Revenue"),
                              div(class="kpi-delta", textOutput("kpi_sales_delta"))
                )),
                column(2, div(class="kpi-box", style="background: linear-gradient(135deg,#10B981,#059669)",
                              div(class="kpi-value", textOutput("kpi_profit")),
                              div(class="kpi-label", "📈 Total Profit"),
                              div(class="kpi-delta", textOutput("kpi_margin"))
                )),
                column(2, div(class="kpi-box", style="background: linear-gradient(135deg,#F59E0B,#D97706)",
                              div(class="kpi-value", textOutput("kpi_orders")),
                              div(class="kpi-label", "🛒 Total Orders"),
                              div(class="kpi-delta", textOutput("kpi_avg_order"))
                )),
                column(2, div(class="kpi-box", style="background: linear-gradient(135deg,#8B5CF6,#6D28D9)",
                              div(class="kpi-value", textOutput("kpi_customers")),
                              div(class="kpi-label", "👥 Unique Customers"),
                              div(class="kpi-delta", "793 total")
                )),
                column(2, div(class="kpi-box", style="background: linear-gradient(135deg,#EF4444,#DC2626)",
                              div(class="kpi-value", textOutput("kpi_qty")),
                              div(class="kpi-label", "📦 Units Sold"),
                              div(class="kpi-delta", "Across all categories")
                )),
                column(2, div(class="kpi-box", style="background: linear-gradient(135deg,#06B6D4,#0891B2)",
                              div(class="kpi-value", textOutput("kpi_discount")),
                              div(class="kpi-label", "🏷️ Avg Discount"),
                              div(class="kpi-delta", "Average applied")
                ))
              ),
              
              fluidRow(
                box(title="📈 Monthly Revenue & Profit Trend", width=8, solidHeader=TRUE, status="primary",
                    plotlyOutput("overview_trend", height="300px")),
                box(title="🍕 Sales by Category", width=4, solidHeader=TRUE, status="info",
                    plotlyOutput("overview_pie", height="300px"))
              ),
              
              fluidRow(
                box(title="🌍 Sales by Region", width=6, solidHeader=TRUE, status="success",
                    plotlyOutput("overview_region_bar", height="280px")),
                box(title="💡 Key Business Insights", width=6, solidHeader=TRUE, status="warning",
                    tags$ul(style="padding:15px; line-height:2",
                            tags$li("🏆 West region leads with $725K in sales (31.6% of total)"),
                            tags$li("💰 Technology has highest profit margin at 17.4%"),
                            tags$li("⚠️ Tables sub-category is unprofitable (−$17.7K loss)"),
                            tags$li("📈 Revenue grew 51.4% from 2014 to 2017"),
                            tags$li("🏙️ California generates 19.9% of total company revenue"),
                            tags$li("🎯 Consumer segment drives 50.5% of all sales"),
                            tags$li("🔖 High discounts (>40%) strongly correlate with losses"),
                            tags$li("📦 Office Supplies has the highest order frequency")
                    ))
              )
      ),
      
      # ── TAB 2: Sales Trends ──────────────────────────────
      tabItem(tabName = "trends",
              h2("📈 Sales & Profit Trends", style="font-weight:700; color:#1E3A5F"),
              
              fluidRow(
                box(title="Annual Performance", width=12, solidHeader=TRUE, status="primary",
                    plotlyOutput("yearly_trend", height="320px"))
              ),
              fluidRow(
                box(title="Monthly Sales Seasonality", width=8, solidHeader=TRUE, status="info",
                    plotlyOutput("monthly_trend", height="300px")),
                box(title="Year-over-Year Growth", width=4, solidHeader=TRUE, status="success",
                    plotlyOutput("yoy_growth", height="300px"))
              ),
              fluidRow(
                box(title="Sales vs Profit by Discount Level", width=6, solidHeader=TRUE, status="warning",
                    plotlyOutput("discount_scatter", height="300px")),
                box(title="Shipping Mode Analysis", width=6, solidHeader=TRUE, status="danger",
                    plotlyOutput("ship_mode", height="300px"))
              )
      ),
      
      # ── TAB 3: Regional Analysis ─────────────────────────
      tabItem(tabName = "regional",
              h2("🗺️ Regional Performance Analysis", style="font-weight:700; color:#1E3A5F"),
              
              fluidRow(
                box(title="Sales & Profit by Region", width=6, solidHeader=TRUE, status="primary",
                    plotlyOutput("region_grouped", height="320px")),
                box(title="Profit Margin by Region", width=6, solidHeader=TRUE, status="success",
                    plotlyOutput("region_margin", height="320px"))
              ),
              fluidRow(
                box(title="Top 15 States by Revenue", width=12, solidHeader=TRUE, status="info",
                    plotlyOutput("state_bar", height="380px"))
              )
      ),
      
      # ── TAB 4: Product Analysis ──────────────────────────
      tabItem(tabName = "products",
              h2("📦 Product Performance Analysis", style="font-weight:700; color:#1E3A5F"),
              
              fluidRow(
                box(title="Category Profitability", width=6, solidHeader=TRUE, status="primary",
                    plotlyOutput("cat_profit", height="300px")),
                box(title="Sub-Category: Sales vs Profit Bubble", width=6, solidHeader=TRUE, status="danger",
                    plotlyOutput("subcat_bubble", height="300px"))
              ),
              fluidRow(
                box(title="Sub-Category Performance Heatmap (Profit)", width=12, solidHeader=TRUE, status="warning",
                    plotlyOutput("subcat_bar", height="360px"))
              )
      ),
      
      # ── TAB 5: Customer Segments ─────────────────────────
      tabItem(tabName = "segments",
              h2("👥 Customer Segment Analysis", style="font-weight:700; color:#1E3A5F"),
              
              fluidRow(
                box(title="Revenue by Segment", width=4, solidHeader=TRUE, status="primary",
                    plotlyOutput("seg_donut", height="300px")),
                box(title="Segment Profit Margin Comparison", width=8, solidHeader=TRUE, status="success",
                    plotlyOutput("seg_grouped", height="300px"))
              ),
              fluidRow(
                box(title="Segment × Category Sales Matrix", width=12, solidHeader=TRUE, status="info",
                    plotlyOutput("seg_cat_heatmap", height="340px"))
              )
      ),
      
      # ── TAB 6: Data Explorer ─────────────────────────────
      tabItem(tabName = "data",
              h2("📋 Raw Data Explorer", style="font-weight:700; color:#1E3A5F"),
              fluidRow(
                box(title="Filtered Dataset", width=12, solidHeader=TRUE, status="primary",
                    DTOutput("data_table"))
              )
      )
    )
  )
)

# ── 3. SERVER ────────────────────────────────────────────────
server <- function(input, output, session) {
  
  # Reactive filtered data
  filtered <- reactive({
    d <- df
    if (input$filter_year     != "All") d <- d[d$Year     == as.integer(input$filter_year), ]
    if (input$filter_region   != "All") d <- d[d$Region   == input$filter_region, ]
    if (input$filter_category != "All") d <- d[d$Category == input$filter_category, ]
    if (input$filter_segment  != "All") d <- d[d$Segment  == input$filter_segment, ]
    d
  })
  
  # Reset filters
  observeEvent(input$reset_filters, {
    updateSelectInput(session, "filter_year",     selected = "All")
    updateSelectInput(session, "filter_region",   selected = "All")
    updateSelectInput(session, "filter_category", selected = "All")
    updateSelectInput(session, "filter_segment",  selected = "All")
  })
  
  # ── KPI Outputs ──
  output$kpi_sales     <- renderText(paste0("$", format(round(sum(filtered()$Sales)/1e6, 2), nsmall=2), "M"))
  output$kpi_profit    <- renderText(paste0("$", format(round(sum(filtered()$Profit)/1e3, 1), nsmall=1), "K"))
  output$kpi_orders    <- renderText(format(length(unique(filtered()$Order.ID)), big.mark=","))
  output$kpi_customers <- renderText(format(length(unique(filtered()$Customer.ID)), big.mark=","))
  output$kpi_qty       <- renderText(format(sum(filtered()$Quantity), big.mark=","))
  output$kpi_margin    <- renderText(paste0("Margin: ", round(sum(filtered()$Profit)/sum(filtered()$Sales)*100, 1), "%"))
  output$kpi_avg_order <- renderText(paste0("Avg: $", round(sum(filtered()$Sales)/length(unique(filtered()$Order.ID)), 0)))
  output$kpi_discount  <- renderText(paste0(round(mean(filtered()$Discount)*100, 1), "%"))
  output$kpi_sales_delta <- renderText({
    yr <- sort(unique(df$Year))
    if (length(yr) > 1) {
      last  <- sum(df[df$Year == max(yr), "Sales"])
      prev  <- sum(df[df$Year == max(yr)-1, "Sales"])
      pct   <- round((last - prev) / prev * 100, 1)
      paste0(ifelse(pct > 0, "▲", "▼"), " ", abs(pct), "% vs prior year")
    } else ""
  })
  
  # ── Overview Charts ──
  output$overview_trend <- renderPlotly({
    d <- filtered() %>%
      group_by(Month, YearMonth) %>%
      summarise(Sales = sum(Sales), Profit = sum(Profit), .groups="drop") %>%
      arrange(YearMonth)
    plot_ly(d, x=~YearMonth) %>%
      add_bars(y=~Sales, name="Sales", marker=list(color="#93C5FD"), opacity=0.8) %>%
      add_lines(y=~Profit, name="Profit", line=list(color="#10B981", width=3), yaxis="y2") %>%
      layout(
        yaxis  = list(title="Sales ($)", tickformat="$,.0f"),
        yaxis2 = list(overlaying="y", side="right", title="Profit ($)", tickformat="$,.0f"),
        legend = list(orientation="h", y=-0.2),
        plot_bgcolor="#FAFAFA", paper_bgcolor="white",
        margin = list(r=60)
      )
  })
  
  output$overview_pie <- renderPlotly({
    d <- filtered() %>% group_by(Category) %>% summarise(Sales=sum(Sales))
    plot_ly(d, labels=~Category, values=~Sales, type="pie",
            marker=list(colors=c("#2563EB","#10B981","#F59E0B")),
            textinfo="label+percent", hole=0.35) %>%
      layout(showlegend=TRUE, paper_bgcolor="white",
             legend=list(orientation="h", y=-0.1))
  })
  
  output$overview_region_bar <- renderPlotly({
    d <- filtered() %>%
      group_by(Region) %>%
      summarise(Sales=sum(Sales), Profit=sum(Profit)) %>%
      arrange(desc(Sales))
    plot_ly(d, x=~reorder(Region, -Sales), y=~Sales, type="bar",
            name="Sales", marker=list(color=PALETTE[1]),
            text=~paste0("$", format(round(Sales), big.mark=",")),
            textposition="outside") %>%
      layout(xaxis=list(title=""), yaxis=list(title="Sales ($)", tickformat="$,.0f"),
             plot_bgcolor="#FAFAFA", paper_bgcolor="white")
  })
  
  # ── Sales Trends Charts ──
  output$yearly_trend <- renderPlotly({
    d <- filtered() %>%
      group_by(Year) %>%
      summarise(Sales=sum(Sales), Profit=sum(Profit), Orders=n_distinct(Order.ID))
    plot_ly(d, x=~Year) %>%
      add_bars(y=~Sales, name="Sales", marker=list(color="#2563EB"), opacity=0.85) %>%
      add_lines(y=~Profit, name="Profit", line=list(color="#10B981", width=3), yaxis="y2") %>%
      add_lines(y=~Orders*100, name="Orders×100", line=list(color="#F59E0B", width=2, dash="dot"), yaxis="y2") %>%
      layout(
        yaxis  = list(title="Revenue ($)", tickformat="$,.0f"),
        yaxis2 = list(overlaying="y", side="right", title="Profit ($)", tickformat="$,.0f"),
        xaxis  = list(title="Year", tickmode="array", tickvals=unique(d$Year)),
        plot_bgcolor="#FAFAFA", paper_bgcolor="white",
        legend = list(orientation="h", y=-0.2),
        margin = list(r=60)
      )
  })
  
  output$monthly_trend <- renderPlotly({
    d <- filtered() %>%
      group_by(Month, YearMonth) %>%
      summarise(Sales=sum(Sales), .groups="drop") %>% arrange(YearMonth)
    plot_ly(d, x=~YearMonth, y=~Sales, type="scatter", mode="lines+markers",
            line=list(color="#2563EB", width=2),
            marker=list(color="#2563EB", size=5),
            fill="tozeroy", fillcolor="rgba(37,99,235,0.1)") %>%
      layout(xaxis=list(title=""), yaxis=list(title="Monthly Sales ($)", tickformat="$,.0f"),
             plot_bgcolor="#FAFAFA", paper_bgcolor="white")
  })
  
  output$yoy_growth <- renderPlotly({
    d <- df %>% group_by(Year) %>% summarise(Sales=sum(Sales)) %>%
      mutate(Growth=round((Sales - lag(Sales))/lag(Sales)*100, 1)) %>%
      filter(!is.na(Growth))
    plot_ly(d, x=~Year, y=~Growth, type="bar",
            marker=list(color=ifelse(d$Growth > 0, "#10B981", "#EF4444")),
            text=~paste0(Growth, "%"), textposition="outside") %>%
      layout(yaxis=list(title="YoY Growth (%)"),
             xaxis=list(title="", tickmode="array", tickvals=d$Year),
             plot_bgcolor="#FAFAFA", paper_bgcolor="white")
  })
  
  output$discount_scatter <- renderPlotly({
    d <- filtered() %>%
      mutate(DiscBucket = cut(Discount, breaks=c(-0.01,0,0.1,0.2,0.3,0.4,1),
                              labels=c("0%","1-10%","11-20%","21-30%","31-40%",">40%"))) %>%
      group_by(DiscBucket) %>%
      summarise(Sales=sum(Sales), Profit=sum(Profit), n=n(), .groups="drop")
    plot_ly(d, x=~Sales, y=~Profit, size=~n, color=~DiscBucket,
            type="scatter", mode="markers",
            marker=list(sizemode="diameter", opacity=0.7),
            text=~paste0("Discount: ", DiscBucket, "<br>Sales: $", format(round(Sales), big.mark=","),
                         "<br>Profit: $", format(round(Profit), big.mark=","), "<br>Orders: ", n)) %>%
      layout(xaxis=list(title="Total Sales ($)", tickformat="$,.0f"),
             yaxis=list(title="Total Profit ($)", tickformat="$,.0f"),
             plot_bgcolor="#FAFAFA", paper_bgcolor="white")
  })
  
  output$ship_mode <- renderPlotly({
    d <- filtered() %>%
      group_by(Ship.Mode) %>%
      summarise(Sales=sum(Sales), Profit=sum(Profit), Orders=n_distinct(Order.ID)) %>%
      arrange(desc(Sales))
    plot_ly(d, x=~reorder(Ship.Mode, -Sales)) %>%
      add_bars(y=~Sales, name="Sales", marker=list(color="#2563EB"), yaxis="y") %>%
      add_bars(y=~Profit, name="Profit", marker=list(color="#10B981"), yaxis="y") %>%
      layout(barmode="group",
             xaxis=list(title=""), yaxis=list(title="Amount ($)", tickformat="$,.0f"),
             plot_bgcolor="#FAFAFA", paper_bgcolor="white",
             legend=list(orientation="h", y=-0.2))
  })
  
  # ── Regional Charts ──
  output$region_grouped <- renderPlotly({
    d <- filtered() %>%
      group_by(Region) %>%
      summarise(Sales=sum(Sales), Profit=sum(Profit)) %>%
      arrange(desc(Sales))
    plot_ly(d, x=~Region) %>%
      add_bars(y=~Sales, name="Sales", marker=list(color="#2563EB")) %>%
      add_bars(y=~Profit, name="Profit", marker=list(color="#10B981")) %>%
      layout(barmode="group",
             yaxis=list(title="Amount ($)", tickformat="$,.0f"),
             plot_bgcolor="#FAFAFA", paper_bgcolor="white",
             legend=list(orientation="h", y=-0.2))
  })
  
  output$region_margin <- renderPlotly({
    d <- filtered() %>%
      group_by(Region) %>%
      summarise(Margin=round(sum(Profit)/sum(Sales)*100, 2)) %>%
      arrange(desc(Margin))
    plot_ly(d, x=~reorder(Region, Margin), y=~Margin, type="bar",
            orientation="v",
            marker=list(color=ifelse(d$Margin > 0, "#10B981", "#EF4444")),
            text=~paste0(Margin, "%"), textposition="outside") %>%
      layout(yaxis=list(title="Profit Margin (%)"),
             xaxis=list(title=""),
             plot_bgcolor="#FAFAFA", paper_bgcolor="white")
  })
  
  output$state_bar <- renderPlotly({
    d <- filtered() %>%
      group_by(State) %>%
      summarise(Sales=sum(Sales), Profit=sum(Profit)) %>%
      arrange(desc(Sales)) %>% head(15)
    plot_ly(d, x=~reorder(State, Sales), y=~Sales, type="bar", orientation="v",
            marker=list(color=colorRampPalette(c("#93C5FD","#1E40AF"))(15)[rank(d$Sales)]),
            text=~paste0("$", format(round(Sales/1000, 1), nsmall=1), "K"),
            textposition="outside") %>%
      layout(xaxis=list(title="", tickangle=-35),
             yaxis=list(title="Total Sales ($)", tickformat="$,.0f"),
             plot_bgcolor="#FAFAFA", paper_bgcolor="white")
  })
  
  # ── Product Charts ──
  output$cat_profit <- renderPlotly({
    d <- filtered() %>%
      group_by(Category) %>%
      summarise(Sales=sum(Sales), Profit=sum(Profit),
                Margin=round(sum(Profit)/sum(Sales)*100, 1))
    plot_ly(d, x=~Category, y=~Profit, type="bar",
            marker=list(color=c("#2563EB","#10B981","#F59E0B")),
            text=~paste0("$", format(round(Profit), big.mark=","), " (", Margin, "%)"),
            textposition="outside") %>%
      layout(yaxis=list(title="Total Profit ($)", tickformat="$,.0f"),
             xaxis=list(title=""),
             plot_bgcolor="#FAFAFA", paper_bgcolor="white")
  })
  
  output$subcat_bubble <- renderPlotly({
    d <- filtered() %>%
      group_by(Sub.Category, Category) %>%
      summarise(Sales=sum(Sales), Profit=sum(Profit), Qty=sum(Quantity), .groups="drop")
    plot_ly(d, x=~Sales, y=~Profit, size=~Qty,
            color=~Category, text=~Sub.Category,
            colors=c("#2563EB","#10B981","#F59E0B"),
            type="scatter", mode="markers+text",
            textposition="top center",
            marker=list(sizemode="diameter", opacity=0.7, sizeref=2)) %>%
      layout(xaxis=list(title="Total Sales ($)", tickformat="$,.0f"),
             yaxis=list(title="Total Profit ($)", tickformat="$,.0f"),
             plot_bgcolor="#FAFAFA", paper_bgcolor="white",
             shapes=list(list(type="line", x0=0, x1=1, y0=0, y1=0,
                              xref="paper", line=list(color="red", dash="dash"))))
  })
  
  output$subcat_bar <- renderPlotly({
    d <- filtered() %>%
      group_by(Sub.Category, Category) %>%
      summarise(Profit=sum(Profit), .groups="drop") %>%
      arrange(Profit)
    d$color <- ifelse(d$Profit >= 0, "#10B981", "#EF4444")
    plot_ly(d, x=~Profit, y=~reorder(Sub.Category, Profit), type="bar",
            orientation="h",
            marker=list(color=d$color),
            text=~paste0(Sub.Category, ": $", format(round(Profit), big.mark=",")),
            textposition="auto",
            color=~Category) %>%
      layout(xaxis=list(title="Total Profit ($)", tickformat="$,.0f"),
             yaxis=list(title=""),
             plot_bgcolor="#FAFAFA", paper_bgcolor="white",
             shapes=list(list(type="line", x0=0, x1=0, y0=-0.5, y1=nrow(d)-0.5,
                              yref="y", line=list(color="black", width=1.5))))
  })
  
  # ── Segment Charts ──
  output$seg_donut <- renderPlotly({
    d <- filtered() %>% group_by(Segment) %>% summarise(Sales=sum(Sales))
    plot_ly(d, labels=~Segment, values=~Sales, type="pie",
            marker=list(colors=c("#2563EB","#10B981","#8B5CF6")),
            textinfo="label+percent", hole=0.45) %>%
      layout(showlegend=FALSE, paper_bgcolor="white")
  })
  
  output$seg_grouped <- renderPlotly({
    d <- filtered() %>%
      group_by(Segment) %>%
      summarise(Sales=sum(Sales), Profit=sum(Profit),
                Margin=round(sum(Profit)/sum(Sales)*100, 1), Orders=n_distinct(Order.ID))
    plot_ly(d, x=~Segment) %>%
      add_bars(y=~Sales, name="Sales", marker=list(color="#2563EB"), yaxis="y") %>%
      add_bars(y=~Profit, name="Profit", marker=list(color="#10B981"), yaxis="y") %>%
      add_lines(y=~Margin, name="Margin %", line=list(color="#F59E0B", width=3), yaxis="y2") %>%
      layout(barmode="group",
             yaxis=list(title="Amount ($)", tickformat="$,.0f"),
             yaxis2=list(overlaying="y", side="right", title="Margin (%)"),
             plot_bgcolor="#FAFAFA", paper_bgcolor="white",
             legend=list(orientation="h", y=-0.2), margin=list(r=60))
  })
  
  output$seg_cat_heatmap <- renderPlotly({
    d <- filtered() %>%
      group_by(Segment, Category) %>%
      summarise(Sales=sum(Sales), .groups="drop") %>%
      tidyr::pivot_wider(names_from=Category, values_from=Sales, values_fill=0)
    mat <- as.matrix(d[,-1])
    rownames(mat) <- d$Segment
    plot_ly(x=colnames(mat), y=rownames(mat), z=mat, type="heatmap",
            colors=colorRamp(c("#EFF6FF","#2563EB")),
            text=matrix(paste0("$", format(round(mat), big.mark=",")), nrow=nrow(mat)),
            texttemplate="%{text}", showscale=TRUE) %>%
      layout(xaxis=list(title="Category"), yaxis=list(title="Segment"),
             paper_bgcolor="white")
  })
  
  # ── Data Table ──
  output$data_table <- renderDT({
    d <- filtered() %>%
      select(`Order ID`=Order.ID, `Order Date`=Order.Date, `Customer`=Customer.Name,
             Region, Category, `Sub-Category`=Sub.Category, Segment,
             Sales, Profit, Quantity, Discount) %>%
      mutate(Sales=round(Sales,2), Profit=round(Profit,2),
             Discount=paste0(round(Discount*100), "%"))
    datatable(d,
              filter="top", rownames=FALSE,
              options=list(pageLength=15, scrollX=TRUE,
                           dom="Bfrtip", buttons=c("csv","excel")),
              extensions="Buttons") %>%
      formatCurrency(c("Sales","Profit")) %>%
      formatStyle("Profit",
                  backgroundColor=styleInterval(0, c("#FEE2E2", "#D1FAE5")))
  })
}

# ── 4. RUN ──────────────────────────────────────────────────
shinyApp(ui = ui, server = server)
