#########################
# Life Science Fyn - UI #
#########################

# Maintainer: @jfkaps

# Description: This is the UI for the Life Science Fyn Shiny app.

library(shiny)
library(shinydashboardPlus)
library(DT)
library(bs4Dash)
library(bsicons)
library(plotly)
library(bslib)
library(shinythemes)

# Define UI ----
ui <- fluidPage(
  theme = shinytheme("flatly"),
  
  titlePanel("Life Science Fyn – Company Financials Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      style = "background-color:#89d772; color:white;",
      h4("Navigation / Filters"),
      hr(),
      card(
        card_header("Example Card"),
        "This is a card in the sidebar."
      )
    ),
    
    mainPanel(
      tabsetPanel(
        
        # ----------------
        # Home Tab
        # ----------------
        tabPanel(
          "Home",
          
          # Main header
          h1("Welcome to the Life Science Fyn Dashboard", style = "color: #5aab4b; font-weight: bold;"),
          p("This dashboard provides an overview of the financial key figures for companies 
    in the Life Science sector on Funen. Use the tabs above to explore detailed
    information about net revenue, gross profit, profit before tax, annual results, and key metrics.", 
            style = "font-size: 16px;"),
          br(),
          
          # Image/logo
          # h2("Dashboard Logo", style = "color: #75c461;"),
          # p("The Life Science Fyn logo is displayed below.", style = "font-size: 14px;"),
          imageOutput("image", height = "200px"),  # server output
          # br(),
          hr(style = "border-top: 2px solid #89d772;"),
          # br(),
          
          # Maintainer info
          h3("Maintainer", style = "color: #5aab4b;"),
          p("@jfkaps", style = "font-size: 14px; font-style: italic; color: #555555;")
        ),
        
        # ----------------
        # Overview Tab
        # ----------------
        tabPanel(
          "Overview",
          
          # Main page header
          h1("Company Overview", style = "color: #5aab4b; font-weight: bold;"),
          p("This section provides a high-level view of the companies included in the dashboard.", 
            style = "font-size: 16px;"),
          
          br(),
          
          # Data Source Section
          h2("Data Source", style = "color: #75c461;"),
          p("The data in this dashboard comes from proff.dk and has been cleaned and structured 
      to ensure accuracy and consistency.", style = "font-size: 15px;"),
          hr(style = "border-top: 2px solid #89d772;"),
          
          br(),
          
          # Company Start Year
          h2("Company Start Year Distribution", style = "color: #5aab4b;"),
          p("The chart below shows the cumulative number of companies founded each year.", style = "font-size: 14px;"),
          plotlyOutput("company_start_year_chart", height = "400px"),
          br(), hr(style = "border-top: 1px dashed #75c461;"), br(),
          
          # Company Type Distribution
          h2("Company Type Distribution", style = "color: #5aab4b;"),
          p("The chart below shows the distribution of company types among the included companies.", style = "font-size: 14px;"),
          plotlyOutput("company_type_hist", height = "400px"),
          br(), hr(style = "border-top: 1px dashed #75c461;"), br(),
          
          # Branch Distribution
          h2("Branch Distribution", style = "color: #5aab4b;"),
          p("The chart below shows the distribution of branches among the included companies.", style = "font-size: 14px;"),
          plotlyOutput("branch_hist", height = "400px"),
          br(), hr(style = "border-top: 1px dashed #75c461;"), br(),
          
          # NACE Branch Distribution
          h2("NACE Branch Distribution", style = "color: #5aab4b;"),
          p("The chart below shows the distribution of NACE branches among the included companies.", style = "font-size: 14px;"),
          plotlyOutput("NACE_branch_hist", height = "400px"),
          br(), hr(style = "border-top: 1px dashed #75c461;"), br(),
          
          # Employees per Company
          h2("Employees per Company", style = "color: #5aab4b;"),
          p("The chart below shows the number of employees for each company.", style = "font-size: 14px;"),
          plotlyOutput("employees_per_company_hist", height = "400px"),
          br(), hr(style = "border-top: 1px dashed #75c461;"), br(),
          
          # Data Table
          h2("Data Table", style = "color: #5aab4b;"),
          p("You can find an overview of the data used on this page below.", style = "font-size: 14px;"),
          DT::DTOutput("data_table_overview", height = "500px", width = "100%")
        ),
        
        # ----------------
        # Financials Tab
        # ----------------
        tabPanel(
          "Financials",
          tabsetPanel(
            
            tabPanel(
              "Net Revenue",
              value_box(
                title = "Net Revenue",
                value = 100,
                showcase = bs_icon("bar-chart"),
                theme = "#5aab4b"
              ),
              card(
                card_header("Card Header"),
                "Card body content"
              )
            ),
            
            tabPanel("Gross Profit"),
            tabPanel("Profit Before Tax"),
            tabPanel("Annual Result")
          )
        ),
        
        # ----------------
        # Key Metrics Tab
        # ----------------
        tabPanel(
          "Key Metrics",
          h2("Key Metrics Heatmap"),
          p("Liquidity, Return, and Solidity ratings for each company are shown below."),
          br(),
          plotlyOutput("metrics_heatmap", height = "800px"),
          
          br(),
          DT::DTOutput("data_table_keymetrics", height = "500px", width = "1200px")  # server output
        ),
        
        
        # ----------------
        # Data Tab
        # ----------------
        tabPanel(
          "Data",
          h3("Data Overview"),
          p("Here you can find a complete overview of the data used in the dashboard."),
          DT::DTOutput("data_table_forside", height = "500px", width = "1200px")  # server output
        )
        
        ###### more tabs here ######
        
      )
    )
  )
)
