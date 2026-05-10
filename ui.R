ui <- dashboardPage(
  dashboardHeader(title = "Queuing theory",
                  titleWidth = 310,
                  disable = FALSE,
                  tags$li(class = "dropdown", 
                          tags$span("English Version", style = "font-weight: bold; margin-right: 15px; font-size: 14px; color: white;"),
                          imageOutput("flag", width = "10%",height = "30px"))),
  
  dashboardSidebar(
    width = 280,
    sidebarMenu(
      menuItem("M/M/s", tabName = "tab1", icon = icon("server")),
      menuItem("M/M/s/K", tabName = "tab2", icon = icon("boxes")))
  ),
  
  dashboardBody(
    useShinyjs(),
    #Custom CSS to change page border to red and blue
    tags$style(HTML("
      
      body {
        border: 8px solid #8B0000;
      }
      
      .wrapper {
        border: 8px solid #00008B;
      }

      .skin-blue .main-header .navbar {
        background-color: #8B0000 !important;
      }

      .skin-blue .main-header .logo {
        background-color: #8B0000 !important;
        color: white !important;
        font-weight: bold;
      }

      .skin-blue .main-sidebar {
        background-color: #1C2833 !important;
      }

      .sidebar-menu > li > a {
        color: #FFD700 !important;
        font-weight: bold;
      }

      .sidebar-menu > li.active > a {
        background-color: #8B0000 !important;
        color: white !important;
        border-left: 4px solid #FFD700;
      }

      .sidebar-menu > li:hover > a {
        background-color: #00008B !important;
        color: white !important;
      }

      .content-wrapper {
        background-color: #ECEFF4 !important;
      }

      h2 {
        color: #2E8B57;
        font-style: italic;
      }
      
          .irs-bar {
      background: #DC143C !important; /* rojo */
      border-top: 1px solid #DC143C !important;
      border-bottom: 1px solid #DC143C !important;
    }

    .irs-bar-edge {
      background: #DC143C !important;
      border: 1px solid #DC143C !important;
    }

    .irs-slider {
      background: #DC143C !important;
      border: 1px solid #DC143C !important;
    }
          /* Space between nav_panel options */
      .nav-underline .nav-item {
        margin-right: 18px;
      }

      .nav-underline .nav-link {
        padding: 10px 18px;
        font-weight: 500;
      }

      .nav-underline .nav-link.active {
        font-weight: 700;
        color: #8B0000 !important;
        border-bottom-color: #8B0000 !important;
      }
  
      .irs-slider {
      background: #DC143C !important;
      border: 1px solid #DC143C !important;
    }

    /* Space between nav_panel options */
    .nav-underline .nav-item {
      margin-right: 18px;
    }

    .nav-underline .nav-link {
      padding: 10px 18px;
      font-weight: 500;
    }

    .nav-underline .nav-link.active {
      font-weight: 700;
      color: #8B0000 !important;
      border-bottom-color: #8B0000 !important;
    }
  
    ")),
    tabItems(
      tabItem(tabName = "tab1", 
              h2("M/M/s"),
              h3("Multi-server queue with Poisson arrivals and exponential service times.
                 Analyze waiting times, system load, and server utilization."),
              navset_card_underline(
                nav_panel(
                  title = "M/M/1",
                  p("Here you can display the arrivals with one waiting line"),
                  fluidRow(
                    column(
                      width = 8, offset = 2,
                      h4("One line"),
                      
                      tags$div(
                        style = "text-align: center;",
                        imageOutput("figure1", width = "100%", height = "auto")
                      )
                    )
                  ),
                  fluidRow(
                    column(
                      width = 6, 
                      numericInput(
                        inputId = "lambda_1",
                        label = "Customers arriving per minute (λ)",
                        value = 2.5,
                        min = 0
                        ),
                      ),
                    column(
                      width = 6, 
                      numericInput(
                        inputId = "mu_1",
                        label = "Customers served per minute (μ)",
                        value = 2.5,
                        min = 0
                      ),
                    )
                  ),
                  fluidRow(
                    column(
                      width = 6,
                      numericInput(
                        inputId = "t_1",
                        label = "Time horizon",
                        value = 2.5,
                        min = 0
                      ),
                    ),
                    column(
                      width = 3,
                      actionButton(inputId = "MM1_sim", label = "Generate analysis", disabled = FALSE,
                                   icon = icon("table"))
                  ),
                  column(
                    width = 3,
                    downloadButton(outputId  = "MM1_csv", label = "Download data simulated", disabled = TRUE ,
                                 icon = icon("download"))
                    )
                  ),
                  fluidRow(
                    column(
                      width = 12,
                      plotlyOutput("mm1_plot", width = "100%", height = "500px")
                      )
                    ),
                  fluidRow(
                    column(
                      width = 12,
                      plotlyOutput("avg_plot_mm1", width = "100%", height = "500px")
                    )
                  )
                  ),
                nav_panel(
                  title = "M/M/s",
                  p("Here you can display the arrivals with multiple waiting lines"),
                  fluidRow(
                    column(
                      width = 8, offset = 2,
                      h4("Multiple lines"),
                      
                      tags$div(
                        style = "text-align: center;",
                        imageOutput("figure2", width = "100%", height = "auto")
                      )
                    )
                  ),
                  fluidRow(
                    column(
                      width = 6, 
                      numericInput(
                        inputId = "lambda_2",
                        label = "Customers arriving per minute (λ)",
                        value = 2.5,
                        min = 0
                      ),
                    ),
                    column(
                      width = 6, 
                      numericInput(
                        inputId = "mu_2",
                        label = "Customers served per minute (μ)",
                        value = 2.5,
                        min = 0
                      ),
                    )
                  ),
                  fluidRow(
                    column(
                      width = 6,
                      numericInput(
                        inputId = "t_2",
                        label = "Time horizon",
                        value = 2.5,
                        min = 0
                      ),
                    ),
                    column(
                      width = 6,
                      selectInput(
                        inputId = "s_2",
                        label = "Number of waiting lines",
                        choices = c(1, 2, 3, 4, 5),
                        selected = 2
                      )
                    )),
                    fluidRow(
                      column(
                        width = 6,
                        actionButton(inputId = "MMs_sim", label = "Generate analysis", disabled = FALSE,
                                   icon = icon("table"))
                    ),
                    column(
                      width = 6,
                      downloadButton(outputId  = "MMs_csv", label = "Download data simulated", disabled = TRUE ,
                                     icon = icon("download"))
                    )
                  ),
                  fluidRow(
                    column(
                      width = 12,
                      plotlyOutput("mms_plot", width = "100%", height = "500px")
                    )
                  ),
                  fluidRow(
                    column(
                      width = 12,
                      plotlyOutput("avg_plot_mms", width = "100%", height = "500px")
                    )
                  )
                  )
                )
                
      ),
      tabItem(tabName = "tab2", 
              h2("M/M/s/K"),
              h3("Multi-server queue with limited capacity (K). Evaluate congestion, blocking probability, and customer loss."),
              navset_card_underline(
                nav_panel(
                  title = "M/M/1/K",
                  p("Here you can display the arrivals with one waiting line"),
                  fluidRow(
                    column(
                      width = 8, offset = 2,
                      h4("One line"),
                      
                      tags$div(
                        style = "text-align: center;",
                        imageOutput("figure3", width = "100%", height = "auto")
                      )
                    )
                  ),
                  fluidRow(
                    column(
                      width = 6, 
                      numericInput(
                        inputId = "lambda_3",
                        label = "Customers arriving per minute (λ)",
                        value = 2.5,
                        min = 0
                      ),
                    ),
                    column(
                      width = 6, 
                      numericInput(
                        inputId = "mu_3",
                        label = "Customers served per minute (μ)",
                        value = 2.5,
                        min = 0
                      ),
                    )
                  ),
                  fluidRow(
                    column(
                      width = 6,
                      numericInput(
                        inputId = "t_3",
                        label = "Time horizon",
                        value = 2.5,
                        min = 0
                      ),
                    ),
                    column(
                      width = 6,
                      selectInput(
                        inputId = "k_3",
                        label = "Max capacity",
                        choices = c(1, 2, 3, 4, 5, 10, 15, 20),
                        selected = 5
                      )
                    )),
                    fluidRow(
                      column(
                      width = 4, offset = 1 , 
                      actionButton(inputId = "MMk_sim", label = "Generate analysis", disabled = FALSE,
                                   icon = icon("table"))
                    ),
                    column(
                      width = 4, offset = 1,
                      downloadButton(outputId  = "MMk_csv", label = "Download data simulated", disabled = TRUE ,
                                     icon = icon("download"))
                    )
                  ),
                  fluidRow(
                    column(
                      width = 12,
                      plotlyOutput("mmk_plot", width = "100%", height = "500px")
                    )
                  ),
                  fluidRow(
                    column(
                      width = 12,
                      plotlyOutput("avg_plot_mmk", width = "100%", height = "500px")
                    )
                  )),
                nav_panel(
                  title = "M/M/s/K",
                  p("Here you can display the arrivals with multiple lines"),
                  fluidRow(
                    column(
                      width = 8, offset = 2,
                      h4("Multiple lines"),
                      
                      tags$div(
                        style = "text-align: center;",
                        imageOutput("figure4", width = "100%", height = "auto")
                      )
                    )
                  ),
                  fluidRow(
                    column(
                      width = 6, 
                      numericInput(
                        inputId = "lambda_4",
                        label = "Customers arriving per minute (λ)",
                        value = 2.5,
                        min = 0
                      ),
                    ),
                    column(
                      width = 6, 
                      numericInput(
                        inputId = "mu_4",
                        label = "Customers served per minute (μ)",
                        value = 2.5,
                        min = 0
                      ),
                    )
                  ),
                  fluidRow(
                    column(
                      width = 6,
                      numericInput(
                        inputId = "t_4",
                        label = "Time horizon",
                        value = 2.5,
                        min = 0
                      ),
                    ),
                    column(
                      width = 6,
                      selectInput(
                        inputId = "k_4",
                        label = "Max capacity",
                        choices = c(1, 2, 3, 4, 5, 10, 15, 20),
                        selected = 5
                      )
                    )),
                  fluidRow(
                    column(
                      width = 6,
                      selectInput(
                        inputId = "s_4",
                        label = "Number of waiting lines",
                        choices = c(1, 2, 3, 4, 5),
                        selected = 2
                      )
                    ),
                    column(
                      width = 3, 
                      actionButton(inputId = "MMsk_sim", label = "Generate analysis", disabled = FALSE,
                                   icon = icon("table"))
                    ),
                    column(
                      width = 3,
                      downloadButton(outputId  = "MMsk_csv", label = "Download data simulated", disabled = TRUE ,
                                     icon = icon("download"))
                    )
                  ),
                  fluidRow(
                    column(
                      width = 12,
                      plotlyOutput("mmsk_plot", width = "100%", height = "500px")
                    )
                  ),
                  fluidRow(
                    column(
                      width = 12,
                      plotlyOutput("avg_plot_mmsk", width = "100%", height = "500px")
                    )
                  )))
      ))
    
    
  )
)