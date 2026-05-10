server <- server <- function(input, output, session){
  output$flag <- renderImage({
    return(list(src = "www/flag.png",contentType = "image/png",
                width = 80,       # Specify width
                height = 27))     # Specify height))
  }, deleteFile = FALSE)
  
  
  output$figure1 <- renderImage({
    return(list(src = "www/line1.png",contentType = "image/png",
                width = 600,       # Specify width
                height = 250  ))     # Specify height))
  }, deleteFile = FALSE)
  
  output$figure2 <- renderImage({
    return(list(src = "www/line2.png",contentType = "image/png",
                width = 600,       # Specify width
                height = 350  ))     # Specify height))
  }, deleteFile = FALSE)
  
  output$figure3 <- renderImage({
    return(list(src = "www/line1.png",contentType = "image/png",
                width = 600,       # Specify width
                height = 250  ))     # Specify height))
  }, deleteFile = FALSE)
  
  output$figure4 <- renderImage({
    return(list(src = "www/line2.png",contentType = "image/png",
                width = 600,       # Specify width
                height = 350  ))     # Specify height))
  }, deleteFile = FALSE)
  
# MM1 ---------------------------------------------------------------------

  disable("MM1_csv")
  
  lambda_1 <- reactive({
    req(input$lambda_1)
    as.numeric(input$lambda_1) 
  })
  
  mu_1 <- reactive({
    req(input$mu_1)
    as.numeric(input$mu_1) 
  })  
  
  t_1 <- reactive({
    req(input$t_1)
    as.numeric(input$t_1) 
  })
  
  simulation_m_m_1 <- eventReactive(input$MM1_sim, {
    req(input$t_1)
    req(input$mu_1)
    req(input$lambda_1)
    simulate_mm1(lambda_1(), mu_1(), t_1())
  })
  
  L_theoretical_1 <- reactive({
    req(input$lambda_1)
    req(input$mu_1)
    lambda_1() / (mu_1() - lambda_1()) 
  })
  
  output$mm1_plot <- renderPlotly({
    
    req(simulation_m_m_1())
    
    sim <- simulation_m_m_1()
    
    plot_ly() %>%
      
      add_trace(
        data = sim,
        x = ~time,
        y = ~customers,
        type = "scatter",
        mode = "lines",
        line = list(shape = "hv"),
        name = "Simulation"
      ) %>%
      
      add_lines(
        x = sim$time,
        y = rep(L_theoretical_1(), length(sim$time)),
        name = "Theoretical average",
        line = list(dash = "dash")
      ) %>%
      
      layout(
        title = "M/M/1 Simulation vs Theory",
        xaxis = list(title = "Time"),
        yaxis = list(title = "Customers")
      )
    
  })
  
  output$avg_plot_mm1 <- renderPlotly({
    
    req(simulation_m_m_1())
    
    sim <- simulation_m_m_1()
    
    sim$avg_L <- cumsum(
      c(0, diff(sim$time) * sim$customers[-nrow(sim)])
    ) / sim$time
    
    plot_ly() %>%
      add_lines(
        x = sim$time,
        y = sim$avg_L,
        name = "Cumulative average"
      ) %>%
      add_lines(
        x = sim$time,
        y = rep(L_theoretical_1(), nrow(sim)),
        name = "Theoretical",
        line = list(dash = "dash")
      ) %>%
      layout(
        title = "Convergence of Average Number of Customers",
        xaxis = list(title = "Time"),
        yaxis = list(title = "Average customers")
      )
  })
  
  observeEvent(input$MM1_sim, {
    
    enable("MM1_csv")
    
  })
  
  output$MM1_csv <- downloadHandler(
    
    filename = function() {
      "MM1_simulation.csv"
    },
    
    content = function(file) {
      
      sim <- simulation_m_m_1()
      
      write.csv(sim, file, row.names = FALSE)
      
    }
  )
  

# MMs ---------------------------------------------------------------------

  
  disable("MMs_csv")
  
  lambda_2 <- reactive({
    req(input$lambda_2)
    as.numeric(input$lambda_2) 
  })
  
  mu_2 <- reactive({
    req(input$mu_2)
    as.numeric(input$mu_2) 
  })  
  
  t_2 <- reactive({
    req(input$t_2)
    as.numeric(input$t_2) 
  })
  
  s_2 <- reactive({
    req(input$s_2)
    as.numeric(input$s_2) 
  })
  
  simulation_m_m_s <- eventReactive(input$MMs_sim, {
    req(input$t_2)
    req(input$mu_2)
    req(input$lambda_2)
    simulate_mms(lambda_2(), mu_2(),  s_2(), t_2())
  })
  
  
  output$mms_plot <- renderPlotly({
    
    req(simulation_m_m_s())
    
    
    sim_mms <- simulation_m_m_s()
    
    dt <- diff(sim_mms$time)
    
    area <- sim_mms$customers[-nrow(sim_mms)] * dt
    
    sim_mms$avg_L <- c(0, cumsum(area) / sim_mms$time[-1])
    
    L_theoretical <- theoretical_L_mms(lambda_2(), mu_2(), s_2()) 
    
    plot_ly() %>%
      add_trace(
        data = sim_mms,
        x = ~time,
        y = ~customers,
        type = "scatter",
        mode = "lines",
        line = list(shape = "hv"),
        name = "Simulation"
      ) %>%
      add_lines(
        x = sim_mms$time,
        y = rep(L_theoretical, nrow(sim_mms)),
        name = "Theoretical average",
        line = list(dash = "dash")
      ) %>%
      layout(
        title = "M/M/s Simulation vs Theory",
        xaxis = list(title = "Time"),
        yaxis = list(title = "Customers")
      )
  })
  
  output$avg_plot_mms <- renderPlotly({
    
    req(simulation_m_m_s())
    
    sim_mms <- simulation_m_m_s()
    
    dt <- diff(sim_mms$time)
    
    area <- sim_mms$customers[-nrow(sim_mms)] * dt
    
    sim_mms$avg_L <- c(0, cumsum(area) / sim_mms$time[-1])
    
    L_theoretical <- theoretical_L_mms(lambda_2(), mu_2(), s_2())
    
    plot_ly() %>%
      add_lines(
        data = sim_mms,
        x = ~time,
        y = ~avg_L,
        name = "Cumulative average"
      ) %>%
      add_lines(
        x = sim_mms$time,
        y = rep(L_theoretical, nrow(sim_mms)),
        name = "Theoretical",
        line = list(dash = "dash")
      ) %>%
      layout(
        title = "Convergence of Average Number of Customers",
        xaxis = list(title = "Time"),
        yaxis = list(title = "Average customers")
      )
  })
  
  observeEvent(input$MMs_sim, {
    
    enable("MMs_csv")
    
  })
  
  output$MMs_csv <- downloadHandler(
    
    filename = function() {
      "MMs_simulation.csv"
    },
    
    content = function(file) {
      
      sim <- simulation_m_m_s()
      
      write.csv(sim, file, row.names = FALSE)
      
    }
  )


# MMk ---------------------------------------------------------------------

  
  disable("MMk_csv")
  
  lambda_3 <- reactive({
    req(input$lambda_3)
    as.numeric(input$lambda_3) 
  })
  
  mu_3 <- reactive({
    req(input$mu_3)
    as.numeric(input$mu_3) 
  })  
  
  t_3 <- reactive({
    req(input$t_3)
    as.numeric(input$t_3) 
  })
  
  k_3 <- reactive({
    req(input$k_3)
    as.numeric(input$k_3) 
  })
  
  simulation_m_m_k <- eventReactive(input$MMk_sim, {
    req(input$t_3)
    req(input$mu_3)
    req(input$lambda_3)
    req(input$k_3)
    simulate_mm1k(lambda_3(), mu_3(),  k_3(), t_3())
  })
  
  
  output$mmk_plot <- renderPlotly({
    
    req(simulation_m_m_k())
    
    
    sim_mmk <- simulation_m_m_k()
    
    L_theoretical <- theoretical_L_mm1k(lambda_3(), mu_3(), k_3())
    
    sim <- calc_avg_L(sim_mmk)
    
    plot_ly() %>%
      add_trace(
        data = sim,
        x = ~time,
        y = ~customers,
        type = "scatter",
        mode = "lines",
        line = list(shape = "hv"),
        name = "Customers"
      ) %>%
      add_lines(
        x = sim$time,
        y = rep(L_theoretical, nrow(sim)),
        name = "Theoretical",
        line = list(dash = "dash")
      ) %>%
      layout(
        title = "M/M/1/K - Customers vs Theory",
        xaxis = list(title = "Time"),
        yaxis = list(title = "Customers")
      )
  })
  
  output$avg_plot_mmk <- renderPlotly({
    
    req(simulation_m_m_k())
    
    
    sim_mmk <- simulation_m_m_k()
    
    L_theoretical <- theoretical_L_mm1k(lambda_3(), mu_3(), k_3())
    
    sim <- calc_avg_L(sim_mmk)
    
    plot_ly() %>%
      add_lines(
        data = sim,
        x = ~time,
        y = ~avg_L,
        name = "Cumulative Average"
      ) %>%
      add_lines(
        x = sim$time,
        y = rep(L_theoretical, nrow(sim)),
        name = "Theoretical",
        line = list(dash = "dash")
      ) %>%
      layout(
        title = "M/M/1/K - Cumulative Average vs Theory",
        xaxis = list(title = "Time"),
        yaxis = list(title = "Average Number of Customers")
      )
  })
  
  observeEvent(input$MMk_sim, {
    
    enable("MMk_csv")
    
  })
  
  output$MMk_csv <- downloadHandler(
    
    filename = function() {
      "MMk_simulation.csv"
    },
    
    content = function(file) {
      
      sim <- simulation_m_m_k()
      
      write.csv(sim, file, row.names = FALSE)
      
    }
  )
  

# MMsK --------------------------------------------------------------------

  disable("MMsk_csv")
  
  lambda_4 <- reactive({
    req(input$lambda_4)
    as.numeric(input$lambda_4) 
  })
  
  mu_4 <- reactive({
    req(input$mu_4)
    as.numeric(input$mu_4) 
  })  
  
  t_4 <- reactive({
    req(input$t_4)
    as.numeric(input$t_4) 
  })
  
  k_4 <- reactive({
    req(input$k_4)
    as.numeric(input$k_4) 
  })
  
  s_4 <- reactive({
    req(input$s_4)
    as.numeric(input$s_4) 
  })
  
  simulation_m_m_s_k <- eventReactive(input$MMsk_sim, {
    req(input$t_4)
    req(input$mu_4)
    req(input$lambda_4)
    req(input$k_4)
    req(input$s_4)
    simulate_mmsk(lambda_4(), mu_4(),  s_4() ,k_4(), t_4())
  })
  
  
  output$mmsk_plot <- renderPlotly({
    
    req(simulation_m_m_s_k())
    
    
    sim_mmk <- simulation_m_m_s_k()
    
    L_theoretical <- theoretical_L_mmsk(lambda_4(), mu_4(), s_4(),k_4())
    
    sim <- calc_avg_L(sim_mmk)
    
    plot_ly() %>%
      add_trace(
        data = sim,
        x = ~time,
        y = ~customers,
        type = "scatter",
        mode = "lines",
        line = list(shape = "hv"),
        name = "Customers"
      ) %>%
      add_lines(
        x = sim$time,
        y = rep(L_theoretical, nrow(sim)),
        name = "Theoretical",
        line = list(dash = "dash")
      ) %>%
      layout(
        title = "M/M/s/K - Customers vs Theory",
        xaxis = list(title = "Time"),
        yaxis = list(title = "Customers")
      )
  })
  
  output$avg_plot_mmsk <- renderPlotly({
    
    req(simulation_m_m_s_k())
    
    
    sim_mmk <- simulation_m_m_s_k()
    
    L_theoretical <- theoretical_L_mmsk(lambda_4(), mu_4(), s_4(),k_4())
    
    sim <- calc_avg_L(sim_mmk)
    
    plot_ly() %>%
      add_lines(
        data = sim,
        x = ~time,
        y = ~avg_L,
        name = "Cumulative Average"
      ) %>%
      add_lines(
        x = sim$time,
        y = rep(L_theoretical, nrow(sim)),
        name = "Theoretical",
        line = list(dash = "dash")
      ) %>%
      layout(
        title = "M/M/s/K - Cumulative Average vs Theory",
        xaxis = list(title = "Time"),
        yaxis = list(title = "Average Number of Customers")
      )
  })
  
  observeEvent(input$MMsk_sim, {
    
    enable("MMsk_csv")
    
  })
  
  output$MMsk_csv <- downloadHandler(
    
    filename = function() {
      "MMsk_simulation.csv"
    },
    
    content = function(file) {
      
      sim <- simulation_m_m_s_k()
      
      write.csv(sim, file, row.names = FALSE)
      
    }
  )
    
}

