library(shiny)
library(ggplot2)
library(dplyr)
library(patchwork)

# --- 1. Core Logic (Coley et al. 1985) ---
calc_growth <- function(G, C, k, D, alpha, H, m, beta, mode) {
  if (mode == "Standard") {
    # dC/dt = G*C*(1 - k*D^alpha) - (H - m*D^beta)
    return((G * C * (1 - k * D^alpha)) - (H - m * D^beta))
  } else {
    # dC/dt = G*C * [(1 - k*D^alpha) - (H - m*D^beta)]
    return(G * C * ((1 - k * D^alpha) - (H - m * D^beta)))
  }
}

# --- 2. UI Definition ---
ui <- fluidPage(
  titlePanel("Optimal Defense Strategy: Mode Comparison"),
  
  sidebarLayout(
    sidebarPanel(
      h4("Plant & Herbivory Dials"),
      sliderInput("C", "Biomass (C)", min = 0.1, max = 5, value = 1, step = 0.1),
      sliderInput("k", "Growth Cost Constant (k)", min = 0.1, max = 2, value = 1, step = 0.1),
      sliderInput("H", "Herbivory Pressure (H)", min = 0, max = 5, value = 1, step = 0.1),
      sliderInput("m", "Defense Efficiency (m)", min = 0, max = 10, value = 4, step = 0.1),
      hr(),
      h4("Shape Exponents"),
      sliderInput("alpha", "Cost Exponent (α)", min = 0.1, max = 3, value = 1, step = 0.1),
      sliderInput("beta", "Benefit Exponent (β)", min = 0.1, max = 3, value = 1, step = 0.1),
      hr(),
      checkboxInput("show_peaks", "Highlight Optimal Points (Red Dots)", value = TRUE)
    ),
    
    mainPanel(
      # Top: Side-by-side growth curves
      plotOutput("comparisonPlot", height = "400px"),
      # Middle: The "Smoking Gun" strategy plot
      plotOutput("strategyPlot", height = "300px"),
      hr(),
      # Bottom: Data Tables
      fluidRow(
        column(6, h4("Standard Model Data"), tableOutput("tableStandard")),
        column(6, h4("Relative Model Data"), tableOutput("tableRelative"))
      )
    )
  )
)

# --- 3. Server Logic ---
server <- function(input, output) {
  
  # Specific G sequence requested
  G_values <- c(1, 2.8, 4.6, 6.4, 8.2, 10)
  D_seq <- seq(0, 1, length.out = 400) 
  
  # Helper to find peaks for each G
  get_peaks <- function(mode_name) {
    do.call(rbind, lapply(G_values, function(g) {
      y <- calc_growth(g, input$C, input$k, D_seq, input$alpha, input$H, input$m, input$beta, mode_name)
      df <- data.frame(D = D_seq, Growth = y, G = g, G_Label = as.factor(g))
      df %>% filter(Growth == max(Growth)) %>% slice(1)
    }))
  }
  
  output$comparisonPlot <- renderPlot({
    # Generate curve data
    p_data <- function(mode) {
      do.call(rbind, lapply(G_values, function(g) {
        y <- calc_growth(g, input$C, input$k, D_seq, input$alpha, input$H, input$m, input$beta, mode)
        data.frame(D = D_seq, Growth = y, G_Label = as.factor(g))
      }))
    }
    
    df_std <- p_data("Standard")
    df_rel <- p_data("Growth-Dependent")
    
    peak_std <- get_peaks("Standard")
    peak_rel <- get_peaks("Growth-Dependent")
    
    # Left Plot: Standard
    p1 <- ggplot(df_std, aes(x = D, y = Growth, color = G_Label)) +
      geom_line(linewidth = 1) + scale_color_viridis_d() +
      labs(title = "Standard Model\n(Absolute Herbivory)", y = "Realized Growth", x = "Defense (D)") +
      theme_minimal() + theme(legend.position = "none", panel.border = element_rect(fill=NA, color="grey80"))
    
    # Right Plot: Relative
    p2 <- ggplot(df_rel, aes(x = D, y = Growth, color = G_Label)) +
      geom_line(linewidth = 1) + scale_color_viridis_d(name = "G") +
      labs(title = "Relative Model\n(Scaling Herbivory)", y = "", x = "Defense (D)") +
      theme_minimal() + theme(panel.border = element_rect(fill=NA, color="grey80"))
    
    if (input$show_peaks) {
      p1 <- p1 + geom_point(data = peak_std, color = "red", size = 3) +
        geom_text(data = peak_std, aes(label = round(D, 2)), vjust = -1.5, size = 3, color = "black")
      p2 <- p2 + geom_point(data = peak_rel, color = "red", size = 3) +
        geom_text(data = peak_rel, aes(label = round(D, 2)), vjust = -1.5, size = 3, color = "black")
    }
    
    p1 + p2
  })
  
  output$strategyPlot <- renderPlot({
    peaks_std <- get_peaks("Standard") %>% mutate(Mode = "Standard")
    peaks_rel <- get_peaks("Growth-Dependent") %>% mutate(Mode = "Growth-Dependent")
    
    ggplot(rbind(peaks_std, peaks_rel), aes(x = G, y = D, color = Mode)) +
      geom_line(linewidth = 1.5) + geom_point(size = 3) +
      scale_color_manual(values = c("Standard" = "#440154FF", "Growth-Dependent" = "#21908CFF")) +
      labs(title = "Strategy Comparison: Environmental G vs. Optimal Defense D",
           x = "Environmental Growth Potential (G)", y = "Optimal Defense (D*)") +
      theme_minimal(base_size = 14) + ylim(0, 1) +
      theme(legend.position = "bottom")
  })
  
  output$tableStandard <- renderTable({
    get_peaks("Standard") %>% select(G, `Opt D` = D, `Max dC/dt` = Growth)
  }, digits = 2)
  
  output$tableRelative <- renderTable({
    get_peaks("Growth-Dependent") %>% select(G, `Opt D` = D, `Max dC/dt` = Growth)
  }, digits = 2)
}

shinyApp(ui, server)