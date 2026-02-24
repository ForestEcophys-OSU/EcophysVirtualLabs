library(shiny)
library(ggplot2)

# Description: This script contains functions to calculate light extinction through a plant canopy
# using the Beer-Lambert Law, considering leaf angle distribution and sun angle.

light.extinction <- function(I0, leaf_angle, theta_deg, LAI) {
  
  # Estimate angle ratio chi from leaf angle in degrees
  chi <- exp(-0.0213 * leaf_angle + 1.25)
  
  # Convert sun angle from degrees to radians
  theta_rad <- theta_deg * (pi / 180)
  
  # Campbell (1986) formula for k
  num <- sqrt(chi^2 + (tan(theta_rad))^2)
  den <- chi + 1.774 * (chi + 1.182)^(-0.733) # Approximation for G(theta)
  k <- num / den
  
  # Light extinction calculation using Beer-Lambert Law
  In = I0*exp(-k*LAI)
  
  # Dataframe to store results
  resultsLE <- data.frame(I0, leaf_angle, theta_deg, LAI, chi, k, In)
  return(resultsLE)
}

# --- 2. UI Definition ---
ui <- fluidPage(
  titlePanel("LAI effects in a forest's light environment"),
  
  sidebarLayout(
    sidebarPanel(
      h4("Canopy & Environment"),
      numericInput("i0", "Incident PAR (I0)", value = 2000),
      numericInput("sun_angle", "Sun Angle (Zenith)", value = 35),
      sliderInput("leaf_angle", "Mean Leaf Angle", min = 0, max = 90, value = 45),
      sliderInput("max_lai", "Max LAI (Old Growth)", min = 1, max = 10, value = 1.5, step = 0.1),
      
      hr(),
      h4("Comparison Markers"),
      checkboxInput("show_young", "Show Young Stand Boundary", value = FALSE),
      conditionalPanel(
        condition = "input.show_young == true",
        numericInput("young_lai", "Young Stand LAI", value = 0.5, step = 0.1)
      ),
      
      hr(),
      h4("Species LCP Data"),
      helpText("Format: Species, LCP Value (one per line)"),
      textAreaInput("lcp_input", "LCP List", 
                    value = "Ponderosa Pine, 140",
                    rows = 10),
      submitButton("Update Model")
    ),
    
    mainPanel(
      plotOutput("canopyPlot", height = "500px"),
      hr(),
      h4("Depth of Light Compensation Point"),
      tableOutput("depthTable")
    )
  )
)

# --- 3. Server Logic ---
server <- function(input, output) {
  
  lcp_df <- reactive({
    lines <- strsplit(input$lcp_input, "\n")[[1]]
    data_list <- lapply(lines, function(l) {
      parts <- strsplit(l, ",")[[1]]
      if (length(parts) == 2) {
        return(data.frame(Species = trimws(parts[1]), 
                          LCP = as.numeric(trimws(parts[2]))))
      }
    })
    do.call(rbind, data_list)
  })
  
  output$canopyPlot <- renderPlot({
    LAI_seq <- seq(0, input$max_lai, by = 0.1)
    curve_data <- light.extinction(input$i0, input$leaf_angle, input$sun_angle, LAI_seq)
    
    p <- ggplot(curve_data, aes(x = LAI, y = In)) +
      geom_line(linewidth = 1.5, color = "black") +
      scale_y_continuous(limits = c(0, input$i0)) +
      labs(x = "Cumulative LAI", y = expression(PAR~(mu*mol~m^-2~s^-1))) +
      theme_minimal(base_size = 14)
    
    # Conditional Young Stand Line
    if (input$show_young) {
      p <- p + geom_vline(xintercept = input$young_lai, color = "#ff0054", linetype = "dotted", linewidth = 1) +
        annotate("text", x = input$young_lai + 0.1, y = 450, 
                 label = "Young Stand Boundary", color = "#ff0054", angle = 90, vjust = -0.5)
    }
    
    # Dynamic LCP Lines
    species_lcp <- lcp_df()
    if (!is.null(species_lcp)) {
      p <- p + geom_hline(data = species_lcp, aes(yintercept = LCP, color = Species), 
                          linetype = "dashed", linewidth = 1) +
        theme(legend.position = "right")
    }
    
    return(p)
  })
  
  output$depthTable <- renderTable({
    species_lcp <- lcp_df()
    if (is.null(species_lcp)) return(NULL)
    
    # Calculate k
    chi <- exp(-0.0213 * input$leaf_angle + 1.25)
    theta_rad <- input$sun_angle * (pi / 180)
    num <- sqrt(chi^2 + (tan(theta_rad))^2)
    den <- chi + 1.774 * (chi + 1.182)^(-0.733)
    k_val <- num / den
    
    # Calculate Critical LAI
    species_lcp$Critical_LAI <- -log(species_lcp$LCP / input$i0) / k_val
    species_lcp$Status <- ifelse(species_lcp$Critical_LAI > input$max_lai, 
                                 "Survives at floor", 
                                 "Light limited")
    
    colnames(species_lcp) <- c("Species", "LCP (µmol)", "Max LAI Depth", "Survival Status")
    species_lcp
  })
}

shinyApp(ui, server)