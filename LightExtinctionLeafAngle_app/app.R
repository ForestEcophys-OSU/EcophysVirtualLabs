library(shiny)
library(ggplot2)
library(dplyr)

# 1. Your custom function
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

ui <- fluidPage(
  titlePanel("Canopy Light Extinction Model (Beer-Lambert)"),
  
  sidebarLayout(
    sidebarPanel(
      h4("Environment"),
      numericInput("sun_angle", "Sun Zenith Angle", value = 35),
      numericInput("i0", "Incident PAR (I0)", value = 2000),
      sliderInput("lai_range", "LAI Range", min = 0, max = 10, value = 5, step = 0.5),
      
      hr(),
      h4("Species & Angles"),
      helpText("Format: Name, Angle (one per line)"),
      textAreaInput("species_input", "Input List", 
                    value = "Control, 63\nDouglas fir, 41\nWestern hemlock, 36\nWestern redcedar, 60\nPacific yew, 14\nNoble fir, 21",
                    rows = 8),
      submitButton("Update Model")
    ),
    
    mainPanel(
      plotOutput("extinctionPlot", height = "500px"),
      hr(),
      h4("Model Coefficients Summary"),
      tableOutput("coefTable")
    )
  )
)

server <- function(input, output) {
  
  # Reactive expression to process data once for both plot and table
  processed_data <- reactive({
    lines <- strsplit(input$species_input, "\n")[[1]]
    all_data <- data.frame()
    LAI_seq <- seq(from = 0, to = input$lai_range, by = 0.1)
    
    for (line in lines) {
      parts <- strsplit(line, ",")[[1]]
      if (length(parts) == 2) {
        spec_name <- trimws(parts[1])
        spec_angle <- as.numeric(trimws(parts[2]))
        
        res <- light.extinction(input$i0, spec_angle, input$sun_angle, LAI_seq)
        res$Species <- spec_name
        all_data <- rbind(all_data, res)
      }
    }
    all_data
  })
  
  output$extinctionPlot <- renderPlot({
    df <- processed_data()
    if (nrow(df) > 0) {
      unique_species <- unique(df$Species)
      other_species <- unique_species[unique_species != "Control"]
      cols <- setNames(c("black", scales::hue_pal()(length(other_species))), 
                       c("Control", other_species))
      
      ggplot(df, aes(x = LAI, y = In, color = Species)) +
        geom_line(size = 1.2) +
        scale_color_manual(values = cols) +
        scale_y_continuous(limits = c(0, input$i0 * 1.05)) +
        labs(x = expression(Cumulative~LAI~(m^2~m^-2)),
             y = expression(PAR~(mu*mol~m^-2~s^-1))) +
        theme_minimal(base_size = 15)
    }
  })
  
  output$coefTable <- renderTable({
    df <- processed_data()
    if (nrow(df) > 0) {
      # Extract only the unique coefficients for each species
      df %>%
        group_by(Species) %>%
        summarize(
          `Leaf Angle` = first(leaf_angle),
          `Chi (Ratio)` = first(chi),
          `k (Extinction Coef)` = first(k)
        ) %>%
        arrange(desc(`k (Extinction Coef)`))
    }
  })
}

shinyApp(ui, server)
