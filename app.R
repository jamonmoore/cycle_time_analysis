# Load required libraries
library(shiny)
library(readxl)
library(dplyr)
library(ggplot2)
library(ggbeeswarm)

#full palette
cols=c("#312D2A","#C74634","#FACD62","#E5DBBE","#AE562C","#94AFAF","#759C6C","#2B6242","#2C5967","#41817E","#FCFBFA","#67605B","#8B8580")
#darker palette
cols=c("#312D2A","#C74634","#FACD62","#AE562C","#759C6C","#2B6242","#2C5967","#41817E","#67605B")

cols=c("#5F7D4F","#AA643B","#437C94","#7A736E","#697778","#A36472","#6F757E","#F0CC71","#4F7D7B","#E9E1CA","#796087","#A9BBBC","#6B7494","#4C825C")

#mypalette <- colorRampPalette(cols)(16)

# Define a reactiveVal to store the data
excel_data <- reactiveVal(NULL)

# Define UI
ui <- fluidPage(
  sidebarLayout(
    sidebarPanel(
      fileInput("file", "Upload Excel File"),
      tags$hr(),
      h4("Selected File:"),
      verbatimTextOutput("file_info"),
      # Dropdowns for filters
      selectInput("program_increment", "Program Increment", NULL),
      selectInput("jira_project", "Jira Project", NULL),
      selectInput("art", "ART", NULL),
      selectInput("safe", "SAFe", NULL),
      selectInput("leader", "Leader", NULL),
      selectizeInput("feature_issue", "Feature Issue", choices = NULL, multiple = TRUE, options = list(placeholder = '')),
      width = 2
    ),
    mainPanel(
      # Output for the analysis results
      tabsetPanel(
        tabPanel("Visualizations", uiOutput("visualizations")),  # Add a new tab for visualizations
        tabPanel("Analysis", dataTableOutput("table"))
      )
    )
  )
)

# Define server logic
server <- function(input, output, session) {
  # Display selected file information
  output$file_info <- renderText({
    if (is.null(input$file)) return(NULL)
    paste("Selected File: ", input$file$name)
  })
  
  observe({
    req(input$file)
    
    # Load Excel file only if not loaded before
    if (is.null(excel_data())) {
      data <- read_excel(input$file$datapath, sheet = "Feature Cycle Time - All")
      
      # Replace spaces with underscores in column names
      names(data) <- gsub(" ", "_", names(data))
      
      # Store the data in the reactiveVal
      excel_data(data)
    }
    
    # Populate dropdown choices
    updateSelectInput(session, "program_increment", choices = c("(None)", sort(unique(excel_data()$Program_Increment))), selected = "(None)")
    updateSelectInput(session, "jira_project", choices = c("(None)", sort(unique(excel_data()$Jira_Project))), selected = "(None)")
    updateSelectInput(session, "art", choices = c("(None)", sort(unique(excel_data()$ART))), selected = "(None)")
    updateSelectInput(session, "safe", choices = c("(None)", unique(excel_data()$SAFe)), selected = "(None)")
    updateSelectInput(session, "leader", choices = c("(None)", sort(unique(excel_data()$Leader))), selected = "(None)")
    updateSelectizeInput(session, "feature_issue", choices = c(sort(unique(excel_data()$Feature_Issue))), selected = NULL)
  })
  
  # Read the Excel file and perform analysis
  output$table <- renderDataTable({
    req(input$file)
    
    #browser()
    
    # Filter data based on selected filters
    filtered_data <- excel_data() %>%
      filter(
        (is.null(input$program_increment) | input$program_increment == "(None)" | Program_Increment %in% input$program_increment) &
        (is.null(input$jira_project) | input$jira_project == "(None)" | Jira_Project %in% input$jira_project) &
          (is.null(input$art) | input$art == "(None)" | ART %in% input$art) &
          (is.null(input$safe) | input$safe == "(None)" | SAFe %in% input$safe) &
          (is.null(input$leader) | input$leader == "(None)" | Leader %in% input$leader) &
          (is.null(input$feature_issue) | Feature_Issue %in% input$feature_issue)
      )
    
    # Perform your calculations here
    # Example: Calculate mean and median for Funnel to Done
    results <- filtered_data %>%
      group_by(ART) %>%
      summarise(
        Total_Features_Done = n(),
        Mean_Funnel_to_Done = round(mean(Funnel_to_Done, na.rm = TRUE), 1),
        Median_Funnel_to_Done = round(median(Funnel_to_Done, na.rm = TRUE), 1)
      )
    
    # Return the result as a data table
    results
  })
  
  # Visualization 1
  output$plot1 <- renderPlot({
    
    req(input$file)
    
    # Filter data based on selected filters
    filtered_data <- excel_data() %>%
      filter(
        (input$program_increment == "(None)" | Program_Increment %in% input$program_increment) &
        (input$jira_project == "(None)" | Jira_Project %in% input$jira_project) &
          (input$art == "(None)" | ART %in% input$art) &
          (input$safe == "(None)" | SAFe %in% input$safe) &
          (input$leader == "(None)" | Leader %in% input$leader) &
          (is.null(input$feature_issue) | Feature_Issue %in% input$feature_issue)
      )
    
    grouped_PI_data <- filtered_data %>%
      group_by(Program_Increment) %>%
      summarise(Count = n()) %>%
      ungroup()
    
    grouped_PI_aging_data <- filtered_data %>%
      group_by(Program_Increment, Aging_Bucket) %>%
      summarise(Bucket = n()) %>%
      ungroup()
    
    grouped_data <- left_join(grouped_PI_data, grouped_PI_aging_data) %>%
      mutate(Pct = round(Bucket / Count * 100, 0))
    
    grouped_data$fAgingBucket <- factor(grouped_data$Aging_Bucket, levels=c("< 45d","45d to 89d","90d to 134d","135d+"))

    cols=c("#5F7D4F","#437C94","#AA643B","#7A736E","#697778","#A36472","#6F757E","#F0CC71","#4F7D7B","#E9E1CA","#796087","#A9BBBC","#6B7494","#4C825C")
    
    # Create bar chart by Aging Bucket
    ggplot(grouped_data, aes(x = fAgingBucket, y = Bucket, group = Program_Increment, fill = Program_Increment)) + #, fill = Aging_Bucket
      geom_col(width=.9, position = "dodge") + #fill = "lightblue"
      scale_fill_manual(values=cols) +
      labs(title = "Allocations by Aging Bucket",
           x = "Aging Bucket",
           y = "Total",
           fill = "PI") +
      theme_minimal() +
      theme(#axis.text.x = element_text(angle = 45, hjust = 1),
            text = element_text(size = 16),
            legend.position = "top",
            legend.title = element_text(size = 11),
            legend.text = element_text(size = 10)) +
      geom_text(aes(label = paste0(Pct,"%")), position=position_dodge(width=0.9), vjust=1.5, size=4, color="#E9E1CA") + #vjust=1.25
      geom_text(aes(label = Bucket), position=position_dodge(width=0.9), vjust=-0.35, size=4) #vjust=-0.25
  })
  
  # Visualization 2
  output$plot2 <- renderPlot({
    
    req(input$file)
    
    # Filter data based on selected filters
    filtered_data <- excel_data() %>%
      filter(
        (input$program_increment == "(None)" | Program_Increment %in% input$program_increment) &
          (input$jira_project == "(None)" | Jira_Project %in% input$jira_project) &
          (input$art == "(None)" | ART %in% input$art) &
          (input$safe == "(None)" | SAFe %in% input$safe) &
          (input$leader == "(None)" | Leader %in% input$leader) &
          (is.null(input$feature_issue) | Feature_Issue %in% input$feature_issue)
      )
    
    grouped_PI_data <- filtered_data %>%
      group_by(Program_Increment) %>%
      summarise(Count = n()) %>%
      ungroup()
    
    grouped_PI_aging_data <- filtered_data %>%
      group_by(Program_Increment, Aging_Bucket) %>%
      summarise(Bucket = n()) %>%
      ungroup()
    
    grouped_data <- left_join(grouped_PI_data, grouped_PI_aging_data) %>%
      mutate(Pct = round(Bucket / Count * 100, 0))
    
    grouped_data$fAgingBucket <- factor(grouped_data$Aging_Bucket, levels=c("< 45d","45d to 89d","90d to 134d","135d+"))
    
    cols=c("#A36472","#4F7D7B","#796087","#6F757E","#6B7494","#F0CC71","#E9E1CA","#A9BBBC","#4C825C","#5F7D4F","#437C94","#AA643B","#7A736E","#697778")
    
    # Create bar chart by Aging Bucket
    ggplot(grouped_data, aes(x = Program_Increment, y = Bucket, group = fAgingBucket, fill = fAgingBucket)) + #, fill = Aging_Bucket
      geom_col(width=.9, position = "dodge") + #fill = "lightblue"
      scale_fill_manual(values=cols) +
      labs(title = "Allocations by Program Increment",
           x = "Program Increment",
           y = "Total",
           fill = "Bucket") +
      theme_minimal() +
      theme(#axis.text.x = element_text(angle = 45, hjust = 1),
            text = element_text(size = 16),
            legend.position = "top",
            legend.title = element_text(size = 11),
            legend.text = element_text(size = 10)) +
      geom_text(aes(label = paste0(Pct,"%")), position=position_dodge(width=0.9), vjust=1.5, size=4, color="#E9E1CA") + #vjust=1.25
      geom_text(aes(label = Bucket), position=position_dodge(width=0.9), vjust=-0.35, size=4) #vjust=-0.25
  })

  # Visualization 3 (Scatterplot-like chart with violins)
  output$plot3 <- renderPlot({
    req(input$file)
    
    # Filter data based on selected filters
    filtered_data <- excel_data() %>%
      filter(
        (input$program_increment == "(None)" | Program_Increment %in% input$program_increment) &
        (input$jira_project == "(None)" | Jira_Project %in% input$jira_project) &
          (input$art == "(None)" | ART %in% input$art) &
          (input$safe == "(None)" | SAFe %in% input$safe) &
          (input$leader == "(None)" | Leader %in% input$leader)  &
          (is.null(input$feature_issue) | Feature_Issue %in% input$feature_issue)
      )
    
    data <- filtered_data %>%
      group_by(ART) %>%
      summarise(
        Mean_Funnel_to_Done = mean(Funnel_to_Done, na.rm = TRUE),
        Median_Funnel_to_Done = median(Funnel_to_Done, na.rm = TRUE)
      )
    
    cols=c("#5F7D4F","#A36472","#4F7D7B","#437C94","#697778","#796087","#6F757E","#4C825C","#6B7494","#AA643B","#7A736E")
    
    cols_24 <- colorRampPalette(cols)(24)
    
    # Create scatterplot-like chart with violins
    ggplot(filtered_data, aes(x = Funnel_to_Done, y = ART, color = ART)) +
      geom_point(color = "grey", position = position_jitter(width = 0.1, height = 0.4), size = 0.5, show.legend = F) +
      #geom_violin(linewidth=1, scale="width", show.legend = F, draw_quantiles = c(0.5), fill=NA) +
      geom_boxplot(show.legend = F, fill=NA, linewidth=1.5) +
      geom_point(data = data, aes(x = Median_Funnel_to_Done, y = ART), color = "black", size = 5) +
      geom_text(data = data, aes(x = Median_Funnel_to_Done, y = ART, label = sprintf("%.1f", Median_Funnel_to_Done)),
                hjust = -0.5, size = 6, color = "black") +
      scale_color_manual(values=cols_24) +
      labs(title = "ART Median and Confidence Intervals",
           x = "Funnel to Done",
           y = "ART") +
      theme_minimal() +
      theme(text = element_text(size = 16))
  })
  
  # Visualization 4 (Placeholder for future use)
  output$plot4 <- renderPlot({
    req(input$file)
    
    # Filter data based on selected filters
    filtered_data_temp <- excel_data() %>%
      filter(
        (input$program_increment == "(None)" | Program_Increment %in% input$program_increment) &
          (input$jira_project == "(None)" | Jira_Project %in% input$jira_project) &
          (input$art == "(None)" | ART %in% input$art) &
          (input$safe == "(None)" | SAFe %in% input$safe) &
          (input$leader == "(None)" | Leader %in% input$leader)  &
          (is.null(input$feature_issue) | Feature_Issue %in% input$feature_issue)
      )
    
    filtered_data <- filtered_data_temp %>%
      mutate(Duration_Category = ifelse(Funnel_to_Done < 90, "< 90 Days", "90+ Days"))

    grouped_PI_data <- filtered_data %>%
      group_by(Leader) %>%
      summarise(Count = n()) %>%
      ungroup()
    
    grouped_PI_aging_data <- filtered_data %>%
      group_by(Leader, Duration_Category) %>%
      summarise(Bucket = n()) %>%
      ungroup()
    
    grouped_data <- left_join(grouped_PI_data, grouped_PI_aging_data) %>%
      mutate(Pct = round(Bucket / Count * 100, 0))
    
    grouped_data$fDurationCategory <- factor(grouped_data$Duration_Category, levels=c("< 90 Days", "90+ Days"))
    
    cols=c("#4C825C","#A36472")
    
    # Create bar chart by Aging Bucket
    ggplot(grouped_data, aes(x = Leader, y = Pct, group = fDurationCategory, fill = fDurationCategory)) + #, fill = Aging_Bucket
      geom_col(width=.9, position = "stack") + #fill = "lightblue"
      scale_fill_manual(values = cols) +
      labs(title = "Features Duration by Leader",
           x = "Leader",
           y = "% Complete",
           fill = "Duration Category") +
      theme_minimal() +
      theme(#axis.text.x = element_text(angle = 45, hjust = 1),
            text = element_text(size = 16),
            legend.position = "top",
            legend.title = element_text(size = 11),
            legend.text = element_text(size = 10)) +
      geom_text(aes(label = paste0(Pct,"%")), position = position_stack(vjust = 0.5), size=8, color="white")
    
  })
  
  # Visualization 5
  output$plot5 <- renderPlot({
    
    req(input$file)
    
    # Filter data based on selected filters
    filtered_data <- excel_data() %>%
      filter(
        (input$program_increment == "(None)" | Program_Increment %in% input$program_increment) &
          (input$jira_project == "(None)" | Jira_Project %in% input$jira_project) &
          (input$art == "(None)" | ART %in% input$art) &
          (input$safe == "(None)" | SAFe %in% input$safe) &
          (input$leader == "(None)" | Leader %in% input$leader)  &
          (is.null(input$feature_issue) | Feature_Issue %in% input$feature_issue)
      )
    
    # Create bar chart by Feature Issue
    ggplot(filtered_data, aes(x = Feature_Issue)) + #, fill = Feature_Issue
      geom_bar(fill="pink") +
      labs(title = "Allocations by Feature Issue",
           x = "Feature Issue",
           y = "Total") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            text = element_text(size = 16)) +
      geom_text(stat = "count", aes(label = scales::percent(round(..count.. / sum(..count..),2))), position=position_dodge(width=0.9), vjust=1.25, size=6) +
      geom_text(stat = "count", aes(label = ..count..), position=position_dodge(width=0.9), vjust=-0.25, size=6)
  })
  
  # Display visualizations
  output$visualizations <- renderUI({
    fluidRow(
      column(width = 6, plotOutput("plot1", height = 600)),
      column(width = 6, plotOutput("plot2", height = 600)),
      column(width = 6, plotOutput("plot3", height = 600)),
      column(width = 6, plotOutput("plot4", height = 600))
    )
  })
}

# Run the app
shinyApp(ui, server)

