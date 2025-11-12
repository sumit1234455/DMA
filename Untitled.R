

library(shiny)
library(ggplot2)
library(dplyr)
library(readr)
library(RColorBrewer)
library(plotly)
library(wordcloud2)

# 2️⃣ Load Data 
data <- read_csv("~/Desktop/Institute_Diversity_Dataset_Names_SumitKumar.csv")

# ---- 3️⃣ Data Cleaning ----
data <- data %>%
  mutate(
    Cultural_Diversity_Score = as.numeric(Cultural_Diversity_Score),
    Overall_Diversity_Index = as.numeric(Overall_Diversity_Index),
    Region_Zone = factor(Region_Zone,
                         levels = c("North", "East", "South", "West", "North-East"))
  )

#  4️⃣ Visualization Functions 

# 1. Regional Representation
regional_chart <- function(df) {
  p <- df %>%
    count(Region_Zone) %>%
    ggplot(aes(x = reorder(Region_Zone, n), y = n, fill = Region_Zone)) +
    geom_bar(stat = "identity", width = 0.6) +
    coord_flip() +
    geom_text(aes(label = n), hjust = -0.2, size = 5) +
    scale_fill_brewer(palette = "Set2") +
    labs(title = "🌍 Regional Representation of Students", 
         x = "Region Zone", y = "Number of Students") +
    theme_minimal(base_size = 14)
  ggplotly(p)
}
regional_chart(data)

#  2.Folk Dance Diversity
folk_dance_chart <- function(df) {
  p <- df %>%
    count(Folk_Dance_of_State) %>%
    ggplot(aes(x = reorder(Folk_Dance_of_State, n), y = n, fill = Folk_Dance_of_State)) +
    geom_bar(stat = "identity") +
    coord_flip() +
    geom_text(aes(label = n), hjust = -0.2) +
    scale_fill_brewer(palette = "Paired") +
    labs(title = "💃 Folk Dance Diversity in Campus", 
         x = "Folk Dance", y = "Student Count") +
    theme_minimal(base_size = 14)
  ggplotly(p)
}
folk_dance_chart (data)

#  3. Cultural Diversity Score by Region
diversity_score_chart <- function(df) {
  p <- df %>%
    group_by(Region_Zone) %>%
    summarise(Average_Cultural_Score = mean(Cultural_Diversity_Score, na.rm = TRUE)) %>%
    ggplot(aes(x = Region_Zone, y = Average_Cultural_Score, fill = Region_Zone)) +
    geom_col() +
    geom_text(aes(label = round(Average_Cultural_Score, 2)), vjust = -0.5, size = 5) +
    scale_fill_brewer(palette = "Spectral") +
    labs(title = "🎭 Average Cultural Diversity Score by Region", 
         x = "Region Zone", y = "Average Score") +
    theme_minimal(base_size = 14)
  ggplotly(p)
}
diversity_score_chart(data)

# 4. Cuisine Preferences (Pie Chart)
cuisine_chart_plotly <- function(df) {
  cuisine <- df %>%
    count(Food_Cuisine_Preference, name = "n") %>%
    arrange(desc(n))
  
  plot_ly(
    cuisine, 
    labels = ~Food_Cuisine_Preference, 
    values = ~n, 
    type = 'pie',
    textinfo = 'label+percent',
    insidetextorientation = 'radial'
  ) %>%
    layout(title = "🍛 Culinary Diversity: Food Preferences of Students")
}
cuisine_chart_plotly(data)

#  5. Gender Distribution by Region
gender_chart <- function(df) {
  p <- df %>%
    count(Region_Zone, Gender) %>%
    ggplot(aes(x = Region_Zone, y = n, fill = Gender)) +
    geom_bar(stat = "identity", position = "fill") +
    scale_fill_brewer(palette = "Dark2") +
    labs(title = "🧕 Gender Distribution Across Regional Zones", 
         x = "Region Zone", y = "Proportion") +
    theme_minimal(base_size = 14)
  ggplotly(p)
}
gender_chart (data)

#  6. Diversity Index Boxplot
diversity_box_chart <- function(df) {
  p <- ggplot(df, aes(x = Region_Zone, y = Overall_Diversity_Index, fill = Region_Zone)) +
    geom_boxplot(alpha = 0.7) +
    scale_fill_brewer(palette = "Pastel1") +
    labs(title = "📚 Distribution of Overall Diversity Index by Region",
         x = "Region Zone", y = "Diversity Index") +
    theme_minimal(base_size = 14)
  ggplotly(p)
}
diversity_box_chart(data)

# 🗣️ 7. Linguistic Word Cloud
wordcloud_plot <- function(df) {
  lang_data <- data.frame(table(df$Mother_Tongue))
  wordcloud2(lang_data, color = "random-dark", backgroundColor = "white", size = 0.8)
}
wordcloud_plot(data)

# ---- 5️⃣ Shiny UI ----
ui <- fluidPage(
  titlePanel("🎓 College Diversity Visualization Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("zone", "Select Region Zone:", 
                  choices = c("All", unique(data$Region_Zone)), selected = "All"),
      selectInput("gender", "Select Gender:", 
                  choices = c("All", unique(data$Gender)), selected = "All"),
      hr(),
      h5("Developed by Sumit Kumar & Rohan Raj | B.Tech CSE | NIT Jalandhar"),
      p("Explore the cultural, regional, and linguistic diversity of B.Tech students across India.")
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("🌍 Regional Distribution", plotlyOutput("plot1")),
        tabPanel("💃 Folk Dances", plotlyOutput("plot2")),
        tabPanel("🎭 Diversity Scores", plotlyOutput("plot3")),
        tabPanel("🍛 Cuisine Preferences", plotlyOutput("plot4")),
        tabPanel("🧕 Gender Diversity", plotlyOutput("plot5")),
        tabPanel("📚 Diversity Index", plotlyOutput("plot6")),
        tabPanel("🗣️ Linguistic Word Cloud", wordcloud2Output("plot7", width = "100%", height = "600px")),
        tabPanel("📊 Summary Table", tableOutput("summary"))
      )
    )
  )
)

# ---- 6️⃣ Server Logic ----
server <- function(input, output) {
  
  filtered_data <- reactive({
    d <- data
    if (input$zone != "All") d <- d %>% filter(Region_Zone == input$zone)
    if (input$gender != "All") d <- d %>% filter(Gender == input$gender)
    d
  })
  
  # Validate empty data cases
  output$plot1 <- renderPlotly({ validate(need(nrow(filtered_data()) > 0, "No data available.")); regional_chart(filtered_data()) })
  output$plot2 <- renderPlotly({ validate(need(nrow(filtered_data()) > 0, "No data available.")); folk_dance_chart(filtered_data()) })
  output$plot3 <- renderPlotly({ validate(need(nrow(filtered_data()) > 0, "No data available.")); diversity_score_chart(filtered_data()) })
  output$plot4 <- renderPlotly({ validate(need(nrow(filtered_data()) > 0, "No data available.")); cuisine_chart_plotly(filtered_data()) })
  output$plot5 <- renderPlotly({ validate(need(nrow(filtered_data()) > 0, "No data available.")); gender_chart(filtered_data()) })
  output$plot6 <- renderPlotly({ validate(need(nrow(filtered_data()) > 0, "No data available.")); diversity_box_chart(filtered_data()) })
  output$plot7 <- renderWordcloud2({ validate(need(nrow(filtered_data()) > 0, "No data available.")); wordcloud_plot(filtered_data()) })
  
  output$summary <- renderTable({
    filtered_data() %>%
      group_by(Region_Zone) %>%
      summarise(Students = n(),
                Avg_Cultural_Score = round(mean(Cultural_Diversity_Score, na.rm = TRUE), 2),
                Avg_Overall_Index = round(mean(Overall_Diversity_Index, na.rm = TRUE), 2))
  })
}

# ---- 7️⃣ Run the App ----
shinyApp(ui = ui, server = server)
