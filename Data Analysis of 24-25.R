

library(shiny)
library(tidyverse)
library(lubridate)

# Read the dataset
PL = read_csv("E0.csv") %>%
select(Date, HomeTeam, AwayTeam, FTHG, FTAG, FTR, Referee) %>%
rename(HomeGoals = FTHG, AwayGoals = FTAG, Result = FTR) %>%
mutate(Date = lubridate::dmy(Date), TotalGoals = HomeGoals + AwayGoals, GoalDifference = HomeGoals - AwayGoals, HomeTeam = str_trim(HomeTeam), AwayTeam = str_trim(AwayTeam), 
         Referee = str_trim(Referee))

# Define UI 
ui = fluidPage(
  titlePanel("Data Analysis of Premier League 2024/25"),
  
  sidebarLayout(
    sidebarPanel(
      helpText("Choose 1 or more variables. If you choose 1 variable you'll get a univariate plot; choose 2 or more for a multivariate plot."),
      
# Variable selector 
selectInput("vars", label = h4("Select variable(s) (1 or more)"), choices = list("TotalGoals" = "TotalGoals", "HomeGoals"  = "HomeGoals", "AwayGoals"  = "AwayGoals", 
"GoalDifference" = "GoalDifference", "Result" = "Result", "Referee" = "Referee", "HomeTeam" = "HomeTeam"), selected = c("TotalGoals"), multiple = TRUE, selectize = TRUE),
      
# Filter by HomeTeam
selectInput("team_filter", label = h4("Filter by Home Team"), choices = c("All", sort(unique(PL$HomeTeam))), selected = "All" ),
      
# Number of bins 
sliderInput("bins","Number of bins (for histograms):", min = 5, max = 50, value = 15),
      
# Color choice 
selectInput("col", label = h4("Choose plot color"), choices = list("Blue" = "skyblue", "Red" = "tomato", "Green" = "darkgreen"), selected = "skyblue"),
      
# Checkbox to display mean / sd on the plot
checkboxInput("show_stats", "Overlay Mean (SD Shading with Numeric)", value = FALSE),
      
# Checkbox to show data table
checkboxInput("show_table", "Show Data Table (Below Plot)", value = FALSE),
      
# Action button to update the plot
actionButton("update", "Update Plot", class = "btn-primary"),

# Premier League Logo in the sidebar
hr(), helpText("Image credit: Premier League logo (Fox Sports)."), tags$img(src = "https://b.fssta.com/uploads/application/soccer/competition-logos/EnglishPremierLeague.vresize.350.350.medium.0.png",height = "80px")),
    
# Panel UI 
mainPanel(h4(textOutput("plot_title")), uiOutput("PlotCondition"), hr(), fluidRow(column(6, h5("Descriptive statistic (primary):"), verbatimTextOutput("stat_primary")),
column(6, h5("Descriptive statistic (secondary):"), verbatimTextOutput("stat_secondary"))), hr(), conditionalPanel(condition = "input.show_table == true", h5("Filtered dataset (first 50 rows)"),
tableOutput("data_table"))
    )
  )
)



# Define server logic 
server = function(input, output, session) {
  
# Reactive filtered dataset
filtered_data = reactive({d = PL
    if (input$team_filter != "All") {d = d %>% filter(HomeTeam == input$team_filter)}
    d})
  
# Action button "Update Plot"
plot_data = eventReactive(input$update, {
  filtered_data()}, ignoreNULL = FALSE) 
  
# Checks if variable is numeric
is_numeric_var = function(varname) {
  is.numeric(PL[[varname]])}
  
# Plot title
output$plot_title = renderText({
    vars = input$vars
    if (length(vars) == 0) return("No variable selected")
    if (length(vars) == 1) {
      paste("Univariate plot for:", vars)} 
    else {
      paste("Multivariate plot for:", paste(vars, collapse = " & "))}
  })
  
# Main plot
output$PlotCondition = renderUI({
  vars = input$vars
  if ("Referee" %in% vars) {
    div(style = "overflow-x: scroll; overflow-y: hidden; width: 100%;", plotOutput("mainPlot", height = "600px", width = "1600px"))}
  else {
    plotOutput("mainPlot", height = "600px")}
})

output$mainPlot = renderPlot({
  req(input$vars)
  df = plot_data()
  vars = input$vars
  color_choice = input$col
  show_stats = input$show_stats
    
# If 1 variable selected
if (length(vars) == 1) {
    v = vars[1]
      
# Categorical variable
if (!is_numeric_var(v)) {
    p = ggplot(df, aes_string(x = v)) +
          geom_bar(fill = color_choice, color = "white") +
          labs(x = v, y = "Count", title = paste("Distribution of", v)) +
          theme_minimal(base_size = 14)
        print(p)
        return()}
      
# Numeric variable 
    p = ggplot(df, aes_string(x = v)) +
        geom_histogram(bins = input$bins, fill = color_choice, color = "white") +
        labs(x = v, y = "Frequency", title = paste("Distribution of", v)) +
        theme_minimal(base_size = 14)
      
if (show_stats) {
    mu = mean(df[[v]], na.rm = TRUE)
    sdv = sd(df[[v]], na.rm = TRUE)
    p = p + geom_vline(xintercept = mu, color = "black", linetype = "dashed", size = 1) +
          annotate("text", x = mu, y = Inf, label = paste0("mean=", round(mu,2)), vjust = 2, hjust = 0.5)
        # SD Shading
    p = p + geom_rect(aes(xmin = mu - sdv, xmax = mu + sdv, ymin = -Inf, ymax = Inf), fill = "grey", alpha = 0.08, inherit.aes = FALSE)}
      print(p)
      return()}
    
# If 2 variables selected
if (length(vars) == 2) {
    v1 = vars[1]; v2 = vars[2]
    
# 2 Numeric Variables
if (is_numeric_var(v1) && is_numeric_var(v2)) {
    p = ggplot(df, aes_string(x = v1, y = v2)) +
          geom_point(alpha = 0.6, color = color_choice) +
          geom_smooth(method = "lm", se = TRUE, color = "black") +
          labs(title = paste(v1, "vs", v2), x = v1, y = v2) +
          theme_minimal(base_size = 14)
        print(p)
        return()}
      
# Numeric + Categorical Vari
if ( (is_numeric_var(v1) && !is_numeric_var(v2)) || (!is_numeric_var(v1) && is_numeric_var(v2)) ) {
        
# Ensure numeric on y axis
if (is_numeric_var(v1)) {
          numvar = v1; catvar = v2}
  else {
  numvar = v2; catvar = v1
        }
    p = ggplot(df, aes_string(x = catvar, y = numvar, fill = catvar)) +
          geom_boxplot() +
          labs(title = paste("Distribution of", numvar, "by", catvar), x = catvar, y = numvar) +
          theme_minimal(base_size = 14) +
          theme(legend.position = "none")
        print(p)
        return()}
      
# 2 Categorical Variables
if (!is_numeric_var(v1) && !is_numeric_var(v2)) {
    p = ggplot(df, aes_string(x = v1, fill = v2)) +
          geom_bar(position = "dodge") +
          labs(title = paste("Counts of", v1, "by", v2), x = v1, y = "Count") +
          theme_minimal(base_size = 14)
        print(p)
        return()}}
    
# 3+ Variables selected
if (length(vars) >= 3) {
   v1 = vars[1]; v2 = vars[2]; v3 = vars[3]
  
if (is_numeric_var(v1) && is_numeric_var(v2)) {
    p = ggplot(df, aes_string(x = v1, y = v2, color = v3)) +
          geom_point(alpha = 0.7) +
          geom_smooth(method = "lm", se = FALSE, color = "black") +
          labs(title = paste(v1, "vs", v2, "colored by", v3), x = v1, y = v2) +
          theme_minimal(base_size = 14)
        print(p)
        return()}
   else {
    numvars = vars[vars %in% c("TotalGoals","HomeGoals","AwayGoals","GoalDifference")]
        
if (length(numvars) >= 2) {
    pairs_df = df %>% select(all_of(numvars)) %>% drop_na()
          pairs(pairs_df, main = "Pairs plot of selected numeric variables")
          return()} 
   else {
    plot.new(); text(0.5, 0.5, "Selection not optimal for plotting. Try choosing numeric variables or combos.")
          return()}
      }
    }
    
  })
  
# Descriptive primary and secondary stats
output$stat_primary = renderPrint({
    req(input$vars)
    df = plot_data()
    v = input$vars[1]
if (is_numeric_var(v)) {
    cat("Mean:\n")
      print(round(mean(df[[v]], na.rm = TRUE), 3))} 
    else {
      print(table(df[[v]]))}
  })
  
output$stat_secondary = renderPrint({
    req(input$vars)
    df = plot_data()
    v = input$vars[1]
if (is_numeric_var(v)) {
    cat("SD:\n")
      print(round(sd(df[[v]], na.rm = TRUE), 3))} 
    else {
    cat("Unique levels:\n")
      print(length(unique(df[[v]])))}
  })
  
# Data table
output$data_table = renderTable({
    req(input$show_table)
    head(plot_data(), 50)})
}

# Run the application
shinyApp(ui = ui, server = server)


