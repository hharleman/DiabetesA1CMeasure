library(shiny)
library(DBI)
library(odbc)
library(glmnet)
library(bslib)

# ==== Model Paths ====
model_path <- "C:/Users/haley/OneDrive/Documents/GitHub Projects/Diabetes A1C"
ridge_model <- readRDS(file.path(model_path, "ridge_model.rds"))
model_columns <- rownames(coef(ridge_model, s = "lambda.min"))[-1]  # Exclude intercept

# ==== Connect to Database ====
con <- dbConnect(odbc(),
                 Driver = "SQL Server",
                 Server = "HALEY",
                 Database = "diabetes",
                 Trusted_Connection = "Yes")

df <- dbReadTable(con, "diabetes_patients")

# ==== Training Factor Levels ====
gender_levels <- c("male", "female")
alcohol_levels <- c("abstaining", "moderate", "binge", "heavy")
smoker_levels <- c("non-smoker", "former smoker", "current smoker")
dx_code_levels <- c("10.22", "10.29", "10.65", "10.9", "11.21", "11.22", "11.29", "11.65", "11.9")
drug_prescribed_levels <- c("Insulin", "Metformin", "GLP-1 agonists", "SGLT2 inhibitors", "Lifestyle only")
first_a1c_levels <- c("< 6%", "6-8%", "8-10%", "> 10%")

# ==== UI ====
ui <- fluidPage(
  theme = bs_theme(bootswatch = "united"),
  titlePanel("Predict A1C Above or Below 9%"),
  
  sidebarLayout(
    sidebarPanel(
      numericInput("age", "Age", 65, 18, 105),
      selectInput("gender", "Gender", choices = gender_levels),
      selectInput("alcohol", "Alcohol Use", choices = alcohol_levels),
      selectInput("smoker", "Smoking Status", choices = smoker_levels),
      numericInput("bmi", "BMI", 30, 10, 60),
      selectInput("dietitian_visit", "Dietitian Visit", choices = c("No" = 0, "Yes" = 1)),
      selectInput("mental_illness", "Mental Illness", choices = c("No" = 0, "Yes" = 1)),
      selectInput("hypertention", "Hypertension", choices = c("No" = 0, "Yes" = 1)),
      selectInput("dx_code", "Diagnosis Code", choices = dx_code_levels),
      numericInput("dx_duration", "Diabetes Duration (years)", 2.0, 0, 50),
      selectInput("drug_prescribed", "Drug Class", choices = drug_prescribed_levels),
      sliderInput("med_adherence", "Medication Adherence", min = 0, max = 1, value = 0.85, step = 0.05),
      numericInput("pc_visits", "Primary Care Visits", 2, 0, 20),
      numericInput("ed_visits", "ED Visits", 1, 0, 10),
      numericInput("missed_visits", "Missed Visits", 0, 0, 10),
      selectInput("first_a1c", "First A1C", choices = first_a1c_levels),
      actionButton("predict_btn", "Predict")
    ),
    
    mainPanel(
      h3("Prediction"),
      verbatimTextOutput("prediction")
    )
  )
)

# ==== Template Row Function ====
get_template_input_df <- function() {
  data.frame(
    age = 65,
    gender = factor("male", levels = gender_levels),
    alcohol = factor("abstaining", levels = alcohol_levels),
    smoker = factor("non-smoker", levels = smoker_levels),
    bmi = 30,
    dietitian_visit = factor(TRUE, levels = c(TRUE, FALSE)),
    mental_illness = factor(TRUE, levels = c(TRUE, FALSE)),
    hypertention = factor(TRUE, levels = c(TRUE, FALSE)),
    dx_code = factor("10.22", levels = dx_code_levels),
    dx_duration = 2,
    drug_prescribed = factor("Insulin", levels = drug_prescribed_levels),
    med_adherence = 0.85,
    pc_visits = 2,
    ed_visits = 1,
    missed_visits = 0,
    first_a1c = factor("< 6%", levels = first_a1c_levels),
    stringsAsFactors = FALSE
  )
}

# ==== Server ====
server <- function(input, output) {
  observeEvent(input$predict_btn, {
    
    # Start with template
    input_df <- get_template_input_df()
    
    # Update with user input
    input_df$age <- input$age
    input_df$gender <- factor(input$gender, levels = gender_levels)
    input_df$alcohol <- factor(input$alcohol, levels = alcohol_levels)
    input_df$smoker <- factor(input$smoker, levels = smoker_levels)
    input_df$bmi <- input$bmi
    input_df$dietitian_visit <- as.logical(as.integer(input$dietitian_visit))
    input_df$mental_illness <- as.logical(as.integer(input$mental_illness))
    input_df$hypertention <- as.logical(as.integer(input$hypertention))
    input_df$dx_code <- factor(input$dx_code, levels = dx_code_levels)
    input_df$dx_duration <- input$dx_duration
    input_df$drug_prescribed <- factor(input$drug_prescribed, levels = drug_prescribed_levels)
    input_df$med_adherence <- input$med_adherence
    input_df$pc_visits <- input$pc_visits
    input_df$ed_visits <- input$ed_visits
    input_df$missed_visits <- input$missed_visits
    input_df$first_a1c <- factor(input$first_a1c, levels = first_a1c_levels)
    
    # One-hot encode
    input_matrix <- model.matrix(~ . -1, data = input_df)
    
    # Align with model columns
    aligned_matrix <- matrix(0, nrow = 1, ncol = length(model_columns))
    colnames(aligned_matrix) <- model_columns
    matched_cols <- intersect(model_columns, colnames(input_matrix))
    aligned_matrix[1, matched_cols] <- input_matrix[1, matched_cols]
    aligned_matrix <- as.matrix(aligned_matrix)
    aligned_matrix <- aligned_matrix[, model_columns, drop = FALSE]
    
    # Predict
    pred_prob <- predict(ridge_model, newx = aligned_matrix, s = "lambda.min", type = "response")
    prediction <- ifelse(pred_prob > 0.3, "A1C Below 9%", "A1C Above 9%")
    
    output$prediction <- renderText({
      prediction
    })
  })
}

# ==== Run App ====
shinyApp(ui = ui, server = server)
