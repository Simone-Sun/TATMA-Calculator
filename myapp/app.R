library(shiny)
library(caret)
lr_model <- readRDS("lr_model.rds")
ui <- fluidPage(
  titlePanel("TA-TMA Risk Calculator"),
  sidebarLayout(
    sidebarPanel(
      # UI 端直接返回字符 "0" 和 "1"
      selectInput("GVHDscore", "III/IV GVHD:", choices = c("0", "1")),
      selectInput("LDH", "LDH:", choices = c("0", "1")),
      selectInput("HLA", "HLA:", choices = c("0", "1")),
      selectInput("Ddimer", "Ddimer:", choices = c("0", "1")),
      actionButton("predict", "Calculate Risk", class = "btn-primary")
    ),
    mainPanel(
      h3("Predicted Probability:"),
      h2(textOutput("risk_prob"), style = "color: #d9534f; font-weight: bold;"),
      hr(),
      p("Note: This calculator is for research purposes only and should not replace clinical judgment.")
    )
  )
)

server <- function(input, output) {
  observeEvent(input$predict, {
    
    # 🚨 核心修复：必须构造完全匹配模型训练时的数据格式
    new_data <- data.frame(
      # 注意：这里列名必须写成 GVHDscore，因为模型不认识 severe_GVHD
      GVHDscore = factor(input$GVHDscore, levels = c("0", "1")),
      LDH = factor(input$LDH, levels = c("0", "1")),
      Ddimer = factor(input$Ddimer, levels = c("0", "1")),
      HLA = factor(input$HLA, levels = c("0", "1"))
    )
    
    # 预测并捕获可能出现的错误
    prob <- tryCatch({
      predict(lr_model, newdata = new_data, type = "prob")$Yes
    }, error = function(e) {
      return(paste("Error:", e$message))
    })
    
    # 输出结果
    output$risk_prob <- renderText({ 
      if(is.numeric(prob)) {
        paste0(round(prob * 100, 2), "%")
      } else {
        prob 
      }
    })
  })
}

shinyApp(ui, server)

