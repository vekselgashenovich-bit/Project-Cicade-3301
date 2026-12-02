library(shiny)
library(shinydashboard)
library(httr)
library(jsonlite)

# ---------- UI (Интерфейс) ----------
ui <- dashboardPage(
  dashboardHeader(title = "AI & Data Portal"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("ИИ и Нейросети", tabName = "ai", icon = icon("robot"),
               menuSubItem("Чат с ИИ (GPT)", tabName = "ai_chat")
      ),
      menuItem("Анализ данных", tabName = "stats", icon = icon("chart-line"),
               menuSubItem("Описательные статистики", tabName = "desc"),
               menuSubItem("Загрузка CSV", tabName = "upload")
      ),
      menuItem("Математика", tabName = "math", icon = icon("square-root-variable"),
               menuSubItem("Калькулятор", tabName = "calc"),
               menuSubItem("Квадратное уравнение", tabName = "quad")
      ),
      menuItem("Финансы", tabName = "fin", icon = icon("wallet"),
               menuSubItem("Сложный процент", tabName = "interest"),
               menuSubItem("Кредитный калькулятор", tabName = "credit")
      )
    )
  ),
  
  dashboardBody(
    # --- CSS для строгой черной темы ---
    tags$head(
      tags$style(HTML("
        body, .content-wrapper { background-color: #000000 !important; color: #FFFFFF !important; }
        .main-header .logo, .main-header .navbar { background-color: #111111 !important; color: #FFFFFF !important; }
        .main-sidebar { background-color: #111111 !important; }
        .sidebar-menu > li > a { color: #CCCCCC !important; }
        .sidebar-menu > li.active > a, .sidebar-menu > li:hover > a { background-color: #222222 !important; color: #00FFCC !important; border-left: 3px solid #00FFCC !important; }
        .box { background-color: #111111 !important; border-top: 3px solid #00FFCC !important; color: #FFFFFF !important; }
        .form-control { background-color: #222222 !important; color: #FFFFFF !important; border: 1px solid #444444 !important; }
        .btn-primary { background-color: #00FFCC !important; color: #000000 !important; font-weight: bold; border: none; }
        .btn-primary:hover { background-color: #00CCAA !important; }
        pre { background-color: #111111 !important; color: #00FFCC !important; border: 1px solid #333333 !important; }
        table { background-color: #111111 !important; color: #FFFFFF !important; }
        h2, h3, h4, label { color: #FFFFFF !important; }
      "))
    ),
    
    tabItems(
      # --- Вкладка ИИ ---
      tabItem(tabName = "ai_chat",
              h2("Ассистент на базе ИИ"),
              fluidRow(
                box(
                  title = "Настройки API", width = 4, solidHeader = TRUE,
                  p("Введите ваш API-ключ (например, от OpenAI или OpenRouter). Ключ нигде не сохраняется."),
                  passwordInput("api_key", "API Ключ", placeholder = "sk-..."),
                  textInput("api_url", "Endpoint URL", value = "https://api.openai.com/v1/chat/completions"),
                  textInput("api_model", "Модель", value = "gpt-3.5-turbo")
                ),
                box(
                  title = "Диалог", width = 8, solidHeader = TRUE,
                  textAreaInput("ai_prompt", "Ваш запрос к ИИ:", rows = 4, placeholder = "Напиши код на R для..."),
                  actionButton("ask_ai", "Отправить запрос", class = "btn-primary"),
                  hr(),
                  h4("Ответ ИИ:"),
                  verbatimTextOutput("ai_response")
                )
              )
      ),
      
      # --- Вкладка Статистика ---
      tabItem(tabName = "desc",
              h2("Описательные статистики"),
              box(
                width = 12,
                fileInput("file", "Загрузите CSV файл", buttonLabel = "Обзор..."),
                tableOutput("desc_table")
              )
      ),
      
      tabItem(tabName = "upload",
              h2("Предпросмотр данных"),
              box(width = 12, fileInput("file_upload", "Загрузите CSV"), tableOutput("upload_preview"))
      ),
      
      # --- Вкладка Математика ---
      tabItem(tabName = "calc",
              h2("Калькулятор"),
              fluidRow(
                box(
                  width = 6,
                  numericInput("a", "Первое число", 0),
                  numericInput("b", "Второе число", 0),
                  selectInput("op", "Операция", c("+" = "+", "-" = "-", "*" = "*", "/" = "/")),
                  actionButton("go_calc", "Посчитать", class = "btn-primary"),
                  hr(),
                  verbatimTextOutput("calc_result")
                )
              )
      ),
      
      tabItem(tabName = "quad",
              h2("Решение ax² + bx + c = 0"),
              fluidRow(
                box(
                  width = 6,
                  numericInput("qa", "a", 1),
                  numericInput("qb", "b", 0),
                  numericInput("qc", "c", 0),
                  actionButton("go_quad", "Решить", class = "btn-primary"),
                  hr(),
                  verbatimTextOutput("quad_result")
                )
              )
      ),
      
      # --- Вкладка Финансы ---
      tabItem(tabName = "interest",
              h2("Сложный процент"),
              fluidRow(
                box(
                  width = 6,
                  numericInput("principal", "Начальная сумма", 1000, min = 0),
                  numericInput("rate", "Ставка, %", 10, min = 0),
                  numericInput("years", "Срок, лет", 5, min = 0),
                  numericInput("n_comp", "Начислений в год", 12, min = 1),
                  actionButton("go_interest", "Рассчитать", class = "btn-primary"),
                  hr(),
                  verbatimTextOutput("interest_result")
                )
              )
      ),
      
      tabItem(tabName = "credit",
              h2("Кредитный калькулятор"),
              fluidRow(
                box(
                  width = 6,
                  numericInput("loan_amount", "Сумма кредита", 100000, min = 0),
                  numericInput("loan_rate", "Ставка, %", 15, min = 0),
                  numericInput("loan_years", "Срок, лет", 5, min = 0),
                  actionButton("go_credit", "Рассчитать", class = "btn-primary"),
                  hr(),
                  verbatimTextOutput("credit_result")
                )
              )
      )
    )
  )
)

# ---------- SERVER (Логика) ----------
server <- function(input, output, session) {
  
  # --- Логика ИИ ---
  observeEvent(input$ask_ai, {
    req(input$api_key, input$ai_prompt)
    
    # Показываем заглушку, пока идет запрос
    output$ai_response <- renderText("Думаю над ответом... Пожалуйста, подождите.")
    
    tryCatch({
      # Формируем запрос к API
      res <- POST(
        url = input$api_url,
        add_headers(Authorization = paste("Bearer", input$api_key),
                    `Content-Type` = "application/json"),
        body = toJSON(list(
          model = input$api_model,
          messages = list(list(role = "user", content = input$ai_prompt))
        ), auto_unbox = TRUE),
        encode = "raw"
      )
      
      # Парсим ответ
      content_list <- fromJSON(rawToChar(res$content))
      
      if (res$status_code == 200) {
        answer <- content_list$choices$message$content
        output$ai_response <- renderText(answer)
      } else {
        output$ai_response <- renderText(paste("Ошибка API:", content_list$error$message))
      }
    }, error = function(e) {
      output$ai_response <- renderText(paste("Ошибка соединения:", e$message))
    })
  })
  
  # --- Калькулятор ---
  observeEvent(input$go_calc, {
    res <- switch(input$op,
                  "+" = input$a + input$b,
                  "-" = input$a - input$b,
                  "*" = input$a * input$b,
                  "/" = if (input$b == 0) "Деление на ноль!" else input$a / input$b
    )
    output$calc_result <- renderPrint(res)
  })
  
  # --- Квадратное уравнение ---
  observeEvent(input$go_quad, {
    a <- input$qa; b <- input$qb; c <- input$qc
    if (a == 0) { output$quad_result <- renderPrint("a не может быть равно 0"); return() }
    D <- b^2 - 4*a*c
    if (D < 0) {
      output$quad_result <- renderPrint("Корней нет (D < 0)")
    } else if (D == 0) {
      output$quad_result <- renderPrint(paste("x =", -b/(2*a)))
    } else {
      output$quad_result <- renderPrint(paste("x1 =", (-b + sqrt(D))/(2*a), "\nx2 =", (-b - sqrt(D))/(2*a)))
    }
  })
  
  # --- Статистика ---
  output$desc_table <- renderTable({
    req(input$file)
    df <- read.csv(input$file$datapath)
    data.frame(
      Переменная = names(df),
      Среднее = sapply(df, function(x) if(is.numeric(x)) round(mean(x, na.rm=TRUE), 2) else NA),
      Медиана  = sapply(df, function(x) if(is.numeric(x)) round(median(x, na.rm=TRUE), 2) else NA)
    )
  })
  
  output$upload_preview <- renderTable({
    req(input$file_upload)
    head(read.csv(input$file_upload$datapath), 10)
  })
  
  # --- Финансы ---
  observeEvent(input$go_interest, {
    P <- input$principal; r <- input$rate/100; t <- input$years; n <- input$n_comp
    A <- P * (1 + r/n)^(n * t)
    output$interest_result <- renderPrint({
      cat("Итоговая сумма:", round(A, 2), "\nНачислено процентов:", round(A - P, 2))
    })
  })
  
  observeEvent(input$go_credit, {
    S <- input$loan_amount; r <- input$loan_rate/100/12; n <- input$loan_years * 12
    payment <- if (r == 0) S/n else S * r / (1 - (1 + r)^(-n))
    total <- payment * n
    output$credit_result <- renderPrint({
      cat("Платеж в месяц:", round(payment, 2), "\nОбщая выплата:", round(total, 2), "\nПереплата:", round(total - S, 2))
    })
  })
}

# ---------- ЗАПУСК ----------
shinyApp(ui, server)