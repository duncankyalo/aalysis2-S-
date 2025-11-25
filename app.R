#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#
# install.packages(c("dplyr", "ggplot2", "lubridate", "zoo", "stringr", "plotly", "DT", "bslib", "psych", "htmltools"))


library(shiny)
library(dplyr)
library(ggplot2)
library(lubridate)
library(zoo)
library(stringr)
library(plotly)
library(DT)
library(bslib)
library(psych)
library(htmltools)

set.seed(42)
n <- 3000
health_data_raw <- data.frame(
  patient_id = 1:n,
  age = sample(1:90, n, replace = TRUE),
  sex = sample(c("M","F"), n, replace = TRUE),
  county = sample(c("Nairobi","Kiambu","Kisumu","Mombasa","Nakuru"), n, replace = TRUE),
  onset_date = sample(seq(as.Date("2024-01-01"), as.Date("2024-12-31"), by="day"), n, replace = TRUE),
  report_date = sample(seq(as.Date("2024-01-02"), as.Date("2025-01-05"), by="day"), n, replace = TRUE),
  status = sample(c("Confirmed","Suspected","Negative"), n, replace = TRUE),
  test_result = sample(c("Positive","Negative"), n, replace = TRUE),
  stringsAsFactors = FALSE
)

clean_health <- function(df) {
  df %>%
    mutate(
      onset_date = as.Date(onset_date),
      report_date = as.Date(report_date),
      delay_days = as.numeric(report_date - onset_date)
    ) %>%
    distinct() %>%
    mutate(across(where(is.numeric), ~ ifelse(is.na(.), mean(., na.rm = TRUE), .))) %>%
    mutate(across(where(is.character), ~ ifelse(is.na(.), names(sort(table(.), decreasing = TRUE))[1], .))) %>%
    mutate(across(where(is.character), ~ str_to_title(str_trim(.)))) %>%
    mutate(across(c(onset_date, report_date), lubridate::ymd)) %>%
    mutate(across(where(is.character), as.factor)) %>%
    mutate(age_group = case_when(
      age <= 17 ~ "0-17",
      age <= 35 ~ "18-35",
      age <= 55 ~ "36-55",
      TRUE ~ "56+"
    )) %>%
    filter(if_all(.cols = c(delay_days), ~ . >= quantile(delay_days, 0.25, na.rm = TRUE) - 1.5 * IQR(delay_days, na.rm = TRUE) &
                    . <= quantile(delay_days, 0.75, na.rm = TRUE) + 1.5 * IQR(delay_days, na.rm = TRUE)))
}

health_data <- clean_health(health_data_raw)

ui <- fillPage(
  theme = bs_theme(primary = "#0d6efd", bg = "#f8f9fa", fg = "#212529"),
  tags$style(HTML("
.title-bar {font-weight:700; font-size:22px; padding:10px 0;}
.value-box {background:white; border-radius:8px; padding:12px; box-shadow:0 1px 3px rgba(0,0,0,0.08);}
.full-height {height: calc(100vh - 80px); overflow:auto;}
.plot-card {background:white; padding:12px; border-radius:8px; box-shadow:0 1px 3px rgba(0,0,0,0.08);}
")),
  div(class="title-bar","Health Data Interactive Dashboard"),
  div(class="full-height",
      fluidRow(
        column(3,
               wellPanel(style="height:100%; padding:12px;",
                         selectizeInput("county_select","County",choices=levels(health_data$county),
                                        selected=levels(health_data$county),multiple=TRUE),
                         checkboxInput("only_positive","Only positive cases",value=TRUE),
                         sliderInput("date_range","Onset date range",
                                     min=min(health_data$onset_date,na.rm=TRUE),
                                     max=max(health_data$onset_date,na.rm=TRUE),
                                     value=c(min(health_data$onset_date),max(health_data$onset_date))),
                         checkboxInput("show_ma7","Show 7-day average",value=TRUE),
                         hr(),
                         selectInput("scatter_x","Scatter X",choices=c("age","delay_days"),selected="age"),
                         selectInput("scatter_y","Scatter Y",choices=c("delay_days","age"),selected="delay_days"),
                         downloadButton("download_data","Download filtered data")
               )
        ),
        column(9,
               tabsetPanel(
                 tabPanel("Overview",
                          fluidRow(
                            column(4,div(class="value-box",h4("Total records"),h3(textOutput("v_total")))),
                            column(4,div(class="value-box",h4("Positive cases"),h3(textOutput("v_positive")))),
                            column(4,div(class="value-box",h4("Average reporting delay (days)"),h3(textOutput("v_delay"))))
                          ),
                          fluidRow(
                            column(6,div(class="plot-card",plotlyOutput("ts_plot",height="360px"))),
                            column(6,div(class="plot-card",plotlyOutput("county_bar",height="360px")))
                          )
                 ),
                 tabPanel("Demographics",
                          fluidRow(
                            column(6,div(class="plot-card",plotlyOutput("age_hist",height="420px"))),
                            column(6,div(class="plot-card",plotlyOutput("age_group_bar",height="420px")))
                          ),
                          fluidRow(
                            column(12,div(class="plot-card",h4("Descriptive statistics"),DTOutput("desc_table")))
                          )
                 ),
                 tabPanel("Analysis",
                          fluidRow(
                            column(6,div(class="plot-card",plotlyOutput("scatter_plot",height="400px"))),
                            column(6,div(class="plot-card",h4("Correlation"),verbatimTextOutput("corr_text"),
                                         hr(),h4("Regression"),verbatimTextOutput("lm_text")))
                          ),
                          fluidRow(
                            column(12,div(class="plot-card",h4("Polynomial regression"),verbatimTextOutput("poly_text")))
                          )
                 ),
                 tabPanel("Data",
                          fluidRow(column(12,div(class="plot-card",DTOutput("table_full"))))
                 )
               )
        )
      )
  )
)

server <- function(input, output, session) {
  filtered <- reactive({
    req(input$county_select)
    df <- health_data %>%
      filter(county %in% input$county_select,
             onset_date >= input$date_range[1],
             onset_date <= input$date_range[2])
    if (input$only_positive) df <- df %>% filter(test_result=="Positive")
    df
  })
  
  output$v_total <- renderText(nrow(filtered()))
  output$v_positive <- renderText(sum(filtered()$test_result=="Positive",na.rm=TRUE))
  output$v_delay <- renderText({
    d <- filtered()$delay_days
    if (length(d)==0) return("NA")
    round(mean(d,na.rm=TRUE),2)
  })
  
  output$ts_plot <- renderPlotly({
    df <- filtered()
    if (nrow(df)==0) return(NULL)
    ts <- df %>% group_by(onset_date) %>% summarise(cases=n()) %>% arrange(onset_date) %>%
      mutate(ma7=zoo::rollmean(cases,7,fill=NA))
    p <- ggplot(ts,aes(x=onset_date)) +
      geom_line(aes(y=cases,text=paste("date:",onset_date,"<br>cases:",cases)),color="#0d6efd") +
      labs(x=NULL,y="Cases",title="Daily cases")
    if (input$show_ma7) p <- p + geom_line(aes(y=ma7),color="#fd7e14",linetype="dash")
    ggplotly(p,tooltip="text")
  })
  
  output$county_bar <- renderPlotly({
    df <- filtered()
    if (nrow(df)==0) return(NULL)
    cb <- df %>% group_by(county) %>% summarise(total=n())
    p <- ggplot(cb,aes(x=reorder(county,-total),y=total,text=paste(county,":",total))) +
      geom_col(fill="#198754") + labs(x=NULL,y="Total",title="Cases by county")
    ggplotly(p,tooltip="text")
  })
  
  output$age_hist <- renderPlotly({
    df <- filtered()
    if (nrow(df)==0) return(NULL)
    p <- ggplot(df,aes(x=age)) +
      geom_histogram(binwidth=5,fill="#0dcaf0",color="black") +
      labs(title="Age distribution")
    ggplotly(p)
  })
  
  output$age_group_bar <- renderPlotly({
    df <- filtered()
    if (nrow(df)==0) return(NULL)
    ag <- df %>% group_by(age_group) %>% summarise(total=n())
    p <- ggplot(ag,aes(x=age_group,y=total,text=paste(age_group,":",total))) +
      geom_col(fill="#20c997") + labs(title="Cases by age group")
    ggplotly(p,tooltip="text")
  })
  
  output$desc_table <- renderDT({
    df <- filtered()
    if (nrow(df)==0) return(datatable(data.frame(note="No data")))
    nums <- df %>% select(where(is.numeric))
    desc <- psych::describe(nums) %>% as.data.frame()
    desc <- tibble::rownames_to_column(desc,"variable")
    desc <- desc %>% select(variable,n,mean,sd,median,min,max,skew,kurtosis)
    datatable(desc,options=list(pageLength=10,scrollX=TRUE))
  })
  
  output$scatter_plot <- renderPlotly({
    df <- filtered()
    if (nrow(df)<3) return(NULL)
    x <- input$scatter_x
    y <- input$scatter_y
    p <- ggplot(df,aes_string(x=x,y=y,text=paste0("'id: ',patient_id"))) +
      geom_point(alpha=0.5) +
      geom_smooth(method="lm",color="#dc3545") +
      labs(title=paste("Scatter",x,"vs",y))
    ggplotly(p,tooltip="text")
  })
  
  output$corr_text <- renderPrint({
    df <- filtered()
    if (nrow(df)<3) return("Not enough data")
    cor(df[[input$scatter_x]],df[[input$scatter_y]],use="complete.obs")
  })
  
  output$lm_text <- renderPrint({
    df <- filtered()
    if (nrow(df)<10) return("Not enough data")
    if (nlevels(df$sex)<2 || nlevels(df$county)<2) return("Not enough factor levels")
    summary(lm(delay_days ~ age + sex + county, data=df))
  })
  
  output$poly_text <- renderPrint({
    df <- filtered()
    if (nrow(df)<10) return("Not enough data")
    summary(lm(delay_days ~ poly(age,2),data=df))
  })
  
  output$table_full <- renderDT(datatable(filtered(),options=list(scrollX=TRUE)))
  
  output$download_data <- downloadHandler(
    filename=function() paste0("health_filtered_",Sys.Date(),".csv"),
    content=function(file) write.csv(filtered(),file,row.names=FALSE)
  )
}

shinyApp(ui,server)