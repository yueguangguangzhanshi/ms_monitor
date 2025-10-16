## ubibot tabItem ----
ubibot_admin <- fluidPage(
  fluidRow(
    column(
      width = 12,
      h3("Ubibot监控"),
      h4("温度"),
      highchartOutput("ubibot_temperature_o"),
      h4("湿度"),
      highchartOutput("ubibot_humidity_o"),
      h4("PT100"),
      highchartOutput("ubibot_pt100_o"),
      h4("外接温度1"),
      highchartOutput("ubibot_temp_extra1_o"),
      h4("外接温度2"),
      highchartOutput("ubibot_temp_extra2_o")
    )
  )
)

output$ubibot <- renderUI({
  
  req(credentials()$user_auth)
  
  if (user_info()$permissions == "admin"){
    
    ubibot_admin
    
  }
  
})

ubibot_dir <- paste0(Sys.getenv("HOME"),"/mnt/3970/")

if (file.exists(paste0(ubibot_dir,"ubibot.Rda"))) {
  
  load(paste0(ubibot_dir,"ubibot.Rda"))
  output$ubibot_temperature_o <- renderHighchart(g_temperature_time)
  output$ubibot_humidity_o <- renderHighchart(g_humidity_time)
  output$ubibot_pt100_o <- renderHighchart(g_PT100)
  output$ubibot_temp_extra1_o <- renderHighchart(g_temperature_extra1)
  output$ubibot_temp_extra2_o <- renderHighchart(g_temperature_extra2)
  
}