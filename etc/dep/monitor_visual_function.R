## monitor_visual tabItem ----
monitor_visual_admin <- fluidPage(

  fluidRow(
    column(
      width = 12,
      h3("总机时可视化"),
      h4("机时表格1"),
      echarts4rOutput("total_time_chart"),
      h4("机时表格2"),
      echarts4rOutput("sample_chart"),
      h4("机时表格3"),
      echarts4rOutput("per_time_chart"),
      h4("机时表格4"),
      echarts4rOutput("user_distribution"),
      h4("自动化搜库图1"),
      echarts4rOutput("radar_distribution")
    )
  )

)

output$monitor_visual <- renderUI({

  req(credentials()$user_auth)

  if (user_info()$permissions == "admin"){

    monitor_visual_admin

  }

})

output$total_time_chart <- renderEcharts4r({
  
  req(rv$info.data) # 确保rv$info.data不为空
  
  total_hour <- rv$info.data
  
  total_hour$date <- as.Date(as.character(total_hour$`年/月/日`), format = "%Y/%m/%d")
  
  total_hour %>%
    e_charts(date) %>% # 使用客户名称作为x轴
    e_bar(`总机时`, stack = "stack") %>% 
    e_datazoom(start = 0, end = 100) %>%
    e_tooltip(trigger = "axis", axisPointer = list(type = "shadow"), 
              formatter = htmlwidgets::JS("
  function(params) {
    var tip = params[0].axisValueLabel + '<br/>'; // 使用 axisValueLabel 获取x轴的标签
    params.forEach(function (item) {
        // 因为直接访问 item.data['属性名'] 可能导致问题，确保属性名的引用正确
        var detail = item.data;
        var userInfo = '总机时: ' + detail.value; // 假设 value 已正确设置
        if (detail.hasOwnProperty('user1')) {  
            userInfo += '<br/>user1: ' + detail['user1'];
        }
        if (detail.hasOwnProperty('项目类型')) {
            userInfo += '<br/>项目类型: ' + detail['项目类型'];
        }
        if (detail.hasOwnProperty('仪器类型')) {
            userInfo += '<br/>仪器类型: ' + detail['仪器类型'];
        }
        // 最后添加到 tooltip 文本
        tip += userInfo + '<br/>';
    });
    return tip;
  }
")
    )
  
})

output$sample_chart <- renderEcharts4r({
  
  req(rv$info.data) # 确保rv$info.data不为空
  
  sample_num <- rv$info.data
  
  sample_num$date <- as.Date(as.character(sample_num$`年/月/日`), format = "%Y/%m/%d")
  
  sample_num %>%
    e_charts(date) %>% # 使用客户名称作为x轴
    e_bar(`样本个数`, stack = "stack",color="steelblue") %>% 
    e_datazoom(start = 0, end = 100) %>%
    e_tooltip(trigger = "axis", axisPointer = list(type = "shadow"), 
              formatter = htmlwidgets::JS("
  function(params) {
    var tip = params[0].axisValueLabel + '<br/>'; // 使用 axisValueLabel 获取x轴的标签
    params.forEach(function (item) {
        // 因为直接访问 item.data['属性名'] 可能导致问题，确保属性名的引用正确
        var detail = item.data;
        var userInfo = '样本个数: ' + detail.value; // 假设 value 已正确设置
        if (detail.hasOwnProperty('user1')) {  
            userInfo += '<br/>user1: ' + detail['user1'];
        }
        if (detail.hasOwnProperty('项目类型')) {
            userInfo += '<br/>项目类型: ' + detail['项目类型'];
        }
        if (detail.hasOwnProperty('仪器类型')) {
            userInfo += '<br/>仪器类型: ' + detail['仪器类型'];
        }
        // 最后添加到 tooltip 文本
        tip += userInfo + '<br/>';
    });
    return tip;
  }
")
    )
  
})

output$per_time_chart <- renderEcharts4r({
  
  req(rv$info.data) # 确保rv$info.data不为空
  
  per_hour <- rv$info.data
  
  per_hour$date <- as.Date(as.character(per_hour$`年/月/日`), format = "%Y/%m/%d")
  
  total_duration_by_date <- per_hour %>%
    dplyr::group_by(date) %>%
    dplyr::summarise(total_duration = sum(`单针时长`))
  
  per_hour <- per_hour %>%
    dplyr::left_join(total_duration_by_date, by = "date") %>%
    dplyr::mutate(percentage = `单针时长` / total_duration * 100)
  
  per_hour %>%
    arrange(date) %>%
    e_charts(date) %>% # 使用客户名称作为x轴
    e_scatter(`单针时长`,percentage, name = "单针时长", scale = e_scale) %>%
    # e_scatter(`单针时长`, name = "单针时长", y_index = 1)%>%
    e_visual_map(min = 0, max = 100, dimension = 2)%>%
    e_datazoom(start = 0, end = 100) %>%
    e_tooltip(trigger = "axis")%>% # 根据你的需要展示标签
    e_title(subtext = "颜色表示占比Percentage")
  
})

output$user_distribution <- renderEcharts4r({
  
  req(rv$info.data) # 确保rv$info.data不为空
  
  user_data <- rv$info.data
  
  user_data %>% 
    dplyr::group_by(user_name) %>%
    dplyr::summarise(num=length(user_name)) %>%
    # tibble::rownames_to_column("model") %>%
    e_charts(user_name) %>%
    e_pie(num) %>%
    e_title("Pie chart")
  
})

output$radar_distribution <- renderEcharts4r({
  
  radar_line_data <- data.frame(date=c("2024-01-07","2024-01-20","2024-02-03","2024-02-15","2024-02-26","2024-03-01"),
                                `Missed Cleavages`=c(10,15,20,25,17,35),
                                `MS1 mass accuracy`=c(82,88,93,50,60,70),
                                `MS2 mass accuracy`=c(75,68,83,92,96,77),
                                DPPP=c(78,87,90,79,83,96),
                                `Peak Width`=c(72,88,94,69,85,72),
                                `RT stability`=c(79,82,73,88,94,99),
                                `Quantitative stability`=c(68,69,72,74,86,88),
                                check.names = F)
  
  radar_line_data %>%
    arrange(date) %>%
    e_charts(date) %>%
    e_line(`Missed Cleavages`) %>%
    e_line(`MS1 mass accuracy`) %>%
    e_line(`MS2 mass accuracy`) %>%
    e_line(DPPP) %>%
    e_line(`Peak Width`) %>%
    e_line(`RT stability`) %>%
    e_line(`Quantitative stability`) %>%
    e_datazoom(start = 0, end = 100) %>%
    e_tooltip(trigger = "axis")
  
})