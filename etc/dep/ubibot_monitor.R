metr_pkgs<-c('jsonlite','dplyr','tidyr','reshape2','highcharter')

for(i in 1:length(metr_pkgs)){
  
  suppressMessages(library(metr_pkgs[i], character.only = TRUE))
  
}

ubibot_dir <- "/home/saitoasuka/mnt/3970/"

# 读取文件中的数据
if (file.exists(paste0(ubibot_dir,"log.txt"))) {
  
  json_data <- readLines(paste0(ubibot_dir,"log.txt"), warn = FALSE)
  
  # 初始化一个空的data.frame用于存储结果
  result_df <- data.frame(channel_id=character(),
                          product_id=character(),
                          serial=character(),
                          created_at=character(),
                          field1=numeric(),
                          field2=numeric(),
                          field3=numeric(),
                          field7=numeric(),
                          field8=numeric(),
                          stringsAsFactors=FALSE)
  
  # 处理每一行JSON数据
  for (json_line in json_data) {
    record <- fromJSON(json_line, simplifyDataFrame = FALSE)
    if (is.list(record) && "feeds" %in% names(record)) {
      for (feed in record$feeds) {
        temp_df <- data.frame(channel_id = record$channel_id,
                              product_id = record$product_id,
                              serial = record$serial,
                              created_at = feed$created_at,
                              field1 = ifelse(!is.null(feed$field1), feed$field1, NA),
                              field2 = ifelse(!is.null(feed$field2), feed$field2, NA),
                              field3 = ifelse(!is.null(feed$field3), feed$field3, NA),
                              field4 = ifelse(!is.null(feed$field4), feed$field4, NA),
                              field5 = ifelse(!is.null(feed$field5), feed$field5, NA),
                              field6 = ifelse(!is.null(feed$field6), feed$field6, NA),
                              field7 = ifelse(!is.null(feed$field7), feed$field7, NA),
                              field8 = ifelse(!is.null(feed$field8), feed$field8, NA),
                              field9 = ifelse(!is.null(feed$field9), feed$field9, NA),
                              stringsAsFactors = FALSE)
        
        result_df <- rbind(result_df, temp_df)
      }
    }
  }
  
  # 使用pivot_longer将数据从宽格式转换为长格式，
  # 指定field1, field2, field3, field7, field8列展开
  long_df <- result_df %>%
    pivot_longer(
      cols = c(field1, field2, field3, field4, field5, field6, field7, field8, field9),
      names_to = "field",
      values_to = "field_value",
      values_drop_na = TRUE  # 仅保留有值的记录
    )
  long_df$field_value <- as.numeric(long_df$field_value)
  # dcast_df <- dcast(long_df,channel_id+product_id+serial+created_at~field,value.var = 'field_value')
  # dcast_df[,5:9] <- lapply(dcast_df[,5:9],as.numeric)
  
  select_zoom<-"function (event) {
    var text,
    label;
    if (event.xAxis) {
      text = 'min: ' + Highcharts.numberFormat(event.xAxis[0].min, 2) + ', max: ' + Highcharts.numberFormat(event.xAxis[0].max, 2);
    } else {
      text = 'Selection reset';
    }
    label = this.renderer.label(text, 100, 120)
    .attr({
      fill: Highcharts.getOptions().colors[0],
      padding: 10,
      r: 5,
      zIndex: 8
    })
    .css({
      color: '#FFFFFF'
    })
    .add();
    setTimeout(function () {
      label.fadeOut();
    }, 1000);
  }"
  
  time_series_data <- long_df
  
  time_series_data$timestamp <- as.numeric(as.POSIXct(time_series_data$created_at, format="%Y-%m-%dT%H:%M:%SZ", tz="Asia/Shanghai")) * 1000
  
  channel_id_name <- data.frame(channel_id=c("16024","26284","35828","35837","35838","35839","35841"),
                                channel_name=c("松江","唐仲英自动化","310低温","310冰箱","-80三楼","-80赛默飞","N1"),
                                `温度`=c("field1","field1","field1","field1","field1","field1","field1"),
                                `湿度`=c("field2","field2","field2","field2","field2","field2","field2"),
                                `PT100`=c("","","field9","","","",""),
                                `外接温度1`=c("","","","field7","","",""),
                                `外接温度2`=c("","","","field8","field9","",""))
  
  time_series_data$channel_id2 <- channel_id_name$channel_name[match(time_series_data$channel_id,channel_id_name$channel_id)]
  
  g_temperature_time <- highchart() %>%
    hc_xAxis(type="datetime") %>%
    hc_yAxis(type="linear",min=0) %>%
    hc_add_series(data = time_series_data%>%dplyr::filter(field=="field1"), type = "line",hcaes(x = timestamp, y = field_value,group=channel_id2, name=channel_id2))%>%
    hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
    hc_navigator(enabled = TRUE) %>% # 启用 navigator
    hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
    hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
    hc_title(text = "温度")%>%
    hc_tooltip(formatter = JS("function() { return '时间: ' + Highcharts.dateFormat('%Y-%m-%d %H:%M:%S', new Date(this.x)) + '<br/>值: ' + this.y; }"))%>%
    hc_exporting(enabled = TRUE,
                 buttons = list(
                   contextButton = list(
                     menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen")
                   ))) # enable exporting option
  
  g_humidity_time <- highchart() %>%
    hc_xAxis(type="datetime") %>%
    hc_yAxis(type="linear",min=0) %>%
    hc_add_series(data = time_series_data%>%dplyr::filter(field=="field2"), type = "line",hcaes(x = timestamp, y = field_value,group=channel_id2, name=channel_id2))%>%
    hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
    hc_navigator(enabled = TRUE) %>% # 启用 navigator
    hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
    hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
    hc_title(text = "湿度")%>%
    hc_tooltip(formatter = JS("function() { return '时间: ' + Highcharts.dateFormat('%Y-%m-%d %H:%M:%S', new Date(this.x)) + '<br/>值: ' + this.y; }"))%>%
    hc_exporting(enabled = TRUE,
                 buttons = list(
                   contextButton = list(
                     menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen")
                   ))) # enable exporting option
  
  g_PT100 <- highchart() %>%
    hc_xAxis(type="datetime") %>%
    hc_yAxis(type="linear",max=0) %>%
    hc_add_series(data = time_series_data%>%dplyr::filter(field=="field9" & channel_id2=="310低温"), type = "line",hcaes(x = timestamp, y = field_value,group=channel_id2, name=channel_id2))%>%
    hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
    hc_navigator(enabled = TRUE) %>% # 启用 navigator
    hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
    hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
    hc_title(text = "PT100")%>%
    hc_tooltip(formatter = JS("function() { return '时间: ' + Highcharts.dateFormat('%Y-%m-%d %H:%M:%S', new Date(this.x)) + '<br/>值: ' + this.y; }"))%>%
    hc_exporting(enabled = TRUE,
                 buttons = list(
                   contextButton = list(
                     menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen")
                   ))) # enable exporting option
  
  g_temperature_extra1 <- highchart() %>%
    hc_xAxis(type="datetime") %>%
    hc_yAxis(type="linear") %>%
    hc_add_series(data = time_series_data%>%dplyr::filter(field=="field7" & channel_id2=="310冰箱"), type = "line",hcaes(x = timestamp, y = field_value,group=channel_id2, name=channel_id2))%>%
    hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
    hc_navigator(enabled = TRUE) %>% # 启用 navigator
    hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
    hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
    hc_title(text = "外接温度1")%>%
    hc_tooltip(formatter = JS("function() { return '时间: ' + Highcharts.dateFormat('%Y-%m-%d %H:%M:%S', new Date(this.x)) + '<br/>值: ' + this.y; }"))%>%
    hc_exporting(enabled = TRUE,
                 buttons = list(
                   contextButton = list(
                     menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen")
                   ))) # enable exporting option
  
  g_temperature_extra2 <- highchart() %>%
    hc_xAxis(type="datetime") %>%
    hc_yAxis(type="linear") %>%
    hc_add_series(data = time_series_data%>%dplyr::filter((field=="field8" & channel_id2=="310冰箱")|(field=="field9" & channel_id2=="-80三楼")), type = "line",hcaes(x = timestamp, y = field_value,group=channel_id2, name=channel_id2))%>%
    hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
    hc_navigator(enabled = TRUE) %>% # 启用 navigator
    hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
    hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
    hc_title(text = "外接温度2")%>%
    hc_tooltip(formatter = JS("function() { return '时间: ' + Highcharts.dateFormat('%Y-%m-%d %H:%M:%S', new Date(this.x)) + '<br/>值: ' + this.y; }"))%>%
    hc_exporting(enabled = TRUE,
                 buttons = list(
                   contextButton = list(
                     menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen")
                   ))) # enable exporting option
  
  save(list=c("g_temperature_time","g_humidity_time","g_PT100","g_temperature_extra1","g_temperature_extra2"),file = paste0(ubibot_dir,"ubibot.Rda"))
  
}
