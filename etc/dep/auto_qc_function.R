## auto_qc tabItem ----
auto_qc_dir <- paste0(Sys.getenv("HOME"),"/mnt/auto_qc")
large.scale.value <- 30
site.position <- paste0(Sys.getenv("HOME"), "/mnt/os2/shiny-server/EasyDIA")

auto_qc_name <- list.dirs(path = auto_qc_dir, full.names = F, recursive = F)
auto_qc_dir1 <- list.dirs(path = auto_qc_dir, full.names = T, recursive = F)
auto_qc_dir2 <- list()
for (i in 1:length(auto_qc_name)) {
  # auto_qc_dir2[[auto_qc_name[i]]] <- paste0(auto_qc_name[i], "/", list.dirs(auto_qc_dir1[i], full.names = F, recursive = F))
  auto_qc_dir2[[auto_qc_name[i]]] <- paste0(list.dirs(auto_qc_dir1[i], full.names = F, recursive = F))
}

auto_qc_admin <- fluidPage(
  tags$head(
    tags$style(HTML("
      /* 固定表头样式 */
      .fixedHeader-floating {
        position: fixed !important;
        background-color: white !important;
        z-index: 1000 !important;
        top: 56px !important;  /* 调整高度避免遮挡顶部菜单 */
        box-shadow: 0 2px 5px rgba(0,0,0,0.1);
      }
      
      /* 滚动条美化 */
      ::-webkit-scrollbar { width: 10px; height: 10px; }
      ::-webkit-scrollbar-thumb { background: #4CAF50; border-radius: 5px; }
      ::-webkit-scrollbar-track { background: #f1f1f1; }
      
      /* 表格容器样式 */
      .dataTables_scrollBody {
        min-width: 1200px !important;  /* 最小宽度确保横向滚动 */
      }
    "))
  ),
  # shinybusy::add_busy_spinner(
  #   spin = "looping-rhombuses",
  #   color = "#112446",
  #   timeout = 100,
  #   position = c("bottom-right"),
  #   onstart = TRUE,
  #   margins = c(10, 10),
  #   height = "50px",
  #   width = "50px"
  # ),
  fluidRow(
    # textOutput("test_1"),
    bs4Dash::box(
      title = "时间序列质控(Time series QC)",
      width = 4,
      # gradient = TRUE,
      status = "lightblue",
      solidHeader = TRUE,
      collapsible = FALSE,
      closable = FALSE,
      maximizable = F,
      # height = "600px",
      fluidRow(column(radioButtons("smst1","Select mass spectrometry type:",choices = auto_qc_name),width = 4),
               column(uiOutput("sqct_o"),width = 4,offset = 2)),
      actionButton("auto_qc_confirm",label = "Confirm")
    ),
    bs4Dash::box(
      title = "Search Log",
      width = 8,
      status = "danger",
      # height = "600px",
      closable = FALSE,
      collapsed = T,
      maximizable = T,
      collapsible = T,
      verbatimTextOutput("auto_qc_log")
    )
  ),
  fluidRow(
    bs4Dash::box(
      title = "Identification Info",
      width = 12,
      status = "danger",
      closable = FALSE,
      maximizable = T,
      collapsible = T,
      dataTableOutput("auto_qc_info"),
      actionButton("auto_qc_rmRowBtn", "删除选中的样本"),
      actionButton("auto_qc_selectBtn", "生成选中样本的报告"),
      verbatimTextOutput("variable_o"),
      shinyWidgets::progressBar(
        id = "auto_qc_info",
        value = 0,
        striped = TRUE
      )
    )
  ),
  fluidRow(
    bs4Dash::box(
      title = "QC Report", 
      width = 12,
      status = "danger", 
      closable = FALSE,
      maximizable = T, 
      collapsible = T,
      uiOutput("auto_qc_report_o")
    )
  ))

output$auto_qc <- renderUI({
  
  req(credentials()$user_auth)
  
  if (user_info()$permissions == "admin"){
    
    auto_qc_admin
    
  }
  
})

observe({
  
  req(input$smst1)
  
  output$sqct_o<-renderUI({
    
    radioButtons("sqct1","Select project QC type:",choices = auto_qc_dir2[[input$smst1]])
    
  })
  
})

# observe({
#   
#   if (!is.null(user_info())) {
#     
#     rv$time_series_data <- NULL
#     
#   }
#   
# })

observeEvent(input$auto_qc_confirm, {
  
  # output$test_1 <- renderText(paste0(auto_qc_dir,"/",input$smst1))
  auto_qc_report_file <- paste0(auto_qc_dir,"/",input$smst1,"/",input$sqct1,"/qc_report.html")
  auto_qc_report_zip <- str_replace(auto_qc_report_file,"qc_report.html","qc_result.zip")
  
  if (file.exists(auto_qc_report_file)>0) {
    
    shinybusy::show_modal_spinner(
      spin = "cube-grid",
      color = "lightblue",
      text = "Please wait..."
    )
    
    system(paste0("cp -rf '",auto_qc_report_file,"' ",paste0("./www/report_tmp.html")))
    
    load(paste0(auto_qc_dir,"/",input$smst1,"/",input$sqct1,"/diann_result/time_series_data2.rda"),envir=.GlobalEnv)
    
    time_series_data2 <- read_tsv(paste0(auto_qc_dir,"/",input$smst1,"/",input$sqct1,"/diann_result/test.stats.tsv"))
    time_series_data2$File.Name <- str_extract(time_series_data2$File.Name, "20[0-9]{6}.*\\.(d|mzML|raw)$")
    time_series_data2[["Time"]] <- file.info(paste0(auto_qc_dir,"/",input$smst1,"/",input$sqct1,"/",time_series_data2[["File.Name"]]))%>%.$ctime
    
    time_series_data2 <- time_series_data2 %>%
      mutate(
        # 1. 提取文件名开头的8位数字日期
        file_date_str = str_extract(File.Name, "^\\d{8}"),
        # 2. 转换为日期类型（YYYYMMDD → Date）
        file_date = ymd(file_date_str),
        # 3. 提取原时间戳的时间部分（保留时区）
        time_part = format(as.POSIXct(Time), "%H:%M:%S %Z"),
        # 4. 合并新日期与原时间
        Time = ifelse(
          !is.na(file_date),
          paste(format(file_date, "%Y-%m-%d"), time_part),
          Time  # 若提取失败则保留原值
        )
      ) %>%
      # 移除临时列
      dplyr::select(-file_date_str, -file_date, -time_part)
    
    # 将日期转换为POSIXct形式，然后转换为从1970-01-01以来的毫秒数
    time_series_data2$timestamp <- as.numeric(as.POSIXct(time_series_data2$Time, tz = "UTC")) * 1000
    time_series_data2$Time <- as.character(time_series_data2$Time)%>%str_replace(" CST","")
    
    if (sum(time_series_data2$Time %in% time_series_data$Time)!= nrow(time_series_data2)) {
      
      time_series_data <- rbind(time_series_data, time_series_data2)
      
    }
    
    output$auto_qc_report_o<-renderUI({
      fluidPage(
        tags$head(
          tags$script(HTML("
      $(document).ready(function() {
        function resizeIframe() {
          $('#reportframe').height($(window).height());
        }
        $(window).resize(function() {
          resizeIframe();
        });
        resizeIframe();
      });
    "))),
        br(),
        fluidRow(downloadButton("ts_qc_report_download", "Result Download")),
        br(),
        fluidRow(
          tags$iframe(
            id = 'reportframe',
            seamless = 'seamless',
            width = '100%',
            # height= '3000px',
            scrolling = 'yes',
            frameborder = '0',
            framespacing = '0',
            src = 'report_tmp.html')
        )
      )
    })
    
    output$ts_qc_report_download <- downloadHandler(
      filename = function() {paste("auto_qc_",format(Sys.time(),"%Y%m%d%H%M"), ".zip", sep="")},
      content = function(file) {file.copy(auto_qc_report_zip, file)}
    )
    
    output$auto_qc_log <- renderPrint(read_lines(file = paste0(auto_qc_dir,"/",input$smst1,"/",input$sqct1,"/diann_result/test.log.txt")))
    
    time_series_data2 <- time_series_data[nrow(time_series_data):1,]
    
    rv$time_series_data <- time_series_data2
    
    output$auto_qc_info <- renderDT({
      datatable(
        rv$time_series_data,
        extensions = c('FixedHeader', 'Scroller'),  # 添加扩展插件[3](@ref)
        options = list(
          scrollX = TRUE,             # 启用横向滚动
          scrollY = "60vh",           # 固定高度触发滚动
          scrollCollapse = TRUE,      # 滚动时折叠内容
          fixedHeader = TRUE,         # 固定表头
          deferRender = TRUE,         # 延迟渲染提升性能
          columnDefs = list(
            list(width = "200px", targets = "_all")  # 最小列宽
          )
        ),
        rownames = FALSE,
        class = "display nowrap"      # 防止换行[6](@ref)
      )
    })
    
    shinybusy::remove_modal_spinner()
    
  } else {
    
    shinyalert::shinyalert("No report !", "There is no report in the directory.", type = "error")
    
  }
  
})

observeEvent(input$auto_qc_rmRowBtn, {
  
  ask_confirmation(
    inputId = "auto_qc_rmRowBtn2",
    type = "warning",
    title = "请问是否删除？"
  )
  
})

observeEvent(input$auto_qc_selectBtn, {
  
  ask_confirmation(
    inputId = "auto_qc_selectBtn2",
    type = "warning",
    title = "请问是否根据选择的日期生成新报告？"
  )
  
})

observe({
  
  req(input[["auto_qc_info_rows_selected"]])
  req(rv$time_series_data)
  
  selected_rows <- input[["auto_qc_info_rows_selected"]]
  
  selected_sample <- rv$time_series_data$Time[selected_rows]
  
  index1 <- paste0(selected_sample, collapse = "|")
  # index2 <- as.Date(selected_sample%>%str_extract_all(.,pattern = "20[0-9]{6}")%>%unlist()%>%str_replace_all("(/|\\\\)",""),"%Y%m%d")%>%as.character()%>%paste0(collapse = "|")
  
  output$variable_o <- renderPrint(c("你选择的是",paste(selected_rows,":",selected_sample,collapse = ";"),index1))
  
})

observeEvent(input$auto_qc_rmRowBtn2, {
  
  selected_rows <- input[["auto_qc_info_rows_selected"]]
  
  if (!is.null(selected_rows)) {
    
    if (input$auto_qc_rmRowBtn2){
      
      shinybusy::show_modal_spinner(
        spin = "cube-grid",
        color = "lightblue",
        text = "Please wait..."
      )
      
      updateProgressBar(
        session = session,
        id = "auto_qc_info",  # 与 progressBar 中的 id 对应
        value = 10,
        title = "开始删除数据..."
      )
      
      # system(paste0("echo Xing1983 | sudo -S rm ", ))
      
      selected_sample <- rv$time_series_data$Time[selected_rows]
      # selected_sample <- time_series_data$File.Name[nrow(time_series_data)-selected_rows+1]
      
      rv$time_series_data <- rv$time_series_data[-selected_rows,]
      
      index1 <- paste0(selected_sample, collapse = "|")
      # index2 <- as.Date(selected_sample%>%str_extract_all(.,pattern = "20[0-9]{6}")%>%unlist()%>%str_replace_all("(/|\\\\)",""),"%Y%m%d")%>%as.character()%>%paste0(collapse = "|")
      
      # output$variable_o <- renderPrint(c(selected_rows,selected_sample,index1,index2))
      
      output_dir <- paste0(auto_qc_dir,"/",input$smst1,"/",input$sqct1,"/diann_result")
      output_dir2 <- paste0(auto_qc_dir,"/",input$smst1,"/",input$sqct1)
      
      load(paste0(output_dir,"/test2.rda"))
      
      if (length(grep(pattern = index1, search_result$Time))>0) {
        
        search_result <- search_result[-grep(pattern = index1, search_result$Time),]
        
      }
      
      if (length(grep(pattern = index1, time_series_data$Time))>0) {
        
        time_series_data <- time_series_data[-grep(pattern = index1, time_series_data$Time),]
        
      }
      
      pg_matrix_index1 <- 6
      pr_matrix_index1 <- 10
      
      if (length(grep(pattern = index1, colnames(pg_matrix)))>0) {
        
        pg_matrix <- pg_matrix[,-grep(pattern = index1, colnames(pg_matrix))]
        
      }
      
      if (length(grep(pattern = index1,colnames(pr_matrix)))>0) {
        
        pr_matrix <- pr_matrix[,-grep(pattern = index1,colnames(pr_matrix))]
        
      }
      
      updateProgressBar(
        session = session,
        id = "auto_qc_info",  # 与 progressBar 中的 id 对应
        value = 20,
        title = "开始保存删除后的数据..."
      )
      
      save(list = c("search_result","time_series_data","pg_matrix","pr_matrix"), file = paste0(output_dir,"/test2.rda"))
      
      save(list = c("time_series_data"), file = paste0(output_dir,"/time_series_data2.rda"))
      
      updateProgressBar(
        session = session,
        id = "auto_qc_info",  # 与 progressBar 中的 id 对应
        value = 30,
        title = "新质控结果生成中..."
      )
      
      # search_result[["Time"]]<-as.Date(search_result$File.Name%>%str_extract_all(.,pattern = "20[0-9]{6}")%>%unlist()%>%str_replace_all("(/|\\\\)",""),"%Y%m%d")
      # search_result<-search_result%>%dplyr::arrange(Time)
      # search_result$timestamp <- as.numeric(as.POSIXct(search_result$Time, tz = "UTC")) * 1000
      # if (length(which(is.na(search_result[["Protein.Group"]])))>0) {
      #   search_result <- search_result[-which(is.na(search_result[["Protein.Group"]])),]
      # }
      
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
      
      # LC ----
      ## TIC ----
      QC.RT<-dplyr::mutate(search_result,RT.bin=round(RT,digits = 0))
      
      QC.RT2<-QC.RT%>%dplyr::group_by(Time, RT.bin)%>%dplyr::summarize(Quantity.sum=sum(Ms1.Area))
      
      QC.RT2$type1<-"MS1"
      
      QC.RT2$Time <- as.character(QC.RT2$Time)%>%str_replace("\\.[0-9]*","")
      
      for (i in unique(QC.RT2$Time)) {
        
        for (k in 0:3) {
          
          if (length(QC.RT2$Quantity.sum[which(QC.RT2$Time==i&QC.RT2$RT.bin==k)])==0) {
            
            QC.RT2 <- add_row(QC.RT2%>%as.data.frame(),data.frame(Time=i,RT.bin=k,Quantity.sum=1,type1="MS1"))
            
          }
          
        }
        
      }
      
      QC.RT3<-QC.RT%>%dplyr::group_by(Time, RT.bin)%>%dplyr::summarize(Quantity.sum=sum(Precursor.Quantity))
      
      QC.RT3$type1<-"MS2"
      
      QC.RT3$Time <- as.character(QC.RT3$Time)%>%str_replace("\\.[0-9]*","")
      
      for (i in unique(QC.RT3$Time)) {
        
        for (k in 0:3) {
          
          if (length(QC.RT3$Quantity.sum[which(QC.RT3$Time==i&QC.RT3$RT.bin==k)])==0) {
            
            QC.RT3 <- add_row(QC.RT3%>%as.data.frame(),data.frame(Time=i,RT.bin=k,Quantity.sum=1,type1="MS2"))
            
          }
          
        }
        
      }
      
      QC.TIC<-rbind(QC.RT2%>%dplyr::arrange(Time,RT.bin),QC.RT3%>%dplyr::arrange(Time,RT.bin))
      
      g_tic_ms1_time <- {
        
        highchart() %>% 
          hc_add_yAxis(lineWidth = 3,title = list(text = "Log10 MS1 Intensity"))%>%
          hc_xAxis(title = list(text = "Retention Time (min)")) %>%
          hc_add_series(data = QC.TIC[which(QC.TIC$type1=="MS1"),],type="spline",hcaes(x = RT.bin, y = log10(Quantity.sum), group = Time)) %>%
          hc_tooltip(split=T,valueDecimals=3)%>%
          hc_plotOptions(series = list(marker = list(symbol = "circle")))%>%
          hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
          hc_exporting(enabled = TRUE,buttons = list( contextButton = list(menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
        
      }
      
      g_tic_ms2_time <- {
        
        highchart() %>% 
          hc_add_yAxis(lineWidth = 3,title = list(text = "Log10 MS2 Intensity"))%>%
          hc_xAxis(title = list(text = "Retention Time (min)")) %>%
          hc_add_series(data = QC.TIC[which(QC.TIC$type1=="MS2"),],type="spline",hcaes(x = RT.bin, y = log10(Quantity.sum), group = Time)) %>%
          hc_tooltip(split=T,valueDecimals=3)%>%
          hc_plotOptions(series = list(marker = list(symbol = "circle")))%>%
          hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
          hc_exporting(enabled = TRUE,buttons = list( contextButton = list(menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
        
      }
      
      ## ID RT Distribution ----
      QC.RT<-dplyr::mutate(search_result,RT.bin=round(RT/5,digits = 0)*5)
      
      QC.RT2<-QC.RT%>%dplyr::group_by(Time,RT.bin)%>%dplyr::count(RT.bin)
      
      QC.RT2$type1<-"Precursor"
      
      QC.RT2$Time <- as.character(QC.RT2$Time)%>%str_replace("\\.[0-9]*","")
      
      for (i in unique(QC.RT2$Time)) {
        
        if (length(QC.RT2$n[which(QC.RT2$Time==i&QC.RT2$RT.bin==0)])==0) {
          
          QC.RT2 <- add_row(QC.RT2%>%as.data.frame(),data.frame(Time=i,RT.bin=0,n=0,type1="Precursor"))
          
        }
        
      }
      
      QC.RT2 <- dplyr::arrange(QC.RT2, Time, RT.bin)
      
      plotline1 <- list(
        label=list(text = "90% of maximum"),
        value=max(QC.RT2$n)*0.9
      )
      
      plotline2 <- list(
        label=list(text = "80% of maximum"),
        value=max(QC.RT2$n)*0.8
      )
      
      g_rt_time<-{
        
        highchart() %>% 
          hc_yAxis(lineWidth = 3,
                   title = list(text = "Precursor Frequence"),
                   plotLines = list(plotline1,plotline2)) %>%
          hc_xAxis(title = list(text = "Retention Time (min)")) %>%
          hc_add_series(data = QC.RT2,
                        type = "spline",
                        hcaes(x = RT.bin, y = n, group = Time))%>%
          hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
          hc_exporting(enabled = TRUE,
                       buttons = list(
                         contextButton = list(
                           menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen")
                         ))) # enable exporting option
        
      }
      
      ## FWHM RT ----
      g_fwhm_time <- highchart() %>%
        hc_xAxis(type="datetime") %>%
        hc_yAxis_multiples(
          list(type="linear",title = list(text = "FWHM.Scans"),min=0),
          list(type="linear",title = list(text = "FWHM.RT(s)"), opposite=T,min=0))%>%
        hc_add_series(data = time_series_data, type = "line", 
                      hcaes(x = timestamp, y = FWHM.Scans), 
                      name = "FWHM.Scans", yAxis = 0) %>%
        hc_add_series(data = time_series_data, type = "line", 
                      hcaes(x = timestamp, y = FWHM.RT*60), 
                      name = "FWHM.RT(s)", yAxis = 1) %>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_navigator(enabled = TRUE) %>% # 启用 navigator
        hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
        hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
        hc_exporting(enabled = TRUE,buttons = list(contextButton = list(menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
      
      ## Data points per peak ----
      g_dppp_time <- highchart() %>%
        hc_xAxis(type="datetime") %>%
        hc_yAxis(type="linear",min=0) %>%
        hc_add_series(data = time_series_data, type = "line",hcaes(x = timestamp, y = FWHM.Scans*2),name="Data points per peak")%>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_navigator(enabled = TRUE) %>% # 启用 navigator
        hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
        hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
        hc_exporting(enabled = TRUE,
                     buttons = list(
                       contextButton = list(
                         menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen")
                       ))) # enable exporting option
      
      ## RT SD ----
      QC.RT.SD1 <- search_result %>% dplyr::group_by(Precursor.Id)%>%dplyr::summarize(RT.SD=sd(RT,na.rm = T))
      
      QC.RT.SD1$type1<-"RT.SD"
      
      QC.RT.SD2 <- search_result %>% dplyr::group_by(Precursor.Id)%>%dplyr::summarize(RT.SD=sd(iRT,na.rm = T))
      
      QC.RT.SD2$type1<-"iRT.SD"
      
      QC.RT.SD<-rbind(QC.RT.SD1,QC.RT.SD2)
      
      QC.RT.SD <- data_to_boxplot(QC.RT.SD, RT.SD, type1, name="RT.SD")
      
      g_rt_sd_time <- highchart() %>%
        hc_xAxis(type = "category") %>%
        hc_add_series_list(QC.RT.SD)%>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_exporting(enabled = TRUE,
                     buttons = list(
                       contextButton = list(
                         menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen")
                       ))) # enable exporting option
      
      ## delta rt distribution ----
      # delta_rt_data<-spread(distinct(search_result[c('Precursor.Id','timestamp','RT')],Precursor.Id,timestamp,.keep_all = T),timestamp, RT)
      delta_rt_data<-spread(distinct(search_result[c('Precursor.Id','Time','RT')],Precursor.Id,Time,.keep_all = T),Time, RT)
      # delta_rt_data<-reshape2::dcast(search_result[c('Precursor.Id','Time','RT')],Precursor.Id~Time, value.var="RT")
      
      delta_rt_data2<-lapply(2:ncol(delta_rt_data), function(x){
        
        delta_rt_data[,x]-delta_rt_data[,2]
        
      })%>%do.call(base::cbind,.)
      
      colnames(delta_rt_data2) <- colnames(delta_rt_data[,-1])%>%str_replace("\\.[0-9]*","")
      
      delta_rt_data <- delta_rt_data2 %>% reshape2::melt(na.rm=T)
      
      tryCatch({
        
        delta_rt_data$variable<-as.character(delta_rt_data$variable)
        # delta_rt_data$variable<-as.numeric(as.POSIXct(delta_rt_data$variable, tz = "UTC")) * 1000
        
      },error=function(e){
        
        delta_rt_data$variable<<-as.character(delta_rt_data$Var2)
        # delta_rt_data$variable<<-as.numeric(as.POSIXct(delta_rt_data$Var2, tz = "UTC")) * 1000
        
      })
      
      delta_rt_data<-data_to_boxplot(delta_rt_data,value,variable,name="Delta.RT")
      
      g_delta_rt_time <- highchart() %>%
        hc_xAxis(type = "category") %>%
        # hc_xAxis(type = "datetime") %>%
        hc_add_series_list(delta_rt_data) %>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        # hc_navigator(enabled = TRUE) %>% # 启用 navigator
        # hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
        # hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
        hc_exporting(enabled = TRUE,
                     buttons = list(
                       contextButton = list(
                         menuItems = list('downloadPNG','downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen")
                       ))) # enable exporting option
      
      ## rt acc ----
      g_rt_acc_time <- highchart() %>%
        hc_xAxis(type="datetime") %>%
        hc_yAxis(type="linear",min=0) %>%
        hc_add_series(data = time_series_data, type = "line",hcaes(x = timestamp, y = Median.RT.Prediction.Acc),name="Median.RT.Prediction.Acc")%>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_navigator(enabled = TRUE) %>% # 启用 navigator
        hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
        hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
        hc_exporting(enabled = TRUE,
                     buttons = list(
                       contextButton = list(
                         menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen")
                       ))) # enable exporting option
      
      # MS ----
      ## ms1 mass acc ----
      g_ms1_acc_time <- highchart() %>%
        hc_xAxis(type="datetime") %>%
        hc_yAxis(type="linear",min=0) %>%
        hc_add_series(data = time_series_data, type = "line",hcaes(x = timestamp, y = Median.Mass.Acc.MS1),name="Median.Mass.Acc.MS1")%>%
        hc_add_series(data = time_series_data, type = "line",hcaes(x = timestamp, y = Median.Mass.Acc.MS1.Corrected),name="Median.Mass.Acc.MS1.Corrected")%>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_navigator(enabled = TRUE) %>% # 启用 navigator
        hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
        hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
        hc_exporting(enabled = TRUE,
                     buttons = list(
                       contextButton = list(
                         menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
      
      ## ms2 mass acc ----
      g_ms2_acc_time <- highchart() %>%
        hc_xAxis(type="datetime") %>%
        hc_yAxis(type="linear",min=0) %>%
        hc_add_series(data = time_series_data, type = "line",hcaes(x = timestamp, y = Median.Mass.Acc.MS2),name="Median.Mass.Acc.MS2")%>%
        hc_add_series(data = time_series_data, type = "line",hcaes(x = timestamp, y = Median.Mass.Acc.MS2.Corrected),name="Median.Mass.Acc.MS2.Corrected")%>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_navigator(enabled = TRUE) %>% # 启用 navigator
        hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
        hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
        hc_exporting(enabled = TRUE,
                     buttons = list(
                       contextButton = list(
                         menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
      
      ## ms1 intensity ----
      g_ms1_quan_time <- highchart() %>%
        hc_xAxis(type="datetime") %>%
        hc_yAxis(min=0) %>%
        hc_add_series(data = time_series_data, type = "line",hcaes(x = timestamp, y = log10(MS1.Signal)),name="Log.MS1.Signal")%>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_navigator(enabled = TRUE) %>% # 启用 navigator
        hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
        hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
        hc_exporting(enabled = TRUE,
                     buttons = list(
                       contextButton = list(
                         menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
      
      ## ms2 intensity ----
      g_ms2_quan_time <- highchart() %>%
        hc_xAxis(type="datetime") %>%
        hc_yAxis(min=0) %>%
        hc_add_series(data = time_series_data, type = "line",hcaes(x = timestamp, y = log10(MS2.Signal)),name="Log.MS2.Signal")%>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_navigator(enabled = TRUE) %>% # 启用 navigator
        hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
        hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
        hc_exporting(enabled = TRUE,
                     buttons = list(
                       contextButton = list(
                         menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
      
      # ID ----
      ## PG/Precursor identity ----
      g_exp_ident_time <- highchart() %>%
        hc_yAxis_multiples(
          list(min=0,top = "0%", height = "50%",lineWidth = 3,title = list(text = "ProteinGroups Identified"),plotLines = list(list(label=list(text = "90% of maximum"),value=max(time_series_data$Proteins.Identified)*0.9),list(label=list(text = "80% of maximum"),value=max(time_series_data$Proteins.Identified)*0.8))),
          list(min=0,top = "52%", height = "50%",lineWidth = 3,title = list(text = "Precursors Identified"),plotLines = list(list(label=list(text = "90% of maximum"),value=max(time_series_data$Precursors.Identified)*0.9),list(label=list(text = "80% of maximum"),value=max(time_series_data$Precursors.Identified)*0.8)),offset = 0,showFirstLabel = TRUE,showLastLabel = FALSE)) %>%
        hc_xAxis(type="datetime") %>%
        hc_add_series(data = time_series_data, type = "line",hcaes(x = timestamp, y = Precursors.Identified),name="PrecursorsIdentified",yAxis=1)%>%
        hc_add_series(data = time_series_data, type = "line",hcaes(x = timestamp, y = Proteins.Identified),name="ProteinGroupsIdentified",yAxis=0)%>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_navigator(enabled = TRUE) %>% # 启用 navigator
        hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
        hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
        hc_exporting(enabled = TRUE,
                     buttons = list(
                       contextButton = list(
                         menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
      
      ## missing cleavages ----
      g_cleavages_time <- highchart() %>%
        hc_xAxis(type="datetime") %>%
        hc_yAxis(type="linear",min=0) %>%
        hc_add_series(data = time_series_data,type = "line",hcaes(x = timestamp, y = Average.Missed.Tryptic.Cleavages),name="Average.Missed.Tryptic.Cleavages")%>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_navigator(enabled = TRUE) %>% # 启用 navigator
        hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
        hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
        hc_exporting(enabled = TRUE,
                     buttons = list(
                       contextButton = list(
                         menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
      
      ## data completeness ----
      if (length(unique(search_result$Time))>1) {
        
        complete_pg<-lapply((pg_matrix_index1+1):ncol(pg_matrix), function(x){
          
          pg_matrix[,c(1,x)]%>%na.omit()%>%.[["Protein.Group"]]
          
        })
        
        complete_pg<-data.frame(intersection=sapply(1:length(complete_pg), function(x){Reduce(intersect,complete_pg[1:x])%>%length}),
                                union=sapply(1:length(complete_pg), function(x){Reduce(union,complete_pg[1:x])%>%length}),
                                average=sapply(complete_pg, length),
                                timestamps=as.numeric(as.POSIXct(colnames(pg_matrix)[-c(1:(pg_matrix_index1))], tz = "UTC")) * 1000)
        
        complete_pr<-lapply((pr_matrix_index1+1):ncol(pr_matrix), function(x){
          
          pr_matrix[,c(pr_matrix_index1,x)]%>%na.omit()%>%.[["Precursor.Id"]]
          
        })
        
        complete_pr<-data.frame(intersection=sapply(1:length(complete_pr), function(x){Reduce(intersect,complete_pr[1:x])%>%length}),
                                union=sapply(1:length(complete_pr), function(x){Reduce(union,complete_pr[1:x])%>%length}),
                                average=sapply(complete_pr, length),
                                timestamps=as.numeric(as.POSIXct(colnames(pr_matrix)[-c(1:pr_matrix_index1)], tz = "UTC")) * 1000)
        
        g_data_complete_time <- highchart()%>%
          hc_yAxis_multiples(
            list(top = "0%", height = "50%",lineWidth = 3,title = list(text = "Protein.Group"),plotLines = list(list(value=complete_pg$average%>%mean,dashStyle="ShortDash",color="red"))),
            list(top = "52%", height = "50%",lineWidth = 3,title = list(text = "Precursor.Id"),plotLines = list(list(value=complete_pr$average%>%mean,dashStyle="ShortDash",color="red")),offset = 0,showFirstLabel = TRUE,showLastLabel = FALSE)) %>%
          hc_xAxis(type="datetime") %>%
          hc_add_series(data = complete_pg,type = "column",name="Protein group full profile",yAxis=0,hcaes(x=timestamps,y=intersection))%>%
          hc_add_series(data = complete_pg,type = "column",name="Protein group sparse profile",yAxis=0,hcaes(x=timestamps,y=union))%>%
          hc_add_series(data = complete_pr,type = "column",name="Precursor full profile",yAxis=1,hcaes(x=timestamps,y=intersection))%>%
          hc_add_series(data = complete_pr,type = "column",name="Precursor sparse profile",yAxis=1,hcaes(x=timestamps,y=union))%>%
          hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
          hc_navigator(enabled = TRUE) %>% # 启用 navigator
          hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
          hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
          hc_subtitle(text = paste("Protein.Group/Precursor.Id Data completeness:",sprintf("%.2f",complete_pg$average%>%mean*100/complete_pg$union[nrow(complete_pg)]),"%/",sprintf("%.2f",complete_pr$average%>%mean*100/complete_pr$union[nrow(complete_pr)]),"%"),align = "center",style = list(color = "#2b908f", fontWeight = "bold"))%>%
          hc_exporting(enabled = TRUE,buttons = list(contextButton = list(menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
        
      }else{
        
        g_data_complete_time <- NULL
        
      }
      
      # quant ----
      fntltp <- JS("function(){
  return this.series.xAxis.categories[this.point.x] + ' ' +  this.series.yAxis.categories[this.point.y] + ': ' +
  Highcharts.numberFormat(this.point.value, 2);
}")
      
      fntltp2 <- JS("function(){
  return 'Sample: ' + this.point.name + '<br/>' + Highcharts.numberFormat(this.point.y, 0) + '<br/>' + this.series.name + '<br/>';
}")
      
      ## heatmap ----
      if (length(unique(search_result$Time))<=large.scale.value & length(unique(search_result$Time))>1) {
        
        PG_heatmap_data<-dplyr::distinct(search_result,Time,Protein.Group,PG.Quantity)
        
        PG_heatmap_data<-PG_heatmap_data %>%
          dplyr::group_by(Protein.Group) %>% dplyr::summarise(median_quant = median(PG.Quantity)) %>%
          dplyr::left_join(PG_heatmap_data,.,by='Protein.Group') %>% dplyr::arrange(desc(median_quant))
        
        PG_heatmap_data$Protein.Group<-factor(PG_heatmap_data$Protein.Group,levels = rev(unique(PG_heatmap_data$Protein.Group)))
        
        PG_heatmap_data<-PG_heatmap_data[,-4]
        
        PG_heatmap_data$Time<-as.character(PG_heatmap_data$Time)%>%str_replace("\\.[0-9]*","")
        
        pg_miss<-100*(nrow(pg_matrix)-complete_pg$average)/nrow(pg_matrix)
        
        colnames(PG_heatmap_data)[which(colnames(PG_heatmap_data)=="Protein.Group")]<-"ProteinGroup"
        
        PG_heatmap_data$ProteinGroup <- as.character(PG_heatmap_data$ProteinGroup)
        
        g_heatmap_time <- hchart(PG_heatmap_data, "heatmap", hcaes(x = Time,y = ProteinGroup, value = log10(PG.Quantity)),name="PG.Quantity",yAxis=1,tooltip = list(pointFormat = "<b>{point.Time} {point.ProteinGroup} {point.value:,.2f}</b>")) %>%
          hc_colorAxis(stops = color_stops(10, viridisLite::inferno(10, direction = -1))) %>%
          hc_yAxis_multiples(
            list(top = "0%", height = "20%",lineWidth = 3,title = list(text = "Missing value percentage"),type="linear"),
            list(top = "22%", height = "78%",lineWidth = 3,title = list(text = "Protein.Group"),type="category",categories=unique(PG_heatmap_data$ProteinGroup),labels = list(enabled=F),showFirstLabel = TRUE,showLastLabel = FALSE,offset = 0)) %>%
          hc_add_series(data = pg_miss,type = "column",name="Missing value percentage",yAxis=0,color="steelblue",colorAxis=1,tooltip = list(pointFormat = "<b>{series.name}: {point.y:,.0f}%</b>"))%>%
          hc_xAxis(type = "category")%>%
          hc_legend(layout = "horizontal",verticalAlign = "top",align = "left",valueDecimals = 0)
        
      }else{
        
        PG_heatmap_data<-distinct(search_result,Time,Protein.Group,PG.Quantity)
        
        PG_heatmap_data$PG.Quantity[which(PG_heatmap_data$PG.Quantity=="NaN")]<-0
        
        PG_heatmap_data2<-dplyr::mutate(PG_heatmap_data,Log10.PG.Quantity.level=round(log10(PG.Quantity+1),digits = 0))
        
        PG_heatmap_data3<-left_join(PG_heatmap_data2%>%dplyr::group_by(Time,Log10.PG.Quantity.level)%>%dplyr::count(Log10.PG.Quantity.level),
                                    PG_heatmap_data2%>%group_by(Time)%>%summarise(Missing.value=100*(length(unique(PG_heatmap_data2$Protein.Group))-length(unique(Protein.Group)))/length(unique(PG_heatmap_data2$Protein.Group))),
                                    by="Time")
        
        PG_heatmap_data3$timestamp <- as.numeric(as.POSIXct(PG_heatmap_data3$Time, tz = "UTC")) * 1000
        
        g_heatmap_time <- hchart(PG_heatmap_data3, "scatter", hcaes(x = timestamp, y = n, group = paste("Log10 PG.Quantity level:",Log10.PG.Quantity.level)),yAxis=1) %>%
          hc_yAxis_multiples(
            list(top = "0%", height = "20%",lineWidth = 3,title = list(text = "Missing value percentage"),max=100),
            list(top = "22%", height = "78%",lineWidth = 3,title = list(text = "ProteinGroup frequence"),showFirstLabel = TRUE,showLastLabel = FALSE,offset = 0)) %>%
          hc_add_series(data = dplyr::distinct(PG_heatmap_data3,timestamp,Missing.value), hcaes(x = timestamp, y = Missing.value),type = "column", name="Missing value percentage",yAxis=0,color="steelblue",colorAxis=1,tooltip = list(pointFormat = "<b>{series.name}: {point.y:,.0f}%</b>"))%>%
          hc_xAxis(type = "datetime")%>%
          hc_tooltip(formatter = fntltp2) %>%
          hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
          hc_navigator(enabled = TRUE) %>% # 启用 navigator
          hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
          hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
          hc_exporting(enabled = TRUE,buttons = list(contextButton = list(menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
        
      }
      
      ## normalization ----
      quant_nor_data<-rbind(data.frame(dplyr::distinct(search_result,Time,name1=Precursor.Id, Quantity=Precursor.Quantity),type="Precursor.Quantity"),
                            data.frame(dplyr::distinct(search_result,Time,name1=Precursor.Id, Quantity=Precursor.Normalised),type="Precursor.Normalised.Quantity"))
      
      quant_nor_data <- data_to_boxplot(quant_nor_data, Quantity, Time, type, name = c("Precursor.Quantity","Precursor.Normalised.Quantity"))
      
      g_nor_quant_time<-highchart() %>%
        hc_xAxis(type = "category") %>%
        hc_yAxis(title = list(text = "Quantity")) %>%
        hc_add_series_list(quant_nor_data)%>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_exporting(
          enabled = TRUE,
          buttons = list(
            contextButton = list(
              menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
      
      ## Precursor/PG CV ----
      quant.CV1 <- search_result %>% dplyr::group_by(type=Protein.Group)%>%dplyr::summarize(CV=sd(PG.Quantity,na.rm = T)/mean(PG.Quantity,na.rm = T))
      
      quant.CV1$type1<-"PG.Quantity.CV"
      
      quant.CV2 <- search_result %>% dplyr::group_by(type=Protein.Group)%>%dplyr::summarize(CV=sd(Ms1.Normalised,na.rm = T)/mean(Ms1.Normalised,na.rm = T))
      
      quant.CV2$type1<-"Ms1.Normalised.Quantity.CV"
      
      quant.CV3 <- search_result %>% dplyr::group_by(type=Precursor.Id)%>%dplyr::summarize(CV=sd(Precursor.Quantity,na.rm = T)/mean(Precursor.Quantity,na.rm = T))
      
      quant.CV3$type1<-"Precursor.Quantity.CV"
      
      quant.CV4 <- search_result %>% dplyr::group_by(type=Precursor.Id)%>%dplyr::summarize(CV=sd(Precursor.Normalised,na.rm = T)/mean(Precursor.Normalised,na.rm = T))
      
      quant.CV4$type1<-"Precursor.Normalised.Quantity.CV"
      
      quant.CV<-rbind(quant.CV1,quant.CV2,quant.CV3,quant.CV4)
      
      quant.CV <- data_to_boxplot(quant.CV, CV, type1,name="CV")
      
      g_quant_cv_time<-highchart() %>%
        # hc_exporting()%>%
        hc_xAxis(type = "category") %>%
        hc_add_series_list(quant.CV)%>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_exporting(
          enabled = TRUE,
          buttons = list(
            contextButton = list(
              menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen")
            ))
        ) # enable exporting option
      
      ## PG/Precursor correlation ----
      cor_data<-dplyr::distinct(search_result,Time,Protein.Group,PG.Quantity)%>%
        reshape2::dcast(Protein.Group~Time,value.var = "PG.Quantity")%>%
        tibble::remove_rownames()%>%tibble::column_to_rownames(.,"Protein.Group")
      
      cor_data[is.na(cor_data)]<-0
      
      cor_data<-cor(cor_data)%>%reshape2::melt()
      
      cor_data[,1:2] <- lapply(cor_data[,1:2], function(x) {
        x_char <- as.character(x)
        stringr::str_replace(x_char, "\\.\\d*", "")  # 移除小数点及后续数字
      })
      
      cor_data2<-dplyr::distinct(search_result,Time,Precursor.Id,Precursor.Quantity)%>%
        reshape2::dcast(Precursor.Id~Time,value.var = "Precursor.Quantity")%>%
        tibble::remove_rownames()%>%tibble::column_to_rownames(.,"Precursor.Id")
      
      cor_data2[is.na(cor_data2)]<-0
      
      cor_data2<-cor(cor_data2)%>%reshape2::melt()
      
      cor_data2[,1:2] <- lapply(cor_data2[,1:2], function(x) {
        x_char <- as.character(x)
        stringr::str_replace(x_char, "\\.\\d*", "")  # 移除小数点及后续数字
      })
      
      n <- 5
      
      stops <- data.frame(
        q = 0:n / n,
        c = c("#440154", "#414487", "#2A788E", "#22A884", "#7AD151", "#FDE725"),
        stringsAsFactors = FALSE
      )
      
      stops <- list_parse2(stops)
      
      g_quant_cor_time<-{
        
        highchart() %>%
          # hc_title(text = "组合图示例一", align="center") %>%
          hc_yAxis_multiples(
            #创建第一个y轴
            list(
              #控制图与上面单元间距
              top = "0%",
              #控制图的高度
              height = "50%",
              categories=unique(cor_data$Var2),
              #y轴的线宽
              lineWidth = 3,
              title = list(text = "ProteinGroup Sample Correlation")),
            #创建第二个y轴
            list(
              #第一个y轴的高度是30%，设置top = "32%"，两张图留出2%的间距
              top = "52%",
              #控制图的高度
              height = "50%",
              categories=unique(cor_data2$Var2),
              #轴与图的间距，一般设置为0
              offset = 0,
              #y轴的线宽
              lineWidth = 3,
              title = list(text = "Precursor Sample Correlation"),
              #是否显示轴的开始值
              showFirstLabel = TRUE,
              #是否显示轴的结束值
              showLastLabel = FALSE)
          ) %>%
          hc_xAxis(title = list(text = "Time"),categories=unique(cor_data$Var2)) %>%
          hc_add_series(data = cor_data,
                        type="heatmap",
                        #指定数据显示的坐标轴，0 为第一个坐标轴
                        hcaes(x = Var1, y = Var2, value = value),name="PG.Quantity.Cor",
                        yAxis = 0) %>%
          
          hc_add_series(data = cor_data2,
                        type="heatmap",
                        #指定数据显示的坐标轴，0 为第一个坐标轴
                        hcaes(x = Var1, y = Var2, value = value), name="Precursor.Quantity.Cor",
                        yAxis = 1)%>%
          hc_colorAxis(stops = stops)%>%
          hc_tooltip( formatter = fntltp) %>%
          hc_exporting(
            enabled = TRUE,
            buttons = list(
              contextButton = list(
                menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart")
              ))
          ) # enable exporting option
        
      }
      
      # url ----
      updateProgressBar(
        session = session,
        id = "auto_qc_info",  # 与 progressBar 中的 id 对应
        value = 50,
        title = "新质控结果生成中..."
      )
      
      time_plot_name<-c("tic_ms1","tic_ms2","rt","fwhm","dppp","rt_sd","rt_acc","delta_rt","ms1_acc","ms2_acc","ms1_quan","ms2_quan","exp_ident","cleavages","data_complete","heatmap","nor_quant","quant_cv","quant_cor")
      
      # dir.create(paste0(output_dir2,"/plot"),showWarnings = F)
      # 
      # for (i in time_plot_name) {
      #   
      #   tryCatch({
      #     
      #     htmlwidgets::saveWidget(widget = get(paste0('g_',i,'_time')), file = paste0(output_dir2,"/plot/",i,".html"))
      #     
      #     webshot::webshot(url = paste0(output_dir2,"/plot/",i,".html"), 
      #                      file = c(paste0(output_dir2,"/plot/",i,".png"),
      #                               paste0(output_dir2,"/plot/",i,".pdf")),
      #                      delay = 1)
      #     
      #   },error=function(e){""})
      #   
      # }
      
      hc_plot_data<-data.frame(hc=paste0("g_",time_plot_name,'_time'),
                               name=c("MS1 TIC","MS2 TIC","RT Distribution","FWHM Distribution","Data points per peak","RT SD Distribution","RT Accuracy","Delta RT Distribution","MS1 Mass Accrarcy","MS2 Mass Accrarcy","MS1 Quantity","MS2 Quantity","Experiment Identification Frequence","Missed Cleavages","Data Completeness","Heatmap","Normalized Quantity Distribution","Quantity CV","Correlation"),
                               type=c(rep("LC",8),rep("MS",4),rep("ID",3),rep("Quantity",4)),
                               explain=c("Total Ion Current. Sum of all ion current intensities in RT. Different runs are shown in different colors, and the panel shows the intensity of the MS1 scans on a log10 scale across runs.",
                                         "Total Ion Current. Sum of all ion current intensities in RT. Different runs are shown in different colors, and the panel shows the intensity of the MS2 scans on a log10 scale across runs.",
                                         "This figure provides all identified precursors distributed over the total retention time. This point shows the number of detectable precursors in each RT interval. Different runs are shown in different colors.",
                                         "The FWHM is the width of a peak at half height. The FWHM plot represents the full width at half maximum of the MS2 fragment ion intensities (summed up for each precursor peptide). The FWHM is inversely proportional to the peak capacity of a peptide. (The recommended threshold: 0.2-0.3 min；Excellent: 0.05-0.2 min)",
                                         "This figure show the MS1/MS2 scans taken per precursor peak. (The recommended threshold: 5-10)",
                                         "The standard deviation distribution of retention time. The Apex RT/iRT values of all identified peptides across runs were selected to calculate the retention time deviation of the same peptide in all samples. (The recommended threshold: <2；Excellent: < 0.2)",
                                         "RT accuracy is is the difference between a peptide theoretical and empirical RT. The bigger the RT accuracy, the further away the empirical from the theoretical RT is. (The recommended threshold: ±2 min；Excellent: ±0.5 min)",
                                         "This figure show delta rt of points compared with the first point.",
                                         "The median of mass accuracy before and after Corrected. These plots display the mass accuracy for all identified peptides at the precursor (MS1) level. The mass accuracy is calculated by dividing the (observed m/z-theoretical m/z) by theoretical m/z (in ppm). (The recommended threshold: <5 ppm).",
                                         "The median of mass accuracy before and after Corrected. These plots display the mass accuracy for all identified peptides at the fragments (MS2) level. The mass accuracy is calculated by dividing the (observed m/z-theoretical m/z) by theoretical m/z (in ppm). (The recommended threshold: <10 ppm)",
                                         "Total of MS1 ion response. Sum of all MS1 ion intensities.",
                                         "Total of MS2 ion response. Sum of all MS2 ion intensities.",
                                         "The figure above shows the number of protein groups and precursors in each sample.",
                                         "The figure above shows the missed (≥1 sites) cleavage percentage in each sample. (The recommended threshold: <20%；Excellent: < 10%)",
                                         "The figure above shows data complete of protein groups and precursors(Data completeness=Average/Sparse*100%).Red dashed line represent average profiles.",
                                         ifelse(length(unique(PG_heatmap_data$Time))<=large.scale.value,
                                                "Heatmap of protein groups. The color represents protein abundance (log10-transformed).",
                                                "In the upper panel, the abscissa show the runs in this experiment, and the ordinate show the proportion of missing values in each run. Generally, data imputation will not be performed in the first step of DIA data analysis, so the proportion of the missing value may be relatively high, and the results mainly depends on the sample type or the stability of the sample preparation and data acquisition process. In the lower panel,the color of the dots in the graph represents the different levels of protein abundance (level 0-level n). The hierarchical division refers to the logarithmic (log10) value of protein quantitative abundance. The higher the level, the higher the protein quantitative abundance. The ordinate is the number of proteins in the hierarchy of different protein quantitative abundances in the sample."),
                                         "The figure shows details about the normalization status of experiment. Precursor.Quantity shows boxplots of precursor quantities before normalization for each run. The Precursor.Normalized.Quantity shows boxplots of the same precursor quantities after normalization. (The recommended threshold: Absolute of deltaLog10Quantity < 0.5；Excellent: < 0.3)",
                                         "This plot shows the distribution of CVs for the experiment. This plot shows the CVs for precursor and protein group quantities before and after normalized. (The recommended threshold for technical replicates of the same sample : <15%；Excellent: < 10%)",
                                         "The sample correlation matrix shows correlation of precursor/protein group quantities between all samples. A high correlation between technical replicates of the same sample is to be expected. (The recommended threshold for technical replicates of the same sample : >0.9；Excellent: >0.95)"),
                               stringsAsFactors = F)
      
      hc_plot_type<-c("LC","MS","ID","Quantity")
      
      updateProgressBar(
        session = session,
        id = "auto_qc_info",  # 与 progressBar 中的 id 对应
        value = 70,
        title = "新质控结果生成中..."
      )
      
      rmarkdown::render(input = paste0(site.position, "/etc/dep/report_templete/quant/time_series_qc_report2.Rmd"), output_file = paste0(output_dir2,'/qc_report.html'))
      
      updateProgressBar(
        session = session,
        id = "auto_qc_info",  # 与 progressBar 中的 id 对应
        value = 90,
        title = "新质控结果生成中..."
      )
      
      auto_qc_report_file <- paste0(auto_qc_dir,"/",input$smst1,"/",input$sqct1,"/qc_report.html")
      auto_qc_report_zip <- str_replace(auto_qc_report_file,"qc_report.html","qc_result.zip")
      
      system(paste0("cp -rf '",auto_qc_report_file,"' ",paste0("./www/report_tmp.html")))
      
      output$auto_qc_report_o<-renderUI({
        fluidPage(
          tags$head(
            tags$script(HTML("
      $(document).ready(function() {
        function resizeIframe() {
          $('#reportframe').height($(window).height());
        }
        $(window).resize(function() {
          resizeIframe();
        });
        resizeIframe();
      });
    "))),
          br(),
          fluidRow(downloadButton("ts_qc_report_download", "Result Download")),
          br(),
          fluidRow(
            tags$iframe(
              id = 'reportframe',
              seamless = 'seamless',
              width = '100%',
              # height= '3000px',
              scrolling = 'yes',
              frameborder = '0',
              framespacing = '0',
              src = 'report_tmp.html')
          )
        )
      })
      
      output$ts_qc_report_download <- downloadHandler(
        filename = function() {paste("auto_qc_",format(Sys.time(),"%Y%m%d%H%M"), ".zip", sep="")},
        content = function(file) {file.copy(auto_qc_report_zip, file)}
      )
      
      updateProgressBar(
        session = session,
        id = "auto_qc_info",  # 与 progressBar 中的 id 对应
        value = 100,
        title = "新质控结果完成..."
      )
      
      shinybusy::remove_modal_spinner()
      
    }
    
  }else{
    
    shinyalert::shinyalert(
      title = "Important message",
      text=paste0("请选择日期！"),
      type="warning",
      showCancelButton = T
    )
    
  }
  
})

observeEvent(input$auto_qc_selectBtn2, {
  
  selected_rows <- input[["auto_qc_info_rows_selected"]]
  
  if (!is.null(selected_rows)) {
    
    if (input$auto_qc_selectBtn2){
      
      shinybusy::show_modal_spinner(
        spin = "cube-grid",
        color = "lightblue",
        text = "Please wait..."
      )
      
      updateProgressBar(
        session = session,
        id = "auto_qc_info",
        value = 10,
        title = "开始筛选数据..."
      )
      
      selected_sample <- rv$time_series_data$Time[selected_rows]
      
      rv$time_series_data <- rv$time_series_data[selected_rows,]
      
      index1 <- paste0(selected_sample, collapse = "|")
      # index2 <- as.Date(selected_sample%>%str_extract_all(.,pattern = "20[0-9]{6}")%>%unlist()%>%str_replace_all("(/|\\\\)",""),"%Y%m%d")%>%as.character()%>%paste0(collapse = "|")
      
      output_dir <- paste0(auto_qc_dir,"/",input$smst1,"/",input$sqct1,"/diann_result")
      output_dir2 <- paste0(auto_qc_dir,"/",input$smst1,"/",input$sqct1)
      
      load(paste0(output_dir,"/test2.rda"))
      
      if (length(grep(pattern = index1, search_result$Time))>0) {
        
        search_result <- search_result[grep(pattern = index1, search_result$Time),]
        
      }
      
      if (length(grep(pattern = index1, time_series_data$Time))>0) {
        
        time_series_data <- time_series_data[grep(pattern = index1, time_series_data$Time),]
        
      }
      
      pg_matrix_index1 <- 6
      
      if (length(grep(pattern = index1, colnames(pg_matrix)))>0) {
        
        pg_matrix <- pg_matrix[, c(1:pg_matrix_index1, grep(pattern = index1, colnames(pg_matrix)))]
        
      }
      
      pr_matrix_index1 <- 10
      
      if (length(grep(pattern = index1, colnames(pr_matrix)))>0) {
        
        pr_matrix <- pr_matrix[, c(1:pr_matrix_index1, grep(pattern = index1, colnames(pr_matrix)))]
        
      }
      
      updateProgressBar(
        session = session,
        id = "auto_qc_info",  # 与 progressBar 中的 id 对应
        value = 20,
        title = "开始保存筛选后的数据..."
      )
      
      save(list = c("search_result","time_series_data","pg_matrix","pr_matrix"), file = paste0(output_dir,"/test_filter.rda"))
      
      updateProgressBar(
        session = session,
        id = "auto_qc_info",  # 与 progressBar 中的 id 对应
        value = 30,
        title = "新质控结果生成中..."
      )
      
      # search_result[["Time"]]<-as.Date(search_result$File.Name%>%str_extract_all(.,pattern = "20[0-9]{6}")%>%unlist()%>%str_replace_all("(/|\\\\)",""),"%Y%m%d")
      # search_result<-search_result%>%dplyr::arrange(Time)
      # search_result$timestamp <- as.numeric(as.POSIXct(search_result$Time, tz = "UTC")) * 1000
      # if (length(which(is.na(search_result[["Protein.Group"]])))>0) {
      #   search_result <- search_result[-which(is.na(search_result[["Protein.Group"]])),]
      # }
      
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
      
      # LC ----
      ## TIC ----
      QC.RT<-dplyr::mutate(search_result,RT.bin=round(RT,digits = 0))
      
      QC.RT2<-QC.RT%>%dplyr::group_by(Time, RT.bin)%>%dplyr::summarize(Quantity.sum=sum(Ms1.Area))
      
      QC.RT2$type1<-"MS1"
      
      QC.RT2$Time <- as.character(QC.RT2$Time)%>%str_replace("\\.[0-9]*","")
      
      for (i in unique(QC.RT2$Time)) {
        
        for (k in 0:3) {
          
          if (length(QC.RT2$Quantity.sum[which(QC.RT2$Time==i&QC.RT2$RT.bin==k)])==0) {
            
            QC.RT2 <- add_row(QC.RT2%>%as.data.frame(),data.frame(Time=i,RT.bin=k,Quantity.sum=1,type1="MS1"))
            
          }
          
        }
        
      }
      
      QC.RT3<-QC.RT%>%dplyr::group_by(Time, RT.bin)%>%dplyr::summarize(Quantity.sum=sum(Precursor.Quantity))
      
      QC.RT3$type1<-"MS2"
      
      QC.RT3$Time <- as.character(QC.RT3$Time)%>%str_replace("\\.[0-9]*","")
      
      for (i in unique(QC.RT3$Time)) {
        
        for (k in 0:3) {
          
          if (length(QC.RT3$Quantity.sum[which(QC.RT3$Time==i&QC.RT3$RT.bin==k)])==0) {
            
            QC.RT3 <- add_row(QC.RT3%>%as.data.frame(),data.frame(Time=i,RT.bin=k,Quantity.sum=1,type1="MS2"))
            
          }
          
        }
        
      }
      
      QC.TIC<-rbind(QC.RT2%>%dplyr::arrange(Time,RT.bin),QC.RT3%>%dplyr::arrange(Time,RT.bin))
      
      g_tic_ms1_time <- {
        
        highchart() %>% 
          hc_add_yAxis(lineWidth = 3,title = list(text = "Log10 MS1 Intensity"))%>%
          hc_xAxis(title = list(text = "Retention Time (min)")) %>%
          hc_add_series(data = QC.TIC[which(QC.TIC$type1=="MS1"),],type="spline",hcaes(x = RT.bin, y = log10(Quantity.sum), group = Time)) %>%
          hc_tooltip(split=T,valueDecimals=3)%>%
          hc_plotOptions(series = list(marker = list(symbol = "circle")))%>%
          hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
          hc_exporting(enabled = TRUE,buttons = list( contextButton = list(menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
        
      }
      
      g_tic_ms2_time <- {
        
        highchart() %>% 
          hc_add_yAxis(lineWidth = 3,title = list(text = "Log10 MS2 Intensity"))%>%
          hc_xAxis(title = list(text = "Retention Time (min)")) %>%
          hc_add_series(data = QC.TIC[which(QC.TIC$type1=="MS2"),],type="spline",hcaes(x = RT.bin, y = log10(Quantity.sum), group = Time)) %>%
          hc_tooltip(split=T,valueDecimals=3)%>%
          hc_plotOptions(series = list(marker = list(symbol = "circle")))%>%
          hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
          hc_exporting(enabled = TRUE,buttons = list( contextButton = list(menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
        
      }
      
      ## ID RT Distribution ----
      QC.RT<-dplyr::mutate(search_result,RT.bin=round(RT/5,digits = 0)*5)
      
      QC.RT2<-QC.RT%>%dplyr::group_by(Time,RT.bin)%>%dplyr::count(RT.bin)
      
      QC.RT2$type1<-"Precursor"
      
      QC.RT2$Time <- as.character(QC.RT2$Time)%>%str_replace("\\.[0-9]*","")
      
      for (i in unique(QC.RT2$Time)) {
        
        if (length(QC.RT2$n[which(QC.RT2$Time==i&QC.RT2$RT.bin==0)])==0) {
          
          QC.RT2 <- add_row(QC.RT2%>%as.data.frame(),data.frame(Time=i,RT.bin=0,n=0,type1="Precursor"))
          
        }
        
      }
      
      QC.RT2 <- dplyr::arrange(QC.RT2, Time, RT.bin)
      
      plotline1 <- list(
        label=list(text = "90% of maximum"),
        value=max(QC.RT2$n)*0.9
      )
      
      plotline2 <- list(
        label=list(text = "80% of maximum"),
        value=max(QC.RT2$n)*0.8
      )
      
      g_rt_time<-{
        
        highchart() %>% 
          hc_yAxis(lineWidth = 3,
                   title = list(text = "Precursor Frequence"),
                   plotLines = list(plotline1,plotline2)) %>%
          hc_xAxis(title = list(text = "Retention Time (min)")) %>%
          hc_add_series(data = QC.RT2,
                        type = "spline",
                        hcaes(x = RT.bin, y = n, group = Time))%>%
          hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
          hc_exporting(enabled = TRUE,
                       buttons = list(
                         contextButton = list(
                           menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen")
                         ))) # enable exporting option
        
      }
      
      ## FWHM RT ----
      g_fwhm_time <- highchart() %>%
        hc_xAxis(type="datetime") %>%
        hc_yAxis_multiples(
          list(type="linear",title = list(text = "FWHM.Scans"),min=0),
          list(type="linear",title = list(text = "FWHM.RT(s)"), opposite=T,min=0))%>%
        hc_add_series(data = time_series_data, type = "line", 
                      hcaes(x = timestamp, y = FWHM.Scans), 
                      name = "FWHM.Scans", yAxis = 0) %>%
        hc_add_series(data = time_series_data, type = "line", 
                      hcaes(x = timestamp, y = FWHM.RT*60), 
                      name = "FWHM.RT(s)", yAxis = 1) %>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_navigator(enabled = TRUE) %>% # 启用 navigator
        hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
        hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
        hc_exporting(enabled = TRUE,buttons = list(contextButton = list(menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
      
      ## Data points per peak ----
      g_dppp_time <- highchart() %>%
        hc_xAxis(type="datetime") %>%
        hc_yAxis(type="linear",min=0) %>%
        hc_add_series(data = time_series_data, type = "line",hcaes(x = timestamp, y = FWHM.Scans*2),name="Data points per peak")%>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_navigator(enabled = TRUE) %>% # 启用 navigator
        hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
        hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
        hc_exporting(enabled = TRUE,
                     buttons = list(
                       contextButton = list(
                         menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen")
                       ))) # enable exporting option
      
      ## RT SD ----
      QC.RT.SD1 <- search_result %>% dplyr::group_by(Precursor.Id)%>%dplyr::summarize(RT.SD=sd(RT,na.rm = T))
      
      QC.RT.SD1$type1<-"RT.SD"
      
      QC.RT.SD2 <- search_result %>% dplyr::group_by(Precursor.Id)%>%dplyr::summarize(RT.SD=sd(iRT,na.rm = T))
      
      QC.RT.SD2$type1<-"iRT.SD"
      
      QC.RT.SD<-rbind(QC.RT.SD1,QC.RT.SD2)
      
      QC.RT.SD <- data_to_boxplot(QC.RT.SD, RT.SD, type1, name="RT.SD")
      
      g_rt_sd_time <- highchart() %>%
        hc_xAxis(type = "category") %>%
        hc_add_series_list(QC.RT.SD)%>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_exporting(enabled = TRUE,
                     buttons = list(
                       contextButton = list(
                         menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen")
                       ))) # enable exporting option
      
      ## delta rt distribution ----
      # delta_rt_data<-spread(distinct(search_result[c('Precursor.Id','timestamp','RT')],Precursor.Id,timestamp,.keep_all = T),timestamp, RT)
      delta_rt_data<-spread(distinct(search_result[c('Precursor.Id','Time','RT')],Precursor.Id,Time,.keep_all = T),Time, RT)
      # delta_rt_data<-reshape2::dcast(search_result[c('Precursor.Id','Time','RT')],Precursor.Id~Time, value.var="RT")
      
      delta_rt_data2<-lapply(2:ncol(delta_rt_data), function(x){
        
        delta_rt_data[,x]-delta_rt_data[,2]
        
      })%>%do.call(base::cbind,.)
      
      colnames(delta_rt_data2) <- colnames(delta_rt_data[,-1])%>%str_replace("\\.[0-9]*","")
      
      delta_rt_data <- delta_rt_data2 %>% reshape2::melt(na.rm=T)
      
      tryCatch({
        
        delta_rt_data$variable<-as.character(delta_rt_data$variable)
        # delta_rt_data$variable<-as.numeric(as.POSIXct(delta_rt_data$variable, tz = "UTC")) * 1000
        
      },error=function(e){
        
        delta_rt_data$variable<<-as.character(delta_rt_data$Var2)
        # delta_rt_data$variable<<-as.numeric(as.POSIXct(delta_rt_data$Var2, tz = "UTC")) * 1000
        
      })
      
      delta_rt_data<-data_to_boxplot(delta_rt_data,value,variable,name="Delta.RT")
      
      g_delta_rt_time <- highchart() %>%
        hc_xAxis(type = "category") %>%
        # hc_xAxis(type = "datetime") %>%
        hc_add_series_list(delta_rt_data) %>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        # hc_navigator(enabled = TRUE) %>% # 启用 navigator
        # hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
        # hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
        hc_exporting(enabled = TRUE,
                     buttons = list(
                       contextButton = list(
                         menuItems = list('downloadPNG','downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen")
                       ))) # enable exporting option
      
      ## rt acc ----
      g_rt_acc_time <- highchart() %>%
        hc_xAxis(type="datetime") %>%
        hc_yAxis(type="linear",min=0) %>%
        hc_add_series(data = time_series_data, type = "line",hcaes(x = timestamp, y = Median.RT.Prediction.Acc),name="Median.RT.Prediction.Acc")%>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_navigator(enabled = TRUE) %>% # 启用 navigator
        hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
        hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
        hc_exporting(enabled = TRUE,
                     buttons = list(
                       contextButton = list(
                         menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen")
                       ))) # enable exporting option
      
      # MS ----
      ## ms1 mass acc ----
      g_ms1_acc_time <- highchart() %>%
        hc_xAxis(type="datetime") %>%
        hc_yAxis(type="linear",min=0) %>%
        hc_add_series(data = time_series_data, type = "line",hcaes(x = timestamp, y = Median.Mass.Acc.MS1),name="Median.Mass.Acc.MS1")%>%
        hc_add_series(data = time_series_data, type = "line",hcaes(x = timestamp, y = Median.Mass.Acc.MS1.Corrected),name="Median.Mass.Acc.MS1.Corrected")%>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_navigator(enabled = TRUE) %>% # 启用 navigator
        hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
        hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
        hc_exporting(enabled = TRUE,
                     buttons = list(
                       contextButton = list(
                         menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
      
      ## ms2 mass acc ----
      g_ms2_acc_time <- highchart() %>%
        hc_xAxis(type="datetime") %>%
        hc_yAxis(type="linear",min=0) %>%
        hc_add_series(data = time_series_data, type = "line",hcaes(x = timestamp, y = Median.Mass.Acc.MS2),name="Median.Mass.Acc.MS2")%>%
        hc_add_series(data = time_series_data, type = "line",hcaes(x = timestamp, y = Median.Mass.Acc.MS2.Corrected),name="Median.Mass.Acc.MS2.Corrected")%>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_navigator(enabled = TRUE) %>% # 启用 navigator
        hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
        hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
        hc_exporting(enabled = TRUE,
                     buttons = list(
                       contextButton = list(
                         menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
      
      ## ms1 intensity ----
      g_ms1_quan_time <- highchart() %>%
        hc_xAxis(type="datetime") %>%
        hc_yAxis(min=0) %>%
        hc_add_series(data = time_series_data, type = "line",hcaes(x = timestamp, y = log10(MS1.Signal)),name="Log.MS1.Signal")%>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_navigator(enabled = TRUE) %>% # 启用 navigator
        hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
        hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
        hc_exporting(enabled = TRUE,
                     buttons = list(
                       contextButton = list(
                         menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
      
      ## ms2 intensity ----
      g_ms2_quan_time <- highchart() %>%
        hc_xAxis(type="datetime") %>%
        hc_yAxis(min=0) %>%
        hc_add_series(data = time_series_data, type = "line",hcaes(x = timestamp, y = log10(MS2.Signal)),name="Log.MS2.Signal")%>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_navigator(enabled = TRUE) %>% # 启用 navigator
        hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
        hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
        hc_exporting(enabled = TRUE,
                     buttons = list(
                       contextButton = list(
                         menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
      
      # ID ----
      ## PG/Precursor identity ----
      g_exp_ident_time <- highchart() %>%
        hc_yAxis_multiples(
          list(min=0,top = "0%", height = "50%",lineWidth = 3,title = list(text = "ProteinGroups Identified"),plotLines = list(list(label=list(text = "90% of maximum"),value=max(time_series_data$Proteins.Identified)*0.9),list(label=list(text = "80% of maximum"),value=max(time_series_data$Proteins.Identified)*0.8))),
          list(min=0,top = "52%", height = "50%",lineWidth = 3,title = list(text = "Precursors Identified"),plotLines = list(list(label=list(text = "90% of maximum"),value=max(time_series_data$Precursors.Identified)*0.9),list(label=list(text = "80% of maximum"),value=max(time_series_data$Precursors.Identified)*0.8)),offset = 0,showFirstLabel = TRUE,showLastLabel = FALSE)) %>%
        hc_xAxis(type="datetime") %>%
        hc_add_series(data = time_series_data, type = "line",hcaes(x = timestamp, y = Precursors.Identified),name="PrecursorsIdentified",yAxis=1)%>%
        hc_add_series(data = time_series_data, type = "line",hcaes(x = timestamp, y = Proteins.Identified),name="ProteinGroupsIdentified",yAxis=0)%>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_navigator(enabled = TRUE) %>% # 启用 navigator
        hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
        hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
        hc_exporting(enabled = TRUE,
                     buttons = list(
                       contextButton = list(
                         menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
      
      ## missing cleavages ----
      g_cleavages_time <- highchart() %>%
        hc_xAxis(type="datetime") %>%
        hc_yAxis(type="linear",min=0) %>%
        hc_add_series(data = time_series_data,type = "line",hcaes(x = timestamp, y = Average.Missed.Tryptic.Cleavages),name="Average.Missed.Tryptic.Cleavages")%>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_navigator(enabled = TRUE) %>% # 启用 navigator
        hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
        hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
        hc_exporting(enabled = TRUE,
                     buttons = list(
                       contextButton = list(
                         menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
      
      ## data completeness ----
      if (length(unique(search_result$Time))>1) {
        
        complete_pg<-lapply((pg_matrix_index1+1):ncol(pg_matrix), function(x){
          
          pg_matrix[,c(1,x)]%>%na.omit()%>%.[["Protein.Group"]]
          
        })
        
        complete_pg<-data.frame(intersection=sapply(1:length(complete_pg), function(x){Reduce(intersect,complete_pg[1:x])%>%length}),
                                union=sapply(1:length(complete_pg), function(x){Reduce(union,complete_pg[1:x])%>%length}),
                                average=sapply(complete_pg, length),
                                timestamps=as.numeric(as.POSIXct(colnames(pg_matrix)[-c(1:(pg_matrix_index1))], tz = "UTC")) * 1000)
        
        complete_pr<-lapply((pr_matrix_index1+1):ncol(pr_matrix), function(x){
          
          pr_matrix[,c(pr_matrix_index1,x)]%>%na.omit()%>%.[["Precursor.Id"]]
          
        })
        
        complete_pr<-data.frame(intersection=sapply(1:length(complete_pr), function(x){Reduce(intersect,complete_pr[1:x])%>%length}),
                                union=sapply(1:length(complete_pr), function(x){Reduce(union,complete_pr[1:x])%>%length}),
                                average=sapply(complete_pr, length),
                                timestamps=as.numeric(as.POSIXct(colnames(pr_matrix)[-c(1:pr_matrix_index1)], tz = "UTC")) * 1000)
        
        g_data_complete_time <- highchart()%>%
          hc_yAxis_multiples(
            list(top = "0%", height = "50%",lineWidth = 3,title = list(text = "Protein.Group"),plotLines = list(list(value=complete_pg$average%>%mean,dashStyle="ShortDash",color="red"))),
            list(top = "52%", height = "50%",lineWidth = 3,title = list(text = "Precursor.Id"),plotLines = list(list(value=complete_pr$average%>%mean,dashStyle="ShortDash",color="red")),offset = 0,showFirstLabel = TRUE,showLastLabel = FALSE)) %>%
          hc_xAxis(type="datetime") %>%
          hc_add_series(data = complete_pg,type = "column",name="Protein group full profile",yAxis=0,hcaes(x=timestamps,y=intersection))%>%
          hc_add_series(data = complete_pg,type = "column",name="Protein group sparse profile",yAxis=0,hcaes(x=timestamps,y=union))%>%
          hc_add_series(data = complete_pr,type = "column",name="Precursor full profile",yAxis=1,hcaes(x=timestamps,y=intersection))%>%
          hc_add_series(data = complete_pr,type = "column",name="Precursor sparse profile",yAxis=1,hcaes(x=timestamps,y=union))%>%
          hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
          hc_navigator(enabled = TRUE) %>% # 启用 navigator
          hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
          hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
          hc_subtitle(text = paste("Protein.Group/Precursor.Id Data completeness:",sprintf("%.2f",complete_pg$average%>%mean*100/complete_pg$union[nrow(complete_pg)]),"%/",sprintf("%.2f",complete_pr$average%>%mean*100/complete_pr$union[nrow(complete_pr)]),"%"),align = "center",style = list(color = "#2b908f", fontWeight = "bold"))%>%
          hc_exporting(enabled = TRUE,buttons = list(contextButton = list(menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
        
      }else{
        
        g_data_complete_time <- NULL
        
      }
      
      # quant ----
      fntltp <- JS("function(){
  return this.series.xAxis.categories[this.point.x] + ' ' +  this.series.yAxis.categories[this.point.y] + ': ' +
  Highcharts.numberFormat(this.point.value, 2);
}")
      
      fntltp2 <- JS("function(){
  return 'Sample: ' + this.point.name + '<br/>' + Highcharts.numberFormat(this.point.y, 0) + '<br/>' + this.series.name + '<br/>';
}")
      
      ## heatmap ----
      if (length(unique(search_result$Time))<=large.scale.value & length(unique(search_result$Time))>1) {
        
        PG_heatmap_data<-dplyr::distinct(search_result,Time,Protein.Group,PG.Quantity)
        
        PG_heatmap_data<-PG_heatmap_data %>%
          dplyr::group_by(Protein.Group) %>% dplyr::summarise(median_quant = median(PG.Quantity)) %>%
          dplyr::left_join(PG_heatmap_data,.,by='Protein.Group') %>% dplyr::arrange(desc(median_quant))
        
        PG_heatmap_data$Protein.Group<-factor(PG_heatmap_data$Protein.Group,levels = rev(unique(PG_heatmap_data$Protein.Group)))
        
        PG_heatmap_data<-PG_heatmap_data[,-4]
        
        PG_heatmap_data$Time<-as.character(PG_heatmap_data$Time)%>%str_replace("\\.[0-9]*","")
        
        pg_miss<-100*(nrow(pg_matrix)-complete_pg$average)/nrow(pg_matrix)
        
        colnames(PG_heatmap_data)[which(colnames(PG_heatmap_data)=="Protein.Group")]<-"ProteinGroup"
        
        PG_heatmap_data$ProteinGroup <- as.character(PG_heatmap_data$ProteinGroup)
        
        g_heatmap_time <- hchart(PG_heatmap_data, "heatmap", hcaes(x = Time, y = ProteinGroup, value = log10(PG.Quantity)),name="PG.Quantity",yAxis=1,tooltip = list(pointFormat = "<b>{point.Time} {point.ProteinGroup} {point.value:,.2f}</b>")) %>%
          hc_colorAxis(stops = color_stops(10, viridisLite::inferno(10, direction = -1))) %>%
          hc_yAxis_multiples(
            list(top = "0%", height = "20%",lineWidth = 3,title = list(text = "Missing value percentage"),type="linear"),
            list(top = "22%", height = "78%",lineWidth = 3,title = list(text = "Protein.Group"),type="category",categories=unique(PG_heatmap_data$ProteinGroup),labels = list(enabled=F),showFirstLabel = TRUE,showLastLabel = FALSE,offset = 0)) %>%
          hc_add_series(data = pg_miss,type = "column",name="Missing value percentage",yAxis=0,color="steelblue",colorAxis=1,tooltip = list(pointFormat = "<b>{series.name}: {point.y:,.0f}%</b>"))%>%
          hc_xAxis(type = "category")%>%
          hc_legend(layout = "horizontal",verticalAlign = "top",align = "left",valueDecimals = 0)
        
      }else{
        
        PG_heatmap_data<-distinct(search_result,Time,Protein.Group,PG.Quantity)
        
        PG_heatmap_data$PG.Quantity[which(PG_heatmap_data$PG.Quantity=="NaN")]<-0
        
        PG_heatmap_data2<-dplyr::mutate(PG_heatmap_data,Log10.PG.Quantity.level=round(log10(PG.Quantity+1),digits = 0))
        
        PG_heatmap_data3<-left_join(PG_heatmap_data2%>%dplyr::group_by(Time,Log10.PG.Quantity.level)%>%dplyr::count(Log10.PG.Quantity.level),
                                    PG_heatmap_data2%>%group_by(Time)%>%summarise(Missing.value=100*(length(unique(PG_heatmap_data2$Protein.Group))-length(unique(Protein.Group)))/length(unique(PG_heatmap_data2$Protein.Group))),
                                    by="Time")
        
        PG_heatmap_data3$timestamp <- as.numeric(as.POSIXct(PG_heatmap_data3$Time, tz = "UTC")) * 1000
        
        g_heatmap_time <- hchart(PG_heatmap_data3, "scatter", hcaes(x = timestamp, y = n, group = paste("Log10 PG.Quantity level:",Log10.PG.Quantity.level)),yAxis=1) %>%
          hc_yAxis_multiples(
            list(top = "0%", height = "20%",lineWidth = 3,title = list(text = "Missing value percentage"),max=100),
            list(top = "22%", height = "78%",lineWidth = 3,title = list(text = "ProteinGroup frequence"),showFirstLabel = TRUE,showLastLabel = FALSE,offset = 0)) %>%
          hc_add_series(data = dplyr::distinct(PG_heatmap_data3,timestamp,Missing.value), hcaes(x = timestamp, y = Missing.value),type = "column", name="Missing value percentage",yAxis=0,color="steelblue",colorAxis=1,tooltip = list(pointFormat = "<b>{series.name}: {point.y:,.0f}%</b>"))%>%
          hc_xAxis(type = "datetime")%>%
          hc_tooltip(formatter = fntltp2) %>%
          hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
          hc_navigator(enabled = TRUE) %>% # 启用 navigator
          hc_rangeSelector(enabled = TRUE) %>% # 显示范围选择器
          hc_scrollbar(enabled = TRUE) %>% # 启用滚动条
          hc_exporting(enabled = TRUE,buttons = list(contextButton = list(menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
        
      }
      
      ## normalization ----
      quant_nor_data<-rbind(data.frame(dplyr::distinct(search_result,Time,name1=Precursor.Id, Quantity=Precursor.Quantity),type="Precursor.Quantity"),
                            data.frame(dplyr::distinct(search_result,Time,name1=Precursor.Id, Quantity=Precursor.Normalised),type="Precursor.Normalised.Quantity"))
      
      quant_nor_data <- data_to_boxplot(quant_nor_data, Quantity, Time, type, name = c("Precursor.Quantity","Precursor.Normalised.Quantity"))
      
      g_nor_quant_time<-highchart() %>%
        hc_xAxis(type = "category") %>%
        hc_yAxis(title = list(text = "Quantity")) %>%
        hc_add_series_list(quant_nor_data)%>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_exporting(
          enabled = TRUE,
          buttons = list(
            contextButton = list(
              menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen"))))
      
      ## Precursor/PG CV ----
      quant.CV1 <- search_result %>% dplyr::group_by(type=Protein.Group)%>%dplyr::summarize(CV=sd(PG.Quantity,na.rm = T)/mean(PG.Quantity,na.rm = T))
      
      quant.CV1$type1<-"PG.Quantity.CV"
      
      quant.CV2 <- search_result %>% dplyr::group_by(type=Protein.Group)%>%dplyr::summarize(CV=sd(Ms1.Normalised,na.rm = T)/mean(Ms1.Normalised,na.rm = T))
      
      quant.CV2$type1<-"Ms1.Normalised.Quantity.CV"
      
      quant.CV3 <- search_result %>% dplyr::group_by(type=Precursor.Id)%>%dplyr::summarize(CV=sd(Precursor.Quantity,na.rm = T)/mean(Precursor.Quantity,na.rm = T))
      
      quant.CV3$type1<-"Precursor.Quantity.CV"
      
      quant.CV4 <- search_result %>% dplyr::group_by(type=Precursor.Id)%>%dplyr::summarize(CV=sd(Precursor.Normalised,na.rm = T)/mean(Precursor.Normalised,na.rm = T))
      
      quant.CV4$type1<-"Precursor.Normalised.Quantity.CV"
      
      quant.CV<-rbind(quant.CV1,quant.CV2,quant.CV3,quant.CV4)
      
      quant.CV <- data_to_boxplot(quant.CV, CV, type1,name="CV")
      
      g_quant_cv_time<-highchart() %>%
        # hc_exporting()%>%
        hc_xAxis(type = "category") %>%
        hc_add_series_list(quant.CV)%>%
        hc_chart(zoomType="x",events=list(selection=select_zoom))%>%
        hc_exporting(
          enabled = TRUE,
          buttons = list(
            contextButton = list(
              menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart","viewFullscreen")
            ))
        ) # enable exporting option
      
      ## PG/Precursor correlation ----
      cor_data<-dplyr::distinct(search_result,Time,Protein.Group,PG.Quantity)%>%
        reshape2::dcast(Protein.Group~Time,value.var = "PG.Quantity")%>%
        tibble::remove_rownames()%>%tibble::column_to_rownames(.,"Protein.Group")
      
      cor_data[is.na(cor_data)]<-0
      
      cor_data<-cor(cor_data)%>%reshape2::melt()
      
      cor_data[,1:2] <- lapply(cor_data[,1:2], function(x) {
        x_char <- as.character(x)
        stringr::str_replace(x_char, "\\.\\d*", "")  # 移除小数点及后续数字
      })
      
      cor_data2<-dplyr::distinct(search_result,Time,Precursor.Id,Precursor.Quantity)%>%
        reshape2::dcast(Precursor.Id~Time,value.var = "Precursor.Quantity")%>%
        tibble::remove_rownames()%>%tibble::column_to_rownames(.,"Precursor.Id")
      
      cor_data2[is.na(cor_data2)]<-0
      
      cor_data2<-cor(cor_data2)%>%reshape2::melt()
      
      cor_data2[,1:2] <- lapply(cor_data2[,1:2], function(x) {
        x_char <- as.character(x)
        stringr::str_replace(x_char, "\\.\\d*", "")  # 移除小数点及后续数字
      })
      
      n <- 5
      
      stops <- data.frame(
        q = 0:n / n,
        c = c("#440154", "#414487", "#2A788E", "#22A884", "#7AD151", "#FDE725"),
        stringsAsFactors = FALSE
      )
      
      stops <- list_parse2(stops)
      
      g_quant_cor_time<-{
        
        highchart() %>%
          # hc_title(text = "组合图示例一", align="center") %>%
          hc_yAxis_multiples(
            #创建第一个y轴
            list(
              #控制图与上面单元间距
              top = "0%",
              #控制图的高度
              height = "50%",
              categories=unique(cor_data$Var2),
              #y轴的线宽
              lineWidth = 3,
              title = list(text = "ProteinGroup Sample Correlation")),
            #创建第二个y轴
            list(
              #第一个y轴的高度是30%，设置top = "32%"，两张图留出2%的间距
              top = "52%",
              #控制图的高度
              height = "50%",
              categories=unique(cor_data2$Var2),
              #轴与图的间距，一般设置为0
              offset = 0,
              #y轴的线宽
              lineWidth = 3,
              title = list(text = "Precursor Sample Correlation"),
              #是否显示轴的开始值
              showFirstLabel = TRUE,
              #是否显示轴的结束值
              showLastLabel = FALSE)
          ) %>%
          hc_xAxis(title = list(text = "Time"),categories=unique(cor_data$Var2)) %>%
          hc_add_series(data = cor_data,
                        type="heatmap",
                        #指定数据显示的坐标轴，0 为第一个坐标轴
                        hcaes(x = Var1, y = Var2, value = value),name="PG.Quantity.Cor",
                        yAxis = 0) %>%
          
          hc_add_series(data = cor_data2,
                        type="heatmap",
                        #指定数据显示的坐标轴，0 为第一个坐标轴
                        hcaes(x = Var1, y = Var2, value = value), name="Precursor.Quantity.Cor",
                        yAxis = 1)%>%
          hc_colorAxis(stops = stops)%>%
          hc_tooltip( formatter = fntltp) %>%
          hc_exporting(
            enabled = TRUE,
            buttons = list(
              contextButton = list(
                menuItems = list('downloadPNG', 'downloadSVG',"downloadPDF","downloadJPEG","printChart")
              ))
          ) # enable exporting option
        
      }
      
      # url ----
      updateProgressBar(
        session = session,
        id = "auto_qc_info",  # 与 progressBar 中的 id 对应
        value = 50,
        title = "新质控结果生成中..."
      )
      
      time_plot_name<-c("tic_ms1","tic_ms2","rt","fwhm","dppp","rt_sd","rt_acc","delta_rt","ms1_acc","ms2_acc","ms1_quan","ms2_quan","exp_ident","cleavages","data_complete","heatmap","nor_quant","quant_cv","quant_cor")
      
      dir.create(paste0(output_dir2,"/plot_filter"),showWarnings = F)
      
      for (i in time_plot_name) {
        
        tryCatch({
          
          htmlwidgets::saveWidget(widget = get(paste0('g_',i,'_time')), file = paste0(output_dir2,"/plot_filter/",i,".html"))
          
          webshot::webshot(url = paste0(output_dir2,"/plot_filter/",i,".html"),
                           file = c(paste0(output_dir2,"/plot_filter/",i,".png"),
                                    paste0(output_dir2,"/plot_filter/",i,".pdf")),
                           delay = 1)
          
        },error=function(e){""})
        
      }
      
      hc_plot_data<-data.frame(hc=paste0("g_",time_plot_name,'_time'),
                               name=c("MS1 TIC","MS2 TIC","RT Distribution","FWHM Distribution","Data points per peak","RT SD Distribution","RT Accuracy","Delta RT Distribution","MS1 Mass Accrarcy","MS2 Mass Accrarcy","MS1 Quantity","MS2 Quantity","Experiment Identification Frequence","Missed Cleavages","Data Completeness","Heatmap","Normalized Quantity Distribution","Quantity CV","Correlation"),
                               type=c(rep("LC",8),rep("MS",4),rep("ID",3),rep("Quantity",4)),
                               explain=c("Total Ion Current. Sum of all ion current intensities in RT. Different runs are shown in different colors, and the panel shows the intensity of the MS1 scans on a log10 scale across runs.",
                                         "Total Ion Current. Sum of all ion current intensities in RT. Different runs are shown in different colors, and the panel shows the intensity of the MS2 scans on a log10 scale across runs.",
                                         "This figure provides all identified precursors distributed over the total retention time. This point shows the number of detectable precursors in each RT interval. Different runs are shown in different colors.",
                                         "The FWHM is the width of a peak at half height. The FWHM plot represents the full width at half maximum of the MS2 fragment ion intensities (summed up for each precursor peptide). The FWHM is inversely proportional to the peak capacity of a peptide. (The recommended threshold: 0.2-0.3 min；Excellent: 0.05-0.2 min)",
                                         "This figure show the MS1/MS2 scans taken per precursor peak. (The recommended threshold: 5-10)",
                                         "The standard deviation distribution of retention time. The Apex RT/iRT values of all identified peptides across runs were selected to calculate the retention time deviation of the same peptide in all samples. (The recommended threshold: <2；Excellent: < 0.2)",
                                         "RT accuracy is is the difference between a peptide theoretical and empirical RT. The bigger the RT accuracy, the further away the empirical from the theoretical RT is. (The recommended threshold: ±2 min；Excellent: ±0.5 min)",
                                         "This figure show delta rt of points compared with the first point.",
                                         "The median of mass accuracy before and after Corrected. These plots display the mass accuracy for all identified peptides at the precursor (MS1) level. The mass accuracy is calculated by dividing the (observed m/z-theoretical m/z) by theoretical m/z (in ppm). (The recommended threshold: <5 ppm).",
                                         "The median of mass accuracy before and after Corrected. These plots display the mass accuracy for all identified peptides at the fragments (MS2) level. The mass accuracy is calculated by dividing the (observed m/z-theoretical m/z) by theoretical m/z (in ppm). (The recommended threshold: <10 ppm)",
                                         "Total of MS1 ion response. Sum of all MS1 ion intensities.",
                                         "Total of MS2 ion response. Sum of all MS2 ion intensities.",
                                         "The figure above shows the number of protein groups and precursors in each sample.",
                                         "The figure above shows the missed (≥1 sites) cleavage percentage in each sample. (The recommended threshold: <20%；Excellent: < 10%)",
                                         "The figure above shows data complete of protein groups and precursors(Data completeness=Average/Sparse*100%).Red dashed line represent average profiles.",
                                         ifelse(length(unique(PG_heatmap_data$Time))<=large.scale.value,
                                                "Heatmap of protein groups. The color represents protein abundance (log10-transformed).",
                                                "In the upper panel, the abscissa show the runs in this experiment, and the ordinate show the proportion of missing values in each run. Generally, data imputation will not be performed in the first step of DIA data analysis, so the proportion of the missing value may be relatively high, and the results mainly depends on the sample type or the stability of the sample preparation and data acquisition process. In the lower panel,the color of the dots in the graph represents the different levels of protein abundance (level 0-level n). The hierarchical division refers to the logarithmic (log10) value of protein quantitative abundance. The higher the level, the higher the protein quantitative abundance. The ordinate is the number of proteins in the hierarchy of different protein quantitative abundances in the sample."),
                                         "The figure shows details about the normalization status of experiment. Precursor.Quantity shows boxplots of precursor quantities before normalization for each run. The Precursor.Normalized.Quantity shows boxplots of the same precursor quantities after normalization. (The recommended threshold: Absolute of deltaLog10Quantity < 0.5；Excellent: < 0.3)",
                                         "This plot shows the distribution of CVs for the experiment. This plot shows the CVs for precursor and protein group quantities before and after normalized. (The recommended threshold for technical replicates of the same sample : <15%；Excellent: < 10%)",
                                         "The sample correlation matrix shows correlation of precursor/protein group quantities between all samples. A high correlation between technical replicates of the same sample is to be expected. (The recommended threshold for technical replicates of the same sample : >0.9；Excellent: >0.95)"),
                               stringsAsFactors = F)
      
      hc_plot_type<-c("LC","MS","ID","Quantity")
      
      updateProgressBar(
        session = session,
        id = "auto_qc_info",  # 与 progressBar 中的 id 对应
        value = 70,
        title = "新质控结果生成中..."
      )
      
      rmarkdown::render(input = paste0(site.position, "/etc/dep/report_templete/quant/time_series_qc_report2.Rmd"), output_file = paste0(output_dir2,'/qc_report_filter.html'))
      
      updateProgressBar(
        session = session,
        id = "auto_qc_info",  # 与 progressBar 中的 id 对应
        value = 90,
        title = "新质控结果生成中..."
      )
      
      auto_qc_report_file <- paste0(auto_qc_dir,"/",input$smst1,"/",input$sqct1,"/qc_report_filter.html")
      auto_qc_report_zip <- paste0(auto_qc_dir,"/",input$smst1,"/",input$sqct1,"/qc_result_filter.zip")
      
      if (length(unique(search_result$Time))==1){
        
        time_plot_name <- time_plot_name[-which(time_plot_name=="data_complete")]
        
      }
      
      zip::zip(zipfile = auto_qc_report_zip,
               files = c(paste0(output_dir2,'/qc_report_filter.html'),
                         paste0(output_dir2,"/plot_filter/",time_plot_name,".html"),
                         paste0(output_dir2,"/plot_filter/",time_plot_name,".pdf"),
                         paste0(output_dir2,"/plot_filter/",time_plot_name,".png")),
               include_directories = TRUE,
               mode = "cherry-pick")
      
      system(paste0("cp -rf '",auto_qc_report_file,"' ",paste0("./www/report_tmp.html")))
      
      updateProgressBar(
        session = session,
        id = "auto_qc_info",  # 与 progressBar 中的 id 对应
        value = 100,
        title = "新质控结果完成..."
      )
      
      # 刷新报告显示
      output$auto_qc_report_o <- renderUI({
        fluidPage(
          tags$head(
            tags$script(HTML("
      $(document).ready(function() {
        function resizeIframe() {
          $('#reportframe').height($(window).height());
        }
        $(window).resize(function() {
          resizeIframe();
        });
        resizeIframe();
      });
    "))),
          br(),
          fluidRow(downloadButton("ts_qc_report_download", "Result Download")),
          br(),
          fluidRow(
            tags$iframe(
              id = 'reportframe',
              seamless = 'seamless',
              width = '100%',
              # height= '3000px',
              scrolling = 'yes',
              frameborder = '0',
              framespacing = '0',
              src = paste0('report_tmp.html?t=', as.numeric(Sys.time()))
            )
          ))
      })
      
      output$ts_qc_report_download <- downloadHandler(
        filename = function() {paste("auto_qc_",format(Sys.time(),"%Y%m%d%H%M"), ".zip", sep="")},
        content = function(file) {file.copy(auto_qc_report_zip, file)}
      )
      
      # output$ts_qc_report_download <- downloadHandler(
      #   filename = function() {paste("auto_qc_",format(Sys.time(),"%Y%m%d%H%M"), ".html", sep="")},
      #   content = function(file) {file.copy(auto_qc_report_file, file)}
      # )
      
      shinybusy::remove_modal_spinner()
      
    }
    
  }else{
    
    shinyalert::shinyalert(
      title = "Important message",
      text=paste0("请选择日期！"),
      type="warning",
      showCancelButton = T
    )
    
  }
  
})