## monitor tabItem ----
ms.data1 <- c(user1 = "TEXT", 
              user_name = "TEXT", 
              login_time = "TEXT", 
              `年/月/日`="TEXT", 
              `客户来源` = "TEXT",
              `客户名称` = "TEXT", 
              `项目类型` = "TEXT", 
              `样本类型` = "TEXT", 
              `仪器类型` = "TEXT", 
              `样本个数` = "REAL", 
              `单针时长` = "REAL", 
              `总机时` = "REAL",
              `备注` = "TEXT",
              `收费金额` =  "TEXT")

monitor_tab_admin <- fluidPage(
  
  fluidRow(
    column(
      width = 12,
      h3("已提交的质谱机时数据"),
      br(),
      downloadButton("dl_check_db", "下载全部数据"),
      br(),
      br(),
      DTOutput("check.table.admin")
    )
  ),
  
  fluidRow(
    column(
      width = 3, offset = 1,
      numericInput("add_rows", "添加行数:", 1, min = 1,width = "30%"),
      fluidRow(column(width = 8,actionButton("add", "添加行"),actionButton("rmRowBtn", "删除选中行")))
    )),
  
  br(),
  br(),
  
  fluidRow(
    column(
      width = 3, offset = 1,
      actionButton("confirm","更新")
    ))
  
)

monitor_tab_standard <- fluidPage(
  
  fluidRow(
    column(
      width = 12,
      h3("请填写并提交质谱机时相关信息"),
      br(),
      actionButton("db.check","查看已提交的数据"),
      br(),
      br(),
      DTOutput("condition.table.visual")
    )
  ),
  
  fluidRow(
    column(
      width = 3, offset = 1,
      numericInput("add_rows", "添加行数:", 1, min = 1,width = "30%"),
      fluidRow(column(width = 8,actionButton("add", "添加行"),actionButton("rmRowBtn", "删除选中行")))
    )),
  
  br(),
  br(),
  
  fluidRow(
    column(
      width = 3, offset = 1,
      actionButton("confirm","提交")
    ))
  
)

output$monitor <- renderUI({
  
  req(credentials()$user_auth)
  
  if (user_info()$permissions == "admin") {
    
    monitor_tab_admin
    
  } else if (user_info()$permissions == "standard") {
    
    monitor_tab_standard
    
  }
  
})

callback <- c(
  "var tbl = $(table.table().node());",
  "var id = tbl.closest('.datatables').attr('id');",
  "table.on('autoFill', function(e, datatable, cells){",
  "  var out = [];",
  "  for(var i=0; i<cells.length; ++i){",
  "    var cells_i = cells[i];",
  "    for(var j=0; j < cells_i.length; ++j){",
  "      var c = cells_i[j];",
  "      var value = c.set === null ? '' : c.set;", # null causes problem in R
  "      out.push({row: c.index.row+1, col: c.index.column, value: value});",
  "    }",
  "  }",
  "  Shiny.setInputValue(id + '_cells_filled:DT.cellInfo', out);",
  "  table.rows().invalidate();", # this updates the column type
  "});",
  "table.on('change', 'select', function () {",
  "  var value = $(this).val();", # get current value
  "  var cell = table.cell($(this).parent());", # get current cell
  "  cell.data(value);", # update cell data
  "  Shiny.setInputValue('select_change', {",
  "    value: value,", # current selected value
  "    row: cell.index().row,", # row number
  "    col: cell.index().column", # column number
  "  });",
  "});"
)

JS.createdCell <- JS("function(td, cellData, rowData, row, col) {
  $('option', td).filter((val, text) => { return $(text).val() == cellData; }).prop('selected', true)}")

observe({
  
  if (!is.null(user_info())){
    
    if (user_info()$permissions == "admin") {
      
      if (file.exists("db/ms_info")) {
        
        con <- dbConnect(SQLite(), "db/ms_info")
        
      } else {
        
        con <- dbConnect(SQLite(), "db/ms_info")
        
        dbCreateTable(con, "info", ms.data1)
        
      }
      
      check.db<-dbReadTable(con, dbListTables(con))
      
      dbDisconnect(con)
      
      names(check.db) <- gsub("\\.", "/", names(check.db))
      
      check.db$`备注` <- as.character(check.db$`备注`)
      
      rv$info.data <- check.db
      
      output$check.table.admin <- renderDT(
        server = F,
        datatable(rv$info.data[nrow(rv$info.data):1,],
                  selection = 'multiple',
                  editable = list(target = "cell"),
                  extensions = c('AutoFill','Buttons','FixedHeader'),
                  callback = DT::JS(callback),
                  filter = 'top',
                  fillContainer=F,
                  escape=F,
                  rownames = F,
                  options = list(
                    dom = 'Blfrtip',
                    buttons = list('copy', 'print', list(
                      extend = 'collection',
                      buttons = list(
                        list(extend = 'csv', filename = paste0(user_info()$name,"_Monitor_",format(Sys.time(),"%Y-%m-%d-%H-%M-%S"))),
                        list(extend = 'excel', filename = paste0(user_info()$name,"_Monitor_",format(Sys.time(),"%Y-%m-%d-%H-%M-%S"))),
                        list(extend = 'pdf', filename = paste0(user_info()$name,"_Monitor_",format(Sys.time(),"%Y-%m-%d-%H-%M-%S")))),
                      text = 'Download'
                    )),
                    pageLength = 100,
                    fixedHeader = TRUE,  # 固定首行
                    autoFill = list(columns = c(0:13),focus = 'click'),
                    # 允许多选择
                    select = list(style = 'multi', selector = 'td:first-child'),
                    columnDefs = list(
                      list(searchable = TRUE, targets = "_all"),
                      list(targets = 4, 
                           render = JS(
                             "function(data, type, row, meta) {
       if(type === 'display'){
         var options = ['请选择', '校内', '校外'];
         var select = '<select class=\"form-control\">';
         for(var i = 0; i < options.length; i++){
           if(options[i] == data && data != ''){
             select += '<option value=\"' + options[i] + '\" selected >' + options[i] + '</option>';
           } else {
             select += '<option value=\"' + options[i] + '\" >' + options[i] + '</option>';
           }
         }
         select += '</select>';
         return select;
       } else {
         return data;
       }
     }"),
                           createdCell = JS.createdCell),
                      list(targets = 6, 
                           render = JS(
                             "function(data, type, row, meta) {
       if(type === 'display'){
         var options = ['请选择', '临床质谱', '代谢检测', '蛋白-DIA', '蛋白-DDA', '蛋白-PRM', '蛋白-糖基化', '蛋白-磷酸化','蛋白-空间组学', 'ICP-MS', 'LIPMS', 'QC', '仪器调试'];
         var select = '<select class=\"form-control\">';
         for(var i = 0; i < options.length; i++){
           if(options[i] == data && data != ''){
             select += '<option value=\"' + options[i] + '\" selected >' + options[i] + '</option>';
           } else {
             select += '<option value=\"' + options[i] + '\" >' + options[i] + '</option>';
           }
         }
         select += '</select>';
         return select;
       } else {
         return data;
       }
     }"),
                           createdCell = JS.createdCell),
                      list(targets = 8, 
                           render = JS(
                             "function(data, type, row, meta) {
   if(type === 'display'){
     var options = ['请选择', '4500', '6600', '7600', 'Cyclic-DESI', 'Cyclic-GC', 'Cyclic-LC', 'Eclipse', 'ICP-MS', 'TIMS-ECNU', 'TIMS-SJTU', 'TQXS', 'Ultraflex', 'Ultraflex MAX', 'autoflex-MAX'];
     var select = '<select class=\"form-control\">';
     for(var i = 0; i < options.length; i++){
       if(options[i] == data && data != ''){
         select += '<option value=\"' + options[i] + '\" selected >' + options[i] + '</option>';
       } else {
         select += '<option value=\"' + options[i] + '\" >' + options[i] + '</option>';
       }
     }
     select += '</select>';
     return select;
   } else {
     return data;
   }
 }"),
                           createdCell = JS.createdCell)))
        ) %>% formatStyle(names(rv$info.data), # Here we get the names of all the columns
                          textAlign = 'center')
      )
      
      output$dl_check_db <- downloadHandler(
        
        filename = function() {
          paste0("Monitor_data_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
        },
        
        content = function(file) {
          write.csv(check.db, file, row.names = F)
        }
        
      )
      
      event_trigger <- reactive({
        
        list(input[["check.table.admin_cells_filled"]],
             input[["check.table.admin_cell_edit"]])
        
      })
      
      observeEvent(event_trigger(), ignoreInit = TRUE,{
        
        info <- rbind(input[["check.table.admin_cells_filled"]],
                      input[["check.table.admin_cell_edit"]])
        
        if(!is.null(info)){
          
          info <- unique(info)
          info$value[info$value==""] <- NA
          rv$info.data[nrow(rv$info.data):1,] <- editData(rv$info.data[nrow(rv$info.data):1,], info, rownames = F)
          
        }
        
      })
      
      observeEvent(input$add, {
        req(input$add_rows)
        rv$info.data <- create_new_rows(as.numeric(input$add_rows), rv$info.data)
      })
      
      observeEvent(input$rmRowBtn, {
        selected_rows <- input[["check.table.admin_rows_selected"]]
        if (!is.null(selected_rows)) {
          rv$info.data <- rv$info.data[-(nrow(rv$info.data)-selected_rows+1), ]
        }
      })
      
      observeEvent(input$select_change,{
        info <- input$select_change
        if(!is.null(info)){
          row <- info$row+1
          col <- info$col+1
          value <- info$value
          rv$info.data[nrow(rv$info.data)-row+1, col] <- value
        }
      })
      
    } else if (user_info()$permissions == "standard") {
      
      observeEvent(input$db.check, {
        
        if (file.exists("db/ms_info")) {
          
          con <- dbConnect(SQLite(), "db/ms_info")
          
        } else {
          
          con <- dbConnect(SQLite(), "db/ms_info")
          
          dbCreateTable(con, "info", ms.data1)
          
        }
        
        check.db<-dbReadTable(con, dbListTables(con))
        
        dbDisconnect(con)
        
        names(check.db) <- gsub("\\.", "/", names(check.db))
        
        showModal(modalDialog(
          title = "已提交的机时数据",
          DTOutput("check.table.standard"),
          easyClose = F,
          size = "l",
          footer = tagList(
            modalButton("Dismiss")
          )
        ))
        
        check.db2 <- check.db[which(check.db$user1==user_info()$user),]
        
        output$check.table.standard <- renderDT(
          
          datatable(check.db2[nrow(check.db2):1,],
                    selection = 'multiple',
                    plugins = "select",
                    extensions = c('Buttons','FixedHeader'),
                    # filter = 'top',
                    fillContainer=F,
                    escape=F,
                    rownames = F,
                    options = list(
                      dom = 'Blfrtip',
                      buttons = list('copy', 'print', list(
                        extend = 'collection',
                        buttons = list(
                          list(extend = 'csv', filename = paste0(user_info()$name,"_Monitor_",format(Sys.time(),"%Y-%m-%d-%H-%M-%S"))),
                          list(extend = 'excel', filename = paste0(user_info()$name,"_Monitor_",format(Sys.time(),"%Y-%m-%d-%H-%M-%S"))),
                          list(extend = 'pdf', filename = paste0(user_info()$name,"_Monitor_",format(Sys.time(),"%Y-%m-%d-%H-%M-%S")))),
                        text = 'Download'
                      )),
                      scroller = T, 
                      scrollX = T, 
                      scrollY = T,
                      autoWidth = T,
                      pageLength = 20,
                      lengthMenu = c(20,50,100),
                      lengthChange = T,
                      fixedHeader = TRUE,  # 固定首行
                      # 允许多选择
                      select = list(style = 'multi', selector = 'td:first-child'),
                      columnDefs = list(
                        list(visible = FALSE, targets = c(0, 1, 2)) # 隐藏第1至第3列
                        # list(searchable = TRUE, targets = "_all")
                      )
                    )
          ) %>% formatStyle(names(rv$info.data), textAlign = 'center')
          
        )
        
      })
      
      observe({
        
        if (!is.null(user_info())) {
          
          rv$info.data <- data.frame(
            user1=user_info()$user,
            user_name=user_info()$name,
            login_time=as.character(now()),
            `年/月/日`=format(Sys.Date(), "%Y/%m/%d"),
            `客户来源`= NA,
            `客户名称`=NA,
            `项目类型`=NA,
            `样本类型`=NA,
            `仪器类型`=NA,
            `样本个数`=0,
            `单针时长`=0,
            `总机时`=0,
            `备注`=NA,
            `收费金额`=NA,
            check.names = F,
            stringsAsFactors = F)
          
        }
        
      })
      
      output$condition.table.visual <- renderDT(
        server = F,
        datatable(rv$info.data,
                  selection = 'multiple',
                  plugins = "select",
                  editable = list(target = "cell",disable = list(columns = c(0:1))),
                  extensions = c('AutoFill','FixedHeader'),
                  callback = DT::JS(callback),
                  rownames = F,
                  escape = F,
                  options = list(
                    dom = 'lfrtip',
                    pageLength = 30,
                    lengthMenu = c(30,50,100),
                    lengthChange = TRUE,
                    fixedHeader = TRUE,  # 固定首行
                    autoFill = list(columns = c(1:13),focus = 'click'),
                    # 允许多选择
                    select = list(style = 'multi', selector = 'td:first-child'),
                    columnDefs = list(
                      list(visible = FALSE, targets = c(0, 1, 2)), # 隐藏第1至第3列
                      list(targets = 4, 
                           render = JS(
                             "function(data, type, row, meta) {
                               if(type === 'display'){
                                 return '<select class=\"form-control\"><option value=\"\">请选择</option><option value=\"校内\">校内</option><option value=\"校外\">校外</option></select>';
                               } else {
                                 return data;
                               }
                             }"
                           ),
                           createdCell = JS.createdCell),
                      list(targets = 6, 
                           render = JS(
                             "function(data, type, row, meta) {
                               if(type === 'display'){
                                 return '<select class=\"form-control\"><option value=\"\">请选择</option><option value=\"临床质谱\">临床质谱</option><option value=\"代谢检测\">代谢检测</option><option value=\"蛋白-DIA\">蛋白-DIA</option><option value=\"蛋白-DDA\">蛋白-DDA</option><option value=\"蛋白-PRM\">蛋白-PRM</option><option value=\"蛋白-糖基化\">蛋白-糖基化</option><option value=\"蛋白-磷酸化\">蛋白-磷酸化</option><option value=\"蛋白-空间组学\">蛋白-空间组学</option><option value=\"ICP-MS\">ICP-MS</option><option value=\"LIPMS\">LIPMS</option><option value=\"QC\">QC</option><option value=\"仪器调试\">仪器调试</option></select>';
                               } else {
                                 return data;
                               }
                             }"
                           ),
                           createdCell = JS.createdCell),
                      list(targets = 8, 
                           render = JS(
                             "function(data, type, row, meta) {
                               if(type === 'display'){
                                 return '<select class=\"form-control\"><option value=\"\">请选择</option><option value=\"4500\">4500</option><option value=\"6600\">6600</option><option value=\"7600\">7600</option><option value=\"Cyclic-DESI\">Cyclic-DESI</option><option value=\"Cyclic-GC\">Cyclic-GC</option><option value=\"Cyclic-LC\">Cyclic-LC</option><option value=\"Eclipse\">Eclipse</option><option value=\"ICP-MS\">ICP-MS</option><option value=\"TIMS-ECNU\">TIMS-ECNU</option><option value=\"TIMS-SJTU\">TIMS-SJTU</option><option value=\"TQXS\">TQXS</option><option value=\"Ultraflex\">Ultraflex</option><option value=\"Ultraflex MAX\">Ultraflex MAX</option><option value=\"autoflex-MAX\">autoflex-MAX</option></select>';
                               } else {
                                 return data;
                               }
                             }"
                           ),
                           createdCell = JS.createdCell)
                    )
                  )
        ) %>% formatStyle(names(rv$info.data), # Here we get the names of all the columns
                          textAlign = 'center')
      )
      
      event_trigger <- reactive({
        
        list(input[["condition.table.visual_cells_filled"]],
             input[["condition.table.visual_cell_edit"]])
        
      })
      
      observeEvent(event_trigger(), ignoreInit = TRUE,{
        
        info <- rbind(input[["condition.table.visual_cells_filled"]],
                      input[["condition.table.visual_cell_edit"]])
        
        if(!is.null(info)){
          
          info <- unique(info)
          info$value[info$value==""] <- NA
          rv$info.data <- editData(rv$info.data,info,rownames = F)
          
        }
        
      })
      
      observeEvent(input$add, {
        req(input$add_rows)
        rv$info.data <- create_new_rows(as.numeric(input$add_rows), rv$info.data)
      })
      
      observeEvent(input$rmRowBtn, {
        selected_rows <- input[["condition.table.visual_rows_selected"]]
        if (!is.null(selected_rows)) {
          rv$info.data <- rv$info.data[-selected_rows, ]
        }
      })
      
      observeEvent(input$select_change,{
        info <- input$select_change
        if(!is.null(info)){
          row <- info$row+1
          col <- info$col+1
          value <- info$value
          rv$info.data[row, col] <- value
        }
      })
      
    }
    
  }
  
})

# 该函数用于在observeEvent内部生成新的行
create_new_rows <- function(n, df) {
  
  new_rows <- data.frame(
    user1=rep(user_info()$user, n),
    user_name=rep(user_info()$name, n),
    login_time=rep(as.character(now()), n),
    `年/月/日`=rep(format(Sys.Date(), "%Y/%m/%d"), n),
    `客户来源`=rep(NA, n),
    `客户名称`=rep(NA, n),
    `项目类型`=rep(NA, n),
    `样本类型`=rep(NA, n),
    `仪器类型`=rep(NA, n),
    `样本个数`=rep(0, n),
    `单针时长`=rep(0, n),
    `总机时`=rep(0, n),
    `备注`=rep(NA, n),
    `收费金额`=rep(NA, n),
    check.names = F,
    stringsAsFactors = F)
  
  rbind(df, new_rows)
  
}

observeEvent(input$confirm,{
  
  ask_confirmation(
    inputId = "confirm2",
    type = "warning",
    title = "请问是否检查了所填信息的准确性，确认提交吗？"
  )
  
})

observeEvent(input$confirm2,{
  
  if (input$confirm2) {
    
    # connect to, or setup and connect to local SQLite db
    if (file.exists("db/ms_info")) {
      
      db <- dbConnect(SQLite(), "db/ms_info")
      
    } else {
      
      db <- dbConnect(SQLite(), "db/ms_info")
      
      dbCreateTable(db, "info", ms.data1)
      
    }
    
    if (user_info()$permissions == "admin") {
      
      dbWriteTable(db, dbListTables(db), rv$info.data, overwrite=T)
      
      dbDisconnect(db)
      
      shinyalert(
        title = "Important message",
        text=paste0("数据更新成功！"),
        type="success",
        callbackR = function(x) { if(x != FALSE)
          runjs(paste(sep = "",
                      "(function() {
                          location.href='' ;
                          }());"
          ))
        }
      )
      
    } else if (user_info()$permissions == "standard") {
      
      info.data1<-dbReadTable(db, dbListTables(db))
      colnames(info.data1) <- colnames(rv$info.data)
      info.data2 <- rbind(info.data1,rv$info.data)
      dbWriteTable(db, dbListTables(db), info.data2, overwrite=T)
      dbDisconnect(db)
      
      shinyalert(
        title = "Important message",
        text=paste0("数据提交成功！"),
        type="success",
        callbackR = function(x) { if(x != FALSE)
          runjs(paste(sep = "",
                      "(function() {
                          location.href='' ;
                          }());"
          ))
        }
      )
      
    }
    
  }
  
})