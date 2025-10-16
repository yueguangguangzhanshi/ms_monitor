metr_pkgs<-c('RSQLite','tidyverse','stringr','DBI','readr','reshape2',"data.table",'highcharter','DT','plotly')

for(i in 1:length(metr_pkgs)){
  
  suppressWarnings(library(metr_pkgs[i], character.only = TRUE))
  
}

auto.file1 <- paste0(Sys.getenv("HOME"),"/mnt/auto_qc")
# script_position <- paste0(Sys.getenv("HOME"),"/mnt/os2/shiny-server/ms_monitor")
script_position <- paste0(Sys.getenv("HOME"),"/mnt/back/shiny-server/ms_monitor")
wait.time <- 5*60

# 递归地计算目录大小的函数
calculateFolderSize <- function(dirPath) {
  # 确保路径正确且是目录
  if (!dir.exists(dirPath)) {
    stop(paste("Directory", dirPath, "does not exist."))
  }
  
  # list.files()获取目录下所有文件和子目录的名称，recursive=TRUE表示递归子目录
  # full.names=TRUE返回完整路径
  paths <- list.files(dirPath, recursive = TRUE, full.names = TRUE)
  
  # 通过sapply()对每个路径使用file.info()，并累加size列，获取总大小
  totalSize <- sum(sapply(paths, function(x) {
    if (file.exists(x)) {
      as.numeric(file.info(x)$size)
    } else {
      0
    }
  }))
  
  return(totalSize)
}

# 获取单个文件或目录的大小
getSize <- function(filepath) {
  if (dir.exists(filepath)) {
    # 如果是目录，计算目录大小
    return(calculateFolderSize(filepath))
  } else if (file.exists(filepath)) {
    # 如果是文件，直接获取文件大小
    return(file.size(filepath))
  } else {
    # 如果路径不存在，返回NA或其他适当的值
    return(NA)
  }
}

get_raw_status <- function(){
  
  monitor_dir_old <- list.dirs(auto.file1, recursive = FALSE, full.names = TRUE)
  
  raw_status <- list()
  
  for (x in monitor_dir_old) {
    
    raw_status[[x]] <- list()
    
    subfolder <- list.dirs(x, recursive = FALSE, full.names = TRUE)
    
    for (y in subfolder) {
      
      # 获取满足模式的文件列表
      files_or_dirs <- list.files(y, pattern = "\\.(d|mzML|raw)$", include.dirs = TRUE, recursive = FALSE, full.names = TRUE)
      
      # 新建一个列表来存储文件/目录大小
      sizes <- list()
      
      for (f in files_or_dirs) {
        
        tryCatch({
          
          # 获取每个文件/目录的大小并存储
          sizes[[f]] <- getSize(f)
          
        },error=function(e){})
        
      }
      
      # 将计算出的大小列表分配给对应的子目录
      raw_status[[x]][[y]] <- do.call(rbind,sizes)%>%as.data.frame%>%tibble::rownames_to_column("filename")
      
    }
    
  }
  
  return(raw_status)
  
}

cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "start\n")

if (file.exists(paste0(script_position,"/etc/dep/qc_status0.rda"))) {
  
  load(paste0(script_position, "/etc/dep/qc_status0.rda"), envir=.GlobalEnv)
  
  raw_status_info2 <- get_raw_status()
  
  if (qc_status == 0 & !identical(raw_status_info,raw_status_info2)) {
    
    qc_status <<- 1
    
    save(qc_status, raw_status_info, file=paste0(script_position,"/etc/dep/qc_status0.rda"))
    
    raw_status_info3 <- 0
    
    while (!identical(raw_status_info2,raw_status_info3)) {
      
      raw_status_info2 <- get_raw_status()
      
      Sys.sleep(wait.time)
      
      raw_status_info3 <- get_raw_status()
      
    }
    
    tryCatch({
      
      if (!identical(names(raw_status_info),names(raw_status_info2))) {
        
        extra_dir1 <- setdiff(names(raw_status_info2), names(raw_status_info))
        
        if (length(extra_dir1)>0) {
          
          for (i in extra_dir1) {
            
            for (j in names(raw_status_info2[[i]])) {
              
              rawfile <- raw_status_info2[[i]][[j]]$filename
              
              if (length(rawfile)>0){
                
                tryCatch({
                  
                  system(paste0(R.home(),"/bin/Rscript ",script_position,"/etc/dep/bg_script_search.R '",j,"' '",script_position,"'"),wait = T)
                  
                }, error = function(e) {
                  
                  cat("Error in sourcing bg_script_search: ", e$message, "\n")
                  
                })
                
              }
              
            }
            
          }
          
        }
        
        raw_status_info <<- get_raw_status()
        
      } else {
        
        for (i in names(raw_status_info2)) {
          
          if (!identical(names(raw_status_info[[i]]),names(raw_status_info2[[i]]))) {
            
            extra_dir2 <- setdiff(names(raw_status_info2[[i]]), names(raw_status_info[[i]]))
            
            if (length(extra_dir2)>0) {
              
              for (j in extra_dir2) {
                
                rawfile <- raw_status_info2[[i]][[j]]$filename
                
                if (length(rawfile)>0){
                  
                  tryCatch({
                    
                    system(paste0(R.home(), "/bin/Rscript ", script_position, "/etc/dep/bg_script_search.R '", j, "' '", script_position, "'"), wait = T)
                    
                  }, error = function(e) {
                    
                    cat("Error in sourcing bg_script_search: ", e$message, "\n")
                    
                  })
                  
                }
                
              }
              
            }
            
          } else {
            
            for (j in names(raw_status_info2[[i]])) {
              
              tryCatch({
                
                output_dir<-paste0(j,"/diann_result")
                
                if (file.exists(paste0(output_dir,"/time_series_data.rda"))) {
                  
                  rawfile_time <- raw_status_info2[[i]][[j]]$filename
                  
                  load(paste0(output_dir,"/time_series_data.rda"))
                  
                  diff_rawfile <- setdiff(str_extract(rawfile_time, "20[0-9]{6}.*\\.(d|mzML|raw)$")%>%str_replace("\\.(d|mzML|raw)$",""), 
                                          str_extract(time_series_data$File.Name, "20[0-9]{6}.*\\.(d|mzML|raw)$")%>%str_replace("\\.(d|mzML|raw)$",""))
                  
                  if (length(diff_rawfile)>0) {
                    
                    if (sum(!is.na(diff_rawfile))==length(diff_rawfile)){
                      
                      system(paste0(R.home(), "/bin/Rscript ", script_position, "/etc/dep/bg_script_search.R '", j, "' '", script_position, "'"), wait = T)
                      
                    }
                    
                  }
                  
                }else{
                  
                  system(paste0(R.home(), "/bin/Rscript ", script_position, "/etc/dep/bg_script_search.R '", j, "' '", script_position, "'"), wait = T)
                  
                }
                
              }, error = function(e) {
                
                cat("Error in sourcing bg_script_search: ", e$message, "\n")
                
              })
              
            }
            
          }
          
        }
        
      }
      
    },error=function(e){
      
      ""
      
    })
    
    qc_status <- 0
    
    raw_status_info <- raw_status_info2
    
    save(qc_status, raw_status_info, file=paste0(script_position,"/etc/dep/qc_status0.rda"))
    
  }
  
} else {
  
  qc_status <- 0
  
  raw_status_info <<- get_raw_status()
  
  save(qc_status, raw_status_info, file = paste0(script_position, "/etc/dep/qc_status0.rda"))
  
}