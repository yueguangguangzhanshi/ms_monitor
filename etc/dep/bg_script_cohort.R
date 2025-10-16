metr_pkgs<-c('RSQLite','tidyverse','stringr','DBI','readr','reshape2',"data.table",'highcharter','DT','plotly')

for(i in 1:length(metr_pkgs)){
  
  library(metr_pkgs[i], character.only = TRUE)
  
}

auto.file1 <- "/home/biognosis/mnt/auto_qc_cohort"
fasta_file<-"/home/biognosis/mnt/auto_qc_cohort/huamn_lib.predicted.speclib"
site.position <- "/home/biognosis/shiny-server/ms_monitor"

large.scale.value <- 30
wait.time <- 10*60

# source(paste0(site.position,'/etc/dep/global.R'), local = TRUE)

get_raw_status <- function(){
  
  monitor_dir_old<-list.dirs(auto.file1,recursive = F,full.names = T)
  
  raw_status <- list()
  
  for (x in monitor_dir_old) {
    
    raw_status[[x]] <- list()
    
    subfolder<-list.dirs(x,recursive = F,full.names = T)
    
    for (y in subfolder) {
      
      raw_status[[x]][[y]] <- list.files(y,pattern = "\\.(raw|d|mzML)$",include.dirs = T,recursive = F,full.names = T)
      
    }
    
  }
  
  return(raw_status)
  
}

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
      file.info(x)$size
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

get_raw_status2 <- function(){
  
  monitor_dir_old <- list.dirs(auto.file1, recursive = FALSE, full.names = TRUE)
  
  raw_status <- list()
  
  for (x in monitor_dir_old) {
    
    raw_status[[x]] <- list()
    
    subfolder <- list.dirs(x, recursive = FALSE, full.names = TRUE)
    
    for (y in subfolder) {
      
      # 获取满足模式的文件列表
      files_or_dirs <- list.files(y, pattern = "\\.(raw|d|mzML)$", include.dirs = TRUE, recursive = FALSE, full.names = TRUE)
      
      # 新建一个列表来存储文件/目录大小
      sizes <- list()
      
      for (f in files_or_dirs) {
        # 获取每个文件/目录的大小并存储
        sizes[[f]] <- getSize(f)
      }
      
      # 将计算出的大小列表分配给对应的子目录
      raw_status[[x]][[y]] <- do.call(rbind,sizes)%>%as.data.frame%>%tibble::rownames_to_column("filename")
    }
    
  }
  
  return(raw_status)
  
}

raw_status <- get_raw_status()

raw_status_info <- get_raw_status2()

repeat({
  
  tryCatch({
    
    raw_status_info2 <- get_raw_status2()
    
    if (!identical(raw_status_info,raw_status_info2)) {
      
      raw_status_info3 <- 0
      
      while (!identical(raw_status_info2,raw_status_info3)) {
        
        raw_status_info2 <- get_raw_status2()
        
        Sys.sleep(wait.time)
        
        raw_status_info3 <- get_raw_status2()
        
      }
      
      if (length(names(raw_status_info))<length(names(raw_status_info2))) {
        
        extra_dir1 <- setdiff(names(raw_status_info2), names(raw_status_info))
        
        for (i in extra_dir1) {
          
          for (j in names(raw_status_info2[[i]])) {
            
            rawfile<-list.files(j,pattern = "\\.(raw|d|mzML)$",include.dirs = T,recursive = F,full.names = T)
            
            if (length(rawfile)>0){
              
              tryCatch({
                
                system(paste0(R.home(),"/bin/Rscript ",site.position,"/etc/dep/bg_script_search_cohort.R '",j,"' '",site.position,"'"),wait = F)
                
              }, error = function(e) {
                
                cat("Error in sourcing bg_script_search: ", e$message, "\n")
                
              })
              
            }
            
          }
          
        }
        
        raw_status <<- get_raw_status()
        
        raw_status_info <<- get_raw_status2()
        
      } else {
        
        for (i in names(raw_status_info2)) {
          
          if (length(names(raw_status_info[[i]]))<length(names(raw_status_info2[[i]]))) {
            
            extra_dir2 <- setdiff(names(raw_status_info2[[i]]), names(raw_status_info[[i]]))
            
            for (j in extra_dir2) {
              
              rawfile<-list.files(j,pattern = "\\.(raw|d|mzML)$",include.dirs = T,recursive = F,full.names = T)
              
              if (length(rawfile)>0){
                
                tryCatch({
                  
                  system(paste0(R.home(),"/bin/Rscript ",site.position,"/etc/dep/bg_script_search_cohort.R '",j,"' '",site.position,"'"),wait = F)
                  
                }, error = function(e) {
                  
                  cat("Error in sourcing bg_script_search: ", e$message, "\n")
                  
                })
                
              }
              
            }
            
          } else {
            
            for (j in names(raw_status_info[[i]])) {
              
              rawfile<-list.files(j,pattern = "\\.(raw|d|mzML)$",include.dirs = T,recursive = F,full.names = T)
              
              extra_data <- c(setdiff(rawfile, raw_status[[i]][[j]]),setdiff(raw_status[[i]][[j]],rawfile))
              
              if (length(extra_data)>0){
                
                tryCatch({
                  
                  system(paste0(R.home(),"/bin/Rscript ",site.position,"/etc/dep/bg_script_search_cohort.R '",j,"' '",site.position,"'"),wait = F)
                  
                }, error = function(e) {
                  
                  cat("Error in sourcing bg_script_search: ", e$message, "\n")
                  
                })
                
              }
              
            }
            
          }
          
        }
        
        raw_status <<- get_raw_status()
        
        raw_status_info <<- get_raw_status2()
        
      }
      
    }
    
  },error=function(e){
    
    ""
    
  })
  
})
