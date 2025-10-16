library(cronR)

# Search ----
# system(paste0(R.home(),"/bin/Rscript '",Sys.getenv("HOME"),"/mnt/os2/shiny-server/ms_monitor/etc/dep/bg_script.R'  >> '",Sys.getenv("HOME"),"/mnt/os2/shiny-server/ms_monitor/etc/dep/bg_script.log' 2>&1"), wait = F)
# system(paste0(R.home(),"/bin/Rscript '",Sys.getenv("HOME"),"/shiny-server/ms_monitor/etc/dep/bg_script_cohort.R'  >> '",Sys.getenv("HOME"),"/shiny-server/ms_monitor/etc/dep/bg_script_cohort.log' 2>&1"), wait = F)

f = paste0(Sys.getenv("HOME"),"/mnt/back/shiny-server/ms_monitor/etc/dep/bg_script.R")
cmd <- cron_rscript(f)
# cmd <- cron_rscript(f,rscript_log =NULL)
cronR::cron_add(command = cmd, frequency = 'minutely', id = 'ms_monitor_qc0', description = 'ms_monitor_qc', tags = c('lab', 'xyz'),ask=F)
cronR::cron_rm(id="ms_monitor_qc0",ask=FALSE)

f = paste0(Sys.getenv("HOME"),"/mnt/back/shiny-server/ms_monitor/etc/dep/bg_script2.R")
cmd <- cron_rscript(f)
# cmd <- cron_rscript(f,rscript_log =NULL)
cronR::cron_add(command = cmd, frequency = 'minutely', id = 'ms_monitor_qc', description = 'ms_monitor_qc', tags = c('lab', 'xyz'),ask=F)
cronR::cron_rm(id="ms_monitor_qc",ask=FALSE)

f = paste0(Sys.getenv("HOME"),"/shiny-server/ms_monitor/etc/dep/bg_script2.R")
cmd <- cron_rscript(f)
# cmd <- cron_rscript(f,rscript_log =NULL)
cronR::cron_add(command = cmd, frequency = 'minutely', id = 'ms_monitor_qc', description = 'ms_monitor_qc', tags = c('lab', 'xyz'),ask=F)
cronR::cron_rm(id="ms_monitor_qc",ask=FALSE)

# Ubibot ----
f=paste0(Sys.getenv("HOME"),"/mnt/os2/shiny-server/ms_monitor/etc/dep/ubibot_monitor.R")
cmd <- cron_rscript(f)
# cmd <- cron_rscript(f,rscript_log =NULL)
cronR::cron_add(command = cmd, frequency = '*/10 * * * *', id = 'ubibot_monitor', description = 'ubibot_monitor', tags = c('lab', 'xyz'),ask=F)

cronR::cron_rm(id="ubibot_monitor",ask=FALSE)
cronR::cron_ls()
cronR::cron_clear(ask=FALSE)