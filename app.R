library(shiny)
library(dplyr)
library(lubridate)
library(DBI)
library(RSQLite)
library(sodium)
library(shinyWidgets)
library(DT)
library(shinyBS)
library(shinyalert)
library(shinyjs)
library(bs4Dash)
library(waiter)
library(echarts4r)
library(RColorBrewer)
library(shinyFiles)
library(highcharter)
library(stringr)
library(readr)
library(tidyverse)
library(reshape2)
library(data.table)
library(plotly)

path_prefix1 <- paste0(Sys.getenv("HOME"),"/mnt/os2/shiny-server/ms_monitor")
# path_prefix1 <- paste0(Sys.getenv("HOME"),"/mnt/back/shiny-server/ms_monitor")

# connect to, or setup and connect to local SQLite db
if (file.exists("db/sessionids_db")) {
  db <- dbConnect(SQLite(), "db/sessionids_db")
} else {
  db <- dbConnect(SQLite(), "db/sessionids_db")
  dbCreateTable(db, "sessionids", c(user = "TEXT", sessionid = "TEXT", login_time = "TEXT"))
}

# a user who has not visited the app for this many days
# will be asked to login with user name and password again
cookie_expiry <- 7 # Days until session expires

# This function must accept two parameters: user and sessionid. It will be called whenever the user
# successfully logs in with a password.  This function saves to your database.

add_sessionid_to_db <- function(user, sessionid, conn = db) {
  tibble(user = user, sessionid = sessionid, login_time = as.character(now())) %>%
    dbWriteTable(conn, "sessionids", ., append = TRUE)
}

# This function must return a data.frame with columns user and sessionid  Other columns are also okay
# and will be made available to the app after log in as columns in credentials()$user_auth

get_sessionids_from_db <- function(conn = db, expiry = cookie_expiry) {
  dbReadTable(conn, "sessionids") %>%
    mutate(login_time = ymd_hms(login_time)) %>%
    as_tibble() %>%
    filter(login_time > now() - days(expiry))
}

user_base <- readRDS(paste0(path_prefix1, "/db/user_base.rds"))

ui <- bs4DashPage(
  
  preloader = list(html = tagList(spin_1(), "Loading ..."), color = "#343a40"),
  dark = F,
  fullscreen = TRUE,
  scrollToTop = TRUE,
  header = bs4DashNavbar(title = "质谱管理系统", fixed = TRUE, div(class = "d-flex w-100 justify-content-between",div(class = "ml-auto",textOutput("username",inline = T), shinyauthr::logoutUI(id = "logout",style = "color: green;")))),
  
  sidebar = bs4DashSidebar(
    fixed = TRUE,
    skin = "light",
    status = "primary",
    id = "sidebar",
    bs4SidebarMenu(
      id = "current_tab",
      flat = FALSE,
      compact = FALSE,
      childIndent = TRUE,
      bs4SidebarHeader("Menu"),
      # bs4SidebarMenuItem("机时监控",
      #                    tabName = "monitor",
      #                    icon = icon("sliders")),
      # bs4SidebarMenuItem("机时可视化",
      #                    badgeLabel = "New",
      #                    badgeColor = "success",
      #                    tabName = "monitor_visual",
      #                    icon = icon("laptop-code")),
      bs4SidebarMenuItem("自动化质控",
                         badgeColor = "success",
                         tabName = "auto_qc",
                         icon = icon("linux"))
      # bs4SidebarMenuItem("Ubibot监控",
      #                    badgeLabel = "New",
      #                    badgeColor = "success",
      #                    tabName = "ubibot",
      #                    icon = icon("chart-simple"))
    )
  ),
  
  body = bs4DashBody(
    shinyjs::useShinyjs(),
    tags$head(
      tags$style(HTML("
        #login-button {
          color: green !important;
        }
      "))
    ),
    shinyauthr::loginUI(id = "login", cookie_expiry = cookie_expiry),
    # setup output to show user info after login
    useShinyalert(force = TRUE),
    tabItems(
      # tabItem(tabName = "monitor",uiOutput("monitor")),
      # tabItem(tabName = "monitor_visual",uiOutput("monitor_visual")),
      tabItem(tabName = "auto_qc",uiOutput("auto_qc"))
      # tabItem(tabName = "ubibot",uiOutput("ubibot"))
    )
  )
  
)

server <- function(input, output, session) {
  
  # call the logout module with reactive trigger to hide/show
  logout_init <- shinyauthr::logoutServer(
    id = "logout",
    active = reactive(credentials()$user_auth)
  )
  
  # call login module supplying data frame, user and password cols
  # and reactive trigger
  credentials <- shinyauthr::loginServer(
    id = "login",
    data = user_base,
    user_col = user,
    pwd_col = password,
    cookie_logins = TRUE,
    sessionid_col = sessionid,
    cookie_getter = get_sessionids_from_db,
    cookie_setter = add_sessionid_to_db,
    sodium_hashed = TRUE,
    reload_on_logout = TRUE,
    log_out = reactive(logout_init())
  )
  
  # pulls out the user information returned from login module
  user_info <- reactive({
    credentials()$info
  })
  
  output$username <- renderText({
    
    paste("Logged in as:", user_info()$name)
    
  })
  
  rv <- reactiveValues()
  
  # source(paste0(path_prefix1, "/etc/dep/monitor_function.R"), local = TRUE)
  # source(paste0(path_prefix1, "/etc/dep/monitor_visual_function.R"), local = TRUE)
  source(paste0(path_prefix1, "/etc/dep/auto_qc_function.R"), local = TRUE)
  # source(paste0(path_prefix1, "/etc/dep/ubibot_function.R"), local = TRUE)
  
}

shinyApp(ui = ui, server = server)
