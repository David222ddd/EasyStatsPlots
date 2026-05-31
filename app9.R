# app.R —
# ============================================================-

library(shiny)
library(bs4Dash)
library(thematic)
library(waiter)
library(DT)
library(readr)
library(MASS)
library(dplyr)
library(tidyr)
library(bregr)
library(visreg)
library(survival)
library(ggplot2)
library(openxlsx)
library(readxl)
library(plotly)
library(shinyjs)
library(stats)
library(exact2x2)
library(rcompanion)
library(viridis)
library(shinyWidgets)
library(rlang)
library(corrplot)
library(Hmisc)
library(irr)
library(psych)
library(colourpicker)
library(ggforce)
library(httr)
library(jsonlite)
library(shiny.i18n)

i18n <- Translator$new(translation_json_path = "translations/translation.json")
i18n$set_translation_language("en")   # 默认语言

# —— 辅助函数：从 i18n$t() 的返回值中提取纯字符串 ——
# 兼容 shiny.i18n 的两种返回模式：纯字符串 / shiny.tag (JS 模式)
i18n_str <- function(key) {
  res <- i18n$t(key)
  if (inherits(res, "shiny.tag")) {
    ch <- res$children
    if (length(ch) >= 1 && is.character(ch[[1]])) return(ch[[1]])
    return(key)
  }
  as.character(res)[1]
}

thematic_shiny()


# ==================== 数据清洗函数 ====================
clean_dataframe <- function(df) {
  na_strings <- c("", "NA", "'--", "--", "Unknown", "Not Reported", "Not available", "null", "NULL")
  df <- df %>%
    mutate(across(where(is.character), ~ ifelse(.x %in% na_strings, NA_character_, .x)))
  
  missing_pct <- colMeans(is.na(df))
  high_na_cols <- names(missing_pct[missing_pct > 0.7])
  if (length(high_na_cols) > 0) df <- df %>% dplyr::select(-any_of(high_na_cols))
  
  single_val_cols <- names(df)[sapply(df, function(x) {
    if (is.numeric(x)) length(unique(x[!is.na(x)])) <= 1
    else length(unique(x[!is.na(x)])) <= 1
  })]
  if (length(single_val_cols) > 0) df <- df %>% dplyr::select(-any_of(single_val_cols))
  
  df <- df %>%
    mutate(across(where(is.character), function(x) {
      levs <- sort(unique(x[!is.na(x)]))
      if (length(levs) > 20) {
        top_levs <- names(sort(table(x), decreasing = TRUE)[1:20])
        x <- ifelse(x %in% top_levs, x, "Other")
      }
      factor(x)
    }))
  
  colnames(df) <- make.names(colnames(df))
  df
}

# ============================================================-
# 定义内置数据集（支持 CSV 和 TSV）
# ============================================================-
data_dir <- "data"
built_in_datasets <- list()

data_files <- list.files(data_dir, pattern = "\\.(csv|tsv|txt)$", full.names = TRUE)

if (length(data_files) > 0) {
  for (file in data_files) {
    name <- tools::file_path_sans_ext(basename(file))
    ext <- tolower(tools::file_ext(file))
    if (ext == "csv") {
      df <- readr::read_csv(file, show_col_types = FALSE, na = c("", "NA", "'--", "--", "Unknown", "Not Reported"))
    } else {
      df <- readr::read_tsv(file, show_col_types = FALSE, na = c("", "NA", "'--", "--", "Unknown", "Not Reported"))
    }
    df <- clean_dataframe(df) %>% mutate(across(where(is.character), as.factor))
    built_in_datasets[[name]] <- df
  }
} else {
  built_in_datasets <- list(
    "TCGA-BRCA (Simulated)" = data.frame(
      age = round(runif(200, 30, 85)),
      stage = factor(sample(c("I","II","III","IV"), 200, replace = TRUE), ordered = TRUE),
      er_status = factor(sample(c("Positive","Negative"), 200, replace = TRUE)),
      vital_status = factor(sample(c("Alive","Dead"), 200, replace = TRUE)),
      days_to_followup = round(runif(200, 10, 5000))
    )
  )
}

# ============================================================-
# 颜色系统
# ============================================================-
turbo_colors <- viridis::turbo(200)

custom_colors <- list(
  "Mint"     = c("#E8F5E9", "#81C784", "#2E7D32"),
  "Cherry"   = c("#FFE4EC", "#FFB7C5", "#E91E63"),
  "Ocean"    = c("#E3F2FD", "#64B5F6", "#0D47A1"),
  "Lemon"    = c("#FFF9C4", "#FFF176", "#FDD835"),
  "Lavender" = c("#F3E5F5", "#CE93D8", "#8E24AA"),
  "Coral"    = c("#FFE0B2", "#FFB74D", "#F4511E")
)

default_selected <- turbo_colors[c(20, 70, 180)]

# ==================== 使用说明流程图辅助函数 ====================
guide_header <- function(icon_name, title, subtitle) {
  div(class = "guide-header",
      div(class = "gh-icon", icon(icon_name)),
      div(
        h4(title),
        p(subtitle)
      )
  )
}

guide_step <- function(n, icon_name, title, ..., sublist = NULL) {
  div(class = "guide-step",
      div(class = "gs-num", n),
      div(class = "gs-body",
          div(class = "gs-title", icon(icon_name), title),
          p(class = "gs-desc", ...),
          if (!is.null(sublist)) {
            tags$ul(class = "guide-sublist",
                    lapply(sublist, function(x) {
                      if (inherits(x, c("shiny.tag", "shiny.tag.list", "html"))) {
                        tags$li(x)            # 已是 tag → 直接放入 <li>
                      } else {
                        tags$li(HTML(x))      # 普通字符串 → HTML 包装后放入 <li>
                      }
                    })
            )
          }
      )
  )
}

guide_tip <- function(...) {
  div(class = "guide-tip",
      div(class = "gt-icon", icon("lightbulb")),
      div(class = "gt-text", ...)
  )
}

# ==================== 颜色多选下拉模块 ====================
colourMultiPickerDropdownUI <- function(id, label = NULL, selected = default_selected) {
  ns <- NS(id)
  div(
    class = "color-multi-picker",
    if (!is.null(label)) {
      tags$div(
        style = "display: inline-flex; align-items: center; gap: 5px; margin-bottom: 5px;",
        tags$label(label, style = "margin-bottom: 0; font-weight: bold;"),
        tags$span(
          icon("question-circle"),
          style = "cursor: help; color: #6c757d; background: rgba(0,0,0,0.1); border-radius: 50%; padding: 2px; font-size: 14px; width: 18px; height: 18px; display: inline-flex; align-items: center; justify-content: center;",
          title = i18n_str("可通过点击色块或单击\"Backspace\"键删除色块")
        )
      )
    },
    dropdownButton(
      inputId = ns("dropdown"),
      label = div(
        style = "display: inline-flex; align-items: center; gap: 5px;",
        icon("palette"),
        i18n_str("选择颜色")
      ),
      status = "default",
      icon = NULL,
      size = "sm",
      circle = FALSE,
      right = TRUE,
      div(
        style = "padding: 10px; min-width: 240px;",
        h6(i18n_str("已选颜色"), style = "margin-top: 0; margin-bottom: 8px;"),
        div(
          id = ns("preview_container"),
          class = "swatch-container",
          style = "display: flex; gap: 4px; flex-wrap: wrap; margin-bottom: 12px;",
          tabindex = "0",
          uiOutput(ns("swatches_ui"))
        ),
        hr(),
        h6(i18n_str("添加新颜色"), style = "margin-top: 0;"),
        colourInput(
          inputId = ns("custom_color"),
          label = NULL,
          value = "#000000",
          palette = "square",
          allowedCols = TRUE,
          showColour = "background"
        ),
        div(
          style = "display: flex; gap: 10px; margin-top: 10px;",
          actionButton(ns("add_color"), i18n_str("添加"), class = "btn-sm btn-primary", style = "flex: 1;"),
          actionButton(ns("close_btn"), i18n_str("关闭"), class = "btn-sm btn-secondary", style = "flex: 1;")
        )
      )
    )
  )
}

colourMultiPickerDropdownServer <- function(id, initial_colors = default_selected, reset_trigger = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    colors <- reactiveVal(initial_colors)
    
    output$swatches_ui <- renderUI({
      cols <- colors()
      if (length(cols) == 0) return(NULL)
      tagList(
        lapply(seq_along(cols), function(i) {
          col <- cols[i]
          div(
            class = "selected-swatch",
            style = sprintf("width: 28px; height: 28px; background-color: %s; cursor: pointer; border: 1px solid #ccc; border-radius: 3px;", col),
            `data-index` = i,
            `data-color` = col,
            onclick = sprintf("Shiny.setInputValue('%s', {action: 'remove', index: %d}, {priority: 'event'});", session$ns("swatch_click"), i)
          )
        })
      )
    })
    
    observeEvent(input$add_color, {
      new_col <- input$custom_color
      current <- colors()
      if (!(new_col %in% current)) {
        colors(c(current, new_col))
      }
    })
    
    observeEvent(input$swatch_click, {
      action <- input$swatch_click$action
      if (action == "remove") {
        idx <- input$swatch_click$index
        current <- colors()
        if (idx <= length(current)) {
          colors(current[-idx])
        }
      }
    })
    
    observe({
      container_id <- session$ns("preview_container")
      full_input_id <- session$ns("backspace")
      js_code <- sprintf('
        (function() {
          var container = document.getElementById("%s");
          if (container && !container._backspaceListener) {
            container._backspaceListener = function(e) {
              if (e.key === "Backspace") {
                e.preventDefault();
                Shiny.setInputValue("%s", true, {priority: "event"});
              }
            };
            container.addEventListener("keydown", container._backspaceListener);
          }
        })();
      ', container_id, full_input_id)
      shinyjs::runjs(js_code)
    })
    
    observeEvent(input$backspace, {
      current <- colors()
      if (length(current) > 0) {
        colors(current[-length(current)])
      }
    })
    
    observeEvent(input$close_btn, {
      shinyjs::runjs(sprintf('$("#%s").dropdown("toggle");', session$ns("dropdown")))
    })
    
    observeEvent(reset_trigger(), {
      colors(initial_colors)
    }, ignoreNULL = TRUE)
    
    return(colors)
  })
}

# ============================================================-
# UI 部分----
# ============================================================-
ui <- dashboardPage(
  header = dashboardHeader(
    title = "ESP-EasyStatsPlots",
    fixed = TRUE
  ),
  
  sidebar = dashboardSidebar(
    id = "tabs",
    skin = "light",
    status = "primary",
    sidebarMenu(
      menuItem(i18n$t("Home 主页"),              tabName = "home",         icon = icon("home")),
      menuItem(i18n$t("About 关于页"),           tabName = "about",        icon = icon("info-circle")),
      menuItem(i18n$t("Help 帮助页"),            tabName = "help",         icon = icon("question-circle")),
      menuItem(i18n$t("描述性统计"),             tabName = "descriptive",  icon = icon("chart-bar")),
      menuItem(i18n$t("定性资料分析"),           tabName = "qualitative",  icon = icon("clipboard-list")),
      menuItem(i18n$t("定量资料分析"),           tabName = "quantitative", icon = icon("calculator")),
      menuItem(i18n$t("相关性分析"),             tabName = "correlation",  icon = icon("project-diagram")),
      menuItem(i18n$t("一致性检验"),             tabName = "consistency",  icon = icon("check-circle")),
      
      menuItem(i18n$t("生存数据与回归分析"),     tabName = "survival",     icon = icon("hourglass"))
    ),
    # —— 语言切换器 ——
    div(style = "padding: 12px 18px 6px 18px; border-top: 1px solid rgba(0,0,0,0.06); margin-top: 8px;",
        tags$label(icon("globe"), " ", i18n$t("语言"),
                   style = "font-size: 0.82rem; font-weight: 600; color: #4a5568; margin-bottom: 4px;"),
        selectInput(
          inputId  = "selected_language",
          label    = NULL,
          choices  = c("中文" = "cn", "English" = "en", "日本語" = "ja"),
          selected = "en",
          width    = "100%"
        )
    )
  ),
  
  controlbar = dashboardControlbar(
    skinSelector(),
    skin = "light",
    pinned = TRUE
  ),
  
  footer = dashboardFooter(
    fixed = FALSE,
    left = "© 2025-2026 ESP-EasyStatsPlots",
    right = "Powered by Weiyuntian Dai"
  ),
  
  body = dashboardBody(
    shiny.i18n::usei18n(i18n),
    useShinyjs(),
    tags$style(HTML("
  .swatch-container:focus {
    border-color: #80bdff;
    box-shadow: 0 0 0 0.2rem rgba(0,123,255,.25);
  }
  .desc-sidebar-scroll, .qual-sidebar-scroll {
    overflow-x: visible !important;
    overflow-y: auto;
  }
  .desc-sidebar-scroll .dropdown-menu, .qual-sidebar-scroll .dropdown-menu {
    max-width: none !important;
    width: auto !important;
    min-width: 240px;
  }
  .color-picker-menu {
    width: 280px !important;
    max-width: 280px !important;
    min-width: 280px !important;
  }
  .color-grid {
    display: flex;
    flex-wrap: wrap;
    gap: 5px;
    justify-content: flex-start;
  }
  .color-swatch {
    position: relative;
    width: 30px !important;
    height: 30px !important;
    flex-shrink: 0;
  }
  .dropdown-toggle {
  display: block !important;
  width: 100% !important;
  }
  .dropdown-toggle span:not(.caret) {
  display: block !important;
  width: 100% !important;
  white-space: normal !important;
  }
  .desc-sidebar-scroll {
    overflow-y: auto;
    padding-right: 5px;
  }
  #desc_right_content { height: auto; }
  .qual-sidebar-scroll { height: 800px; overflow-y: auto; padding-right: 5px; }
  .swatch-container {
    display: flex !important;
    flex-direction: row !important;
    flex-wrap: wrap !important;
    gap: 4px;
    min-height: 34px;
    min-width: 180px;
    align-items: center !important;
  }
  .selected-swatch {
    flex: 0 0 auto !important;
    width: 28px;
    height: 28px;
    border-radius: 3px;
    border: 1px solid #ccc;
    cursor: pointer;
  }
  .selected-swatch:hover {
    opacity: 0.8;
    transform: scale(1.02);
  }
  /* ==================== 使用说明流程图样式 ==================== */
  .guide-container {
    padding: 18px 10px 10px 10px;
  }
  .guide-header {
    background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
    color: #fff;
    padding: 16px 22px;
    border-radius: 10px;
    margin-bottom: 24px;
    display: flex;
    align-items: center;
    gap: 14px;
    box-shadow: 0 4px 14px rgba(102, 126, 234, 0.25);
  }
  .guide-header .gh-icon {
    font-size: 1.8rem;
    background: rgba(255, 255, 255, 0.18);
    width: 46px;
    height: 46px;
    border-radius: 12px;
    display: flex;
    align-items: center;
    justify-content: center;
    flex-shrink: 0;
  }
  .guide-header h4 {
    margin: 0 0 4px 0;
    font-weight: 600;
    font-size: 1.15rem;
    color: #fff;
  }
  .guide-header p {
    margin: 0;
    font-size: 0.83rem;
    color: rgba(255, 255, 255, 0.88);
  }
  .guide-flow {
    position: relative;
    padding-left: 8px;
  }
  .guide-step {
    position: relative;
    display: flex;
    gap: 14px;
    margin-bottom: 16px;
    padding-left: 4px;
  }
  .guide-step:last-child { margin-bottom: 0; }
  .guide-step::before {
    content: '';
    position: absolute;
    left: 22px;
    top: 46px;
    bottom: -16px;
    width: 2px;
    background: linear-gradient(to bottom, #c3cfe2, transparent);
    z-index: 0;
  }
  .guide-step:last-child::before { display: none; }
  .guide-step .gs-num {
    flex-shrink: 0;
    width: 44px;
    height: 44px;
    border-radius: 50%;
    background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
    color: #fff;
    display: flex;
    align-items: center;
    justify-content: center;
    font-weight: 600;
    font-size: 1rem;
    box-shadow: 0 3px 8px rgba(102, 126, 234, 0.3);
    position: relative;
    z-index: 1;
  }
  .guide-step .gs-body {
    flex: 1;
    background: #fff;
    border: 1px solid #eef0f5;
    border-left: 3px solid #667eea;
    border-radius: 8px;
    padding: 12px 16px;
    transition: all 0.2s ease;
  }
  .guide-step .gs-body:hover {
    border-left-color: #764ba2;
    box-shadow: 0 3px 10px rgba(102, 126, 234, 0.1);
    transform: translateX(2px);
  }
  .guide-step .gs-title {
    font-weight: 600;
    font-size: 0.96rem;
    color: #2d3748;
    margin: 0 0 4px 0;
    display: flex;
    align-items: center;
    gap: 8px;
  }
  .guide-step .gs-title i { color: #667eea; font-size: 0.9rem; }
  .guide-step .gs-desc {
    font-size: 0.85rem;
    color: #5a6378;
    line-height: 1.6;
    margin: 0;
  }
  .guide-step .gs-desc code,
  .guide-step .gs-desc .gs-kbd {
    background: #f3f4f8;
    color: #667eea;
    padding: 1px 6px;
    border-radius: 4px;
    font-size: 0.82rem;
    font-weight: 500;
  }
  .guide-sublist {
    margin: 6px 0 0 0;
    padding-left: 16px;
    font-size: 0.82rem;
    color: #5a6378;
    line-height: 1.65;
  }
  .guide-sublist li { margin-bottom: 2px; }
  .guide-tip {
    margin-top: 22px;
    padding: 12px 16px;
    background: linear-gradient(90deg, #fff9e6 0%, #fffdf5 100%);
    border-left: 4px solid #f6ad55;
    border-radius: 6px;
    display: flex;
    gap: 12px;
    align-items: flex-start;
  }
  .guide-tip .gt-icon { color: #ed8936; font-size: 1.1rem; margin-top: 2px; flex-shrink: 0; }
  .guide-tip .gt-text { font-size: 0.85rem; color: #744210; line-height: 1.55; }
  .guide-tip .gt-text b { color: #975a16; }
")),
    tags$script(HTML("
      function adjustDescSidebarHeight() {
        setTimeout(function() {
          var rightHeight = $('#desc_right_content').outerHeight(true);
          $('#desc_left_scroll').css('height', rightHeight + 'px');
        }, 50);
      }
      $(document).ready(function() {
        adjustDescSidebarHeight();
        setTimeout(function() { adjustDescSidebarHeight(); }, 500);
        $(window).resize(function() { adjustDescSidebarHeight(); });
        $(document).on('shiny:value', function(event) {
          if (event.name === 'value_boxes' || event.name === 'plot_histogram' || 
              event.name === 'plot_boxplot' || event.name === 'plot_density') {
            adjustDescSidebarHeight();
          }
        });
        Shiny.addCustomMessageHandler('adjustDescSidebar', function() {
          adjustDescSidebarHeight();
        });
      });
    ")),
    tabItems(
      # ============================================================-
      ## 1. Home 主页----
      # ============================================================-
      tabItem(
        tabName = "home",
        
        # —— 自定义CSS样式 ——
        tags$style(HTML("
          .hero-banner {
            background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
            color: #fff;
            border-radius: 12px;
            padding: 40px 35px 30px 35px;
            margin-bottom: 20px;
            position: relative;
            overflow: hidden;
          }
          .hero-banner::before {
            content: '';
            position: absolute;
            top: -50%;
            right: -20%;
            width: 400px;
            height: 400px;
            background: rgba(255,255,255,0.06);
            border-radius: 50%;
          }
          .hero-banner h1 {
            font-size: 2rem;
            font-weight: 700;
            margin-bottom: 8px;
          }
          .hero-banner .subtitle {
            font-size: 1.05rem;
            opacity: 0.92;
            margin-bottom: 18px;
          }
          .hero-banner .badge-version {
            background: rgba(255,255,255,0.22);
            padding: 4px 14px;
            border-radius: 20px;
            font-size: 0.82rem;
            font-weight: 500;
          }
          .module-card {
            background: #fff;
            border-radius: 10px;
            padding: 22px 18px;
            text-align: center;
            transition: all 0.25s ease;
            border: 1px solid #eef0f5;
            cursor: pointer;
            height: 100%;
            min-height: 185px;
            display: flex;
            flex-direction: column;
            align-items: center;
            justify-content: center;
          }
          .module-card:hover {
            transform: translateY(-4px);
            box-shadow: 0 8px 25px rgba(0,0,0,0.1);
            border-color: #667eea;
          }
          .module-card .mod-icon {
            font-size: 2.2rem;
            margin-bottom: 10px;
            width: 60px;
            height: 60px;
            border-radius: 14px;
            display: flex;
            align-items: center;
            justify-content: center;
          }
          .module-card h5 {
            font-weight: 600;
            font-size: 0.95rem;
            margin-bottom: 6px;
            color: #2d3748;
          }
          .module-card p {
            font-size: 0.78rem;
            color: #718096;
            margin: 0;
            line-height: 1.4;
          }
          .stat-card {
            background: #fff;
            border-radius: 10px;
            padding: 18px 20px;
            border: 1px solid #eef0f5;
            display: flex;
            align-items: center;
            gap: 15px;
          }
          .stat-card .stat-icon {
            width: 48px;
            height: 48px;
            border-radius: 12px;
            display: flex;
            align-items: center;
            justify-content: center;
            font-size: 1.3rem;
          }
          .stat-card .stat-value {
            font-size: 1.4rem;
            font-weight: 700;
            color: #2d3748;
            line-height: 1.2;
          }
          .stat-card .stat-label {
            font-size: 0.78rem;
            color: #a0aec0;
          }
          .workflow-step {
            text-align: center;
            padding: 15px 10px;
          }
          .workflow-step .step-num {
            width: 36px;
            height: 36px;
            border-radius: 50%;
            background: linear-gradient(135deg, #667eea, #764ba2);
            color: #fff;
            display: inline-flex;
            align-items: center;
            justify-content: center;
            font-weight: 700;
            font-size: 0.95rem;
            margin-bottom: 10px;
          }
          .workflow-step h6 {
            font-weight: 600;
            font-size: 0.9rem;
            margin-bottom: 4px;
            color: #2d3748;
          }
          .workflow-step p {
            font-size: 0.78rem;
            color: #718096;
            margin: 0;
          }
          .workflow-arrow {
            display: flex;
            align-items: center;
            justify-content: center;
            color: #cbd5e0;
            font-size: 1.5rem;
            padding-top: 20px;
          }
          .highlight-box {
            border-radius: 10px;
            padding: 20px;
            border: 1px solid #eef0f5;
            background: #fff;
          }
          .highlight-box h5 {
            font-weight: 600;
            margin-bottom: 12px;
            color: #2d3748;
          }
          .highlight-item {
            display: flex;
            align-items: flex-start;
            gap: 10px;
            margin-bottom: 10px;
          }
          .highlight-item i {
            margin-top: 3px;
            color: #48bb78;
          }
          .highlight-item span {
            font-size: 0.85rem;
            color: #4a5568;
            line-height: 1.5;
          }
        ")),
        
        # —— 1. 顶部 Hero 横幅 ——
        fluidRow(
          column(12,
                 div(class = "hero-banner",
                     fluidRow(
                       column(8,
                              h1(icon("chart-line", style = "margin-right: 10px;"), "ESP-EasyStatsPlots"),
                              div(class = "subtitle",
                                  i18n$t("面向医学与临床研究的一站式零代码交互统计分析平台 —— 涵盖描述统计、假设检验、相关性分析、一致性检验、回归建模与生存分析的完整工作流")
                              ),
                              span(class = "badge-version", icon("code-branch", style = "margin-right: 4px;"), "v0.1.0 · Beta"),
                              span(class = "badge-version", style = "margin-left: 8px;",
                                   icon("calendar-alt", style = "margin-right: 4px;"), textOutput("home_date_text", inline = TRUE))
                       ),
                       column(4, style = "text-align: right; padding-top: 10px;",
                              img(src = "logo.png", height = "130px", style = "border-radius: 10px; box-shadow: 0 4px 15px rgba(0,0,0,0.2);")
                       )
                     )
                 )
          )
        ),
        
        # —— 2. 统计概览 ——
        fluidRow(
          column(3,
                 div(class = "stat-card",
                     div(class = "stat-icon", style = "background: #ebf4ff; color: #3182ce;", icon("cubes")),
                     div(
                       div(class = "stat-value", textOutput("home_n_modules", inline = TRUE)),
                       div(class = "stat-label", i18n$t("功能模块"))
                     )
                 )
          ),
          column(3,
                 div(class = "stat-card",
                     div(class = "stat-icon", style = "background: #f0fff4; color: #38a169;", icon("flask")),
                     div(
                       div(class = "stat-value", textOutput("home_n_methods", inline = TRUE)),
                       div(class = "stat-label", i18n$t("统计检验方法"))
                     )
                 )
          ),
          column(3,
                 div(class = "stat-card",
                     div(class = "stat-icon", style = "background: #fffaf0; color: #dd6b20;", icon("database")),
                     div(
                       div(class = "stat-value", textOutput("home_n_obs", inline = TRUE)),
                       div(class = "stat-label", i18n$t("内置数据观测数"))
                     )
                 )
          ),
          column(3,
                 div(class = "stat-card",
                     div(class = "stat-icon", style = "background: #faf5ff; color: #805ad5;", icon("columns")),
                     div(
                       div(class = "stat-value", textOutput("home_n_vars", inline = TRUE)),
                       div(class = "stat-label", i18n$t("内置数据变量数"))
                     )
                 )
          )
        ),
        
        br(),
        
        # —— 3. 功能模块概览卡片 ——
        fluidRow(
          column(12, h4(icon("th-large", style = "margin-right: 8px;"), i18n$t("功能模块"), style = "font-weight: 700; margin-bottom: 15px; color: #2d3748;"))
        ),
        fluidRow(
          column(2,
                 div(class = "module-card", id = "card_descriptive",
                     onclick = "Shiny.setInputValue('go_descriptive', Math.random(), {priority: 'event'});",
                     div(class = "mod-icon", style = "background: #ebf4ff; color: #3182ce;", icon("chart-bar")),
                     h5(i18n$t("描述性统计")),
                     p(i18n$t("直方图、箱线图、密度图；均值、中位数、标准差等汇总指标"))
                 )
          ),
          column(2,
                 div(class = "module-card", id = "card_qualitative",
                     onclick = "Shiny.setInputValue('go_qualitative', Math.random(), {priority: 'event'});",
                     div(class = "mod-icon", style = "background: #f0fff4; color: #38a169;", icon("clipboard-list")),
                     h5(i18n$t("定性资料分析")),
                     p(i18n$t("卡方检验、Fisher精确检验、McNemar检验、分层CMH检验等"))
                 )
          ),
          column(2,
                 div(class = "module-card", id = "card_quantitative",
                     onclick = "Shiny.setInputValue('go_quantitative', Math.random(), {priority: 'event'});",
                     div(class = "mod-icon", style = "background: #fffaf0; color: #dd6b20;", icon("calculator")),
                     h5(i18n$t("定量资料分析")),
                     p(i18n$t("t检验、ANOVA、Mann-Whitney U、Kruskal-Wallis及事后比较"))
                 )
          ),
          column(2,
                 div(class = "module-card", id = "card_correlation",
                     onclick = "Shiny.setInputValue('go_correlation', Math.random(), {priority: 'event'});",
                     div(class = "mod-icon", style = "background: #faf5ff; color: #805ad5;", icon("project-diagram")),
                     h5(i18n$t("相关性分析")),
                     p(i18n$t("Pearson/Spearman/Kendall相关、偏相关、热力图与散点图"))
                 )
          ),
          column(2,
                 div(class = "module-card", id = "card_consistency",
                     onclick = "Shiny.setInputValue('go_consistency', Math.random(), {priority: 'event'});",
                     div(class = "mod-icon", style = "background: #fff5f5; color: #e53e3e;", icon("check-circle")),
                     h5(i18n$t("一致性检验")),
                     p(i18n$t("Cronbach's \u03b1、Cohen/Fleiss Kappa、ICC、Bland-Altman分析"))
                 )
          ),
          column(2,
                 div(class = "module-card", id = "card_survival",
                     onclick = "Shiny.setInputValue('go_survival', Math.random(), {priority: 'event'});",
                     div(class = "mod-icon", style = "background: #fffff0; color: #d69e2e;", icon("hourglass")),
                     h5(i18n$t("回归与生存分析")),
                     p(i18n$t("线性/逻辑/Cox回归，森林图、列线图、生存曲线等"))
                 )
          )
        ),
        
        br(),
        
        # —— 4. 快速入门流程 ——
        fluidRow(
          column(12, h4(icon("shoe-prints", style = "margin-right: 8px;"), i18n$t("快速入门"), style = "font-weight: 700; margin-bottom: 15px; color: #2d3748;"))
        ),
        fluidRow(
          column(12,
                 div(style = "background: #fff; border-radius: 10px; padding: 25px 15px; border: 1px solid #eef0f5;",
                     fluidRow(
                       column(2,
                              div(class = "workflow-step",
                                  div(class = "step-num", "1"),
                                  h6(i18n$t("选择模块")),
                                  p(i18n$t("从左侧菜单或上方卡片选择分析类型"))
                              )
                       ),
                       column(1, div(class = "workflow-arrow", icon("arrow-right"))),
                       column(2,
                              div(class = "workflow-step",
                                  div(class = "step-num", "2"),
                                  h6(i18n$t("加载数据")),
                                  p(i18n$t("上传CSV/TSV/Excel文件，或使用内置示例数据"))
                              )
                       ),
                       column(1, div(class = "workflow-arrow", icon("arrow-right"))),
                       column(2,
                              div(class = "workflow-step",
                                  div(class = "step-num", "3"),
                                  h6(i18n$t("设置参数")),
                                  p(i18n$t("选择变量、设定显著性水平与分析选项"))
                              )
                       ),
                       column(1, div(class = "workflow-arrow", icon("arrow-right"))),
                       column(2,
                              div(class = "workflow-step",
                                  div(class = "step-num", "4"),
                                  h6(i18n$t("查看结果")),
                                  p(i18n$t("统计表格、交互图表、自动结果解读，支持导出"))
                              )
                       )
                     )
                 )
          )
        ),
        
        br(),
        
        # —— 5. 亮点展示 + 更新日志 ——
        fluidRow(
          column(6,
                 div(class = "highlight-box",
                     h5(icon("star", style = "color: #d69e2e; margin-right: 6px;"), i18n$t("平台亮点")),
                     div(class = "highlight-item", icon("check-circle"), span(i18n$t("零代码操作：全程图形界面交互，无需编写任何代码，降低统计分析门槛"))),
                     div(class = "highlight-item", icon("check-circle"), span(i18n$t("智能检测：自动进行正态性检验（Shapiro-Wilk）与方差齐性检测（Levene），推荐最合适的统计方法"))),
                     div(class = "highlight-item", icon("check-circle"), span(i18n$t("中文解读：每项检验均附带结构化中文结果解读，帮助临床研究人员快速理解统计含义"))),
                     div(class = "highlight-item", icon("check-circle"), span(i18n$t("出版级图表：支持自定义配色、主题与透明度，可直接导出高清PDF/PNG用于学术论文"))),
                     div(class = "highlight-item", icon("check-circle"), span(i18n$t("一站式覆盖：从描述统计、假设检验到回归建模与生存分析，全面覆盖临床研究常用统计方法"))),
                     div(class = "highlight-item", icon("check-circle"), span(i18n$t("可复现分析：支持数据导入导出，统计结果可下载为Excel/CSV，方便审稿复现与同行验证")))
                 )
          ),
          column(6,
                 div(class = "highlight-box",
                     h5(icon("history", style = "color: #3182ce; margin-right: 6px;"), i18n$t("更新日志")),
                     div(style = "max-height: 260px; overflow-y: auto;",
                         div(style = "border-left: 3px solid #667eea; padding-left: 15px; margin-bottom: 15px;",
                             tags$strong(i18n$t("v0.1.0"), style = "color: #667eea;"), span(i18n$t(" — 2025年6月 · 初始测试版"), style = "color: #a0aec0; font-size: 0.82rem;"),
                             tags$ul(style = "margin-top: 6px; padding-left: 18px; font-size: 0.83rem; color: #4a5568;",
                                     tags$li(i18n$t("描述性统计模块：直方图、箱线图、密度图，均值/中位数/标准差等汇总指标")),
                                     tags$li(i18n$t("定性资料分析模块：Pearson卡方、校正卡方、Fisher精确、McNemar、CMH分层、趋势卡方等8种检验")),
                                     tags$li(i18n$t("定量资料分析模块：独立/配对t检验、ANOVA、Mann-Whitney U、Kruskal-Wallis及事后比较")),
                                     tags$li(i18n$t("相关性分析模块：Pearson/Spearman/Kendall相关、偏相关分析、热力图与散点图")),
                                     tags$li(i18n$t("一致性检验模块：Cronbach's α、Cohen/Fleiss Kappa、ICC、Bland-Altman分析")),
                                     tags$li(i18n$t("回归与生存分析模块：线性/Logistic/Cox回归，森林图、列线图、生存曲线（基于bregr包）")),
                                     tags$li(i18n$t("自定义配色系统与多种图表主题，支持导出高清图表")),
                                     tags$li(i18n$t("内置多个临床数据集用于演示与教学"))
                             )
                         ),
                         div(style = "border-left: 3px solid #a0aec0; padding-left: 15px; margin-bottom: 15px;",
                             tags$strong(i18n$t("v0.2.0"), style = "color: #a0aec0;"), span(i18n$t(" — 开发中"), style = "color: #a0aec0; font-size: 0.82rem;"),
                             tags$ul(style = "margin-top: 6px; padding-left: 18px; font-size: 0.83rem; color: #a0aec0;",
                                     tags$li(i18n$t("样本量计算与功效分析模块")),
                                     tags$li(i18n$t("分析报告自动生成（Word/PDF）")),
                                     tags$li(i18n$t("多语言界面支持"))
                             )
                         )
                     )
                 )
          )
        ),
        
        br(),
        
        # —— 6. 底部版权 ——
        fluidRow(
          column(12, style = "text-align: center; padding: 15px 0; color: #a0aec0; font-size: 0.82rem;",
                 p(icon("envelope", style = "margin-right: 5px;"), i18n$t("问题反馈：davidyt@i.smu.edu.cn | luopeng@smu.edu.cn")),
                 p(i18n$t("更多信息请访问「关于页」· 支持通过反馈表单直接发送邮件")),
                 p(i18n$t("© 2025-2026 ESP-EasyStatsPlots · Southern Medical University · Powered by Weiyuntian Dai & Peng Luo"))
          )
        )
      ),
      
      # ============================================================-
      ## 2. About 关于页----
      # ============================================================-
      tabItem(
        tabName = "about",
        
        # —— 关于页自定义CSS ——
        tags$style(HTML("
          .about-hero {
            background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
            color: #fff;
            border-radius: 14px;
            padding: 40px 36px 32px 36px;
            margin-bottom: 24px;
            position: relative;
            overflow: hidden;
          }
          .about-hero::before {
            content: '';
            position: absolute;
            top: -60%;
            right: -15%;
            width: 350px;
            height: 350px;
            background: rgba(255,255,255,0.07);
            border-radius: 50%;
          }
          .about-hero::after {
            content: '';
            position: absolute;
            bottom: -40%;
            left: -10%;
            width: 250px;
            height: 250px;
            background: rgba(255,255,255,0.05);
            border-radius: 50%;
          }
          .about-hero h2 {
            font-size: 1.8rem;
            font-weight: 700;
            margin-bottom: 8px;
          }
          .about-hero p {
            opacity: 0.92;
            font-size: 1rem;
            margin-bottom: 0;
            line-height: 1.6;
          }
          .about-section-card {
            background: #fff;
            border-radius: 12px;
            border: 1px solid #eef0f5;
            padding: 24px 26px;
            margin-bottom: 20px;
            transition: box-shadow 0.2s;
          }
          .about-section-card:hover {
            box-shadow: 0 4px 18px rgba(0,0,0,0.07);
          }
          .about-section-card h4 {
            font-weight: 700;
            font-size: 1.1rem;
            margin-bottom: 16px;
            display: flex;
            align-items: center;
            gap: 10px;
            color: #2d3748;
          }
          .about-section-card h4 .sec-icon {
            width: 34px;
            height: 34px;
            border-radius: 10px;
            display: inline-flex;
            align-items: center;
            justify-content: center;
            font-size: 1rem;
          }
          .team-member {
            display: flex;
            align-items: flex-start;
            gap: 18px;
            padding: 16px;
            background: #f8fafc;
            border-radius: 10px;
            margin-bottom: 12px;
            border: 1px solid #eef0f5;
            transition: transform 0.2s;
          }
          .team-member:hover {
            transform: translateX(4px);
          }
          .team-avatar {
            width: 56px;
            height: 56px;
            border-radius: 50%;
            display: flex;
            align-items: center;
            justify-content: center;
            font-size: 1.3rem;
            font-weight: 700;
            color: #fff;
            flex-shrink: 0;
          }
          .team-info h6 {
            font-weight: 700;
            font-size: 0.95rem;
            margin-bottom: 4px;
            color: #2d3748;
          }
          .team-info p {
            font-size: 0.82rem;
            color: #718096;
            margin-bottom: 2px;
            line-height: 1.5;
          }
          .team-info .team-email {
            font-size: 0.8rem;
            color: #667eea;
            text-decoration: none;
          }
          .tech-badge {
            display: inline-block;
            padding: 4px 12px;
            border-radius: 20px;
            font-size: 0.78rem;
            font-weight: 600;
            margin: 3px 4px;
          }
          .tech-r { background: #ebf4ff; color: #3182ce; }
          .tech-shiny { background: #f0fff4; color: #38a169; }
          .tech-js { background: #fffaf0; color: #dd6b20; }
          .tech-stat { background: #faf5ff; color: #805ad5; }
          .tech-viz { background: #fff5f5; color: #e53e3e; }
          .about-timeline-item {
            border-left: 3px solid #667eea;
            padding-left: 16px;
            margin-bottom: 14px;
            position: relative;
          }
          .about-timeline-item::before {
            content: '';
            position: absolute;
            left: -7px;
            top: 5px;
            width: 10px;
            height: 10px;
            border-radius: 50%;
            background: #667eea;
            border: 2px solid #fff;
          }
          .about-timeline-item .tl-date {
            font-size: 0.78rem;
            color: #a0aec0;
            font-weight: 600;
          }
          .about-timeline-item .tl-text {
            font-size: 0.85rem;
            color: #4a5568;
            margin-top: 2px;
          }
          .feedback-card {
            background: linear-gradient(135deg, #f6f8fc 0%, #eef1f8 100%);
            border-radius: 12px;
            border: 1px solid #dde3ef;
            padding: 28px 26px;
            margin-top: 4px;
          }
          .feedback-card h4 {
            font-weight: 700;
            font-size: 1.1rem;
            margin-bottom: 16px;
            color: #2d3748;
            display: flex;
            align-items: center;
            gap: 10px;
          }
          .feedback-card .form-group label {
            font-weight: 600;
            font-size: 0.85rem;
            color: #4a5568;
          }
          #send_feedback {
            background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
            border: none;
            color: #fff;
            font-weight: 600;
            padding: 10px 28px;
            border-radius: 8px;
            font-size: 0.92rem;
            transition: opacity 0.2s;
          }
          #send_feedback:hover {
            opacity: 0.9;
          }
          .license-text {
            font-size: 0.82rem;
            color: #718096;
            line-height: 1.7;
            padding: 12px 16px;
            background: #f8fafc;
            border-radius: 8px;
            border: 1px solid #eef0f5;
          }
        ")),
        
        # —— 1. 顶部 Hero ——
        fluidRow(
          column(12,
                 div(class = "about-hero",
                     h2(icon("info-circle", style = "margin-right: 10px;"), i18n$t("关于 ESP-EasyStatsPlots")),
                     p(i18n$t("ESP（EasyStatsPlots）是一款面向医学与临床研究的零代码交互式统计分析平台，旨在帮助研究者高效完成从数据探索到统计建模的完整分析工作流。平台由南方医科大学罗鹏团队开发维护。"))
                 )
          )
        ),
        
        # —— 2. 项目简介 + 开发团队 ——
        fluidRow(
          column(6,
                 div(class = "about-section-card",
                     h4(span(class = "sec-icon", style = "background: #ebf4ff; color: #3182ce;", icon("bullseye")), i18n$t("项目愿景")),
                     p(style = "font-size: 0.88rem; color: #4a5568; line-height: 1.7;",
                       i18n$t("在医学研究中，统计分析往往需要较高的编程门槛。ESP 希望消除这一壁垒，让临床研究人员能够通过直观的图形界面完成专业级的统计分析，产出符合论文发表标准的图表和结果，同时保证分析的可复现性与科学严谨性。")
                     ),
                     hr(),
                     h4(span(class = "sec-icon", style = "background: #f0fff4; color: #38a169;", icon("cogs")), i18n$t("技术栈")),
                     div(
                       span(class = "tech-badge tech-r", shiny::icon("r-project"), i18n$t(" R Language")),
                       span(class = "tech-badge tech-shiny", "Shiny / bs4Dash"),
                       span(class = "tech-badge tech-js", "JavaScript / CSS3"),
                       span(class = "tech-badge tech-stat", "bregr / survival"),
                       span(class = "tech-badge tech-viz", "ggplot2 / plotly"),
                       span(class = "tech-badge tech-r", "DT / openxlsx"),
                       span(class = "tech-badge tech-shiny", "shinyWidgets"),
                       span(class = "tech-badge tech-stat", "Hmisc / irr / psych")
                     )
                 )
          ),
          column(6,
                 div(class = "about-section-card",
                     h4(span(class = "sec-icon", style = "background: #faf5ff; color: #805ad5;", icon("users")), i18n$t("开发团队")),
                     div(class = "team-member",
                         div(class = "team-avatar", style = "background: linear-gradient(135deg, #667eea, #764ba2);", "D"),
                         div(class = "team-info",
                             h6(i18n$t("戴魏云天（Weiyuntian Dai）")),
                             p(i18n$t("主要开发者 · 负责平台架构设计、前后端开发与功能集成")),
                             tags$a(class = "team-email", href = "mailto:davidyt@i.smu.edu.cn", icon("envelope", style = "margin-right: 4px;"), "davidyt@i.smu.edu.cn")
                         )
                     ),
                     div(class = "team-member",
                         div(class = "team-avatar", style = "background: linear-gradient(135deg, #22c1c3, #fdbb2d);", "B"),
                         div(class = "team-info",
                             h6(i18n$t("卞佳睿（Jiarui Bian）")),
                             p(i18n$t("主要开发者 · 负责平台前后端开发")),
                             tags$a(class = "team-email", href = "mailto:jerry_bian@i.smu.edu.cn", icon("envelope", style = "margin-right: 4px;"), "jerry_bian@i.smu.edu.cn")
                         )
                     ),
                     div(class = "team-member",
                         div(class = "team-avatar", style = "background: linear-gradient(135deg, #38a169, #68d391);", "L"),
                         div(class = "team-info",
                             h6(i18n$t("罗鹏（Peng Luo）")),
                             p(i18n$t("指导教授 · 负责统计方法审核、研究方向指导与质量把控")),
                             tags$a(class = "team-email", href = "mailto:luopeng@smu.edu.cn", icon("envelope", style = "margin-right: 4px;"), "luopeng@smu.edu.cn")
                         )
                     ),
                     
                     hr(),
                     h4(span(class = "sec-icon", style = "background: #fffaf0; color: #dd6b20;", icon("university")), i18n$t("机构")),
                     p(style = "font-size: 0.85rem; color: #4a5568;", icon("map-marker-alt", style = "margin-right: 6px; color: #dd6b20;"), i18n$t("南方医科大学（Southern Medical University）"))
                 )
          )
        ),
        
        # —— 3. 版本历程 + 许可声明 ——
        fluidRow(
          column(6,
                 div(class = "about-section-card",
                     h4(span(class = "sec-icon", style = "background: #fff5f5; color: #e53e3e;", icon("code-branch")), i18n$t("版本历程")),
                     div(class = "about-timeline-item",
                         div(class = "tl-date", i18n$t("2025年 · v0.1.0")),
                         div(class = "tl-text", i18n$t("初始测试版发布，完成全部 7 大分析模块（描述性统计、定性资料、定量资料、相关性、一致性、回归与生存分析），支持自定义配色主题与图表导出。"))
                     ),
                     div(class = "about-timeline-item",
                         div(class = "tl-date", i18n$t("开发中 · v0.2.0（计划）")),
                         div(class = "tl-text", i18n$t("增加分析报告自动生成（Word/PDF），以及更完善的交互式数据清洗工具。"))
                     ),
                     div(class = "about-timeline-item",
                         div(class = "tl-date", i18n$t("远期规划")),
                         div(class = "tl-text", i18n$t("支持多语言切换、云端数据存储、协作分析功能，以及基于机器学习的预测建模模块。"))
                     )
                 )
          ),
          column(6,
                 div(class = "about-section-card",
                     h4(span(class = "sec-icon", style = "background: #fffff0; color: #d69e2e;", icon("file-contract")), i18n$t("许可与声明")),
                     div(class = "license-text",
                         p(icon("balance-scale", style = "margin-right: 6px; color: #d69e2e;"),
                           tags$strong(i18n$t("开源许可：")), i18n$t("本项目采用 MIT 许可证发布，欢迎学术研究与教学使用。")),
                         p(icon("quote-left", style = "margin-right: 6px; color: #d69e2e;"),
                           tags$strong(i18n$t("引用建议：")), i18n$t("如在论文中使用本平台进行统计分析，请引用：Dai W, Luo P. ESP-EasyStatsPlots: An interactive statistical analysis platform for medical research. 2026.")),
                         p(icon("exclamation-triangle", style = "margin-right: 6px; color: #d69e2e;"),
                           tags$strong(i18n$t("免责声明：")), i18n$t("本平台仅供辅助统计分析参考，分析结果不构成临床诊断或治疗建议。用户应自行承担数据安全与分析结果的验证责任。")),
                         p(shiny::icon("github", style = "margin-right: 6px; color: #d69e2e;"),
                           tags$strong(i18n$t("源代码：")), i18n$t("项目持续开发中，如有兴趣参与贡献，欢迎联系开发团队。"))
                     )
                 )
          )
        ),
        
        # —— 4. 邮件反馈表单 ——
        fluidRow(
          column(8, offset = 2,
                 div(class = "feedback-card",
                     h4(icon("paper-plane", style = "color: #667eea;"), i18n$t("意见反馈 · Feedback")),
                     p(style = "font-size: 0.85rem; color: #718096; margin-bottom: 18px;",
                       i18n$t("如果您在使用过程中遇到问题、有功能建议或希望报告Bug，请通过以下表单发送反馈，我们将尽快回复。")),
                     fluidRow(
                       column(6,
                              textInput("contact", label = i18n$t("您的联系方式（邮箱 / 姓名）"), placeholder = "Example: zhangsan@example.com")
                       ),
                       column(6,
                              selectInput("feedback_type", label = i18n$t("反馈类型"),
                                          choices = setNames(
                                            c("suggestion", "bug", "question", "other"),
                                            c(i18n_str("功能建议"), i18n_str("Bug报告"),
                                              i18n_str("使用咨询"), i18n_str("其他"))
                                          ))
                       )
                     ),
                     textAreaInput("comment", label = i18n$t("反馈内容"), placeholder = "Please enter your comments or suggestions here...", rows = 5, width = "100%"),
                     div(style = "display: flex; align-items: center; gap: 15px; margin-top: 10px;",
                         actionButton("send_feedback", label = tagList(icon("paper-plane"), i18n$t(" 发送反馈"))),
                         uiOutput("feedback_status")
                     )
                 )
          )
        ),
        
        # —— 5. 底部版权 ——
        fluidRow(
          column(12, style = "text-align: center; padding: 20px 0 10px 0; color: #a0aec0; font-size: 0.82rem;",
                 p(i18n$t("© 2025-2026 ESP-EasyStatsPlots · Powered by Weiyuntian Dai & Peng Luo")),
                 p(i18n$t("Southern Medical University · All Rights Reserved"))
          )
        )
      ),
      
      # ============================================================-
      ## 3. Help 帮助页----
      # ============================================================-
      tabItem(
        tabName = "help",
        
        tags$style(HTML("
          .guide-header {
            background: linear-gradient(135deg, #43e97b 0%, #38f9d7 100%);
            color: #fff;
            border-radius: 12px;
            padding: 28px 30px;
            margin-bottom: 22px;
          }
          .guide-header h2 {
            font-weight: 700;
            margin-bottom: 6px;
          }
          .guide-header p {
            opacity: 0.92;
            margin: 0;
          }
          .decision-card {
            background: #fff;
            border-radius: 10px;
            border: 1px solid #eef0f5;
            padding: 20px;
            margin-bottom: 15px;
            transition: box-shadow 0.2s;
          }
          .decision-card:hover {
            box-shadow: 0 4px 15px rgba(0,0,0,0.07);
          }
          .decision-card h5 {
            font-weight: 700;
            font-size: 1rem;
            margin-bottom: 12px;
            display: flex;
            align-items: center;
            gap: 8px;
          }
          .method-tag {
            display: inline-block;
            padding: 3px 10px;
            border-radius: 15px;
            font-size: 0.75rem;
            font-weight: 600;
            margin: 2px 3px;
          }
          .tag-param { background: #ebf4ff; color: #3182ce; }
          .tag-nonparam { background: #faf5ff; color: #805ad5; }
          .tag-cat { background: #f0fff4; color: #38a169; }
          .tag-surv { background: #fffaf0; color: #dd6b20; }
          .tag-agree { background: #fff5f5; color: #e53e3e; }
          .tag-corr { background: #fffff0; color: #d69e2e; }
          .guide-table {
            width: 100%;
            border-collapse: separate;
            border-spacing: 0;
            font-size: 0.85rem;
          }
          .guide-table th {
            background: #f7fafc;
            padding: 10px 12px;
            font-weight: 600;
            color: #2d3748;
            border-bottom: 2px solid #e2e8f0;
            text-align: left;
          }
          .guide-table td {
            padding: 10px 12px;
            border-bottom: 1px solid #edf2f7;
            color: #4a5568;
            vertical-align: top;
          }
          .guide-table tr:hover td {
            background: #f7fafc;
          }
          .scenario-box {
            background: #f7fafc;
            border-radius: 8px;
            padding: 14px 16px;
            margin-bottom: 10px;
            border-left: 4px solid #667eea;
          }
          .scenario-box strong {
            color: #2d3748;
          }
          .scenario-box .arrow-result {
            color: #667eea;
            font-weight: 600;
          }
          .flowchart-section {
            background: #fff;
            border-radius: 10px;
            border: 1px solid #eef0f5;
            padding: 22px;
            margin-bottom: 15px;
          }
        ")),
        
        # —— 顶部横幅 ——
        fluidRow(
          column(12,
                 div(class = "guide-header",
                     h2(icon("compass", style = "margin-right: 8px;"), i18n$t("统计方法选择指南")),
                     p(i18n$t("根据你的研究问题和数据类型，快速找到合适的统计分析方法 —— 所有方法均可在本平台直接完成。如需更多帮助，请在「关于页」提交反馈。"))
                 )
          )
        ),
        
        # —— 核心决策流程 ——
        fluidRow(
          column(12,
                 div(class = "flowchart-section",
                     h5(icon("sitemap", style = "margin-right: 6px; color: #667eea;"), i18n$t("第一步：判断你的因变量类型"), style = "font-weight: 700; margin-bottom: 15px;"),
                     fluidRow(
                       column(4,
                              div(class = "scenario-box", style = "border-left-color: #3182ce;",
                                  tags$strong(icon("ruler-combined", style = "margin-right: 5px;"), i18n$t("定量资料（连续型）")),
                                  p(style = "font-size: 0.83rem; color: #718096; margin: 6px 0 0 0;",
                                    i18n$t("如：体重、血压值、年龄、实验室指标等可测量数值")),
                                  p(class = "arrow-result", style = "margin: 6px 0 0 0; font-size: 0.83rem;",
                                    icon("arrow-right"), i18n$t(" 前往「定量资料分析」模块"))
                              )
                       ),
                       column(4,
                              div(class = "scenario-box", style = "border-left-color: #38a169;",
                                  tags$strong(icon("tags", style = "margin-right: 5px;"), i18n$t("定性资料（分类型）")),
                                  p(style = "font-size: 0.83rem; color: #718096; margin: 6px 0 0 0;",
                                    i18n$t("如：性别、疾病分期（I/II/III/IV）、治愈/未治愈等分类变量")),
                                  p(class = "arrow-result", style = "margin: 6px 0 0 0; font-size: 0.83rem;",
                                    icon("arrow-right"), i18n$t(" 前往「定性资料分析」模块"))
                              )
                       ),
                       column(4,
                              div(class = "scenario-box", style = "border-left-color: #dd6b20;",
                                  tags$strong(icon("clock", style = "margin-right: 5px;"), i18n$t("生存/时间事件数据")),
                                  p(style = "font-size: 0.83rem; color: #718096; margin: 6px 0 0 0;",
                                    i18n$t("如：总生存期、无进展生存期，含删失数据的随访资料")),
                                  p(class = "arrow-result", style = "margin: 6px 0 0 0; font-size: 0.83rem;",
                                    icon("arrow-right"), i18n$t(" 前往「回归与生存分析」模块"))
                              )
                       )
                     )
                 )
          )
        ),
        
        # —— 定量 / 定性 速查表 ——
        fluidRow(
          column(6,
                 div(class = "decision-card",
                     h5(
                       span(style = "background: #ebf4ff; color: #3182ce; width: 28px; height: 28px; border-radius: 50%; display: inline-flex; align-items: center; justify-content: center; font-size: 0.85rem;", icon("calculator")),
                       i18n$t("定量资料：该用哪种检验？")
                     ),
                     tags$table(class = "guide-table",
                                tags$thead(
                                  tags$tr(
                                    tags$th(i18n$t("研究设计")),
                                    tags$th(i18n$t("正态 + 方差齐")),
                                    tags$th(i18n$t("非正态/方差不齐"))
                                  )
                                ),
                                tags$tbody(
                                  tags$tr(
                                    tags$td(tags$strong(i18n$t("两组独立样本"))),
                                    tags$td(span(class = "method-tag tag-param", i18n$t("独立样本t检验"))),
                                    tags$td(span(class = "method-tag tag-nonparam", i18n$t("Mann-Whitney U")))
                                  ),
                                  tags$tr(
                                    tags$td(tags$strong(i18n$t("两组配对样本"))),
                                    tags$td(span(class = "method-tag tag-param", i18n$t("配对样本t检验"))),
                                    tags$td(span(class = "method-tag tag-nonparam", i18n$t("Wilcoxon符号秩")))
                                  ),
                                  tags$tr(
                                    tags$td(tags$strong(i18n$t("三组及以上独立"))),
                                    tags$td(span(class = "method-tag tag-param", i18n$t("单因素ANOVA"))),
                                    tags$td(span(class = "method-tag tag-nonparam", i18n$t("Kruskal-Wallis")))
                                  )
                                )
                     ),
                     p(style = "font-size: 0.78rem; color: #a0aec0; margin-top: 10px;",
                       icon("info-circle"), i18n$t(" 平台会自动执行Shapiro-Wilk正态性检验和Levene方差齐性检验，并在结果解读中给出建议"))
                 )
          ),
          column(6,
                 div(class = "decision-card",
                     h5(
                       span(style = "background: #f0fff4; color: #38a169; width: 28px; height: 28px; border-radius: 50%; display: inline-flex; align-items: center; justify-content: center; font-size: 0.85rem;", icon("clipboard-list")),
                       i18n$t("定性资料：该用哪种检验？")
                     ),
                     tags$table(class = "guide-table",
                                tags$thead(
                                  tags$tr(
                                    tags$th(i18n$t("研究设计")),
                                    tags$th(i18n$t("适用条件")),
                                    tags$th(i18n$t("推荐方法"))
                                  )
                                ),
                                tags$tbody(
                                  tags$tr(
                                    tags$td(tags$strong(i18n$t("两组独立，2×2表"))),
                                    tags$td(i18n$t("期望频数均≥5")),
                                    tags$td(span(class = "method-tag tag-cat", i18n$t("Pearson χ²检验")))
                                  ),
                                  tags$tr(
                                    tags$td(tags$strong(i18n$t("两组独立，2×2表"))),
                                    tags$td(i18n$t("1≤期望频数<5")),
                                    tags$td(span(class = "method-tag tag-cat", i18n$t("校正χ²检验")))
                                  ),
                                  tags$tr(
                                    tags$td(tags$strong(i18n$t("两组独立，2×2表"))),
                                    tags$td(i18n$t("期望频数<1 或 n<40")),
                                    tags$td(span(class = "method-tag tag-cat", i18n$t("Fisher精确检验")))
                                  ),
                                  tags$tr(
                                    tags$td(tags$strong(i18n$t("配对设计"))),
                                    tags$td(i18n$t("同一对象前后比较")),
                                    tags$td(span(class = "method-tag tag-cat", i18n$t("McNemar检验")))
                                  ),
                                  tags$tr(
                                    tags$td(tags$strong(i18n$t("分层分析"))),
                                    tags$td(i18n$t("存在混杂因素需分层")),
                                    tags$td(span(class = "method-tag tag-cat", i18n$t("CMH分层检验")))
                                  ),
                                  tags$tr(
                                    tags$td(tags$strong(i18n$t("有序分类"))),
                                    tags$td(i18n$t("单/双向有序等级资料")),
                                    tags$td(span(class = "method-tag tag-cat", i18n$t("趋势χ²检验")))
                                  )
                                )
                     )
                 )
          )
        ),
        
        # —— 相关性 + 一致性 + 回归 速查 ——
        fluidRow(
          column(4,
                 div(class = "decision-card",
                     h5(
                       span(style = "background: #fffff0; color: #d69e2e; width: 28px; height: 28px; border-radius: 50%; display: inline-flex; align-items: center; justify-content: center; font-size: 0.85rem;", icon("project-diagram")),
                       i18n$t("相关性分析")
                     ),
                     tags$table(class = "guide-table",
                                tags$thead(tags$tr(tags$th(i18n$t("数据特征")), tags$th(i18n$t("推荐方法")))),
                                tags$tbody(
                                  tags$tr(tags$td(i18n$t("两变量均连续+正态")), tags$td(span(class = "method-tag tag-corr", i18n$t("Pearson r")))),
                                  tags$tr(tags$td(i18n$t("有序或非正态数据")), tags$td(span(class = "method-tag tag-corr", i18n$t("Spearman ρ")))),
                                  tags$tr(tags$td(i18n$t("小样本有序数据")), tags$td(span(class = "method-tag tag-corr", i18n$t("Kendall τ")))),
                                  tags$tr(tags$td(i18n$t("控制第三方变量")), tags$td(span(class = "method-tag tag-corr", i18n$t("偏相关"))))
                                )
                     )
                 )
          ),
          column(4,
                 div(class = "decision-card",
                     h5(
                       span(style = "background: #fff5f5; color: #e53e3e; width: 28px; height: 28px; border-radius: 50%; display: inline-flex; align-items: center; justify-content: center; font-size: 0.85rem;", icon("check-circle")),
                       i18n$t("一致性/信度检验")
                     ),
                     tags$table(class = "guide-table",
                                tags$thead(tags$tr(tags$th(i18n$t("场景")), tags$th(i18n$t("推荐方法")))),
                                tags$tbody(
                                  tags$tr(tags$td(i18n$t("量表内部一致性")), tags$td(span(class = "method-tag tag-agree", i18n$t("Cronbach's α")))),
                                  tags$tr(tags$td(i18n$t("2人分类一致性")), tags$td(span(class = "method-tag tag-agree", i18n$t("Cohen's Kappa")))),
                                  tags$tr(tags$td(i18n$t("2人有序一致性")), tags$td(span(class = "method-tag tag-agree", i18n$t("加权Kappa")))),
                                  tags$tr(tags$td(i18n$t("多人分类一致性")), tags$td(span(class = "method-tag tag-agree", i18n$t("Fleiss' Kappa")))),
                                  tags$tr(tags$td(i18n$t("多人连续一致性")), tags$td(span(class = "method-tag tag-agree", i18n$t("ICC")))),
                                  tags$tr(tags$td(i18n$t("两方法连续比较")), tags$td(span(class = "method-tag tag-agree", i18n$t("Bland-Altman"))))
                                )
                     )
                 )
          ),
          column(4,
                 div(class = "decision-card",
                     h5(
                       span(style = "background: #fffaf0; color: #dd6b20; width: 28px; height: 28px; border-radius: 50%; display: inline-flex; align-items: center; justify-content: center; font-size: 0.85rem;", icon("chart-line")),
                       i18n$t("回归与生存分析")
                     ),
                     tags$table(class = "guide-table",
                                tags$thead(tags$tr(tags$th(i18n$t("因变量类型")), tags$th(i18n$t("推荐方法")))),
                                tags$tbody(
                                  tags$tr(tags$td(i18n$t("连续型因变量")), tags$td(span(class = "method-tag tag-surv", i18n$t("线性回归")))),
                                  tags$tr(tags$td(i18n$t("二分类因变量")), tags$td(span(class = "method-tag tag-surv", i18n$t("Logistic回归")))),
                                  tags$tr(tags$td(i18n$t("计数型因变量")), tags$td(span(class = "method-tag tag-surv", i18n$t("Poisson回归")))),
                                  tags$tr(tags$td(i18n$t("生存时间+事件")), tags$td(span(class = "method-tag tag-surv", i18n$t("Cox回归")))),
                                  tags$tr(tags$td(i18n$t("参数生存模型")), tags$td(span(class = "method-tag tag-surv", i18n$t("Survreg")))),
                                  tags$tr(tags$td(i18n$t("匹配病例对照")), tags$td(span(class = "method-tag tag-surv", i18n$t("条件Logistic"))))
                                )
                     )
                 )
          )
        ),
        
        # —— 常见临床场景速查 ——
        fluidRow(
          column(12,
                 div(class = "decision-card",
                     h5(icon("stethoscope", style = "color: #e53e3e; margin-right: 6px;"), i18n$t("临床研究常见场景 → 推荐方法")),
                     fluidRow(
                       column(6,
                              div(class = "scenario-box", style = "border-left-color: #3182ce;",
                                  tags$strong(i18n$t("场景1：")), i18n$t("比较药物组与安慰剂组的血压下降值"),
                                  br(), span(class = "arrow-result", icon("arrow-right"), i18n$t(" 独立样本t检验（正态）或 Mann-Whitney U（非正态）"))
                              ),
                              div(class = "scenario-box", style = "border-left-color: #38a169;",
                                  tags$strong(i18n$t("场景2：")), i18n$t("比较三种手术方式的术后感染率（是/否）"),
                                  br(), span(class = "arrow-result", icon("arrow-right"), i18n$t(" Pearson χ² 检验（期望频数≥5）或 Fisher 精确检验"))
                              ),
                              div(class = "scenario-box", style = "border-left-color: #805ad5;",
                                  tags$strong(i18n$t("场景3：")), i18n$t("分析BMI与空腹血糖之间的关联强度"),
                                  br(), span(class = "arrow-result", icon("arrow-right"), i18n$t(" Pearson 相关 + 散点图（正态）或 Spearman 相关（非正态）"))
                              )
                       ),
                       column(6,
                              div(class = "scenario-box", style = "border-left-color: #dd6b20;",
                                  tags$strong(i18n$t("场景4：")), i18n$t("评估肿瘤分期、年龄等因素对总生存期的影响"),
                                  br(), span(class = "arrow-result", icon("arrow-right"), i18n$t(" Cox比例风险回归 + 生存曲线 + 森林图"))
                              ),
                              div(class = "scenario-box", style = "border-left-color: #e53e3e;",
                                  tags$strong(i18n$t("场景5：")), i18n$t("两位放射科医生对CT影像分级的判读一致性"),
                                  br(), span(class = "arrow-result", icon("arrow-right"), i18n$t(" 加权Kappa（有序分类）或 Cohen's Kappa（二分类）"))
                              ),
                              div(class = "scenario-box", style = "border-left-color: #d69e2e;",
                                  tags$strong(i18n$t("场景6：")), i18n$t("同一患者治疗前后的肿瘤标志物变化"),
                                  br(), span(class = "arrow-result", icon("arrow-right"), i18n$t(" 配对t检验（正态）或 Wilcoxon 符号秩检验（非正态）"))
                              )
                       )
                     )
                 )
          )
        ),
        
        # —— 常见问题 FAQ ——
        fluidRow(
          column(12,
                 div(class = "flowchart-section",
                     h5(icon("question-circle", style = "margin-right: 6px; color: #805ad5;"), i18n$t("常见问题 FAQ"), style = "font-weight: 700; margin-bottom: 15px;"),
                     fluidRow(
                       column(6,
                              div(class = "scenario-box", style = "border-left-color: #805ad5;",
                                  tags$strong(i18n$t("Q1: 支持哪些数据格式？")),
                                  p(style = "font-size: 0.83rem; color: #718096; margin: 6px 0 0 0;",
                                    i18n$t("平台支持 CSV、TSV（制表符分隔文本）和 Excel（.xls / .xlsx）格式。上传前请确保文件第一行为变量名（表头）。"))
                              ),
                              div(class = "scenario-box", style = "border-left-color: #805ad5;",
                                  tags$strong(i18n$t("Q2: 数据中有缺失值怎么办？")),
                                  p(style = "font-size: 0.83rem; color: #718096; margin: 6px 0 0 0;",
                                    i18n$t("平台提供多种缺失值处理方式：不处理、均值填充、中位数填充、删除缺失值行。不同模块可根据分析需要独立选择处理方式。"))
                              ),
                              div(class = "scenario-box", style = "border-left-color: #805ad5;",
                                  tags$strong(i18n$t("Q3: 图表可以自定义样式吗？")),
                                  p(style = "font-size: 0.83rem; color: #718096; margin: 6px 0 0 0;",
                                    i18n$t("可以。各模块均支持自定义配色（多色选择器）、透明度、字体大小和图表主题（经典/简约/暗色/灰色），并可导出为高清 PNG 或矢量 PDF。"))
                              )
                       ),
                       column(6,
                              div(class = "scenario-box", style = "border-left-color: #805ad5;",
                                  tags$strong(i18n$t("Q4: 如何选择合适的统计检验方法？")),
                                  p(style = "font-size: 0.83rem; color: #718096; margin: 6px 0 0 0;",
                                    i18n$t("请参考上方的速查表。核心思路：先确定因变量类型（定量/定性/生存时间），再根据样本数、是否配对、是否满足正态性等条件选择方法。平台也会自动检测并给出建议。"))
                              ),
                              div(class = "scenario-box", style = "border-left-color: #805ad5;",
                                  tags$strong(i18n$t("Q5: 分析结果可以导出吗？")),
                                  p(style = "font-size: 0.83rem; color: #718096; margin: 6px 0 0 0;",
                                    i18n$t("可以。统计结果表格可导出为 Excel/CSV，图表可导出为 PNG（位图）或 PDF（矢量图），方便直接用于论文投稿。"))
                              ),
                              div(class = "scenario-box", style = "border-left-color: #805ad5;",
                                  tags$strong(i18n$t("Q6: 遇到问题或有建议怎么反馈？")),
                                  p(style = "font-size: 0.83rem; color: #718096; margin: 6px 0 0 0;",
                                    i18n$t("请前往「关于页」底部的意见反馈表单提交反馈，或直接发送邮件至 davidyt@i.smu.edu.cn，我们会尽快回复。"))
                              )
                       )
                     )
                 )
          )
        ),
        # —— AI 智能助手 ——
        fluidRow(
          column(12,
                 div(class = "flowchart-section",
                     h5(icon("robot", style = "margin-right: 6px; color: #e53e3e;"), 
                        i18n$t("AI 智能助手 —— 帮你找到合适的分析模块"), 
                        style = "font-weight: 700; margin-bottom: 15px;"),
                     p(style = "color: #718096; margin-bottom: 18px;",
                       i18n$t("不确定该用哪个模块？回答以下几个简单问题，AI 助手将根据你的研究场景推荐最合适的统计分析方法，并引导你前往对应模块。你也可以直接在下方聊天框中描述你的研究问题。")),
                     
                     # ---- 问卷区域 ----
                     div(
                       style = "background: #f7fafc; border-radius: 8px; padding: 18px; margin-bottom: 18px; border: 1px solid #e2e8f0;",
                       
                       # 第1步
                       div(id = "esp_step1",
                           h6(icon("bullseye", style = "margin-right: 5px; color: #3182ce;"), 
                              i18n$t("第1步：你的研究目的是什么？"), style = "font-weight: 600; margin-bottom: 10px;"),
                           radioButtons("esp_q1_purpose", label = NULL, inline = FALSE,
                                        choiceNames = list(
                                          i18n$t("比较不同组之间的差异（如治疗组 vs 对照组）"),
                                          i18n$t("探索变量之间的关联或相关性"),
                                          i18n$t("评估测量工具或评定者的一致性/信度"),
                                          i18n$t("建立预测模型或分析危险因素（回归分析）"),
                                          i18n$t("分析生存时间或事件发生（生存分析）"),
                                          i18n$t("对数据做基本的描述和探索")
                                        ),
                                        choiceValues = c("compare", "correlate", "agreement", "regression", "survival", "descriptive")
                           ),
                           actionButton("esp_step1_next", i18n$t("下一步"), class = "btn-sm btn-primary", icon = icon("arrow-right"))
                       ),
                       
                       # 第2步
                       shinyjs::hidden(
                         div(id = "esp_step2",
                             uiOutput("esp_step2_ui"),
                             actionButton("esp_step2_next", i18n$t("下一步"), class = "btn-sm btn-primary", icon = icon("arrow-right")),
                             actionButton("esp_step2_back", i18n$t("上一步"), class = "btn-sm btn-default", icon = icon("arrow-left"), style = "margin-left: 8px;")
                         )
                       ),
                       
                       # 第3步
                       shinyjs::hidden(
                         div(id = "esp_step3",
                             uiOutput("esp_step3_ui"),
                             actionButton("esp_step3_finish", i18n$t("获取推荐"), class = "btn-sm btn-success", icon = icon("magic")),
                             actionButton("esp_step3_back", i18n$t("上一步"), class = "btn-sm btn-default", icon = icon("arrow-left"), style = "margin-left: 8px;")
                         )
                       ),
                       
                       # 推荐结果
                       shinyjs::hidden(
                         div(id = "esp_recommendation",
                             uiOutput("esp_rec_ui"),
                             actionButton("esp_restart", i18n$t("重新选择"), class = "btn-sm btn-default", icon = icon("redo"), style = "margin-top: 10px;")
                         )
                       )
                     ),
                     
                     # ---- 聊天区域 ----
                     tags$hr(style = "border: 1px solid #e2e8f0; margin: 15px 0;"),
                     h6(icon("comments", style = "margin-right: 5px; color: #38a169;"), 
                        i18n$t("AI 对话助手"), style = "font-weight: 600; margin-bottom: 10px;"),
                     p(style = "color: #718096; font-size: 0.83rem; margin-bottom: 10px;",
                       i18n$t("你可以直接用自然语言描述你的研究问题，AI 助手会为你推荐合适的分析模块和方法。")),
                     
                     # 聊天记录显示区
                     div(
                       id = "esp_ai_chat_container",
                       style = "border: 1px solid #e2e8f0; border-radius: 8px; padding: 15px; 
                         background: #fafafa; height: 350px; overflow-y: auto; 
                         margin-bottom: 12px;",
                       uiOutput("esp_ai_chat_history")
                     ),
                     
                     # 输入区域
                     fluidRow(
                       column(10,
                              uiOutput("esp_ai_input_area")
                       ),
                       column(2,
                              div(style = "margin-top: 0px;",
                                  actionButton("esp_ai_send_btn", i18n$t("发送"), 
                                               icon = icon("paper-plane"),
                                               class = "btn btn-primary",
                                               style = "width: 100%; height: 50px; font-size: 14px;"),
                                  br(),
                                  actionButton("esp_ai_clear_btn", i18n$t("清空对话"), 
                                               icon = icon("trash"),
                                               class = "btn btn-default btn-sm",
                                               style = "width: 100%; margin-top: 5px;")
                              )
                       )
                     ),
                     # 自动分析按钮
                     actionButton("esp_ai_auto_analyze", 
                                  i18n$t("根据问卷选择自动分析"),
                                  icon = icon("magic"),
                                  class = "btn btn-success btn-sm",
                                  style = "margin-top: 8px;")
                 )
          )
        )
      ),
      tabItem(
        tabName = "descriptive",
        h2(i18n$t("描述性统计")),
        fluidRow(
          column(
            width = 4,
            div(class = "desc-sidebar-scroll", id = "desc_left_scroll",
                bs4Card(
                  title = i18n$t("参数设置"), width = 12, solidHeader = TRUE, status = "primary",
                  radioButtons("data_source", i18n$t("选择数据源"),
                               choices = setNames(c("built_in", "upload"),
                                                  c(i18n_str("内置数据集"), i18n_str("上传文件"))),
                               selected = "built_in"),
                  conditionalPanel(
                    condition = "input.data_source == 'built_in'",
                    selectInput("built_in_dataset", i18n$t("选择内置数据集"), choices = names(built_in_datasets), selected = names(built_in_datasets)[1]),
                    actionButton("load_built_in", i18n$t("加载内置数据集"), class = "btn-primary btn-block")
                  ),
                  conditionalPanel(
                    condition = "input.data_source == 'upload'",
                    fileInput("data_upload", i18n$t("上传CSV/TSV/Excel 数据"), accept = c(".csv", ".tsv", ".txt", ".xls", ".xlsx"), multiple = FALSE),
                    checkboxInput("header", i18n$t("文件包含表头"), TRUE),
                    radioButtons("sep", i18n$t("分隔符"),
                                 choices = setNames(c(",", ";", "\t"),
                                                    c(i18n_str("逗号"), i18n_str("分号"), i18n_str("制表符"))),
                                 selected = ","),
                    selectInput("na_handle", i18n$t("缺失值处理方式"),
                                choices = setNames(c("none", "mean", "median", "remove"),
                                                   c(i18n_str("不处理"), i18n_str("均值填充"), i18n_str("中位数填充"), i18n_str("删除缺失值"))),
                                selected = "none"),
                    actionButton("load_data", i18n$t("加载数据"), class = "btn-primary btn-block")
                  ),
                  hr(),
                  uiOutput("variable_selector"),
                  actionButton("apply_settings", i18n$t("应用设置"), class = "btn-info btn-block"),
                  hr(),
                  actionButton("reset_plot", i18n$t("重置图表"), class = "btn-warning btn-block")
                ),
                bs4Card(
                  title = i18n$t("图像自定义与下载"), width = 12, solidHeader = TRUE, status = "success",
                  colourMultiPickerDropdownUI("desc_color", label = i18n$t("颜色选择")),
                  h6(),
                  sliderInput("plot_alpha", i18n$t("透明度"), min = 0.1, max = 1, value = 0.7, step = 0.1),
                  numericInput("font_size", i18n$t("字体大小"), min = 8, max = 20, value = 12),
                  selectInput("plot_theme", i18n$t("图表主题"),
                              choices = setNames(c("theme_bw", "theme_minimal", "theme_dark", "theme_gray"),
                                                 c(i18n_str("经典"), i18n_str("简约"), i18n_str("暗色"), i18n_str("灰色"))),
                              selected = "theme_bw"),
                  hr(),
                  downloadButton("save_excel", i18n$t("保存统计结果为Excel"), class = "btn-success btn-block"),
                  hr(),
                  selectInput("plot_to_save", i18n$t("选择要保存的图形"),
                              choices = setNames(c("histogram", "boxplot", "density"),
                                                 c(i18n_str("直方图"), i18n_str("箱线图"), i18n_str("密度图")))),
                  radioButtons("image_format", i18n$t("保存格式"), choices = c("PDF" = "pdf", "PNG" = "png"), selected = "pdf"),
                  numericInput("save_plot_width", i18n$t("图形宽度(px)"), value = 800, min = 400, max = 1600),
                  numericInput("save_plot_height", i18n$t("图形高度(px)"), value = 600, min = 300, max = 1200),
                  downloadButton("save_plot", i18n$t("保存图形"), class = "btn-success btn-block")
                )
            )
          ),
          column(
            width = 8,
            div(id = "desc_right_content",
                fluidRow(uiOutput("value_boxes", width = 12)),
                fluidRow(
                  tabBox(width = 12, title = tagList(shiny::icon("chart-line"), i18n$t("统计分析结果")),
                         tabPanel(i18n$t("使用说明"),
                                  div(class = "guide-container",
                                      guide_header("chart-bar", i18n$t("描述性统计模块"),
                                                   i18n$t("对数值型变量进行集中趋势、离散程度与分布形态的探索")),
                                      div(class = "guide-flow",
                                          guide_step(1, "database", i18n$t("选择数据源"),
                                                     i18n$t("在左侧「参数设置」中选择内置数据集或上传文件，支持 "),
                                                     tags$span(class = "gs-kbd", "CSV / TSV / TXT / XLS / XLSX"),
                                                     i18n$t("。上传文件可设置表头、分隔符与缺失值处理方式，点击「加载数据」完成导入。")),
                                          guide_step(2, "list-check", i18n$t("选择分析变量"),
                                                     i18n$t("在「选择分析变量」下拉框中勾选希望分析的数值型变量（支持多选，默认排除"),
                                                     tags$span(class = "gs-kbd", "age"),
                                                     i18n$t("）。")),
                                          guide_step(3, "play", i18n$t("应用设置"),
                                                     i18n$t("点击「应用设置」按钮刷新右侧的统计指标卡和可视化图表。")),
                                          guide_step(4, "chart-line", i18n$t("查看结果"),
                                                     i18n$t("右侧顶部以数值卡展示均值、中位数、方差、标准差、最小值、最大值与四分位距；下方通过不同标签切换数据预览 / 直方图 / 箱线图 / 密度图。")),
                                          guide_step(5, "palette", i18n$t("自定义图形"),
                                                     i18n$t("在「图像自定义与下载」中调整颜色、透明度、字体和主题，实时预览效果。")),
                                          guide_step(6, "download", i18n$t("保存结果"),
                                                     i18n$t("「保存统计结果为 Excel」可导出描述性统计表；选择图形类型与输出格式后点击「保存图形」即可下载 "),
                                                     tags$span(class = "gs-kbd", "PDF / PNG"),
                                                     i18n$t(" 文件。"))
                                      ),
                                      guide_tip(tags$b(i18n$t("提示：")),
                                                i18n$t(" 若需要重置本模块所有参数，点击左侧底部「重置图表」按钮即可恢复默认状态。"))
                                  )
                         ),
                         tabPanel(i18n$t("数据预览"), DTOutput("data_preview")),
                         tabPanel(i18n$t("直方图"), plotlyOutput("plot_histogram", height = "100%")),
                         tabPanel(i18n$t("箱线图"), plotlyOutput("plot_boxplot", height = "100%")),
                         tabPanel(i18n$t("密度图"), plotlyOutput("plot_density", height = "100%"))
                  )
                )
            )
          )
        )
      ),
      
      # ============================================================-
      ## 5. 定性资料分析----
      # ============================================================-
      tabItem(
        tabName = "qualitative",
        h2(i18n$t("定性资料分析")),
        fluidRow(
          column(
            width = 4,
            div(class = "qual-sidebar-scroll", id = "qual_left_scroll",
                bs4Card(
                  title = i18n$t("参数设置"), width = 12, solidHeader = TRUE, status = "primary",
                  radioButtons("qual_data_source", i18n$t("选择数据源"),
                               choices = setNames(c("built_in", "upload"),
                                                  c(i18n_str("内置数据集"), i18n_str("上传文件"))),
                               selected = "built_in"),
                  conditionalPanel(
                    condition = "input.qual_data_source == 'built_in'",
                    selectInput("qual_built_in_dataset", i18n$t("选择内置数据集"), choices = names(built_in_datasets), selected = names(built_in_datasets)[1]),
                    actionButton("load_qual_built_in", i18n$t("加载内置数据集"), class = "btn-primary btn-block")
                  ),
                  conditionalPanel(
                    condition = "input.qual_data_source == 'upload'",
                    fileInput("qual_data_upload", i18n$t("上传定性分析数据集"), accept = c(".csv", ".tsv", ".txt", ".xls", ".xlsx"), multiple = FALSE),
                    checkboxInput("qual_header", i18n$t("文件包含表头"), TRUE),
                    radioButtons("qual_sep", i18n$t("分隔符"),
                                 choices = setNames(c(",", ";", "\t"),
                                                    c(i18n_str("逗号"), i18n_str("分号"), i18n_str("制表符"))),
                                 selected = ","),
                    selectInput("qual_na_handle", i18n$t("缺失值处理方式"),
                                choices = setNames(c("none", "remove"),
                                                   c(i18n_str("不处理"), i18n_str("删除缺失值"))),
                                selected = "none"),
                    actionButton("load_qual_data", i18n$t("加载数据"), class = "btn-primary btn-block")
                  ),
                  hr(),
                  h5(i18n$t("变量选择")),
                  uiOutput("qual_dependent_var_selector"),
                  uiOutput("qual_independent_var_selector"),
                  uiOutput("qual_strata_selector"),
                  actionButton("run_test", i18n$t("执行检验"), class = "btn-primary btn-block"),
                  hr(),
                  h5(i18n$t("有序变量设置")),
                  uiOutput("ordered_var_selector"),
                  uiOutput("ordered_levels_input"),
                  actionButton("apply_ordered", i18n$t("应用有序设置"), class = "btn-warning btn-block"),
                  actionButton("reset_ordered", i18n$t("重置所有有序"), class = "btn-secondary btn-block"),
                  hr(),
                  actionButton("reset_qual", i18n$t("重置分析"), class = "btn-warning btn-block"),
                  actionButton("reset_qual_data", i18n$t("重置数据"), class = "btn-warning btn-block")
                ),
                bs4Card(
                  title = i18n$t("图像自定义与下载"), width = 12, solidHeader = TRUE, status = "success",
                  colourMultiPickerDropdownUI("qual_color", label = i18n$t("颜色选择")),
                  sliderInput("qual_plot_alpha", i18n$t("透明度"), min = 0.1, max = 1, value = 0.7, step = 0.1),
                  numericInput("qual_font_size", i18n$t("字体大小"), min = 8, max = 20, value = 12),
                  selectInput("qual_plot_theme", i18n$t("图表主题"),
                              choices = setNames(c("theme_bw", "theme_minimal", "theme_dark", "theme_gray"),
                                                 c(i18n_str("经典"), i18n_str("简约"), i18n_str("暗色"), i18n_str("灰色"))),
                              selected = "theme_bw"),
                  hr(),
                  h5(i18n$t("热力图设置")),
                  checkboxInput("show_values", i18n$t("显示数值"), value = TRUE),
                  selectInput("heatmap_colors", i18n$t("配色方案"),
                              choices = setNames(
                                c("turbo","viridis","magma","inferno","plasma","mint","cherry","ocean","lavender","coral"),
                                c("turbo","viridis","magma","inferno","plasma",
                                  i18n_str("薄荷绿"), i18n_str("樱花粉"), i18n_str("海洋蓝"), i18n_str("薰衣草紫"), i18n_str("珊瑚橙"))
                              ),
                              selected = "turbo"),
                  actionButton("apply_qual_settings", i18n$t("应用图表设置"), class = "btn-info btn-block"),
                  hr(),
                  downloadButton("save_qual_excel", i18n$t("保存检验结果为Excel"), class = "btn-success btn-block"),
                  hr(),
                  selectInput("qual_plot_to_save", i18n$t("选择要保存的图形"),
                              choices = setNames(
                                c("mcnemar","pearson","corrected","fisher","wilcox","mantel","linear","ordered"),
                                c(i18n_str("McNemar 检验图"), i18n_str("Pearson 卡方图"), i18n_str("校正卡方图"),
                                  i18n_str("Fisher 图"), i18n_str("Wilcoxon 秩和检验图"), i18n_str("分层卡方图"),
                                  i18n_str("单向有序卡方图"), i18n_str("双向有序卡方图"))
                              )),
                  radioButtons("qual_image_format", i18n$t("保存格式"), choices = c("PDF" = "pdf", "PNG" = "png"), selected = "pdf"),
                  numericInput("qual_save_width", i18n$t("宽度(px)"), value = 800, min = 400, max = 1600),
                  numericInput("qual_save_height", i18n$t("高度(px)"), value = 600, min = 300, max = 1200),
                  downloadButton("save_qual_plot", i18n$t("保存图形"), class = "btn-success btn-block")
                )
            )
          ),
          column(
            width = 8,
            tabBox(id = "qual_right_box", width = 12, title = tagList(shiny::icon("table"), i18n$t("统计检验结果")),
                   tabPanel(i18n$t("使用说明"),
                            div(class = "guide-container",
                                guide_header("clipboard-list", i18n$t("定性资料分析模块"),
                                             i18n$t("对分类变量之间的关联进行卡方、Fisher、秩和、有序等多种统计检验")),
                                div(class = "guide-flow",
                                    guide_step(1, "database", i18n$t("加载数据"),
                                               i18n$t("在左侧「参数设置」选择内置数据集或上传数据文件，点击对应「加载」按钮完成导入。")),
                                    guide_step(2, "crosshairs", i18n$t("选择变量"),
                                               i18n$t("选择因变量（结局变量）与自变量（分组变量）；若做分层分析，再选择分层变量，否则保持为「None」。")),
                                    guide_step(3, "sort-amount-down", i18n$t("（可选）设置有序因子"),
                                               i18n$t("若分析涉及有序分类（单向 / 双向有序卡方），在「有序变量设置」中选择变量、输入水平顺序（英文逗号分隔），点击「应用有序设置」。")),
                                    guide_step(4, "play", i18n$t("执行检验"),
                                               i18n$t("点击「执行检验」按钮，系统将并行计算多种检验方法，结果分别显示在右侧对应的标签页中。"),
                                               sublist = list(
                                                 i18n$t("McNemar 检验图"),
                                                 i18n$t("Pearson 卡方图"),
                                                 i18n$t("Fisher 图"),
                                                 i18n$t("Wilcoxon 秩和检验图"),
                                                 i18n$t("分层卡方图"),
                                                 i18n$t("单向有序卡方图")
                                               )),
                                    guide_step(5, "chart-column", i18n$t("查看可视化"),
                                               i18n$t("每个检验 tab 内除了统计量与 p 值外，都附带相应的分组柱状图 / 热力图 / 箱线图，支持 plotly 悬停交互。")),
                                    guide_step(6, "download", i18n$t("自定义与下载"),
                                               i18n$t("在「图像自定义与下载」调整颜色、透明度、主题及热力图配色，可导出 "),
                                               tags$span(class = "gs-kbd", "Excel"),
                                               i18n$t(" 结果表，或选定单图后以 "),
                                               tags$span(class = "gs-kbd", "PDF / PNG"),
                                               i18n$t(" 格式下载。"))
                                ),
                                guide_tip(tags$b(i18n$t("自动适配提示：")),
                                          i18n$t(" 当 2×2 列联表期望频数 < 5 的单元格比例过高时，系统会自动将 Pearson 卡方替换为 Fisher 确切概率法，并在结果中标注。"))
                            )
                   ),
                   tabPanel(i18n$t("数据预览"), DTOutput("qual_data_preview")),
                   tabPanel(i18n$t("McNemar检验"), verbatimTextOutput("mcnemar_result"), plotlyOutput("mcnemar_plot", height = "100%")),
                   tabPanel(i18n$t("Pearson卡方检验"), verbatimTextOutput("pearson_result"), plotlyOutput("pearson_plot", height = "100%")),
                   tabPanel(i18n$t("校正卡方检验"), verbatimTextOutput("corrected_result"), plotlyOutput("corrected_plot", height = "100%")),
                   tabPanel(i18n$t("Fisher确切概率法"), verbatimTextOutput("fisher_result"), plotlyOutput("fisher_plot", height = "100%")),
                   tabPanel(i18n$t("非参数秩和检验"), verbatimTextOutput("wilcox_result"), plotlyOutput("wilcox_plot", height = "100%")),
                   tabPanel(i18n$t("分层卡方检验"), verbatimTextOutput("mantel_result"), plotlyOutput("mantel_plot", height = "100%")),
                   tabPanel(i18n$t("单向有序卡方"), verbatimTextOutput("linear_by_linear_result"), plotlyOutput("linear_plot", height = "100%")),
                   tabPanel(i18n$t("双向有序卡方"), verbatimTextOutput("ordered_assoc_result"), plotlyOutput("ordered_plot", height = "100%"))
            )
          )
        )
      ),
      
      # ============================================================-
      ## 6. 定量资料分析----
      # ============================================================-
      

      tabItem(
        tabName = "quantitative",
        h2(i18n$t("定量资料分析")),
        
        fluidRow(
          column(
            width = 4,
            bs4Card(
              title = i18n$t("参数设置"),
              width = 12,
              solidHeader = TRUE,
              status = "primary",
              
              fileInput("quant_file", i18n$t("上传 CSV/TSV 数据"),
                        accept = c(".csv", ".tsv", ".txt")),
              radioButtons("quant_data_mode", i18n$t("数据来源"),
                           choices = setNames(c("builtin", "upload"),
                                              c(i18n_str("内置示例数据集"), i18n_str("上传文件"))),
                           selected = "builtin", inline = TRUE),
              conditionalPanel(
                condition = "input.quant_data_mode == 'builtin'",
                selectInput("quant_builtin_dataset", i18n$t("选择内置数据集"),
                            choices = setNames(
                              c("quant_independent_two_group", "quant_paired_before_after", "quant_multi_group"),
                              c(i18n_str("独立两组示例（适合 独立样本 t / Mann-Whitney U）"),
                                i18n_str("配对前后示例（适合 配对 t / Wilcoxon 符号秩）"),
                                i18n_str("三组比较示例（适合 ANOVA / Kruskal-Wallis）"))
                            ),
                            selected = "quant_independent_two_group"),
                downloadButton("quant_download_example", i18n$t("下载当前示例数据"), class = "btn-success btn-block")
              ),
              hr(),
              
              selectInput("quant_type", i18n$t("分析类型"),
                          choices = setNames(
                            c("ind_t", "paired_t", "mann_whitney", "wilcoxon_sr", "anova", "kruskal"),
                            c(i18n_str("独立样本 t 检验（两组-参数）"),
                              i18n_str("配对样本 t 检验（配对-参数）"),
                              i18n_str("Mann-Whitney U 检验（两组-非参数）"),
                              i18n_str("Wilcoxon 符号秩检验（配对-非参数）"),
                              i18n_str("单因素 ANOVA（多组-参数）"),
                              i18n_str("Kruskal-Wallis 检验（多组-非参数）"))
                          ),
                          selected = "ind_t"),
              
              conditionalPanel(
                condition = "input.quant_type == 'ind_t'",
                helpText(i18n$t("独立样本 t 检验：比较两个独立组的均值差异。")),
                helpText(i18n$t("前提：正态分布、方差齐性（自动检测并调整）。")),
                helpText(i18n$t("示例：治疗组 vs 对照组的血压值。"))
              ),
              conditionalPanel(
                condition = "input.quant_type == 'paired_t'",
                helpText(i18n$t("配对样本 t 检验：比较同一组受试者前后测量值的差异。")),
                helpText(i18n$t("前提：差值服从正态分布。")),
                helpText(i18n$t("示例：干预前后的体重变化。"))
              ),
              conditionalPanel(
                condition = "input.quant_type == 'mann_whitney'",
                helpText(i18n$t("Mann-Whitney U 检验（Wilcoxon 秩和检验）：")),
                helpText(i18n$t("两组独立样本的非参数检验，不要求正态分布。"))
              ),
              conditionalPanel(
                condition = "input.quant_type == 'wilcoxon_sr'",
                helpText(i18n$t("Wilcoxon 符号秩检验：配对样本的非参数替代方案。")),
                helpText(i18n$t("不要求差值服从正态分布。"))
              ),
              conditionalPanel(
                condition = "input.quant_type == 'anova'",
                helpText(i18n$t("单因素方差分析（ANOVA）：比较三组及以上均值差异。")),
                helpText(i18n$t("显著时进行 Tukey HSD 事后两两比较。"))
              ),
              conditionalPanel(
                condition = "input.quant_type == 'kruskal'",
                helpText(i18n$t("Kruskal-Wallis 检验：多组独立样本非参数检验。")),
                helpText(i18n$t("显著时进行 Dunn 事后两两比较。"))
              ),
              hr(),
              
              uiOutput("quant_value_ui"),
              uiOutput("quant_group_ui"),
              uiOutput("quant_paired_ui"),
              
              numericInput("quant_alpha", i18n$t("显著性水平 alpha"), value = 0.05,
                           min = 0.001, max = 0.10, step = 0.01),
              
              conditionalPanel(
                condition = "input.quant_type == 'ind_t' || input.quant_type == 'anova'",
                checkboxInput("quant_var_test", i18n$t("显示方差齐性检验（Levene）"), value = TRUE)
              ),
              
              checkboxInput("quant_effect_size", i18n$t("计算效应量"), value = TRUE),
              helpText(i18n$t("t 检验: Cohen's d; ANOVA: eta-squared; 非参数: r")),
              hr(),
              
              actionButton("quant_run", i18n$t("开始分析"), class = "btn-primary btn-block")
            )
          ),
          
          column(
            width = 8,
            bs4Card(
              title = i18n$t("结果输出"),
              width = 12,
              tabsetPanel(
                id = "quant_tabs",
                
                tabPanel(i18n$t("使用说明"),
                         div(class = "guide-container",
                             guide_header("calculator", i18n$t("定量资料分析模块"),
                                          i18n$t("比较连续型变量在不同组别间的均值或分布差异")),
                             div(class = "guide-flow",
                                 guide_step(1, "database", i18n$t("选择数据源"),
                                            i18n$t("可使用内置示例数据（独立两组 / 配对前后 / 三组比较）或上传 CSV / TSV / TXT 文件。")),
                                 guide_step(2, "vial", i18n$t("选择分析类型"),
                                            i18n$t("根据研究设计选择合适的检验："),
                                            sublist = list(
                                              i18n$t("独立样本 t 检验（两组独立、参数）"),
                                              i18n$t("配对样本 t 检验（配对设计、参数）"),
                                              i18n$t("Mann-Whitney U 检验（两组独立、非参数）"),
                                              i18n$t("Wilcoxon 符号秩检验（配对、非参数）"),
                                              i18n$t("单因素 ANOVA（多组、参数）"),
                                              i18n$t("Kruskal-Wallis 检验（多组、非参数）")
                                            )),
                                 guide_step(3, "crosshairs", i18n$t("指定变量"),
                                            i18n$t("按界面提示选择连续结局变量、分组变量（如适用）及配对标识变量（如适用）。")),
                                 guide_step(4, "sliders", i18n$t("设置参数"),
                                            i18n$t("调整显著性水平 "),
                                            tags$span(class = "gs-kbd", i18n_str("α（默认 0.05）")),
                                            i18n$t("，选择是否进行方差齐性检验（Levene）及计算效应量（Cohen's d / η² / r）。")),
                                 guide_step(5, "play", i18n$t("执行分析"),
                                            i18n$t("点击「开始分析」，右侧 tab 依次展示：正态性检验、方差齐性、主检验结果、事后两两比较及结果解读。")),
                                 guide_step(6, "download", i18n$t("下载结果"),
                                            i18n$t("在「图形输出」tab 下可下载结果表（CSV）以及图形（"),
                                            tags$span(class = "gs-kbd", "PNG / PDF"), i18n$t("）。"))
                             ),
                             guide_tip(tags$b(i18n$t("自动适配提示：")),
                                       i18n$t(" 系统会根据正态性与方差齐性结果给出警告；若严重违反前提，建议改用对应的非参数方法。"))
                         )),
                
                tabPanel(i18n$t("数据概览"),
                         DTOutput("quant_head"),
                         hr(),
                         verbatimTextOutput("quant_desc_stats")),
                
                tabPanel(i18n$t("正态性检验"),
                         DTOutput("quant_normality_tbl"),
                         helpText(i18n$t("Shapiro-Wilk 检验：p < alpha 拒绝正态假设")),
                         plotOutput("quant_qq_plot", height = "480px")),
                
                tabPanel(i18n$t("方差齐性检验"),
                         verbatimTextOutput("quant_var_test_text"),
                         helpText(i18n$t("Levene 检验：p < alpha 拒绝方差齐性假设"))),
                
                tabPanel(i18n$t("主检验结果"),
                         verbatimTextOutput("quant_main_text"),
                         hr(),
                         DTOutput("quant_main_tbl"),
                         helpText(i18n$t("完整统计量、p 值、置信区间、效应量"))),
                
                tabPanel(i18n$t("事后比较"),
                         DTOutput("quant_posthoc_tbl"),
                         helpText(i18n$t("仅在 ANOVA / Kruskal-Wallis 显著时使用"))),
                
                tabPanel(i18n$t("结果解读"),
                         uiOutput("quant_interpret_ui")),
                
                tabPanel(i18n$t("图形输出"),
                         plotOutput("quant_plot", height = "540px"),
                         hr(),
                         plotOutput("quant_plot2", height = "400px"),
                         hr(),
                         fluidRow(
                           column(4, downloadButton("quant_download_csv", i18n$t("下载结果表（CSV）"), class = "btn-success btn-block")),
                           column(4, downloadButton("quant_download_plot_png", i18n$t("下载图形（PNG）"), class = "btn-info btn-block")),
                           column(4, downloadButton("quant_download_plot_pdf", i18n$t("下载图形（PDF）"), class = "btn-primary btn-block"))
                         ))
              )
            )
          )
        )
      ),

      # ============================================================-
      ## 7. 相关性分析----
      # ============================================================-

      tabItem(
        tabName = "correlation",
        h2(i18n$t("相关性分析")),
        fluidRow(
          column(
            width = 4,
            bs4Card(
              title = i18n$t("参数设置"),
              width = 12,
              solidHeader = TRUE,
              status = "primary",
              fileInput("corr_file", i18n$t("上传 CSV/TSV 数据"),
                        accept = c(".csv", ".tsv", ".txt")),
              checkboxInput("corr_use_example", i18n$t("使用内置示例（189例新生儿相关性数据）"), value = TRUE),
              helpText(i18n$t("示例数据：189例新生儿/产妇资料，适合多变量相关分析。")),
              downloadButton("corr_download_example", i18n$t("下载示例数据"), class = "btn-success btn-block"),
              hr(),
              uiOutput("corr_vars_ui"),
              selectInput("corr_method", i18n$t("相关系数方法"),
                          choices = c("Pearson" = "pearson",
                                      "Spearman" = "spearman",
                                      "Kendall" = "kendall"),
                          selected = "pearson"),
              helpText(i18n$t("Pearson：连续正态数据；Spearman：有序/非正态；Kendall：小样本有序数据")),
              selectInput("corr_use", i18n$t("缺失值处理"),
                          choices = setNames(c("pairwise.complete.obs", "complete.obs"),
                                             c(i18n_str("成对删除"), i18n_str("整行删除"))),
                          selected = "pairwise.complete.obs"),
              hr(),
              checkboxInput("corr_partial", i18n$t("计算偏相关"), value = FALSE),
              conditionalPanel(
                condition = "input.corr_partial == true",
                uiOutput("corr_control_ui"),
                helpText(i18n$t("偏相关：控制第三方变量后两变量间的净相关"))
              ),
              hr(),
              numericInput("corr_alpha", i18n$t("显著性水平 α"), value = 0.05,
                           min = 0.001, max = 0.10, step = 0.01),
              selectInput("corr_plot_method", i18n$t("热力图样式"),
                          choices = setNames(c("circle","square","ellipse","number","color","pie"),
                                             c(i18n_str("圆形"), i18n_str("方形"), i18n_str("椭圆"),
                                               i18n_str("数字"), i18n_str("色块"), i18n_str("饼图"))),
                          selected = "circle"),
              selectInput("corr_plot_type", i18n$t("显示区域"),
                          choices = setNames(c("full","upper","lower"),
                                             c(i18n_str("完整矩阵"), i18n_str("上三角"), i18n_str("下三角"))),
                          selected = "upper"),
              checkboxInput("corr_show_sig", i18n$t("热力图中标注不显著（×）"), value = TRUE),
              hr(),
              uiOutput("corr_scatter_x_ui"),
              uiOutput("corr_scatter_y_ui"),
              actionButton("corr_run", i18n$t("开始分析"), class = "btn-primary btn-block")
            )
          ),
          column(
            width = 8,
            bs4Card(
              title = i18n$t("结果输出"),
              width = 12,
              tabsetPanel(
                id = "corr_tabs",
                tabPanel(i18n$t("使用说明"), value = "guide",
                         div(class = "guide-container",
                             guide_header("project-diagram", i18n$t("相关性分析模块"),
                                          i18n$t("探索多个数值变量之间的线性或单调关联强度")),
                             div(class = "guide-flow",
                                 guide_step(1, "database", i18n$t("准备数据"),
                                            i18n$t("使用内置 189 例新生儿 / 产妇示例数据，或上传 CSV / TSV 文件（每列一个变量，至少包含 2 个数值变量）。")),
                                 guide_step(2, "list-check", i18n$t("选择变量"),
                                            i18n$t("在「选择变量」中勾选欲进行相关分析的多个数值变量（≥ 2 个）。")),
                                 guide_step(3, "ruler-combined", i18n$t("选择相关方法"),
                                            i18n$t("根据数据特征选择合适方法："),
                                            sublist = list(
                                              i18n$t("Pearson — 连续且近似正态"),
                                              i18n$t("Spearman — 有序或非正态"),
                                              i18n$t("Kendall — 小样本或有大量并列秩")
                                            )),
                                 guide_step(4, "filter", i18n$t("（可选）偏相关"),
                                            i18n$t("勾选「计算偏相关」并选择控制变量，可得到排除第三方变量影响后的净相关系数。")),
                                 guide_step(5, "palette", i18n$t("设置图形"),
                                            i18n$t("调整热力图样式（圆形 / 方形 / 椭圆 / 数字 / 色块 / 饼图）、显示区域（完整 / 上三角 / 下三角），是否标注不显著项（×）。")),
                                 guide_step(6, "chart-simple", i18n$t("查看结果"),
                                            i18n$t("右侧 tab 提供：相关系数矩阵、p 值矩阵、含 95%CI 的综合结果表、偏相关结果、定制化热力图与变量对散点图。")),
                                 guide_step(7, "download", i18n$t("下载结果"),
                                            i18n$t("综合结果表可下载 CSV；热力图与散点图 tab 内分别提供 PNG / PDF 下载按钮。"))
                             )
                         )),
                tabPanel(i18n$t("数据概览"), value = "head", DTOutput("corr_head")),
                tabPanel(i18n$t("相关系数矩阵"), value = "matrix",
                         DTOutput("corr_matrix_tbl"),
                         helpText(i18n$t("单元格 = 相关系数 r"))),
                tabPanel(i18n$t("P 值矩阵"), value = "pval",
                         DTOutput("corr_pval_tbl"),
                         helpText(i18n$t("单元格 = p 值；红色 = 显著"))),
                tabPanel(i18n$t("综合结果表"), value = "detail",
                         DTOutput("corr_detail_tbl"),
                         helpText(i18n$t("每对变量一行：r、p、95%CI、效应量等级")),
                         downloadButton("corr_download_csv", i18n$t("下载结果（CSV）"))),
                tabPanel(i18n$t("偏相关结果"), value = "partial",
                         DTOutput("corr_partial_tbl"),
                         helpText(i18n$t("控制变量后的偏相关系数与 p 值"))),
                tabPanel(i18n$t("热力图"), value = "heatmap",
                         plotOutput("corr_heatmap", height = "560px"),
                         hr(),
                         fluidRow(
                           column(6, downloadButton("corr_download_heatmap_png", i18n$t("下载热力图（PNG）"), class = "btn-info btn-block")),
                           column(6, downloadButton("corr_download_heatmap_pdf", i18n$t("下载热力图（PDF）"), class = "btn-primary btn-block"))
                         )),
                tabPanel(i18n$t("散点图"), value = "scatter",
                         plotOutput("corr_scatter", height = "520px"),
                         verbatimTextOutput("corr_scatter_test"),
                         hr(),
                         fluidRow(
                           column(6, downloadButton("corr_download_scatter_png", i18n$t("下载散点图（PNG）"), class = "btn-info btn-block")),
                           column(6, downloadButton("corr_download_scatter_pdf", i18n$t("下载散点图（PDF）"), class = "btn-primary btn-block"))
                         ))
              )
            )
          )
        )
      ),

      # ============================================================-
      ## 8. 一致性检验----
      # ============================================================-

      tabItem(
        tabName = "consistency",
        h2(i18n$t("一致性检验")),
        fluidRow(
          column(
            width = 4,
            bs4Card(
              title = i18n$t("参数设置"),
              width = 12,
              solidHeader = TRUE,
              status = "primary",
              fileInput("agree_file", i18n$t("上传 CSV/TSV 数据"),
                        accept = c(".csv", ".tsv", ".txt")),
              radioButtons("agree_data_mode", i18n$t("数据来源"),
                           choices = setNames(c("builtin", "upload"),
                                              c(i18n_str("内置示例数据集"), i18n_str("上传文件"))),
                           selected = "builtin", inline = TRUE),
              downloadButton("agree_download_example", i18n$t("下载当前示例数据"), class = "btn-success btn-block"),
              hr(),
              selectInput("agree_type", i18n$t("分析类型"),
                          choices = setNames(
                            c("cronbach", "cohen_kappa", "weighted_kappa", "fleiss_kappa", "icc", "bland_altman"),
                            c(i18n_str("Cronbach's α（量表内部一致性）"),
                              i18n_str("Cohen's Kappa（两评定者-分类）"),
                              i18n_str("加权 Kappa（两评定者-有序分类）"),
                              i18n_str("Fleiss' Kappa（多评定者-分类）"),
                              i18n_str("ICC（组内相关系数-连续）"),
                              i18n_str("Bland-Altman（方法比较-连续）"))
                          ),
                          selected = "cronbach"),
              conditionalPanel(
                condition = "input.agree_type == 'cronbach'",
                helpText(i18n$t("Cronbach's α：评价量表/问卷各条目的内部一致性。")),
                helpText(i18n$t("数据格式：每列 = 一个条目（item），每行 = 一个被试。"))
              ),
              conditionalPanel(
                condition = "input.agree_type == 'cohen_kappa'",
                helpText(i18n$t("Cohen's Kappa：两位评定者对同一组样本的分类一致性。")),
                helpText(i18n$t("数据格式：恰好两列（评定者1、评定者2），每行 = 一个样本。"))
              ),
              conditionalPanel(
                condition = "input.agree_type == 'weighted_kappa'",
                helpText(i18n$t("加权 Kappa：两位评定者对有序分类的一致性。"))
              ),
              conditionalPanel(
                condition = "input.agree_type == 'fleiss_kappa'",
                helpText(i18n$t("Fleiss' Kappa：多位评定者对同一组样本的分类一致性。"))
              ),
              conditionalPanel(
                condition = "input.agree_type == 'icc'",
                helpText(i18n$t("ICC（组内相关系数）：评估多位评定者对连续测量值的一致性。"))
              ),
              conditionalPanel(
                condition = "input.agree_type == 'bland_altman'",
                helpText(i18n$t("Bland-Altman 分析：比较两种测量方法的一致性（连续值）。"))
              ),
              hr(),
              uiOutput("agree_vars_ui"),
              conditionalPanel(
                condition = "input.agree_type == 'icc'",
                selectInput("icc_model", i18n$t("ICC 模型"),
                            choices = c("oneway" = "oneway", "twoway" = "twoway"),
                            selected = "twoway"),
                selectInput("icc_type", i18n$t("ICC 类型"),
                            choices = c("consistency" = "consistency", "agreement" = "agreement"),
                            selected = "consistency"),
                selectInput("icc_unit", i18n$t("单位"),
                            choices = c("single" = "single", "average" = "average"),
                            selected = "single"),
                helpText(i18n$t("oneway = 评定者随机，twoway = 评定者固定；"),
                         i18n$t("consistency = 不考虑系统误差，agreement = 考虑系统误差；"),
                         i18n$t("single = 单个评定者可靠性，average = 多评定者平均可靠性。"))
              ),
              conditionalPanel(
                condition = "input.agree_type == 'weighted_kappa'",
                selectInput("kappa_weight", i18n$t("加权方式"),
                            choices = setNames(c("linear", "quadratic"),
                                               c(i18n_str("linear（线性）"), i18n_str("quadratic（平方）"))),
                            selected = "quadratic")
              ),
              numericInput("agree_alpha", i18n$t("显著性水平 α"), value = 0.05,
                           min = 0.001, max = 0.10, step = 0.01),
              hr(),
              actionButton("agree_run", i18n$t("开始分析"), class = "btn-primary btn-block")
            )
          ),
          column(
            width = 8,
            bs4Card(
              title = i18n$t("结果输出"),
              width = 12,
              tabsetPanel(
                id = "agree_tabs",
                tabPanel(i18n$t("使用说明"), value = "guide",
                         div(class = "guide-container",
                             guide_header("check-circle", i18n$t("一致性检验模块"),
                                          i18n$t("评价量表、评定者或测量方法之间的一致性与可重复性")),
                             div(class = "guide-flow",
                                 guide_step(1, "database", i18n$t("准备数据"),
                                            i18n$t("使用内置示例或上传 CSV / TSV 文件。数据格式需匹配所选分析类型，详见步骤 2。")),
                                 guide_step(2, "vial", i18n$t("选择分析类型"),
                                            i18n$t("本模块支持的一致性方法："),
                                            sublist = list(
                                              tagList(tags$b("Cronbach's α"), " — ", i18n$t("量表内部一致性（每列一条目）")),
                                              tagList(tags$b("Cohen's Kappa"), " — ", i18n$t("两评定者分类一致性")),
                                              tagList(tags$b(i18n$t("加权 Kappa")), " — ", i18n$t("两评定者有序分类（可选线性 / 平方权重）")),
                                              tagList(tags$b("Fleiss' Kappa"), " — ", i18n$t("多评定者分类一致性")),
                                              tagList(tags$b("ICC"), " — ", i18n$t("组内相关系数（连续型测量）")),
                                              tagList(tags$b("Bland-Altman"), " — ", i18n$t("两种测量方法的一致性分析"))
                                            )),
                                 guide_step(3, "list-check", i18n$t("选择变量"),
                                            i18n$t("在「选择变量」中勾选参与分析的列。")),
                                 guide_step(4, "sliders", i18n$t("设置参数"),
                                            i18n$t("调整显著性水平 α；按需设置 Kappa 加权方式（linear / quadratic）或 ICC 模型参数（oneway / twoway，consistency / agreement，single / average）。")),
                                 guide_step(5, "play", i18n$t("执行分析"),
                                            i18n$t("点击「开始分析」，右侧依次展示统计量、置信区间、解读建议及 Bland-Altman 或散点可视化。")),
                                 guide_step(6, "download", i18n$t("下载结果"),
                                            i18n$t("在「分析结果」tab 下载 CSV，在「图形输出」tab 下载 "),
                                            tags$span(class = "gs-kbd", "PNG / PDF"), i18n$t("。"))
                             )
                         )),
                tabPanel(i18n$t("数据概览"), value = "head", DTOutput("agree_head")),
                tabPanel(i18n$t("分析结果"), value = "result",
                         verbatimTextOutput("agree_result_text"),
                         hr(),
                         DTOutput("agree_result_tbl"),
                         helpText(i18n$t("结果解读参考见“结果解读”标签页")),
                         hr(),
                         downloadButton("agree_download_csv", i18n$t("下载分析结果（CSV）"), class = "btn-success")),
                tabPanel(i18n$t("结果解读"), value = "interpret", uiOutput("agree_interpret_ui")),
                tabPanel(i18n$t("图形输出"), value = "plot",
                         plotOutput("agree_plot", height = "560px"),
                         hr(),
                         fluidRow(
                           column(6, downloadButton("agree_download_plot_png", i18n$t("下载图形（PNG）"), class = "btn-info btn-block")),
                           column(6, downloadButton("agree_download_plot_pdf", i18n$t("下载图形（PDF）"), class = "btn-primary btn-block"))
                         )),
                tabPanel(i18n$t("交叉表 / 频率表"), value = "crosstab",
                         DTOutput("agree_crosstab"),
                         helpText(i18n$t("仅适用于分类变量的 Kappa 分析")))
              )
            )
          )
        )
      ),

     
      
      # ============================================================-
      ## 9. 生存数据与回归分析----
      # ============================================================-
      tabItem(
        tabName = "survival",
        fluidRow(
          column(
            width = 4,
            bs4Card(
              title = i18n$t("参数设置"),
              width = 12,
              fileInput("file", i18n$t("上传 CSV/TSV 数据"), accept = c(".csv", ".tsv", ".txt")),
              checkboxInput("use_example", i18n$t("使用内置示例"), value = TRUE),
              helpText(i18n$t("示例数据仅用于演示：")),
              helpText("coxph, survreg, cch -> survival::lung;"),
              helpText("clogit -> survival::infert;"),
              helpText("gamma, inverse.gaussian -> datasets::ChickWeight"),
              helpText("nls -> datasets::Puromycin"),
              helpText("aov -> datasets::PlantGrowth"),
              helpText(i18n$t("其他 -> mtcars")),
              hr(),
              uiOutput("method_ui"),
              uiOutput("y_block_ui"),
              uiOutput("x_ui"),
              uiOutput("x2_ui"),
              uiOutput("group_ui"),
              uiOutput("strata_ui"),
              uiOutput("xvar_ui"),
              numericInput("n_workers", i18n$t("并行工作线程 n_workers"), value = 1, min = 1, step = 1),
              actionButton("run", i18n$t("开始建模"), class = "btn-primary")
            )
          ),
          column(
            width = 8,
            bs4Card(
              title = i18n$t("结果输出"),
              width = 12,
              tabsetPanel(
                id = "br_tabs",
                tabPanel(i18n$t("使用说明"), value = "guide",
                         div(class = "guide-container",
                             guide_header("hourglass", i18n$t("生存数据与回归分析模块"),
                                          i18n$t("支持线性、广义线性、Cox、条件 Logistic 等多种回归与生存模型")),
                             div(class = "guide-flow",
                                 guide_step(1, "database", i18n$t("准备数据"),
                                            i18n$t("勾选「使用内置示例」以载入默认演示数据（不同方法对应不同数据集），或上传自己的 CSV / TSV / TXT 文件。")),
                                 guide_step(2, "vial", i18n$t("选择建模方法"),
                                            i18n$t("支持的模型类型："),
                                            sublist = list(
                                              i18n$t("线性回归（lm）与 ANOVA（aov）"),
                                              i18n$t("广义线性模型：Logistic / Poisson / Gamma / Inverse Gaussian"),
                                              i18n$t("Cox 比例风险回归（coxph）"),
                                              i18n$t("参数生存模型（survreg）"),
                                              i18n$t("条件 Logistic 回归（clogit）"),
                                              i18n$t("非线性最小二乘（nls）")
                                            )),
                                 guide_step(3, "crosshairs", i18n$t("指定变量"),
                                            i18n$t("按界面提示选择结局变量（生存分析需指定时间与事件状态）、自变量、分组 / 分层变量、样条变量等。")),
                                 guide_step(4, "microchip", i18n$t("设置线程与运行"),
                                            i18n$t("设置并行工作线程数（"),
                                            tags$span(class = "gs-kbd", "n_workers"),
                                            i18n$t("），然后点击「开始建模」。")),
                                 guide_step(5, "chart-line", i18n$t("查看结果"),
                                            i18n$t("右侧 tab 依次提供：数据概览、Tidy 结果表、发表型 / 环形森林图、拟合线（visreg）、残差诊断、风险网络、列线图。Cox 回归额外提供生存曲线与比例风险假设诊断。")),
                                 guide_step(6, "download", i18n$t("下载图表"),
                                            i18n$t("进入「下载图表」tab，先选定要下载的图形，再点击相应按钮导出 "),
                                            tags$span(class = "gs-kbd", "PNG / PDF"),
                                            i18n$t("；Tidy 结果表可下载 CSV 格式。"))
                             ),
                             guide_tip(tags$b(i18n$t("提示：")),
                                       i18n$t(" 「生存曲线（Cox）」与「Cox 诊断」两个 tab 仅在方法选择为 "),
                                       tags$span(class = "gs-kbd", "coxph"),
                                       i18n$t(" 时渲染图形，其他方法下会显示空白。"))
                         )),
                tabPanel(i18n$t("数据概览"),     value = "head",          DTOutput("head")),
                tabPanel(i18n$t("Tidy 结果表"),  value = "tidy",          DTOutput("tbl")),
                tabPanel(i18n$t("发表型森林图"), value = "forest",        plotOutput("forest", height = 520)),
                tabPanel(i18n$t("环形森林图"),   value = "forest_circle", plotOutput("forest_circle", height = 520)),
                tabPanel(i18n$t("拟合线（visreg）"), value = "fitline",   plotOutput("fitline", height = 520)),
                tabPanel(i18n$t("残差诊断"),     value = "residuals",     plotOutput("residuals", height = 520)),
                tabPanel(i18n$t("风险网络"),     value = "risk_net",      plotOutput("risk_net", height = 620)),
                tabPanel(i18n$t("列线图（Nomogram）"), value = "nomogram", plotOutput("nomogram", height = 620)),
                tabPanel(i18n$t("生存曲线（Cox）"), value = "surv",
                         conditionalPanel("input.method == 'coxph'", plotOutput("surv", height = 520)),
                         conditionalPanel("input.method != 'coxph'")
                ),
                tabPanel(i18n$t("Cox 诊断"), value = "cox_diag",
                         conditionalPanel("input.method == 'coxph'", plotOutput("cox_diag", height = 520)),
                         conditionalPanel("input.method != 'coxph'")
                ),
                tabPanel(i18n$t("下载图表"), value = "download",
                         h4(i18n$t("选择要下载的图表")),
                         selectInput("reg_plot_to_save", i18n$t("选择图表"),
                                     choices = setNames(
                                       c("forest","forest_circle","fitline","residuals","risk_net","nomogram","surv","cox_diag"),
                                       c(i18n_str("发表型森林图"), i18n_str("环形森林图"),
                                         i18n_str("拟合线"),       i18n_str("残差诊断"),
                                         i18n_str("风险网络"),     i18n_str("列线图"),
                                         i18n_str("生存曲线"),     i18n_str("Cox诊断")))),
                         fluidRow(
                           column(4, downloadButton("reg_download_plot_png", i18n$t("下载图形（PNG）"), class = "btn-info btn-block")),
                           column(4, downloadButton("reg_download_plot_pdf", i18n$t("下载图形（PDF）"), class = "btn-primary btn-block")),
                           column(4, downloadButton("download_csv", i18n$t("下载 Tidy 结果（CSV）"), class = "btn-success btn-block"))
                         )
                )
              )
            )
          )
        )
      )
    ) # end tabItems
  ) # end dashboardBody
) # end dashboardPage


# ============================================================-
# Server 部分----
# ============================================================-
server <- function(input, output, session) {
  
  
  # ==========================================================-
  ## 多语言切换监听器----
  # ==========================================================-
  observeEvent(input$selected_language, {
    # 让前端通过 JS 切换所有 i18n$t() 包装的静态文本
    shiny.i18n::update_lang(input$selected_language)
    # 同步切换 R6 对象状态，让所有 reactive 中的 i18n$t() 也使用新语言
    i18n$set_translation_language(input$selected_language)
  }, ignoreInit = TRUE)
  
  # 提供一个供 reactive 使用的语言信号
  current_lang <- reactive({
    input$selected_language %||% "en"
  })
  
  # 反馈类型选项的多语言切换
  observe({
    current_lang()   # 让本 observer 依赖语言信号
    updateSelectInput(session, "feedback_type",
                      choices = setNames(
                        c("suggestion", "bug", "question", "other"),
                        c(i18n_str("功能建议"), i18n_str("Bug报告"),
                          i18n_str("使用咨询"), i18n_str("其他"))
                      ),
                      selected = isolate(input$feedback_type) %||% "suggestion"
    )
    
    # ---- 描述性统计 ----
    updateRadioButtons(session, "data_source",
                       choiceNames = c(i18n_str("内置数据集"), i18n_str("上传文件")),
                       choiceValues = c("built_in", "upload"),
                       selected = isolate(input$data_source) %||% "built_in")
    
    updateRadioButtons(session, "sep",
                       choiceNames = c(i18n_str("逗号"), i18n_str("分号"), i18n_str("制表符")),
                       choiceValues = c(",", ";", "\t"),
                       selected = isolate(input$sep) %||% ",")
    
    updateSelectInput(session, "na_handle",
                      choices = setNames(c("none", "mean", "median", "remove"),
                                         c(i18n_str("不处理"), i18n_str("均值填充"),
                                           i18n_str("中位数填充"), i18n_str("删除缺失值"))),
                      selected = isolate(input$na_handle) %||% "none")
    
    updateSelectInput(session, "plot_theme",
                      choices = setNames(c("theme_bw", "theme_minimal", "theme_dark", "theme_gray"),
                                         c(i18n_str("经典"), i18n_str("简约"), i18n_str("暗色"), i18n_str("灰色"))),
                      selected = isolate(input$plot_theme) %||% "theme_bw")
    
    updateSelectInput(session, "plot_to_save",
                      choices = setNames(c("histogram", "boxplot", "density"),
                                         c(i18n_str("直方图"), i18n_str("箱线图"), i18n_str("密度图"))),
                      selected = isolate(input$plot_to_save) %||% "histogram")
    
    # ---- 定性资料分析 ----
    updateRadioButtons(session, "qual_data_source",
                       choiceNames = c(i18n_str("内置数据集"), i18n_str("上传文件")),
                       choiceValues = c("built_in", "upload"),
                       selected = isolate(input$qual_data_source) %||% "built_in")
    
    updateRadioButtons(session, "qual_sep",
                       choiceNames = c(i18n_str("逗号"), i18n_str("分号"), i18n_str("制表符")),
                       choiceValues = c(",", ";", "\t"),
                       selected = isolate(input$qual_sep) %||% ",")
    
    updateSelectInput(session, "qual_na_handle",
                      choices = setNames(c("none", "remove"),
                                         c(i18n_str("不处理"), i18n_str("删除缺失值"))),
                      selected = isolate(input$qual_na_handle) %||% "none")
    
    updateSelectInput(session, "qual_plot_theme",
                      choices = setNames(c("theme_bw", "theme_minimal", "theme_dark", "theme_gray"),
                                         c(i18n_str("经典"), i18n_str("简约"), i18n_str("暗色"), i18n_str("灰色"))),
                      selected = isolate(input$qual_plot_theme) %||% "theme_bw")
    
    updateSelectInput(session, "heatmap_colors",
                      choices = setNames(
                        c("turbo","viridis","magma","inferno","plasma","mint","cherry","ocean","lavender","coral"),
                        c("turbo","viridis","magma","inferno","plasma",
                          i18n_str("薄荷绿"), i18n_str("樱花粉"), i18n_str("海洋蓝"),
                          i18n_str("薰衣草紫"), i18n_str("珊瑚橙"))),
                      selected = isolate(input$heatmap_colors) %||% "turbo")
    
    updateSelectInput(session, "qual_plot_to_save",
                      choices = setNames(
                        c("mcnemar","pearson","corrected","fisher","wilcox","mantel","linear","ordered"),
                        c(i18n_str("McNemar 检验图"), i18n_str("Pearson 卡方图"),
                          i18n_str("校正卡方图"), i18n_str("Fisher 图"),
                          i18n_str("Wilcoxon 秩和检验图"), i18n_str("分层卡方图"),
                          i18n_str("单向有序卡方图"), i18n_str("双向有序卡方图"))),
                      selected = isolate(input$qual_plot_to_save) %||% "mcnemar")
    
    # ---- 定量资料分析 ----
    updateRadioButtons(session, "quant_data_mode",
                       choiceNames = c(i18n_str("内置示例数据集"), i18n_str("上传文件")),
                       choiceValues = c("builtin", "upload"),
                       selected = isolate(input$quant_data_mode) %||% "builtin",
                       inline = TRUE)
    
    updateSelectInput(session, "quant_builtin_dataset",
                      choices = setNames(
                        c("quant_independent_two_group", "quant_paired_before_after", "quant_multi_group"),
                        c(i18n_str("独立两组示例（适合 独立样本 t / Mann-Whitney U）"),
                          i18n_str("配对前后示例（适合 配对 t / Wilcoxon 符号秩）"),
                          i18n_str("三组比较示例（适合 ANOVA / Kruskal-Wallis）"))),
                      selected = isolate(input$quant_builtin_dataset) %||% "quant_independent_two_group")
    
    updateSelectInput(session, "quant_type",
                      choices = setNames(
                        c("ind_t", "paired_t", "mann_whitney", "wilcoxon_sr", "anova", "kruskal"),
                        c(i18n_str("独立样本 t 检验（两组-参数）"),
                          i18n_str("配对样本 t 检验（配对-参数）"),
                          i18n_str("Mann-Whitney U 检验（两组-非参数）"),
                          i18n_str("Wilcoxon 符号秩检验（配对-非参数）"),
                          i18n_str("单因素 ANOVA（多组-参数）"),
                          i18n_str("Kruskal-Wallis 检验（多组-非参数）"))),
                      selected = isolate(input$quant_type) %||% "ind_t")
    
    
    # ---- 相关性分析 ----
    updateSelectInput(session, "corr_use",
                      choices = setNames(c("pairwise.complete.obs", "complete.obs"),
                                         c(i18n_str("成对删除"), i18n_str("整行删除"))),
                      selected = isolate(input$corr_use) %||% "pairwise.complete.obs")
    
    updateSelectInput(session, "corr_plot_method",
                      choices = setNames(
                        c("circle","square","ellipse","number","color","pie"),
                        c(i18n_str("圆形"), i18n_str("方形"), i18n_str("椭圆"),
                          i18n_str("数字"), i18n_str("色块"), i18n_str("饼图"))),
                      selected = isolate(input$corr_plot_method) %||% "circle")
    
    updateSelectInput(session, "corr_plot_type",
                      choices = setNames(c("full","upper","lower"),
                                         c(i18n_str("完整矩阵"), i18n_str("上三角"), i18n_str("下三角"))),
                      selected = isolate(input$corr_plot_type) %||% "upper")
    
    # ---- 一致性检验 ----
    updateRadioButtons(session, "agree_data_mode",
                       choiceNames = c(i18n_str("内置示例数据集"), i18n_str("上传文件")),
                       choiceValues = c("builtin", "upload"),
                       selected = isolate(input$agree_data_mode) %||% "builtin",
                       inline = TRUE)
    
    updateSelectInput(session, "agree_type",
                      choices = setNames(
                        c("cronbach","cohen_kappa","weighted_kappa","fleiss_kappa","icc","bland_altman"),
                        c(i18n_str("Cronbach's α（量表内部一致性）"),
                          i18n_str("Cohen's Kappa（两评定者-分类）"),
                          i18n_str("加权 Kappa（两评定者-有序分类）"),
                          i18n_str("Fleiss' Kappa（多评定者-分类）"),
                          i18n_str("ICC（组内相关系数-连续）"),
                          i18n_str("Bland-Altman（方法比较-连续）"))),
                      selected = isolate(input$agree_type) %||% "cronbach")
    
    updateSelectInput(session, "kappa_weight",
                      choices = setNames(c("linear","quadratic"),
                                         c(i18n_str("linear（线性）"), i18n_str("quadratic（平方）"))),
                      selected = isolate(input$kappa_weight) %||% "quadratic")
    
    # ---- 生存与回归 ----
    updateSelectInput(session, "reg_plot_to_save",
                      choices = setNames(
                        c("forest","forest_circle","fitline","residuals","risk_net","nomogram","surv","cox_diag"),
                        c(i18n_str("发表型森林图"), i18n_str("环形森林图"),
                          i18n_str("拟合线"),       i18n_str("残差诊断"),
                          i18n_str("风险网络"),     i18n_str("列线图"),
                          i18n_str("生存曲线"),     i18n_str("Cox诊断"))),
                      selected = isolate(input$reg_plot_to_save) %||% "forest")
  })
  
  # ==========================================================-
  ## Home 主页 — 快速导航按钮----
  # ==========================================================-
  observeEvent(input$go_descriptive,  { updateTabItems(session, "tabs", "descriptive") })
  observeEvent(input$go_qualitative,  { updateTabItems(session, "tabs", "qualitative") })
  observeEvent(input$go_quantitative, { updateTabItems(session, "tabs", "quantitative") })
  observeEvent(input$go_correlation,  { updateTabItems(session, "tabs", "correlation") })
  observeEvent(input$go_consistency,  { updateTabItems(session, "tabs", "consistency") })
  observeEvent(input$go_survival,     { updateTabItems(session, "tabs", "survival") })
  
  output$home_date_text <- renderText({ format(Sys.Date(), "%Y-%m-%d") })
  output$home_n_modules <- renderText({ "7" })
  output$home_n_methods <- renderText({ "25+" })
  output$home_n_obs <- renderText({ nrow(built_in_datasets[[1]]) })
  output$home_n_vars <- renderText({ ncol(built_in_datasets[[1]]) })
  
  # ==========================================================-
  ## About 关于页 — 邮件反馈功能----
  # ==========================================================-
  feedback_sent <- reactiveVal(FALSE)
  
  observeEvent(input$send_feedback, {
    # 让 reactive 依赖 current_lang，使切语言后状态消息也跟着变
    lang <- current_lang()
    
    if (is.null(input$contact) || trimws(input$contact) == "") {
      output$feedback_status <- renderUI({
        current_lang()  # 触发依赖
        tags$span(style = "color: #e53e3e; font-size: 0.85rem;", icon("exclamation-circle"), i18n$t(" 请填写联系方式"))
      })
      return()
    }
    if (is.null(input$comment) || trimws(input$comment) == "") {
      output$feedback_status <- renderUI({
        current_lang()
        tags$span(style = "color: #e53e3e; font-size: 0.85rem;", icon("exclamation-circle"), i18n$t(" 请填写反馈内容"))
      })
      return()
    }
    
    output$feedback_status <- renderUI({
      current_lang()
      tags$span(style = "color: #667eea; font-size: 0.85rem;", icon("spinner", class = "fa-spin"), i18n$t(" 正在发送..."))
    })
    
    tryCatch({
      smtp <- emayili::server(
        host = "smtp.163.com",
        port = 25,
        username = "david_yr@163.com",
        password = "QRmEaRWXGY6aSApT"
      )
      
      # 反馈类型映射（邮件正文统一用中文，便于团队接收）
      type_map <- c("suggestion" = "功能建议", "bug" = "Bug报告",
                    "question"   = "使用咨询", "other" = "其他")
      fb_type <- type_map[input$feedback_type]
      
      email <- emayili::envelope() %>%
        emayili::from("david_yr@163.com") %>%
        emayili::to("david_yr@163.com") %>%
        emayili::cc("smuluopeng@163.com") %>%
        emayili::subject(paste0("ESP Feedback [", fb_type, "]: ", input$contact)) %>%
        emayili::text(paste0(
          "=== ESP-EasyStatsPlots 用户反馈 ===\n\n",
          "联系方式: ", input$contact, "\n",
          "反馈类型: ", fb_type, "\n",
          "发送时间: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n\n",
          "反馈内容:\n", input$comment, "\n\n",
          "--- 此邮件由 ESP 平台自动发送 ---"
        ))
      
      smtp(email)
      
      feedback_sent(TRUE)
      output$feedback_status <- renderUI({
        current_lang()
        tags$span(style = "color: #38a169; font-size: 0.85rem; font-weight: 600;",
                  icon("check-circle"), i18n$t(" 反馈已成功发送，感谢您的宝贵意见！"))
      })
      
      updateTextInput(session, "contact", value = "")
      updateTextAreaInput(session, "comment", value = "")
      
    }, error = function(e) {
      output$feedback_status <- renderUI({
        current_lang()
        tags$span(style = "color: #e53e3e; font-size: 0.85rem;",
                  icon("times-circle"), paste0(i18n$t(" 发送失败，请稍后重试或直接发送邮件。错误："), e$message))
      })
    })
  })
  
  # ==========================================================-
  ## 颜色选择模块逻辑----
  # ==========================================================-
  desc_reset_trigger <- reactiveVal(0)
  qual_reset_trigger <- reactiveVal(0)
  
  desc_colors <- colourMultiPickerDropdownServer("desc_color", initial_colors = default_selected, reset_trigger = desc_reset_trigger)
  qual_colors <- colourMultiPickerDropdownServer("qual_color", initial_colors = default_selected, reset_trigger = qual_reset_trigger)
  
  # ==========================================================-
  ## 全局辅助函数----
  # ==========================================================-
  get_theme <- function(theme = "theme_bw", font_size = 12) {
    switch(theme,
           "theme_bw" = theme_bw(base_size = font_size) +
             theme(panel.grid.major = element_line(color = "#f0f0f0"),
                   panel.grid.minor = element_line(color = "#f8f8f8")),
           "theme_minimal" = theme_minimal(base_size = font_size) +
             theme(panel.grid.major = element_line(color = "#f0f0f0"),
                   panel.grid.minor = element_line(color = "#f8f8f8")),
           "theme_dark" = theme_dark(base_size = font_size) +
             theme(panel.grid.major = element_line(color = "#333333"),
                   panel.grid.minor = element_line(color = "#444444")),
           "theme_gray" = theme_gray(base_size = font_size) +
             theme(panel.grid.major = element_line(color = "#f0f0f0"),
                   panel.grid.minor = element_line(color = "#f8f8f8"))
    )
  }
  
  get_colors <- function(n) {
    colors <- desc_colors()
    if (length(colors) < n) {
      colors <- rep(colors, ceiling(n / length(colors)))[1:n]
    } else {
      colors <- colors[1:n]
    }
    colors
  }
  
  get_qual_colors <- function(n) {
    colors <- qual_colors()
    if (is.null(colors) || length(colors) == 0) {
      colors <- default_selected
    }
    if (length(colors) < n) {
      colors <- rep(colors, ceiling(n / length(colors)))[1:n]
    } else {
      colors[1:n]
    }
  }


  safe_shapiro <- function(x, alpha = 0.05) {
    x <- x[is.finite(x)]
    if (length(x) < 3) {
      return(data.frame(
        n = length(x), W = NA_real_, p_value = NA_real_,
        conclusion = "n < 3; Shapiro-Wilk not applicable",
        stringsAsFactors = FALSE
      ))
    }
    if (length(unique(x)) < 3) {
      return(data.frame(
        n = length(x), W = NA_real_, p_value = NA_real_,
        conclusion = "Too few unique values; Shapiro-Wilk not applicable",
        stringsAsFactors = FALSE
      ))
    }
    x2 <- x[1:min(length(x), 5000)]
    sw <- shapiro.test(x2)
    data.frame(
      n = length(x),
      W = round(unname(sw$statistic), 4),
      p_value = signif(sw$p.value, 4),
      conclusion = ifelse(sw$p.value < alpha, "Reject normality", "Do not reject normality"),
      stringsAsFactors = FALSE
    )
  }
  
  # ==========================================================-
  ## 定性图形构建函数----
  # ==========================================================-
  plot_mcnemar_ggplot <- function(data, dep, indep, alpha, theme, font_size, colors) {
    ct <- table(data[[dep]], data[[indep]])
    if (nrow(ct) != 2 || ncol(ct) != 2) {
      df <- data.frame(x = 0.5, y = 0.5, label = "Only 2x2 tables are supported")
      p <- ggplot(df, aes(x = x, y = y)) + geom_text(aes(label = label), size = 5) + theme_void() + theme(plot.margin = margin(20,20,20,20))
      return(p)
    }
    df_plot <- as.data.frame(ct)
    p <- ggplot(df_plot, aes(x = Var1, y = Freq, fill = Var2)) +
      geom_bar(stat = "identity", position = "dodge", color = "white", linewidth = 0.5, alpha = alpha) +
      scale_fill_manual(values = colors) +
      labs(title = "McNemar's Test: Paired Contingency Plot", x = dep, y = "Count", fill = indep) +
      get_theme(theme, font_size)
    p
  }
  
  plot_grouped_bar_ggplot <- function(data, dep, indep, alpha, theme, font_size, colors, title) {
    ct <- table(data[[dep]], data[[indep]])
    df_plot <- as.data.frame(ct)
    p <- ggplot(df_plot, aes(x = Var1, y = Freq, fill = Var2)) +
      geom_bar(stat = "identity", position = "dodge", color = "white", linewidth = 0.5, alpha = alpha) +
      scale_fill_manual(values = colors) +
      labs(title = title, x = dep, y = "Count", fill = indep) +
      get_theme(theme, font_size)
    p
  }
  
  plot_wilcox_ggplot <- function(data, dep, indep, alpha, theme, font_size, colors) {
    df <- data %>%
      select(all_of(c(dep, indep))) %>%
      filter(if_all(everything(), ~ !is.na(.x))) %>%
      mutate(!!sym(indep) := as.factor(.data[[indep]]),
             !!sym(dep) := as.numeric(.data[[dep]]))
    if (nrow(df) == 0) {
      df <- data.frame(x = 0.5, y = 0.5, label = "No valid data for visualization")
      p <- ggplot(df, aes(x = x, y = y)) + geom_text(aes(label = label), size = 5) + theme_void() + theme(plot.margin = margin(20,20,20,20))
      return(p)
    }
    p <- ggplot(df, aes(x = .data[[indep]], y = .data[[dep]])) +
      geom_boxplot(fill = colors[1], alpha = alpha, color = colors[1]) +
      geom_jitter(width = 0.2, color = colors[1], alpha = 0.5) +
      labs(title = "Wilcoxon Rank Sum Test: Distribution Comparison", x = indep, y = dep) +
      get_theme(theme, font_size)
    p
  }
  
  plot_mantel_ggplot <- function(data, dep, indep, strata, alpha, theme, font_size, colors) {
    df <- data %>%
      select(all_of(c(dep, indep, strata))) %>%
      filter(if_all(everything(), ~ !is.na(.x))) %>%
      mutate(across(c(dep, indep, strata), as.factor))
    if (nrow(df) == 0) {
      df <- data.frame(x = 0.5, y = 0.5, label = "No valid data")
      p <- ggplot(df, aes(x = x, y = y)) + geom_text(aes(label = label), size = 5) + theme_void()
      return(p)
    }
    p <- ggplot(df, aes(x = .data[[dep]], fill = .data[[indep]])) +
      geom_bar(position = "fill", color = "white", linewidth = 0.5, alpha = alpha) +
      scale_fill_manual(values = colors) +
      facet_wrap(vars(.data[[strata]])) +
      labs(title = "Stratified Chi-squared Test: Stratified Distribution", x = dep, y = "Proportion", fill = indep) +
      get_theme(theme, font_size)
    p
  }
  
  plot_linear_ggplot <- function(data, dep, indep, alpha, theme, font_size, colors) {
    df <- data %>%
      select(all_of(c(dep, indep))) %>%
      filter(if_all(everything(), ~ !is.na(.x))) %>%
      mutate(across(c(dep, indep), as.factor))
    if (!is.ordered(df[[dep]]) && !is.ordered(df[[indep]])) {
      df <- data.frame(x = 0.5, y = 0.5, label = "Convert variables to ordered factors")
      p <- ggplot(df, aes(x = x, y = y)) + geom_text(aes(label = label), size = 5) + theme_void()
      return(p)
    }
    p <- ggplot(df, aes(x = .data[[indep]], fill = .data[[dep]])) +
      geom_bar(position = "fill", color = "white", linewidth = 0.5, alpha = alpha) +
      scale_fill_manual(values = colors) +
      labs(title = "Linear-by-Linear Association: Trend Distribution", x = indep, y = "Proportion", fill = dep) +
      get_theme(theme, font_size)
    p
  }
  
  plot_ordered_ggplot <- function(data, dep, indep, alpha, theme, font_size, colors, show_values, heatmap_colors) {
    df <- data %>%
      select(all_of(c(dep, indep))) %>%
      filter(if_all(everything(), ~ !is.na(.x))) %>%
      mutate(across(c(dep, indep), as.factor))
    if (!is.ordered(df[[dep]]) || !is.ordered(df[[indep]])) {
      df <- data.frame(x = 0.5, y = 0.5, label = "Convert both variables to ordered factors")
      p <- ggplot(df, aes(x = x, y = y)) + geom_text(aes(label = label), size = 5) + theme_void()
      return(p)
    }
    ct <- table(df[[dep]], df[[indep]])
    df_plot <- as.data.frame(ct)
    fill_scale <- switch(heatmap_colors,
                         "viridis" = scale_fill_viridis_c(option = "viridis"),
                         "magma"   = scale_fill_viridis_c(option = "magma"),
                         "inferno" = scale_fill_viridis_c(option = "inferno"),
                         "plasma"  = scale_fill_viridis_c(option = "plasma"),
                         "turbo"   = scale_fill_viridis_c(option = "turbo"),
                         "mint"    = scale_fill_gradientn(colours = custom_colors$Mint),
                         "cherry"  = scale_fill_gradientn(colours = custom_colors$Cherry),
                         "ocean"   = scale_fill_gradientn(colours = custom_colors$Ocean),
                         "lemon"   = scale_fill_gradientn(colours = custom_colors$Lemon),
                         "lavender"= scale_fill_gradientn(colours = custom_colors$Lavender),
                         "coral"   = scale_fill_gradientn(colours = custom_colors$Coral))
    p <- ggplot(df_plot, aes(x = Var1, y = Var2, fill = Freq)) +
      geom_tile(color = "white") +
      fill_scale +
      labs(title = "Ordered Association: Heatmap", x = dep, y = indep, fill = "Count") +
      get_theme(theme, font_size)
    if (show_values) {
      freq_vals <- as.vector(ct)
      med_freq <- median(freq_vals)
      text_colors <- ifelse(freq_vals > med_freq, "black", "white")
      p <- p + geom_text(aes(label = Freq, color = I(text_colors)), size = 3)
    }
    p
  }
  
  # ==========================================================-
  ## 描述性统计 Server----
  # ==========================================================-
  rv <- reactiveValues(data = built_in_datasets[[1]], selected_vars = NULL, plot_counter = 0)
  observe({
    rv$data <- built_in_datasets[[1]]
    rv$selected_vars <- names(rv$data)[sapply(rv$data, is.numeric)][1:min(3, sum(sapply(rv$data, is.numeric)))]
    rv$plot_counter <- rv$plot_counter + 1
    session$sendCustomMessage("adjustDescSidebar", list())
  }) %>% bindEvent(session)
  observeEvent(input$load_built_in, {
    req(input$built_in_dataset)
    rv$data <- built_in_datasets[[input$built_in_dataset]]
    rv$selected_vars <- names(rv$data)[sapply(rv$data, is.numeric)][1:min(3, sum(sapply(rv$data, is.numeric)))]
    rv$plot_counter <- rv$plot_counter + 1
    showNotification("Built-in dataset loaded successfully.")
    session$sendCustomMessage("adjustDescSidebar", list())
  })
  observeEvent(input$load_data, {
    req(input$data_upload)
    file_ext <- tools::file_ext(input$data_upload$name)
    tryCatch({
      if (file_ext %in% c("csv", "txt")) {
        rv$data <- read_csv(input$data_upload$datapath, col_names = input$header, locale = locale(encoding = "UTF-8"), show_col_types = FALSE, name_repair = "minimal")
      } else if (file_ext %in% c("xls", "xlsx")) {
        rv$data <- read_excel(input$data_upload$datapath, sheet = 1, col_names = input$header)
      }
      if (input$na_handle != "none") {
        rv$data <- rv$data %>%
          mutate(across(where(is.numeric), function(x) {
            if (input$na_handle == "mean") replace(x, is.na(x), mean(x, na.rm = TRUE))
            else if (input$na_handle == "median") replace(x, is.na(x), median(x, na.rm = TRUE))
            else if (input$na_handle == "remove") filter(if_all(everything(), ~!is.na(.x)))
            else x
          }))
      }
      rv$selected_vars <- names(rv$data)[sapply(rv$data, is.numeric)][1:min(3, sum(sapply(rv$data, is.numeric)))]
      showNotification("Data loaded successfully.")
      rv$plot_counter <- rv$plot_counter + 1
      session$sendCustomMessage("adjustDescSidebar", list())
    }, error = function(e) showNotification(paste("Data loading failed:", e$message)))
  })
  output$variable_selector <- renderUI({
    req(rv$data)
    current_lang()   # 让此 UI 在切换语言时重渲染
    selectInput("selected_vars", i18n$t("选择分析变量（可多选）"),
                choices = names(rv$data)[sapply(rv$data, is.numeric)],
                selected = rv$selected_vars, multiple = TRUE)
  })
  observeEvent(input$apply_settings, {
    req(rv$data)
    rv$selected_vars <- input$selected_vars
    rv$plot_counter <- rv$plot_counter + 1
    showNotification("Settings applied.")
    session$sendCustomMessage("adjustDescSidebar", list())
  })
  observeEvent(input$reset_plot, {
    rv$data <- built_in_datasets[[1]]
    rv$selected_vars <- names(rv$data)[sapply(rv$data, is.numeric)][1:min(3, sum(sapply(rv$data, is.numeric)))]
    rv$plot_counter <- rv$plot_counter + 1
    updateRadioButtons(session, "data_source", selected = "built_in")
    updateSelectInput(session, "built_in_dataset", selected = names(built_in_datasets)[1])
    updateCheckboxInput(session, "header", value = TRUE)
    updateRadioButtons(session, "sep", selected = ",")
    updateSelectInput(session, "na_handle", selected = "none")
    updateNumericInput(session, "save_plot_width", value = 800)
    updateNumericInput(session, "save_plot_height", value = 600)
    desc_reset_trigger(desc_reset_trigger() + 1)
    updateSliderInput(session, "plot_alpha", value = 0.7)
    updateNumericInput(session, "font_size", value = 12)
    updateSelectInput(session, "plot_theme", selected = "theme_bw")
    showNotification("Plot reset.")
    session$sendCustomMessage("adjustDescSidebar", list())
  })
  output$value_boxes <- renderUI({
    req(rv$data, rv$selected_vars)
    current_lang()
    stats_list <- lapply(rv$selected_vars, function(var) {
      list(mean = round(mean(rv$data[[var]], na.rm = TRUE), 2), median = median(rv$data[[var]], na.rm = TRUE),
           var = round(var(rv$data[[var]], na.rm = TRUE), 2), sd = round(sd(rv$data[[var]], na.rm = TRUE), 2),
           min = min(rv$data[[var]], na.rm = TRUE), max = max(rv$data[[var]], na.rm = TRUE),
           iqr = IQR(rv$data[[var]], na.rm = TRUE))
    })
    names(stats_list) <- rv$selected_vars
    stat_config <- list(mean   = list(icon = "chart-line",   color = "primary",   label = i18n_str("平均值")),
                        median = list(icon = "sort",         color = "info",      label = i18n_str("中位数")),
                        var    = list(icon = "square",       color = "warning",   label = i18n_str("方差")),
                        sd     = list(icon = "expand",       color = "success",   label = i18n_str("标准差")),
                        min    = list(icon = "arrow-down",   color = "danger",    label = i18n_str("最小值")),
                        max    = list(icon = "arrow-up",     color = "danger",    label = i18n_str("最大值")),
                        iqr    = list(icon = "arrows-alt-h", color = "secondary", label = i18n_str("四分位距")))
    boxes <- lapply(rv$selected_vars, function(var) {
      tagList(h4(var, style = "margin-top: 20px;"), fluidRow(lapply(names(stat_config), function(stat) {
        value <- stats_list[[var]][[stat]]
        config <- stat_config[[stat]]
        column(width = 3, bs4ValueBox(value = value, subtitle = config$label, icon = icon(config$icon), color = config$color, width = 12,
                                      footer = div(title = paste(config$label, ":", value))))
      })))
    })
    do.call(tagList, boxes)
  })
  output$data_preview <- renderDT({
    req(rv$data)
    datatable(rv$data, options = list(scrollX = TRUE, scrollY = "500px", pageLength = 10))
  })
  output$plot_histogram <- renderPlotly({
    req(rv$data, rv$selected_vars)
    df <- rv$data %>% select(all_of(rv$selected_vars)) %>% pivot_longer(cols = everything(), names_to = "variable", values_to = "value") %>% filter(!is.na(value))
    colors <- get_colors(length(rv$selected_vars))
    p <- ggplot(df, aes(x = value, fill = variable)) +
      geom_histogram(bins = 15, alpha = input$plot_alpha, color = "white", linewidth = 0.5, position = "dodge") +
      scale_fill_manual(values = colors) + labs(title = "Histogram", x = "Value", y = "Count") +
      get_theme(input$plot_theme, input$font_size) + theme(legend.title = element_blank())
    ggplotly(p, tooltip = c("x", "y", "variable"))
  }) %>% bindEvent(rv$plot_counter)
  output$plot_boxplot <- renderPlotly({
    req(rv$data, rv$selected_vars)
    df <- rv$data %>% select(all_of(rv$selected_vars)) %>% pivot_longer(cols = everything(), names_to = "variable", values_to = "value") %>% filter(!is.na(value))
    colors <- get_colors(length(rv$selected_vars))
    p <- ggplot(df, aes(x = variable, y = value, fill = variable)) +
      geom_boxplot(alpha = input$plot_alpha, color = "black") + geom_jitter(width = 0.2, alpha = 0.5, color = "black") +
      scale_fill_manual(values = colors) + labs(title = "Boxplot", x = "Variable", y = "Value") +
      get_theme(input$plot_theme, input$font_size) + theme(legend.position = "none")
    ggplotly(p, tooltip = c("x", "y"))
  }) %>% bindEvent(rv$plot_counter)
  output$plot_density <- renderPlotly({
    req(rv$data, rv$selected_vars)
    df <- rv$data %>% select(all_of(rv$selected_vars)) %>% pivot_longer(cols = everything(), names_to = "variable", values_to = "value") %>% filter(!is.na(value))
    colors <- get_colors(length(rv$selected_vars))
    p <- ggplot(df, aes(x = value, fill = variable)) +
      geom_density(alpha = input$plot_alpha) + scale_fill_manual(values = colors) +
      labs(title = "Density Plot", x = "Value", y = "Density") +
      get_theme(input$plot_theme, input$font_size) + theme(legend.title = element_blank())
    ggplotly(p, tooltip = c("x", "y", "variable"))
  }) %>% bindEvent(rv$plot_counter)
  output$save_excel <- downloadHandler(
    filename = function() paste("descriptive_statistics_", Sys.Date(), ".xlsx", sep = ""),
    content = function(file) {
      req(rv$data, rv$selected_vars)
      stats_list <- lapply(rv$selected_vars, function(var) {
        data.frame(Variable = var, Mean = mean(rv$data[[var]], na.rm = TRUE), Median = median(rv$data[[var]], na.rm = TRUE),
                   Variance = var(rv$data[[var]], na.rm = TRUE), SD = sd(rv$data[[var]], na.rm = TRUE),
                   Min = min(rv$data[[var]], na.rm = TRUE), Max = max(rv$data[[var]], na.rm = TRUE),
                   IQR = IQR(rv$data[[var]], na.rm = TRUE))
      })
      stats_df <- do.call(rbind, stats_list)
      wb <- createWorkbook()
      addWorksheet(wb, "Descriptive Statistics")
      writeData(wb, "Descriptive Statistics", stats_df)
      saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
  output$save_plot <- downloadHandler(
    filename = function() paste("multivariate_", input$plot_to_save, "_", Sys.Date(), ".", input$image_format, sep = ""),
    content = function(file) {
      req(rv$data, rv$selected_vars)
      colors <- get_colors(length(rv$selected_vars))
      plot_obj <- switch(input$plot_to_save,
                         histogram = {
                           df <- rv$data %>% select(all_of(rv$selected_vars)) %>% pivot_longer(cols = everything(), names_to = "variable", values_to = "value") %>% filter(!is.na(value))
                           ggplot(df, aes(x = value, fill = variable)) + geom_histogram(bins = 15, alpha = input$plot_alpha, color = "white", linewidth = 0.5, position = "dodge") +
                             scale_fill_manual(values = colors) + labs(title = "Histogram", x = "Value", y = "Count") +
                             get_theme(input$plot_theme, input$font_size) + theme(legend.title = element_blank())
                         },
                         boxplot = {
                           df <- rv$data %>% select(all_of(rv$selected_vars)) %>% pivot_longer(cols = everything(), names_to = "variable", values_to = "value") %>% filter(!is.na(value))
                           ggplot(df, aes(x = variable, y = value, fill = variable)) + geom_boxplot(alpha = input$plot_alpha, color = "black") +
                             geom_jitter(width = 0.2, alpha = 0.5, color = "black") + scale_fill_manual(values = colors) +
                             labs(title = "Boxplot", x = "Variable", y = "Value") + get_theme(input$plot_theme, input$font_size) + theme(legend.position = "none")
                         },
                         density = {
                           df <- rv$data %>% select(all_of(rv$selected_vars)) %>% pivot_longer(cols = everything(), names_to = "variable", values_to = "value") %>% filter(!is.na(value))
                           ggplot(df, aes(x = value, fill = variable)) + geom_density(alpha = input$plot_alpha) + scale_fill_manual(values = colors) +
                             labs(title = "Density Plot", x = "Value", y = "Density") + get_theme(input$plot_theme, input$font_size) + theme(legend.title = element_blank())
                         })
      width_px <- input$save_plot_width
      height_px <- input$save_plot_height
      if (input$image_format == "pdf") {
        pdf(file, width = width_px / 72, height = height_px / 72)
      } else {
        png(file, width = width_px, height = height_px, res = 96)
      }
      print(plot_obj)
      dev.off()
    }
  )
  
  # ==========================================================-
  ## 定性资料分析 Server----
  # ==========================================================-
  rv_qual <- reactiveValues(
    data = built_in_datasets[[1]],
    results = list(),
    data_loaded = FALSE,
    plot_counter = 0
  )
  
  observe({
    rv_qual$data <- built_in_datasets[[1]]
    rv_qual$data_loaded <- TRUE
  }) %>% bindEvent(session)
  
  observeEvent(input$load_qual_built_in, {
    req(input$qual_built_in_dataset)
    rv_qual$data <- built_in_datasets[[input$qual_built_in_dataset]]
    rv_qual$data <- rv_qual$data %>% mutate(across(where(is.character), as.factor))
    rv_qual$data_loaded <- TRUE
    showNotification("Built-in dataset loaded successfully.")
  })
  
  observeEvent(input$load_qual_data, {
    req(input$qual_data_upload)
    file_ext <- tools::file_ext(input$qual_data_upload$name)
    tryCatch({
      if (file_ext %in% c("csv", "txt")) {
        rv_qual$data <- read_csv(input$qual_data_upload$datapath,
                                 col_names = input$qual_header,
                                 locale = locale(encoding = "UTF-8"),
                                 show_col_types = FALSE,
                                 name_repair = "minimal")
      } else if (file_ext %in% c("xls", "xlsx")) {
        rv_qual$data <- read_excel(input$qual_data_upload$datapath,
                                   sheet = 1,
                                   col_names = input$qual_header)
      }
      if (input$qual_na_handle == "remove") {
        rv_qual$data <- rv_qual$data %>% filter(if_all(everything(), ~!is.na(.x)))
      }
      rv_qual$data <- rv_qual$data %>% mutate(across(where(is.character), as.factor))
      rv_qual$data_loaded <- TRUE
      showNotification("Categorical dataset loaded successfully.")
    }, error = function(e) {
      showNotification(paste("Data loading failed:", e$message))
    })
  })
  
  output$qual_data_preview <- renderDT({
    req(rv_qual$data)
    datatable(rv_qual$data, options = list(scrollX = TRUE, scrollY = "500px", pageLength = 10))
  })
  
  output$qual_dependent_var_selector <- renderUI({
    req(rv_qual$data, rv_qual$data_loaded)
    current_lang()
    factor_vars <- names(rv_qual$data)[sapply(rv_qual$data, function(x) is.factor(x) || is.character(x) || is.logical(x))]
    if(length(factor_vars) == 0) factor_vars <- names(rv_qual$data)
    selectInput("qual_dependent_var", i18n$t("选择因变量（结局变量）"),
                choices = factor_vars, selected = ifelse(length(factor_vars)>=1, factor_vars[1], ""))
  })
  
  output$qual_independent_var_selector <- renderUI({
    req(rv_qual$data, rv_qual$data_loaded)
    current_lang()
    factor_vars <- names(rv_qual$data)[sapply(rv_qual$data, function(x) is.factor(x) || is.character(x) || is.logical(x))]
    if(length(factor_vars) == 0) factor_vars <- names(rv_qual$data)
    selectInput("qual_independent_var", i18n$t("选择自变量（分组变量）"),
                choices = factor_vars,
                selected = ifelse(length(factor_vars)>=2, factor_vars[2], ifelse(length(factor_vars)>=1, factor_vars[1], "")))
  })
  
  output$qual_strata_selector <- renderUI({
    req(rv_qual$data, rv_qual$data_loaded)
    current_lang()
    factor_vars <- names(rv_qual$data)[sapply(rv_qual$data, function(x) is.factor(x) || is.character(x) || is.logical(x))]
    if(length(factor_vars) == 0) factor_vars <- names(rv_qual$data)
    selectInput("qual_strata_var", i18n$t("选择分层变量（可选）"),
                choices = c("None", factor_vars), selected = "None")
  })
  
  output$ordered_var_selector <- renderUI({
    req(rv_qual$data, rv_qual$data_loaded)
    current_lang()
    factor_vars <- names(rv_qual$data)[sapply(rv_qual$data, function(x) is.factor(x) || is.character(x))]
    if(length(factor_vars) == 0) factor_vars <- "(no factor variables)"
    selectInput("ordered_var", i18n$t("选择要设为有序的变量"),
                choices = factor_vars, selected = factor_vars[1])
  })
  
  output$ordered_levels_input <- renderUI({
    req(rv_qual$data, input$ordered_var, input$ordered_var != "(no factor variables)")
    current_lang()
    var <- input$ordered_var
    if(is.factor(rv_qual$data[[var]])) { levs <- levels(rv_qual$data[[var]]) } else { levs <- sort(unique(rv_qual$data[[var]])) }
    default_order <- paste(levs, collapse = ", ")
    textInput("ordered_levels", i18n$t("请输入水平顺序（英文逗号分隔）"),
              value = default_order, placeholder = i18n_str("例如: 不满意, 一般, 满意"))
  })
  
  observeEvent(input$apply_ordered, {
    req(rv_qual$data, input$ordered_var, input$ordered_var != "(no factor variables)", input$ordered_levels)
    var <- input$ordered_var
    level_string <- input$ordered_levels
    levels_vec <- trimws(strsplit(level_string, ",")[[1]])
    x <- rv_qual$data[[var]]
    current_levels <- if(is.factor(x)) levels(x) else sort(unique(x))
    missing_levels <- setdiff(current_levels, levels_vec)
    if(length(missing_levels) > 0) {
      showNotification(paste("Error: missing levels:", paste(missing_levels, collapse=", ")), type = "error")
      return()
    }
    new_x <- ordered(x, levels = levels_vec)
    rv_qual$data[[var]] <- new_x
    rv_qual$plot_counter <- rv_qual$plot_counter + 1
    showNotification(paste("Variable", var, "set as ordered factor, order:", level_string), type = "message")
  })
  
  observeEvent(input$reset_ordered, {
    req(rv_qual$data)
    for (col in names(rv_qual$data)) {
      if (is.ordered(rv_qual$data[[col]])) {
        rv_qual$data[[col]] <- factor(rv_qual$data[[col]], ordered = FALSE)
      }
    }
    rv_qual$plot_counter <- rv_qual$plot_counter + 1
    showNotification("All ordered variables reset to plain factors.", type = "message")
  })
  
  observeEvent(input$reset_qual_data, {
    rv_qual$data <- built_in_datasets[[1]]
    rv_qual$results <- list()
    rv_qual$data_loaded <- TRUE
    updateRadioButtons(session, "qual_data_source", selected = "built_in")
    updateSelectInput(session, "qual_built_in_dataset", selected = names(built_in_datasets)[1])
    updateCheckboxInput(session, "qual_header", value = TRUE)
    updateRadioButtons(session, "qual_sep", selected = ",")
    updateSelectInput(session, "qual_na_handle", selected = "none")
    qual_reset_trigger(qual_reset_trigger() + 1)
    updateSliderInput(session, "qual_plot_alpha", value = 0.7)
    updateNumericInput(session, "qual_font_size", value = 12)
    updateSelectInput(session, "qual_plot_theme", selected = "theme_bw")
    updateCheckboxInput(session, "show_values", value = TRUE)
    updateSelectInput(session, "heatmap_colors", selected = "turbo")
    showNotification("Data reset.")
  })
  
  observeEvent(input$reset_qual, {
    rv_qual$results <- list()
    req(rv_qual$data, rv_qual$data_loaded)
    factor_vars <- names(rv_qual$data)[sapply(rv_qual$data, function(x) is.factor(x) || is.character(x) || is.logical(x))]
    if(length(factor_vars) == 0) factor_vars <- names(rv_qual$data)
    updateSelectInput(session, "qual_dependent_var", selected = ifelse(length(factor_vars)>=1, factor_vars[1], ""))
    updateSelectInput(session, "qual_independent_var", selected = ifelse(length(factor_vars)>=2, factor_vars[2], ifelse(length(factor_vars)>=1, factor_vars[1], "")))
    updateSelectInput(session, "qual_strata_var", selected = "None")
    showNotification("Analysis reset.")
  })
  
  observeEvent(input$apply_qual_settings, {
    rv_qual$plot_counter <- rv_qual$plot_counter + 1
    showNotification("Plot settings applied.")
  })
  
  # 执行所有检验
  observeEvent(input$run_test, {
    req(rv_qual$data, rv_qual$data_loaded, input$qual_dependent_var, input$qual_independent_var)
    df <- rv_qual$data %>%
      select(!!sym(input$qual_dependent_var), !!sym(input$qual_independent_var)) %>%
      filter(if_all(everything(), ~!is.na(.x))) %>%
      mutate(across(c(!!sym(input$qual_dependent_var), !!sym(input$qual_independent_var)), as.factor))
    
    # 1. McNemar
    if(nlevels(df[[input$qual_dependent_var]]) == 2 && nlevels(df[[input$qual_independent_var]]) == 2) {
      tryCatch({
        mcnemar_res <- suppressWarnings(mcnemar.test(table(df[[input$qual_dependent_var]], df[[input$qual_independent_var]])))
        rv_qual$results$mcnemar <- sprintf("McNemar's chi-squared = %.3f, df = %d, p-value = %.4f",
                                           mcnemar_res$statistic, mcnemar_res$parameter, mcnemar_res$p.value)
      }, error = function(e) { rv_qual$results$mcnemar <- paste("McNemar test failed:", e$message) })
    } else { rv_qual$results$mcnemar <- "McNemar test requires binary variables and a paired design." }
    
    # 2. Pearson卡方
    tryCatch({
      ct <- table(df[[input$qual_dependent_var]], df[[input$qual_independent_var]])
      expected <- suppressWarnings(chisq.test(ct))$expected
      if (sum(expected < 5) > 0.2 * length(expected) || sum(expected < 1) > 0) {
        fisher_res <- exact2x2::fisher.exact(ct)
        rv_qual$results$pearson <- sprintf("Assumptions not met; switched to Fisher's exact test: p-value = %.4f, odds ratio = %.3f, 95%% CI [%.3f, %.3f]",
                                           fisher_res$p.value, fisher_res$estimate, fisher_res$conf.int[1], fisher_res$conf.int[2])
      } else {
        pearson_res <- suppressWarnings(chisq.test(ct))
        rv_qual$results$pearson <- sprintf("Pearson's chi-squared = %.3f, df = %d, p-value = %.4f",
                                           pearson_res$statistic, pearson_res$parameter, pearson_res$p.value)
      }
    }, error = function(e) { rv_qual$results$pearson <- paste("Pearson chi-squared test failed:", e$message) })
    
    # 3. 校正卡方
    tryCatch({
      ct <- table(df[[input$qual_dependent_var]], df[[input$qual_independent_var]])
      corrected_res <- suppressWarnings(chisq.test(ct, correct = TRUE))
      rv_qual$results$corrected <- sprintf("Corrected chi-squared = %.3f, df = %d, p-value = %.4f",
                                           corrected_res$statistic, corrected_res$parameter, corrected_res$p.value)
    }, error = function(e) { rv_qual$results$corrected <- paste("Corrected chi-squared test failed:", e$message) })
    
    # 4. Fisher
    tryCatch({
      ct <- table(df[[input$qual_dependent_var]], df[[input$qual_independent_var]])
      fisher_res <- exact2x2::fisher.exact(ct)
      rv_qual$results$fisher <- sprintf("p-value = %.4f, odds ratio = %.3f, 95%% CI [%.3f, %.3f]",
                                        fisher_res$p.value, fisher_res$estimate, fisher_res$conf.int[1], fisher_res$conf.int[2])
    }, error = function(e) { rv_qual$results$fisher <- paste("Fisher's exact test failed:", e$message) })
    
    # 5. Wilcoxon
    tryCatch({
      df_rank <- df %>% mutate(across(c(!!sym(input$qual_dependent_var), !!sym(input$qual_independent_var)), as.numeric))
      wilcox_res <- suppressWarnings(wilcox.test(df_rank[[input$qual_dependent_var]] ~ df_rank[[input$qual_independent_var]]))
      rv_qual$results$wilcox <- sprintf("W = %.1f, p-value = %.4f", wilcox_res$statistic, wilcox_res$p.value)
    }, error = function(e) { rv_qual$results$wilcox <- paste("Rank-sum test failed:", e$message) })
    
    # 6. 分层卡方
    if(input$qual_strata_var != "None") {
      tryCatch({
        strata_df <- rv_qual$data %>%
          select(!!sym(input$qual_dependent_var), !!sym(input$qual_independent_var), !!sym(input$qual_strata_var)) %>%
          filter(if_all(everything(), ~!is.na(.x))) %>%
          mutate(across(everything(), as.factor))
        mantel_res <- suppressWarnings(mantelhaen.test(table(strata_df[[input$qual_dependent_var]],
                                                             strata_df[[input$qual_independent_var]],
                                                             strata_df[[input$qual_strata_var]])))
        rv_qual$results$mantel <- sprintf("Mantel-Haenszel chi-squared = %.3f, df = %d, p-value = %.4f",
                                          mantel_res$statistic, mantel_res$parameter, mantel_res$p.value)
      }, error = function(e) { rv_qual$results$mantel <- paste("Stratified chi-squared test failed:", e$message) })
    } else { rv_qual$results$mantel <- "Please select a stratification variable." }
    
    # 7. 单向有序卡方
    tryCatch({
      if(is.ordered(df[[input$qual_dependent_var]]) || is.ordered(df[[input$qual_independent_var]])) {
        ct <- table(df[[input$qual_dependent_var]], df[[input$qual_independent_var]])
        linear_res <- suppressWarnings(chisq.test(ct))
        cramerV_res <- rcompanion::cramerV(ct, ci = TRUE)
        rv_qual$results$linear <- sprintf("X-squared = %.3f, df = %d, p = %.4f; Cramer's V = %.3f (95%% CI: %.3f - %.3f)",
                                          linear_res$statistic, linear_res$parameter, linear_res$p.value,
                                          cramerV_res$Cramer, cramerV_res$lower, cramerV_res$upper)
      } else { rv_qual$results$linear <- "Please convert the variable to an ordered factor." }
    }, error = function(e) { rv_qual$results$linear <- paste("One-way ordered chi-squared test failed:", e$message) })
    
    # 8. 双向有序卡方
    tryCatch({
      if(is.ordered(df[[input$qual_dependent_var]]) && is.ordered(df[[input$qual_independent_var]])) {
        x <- as.numeric(df[[input$qual_dependent_var]])
        y <- as.numeric(df[[input$qual_independent_var]])
        kendall_res <- cor.test(x, y, method = "kendall")
        rv_qual$results$ordered <- sprintf("Kendall's tau-b = %.3f, p-value = %.4f",
                                           kendall_res$estimate, kendall_res$p.value)
      } else { rv_qual$results$ordered <- "Please convert both variables to ordered factors." }
    }, error = function(e) { rv_qual$results$ordered <- paste("Two-way ordered chi-squared test failed:", e$message) })
    
    rv_qual$plot_counter <- rv_qual$plot_counter + 1
    showNotification("Tests completed.")
  })
  
  # 结果输出
  output$mcnemar_result <- renderPrint({ cat(rv_qual$results$mcnemar %||% "Please load data and run tests first.") })
  output$pearson_result <- renderPrint({ cat(rv_qual$results$pearson %||% "Please load data and run tests first.") })
  output$corrected_result <- renderPrint({ cat(rv_qual$results$corrected %||% "Please load data and run tests first.") })
  output$fisher_result <- renderPrint({ cat(rv_qual$results$fisher %||% "Please load data and run tests first.") })
  output$wilcox_result <- renderPrint({ cat(rv_qual$results$wilcox %||% "Please load data and run tests first.") })
  output$mantel_result <- renderPrint({ cat(rv_qual$results$mantel %||% "Please load data and run tests first.") })
  output$linear_by_linear_result <- renderPrint({ cat(rv_qual$results$linear %||% "Please load data and run tests first.") })
  output$ordered_assoc_result <- renderPrint({ cat(rv_qual$results$ordered %||% "Please load data and run tests first.") })
  
  # 定性可视化输出
  output$mcnemar_plot <- renderPlotly({
    req(rv_qual$results$mcnemar, rv_qual$data, input$qual_dependent_var, input$qual_independent_var)
    colors <- get_qual_colors(nlevels(rv_qual$data[[input$qual_independent_var]]))
    p <- plot_mcnemar_ggplot(data = rv_qual$data, dep = input$qual_dependent_var, indep = input$qual_independent_var,
                             alpha = input$qual_plot_alpha, theme = input$qual_plot_theme, font_size = input$qual_font_size, colors = colors)
    ggplotly(p)
  }) %>% bindEvent(rv_qual$plot_counter)
  
  output$pearson_plot <- renderPlotly({
    req(rv_qual$results$pearson, rv_qual$data, input$qual_dependent_var, input$qual_independent_var)
    colors <- get_qual_colors(nlevels(rv_qual$data[[input$qual_independent_var]]))
    p <- plot_grouped_bar_ggplot(data = rv_qual$data, dep = input$qual_dependent_var, indep = input$qual_independent_var,
                                 alpha = input$qual_plot_alpha, theme = input$qual_plot_theme, font_size = input$qual_font_size,
                                 colors = colors, title = "Pearson chi-squared: group distribution")
    ggplotly(p)
  }) %>% bindEvent(rv_qual$plot_counter)
  
  output$corrected_plot <- renderPlotly({
    req(rv_qual$results$corrected, rv_qual$data, input$qual_dependent_var, input$qual_independent_var)
    colors <- get_qual_colors(nlevels(rv_qual$data[[input$qual_independent_var]]))
    p <- plot_grouped_bar_ggplot(data = rv_qual$data, dep = input$qual_dependent_var, indep = input$qual_independent_var,
                                 alpha = input$qual_plot_alpha, theme = input$qual_plot_theme, font_size = input$qual_font_size,
                                 colors = colors, title = "Corrected chi-squared: group distribution")
    ggplotly(p)
  }) %>% bindEvent(rv_qual$plot_counter)
  
  output$fisher_plot <- renderPlotly({
    req(rv_qual$results$fisher, rv_qual$data, input$qual_dependent_var, input$qual_independent_var)
    colors <- get_qual_colors(nlevels(rv_qual$data[[input$qual_independent_var]]))
    p <- plot_grouped_bar_ggplot(data = rv_qual$data, dep = input$qual_dependent_var, indep = input$qual_independent_var,
                                 alpha = input$qual_plot_alpha, theme = input$qual_plot_theme, font_size = input$qual_font_size,
                                 colors = colors, title = "Fisher's exact test: group distribution")
    ggplotly(p)
  }) %>% bindEvent(rv_qual$plot_counter)
  
  output$wilcox_plot <- renderPlotly({
    req(rv_qual$results$wilcox, rv_qual$data, input$qual_dependent_var, input$qual_independent_var)
    colors <- get_qual_colors(1)
    p <- plot_wilcox_ggplot(data = rv_qual$data, dep = input$qual_dependent_var, indep = input$qual_independent_var,
                            alpha = input$qual_plot_alpha, theme = input$qual_plot_theme, font_size = input$qual_font_size, colors = colors)
    ggplotly(p)
  }) %>% bindEvent(rv_qual$plot_counter)
  
  output$mantel_plot <- renderPlotly({
    req(rv_qual$results$mantel, rv_qual$data, input$qual_dependent_var, input$qual_independent_var, input$qual_strata_var != "None")
    colors <- get_qual_colors(nlevels(rv_qual$data[[input$qual_independent_var]]))
    p <- plot_mantel_ggplot(data = rv_qual$data, dep = input$qual_dependent_var, indep = input$qual_independent_var,
                            strata = input$qual_strata_var, alpha = input$qual_plot_alpha, theme = input$qual_plot_theme,
                            font_size = input$qual_font_size, colors = colors)
    ggplotly(p)
  }) %>% bindEvent(rv_qual$plot_counter)
  
  output$linear_plot <- renderPlotly({
    req(rv_qual$results$linear, rv_qual$data, input$qual_dependent_var, input$qual_independent_var)
    colors <- get_qual_colors(nlevels(rv_qual$data[[input$qual_dependent_var]]))
    p <- plot_linear_ggplot(data = rv_qual$data, dep = input$qual_dependent_var, indep = input$qual_independent_var,
                            alpha = input$qual_plot_alpha, theme = input$qual_plot_theme, font_size = input$qual_font_size, colors = colors)
    ggplotly(p)
  }) %>% bindEvent(rv_qual$plot_counter)
  
  output$ordered_plot <- renderPlotly({
    req(rv_qual$results$ordered, rv_qual$data, input$qual_dependent_var, input$qual_independent_var)
    colors <- get_qual_colors(nlevels(rv_qual$data[[input$qual_independent_var]]))
    p <- plot_ordered_ggplot(data = rv_qual$data, dep = input$qual_dependent_var, indep = input$qual_independent_var,
                             alpha = input$qual_plot_alpha, theme = input$qual_plot_theme, font_size = input$qual_font_size,
                             colors = colors, show_values = input$show_values, heatmap_colors = input$heatmap_colors)
    ggplotly(p)
  }) %>% bindEvent(rv_qual$plot_counter)
  
  # 保存定性图形
  output$save_qual_plot <- downloadHandler(
    filename = function() {
      paste("categorical_plot_", input$qual_plot_to_save, "_", Sys.Date(), ".", input$qual_image_format, sep = "")
    },
    content = function(file) {
      req(rv_qual$data, input$qual_dependent_var, input$qual_independent_var)
      colors <- get_qual_colors(nlevels(rv_qual$data[[input$qual_independent_var]]))
      alpha <- input$qual_plot_alpha; theme <- input$qual_plot_theme; font_size <- input$qual_font_size
      show_values <- input$show_values; heatmap_colors <- input$heatmap_colors
      strata <- if (input$qual_strata_var != "None") input$qual_strata_var else NULL
      p <- switch(input$qual_plot_to_save,
                  "mcnemar" = plot_mcnemar_ggplot(rv_qual$data, input$qual_dependent_var, input$qual_independent_var, alpha, theme, font_size, colors),
                  "pearson" = plot_grouped_bar_ggplot(rv_qual$data, input$qual_dependent_var, input$qual_independent_var, alpha, theme, font_size, colors, "Pearson chi-squared: group distribution"),
                  "corrected" = plot_grouped_bar_ggplot(rv_qual$data, input$qual_dependent_var, input$qual_independent_var, alpha, theme, font_size, colors, "Corrected chi-squared: group distribution"),
                  "fisher" = plot_grouped_bar_ggplot(rv_qual$data, input$qual_dependent_var, input$qual_independent_var, alpha, theme, font_size, colors, "Fisher's exact test: group distribution"),
                  "wilcox" = plot_wilcox_ggplot(rv_qual$data, input$qual_dependent_var, input$qual_independent_var, alpha, theme, font_size, colors),
                  "mantel" = { req(input$qual_strata_var != "None"); plot_mantel_ggplot(rv_qual$data, input$qual_dependent_var, input$qual_independent_var, input$qual_strata_var, alpha, theme, font_size, colors) },
                  "linear" = plot_linear_ggplot(rv_qual$data, input$qual_dependent_var, input$qual_independent_var, alpha, theme, font_size, colors),
                  "ordered" = plot_ordered_ggplot(rv_qual$data, input$qual_dependent_var, input$qual_independent_var, alpha, theme, font_size, colors, show_values, heatmap_colors),
                  stop("Unrecognized plot type"))
      if (input$qual_image_format == "pdf") {
        ggsave(file, plot = p, width = input$qual_save_width / 72, height = input$qual_save_height / 72)
      } else {
        ggsave(file, plot = p, width = input$qual_save_width / 72, height = input$qual_save_height / 72, dpi = 96)
      }
    }
  )
  
  # 保存定性分析结果Excel
  output$save_qual_excel <- downloadHandler(
    filename = function() { paste("categorical_analysis_results_", Sys.Date(), ".xlsx", sep = "") },
    content = function(file) {
      wb <- createWorkbook()
      if(!is.null(rv_qual$data)) { addWorksheet(wb, "Data Preview"); writeData(wb, "Data Preview", rv_qual$data) }
      if(!is.null(input$qual_dependent_var) && !is.null(input$qual_independent_var)) {
        addWorksheet(wb, "Variable Selection")
        var_info <- data.frame(VariableType = c("Dependent", "Independent", "Stratification"),
                               VariableName = c(input$qual_dependent_var, input$qual_independent_var,
                                        ifelse(input$qual_strata_var == "None", "Not selected", input$qual_strata_var)))
        writeData(wb, "Variable Selection", var_info)
      }
      if(!is.null(rv_qual$results$mcnemar)) { addWorksheet(wb, "McNemar"); writeData(wb, "McNemar", data.frame(Result = rv_qual$results$mcnemar)) }
      if(!is.null(rv_qual$results$pearson)) { addWorksheet(wb, "Pearson Chi2"); writeData(wb, "Pearson Chi2", data.frame(Result = rv_qual$results$pearson)) }
      if(!is.null(rv_qual$results$corrected)) { addWorksheet(wb, "Corrected Chi2"); writeData(wb, "Corrected Chi2", data.frame(Result = rv_qual$results$corrected)) }
      if(!is.null(rv_qual$results$fisher)) { addWorksheet(wb, "Fisher"); writeData(wb, "Fisher", data.frame(Result = rv_qual$results$fisher)) }
      if(!is.null(rv_qual$results$wilcox)) { addWorksheet(wb, "Rank-sum"); writeData(wb, "Rank-sum", data.frame(Result = rv_qual$results$wilcox)) }
      if(!is.null(rv_qual$results$mantel)) { addWorksheet(wb, "Stratified Chi2"); writeData(wb, "Stratified Chi2", data.frame(Result = rv_qual$results$mantel)) }
      if(!is.null(rv_qual$results$linear)) { addWorksheet(wb, "One-way Ordered Chi2"); writeData(wb, "One-way Ordered Chi2", data.frame(Result = rv_qual$results$linear)) }
      if(!is.null(rv_qual$results$ordered)) { addWorksheet(wb, "Two-way Ordered Chi2"); writeData(wb, "Two-way Ordered Chi2", data.frame(Result = rv_qual$results$ordered)) }
      saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
  
  # ==========================================================-
  ## 定量资料分析 Server----
  # ==========================================================-
  
  

  # -- 示例数据 --
  quant_example_data <- reactive({
    req(input$quant_builtin_dataset)
    file_map <- c(
      quant_independent_two_group = "quant_independent_two_group.csv",
      quant_paired_before_after   = "quant_paired_before_after.csv",
      quant_multi_group           = "quant_multi_group.csv"
    )
    f <- file.path("data", file_map[[input$quant_builtin_dataset]])
    shiny::validate(need(file.exists(f), paste0("Example data file not found: ", basename(f), ". Please place it under the data/ folder.")))
    readr::read_csv(f, show_col_types = FALSE)
  })

  # -- 数据 --
  quant_dataset <- reactive({
    if (input$quant_data_mode == "upload" && !is.null(input$quant_file)) {
      ext <- tolower(tools::file_ext(input$quant_file$name))
      if (ext %in% c("csv", "txt"))
        readr::read_csv(input$quant_file$datapath, guess_max = 10000)
      else if (ext == "tsv")
        readr::read_tsv(input$quant_file$datapath, guess_max = 10000)
      else
        shiny::validate("Only .csv / .tsv / .txt files are supported.")
    } else if (input$quant_data_mode == "builtin") {
      quant_example_data()
    } else {
      shiny::validate("Please upload data or choose a built-in dataset.")
    }
  })
  
  quant_is_paired <- reactive({
    input$quant_type %in% c("paired_t", "wilcoxon_sr")
  })
  
  quant_is_multi <- reactive({
    input$quant_type %in% c("anova", "kruskal")
  })
  
  # -- 动态 UI --
  output$quant_value_ui <- renderUI({
    req(quant_dataset())
    current_lang()
    cols <- names(quant_dataset())
    num_cols <- cols[sapply(quant_dataset(), is.numeric)]
    if (quant_is_paired()) {
      NULL
    } else {
      selectInput("quant_value", i18n$t("数值变量（因变量）"),
                  choices = num_cols,
                  selected = if (length(num_cols) >= 1) num_cols[1] else NULL)
    }
  })
  
  output$quant_group_ui <- renderUI({
    req(quant_dataset())
    current_lang()
    if (quant_is_paired()) return(NULL)
    cols <- names(quant_dataset())
    selectInput("quant_group", i18n$t("分组变量"),
                choices = cols,
                selected = if (length(cols) >= 1) cols[1] else NULL)
  })
  
  output$quant_paired_ui <- renderUI({
    req(quant_dataset())
    current_lang()
    if (!quant_is_paired()) return(NULL)
    cols <- names(quant_dataset())
    num_cols <- cols[sapply(quant_dataset(), is.numeric)]
    tagList(
      selectInput("quant_var1", i18n$t("测量值 1（如：前测 / 方法1）"),
                  choices = num_cols,
                  selected = if (length(num_cols) >= 1) num_cols[1] else NULL),
      selectInput("quant_var2", i18n$t("测量值 2（如：后测 / 方法2）"),
                  choices = num_cols,
                  selected = if (length(num_cols) >= 2) num_cols[2] else NULL)
    )
  })
  
  output$quant_head <- renderDT({
    req(quant_dataset())
    datatable(quant_dataset(),
              options = list(pageLength = 15, lengthMenu = c(10, 15, 30, 50, 100), scrollX = TRUE), rownames = FALSE)
  })
  
  output$quant_desc_stats <- renderPrint({
    req(quant_dataset())
    df <- quant_dataset()
    
    if (quant_is_paired()) {
      req(input$quant_var1, input$quant_var2)
      v1 <- df[[input$quant_var1]]; v2 <- df[[input$quant_var2]]
      ok <- complete.cases(v1, v2); v1 <- v1[ok]; v2 <- v2[ok]
      diff_val <- v1 - v2
      cat("========== Descriptive Statistics ==========\n\n")
      cat(input$quant_var1, ":\n")
      cat("  n =", length(v1), " Mean =", round(mean(v1), 4),
          " SD =", round(sd(v1), 4),
          " Median =", round(median(v1), 4), "\n")
      cat(input$quant_var2, ":\n")
      cat("  n =", length(v2), " Mean =", round(mean(v2), 4),
          " SD =", round(sd(v2), 4),
          " Median =", round(median(v2), 4), "\n")
      cat("\nDifference (", input$quant_var1, " - ", input$quant_var2, "):\n")
      cat("  Mean =", round(mean(diff_val), 4),
          " SD =", round(sd(diff_val), 4),
          " Median =", round(median(diff_val), 4), "\n")
    } else {
      req(input$quant_value, input$quant_group)
      val <- df[[input$quant_value]]
      grp <- as.factor(df[[input$quant_group]])
      cat("========== Group-wise Descriptive Statistics ==========\n\n")
      cat(sprintf("%-15s %5s %10s %10s %10s %10s %10s\n",
                  "Group", "n", "Mean", "SD", "Median", "Q1", "Q3"))
      cat(paste(rep("-", 75), collapse = ""), "\n")
      for (lev in levels(grp)) {
        x <- val[grp == lev]
        x <- x[!is.na(x)]
        cat(sprintf("%-15s %5d %10.4f %10.4f %10.4f %10.4f %10.4f\n",
                    lev, length(x), mean(x), sd(x), median(x),
                    quantile(x, 0.25), quantile(x, 0.75)))
      }
      cat(paste(rep("-", 75), collapse = ""), "\n")
      val_clean <- val[!is.na(val)]
      cat(sprintf("%-15s %5d %10.4f %10.4f %10.4f %10.4f %10.4f\n",
                  "Overall", length(val_clean), mean(val_clean), sd(val_clean),
                  median(val_clean), quantile(val_clean, 0.25), quantile(val_clean, 0.75)))
    }
  })
  
  ### ---- 核心计算 ----
  quant_result <- eventReactive(input$quant_run, {
    req(quant_dataset(), input$quant_type)
    df <- quant_dataset()
    type <- input$quant_type
    alpha <- input$quant_alpha
    
    #### ===== 配对型 =====
    if (quant_is_paired()) {
      req(input$quant_var1, input$quant_var2)
      v1 <- df[[input$quant_var1]]; v2 <- df[[input$quant_var2]]
      ok <- complete.cases(v1, v2); v1 <- v1[ok]; v2 <- v2[ok]
      shiny::validate(need(length(v1) >= 3, "Insufficient valid paired observations (at least 3 pairs required)."))
      diff_val <- v1 - v2
      
      sw <- safe_shapiro(diff_val, alpha)
      norm_df <- data.frame(
        Variable = "Difference", n = sw$n,
        W = sw$W,
        p_value = sw$p_value,
        Conclusion = ifelse(is.na(sw$p_value), sw$conclusion,
                     ifelse(sw$p_value < alpha, "Reject normality (consider non-parametric)", "Do not reject normality")),
        stringsAsFactors = FALSE
      )
      
      if (type == "paired_t") {
        test <- t.test(v1, v2, paired = TRUE, conf.level = 1 - alpha)
        d_val <- mean(diff_val) / sd(diff_val)
        d_interp <- if (abs(d_val) < 0.2) "Very small"
        else if (abs(d_val) < 0.5) "Small"
        else if (abs(d_val) < 0.8) "Medium"
        else "Large"
        main_df <- data.frame(
          Metric = c("t statistic", "df", "p value",
                 paste0((1 - alpha) * 100, "% CI lower"),
                 paste0((1 - alpha) * 100, "% CI upper"),
                 "Mean difference", "Cohen's d", "Effect-size category"),
          Value = c(round(test$statistic, 4), round(test$parameter, 1),
                signif(test$p.value, 4),
                round(test$conf.int[1], 4), round(test$conf.int[2], 4),
                round(mean(diff_val), 4), round(d_val, 4), d_interp),
          stringsAsFactors = FALSE
        )
        list(type = "paired_t", main = main_df, norm = norm_df,
             test = test, d = d_val,
             var1 = input$quant_var1, var2 = input$quant_var2,
             v1 = v1, v2 = v2, diff_val = diff_val)
        
      } else {
        test <- wilcox.test(v1, v2, paired = TRUE, conf.int = TRUE,
                            conf.level = 1 - alpha, exact = FALSE)
        z_val <- qnorm(test$p.value / 2)
        r_val <- abs(z_val) / sqrt(length(v1))
        r_interp <- if (r_val < 0.1) "Very small"
        else if (r_val < 0.3) "Small"
        else if (r_val < 0.5) "Medium"
        else "Large"
        main_df <- data.frame(
          Metric = c("V statistic", "p value",
                 "Hodges-Lehmann estimate (location shift)",
                 paste0((1 - alpha) * 100, "% CI lower"),
                 paste0((1 - alpha) * 100, "% CI upper"),
                 "Effect size r", "Effect-size category"),
          Value = c(round(test$statistic, 4), signif(test$p.value, 4),
                round(test$estimate, 4),
                round(test$conf.int[1], 4), round(test$conf.int[2], 4),
                round(r_val, 4), r_interp),
          stringsAsFactors = FALSE
        )
        list(type = "wilcoxon_sr", main = main_df, norm = norm_df,
             test = test, r = r_val,
             var1 = input$quant_var1, var2 = input$quant_var2,
             v1 = v1, v2 = v2, diff_val = diff_val)
      }
      
      #### ===== 独立两组型 =====
    } else if (type %in% c("ind_t", "mann_whitney")) {
      req(input$quant_value, input$quant_group)
      val <- df[[input$quant_value]]
      grp <- as.factor(df[[input$quant_group]])
      ok <- complete.cases(val, grp); val <- val[ok]; grp <- grp[ok]
      levs <- levels(grp)
      shiny::validate(need(length(levs) == 2,
                    paste0("Independent two-group test requires exactly 2 levels in the grouping variable; current = ",
                           length(levs))))
      g1 <- val[grp == levs[1]]; g2 <- val[grp == levs[2]]
      shiny::validate(need(length(g1) >= 3 && length(g2) >= 3, "Each group needs at least 3 valid observations."))
      
      sw1 <- safe_shapiro(g1, alpha)
      sw2 <- safe_shapiro(g2, alpha)
      norm_df <- data.frame(
        Group = levs,
        n = c(sw1$n, sw2$n),
        W = c(sw1$W, sw2$W),
        p_value = c(sw1$p_value, sw2$p_value),
        Conclusion = c(sw1$conclusion, sw2$conclusion),
        stringsAsFactors = FALSE
      )
      
      levene_p <- NA
      if (requireNamespace("car", quietly = TRUE)) {
        lev_test <- car::leveneTest(val ~ grp)
        levene_p <- lev_test$`Pr(>F)`[1]
      }
      var_equal <- !is.na(levene_p) && levene_p >= alpha
      
      if (type == "ind_t") {
        test <- t.test(g1, g2, var.equal = var_equal, conf.level = 1 - alpha)
        pooled_sd <- sqrt(((length(g1)-1)*var(g1) + (length(g2)-1)*var(g2)) /
                            (length(g1) + length(g2) - 2))
        d_val <- (mean(g1) - mean(g2)) / pooled_sd
        d_interp <- if (abs(d_val) < 0.2) "Very small"
        else if (abs(d_val) < 0.5) "Small"
        else if (abs(d_val) < 0.8) "Medium"
        else "Large"
        main_df <- data.frame(
          Metric = c("t statistic", "df", "p value",
                 paste0((1 - alpha) * 100, "% CI lower"),
                 paste0((1 - alpha) * 100, "% CI upper"),
                 "Mean difference",
                 "Equal-variance assumption", "Levene p value",
                 "Cohen's d", "Effect-size category"),
          Value = c(round(test$statistic, 4), round(test$parameter, 2),
                signif(test$p.value, 4),
                round(test$conf.int[1], 4), round(test$conf.int[2], 4),
                round(mean(g1) - mean(g2), 4),
                ifelse(var_equal, "Yes (equal-variance t-test)", "No (Welch t-test)"),
                ifelse(!is.na(levene_p), signif(levene_p, 4), "Not computed"),
                round(d_val, 4), d_interp),
          stringsAsFactors = FALSE
        )
        list(type = "ind_t", main = main_df, norm = norm_df,
             test = test, d = d_val, levene_p = levene_p,
             var_equal = var_equal,
             val = val, grp = grp, levs = levs, g1 = g1, g2 = g2)
        
      } else {
        test <- wilcox.test(g1, g2, conf.int = TRUE,
                            conf.level = 1 - alpha, exact = FALSE)
        z_val <- qnorm(test$p.value / 2)
        r_val <- abs(z_val) / sqrt(length(g1) + length(g2))
        r_interp <- if (r_val < 0.1) "Very small"
        else if (r_val < 0.3) "Small"
        else if (r_val < 0.5) "Medium"
        else "Large"
        main_df <- data.frame(
          Metric = c("W statistic", "p value",
                 "Hodges-Lehmann estimate (location shift)",
                 paste0((1 - alpha) * 100, "% CI lower"),
                 paste0((1 - alpha) * 100, "% CI upper"),
                 "Effect size r", "Effect-size category"),
          Value = c(round(test$statistic, 4), signif(test$p.value, 4),
                round(test$estimate, 4),
                round(test$conf.int[1], 4), round(test$conf.int[2], 4),
                round(r_val, 4), r_interp),
          stringsAsFactors = FALSE
        )
        list(type = "mann_whitney", main = main_df, norm = norm_df,
             test = test, r = r_val,
             val = val, grp = grp, levs = levs, g1 = g1, g2 = g2)
      }
      
      #### ===== 多组型 =====
    } else if (type %in% c("anova", "kruskal")) {
      req(input$quant_value, input$quant_group)
      val <- df[[input$quant_value]]
      grp <- as.factor(df[[input$quant_group]])
      ok <- complete.cases(val, grp); val <- val[ok]; grp <- droplevels(grp[ok])
      levs <- levels(grp)
      shiny::validate(need(length(levs) >= 3,
                    paste0("Multi-group test requires >= 3 groups; current = ", length(levs))))
      
      norm_rows <- list()
      for (lev in levs) {
        x <- val[grp == lev]
        sw <- safe_shapiro(x, alpha)
        norm_rows[[length(norm_rows) + 1]] <- data.frame(
          Group = lev, n = sw$n,
          W = sw$W,
          p_value = sw$p_value,
          Conclusion = sw$conclusion,
          stringsAsFactors = FALSE
        )
      }
      norm_df <- do.call(rbind, norm_rows)
      
      levene_p <- NA
      if (requireNamespace("car", quietly = TRUE)) {
        lev_test <- car::leveneTest(val ~ grp)
        levene_p <- lev_test$`Pr(>F)`[1]
      }
      
      if (type == "anova") {
        fit <- aov(val ~ grp)
        aov_summary <- summary(fit)
        f_val <- aov_summary[[1]]$`F value`[1]
        p_val <- aov_summary[[1]]$`Pr(>F)`[1]
        ss_between <- aov_summary[[1]]$`Sum Sq`[1]
        ss_total   <- sum(aov_summary[[1]]$`Sum Sq`)
        eta_sq <- ss_between / ss_total
        eta_interp <- if (eta_sq < 0.01) "Very small"
        else if (eta_sq < 0.06) "Small"
        else if (eta_sq < 0.14) "Medium"
        else "Large"
        main_df <- data.frame(
          Metric = c("F statistic", "df (between, within)", "p value",
                 "Levene p value", "eta^2", "Effect-size category"),
          Value = c(round(f_val, 4),
                paste0(aov_summary[[1]]$Df[1], ", ", aov_summary[[1]]$Df[2]),
                signif(p_val, 4),
                ifelse(!is.na(levene_p), signif(levene_p, 4), "Not computed"),
                round(eta_sq, 4), eta_interp),
          stringsAsFactors = FALSE
        )
        
        posthoc <- NULL
        if (p_val < alpha) {
          tk <- TukeyHSD(fit, conf.level = 1 - alpha)
          tk_df <- as.data.frame(tk$grp)
          tk_df <- data.frame(
            Comparison = rownames(tk_df),
            Diff = round(tk_df$diff, 4),
            CI_lower = round(tk_df$lwr, 4),
            CI_upper = round(tk_df$upr, 4),
            p_adj = signif(tk_df$`p adj`, 4),
            Significant = ifelse(tk_df$`p adj` < alpha, "*", "ns"),
            stringsAsFactors = FALSE
          )
          rownames(tk_df) <- NULL
          posthoc <- tk_df
        }
        
        list(type = "anova", main = main_df, norm = norm_df,
             posthoc = posthoc, fit = fit,
             levene_p = levene_p, eta_sq = eta_sq, p_val = p_val,
             val = val, grp = grp, levs = levs)
        
      } else {
        test <- kruskal.test(val ~ grp)
        k <- length(levs); n <- length(val)
        eta_h <- (test$statistic - k + 1) / (n - k)
        eta_interp <- if (eta_h < 0.01) "Very small"
        else if (eta_h < 0.06) "Small"
        else if (eta_h < 0.14) "Medium"
        else "Large"
        main_df <- data.frame(
          Metric = c("H statistic (chi-squared approx.)", "df", "p value",
                 "eta^2_H", "Effect-size category"),
          Value = c(round(test$statistic, 4), test$parameter,
                signif(test$p.value, 4),
                round(eta_h, 4), eta_interp),
          stringsAsFactors = FALSE
        )
        
        posthoc <- NULL
        if (test$p.value < alpha) {
          if (requireNamespace("dunn.test", quietly = TRUE)) {
            dt <- dunn.test::dunn.test(val, grp, method = "bonferroni",
                                       kw = FALSE, table = FALSE, list = FALSE)
            posthoc <- data.frame(
              Comparison = dt$comparisons,
              Z = round(dt$Z, 4),
              p_raw = signif(dt$P, 4),
              p_adj = signif(dt$P.adjusted, 4),
              Significant = ifelse(dt$P.adjusted < alpha, "*", "ns"),
              stringsAsFactors = FALSE
            )
          } else {
            pw <- pairwise.wilcox.test(val, grp, p.adjust.method = "bonferroni")
            pm <- pw$p.value
            rows <- list()
            for (ri in 1:nrow(pm)) {
              for (ci in 1:ncol(pm)) {
                if (!is.na(pm[ri, ci])) {
                  rows[[length(rows) + 1]] <- data.frame(
                    Comparison = paste0(colnames(pm)[ci], " - ", rownames(pm)[ri]),
                    p_adj = signif(pm[ri, ci], 4),
                    Significant = ifelse(pm[ri, ci] < alpha, "*", "ns"),
                    stringsAsFactors = FALSE
                  )
                }
              }
            }
            posthoc <- do.call(rbind, rows)
          }
        }
        
        list(type = "kruskal", main = main_df, norm = norm_df,
             posthoc = posthoc, test = test, p_val = test$p.value,
             val = val, grp = grp, levs = levs)
      }
    } else {
      shiny::validate("Unknown analysis type.")
    }
  })
  
  ### ---- 正态性检验 ----
  output$quant_normality_tbl <- renderDT({
    req(quant_result())
    datatable(quant_result()$norm,
              options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE) %>%
      formatStyle("p_value",
                  color = styleInterval(input$quant_alpha, c("red", "black")),
                  fontWeight = styleInterval(input$quant_alpha, c("bold", "normal")))
  })
  
  output$quant_qq_plot <- renderPlot({
    req(quant_result())
    res <- quant_result()
    if (res$type %in% c("paired_t", "wilcoxon_sr")) {
      par(mfrow = c(1, 1), mar = c(4, 4, 3, 1))
      qqnorm(res$diff_val, main = "Difference Q-Q plot", pch = 16, col = "#2b8cbe")
      qqline(res$diff_val, col = "#e34a33", lwd = 2)
    } else {
      grp <- res$grp; levs <- res$levs
      n_grp <- length(levs)
      par(mfrow = c(1, min(n_grp, 4)), mar = c(4, 4, 3, 1))
      for (lev in levs) {
        x <- res$val[grp == lev]
        qqnorm(x, main = paste0(lev, " Q-Q plot"), pch = 16, col = "#2b8cbe")
        qqline(x, col = "#e34a33", lwd = 2)
      }
    }
  })
  
  ### ---- 方差齐性 ----
  output$quant_var_test_text <- renderPrint({
    req(quant_result())
    res <- quant_result()
    if (res$type %in% c("ind_t", "anova")) {
      if (!is.na(res$levene_p)) {
        cat("========== Levene's test for homogeneity of variance ==========\n\n")
        cat("p value =", signif(res$levene_p, 4), "\n\n")
        if (res$levene_p < input$quant_alpha) {
          cat("Conclusion: at alpha =", input$quant_alpha, ", reject the equal-variance assumption (variances differ across groups).\n")
          if (res$type == "ind_t")
            cat("Welch's t-test (which does not assume equal variances) has been used automatically.\n")
        } else {
          cat("Conclusion: at alpha =", input$quant_alpha, ", do not reject the equal-variance assumption (variances are homogeneous).\n")
        }
      } else {
        cat("Package 'car' is not installed; Levene's test cannot be performed.\n")
        cat("Install with: install.packages('car')\n")
      }
    } else {
      cat("Variance-homogeneity testing only applies to parametric tests (independent t-test / ANOVA).\n")
      cat("The current method is non-parametric, so this test is not required.\n")
    }
  })
  
  ### ---- 主检验 ----
  output$quant_main_text <- renderPrint({
    req(quant_result())
    res <- quant_result()
    cat("========== ", switch(res$type,
                              ind_t = "Independent samples t-test",
                              paired_t = "Paired samples t-test",
                              mann_whitney = "Mann-Whitney U test",
                              wilcoxon_sr = "Wilcoxon signed-rank test",
                              anova = "One-way ANOVA",
                              kruskal = "Kruskal-Wallis test"), " ==========\n\n")
    if (res$type %in% c("ind_t", "paired_t")) print(res$test)
    else if (res$type %in% c("mann_whitney", "wilcoxon_sr")) print(res$test)
    else if (res$type == "anova") print(summary(res$fit))
    else if (res$type == "kruskal") print(res$test)
  })
  
  output$quant_main_tbl <- renderDT({
    req(quant_result())
    datatable(quant_result()$main,
              options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE)
  })
  
  ### ---- 事后比较 ----
  output$quant_posthoc_tbl <- renderDT({
    req(quant_result())
    res <- quant_result()
    if (!is.null(res$posthoc)) {
      datatable(res$posthoc,
                options = list(pageLength = 20, scrollX = TRUE), rownames = FALSE) %>%
        formatStyle("Significant",
                    color = styleEqual(c("*", "ns"), c("red", "black")),
                    fontWeight = styleEqual(c("*", "ns"), c("bold", "normal")))
    } else {
      if (res$type %in% c("anova", "kruskal"))
        datatable(data.frame(Note = "Main test not significant; post-hoc comparisons are not needed."), rownames = FALSE)
      else
        datatable(data.frame(Note = "Post-hoc comparisons only apply to ANOVA / Kruskal-Wallis."), rownames = FALSE)
    }
  })
  
  ### ---- 结果解读 ----
  output$quant_interpret_ui <- renderUI({
    req(quant_result())
    res <- quant_result()
    alpha <- input$quant_alpha
    
    p <- if (res$type %in% c("ind_t", "paired_t", "mann_whitney", "wilcoxon_sr"))
      res$test$p.value
    else
      res$p_val
    is_sig <- p < alpha
    
    eff_text <- ""
    if (res$type %in% c("ind_t", "paired_t") && !is.null(res$d))
      eff_text <- paste0("Cohen's d = ", round(res$d, 3),
                         " (", res$main$Value[which(res$main$Metric == "Effect-size category")], ")")
    else if (res$type %in% c("mann_whitney", "wilcoxon_sr") && !is.null(res$r))
      eff_text <- paste0("Effect size r = ", round(res$r, 3),
                         " (", res$main$Value[which(res$main$Metric == "Effect-size category")], ")")
    else if (res$type == "anova" && !is.null(res$eta_sq))
      eff_text <- paste0("eta-squared = ", round(res$eta_sq, 3),
                         " (", res$main$Value[which(res$main$Metric == "Effect-size category")], ")")
    
    norm_ok <- all(res$norm$p_value >= alpha)
    suggest <- ""
    if (res$type == "ind_t" && !norm_ok)
      suggest <- "Note: some groups violate normality; consider the Mann-Whitney U test."
    else if (res$type == "paired_t" && !norm_ok)
      suggest <- "Note: the difference is not normal; consider the Wilcoxon signed-rank test."
    else if (res$type == "anova" && !norm_ok)
      suggest <- "Note: some groups violate normality; consider the Kruskal-Wallis test."
    
    method_name <- switch(res$type,
                          ind_t = "Independent samples t-test", paired_t = "Paired samples t-test",
                          mann_whitney = "Mann-Whitney U test", wilcoxon_sr = "Wilcoxon signed-rank test",
                          anova = "One-way ANOVA", kruskal = "Kruskal-Wallis test")
    
    tagList(
      h4("Interpretation"),
      p(tags$b("Test: "), method_name),
      p(tags$b("p value = "), signif(p, 4),
        if (is_sig)
          tags$span(style = "color:red; font-weight:bold;",
                    paste0(" < alpha (", alpha, "); difference is statistically significant"))
        else
          tags$span(paste0(" >= alpha (", alpha, "); difference is not statistically significant"))
      ),
      if (nchar(eff_text) > 0) p(tags$b("Effect size: "), eff_text),
      if (nchar(suggest) > 0) p(tags$span(style = "color:#e67e22;", suggest)),
      hr(),
      h5("Effect-size reference"),
      tags$table(class = "table table-bordered table-sm",
                 tags$thead(tags$tr(tags$th("Metric"), tags$th("Small"), tags$th("Medium"), tags$th("Large"))),
                 tags$tbody(
                   tags$tr(tags$td("Cohen's d"), tags$td("0.2"), tags$td("0.5"), tags$td("0.8")),
                   tags$tr(tags$td("r (rank correlation)"), tags$td("0.1"), tags$td("0.3"), tags$td("0.5")),
                   tags$tr(tags$td("eta-squared"), tags$td("0.01"), tags$td("0.06"), tags$td("0.14"))
                 )
      ),
      if (res$type %in% c("anova", "kruskal") && is_sig && !is.null(res$posthoc)) {
        tagList(
          hr(), h5("Post-hoc comparisons"),
          if (res$type == "anova")
            p("Tukey HSD is used for all pairwise comparisons (family-wise error rate controlled).")
          else
            p("Dunn's test with Bonferroni correction is used for all pairwise comparisons."),
          p("Pairs marked * remain statistically significant after adjustment.")
        )
      }
    )
  })
  
  ### ---- 图形 ----
  output$quant_plot <- renderPlot({
    req(quant_result())
    res <- quant_result()
    
    if (res$type %in% c("paired_t", "wilcoxon_sr")) {
      n <- length(res$v1)
      pair_df <- data.frame(
        id = rep(1:n, 2),
        Time = factor(rep(c(res$var1, res$var2), each = n),
                      levels = c(res$var1, res$var2)),
        Value = c(res$v1, res$v2)
      )
      ggplot2::ggplot(pair_df, ggplot2::aes(x = Time, y = Value)) +
        ggplot2::geom_boxplot(alpha = 0.3, width = 0.4, fill = "#a6cee3") +
        ggplot2::geom_line(ggplot2::aes(group = id), alpha = 0.25, color = "grey50") +
        ggplot2::geom_point(ggplot2::aes(group = id), alpha = 0.5,
                            size = 2, color = "#2b8cbe") +
        ggplot2::labs(title = paste0("Paired comparison: ", res$var1, " vs ", res$var2),
                      x = "", y = "Value") +
        ggplot2::theme_minimal(base_size = 14) +
        ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"))
    } else {
      plot_df <- data.frame(Group = res$grp, Value = res$val)
      ggplot2::ggplot(plot_df, ggplot2::aes(x = Group, y = Value, fill = Group)) +
        ggplot2::geom_boxplot(alpha = 0.4, outlier.shape = NA, width = 0.5) +
        ggplot2::geom_jitter(width = 0.15, alpha = 0.5, size = 2, color = "#2b8cbe") +
        ggplot2::labs(title = paste0("Distribution by group (", input$quant_value, " by ", input$quant_group, ")"),
                      x = input$quant_group, y = input$quant_value) +
        ggplot2::theme_minimal(base_size = 14) +
        ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"),
                       legend.position = "none")
    }
  })
  
  output$quant_plot2 <- renderPlot({
    req(quant_result())
    res <- quant_result()
    
    if (res$type %in% c("paired_t", "wilcoxon_sr")) {
      diff_df <- data.frame(Diff = res$diff_val)
      ggplot2::ggplot(diff_df, ggplot2::aes(x = Diff)) +
        ggplot2::geom_histogram(ggplot2::aes(y = ggplot2::after_stat(density)),
                                bins = 15, fill = "#a6cee3", color = "white") +
        ggplot2::geom_density(color = "#e34a33", linewidth = 1) +
        ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "grey40") +
        ggplot2::labs(title = "Distribution of differences",
                      x = paste0(res$var1, " - ", res$var2), y = "Density") +
        ggplot2::theme_minimal(base_size = 14) +
        ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"))
    } else {
      plot_df <- data.frame(Group = res$grp, Value = res$val)
      ggplot2::ggplot(plot_df, ggplot2::aes(x = Group, y = Value, fill = Group)) +
        ggplot2::geom_violin(alpha = 0.4, trim = FALSE) +
        ggplot2::geom_boxplot(width = 0.15, fill = "white", alpha = 0.8) +
        ggplot2::labs(title = "Violin + boxplot",
                      x = input$quant_group, y = input$quant_value) +
        ggplot2::theme_minimal(base_size = 14) +
        ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"),
                       legend.position = "none")
    }
  })
  
  output$plot_corr <- renderPlot({
    corr <- cor(data)
    corrplot::corrplot(corr, method = "circle")
  })
  output$tbl_corr <- renderTable({
    cor(data)
  })
  
  
  # ==========================================================-
  ## 相关性分析 Server----
  # ==========================================================-

  corr_dataset <- reactive({
    if (!is.null(input$corr_file)) {
      ext <- tolower(tools::file_ext(input$corr_file$name))
      if (ext %in% c("csv", "txt")) readr::read_csv(input$corr_file$datapath, guess_max = 10000, show_col_types = FALSE)
      else if (ext == "tsv") readr::read_tsv(input$corr_file$datapath, guess_max = 10000, show_col_types = FALSE)
      else shiny::validate("Only .csv / .tsv / .txt files are supported.")
    } else if (isTRUE(input$corr_use_example)) {
      f <- file.path("data", "correlation_newborn_189.csv")
      shiny::validate(need(file.exists(f), "Example file correlation_newborn_189.csv not found. Please place it under the data/ folder."))
      readr::read_csv(f, show_col_types = FALSE)
    } else { shiny::validate("Please upload data or check the example option.") }
  })

  corr_num_cols <- reactive({
    df <- corr_dataset()
    names(df)[sapply(df, is.numeric)]
  })
  
  output$corr_vars_ui <- renderUI({
    current_lang()
    cols <- corr_num_cols()
    selectizeInput("corr_vars", i18n$t("选择分析变量（仅数值列）"),
                   choices = cols, selected = cols, multiple = TRUE,
                   options = list(plugins = list("remove_button")))
  })
  output$corr_control_ui <- renderUI({
    current_lang()
    cols <- corr_num_cols()
    selectizeInput("corr_control", i18n$t("控制变量"),
                   choices = cols, multiple = TRUE,
                   options = list(plugins = list("remove_button")))
  })
  output$corr_scatter_x_ui <- renderUI({
    req(input$corr_vars); current_lang()
    selectInput("corr_scatter_x", i18n$t("散点图 X 轴"), choices = input$corr_vars)
  })
  output$corr_scatter_y_ui <- renderUI({
    req(input$corr_vars); current_lang()
    selectInput("corr_scatter_y", i18n$t("散点图 Y 轴"), choices = input$corr_vars)
  })
  output$corr_head <- renderDT({
    req(corr_dataset())
    datatable(corr_dataset(), options = list(pageLength = 10, lengthMenu = c(10, 20, 50, 100), scrollX = TRUE), rownames = FALSE)
  })
  
  corr_results <- eventReactive(input$corr_run, {
    req(input$corr_vars, length(input$corr_vars) >= 2)
    df <- corr_dataset(); vars <- input$corr_vars; mat <- as.matrix(df[, vars, drop = FALSE])
    if (!requireNamespace("Hmisc", quietly = TRUE)) shiny::validate("Please install the Hmisc package.")
    method <- input$corr_method; rc <- Hmisc::rcorr(mat, type = method)
    n_var <- length(vars); detail_rows <- list()
    for (i in 1:(n_var - 1)) {
      for (j in (i + 1):n_var) {
        r_val <- rc$r[i, j]; p_val <- rc$P[i, j]; n_obs <- rc$n[i, j]
        if (is.na(r_val) || is.na(n_obs) || n_obs <= 3 || abs(r_val) >= 1) {
          ci_lo <- NA_real_; ci_hi <- NA_real_
        } else {
          z <- atanh(r_val); se <- 1 / sqrt(n_obs - 3)
          ci_lo <- tanh(z - qnorm(0.975) * se); ci_hi <- tanh(z + qnorm(0.975) * se)
        }
        abs_r <- abs(r_val)
        strength <- if (abs_r < 0.10) "Negligible" else if (abs_r < 0.30) "Weak" else if (abs_r < 0.50) "Moderate" else if (abs_r < 0.70) "Strong" else "Very strong"
        sig_label <- if (p_val < 0.001) "***" else if (p_val < 0.01) "**" else if (p_val < input$corr_alpha) "*" else "ns"
        detail_rows[[length(detail_rows) + 1]] <- data.frame(Var1 = vars[i], Var2 = vars[j], r = round(r_val, 4),
                                                              CI_lower = round(ci_lo, 4), CI_upper = round(ci_hi, 4),
                                                              p_value = signif(p_val, 4), n = n_obs, sig = sig_label,
                                                              strength = strength, stringsAsFactors = FALSE)
      }
    }
    detail <- do.call(rbind, detail_rows)
    list(r_mat = rc$r, p_mat = rc$P, n_mat = rc$n, detail = detail, method = method, vars = vars)
  })
  
  corr_partial_result <- eventReactive(input$corr_run, {
    req(input$corr_partial, input$corr_control, length(input$corr_control) >= 1)
    req(input$corr_vars, length(input$corr_vars) >= 2)
    if (!requireNamespace("ppcor", quietly = TRUE)) shiny::validate("Please install the ppcor package.")
    df <- corr_dataset(); vars <- input$corr_vars; ctrl <- setdiff(input$corr_control, vars)
    shiny::validate(need(length(ctrl) >= 1, "Control variables must be different from the analysis variables."))
    sub_df <- na.omit(df[, c(vars, ctrl), drop = FALSE])
    shiny::validate(need(nrow(sub_df) > length(c(vars, ctrl)) + 2, "Insufficient effective sample size."))
    pc <- ppcor::pcor(sub_df[, vars], method = input$corr_method)
    n_var <- length(vars); rows <- list()
    for (i in 1:(n_var - 1)) {
      for (j in (i + 1):n_var) {
        rows[[length(rows) + 1]] <- data.frame(Var1 = vars[i], Var2 = vars[j], partial_r = round(pc$estimate[i, j], 4),
                                                p_value = signif(pc$p.value[i, j], 4), statistic = round(pc$statistic[i, j], 4),
                                                n = pc$n, control_vars = paste(ctrl, collapse = ", "), stringsAsFactors = FALSE)
      }
    }
    do.call(rbind, rows)
  })
  
  output$corr_matrix_tbl <- renderDT({
    req(corr_results()); r_mat <- round(corr_results()$r_mat, 4); df_r <- as.data.frame(r_mat)
    datatable(df_r, options = list(pageLength = 20, scrollX = TRUE), rownames = TRUE) %>%
      formatStyle(columns = names(df_r), backgroundColor = styleInterval(c(-0.5, -0.3, 0.3, 0.5), c("#d73027", "#fee08b", "#ffffbf", "#fee08b", "#d73027")))
  })
  output$corr_pval_tbl <- renderDT({
    req(corr_results()); p_mat <- corr_results()$p_mat; diag(p_mat) <- NA; df_p <- as.data.frame(round(p_mat, 6)); alpha <- input$corr_alpha
    datatable(df_p, options = list(pageLength = 20, scrollX = TRUE), rownames = TRUE) %>%
      formatStyle(columns = names(df_p), color = styleInterval(alpha, c("red", "black")), fontWeight = styleInterval(alpha, c("bold", "normal")))
  })
  output$corr_detail_tbl <- renderDT({
    req(corr_results())
    datatable(corr_results()$detail, options = list(pageLength = 20, scrollX = TRUE), rownames = FALSE,
              colnames = c("Var1", "Var2", "r", "95% CI lower", "95% CI upper", "p value", "n", "Significance", "Strength")) %>%
      formatStyle("p_value", color = styleInterval(input$corr_alpha, c("red", "black")), fontWeight = styleInterval(input$corr_alpha, c("bold", "normal"))) %>%
      formatStyle("strength", backgroundColor = styleEqual(c("Negligible", "Weak", "Moderate", "Strong", "Very strong"), c("#f7f7f7", "#d9f0d3", "#a6dba0", "#5aae61", "#1b7837")))
  })
  output$corr_download_csv <- downloadHandler(
    filename = function() paste0("correlation_results_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"),
    content = function(file) { req(corr_results()); write.csv(corr_results()$detail, file, row.names = FALSE, fileEncoding = "UTF-8") }
  )
  output$corr_partial_tbl <- renderDT({
    req(corr_partial_result())
    datatable(corr_partial_result(), options = list(pageLength = 20, scrollX = TRUE), rownames = FALSE,
              colnames = c("Var1", "Var2", "Partial r", "p value", "Statistic", "n", "Control vars")) %>%
      formatStyle("p_value", color = styleInterval(input$corr_alpha, c("red", "black")), fontWeight = styleInterval(input$corr_alpha, c("bold", "normal")))
  })
  output$corr_heatmap <- renderPlot({
    req(corr_results())
    
    r_mat <- corr_results()$r_mat
    p_mat <- corr_results()$p_mat
    method_label <- switch(
      corr_results()$method,
      pearson = "Pearson",
      spearman = "Spearman",
      kendall = "Kendall"
    )
    
    heat_df <- as.data.frame(as.table(r_mat), stringsAsFactors = FALSE)
    names(heat_df) <- c("Var1", "Var2", "r")
    
    p_df <- as.data.frame(as.table(p_mat), stringsAsFactors = FALSE)
    names(p_df) <- c("Var1", "Var2", "p_value")
    
    heat_df <- dplyr::left_join(heat_df, p_df, by = c("Var1", "Var2"))
    
    ord <- colnames(r_mat)
    heat_df$i <- match(heat_df$Var1, ord)
    heat_df$j <- match(heat_df$Var2, ord)
    
    if (input$corr_plot_type == "upper") {
      heat_df <- heat_df[heat_df$i <= heat_df$j, ]
    } else if (input$corr_plot_type == "lower") {
      heat_df <- heat_df[heat_df$i >= heat_df$j, ]
    }
    
    # 为了让左上角显示更符合矩阵阅读习惯
    heat_df$x <- heat_df$i
    heat_df$y <- length(ord) - heat_df$j + 1
    
    heat_df$label_num <- ifelse(is.na(heat_df$r), "", sprintf("%.2f", heat_df$r))
    heat_df$sig_mark <- ifelse(
      isTRUE(input$corr_show_sig) & !is.na(heat_df$p_value) & heat_df$p_value >= input$corr_alpha,
      "×",
      ""
    )
    heat_df$label <- ifelse(heat_df$label_num == "", "", paste0(heat_df$label_num, heat_df$sig_mark))
    
    plot_method <- input$corr_plot_method
    
    base_plot <- ggplot2::ggplot(heat_df, ggplot2::aes(x = x, y = y)) +
      ggplot2::scale_x_continuous(
        breaks = seq_along(ord),
        labels = ord,
        expand = c(0, 0)
      ) +
      ggplot2::scale_y_continuous(
        breaks = seq_along(ord),
        labels = rev(ord),
        expand = c(0, 0)
      ) +
      ggplot2::coord_equal() +
      ggplot2::labs(
        title = paste0(method_label, " correlation heatmap"),
        x = NULL,
        y = NULL
      ) +
      ggplot2::theme_minimal(base_size = 14) +
      ggplot2::theme(
        panel.grid = ggplot2::element_blank(),
        axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
        plot.title = ggplot2::element_text(hjust = 0.5, face = "bold")
      )
    
    if (plot_method == "color") {
      p <- base_plot +
        ggplot2::geom_tile(ggplot2::aes(fill = r), color = "white") +
        ggplot2::geom_text(ggplot2::aes(label = label), size = 4) +
        ggplot2::scale_fill_gradient2(
          low = "#4575b4", mid = "white", high = "#d73027",
          midpoint = 0, na.value = "grey90"
        )
    } else if (plot_method == "circle") {
      p <- base_plot +
        ggplot2::geom_tile(fill = "white", color = "grey85") +
        ggplot2::geom_point(
          ggplot2::aes(size = abs(r), fill = r),
          shape = 21, color = "grey30", stroke = 0.3
        ) +
        ggplot2::scale_size(range = c(4, 14), guide = "none") +
        ggplot2::scale_fill_gradient2(
          low = "#4575b4", mid = "white", high = "#d73027",
          midpoint = 0, na.value = "grey90"
        )
      if (isTRUE(input$corr_show_sig)) {
        p <- p + ggplot2::geom_text(
          data = subset(heat_df, sig_mark == "×"),
          ggplot2::aes(x = x, y = y),
          label = "×", inherit.aes = FALSE, size = 5
        )
      }
    } else if (plot_method == "ellipse") {
      # 用 ggforce::geom_ellipse 绘制椭圆热力图
      # 椭圆方向：正相关倾斜45度，负相关倾斜-45度
      # 椭圆扁平程度：|r| 越大越扁（越像直线）
      if (!requireNamespace("ggforce", quietly = TRUE)) {
        # 如果没安装 ggforce，用近似方法：多边形模拟椭圆
        heat_df$angle <- ifelse(is.na(heat_df$r) | heat_df$r >= 0, pi/4, -pi/4)
        heat_df$e <- ifelse(is.na(heat_df$r), 0.01, abs(heat_df$r))
        # 宽轴固定 0.45，短轴根据 |r| 缩短
        heat_df$a <- 0.45
        heat_df$b <- 0.45 * (1 - heat_df$e * 0.85)
        
        ellipse_polys <- do.call(rbind, lapply(seq_len(nrow(heat_df)), function(idx) {
          row <- heat_df[idx, ]
          if (is.na(row$r)) return(NULL)
          theta <- seq(0, 2 * pi, length.out = 60)
          ex <- row$a * cos(theta)
          ey <- row$b * sin(theta)
          # 旋转
          cos_a <- cos(row$angle)
          sin_a <- sin(row$angle)
          rx <- ex * cos_a - ey * sin_a + row$x
          ry <- ex * sin_a + ey * cos_a + row$y
          data.frame(x_poly = rx, y_poly = ry, r = row$r, group = idx)
        }))
        
        p <- base_plot +
          ggplot2::geom_tile(fill = "white", color = "grey85") +
          ggplot2::geom_polygon(
            data = ellipse_polys,
            ggplot2::aes(x = x_poly, y = y_poly, fill = r, group = group),
            color = "grey40", linewidth = 0.3
          ) +
          ggplot2::scale_fill_gradient2(
            low = "#4575b4", mid = "white", high = "#d73027",
            midpoint = 0, na.value = "grey90"
          )
      } else {
        heat_df$angle <- ifelse(is.na(heat_df$r) | heat_df$r >= 0, pi/4, -pi/4)
        heat_df$e <- ifelse(is.na(heat_df$r), 0.01, abs(heat_df$r))
        heat_df$a <- 0.45
        heat_df$b <- 0.45 * (1 - heat_df$e * 0.85)
        
        p <- base_plot +
          ggplot2::geom_tile(fill = "white", color = "grey85") +
          ggforce::geom_ellipse(
            data = heat_df[!is.na(heat_df$r), ],
            ggplot2::aes(x0 = x, y0 = y, a = a, b = b, angle = angle, fill = r),
            color = "grey40", linewidth = 0.3
          ) +
          ggplot2::scale_fill_gradient2(
            low = "#4575b4", mid = "white", high = "#d73027",
            midpoint = 0, na.value = "grey90"
          )
      }
      if (isTRUE(input$corr_show_sig)) {
        p <- p + ggplot2::geom_text(
          data = subset(heat_df, sig_mark == "×"),
          ggplot2::aes(x = x, y = y),
          label = "×", inherit.aes = FALSE, size = 5
        )
      }
    } else if (plot_method == "pie") {
      # 饼图样式：每个格子画一个「扇形」表示 r 的比例
      # 正相关用红色扇形，负相关用蓝色扇形，扇形角度 = |r| * 360
      pie_data <- heat_df[!is.na(heat_df$r), ]
      pie_data$r_abs <- abs(pie_data$r)
      pie_data$start_angle <- -pi * pie_data$r_abs  # 扇形从顶部对称展开
      pie_data$end_angle   <-  pi * pie_data$r_abs
      
      # 用多边形模拟扇形
      arc_polys <- do.call(rbind, lapply(seq_len(nrow(pie_data)), function(idx) {
        row <- pie_data[idx, ]
        theta <- seq(row$start_angle + pi/2, row$end_angle + pi/2, length.out = 40)
        radius <- 0.45
        arc_x <- c(row$x, row$x + radius * cos(theta), row$x)
        arc_y <- c(row$y, row$y + radius * sin(theta), row$y)
        data.frame(x_poly = arc_x, y_poly = arc_y, r = row$r, group = idx)
      }))
      
      p <- base_plot +
        ggplot2::geom_tile(fill = "white", color = "grey85") +
        ggplot2::geom_polygon(
          data = arc_polys,
          ggplot2::aes(x = x_poly, y = y_poly, fill = r, group = group),
          color = "grey50", linewidth = 0.2
        ) +
        ggplot2::scale_fill_gradient2(
          low = "#4575b4", mid = "white", high = "#d73027",
          midpoint = 0, na.value = "grey90"
        )
      if (isTRUE(input$corr_show_sig)) {
        p <- p + ggplot2::geom_text(
          data = subset(heat_df, sig_mark == "×"),
          ggplot2::aes(x = x, y = y),
          label = "×", inherit.aes = FALSE, size = 5
        )
      }
    } else if (plot_method == "square") {
      p <- base_plot +
        ggplot2::geom_tile(fill = "white", color = "grey85") +
        ggplot2::geom_point(
          ggplot2::aes(size = abs(r), fill = r),
          shape = 22, color = "grey30", stroke = 0.3
        ) +
        ggplot2::scale_size(range = c(4, 14), guide = "none") +
        ggplot2::scale_fill_gradient2(
          low = "#4575b4", mid = "white", high = "#d73027",
          midpoint = 0, na.value = "grey90"
        )
      if (isTRUE(input$corr_show_sig)) {
        p <- p + ggplot2::geom_text(
          data = subset(heat_df, sig_mark == "×"),
          ggplot2::aes(x = x, y = y),
          label = "×", inherit.aes = FALSE, size = 5
        )
      }
    } else if (plot_method == "number") {
      p <- base_plot +
        ggplot2::geom_tile(fill = "white", color = "grey85") +
        ggplot2::geom_text(
          ggplot2::aes(label = label, color = r),
          size = 5,
          fontface = "bold"
        ) +
        ggplot2::scale_color_gradient2(
          low = "#4575b4", mid = "white", high = "#d73027",
          midpoint = 0, na.value = "grey60"
        )
    } else {
      p <- base_plot +
        ggplot2::geom_tile(ggplot2::aes(fill = r), color = "white") +
        ggplot2::geom_text(ggplot2::aes(label = label), size = 4) +
        ggplot2::scale_fill_gradient2(
          low = "#4575b4", mid = "white", high = "#d73027",
          midpoint = 0, na.value = "grey90"
        )
    }
    
    print(p)
  })
  output$corr_scatter <- renderPlot({
    req(corr_results(), input$corr_scatter_x, input$corr_scatter_y)
    df <- corr_dataset(); xvar <- input$corr_scatter_x; yvar <- input$corr_scatter_y
    shiny::validate(need(xvar != yvar, "Please choose two different variables."))
    sub <- na.omit(df[, c(xvar, yvar), drop = FALSE])
    ggplot2::ggplot(sub, ggplot2::aes(x = .data[[xvar]], y = .data[[yvar]])) +
      ggplot2::geom_point(alpha = 0.6, size = 2.5, color = "#2b8cbe") +
      ggplot2::geom_smooth(method = "lm", se = TRUE, color = "#e34a33", linewidth = 1) +
      ggplot2::labs(title = paste0(xvar, " vs ", yvar), x = xvar, y = yvar) +
      ggplot2::theme_minimal(base_size = 14) +
      ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"))
  })
  output$corr_scatter_test <- renderPrint({
    req(corr_results(), input$corr_scatter_x, input$corr_scatter_y)
    df <- corr_dataset(); xvar <- input$corr_scatter_x; yvar <- input$corr_scatter_y
    shiny::validate(need(xvar != yvar, "Please choose two different variables."))
    x <- df[[xvar]]; y <- df[[yvar]]; ok <- complete.cases(x, y); x <- x[ok]; y <- y[ok]
    method <- input$corr_method; test <- cor.test(x, y, method = method)
    cat("========== Correlation test ==========\n")
    cat("Method: ", switch(method, pearson = "Pearson product-moment", spearman = "Spearman rank", kendall = "Kendall tau"), "\n")
    cat("Variables: ", xvar, " vs ", yvar, "\n"); cat("Sample size: ", length(x), "\n")
    cat("Coefficient: ", round(test$estimate, 4), "\n"); cat("Statistic: ", round(test$statistic, 4), "\n")
    cat("p value: ", format.pval(test$p.value, digits = 4), "\n")
    if (!is.null(test$conf.int)) cat("95% CI: [", round(test$conf.int[1], 4), ", ", round(test$conf.int[2], 4), "]\n")
    if (test$p.value < input$corr_alpha) cat("Conclusion: at \u03b1 =", input$corr_alpha, ", correlation is **significant**.\n")
    else cat("Conclusion: at \u03b1 =", input$corr_alpha, ", correlation is not significant.\n")
    if (method == "pearson") {
      cat("\n--- Shapiro-Wilk normality (Pearson assumption) ---\n")
      n_test <- min(length(x), 5000); sx <- shapiro.test(x[1:n_test]); sy <- shapiro.test(y[1:n_test])
      cat(xvar, ": W =", round(sx$statistic, 4), ", p =", format.pval(sx$p.value, 4), "\n")
      cat(yvar, ": W =", round(sy$statistic, 4), ", p =", format.pval(sy$p.value, 4), "\n")
      if (sx$p.value < 0.05 || sy$p.value < 0.05) cat("Note: at least one variable violates normality; consider Spearman or Kendall instead.\n")
    }
  })
  
  # ==========================================================-
  ## 一致性检验 Server----
  # ==========================================================-

  agree_example_data <- reactive({
    req(input$agree_type)
    file_map <- c(
      cronbach       = "agreement_cronbach_scale.csv",
      cohen_kappa    = "agreement_binary_two_raters.csv",
      weighted_kappa = "agreement_ordinal_two_raters.csv",
      fleiss_kappa   = "agreement_multirater_nominal.csv",
      icc            = "agreement_icc_continuous.csv",
      bland_altman   = "agreement_bland_altman.csv"
    )
    f <- file.path("data", file_map[[input$agree_type]])
    shiny::validate(need(file.exists(f), paste0("Example file not found: ", basename(f), ". Please place it under the data/ folder.")))
    readr::read_csv(f, show_col_types = FALSE)
  })

  agree_dataset <- reactive({
    if (input$agree_data_mode == "upload" && !is.null(input$agree_file)) {
      ext <- tolower(tools::file_ext(input$agree_file$name))
      if (ext %in% c("csv", "txt")) readr::read_csv(input$agree_file$datapath, guess_max = 10000)
      else if (ext == "tsv") readr::read_tsv(input$agree_file$datapath, guess_max = 10000)
      else shiny::validate("Only .csv / .tsv / .txt files are supported.")
    } else if (input$agree_data_mode == "builtin") { agree_example_data() }
    else { shiny::validate("Please upload data or choose a built-in dataset.") }
  })
  
  output$agree_vars_ui <- renderUI({
    req(agree_dataset()); cols <- names(agree_dataset()); type <- input$agree_type
    current_lang()
    if (type %in% c("cohen_kappa", "weighted_kappa", "bland_altman")) {
      tagList(selectInput("agree_var1", i18n$t("变量1（评定者/方法 1）"),
                          choices = cols, selected = cols[1]),
              selectInput("agree_var2", i18n$t("变量2（评定者/方法 2）"),
                          choices = cols, selected = if (length(cols) >= 2) cols[2] else cols[1]))
    } else {
      selectizeInput("agree_vars", i18n$t("选择变量（条目/评定者列）"),
                     choices = cols, selected = cols, multiple = TRUE,
                     options = list(plugins = list("remove_button")))
    }
  })
  output$agree_head <- renderDT({
    req(agree_dataset()); datatable(head(agree_dataset(), 30), options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE)
  })
  
  agree_result <- eventReactive(input$agree_run, {
    req(agree_dataset(), input$agree_type); df <- agree_dataset(); type <- input$agree_type
    if (type == "cronbach") {
      req(input$agree_vars, length(input$agree_vars) >= 2)
      if (!requireNamespace("psych", quietly = TRUE)) shiny::validate("Please install the psych package.")
      sub <- na.omit(df[, input$agree_vars, drop = FALSE]); shiny::validate(need(nrow(sub) >= 3, "Insufficient effective sample size."))
      res <- psych::alpha(sub)
      summary_df <- data.frame(Metric = c("Cronbach's \u03b1 (raw)", "Cronbach's \u03b1 (standardized)", "Number of items", "Effective n", "Average inter-item r", "Signal/Noise ratio"),
                               Value = c(round(res$total$raw_alpha, 4), round(res$total$std.alpha, 4), length(input$agree_vars), nrow(sub), round(res$total$average_r, 4), round(res$total$`S/N`, 4)), stringsAsFactors = FALSE)
      drop_df <- data.frame(Item_dropped = rownames(res$alpha.drop), Alpha_if_dropped = round(res$alpha.drop$raw_alpha, 4), Item_total_r = round(res$item.stats$r.drop, 4), stringsAsFactors = FALSE); rownames(drop_df) <- NULL
      list(type = "cronbach", summary = summary_df, drop = drop_df, raw = res)
    } else if (type == "cohen_kappa") {
      req(input$agree_var1, input$agree_var2)
      if (!requireNamespace("irr", quietly = TRUE)) shiny::validate("Please install the irr package.")
      r1 <- df[[input$agree_var1]]; r2 <- df[[input$agree_var2]]; ok <- complete.cases(r1, r2); r1 <- factor(r1[ok]); r2 <- factor(r2[ok])
      all_lev <- sort(union(levels(r1), levels(r2))); r1 <- factor(r1, levels = all_lev); r2 <- factor(r2, levels = all_lev)
      kp <- irr::kappa2(cbind(as.integer(r1), as.integer(r2)), weight = "unweighted"); ct <- table(Rater1 = r1, Rater2 = r2)
      agree_pct <- round(sum(diag(ct)) / sum(ct) * 100, 2)
      summary_df <- data.frame(Metric = c("Cohen's Kappa", "z statistic", "p value", "Observed agreement (%)", "Sample size"),
                               Value = c(round(kp$value, 4), round(kp$statistic, 4), signif(kp$p.value, 4), agree_pct, sum(ok)), stringsAsFactors = FALSE)
      list(type = "cohen_kappa", summary = summary_df, crosstab = ct, raw = kp)
    } else if (type == "weighted_kappa") {
      req(input$agree_var1, input$agree_var2)
      if (!requireNamespace("irr", quietly = TRUE)) shiny::validate("Please install the irr package.")
      
      r1 <- df[[input$agree_var1]]
      r2 <- df[[input$agree_var2]]
      ok <- complete.cases(r1, r2)
      r1 <- r1[ok]
      r2 <- r2[ok]
      
      shiny::validate(need(length(r1) >= 3, "Insufficient effective sample size."))
      
      # irr::kappa2 只接受: unweighted / equal / squared
      wt <- switch(
        input$kappa_weight,
        "linear" = "equal",
        "quadratic" = "squared",
        "squared"
      )
      
      lev_raw <- unique(c(as.character(r1), as.character(r2)))
      if (all(!is.na(suppressWarnings(as.numeric(lev_raw))))) {
        levs <- as.character(sort(as.numeric(lev_raw)))
      } else {
        levs <- sort(lev_raw)
      }
      
      r1 <- factor(as.character(r1), levels = levs, ordered = TRUE)
      r2 <- factor(as.character(r2), levels = levs, ordered = TRUE)
      
      kp <- irr::kappa2(data.frame(Rater1 = r1, Rater2 = r2), weight = wt)
      ct <- table(Rater1 = r1, Rater2 = r2)
      agree_pct <- round(sum(diag(ct)) / sum(ct) * 100, 2)
      
      summary_df <- data.frame(
        Metric = c(
          paste0("Weighted Kappa (", input$kappa_weight, ")"),
          "z statistic",
          "p value",
          "Exact agreement (%)",
          "Sample size"
        ),
        Value = c(
          round(kp$value, 4),
          round(kp$statistic, 4),
          signif(kp$p.value, 4),
          agree_pct,
          sum(ok)
        ),
        stringsAsFactors = FALSE
      )
      
      list(
        type = "weighted_kappa",
        summary = summary_df,
        crosstab = ct,
        raw = kp,
        weight = input$kappa_weight
      )
    } else if (type == "fleiss_kappa") {
      req(input$agree_vars, length(input$agree_vars) >= 2)
      if (!requireNamespace("irr", quietly = TRUE)) shiny::validate("Please install the irr package.")
      sub <- na.omit(df[, input$agree_vars, drop = FALSE]); shiny::validate(need(nrow(sub) >= 3, "Insufficient effective sample size."))
      kp <- irr::kappam.fleiss(sub)
      summary_df <- data.frame(Metric = c("Fleiss' Kappa", "z statistic", "p value", "Number of raters", "Sample size"),
                               Value = c(round(kp$value, 4), round(kp$statistic, 4), signif(kp$p.value, 4), length(input$agree_vars), nrow(sub)), stringsAsFactors = FALSE)
      list(type = "fleiss_kappa", summary = summary_df, raw = kp)
    } else if (type == "icc") {
      req(input$agree_vars, length(input$agree_vars) >= 2)
      if (!requireNamespace("psych", quietly = TRUE)) shiny::validate("Please install the psych package.")
      
      sub <- na.omit(df[, input$agree_vars, drop = FALSE])
      shiny::validate(need(nrow(sub) >= 3, "Insufficient effective sample size."))
      
      icc_res <- psych::ICC(sub)
      icc_tbl <- as.data.frame(icc_res$results, stringsAsFactors = FALSE)
      # psych::ICC 返回的 6 行固定顺序：ICC1, ICC2, ICC3, ICC1k, ICC2k, ICC3k
      # 不依赖 rownames（不同 psych 版本名称不同），直接按顺序赋标准名
      icc_tbl$Type <- c("ICC1", "ICC2", "ICC3", "ICC1k", "ICC2k", "ICC3k")
      rownames(icc_tbl) <- NULL
      
      find_col <- function(nms, pattern) {
        idx <- grep(pattern, nms, ignore.case = TRUE)
        if (length(idx) == 0) return(NA_character_)
        nms[idx[1]]
      }
      
      col_icc   <- find_col(names(icc_tbl), "^ICC$")
      col_f     <- find_col(names(icc_tbl), "^F$")
      col_p     <- find_col(names(icc_tbl), "^p$")
      col_lower <- find_col(names(icc_tbl), "lower")
      col_upper <- find_col(names(icc_tbl), "upper")
      
      shiny::validate(need(!is.na(col_icc),   "ICC column not found in results."))
      shiny::validate(need(!is.na(col_f),     "F column not found in ICC results."))
      shiny::validate(need(!is.na(col_p),     "p column not found in ICC results."))
      shiny::validate(need(!is.na(col_lower), "Lower-bound column not found in ICC results."))
      shiny::validate(need(!is.na(col_upper), "Upper-bound column not found in ICC results."))
      
      full_df <- data.frame(
        Type     = icc_tbl$Type,
        ICC      = round(as.numeric(icc_tbl[[col_icc]]), 4),
        F_value  = round(as.numeric(icc_tbl[[col_f]]), 4),
        p_value  = signif(as.numeric(icc_tbl[[col_p]]), 4),
        CI_lower = round(as.numeric(icc_tbl[[col_lower]]), 4),
        CI_upper = round(as.numeric(icc_tbl[[col_upper]]), 4),
        stringsAsFactors = FALSE
      )
      
      if (input$icc_model == "oneway") {
        rec_row <- if (input$icc_unit == "single") "ICC1" else "ICC1k"
      } else {
        if (input$icc_type == "agreement") {
          rec_row <- if (input$icc_unit == "single") "ICC2" else "ICC2k"
        } else {
          rec_row <- if (input$icc_unit == "single") "ICC3" else "ICC3k"
        }
      }
      
      rec_idx <- match(rec_row, full_df$Type)
      shiny::validate(need(!is.na(rec_idx), paste0("Recommended ICC type not found: ", rec_row)))
      
      summary_df <- data.frame(
        Metric = c(
          paste0("Recommended ICC (", rec_row, ")"),
          "95% CI lower",
          "95% CI upper",
          "F value",
          "p value",
          "Number of raters",
          "Sample size"
        ),
        Value = c(
          full_df$ICC[rec_idx],
          full_df$CI_lower[rec_idx],
          full_df$CI_upper[rec_idx],
          full_df$F_value[rec_idx],
          full_df$p_value[rec_idx],
          ncol(sub),
          nrow(sub)
        ),
        stringsAsFactors = FALSE
      )
      
      list(
        type = "icc",
        summary = summary_df,
        full = full_df,
        rec_row = rec_row,
        raw = icc_res
      )
    } else if (type == "bland_altman") {
      req(input$agree_var1, input$agree_var2)
      m1 <- df[[input$agree_var1]]; m2 <- df[[input$agree_var2]]; ok <- complete.cases(m1, m2); m1 <- m1[ok]; m2 <- m2[ok]
      shiny::validate(need(length(m1) >= 5, "Insufficient effective sample size."))
      mean_val <- (m1 + m2) / 2; diff_val <- m1 - m2; bias <- mean(diff_val); sd_diff <- sd(diff_val)
      loa_upper <- bias + 1.96 * sd_diff; loa_lower <- bias - 1.96 * sd_diff
      within_loa <- sum(diff_val >= loa_lower & diff_val <= loa_upper) / length(diff_val) * 100; tt <- t.test(diff_val, mu = 0)
      summary_df <- data.frame(Metric = c("Mean bias", "SD of differences", "Upper LoA (+1.96 SD)", "Lower LoA (-1.96 SD)", "Within LoA (%)", "Bias t-test p value", "Sample size"),
                               Value = c(round(bias, 4), round(sd_diff, 4), round(loa_upper, 4), round(loa_lower, 4), round(within_loa, 2), signif(tt$p.value, 4), length(m1)), stringsAsFactors = FALSE)
      list(type = "bland_altman", summary = summary_df, mean_val = mean_val, diff_val = diff_val, bias = bias, loa_upper = loa_upper, loa_lower = loa_lower, var1_name = input$agree_var1, var2_name = input$agree_var2)
    } else { shiny::validate("Unknown analysis type.") }
  })
  
  output$agree_result_text <- renderPrint({
    req(agree_result()); res <- agree_result()
    if (res$type == "cronbach") { cat("========== Cronbach's Alpha analysis ==========\n\n"); print(res$raw) }
    else if (res$type %in% c("cohen_kappa", "weighted_kappa", "fleiss_kappa")) { cat("========== Kappa agreement analysis ==========\n\n"); print(res$raw) }
    else if (res$type == "icc") { cat("========== ICC (intraclass correlation) analysis ==========\n\n"); cat("Recommended type: ", res$rec_row, "\n\n"); cat("All 6 ICC results:\n"); print(res$raw$results) }
    else if (res$type == "bland_altman") {
      cat("========== Bland-Altman agreement analysis ==========\n\n"); cat("Method 1: ", res$var1_name, "\n"); cat("Method 2: ", res$var2_name, "\n\n")
      for (i in seq_len(nrow(res$summary))) cat(res$summary$Metric[i], ": ", res$summary$Value[i], "\n")
    }
  })
  
  output$agree_result_tbl <- renderDT({
    req(agree_result()); res <- agree_result()
    if (res$type == "icc") datatable(res$full, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE, colnames = c("Type", "ICC", "F value", "p value", "95% CI lower", "95% CI upper"))
    else if (res$type == "cronbach") datatable(res$drop, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
    else datatable(res$summary, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  output$agree_crosstab <- renderDT({
    req(agree_result()); res <- agree_result()
    if (!is.null(res$crosstab)) datatable(as.data.frame.matrix(res$crosstab), options = list(scrollX = TRUE), rownames = TRUE)
    else datatable(data.frame(Note = "Crosstab is only available for Kappa analyses."), rownames = FALSE)
  })
  
  output$agree_interpret_ui <- renderUI({
    req(agree_result()); res <- agree_result()
    kappa_guide <- tags$table(class = "table table-bordered table-sm",
      tags$thead(tags$tr(tags$th("Kappa value"), tags$th("Agreement level"))),
      tags$tbody(tags$tr(tags$td("< 0.00"), tags$td("Poor")), tags$tr(tags$td("0.00\u20130.20"), tags$td("Slight")),
                 tags$tr(tags$td("0.21\u20130.40"), tags$td("Fair")), tags$tr(tags$td("0.41\u20130.60"), tags$td("Moderate")),
                 tags$tr(tags$td("0.61\u20130.80"), tags$td("Substantial")), tags$tr(tags$td("0.81\u20131.00"), tags$td("Almost perfect"))))
    icc_guide <- tags$table(class = "table table-bordered table-sm",
      tags$thead(tags$tr(tags$th("ICC value"), tags$th("Reliability level"))),
      tags$tbody(tags$tr(tags$td("< 0.50"), tags$td("Poor")), tags$tr(tags$td("0.50\u20130.75"), tags$td("Moderate")),
                 tags$tr(tags$td("0.75\u20130.90"), tags$td("Good")), tags$tr(tags$td("> 0.90"), tags$td("Excellent"))))
    alpha_guide <- tags$table(class = "table table-bordered table-sm",
      tags$thead(tags$tr(tags$th("Cronbach's \u03b1"), tags$th("Internal consistency"))),
      tags$tbody(tags$tr(tags$td("< 0.50"), tags$td("Unacceptable")), tags$tr(tags$td("0.50\u20130.60"), tags$td("Poor")),
                 tags$tr(tags$td("0.60\u20130.70"), tags$td("Acceptable (exploratory)")), tags$tr(tags$td("0.70\u20130.80"), tags$td("Good")),
                 tags$tr(tags$td("0.80\u20130.90"), tags$td("Very good")), tags$tr(tags$td("> 0.90"), tags$td("Excellent"))))
    if (res$type == "cronbach") {
      tagList(h4("Cronbach's \u03b1 reference"), alpha_guide, hr(), h5("Current results"),
              p(paste0("Raw \u03b1 = ", res$summary$Value[1], "; standardized \u03b1 = ", res$summary$Value[2])),
              p("In the \"Alpha if dropped\" table, if dropping an item raises \u03b1 markedly, that item may be inconsistent with the rest of the scale and could be reconsidered."),
              p("Items with item-total correlation r < 0.3 may also warrant review."))
    } else if (res$type %in% c("cohen_kappa", "weighted_kappa", "fleiss_kappa")) {
      kval <- as.numeric(res$summary$Value[1])
      level <- if (kval < 0) "Poor" else if (kval <= .20) "Slight" else if (kval <= .40) "Fair" else if (kval <= .60) "Moderate" else if (kval <= .80) "Substantial" else "Almost perfect"
      tagList(h4("Kappa reference (Landis & Koch, 1977)"), kappa_guide, hr(), h5("Current results"),
              p(paste0("Kappa = ", kval, " \u2192 agreement level: ", level)),
              p(paste0("p value = ", res$summary$Value[3],
                       if (as.numeric(res$summary$Value[3]) < input$agree_alpha) paste0(" < \u03b1 (", input$agree_alpha, "); agreement is statistically significant")
                       else paste0(" \u2265 \u03b1 (", input$agree_alpha, "); agreement is not statistically significant"))))
    } else if (res$type == "icc") {
      iv <- as.numeric(res$summary$Value[1])
      level <- if (iv < .50) "Poor" else if (iv <= .75) "Moderate" else if (iv <= .90) "Good" else "Excellent"
      tagList(h4("ICC reference (Koo & Li, 2016)"), icc_guide, hr(), h5("Current results"),
              p(paste0("Recommended ICC (", res$rec_row, ") = ", iv, " \u2192 reliability level: ", level)),
              h5("The 6 ICC types"),
              tags$ul(tags$li("ICC1 / ICC1k: one-way random effects (raters drawn at random)"), tags$li("ICC2 / ICC2k: two-way random effects - absolute agreement"),
                      tags$li("ICC3 / ICC3k: two-way mixed effects - consistency"), tags$li("ICC1/2/3 = single-measure reliability; ICC1k/2k/3k = average of k measures")))
    } else if (res$type == "bland_altman") {
      tagList(h4("Bland-Altman interpretation"),
              p("The Bland-Altman plot (difference vs mean) is the classic method for evaluating agreement between two measurement methods."),
              tags$ul(tags$li(paste0("Mean bias = ", res$summary$Value[1], ": positive = method 1 reads higher; negative = method 1 reads lower")),
                      tags$li(paste0("95% LoA: [", res$summary$Value[4], ", ", res$summary$Value[3], "]")),
                      tags$li(paste0("Within LoA: ", res$summary$Value[5], "% (theoretical \u2248 95%)")),
                      tags$li(paste0("Bias t-test p = ", res$summary$Value[6],
                                     if (as.numeric(res$summary$Value[6]) < input$agree_alpha) ": bias is statistically significant (systematic difference between the two methods)" else ": bias is not statistically significant"))),
              p("Whether the LoA width is clinically acceptable is a domain-specific judgement."),
              p("If the scatter shows a fan shape, proportional bias may be present; consider re-analyzing on the log scale."))
    }
  })
  
  output$agree_plot <- renderPlot({
    req(agree_result()); res <- agree_result()
    if (res$type == "cronbach") {
      drop <- res$drop; drop[[1]] <- factor(drop[[1]], levels = rev(drop[[1]]))
      ggplot2::ggplot(drop, ggplot2::aes(x = drop[[1]], y = drop[[2]])) +
        ggplot2::geom_col(fill = "#4292c6", width = 0.6) +
        ggplot2::geom_hline(yintercept = as.numeric(res$summary$Value[1]), linetype = "dashed", color = "red", linewidth = 0.8) +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Cronbach's \u03b1 if item dropped", subtitle = paste0("Red dashed line = overall \u03b1 (", res$summary$Value[1], ")"), x = "Dropped item", y = "Cronbach's \u03b1") +
        ggplot2::theme_minimal(base_size = 14)
    } else if (res$type %in% c("cohen_kappa", "weighted_kappa")) {
      ct_df <- as.data.frame(res$crosstab); names(ct_df) <- c("Rater1", "Rater2", "Freq")
      ggplot2::ggplot(ct_df, ggplot2::aes(x = Rater1, y = Rater2, fill = Freq)) +
        ggplot2::geom_tile(color = "white", linewidth = 0.5) +
        ggplot2::geom_text(ggplot2::aes(label = Freq), size = 6, fontface = "bold") +
        ggplot2::scale_fill_gradient(low = "#f7fbff", high = "#2171b5") +
        ggplot2::labs(title = "Rater cross-frequency table", x = "Rater 1", y = "Rater 2", fill = "Count") +
        ggplot2::theme_minimal(base_size = 14) + ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"))
    } else if (res$type == "fleiss_kappa") {
      sub <- na.omit(agree_dataset()[, input$agree_vars, drop = FALSE])
      rater_list <- lapply(input$agree_vars, function(v) { freq <- table(sub[[v]]); data.frame(Rater = v, Category = names(freq), Count = as.integer(freq), stringsAsFactors = FALSE) })
      plot_df <- do.call(rbind, rater_list)
      ggplot2::ggplot(plot_df, ggplot2::aes(x = Rater, y = Count, fill = Category)) +
        ggplot2::geom_col(position = "fill", width = 0.6) +
        ggplot2::labs(title = "Category proportions per rater", x = "Rater", y = "Proportion", fill = "Category") +
        ggplot2::scale_y_continuous(labels = function(x) paste0(x*100, "%")) +
        ggplot2::theme_minimal(base_size = 14) + ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"))
    } else if (res$type == "icc") {
      sub <- na.omit(agree_dataset()[, input$agree_vars, drop = FALSE])
      long_df <- data.frame(Subject = rep(seq_len(nrow(sub)), times = ncol(sub)), Rater = rep(names(sub), each = nrow(sub)),
                            Value = unlist(sub, use.names = FALSE), stringsAsFactors = FALSE)
      ggplot2::ggplot(long_df, ggplot2::aes(x = Rater, y = Value, fill = Rater)) +
        ggplot2::geom_boxplot(alpha = 0.5, outlier.shape = NA) + ggplot2::geom_jitter(width = 0.15, alpha = 0.5, size = 1.5) +
        ggplot2::labs(title = "Distribution of measurements per rater", x = "Rater", y = "Value") +
        ggplot2::theme_minimal(base_size = 14) + ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"), legend.position = "none")
    } else if (res$type == "bland_altman") {
      ba_df <- data.frame(Mean = res$mean_val, Diff = res$diff_val)
      ggplot2::ggplot(ba_df, ggplot2::aes(x = Mean, y = Diff)) +
        ggplot2::geom_point(alpha = 0.6, size = 2.5, color = "#2b8cbe") +
        ggplot2::geom_hline(yintercept = res$bias, linetype = "solid", color = "#e34a33", linewidth = 0.8) +
        ggplot2::geom_hline(yintercept = res$loa_upper, linetype = "dashed", color = "#e34a33", linewidth = 0.6) +
        ggplot2::geom_hline(yintercept = res$loa_lower, linetype = "dashed", color = "#e34a33", linewidth = 0.6) +
        ggplot2::annotate("text", x = max(ba_df$Mean), y = res$bias, label = paste0("Bias = ", round(res$bias, 2)), hjust = 1, vjust = -0.5, color = "#e34a33", size = 4) +
        ggplot2::annotate("text", x = max(ba_df$Mean), y = res$loa_upper, label = paste0("+1.96SD = ", round(res$loa_upper, 2)), hjust = 1, vjust = -0.5, color = "#e34a33", size = 3.5) +
        ggplot2::annotate("text", x = max(ba_df$Mean), y = res$loa_lower, label = paste0("-1.96SD = ", round(res$loa_lower, 2)), hjust = 1, vjust = 1.5, color = "#e34a33", size = 3.5) +
        ggplot2::labs(title = "Bland-Altman plot", subtitle = paste0(res$var1_name, " vs ", res$var2_name), x = "Mean of two methods",
                      y = paste0("Difference (", res$var1_name, " - ", res$var2_name, ")")) +
        ggplot2::theme_minimal(base_size = 14) + ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"))
    }
  })
  

  
  # ==========================================================-
  ## 生存数据与回归分析 Server----
  # ==========================================================-
  dataset <- reactive({
    if (!is.null(input$file)) {
      ext <- tolower(tools::file_ext(input$file$name))
      if (ext %in% c("csv","txt")) readr::read_csv(input$file$datapath, guess_max = 10000)
      else if (ext == "tsv") readr::read_tsv(input$file$datapath, guess_max = 10000)
      else shiny::validate("Only .csv / .tsv / .txt files are supported.")
    } else if (isTRUE(input$use_example)) {
      if (!is.null(input$method)) {
        if (input$method %in% c("coxph", "survreg", "cch")) {
          if (!requireNamespace("survival", quietly = TRUE)) shiny::validate("Please install the survival package first.")
          d <- survival::lung; d$status <- ifelse(d$status == 2, 1L, 0L); d$sex <- factor(d$sex, levels = c(1,2), labels = c("Male","Female")); d$ph.ecog <- factor(d$ph.ecog); d
        } else if (identical(input$method, "clogit")) {
          if (!requireNamespace("survival", quietly = TRUE)) shiny::validate("Please install the survival package first.")
          data("infert", package = "survival"); d <- infert; d$status <- as.integer(d$case); d$time <- 1; d
        } else if (input$method %in% c("gamma", "inverse.gaussian")) { datasets::ChickWeight }
        else if (identical(input$method, "nls")) { datasets::Puromycin }
        else if (identical(input$method, "aov")) { datasets::PlantGrowth }
        else { mtcars }
      } else { mtcars }
    } else { shiny::validate("Please upload data or check the example option.") }
  })
  
  output$head <- renderDT({ req(dataset()); datatable(head(dataset(), 10), options = list(pageLength = 10), rownames = FALSE) })
  
  output$method_ui <- renderUI({
    current_lang()
    sel <- tryCatch(br_avail_methods(), error = function(e) c("gaussian","binomial","poisson","coxph"))
    method_desc <- c(gaussian = i18n_str("连续因变量线性回归"),
                     binomial = i18n_str("0/1 因变量逻辑回归"),
                     poisson  = i18n_str("计数数据泊松回归"),
                     coxph    = i18n_str("生存数据 Cox 比例风险模型"),
                     survreg  = i18n_str("生存数据参数回归"),
                     clogit   = i18n_str("匹配病例对照条件逻辑回归"),
                     cch      = i18n_str("病例-队列设计生存模型"))
    desc <- method_desc[names(method_desc) %in% sel]
    help <- paste(names(desc), desc, sep = ": ", collapse = "; ")
    tagList(selectInput("method", i18n$t("建模方法"), choices = sel, selected = sel[1]),
            helpText(help))
  })
  
  observe({
    req(dataset()); cols <- names(dataset())
    current_lang()   # 让该 observer 在切语言时重跑，刷新所有动态 UI
    if (!is.null(input$method) && input$method %in% c("coxph","survreg","clogit","cch")) {
      output$y_block_ui <- renderUI({
        tagList(selectInput("y_time",   i18n$t("生存时间列（time）"), choices = cols),
                selectInput("y_status", i18n$t("结局状态列（0=截尾, 1=事件）"), choices = cols))
      })
      if (identical(input$method, "clogit")) {
        output$strata_ui <- renderUI({
          selectInput("y_strata", i18n$t("匹配分层变量（strata）"), choices = cols)
        })
      } else {
        output$strata_ui <- renderUI({ NULL })
      }
    } else {
      output$y_block_ui <- renderUI({ selectInput("y", i18n$t("因变量 Y"), choices = cols) })
      output$strata_ui  <- renderUI({ NULL })
    }
    output$x_ui <- renderUI({
      selectizeInput("x", i18n$t("焦点自变量 X（批量）"), choices = cols, multiple = TRUE)
    })
    output$x2_ui <- renderUI({
      selectizeInput("x2", i18n$t("控制变量（可选）"), choices = cols, multiple = TRUE)
    })
    output$group_ui <- renderUI({
      selectInput("group_by", i18n$t("组变量（可选）"),
                  choices = c("None" = "__none__", cols), selected = "__none__")
    })
    output$xvar_ui <- renderUI({
      selectInput("xvar", i18n$t("拟合线横轴变量（visreg）"), choices = cols)
    })
  })
  
  breg_obj <- reactiveVal(NULL)
  
  observeEvent(input$run, {
    req(dataset(), input$method); dat <- dataset()
    group_by <- if (!is.null(input$group_by) && input$group_by != "__none__") input$group_by else NULL
    y_vec <- if (!is.null(input$method) && input$method %in% c("coxph","survreg","clogit","cch")) {
      req(input$y_time, input$y_status); st <- dat[[input$y_status]]
      if (!all(na.omit(unique(st)) %in% c(0,1))) showNotification("Note: the survival-status column should be coded 0/1.", type = "warning")
      if (identical(input$method, "clogit")) { req(input$y_strata); list(c(input$y_time, input$y_status), strata = input$y_strata) }
      else { c(input$y_time, input$y_status) }
    } else { req(input$y); input$y }
    shiny::validate(need(length(input$x) >= 1, "Please select at least one independent variable X."))
    obj <- tryCatch({ br_pipeline(data = dat, y = y_vec, x = input$x, x2 = input$x2, method = input$method, group_by = group_by, n_workers = input$n_workers) },
                    error = function(e) { showNotification(paste("Model fitting failed:", e$message), type = "error"); NULL })
    breg_obj(obj)
    if (!is.null(obj)) updateTabsetPanel(session, "br_tabs", selected = "tidy")
  })
  
  output$tbl <- renderDT({
    req(breg_obj()); res <- br_get_results(breg_obj(), tidy = TRUE)
    datatable(res, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  output$download_csv <- downloadHandler(
    filename = function() paste0("bregr_results_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"),
    content = function(file) { req(breg_obj()); write.csv(br_get_results(breg_obj(), tidy = TRUE), file, row.names = FALSE, fileEncoding = "UTF-8") }
  )
  output$forest <- renderPlot({ req(breg_obj()); br_show_forest(breg_obj()) })
  output$forest_circle <- renderPlot({ req(breg_obj()); br_show_forest_circle(breg_obj()) })
  output$fitline <- renderPlot({
    req(breg_obj(), input$xvar)
    if (!requireNamespace("visreg", quietly = TRUE)) { plot.new(); text(0.5, 0.5, "Please install the visreg package.") }
    else { fit <- if (exists("br_get_model")) br_get_model(breg_obj()) else breg_obj(); visreg::visreg(fit, xvar = input$xvar, data = dataset()) }
  })
  output$residuals <- renderPlot({ req(breg_obj()); br_show_residuals(breg_obj()) })
  output$risk_net  <- renderPlot({ req(breg_obj()); br_show_risk_network(breg_obj()) })
  output$nomogram <- renderPlot({
    req(breg_obj()); tryCatch({ br_show_nomogram(breg_obj()) }, error = function(e) { plot.new(); text(0.5, 0.5, paste("Unable to generate nomogram:", e$message)) })
  })
  output$surv <- renderPlot({ req(breg_obj(), identical(input$method, "coxph")); br_show_survival_curves(breg_obj()) })
  output$cox_diag <- renderPlot({ req(breg_obj(), identical(input$method, "coxph")); br_show_coxph_diagnostics(breg_obj()) })
  

  output$quant_download_example <- downloadHandler(
    filename = function() {
      paste0(input$quant_builtin_dataset, ".csv")
    },
    content = function(file) {
      req(quant_example_data())
      readr::write_csv(quant_example_data(), file)
    }
  )

  output$corr_download_example <- downloadHandler(
    filename = function() "correlation_newborn_189.csv",
    content = function(file) {
      req(corr_dataset())
      readr::write_csv(corr_dataset(), file)
    }
  )

  output$agree_download_example <- downloadHandler(
    filename = function() {
      switch(
        input$agree_type,
        "cronbach" = "agreement_cronbach_scale.csv",
        "cohen_kappa" = "agreement_binary_two_raters.csv",
        "weighted_kappa" = "agreement_ordinal_two_raters.csv",
        "fleiss_kappa" = "agreement_multirater_nominal.csv",
        "icc" = "agreement_icc_continuous.csv",
        "bland_altman" = "agreement_bland_altman.csv"
      )
    },
    content = function(file) {
      req(agree_example_data())
      readr::write_csv(agree_example_data(), file)
    }
  )

  # ==========================================================-
  ## 定量资料分析 下载功能----
  # ==========================================================-
  output$quant_download_csv <- downloadHandler(
    filename = function() paste0("quantitative_results_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"),
    content = function(file) {
      req(quant_result())
      write.csv(quant_result()$main, file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
  
  quant_make_plot1 <- function() {
    req(quant_result())
    res <- quant_result()
    if (res$type %in% c("paired_t", "wilcoxon_sr")) {
      n <- length(res$v1)
      pair_df <- data.frame(id = rep(1:n, 2), Time = factor(rep(c(res$var1, res$var2), each = n), levels = c(res$var1, res$var2)), Value = c(res$v1, res$v2))
      ggplot2::ggplot(pair_df, ggplot2::aes(x = Time, y = Value)) +
        ggplot2::geom_boxplot(alpha = 0.3, width = 0.4, fill = "#a6cee3") +
        ggplot2::geom_line(ggplot2::aes(group = id), alpha = 0.25, color = "grey50") +
        ggplot2::geom_point(ggplot2::aes(group = id), alpha = 0.5, size = 2, color = "#2b8cbe") +
        ggplot2::labs(title = paste0("Paired comparison: ", res$var1, " vs ", res$var2), x = "", y = "Value") +
        ggplot2::theme_minimal(base_size = 14) + ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"))
    } else {
      plot_df <- data.frame(Group = res$grp, Value = res$val)
      ggplot2::ggplot(plot_df, ggplot2::aes(x = Group, y = Value, fill = Group)) +
        ggplot2::geom_boxplot(alpha = 0.4, outlier.shape = NA, width = 0.5) +
        ggplot2::geom_jitter(width = 0.15, alpha = 0.5, size = 2, color = "#2b8cbe") +
        ggplot2::labs(title = "Distribution by group", x = "", y = "") +
        ggplot2::theme_minimal(base_size = 14) + ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"), legend.position = "none")
    }
  }
  
  output$quant_download_plot_png <- downloadHandler(
    filename = function() paste0("quantitative_plot_", Sys.Date(), ".png"),
    content = function(file) { png(file, width = 800, height = 600, res = 96); print(quant_make_plot1()); dev.off() }
  )
  output$quant_download_plot_pdf <- downloadHandler(
    filename = function() paste0("quantitative_plot_", Sys.Date(), ".pdf"),
    content = function(file) { pdf(file, width = 10, height = 7); print(quant_make_plot1()); dev.off() }
  )
  
  # ==========================================================-
  ## 相关性分析 下载功能----
  # ==========================================================-
  corr_make_heatmap <- function() {
    req(corr_results())
    r_mat <- corr_results()$r_mat
    p_mat <- corr_results()$p_mat
    method_label <- switch(corr_results()$method, pearson = "Pearson", spearman = "Spearman", kendall = "Kendall")
    heat_df <- as.data.frame(as.table(r_mat), stringsAsFactors = FALSE)
    names(heat_df) <- c("Var1", "Var2", "r")
    p_df <- as.data.frame(as.table(p_mat), stringsAsFactors = FALSE)
    names(p_df) <- c("Var1", "Var2", "p_value")
    heat_df <- dplyr::left_join(heat_df, p_df, by = c("Var1", "Var2"))
    if (input$corr_plot_type == "upper") {
      ord <- colnames(r_mat)
      heat_df$i <- match(heat_df$Var1, ord)
      heat_df$j <- match(heat_df$Var2, ord)
      heat_df <- heat_df[heat_df$i <= heat_df$j, ]
    } else if (input$corr_plot_type == "lower") {
      ord <- colnames(r_mat)
      heat_df$i <- match(heat_df$Var1, ord)
      heat_df$j <- match(heat_df$Var2, ord)
      heat_df <- heat_df[heat_df$i >= heat_df$j, ]
    }
    heat_df$label <- ifelse(is.na(heat_df$r), "", sprintf("%.2f", heat_df$r))
    if (isTRUE(input$corr_show_sig)) {
      heat_df$label <- ifelse(!is.na(heat_df$p_value) & heat_df$p_value >= input$corr_alpha,
                              paste0(heat_df$label, "×"),
                              heat_df$label)
    }
    ggplot2::ggplot(heat_df, ggplot2::aes(x = Var1, y = Var2, fill = r)) +
      ggplot2::geom_tile(color = "white") +
      ggplot2::geom_text(ggplot2::aes(label = label), size = 4) +
      ggplot2::scale_fill_gradient2(low = "#4575b4", mid = "white", high = "#d73027", midpoint = 0, na.value = "grey90") +
      ggplot2::labs(title = paste0(method_label, " correlation heatmap"), x = NULL, y = NULL, fill = "r") +
      ggplot2::theme_minimal(base_size = 14) +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
                     plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"))
  }

  corr_make_scatter <- function() {
    req(corr_results(), input$corr_scatter_x, input$corr_scatter_y)
    df <- corr_dataset(); xvar <- input$corr_scatter_x; yvar <- input$corr_scatter_y
    shiny::validate(need(xvar != yvar, "Please choose two different variables."))
    sub <- na.omit(df[, c(xvar, yvar), drop = FALSE])
    ggplot2::ggplot(sub, ggplot2::aes(x = .data[[xvar]], y = .data[[yvar]])) +
      ggplot2::geom_point(alpha = 0.6, size = 2.5, color = "#2b8cbe") +
      ggplot2::geom_smooth(method = "lm", se = TRUE, color = "#e34a33", linewidth = 1) +
      ggplot2::labs(title = paste0(xvar, " vs ", yvar), x = xvar, y = yvar) +
      ggplot2::theme_minimal(base_size = 14) + ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"))
  }
  
  output$corr_download_heatmap_png <- downloadHandler(
    filename = function() paste0("correlation_heatmap_", Sys.Date(), ".png"),
    content = function(file) { png(file, width = 800, height = 700, res = 96); print(corr_make_heatmap()); dev.off() }
  )
  output$corr_download_heatmap_pdf <- downloadHandler(
    filename = function() paste0("correlation_heatmap_", Sys.Date(), ".pdf"),
    content = function(file) { pdf(file, width = 10, height = 9); print(corr_make_heatmap()); dev.off() }
  )
  output$corr_download_scatter_png <- downloadHandler(
    filename = function() paste0("scatter_plot_", Sys.Date(), ".png"),
    content = function(file) { png(file, width = 800, height = 600, res = 96); print(corr_make_scatter()); dev.off() }
  )
  output$corr_download_scatter_pdf <- downloadHandler(
    filename = function() paste0("scatter_plot_", Sys.Date(), ".pdf"),
    content = function(file) { pdf(file, width = 10, height = 7); print(corr_make_scatter()); dev.off() }
  )
  
  # ==========================================================-
  ## 一致性检验 下载功能----
  # ==========================================================-
  output$agree_download_csv <- downloadHandler(
    filename = function() paste0("agreement_results_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"),
    content = function(file) {
      req(agree_result())
      res <- agree_result()
      write.csv(res$summary, file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
  
  agree_make_plot <- function() {
    req(agree_result()); res <- agree_result()
    if (res$type == "cronbach") {
      drop <- res$drop; drop[[1]] <- factor(drop[[1]], levels = rev(drop[[1]]))
      ggplot2::ggplot(drop, ggplot2::aes(x = drop[[1]], y = drop[[2]])) +
        ggplot2::geom_col(fill = "#4292c6", width = 0.6) +
        ggplot2::geom_hline(yintercept = as.numeric(res$summary$Value[1]), linetype = "dashed", color = "red", linewidth = 0.8) +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Cronbach's α if item dropped", x = "Dropped item", y = "Cronbach's α") +
        ggplot2::theme_minimal(base_size = 14)
    } else if (res$type %in% c("cohen_kappa", "weighted_kappa")) {
      ct_df <- as.data.frame(res$crosstab); names(ct_df) <- c("Rater1", "Rater2", "Freq")
      ggplot2::ggplot(ct_df, ggplot2::aes(x = Rater1, y = Rater2, fill = Freq)) +
        ggplot2::geom_tile(color = "white", linewidth = 0.5) +
        ggplot2::geom_text(ggplot2::aes(label = Freq), size = 6, fontface = "bold") +
        ggplot2::scale_fill_gradient(low = "#f7fbff", high = "#2171b5") +
        ggplot2::labs(title = "Rater cross-frequency table", x = "Rater 1", y = "Rater 2", fill = "Count") +
        ggplot2::theme_minimal(base_size = 14)
    } else if (res$type == "fleiss_kappa") {
      sub <- na.omit(agree_dataset()[, input$agree_vars, drop = FALSE])
      rater_list <- lapply(input$agree_vars, function(v) { freq <- table(sub[[v]]); data.frame(Rater = v, Category = names(freq), Count = as.integer(freq), stringsAsFactors = FALSE) })
      plot_df <- do.call(rbind, rater_list)
      ggplot2::ggplot(plot_df, ggplot2::aes(x = Rater, y = Count, fill = Category)) +
        ggplot2::geom_col(position = "fill", width = 0.6) +
        ggplot2::labs(title = "Category proportions per rater", x = "Rater", y = "Proportion", fill = "Category") +
        ggplot2::scale_y_continuous(labels = function(x) paste0(x*100, "%")) +
        ggplot2::theme_minimal(base_size = 14)
    } else if (res$type == "icc") {
      sub <- na.omit(agree_dataset()[, input$agree_vars, drop = FALSE])
      long_df <- data.frame(Subject = rep(seq_len(nrow(sub)), times = ncol(sub)), Rater = rep(names(sub), each = nrow(sub)),
                            Value = unlist(sub, use.names = FALSE), stringsAsFactors = FALSE)
      ggplot2::ggplot(long_df, ggplot2::aes(x = Rater, y = Value, fill = Rater)) +
        ggplot2::geom_boxplot(alpha = 0.5, outlier.shape = NA) + ggplot2::geom_jitter(width = 0.15, alpha = 0.5, size = 1.5) +
        ggplot2::labs(title = "Distribution of measurements per rater", x = "Rater", y = "Value") +
        ggplot2::theme_minimal(base_size = 14) + ggplot2::theme(legend.position = "none")
    } else if (res$type == "bland_altman") {
      ba_df <- data.frame(Mean = res$mean_val, Diff = res$diff_val)
      ggplot2::ggplot(ba_df, ggplot2::aes(x = Mean, y = Diff)) +
        ggplot2::geom_point(alpha = 0.6, size = 2.5, color = "#2b8cbe") +
        ggplot2::geom_hline(yintercept = res$bias, linetype = "solid", color = "#e34a33", linewidth = 0.8) +
        ggplot2::geom_hline(yintercept = res$loa_upper, linetype = "dashed", color = "#e34a33", linewidth = 0.6) +
        ggplot2::geom_hline(yintercept = res$loa_lower, linetype = "dashed", color = "#e34a33", linewidth = 0.6) +
        ggplot2::labs(title = "Bland-Altman plot", x = "Mean of two methods", y = "Difference") +
        ggplot2::theme_minimal(base_size = 14)
    }
  }
  
  output$agree_download_plot_png <- downloadHandler(
    filename = function() paste0("agreement_plot_", Sys.Date(), ".png"),
    content = function(file) { png(file, width = 800, height = 600, res = 96); print(agree_make_plot()); dev.off() }
  )
  output$agree_download_plot_pdf <- downloadHandler(
    filename = function() paste0("agreement_plot_", Sys.Date(), ".pdf"),
    content = function(file) { pdf(file, width = 10, height = 7); print(agree_make_plot()); dev.off() }
  )
  
  # ==========================================================-
  ## 回归分析 下载功能----
  # ==========================================================-
  reg_make_plot <- function(plot_type) {
    req(breg_obj())
    # 统一用 tryCatch 保护，并对返回值判断是否需要 print()
    p <- tryCatch({
      switch(plot_type,
             "forest" = br_show_forest(breg_obj()),
             "forest_circle" = br_show_forest_circle(breg_obj()),
             "fitline" = {
               req(input$xvar)
               fit <- if (exists("br_get_model")) br_get_model(breg_obj()) else breg_obj()
               visreg::visreg(fit, xvar = input$xvar, data = dataset())
               NULL  # visreg 直接画到设备上，不返回 ggplot 对象
             },
             "residuals" = br_show_residuals(breg_obj()),
             "risk_net" = br_show_risk_network(breg_obj()),
             "nomogram" = br_show_nomogram(breg_obj()),
             "surv" = { req(identical(input$method, "coxph")); br_show_survival_curves(breg_obj()) },
             "cox_diag" = { req(identical(input$method, "coxph")); br_show_coxph_diagnostics(breg_obj()) }
      )
    }, error = function(e) {
      plot.new()
      text(0.5, 0.5, paste("Unable to generate plot:", e$message), cex = 1.2)
      NULL
    })
    # 如果返回了 ggplot 对象，需要 print() 才能输出到图形设备
    if (!is.null(p) && inherits(p, "gg")) {
      print(p)
    }
  }
  
  output$reg_download_plot_png <- downloadHandler(
    filename = function() paste0("regression_", input$reg_plot_to_save, "_", Sys.Date(), ".png"),
    content = function(file) {
      png(file, width = 900, height = 700, res = 96)
      tryCatch(
        reg_make_plot(input$reg_plot_to_save),
        error = function(e) {
          plot.new()
          text(0.5, 0.5, paste("Export failed:", e$message), cex = 1.2)
        },
        finally = dev.off()
      )
    }
  )
  output$reg_download_plot_pdf <- downloadHandler(
    filename = function() paste0("regression_", input$reg_plot_to_save, "_", Sys.Date(), ".pdf"),
    content = function(file) {
      pdf(file, width = 12, height = 9)
      tryCatch(
        reg_make_plot(input$reg_plot_to_save),
        error = function(e) {
          plot.new()
          text(0.5, 0.5, paste("Export failed:", e$message), cex = 1.2)
        },
        finally = dev.off()
      )
    }
  )
  
  # ==========================================================-
  ## AI 智能助手 服务端逻辑----
  # ==========================================================-
  
  # ---- 问卷导航逻辑 ----
  
  # 第1步 -> 第2步
  observeEvent(input$esp_step1_next, {
    req(input$esp_q1_purpose)
    shinyjs::hide("esp_step1")
    shinyjs::show("esp_step2")
  })
  
  # 第2步 -> 返回第1步
  observeEvent(input$esp_step2_back, {
    shinyjs::hide("esp_step2")
    shinyjs::show("esp_step1")
  })
  
  # 第2步 -> 第3步
  observeEvent(input$esp_step2_next, {
    shinyjs::hide("esp_step2")
    shinyjs::show("esp_step3")
  })
  
  # 第3步 -> 返回第2步
  observeEvent(input$esp_step3_back, {
    shinyjs::hide("esp_step3")
    shinyjs::show("esp_step2")
  })
  
  # 重新选择
  observeEvent(input$esp_restart, {
    shinyjs::hide("esp_recommendation")
    shinyjs::show("esp_step1")
  })
  
  # ---- 第2步动态UI ----
  output$esp_step2_ui <- renderUI({
    req(input$esp_q1_purpose)
    current_lang()
    purpose <- input$esp_q1_purpose
    
    if (purpose == "compare") {
      tagList(
        h6(icon("layer-group", style = "margin-right: 5px; color: #3182ce;"),
           i18n_str("第2步：你的因变量（结局变量）是什么类型？"), style = "font-weight: 600; margin-bottom: 10px;"),
        radioButtons("esp_q2", label = NULL, inline = FALSE,
                     choiceNames = list(
                       i18n_str("连续型数值（如血压值、体重、实验室指标）"),
                       i18n_str("分类型变量（如治愈/未治愈、疾病分期I/II/III/IV）")
                     ),
                     choiceValues = c("continuous", "categorical")
        )
      )
    } else if (purpose == "correlate") {
      tagList(
        h6(icon("link", style = "margin-right: 5px; color: #d69e2e;"),
           i18n_str("第2步：你想分析哪种关联？"), style = "font-weight: 600; margin-bottom: 10px;"),
        radioButtons("esp_q2", label = NULL, inline = FALSE,
                     choiceNames = list(
                       i18n_str("两个或多个连续变量之间的相关性"),
                       i18n_str("控制混杂变量后的偏相关分析")
                     ),
                     choiceValues = c("bivariate", "partial")
        )
      )
    } else if (purpose == "agreement") {
      tagList(
        h6(icon("handshake", style = "margin-right: 5px; color: #e53e3e;"),
           i18n_str("第2步：你的一致性检验场景是？"), style = "font-weight: 600; margin-bottom: 10px;"),
        radioButtons("esp_q2", label = NULL, inline = FALSE,
                     choiceNames = list(
                       i18n_str("量表/问卷的内部一致性（信度）"),
                       i18n_str("2位评定者对分类变量的一致性"),
                       i18n_str("多位评定者对分类变量的一致性"),
                       i18n_str("多位评定者对连续变量的一致性（ICC）"),
                       i18n_str("两种测量方法的一致性比较（Bland-Altman）")
                     ),
                     choiceValues = c("cronbach", "cohen_kappa", "fleiss_kappa", "icc", "bland_altman")
        )
      )
    } else if (purpose == "regression") {
      tagList(
        h6(icon("chart-line", style = "margin-right: 5px; color: #dd6b20;"),
           i18n_str("第2步：你的因变量是什么类型？"), style = "font-weight: 600; margin-bottom: 10px;"),
        radioButtons("esp_q2", label = NULL, inline = FALSE,
                     choiceNames = list(
                       i18n_str("连续型（如血压、体重）→ 线性回归"),
                       i18n_str("二分类（如是/否、阳性/阴性）→ Logistic 回归"),
                       i18n_str("计数型（如发作次数、住院次数）→ Poisson 回归"),
                       i18n_str("生存时间 + 事件状态 → Cox 回归")
                     ),
                     choiceValues = c("linear", "logistic", "poisson", "cox")
        )
      )
    } else if (purpose == "survival") {
      tagList(
        h6(icon("clock", style = "margin-right: 5px; color: #dd6b20;"),
           i18n_str("第2步：你的生存分析需求是？"), style = "font-weight: 600; margin-bottom: 10px;"),
        radioButtons("esp_q2", label = NULL, inline = FALSE,
                     choiceNames = list(
                       i18n_str("绘制生存曲线、比较不同组的生存差异"),
                       i18n_str("分析多个危险因素对生存的影响（Cox 回归）"),
                       i18n_str("使用参数模型拟合生存数据（Survreg）")
                     ),
                     choiceValues = c("km_curve", "cox_reg", "survreg")
        )
      )
    } else {
      # descriptive
      tagList(
        h6(icon("chart-bar", style = "margin-right: 5px; color: #3182ce;"),
           i18n_str("第2步：你想做哪种描述性分析？"), style = "font-weight: 600; margin-bottom: 10px;"),
        radioButtons("esp_q2", label = NULL, inline = FALSE,
                     choiceNames = list(
                       i18n_str("查看数据的基本分布（均值、中位数、频率等）"),
                       i18n_str("生成分组的描述性统计表"),
                       i18n_str("绘制数据分布图（直方图、箱线图等）")
                     ),
                     choiceValues = c("basic_stats", "group_table", "distribution_plot")
        )
      )
    }
  })
  
  # ---- 第3步动态UI ----
  output$esp_step3_ui <- renderUI({
    req(input$esp_q1_purpose, input$esp_q2)
    current_lang()
    purpose <- input$esp_q1_purpose
    
    if (purpose == "compare" && input$esp_q2 == "continuous") {
      tagList(
        h6(icon("users", style = "margin-right: 5px; color: #3182ce;"),
           i18n_str("第3步：你的样本设计是？"), style = "font-weight: 600; margin-bottom: 10px;"),
        radioButtons("esp_q3", label = NULL, inline = FALSE,
                     choiceNames = list(
                       i18n_str("两组独立样本（如治疗组 vs 对照组）"),
                       i18n_str("两组配对样本（如同一患者治疗前后）"),
                       i18n_str("三组及以上独立样本")
                     ),
                     choiceValues = c("two_independent", "two_paired", "multi_group")
        )
      )
    } else if (purpose == "compare" && input$esp_q2 == "categorical") {
      tagList(
        h6(icon("th", style = "margin-right: 5px; color: #38a169;"),
           i18n_str("第3步：你的分类数据设计是？"), style = "font-weight: 600; margin-bottom: 10px;"),
        radioButtons("esp_q3", label = NULL, inline = FALSE,
                     choiceNames = list(
                       i18n_str("两组独立样本，2×2列联表"),
                       i18n_str("两组独立样本，R×C列联表"),
                       i18n_str("配对设计（同一对象前后比较）"),
                       i18n_str("需要分层分析（控制混杂因素）"),
                       i18n_str("有序分类变量的趋势检验")
                     ),
                     choiceValues = c("chi2_2x2", "chi2_rxc", "mcnemar", "cmh", "trend")
        )
      )
    } else {
      # 其他情况不需要第3步，显示确认信息
      tagList(
        h6(icon("check-circle", style = "margin-right: 5px; color: #38a169;"),
           i18n_str("确认你的选择"), style = "font-weight: 600; margin-bottom: 10px;"),
        p(style = "color: #4a5568;", i18n_str("点击「获取推荐」，AI 助手将根据你的选择推荐最合适的分析模块。"))
      )
    }
  })
  
  # ---- 获取问卷摘要 ----
  esp_get_questionnaire_summary <- function() {
    parts <- c()
    
    if (!is.null(input$esp_q1_purpose) && input$esp_q1_purpose != "") {
      purpose_text <- switch(input$esp_q1_purpose,
                             "compare"     = i18n_str("比较不同组之间的差异"),
                             "correlate"   = i18n_str("探索变量之间的关联或相关性"),
                             "agreement"   = i18n_str("评估一致性/信度"),
                             "regression"  = i18n_str("建立预测模型或分析危险因素"),
                             "survival"    = i18n_str("分析生存时间或事件发生"),
                             "descriptive" = i18n_str("数据描述和探索"),
                             input$esp_q1_purpose
      )
      parts <- c(parts, paste0(i18n_str("研究目的: "), purpose_text))
    }
    
    if (!is.null(input$esp_q2) && input$esp_q2 != "") {
      parts <- c(parts, paste0(i18n_str("具体类型: "), input$esp_q2))
    }
    
    if (!is.null(input$esp_q3) && input$esp_q3 != "") {
      parts <- c(parts, paste0(i18n_str("样本设计: "), input$esp_q3))
    }
    
    if (length(parts) == 0) return(NULL)
    return(paste(parts, collapse = "\n"))
  }
  
  # ---- 问卷完成 -> 生成推荐 ----
  observeEvent(input$esp_step3_finish, {
    shinyjs::hide("esp_step3")
    shinyjs::show("esp_recommendation")
    
    # 根据选择生成推荐
    purpose <- input$esp_q1_purpose
    q2 <- input$esp_q2
    q3 <- if (!is.null(input$esp_q3)) input$esp_q3 else ""
    
    # 推荐模块和方法
    rec <- list(module = "", tab = "", method = "", description = "")
    
    if (purpose == "descriptive") {
      rec <- list(
        module = i18n_str("描述性统计"), tab = "descriptive",
        method = i18n_str("描述性统计分析"),
        description = i18n_str("前往「描述性统计」模块，可查看数据的基本分布特征（均值、中位数、标准差、频率等），支持分组统计和多种可视化图表。")
      )
    } else if (purpose == "compare" && q2 == "continuous") {
      if (q3 %in% c("two_independent", "two_paired")) {
        rec <- list(
          module = i18n_str("定量资料分析"), tab = "quantitative",
          method = if (q3 == "two_independent") i18n_str("独立样本 t 检验 / Mann-Whitney U 检验") else i18n_str("配对样本 t 检验 / Wilcoxon 符号秩检验"),
          description = i18n_str("前往「定量资料分析」模块，平台会自动检测正态性和方差齐性，并推荐合适的参数/非参数检验方法。")
        )
      } else {
        rec <- list(
          module = i18n_str("定量资料分析"), tab = "quantitative",
          method = i18n_str("单因素方差分析（ANOVA）/ Kruskal-Wallis 检验"),
          description = i18n_str("前往「定量资料分析」模块，选择三组及以上的比较方法。显著时将自动进行事后两两比较。")
        )
      }
    } else if (purpose == "compare" && q2 == "categorical") {
      rec <- list(
        module = i18n_str("定性资料分析"), tab = "qualitative",
        method = switch(q3,
                        "chi2_2x2" = i18n_str("Pearson χ² 检验 / Fisher 精确检验"),
                        "chi2_rxc" = i18n_str("Pearson χ² 检验"),
                        "mcnemar"  = i18n_str("McNemar 检验"),
                        "cmh"      = i18n_str("CMH 分层检验"),
                        "trend"    = i18n_str("趋势 χ² 检验"),
                        i18n_str("卡方检验")
        ),
        description = i18n_str("前往「定性资料分析」模块，根据你的数据特征选择合适的列联表检验方法。")
      )
    } else if (purpose == "correlate") {
      rec <- list(
        module = i18n_str("相关性分析"), tab = "correlation",
        method = if (q2 == "partial") i18n_str("偏相关分析") else i18n_str("Pearson / Spearman / Kendall 相关分析"),
        description = i18n_str("前往「相关性分析」模块，可计算相关系数矩阵、绘制热力图和散点图，支持偏相关分析。")
      )
    } else if (purpose == "agreement") {
      rec <- list(
        module = i18n_str("一致性检验"), tab = "consistency",
        method = switch(q2,
                        "cronbach"     = "Cronbach's α",
                        "cohen_kappa"  = "Cohen's Kappa",
                        "fleiss_kappa"  = "Fleiss' Kappa",
                        "icc"          = i18n_str("组内相关系数（ICC）"),
                        "bland_altman" = i18n_str("Bland-Altman 分析"),
                        i18n_str("一致性检验")
        ),
        description = i18n_str("前往「一致性检验」模块，选择对应的一致性/信度分析方法。")
      )
    } else if (purpose == "regression") {
      rec <- list(
        module = i18n_str("生存数据与回归分析"), tab = "survival",
        method = switch(q2,
                        "linear"   = i18n_str("线性回归"),
                        "logistic" = i18n_str("Logistic 回归"),
                        "poisson"  = i18n_str("Poisson 回归"),
                        "cox"      = i18n_str("Cox 比例风险回归"),
                        i18n_str("回归分析")
        ),
        description = i18n_str("前往「生存数据与回归分析」模块，选择对应的回归模型。支持森林图、列线图等可视化输出。")
      )
    } else if (purpose == "survival") {
      rec <- list(
        module = i18n_str("生存数据与回归分析"), tab = "survival",
        method = switch(q2,
                        "km_curve" = i18n_str("Kaplan-Meier 生存曲线 + Log-rank 检验"),
                        "cox_reg"  = i18n_str("Cox 比例风险回归"),
                        "survreg"  = i18n_str("参数生存模型（Survreg）"),
                        i18n_str("生存分析")
        ),
        description = i18n_str("前往「生存数据与回归分析」模块，可进行生存曲线绘制、多因素回归分析等。")
      )
    }
    
    output$esp_rec_ui <- renderUI({
      div(
        style = "background: linear-gradient(135deg, #f0fff4 0%, #e6fffa 100%); border-radius: 10px; padding: 20px; border: 1px solid #c6f6d5;",
        h5(icon("lightbulb", style = "color: #38a169; margin-right: 6px;"), i18n_str("推荐结果"), style = "font-weight: 700; color: #276749;"),
        div(
          style = "margin-top: 12px;",
          p(tags$strong(i18n_str("推荐模块：")), rec$module, style = "margin-bottom: 6px;"),
          p(tags$strong(i18n_str("推荐方法：")), rec$method, style = "margin-bottom: 6px;"),
          p(tags$strong(i18n_str("说明：")), rec$description, style = "margin-bottom: 12px; color: #4a5568;"),
          actionButton("esp_goto_module", 
                       paste0(i18n_str("前往"), " ", rec$module), 
                       class = "btn btn-success btn-sm",
                       icon = icon("arrow-right"),
                       `data-tab` = rec$tab)
        )
      )
    })
  })
  
  # ---- 点击跳转到对应模块 ----
  observeEvent(input$esp_goto_module, {
    # 获取推荐的 tab
    purpose <- input$esp_q1_purpose
    q2 <- input$esp_q2
    
    target_tab <- if (purpose == "descriptive") "descriptive"
    else if (purpose == "compare" && q2 == "continuous") "quantitative"
    else if (purpose == "compare" && q2 == "categorical") "qualitative"
    else if (purpose == "correlate") "correlation"
    else if (purpose == "agreement") "consistency"
    else if (purpose %in% c("regression", "survival")) "survival"
    else "descriptive"
    
    updateTabItems(session, "tabs", selected = target_tab)
  })
  
  # ---- AI 聊天功能 ----
  
  esp_ai_chat_messages <- reactiveVal(list())
  esp_ai_api_messages  <- reactiveVal(list())
  
  # 调用 API
  esp_call_ai_api <- function(messages) {
    tryCatch({
      response <- POST(
        url = "https://api.openai-proxy.org/v1/chat/completions",
        add_headers(
          "Content-Type"  = "application/json",
          "Authorization" = paste("Bearer", "sk-4kW5C5NawLIhRn1sF9JQLX6S0E1qfdxsEfQpRzzYbjSi47xx")
        ),
        body = toJSON(list(
          model      = "gpt-4.1-mini",
          messages   = messages,
          max_tokens = 2000L,
          temperature = 0.7
        ), auto_unbox = TRUE),
        encode = "raw",
        timeout(60)
      )
      
      if (status_code(response) != 200) {
        return(paste0(i18n_str("API请求失败，状态码: "), status_code(response), "\n", i18n_str("请检查网络连接或API密钥是否有效。")))
      }
      
      result <- content(response, as = "parsed", type = "application/json")
      return(result$choices[[1]]$message$content)
    }, error = function(e) {
      return(paste0(i18n_str("调用AI接口时出错: "), e$message, "\n", i18n_str("请检查网络连接后重试。")))
    })
  }
  
  # 系统提示词
  esp_get_system_prompt <- function() {
    paste0(
      "You are the AI assistant for the ESP (EasyStatsPlots) statistical-analysis platform, dedicated to helping medical and clinical researchers select appropriate statistical methods. ",
      "Always reply in the same language the user used in their most recent message.\n\n",
      "The ESP platform contains the following analysis modules:\n",
      "1. Descriptive Statistics: data overview, distribution features, grouped descriptive tables, frequency tables, multiple visualizations\n",
      "2. Categorical Analysis: Pearson chi-square, corrected chi-square, Fisher's exact, McNemar, CMH stratified, trend chi-square tests\n",
      "3. Quantitative Analysis: independent t-test, paired t-test, Mann-Whitney U, Wilcoxon signed-rank, one-way ANOVA, Kruskal-Wallis tests\n",
      "4. Correlation Analysis: Pearson/Spearman/Kendall correlation, partial correlation, correlation-matrix heatmaps\n",
      "5. Consistency Tests: Cronbach's alpha, Cohen's Kappa, weighted Kappa, Fleiss' Kappa, ICC (intraclass correlation), Bland-Altman analysis\n",
      "6. Survival & Regression: linear regression, Logistic regression, Poisson regression, Cox proportional hazards, parametric survival (Survreg), conditional Logistic, Kaplan-Meier survival curves, forest plots, nomograms\n\n",
      "Based on the user's study design and data characteristics, recommend the most suitable module and method, and explain why. ",
      "Be concise, professional, and practical. If the user has provided questionnaire choices, use that information to give precise recommendations.\n",
      "When making a recommendation, clearly tell the user which module to go to and which method to choose. Use the module name in the user's language."
    )
  }
  
  # 渲染输入区域
  output$esp_ai_input_area <- renderUI({
    current_lang()
    textAreaInput("esp_ai_user_input", label = NULL,
                  placeholder = i18n_str("描述你的研究问题，例如：我想比较两组患者的血压差异..."),
                  rows = 2, width = "100%")
  })
  
  # 渲染聊天历史
  output$esp_ai_chat_history <- renderUI({
    msgs <- esp_ai_chat_messages()
    current_lang()
    if (length(msgs) == 0) {
      return(div(
        style = "text-align: center; color: #999; padding: 40px 20px;",
        icon("comments", style = "font-size: 36px; margin-bottom: 10px; color: #cbd5e0;"),
        br(),
        p(i18n_str("AI 助手准备就绪"), style = "font-weight: 600; color: #718096;"),
        p(i18n_str("描述你的研究问题，或先完成上方问卷后点击「根据问卷选择自动分析」"), style = "font-size: 0.83rem;")
      ))
    }
    
    chat_tags <- lapply(msgs, function(msg) {
      if (msg$role == "user") {
        div(
          style = "display: flex; justify-content: flex-end; margin-bottom: 10px;",
          div(
            style = "background: #667eea; color: white; padding: 10px 15px; 
                     border-radius: 12px 12px 2px 12px; max-width: 75%; 
                     word-wrap: break-word; white-space: pre-wrap;",
            msg$content
          )
        )
      } else {
        div(
          style = "display: flex; justify-content: flex-start; margin-bottom: 10px;",
          div(
            style = "margin-right: 8px; flex-shrink: 0;",
            icon("robot", style = "color: #38a169; font-size: 18px; margin-top: 8px;")
          ),
          div(
            style = "background: #e8f4f8; color: #333; padding: 10px 15px; 
                     border-radius: 12px 12px 12px 2px; max-width: 75%; 
                     word-wrap: break-word; white-space: pre-wrap;",
            msg$content
          )
        )
      }
    })
    
    tagList(chat_tags)
  })
  
  # 发送用户消息
  observeEvent(input$esp_ai_send_btn, {
    req(input$esp_ai_user_input)
    user_msg <- trimws(input$esp_ai_user_input)
    if (nchar(user_msg) == 0) return()
    
    # 获取问卷摘要作为上下文
    q_summary <- esp_get_questionnaire_summary()
    
    context_prefix <- ""
    if (!is.null(q_summary) && length(esp_ai_api_messages()) == 0) {
      context_prefix <- paste0("[User's questionnaire selections]\n", q_summary, "\n\n[User's question]\n")
    }
    
    full_user_msg <- paste0(context_prefix, user_msg)
    
    # 更新显示历史
    display_msgs <- esp_ai_chat_messages()
    display_msgs <- append(display_msgs, list(list(role = "user", content = user_msg)))
    esp_ai_chat_messages(display_msgs)
    
    # 更新API消息历史
    api_msgs <- esp_ai_api_messages()
    api_msgs <- append(api_msgs, list(list(role = "user", content = full_user_msg)))
    
    # 构造完整请求
    request_msgs <- c(
      list(list(role = "system", content = esp_get_system_prompt())),
      api_msgs
    )
    
    # 调用API
    ai_response <- esp_call_ai_api(request_msgs)
    
    # 更新历史
    display_msgs <- append(display_msgs, list(list(role = "assistant", content = ai_response)))
    esp_ai_chat_messages(display_msgs)
    
    api_msgs <- append(api_msgs, list(list(role = "assistant", content = ai_response)))
    esp_ai_api_messages(api_msgs)
    
    # 清空输入框
    updateTextAreaInput(session, "esp_ai_user_input", value = "")
    
    # 滚动到底部
    shinyjs::runjs("document.getElementById('esp_ai_chat_container').scrollTop = document.getElementById('esp_ai_chat_container').scrollHeight;")
  })
  
  # 自动分析按钮
  observeEvent(input$esp_ai_auto_analyze, {
    q_summary <- esp_get_questionnaire_summary()
    
    if (is.null(q_summary)) {
      display_msgs <- esp_ai_chat_messages()
      display_msgs <- append(display_msgs, list(list(
        role = "assistant",
        content = i18n_str("请先完成上方的问卷选择，然后再点击自动分析按钮。或者你也可以直接在输入框中描述你的研究问题。")
      )))
      esp_ai_chat_messages(display_msgs)
      return()
    }
    
    auto_msg <- paste0(
      i18n_str("请根据我在问卷中的以下选择，详细分析我应该使用哪种统计分析方法，"),
      i18n_str("并说明该方法的适用场景、前提条件、以及在 ESP 平台中应该前往哪个模块操作："),
      "\n\n",
      q_summary
    )
    
    # 更新显示历史
    display_msgs <- esp_ai_chat_messages()
    display_msgs <- append(display_msgs, list(list(role = "user", content = paste0("[", i18n_str("自动分析"), "]\n", q_summary))))
    esp_ai_chat_messages(display_msgs)
    
    # 更新API消息
    api_msgs <- esp_ai_api_messages()
    api_msgs <- append(api_msgs, list(list(role = "user", content = auto_msg)))
    
    # 构造请求
    request_msgs <- c(
      list(list(role = "system", content = esp_get_system_prompt())),
      api_msgs
    )
    
    # 调用API
    ai_response <- esp_call_ai_api(request_msgs)
    
    # 更新历史
    display_msgs <- append(display_msgs, list(list(role = "assistant", content = ai_response)))
    esp_ai_chat_messages(display_msgs)
    
    api_msgs <- append(api_msgs, list(list(role = "assistant", content = ai_response)))
    esp_ai_api_messages(api_msgs)
    
    # 滚动到底部
    shinyjs::runjs("document.getElementById('esp_ai_chat_container').scrollTop = document.getElementById('esp_ai_chat_container').scrollHeight;")
  })
  
  # 清空对话
  observeEvent(input$esp_ai_clear_btn, {
    esp_ai_chat_messages(list())
    esp_ai_api_messages(list())
  })
}

# 启动 App
shinyApp(ui, server)
