# 大鼠步态相位标注与关节角度分析工具
library(shiny)
library(DT)
library(zip)   # 新增，用于跨平台创建 ZIP 文件

# 计算三点角度函数
calculate_angle <- function(A, B, C) {
  # A, B, C 是包含x和y坐标的向量
  # 计算∠ABC，B为顶点
  
  # 计算向量BA和BC
  BA <- c(A[1] - B[1], A[2] - B[2])
  BC <- c(C[1] - B[1], C[2] - B[2])
  
  # 计算点积
  dot_product <- sum(BA * BC)
  
  # 计算模长
  mod_BA <- sqrt(sum(BA^2))
  mod_BC <- sqrt(sum(BC^2))
  
  # 计算夹角（弧度）
  cos_angle <- dot_product / (mod_BA * mod_BC)
  
  # 处理可能的数值误差
  cos_angle <- max(-1, min(1, cos_angle))
  
  # 转换为角度
  angle <- acos(cos_angle) * 180 / pi
  
  return(angle)
}

# UI界面
ui <- fluidPage(
  titlePanel("Rat Gait Phase Annotation and Joint Angle Analysis"),
  
  sidebarLayout(
    sidebarPanel(
      width = 4,
      
      h4("1. File Upload"),
      fileInput("data_file", "Select CSV File",
                accept = c("text/csv", ".csv")),
      
      hr(),
      
      h4("2. Calibration Settings"),
      fluidRow(
        column(6, numericInput("pixels_per_cm", "Pixels/cm:", 
                               value = 100, min = 10, max = 500, step = 1)),
        column(6, numericInput("frame_rate", "Frame Rate (fps):", 
                               value = 30, min = 10, max = 300, step = 1))
      ),
      actionButton("apply_calibration", "Apply Calibration", class = "btn-info"),
      
      hr(),
      
      h4("3. Video Aspect Ratio Settings"),
      fluidRow(
        column(6, numericInput("video_width", "Video Width (pixels):", 
                               value = 1920, min = 100, max = 10000, step = 1)),
        column(6, numericInput("video_height", "Video Height (pixels):", 
                               value = 1080, min = 100, max = 10000, step = 1))
      ),
      actionButton("apply_aspect_ratio", "Apply Aspect Ratio", class = "btn-info"),
      
      hr(),
      
      h4("4. Select Plot Range"),
      fluidRow(
        column(6, numericInput("plot_start_frame", "Start Frame:", value = 1, min = 1, step = 1)),
        column(6, numericInput("plot_end_frame", "End Frame:", value = 310, min = 1, step = 1))
      ),
      actionButton("update_range", "Update Plot Range", class = "btn-primary"),
      
      hr(),
      
      h4("5. Trajectory Plot Settings"),
      h5("Manual Axis Range Adjustment"),
      fluidRow(
        column(6, numericInput("xmin", "X min:", value = NA)),
        column(6, numericInput("xmax", "X max:", value = NA))
      ),
      fluidRow(
        column(6, numericInput("ymin", "Y min:", value = NA)),
        column(6, numericInput("ymax", "Y max:", value = NA))
      ),
      actionButton("apply_manual_range", "Apply Manual Range", class = "btn-info"),
      actionButton("reset_range", "Reset to Auto Range", class = "btn-warning"),
      
      hr(),
      
      h4("6. Annotate Stance Phase"),
      fluidRow(
        column(6, numericInput("stance_start", "Start Frame:", value = 1, min = 1, step = 1)),
        column(6, numericInput("stance_end", "End Frame:", value = 10, min = 1, step = 1))
      ),
      actionButton("add_stance", "Add Stance Phase", class = "btn-primary"),
      actionButton("clear_all", "Clear All Annotations", class = "btn-danger"),
      
      hr(),
      
      h4("7. Export Results"),
      downloadButton("save_pdf", "Save as PDF", class = "btn-success"),
      br(), br(),
      downloadButton("save_csv", "Export Angle Data (CSV)", class = "btn-warning"),
      br(), br(),
      downloadButton("export_stats", "Export Statistics (CSV Bundle)", class = "btn-info"),
      
      br(), br(),
      
      verbatimTextOutput("selected_range")
    ),
    
    mainPanel(
      width = 8,
      
      tabsetPanel(
        id = "main_tabs",
        
        tabPanel(
          "Toe Coordinate Plot",
          plotOutput("toe_plot", 
                     click = "plot_click",
                     brush = brushOpts(id = "plot_brush", resetOnNew = TRUE),
                     height = "300px")
        ),
        
        tabPanel(
          "Trajectory Plot",
          plotOutput("trajectory_plot", height = "600px")
        ),
        
        tabPanel(
          "Joint Angle Analysis",
          plotOutput("joint_angles_plot", height = "500px")
        ),
        
        tabPanel(
          "Statistics",
          h4("Movement Statistics - Hip Joint"),
          DTOutput("movement_statistics"),
          br(),
          h4("Body Part Horizontal Movement Statistics"),
          DTOutput("horizontal_movement_statistics"),
          br(),
          h4("Joint Angle Statistics"),
          DTOutput("angle_statistics"),
          br(),
          h4("Body Part Spatial Statistics"),
          DTOutput("spatial_statistics"),
          br(),
          h4("Phase Statistics"),
          DTOutput("phase_statistics"),
          br(),
          fluidRow(
            column(6,
                   h4("Stance Phase Angle Statistics"),
                   DTOutput("stance_angle_statistics")
            ),
            column(6,
                   h4("Swing Phase Angle Statistics"),
                   DTOutput("swing_angle_statistics")
            )
          )
        )
      )
    )
  )
)

# 服务器逻辑
server <- function(input, output, session) {
  
  # 数据校准参数
  calibration <- reactiveValues(
    pixels_per_cm = 100, 
    frame_rate = 30, 
    applied = FALSE
  )
  
  # 视频长宽比参数
  aspect_ratio <- reactiveValues(
    width = 1920,
    height = 1080,
    ratio = 16/9,
    applied = FALSE
  )
  
  # 手动调整坐标轴范围
  manual_range <- reactiveValues(
    xmin = NA,
    xmax = NA,
    ymin = NA,
    ymax = NA,
    applied = FALSE
  )
  
  # 应用校准
  observeEvent(input$apply_calibration, {
    calibration$pixels_per_cm <- input$pixels_per_cm
    calibration$frame_rate <- input$frame_rate
    calibration$applied <- TRUE
    showNotification(sprintf("Calibration applied: %d pixels/cm, %d fps", 
                             input$pixels_per_cm, input$frame_rate))
  })
  
  # 应用视频长宽比
  observeEvent(input$apply_aspect_ratio, {
    aspect_ratio$width <- input$video_width
    aspect_ratio$height <- input$video_height
    
    # 计算长宽比（宽度/高度）
    if (input$video_height > 0) {
      aspect_ratio$ratio <- input$video_width / input$video_height
    } else {
      aspect_ratio$ratio <- 16/9
    }
    
    aspect_ratio$applied <- TRUE
    showNotification(sprintf("Aspect ratio applied: %d x %d (%.2f:1)", 
                             input$video_width, input$video_height, aspect_ratio$ratio))
  })
  
  # 应用手动坐标轴范围
  observeEvent(input$apply_manual_range, {
    manual_range$xmin <- input$xmin
    manual_range$xmax <- input$xmax
    manual_range$ymin <- input$ymin
    manual_range$ymax <- input$ymax
    manual_range$applied <- TRUE
    
    # 检查输入是否有效
    if (is.na(manual_range$xmin) || is.na(manual_range$xmax) || 
        is.na(manual_range$ymin) || is.na(manual_range$ymax)) {
      showNotification("Please fill in all axis range values", type = "warning")
    } else if (manual_range$xmin >= manual_range$xmax) {
      showNotification("X min must be less than X max", type = "error")
    } else if (manual_range$ymin >= manual_range$ymax) {
      showNotification("Y min must be less than Y max", type = "error")
    } else {
      showNotification(sprintf("Manual range applied: X [%.1f, %.1f], Y [%.1f, %.1f]", 
                               manual_range$xmin, manual_range$xmax,
                               manual_range$ymin, manual_range$ymax))
    }
  })
  
  # 重置到自动范围
  observeEvent(input$reset_range, {
    manual_range$xmin <- NA
    manual_range$xmax <- NA
    manual_range$ymin <- NA
    manual_range$ymax <- NA
    manual_range$applied <- FALSE
    
    # 清空输入框
    updateNumericInput(session, "xmin", value = NA)
    updateNumericInput(session, "xmax", value = NA)
    updateNumericInput(session, "ymin", value = NA)
    updateNumericInput(session, "ymax", value = NA)
    
    showNotification("Axis range reset to automatic")
  })
  
  # 读取数据
  plot_data <- reactive({
    req(input$data_file)  # 等待文件上传
    
    inFile <- input$data_file
    
    # 读取数据
    header1 <- read.csv(inFile$datapath, header = FALSE, nrows = 3, stringsAsFactors = FALSE)
    bodyparts <- as.character(header1[2, ])
    coords <- as.character(header1[3, ])
    col_names <- paste(bodyparts, coords, sep = "_")
    col_names[1] <- "frame"
    
    data <- read.csv(inFile$datapath, skip = 3, header = FALSE, stringsAsFactors = FALSE)
    names(data) <- col_names
    
    # 转换为数值型
    numeric_cols <- setdiff(col_names, "frame")
    data[numeric_cols] <- lapply(data[numeric_cols], as.numeric)
    
    # 准备绘图数据
    plot_df <- data.frame(
      frame = rep(1:nrow(data), 5),
      part = rep(c("hip", "knee", "ankle", "MTP", "toe"), each = nrow(data)),
      x_pixels = c(data$hip_x, data$knee_x, data$ankle_x, data$MTP_x, data$toe_x),
      y_pixels = c(data$hip_y, data$knee_y, data$ankle_y, data$MTP_y, data$toe_y)
    )
    
    # 移除NA值
    plot_df <- na.omit(plot_df)
    
    # 反转Y轴（图像坐标系 -> 数学坐标系）
    plot_df$y_pixels_rev <- -plot_df$y_pixels
    
    # 应用校准转换为厘米和时间
    if (calibration$applied) {
      plot_df$x_cm <- plot_df$x_pixels / calibration$pixels_per_cm
      plot_df$y_cm <- plot_df$y_pixels_rev / calibration$pixels_per_cm
      plot_df$time_sec <- (plot_df$frame - 1) / calibration$frame_rate  # 时间从0开始
    } else {
      plot_df$x_cm <- plot_df$x_pixels
      plot_df$y_cm <- plot_df$y_pixels_rev
      plot_df$time_sec <- (plot_df$frame - 1) / 30  # 默认30fps
    }
    
    return(plot_df)
  })
  
  # 相位数据
  phase_data <- reactiveVal(
    data.frame(
      frame = integer(),
      phase = character(),
      stringsAsFactors = FALSE
    )
  )
  
  # 绘制范围
  plot_range <- reactiveValues(start = 1, end = 310)
  
  # 计算关节角度 - 添加从0开始的时间
  joint_angles_data <- reactive({
    data <- plot_data()
    
    # 筛选在绘制范围内的帧
    frame_range <- plot_range$start:plot_range$end
    data <- data[data$frame %in% frame_range, ]
    
    # 获取每个帧的关节坐标
    frames <- unique(data$frame)
    
    angles_df <- data.frame(
      frame = integer(),
      time_sec = numeric(),
      time_from_start = numeric(),  # 从起始帧开始的时间
      knee_angle = numeric(),
      ankle_angle = numeric(),
      MTP_angle = numeric(),
      stringsAsFactors = FALSE
    )
    
    # 计算起始帧的原始时间
    start_frame_time <- (plot_range$start - 1) / ifelse(calibration$applied, calibration$frame_rate, 30)
    
    for (f in frames) {
      frame_data <- data[data$frame == f, ]
      
      if (nrow(frame_data) == 5) {
        # 按正确顺序排序
        frame_data <- frame_data[order(match(frame_data$part, c("hip", "knee", "ankle", "MTP", "toe"))), ]
        
        # 提取坐标（使用反转后的Y坐标）
        hip <- c(frame_data$x_cm[1], frame_data$y_cm[1])
        knee <- c(frame_data$x_cm[2], frame_data$y_cm[2])
        ankle <- c(frame_data$x_cm[3], frame_data$y_cm[3])
        MTP <- c(frame_data$x_cm[4], frame_data$y_cm[4])
        toe <- c(frame_data$x_cm[5], frame_data$y_cm[5])
        
        # 计算角度
        knee_angle <- calculate_angle(hip, knee, ankle)
        ankle_angle <- calculate_angle(knee, ankle, MTP)
        MTP_angle <- calculate_angle(ankle, MTP, toe)
        
        # 计算从起始帧开始的时间
        frame_original_time <- frame_data$time_sec[1]
        frame_time_from_start <- frame_original_time - start_frame_time
        
        # 添加到数据框
        angles_df <- rbind(angles_df, data.frame(
          frame = f,
          time_sec = frame_original_time,
          time_from_start = frame_time_from_start,
          knee_angle = knee_angle,
          ankle_angle = ankle_angle,
          MTP_angle = MTP_angle
        ))
      }
    }
    
    # 按帧排序
    angles_df <- angles_df[order(angles_df$frame), ]
    
    # 合并相位信息
    phase_df <- phase_data()
    if (nrow(phase_df) > 0) {
      # 只合并绘制范围内的相位数据
      phase_in_range <- phase_df[phase_df$frame %in% frame_range, ]
      if (nrow(phase_in_range) > 0) {
        angles_df <- merge(angles_df, phase_in_range, by = "frame", all.x = TRUE)
        angles_df$phase[is.na(angles_df$phase)] <- "swing"
      } else {
        angles_df$phase <- "swing"
      }
    } else {
      angles_df$phase <- "swing"
    }
    
    return(angles_df)
  })
  
  # 更新绘制范围
  observeEvent(input$update_range, {
    start <- input$plot_start_frame
    end <- input$plot_end_frame
    
    if (start > end) {
      showNotification("Start frame cannot be greater than end frame", type = "error")
    } else {
      plot_range$start <- start
      plot_range$end <- end
      showNotification(sprintf("Plot range updated: %d-%d", start, end))
    }
  })
  
  # 显示当前选择范围
  output$selected_range <- renderText({
    data <- plot_data()
    start_time <- (plot_range$start - 1) / ifelse(calibration$applied, calibration$frame_rate, 30)
    end_time <- (plot_range$end - 1) / ifelse(calibration$applied, calibration$frame_rate, 30)
    duration <- end_time - start_time
    
    sprintf("Current Plot Range:\nFrames: %d-%d\nOriginal Time: %.2f-%.2f seconds\nDuration: %.2f seconds\nTotal frames: %d\nPixel calibration: %s\nFrame rate: %d fps\nAspect ratio: %s\nManual range: %s", 
            plot_range$start, 
            plot_range$end,
            start_time, end_time,
            duration,
            length(unique(data$frame)),
            ifelse(calibration$applied, 
                   sprintf("%d pixels/cm", calibration$pixels_per_cm),
                   "Not calibrated"),
            ifelse(calibration$applied, calibration$frame_rate, 30),
            ifelse(aspect_ratio$applied, 
                   sprintf("%d:%d (%.2f:1)", aspect_ratio$width, aspect_ratio$height, aspect_ratio$ratio),
                   "Not set"),
            ifelse(manual_range$applied, 
                   sprintf("X[%.1f,%.1f], Y[%.1f,%.1f]", 
                           manual_range$xmin, manual_range$xmax, 
                           manual_range$ymin, manual_range$ymax),
                   "Auto"))
  })
  
  # 绘制toe坐标图
  output$toe_plot <- renderPlot({
    data <- plot_data()
    toe_data <- data[data$part == "toe", ]
    toe_data <- toe_data[order(toe_data$frame), ]
    
    # 设置图形参数
    par(mar = c(5, 5, 4, 2) + 0.1)
    
    unit_label <- ifelse(calibration$applied, "cm", "pixels")
    
    # 选择x轴：时间或帧数
    x_values <- if(calibration$applied) toe_data$time_sec else toe_data$frame
    x_label <- if(calibration$applied) "Time (s)" else "Frame"
    
    plot(x_values, toe_data$y_cm, type = "l",
         xlab = x_label, ylab = paste0("Toe Y coordinate (", unit_label, ")"),
         main = paste0("Toe Vertical Movement"),
         col = "blue", lwd = 2, cex.lab = 1.2)
    
    grid()
    
    # 标记已选的stance帧
    phase_df <- phase_data()
    if (nrow(phase_df) > 0) {
      stance_frames <- phase_df$frame[phase_df$phase == "stance"]
      stance_data <- toe_data[toe_data$frame %in% stance_frames, ]
      stance_x <- if(calibration$applied) stance_data$time_sec else stance_data$frame
      points(stance_x, stance_data$y_cm,
             col = "red", pch = 19, cex = 1)
    }
    
    # 标记当前绘制范围
    if(calibration$applied) {
      range_start <- (plot_range$start - 1) / calibration$frame_rate
      range_end <- (plot_range$end - 1) / calibration$frame_rate
    } else {
      range_start <- plot_range$start
      range_end <- plot_range$end
    }
    abline(v = range_start, col = "green", lwd = 2, lty = 2)
    abline(v = range_end, col = "green", lwd = 2, lty = 2)
    
    # 添加图例
    legend("topright", legend = c("Toe movement", "Stance phase", "Plot range"),
           col = c("blue", "red", "green"), lty = c(1, NA, 2), pch = c(NA, 19, NA),
           lwd = 2, cex = 0.8)
  })
  
  # 处理点击选择
  observeEvent(input$plot_click, {
    data <- plot_data()
    toe_data <- data[data$part == "toe", ]
    toe_data <- toe_data[order(toe_data$frame), ]
    
    # 根据是否应用校准选择x值
    x_values <- if(calibration$applied) toe_data$time_sec else toe_data$frame
    
    # 找到最近的帧
    closest_frame <- which.min(abs(x_values - input$plot_click$x))
    frame_num <- toe_data$frame[closest_frame]
    
    # 更新输入框
    updateNumericInput(session, "stance_start", value = frame_num)
    updateNumericInput(session, "stance_end", value = frame_num)
  })
  
  # 处理拖拽选择
  observeEvent(input$plot_brush, {
    if (!is.null(input$plot_brush)) {
      brush <- input$plot_brush
      
      # 如果应用了时间校准，需要将时间转换回帧数
      if(calibration$applied) {
        start_frame <- round(brush$xmin * calibration$frame_rate) + 1
        end_frame <- round(brush$xmax * calibration$frame_rate) + 1
      } else {
        start_frame <- round(brush$xmin)
        end_frame <- round(brush$xmax)
      }
      
      updateNumericInput(session, "stance_start", value = start_frame)
      updateNumericInput(session, "stance_end", value = end_frame)
    }
  })
  
  # 添加Stance区间
  observeEvent(input$add_stance, {
    start_frame <- input$stance_start
    end_frame <- input$stance_end
    
    if (start_frame <= end_frame) {
      frames_to_add <- start_frame:end_frame
      
      current_phase <- phase_data()
      
      # 移除重复项
      current_phase <- current_phase[!current_phase$frame %in% frames_to_add, ]
      
      # 添加新数据
      new_data <- data.frame(
        frame = frames_to_add,
        phase = "stance",
        stringsAsFactors = FALSE
      )
      
      phase_data(rbind(current_phase, new_data))
      
      # 显示时间信息
      if(calibration$applied) {
        start_time <- (start_frame - 1) / calibration$frame_rate
        end_time <- (end_frame - 1) / calibration$frame_rate
        time_info <- sprintf(" (%.2f-%.2f s)", start_time, end_time)
      } else {
        time_info <- ""
      }
      
      showNotification(sprintf("Stance phase added: %d-%d%s", start_frame, end_frame, time_info))
    } else {
      showNotification("Start frame cannot be greater than end frame", type = "error")
    }
  })
  
  # 清除所有
  observeEvent(input$clear_all, {
    phase_data(data.frame(
      frame = integer(),
      phase = character(),
      stringsAsFactors = FALSE
    ))
    showNotification("All annotations cleared")
  })
  
  # 计算轨迹图的坐标轴范围
  trajectory_plot_ranges <- reactive({
    data <- plot_data()
    phase_df <- phase_data()
    
    # 合并相位信息
    if (nrow(phase_df) > 0) {
      data_with_phase <- merge(data, phase_df, by = "frame", all.x = TRUE)
      data_with_phase$phase[is.na(data_with_phase$phase)] <- "swing"
    } else {
      data_with_phase <- data
      data_with_phase$phase <- "swing"
    }
    
    # 根据绘制范围筛选数据
    plot_frames <- plot_range$start:plot_range$end
    data_to_plot <- data_with_phase[data_with_phase$frame %in% plot_frames, ]
    
    # 计算数据范围
    x_range_data <- range(data_to_plot$x_cm, na.rm = TRUE)
    y_range_data <- range(data_to_plot$y_cm, na.rm = TRUE)
    
    # 初始化x_range和y_range
    x_range <- x_range_data
    y_range <- y_range_data
    
    # 如果应用了手动设置，则使用手动设置
    if (manual_range$applied && !is.na(manual_range$xmin) && !is.na(manual_range$xmax) && 
        !is.na(manual_range$ymin) && !is.na(manual_range$ymax)) {
      # 使用手动设置的范围
      x_range <- c(manual_range$xmin, manual_range$xmax)
      y_range <- c(manual_range$ymin, manual_range$ymax)
      
      # 检查并保持视频长宽比
      if (aspect_ratio$applied) {
        # 计算当前手动范围的长宽比
        manual_width <- x_range[2] - x_range[1]
        manual_height <- y_range[2] - y_range[1]
        manual_aspect_ratio <- manual_width / manual_height
        
        # 如果手动范围的长宽比与视频长宽比不同，调整一个轴
        if (abs(manual_aspect_ratio - aspect_ratio$ratio) > 0.01) {
          # 根据视频长宽比调整宽度或高度
          if (manual_aspect_ratio > aspect_ratio$ratio) {
            # 当前范围比视频更宽，调整高度
            new_height <- manual_width / aspect_ratio$ratio
            y_center <- mean(y_range)
            y_range <- c(y_center - new_height/2, y_center + new_height/2)
          } else {
            # 当前范围比视频更高，调整宽度
            new_width <- manual_height * aspect_ratio$ratio
            x_center <- mean(x_range)
            x_range <- c(x_center - new_width/2, x_center + new_width/2)
          }
        }
      }
    } else {
      # 否则，使用数据范围，并根据视频长宽比调整
      # 计算数据中心的坐标
      x_center <- mean(x_range_data)
      y_center <- mean(y_range_data)
      
      # 计算当前数据的宽度和高度
      data_width <- x_range_data[2] - x_range_data[1]
      data_height <- y_range_data[2] - y_range_data[1]
      
      # 计算数据的长宽比
      data_aspect_ratio <- data_width / data_height
      
      # 根据视频长宽比调整
      if (aspect_ratio$applied) {
        if (aspect_ratio$ratio > data_aspect_ratio) {
          # 视频更宽，需要增加x轴范围
          new_width <- data_height * aspect_ratio$ratio
          x_range <- c(x_center - new_width/2, x_center + new_width/2)
          y_range <- y_range_data
        } else {
          # 视频更高，需要增加y轴范围
          new_height <- data_width / aspect_ratio$ratio
          x_range <- x_range_data
          y_range <- c(y_center - new_height/2, y_center + new_height/2)
        }
      }
    }
    
    return(list(xlim = x_range, ylim = y_range, data = data_to_plot))
  })
  
  # 绘制轨迹图（保持视频长宽比，移除身体部位标记和网格）
  output$trajectory_plot <- renderPlot({
    ranges <- trajectory_plot_ranges()
    data_to_plot <- ranges$data
    
    # 设置图形参数
    par(mar = c(5, 5, 4, 2) + 0.1, bg = "white")  # 设置背景为白色
    
    unit_label <- ifelse(calibration$applied, "cm", "pixels")
    
    # 创建空画布 - 移除网格
    plot(NA, 
         xlim = ranges$xlim,
         ylim = ranges$ylim,
         xlab = paste0("X coordinate (", unit_label, ")"), 
         ylab = paste0("Y coordinate (", unit_label, ")"),
         main = sprintf("Limb Trajectory (Frames %d-%d)", plot_range$start, plot_range$end),
         cex.lab = 1.2, cex.main = 1.3,
         asp = 1,  # 保持x和y轴比例一致
         frame.plot = TRUE,  # 只保留边框
         col.axis = "black",  # 坐标轴颜色
         col.lab = "black")   # 坐标标签颜色
    
    # 获取所有帧
    frames <- unique(data_to_plot$frame)
    
    # 绘制轨迹 - 使用更粗的线
    for(f in frames) {
      frame_data <- data_to_plot[data_to_plot$frame == f, ]
      
      if(nrow(frame_data) == 5) {
        frame_data <- frame_data[order(match(frame_data$part, c("hip", "knee", "ankle", "MTP", "toe"))), ]
        
        if(frame_data$phase[1] == "stance") {
          # stance相使用黑色，线宽2.0
          lines(frame_data$x_cm, frame_data$y_cm, col = rgb(0, 0, 0, 0.3), lwd = 2.0)
        } else {
          # swing相使用红色，线宽2.0
          lines(frame_data$x_cm, frame_data$y_cm, col = rgb(1, 0, 0, 0.3), lwd = 2.0)
        }
      }
    }
    
    # 添加图例（只保留相位信息，移除身体部位标记）
    legend("topright", 
           legend = c("Stance phase", "Swing phase"),
           col = c(rgb(0, 0, 0, 0.5), rgb(1, 0, 0, 0.5)),
           lwd = c(2, 2),
           lty = c(1, 1),
           cex = 0.8,
           bg = "white")
    
    # 显示长宽比信息和当前范围
    info_text <- sprintf("Aspect Ratio: %d:%d (%.2f:1)", aspect_ratio$width, aspect_ratio$height, aspect_ratio$ratio)
    if (manual_range$applied) {
      info_text <- paste(info_text, "\nManual Range Applied", sep = " | ")
    }
    mtext(info_text, side = 1, line = 4, cex = 0.8, col = "gray40")
  })
  
  # 绘制关节角度变化图 - 使用从0开始的时间
  output$joint_angles_plot <- renderPlot({
    angles_df <- joint_angles_data()
    
    if (nrow(angles_df) > 0) {
      # 设置图形参数
      par(mar = c(5, 5, 4, 2) + 0.1, bg = "white")
      
      # 获取Stance相的范围
      stance_ranges <- list()
      phase_df <- phase_data()
      
      if (nrow(phase_df) > 0) {
        stance_frames <- phase_df$frame[phase_df$phase == "stance"]
        stance_frames <- stance_frames[stance_frames >= plot_range$start & stance_frames <= plot_range$end]
        
        if (length(stance_frames) > 0) {
          stance_frames <- sort(stance_frames)
          diffs <- diff(stance_frames)
          breaks <- which(diffs > 1)
          
          if (length(breaks) == 0) {
            stance_ranges[[1]] <- range(stance_frames)
          } else {
            start_idx <- c(1, breaks + 1)
            end_idx <- c(breaks, length(stance_frames))
            
            for (i in 1:length(start_idx)) {
              stance_ranges[[i]] <- range(stance_frames[start_idx[i]:end_idx[i]])
            }
          }
        }
      }
      
      # 创建多图布局
      layout(matrix(c(1, 2, 3), nrow = 3, byrow = TRUE))
      
      # 使用从起始帧开始的时间
      x_values <- angles_df$time_from_start
      x_label <- "Time from Start (s)"
      
      # 计算总时间
      total_time <- max(x_values, na.rm = TRUE)
      
      # 1. Knee角度图
      plot(x_values, angles_df$knee_angle, type = "n",
           xlab = x_label, ylab = "Angle (°)",
           main = "Knee Joint Angle",
           ylim = c(0, 180),
           xlim = c(0, total_time),
           bg = "white")
      
      # 添加Stance相背景 - 使用重新计算的时间
      for (range in stance_ranges) {
        # 计算起始帧和结束帧从起始帧开始的时间
        if(calibration$applied) {
          frame_rate <- calibration$frame_rate
        } else {
          frame_rate <- 30
        }
        
        # 计算起始帧和结束帧的时间（从起始帧开始）
        range_start_time <- (range[1] - plot_range$start) / frame_rate
        range_end_time <- (range[2] - plot_range$start + 1) / frame_rate  # +1是因为需要包含结束帧
        
        rect(range_start_time, 0, range_end_time, 180, 
             col = rgb(0.9, 0.9, 0.9, 0.5), border = NA)
      }
      
      lines(x_values, angles_df$knee_angle, col = "blue", lwd = 2)
      
      # 2. Ankle角度图
      plot(x_values, angles_df$ankle_angle, type = "n",
           xlab = x_label, ylab = "Angle (°)",
           main = "Ankle Joint Angle",
           ylim = c(0, 180),
           xlim = c(0, total_time),
           bg = "white")
      
      # 添加Stance相背景
      for (range in stance_ranges) {
        if(calibration$applied) {
          frame_rate <- calibration$frame_rate
        } else {
          frame_rate <- 30
        }
        
        range_start_time <- (range[1] - plot_range$start) / frame_rate
        range_end_time <- (range[2] - plot_range$start + 1) / frame_rate
        
        rect(range_start_time, 0, range_end_time, 180, 
             col = rgb(0.9, 0.9, 0.9, 0.5), border = NA)
      }
      
      lines(x_values, angles_df$ankle_angle, col = "green", lwd = 2)
      
      # 3. MTP角度图
      plot(x_values, angles_df$MTP_angle, type = "n",
           xlab = x_label, ylab = "Angle (°)",
           main = "MTP Joint Angle",
           ylim = c(0, 180),
           xlim = c(0, total_time),
           bg = "white")
      
      # 添加Stance相背景
      for (range in stance_ranges) {
        if(calibration$applied) {
          frame_rate <- calibration$frame_rate
        } else {
          frame_rate <- 30
        }
        
        range_start_time <- (range[1] - plot_range$start) / frame_rate
        range_end_time <- (range[2] - plot_range$start + 1) / frame_rate
        
        rect(range_start_time, 0, range_end_time, 180, 
             col = rgb(0.9, 0.9, 0.9, 0.5), border = NA)
      }
      
      lines(x_values, angles_df$MTP_angle, col = "red", lwd = 2)
      
      # 重置布局
      layout(1)
      
      # 添加图例说明
      legend_text <- "Gray background indicates stance phase"
      mtext(legend_text, side = 1, line = 4, cex = 0.8, col = "gray40")
    } else {
      plot(0, 0, type = "n", axes = FALSE, xlab = "", ylab = "", bg = "white")
      text(0, 0, "No joint angle data available", cex = 1.5)
    }
  })
  
  # 运动统计（基于Hip关节）
  output$movement_statistics <- renderDT({
    data <- plot_data()
    
    # 筛选在绘制范围内的数据
    data <- data[data$frame %in% plot_range$start:plot_range$end, ]
    
    if (nrow(data) > 0) {
      # 获取hip数据
      hip_data <- data[data$part == "hip", ]
      
      # 确保数据按帧排序
      hip_data <- hip_data[order(hip_data$frame), ]
      
      if (nrow(hip_data) > 1) {
        # 计算hip在选定时间段内的前进距离（水平位移）
        start_x <- hip_data$x_cm[1]  # 起始帧的x坐标
        end_x <- hip_data$x_cm[nrow(hip_data)]  # 结束帧的x坐标
        forward_distance <- end_x - start_x  # 水平前进距离（cm），正值为向前，负值为向后
        
        # 计算时间差（使用从0开始的时间）
        start_time <- 0  # 起始帧的时间为0
        end_time <- (plot_range$end - plot_range$start) / ifelse(calibration$applied, calibration$frame_rate, 30)
        time_duration <- end_time - start_time
        
        # 计算前进速度
        forward_velocity <- ifelse(time_duration > 0, forward_distance / time_duration, 0)
        
        # 计算垂直位移
        start_y <- hip_data$y_cm[1]
        end_y <- hip_data$y_cm[nrow(hip_data)]
        vertical_displacement <- end_y - start_y  # 正值表示向上移动
        
        # 计算总位移（直线距离）
        total_displacement <- sqrt((end_x - start_x)^2 + (end_y - start_y)^2)
        
        # 计算水平运动范围
        horizontal_range <- max(hip_data$x_cm, na.rm = TRUE) - min(hip_data$x_cm, na.rm = TRUE)
        
        # 计算垂直运动范围
        vertical_range <- max(hip_data$y_cm, na.rm = TRUE) - min(hip_data$y_cm, na.rm = TRUE)
        
        # 创建统计表
        stats_df <- data.frame(
          Parameter = c(
            "Start X (cm)", 
            "End X (cm)", 
            "Horizontal Displacement (cm)",
            "Time Duration (s)", 
            "Forward Velocity (cm/s)",
            "Start Y (cm)",
            "End Y (cm)",
            "Vertical Displacement (cm)",
            "Total Displacement (cm)",
            "Horizontal Range (cm)",
            "Vertical Range (cm)",
            "Direction of Movement"
          ),
          Value = c(
            round(start_x, 3),
            round(end_x, 3),
            round(forward_distance, 3),
            round(time_duration, 3),
            round(forward_velocity, 3),
            round(start_y, 3),
            round(end_y, 3),
            round(vertical_displacement, 3),
            round(total_displacement, 3),
            round(horizontal_range, 3),
            round(vertical_range, 3),
            ifelse(abs(forward_distance) < 0.001, "No horizontal movement",
                   ifelse(forward_distance > 0, "Forward", "Backward"))
          )
        )
        
        datatable(stats_df, 
                  options = list(
                    pageLength = 12,
                    searching = FALSE,
                    lengthChange = FALSE,
                    info = FALSE
                  ),
                  rownames = FALSE,
                  caption = "Movement statistics based on hip joint during selected time range") %>%
          formatStyle('Parameter', fontWeight = 'bold')
      }
    }
  })
  
  # 身体部位水平运动统计
  output$horizontal_movement_statistics <- renderDT({
    data <- plot_data()
    
    # 筛选在绘制范围内的数据
    data <- data[data$frame %in% plot_range$start:plot_range$end, ]
    
    if (nrow(data) > 0) {
      # 获取所有身体部位
      body_parts <- c("hip", "knee", "ankle", "MTP", "toe")
      
      # 计算每个身体部位的水平运动统计
      stats_list <- list()
      
      for (part in body_parts) {
        part_data <- data[data$part == part, ]
        
        if (nrow(part_data) > 1) {
          # 确保数据按帧排序
          part_data <- part_data[order(part_data$frame), ]
          
          # 计算起始和结束位置
          start_x <- part_data$x_cm[1]
          end_x <- part_data$x_cm[nrow(part_data)]
          horizontal_displacement <- end_x - start_x
          
          # 计算时间（从0开始）
          start_time <- 0
          end_time <- (plot_range$end - plot_range$start) / ifelse(calibration$applied, calibration$frame_rate, 30)
          time_duration <- end_time - start_time
          
          # 计算平均水平速度
          avg_horizontal_velocity <- ifelse(time_duration > 0, horizontal_displacement / time_duration, 0)
          
          # 计算水平运动范围
          horizontal_range <- max(part_data$x_cm, na.rm = TRUE) - min(part_data$x_cm, na.rm = TRUE)
          
          # 计算平均水平位置
          avg_horizontal_position <- mean(part_data$x_cm, na.rm = TRUE)
          
          # 计算水平位置标准差
          sd_horizontal_position <- sd(part_data$x_cm, na.rm = TRUE)
          
          # 计算起始和结束垂直位置
          start_y <- part_data$y_cm[1]
          end_y <- part_data$y_cm[nrow(part_data)]
          vertical_displacement <- end_y - start_y
          
          # 计算垂直运动范围
          vertical_range <- max(part_data$y_cm, na.rm = TRUE) - min(part_data$y_cm, na.rm = TRUE)
          
          # 添加到统计列表
          stats_list[[part]] <- data.frame(
            BodyPart = part,
            Start_X_cm = round(start_x, 3),
            End_X_cm = round(end_x, 3),
            Horizontal_Displacement_cm = round(horizontal_displacement, 3),
            Time_Duration_s = round(time_duration, 3),
            Avg_Horizontal_Velocity_cm_s = round(avg_horizontal_velocity, 3),
            Horizontal_Range_cm = round(horizontal_range, 3),
            Avg_Horizontal_Position_cm = round(avg_horizontal_position, 3),
            SD_Horizontal_Position_cm = round(sd_horizontal_position, 3),
            Start_Y_cm = round(start_y, 3),
            End_Y_cm = round(end_y, 3),
            Vertical_Displacement_cm = round(vertical_displacement, 3),
            Vertical_Range_cm = round(vertical_range, 3),
            Direction = ifelse(abs(horizontal_displacement) < 0.001, "Static",
                               ifelse(horizontal_displacement > 0, "Forward", "Backward"))
          )
        }
      }
      
      if (length(stats_list) > 0) {
        # 合并所有部位的统计
        stats_df <- do.call(rbind, stats_list)
        
        datatable(stats_df, 
                  options = list(
                    pageLength = 5,
                    searching = FALSE,
                    lengthChange = FALSE,
                    info = FALSE,
                    scrollX = TRUE
                  ),
                  rownames = FALSE,
                  caption = "Horizontal movement statistics for all body parts during selected time range") %>%
          formatStyle('BodyPart', fontWeight = 'bold')
      }
    }
  })
  
  # 关节角度统计
  output$angle_statistics <- renderDT({
    angles_df <- joint_angles_data()
    
    if (nrow(angles_df) > 0) {
      stats_df <- data.frame(
        Joint = c("Knee", "Ankle", "MTP"),
        Min = c(min(angles_df$knee_angle, na.rm = TRUE),
                min(angles_df$ankle_angle, na.rm = TRUE),
                min(angles_df$MTP_angle, na.rm = TRUE)),
        Max = c(max(angles_df$knee_angle, na.rm = TRUE),
                max(angles_df$ankle_angle, na.rm = TRUE),
                max(angles_df$MTP_angle, na.rm = TRUE)),
        Mean = c(mean(angles_df$knee_angle, na.rm = TRUE),
                 mean(angles_df$ankle_angle, na.rm = TRUE),
                 mean(angles_df$MTP_angle, na.rm = TRUE)),
        SD = c(sd(angles_df$knee_angle, na.rm = TRUE),
               sd(angles_df$ankle_angle, na.rm = TRUE),
               sd(angles_df$MTP_angle, na.rm = TRUE))
      )
      
      datatable(stats_df, 
                options = list(
                  pageLength = 5,
                  searching = FALSE,
                  lengthChange = FALSE,
                  info = FALSE
                ),
                rownames = FALSE,
                caption = "Joint angle statistics for the selected range") %>%
        formatRound(columns = c('Min', 'Max', 'Mean', 'SD'), digits = 2)
    }
  })
  
  # 身体部位空间位置统计
  output$spatial_statistics <- renderDT({
    data <- plot_data()
    
    # 筛选在绘制范围内的数据
    data <- data[data$frame %in% plot_range$start:plot_range$end, ]
    
    if (nrow(data) > 0) {
      # 计算每个身体部位的原始高度统计
      hip_heights <- data$y_cm[data$part == "hip"]
      knee_heights <- data$y_cm[data$part == "knee"]
      ankle_heights <- data$y_cm[data$part == "ankle"]
      mtp_heights <- data$y_cm[data$part == "MTP"]
      toe_heights <- data$y_cm[data$part == "toe"]
      
      # 计算所有身体部位的最低点（地面高度）
      all_heights <- c(hip_heights, knee_heights, ankle_heights, mtp_heights, toe_heights)
      ground_height <- min(all_heights, na.rm = TRUE)
      
      # 归一化到地面为零点
      hip_norm <- hip_heights - ground_height
      knee_norm <- knee_heights - ground_height
      ankle_norm <- ankle_heights - ground_height
      mtp_norm <- mtp_heights - ground_height
      toe_norm <- toe_heights - ground_height
      
      # 创建统计表
      stats_df <- data.frame(
        BodyPart = c("Hip", "Knee", "Ankle", "MTP", "Toe"),
        MaxHeight_cm = c(
          max(hip_norm, na.rm = TRUE),
          max(knee_norm, na.rm = TRUE),
          max(ankle_norm, na.rm = TRUE),
          max(mtp_norm, na.rm = TRUE),
          max(toe_norm, na.rm = TRUE)
        ),
        MinHeight_cm = c(
          min(hip_norm, na.rm = TRUE),
          min(knee_norm, na.rm = TRUE),
          min(ankle_norm, na.rm = TRUE),
          min(mtp_norm, na.rm = TRUE),
          min(toe_norm, na.rm = TRUE)
        ),
        MeanHeight_cm = c(
          mean(hip_norm, na.rm = TRUE),
          mean(knee_norm, na.rm = TRUE),
          mean(ankle_norm, na.rm = TRUE),
          mean(mtp_norm, na.rm = TRUE),
          mean(toe_norm, na.rm = TRUE)
        ),
        VerticalRange_cm = c(
          max(hip_norm, na.rm = TRUE) - min(hip_norm, na.rm = TRUE),
          max(knee_norm, na.rm = TRUE) - min(knee_norm, na.rm = TRUE),
          max(ankle_norm, na.rm = TRUE) - min(ankle_norm, na.rm = TRUE),
          max(mtp_norm, na.rm = TRUE) - min(mtp_norm, na.rm = TRUE),
          max(toe_norm, na.rm = TRUE) - min(toe_norm, na.rm = TRUE)
        )
      )
      
      datatable(stats_df, 
                options = list(
                  pageLength = 5,
                  searching = FALSE,
                  lengthChange = FALSE,
                  info = FALSE
                ),
                rownames = FALSE,
                caption = "Note: Height values are normalized to ground level (ground height = 0 cm). Values represent height above ground.") %>%
        formatRound(columns = c('MaxHeight_cm', 'MinHeight_cm', 'MeanHeight_cm', 'VerticalRange_cm'), digits = 2)
    }
  })
  
  # 相位统计
  output$phase_statistics <- renderDT({
    phase_df <- phase_data()
    angles_df <- joint_angles_data()
    
    if (nrow(angles_df) > 0) {
      # 获取帧率
      fps <- if(calibration$applied) calibration$frame_rate else 30
      
      # 首先，创建一个包含所有绘制范围内帧的数据框
      frame_range <- plot_range$start:plot_range$end
      all_frames_df <- data.frame(
        frame = frame_range,
        time_sec = (frame_range - plot_range$start) / fps,  # 从0开始的时间
        stringsAsFactors = FALSE
      )
      
      # 合并相位信息
      if (nrow(phase_df) > 0) {
        # 只保留在绘制范围内的相位标注
        phase_in_range <- phase_df[phase_df$frame %in% frame_range, ]
        
        if (nrow(phase_in_range) > 0) {
          # 合并相位数据
          all_frames_df <- merge(all_frames_df, phase_in_range, by = "frame", all.x = TRUE)
          all_frames_df$phase[is.na(all_frames_df$phase)] <- "swing"
        } else {
          all_frames_df$phase <- "swing"
        }
      } else {
        all_frames_df$phase <- "swing"
      }
      
      # 计算各相位的统计
      stance_df <- all_frames_df[all_frames_df$phase == "stance", ]
      swing_df <- all_frames_df[all_frames_df$phase == "swing", ]
      
      # 计算时间（从0开始）
      stance_time <- nrow(stance_df) / fps
      swing_time <- nrow(swing_df) / fps
      total_time <- nrow(all_frames_df) / fps
      
      # 计算每个相位区间
      # 对于Stance相
      stance_ranges <- list()
      stance_avg_duration <- 0
      
      if (nrow(stance_df) > 0) {
        stance_frames <- sort(stance_df$frame)
        if (length(stance_frames) > 1) {
          diffs <- diff(stance_frames)
          breaks <- which(diffs > 1)
          
          if (length(breaks) == 0) {
            stance_ranges[[1]] <- stance_frames
          } else {
            start_idx <- c(1, breaks + 1)
            end_idx <- c(breaks, length(stance_frames))
            
            for (i in 1:length(start_idx)) {
              stance_ranges[[i]] <- stance_frames[start_idx[i]:end_idx[i]]
            }
          }
        } else if (length(stance_frames) == 1) {
          stance_ranges[[1]] <- stance_frames
        }
        
        # 计算Stance相平均持续时间
        if (length(stance_ranges) > 0) {
          durations <- sapply(stance_ranges, function(x) length(x) / fps)
          stance_avg_duration <- mean(durations)
        }
      }
      
      # 对于Swing相
      swing_ranges <- list()
      swing_avg_duration <- 0
      
      if (nrow(swing_df) > 0) {
        swing_frames <- sort(swing_df$frame)
        if (length(swing_frames) > 1) {
          diffs <- diff(swing_frames)
          breaks <- which(diffs > 1)
          
          if (length(breaks) == 0) {
            swing_ranges[[1]] <- swing_frames
          } else {
            start_idx <- c(1, breaks + 1)
            end_idx <- c(breaks, length(swing_frames))
            
            for (i in 1:length(start_idx)) {
              swing_ranges[[i]] <- swing_frames[start_idx[i]:end_idx[i]]
            }
          }
        } else if (length(swing_frames) == 1) {
          swing_ranges[[1]] <- swing_frames
        }
        
        # 计算Swing相平均持续时间
        if (length(swing_ranges) > 0) {
          durations <- sapply(swing_ranges, function(x) length(x) / fps)
          swing_avg_duration <- mean(durations)
        }
      }
      
      # 创建统计表
      stats_df <- data.frame(
        Phase = c("Stance", "Swing", "Total"),
        Frames = c(nrow(stance_df), nrow(swing_df), nrow(all_frames_df)),
        Duration = c(
          round(stance_time, 3),
          round(swing_time, 3),
          round(total_time, 3)
        ),
        AvgDuration_s = c(
          round(stance_avg_duration, 3),
          round(swing_avg_duration, 3),
          NA
        ),
        Percentage = c(
          round(nrow(stance_df)/nrow(all_frames_df)*100, 1),
          round(nrow(swing_df)/nrow(all_frames_df)*100, 1),
          100
        )
      )
      
      datatable(stats_df, 
                options = list(
                  pageLength = 5,
                  searching = FALSE,
                  lengthChange = FALSE,
                  info = FALSE
                ),
                rownames = FALSE,
                caption = "Phase statistics for the selected range (time from start)") %>%
        formatRound(columns = c(3:5), digits = 3)
    }
  })
  
  # Stance相角度统计
  output$stance_angle_statistics <- renderDT({
    angles_df <- joint_angles_data()
    
    if (nrow(angles_df) > 0) {
      stance_df <- angles_df[angles_df$phase == "stance", ]
      
      if (nrow(stance_df) > 0) {
        stats_df <- data.frame(
          Joint = c("Knee", "Ankle", "MTP"),
          Min = c(min(stance_df$knee_angle, na.rm = TRUE),
                  min(stance_df$ankle_angle, na.rm = TRUE),
                  min(stance_df$MTP_angle, na.rm = TRUE)),
          Max = c(max(stance_df$knee_angle, na.rm = TRUE),
                  max(stance_df$ankle_angle, na.rm = TRUE),
                  max(stance_df$MTP_angle, na.rm = TRUE)),
          Mean = c(mean(stance_df$knee_angle, na.rm = TRUE),
                   mean(stance_df$ankle_angle, na.rm = TRUE),
                   mean(stance_df$MTP_angle, na.rm = TRUE)),
          SD = c(sd(stance_df$knee_angle, na.rm = TRUE),
                 sd(stance_df$ankle_angle, na.rm = TRUE),
                 sd(stance_df$MTP_angle, na.rm = TRUE))
        )
        
        datatable(stats_df, 
                  options = list(
                    pageLength = 5,
                    searching = FALSE,
                    lengthChange = FALSE,
                    info = FALSE
                  ),
                  rownames = FALSE,
                  caption = "Joint angle statistics during stance phase") %>%
          formatRound(columns = c('Min', 'Max', 'Mean', 'SD'), digits = 2)
      }
    }
  })
  
  # Swing相角度统计
  output$swing_angle_statistics <- renderDT({
    angles_df <- joint_angles_data()
    
    if (nrow(angles_df) > 0) {
      swing_df <- angles_df[angles_df$phase == "swing", ]
      
      if (nrow(swing_df) > 0) {
        stats_df <- data.frame(
          Joint = c("Knee", "Ankle", "MTP"),
          Min = c(min(swing_df$knee_angle, na.rm = TRUE),
                  min(swing_df$ankle_angle, na.rm = TRUE),
                  min(swing_df$MTP_angle, na.rm = TRUE)),
          Max = c(max(swing_df$knee_angle, na.rm = TRUE),
                  max(swing_df$ankle_angle, na.rm = TRUE),
                  max(swing_df$MTP_angle, na.rm = TRUE)),
          Mean = c(mean(swing_df$knee_angle, na.rm = TRUE),
                   mean(swing_df$ankle_angle, na.rm = TRUE),
                   mean(swing_df$MTP_angle, na.rm = TRUE)),
          SD = c(sd(swing_df$knee_angle, na.rm = TRUE),
                 sd(swing_df$ankle_angle, na.rm = TRUE),
                 sd(swing_df$MTP_angle, na.rm = TRUE))
        )
        
        datatable(stats_df, 
                  options = list(
                    pageLength = 5,
                    searching = FALSE,
                    lengthChange = FALSE,
                    info = FALSE
                  ),
                  rownames = FALSE,
                  caption = "Joint angle statistics during swing phase") %>%
          formatRound(columns = c('Min', 'Max', 'Mean', 'SD'), digits = 2)
      }
    }
  })
  
  # 保存为PDF
  output$save_pdf <- downloadHandler(
    filename = function() {
      sprintf("rat_gait_analysis_%d_%d.pdf", plot_range$start, plot_range$end)
    },
    content = function(file) {
      pdf(file, width = 10, height = 12)
      
      # 第一页：轨迹图
      data <- plot_data()
      phase_df <- phase_data()
      
      # 合并相位信息
      if (nrow(phase_df) > 0) {
        data_with_phase <- merge(data, phase_df, by = "frame", all.x = TRUE)
        data_with_phase$phase[is.na(data_with_phase$phase)] <- "swing"
      } else {
        data_with_phase <- data
        data_with_phase$phase <- "swing"
      }
      
      # 根据绘制范围筛选数据
      plot_frames <- plot_range$start:plot_range$end
      data_to_plot <- data_with_phase[data_with_phase$frame %in% plot_frames, ]
      
      # 计算数据范围
      x_range_data <- range(data_to_plot$x_cm, na.rm = TRUE)
      y_range_data <- range(data_to_plot$y_cm, na.rm = TRUE)
      
      # 初始化x_range和y_range
      x_range <- x_range_data
      y_range <- y_range_data
      
      # 如果应用了手动设置，则使用手动设置
      if (manual_range$applied && !is.na(manual_range$xmin) && !is.na(manual_range$xmax) && 
          !is.na(manual_range$ymin) && !is.na(manual_range$ymax)) {
        # 使用手动设置的范围
        x_range <- c(manual_range$xmin, manual_range$xmax)
        y_range <- c(manual_range$ymin, manual_range$ymax)
        
        # 检查并保持视频长宽比
        if (aspect_ratio$applied) {
          # 计算当前手动范围的长宽比
          manual_width <- x_range[2] - x_range[1]
          manual_height <- y_range[2] - y_range[1]
          manual_aspect_ratio <- manual_width / manual_height
          
          # 如果手动范围的长宽比与视频长宽比不同，调整一个轴
          if (abs(manual_aspect_ratio - aspect_ratio$ratio) > 0.01) {
            # 根据视频长宽比调整宽度或高度
            if (manual_aspect_ratio > aspect_ratio$ratio) {
              # 当前范围比视频更宽，调整高度
              new_height <- manual_width / aspect_ratio$ratio
              y_center <- mean(y_range)
              y_range <- c(y_center - new_height/2, y_center + new_height/2)
            } else {
              # 当前范围比视频更高，调整宽度
              new_width <- manual_height * aspect_ratio$ratio
              x_center <- mean(x_range)
              x_range <- c(x_center - new_width/2, x_center + new_width/2)
            }
          }
        }
      } else {
        # 否则，使用数据范围，并根据视频长宽比调整
        # 计算数据中心的坐标
        x_center <- mean(x_range_data)
        y_center <- mean(y_range_data)
        
        # 计算当前数据的宽度和高度
        data_width <- x_range_data[2] - x_range_data[1]
        data_height <- y_range_data[2] - y_range_data[1]
        
        # 计算数据的长宽比
        data_aspect_ratio <- data_width / data_height
        
        # 根据视频长宽比调整
        if (aspect_ratio$applied) {
          if (aspect_ratio$ratio > data_aspect_ratio) {
            # 视频更宽，需要增加x轴范围
            new_width <- data_height * aspect_ratio$ratio
            x_range <- c(x_center - new_width/2, x_center + new_width/2)
            y_range <- y_range_data
          } else {
            # 视频更高，需要增加y轴范围
            new_height <- data_width / aspect_ratio$ratio
            x_range <- x_range_data
            y_range <- c(y_center - new_height/2, y_center + new_height/2)
          }
        }
      }
      
      # 设置图形参数
      par(mar = c(5, 5, 4, 2) + 0.1, bg = "white")
      
      unit_label <- ifelse(calibration$applied, "cm", "pixels")
      
      # 绘制轨迹图 - 移除网格
      plot(NA, 
           xlim = x_range,
           ylim = y_range,
           xlab = paste0("X coordinate (", unit_label, ")"), 
           ylab = paste0("Y coordinate (", unit_label, ")"),
           main = sprintf("Rat Hindlimb Trajectory (Frames %d-%d)", plot_range$start, plot_range$end),
           cex.lab = 1.2, cex.main = 1.3,
           asp = 1,
           frame.plot = TRUE,
           col.axis = "black",
           col.lab = "black")
      
      frames <- unique(data_to_plot$frame)
      
      for(f in frames) {
        frame_data <- data_to_plot[data_to_plot$frame == f, ]
        
        if(nrow(frame_data) == 5) {
          frame_data <- frame_data[order(match(frame_data$part, c("hip", "knee", "ankle", "MTP", "toe"))), ]
          
          if(frame_data$phase[1] == "stance") {
            lines(frame_data$x_cm, frame_data$y_cm, col = rgb(0, 0, 0, 0.3), lwd = 2.0)
          } else {
            lines(frame_data$x_cm, frame_data$y_cm, col = rgb(1, 0, 0, 0.3), lwd = 2.0)
          }
        }
      }
      
      # 添加图例（只保留相位信息）
      legend("topright", 
             legend = c("Stance phase", "Swing phase"),
             col = c(rgb(0, 0, 0, 0.5), rgb(1, 0, 0, 0.5)),
             lwd = c(2, 2),
             lty = c(1, 1),
             cex = 0.8,
             bg = "white")
      
      # 显示长宽比信息
      if (aspect_ratio$applied) {
        mtext(sprintf("Aspect Ratio: %d:%d (%.2f:1)", aspect_ratio$width, aspect_ratio$height, aspect_ratio$ratio),
              side = 1, line = 4, cex = 0.8, col = "gray40")
      }
      
      # 第二页：关节角度图
      angles_df <- joint_angles_data()
      
      if (nrow(angles_df) > 0) {
        # 创建多图布局
        layout(matrix(c(1, 2, 3), nrow = 3, byrow = TRUE))
        
        # 设置边距
        par(mar = c(5, 5, 4, 2) + 0.1, bg = "white")
        
        # 使用从起始帧开始的时间
        x_values <- angles_df$time_from_start
        x_label <- "Time from Start (s)"
        
        # 计算总时间
        total_time <- max(x_values, na.rm = TRUE)
        
        # 获取Stance相的范围
        stance_ranges <- list()
        if (nrow(phase_df) > 0) {
          stance_frames <- phase_df$frame[phase_df$phase == "stance"]
          stance_frames <- stance_frames[stance_frames >= plot_range$start & stance_frames <= plot_range$end]
          
          if (length(stance_frames) > 0) {
            stance_frames <- sort(stance_frames)
            diffs <- diff(stance_frames)
            breaks <- which(diffs > 1)
            
            if (length(breaks) == 0) {
              stance_ranges[[1]] <- range(stance_frames)
            } else {
              start_idx <- c(1, breaks + 1)
              end_idx <- c(breaks, length(stance_frames))
              
              for (i in 1:length(start_idx)) {
                stance_ranges[[i]] <- range(stance_frames[start_idx[i]:end_idx[i]])
              }
            }
          }
        }
        
        # 1. Knee角度图
        plot(x_values, angles_df$knee_angle, type = "n",
             xlab = x_label, ylab = "Angle (°)",
             main = "Knee Joint Angle",
             ylim = c(0, 180),
             xlim = c(0, total_time),
             bg = "white")
        
        # 添加Stance相背景 - 使用重新计算的时间
        for (range in stance_ranges) {
          # 计算起始帧和结束帧从起始帧开始的时间
          if(calibration$applied) {
            frame_rate <- calibration$frame_rate
          } else {
            frame_rate <- 30
          }
          
          # 计算起始帧和结束帧的时间（从起始帧开始）
          range_start_time <- (range[1] - plot_range$start) / frame_rate
          range_end_time <- (range[2] - plot_range$start + 1) / frame_rate  # +1是因为需要包含结束帧
          
          rect(range_start_time, 0, range_end_time, 180, 
               col = rgb(0.9, 0.9, 0.9, 0.5), border = NA)
        }
        
        lines(x_values, angles_df$knee_angle, col = "blue", lwd = 2)
        
        # 2. Ankle角度图
        plot(x_values, angles_df$ankle_angle, type = "n",
             xlab = x_label, ylab = "Angle (°)",
             main = "Ankle Joint Angle",
             ylim = c(0, 180),
             xlim = c(0, total_time),
             bg = "white")
        
        # 添加Stance相背景
        for (range in stance_ranges) {
          if(calibration$applied) {
            frame_rate <- calibration$frame_rate
          } else {
            frame_rate <- 30
          }
          
          range_start_time <- (range[1] - plot_range$start) / frame_rate
          range_end_time <- (range[2] - plot_range$start + 1) / frame_rate
          
          rect(range_start_time, 0, range_end_time, 180, 
               col = rgb(0.9, 0.9, 0.9, 0.5), border = NA)
        }
        
        lines(x_values, angles_df$ankle_angle, col = "green", lwd = 2)
        
        # 3. MTP角度图
        plot(x_values, angles_df$MTP_angle, type = "n",
             xlab = x_label, ylab = "Angle (°)",
             main = "MTP Joint Angle",
             ylim = c(0, 180),
             xlim = c(0, total_time),
             bg = "white")
        
        # 添加Stance相背景
        for (range in stance_ranges) {
          if(calibration$applied) {
            frame_rate <- calibration$frame_rate
          } else {
            frame_rate <- 30
          }
          
          range_start_time <- (range[1] - plot_range$start) / frame_rate
          range_end_time <- (range[2] - plot_range$start + 1) / frame_rate
          
          rect(range_start_time, 0, range_end_time, 180, 
               col = rgb(0.9, 0.9, 0.9, 0.5), border = NA)
        }
        
        lines(x_values, angles_df$MTP_angle, col = "red", lwd = 2)
        
        # 重置布局
        layout(1)
        
        # 添加图例说明
        legend_text <- "Gray background indicates stance phase"
        mtext(legend_text, side = 1, line = 4, cex = 0.8, col = "gray40")
      }
      
      dev.off()
      
      # 显示保存成功消息
      showNotification(sprintf("PDF saved: %s", basename(file)))
    }
  )
  
  # 导出CSV数据
  output$save_csv <- downloadHandler(
    filename = function() {
      sprintf("joint_angle_data_%d_%d.csv", plot_range$start, plot_range$end)
    },
    content = function(file) {
      angles_df <- joint_angles_data()
      
      if (nrow(angles_df) > 0) {
        # 添加校准信息作为注释
        calibration_info <- data.frame(
          Parameter = c("Pixels_per_cm", "Frame_rate_fps", "Start_frame", "End_frame", 
                        "Video_width", "Video_height", "Aspect_ratio", "Manual_axis_range_applied",
                        "X_min", "X_max", "Y_min", "Y_max"),
          Value = c(
            ifelse(calibration$applied, calibration$pixels_per_cm, "Not calibrated"),
            ifelse(calibration$applied, calibration$frame_rate, 30),
            plot_range$start,
            plot_range$end,
            ifelse(aspect_ratio$applied, aspect_ratio$width, "Not set"),
            ifelse(aspect_ratio$applied, aspect_ratio$height, "Not set"),
            ifelse(aspect_ratio$applied, round(aspect_ratio$ratio, 3), "Not set"),
            ifelse(manual_range$applied, "Yes", "No"),
            ifelse(manual_range$applied, manual_range$xmin, "Auto"),
            ifelse(manual_range$applied, manual_range$xmax, "Auto"),
            ifelse(manual_range$applied, manual_range$ymin, "Auto"),
            ifelse(manual_range$applied, manual_range$ymax, "Auto")
          )
        )
        
        # 创建注释行
        comment_lines <- paste0("# ", calibration_info$Parameter, ": ", calibration_info$Value)
        
        # 写入注释和数据
        writeLines(comment_lines, file)
        write.csv(angles_df, file, row.names = FALSE, append = TRUE)
      }
    }
  )
  
  # ====== 导出统计信息（CSV格式）- 修改版 ======
  output$export_stats <- downloadHandler(
    filename = function() {
      sprintf("statistics_%d_%d.zip", plot_range$start, plot_range$end)
    },
    content = function(file) {
      # 创建独立临时目录（避免tempdir()残留文件冲突）
      temp_dir <- tempfile()
      dir.create(temp_dir)
      
      # 1. 运动统计（Hip关节）
      movement_stats_file <- file.path(temp_dir, "hip_movement_statistics.csv")
      data <- plot_data()
      data <- data[data$frame %in% plot_range$start:plot_range$end, ]
      
      if (nrow(data) > 0) {
        hip_data <- data[data$part == "hip", ]
        hip_data <- hip_data[order(hip_data$frame), ]
        
        if (nrow(hip_data) > 1) {
          start_x <- hip_data$x_cm[1]
          end_x <- hip_data$x_cm[nrow(hip_data)]
          forward_distance <- end_x - start_x
          
          start_time <- 0
          end_time <- (plot_range$end - plot_range$start) / ifelse(calibration$applied, calibration$frame_rate, 30)
          time_duration <- end_time - start_time
          forward_velocity <- ifelse(time_duration > 0, forward_distance / time_duration, 0)
          
          start_y <- hip_data$y_cm[1]
          end_y <- hip_data$y_cm[nrow(hip_data)]
          vertical_displacement <- end_y - start_y
          total_displacement <- sqrt((end_x - start_x)^2 + (end_y - start_y)^2)
          
          horizontal_range <- max(hip_data$x_cm, na.rm = TRUE) - min(hip_data$x_cm, na.rm = TRUE)
          vertical_range <- max(hip_data$y_cm, na.rm = TRUE) - min(hip_data$y_cm, na.rm = TRUE)
          
          movement_stats <- data.frame(
            Parameter = c(
              "Start X (cm)", 
              "End X (cm)", 
              "Horizontal Displacement (cm)",
              "Time Duration (s)", 
              "Forward Velocity (cm/s)",
              "Start Y (cm)",
              "End Y (cm)",
              "Vertical Displacement (cm)",
              "Total Displacement (cm)",
              "Horizontal Range (cm)",
              "Vertical Range (cm)",
              "Direction of Movement"
            ),
            Value = c(
              round(start_x, 3),
              round(end_x, 3),
              round(forward_distance, 3),
              round(time_duration, 3),
              round(forward_velocity, 3),
              round(start_y, 3),
              round(end_y, 3),
              round(vertical_displacement, 3),
              round(total_displacement, 3),
              round(horizontal_range, 3),
              round(vertical_range, 3),
              ifelse(abs(forward_distance) < 0.001, "No horizontal movement",
                     ifelse(forward_distance > 0, "Forward", "Backward"))
            )
          )
          
          write.csv(movement_stats, movement_stats_file, row.names = FALSE)
        }
      }
      
      # 2. 身体部位水平运动统计
      horizontal_stats_file <- file.path(temp_dir, "body_part_horizontal_movement_statistics.csv")
      
      if (nrow(data) > 0) {
        body_parts <- c("hip", "knee", "ankle", "MTP", "toe")
        stats_list <- list()
        
        for (part in body_parts) {
          part_data <- data[data$part == part, ]
          
          if (nrow(part_data) > 1) {
            part_data <- part_data[order(part_data$frame), ]
            
            start_x <- part_data$x_cm[1]
            end_x <- part_data$x_cm[nrow(part_data)]
            horizontal_displacement <- end_x - start_x
            
            start_time <- 0
            end_time <- (plot_range$end - plot_range$start) / ifelse(calibration$applied, calibration$frame_rate, 30)
            time_duration <- end_time - start_time
            avg_horizontal_velocity <- ifelse(time_duration > 0, horizontal_displacement / time_duration, 0)
            
            horizontal_range <- max(part_data$x_cm, na.rm = TRUE) - min(part_data$x_cm, na.rm = TRUE)
            avg_horizontal_position <- mean(part_data$x_cm, na.rm = TRUE)
            sd_horizontal_position <- sd(part_data$x_cm, na.rm = TRUE)
            
            start_y <- part_data$y_cm[1]
            end_y <- part_data$y_cm[nrow(part_data)]
            vertical_displacement <- end_y - start_y
            vertical_range <- max(part_data$y_cm, na.rm = TRUE) - min(part_data$y_cm, na.rm = TRUE)
            
            stats_list[[part]] <- data.frame(
              BodyPart = part,
              Start_X_cm = round(start_x, 3),
              End_X_cm = round(end_x, 3),
              Horizontal_Displacement_cm = round(horizontal_displacement, 3),
              Time_Duration_s = round(time_duration, 3),
              Avg_Horizontal_Velocity_cm_s = round(avg_horizontal_velocity, 3),
              Horizontal_Range_cm = round(horizontal_range, 3),
              Avg_Horizontal_Position_cm = round(avg_horizontal_position, 3),
              SD_Horizontal_Position_cm = round(sd_horizontal_position, 3),
              Start_Y_cm = round(start_y, 3),
              End_Y_cm = round(end_y, 3),
              Vertical_Displacement_cm = round(vertical_displacement, 3),
              Vertical_Range_cm = round(vertical_range, 3),
              Direction = ifelse(abs(horizontal_displacement) < 0.001, "Static",
                                 ifelse(horizontal_displacement > 0, "Forward", "Backward"))
            )
          }
        }
        
        if (length(stats_list) > 0) {
          horizontal_stats <- do.call(rbind, stats_list)
          write.csv(horizontal_stats, horizontal_stats_file, row.names = FALSE)
        }
      }
      
      # 3. 关节角度统计
      angles_df <- joint_angles_data()
      angle_stats_file <- file.path(temp_dir, "joint_angle_statistics.csv")
      
      if (nrow(angles_df) > 0) {
        angle_stats <- data.frame(
          Joint = c("Knee", "Ankle", "MTP"),
          Min = c(min(angles_df$knee_angle, na.rm = TRUE),
                  min(angles_df$ankle_angle, na.rm = TRUE),
                  min(angles_df$MTP_angle, na.rm = TRUE)),
          Max = c(max(angles_df$knee_angle, na.rm = TRUE),
                  max(angles_df$ankle_angle, na.rm = TRUE),
                  max(angles_df$MTP_angle, na.rm = TRUE)),
          Mean = c(mean(angles_df$knee_angle, na.rm = TRUE),
                   mean(angles_df$ankle_angle, na.rm = TRUE),
                   mean(angles_df$MTP_angle, na.rm = TRUE)),
          SD = c(sd(angles_df$knee_angle, na.rm = TRUE),
                 sd(angles_df$ankle_angle, na.rm = TRUE),
                 sd(angles_df$MTP_angle, na.rm = TRUE))
        )
        
        write.csv(angle_stats, angle_stats_file, row.names = FALSE)
      }
      
      # 4. 身体部位空间统计
      spatial_stats_file <- file.path(temp_dir, "body_part_spatial_statistics.csv")
      
      if (nrow(data) > 0) {
        hip_heights <- data$y_cm[data$part == "hip"]
        knee_heights <- data$y_cm[data$part == "knee"]
        ankle_heights <- data$y_cm[data$part == "ankle"]
        mtp_heights <- data$y_cm[data$part == "MTP"]
        toe_heights <- data$y_cm[data$part == "toe"]
        
        all_heights <- c(hip_heights, knee_heights, ankle_heights, mtp_heights, toe_heights)
        ground_height <- min(all_heights, na.rm = TRUE)
        
        hip_norm <- hip_heights - ground_height
        knee_norm <- knee_heights - ground_height
        ankle_norm <- ankle_heights - ground_height
        mtp_norm <- mtp_heights - ground_height
        toe_norm <- toe_heights - ground_height
        
        spatial_stats <- data.frame(
          BodyPart = c("Hip", "Knee", "Ankle", "MTP", "Toe"),
          MaxHeight_cm = c(
            max(hip_norm, na.rm = TRUE),
            max(knee_norm, na.rm = TRUE),
            max(ankle_norm, na.rm = TRUE),
            max(mtp_norm, na.rm = TRUE),
            max(toe_norm, na.rm = TRUE)
          ),
          MinHeight_cm = c(
            min(hip_norm, na.rm = TRUE),
            min(knee_norm, na.rm = TRUE),
            min(ankle_norm, na.rm = TRUE),
            min(mtp_norm, na.rm = TRUE),
            min(toe_norm, na.rm = TRUE)
          ),
          MeanHeight_cm = c(
            mean(hip_norm, na.rm = TRUE),
            mean(knee_norm, na.rm = TRUE),
            mean(ankle_norm, na.rm = TRUE),
            mean(mtp_norm, na.rm = TRUE),
            mean(toe_norm, na.rm = TRUE)
          ),
          VerticalRange_cm = c(
            max(hip_norm, na.rm = TRUE) - min(hip_norm, na.rm = TRUE),
            max(knee_norm, na.rm = TRUE) - min(knee_norm, na.rm = TRUE),
            max(ankle_norm, na.rm = TRUE) - min(ankle_norm, na.rm = TRUE),
            max(mtp_norm, na.rm = TRUE) - min(mtp_norm, na.rm = TRUE),
            max(toe_norm, na.rm = TRUE) - min(toe_norm, na.rm = TRUE)
          )
        )
        
        write.csv(spatial_stats, spatial_stats_file, row.names = FALSE)
      }
      
      # 5. 相位统计
      phase_stats_file <- file.path(temp_dir, "phase_statistics.csv")
      phase_df <- phase_data()
      
      if (nrow(angles_df) > 0) {
        fps <- if(calibration$applied) calibration$frame_rate else 30
        frame_range <- plot_range$start:plot_range$end
        all_frames_df <- data.frame(
          frame = frame_range,
          time_sec = (frame_range - plot_range$start) / fps,  # 从0开始的时间
          stringsAsFactors = FALSE
        )
        
        if (nrow(phase_df) > 0) {
          phase_in_range <- phase_df[phase_df$frame %in% frame_range, ]
          if (nrow(phase_in_range) > 0) {
            all_frames_df <- merge(all_frames_df, phase_in_range, by = "frame", all.x = TRUE)
            all_frames_df$phase[is.na(all_frames_df$phase)] <- "swing"
          } else {
            all_frames_df$phase <- "swing"
          }
        } else {
          all_frames_df$phase <- "swing"
        }
        
        stance_df <- all_frames_df[all_frames_df$phase == "stance", ]
        swing_df <- all_frames_df[all_frames_df$phase == "swing", ]
        
        stance_time <- nrow(stance_df) / fps
        swing_time <- nrow(swing_df) / fps
        total_time <- nrow(all_frames_df) / fps
        
        # 计算Stance相平均持续时间
        stance_ranges <- list()
        stance_avg_duration <- 0
        if (nrow(stance_df) > 0) {
          stance_frames <- sort(stance_df$frame)
          if (length(stance_frames) > 1) {
            diffs <- diff(stance_frames)
            breaks <- which(diffs > 1)
            if (length(breaks) == 0) {
              stance_ranges[[1]] <- stance_frames
            } else {
              start_idx <- c(1, breaks + 1)
              end_idx <- c(breaks, length(stance_frames))
              for (i in 1:length(start_idx)) {
                stance_ranges[[i]] <- stance_frames[start_idx[i]:end_idx[i]]
              }
            }
          } else if (length(stance_frames) == 1) {
            stance_ranges[[1]] <- stance_frames
          }
          
          if (length(stance_ranges) > 0) {
            durations <- sapply(stance_ranges, function(x) length(x) / fps)
            stance_avg_duration <- mean(durations)
          }
        }
        
        # 计算Swing相平均持续时间
        swing_ranges <- list()
        swing_avg_duration <- 0
        if (nrow(swing_df) > 0) {
          swing_frames <- sort(swing_df$frame)
          if (length(swing_frames) > 1) {
            diffs <- diff(swing_frames)
            breaks <- which(diffs > 1)
            if (length(breaks) == 0) {
              swing_ranges[[1]] <- swing_frames
            } else {
              start_idx <- c(1, breaks + 1)
              end_idx <- c(breaks, length(swing_frames))
              for (i in 1:length(start_idx)) {
                swing_ranges[[i]] <- swing_frames[start_idx[i]:end_idx[i]]
              }
            }
          } else if (length(swing_frames) == 1) {
            swing_ranges[[1]] <- swing_frames
          }
          
          if (length(swing_ranges) > 0) {
            durations <- sapply(swing_ranges, function(x) length(x) / fps)
            swing_avg_duration <- mean(durations)
          }
        }
        
        phase_stats <- data.frame(
          Phase = c("Stance", "Swing", "Total"),
          Frames = c(nrow(stance_df), nrow(swing_df), nrow(all_frames_df)),
          Duration = c(
            round(stance_time, 3),
            round(swing_time, 3),
            round(total_time, 3)
          ),
          AvgDuration_s = c(
            round(stance_avg_duration, 3),
            round(swing_avg_duration, 3),
            NA
          ),
          Percentage = c(
            round(nrow(stance_df)/nrow(all_frames_df)*100, 1),
            round(nrow(swing_df)/nrow(all_frames_df)*100, 1),
            100
          )
        )
        
        write.csv(phase_stats, phase_stats_file, row.names = FALSE)
      }
      
      # 6. Stance相角度统计
      stance_angle_stats_file <- file.path(temp_dir, "stance_phase_angle_statistics.csv")
      if (nrow(angles_df) > 0) {
        stance_df <- angles_df[angles_df$phase == "stance", ]
        if (nrow(stance_df) > 0) {
          stance_angle_stats <- data.frame(
            Joint = c("Knee", "Ankle", "MTP"),
            Min = c(min(stance_df$knee_angle, na.rm = TRUE),
                    min(stance_df$ankle_angle, na.rm = TRUE),
                    min(stance_df$MTP_angle, na.rm = TRUE)),
            Max = c(max(stance_df$knee_angle, na.rm = TRUE),
                    max(stance_df$ankle_angle, na.rm = TRUE),
                    max(stance_df$MTP_angle, na.rm = TRUE)),
            Mean = c(mean(stance_df$knee_angle, na.rm = TRUE),
                     mean(stance_df$ankle_angle, na.rm = TRUE),
                     mean(stance_df$MTP_angle, na.rm = TRUE)),
            SD = c(sd(stance_df$knee_angle, na.rm = TRUE),
                   sd(stance_df$ankle_angle, na.rm = TRUE),
                   sd(stance_df$MTP_angle, na.rm = TRUE))
          )
          
          write.csv(stance_angle_stats, stance_angle_stats_file, row.names = FALSE)
        }
      }
      
      # 7. Swing相角度统计
      swing_angle_stats_file <- file.path(temp_dir, "swing_phase_angle_statistics.csv")
      if (nrow(angles_df) > 0) {
        swing_df <- angles_df[angles_df$phase == "swing", ]
        if (nrow(swing_df) > 0) {
          swing_angle_stats <- data.frame(
            Joint = c("Knee", "Ankle", "MTP"),
            Min = c(min(swing_df$knee_angle, na.rm = TRUE),
                    min(swing_df$ankle_angle, na.rm = TRUE),
                    min(swing_df$MTP_angle, na.rm = TRUE)),
            Max = c(max(swing_df$knee_angle, na.rm = TRUE),
                    max(swing_df$ankle_angle, na.rm = TRUE),
                    max(swing_df$MTP_angle, na.rm = TRUE)),
            Mean = c(mean(swing_df$knee_angle, na.rm = TRUE),
                     mean(swing_df$ankle_angle, na.rm = TRUE),
                     mean(swing_df$MTP_angle, na.rm = TRUE)),
            SD = c(sd(swing_df$knee_angle, na.rm = TRUE),
                   sd(swing_df$ankle_angle, na.rm = TRUE),
                   sd(swing_df$MTP_angle, na.rm = TRUE))
          )
          
          write.csv(swing_angle_stats, swing_angle_stats_file, row.names = FALSE)
        }
      }
      
      # 8. 分析信息
      info_file <- file.path(temp_dir, "analysis_information.csv")
      info_df <- data.frame(
        Parameter = c("Analysis Range Start Frame", "Analysis Range End Frame",
                      "Pixels per cm", "Frame Rate (fps)", "Calibration Applied",
                      "Video Width", "Video Height", "Aspect Ratio",
                      "Manual Axis Range Applied", "X min", "X max", "Y min", "Y max",
                      "Export Date"),
        Value = c(plot_range$start, plot_range$end,
                  ifelse(calibration$applied, calibration$pixels_per_cm, "Not calibrated"),
                  ifelse(calibration$applied, calibration$frame_rate, "Default (30)"),
                  ifelse(calibration$applied, "Yes", "No"),
                  ifelse(aspect_ratio$applied, aspect_ratio$width, "Not set"),
                  ifelse(aspect_ratio$applied, aspect_ratio$height, "Not set"),
                  ifelse(aspect_ratio$applied, round(aspect_ratio$ratio, 3), "Not set"),
                  ifelse(manual_range$applied, "Yes", "No"),
                  ifelse(manual_range$applied, manual_range$xmin, "Auto"),
                  ifelse(manual_range$applied, manual_range$xmax, "Auto"),
                  ifelse(manual_range$applied, manual_range$ymin, "Auto"),
                  ifelse(manual_range$applied, manual_range$ymax, "Auto"),
                  format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
      )
      
      write.csv(info_df, info_file, row.names = FALSE)
      
      # ---- 修改部分：使用 zip 包创建 ZIP ----
      all_files <- list.files(temp_dir, full.names = TRUE)
      
      if (length(all_files) > 0) {
        # mode = "cherry-pick" 相当于原 flags = "-j" ，只存文件名
        zip::zipr(zipfile = file, files = all_files,
                  mode = "cherry-pick", recurse = FALSE)
        showNotification(sprintf("Statistics exported to ZIP file: %s", basename(file)))
      } else {
        showNotification("No statistics files generated!", type = "error")
      }
    }
  )
  
}

# 运行应用
shinyApp(ui = ui, server = server)