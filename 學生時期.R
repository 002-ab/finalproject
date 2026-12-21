
#出生縣市
install.packages("readxl")
library(readxl)
bo <- read_excel("縣市人口增加、自然增加及社會增加(99) .xls", sheet = "自然增加", skip = 35, n_max = 6, col_names = F)
set.seed(123)

#遊戲函數
start_game <- function() {
  # 定義人生階段 (照順序執行) 
  stages <- c("出生(初始)", "1歲", "幼稚園", "國小", "國中", "高中", "大學", "畢業結算")
  total_stages <- length(stages)
  city <- sample(x = bo$...1, size = 1, prob = bo$...14) # 根據公開資料進行抽取
  playername <- readline("請輸入名字: ") # 玩家名字
  
  # 初始隨機數值 (50~70)
  hap <- sample(50:70, 1) # 幸福
  kno <- sample(50:70, 1) # 知識
  hea <- sample(50:70, 1) # 健康
  
  clamp <- function(x) max(0, min(100, x)) #設上下限
  
  # --- 2. 建立畫布並畫上「出生」初始點 ---
  plot(0, 0, type = "n", xlim = c(1, total_stages), ylim = c(0, 100),
       xlab = "人生時期", ylab = "指數 (0-100)",
       main = paste0(city, "市民：", playername), xaxt = "n")
  axis(1, at = 1:total_stages, labels = stages, cex.axis = 0.85)
  grid(col = "lightgray", lty = "dotted")
  
  legend("topleft", legend = c("幸福", "知識", "健康"),
         col = c("#D81B60", "#1E88E5", "#43A047"),
         pch = c(16, 17, 15), lwd = 2, bg = "white", cex = 0.85)
  
  # 畫出初始點 (x = 1)
  points(1, hap, pch = 16, col = "#D81B60", cex = 1.4)
  points(1, kno, pch = 17, col = "#1E88E5", cex = 1.4)
  points(1, hea, pch = 15, col = "#43A047", cex = 1.4)
  
  text(1, hap, labels = hap, pos = 2, col = "#D81B60", cex = 0.8, font = 2)
  text(1, kno, labels = kno, pos = 2, col = "#1E88E5", cex = 0.8, font = 2)
  text(1, hea, labels = hea, pos = 2, col = "#43A047", cex = 0.8, font = 2)
  
  cat(sprintf("【1. %s】初始屬性 -> 幸福: %d | 知識: %d | 健康: %d\n", stages[1], hap, kno, hea))
  
  # 統一繪圖與更新數值函數
  draw_step <- function(prev_x, curr_x, d_hap, d_kno, d_hea) {
    next_hap <- clamp(hap + d_hap)
    next_kno <- clamp(kno + d_kno)
    next_hea <- clamp(hea + d_hea)
    
    # 畫出三項線段與點
    segments(prev_x, hap, curr_x, next_hap, col = "#D81B60", lwd = 2)
    segments(prev_x, kno, curr_x, next_kno, col = "#1E88E5", lwd = 2)
    segments(prev_x, hea, curr_x, next_hea, col = "#43A047", lwd = 2)
    
    points(curr_x, next_hap, pch = 16, col = "#D81B60", cex = 1.2)
    points(curr_x, next_kno, pch = 17, col = "#1E88E5", cex = 1.2)
    points(curr_x, next_hea, pch = 15, col = "#43A047", cex = 1.2)
    
    text(curr_x, next_hap, labels = next_hap, pos = 3, col = "#D81B60", cex = 0.75)
    text(curr_x, next_kno, labels = next_kno, pos = 3, col = "#1E88E5", cex = 0.75)
    text(curr_x, next_hea, labels = next_hea, pos = 3, col = "#43A047", cex = 0.75)
    
    hap <<- next_hap
    kno <<- next_kno
    hea <<- next_hea
  }
  
  # --- 3. 嚴格照順序執行第 2 到第 8 階段 ---
  for (i in 2:total_stages) {
    cat("\n============================================\n")
    
    # 【第 2 階段：1歲】
    if (i == 2) {
      cat("【2. 1歲抓週】請選擇抓到的物品：\n")
      cat("  1. 書本 (知識 +10)\n  2. 啞鈴 (健康 +10)\n  3. 全家合照 (幸福 +10)\n")
      ans <- readline("請輸入 (1/2/3): ")
      if (ans == "1") draw_step(i-1, i, 0, +10, 0)
      else if (ans == "2") draw_step(i-1, i, 0, 0, +10)
      else draw_step(i-1, i, +10, 0, 0)
    }
    
    # 【第 3 階段：幼稚園】
    else if (i == 3) {
      cat("【3. 幼稚園】在幼兒園裡喜歡做什麼？\n")
      cat("  1. 閱讀 (知識 +8)\n  2. 跑步 (健康 +8)\n  3. 結交朋友 (幸福 +8)\n")
      ans <- readline("請輸入 (1/2/3): ")
      if (ans == "1") draw_step(i-1, i, 0, +8, 0)
      else if (ans == "2") draw_step(i-1, i, 0, 0, +8)
      else draw_step(i-1, i, +8, 0, 0)
    }
    
    # 【第 4 階段：國小】
    else if (i == 4) {
      cat("【4. 國小】放學後的安排：\n")
      cat("  1. 上補習班 (知識 +12, 幸福 -5)\n  2. 上才藝班 (幸福 +10, 知識 +3)\n")
      ans <- readline("請輸入 (1/2): ")
      if (ans == "1") draw_step(i-1, i, -5, +12, 0)
      else draw_step(i-1, i, +10, +3, 0)
    }
    
    # 【第 5 階段：國中】
    else if (i == 5) {
      cat("【5. 國中】日常重心選擇：\n")
      cat("  1. 上補習班 (知識 +15, 幸福 -8, 健康 -5)\n  2. 運動 (健康 +12, 幸福 +5, 知識 -3)\n")
      ans <- readline("請輸入 (1/2): ")
      d_h <- 0; d_k <- 0; d_e <- 0
      if (ans == "1") { d_k <- 15; d_h <- -8; d_e <- -5 }
      else { d_e <- 12; d_h <- 5; d_k <- -3 }
    }
    
    # 【第 6 階段：高中】
    else if (i == 6) {
      cat("【6. 高中】高中生活選擇：\n")
      cat("  1. 上補習班 (知識 +15, 幸福 -8, 健康 -6)\n  2. 玩社團 (幸福 +12, 健康 +10, 知識 -5)\n")
      ans <- readline("請輸入 (1/2): ")
      d_h <- 0; d_k <- 0; d_e <- 0
      if (ans == "1") { d_k <- 15; d_h <- -8; d_e <- -6 }
      else { d_h <- 12; d_e <- 10; d_k <- -5 }
      
      # 高中隨機事件：輟學 (20% 機率)
      if (runif(1) < 0.2) {
        cat("高中隨機事件觸發：【輟學】！學業中斷，遊戲提前結束！\n")
        draw_step(i-1, i, d_h - 10, d_k - 20, d_e)
        break
      }
      draw_step(i-1, i, d_h, d_k, d_e)
    }
    
    # 【第 7 階段：大學】
    else if (i == 7) {
      cat("【7. 大學】大學生活重心選擇：\n")
      cat("  1. 卷知識 (知識 +15, 健康 -8, 幸福 -3)\n")
      cat("  2. 玩社團 (健康 +12, 幸福 +8, 知識 -3)\n")
      cat("  3. 談戀愛 (幸福 +18, 知識 -5)\n")
      ans <- readline("請輸入 (1/2/3): ")
      
      d_h <- 0; d_k <- 0; d_e <- 0
      if (ans == "1") { d_k <- 15; d_e <- -8; d_h <- -3 }
      else if (ans == "2") { d_e <- 12; d_h <- 8; d_k <- -3 }
      else { d_h <- 18; d_k <- -5 }
      
      # 大學隨機事件 (20% 機率：休學)
      if (runif(1) < 0.2) {
        cat("大學隨機事件觸發：休學\n")
        cat("辦理休學，人生階段提前結束！\n")
        draw_step(i-1, i, d_h - 5, d_k - 10, d_e)
        break
      }
      draw_step(i-1, i, d_h, d_k, d_e)
    }
    
    # 【第 8 階段：畢業結算】
    else if (i == 8) {
      cat("【8. 畢業結算】順利完成所有階段！所有數值加5\n")
      draw_step(i-1, i, +5, +5, +5)
    }
    
    cat(sprintf("目前狀態 -> 幸福: %d | 知識: %d | 健康: %d\n", hap, kno, hea))
  }
  
  cat("\n=== 遊戲結束！ ===\n")
}
start_game()
