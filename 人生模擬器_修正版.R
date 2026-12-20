#遊戲

#抽取出生縣市
library(readxl)
bo <- read_excel("縣市人口增加、自然增加及社會增加(99) .xls", sheet = "自然增加", skip = 35, n_max = 6, col_names = F)
# set.seed(123)  # 已停用：固定亂數種子會讓每次執行的抽樣結果都相同；需要重現結果時再取消註解

start_game <- function() {
  
  # ----------------------------------------------------------
  # 1. 讀取 Excel 資料
  # ----------------------------------------------------------
  
  income_data <- read_excel(
    "家庭收入.xlsx",
    col_names = FALSE
  )
  
  house_data <- read_excel(
    "各年齡層買房比例.xlsx"
  )
  
  # 退休旅遊目的地資料：使用2025年台灣國民出國目的地人次比例
  travel_data <- read_excel(
    "台灣國民出國目的地人數_2025.xlsx",
    sheet = "目的地明細"
  )
  
  # 排除「其他」等無法辨識的彙總項目，保留可辨識的旅遊目的地
  travel_data <- travel_data[
    !grepl("其他|Others", travel_data[[2]], ignore.case = TRUE),
  ]
  travel_destinations <- as.character(travel_data[[2]])
  travel_destinations <- sub("[A-Za-z. ]+$", "", travel_destinations)
  travel_prob <- as.numeric(travel_data[[4]])
  valid_travel <- !is.na(travel_destinations) &
    travel_destinations != "" & !is.na(travel_prob) & travel_prob > 0
  travel_destinations <- travel_destinations[valid_travel]
  travel_prob <- travel_prob[valid_travel]
  travel_prob <- travel_prob / sum(travel_prob)
  
  # 家庭收入資料
  # 第 3 列：所得收入總計平均數
  # 第 4 列：標準差
  income_mean <- as.numeric(income_data[3, 2:8])
  income_sd <- as.numeric(income_data[4, 2:8])
  
  income_names <- c(
    "總平均",
    "新北市",
    "臺北市",
    "桃園市",
    "臺中市",
    "臺南市",
    "高雄市"
  )
  
  # 買房資料：將空白縣市名稱補上上一筆縣市
  house_city <- as.character(house_data[[1]])
  
  for (j in seq_along(house_city)) {
    if (is.na(house_city[j]) || house_city[j] == "") {
      if (j > 1) {
        house_city[j] <- house_city[j - 1]
      }
    }
  }
  
  house_data$縣市 <- house_city
  
  # 統一台、臺的寫法，避免資料比對失敗
  normalize_city <- function(x) {
    x <- trimws(as.character(x))
    gsub("台", "臺", x)
  }
  
  # ----------------------------------------------------------
  # 2. 定義人生階段
  # ----------------------------------------------------------
  
  stages <- c(
    "出生",
    "1歲",
    "幼稚園",
    "國小",
    "國中",
    "高中",
    "大學",
    "畢業結算",
    "25～35歲",
    "35～45歲",
    "45～55歲",
    "55～65歲",
    "65～75歲",
    "75～85歲",
    "85～95歲"
  )
  
  total_stages <- length(stages)
  
  # ----------------------------------------------------------
  # 3. 出生縣市與玩家名字
  # ----------------------------------------------------------
  
  city <- sample(
    x = bo[[1]],
    size = 1,
    prob = bo[[14]]
  )
  
  city <- as.character(city)
  
  # 隨機分配出生性別，整場遊戲固定
  gender <- sample(c("男", "女"), size = 1)
  
  playername <- readline("請輸入名字：")
  
  cat("\n============================================\n")
  cat("歡迎來到人生模擬遊戲！\n")
  cat("玩家：", playername, "\n")
  cat("性別：", gender, "\n")
  cat("出生縣市：", city, "\n")
  cat("============================================\n")
  
  # ----------------------------------------------------------
  # 4. 初始指數
  # ----------------------------------------------------------
  
  hap <- sample(50:70, 1)  # 幸福
  kno <- sample(50:70, 1)  # 知識
  hea <- sample(50:70, 1)  # 健康
  
  # 財富指數在25～35歲才會正式產生
  wealth <- NA_real_
  
  # 年薪
  salary <- 0
  
  # 實際存款：家庭收入只影響財富指數，不會直接加入存款
  cash_balance <- 0
  
  # 最後結局需要呈現的人生紀錄
  married <- FALSE
  divorced <- FALSE  # 記錄是否曾在45～55歲離婚，結局顯示「離婚」
  has_child <- FALSE
  has_pet <- FALSE
  has_house <- FALSE  # 只要任一階段成功買房，就持續記錄為有房
  will_text <- NULL
  inheritance_choice <- NULL
  inheritance_amount <- 0
  travel_history <- data.frame(
    age_stage = character(),
    destination = character(),
    stringsAsFactors = FALSE
  )
  purchase_history <- data.frame(
    age_stage = character(),
    item = character(),
    amount = numeric(),
    stringsAsFactors = FALSE
  )
  
  # 記錄最後一個實際繪製的圖表位置，避免跳過求學階段後圖表斷線
  last_draw_x <- 1
  
  # 記錄投資風格、退休興趣與癌症事件結果
  investment_style <- NA_integer_
  has_investment <- FALSE  # 45～55歲年薪大於0、實際投入資金才為TRUE
  chosen_hobby_name <- NULL
  cancer_occurred <- FALSE
  death_cause <- NULL   # 記錄死亡方式
  
  # 指數上下限
  clamp <- function(x) {
    max(0, min(100, x))
  }
  
  # 顯示每個人生選擇造成的指數變化
  show_change <- function(label, dh = 0, dk = 0, de = 0, dw = 0) {
    cat("\n", label, "的指數變化：\n", sep = "")
    cat(sprintf("幸福：%+d | 知識：%+d | 健康：%+d",
                dh, dk, de))
    if (!is.na(wealth)) {
      cat(sprintf(" | 財富：%+d", dw))
    }
    cat("\n")
  }
  
  # 三個年齡階段共用的消費選單
  shopping_event <- function(age_stage) {
    items <- c(
      "演唱會門票",
      "請朋友吃饗饗",
      "買一台電視",
      "買精品包",
      "買 iPhone Duo 1TB",
      "不買"
    )
    prices <- c(9000, 5000, 40000, 70000, 100000, 0)
    
    cat("\n--- ", age_stage, "消費機會 ---\n", sep = "")
    cat("目前實際存款：", format(round(cash_balance), big.mark = ","), " 元\n", sep = "")
    cat("請選擇是否消費：\n")
    for (j in seq_along(items)) {
      if (j == 6) {
        cat(sprintf("%d. %s\n", j, items[j]))
      } else {
        cat(sprintf("%d. %s（NT$ %s）\n", j, items[j],
                    format(prices[j], big.mark = ",")))
      }
    }
    
    choice <- suppressWarnings(as.integer(
      readline("請輸入選項 (1～6)：")
    ))
    while (is.na(choice) || !choice %in% 1:6) {
      choice <- suppressWarnings(as.integer(
        readline("輸入錯誤，請重新輸入 (1～6)：")
      ))
    }
    
    if (choice == 6) {
      cat("你選擇不購買，存款維持不變。\n")
    } else {
      cash_balance <<- cash_balance - prices[choice]
      purchase_history <<- rbind(
        purchase_history,
        data.frame(
          age_stage = age_stage,
          item = items[choice],
          amount = prices[choice],
          stringsAsFactors = FALSE
        )
      )
      cat("你購買了：", items[choice], "，支出 NT$ ",
          format(prices[choice], big.mark = ","), "。\n", sep = "")
      if (cash_balance < 0) {
        cat("提醒：存款不足，已形成負債。\n")
      }
      cat("消費後實際存款：", format(round(cash_balance), big.mark = ","), " 元\n", sep = "")
    }
  }
  
  # ----------------------------------------------------------
  # 5. 建立圖表
  # ----------------------------------------------------------
  
  plot(
    0, 0,
    type = "n",
    xlim = c(1, total_stages),
    ylim = c(0, 100),
    xlab = "人生時期",
    ylab = "指數 (0-100)",
    main = paste0(city, "市民：", playername),
    xaxt = "n"
  )
  
  axis(
    1,
    at = 1:total_stages,
    labels = stages,
    cex.axis = 0.6
  )
  
  grid(col = "lightgray", lty = "dotted")
  
  legend(
    "topleft",
    legend = c("幸福", "知識", "健康", "財富"),
    col = c("#D81B60", "#1E88E5", "#43A047", "#F9A825"),
    pch = c(16, 17, 15, 18),
    lwd = 2,
    bg = "white",
    cex = 0.8
  )
  
  # 出生時只有三項指數
  points(1, hap, pch = 16, col = "#D81B60", cex = 1.4)
  points(1, kno, pch = 17, col = "#1E88E5", cex = 1.4)
  points(1, hea, pch = 15, col = "#43A047", cex = 1.4)
  
  text(1, hap, labels = hap, pos = 2, col = "#D81B60")
  text(1, kno, labels = kno, pos = 2, col = "#1E88E5")
  text(1, hea, labels = hea, pos = 2, col = "#43A047")
  
  cat(sprintf(
    "\n出生初始指數 -> 幸福：%d | 知識：%d | 健康：%d\n",
    hap, kno, hea
  ))
  
  # ----------------------------------------------------------
  # 6. 更新指數與圖表的函數
  # ----------------------------------------------------------
  
  draw_step <- function(
    prev_x, curr_x,
    d_hap, d_kno, d_hea,
    d_wealth = 0
  ) {
    
    # 不使用固定的 i-1；若中間階段被跳過，從上一個實際資料點連線
    prev_x <- last_draw_x
    
    next_hap <- clamp(hap + d_hap)
    next_kno <- clamp(kno + d_kno)
    next_hea <- clamp(hea + d_hea)
    
    # 幸福、知識、健康
    segments(prev_x, hap, curr_x, next_hap,
             col = "#D81B60", lwd = 2)
    
    segments(prev_x, kno, curr_x, next_kno,
             col = "#1E88E5", lwd = 2)
    
    segments(prev_x, hea, curr_x, next_hea,
             col = "#43A047", lwd = 2)
    
    points(curr_x, next_hap, pch = 16, col = "#D81B60")
    points(curr_x, next_kno, pch = 17, col = "#1E88E5")
    points(curr_x, next_hea, pch = 15, col = "#43A047")
    
    text(curr_x, next_hap, labels = next_hap,
         pos = 3, col = "#D81B60", cex = 0.75)
    
    text(curr_x, next_kno, labels = next_kno,
         pos = 3, col = "#1E88E5", cex = 0.75)
    
    text(curr_x, next_hea, labels = next_hea,
         pos = 3, col = "#43A047", cex = 0.75)
    
    # 財富指數：25～35歲才開始出現
    if (!is.na(wealth)) {
      
      next_wealth <- clamp(wealth + d_wealth)
      
      # 只有在25歲之後才會畫財富線段
      if (!is.na(wealth)) {
        if (curr_x > 9) {
          segments(
            prev_x, wealth,
            curr_x, next_wealth,
            col = "#F9A825", lwd = 2
          )
        }
      }
      
      points(curr_x, next_wealth,
             pch = 18, col = "#F9A825")
      
      text(curr_x, next_wealth,
           labels = round(next_wealth),
           pos = 1, col = "#F9A825", cex = 0.75)
      
      wealth <<- next_wealth
    }
    
    hap <<- next_hap
    kno <<- next_kno
    hea <<- next_hea
    last_draw_x <<- curr_x
  }
  
  # ----------------------------------------------------------
  # 7. 產業、門檻與年薪設定
  # ----------------------------------------------------------
  
  jobs <- data.frame(
    industry = c(
      "銀行業",
      "醫療保健業",
      "餐館",
      "製造業",
      "營建工程",
      "不動產業",
      "教育業"
    ),
    
    # 餐館（餐飲業）不設知識與健康指數門檻，確保提早進入職場時仍有工作可選。
    # 教育業維持原本門檻：知識指數 80、健康指數 55。
    knowledge = c(75, 70, 0, 55, 50, 60, 80),
    health = c(60, 75, 0, 60, 70, 55, 55),
    
    average_salary = c(
      1486380,
      941832,
      441888,
      707894,
      660240,
      712542,
      420240
    )
  )
  
  # ----------------------------------------------------------
  # 8. 人生階段主迴圈
  # ----------------------------------------------------------
  
  # 若國中、高中或大學遇到隨機事件，跳過剩餘求學階段，直接進入25～35歲
  skip_to_adult <- FALSE
  
  for (i in 2:total_stages) {
    
    if (skip_to_adult && i < 9) {
      next
    }
    
    cat("\n============================================\n")
    
    # ========================================================
    # 第2階段：1歲
    # ========================================================
    
    if (i == 2) {
      
      cat("【2. 1歲抓週】請選擇抓到的物品：\n")
      cat("1. 書本（知識 +10）\n")
      cat("2. 啞鈴（健康 +10）\n")
      cat("3. 全家合照（幸福 +10）\n")
      
      ans <- readline("請輸入 (1/2/3)：")
      
      if (ans == "1") {
        draw_step(i-1, i, 0, 10, 0)
      } else if (ans == "2") {
        draw_step(i-1, i, 0, 0, 10)
      } else {
        draw_step(i-1, i, 10, 0, 0)
      }
    }
    
    # ========================================================
    # 第3階段：幼稚園
    # ========================================================
    
    else if (i == 3) {
      
      cat("【3. 幼稚園】在幼兒園裡喜歡做什麼？\n")
      cat("1. 閱讀（知識 +8）\n")
      cat("2. 跑步（健康 +8）\n")
      cat("3. 結交朋友（幸福 +8）\n")
      
      ans <- readline("請輸入 (1/2/3)：")
      
      if (ans == "1") {
        draw_step(i-1, i, 0, 8, 0)
      } else if (ans == "2") {
        draw_step(i-1, i, 0, 0, 8)
      } else {
        draw_step(i-1, i, 8, 0, 0)
      }
    }
    
    # ========================================================
    # 第4階段：國小
    # ========================================================
    
    else if (i == 4) {
      
      cat("【4. 國小】放學後的安排：\n")
      cat("1. 上補習班（知識 +12，幸福 -5）\n")
      cat("2. 上才藝班（幸福 +10，知識 +3）\n")
      
      ans <- readline("請輸入 (1/2)：")
      
      if (ans == "1") {
        draw_step(i-1, i, -5, 12, 0)
      } else {
        draw_step(i-1, i, 10, 3, 0)
      }
    }
    
    # ========================================================
    # 第5階段：國中
    # ========================================================
    
    else if (i == 5) {
      
      cat("【5. 國中】日常重心選擇：\n")
      cat("1. 上補習班（知識 +15，幸福 -8，健康 -5）\n")
      cat("2. 運動（健康 +12，幸福 +5，知識 -3）\n")
      
      ans <- readline("請輸入 (1/2)：")
      
      d_h <- 0
      d_k <- 0
      d_e <- 0
      
      if (ans == "1") {
        d_k <- 15
        d_h <- -8
        d_e <- -5
      } else {
        d_e <- 12
        d_h <- 5
        d_k <- -3
      }
      
      # 國中隨機事件：20%
      if (runif(1) < 0.2) {
        
        evt <- sample(
          c("叛逆期(離家出走)", "抽菸"),
          1
        )
        
        cat("國中隨機事件觸發：【", evt, "】！\n", sep = "")
        
        if (evt == "叛逆期(離家出走)") {
          d_h <- d_h - 15
          d_e <- d_e - 10
        } else {
          d_e <- d_e - 15
          d_k <- d_k - 5
        }
        skip_to_adult <- TRUE
        cat("求學階段提前結束，接下來直接進入25～35歲。\n")
      }
      
      draw_step(i-1, i, d_h, d_k, d_e)
    }
    
    # ========================================================
    # 第6階段：高中
    # ========================================================
    
    else if (i == 6) {
      
      cat("【6. 高中】高中生活選擇：\n")
      cat("1. 上補習班（知識 +15，幸福 -8，健康 -6）\n")
      cat("2. 玩社團（幸福 +12，健康 +10，知識 -5）\n")
      
      ans <- readline("請輸入 (1/2)：")
      
      d_h <- 0
      d_k <- 0
      d_e <- 0
      
      if (ans == "1") {
        d_k <- 15
        d_h <- -8
        d_e <- -6
      } else {
        d_h <- 12
        d_e <- 10
        d_k <- -5
      }
      
      # 高中隨機事件：輟學5%
      if (runif(1) < 0.05) {
        
        cat("高中隨機事件觸發：【輟學】！\n")
        cat("學業中斷，跳過剩餘求學階段，直接進入25～35歲。\n")
        skip_to_adult <- TRUE
        
        draw_step(i-1, i, d_h - 10, d_k - 20, d_e)
      } else {
        draw_step(i-1, i, d_h, d_k, d_e)
      }
    }
    
    # ========================================================
    # 第7階段：大學
    # ========================================================
    
    else if (i == 7) {
      
      cat("【7. 大學】大學生活重心選擇：\n")
      cat("1. 卷知識（知識 +15，健康 -8，幸福 -3）\n")
      cat("2. 玩社團（健康 +12，幸福 +8，知識 -3）\n")
      cat("3. 談戀愛（幸福 +18，知識 -5）\n")
      
      ans <- readline("請輸入 (1/2/3)：")
      
      d_h <- 0
      d_k <- 0
      d_e <- 0
      
      if (ans == "1") {
        d_k <- 15
        d_e <- -8
        d_h <- -3
      } else if (ans == "2") {
        d_e <- 12
        d_h <- 8
        d_k <- -3
      } else {
        d_h <- 18
        d_k <- -5
      }
      
      # 大學隨機事件：休學15%
      if (runif(1) < 0.15) {
        
        cat("大學隨機事件觸發：【休學】！\n")
        cat("辦理休學，跳過畢業結算，直接進入25～35歲。\n")
        skip_to_adult <- TRUE
        
        draw_step(i-1, i, d_h - 5, d_k - 10, d_e)
      } else {
        draw_step(i-1, i, d_h, d_k, d_e)
      }
    }
    
    # ========================================================
    # 第8階段：畢業結算
    # ========================================================
    
    else if (i == 8) {
      
      cat("【8. 畢業結算】順利完成所有階段！\n")
      cat("所有數值加5。\n")
      
      draw_step(i-1, i, 5, 5, 5)
    }
    
    # ========================================================
    # 第9階段：25～35歲
    # ========================================================
    
    else if (i == 9) {
      
      cat("【9. 25～35歲】進入職場與成年生活！\n")
      
      # ------------------------------------------------------
      # 9-1. 家庭收入抽樣
      # ------------------------------------------------------
      
      city_key <- normalize_city(city)
      
      income_index <- match(
        city_key,
        normalize_city(income_names)
      )
      
      # 家庭收入表沒有新竹縣市，使用總平均
      if (is.na(income_index)) {
        income_index <- 1
        cat("此縣市沒有獨立家庭收入資料，改採全國總平均。\n")
      }
      
      city_mean <- income_mean[income_index]
      city_sd <- income_sd[income_index]
      
      family_income <- rnorm(
        1,
        mean = city_mean,
        sd = city_sd
      )
      
      # 財富指數：
      # 平均收入為50分
      # 高於平均1個標準差 +10
      # 低於平均1個標準差 -10
      
      wealth <- clamp(
        50 + 10 * ((family_income - city_mean) / city_sd)
      )
      
      cat(sprintf(
        "家庭收入抽樣結果：%.0f 元\n",
        family_income
      ))
      
      cat(sprintf(
        "家庭財富指數：%.0f\n",
        wealth
      ))
      
      # ------------------------------------------------------
      # 9-2. 工作選擇
      # ------------------------------------------------------
      
      cat("\n--- 工作選擇 ---\n")
      
      eligible_jobs <- jobs[
        (kno >= jobs$knowledge & hea >= jobs$health) |
          jobs$industry == "餐館",
      ]
      
      if (nrow(eligible_jobs) == 0) {
        
        # 理論上不會進入此分支：餐館（餐飲業）不設任何指數門檻。
        # 保留保護機制，避免資料設定日後調整時意外沒有工作。
        fallback_job <- jobs[jobs$industry == "餐館", ]
        cat("目前未達其他工作的指數門檻，系統安排最低薪工作：",
            fallback_job$industry, "。\n", sep = "")
        chosen_job <- fallback_job
        salary <- chosen_job$average_salary * 0.7
        cat("剛入行年薪：", format(round(salary), big.mark = ","), " 元\n", sep = "")
        
      } else {
        
        cat("依照你的知識與健康指數，可以選擇以下工作：\n")
        
        for (j in seq_len(nrow(eligible_jobs))) {
          
          cat(
            j, ". ",
            eligible_jobs$industry[j],
            "（平均年薪 ",
            format(eligible_jobs$average_salary[j],
                   big.mark = ","),
            " 元）\n",
            sep = ""
          )
        }
        
        job_ans <- suppressWarnings(
          as.integer(readline("請輸入工作編號："))
        )
        
        while (
          is.na(job_ans) ||
          job_ans < 1 ||
          job_ans > nrow(eligible_jobs)
        ) {
          job_ans <- suppressWarnings(
            as.integer(readline("輸入錯誤，請重新輸入："))
          )
        }
        
        chosen_job <- eligible_jobs[job_ans, ]
        
        # 剛入行薪水為產業平均年薪的70%
        salary <- chosen_job$average_salary * 0.7
        
        cat("\n你選擇的產業：", chosen_job$industry, "\n")
        
        cat(
          "剛入行年薪：",
          format(round(salary), big.mark = ","),
          " 元\n"
        )
      }
      
      # ------------------------------------------------------
      # 9-3. 是否養寵物
      # ------------------------------------------------------
      
      cat("\n--- 寵物選擇 ---\n")
      cat("1. 養寵物（幸福 +15，健康 +3，財富 -5）\n")
      cat("2. 不養寵物（指數不變）\n")
      
      pet_ans <- readline("請輸入 (1/2)：")
      
      d_h <- 0
      d_k <- 0
      d_e <- 0
      d_w <- 0
      
      if (pet_ans == "1") {
        
        has_pet <- TRUE
        cat("恭喜！你開始了養寵物的生活！\n")
        
        d_h <- 15
        d_e <- 3
        d_w <- -5
        show_change("養寵物", d_h, d_k, d_e, d_w)
        
      } else {
        
        cat("你選擇暫時不養寵物。\n")
        show_change("不養寵物", 0, 0, 0, 0)
      }
      
      # 財富指數從這個階段開始畫出第一個點
      draw_step(
        i-1, i,
        d_h, d_k, d_e,
        d_w
      )
      
      # 25～35歲期間，每年存下年薪的20%，共10年
      salary_saving <- salary * 0.20 * 10
      cash_balance <- cash_balance + salary_saving
      cat("25～35歲薪資儲蓄（年薪20%，累積10年）：NT$ ",
          format(round(salary_saving), big.mark = ","), "\n", sep = "")
      cat("目前實際存款：NT$ ",
          format(round(cash_balance), big.mark = ","), "\n", sep = "")
    }
    
    # ========================================================
    # 第10階段：35～45歲
    # ========================================================
    
    else if (i == 10) {
      
      cat("【10. 35～45歲】人生進入下一個階段！\n")
      
      d_h <- 0
      d_k <- 0
      d_e <- 0
      d_w <- 0
      
      # ------------------------------------------------------
      # 10-1. 是否結婚
      # ------------------------------------------------------
      
      cat("\n--- 結婚選擇 ---\n")
      marry_ans <- readline("是否結婚？(1=結婚，2=不結婚)：")
      
      if (marry_ans == "1") {
        
        married <- TRUE
        cat("恭喜！你結婚了！\n")
        
        d_h <- d_h + 10
        d_e <- d_e + 3
        d_w <- d_w - 5
        show_change("結婚", 10, 0, 3, -5)
        
      } else {
        
        cat("你選擇不結婚。\n")
        show_change("不結婚", 0, 0, 0, 0)
      }
      
      # ------------------------------------------------------
      # 10-2. 是否生小孩
      # ------------------------------------------------------
      
      cat("\n--- 生小孩選擇 ---\n")
      child_ans <- readline("是否生小孩？(1=生小孩，2=不生小孩)：")
      
      if (child_ans == "1") {
        
        has_child <- TRUE
        cat("恭喜！你有了小孩！\n")
        
        d_h <- d_h + 15
        d_e <- d_e - 5
        d_w <- d_w - 20
        show_change("生小孩", 15, 0, -5, -20)
        
      } else {
        
        cat("你選擇不生小孩。\n")
        show_change("不生小孩", 0, 0, 0, 0)
      }
      
      # ------------------------------------------------------
      # 10-3. 隨機抽選加薪問題
      # ------------------------------------------------------
      
      cat("\n--- 加薪問答 ---\n")
      
      questions <- c(
        "大一上的線性代數老師是誰？",
        "政大很常出現的大隻白色毛茸茸狗狗是什麼品種？"
      )
      
      answers <- c(
        "薛慧敏",
        "薩摩耶"
      )
      
      question_index <- sample(1:2, 1)
      
      cat(
        "問題：",
        questions[question_index],
        "\n"
      )
      
      user_answer <- trimws(
        readline("請輸入答案：")
      )
      
      if (
        identical(
          user_answer,
          answers[question_index]
        )
      ) {
        
        cat("回答正確！恭喜獲得加薪！\n")
        
        old_salary <- salary
        salary <- salary * 1.25  # 一般加薪題答對：年薪增加25%
        d_w <- d_w + 5
        show_change("答對加薪題目", 0, 0, 0, 5)
        
        cat(
          "原本年薪：",
          format(round(old_salary), big.mark = ","),
          " 元\n"
        )
        
        cat(
          "加薪後年薪：",
          format(round(salary), big.mark = ","),
          " 元\n"
        )
        
      } else {
        
        cat("回答錯誤，薪水維持不變。\n")
      }
      
      # ------------------------------------------------------
      # 10-4. 是否買房
      # ------------------------------------------------------
      
      cat("\n--- 買房機率判定 ---\n")
      
      house_city_key <- normalize_city(city)
      
      # 買房資料的縣市名稱
      house_city_key_all <- normalize_city(house_data$縣市)
      
      # 找出該縣市30-40歲與40-50歲的比例
      target_rows <- which(
        house_city_key_all == house_city_key &
          house_data[[2]] %in% c("30-40", "40-50")
      )
      
      if (length(target_rows) == 2) {
        
        house_probability <- mean(
          as.numeric(house_data[[3]][target_rows])
        )
        
      } else {
        
        # 若找不到縣市資料，採用全體買房比例平均
        all_rows <- which(
          house_data[[2]] %in% c("30-40", "40-50")
        )
        
        house_probability <- mean(
          as.numeric(house_data[[3]][all_rows])
        )
        
        cat("找不到該縣市資料，改採資料表整體平均比例。\n")
      }
      
      cat(sprintf(
        "你的買房機率為 %.1f%%\n",
        house_probability * 100
      ))
      
      # 隨機判定是否買房
      if (runif(1) < house_probability) {
        
        has_house <- TRUE
        cat("恭喜！你成功買房了！\n")
        
        d_h <- d_h + 10
        d_e <- d_e - 3
        d_w <- d_w + 10
        show_change("成功買房", 10, 0, -3, 10)
        
      } else {
        
        cat("這次沒有買到房子。\n")
        show_change("未買到房子", 0, 0, 0, 0)
      }
      
      # ------------------------------------------------------
      # 10-5. 更新四項指數
      # ------------------------------------------------------
      
      draw_step(
        i-1, i,
        d_h, d_k, d_e,
        d_w
      )
      
      # 35～45歲期間，每年存下加薪後年薪的20%，共10年
      salary_saving <- salary * 0.20 * 10
      cash_balance <- cash_balance + salary_saving
      cat("35～45歲薪資儲蓄（年薪20%，累積10年）：NT$ ",
          format(round(salary_saving), big.mark = ","), "\n", sep = "")
      
      # 35～45歲第一次消費機會
      shopping_event("35～45歲")
    }
    
    
    # ========================================================
    # 第11階段：45～55歲
    # ========================================================
    
    else if (i == 11) {
      
      cat("【11. 45～55歲】人生進入成熟階段！\n")
      
      d_h <- 0
      d_k <- 0
      d_e <- 0
      d_w <- 0
      
      # ------------------------------------------------------
      # 11-1. 是否離婚
      # ------------------------------------------------------
      
      cat("\n--- 婚姻選擇 ---\n")
      if (married) {
        divorce_ans <- readline("是否離婚？(1=離婚，2=維持婚姻)：")
        while (!divorce_ans %in% c("1", "2")) {
          divorce_ans <- readline("輸入錯誤，請輸入1或2：")
        }
        
        if (divorce_ans == "1") {
          married <- FALSE
          divorced <- TRUE
          cat("你選擇離婚。\n")
          d_h <- d_h - 15
          d_e <- d_e - 3
          d_w <- d_w + 5
          show_change("離婚", -15, 0, -3, 5)
        } else {
          cat("你選擇維持婚姻。\n")
          show_change("不離婚", 0, 0, 0, 0)
        }
      } else {
        cat("你目前未婚，因此本階段沒有離婚選項。\n")
        show_change("維持未婚", 0, 0, 0, 0)
      }
      
      # ------------------------------------------------------
      # 11-2. 加薪問答（沿用35～45歲模式）
      # ------------------------------------------------------
      
      cat("\n--- 加薪問答 ---\n")
      questions <- c(
        "大一上的統計學老師是誰？",
        "請問統計系系學會會長是誰？"
      )
      answers <- c("黃佳慧", "方翊庭")
      question_index <- sample(1:2, 1)
      
      cat("問題：", questions[question_index], "\n", sep = "")
      user_answer <- trimws(readline("請輸入答案："))
      
      if (identical(user_answer, answers[question_index])) {
        cat("回答正確！恭喜獲得加薪！\n")
        old_salary <- salary

        # 系學會會長題答對給予更高的加薪幅度
        if (question_index == 2) {
          raise_rate <- 0.40
          cat("答對系學會會長題！表現特別優秀，年薪增加40%！\n")
        } else {
          raise_rate <- 0.25
          cat("一般加薪題答對，年薪增加25%！\n")
        }

        salary <- salary * (1 + raise_rate)
        d_w <- d_w + 5
        show_change("答對加薪題目", 0, 0, 0, 5)
        cat("本次加薪幅度：", round(raise_rate * 100), "%\n", sep = "")
        cat("原本年薪：", format(round(old_salary), big.mark = ","), " 元\n", sep = "")
        cat("加薪後年薪：", format(round(salary), big.mark = ","), " 元\n", sep = "")
      } else {
        cat("回答錯誤，薪水與財富指數維持不變。\n")
        show_change("答錯加薪題目", 0, 0, 0, 0)
      }
      
      # ------------------------------------------------------
      # 11-3. 買房機率判定（沿用先前模式）
      # ------------------------------------------------------
      
      cat("\n--- 買房機率判定 ---\n")
      if (has_house) {
        # 35～45歲已經買到房子，本階段不再重複判定買房
        cat("你在35～45歲已經買到房子，本階段不再進行買房判定。\n")
        show_change("已有房子", 0, 0, 0, 0)
      } else {
        house_city_key <- normalize_city(city)
        house_city_key_all <- normalize_city(house_data$縣市)
      
        # 45～55歲以40-50歲及50-60歲資料估計
        target_rows <- which(
          house_city_key_all == house_city_key &
            house_data[[2]] %in% c("40-50", "50-60")
        )
      
        if (length(target_rows) > 0) {
          house_probability <- mean(as.numeric(house_data[[3]][target_rows]), na.rm = TRUE)
        } else {
          all_rows <- which(house_data[[2]] %in% c("40-50", "50-60"))
          house_probability <- mean(as.numeric(house_data[[3]][all_rows]), na.rm = TRUE)
          cat("找不到該縣市資料，改採資料表整體平均比例。\n")
        }
      
        cat(sprintf("你的買房機率為 %.1f%%\n", house_probability * 100))
      
        if (runif(1) < house_probability) {
          has_house <- TRUE
          cat("恭喜！你成功買房了！\n")
          d_h <- d_h + 10
          d_e <- d_e - 3
          d_w <- d_w + 10
          show_change("成功買房", 10, 0, -3, 10)
        } else {
          cat("這次沒有買到房子。\n")
          show_change("未買到房子", 0, 0, 0, 0)
        }
      }
      
      # ------------------------------------------------------
      # 11-4. 投資選擇
      # ------------------------------------------------------
      
      cat("\n--- 投資理財 ---\n")
      cat("每年投入年薪的20%，連續投資10年；剩餘80%保留作為生活支出。\n")
      cat("請選擇投資風格：\n")
      cat("1. 保守型（假設年報酬率 3%）\n")
      cat("2. 穩健型（假設年報酬率 6%）\n")
      cat("3. 積極型（假設年報酬率 9%）\n")
      
      invest_ans <- suppressWarnings(as.integer(
        readline("請輸入投資風格 (1/2/3)：")
      ))
      while (is.na(invest_ans) || !invest_ans %in% 1:3) {
        invest_ans <- suppressWarnings(as.integer(
          readline("輸入錯誤，請重新輸入 (1/2/3)：")
        ))
      }
      
      invest_rate <- c(0.03, 0.06, 0.09)[invest_ans]
      invest_name <- c("保守型", "穩健型", "積極型")[invest_ans]
      investment_style <- invest_ans
      
      if (salary > 0) {
        has_investment <- TRUE
        annual_investment <- salary * 0.20
        total_principal <- annual_investment * 10
        
        # 假設每年年底投入一次，連續投入10年
        investment_value <- sum(
          annual_investment *
            (1 + invest_rate) ^ (0:9)
        )
        
        investment_profit <- investment_value - total_principal
        investment_roi <- investment_profit / total_principal
        
        # 假設55歲時結算這10年的投資，將投資資產轉入實際存款
        cash_balance <- cash_balance + investment_value
        cat("本階段投資資產結算後轉入實際存款：NT$ ",
            format(round(investment_value), big.mark = ","), "\n", sep = "")
        
        # 依投資累積報酬率換算財富指數變化
        investment_wealth_change <- round(investment_roi * 20)
        d_w <- d_w + investment_wealth_change
        
        cat("\n你選擇：", invest_name, "\n", sep = "")
        cat(sprintf("假設年報酬率：%.0f%%\n", invest_rate * 100))
        cat("每年投入：", format(round(annual_investment), big.mark = ","), " 元\n", sep = "")
        cat("十年投入本金：", format(round(total_principal), big.mark = ","), " 元\n", sep = "")
        cat("十年後投資資產估計：", format(round(investment_value), big.mark = ","), " 元\n", sep = "")
        cat("投資損益：", format(round(investment_profit), big.mark = ","), " 元\n", sep = "")
        cat(sprintf("累積報酬率：%.1f%%\n", investment_roi * 100))
        show_change("十年投資結果", 0, 0, 0, investment_wealth_change)
      } else {
        cat("目前年薪為0元，沒有可投入的本金，因此本階段不進行投資。\n")
        show_change("未進行投資", 0, 0, 0, 0)
      }
      
      # ------------------------------------------------------
      # 11-5. 更新四項指數
      # ------------------------------------------------------
      
      draw_step(i-1, i, d_h, d_k, d_e, d_w)
      
      # 45～55歲第二次消費機會
      shopping_event("45～55歲")
    }
    
    # ========================================================
    # 第12階段：55～65歲
    # ========================================================
    
    else if (i == 12) {
      
      cat("【12. 55～65歲】恭喜你正式退休！\n")
      cat("告別職場生活，接下來好好享受退休人生。\n")
      
      # 保存退休前最後年薪，並將目前年薪設為0
      last_salary <- salary
      salary <- 0
      cat("你已經退休，目前年薪：0 元。\n")
      cat("退休前最後年薪：", format(round(last_salary), big.mark = ","), " 元\n", sep = "")
      cat("退休時目前實際存款：NT$ ",
          format(round(cash_balance), big.mark = ","), "\n", sep = "")
      if (cash_balance < 0) {
        cat("提醒：目前實際存款為負數，代表你仍有負債。\n")
      }
      
      d_h <- 0
      d_k <- 0
      d_e <- 0
      d_w <- 0
      
      # ------------------------------------------------------
      # 12-1. 依照2025年出國人次比例抽選旅遊目的地
      # ------------------------------------------------------
      
      cat("\n--- 退休出國旅遊 ---\n")
      chosen_destination <- sample(
        travel_destinations,
        size = 1,
        prob = travel_prob
      )
      cat("退休後，你決定出國旅行！\n")
      cat("根據2025年台灣國民出國目的地人次比例，你這次去了：",
          chosen_destination, "！\n", sep = "")
      travel_history <- rbind(
        travel_history,
        data.frame(
          age_stage = "55～65歲",
          destination = chosen_destination,
          stringsAsFactors = FALSE
        )
      )
      
      d_h <- d_h + 10
      d_w <- d_w - 5
      show_change("退休出國旅遊", 10, 0, 0, -5)
      
      # ------------------------------------------------------
      # 12-2. 培養退休興趣
      # ------------------------------------------------------
      
      cat("\n--- 培養退休興趣 ---\n")
      hobbies <- data.frame(
        name = c("園藝", "閱讀", "登山健行", "攝影", "樂器演奏"),
        happiness = c(8, 5, 5, 8, 10),
        knowledge = c(0, 10, 0, 5, 5),
        health = c(5, 0, 10, 0, 0)
      )
      
      for (j in seq_len(nrow(hobbies))) {
        cat(sprintf("%d. %s（幸福 %+d、知識 %+d、健康 %+d）\n",
                    j, hobbies$name[j], hobbies$happiness[j],
                    hobbies$knowledge[j], hobbies$health[j]))
      }
      
      hobby_ans <- suppressWarnings(as.integer(
        readline("請選擇一項退休興趣 (1/2/3/4/5)：")
      ))
      while (is.na(hobby_ans) || !hobby_ans %in% 1:5) {
        hobby_ans <- suppressWarnings(as.integer(
          readline("輸入錯誤，請重新選擇 (1/2/3/4/5)：")
        ))
      }
      
      chosen_hobby <- hobbies[hobby_ans, ]
      chosen_hobby_name <- as.character(chosen_hobby$name)
      cat("你決定培養「", chosen_hobby$name, "」作為退休興趣！\n", sep = "")
      
      d_h <- d_h + chosen_hobby$happiness
      d_k <- d_k + chosen_hobby$knowledge
      d_e <- d_e + chosen_hobby$health
      show_change(
        paste0("培養興趣：", chosen_hobby$name),
        chosen_hobby$happiness,
        chosen_hobby$knowledge,
        chosen_hobby$health,
        0
      )
      
      draw_step(i-1, i, d_h, d_k, d_e, d_w)
      
      # 55～65歲第三次消費機會（退休後不再累積薪資存款）
      shopping_event("55～65歲")
    }
    
    # ========================================================
    # 第13階段：65～75歲
    # ========================================================
    
    else if (i == 13) {
      
      cat("【13. 65～75歲】退休生活進入新的階段！\n")
      d_h <- 0
      d_k <- 0
      d_e <- 0
      d_w <- 0
      
      # ------------------------------------------------------
      # 13-1. 培養第二個興趣（排除55～65歲已選過的興趣）
      # ------------------------------------------------------
      
      cat("\n--- 培養第二個退休興趣 ---\n")
      hobbies <- data.frame(
        name = c("園藝", "閱讀", "登山健行", "攝影", "樂器演奏"),
        happiness = c(8, 5, 5, 8, 10),
        knowledge = c(0, 10, 0, 5, 5),
        health = c(5, 0, 10, 0, 0)
      )
      available_hobbies <- hobbies[hobbies$name != chosen_hobby_name, , drop = FALSE]
      
      for (j in seq_len(nrow(available_hobbies))) {
        cat(sprintf("%d. %s（幸福 %+d、知識 %+d、健康 %+d）\n",
                    j, available_hobbies$name[j],
                    available_hobbies$happiness[j],
                    available_hobbies$knowledge[j],
                    available_hobbies$health[j]))
      }
      
      hobby_ans_2 <- suppressWarnings(as.integer(
        readline("請選擇另一項興趣 (輸入編號)：")
      ))
      while (is.na(hobby_ans_2) || hobby_ans_2 < 1 ||
             hobby_ans_2 > nrow(available_hobbies)) {
        hobby_ans_2 <- suppressWarnings(as.integer(
          readline("輸入錯誤，請重新選擇：")
        ))
      }
      
      second_hobby <- available_hobbies[hobby_ans_2, ]
      cat("你開始培養第二項興趣：「", second_hobby$name, "」！\n", sep = "")
      d_h <- d_h + second_hobby$happiness
      d_k <- d_k + second_hobby$knowledge
      d_e <- d_e + second_hobby$health
      show_change(paste0("第二項興趣：", second_hobby$name),
                  second_hobby$happiness, second_hobby$knowledge,
                  second_hobby$health, 0)
      
      # ------------------------------------------------------
      # 13-2. 股票市場：65～70歲、70～75歲各抽選一次
      # ------------------------------------------------------
      
      cat("\n--- 股票市場波動（每五年抽選一次）---\n")
      if (!has_investment) {
        # 45～55歲沒有投入資金，股市漲跌不影響財富指數
        cat("你在45～55歲沒有進行投資，股票市場波動不影響你的財富指數。\n")
        show_change("未持有投資", 0, 0, 0, 0)
      } else {
        if (is.na(investment_style)) {
          cat("找不到先前的投資風格紀錄，這次以穩健型作為預設。\n")
          investment_style <- 2L
        }
      
        style_names <- c("保守型", "穩健型", "積極型")
        market_prob <- list(
          c(上漲 = 0.40, 持平 = 0.35, 下跌 = 0.25),
          c(上漲 = 0.40, 持平 = 0.25, 下跌 = 0.35),
          c(上漲 = 0.40, 持平 = 0.15, 下跌 = 0.45)
        )
        market_change <- matrix(
          c(5, 1, -3, 10, 1, -8, 18, 1, -15),
          nrow = 3, byrow = TRUE,
          dimnames = list(style_names, c("上漲", "持平", "下跌"))
        )
        cat("你先前選擇的投資風格：", style_names[investment_style], "\n", sep = "")
      
        for (period in c("65～70歲", "70～75歲")) {
          outcome <- sample(c("上漲", "持平", "下跌"), size = 1,
                            prob = market_prob[[investment_style]])
          change <- market_change[investment_style, outcome]
          d_w <- d_w + change
          cat(sprintf("%s：股票市場%s，財富指數 %+d。\n",
                      period, outcome, change))
        }
        show_change("十年股票市場結果", 0, 0, 0, d_w)
      }
      
      # 更新本階段興趣及市場影響（癌症事件已移到75～85歲）
      draw_step(i-1, i, d_h, d_k, d_e, d_w)
      cat("\n你順利度過65～75歲，邁向75歲。\n")
    }
    
    # ========================================================
    # 第14階段：75～85歲
    # ========================================================
    
    else if (i == 14) {
      
      cat("【14. 75～85歲】人生邁入高齡階段！\n")
      
      d_h <- 0
      d_k <- 0
      d_e <- 0
      d_w <- 0
      
      # ------------------------------------------------------
      # 14-1. 是否去養老院玩
      # ------------------------------------------------------
      
      cat("\n--- 養老院體驗 ---\n")
      cat("1. 去養老院玩（幸福 +8，健康 +3，財富 -5）\n")
      cat("2. 不去，留在家裡（指數不變）\n")
      
      home_ans <- readline("請輸入 (1/2)：")
      
      if (home_ans == "1") {
        cat("你去養老院認識了新朋友，每天下棋、聊天，生活很熱鬧！\n")
        d_h <- d_h + 8
        d_e <- d_e + 3
        d_w <- d_w - 5
        show_change("去養老院玩", 8, 0, 3, -5)
      } else {
        cat("你選擇留在家裡，享受熟悉的生活。\n")
        show_change("留在家裡", 0, 0, 0, 0)
      }
      
      # ------------------------------------------------------
      # 14-2. 志工、兼職、散步（三選一）
      # ------------------------------------------------------
      
      cat("\n--- 退休後的日常活動 ---\n")
      cat("1. 當志工（幸福 +8，知識 +3，健康 +2）\n")
      cat("2. 兼職打工（財富 +6，幸福 +2，健康 -3）\n")
      cat("3. 每天散步（健康 +8，幸福 +3）\n")
      
      act_ans <- suppressWarnings(as.integer(readline("請輸入 (1/2/3)：")))
      while (is.na(act_ans) || !act_ans %in% 1:3) {
        act_ans <- suppressWarnings(as.integer(readline("輸入錯誤，請重新輸入 (1/2/3)：")))
      }
      
      if (act_ans == 1) {
        cat("你加入社區志工隊，幫助別人也充實了自己！\n")
        d_h <- d_h + 8
        d_k <- d_k + 3
        d_e <- d_e + 2
        show_change("當志工", 8, 3, 2, 0)
      } else if (act_ans == 2) {
        cat("你找了一份輕鬆的兼職，賺點零用錢。\n")
        d_w <- d_w + 6
        d_h <- d_h + 2
        d_e <- d_e - 3
        show_change("兼職打工", 2, 0, -3, 6)
      } else {
        cat("你每天清晨到公園散步，精神越來越好。\n")
        d_e <- d_e + 8
        d_h <- d_h + 3
        show_change("每天散步", 3, 0, 8, 0)
      }
      
      # 先更新指數，再用更新後的健康值判定癌症
      draw_step(i-1, i, d_h, d_k, d_e, d_w)
      
      # ------------------------------------------------------
      # 14-3. 癌症隨機事件（機率比較高）
      # ------------------------------------------------------
      
      cancer_probability <- max(0.05, min(0.35, 0.35 - 0.003 * hea))
      cat("\n--- 健康隨機事件 ---\n")
      cat(sprintf("依照目前健康指數 %.0f，癌症事件機率為 %.1f%%。\n",
                  hea, cancer_probability * 100))
      
      if (runif(1) < cancer_probability) {
        cancer_occurred <- TRUE
        cat("\n很遺憾，你罹患癌症。\n")
        cat("由於這是遊戲設定的終止事件，人生模擬遊戲提前結束。\n")
      } else {
        cat("這次沒有觸發癌症事件，你平安度過75～85歲。\n")
      }
    }
    
    # ========================================================
    # 第15階段：85～95歲
    # ========================================================
    
    else if (i == 15) {
      
      cat("【15. 85～95歲】人生的最後一段旅程。\n")
      
      # ------------------------------------------------------
      # 15-1. 自己編遺囑
      # ------------------------------------------------------
      
      cat("\n--- 撰寫遺囑 ---\n")
      will_text <- trimws(readline("請寫下你的遺囑（想對家人或世界說的話）："))
      
      if (will_text == "") {
        will_text <- "（沒有留下任何話，一切隨緣。）"
      }
      
      cat("\n┌──────────── 遺囑 ────────────┐\n")
      cat(will_text, "\n")
      cat("立遺囑人：", playername, "\n", sep = "")
    if (!is.null(inheritance_choice)) {
      cat("遺產分配方式：", inheritance_choice, "\n", sep = "")
      cat("遺產分配金額：NT$ ",
          format(round(inheritance_amount), big.mark = ","), "\n", sep = "")
    } else if (!is.null(death_cause) && cash_balance <= 0) {
      cat("遺產分配：無可分配的正數存款。\n")
    }
      cat("└──────────────────────────────┘\n")
      cat("寫完遺囑，你心中的牽掛放下了。\n")

      # ------------------------------------------------------
      # 15-1-1. 遺產分配（僅在實際存款大於0時開放）
      # ------------------------------------------------------

      cat("\n--- 遺產分配 ---\n")
      cat("目前實際存款：NT$ ",
          format(round(cash_balance), big.mark = ","), "\n", sep = "")

      if (cash_balance > 0) {
        cat("你留下了正數存款，請選擇遺產的分配方式：\n")
        cat("1. 捐給慈善團體\n")
        cat("2. 留給親戚家人\n")
        cat("3. 送給遊戲創作者\n")

        inheritance_ans <- suppressWarnings(as.integer(
          readline("請輸入選項 (1/2/3)：")
        ))

        while (is.na(inheritance_ans) || !inheritance_ans %in% 1:3) {
          inheritance_ans <- suppressWarnings(as.integer(
            readline("輸入錯誤，請重新輸入 (1/2/3)：")
          ))
        }

        inheritance_options <- c(
          "捐給慈善團體",
          "留給親戚家人",
          "送給遊戲創作者"
        )
        inheritance_choice <- inheritance_options[inheritance_ans]
        inheritance_amount <- cash_balance

        cat("\n你選擇：", inheritance_choice, "\n", sep = "")
        cat("遺產金額：NT$ ",
            format(round(inheritance_amount), big.mark = ","), "\n", sep = "")

        if (inheritance_ans == 1) {
          cat("你的遺產將全數捐給慈善團體，讓愛延續下去。\n")
        } else if (inheritance_ans == 2) {
          cat("你的遺產將全數留給親戚家人。\n")
        } else {
          cat("<鄭弘翎、蕭瑞瑩感謝您的贈與>\n")
        }

        # 遺產完成分配後，玩家名下實際存款歸零
        cash_balance <- 0
        cat("遺產分配完成，名下剩餘實際存款：NT$ 0\n")
      } else {
        cat("因為目前實際存款未大於0，沒有可分配的遺產。\n")
        cat("本次不進行遺產分配。\n")
      }
      
      show_change("完成遺囑", 5, 0, 0, 0)
      draw_step(i-1, i, 5, 0, 0, 0)
      
      # ------------------------------------------------------
      # 15-2. 隨機分配死亡方式
      # ------------------------------------------------------
      
      cat("\n--- 人生終點 ---\n")
      death_cause <- sample(c("洗澡滑倒", "吃飯噎到", "喝水嗆到"), prob = c(0.3,0.3,0.4), size = 1)
      cat("某一天，你因為【", death_cause, "】離開了人世。\n", sep = "")
      cat("你的人生就此畫下句點。\n")
    }
    
    # --------------------------------------------------------
    # 每個階段顯示目前狀態
    # --------------------------------------------------------
    
    if (is.na(wealth)) {
      
      cat(sprintf(
        "\n目前狀態 -> 幸福：%.0f | 知識：%.0f | 健康：%.0f\n",
        hap, kno, hea
      ))
      
    } else {
      
      cat(sprintf(
        "\n目前狀態 -> 幸福：%.0f | 知識：%.0f | 健康：%.0f | 財富：%.0f\n",
        hap, kno, hea, wealth
      ))
      
      cat(
        "目前年薪：",
        format(round(salary), big.mark = ","),
        " 元\n"
      )
    }
    
    # 癌症事件觸發後，結束人生階段迴圈
    if (i == 14 && cancer_occurred) {
      break
    }
  }
  
  # ----------------------------------------------------------
  # 10. 遊戲結束
  # ----------------------------------------------------------
  
  cat("\n============================================\n")
  cat("=== 人生模擬遊戲結束！ ===\n")
  cat("玩家：", playername, "\n")
  cat("出生縣市：", city, "\n")
  
  cat(sprintf("最終幸福指數：%.0f\n", hap))
  cat(sprintf("最終知識指數：%.0f\n", kno))
  cat(sprintf("最終健康指數：%.0f\n", hea))
  
  if (!is.na(wealth)) {
    cat(sprintf("最終財富指數：%.0f\n", wealth))
  }
  
  if (cancer_occurred) {
    cat("最終結局：75～85歲期間罹患癌症，遊戲提前結束。\n")
  } else if (!is.null(death_cause)) {
    cat("最終結局：享年85～95歲，因「", death_cause, "」離世。\n", sep = "")
  } else {
    cat("最終結局：人生模擬結束。\n")
  }
  cat("目前狀態：已退休\n")
  cat(
    "退休前最後年薪：",
    format(round(if (exists("last_salary")) last_salary else salary), big.mark = ","),
    " 元\n"
  )
  cat("退休後目前年薪：0 元\n")
  
  cat("\n--- 最終實際存款 ---\n")
  cat("實際存款金額：NT$ ",
      format(round(cash_balance), big.mark = ","), "\n", sep = "")
  if (cash_balance < 0) {
    cat("目前存款為負數，代表仍有負債。\n")
  }
  
  cat("\n--- 人生重要狀態 ---\n")
  cat("目前婚姻狀態：",
      if (married) "已婚" else if (divorced) "離婚" else "未婚",
      "\n", sep = "")
  cat("是否有房子：", if (has_house) "有" else "沒有", "\n", sep = "")
  cat("是否有小孩：", if (has_child) "有" else "沒有", "\n", sep = "")
  cat("是否有寵物：", if (has_pet) "有" else "沒有", "\n", sep = "")
  
  cat("\n--- 退休旅遊紀錄 ---\n")
  if (nrow(travel_history) > 0) {
    for (j in seq_len(nrow(travel_history))) {
      cat(travel_history$age_stage[j], "：前往", travel_history$destination[j], "\n", sep = "")
    }
  } else {
    cat("尚未進行退休旅遊。\n")
  }
  
  cat("\n--- 消費紀錄 ---\n")
  if (nrow(purchase_history) > 0) {
    for (j in seq_len(nrow(purchase_history))) {
      cat(purchase_history$age_stage[j], "：", purchase_history$item[j],
          "，NT$ ", format(purchase_history$amount[j], big.mark = ","), "\n", sep = "")
    }
    cat("消費總額：NT$ ",
        format(sum(purchase_history$amount), big.mark = ","), "\n", sep = "")
  } else {
    cat("三個年齡階段都沒有購買商品。\n")
  }
  
  cat("\n--- 最後遺囑 ---\n")
  if (!is.null(will_text)) {
    cat(will_text, "\n")
    cat("立遺囑人：", playername, "\n", sep = "")
  } else {
    cat("尚未留下遺囑（遊戲在進入85～95歲前已結束）。\n")
  }
  
  cat("============================================\n")
}

# 開始遊戲
start_game()

