# 時間序列
library(readxl)
library(zoo)
library(tseries)
library(forecast)
# GARCH
library(rugarch)
library(rmgarch)
library(tidyr)
library(tidyverse)
# 機器學習# tidyr機器學習
library(caret)
library(randomForest)
library(xgboost)
library(class)
library(rpart)
library(glmnet)
library(e1071)
# 深度學習
library(reticulate)
py_require("tensorflow")
py_module_available("tensorflow")
library(tensorflow)
library(keras)
tf$config$list_physical_devices()
library(dplyr)
library(stringr)
library(lubridate)
library(ggplot2)
library(reshape2)
library(Metrics)
library(car)
library(ggcorrplot)
library(moments)
df1=read_excel("C:/Users/user/Downloads/長榮.xlsx",skip = 3,col_names = FALSE)
df2=read_excel("C:/Users/user/Downloads/陽明.xlsx",skip = 3,col_names = FALSE)
df3=read_excel("C:/Users/user/Downloads/萬海.xlsx",skip = 3,col_names = FALSE)
df4=read_excel("C:/Users/user/Documents/月CPI.xlsx")
df5=read_excel("C:/Users/user/Downloads/國發會PMI.xlsx")
df6=read_excel("C:/Users/user/Downloads/美國PMI.xlsx")
df7=read_excel("C:/Users/user/Downloads/oil.xlsx")
df1=df1[,c(1,6,8)]
df2=df2[,c(1,6,8)]
df3=df3[,c(1,6,8)]

# --- 1. 資料讀取與日期標準化 ---
# 處理航運股日期 (23M12 格式)
fix_date_shipping <- function(df, value_col){
  df %>%
    mutate(
      year  = 2000 + as.numeric(str_sub(...1, 1, 2)),
      month = as.numeric(str_sub(...1, 4, 5)),
      date  = as.Date(paste(year, month, "01", sep = "-"))
    ) %>%
    arrange(date) %>%
    select(date, value = {{ value_col }})
}

ret1 <- fix_date_shipping(df1, ...8) # 長榮
ret2 <- fix_date_shipping(df2, ...8) # 陽明
ret3 <- fix_date_shipping(df3, ...8) # 萬海

# 處理各類經濟指標
cpi_data <- df4 %>% mutate(date = as.Date(date)) %>% select(date, cpi)
pmi_tw   <- df5 %>% mutate(date = as.Date(paste0(...1, "-01"))) %>% select(date, tw_pmi = 製造業PMI)
pmi_us   <- df6 %>% mutate(date = as.Date(...1)) %>% select(date, us_pmi = PMI全球擴散指數)
oil_data <- df7 %>% mutate(date = as.Date(Date, format = "%m/%d/%Y")) %>% arrange(date) %>%
  mutate(oil_tw = (Value * rate) / 159) %>%mutate(oil_change = (oil_tw / lag(oil_tw, 1)) - 1) %>% 
  select(date, oil = oil_change) %>%drop_na()
# 合併所有資料
data_all <- ret1 %>%
  rename(ret1 = value) %>%
  inner_join(ret2 %>% rename(ret2 = value), by = "date") %>%
  inner_join(ret3 %>% rename(ret3 = value), by = "date") %>%
  inner_join(cpi_data, by = "date") %>%
  inner_join(pmi_tw, by = "date") %>%
  inner_join(pmi_us, by = "date") %>%
  inner_join(oil_data, by = "date") %>%
  arrange(date)
# 定義要檢定的股票欄位
stocks <- c("ret1", "ret2", "ret3")

# 建立一個空清單儲存結果
test_results <- list()

for(s in stocks) {
  x <- na.omit(data_all[[s]])
  
  adf_res <- adf.test(x)
  kpss_res <- kpss.test(x)
  jb_res <- jarque.bera.test(x)
  
  # 新增：計算超額峰度 (超過 0 即為厚尾)
  ex_kurt <- kurtosis(x) - 3 
  # 新增：計算偏態 (看資料歪哪邊)
  skew_val <- skewness(x)
  
  test_results[[s]] <- tibble(
    Stock = s,
    ADF_p = adf_res$p.value,
    JB_p = jb_res$p.value,
    Skewness = skew_val,
    Excess_Kurtosis = ex_kurt,
    Result = ifelse(ex_kurt > 0, "厚尾 (Leptokurtic)", "非厚尾")
  )
}

# 合併結果表格
final_summary <- bind_rows(test_results)
print(final_summary)
#白噪音假設
check_white_noise <- function(data, column_name) {
  series <- na.omit(data[[column_name]])
  
  # 執行 Ljung-Box 檢定
  # lag 通常設定為 log(n) 或 10，這裡設定 10 
  lb_test <- Box.test(series, lag = 10, type = "Ljung-Box")
  
  return(tibble(
    Stock = column_name,
    LB_Statistic = lb_test$statistic,
    p_value = lb_test$p.value,
    Is_White_Noise = ifelse(lb_test$p.value > 0.05, "Yes (Accept H0)", "No (Reject H0)")
  ))
}

# 對三支股票執行檢定
wn_results <- map_dfr(c("ret1", "ret2", "ret3"), ~check_white_noise(data_all, .x))


print(wn_results)
# --- 2. 共線性檢查 (Collinearity Check) ---
exog_vars <- data_all %>% select(tw_pmi, us_pmi, oil, cpi)

# 2.1 外生變數相關係數矩陣
cor_matrix <- cor(exog_vars)
cat("外生變數相關係數矩陣：\n")
print(cor_matrix)

# 2.2 VIF 檢查 (建立線性模型輔助)
vif_check <- lm(ret1 ~ tw_pmi + us_pmi + oil + cpi, data = data_all)
cat("\n外生變數 VIF 值 (大於 10 需注意)：\n")
print(vif(vif_check))
#外生變數與股票報酬的相關係數矩陣
cor_data <- data_all[, c("ret1", "ret2", "ret3", "tw_pmi", "us_pmi", "oil", "cpi")]
colnames(cor_data) <- c("長榮(ret1)", "陽明(ret2)", "萬海(ret3)", 
                        "台灣PMI", "美國PMI", "油價(Oil)", "台灣CPI")
# 計算相關係數矩陣
corr_matrix <- cor(cor_data, use = "pairwise.complete.obs")

# 繪製熱圖
ggcorrplot(corr_matrix, 
           hc.order = FALSE,      # 關閉自動排序，確保照著你定義的 7 個變數順序排列
           type = "lower",        # 顯示下三角
           outline.col = "white",
           lab = TRUE,            # 顯示數字
           lab_size = 3, 
           method = "circle", 
           colors = c("#6D9EC1", "white", "#E46726"), 
           title = "航運報酬率與外生變數相關係數矩陣") +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1))
# --- 3. DCC-GARCH 動態相關性分析 ---
# 準備報酬率矩陣
# 篩選 2014-2022 數據
train_df <- data_all %>% filter(year(date) >= 2014 & year(date) <= 2022)
R_train  <- as.matrix(train_df[, c("ret1", "ret2", "ret3")])
uspec <- ugarchspec(variance.model = list(garchOrder = c(1,1)),
                    
                    mean.model = list(armaOrder = c(0,0)),
                    
                    distribution.model = "norm")

mspec <- multispec(replicate(3, uspec))

dcc_spec <- dccspec(uspec = mspec, dccOrder = c(1,1), distribution = "mvnorm")
# 重新擬合模型 (只針對 2014-2022)
dcc_fit_train <- dccfit(dcc_spec, data = R_train)

# 提取相關係數 (3D Array)
dcc_corr_train <- rcor(dcc_fit_train)

# 建立 Data Frame
df_corr_plot <- data.frame(
  date    = train_df$date,
  EVG_YML = dcc_corr_train[1, 2, ],
  EVG_WAN = dcc_corr_train[1, 3, ],
  YML_WAN = dcc_corr_train[2, 3, ]
)
df_long <- melt(df_corr_plot, id.vars = "date")

ggplot(df_long, aes(x = date, y = value, color = variable)) +
  geom_line(size = 0.8, alpha = 0.8) +
  scale_color_manual(
    values = c("EVG_YML" = "#0072B2", "EVG_WAN" = "#D55E00", "YML_WAN" = "#009E73"),
    labels = c("長榮 vs 陽明", "長榮 vs 萬海", "陽明 vs 萬海")
  ) +
  labs(
    title = "航運三雄動態相關性分析 (2014-2022)",
    subtitle = "使用 DCC-GARCH 模型觀測產業聯動趨勢",
    x = "年份", 
    y = "動態相關係數",
    color = "對比組合"
  ) +
  # 建議加入 0.5 參考線，觀察何時從弱相關變強相關
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "gray50") +
  theme_minimal() +
  theme(legend.position = "bottom")
# --- 4. 滾動式預測 (Rolling One-step-ahead Forecast) ---
# 1. 建立包含新變數的滯後項 (Lag 1)
ml_data <- data_all %>%
  mutate(
    # 報酬率落後項
    ret1_lag1 = lag(ret1, 1),
    ret1_lag2 = lag(ret1, 2),
    ret2_lag1 = lag(ret2, 1),
    ret3_lag1 = lag(ret3, 1),
    # 總體經濟變數落後項
    tw_pmi_lag1 = lag(tw_pmi, 1),
    us_pmi_lag1 = lag(us_pmi, 1),
    oil_lag1    = lag(oil, 1),
    cpi_lag1    = lag(cpi, 1)
  ) %>%
  drop_na()

# 2. 定義統一特徵矩陣 x_matrix
# 這裡包含了兩國PMI、油價與CPI，共 8 個特徵
x_matrix <- ml_data %>%
  dplyr::select(
    ret1_lag1, ret1_lag2, ret2_lag1, ret3_lag1,
    tw_pmi_lag1, us_pmi_lag1, oil_lag1, cpi_lag1
  ) %>%
  as.matrix()

# 3. 定義目標列表
target_list <- list(
  ret1 = "長榮",
  ret2 = "陽明",
  ret3 = "萬海"
)
# 設定滾動視窗大小（例如 12 個月）
window_v <- 12

# 計算滾動波動率 (Standard Deviation)
# 使用 zoo 套件的 rollapply
ml_data$vol1 <- rollapply(ml_data$ret1, width = window_v, FUN = sd, fill = NA, align = "right")
ml_data$vol2 <- rollapply(ml_data$ret2, width = window_v, FUN = sd, fill = NA, align = "right")
ml_data$vol3 <- rollapply(ml_data$ret3, width = window_v, FUN = sd, fill = NA, align = "right")

df_vol_plot <- ml_data %>%
  filter(date <= as.Date("2022-12-31")) %>%              
  select(date, vol1, vol2, vol3) %>%                     
  drop_na(vol1, vol2, vol3)
# 轉換為長格式以便繪圖
df_vol_long <- melt(df_vol_plot, id.vars = "date")

# 繪製滾動波動率圖
ggplot(df_vol_long, aes(x = date, y = value, color = variable)) +
  geom_line(linewidth = 1) +  # 新版 ggplot 建議使用 linewidth 代替 size
  scale_color_manual(
    values = c("vol1" = "blue", "vol2" = "red", "vol3" = "green"),
    labels = c("長榮波動率", "陽明波動率", "萬海波動率")
  ) +
  labs(
    title = "航運三雄滾動波動率分析 (2014-2022)",
    subtitle = "12個月滾動標準差，反映樣本內歷史風險走勢",
    x = "年份", 
    y = "標準差 (Volatility)",
    color = "股票名稱"
  ) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") + # 讓 X 軸年份標示更清楚
  theme_bw() +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank() # 移除細網格讓圖表更專業
  )
# ARIMAX 外生變數對齊矩陣 (當期)
exog_arimax <- as.matrix(ml_data %>% select(tw_pmi, us_pmi, oil, cpi))
#判斷外生變數是否影響報酬率
impact_summary <- list()

for(s in names(target_list)) {
  cat("\n--- ", target_list[[s]], " ARIMAX 影響力分析 ---\n")
  
  # 建立完整模型（使用全部 ml_data 資料）
  fit <- auto.arima(ml_data[[s]], xreg = exog_arimax, seasonal = FALSE)
  
  # 提取係數、標準誤與 P 值
  coef_test <- lmtest::coeftest(fit)
  print(coef_test)
  
  impact_summary[[s]] <- coef_test
}
# A. ARIMAX Rolling Function
rolling_arimax <- function(y, exog_arimax, window_size = 108) {
  n <- length(y)
  fc <- rep(NA, n)
  for (i in (window_size + 1):n) {
    train_idx <- 1:(i - 1)
    try({
      # 使用當期外生變數進行訓練與預測
      fit <- auto.arima(y[train_idx], xreg = exog_arimax[train_idx, ], seasonal = FALSE)
      pred <- forecast(fit, xreg = matrix(exog_arimax[i, ], nrow = 1))
      fc[i] <- as.numeric(pred$mean)
    }, silent = TRUE)
  }
  return(fc)
}

# B. XGBoost Rolling Function
rolling_xgb <- function(y, x, window_size = 108) {
  n <- length(y)
  fc <- rep(NA, n)
  for (i in (window_size + 1):n) {
    train_idx <- 1:(i - 1)
    dtrain <- xgb.DMatrix(data = x[train_idx, ], label = y[train_idx])
    fit <- xgb.train(data = dtrain, nrounds = 100, objective = "reg:squarederror", 
                     learning_rate = 0.05, verbose = 0)
    fc[i] <- predict(fit, matrix(x[i, ], nrow = 1))
  }
  return(fc)
}

# C. LSTM Rolling Function
rolling_lstm <- function(y, x, window_size = 108, epochs = 30) {
  library(keras)
  library(reticulate) # 確保載入，用於強制型別轉換
  np <- import("numpy") # 匯入 Python 的 numpy
  n <- length(y)
  fc <- rep(NA, n)
  pb <- txtProgressBar(min = window_size + 1, max = n, style = 3)
  for (i in (window_size + 1):n) {
    train_idx <- (i - window_size):(i - 1)
    x_train_raw <- x[train_idx, , drop = FALSE]
    y_train_raw <- as.numeric(y[train_idx])
    x_train <- array(as.numeric(x_train_raw), dim = c(nrow(x_train_raw), 1, ncol(x)))
    x_train <- np$array(x_train, dtype = "float32") 
    y_train <- np$array(y_train_raw, dtype = "float32")
    model <- keras_model_sequential()
    model$add(layer_lstm(units = 32, input_shape = c(1, ncol(x)), activation = "relu"))
    model$add(layer_dense(units = 1))
    model$compile(
      optimizer = optimizer_adam(),
      loss = "mse"
    )
    model$fit(
      x = x_train, 
      y = y_train,
      epochs = as.integer(epochs),
      batch_size = as.integer(8),
      verbose = 0
    )
    x_test_raw <- array(as.numeric(x[i, ]), dim = c(1, 1, ncol(x)))
    x_test <- np$array(x_test_raw, dtype = "float32")
    pred_val <- model$predict(x_test, verbose = 0)
    fc[i] <- as.numeric(pred_val)
    #清理記憶體
    k_clear_session()
    setTxtProgressBar(pb, i)
  }
  close(pb)
  return(fc)
}
all_results <- list()

for (target_name in names(target_list)) {
  cat("\n--- 正在處理：", target_list[[target_name]], " ---\n")
  
  # 提取當前股票的目標 Y
  y_current <- ml_data[[target_name]]
  
  # 1. 執行 ARIMAX
  cat("執行 ARIMAX 滾動預測...\n")
  arimax_p <- rolling_arimax(y_current, exog_arimax)
  
  # 2. 執行 XGBoost
  cat("執行 XGBoost 滾動預測...\n")
  xgb_p <- rolling_xgb(y_current, x_matrix)
  
  # 3. 執行 LSTM (耗時較久，請耐心等候)
  cat("執行 LSTM 滾動預測...\n")
  lstm_p <- rolling_lstm(y_current, x_matrix)
  
  # 儲存結果
  all_results[[target_name]] <- data.frame(
    date   = ml_data$date,
    stock  = target_list[[target_name]],
    actual = y_current,
    ARIMAX = arimax_p,
    XGB    = xgb_p,
    LSTM   = lstm_p
  )
}
# 合併結果並移除訓練期 (NA)
final_df <- bind_rows(all_results) %>% filter(!is.na(ARIMAX))

# 計算績效摘要
performance_summary <- final_df %>%
  group_by(stock) %>%
  summarise(
    RMSE_ARIMAX = rmse(actual, ARIMAX),
    RMSE_XGB    = rmse(actual, XGB),
    RMSE_LSTM   = rmse(actual, LSTM),
    MAE_ARIMAX  = mae(actual, ARIMAX),
    MAE_XGB     = mae(actual, XGB),
    MAE_LSTM    = mae(actual, LSTM)
  )

print(performance_summary,width=Inf)


#特徵重要性
importance_results <- list()

for(i in 1:length(target_list)) {
  s <- names(target_list)[i]
  stock_label <- target_list[[s]]
  
  # 1. 準備資料與訓練模型
  dtrain <- xgb.DMatrix(data = x_matrix, label = ml_data[[s]])
  fit_xgb <- xgb.train(
    params = list(objective = "reg:squarederror", learning_rate = 0.05), 
    data = dtrain, 
    nrounds = 100, 
    verbose = 0
  )
  
  # 2. 計算特徵重要性
  importance <- xgb.importance(feature_names = colnames(x_matrix), model = fit_xgb)
  importance_results[[s]] <- importance
  
  # 3. 準備繪圖資料 (取前 5 名)
  plot_data <- importance %>%
    as.data.frame() %>%
    slice_max(order_by = Gain, n = 5) 
  
  # 4. 使用 ggplot2 繪圖
  p <- ggplot(plot_data, aes(x = reorder(Feature, Gain), y = Gain)) +
    geom_col(aes(fill = Gain), show.legend = FALSE) + # 顏色深淺隨重要性變化
    coord_flip() + # 轉為橫向圖，方便閱讀特徵名稱
    scale_fill_gradient(low = "lightblue", high = "steelblue") +
    labs(
      title = paste0(stock_label, " - 特徵重要性分析"),
      subtitle = "指標解釋：Gain (增益) 代表該特徵對模型預測準確度的貢獻比例",
      x = "重要特徵變數",
      y = "相對貢獻度 (Gain Score)",
      caption = "註：數值愈高代表該指標在股價預測中的影響力愈大"
    ) +
    theme_minimal(base_family = "STHeiti") + 
    theme(
      plot.title = element_text(face = "bold", size = 16),
      axis.text = element_text(size = 12),
      panel.grid.minor = element_blank()
    )
  print(p)
}

#LSTM結果
plot_stock <- "長榮"
compare_df <- final_df %>% filter(stock == plot_stock)

# 轉換為長格式以便 ggplot 繪圖
compare_long <- melt(compare_df, id.vars = c("date", "stock", "actual"), 
                     variable.name = "Model", value.name = "Predicted")

# 繪製整合預測圖
ggplot(compare_long, aes(x = date)) +
  geom_line(aes(y = actual, color = "實際報酬率"), size = 0.8, alpha = 0.5) +
  geom_line(aes(y = Predicted, color = Model), size = 1) +
  facet_wrap(~Model, ncol = 1) +  # 將三個模型垂直排列對比
  labs(title = paste(plot_stock, "報酬率預測對比圖"),
       subtitle = "ARIMAX vs. XGBoost vs. LSTM",
       x = "年份", y = "報酬率", color = "模型類別") +
  theme_bw() +
  theme(legend.position = "bottom")

plot_stock <- "陽明"
compare_df <- final_df %>% filter(stock == plot_stock)

# 轉換為長格式以便 ggplot 繪圖
compare_long <- melt(compare_df, id.vars = c("date", "stock", "actual"), 
                     variable.name = "Model", value.name = "Predicted")

# 繪製整合預測圖
ggplot(compare_long, aes(x = date)) +
  geom_line(aes(y = actual, color = "實際報酬率"), size = 0.8, alpha = 0.5) +
  geom_line(aes(y = Predicted, color = Model), size = 1) +
  facet_wrap(~Model, ncol = 1) +  # 將三個模型垂直排列對比
  labs(title = paste(plot_stock, "報酬率預測對比圖"),
       subtitle = "ARIMAX vs. XGBoost vs. LSTM",
       x = "年份", y = "報酬率", color = "模型類別") +
  theme_bw() +
  theme(legend.position = "bottom")

plot_stock <- "萬海"
compare_df <- final_df %>% filter(stock == plot_stock)

# 轉換為長格式以便 ggplot 繪圖
compare_long <- melt(compare_df, id.vars = c("date", "stock", "actual"), 
                     variable.name = "Model", value.name = "Predicted")

# 繪製整合預測圖
ggplot(compare_long, aes(x = date)) +
  geom_line(aes(y = actual, color = "實際報酬率"), size = 0.8, alpha = 0.5) +
  geom_line(aes(y = Predicted, color = Model), size = 1) +
  facet_wrap(~Model, ncol = 1) +  # 將三個模型垂直排列對比
  labs(title = paste(plot_stock, "報酬率預測對比圖"),
       subtitle = "ARIMAX vs. XGBoost vs. LSTM",
       x = "年份", y = "報酬率", color = "模型類別") +
  theme_bw() +
  theme(legend.position = "bottom")
