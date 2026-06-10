### BÀI THI KTHP PTDLTTC-NH - NHÓM 3 - LỚP A01
rm(list=ls())
# ==============================================================================
# ==============================================================================
# CHƯƠNG 2 – XỬ LÝ VÀ THỐNG KÊ MÔ TẢ DỮ LIỆU
# ==============================================================================
# ==============================================================================
# ── Cài đặt và nạp thư viện cần thiết ───
packages <- c("readxl", "dplyr", "ggplot2", "tidyr", "scales", "stringi", "caret", "pROC", 
              "ROCR", "corrplot", "knitr", "gridExtra", "Information")

installed <- rownames(installed.packages())

for (pkg in packages) {
  if (!pkg %in% installed) {
    install.packages(pkg, quiet = TRUE)
  }
  library(pkg, character.only = TRUE)
}
# ==============================================================================
# NẠP VÀ KIỂM TRA DỮ LIỆU
# ==============================================================================
data <- read_excel("bo 3.xlsx")

cat("\n── 1. Kích thước bộ dữ liệu ──────────────────────────\n")
cat(sprintf("  Số quan sát : %d\n", nrow(data)))
cat(sprintf("  Số biến     : %d\n", ncol(data)))

cat("\n── 2. Kiểm tra giá trị khuyết thiếu ─\n")
na_count <- colSums(is.na(data))
if (sum(na_count) == 0) {
  cat("  Không có giá trị NA trên bất kỳ cột nào.\n")
} else {
  print(na_count[na_count > 0])
}

cat("\n── 3. Kiểm tra bản ghi trùng lặp (theo customer_id) ──\n")
dup_count <- sum(duplicated(data$customer_id))
cat(sprintf("  Số bản ghi trùng: %d %s\n",
            dup_count, ifelse(dup_count == 0, "Không có trùng lặp", "")))

cat("\n── 4. Phân phối biến mục tiêu (default_12m) ──────────\n")
tb_target <- table(data$default_12m)
cat(sprintf("  Không vỡ nợ (0): %d obs (%.1f%%)\n",
            tb_target["0"], tb_target["0"] / nrow(data) * 100))
cat(sprintf("  Vỡ nợ      (1): %d obs (%.1f%%)\n",
            tb_target["1"], tb_target["1"] / nrow(data) * 100))

# ==============================================================================
# TIỀN XỬ LÝ DỮ LIỆU
# ==============================================================================
# 2.1 Chuyển biến định tính sang factor
cat_vars <- c("gender", "marital_status", "occupation_group", "employment_type", "loan_purpose")
for (v in cat_vars) { data[[v]] <- as.factor(data[[v]]) }
data$default_12m <- as.numeric(data$default_12m)
data$default_f <- factor(data$default_12m, levels = c(0, 1), labels = c("Không vỡ nợ", "Vỡ nợ"))

# 2.2 Chia tập Train / Test (stratified 70/30)
set.seed(42)
idx_default   <- which(data$default_12m == 1)
idx_nodefault <- which(data$default_12m == 0)

train_d  <- sample(idx_default,   round(0.7 * length(idx_default)))
train_nd <- sample(idx_nodefault, round(0.7 * length(idx_nodefault)))

train_idx <- c(train_d, train_nd)
data_train <- data[ train_idx, ]
data_test  <- data[-train_idx, ]

cat("\n── Kiểm tra chia tập dữ liệu ─────────────────────────\n")
cat(sprintf("  Train: %d obs | Default: %d (%.1f%%)\n",
            nrow(data_train), sum(as.numeric(as.character(data_train$default_12m))),
            mean(as.numeric(as.character(data_train$default_12m))) * 100))
cat(sprintf("  Test : %d obs | Default: %d (%.1f%%)\n",
            nrow(data_test), sum(as.numeric(as.character(data_test$default_12m))),
            mean(as.numeric(as.character(data_test$default_12m))) * 100))
# ==============================================================================
# THỐNG KÊ MÔ TẢ
# ==============================================================================
# ── Thiết lập theme đồ họa ───────────────────────────────────────────────────
theme_tinhtien <- theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 13, hjust = 0.5, color = "#1F4E79"),
    plot.subtitle = element_text(size = 10, hjust = 0.5, color = "#595959"),
    axis.title    = element_text(face = "bold", size = 10),
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    strip.text    = element_text(face = "bold")
  )

# ── Plot 1: Phân phối biến mục tiêu ──────────────────────────────────────────
p1 <- data %>%
  count(default_f) %>%
  mutate(pct = n / sum(n),
         label = paste0(n, "\n(", percent(pct, accuracy = 0.1), ")")) %>%
  ggplot(aes(x = default_f, y = n, fill = default_f)) +
  geom_col(width = 0.55, show.legend = FALSE) +
  geom_text(aes(label = label), vjust = -0.3, fontface = "bold", size = 4) +
  scale_fill_manual(values = c("Không vỡ nợ" = "#2E75B6", "Vỡ nợ" = "#C00000")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Hình 2.1. Phân phối biến mục tiêu (default_12m)",
       subtitle = "N = 1.200 | Tỷ lệ vỡ nợ: 11,1%",
       x = NULL, y = "Số quan sát") +
  theme_tinhtien
print(p1)

# Tỷ lệ vỡ nợ theo biến định tính
cat("\nTỷ lệ vỡ nợ theo nhóm nghề nghiệp:\n")
print(data %>%
        group_by(occupation_group) %>%
        summarise(N = n(), DR = paste0(round(mean(default_12m) * 100, 1), "%")) %>%
        arrange(desc(DR)))

cat("\nTỷ lệ vỡ nợ theo loại hình công việc:\n")
print(data %>%
        group_by(employment_type) %>%
        summarise(N = n(), DR = paste0(round(mean(default_12m) * 100, 1), "%")))

cat("\nTỷ lệ vỡ nợ theo mục đích vay:\n")
print(data %>%
        group_by(loan_purpose) %>%
        summarise(N = n(), DR = paste0(round(mean(default_12m) * 100, 1), "%")) %>%
        arrange(desc(DR)))

# Thống kê mô tả biến liên tục
num_vars <- c("age", "monthly_income_million", "dti_ratio",
              "late_payment_count_12m", "avg_days_past_due",
              "employment_tenure_years", "relationship_years",
              "digital_usage_score", "num_products_used", "num_open_loans")

desc_stats <- data %>% 
  dplyr::select(all_of(num_vars)) %>% 
  summarise(across(everything(), list(
    Mean   = ~ round(mean(.), 2),
    Median = ~ round(median(.), 2),
    SD     = ~ round(sd(.), 2),
    Min    = ~ round(min(.), 2),
    Max    = ~ round(max(.), 2)
  ))) %>%
  pivot_longer(everything(),
               names_to = c("Variable", ".value"),
               names_pattern = "(.+)_(Mean|Median|SD|Min|Max)")

cat("\nThống kê mô tả biến liên tục:\n")
print(desc_stats, n = Inf)

# So sánh Default vs Non-default
cat("\nSo sánh theo nhóm vỡ nợ:\n")
compare_tbl <- data %>%
  group_by(default_12m) %>%
  summarise(
    n                      = n(),
    income_mean            = round(mean(monthly_income_million), 2),
    dti_mean               = round(mean(dti_ratio), 3),
    late_pmt_mean          = round(mean(late_payment_count_12m), 2),
    dpd_mean               = round(mean(avg_days_past_due), 2),
    num_products_mean      = round(mean(num_products_used), 2),
    digital_score_mean     = round(mean(digital_usage_score), 2),
    rel_years_mean         = round(mean(relationship_years), 2),
    pct_prior_overdue      = round(mean(prior_overdue_flag) * 100, 1),
    pct_salary_account     = round(mean(salary_account_flag) * 100, 1),
    pct_restructured       = round(mean(restructured_loan_flag) * 100, 1)
  )
print(as.data.frame(compare_tbl))

# ── Plot 2: Boxplot so sánh DTI và Late Payment theo nhóm ───────────────────
p2a <- ggplot(data, aes(x = default_f, y = dti_ratio, fill = default_f)) +
  geom_boxplot(outlier.alpha = 0.3, width = 0.5, show.legend = FALSE) +
  scale_fill_manual(values = c("Không vỡ nợ" = "#2E75B6", "Vỡ nợ" = "#C00000")) +
  geom_hline(yintercept = 0.44, linetype = "dashed", color = "#C00000", linewidth = 0.7) +
  annotate("text", x = 2.4, y = 0.46, label = "Ngưỡng\nrủi ro\n0,44",
           size = 3, color = "#C00000", hjust = 0) +
  labs(title = "DTI ratio theo nhóm vỡ nợ",
       x = NULL, y = "DTI ratio") +
  theme_tinhtien

p2b <- ggplot(data, aes(x = default_f, y = late_payment_count_12m, fill = default_f)) +
  geom_boxplot(outlier.alpha = 0.3, width = 0.5, show.legend = FALSE) +
  scale_fill_manual(values = c("Không vỡ nợ" = "#2E75B6", "Vỡ nợ" = "#C00000")) +
  geom_hline(yintercept = 2, linetype = "dashed", color = "#C00000", linewidth = 0.7) +
  annotate("text", x = 2.4, y = 2.1, label = "Ngưỡng\ncảnh báo\n≥2 lần",
           size = 3, color = "#C00000", hjust = 0) +
  labs(title = "Số lần chậm TT (12m) theo nhóm vỡ nợ",
       x = NULL, y = "Số lần chậm thanh toán") +
  theme_tinhtien

p2c <- ggplot(data, aes(x = default_f, y = monthly_income_million, fill = default_f)) +
  geom_boxplot(outlier.alpha = 0.3, width = 0.5, show.legend = FALSE) +
  scale_fill_manual(values = c("Không vỡ nợ" = "#2E75B6", "Vỡ nợ" = "#C00000")) +
  labs(title = "Thu nhập tháng theo nhóm vỡ nợ",
       x = NULL, y = "Thu nhập (triệu VND)") +
  theme_tinhtien

p2d <- ggplot(data, aes(x = default_f, y = num_products_used, fill = default_f)) +
  geom_boxplot(outlier.alpha = 0.3, width = 0.5, show.legend = FALSE) +
  scale_fill_manual(values = c("Không vỡ nợ" = "#2E75B6", "Vỡ nợ" = "#C00000")) +
  labs(title = "Số sản phẩm NH theo nhóm vỡ nợ",
       x = NULL, y = "Số sản phẩm") +
  theme_tinhtien

p2_combined <- grid.arrange(p2a, p2b, p2c, p2d, ncol = 2,
                            top = "Hình 2.2. Boxplot so sánh đặc trưng chính theo nhóm vỡ nợ")
print(p2_combined)

# ==============================================================================
# PHÂN TÍCH WoE / IV
# ==============================================================================
library(dplyr)
calc_iv <- function(df, feature, target, bins = 5) {
  total_events     <- sum(df[[target]])
  total_nonevents  <- nrow(df) - total_events

  if (is.numeric(df[[feature]]) && length(unique(df[[feature]])) > 10) {
    df$bin <- tryCatch(
      cut(df[[feature]],
          breaks = unique(quantile(df[[feature]], probs = seq(0, 1, 1/bins))),
          include.lowest = TRUE),
      error = function(e) as.factor(df[[feature]])
    )
  } else {
    df$bin <- as.factor(df[[feature]])
  }
  grp <- df %>%
    group_by(bin) %>%
    summarise(
      events     = sum(.data[[target]]),
      total      = n(),
      .groups    = "drop"
    ) %>%
    mutate(
      non_events    = total - events,
      dr            = round(events / total * 100, 2),
      pct_events    = pmax(events / total_events, 1e-4),
      pct_nonevents = pmax(non_events / total_nonevents, 1e-4),
      WoE           = log(pct_events / pct_nonevents),
      IV_part       = (pct_events - pct_nonevents) * WoE
    )
  total_iv <- sum(grp$IV_part)
  strength <- case_when(
    total_iv > 0.30 ~ "Mạnh",
    total_iv > 0.10 ~ "Trung bình",
    total_iv > 0.02 ~ "Yếu",
    TRUE            ~ "Không có giá trị"
  )
  list(iv = round(total_iv, 4), strength = strength, detail = grp)
}

# Danh sách biến phân tích IV
iv_vars <- c("late_payment_count_12m", "prior_overdue_flag", "dti_ratio",
             "avg_days_past_due", "num_products_used", "salary_account_flag",
             "relationship_years", "monthly_income_million", "num_open_loans",
             "occupation_group", "restructured_loan_flag", "digital_usage_score",
             "employment_type", "dependents", "age")

iv_results <- data.frame(Variable = character(), IV = numeric(),
                         Strength = character(), stringsAsFactors = FALSE)
for (v in iv_vars) {
  res <- calc_iv(data, v, "default_12m", bins = 5)
  iv_results <- rbind(iv_results, data.frame(Variable = v, IV = res$iv,
                                              Strength = res$strength))
  cat(sprintf("  %-40s IV = %.4f  [%s]\n", v, res$iv, res$strength))
}

# ── Plot 3: IV Bar chart ──────────────────────────────────────────────────────
library(ggplot2)
p3 <- iv_results %>%
  filter(IV > 0.02) %>%
  mutate(Variable = reorder(Variable, IV),
         Color    = case_when(IV > 0.30 ~ "Mạnh",
                              IV > 0.10 ~ "Trung bình",
                              TRUE      ~ "Yếu")) %>%
  ggplot(aes(x = Variable, y = IV, fill = Color)) +
  geom_col(width = 0.85) +
  geom_hline(yintercept = c(0.10, 0.30),
             linetype = "dashed", color = c("#F4B942","#C00000")) +
  geom_text(aes(label = round(IV, 3)), hjust = -0.1, size = 3.2, fontface = "bold") +
  coord_flip() +
  scale_fill_manual(values = c("Mạnh" = "#1F4E79",
                               "Trung bình" = "#2E75B6",
                               "Yếu" = "#9DC3E6"),
                    name = "Mức độ dự báo") +
  scale_y_continuous(limits = c(0, 0.85), expand = expansion(mult = c(0, 0.1))) +
  annotate("text", x = 0.7, y = 0.105, label = "IV = 0,10", size = 3, color = "#F4B942", hjust = 0) +
  annotate("text", x = 0.7, y = 0.305, label = "IV = 0,30", size = 3, color = "#C00000", hjust = 0) +
  labs(title = "Information Value (IV) của các biến độc lập",
       subtitle = "Ngưỡng: Mạnh > 0,30 | Trung bình 0,10–0,30 | Yếu 0,02–0,10",
       x = NULL, y = "Information Value") +
  theme_tinhtien
print(p3)

# ==============================================================================
#  PHÂN TÍCH TƯƠNG QUAN
# ==============================================================================
corr_vars <- c("late_payment_count_12m", "avg_days_past_due", "dti_ratio",
               "monthly_income_million", "num_products_used",
               "relationship_years", "digital_usage_score", "default_12m")

corr_matrix <- cor(data[, corr_vars], use = "complete.obs")
cat("\nMa trận tương quan Pearson:\n")
print(round(corr_matrix, 3))

cat("\nTương quan với biến mục tiêu (default_12m), sắp xếp theo |r|:\n")
corr_target <- sort(abs(corr_matrix[, "default_12m"]), decreasing = TRUE)
print(round(corr_target, 3))

# ── Plot 4: Heatmap ma trận tương quan ───────────────────────────────────────
library(corrplot)
corr_plot_vars <- c("late_payment_count_12m", "avg_days_past_due",
                    "dti_ratio", "monthly_income_million",
                    "num_products_used", "relationship_years",
                    "digital_usage_score", "default_12m")

corr_labels <- c("Late payment",  "Avg DPD", "DTI ratio",
                 "Income",        "Num products", "Rel. years",
                 "Digital score", "Default")

corr_mat <- cor(data[, corr_plot_vars])
colnames(corr_mat) <- rownames(corr_mat) <- corr_labels

corrplot(corr_mat,
         method  = "color",
         type    = "upper",
         tl.cex  = 0.85,
         addCoef.col = "black",
         number.cex  = 0.75,
         col     = colorRampPalette(c("#C00000","white","#1F4E79"))(200),
         tl.col  = "black",
         title   = "Heatmap Ma trận tương quan Pearson (biến liên tục chính)",
         mar     = c(0, 0, 2, 0))

# ==============================================================================
# Lưu tập train/test để dùng ở Chương 3
saveRDS(data_train, "data_train.rds")
saveRDS(data_test,  "data_test.rds")
saveRDS(data,       "data_full.rds")
cat(" Đã lưu: data_train.rds, data_test.rds, data_full.rds\n")

# ==============================================================================
# ==============================================================================
# CHƯƠNG 3 – XÂY DỰNG MÔ HÌNH LOGISTIC REGRESSION VÀ CREDIT SCORECARD
# ==============================================================================
# ==============================================================================
# Nạp các thư viện cần thiết
packages <- c("readxl","dplyr","ggplot2","caret","pROC","ROCR","MASS","gridExtra","scales")
installed <- rownames(installed.packages())
for (pkg in packages) if (!pkg %in% installed) install.packages(pkg, quiet=TRUE)
library(readxl); library(dplyr); library(ggplot2); library(caret)
library(pROC);   library(ROCR);  library(MASS);   library(gridExtra); library(scales)

data_train <- readRDS("data_train.rds")
data_test  <- readRDS("data_test.rds")

# Đảm bảo default_12m là numeric
data_train$default_12m <- as.integer(as.character(data_train$default_12m))
data_test$default_12m_num <- as.integer(as.character(data_test$default_12m))

# ── 3.1 mô hình hồi quy Logistic ────────────────────────────────────────────────────────────
full_model <- glm(default_12m ~
                    dti_ratio + late_payment_count_12m + avg_days_past_due +
                    prior_overdue_flag + monthly_income_million + num_products_used +
                    salary_account_flag + relationship_years + num_open_loans +
                    digital_usage_score + restructured_loan_flag +
                    occupation_group + employment_type + loan_purpose + secured_loan_flag,
                  data=data_train, family=binomial(link="logit"))
cat("Full AIC:", round(AIC(full_model),2), "\n")

# ── 3.2 stepAIC ──────────────────────────────────────────────────────────────
step_model <- stepAIC(full_model, direction="backward", trace=FALSE)
cat("Step AIC:", round(AIC(step_model),2), "\n")
print(summary(step_model))

# Odds Ratio
print(round(exp(cbind(OR=coef(step_model), confint(step_model))),4))

# ── 3.3 Dự báo PD ────────────────────────────────────────────────────────────
pd_pred <- predict(step_model, newdata=data_test, type="response")
data_test$pd_pred <- pd_pred
cat("PD mean:", round(mean(pd_pred)*100,2), "%\n")
cat("PD median:", round(median(pd_pred)*100,2), "%\n")

# ── 3.4 Đánh giá mô hình ─────────────────────────────────────────────────────
roc_obj <- roc(data_test$default_12m_num, pd_pred)
cat("AUC:", round(auc(roc_obj),4), "\n")

pred_class <- ifelse(pd_pred >= 0.5, 1, 0)
print(confusionMatrix(factor(pred_class,levels=c(0,1)),
                      factor(data_test$default_12m_num,levels=c(0,1)),positive="1"))

# Đường cong ROC
roc_df <- data.frame(FPR=1-roc_obj$specificities, TPR=roc_obj$sensitivities)
p_roc <- ggplot(roc_df, aes(x=FPR,y=TPR)) +
  geom_line(color="#1F4E79",linewidth=1.2) +
  geom_abline(slope=1,intercept=0,linetype="dashed",color="#595959") +
  annotate("text",x=0.65,y=0.25,
           label=sprintf("AUC = 0,7433"),
           size=4,color="#1F4E79",fontface="bold") +
  labs(title="Đường cong ROC – Mô hình hồi quy Logistic",
       x="1 – Specificity (FPR)", y="Sensitivity (TPR)") +
  theme_tinhtien
print(p_roc)

# ── 3.5 Credit Scorecard ─────────────────────────────────────────────────────
# Tham số hiệu chỉnh
lo_A <- log((1-0.01)/0.01)   # ln(99)
lo_E <- log((1-0.20)/0.20)   # ln(4)
factor_val <- (800-550) / (lo_A - lo_E)   
offset_val <- 800 - factor_val * lo_A     
cat("Factor:", round(factor_val,4), "| Offset:", round(offset_val,4), "\n")

# Tính Credit Score
good_odds    <- log((1-pd_pred)/pd_pred)
credit_score <- round(offset_val + factor_val * good_odds)
data_test$credit_score <- credit_score

# Kiểm tra neo
cat("PD=1%  → Score:", round(offset_val + factor_val*log(0.99/0.01)), "\n")
cat("PD=20% → Score:", round(offset_val + factor_val*log(0.80/0.20)), "\n")
cat("Score range:", range(credit_score), "| mean:", round(mean(credit_score),1), "\n")

# Phân nhóm A-E
data_test$risk_group <- cut(credit_score,
                            breaks=c(-Inf,550,630,710,800,Inf), labels=c("E","D","C","B","A"), right=TRUE)

# Bảng tóm tắt
print(data_test %>% group_by(risk_group) %>%
        summarise(N=n(), Score_mean=round(mean(credit_score),0),
                  PD_mean=round(mean(pd_pred)*100,1),
                  DR_actual=round(mean(default_12m_num)*100,1)))

# Biểu đồ DR theo nhóm
scorecard_tbl <- data_test %>% group_by(risk_group) %>%
  summarise(N=n(), DR=round(mean(default_12m_num)*100,1), .groups="drop")

p_dr <- ggplot(scorecard_tbl, aes(x=risk_group,y=DR,fill=risk_group)) +
  geom_col(width=0.6,show.legend=FALSE) +
  geom_text(aes(label=paste0(DR,"%\n(n=",N,")")),vjust=-0.3,size=3.8,fontface="bold") +
  scale_fill_manual(values=c("A"="#1F4E79","B"="#2E75B6","C"="#F4B942","D"="#C55A11","E"="#C00000")) +
  scale_y_continuous(limits=c(0,40),expand=expansion(mult=c(0,0.1))) +
  geom_hline(yintercept=10.9,linetype="dashed",color="#595959") +
  annotate("text",x=0.7,y=11.5,label="Bình quân\n10,9%",size=3,color="#595959") +
  labs(title="Tỷ lệ vỡ nợ thực tế theo nhóm Scorecard",
       x="Nhóm rủi ro",y="Default Rate (%)") +
  theme_tinhtien
print(p_dr)

saveRDS(data_test,"data_test_scored.rds"); saveRDS(step_model,"logit_model.rds")
cat("Đã lưu: data_test_scored.rds, logit_model.rds\n")

# ==============================================================================
# ==============================================================================
# CHƯƠNG 4 – PHÂN TÍCH ĐỀ XUẤT VÀ TỐI ƯU HÓA QUYẾT ĐỊNH TÍN DỤNG
# ==============================================================================
# ==============================================================================
data_test <- readRDS("data_test_scored.rds")

# Tham số Scorecard
factor_val <- 77.9101; offset_val <- 441.9936

# ── 4.1 Đặc trưng nhóm rủi ro ────────────────────────────────────────────────
group_profile <- data_test %>%
  group_by(risk_group) %>%
  summarise(
    N               = n(),
    PD_mean         = round(mean(pd_pred) * 100, 1),
    DTI_mean        = round(mean(dti_ratio), 3),
    Income_mean     = round(mean(monthly_income_million), 1),
    LatePaymt_mean  = round(mean(late_payment_count_12m), 2),
    NumProd_mean    = round(mean(num_products_used), 2),
    SalaryAcc_pct   = round(mean(salary_account_flag) * 100, 1),
    # Quan trọng: Chuyển factor sang numeric để tính DR thực tế
    DR_actual       = round(mean(as.numeric(as.character(default_12m))) * 100, 1),
    .groups = "drop"
  )
# Tính toán đặc trưng cho Toàn bộ danh mục (Toàn test set)
total_profile <- data_test %>%
  summarise(
    risk_group      = "Toàn danh mục",
    N               = n(),
    PD_mean         = round(mean(pd_pred) * 100, 1),
    DTI_mean        = round(mean(dti_ratio), 3),
    Income_mean     = round(mean(monthly_income_million), 1),
    LatePaymt_mean  = round(mean(late_payment_count_12m), 2),
    NumProd_mean    = round(mean(num_products_used), 2),
    SalaryAcc_pct   = round(mean(salary_account_flag) * 100, 1),
    DR_actual       = round(mean(as.numeric(as.character(default_12m))) * 100, 1)
  )
# Gộp hai bảng lại với nhau
final_table <- rbind(group_profile, total_profile)
cat("\nĐặc trưng tài chính trung bình (kèm Toàn danh mục):\n")
print(as.data.frame(final_table))

# ── 4.2 Mô phỏng Optimal Cut-off ─────────────────────────────────────────────
cutoff_sim <- data.frame()
for (co in seq(0.03, 0.45, by=0.01)) {
  approved <- data_test %>% filter(pd_pred <= co)
  if (nrow(approved)==0) next
  cutoff_sim <- rbind(cutoff_sim, data.frame(
    cutoff        = co,
    score_cutoff  = round(offset_val + factor_val * log((1-co)/co)),
    approval_rate = round(nrow(approved)/nrow(data_test)*100,1),
    portfolio_dr  = round(mean(approved$default_12m_num)*100,2),
    profit        = round(
      sum(approved$estimated_interest_income_1y_million*(1-approved$pd_pred) -
            approved$pd_pred*approved$estimated_lgd_ratio*approved$current_outstanding_million) -
        nrow(approved)*2, 1)
  ))
}
cutoff_sim

opt <- cutoff_sim[which.max(cutoff_sim$profit),]
cat("\nCut-off tối ưu:\n"); print(opt)

# Biểu đồ lợi nhuận vs cut-off
p_profit <- ggplot(cutoff_sim, aes(x=cutoff*100, y=profit)) +
  geom_line(color="#1F4E79",linewidth=1.2) +
  geom_vline(xintercept=opt$cutoff*100,linetype="dashed",color="#C00000",linewidth=0.9) +
  annotate("point",x=opt$cutoff*100,y=opt$profit,color="#C00000",size=4) +
  annotate("text",x=opt$cutoff*100+1,y=opt$profit,
           label=sprintf("Tối ưu PD≤%.0f%%",opt$cutoff*100,opt$profit/1000),
           color="#C00000",size=3.5,hjust=0) +
  labs(title="Lợi nhuận kỳ vọng danh mục theo mức cut-off PD",
       x="Cut-off PD (%)",y="Lợi nhuận kỳ vọng (triệu VND)") +
  theme_tinhtien
print(p_profit)

# ── 4.3 Risk-Based Pricing ────────────────────────────────────────────────────
rbp <- data_test %>% group_by(risk_group) %>%
  summarise(N=n(), PD_mean=round(mean(pd_pred)*100,2),
            LGD_mean=round(mean(estimated_lgd_ratio),3),
            r_EL_pct=round((mean(pd_pred)*mean(estimated_lgd_ratio))/(1-mean(pd_pred))*100,2)) %>%
  mutate(rate_proposed=round(5.5+1.5+r_EL_pct+2.0,1))
print(rbp)

# ── 4.4 Baseline vs Scorecard ─────────────────────────────────────────────────
opt_co <- opt$cutoff
approved_sc <- data_test %>% filter(pd_pred <= opt_co)

cat("\nBaseline: DR=", round(mean(data_test$default_12m_num)*100,1),
    "% | Default=", sum(data_test$default_12m_num),
    "| EL=", round(sum(data_test$pd_pred*data_test$estimated_lgd_ratio*
                         data_test$current_outstanding_million),1), "tỷ\n")
cat("Scorecard: DR=", round(mean(approved_sc$default_12m_num)*100,1),
    "% | Default=", sum(approved_sc$default_12m_num),
    "| Approval=", round(nrow(approved_sc)/nrow(data_test)*100,1),
    "% | EL=", round(sum(approved_sc$pd_pred*approved_sc$estimated_lgd_ratio*
                           approved_sc$current_outstanding_million),1), "triệu\n")

# ── 4.5 Bootstrap ─────────────────────────────────────────────────────────────
set.seed(123)
B <- 1000
dr_boot_sc <- numeric(B); dr_boot_base <- numeric(B)
for (b in 1:B) {
  samp <- sample(1:nrow(data_test), nrow(data_test), replace=TRUE)
  bs   <- data_test[samp,]
  app  <- bs %>% filter(pd_pred <= opt_co)
  dr_boot_sc[b]   <- if(nrow(app)>0) mean(app$default_12m_num) else NA
  dr_boot_base[b] <- mean(bs$default_12m_num)
}
cat("DR Scorecard 95% CI: [",round(quantile(dr_boot_sc,0.025,na.rm=TRUE)*100,2),
    "–",round(quantile(dr_boot_sc,0.975,na.rm=TRUE)*100,2),"]%\n")
cat("DR Baseline  95% CI: [",round(quantile(dr_boot_base,0.025)*100,2),
    "–",round(quantile(dr_boot_base,0.975)*100,2),"]%\n")

# ==============================================================================
# 4.3 Risk-Based Pricing (Định giá dựa trên rủi ro)
# ==============================================================================
# Thiết lập các tham số chi phí (Theo nguồn [1])
COF_RATE  <- 0.055  # Chi phí vốn
OP_RATE   <- 0.015  # Chi phí vận hành
SPREAD_R  <- 0.020  # Biên lợi nhuận mục tiêu

data_test <- data_test %>%
  mutate(across(c(pd_pred, estimated_lgd_ratio, current_outstanding_million, 
                  estimated_interest_income_1y_million), 
                ~as.numeric(as.character(.x))))

# Tính toán bảng lãi suất đề xuất cho từng nhóm rủi ro
rbp_tbl <- data_test %>%
  group_by(risk_group) %>%
  summarise(
    N             = n(),
    PD_mean       = mean(pd_pred),
    LGD_mean      = mean(estimated_lgd_ratio),
    # Công thức r_EL: Phần bù rủi ro tổn thất kỳ vọng (Theo nguồn [1])
    r_EL          = (mean(pd_pred) * mean(estimated_lgd_ratio)) / (1 - mean(pd_pred)),
    # Lãi suất đề xuất (Rate Proposed)
    rate_proposed = COF_RATE + OP_RATE + r_EL + SPREAD_R,
    .groups       = "drop"
  ) %>%
  mutate(across(c(PD_mean, LGD_mean, r_EL, rate_proposed), ~round(.x * 100, 2)))

cat("\nBảng Risk-Based Pricing (Lãi suất đề xuất):\n")
print(rbp_tbl)

# Tính các chỉ tiêu tài chính
library(dplyr)
library(scales)
# Thiết lập tham số giả định
OP_COST_UNIT <- 2    # Chi phí vận hành: 2 triệu VND/hồ sơ [4]
opt_cutoff   <- 0.17

# Hàm tính toán các chỉ tiêu cho một danh mục
calc_portfolio_metrics <- function(df, label_name) {
  n_approved    <- nrow(df)
  approval_rate <- (n_approved / 360) * 100 
  
  # Chuyển Default sang số để tính toán
  df$default_num <- as.numeric(as.character(df$default_12m))
  
  n_default     <- sum(df$default_num)
  dr_actual     <- (n_default / n_approved) * 100
  
  # Tổn thất kỳ vọng (EL) = PD * LGD * EAD
  total_el      <- sum(df$pd_pred * df$estimated_lgd_ratio * df$current_outstanding_million)
  
  # Thu nhập lãi (đã điều chỉnh rủi ro PD)
  total_interest <- sum(df$estimated_interest_income_1y_million * (1 - df$pd_pred))
  
  # Lợi nhuận ròng = Thu nhập lãi - EL - Chi phí vận hành
  net_profit    <- total_interest - total_el - (n_approved * OP_COST_UNIT)
  
  # NIM = Lợi nhuận ròng / Tổng dư nợ
  total_ead     <- sum(df$current_outstanding_million)
  nim           <- (net_profit / total_ead) * 100
  
  data.frame(
    指标 = label_name,
    So_ho_so = n_approved,
    Ty_le_duyet = round(approval_rate, 1),
    So_ca_VN = n_default,
    DR_danh_muc = round(dr_actual, 1),
    Tong_EL = round(total_el, 1),
    Tong_Thu_lai = round(total_interest, 1),
    Loi_nhuan_rong = round(net_profit, 1),
    NIM_pct = round(nim, 1)
  )
}

# Tính toán kết quả cho 2 kịch bản
baseline_vals  <- as.numeric(baseline_res[1, -1])  
scorecard_vals <- as.numeric(scorecard_res[1, -1]) 
# Tạo dataframe
final_report <- data.frame(
  Chỉ_tiêu = c("Số hồ sơ phê duyệt", "Tỷ lệ phê duyệt (%)", "Số ca vỡ nợ", 
               "Tỷ lệ vỡ nợ (%)", "Tổng EL (triệu VND)", "Tổng thu nhập lãi (triệu VND)", 
               "Lợi nhuận ròng (triệu VND)", "NIM danh mục (%)"),
  Baseline  = baseline_vals,
  Scorecard = scorecard_vals,
  stringsAsFactors = FALSE
)
final_report$Cải_thiện <- final_report$Scorecard - final_report$Baseline
final_report_display <- final_report %>%
  mutate(
    Baseline  = round(Baseline, 1),
    Scorecard = round(Scorecard, 1),
    Cải_thiện = round(Cải_thiện, 1)
  )
# Hiển thị kết quả
cat("\nSo sánh hiệu quả danh mục:\n")
print(final_report_display)

# ==============================================================================
# 4.4 Bootstrap – Khoảng tin cậy 95% cho NIM
# ==============================================================================
set.seed(123) 
B <- 1000
nim_boot_score <- numeric(B)
nim_boot_base  <- numeric(B)
opt_cutoff     <- 0.17

for (b in 1:B) {
  # Lấy mẫu có hoàn lại (Bootstrap sampling)
  samp <- sample(1:nrow(data_test), nrow(data_test), replace = TRUE)
  bs   <- data_test[samp, ]
  
  # 1. Tính NIM cho Scorecard portfolio (lọc theo cut-off)
  approved <- bs %>% filter(pd_pred <= opt_cutoff)
  if (nrow(approved) > 0) {
    # Công thức NIM: (Thu nhập lãi dự kiến * Xác suất không vỡ nợ) / Dư nợ (Theo nguồn [3])
    nim_boot_score[b] <- sum(approved$estimated_interest_income_1y_million * (1 - approved$pd_pred)) / 
      sum(pmax(approved$current_outstanding_million, 1))
  }
  
  # 2. Tính NIM cho Baseline (không lọc hồ sơ)
  nim_boot_base[b] <- sum(bs$estimated_interest_income_1y_million * (1 - bs$pd_pred)) / 
    sum(pmax(bs$current_outstanding_million, 1))
}

# Tính khoảng tin cậy 95% 
ci_score <- quantile(nim_boot_score, c(0.025, 0.975))
ci_base  <- quantile(nim_boot_base,  c(0.025, 0.975))
cat(sprintf("  NIM Scorecard: %.4f [95%% CI: %.4f – %.4f]\n", 
            mean(nim_boot_score), ci_score[1], ci_score[2]))
cat(sprintf("  NIM Baseline : %.4f [95%% CI: %.4f – %.4f]\n", 
            mean(nim_boot_base), ci_base[1], ci_base[2]))

# ==============================================================================
# Trực quan hóa
# ==============================================================================
boot_df <- rbind(
  data.frame(NIM = nim_boot_score, Model = "Scorecard (cut-off=17%)"),
  data.frame(NIM = nim_boot_base,  Model = "Baseline (không lọc)")
)
p_boot <- ggplot(boot_df, aes(x = NIM, fill = Model)) +
  geom_histogram(bins = 50, alpha = 0.7, position = "identity") +
  scale_fill_manual(values = c("Scorecard (cut-off=17%)"="#1F4E79", 
                               "Baseline (không lọc)"="#C00000"), name=NULL) +
  labs(title = "Phân phối Bootstrap NIM – Scorecard vs. Baseline",
       x = "NIM ước lượng", y = "Tần suất") +
  theme_minimal()
print(p_boot)