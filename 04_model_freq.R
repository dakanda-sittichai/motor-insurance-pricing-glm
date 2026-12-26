# ==============================================================================
# 1. โหลดแพ็กเกจ & นำเข้าข้อมูล
# ==============================================================================
library(tidyverse)
df <- readRDS("data/df_freq.rds")
sum(df$n_claims > 4)   # check จำนวนกรมธรรม์ที่เคลมเกิน 4 ครั้ง/ปี
sum(df$Exposure > 1)   # check จำนวนกรมธรรม์ที่ระยะเวลคุ้มครองเกิน 1 ปี
df <- df %>%
  mutate(
    Exposure = pmin(Exposure, 1),
    n_claims = pmin(n_claims, 4),
    # จัดกลุ่มตัวแปร (ตัวอย่าง ปรับให้ตรงกับผล EDA ของคุณ)
    VehPower_f  = factor(pmin(VehPower, 9)),
    VehAge_f    = cut(VehAge, c(-1, 0, 5, 12, Inf)),
    DrivAge_f   = cut(DrivAge, c(17, 20, 25, 30, 40, 50, 70, Inf)),
    BonusMalus2 = pmin(BonusMalus, 150),
    LogDensity  = log(Density),
    Area        = factor(Area),
    VehBrand    = factor(VehBrand),
    VehGas      = factor(VehGas),
    Region      = factor(Region)
  )
# สร้าง baselineให้เป็นกลุ่มใหญ่จาก Max exposure
base_by_exposure <- function(df, var) {
  names(which.max(tapply(df$Exposure, df[[var]], sum)))
}

for (v in c("DrivAge_f", "VehAge_f", "VehPower_f", "VehGas", "Area", "VehBrand", "Region")) {
  df[[v]] <- relevel(factor(df[[v]]), ref = base_by_exposure(df, v))
}
train <- df %>% filter(set == "train")
test  <- df %>% filter(set == "test")
# ==============================================================================
# 2.สร้างโมเดลและเปรียบเทียบ train set
# ==============================================================================
# ดูกลุ่มอ้างอิง (Baseline) ของตัวแปรกลุ่มทั้งหมดในโมเดล
sapply(train[, c("DrivAge_f", "VehAge_f", "VehPower_f", "VehGas", "Area", "VehBrand", "Region")], 
       function(x) levels(as.factor(x))[1])
# m0: baseline
m0 <- glm(n_claims ~ 1 + offset(log(Exposure)),
          family = poisson(), data = train)

# m1: ตัวแปรหลักที่เห็นผลชัดใน EDA
m1 <- glm(n_claims ~ DrivAge_f + BonusMalus2 + VehAge_f + offset(log(Exposure)),
          family = poisson(), data = train)

# m2: เพิ่มตัวแปรอื่น
m2 <- glm(n_claims ~ DrivAge_f + BonusMalus2 + VehAge_f + VehPower_f +
            VehGas + Area + LogDensity + VehBrand + Region +
            offset(log(Exposure)),
          family = poisson(), data = train)

AIC(m0, m1, m2)
# ==============================================================================
# 3.ประเมินบน test set (deviance ยิ่งต่ำยิ่งดี )
# ==============================================================================
# ฟังก์ชันวัดความแม่นยำบนข้อมูลใหม่ (Poisson Deviance: ค่ายิ่งต่ำยิ่งแม่น)
pois_dev <- function(y, mu) {
  2 * sum(ifelse(y == 0, 0, y * log(y / mu)) - (y - mu))
}
# เทียบ Mean Poisson Deviance ของทั้ง 3 โมเดลบน Test set -> ตัวที่ต่ำสุดคือโมเดลที่เลือกใช้ (m2)
sapply(list(m0 = m0, m1 = m1, m2 = m2), function(m) {
  mu <- predict(m, newdata = test, type = "response")
  pois_dev(test$n_claims, mu) / nrow(test)
})
# เช็ก Overdispersion (Pearson Dispersion) ของทั้ง 3 โมเดล
# เกณฑ์: ควรใกล้ 1.0 ถ้า > 1.2 แสดงว่ามี Overdispersion ต้องปรับแก้ SE/p-value
disp <- function(m) sum(residuals(m, type = "pearson")^2) / m$df.residual
sapply(list(m0 = m0, m1 = m1, m2 = m2), disp)
# ปรับแก้ SE และ p-value ของ m2 ด้วย quasi-Poisson
# (ค่าสัมประสิทธิ์และค่าทำนายเท่า m2 เดิมเป๊ะ แต่ p-value เชื่อถือได้มากขึ้น)
m2_q <- update(m2, family = quasipoisson())
summary(m2_q)
# ==============================================================================
# 4.ตัวคูณเบี้ยประกัน (relativities)
# ==============================================================================
relativity <- exp(coef(m2)) # (ตัวคูณเบี้ยประกัน)
round(relativity, 3)
# ==============================================================================
# 5.ตรวจว่าโมเดลทำนายตรงกับของจริง บน test
# ==============================================================================
test$pred <- predict(m2, newdata = test, type = "response")   # จำนวนเคลมที่คาด (รวม Exposure แล้ว)

# ตารางเทียบค่าจริง vs ทำนาย ตามตัวแปรที่เลือก
ave_check <- function(df, var) {
  df %>%
    group_by({{ var }}) %>%
    summarise(
      exposure  = sum(Exposure),
      actual    = sum(n_claims) / sum(Exposure),
      predicted = sum(pred) / sum(Exposure),
      .groups = "drop"
    )
}

# กราฟเทียบ 2 เส้น
plot_ave <- function(tbl, var) {
  tbl %>%
    pivot_longer(c(actual, predicted), names_to = "type", values_to = "freq") %>%
    ggplot(aes(x = {{ var }}, y = freq, colour = type, group = type)) +
    geom_point() + geom_line() +
    labs(y = "Claims per policy-year", colour = NULL) +
    theme_minimal()
}
# ตัวแปรที่เป็นกลุ่มอยู่แล้ว
ave_check(test, DrivAge_f) %>% print()
ave_check(test, DrivAge_f) %>% plot_ave(DrivAge_f)

ave_check(test, VehAge_f) %>% plot_ave(VehAge_f)
ave_check(test, Area)     %>% plot_ave(Area)

# BonusMalus2
test <- test %>%
  mutate(BM_bin = cut(BonusMalus2, c(49, 50, 60, 80, 100, 125, 150)))
ave_check(test, BM_bin) %>% plot_ave(BM_bin)
lift <- test %>%
  mutate(pred_rate = pred / Exposure,
         decile    = ntile(pred_rate, 10)) %>%
  group_by(decile) %>%
  summarise(
    exposure  = sum(Exposure),
    actual    = sum(n_claims) / sum(Exposure),
    predicted = sum(pred) / sum(Exposure),
    .groups = "drop"
  )

print(lift)

lift %>%
  pivot_longer(c(actual, predicted), names_to = "type", values_to = "freq") %>%
  ggplot(aes(x = factor(decile), y = freq, fill = type)) +
  geom_col(position = "dodge") +
  labs(x = "Predicted risk decile (1 = lowest)", y = "Claims per policy-year",
       fill = NULL, title = "Lift chart: frequency model (test set)") +
  theme_minimal()
dir.create("figures", showWarnings = FALSE)
ggsave("figures/lift_freq.png", width = 7, height = 4, dpi = 150)
lift$actual[10] / lift$actual[1]    # กลุ่มเสี่ยงสุดเคลมจริงสูงกว่ากลุ่มเสี่ยงต่ำสุดกี่เท่า
# ==============================================================================
dir.create("models", showWarnings = FALSE)
saveRDS(m2, "models/m2_freq.rds")
saveRDS(df, "data/df_model.rds")    # df หลังจัดกลุ่มตัวแปร ใช้กับ severity ด้วย