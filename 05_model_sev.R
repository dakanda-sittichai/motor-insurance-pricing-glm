# ==============================================================================
# 1. โหลดข้อมูล
# ==============================================================================
library(tidyverse)
sev_pol  <- readRDS("data/sev_pol.rds")
df_model <- readRDS("data/df_model.rds")   # ตัวแปรที่จัดกลุ่มแล้ว และ baseline เดียวกับ frequency

model_vars <- c("DrivAge_f", "VehAge_f", "VehPower_f", "VehGas",
                "Area", "BonusMalus2", "LogDensity", "VehBrand", "Region")
# เอาเฉพาะคอลัมน์ยอดเคลมจาก sev_pol (ตัดคอลัมน์ดิบที่ชื่อซ้ำกับ df_model ออกก่อน join)
sev_data <- sev_pol %>%
  select(IDpol, n_claims, total, total_cap, avg_sev, avg_sev_cap, set) %>%
  inner_join(df_model %>% select(IDpol, all_of(model_vars)), by = "IDpol")

nrow(sev_data); table(sev_data$set)
summary(sev_data$avg_sev_cap)
train_s <- sev_data %>% filter(set == "train")
test_s  <- sev_data %>% filter(set == "test")
# ==============================================================================
# 2. เช็กว่า test ไม่มีระดับของตัวแปรหมวดหมู่ที่ train ไม่มี
# ==============================================================================
for (v in c("DrivAge_f", "VehAge_f", "VehPower_f", "VehGas", "Area", "VehBrand", "Region")) {
  miss <- setdiff(unique(as.character(test_s[[v]])), unique(as.character(train_s[[v]])))
  if (length(miss) > 0) cat(v, ": ระดับที่ test มีแต่ train ไม่มี =", miss, "\n")
}
# s0: baseline
s0 <- glm(avg_sev_cap ~ 1, family = Gamma(link = "log"),
          weights = n_claims, data = train_s)

# s1: ตัวแปรหลักที่คาดว่ามีผลต่อยอดต่อเคลม
s1 <- glm(avg_sev_cap ~ DrivAge_f + VehAge_f + VehPower_f + VehGas,
          family = Gamma(link = "log"), weights = n_claims, data = train_s)

# s2: เพิ่มตัวแปร Area + LogDensity + BonusMalus2
s2 <- glm(avg_sev_cap ~ DrivAge_f + VehAge_f + VehPower_f + VehGas +
            Area + LogDensity + BonusMalus2,
          family = Gamma(link = "log"), weights = n_claims, data = train_s)
AIC(s0, s1, s2)
# ==============================================================================
# 4. ประเมินบน test (Gamma deviance ถ่วงน้ำหนัก ยิ่งต่ำยิ่งดี)
# ==============================================================================
gamma_dev <- function(y, mu, w) 2 * sum(w * (-log(y / mu) + (y - mu) / mu)) / sum(w)
sapply(list(s0 = s0, s1 = s1, s2 = s2), function(m) {
  mu <- predict(m, newdata = test_s, type = "response")
  gamma_dev(test_s$avg_sev_cap, mu, test_s$n_claims)
})
summary(s2)$dispersion      # ค่า dispersion ของ Gamma 
summary(s2)                 # ดูนัยสำคัญของตัวแปร ตัวไหนไม่ช่วย ลองตัดออกเป็น s3
# คัดกรองตัวแปรเพื่อสร้าง s3
vars <- c("DrivAge_f", "VehAge_f", "VehPower_f", "VehGas", "Area", "LogDensity", "BonusMalus2")
rmse_w <- function(y, mu, w) sqrt(weighted.mean((y - mu)^2, w))
res <- t(sapply(vars, function(v) {
  m  <- glm(as.formula(paste("avg_sev_cap ~", v)), family = Gamma(link = "log"),
            weights = n_claims, data = train_s)
  mu <- predict(m, newdata = test_s, type = "response")
  c(dev  = gamma_dev(test_s$avg_sev_cap, mu, test_s$n_claims),
    rmse = rmse_w(test_s$avg_sev_cap, mu, test_s$n_claims))
}))
# baseline ไว้เทียบ
mu0 <- predict(s0, newdata = test_s, type = "response")
rbind(s0 = c(dev  = gamma_dev(test_s$avg_sev_cap, mu0, test_s$n_claims),
             rmse = rmse_w(test_s$avg_sev_cap, mu0, test_s$n_claims)),
      res)
summary(test_s$avg_sev_cap)    # ดูว่ามียอดเล็กมากหรือยอดสูงมากมาถ่วงไหม
# ==============================================================================
# 5. ตรวจว่าทำนายตรงกับของจริง
# ==============================================================================
test_s$pred_sev <- predict(s2, newdata = test_s, type = "response")
ave_check_sev <- function(df, var) {
  df %>% group_by({{ var }}) %>%
    summarise(claims    = sum(n_claims),
              actual    = sum(total_cap) / sum(n_claims),
              predicted = sum(pred_sev * n_claims) / sum(n_claims),
              .groups = "drop")
}
ave_check_sev(test_s, DrivAge_f) %>% print()
ave_check_sev(test_s, VehAge_f)  %>% print()
ave_check_sev(test_s, VehPower_f) %>% print()
# Decile lift (เรียงตามยอดเคลมที่ทำนาย)
lift_s <- test_s %>%
  mutate(decile = ntile(pred_sev, 10)) %>%
  group_by(decile) %>%
  summarise(claims    = sum(n_claims),
            actual    = sum(total_cap) / sum(n_claims),
            predicted = sum(pred_sev * n_claims) / sum(n_claims),
            .groups = "drop")
print(lift_s)
lift_s$actual[10] / lift_s$actual[1]
# ==============================================================================
# 6. ตัวคูณเบี้ย และบันทึกโมเดล
# ==============================================================================
round(exp(coef(s2)), 3)
saveRDS(s2, "models/s2_sev.rds")

