# ==============================================================================
# 1. โหลดข้อมูล
# ==============================================================================
library(tidyverse)
df_model <- readRDS("data/df_model.rds")       # ตัวแปรจัดกลุ่มแล้ว + total_cap + set
sev_pol  <- readRDS("data/sev_pol.rds")        # กรมธรรม์ที่เคลม (มี set)
m2       <- readRDS("models/m2_freq.rds")
test <- df_model %>% filter(set == "test")
stopifnot(!anyNA(test$total_cap))              # กรมธรรม์ไม่เคลม ต้องเป็น 0 ไม่ใช่ NA
dir.create("figures", showWarnings = FALSE)
dir.create("results", showWarnings = FALSE)
# ==============================================================================
# 2. Severity คงที่ (คำนวณจาก train เท่านั้น)
# ==============================================================================
sev_train <- sev_pol %>% filter(set == "train")
sev_const <- sum(sev_train$total_cap) / sum(sev_train$n_claims)   # ค่าเฉลี่ยยอดต่อเคลม (cap แล้ว)
sev_const
# ตัวคูณเผื่อเคลมใหญ่ที่ถูกตัดด้วย cap
ll_factor <- sum(sev_train$total) / sum(sev_train$total_cap)
ll_factor
# ==============================================================================
# 3. Pure premium ของกรมธรรม์ใน test
# ==============================================================================
test <- test %>%
  mutate(
    pred_count = predict(m2, newdata = test, type = "response"),  # เคลมที่คาด (รวม Exposure แล้ว)
    pred_loss  = pred_count * sev_const,                          # ต้นทุนเคลมที่คาด
    pure_rate  = pred_loss / Exposure                             # pure premium ต่อกรมธรรม์-ปี
  )
summary(test$pure_rate)
# ==============================================================================
# 4. ภาพรวม: ยอดเคลมรวมที่คาด vs จริง
# ==============================================================================
overall <- test %>%
  summarise(
    exposure    = sum(Exposure),
    actual_loss = sum(total_cap),
    pred_loss   = sum(pred_loss),
    actual_pp   = actual_loss / exposure,    # ต้นทุนจริงต่อกรมธรรม์-ปี
    pred_pp     = pred_loss / exposure,
    actual_over_pred = actual_loss / pred_loss
  )
print(overall)    # actual_over_pred ใกล้ 1 = ภาพรวมไม่สูง/ต่ำเกินไป
overall_actual <- overall$actual_pp
overall_pred   <- overall$pred_pp
# ==============================================================================
# 5. Lift chart เชิงตัวเงิน (decile ตาม pure premium ที่ทำนาย)
# ==============================================================================
lift_money <- test %>%
  mutate(decile = ntile(pure_rate, 10)) %>%
  group_by(decile) %>%
  summarise(
    exposure  = sum(Exposure),
    actual_pp = sum(total_cap) / sum(Exposure),
    pred_pp   = sum(pred_loss) / sum(Exposure),
    .groups   = "drop"
  ) %>%
  mutate(actual_over_pred = actual_pp / pred_pp)
print(lift_money)
p_lift <- lift_money %>%
  pivot_longer(c(actual_pp, pred_pp), names_to = "type", values_to = "loss_pp") %>%
  mutate(type = recode(type, actual_pp = "actual", pred_pp = "predicted")) %>%
  ggplot(aes(x = factor(decile), y = loss_pp, fill = type)) +
  geom_col(position = "dodge") +
  labs(x = "Predicted pure premium decile (1 = lowest)",
       y = "Claim cost per policy-year (capped)",
       fill = NULL, title = "Pure premium lift chart (test set)") +
  theme_minimal()
p_lift
ggsave("figures/lift_pure_premium.png", plot = p_lift, width = 7, height = 4, dpi = 150)

lift_ratio <- lift_money$actual_pp[10] / lift_money$actual_pp[1]
lift_ratio     # กลุ่มที่โมเดลบอกว่าแพงสุด มีต้นทุนจริงสูงกว่ากลุ่มถูกสุดกี่เท่า
# 6. ตารางสรุปตามกลุ่มลูกค้า (เล่าเชิงธุรกิจ)
# ------------------------------------------------------------------------------
test <- test %>%
  mutate(BM_bin = cut(BonusMalus2, c(49, 50, 60, 80, 100, 125, 150)))
seg_table <- function(df, var) {
  df %>%
    group_by({{ var }}) %>%
    summarise(
      exposure  = sum(Exposure),
      actual_pp = sum(total_cap) / sum(Exposure),
      pred_pp   = sum(pred_loss) / sum(Exposure),
      .groups   = "drop"
    ) %>%
    mutate(
      index_pred   = pred_pp / overall_pred,        # 1.00 = เฉลี่ยทั้งพอร์ต
      index_actual = actual_pp / overall_actual
    )
}
seg_age <- seg_table(test, DrivAge_f); print(seg_age)
seg_bm  <- seg_table(test, BM_bin);    print(seg_bm)
seg_veh <- seg_table(test, VehAge_f);  print(seg_veh)
# ==============================================================================
# 7. (ตัวเลือก) Gini จาก Lorenz curve
# ==============================================================================
# เรียงกรมธรรม์จากความเสี่ยงที่ทำนายต่ำ -> สูง แล้วดูสัดส่วนยอดเคลมสะสมเทียบ exposure สะสม
ord <- test %>%
  arrange(pure_rate) %>%
  mutate(
    cum_exp  = cumsum(Exposure) / sum(Exposure),
    cum_loss = cumsum(total_cap) / sum(total_cap)
  )
area <- sum(diff(c(0, ord$cum_exp)) * (ord$cum_loss + lag(ord$cum_loss, default = 0)) / 2)
gini <- 1 - 2 * area
gini           # ยิ่งสูง ยิ่งแยกความเสี่ยงได้ดี (0 = ไม่ต่างจากสุ่ม)
# ==============================================================================
# 8. บันทึกผลสรุปไว้ใส่ README
# ==============================================================================
saveRDS(list(sev_const = sev_const, ll_factor = ll_factor, overall = overall,
             lift_money = lift_money, lift_ratio = lift_ratio, gini = gini,
             seg_age = seg_age, seg_bm = seg_bm, seg_veh = seg_veh),
        "results/pure_premium_summary.rds")