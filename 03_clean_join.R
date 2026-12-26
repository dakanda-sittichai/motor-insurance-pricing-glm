# ==============================================================================
# 1. โหลดแพ็กเกจ & นำเข้าข้อมูล
# ==============================================================================
library(tidyverse)

freq <- readRDS("data/freq_step1.rds")
sev  <- readRDS("data/sev_step1.rds")
# ==============================================================================
# 2. เช็กเคลมกำพร้า (Orphan Claims: มีใน sev แต่ไม่มี IDpol ใน freq)
# ==============================================================================
sum(!sev$IDpol %in% freq$IDpol)    # จำนวนแถวที่หา IDpol ใน freq ไม่เจอ (195 แถว)

orphan <- sev %>%
  filter(!IDpol %in% freq$IDpol)

n_distinct(orphan$IDpol)                         # จำนวนกรมธรรม์ (6 กรมธรรม์)
summary(orphan$ClaimAmount)                      # สรุปยอดเคลมของกลุ่มนี้
sum(orphan$ClaimAmount) / sum(sev$ClaimAmount)   # สัดส่วนยอดเงิน (~1.30%)
# ==============================================================================
# 3. เทียบจำนวนเคลม (เพื่อบันทึกใน README) และนิยามจำนวนเคลมใหม่
# ==============================================================================
cmp <- sev %>%
  count(IDpol, name = "n_sev") %>%
  full_join(freq %>% select(IDpol, ClaimNb), by = "IDpol") %>%
  mutate(n_sev = replace_na(n_sev, 0))

mismatch_summary <- cmp %>% filter(n_sev != ClaimNb) %>% count(ClaimNb, n_sev)
print(mismatch_summary)
sum(cmp$n_sev != cmp$ClaimNb, na.rm = TRUE)   # จำนวนกรมธรรม์ 9,117กรมธรรม์ที่ 2 ตารางขัดแย้งกัน
# นิยามใหม่: จำนวนเคลม = เคลมที่มียอดใน sev ตัดเฉพาะ orphan
sev_clean <- sev %>% filter(IDpol %in% freq$IDpol)
# ==============================================================================
# 4. Cap ยอดเคลม (เหมือนเดิม แต่ตัดชื่อที่ติดมาด้วย unname)
# ==============================================================================
quantile(sev_clean$ClaimAmount, probs = c(0.99, 0.995, 0.999, 0.9995, 1))
cap_val <- unname(quantile(sev_clean$ClaimAmount, 0.999))

sev_clean <- sev_clean %>% mutate(ClaimAmount_cap = pmin(ClaimAmount, cap_val))

sev_clean %>% summarise(
  cap_threshold = cap_val,
  n_capped      = sum(ClaimAmount > cap_val),
  pct_amt_cut   = sum(ClaimAmount - ClaimAmount_cap) / sum(ClaimAmount) * 100
)

# ==============================================================================
# 5. สร้างตารางพร้อมทำโมเดล
# ==============================================================================
sev_agg <- sev_clean %>%
  group_by(IDpol) %>%
  summarise(n_claims = n(), total = sum(ClaimAmount),
            total_cap = sum(ClaimAmount_cap), .groups = "drop") %>%
  mutate(avg_sev = total / n_claims, avg_sev_cap = total_cap / n_claims)
freq2 <- freq %>% rename(ClaimNb_orig = ClaimNb)   # เก็บค่าเดิม กันสับสน
# Severity model: เฉพาะกรมธรรม์ที่มีเคลมที่มียอด
sev_pol <- sev_agg %>% inner_join(freq2, by = "IDpol")
# Frequency & pure premium: ทุกกรมธรรม์ ไม่มีใน sev = ไม่มีเคลมที่จ่าย = 0 จริง
df_freq <- freq2 %>%
  left_join(sev_agg, by = "IDpol") %>%
  mutate(across(c(n_claims, total, total_cap), ~ replace_na(.x, 0)))
# เช็กความถูกต้อง: ผลรวมต้องเท่ากับจำนวนแถวเคลมที่ใช้
sum(df_freq$n_claims) == nrow(sev_clean)    # ต้องได้ TRUE
# ==============================================================================
# 6. แบ่ง train/test ครั้งเดียว ใช้ร่วมกันทั้งสองโมเดล
# ==============================================================================
set.seed(2026)
df_freq <- df_freq %>%
  mutate(set = sample(c("train", "test"), n(), replace = TRUE, prob = c(.8, .2)))

sev_pol <- sev_pol %>% left_join(df_freq %>% select(IDpol, set), by = "IDpol")

saveRDS(sev_pol, "data/sev_pol.rds")
saveRDS(df_freq, "data/df_freq.rds")
