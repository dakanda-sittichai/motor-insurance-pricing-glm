# ==========================================
# 1. โหลดแพ็กเกจ & นำเข้าข้อมูล
# ==========================================
library(tidyverse)   # รวม readr, dplyr, ggplot2 และ %>% ไว้ครบ
library(skimr)

freq <- read_csv("Downloads/freMTPL2freq.csv")
#View(freq)
glimpse(freq)
# ==========================================
# 2. เช็กค่าว่าง & ข้อมูลซ้ำ
# ==========================================
colSums(is.na(freq))                  # เช็กช่องว่าง
sum(duplicated(freq$IDpol))           # เช็กรหัสกรมธรรม์ซ้ำ
sum(duplicated(freq))                 # เช็กแถวซ้ำ
sum(duplicated(select(freq, -IDpol))) # เช็กข้อมูลเหมือนกันแต่คนละ ID
# ==========================================
# 3. ดูภาพรวมทีละตัวแปร
# ==========================================
# 3.1 ตารางสรุปค่าต่ำสุด-สูงสุด-ค่ากลางของทุกคอลัมน์
freq %>% select(-IDpol) %>% skim()
# 3.2 กราฟรวมคอลัมน์ตัวเลขทั้งหมด (ตัด IDpol ออก)
freq %>%
  select(where(is.numeric), -IDpol) %>%
  pivot_longer(everything()) %>%
  ggplot(aes(value)) +
  geom_histogram(bins = 40, fill = "steelblue") +
  facet_wrap(~name, scales = "free") +
  theme_minimal()
# 3.3 กราฟรวมคอลัมน์ข้อความทั้งหมด (แนวนอน ชื่อจะได้ไม่ทับกัน)
freq %>%
  select(where(is.character) | where(is.factor)) %>%
  pivot_longer(everything()) %>%
  count(name, value) %>%
  ggplot(aes(x = n, y = value)) +
  geom_col(fill = "darkorange") +
  facet_wrap(~name, scales = "free") +
  theme_minimal()
# 3.4 นับจำนวนเคลม ClaimNb ทีละค่า (เพราะคนส่วนใหญ่เป็น 0 ในกราฟเลยมองยาก)
freq %>% count(ClaimNb) %>% mutate(pct = round(n / sum(n) * 100, 4))
# ==========================================
# 4. เช็กค่าที่ดูแปลก ๆ (ดูไว้ก่อน ยังไม่ลบ/แก้ข้อมูล)
# ==========================================
#ใช้ quantile คำนวนเกณฑ์
quantile(freq$DrivAge, c(.001, .999))
quantile(freq$BonusMalus, c(.999))
freq %>%
  summarise(
    exposure_le_0  = sum(Exposure <= 0),    # ความคุ้มครอง <= 0 (ไม่ควรมี)
    exposure_gt_1  = sum(Exposure > 1),     # คุ้มครองเกิน 1 ปี
    claim_gt_4     = sum(ClaimNb > 4),      # เคลมเกิน 4 ครั้ง
    veh_age_gt_30  = sum(VehAge > 30),      # รถเก่าเกิน 30 ปี
    driv_age_gt_90 = sum(DrivAge > 90),     # คนขับอายุเกิน 90 ปี
    bm_gt_150      = sum(BonusMalus > 150)  # คะแนนความเสี่ยงสูงมาก
  )
# เปิดดูแถวที่สงสัยจริง ๆ
freq %>% filter(ClaimNb > 4)
freq %>% filter(VehAge >= 99) %>% count(VehAge)
freq %>% filter(DrivAge >= 89) %>% count(DrivAge) # Percentile 99.9%
freq %>% filter(BonusMalus >= 132) %>% count(BonusMalus) %>% print(n = 50) # Percentile 99.9%
# ==========================================
# 5. ดูว่าตัวแปร X ตัวไหน “มีผลต่อการเคลม”
# (ClaimNb / Exposure × 100) คืออัตราการเคลม
# ==========================================
area_tbl <- freq %>%
  group_by(Area) %>%
  summarise(
    policies   = n(),
    exposure   = round(sum(Exposure), 1),
    claim_freq = sum(ClaimNb) / sum(Exposure) * 100,
    .groups    = "drop"
  )

print(area_tbl)  # เห็นจำนวนคนและ Exposure ก่อนอ่านกราฟ
overall_freq <- sum(freq$ClaimNb) / sum(freq$Exposure) * 100
ggplot(area_tbl, aes(x = Area, y = claim_freq)) +
  geom_col(fill = "steelblue") +
  geom_hline(yintercept = overall_freq, linetype = "dashed", color = "red") +
  labs(title = "Claim Frequency by Area", y = "Claims per 100 Policy-Years") +
  theme_minimal()
# ==========================================
dir.create("data", showWarnings = FALSE)
saveRDS(freq, "data/freq_step1.rds")