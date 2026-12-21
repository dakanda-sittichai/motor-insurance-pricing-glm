#==========================================
# 1.โหลดข้อมูลและดูโครงสร้าง
#==========================================
library(tidyverse)
sev <- read_csv("Downloads/freMTPL2sev.csv")
glimpse(sev)
nrow(sev)
#==========================================
# 2.เช็กคุณภาพข้อมูล
#==========================================
colSums(is.na(sev))              # เช็คค่า missing
sum(sev$ClaimAmount <= 0)        # ไม่ควรมีค่า 0 หรือติดลบ
n_distinct(sev$IDpol)            # จำนวนกรมธรรม์ที่เคลม
sum(duplicated(sev))             # แถวซ้ำทั้งแถว (เคลมยอดเท่ากันได้ ไม่ใช่ error เสมอไป)
#==========================================
# 3. ดูการกระจายของ ClaimAmount
#==========================================
summary(sev$ClaimAmount)
quantile(sev$ClaimAmount, c(.5, .9, .95, .99, .999))
ggplot(sev, aes(ClaimAmount)) +
  geom_histogram(bins = 60) + scale_x_log10() + theme_minimal()  #ข้อมูลเบ้ขวา
sev %>% arrange(desc(ClaimAmount)) %>% head(20)                  # ดูเคลมสูงสุด
sev %>% count(IDpol) %>% count(n, name = "policies")             # ดูจำนวนการเคลม
#==========================================
dir.create("data", showWarnings = FALSE)
saveRDS(sev, "data/sev_step1.rds")
