# ~ 專案設定 ----

# 載入套件
library(fst)
library(data.table)
library(lubridate)

# 建立路徑物件
path_data <- "D:/classroom/2025衛福部R軟體NHIRD分析初階課程/taiwan-nhird/data"
path_temp <- "D:/classroom/2025衛福部R軟體NHIRD分析初階課程/taiwan-nhird/temp"



### 資料整理 ----



# ~ 高齡者 ----

# 讀取健保承保檔
setwd(path_data)
dt_pop_1 <- as.data.table(read_fst("h_nhi_enrol2014.fst"))

# 使用head函數確認資料讀取樣貌
head(dt_pop_1)

# 保留身分證號(id), 性別(id_s), 出生年(id_birth_y)三個欄位
dt_pop_2 <- copy(dt_pop_1)
dt_pop_2 <- dt_pop_2[, .(id, id_s, id_birth_y = as.numeric(id_birth_y))]
head(dt_pop_2)
nrow(dt_pop_2)

# 將上面的檔案進行去重複
dt_pop_2 <- unique(dt_pop_2)
head(dt_pop_2)
nrow(dt_pop_2)

# 確認性別欄位編碼一定要是1或2
dt_pop_3 <- copy(dt_pop_2)
table(dt_pop_3$id_s)
dt_pop_3 <- dt_pop_3[id_s %in% c("1", "2")]
table(dt_pop_3$id_s)
nrow(dt_pop_3)

# 確認年齡(以2014年計算)是否有異常值
dt_pop_3 <- dt_pop_3[, `:=`(age = 2014 - id_birth_y)]
summary(dt_pop_3$age)

# 只保留65歲(含)以上的高齡族群
dt_pop_3 <- dt_pop_3[65 <= age]
summary(dt_pop_3$age)
nrow(dt_pop_3)

# 整理物件
dt_pop <- dt_pop_3

# 刪除不需要的物件並使用gc()釋放記憶體空間
rm(list = ls(pattern = "^dt_pop_"))
gc()



# ~ 糖尿病診斷與處方 ----

# 讀取門診費用檔
setwd(path_data)
dt_dm_1_diagnosis <- as.data.table(read_fst("h_nhi_opdte2014.fst"))
head(dt_dm_1_diagnosis)
nrow(dt_dm_1_diagnosis)

# 保留身分證號(id), 就醫日期(func_date), 三個診斷代碼(icd9cm_1~3)欄位以及串檔用欄位
dt_dm_1_diagnosis <- dt_dm_1_diagnosis[, .(id, func_date = ymd(func_date), icd9cm_1, icd9cm_2, icd9cm_3, hosp_id, fee_ym, appl_type, appl_date, case_type, seq_no)]
head(dt_dm_1_diagnosis)
nrow(dt_dm_1_diagnosis)

# 將所有門診費用檔與目標樣本身分證號合併取交集, 篩選目標樣本的門診費用檔
dt_dm_1_diagnosis <- merge.data.table(dt_dm_1_diagnosis, dt_pop[, .(id)], by = c("id"))
head(dt_dm_1_diagnosis)
nrow(dt_dm_1_diagnosis)

# 篩選具有糖尿病診斷的就醫紀錄
dt_dm_1_diagnosis <- dt_dm_1_diagnosis[grepl("^250", icd9cm_1) | grepl("^250", icd9cm_2) | grepl("^250", icd9cm_3)]
head(dt_dm_1_diagnosis)
nrow(dt_dm_1_diagnosis)

# 讀取藥品清單檔
setwd(path_temp)
dt_dm_1_dmrxlist <- as.data.table(read_fst("nhidruglist.fst"))
head(dt_dm_1_dmrxlist)

# 保留ATC code(atc_code), 健保代碼(drug_no)
dt_dm_1_dmrxlist <- dt_dm_1_dmrxlist[, .(atc_code, drug_no)]
head(dt_dm_1_dmrxlist)
nrow(dt_dm_1_dmrxlist)

# 去除重複
dt_dm_1_dmrxlist <- unique(dt_dm_1_dmrxlist)
head(dt_dm_1_dmrxlist)
nrow(dt_dm_1_dmrxlist)

# 篩選出糖尿病藥物健保代碼
dt_dm_1_dmrxlist <- dt_dm_1_dmrxlist[grepl("^A10", atc_code)]
head(dt_dm_1_dmrxlist)
nrow(dt_dm_1_dmrxlist)

# 讀取門診醫令檔
setwd(path_data)
dt_dm_1_order <- as.data.table(read_fst("h_nhi_opdto2014.fst"))
head(dt_dm_1_order)
nrow(dt_dm_1_order)

# 保留醫令代碼(drug_no)以及串檔用欄位
dt_dm_1_order <- dt_dm_1_order[, .(drug_no, hosp_id, fee_ym, appl_type, appl_date, case_type, seq_no)]
head(dt_dm_1_order)
nrow(dt_dm_1_order)

# 將所有門診醫令與糖尿病藥物健保代碼合併取交集, 篩選出門診糖尿病藥物處方
dt_dm_1 <- merge.data.table(dt_dm_1_order, dt_dm_1_dmrxlist, by = c("drug_no"))
head(dt_dm_1)
nrow(dt_dm_1)

# 將所有門診糖尿病診斷與門診糖尿病藥物處方合併取交集, 篩選同時具有診斷及處方的紀錄
dt_dm_1 <- merge.data.table(dt_dm_1_diagnosis, dt_dm_1, by = c("hosp_id", "fee_ym", "appl_type", "appl_date", "case_type", "seq_no"))
head(dt_dm_1)
nrow(dt_dm_1)

# 簡化欄位
dt_dm_2 <- copy(dt_dm_1)
dt_dm_2 <- dt_dm_2[, .(id, dm = 1)]
head(dt_dm_2)
nrow(dt_dm_2)

dt_dm_2 <- unique(dt_dm_2)
head(dt_dm_2)
nrow(dt_dm_2)



# 整理物件
dt_dm <- copy(dt_dm_2)

# 刪除不需要的物件並使用gc()釋放記憶體空間
rm(list = ls(pattern = "^dt_dm_"))
gc()



# ~ 合併族群總檔 ----

# 以65歲以上的高齡族群為主(all.x = T)合併糖尿病診斷檔
nrow(dt_pop)
dt_merge <- merge.data.table(dt_pop, dt_dm, by = c("id"), all.x = T)
nrow(dt_merge)

# 使用head和summary確認現在資料的型態
head(dt_merge)
summary(dt_merge)

# 若DM紀錄是NA的則把內容修改為0
dt_merge <- dt_merge[is.na(dm), `:=`(dm  = 0)]

# 使用head和summary確認修改後資料的型態
head(dt_merge)
summary(dt_merge)



### 統計分析 ----

# 高齡者總人數
nrow(dt_merge)

# DM人數次數分析
table(dt_merge$dm)

# DM盛行率
mean(dt_merge$dm == 1)

# 將整理好的資料寫到path_temp裡面儲存
setwd(path_temp)
write_fst(dt_merge, "elder_dm.fst")





### END ###