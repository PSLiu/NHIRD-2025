# ~ 專案設定 ----

# 載入套件
library(fst)
library(data.table)
library(lubridate)
library(survey)
library(tableone)
library(survival)
library(survminer)

# 建立路徑物件
path_data <- "D:/classroom/2025衛福部R軟體NHIRD分析初階課程/target-trial-emulation/data"
path_temp <- "D:/classroom/2025衛福部R軟體NHIRD分析初階課程/target-trial-emulation/temp"





### 資料篩選 ----



# ~ 篩選目標疾病 ----

# 讀取資料
setwd(path_data)
diagnosis_1 <- as.data.table(read_fst("diagnosis.fst"))
head(diagnosis_1)

# 篩選目標診斷
diagnosis_2 <- copy(diagnosis_1)

diagnosis_2 <- diagnosis_2[, `:=`(disease_type = "none")]
head(diagnosis_2)

diagnosis_2 <- diagnosis_2[grepl("^250", icd_code), `:=`(disease_type = "dm")]
diagnosis_2 <- diagnosis_2[grepl("^251[012]", icd_code), `:=`(disease_type = "hypoglycemia")]
diagnosis_2 <- diagnosis_2[grepl("^40[1-5]", icd_code), `:=`(disease_type = "htn")]
diagnosis_2 <- diagnosis_2[grepl("^585", icd_code), `:=`(disease_type = "ckd")]
diagnosis_2 <- diagnosis_2[grepl("^571", icd_code), `:=`(disease_type = "cirrhosis")]
table(diagnosis_2$disease_type)

# 保留目標診斷
diagnosis_2 <- diagnosis_2[disease_type != "none"]
table(diagnosis_2$disease_type)

# 給予門診和住院不同權重
diagnosis_3 <- copy(diagnosis_2)
diagnosis_3 <- diagnosis_3[icd_source == "op", `:=`(disease_count = 1)]
diagnosis_3 <- diagnosis_3[icd_source == "ip", `:=`(disease_count = 2)]
with(diagnosis_3, table(icd_source, disease_count))

# 診斷依照每人每日歸戶
diagnosis_4 <- copy(diagnosis_3)
diagnosis_4 <- diagnosis_4[, .(id, func_date, disease_type, icd_source, disease_count)]
diagnosis_4 <- diagnosis_4[order(id, func_date, disease_type, disease_count)]
diagnosis_4 <- unique(diagnosis_4)
head(diagnosis_4)
table(diagnosis_4$disease_type)
with(diagnosis_4, table(disease_type, disease_count))

# 整理資料
diagnosis <- copy(diagnosis_4)

rm(list = ls(pattern = "^diagnosis_"))
gc()



# ~ 篩選目標藥物 ----

# 讀取資料
setwd(path_data)
medication_1 <- as.data.table(read_fst("medication.fst"))
head(medication_1)
table(medication_1$drug_source)

# 建立藥物篩選清單
setwd(path_temp)
medication_2_list <- as.data.table(read_fst("nhidruglist.fst", columns = c("atc_code", "drug_no")))
head(medication_2_list)

# 標記藥物
medication_2_list <- medication_2_list[, `:=`(drug_type = "none")]
head(medication_2_list)

medication_2_list <- medication_2_list[grepl("^B05BA03", atc_code), `:=`(drug_type = "carbohydrates")]
medication_2_list <- medication_2_list[grepl("^A10BA", atc_code), `:=`(drug_type = "metformin")]
medication_2_list <- medication_2_list[grepl("^A10BB", atc_code), `:=`(drug_type = "su")]
medication_2_list <- medication_2_list[grepl("^A10BX0[238]", atc_code), `:=`(drug_type = "meglitinide")]
medication_2_list <- medication_2_list[grepl("^A10BF", atc_code), `:=`(drug_type = "agi")]
medication_2_list <- medication_2_list[grepl("^A10BG", atc_code), `:=`(drug_type = "tzd")]
medication_2_list <- medication_2_list[grepl("^A10BH", atc_code), `:=`(drug_type = "dpp4i")]
medication_2_list <- medication_2_list[grepl("^A10BK", atc_code), `:=`(drug_type = "sglt2i")]
medication_2_list <- medication_2_list[grepl("^A10BJ", atc_code), `:=`(drug_type = "glp1")]
medication_2_list <- medication_2_list[grepl("^A10A", atc_code), `:=`(drug_type = "insulin")]
medication_2_list <- medication_2_list[grepl("^A10BD", atc_code), `:=`(drug_type = "combinations")]
table(medication_2_list$drug_type)

medication_2_list <- medication_2_list[drug_type != "none"]
table(medication_2_list$drug_type)
nrow(medication_2_list)

# 去除重複
medication_2_list <- medication_2_list[order(atc_code, drug_no)]
medication_2_list <- unique(medication_2_list)
head(medication_2_list)
nrow(medication_2_list)

# 將總檔與目標清單合併進行篩選
medication_2 <- merge.data.table(medication_1, medication_2_list, by = c("drug_no"))
medication_2 <- medication_2[, .(id, drug_source, func_date, hosp_id, prsn_id, drug_day, drug_no, atc_code, drug_type)]
medication_2 <- medication_2[order(id, func_date)]
head(medication_2)
table(medication_2$drug_type)

# 整理資料
medication <- copy(medication_2)
head(medication)

rm(list = ls(pattern = "^medication_"))
gc()





### 資料整理 ----



# ~ 目標研究藥物 ----

# 讀取資料
txs_enroll_1 <- copy(medication)
head(txs_enroll_1)

# 4-9月處方紀錄
txs_enroll_1 <- txs_enroll_1[month(func_date) %in% c(4:9)]
table(month(txs_enroll_1$func_date))

# 門診藥物處方
txs_enroll_1 <- txs_enroll_1[drug_source == "op"]
table(txs_enroll_1$drug_source)

# 限定目標藥物
txs_enroll_1 <- txs_enroll_1[drug_type %in% c("metformin", "su")]
table(txs_enroll_1$drug_type)

# 找出每人在時間範圍內的第一筆藥物
txs_enroll_2 <- copy(txs_enroll_1)
head(txs_enroll_2)
txs_enroll_2 <- txs_enroll_2[order(id, func_date)]
txs_enroll_2 <- txs_enroll_2[, .SD[1], by = .(id)]
txs_enroll_2 <- txs_enroll_2[, .(id, index_date = func_date, index_drug = drug_type)]
head(txs_enroll_2)
table(txs_enroll_2$index_drug)

# 標記dummy
txs_enroll_3 <- copy(txs_enroll_2)
txs_enroll_3 <- txs_enroll_3[, `:=`(index_metformin = 0, index_su = 0)]
txs_enroll_3 <- txs_enroll_3[index_drug == "metformin", `:=`(index_metformin = 1)]
txs_enroll_3 <- txs_enroll_3[index_drug == "su", `:=`(index_su = 1)]
with(txs_enroll_3, table(index_drug, index_metformin))

# 資料整理
txs_enroll <- copy(txs_enroll_3)
head(txs_enroll)

txs_idlist <- copy(txs_enroll)
txs_idlist <- txs_idlist[, .(id)]

txs_anchor <- copy(txs_enroll)
txs_anchor <- txs_anchor[, .(id, index_date)]

rm(list = ls(pattern = "^txs_enroll_"))
gc()



# ~ 基本資料 ----

# 讀取資料
setwd(path_data)
idfile_1 <- as.data.table(read_fst("idfile.fst"))
head(idfile_1)

# 依照主要樣本ID篩選
idfile_2 <- copy(idfile_1)
head(idfile_2)
idfile_2 <- merge.data.table(idfile_2, txs_anchor, by = c("id"))

# 資料品管
table(idfile_2$id_s)
idfile_2 <- idfile_2[id_s %in% c("1", "2")]
table(idfile_2$id_s)

# 計算年齡
idfile_2 <- idfile_2[, `:=`(age = year(index_date) - id_birth_y)]
summary(idfile_2$age)

# 依照主要樣本ID補齊缺值
idfile_3 <- copy(idfile_2)
idfile_3 <- merge.data.table(txs_idlist, idfile_3, by = c("id"), all.x = T)
head(idfile_3)
summary(idfile_3)

idfile_3 <- idfile_3[, .(id, id_s, male = 0, age, death_occur, death_date, have_idfile = 1)]
idfile_3 <- idfile_3[id_s == "1", `:=`(male = 1)]
idfile_3 <- idfile_3[is.na(age), `:=`(have_idfile = 0)]
head(idfile_3)
summary(idfile_3)

# 資料整理
idfile <- copy(idfile_3)

# 清理空間
rm(list = ls(pattern = "^idfile_"))
gc()



# ~ 藥物適應症 ----

# 讀取資料
txs_indication_1 <- copy(diagnosis)
head(txs_indication_1)

# 限定目標診斷
table(txs_indication_1$disease_type)
txs_indication_1 <- txs_indication_1[disease_type == "dm"]
with(txs_indication_1, table(disease_type, disease_count))

# 依照主要樣本ID及index date篩選
txs_indication_2 <- copy(txs_indication_1)
txs_indication_2 <- merge.data.table(txs_anchor, txs_indication_2, by = c("id"))
head(txs_indication_2)
txs_indication_2 <- txs_indication_2[func_date <= index_date]
txs_indication_2 <- txs_indication_2[, .(dm_count = sum(disease_count)), by = .(id)]
head(txs_indication_2)
table(txs_indication_2$dm_count)

# 依照主要樣本ID補齊缺值
txs_indication_3 <- copy(txs_indication_2)
txs_indication_3 <- merge.data.table(txs_idlist, txs_indication_3, by = c("id"), all.x = T)
head(txs_indication_3)
txs_indication_3 <- txs_indication_3[is.na(dm_count), `:=`(dm_count = 0)]
txs_indication_3 <- txs_indication_3[, .(id, dm_count)]
head(txs_indication_3)
table(txs_indication_3$dm_count)

# 資料整理
txs_indication <- copy(txs_indication_3)

# 清理空間
rm(list = ls(pattern = "^txs_indication_"))
gc()



# ~ 同時使用藥物種類 ----

# 讀取資料
txs_co_antidiabetics_1 <- copy(medication)
head(txs_co_antidiabetics_1)
with(txs_co_antidiabetics_1, table(drug_type, drug_source))

# 限定門診糖尿病藥物
txs_co_antidiabetics_1 <- txs_co_antidiabetics_1[drug_source == "op"]
txs_co_antidiabetics_1 <- txs_co_antidiabetics_1[drug_type %in% c("metformin", "su", "meglitinide", "agi", "tzd", "dpp4i", "sglt2i", "glp1", "combinations", "insulin")]
head(txs_co_antidiabetics_1)
with(txs_co_antidiabetics_1, table(drug_type, drug_source))

# 依照主要樣本ID及index date篩選
txs_co_antidiabetics_2 <- copy(txs_co_antidiabetics_1)
txs_co_antidiabetics_2 <- merge.data.table(txs_anchor, txs_co_antidiabetics_2, by = c("id"))
head(txs_co_antidiabetics_2)
table(txs_co_antidiabetics_2$drug_type)
txs_co_antidiabetics_2 <- txs_co_antidiabetics_2[func_date == index_date]
head(txs_co_antidiabetics_2)
table(txs_co_antidiabetics_2$drug_type)

# 資料轉置
txs_co_antidiabetics_3 <- copy(txs_co_antidiabetics_2)
txs_co_antidiabetics_3 <- txs_co_antidiabetics_3[, .(id, drug_type = paste0("corx_", drug_type), drug_use = 1)]
txs_co_antidiabetics_3 <- unique(txs_co_antidiabetics_3)
head(txs_co_antidiabetics_3)

head(txs_co_antidiabetics_3)
txs_co_antidiabetics_3 <- dcast.data.table(
  data = txs_co_antidiabetics_3,
  formula = id ~ drug_type,
  value.var = "drug_use",
  fill = 0
)
head(txs_co_antidiabetics_3)
summary(txs_co_antidiabetics_3)

# 資料整理
txs_co_antidiabetics <- copy(txs_co_antidiabetics_3)

# 清理空間
rm(list = ls(pattern = "^txs_co_antidiabetics_"))
gc()




# ~ 過去藥物使用紀錄 ----

# 讀取資料
txs_hx_antidiabetics_1 <- copy(medication)
head(txs_hx_antidiabetics_1)
table(txs_hx_antidiabetics_1$drug_source)
table(txs_hx_antidiabetics_1$drug_type)

# 限定過去有使用過任何糖尿病藥物
txs_hx_antidiabetics_1 <- txs_hx_antidiabetics_1[drug_source == "op"]
txs_hx_antidiabetics_1 <- txs_hx_antidiabetics_1[drug_type %in% c("metformin", "su", "meglitinide", "agi", "tzd", "dpp4i", "sglt2i", "glp1", "combinations", "insulin")]
table(txs_hx_antidiabetics_1$drug_source)
table(txs_hx_antidiabetics_1$drug_type)

# 依照主要樣本ID及index date篩選
txs_hx_antidiabetics_2 <- copy(txs_hx_antidiabetics_1)
txs_hx_antidiabetics_2 <- merge.data.table(txs_anchor, txs_hx_antidiabetics_2, by = c("id"))
head(txs_hx_antidiabetics_2)
txs_hx_antidiabetics_2 <- txs_hx_antidiabetics_2[index_date - 365 <= func_date & func_date < index_date]
head(txs_hx_antidiabetics_2)
table(txs_hx_antidiabetics_2$drug_type)

# 建立過去治療史標記變項
txs_hx_antidiabetics_3 <- copy(txs_hx_antidiabetics_2)
txs_hx_antidiabetics_3 <- txs_hx_antidiabetics_3[, .(id, hx_antidiabetics = 1)]
txs_hx_antidiabetics_3 <- unique(txs_hx_antidiabetics_3)
head(txs_hx_antidiabetics_3)
summary(txs_hx_antidiabetics_3)

# 依照主要樣本ID補齊缺值
txs_hx_antidiabetics_4 <- merge.data.table(txs_idlist, txs_hx_antidiabetics_3, by = c("id"), all.x = T)
head(txs_hx_antidiabetics_4)
txs_hx_antidiabetics_4 <- txs_hx_antidiabetics_4[, .(id, hx_antidiabetics)]
txs_hx_antidiabetics_4 <- txs_hx_antidiabetics_4[is.na(hx_antidiabetics), `:=`(hx_antidiabetics = 0)]
head(txs_hx_antidiabetics_4)
summary(txs_hx_antidiabetics_4)

# 資料整理
txs_hx_antidiabetics <- copy(txs_hx_antidiabetics_4)

# 清理空間
rm(list = ls(pattern = "^txs_hx_antidiabetics_"))
gc()



# ~ 結果事件發生 ----

# 讀取資料
outcome_event_1_dx <- copy(diagnosis)
head(outcome_event_1_dx)
with(outcome_event_1_dx, table(disease_type, disease_count))

# 限定目標診斷
outcome_event_1_dx <- outcome_event_1_dx[disease_type == "hypoglycemia"]
with(outcome_event_1_dx, table(disease_type, disease_count))

# 去除重複
outcome_event_1_dx <- outcome_event_1_dx[, .(id, func_date, event_occur = 1)]
outcome_event_1_dx <- unique(outcome_event_1_dx)
head(outcome_event_1_dx)

# 讀取資料
outcome_event_1_rx <- copy(medication)
head(outcome_event_1_rx)
with(outcome_event_1_rx, table(drug_type, drug_source))

# 限定目標藥物
outcome_event_1_rx <- outcome_event_1_rx[drug_type == "carbohydrates"]
head(outcome_event_1_rx)
with(outcome_event_1_rx, table(drug_type, drug_source))

# 去除重複
outcome_event_1_rx <- outcome_event_1_rx[, .(id, func_date, event_occur = 1)]
outcome_event_1_rx <- unique(outcome_event_1_rx)
head(outcome_event_1_rx)

# 整合診斷及用藥資料
outcome_event_1 <- rbind(outcome_event_1_dx, outcome_event_1_rx)
outcome_event_1 <- unique(outcome_event_1)
head(outcome_event_1)

# 依照主要樣本ID及index date篩選
outcome_event_2 <- copy(outcome_event_1)
outcome_event_2 <- merge.data.table(txs_anchor, outcome_event_2, by = c("id"))
head(outcome_event_2)
outcome_event_2 <- outcome_event_2[index_date < func_date]
outcome_event_2 <- outcome_event_2[order(id, func_date)]
outcome_event_2 <- outcome_event_2[, .SD[1], by = .(id)]
outcome_event_2 <- outcome_event_2[, .(id, event_date = func_date, event_occur)]
head(outcome_event_2)

# 依照主要樣本ID補齊缺值
outcome_event_3 <- copy(outcome_event_2)
outcome_event_3 <- merge.data.table(txs_anchor, outcome_event_3, by = c("id"), all.x = T)
outcome_event_3 <- merge.data.table(idfile[, .(id, death_occur, death_date)], outcome_event_3, by = c("id"), all.x = T)
head(outcome_event_3)
outcome_event_3 <- outcome_event_3[is.na(event_date), `:=`(event_date = death_date, event_occur = 0)]
outcome_event_3 <- outcome_event_3[event_occur == 1 & death_occur == 1 & death_date < event_date, `:=`(event_date = death_date, event_occur = 0)]
outcome_event_3 <- outcome_event_3[, .(id, event_date, event_occur, event_ftd = as.numeric(event_date - index_date))]
head(outcome_event_3)
summary(outcome_event_3)
table(outcome_event_3$event_occur)

# 資料整理
outcome_event <- copy(outcome_event_3)

# 清理空間
rm(list = ls(pattern = "^outcome_event_"))
gc()



# ~ 結果事件過去病史 ----

# 讀取資料
outcome_hx_1_dx <- copy(diagnosis)
head(outcome_hx_1_dx)
with(outcome_hx_1_dx, table(disease_type, disease_count))

# 限定目標診斷
outcome_hx_1_dx <- outcome_hx_1_dx[disease_type == "hypoglycemia"]
head(outcome_hx_1_dx)
with(outcome_hx_1_dx, table(disease_type, disease_count))

# 去除重複
outcome_hx_1_dx <- outcome_hx_1_dx[, .(id, func_date, event_hx = 1)]
outcome_hx_1_dx <- unique(outcome_hx_1_dx)
head(outcome_hx_1_dx)

# 讀取資料
outcome_hx_1_rx <- copy(medication)
head(outcome_hx_1_rx)
with(outcome_hx_1_rx, table(drug_type, drug_source))

# 限定目標藥物
outcome_hx_1_rx <- outcome_hx_1_rx[drug_type == "carbohydrates"]
head(outcome_hx_1_rx)
with(outcome_hx_1_rx, table(drug_type, drug_source))

# 去除重複
outcome_hx_1_rx <- outcome_hx_1_rx[, .(id, func_date, event_hx = 1)]
outcome_hx_1_rx <- unique(outcome_hx_1_rx)
head(outcome_hx_1_rx)

# 整合診斷及用藥資料
outcome_hx_1 <- rbind(outcome_hx_1_dx, outcome_hx_1_rx)
outcome_hx_1 <- unique(outcome_hx_1)
head(outcome_hx_1)

# 依照主要樣本ID及index date篩選
outcome_hx_2 <- copy(outcome_hx_1)
outcome_hx_2 <- merge.data.table(txs_anchor, outcome_hx_2, by = c("id"))
head(outcome_hx_2)
outcome_hx_2 <- outcome_hx_2[func_date <= index_date]
outcome_hx_2 <- outcome_hx_2[, .(id, event_hx)]
outcome_hx_2 <- unique(outcome_hx_2)
head(outcome_hx_2)

# 依照主要樣本ID補齊缺值
outcome_hx_3 <- copy(outcome_hx_2)
outcome_hx_3 <- merge.data.table(txs_idlist, outcome_hx_3, by = c("id"), all.x = T)
head(outcome_hx_3)
outcome_hx_3 <- outcome_hx_3[is.na(event_hx), `:=`(event_hx = 0)]
outcome_hx_3 <- outcome_hx_3[, .(id, event_hx)]
head(outcome_hx_3)
summary(outcome_hx_3)
table(outcome_hx_3$event_hx)

# 資料整理
outcome_hx <- copy(outcome_hx_3)

# 清理空間
rm(list = ls(pattern = "^outcome_hx_"))
gc()



# ~ 干擾因子 ----

# 讀取資料
comorbidity_1 <- copy(diagnosis)
head(comorbidity_1)
with(comorbidity_1, table(disease_type, disease_count))

# 限定目標診斷
comorbidity_1 <- comorbidity_1[disease_type %in% c("htn", "ckd", "cirrhosis")]
head(comorbidity_1)
with(comorbidity_1, table(disease_type, disease_count))

# 依照主要樣本ID及index date篩選
comorbidity_2 <- copy(comorbidity_1)
comorbidity_2 <- merge.data.table(txs_anchor, comorbidity_2, by = c("id"))
head(comorbidity_2)
comorbidity_2 <- comorbidity_2[index_date - 365 <= func_date & func_date < index_date]
head(comorbidity_2)

# 總計權重
comorbidity_3 <- copy(comorbidity_2)
comorbidity_3 <- comorbidity_3[, .(disease_count = sum(disease_count)), by = .(id, disease_type)]
head(comorbidity_3)

# 符合定義
comorbidity_3 <- comorbidity_3[, `:=`(disease_presence = 0)]
comorbidity_3 <- comorbidity_3[2 <= disease_count, `:=`(disease_presence = 1)]
head(comorbidity_3)

# 資料轉置
comorbidity_4 <- copy(comorbidity_3)
comorbidity_4 <- dcast.data.table(
  data = comorbidity_4,
  formula = id ~ disease_type,
  value.var = "disease_presence",
  fill = 0
)
head(comorbidity_4)
summary(comorbidity_4)

# 依照主要樣本ID補齊缺值
comorbidity_5 <- copy(comorbidity_4)
comorbidity_5 <- merge.data.table(txs_idlist, comorbidity_5, by = c("id"), all.x = T)
head(comorbidity_5)
comorbidity_5 <- comorbidity_5[is.na(htn), `:=`(htn = 0)]
comorbidity_5 <- comorbidity_5[is.na(ckd), `:=`(ckd = 0)]
comorbidity_5 <- comorbidity_5[is.na(cirrhosis), `:=`(cirrhosis = 0)]
head(comorbidity_5)
summary(comorbidity_5)

# 資料整理
comorbidity <- copy(comorbidity_5)

# 清理空間
rm(list = ls(pattern = "^comorbidity_"))
gc()



# ~ 資料合併 ----

# 資料樣態回顧
head(txs_enroll)
head(idfile)
head(txs_indication)
head(txs_co_antidiabetics)
head(txs_hx_antidiabetics)
head(outcome_event)
head(outcome_hx)
head(comorbidity)

# 合併所有資料
data_combine <- copy(txs_enroll)
data_combine <- merge.data.table(data_combine, idfile, by = c("id"))
data_combine <- merge.data.table(data_combine, txs_indication, by = c("id"))
data_combine <- merge.data.table(data_combine, txs_co_antidiabetics, by = c("id"))
data_combine <- merge.data.table(data_combine, txs_hx_antidiabetics, by = c("id"))
data_combine <- merge.data.table(data_combine, outcome_event, by = c("id"))
data_combine <- merge.data.table(data_combine, outcome_hx, by = c("id"))
data_combine <- merge.data.table(data_combine, comorbidity, by = c("id"))
head(data_combine)



# ~ 樣本篩選 ----

# 主檔
data_eligible <- copy(data_combine)
nrow(data_eligible)

# 刪除承保資料不齊全
data_eligible <- data_eligible[have_idfile == 1]
nrow(data_eligible)

# 刪除年齡小於20歲
summary(data_eligible$age)
data_eligible <- data_eligible[20 <= age]
summary(data_eligible$age)
nrow(data_eligible)

# 刪除在過去沒有DM診斷至少2次門診或1次住院
summary(data_eligible$dm_count)
data_eligible <- data_eligible[2 <= dm_count]
summary(data_eligible$dm_count)
nrow(data_eligible)

# 刪除index date當天有重複的介入治療
data_eligible <- data_eligible[!(index_drug == "metformin" & corx_su == 1)]
data_eligible <- data_eligible[!(index_drug == "su" & corx_metformin == 1)]
nrow(data_eligible)

# 刪除過去曾經有門診糖尿病藥物處方
data_eligible <- data_eligible[hx_antidiabetics == 0]
nrow(data_eligible)

# 刪除過去曾經有發生過低血糖事件
data_eligible <- data_eligible[event_hx == 0]
nrow(data_eligible)



# ~ 計算IPTW ----

# 新檔案
data_master <- copy(data_eligible)
table(data_master$index_drug)

# 建立PS模型
model_txs <- glm(index_metformin ~ age + male + htn + ckd + cirrhosis, data = data_master, family = binomial("logit")) 
summary(model_txs)

# 計算PS
data_master$ps_txs <- predict(model_txs, newdata = data_master, type = "response")
head(data_master)
summary(data_master$ps_txs)

# 計算盛行率
data_master$pv_txs <- mean(data_master$index_metformin)
head(data_master)

# 計算IPTW
data_master <- data_master[index_drug == "metformin", `:=`(iptw = pv_txs * (1 / ps_txs))]
data_master <- data_master[index_drug == "su", `:=`(iptw = (1 - pv_txs) * (1 / (1 - ps_txs)))]
summary(data_master$iptw)

# 加權後物件
data_weighted <- svydesign(ids = ~ 1, data = data_master, weights = ~ iptw)




### 統計分析 ----



# ~ table 1 ----

# 所有變數
vars_all <- c("age", "male", "htn", "ckd", "cirrhosis")

# 類別變數
vars_cat <- c("male", "htn", "ckd", "cirrhosis")

# 加權前
rst1_unwt <- CreateTableOne(
  vars = vars_all,
  factorVars = vars_cat,
  strata = "index_metformin",
  data = data_master, test = F, smd = T)

print(rst1_unwt, smd = T)

# 加權後
rst1_iptw <- svyCreateTableOne(
  vars = vars_all,
  factorVars = vars_cat,
  strata = "index_metformin",
  data = data_weighted, test = F, smd = T)

print(rst1_iptw, smd = T)



# ~ table 2 ----

# 加權前
rst2_inc_unwt <- data_master[, .(totN = .N, totEvent = sum(event_occur), totFU = sum(event_ftd), totIR = (sum(event_occur) / sum(event_ftd)) * 10000), by = .(index_metformin)]
rst2_inc_unwt <- rst2_inc_unwt[order(index_metformin)]
print(rst2_inc_unwt)

rst2_hrs_unwt_uni <- coxph(Surv(event_ftd, event_occur) ~ index_metformin, data = data_master)
summary(rst2_hrs_unwt_uni)

rst2_hrs_unwt_adj <- coxph(Surv(event_ftd, event_occur) ~ index_metformin + age + male + htn + ckd + cirrhosis, data = data_master)
summary(rst2_hrs_unwt_adj)

# 加權後
rst2_inc_iptw <- data_master[, .(totN = sum(iptw), totEvent = sum(event_occur * iptw), totFU = sum(event_ftd * iptw), totIR = (sum(event_occur * iptw) / sum(event_ftd * iptw)) * 10000), by = .(index_metformin)]
rst2_inc_iptw <- rst2_inc_iptw[order(index_metformin)]
print(rst2_inc_iptw)

rst2_hrs_iptw <- coxph(Surv(event_ftd, event_occur) ~ index_metformin, data = data_master, weights = iptw, robust = T)
summary(rst2_hrs_iptw)



# ~ KM plot ----

# 加權前
rsf1_unwt <- survfit(Surv(event_ftd, event_occur) ~ index_metformin, data = data_master)

rsf1_unwt_lrt <- survdiff(Surv(event_ftd, event_occur) ~ index_metformin, data = data_master)
print(rsf1_unwt_lrt)

ggsurvplot(
  rsf1_unwt, data = data_master, censor = F,
  palette = c("blue", "red"), 
  risk.table = T, risk.table.height = 0.3, 
  ylim = c(0.9, 1), break.y.by = 0.02,
  xlim = c(0, 280), break.x.by = 30,
  pval = "Log-rank test p value = 0.20", pval.coord = c(0, 0.91), 
  legend = c(0.85, 0.20), legend.title = "Antidiabetics", legend.labs = c("SU", "Metformin")
)

# 加權後
rsf1_iptw <- survfit(Surv(event_ftd, event_occur) ~ index_metformin, data = data_master, weights = iptw)

rsf1_iptw_lrt <- svylogrank(Surv(event_ftd, event_occur) ~ index_metformin, design = data_weighted)
print(rsf1_iptw_lrt)

ggsurvplot(
  rsf1_iptw, data = data_master, censor = F,
  palette = c("blue", "red"), 
  risk.table = T, risk.table.height = 0.3, 
  ylim = c(0.9, 1), break.y.by = 0.02,
  xlim = c(0, 280), break.x.by = 30,
  pval = "Log-rank test p value = 0.40", pval.coord = c(0, 0.91), 
  legend = c(0.85, 0.20), legend.title = "Antidiabetics", legend.labs = c("SU", "Metformin")
)





### END ###