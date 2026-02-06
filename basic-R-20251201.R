# 專案設定 ----

# 載入套件
library(fst)
library(data.table)
library(lubridate)



# 資料讀取：從硬碟讀取資料 ----

# 指定資料處理的硬碟路徑
setwd("D:/classroom/2025衛福部R軟體NHIRD分析初階課程/basic-R/data")

# 讀取資料
# read_fst是fst套件用來讀取fst檔案的函數
dt_cgm <- read_fst("cgm_data.fst")
dt_lab <- read_fst("lab_data.fst")

# 整筆資料轉data.table
class(dt_cgm)
dt_cgm <- as.data.table(dt_cgm)
class(dt_cgm)

class(dt_lab)
dt_lab <- as.data.table(dt_lab)
class(dt_lab)


# 資料型態：確認大致樣貌及描述性統計 ----

# class 檢視物件型態
# head 印出資料的前6列(預設)
# summary 摘要統計
# nrow 資料集觀察值筆數
# ncol 資料集欄位數量
# dim 資料集列數和欄數

class(dt_cgm)
head(dt_cgm)
summary(dt_cgm)
nrow(dt_cgm)
ncol(dt_cgm)
dim(dt_cgm)

class(dt_lab)
head(dt_lab)
summary(dt_lab)
nrow(dt_lab)
ncol(dt_lab)
dim(dt_lab)



# 資料型態：文字轉日期或數值 ----

# class 確認資料類型
# ymd 將資料轉日期格式
# as.numeric 將資料轉數值格式
# dt$v1 代表dt資料集裡面的v1變項
class(dt_cgm)
head(dt_cgm)
summary(dt_cgm)

# dt_cgm$index_date 代表dt_cgm資料集裡面的index_date變項
# 門診日期轉換類型
class(dt_cgm$index_date)
dt_cgm$index_date <- ymd(dt_cgm$index_date)
class(dt_cgm$index_date)

# 文字轉數字
class(dt_cgm$age)
dt_cgm$age <- as.numeric(dt_cgm$age)
class(dt_cgm$age)

head(dt_cgm)
summary(dt_cgm)



# 資料篩選：取得想要的觀察值《遺漏值》 ----

# 文字的空值是 ""
# 數值的空值是 NA

# 找出文字欄位(icd_code)的空值
nrow(dt_cgm[dx_3 == ""])
head(dt_cgm[dx_3 == ""])



# 資料篩選：取得想要的觀察值《指定條件》 ----

# 對性別(sex)進行次數分析
table(dt_cgm$sex)

# 比較運算子(operator)
# == 是將左右兩者進行全等比較
# %in% 是比對左邊物件是否在右邊的清單當中
# a != b 或 !(a == b)都表示a不等於b
# !(a %in% b)表示a不屬於b清單當中
# 文字內容都要被雙引號包住

# sex變項的內容為1(男性)
ot_select_sex_male <- dt_cgm[sex == "1"]
table(ot_select_sex_male$sex)

# sex變項的內容為1(男性)或是2(女性)
ot_select_sex_all <- dt_cgm[sex %in% c("1", "2")]
table(ot_select_sex_all$sex)

# sex變項的內容"不為"1(男性)
ot_select_sex_not_male <- dt_cgm[sex != "1"]
ot_select_sex_not_male <- dt_cgm[!(sex == "1")]
table(ot_select_sex_not_male$sex)



# 資料篩選：取得想要的觀察值《比大小》 ----

# a > b               a大於b
# a < b               a小於b
# a >= b              a大於等於b
# a <= b              a小於等於b
# (a <= b) & (b <= c) a小於等於b 而且(AND)  b小於等於c
# (a <= b) & (c == d) a小於等於b 而且(AND)) c等於d
# (a <= b) | (c == d) a小於等於b 或者(OR) c等於d
# 多個邏輯條件連接時請善用小括號()

# 對單一欄位(向量)進行描述性統計分析
summary(dt_cgm$age)

# age變項的內容為大於等於50
ot_select_age_50up <- dt_cgm[50 <= age]
summary(ot_select_age_50up$age)

# age介於50到80之間的觀察值, "&" = AND 代表條件交集, "|" = OR 代表條件聯集
ot_select_age_range_1 <- dt_cgm[(50 <= age) & (age <= 80)]
summary(ot_select_age_range_1$age)

# age介於50到80之間的觀察值
ot_select_age_range_2 <- dt_cgm[inrange(x = age, lower = 50, upper = 80)]
summary(ot_select_age_range_2$age)

# age介於50到80之間"而且"為男性的觀察值
ot_select_age_range_3 <- dt_cgm[inrange(x = age, lower = 50, upper = 80) & sex == "1"]
summary(ot_select_age_range_3$age)
table(ot_select_age_range_3$sex)



# 資料篩選：取得想要的觀察值《字串模式》 ----

# grep
# 用於判斷哪些位置(1, 2, 3, ... n)的觀察值符合指定文字條件
# 回傳的值為位置序號向量(96, 101, 314, 409, 637, 808 ...)
# 只有符合的才會回傳

# 找出診斷碼為裡面含有"585"(ESRD)的觀察值並回傳位置序號向量
ot_select_string_1_vector <- grep(pattern = "585", x = dt_cgm$dx_2)
head(ot_select_string_1_vector)

# 實務上grep沒有這麼好用
# 條件判斷1回傳 c(1, 3, 5, 7, 9)
# 條件判斷2回傳 c(1, 2, 9)
# 以上兩個向量因為長度不相同沒有辦法做交集的比較

# grepl
# 用於判斷哪些位置(1, 2, 3, ... n)的觀察值符合指定文字條件
# 回傳的值為邏輯向量(T, T, F, T, ... T)
# 所有判斷邏輯值都會回傳

# grepl可以解決grep無法對多重條件比較的問題
#                 1  2  3  4  5  6  7  8  9
# 條件判斷1回傳 c(T, F, T, F, T, F, T, F, T)
# 條件判斷2回傳 c(T, T, F, F, F, F, F, F, T)
# 兩條件取交集  c(T, F, F, F, F, F, F, F, T)

# 找出第2診斷碼為裡面含有"250"的觀察值
head(dt_cgm)
ot_select_string_2 <- dt_cgm[grepl(pattern = "250", x = dx_2)]
head(ot_select_string_2)
table(ot_select_string_2$dx_2)

# regexp
# regular expression 正規表達式

# grepl + regexp 基本型態 ^ 代表"開頭"
# 找出診斷碼"開頭為250"觀察值
ot_select_string_3 <- dt_cgm[grepl(pattern = "^250", x = dx_2)]
head(ot_select_string_3)
table(ot_select_string_3$dx_2)

# grepl + regexp 基本型態 $ 代表"結尾"
# 找出診斷碼"結尾為9"觀察值
ot_select_string_4 <- dt_cgm[grepl(pattern = "9$", x = dx_2)]
head(ot_select_string_4)
table(ot_select_string_4$dx_2)

# grepl + regexp 變化型態
# 找出診斷碼字串裡面為433開頭或是434開頭的觀察值
ot_select_string_5 <- dt_cgm[grepl(pattern = "^433|^434", x = dx_2)]
head(ot_select_string_5)
table(ot_select_string_5$dx_2)

# 找出診斷碼字串裡面為43開頭，後面接著3或4的觀察值
ot_select_string_6 <- dt_cgm[grepl(pattern = "^43[34]", x = dx_2)]
head(ot_select_string_6)
table(ot_select_string_6$dx_2)

# 找出診斷碼字串裡面為43開頭，後面接著0 ~ 8的觀察值
ot_select_string_7 <- dt_cgm[grepl(pattern = "^43[0-8]", dx_2)]
head(ot_select_string_7)
table(ot_select_string_7$dx_2)



# 資料篩選：取得想要的變項 ----

# i索引處空白，寫個逗號分隔i和j，在j索引處寫一個句點，一對小括號，裡面寫入想要留下的變項名稱
# 從dt_cgm中留下三個變項ptid, sex, index_date
ot_variable_select <- dt_cgm[, .(ptid, sex, index_date)]
head(ot_variable_select)



# 資料排序：讓資料成為想要的順序 ----

ot_sort <- copy(dt_cgm)
head(ot_sort)

# order 依照指定的變項將資料排序

# 依照就醫日期排序，預設為遞增(ascending)排序
ot_sort <- ot_sort[order(index_date)]
head(ot_sort)

# 依照多個排序欄位之間以逗點隔開
ot_sort <- ot_sort[order(index_date, age)]
head(ot_sort)

# 若要改為遞減（descending）排序，在變項前面加上負號（-）
ot_sort <- ot_sort[order(index_date, -age)]
head(ot_sort)



# 資料排序：依據排序將觀察值選出 ----

# SD = sub-data within BY variable
# 先依照變遍項進行排序
# 再取出每個BY variable的第N筆

# 第1筆
ot_obs_order_1 <- copy(dt_cgm)
ot_obs_order_1 <- ot_obs_order_1[order(cgm, index_date)]
ot_obs_order_1 <- ot_obs_order_1[, .SD[1], by = .(cgm)]
head(ot_obs_order_1)

# 第k筆，例如說K = 3
ot_obs_order_3 <- copy(dt_cgm)
ot_obs_order_3 <- ot_obs_order_3[order(cgm, index_date)]
ot_obs_order_3 <- ot_obs_order_3[, .SD[3], by = .(cgm)]
head(ot_obs_order_3)

# 第m:n筆
ot_obs_order_m <- copy(dt_cgm)
ot_obs_order_m <- ot_obs_order_m[order(cgm, index_date)]
ot_obs_order_m <- ot_obs_order_m[, .SD[1:3], by = .(cgm)]
head(ot_obs_order_m)

# 第N筆（最後一筆）
ot_obs_order_n <- copy(dt_cgm)
ot_obs_order_n <- ot_obs_order_n[order(cgm, index_date)]
ot_obs_order_n <- ot_obs_order_n[, .SD[.N], by = .(cgm)]
head(ot_obs_order_n)



# 資料修改：產生變數 ----

head(dt_lab)

# 新增一個變項名為hba1c_over7，內容為數值9
ot_variable_generate <- copy(dt_lab)

ot_variable_generate <- ot_variable_generate[, `:=`(hba1c_over7 = 9)]
head(ot_variable_generate)
table(ot_variable_generate$hba1c_over7)



# 資料修改：改變變數 ----

# 把既有的變項內容修改（更新）為0
ot_variable_generate <- ot_variable_generate[, `:=`(hba1c_over7 = 0)]
head(ot_variable_generate)
table(ot_variable_generate$hba1c_over7)



# 資料修改：有條件改變變數 ----

# 如果是hba1c_t0大於等於7，則hba1c_over7改為1
ot_variable_generate <- ot_variable_generate[7 <= hba1c_t0, `:=`(hba1c_over7 = 1)]
head(ot_variable_generate)
table(ot_variable_generate$hba1c_over7)

head(ot_variable_generate[hba1c_over7 == 1])



# 資料修改：計算變數 ----

# 把空腹血糖變化的百分比
ot_variable_caculate <- ot_variable_generate[, .(ptid, glucose_t0, glucose_change, change_percent = 100 * (glucose_change / glucose_t0))]
head(ot_variable_caculate)

# 其他加減乘除相同操作概念



# 資料歸戶：依據變項內容相同者歸納資訊 ----

# 依照性別分組計算平均年齡

# 將分群統計資料存為新的變項，觀察值總數變少(aggregate to a summary dataset)
ot_groupby_aggregate <- copy(dt_cgm)
ot_groupby_aggregate <- ot_groupby_aggregate[, .(age_m = mean(age)), by = .(sex)]
head(ot_groupby_aggregate)
nrow(ot_groupby_aggregate)



 #資料歸戶：依據變項內容相同者統計資訊 ----

# 將分群統計資料存為新的變項，觀察值總數不變(re-merge to original dataset)
ot_groupby_remerge <- copy(dt_cgm)
ot_groupby_remerge <- ot_groupby_remerge[, `:=`(age_m = mean(age)), by = .(sex)]
head(ot_groupby_remerge)
nrow(ot_groupby_remerge)



# 資料合併：依據變項內容相同者串聯不同資料集 ----

# 水平合併病人資料與lab資料
head(dt_cgm)
head(dt_lab)

nrow(dt_cgm)
nrow(dt_lab)

ot_merge <- merge.data.table(x = dt_cgm, y = dt_lab, by = c("ptid"), all.x = T)
head(ot_merge)



# 資料合併：依據變項名稱相同者堆疊不同資料集 ----

# 將部分資料留下
ot_bind_1 <- dt_cgm[, .(ptid, dxvar = dx_1)]
ot_bind_2 <- dt_cgm[, .(ptid, dxvar = dx_2)]

head(ot_bind_1)
head(ot_bind_2)

ot_bind <- rbind(ot_bind_1, ot_bind_2)
ot_bind <- ot_bind[order(ptid, dxvar)]
head(ot_bind, 20)



 #資料寫出：儲存資料到硬碟 ----

# 指定寫出路徑
setwd("D:/classroom/2025衛福部R軟體NHIRD分析初階課程/basic-R/data")

# 將ot_merge寫出至硬碟儲存為檔案merged_data.fst
write_fst(ot_merge, "merged_data.fst")



# 工作環境整理 ----

# 刪除指定名稱的物件
rm(ot_bind)

# 用ls()函數找出環境中名稱符合指定模式的物件，刪除
rm(list = ls(pattern = "^ot_bind"))

# 用ls()函數找出環境中全部的物件名稱，刪除
rm(list = ls())

# 記憶體空間釋放
gc()





### END ###