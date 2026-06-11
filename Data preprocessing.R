files <- fs::dir_ls("2014四省家庭成员", 
                    recurse = T,
                    glob = "*.xlsx")
df <- map_dfr(files, read_xlsx)
df1 <- df %>% 
  distinct() %>%
  filter(家庭成员代号 != "99" & 月份 == "12") %>%
  select(where(~ !all( .x == 0)))
df1 %>% colnames()
df2 <- df1 %>% select(-c("个人交纳的养老基金", "个人交纳的住房公积金", 
                         "个人交纳的医疗基金", "个人交纳的失业基金",
                         "其他社会保障支出", "总收入"))
df2$户编码 <- str_c(df2$区域代码, df2$户编码, sep = "")
df2$个人编码 <- str_c(df2$户编码, df2$家庭成员代号, sep = "0")
df2$居住时间 <- 2014 - as.numeric(df2$何时来本市镇居住)
set.seed(1)
df2$是否为常住人口 <- ifelse(df2$居住时间 > 30, 
                       1,
                       sample(c(1, 0), 
                            size = sum(df2$居住时间 <= 30), 
                            replace = TRUE, 
                            prob = c(0.7, 0.3)))
df2$出生年份 <- str_sub(df2$出生年月, 1, 4)
df2$年龄 <- 2014 - as.numeric(df2$出生年份)
df2$年龄 <- factor(cut(df2$年龄,
                     breaks = c(0, 18, 35, 64, 120),
                     include.lowest = TRUE, right = TRUE),
                 labels = 1:4)
df2 %>% colnames()
df2 <- df2 %>% 
  select(-c("年份", "月份", "家庭成员代号", "开始参加工作年份", 
            "出生年月",  "居住时间", "出生年份", "职业", 
            "何时来本市镇居住"))
df2 <- df2 %>% 
  select("区域代码", "户编码", "个人编码", "年龄", "性别", "民族", 
         "与户主关系", "户口状况", "是否为常住人口", "文化程度", 
         "就业情况", "行业", "婚姻状况")
df2 %>% summarise_all( ~ sum(is.na(.)))
library(naniar)
gg_miss_var(df2)
df2 <- df2 %>%
  mutate_at(vars(-c(1:3)), as.factor)
df2 %>% as.tibble()
df2 <- df2 %>% set_names("area", "hid", "pid", "age", "gender", 
                         "nation", "relat", "regis", "permt", 
                         "edu", "empoly", "industry", "marry")
df2 <- 
  df2 %>% group_by(hid) %>% 
  mutate(age_strct_64 = if_else(any(age == 4), 1, 0),
         age_strct_18 = if_else(any(age == 1), 1, 0),
         age_strct_18_all = if_else(all(age == 1), 1, 0))
df2 <- df2 %>%
  group_by(hid) %>%
  mutate(permt_1 = if_else(any(permt[relat == 1] == 1, 
                               na.rm = TRUE), 
                           1, 0))
df2 <- df2 %>%
  group_by(hid) %>%
  mutate(permt_if = if_else(any(permt == 0, 
                               na.rm = TRUE), 
                           1, 0))
df2 <- df2 %>%
  group_by(hid) %>%
  mutate(max_edu = if_else(any(edu == c("7", "8", "9"), 
                               na.rm = TRUE), 
                           1, 0))
df2 <- df2 %>%
  group_by(hid) %>%
  mutate(scale = n())
df3 <- df2 %>% 
  group_by(hid) %>% 
  select("age_strct_64", "age_strct_18", "age_strct_18_all",
         "permt_1", "permt_if", "max_edu", "scale") %>% 
  ungroup() %>% 
  distinct()
files_house <- 
  fs::dir_ls("2014四省家庭信息表", 
             recurse = T,
             glob = "*.xlsx")
df_house <- files_house %>%
  map_dfr(~ {
    df <- read_xlsx(.x)
    df %>% 
      mutate(上报年份 = as.double(上报年份))
  })
df_house1 <- df_house %>% 
  distinct() %>%
  filter(上报月份 == "12") %>%
  select(where(~ !all( .x == 0)))
df_house1$hid <- str_c(df_house1$地区码, df_house1$户编码, sep = "")
df_house2 <- df_house1 %>% left_join(df3, by = "hid")
df_house2 %>% colnames()
df_house2 <- df_house2 %>% 
  select("地区码", "hid", "家庭人口数", "age_strct_18", "age_strct_64", 
         "permt_1", "permt_if", "max_edu", "age_strct_18_all", 
         "现住房总建筑面积",  "房屋产权", "住宅建筑式样", "建筑年份", 
         "装修状况", "无收入者人数", "除了现住房，还有几处其他住房")
df_house2 <- df_house2 %>% 
  set_names("area", "hid", "scale", "age_strct_18", "age_strct_64", 
            "permt_1", "permt_if", "max_edu", "age_strct_18_all", 
            "floorage", "rights", "house_type", "year", "decoration", 
            "no_income", "other_house")
df_house2 <- df_house2 %>%
  replace_na(list(other_house = "0")) %>% 
  mutate(other_house = if_else(other_house != "0",
                               "1",
                               "0"),
         no_income = if_else(no_income != "0",
                               "1",
                               "0"))
df_house2 %>% summarise_all( ~ sum(is.na(.)))
library(naniar)
gg_miss_var(df_house2)   
write.csv(df_house2, 
          file = "C:\\Users\\du159\\Desktop\\数据\\2014四省家庭信息.csv", 
          row.names = FALSE,
          fileEncoding = "UTF8")
houses_hid <- df_house2 %>% filter(other_house == "1") %>% select(hid)
df2 <- df2 %>% 
  group_by(hid) %>% 
  mutate(other_house = if_else(hid %in% houses_hid, 1, 0))
write.csv(df2, 
          file = "C:\\Users\\du159\\Desktop\\数据\\2014四省个人信息.csv", 
          row.names = FALSE,
          fileEncoding = "UTF8")
