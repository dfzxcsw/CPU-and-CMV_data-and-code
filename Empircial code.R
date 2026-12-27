data<- read_excel("C:/Users/Chens/Desktop/CPU and CMV/data.xlsx")

data_imputed <- data[, sapply(data, is.numeric)] %>%
  winsor(trim = 0.01, na.rm = TRUE) %>%
  as.data.frame()
data_imputed <- cbind(data_imputed, data[, !sapply(data, is.numeric)])
pdata <- pdata.frame(data,index = c("id","year"))

#基准回归 
##企业层面基准回归 climate
FE3<-plm(c~climate+公司规模+杠杆率+总资产回报率+收入增长率+研发投资+factor(industry),data=pdata, model = "within",effect ="twoways" )
summary(FE3)
##企业-城市层面基准回归 climate
FE31<-plm(c~climate+gdp+nx+factor(industry)+公司规模+杠杆率+总资产回报率+收入增长率+研发投资,data=pdata, model = "within",effect ="twoways" )
summary(FE31)

#基准回归 
##企业层面基准回归 climate2
FE39<-plm(c~climate2+公司规模+杠杆率+总资产回报率+收入增长率+研发投资+factor(industry),data=pdata, model = "within",effect ="twoways" )
summary(FE39)
##企业-城市层面基准回归 climate2
FE319<-plm(c~climate2+gdp+nx+factor(industry)+公司规模+杠杆率+总资产回报率+收入增长率+研发投资,data=pdata, model = "within",effect ="twoways" )
summary(FE319)



#异质性检验 
##企业类型 climate
non_state_owned <- subset(pdata, attribute %in% c("民营企业", "外资企业", "其他", "集体企业"))
fe_model <- plm(c~climate+gdp+nx+factor(industry)+公司规模+杠杆率+总资产回报率+收入增长率+研发投资, data = non_state_owned, model = "within",effect = "twoways")  
summary(fe_model)  

state_owned <- subset(pdata, attribute %in% c("省属国资控股", "央企国资控股", "地市国资控股", "其他国有"))
re_model1 <- plm(c~climate+gdp+nx+factor(industry)+公司规模+杠杆率+总资产回报率+收入增长率+研发投资, data = state_owned, model = "within",effect = "twoways")  
summary(re_model1) 

##企业类型 climate2
non_state_owned <- subset(pdata, attribute %in% c("民营企业", "外资企业", "其他", "集体企业"))
fe_model9 <- plm(c~climate2+gdp+nx+factor(industry)+公司规模+杠杆率+总资产回报率+收入增长率+研发投资, data = non_state_owned, model = "within",effect = "twoways")  
summary(fe_model9)  

state_owned <- subset(pdata, attribute %in% c("省属国资控股", "央企国资控股", "地市国资控股", "其他国有"))
re_model19 <- plm(c~climate2+gdp+nx+factor(industry)+公司规模+杠杆率+总资产回报率+收入增长率+研发投资, data = state_owned, model = "within",effect = "twoways")  
summary(re_model19)  

##碳披露指数 climate
plmyzc_low <- plm(c ~ climate + gdp + nx +  公司规模 + 杠杆率 + 总资产回报率 + 收入增长率 + 研发投资,data = pdata,effect = "twoways",model = "within",subset = pdata$碳披露指数 < mean(pdata$碳披露指数, na.rm = TRUE))
summary(plmyzc_low)

plmyzc_high <- plm(c ~climate+ gdp + nx + 公司规模 + 杠杆率 + 总资产回报率 + 收入增长率 + 研发投资,data = pdata, effect = "twoways",model = "within",subset = pdata$碳披露指数 > mean(pdata$碳披露指数, na.rm = TRUE))
summary(plmyzc_high)

##碳披露指数 climate2
plmyzc_low9 <- plm(c ~ climate2+ gdp + nx +  公司规模 + 杠杆率 + 总资产回报率 + 收入增长率 + 研发投资,data = pdata,effect = "twoways",model = "within",subset = pdata$碳披露指数 < mean(pdata$碳披露指数, na.rm = TRUE))
summary(plmyzc_low9)

plmyzc_high9 <- plm(c ~ climate2 + gdp + nx +  公司规模 + 杠杆率 + 总资产回报率 + 收入增长率 + 研发投资,data = pdata,effect = "twoways",model = "within",subset = pdata$碳披露指数 > mean(pdata$碳披露指数, na.rm = TRUE))
summary(plmyzc_high9)

##参加试点城市 climate
yes_city <- subset(pdata, subset = citydid == "1")
modelyes_city <- plm(c~climate+gdp+nx+factor(industry)+公司规模+杠杆率+总资产回报率+收入增长率+研发投资, data =yes_city, model = "within",effect = "twoways")  
summary(modelyes_city)  

no_city <- subset(pdata, subset = citydid == "0")
modelno_city <- plm(c~climate+gdp+nx+factor(industry)+公司规模+杠杆率+总资产回报率+收入增长率+研发投资, data =no_city, model = "within",effect = "twoways")  
summary(modelno_city)  

##参加试点城市 climate2
yes_city <- subset(pdata, subset = citydid == "1")
modelyes_city9 <- plm(c~climate2+gdp+nx+factor(industry)+公司规模+杠杆率+总资产回报率+收入增长率+研发投资, data =yes_city, model = "within",effect = "twoways")  
summary(modelyes_city9)  

no_city <- subset(pdata, subset = citydid == "0")
modelno_city9 <- plm(c~climate2+gdp+nx+factor(industry)+公司规模+杠杆率+总资产回报率+收入增长率+研发投资, data =no_city, model = "within",effect = "twoways")  
summary(modelno_city9)


##参加碳城市 climate
yes_city1 <- subset(pdata, subset = cdid == "1")
modelyes_city1 <- plm(c~climate+gdp+nx+factor(industry)+公司规模+杠杆率+总资产回报率+收入增长率+研发投资, data =yes_city1, model = "within",effect = "twoways")  
summary(modelyes_city1)  

no_city1 <- subset(pdata, subset = cdid == "0")
modelno_city1 <- plm(c~climate+gdp+nx+factor(industry)+公司规模+杠杆率+总资产回报率+收入增长率+研发投资, data =no_city1, model = "within",effect = "twoways")  
summary(modelno_city1)  

##参加碳城市 climate2
yes_city1 <- subset(pdata, subset = cdid == "1")
modelyes_city19 <- plm(c~climate2+gdp+nx+factor(industry)+公司规模+杠杆率+总资产回报率+收入增长率+研发投资, data =yes_city1, model = "within",effect = "twoways")  
summary(modelyes_city19)  

no_city1 <- subset(pdata, subset = cdid == "0")
modelno_city19 <- plm(c~climate2+gdp+nx+factor(industry)+公司规模+杠杆率+总资产回报率+收入增长率+研发投资, data =no_city1, model = "within",effect = "twoways")  
summary(modelno_city19) 

#稳健性检验
##替换被解释变量 climate
FEwj<-plm(d~climate+gdp+nx+factor(industry)+公司规模+杠杆率+总资产回报率+收入增长率+研发投资,data=pdata, model = "within",effect ="twoways" )
summary(FEwj)

FEwj2<-plm(d~climate2+gdp+nx+factor(industry)+公司规模+杠杆率+总资产回报率+收入增长率+研发投资,data=pdata, model = "within",effect ="twoways" )
summary(FEwj2)



##缩小样本容量(剔除气候投融资试点) climate
no_citywj <- subset(pdata, subset = wjdel == "0")
wjmodelno_city <- plm(c~climate+gdp+nx+factor(industry)+总资产回报率+收入增长率+研发投资, data =no_citywj, model = "within",effect = "twoways")  
summary(wjmodelno_city) 

##缩小样本容量（剔除疫情年份）climate
plmwjyq <- plm(c~climate+gdp+nx+factor(industry)+公司规模+杠杆率+总资产回报率+收入增长率+研发投资, data =pdata, model = "within",effect = "twoways", subset = year != 2020 )
summary(plmwjyq)

##缩小样本容量（剔除疫情年份）climate2
plmwjyq9 <- plm(c~climate2+gdp+nx+factor(industry)+公司规模+杠杆率+总资产回报率+收入增长率+研发投资, data =pdata, model = "within",effect = "twoways", subset = year != 2020 )
summary(plmwjyq9)





##企业信息披露质量（CSQ） climate
model.CSQ <- plm(CSQ~climate+公司规模+杠杆率+总资产回报率+收入增长率+研发投资+gdp+nx+factor(industry), data = pdata, model = "within",effects="twoways")
summary(model.CSQ)

##企业信息披露质量（CSQ） climate2
model.CSQ9 <- plm(CSQ~climate2+公司规模+杠杆率+总资产回报率+收入增长率+研发投资+gdp+nx, data = pdata, model = "within",effects="twoways")
summary(model.CSQ9)


##企业社会责任信息（CSR） climate

pdata$d<-pdata$climate*pdata$CSR
model.CSR <- plm(CSQ~climate+d+CSR+公司规模+杠杆率+总资产回报率+收入增长率+研发投资+gdp+nx+factor(industry), data = pdata, model = "within",effects="twoways")
summary(model.CSR)

##企业社会责任信息（CSR） climate2

pdata$d1<-pdata$climate2*pdata$CSR
model.CSR9 <- plm(CSQ~climate2+d1+CSR+公司规模+杠杆率+总资产回报率+收入增长率+研发投资+gdp+nx+factor(industry), data = pdata, model = "within",effects="twoways")
summary(model.CSR9)




#内生性检验 climate
##temp
#一阶段回归
data1<- read_excel("C:/Users/HUAWEI/Desktop/实证/工具变量.xlsx")
pdata1 <- pdata.frame(data1,index = c("id","year"))
pdata1$e<-pdata1$climate*pdata1$temp
first_stage11<-c~e+公司规模+杠杆率+gdp+nx+总资产回报率+收入增长率+研发投资+factor(industry)
FE_first_stage11<-plm(first_stage11,data=pdata1, model="within",effect = "twoways")
summary(FE_first_stage11)
x_predicted11 <- predict(FE_first_stage11,type = "fitted")


pdata1$e9<-pdata1$climate2*pdata1$temp
first_stage119<-c~e9+公司规模+杠杆率+gdp+nx+总资产回报率+收入增长率+研发投资+factor(industry)
FE_first_stage119<-plm(first_stage119,data=pdata1, model="within",effect = "twoways")
summary(FE_first_stage119)
x_predicted119 <- predict(FE_first_stage119,type = "fitted")




#二阶段回归climate1
library(data.table)
library(plm)

# 1. 主表：pdata → data.table 并拆列
DT <- as.data.table(pdata1)
idx <- index(pdata1)          # 直接拿 plm 索引
DT[, c("id", "year") := .(idx$id, idx$year)]
setkey(DT, id, year)

# 2. 估计样本：同样用 idx 拆列
est.sample <- as.data.table(model.frame(FE_first_stage11))
idx.est <- index(FE_first_stage11)   # 第一阶段索引
est.sample[, c("id", "year") := .(idx.est$id, idx.est$year)]
est.sample[, x_predicted11 := predict(FE_first_stage11, type = "fitted")]
est.sample <- est.sample[, .(id, year, x_predicted11)]
setkey(est.sample, id, year)

# 3. 右补回全样本
DT <- merge(DT, est.sample, by = c("id", "year"), all.x = TRUE)

# 4. 只删 x_predicted11 为 NA 的行
DT <- DT[!is.na(x_predicted11)]

# 5. 二阶段回归
second_stage11 <- c ~ log(pmax(x_predicted11, 1e-5)) +
  公司规模 + 杠杆率 + gdp + nx +
  总资产回报率 + 收入增长率 + 研发投资 +
  factor(industry)
FE_second_stage11 <- plm(second_stage11, data = DT,
                         model = "within", effect = "twoways",
                         index = c("id", "year"))
summary(FE_second_stage11)



#二阶段回归climate2
library(data.table)
library(plm)

# 1. 主表：pdata → data.table 并拆列
DT <- as.data.table(pdata1)
idx <- index(pdata1)          # 直接拿 plm 索引
DT[, c("id", "year") := .(idx$id, idx$year)]
setkey(DT, id, year)

# 2. 估计样本：同样用 idx 拆列
est.sample <- as.data.table(model.frame(FE_first_stage119))
idx.est <- index(FE_first_stage119)   # 第一阶段索引
est.sample[, c("id", "year") := .(idx.est$id, idx.est$year)]
est.sample[, x_predicted119 := predict(FE_first_stage119, type = "fitted")]
est.sample <- est.sample[, .(id, year, x_predicted119)]
setkey(est.sample, id, year)

# 3. 右补回全样本
DT <- merge(DT, est.sample, by = c("id", "year"), all.x = TRUE)

# 4. 只删 x_predicted11 为 NA 的行
DT <- DT[!is.na(x_predicted119)]

# 5. 二阶段回归
second_stage11 <- c ~ log(pmax(x_predicted119, 1e-5)) +
  公司规模 + 杠杆率 + gdp + nx +
  总资产回报率 + 收入增长率 + 研发投资 +
  factor(industry)
FE_second_stage11 <- plm(second_stage11, data = DT,
                         model = "within", effect = "twoways",
                         index = c("id", "year"))
summary(FE_second_stage11)






#内生性检验 climate
##water
#一阶段回归
data1<- read_excel("C:/Users/HUAWEI/Desktop/实证/工具变量.xlsx")
pdata1 <- pdata.frame(data1,index = c("id","year"))
pdata1$f<-pdata1$climate*pdata1$water
first_stage11<-c~f+公司规模+杠杆率+gdp+nx+总资产回报率+收入增长率+研发投资+factor(industry)
FE_first_stage11<-plm(first_stage11,data=pdata1, model="within",effect = "twoways")
summary(FE_first_stage11)
x_predicted11 <- predict(FE_first_stage11,type = "fitted")

#二阶段回归climate1
library(data.table)
library(plm)

# 1. 主表：pdata → data.table 并拆列
DT <- as.data.table(pdata1)
idx <- index(pdata1)          # 直接拿 plm 索引
DT[, c("id", "year") := .(idx$id, idx$year)]
setkey(DT, id, year)

# 2. 估计样本：同样用 idx 拆列
est.sample <- as.data.table(model.frame(FE_first_stage11))
idx.est <- index(FE_first_stage11)   # 第一阶段索引
est.sample[, c("id", "year") := .(idx.est$id, idx.est$year)]
est.sample[, x_predicted11 := predict(FE_first_stage11, type = "fitted")]
est.sample <- est.sample[, .(id, year, x_predicted11)]
setkey(est.sample, id, year)

# 3. 右补回全样本
DT <- merge(DT, est.sample, by = c("id", "year"), all.x = TRUE)

# 4. 只删 x_predicted11 为 NA 的行
DT <- DT[!is.na(x_predicted11)]

# 5. 二阶段回归
second_stage11 <- c ~ log(pmax(x_predicted11, 1e-5)) +
  公司规模 + 杠杆率 + gdp + nx +
  总资产回报率 + 收入增长率 + 研发投资 +
  factor(industry)
FE_second_stage11 <- plm(second_stage11, data = DT,
                         model = "within", effect = "twoways",
                         index = c("id", "year"))
summary(FE_second_stage11)

#climate2
pdata1$f9<-pdata1$climate2*pdata1$water
first_stage119<-c~f9+公司规模+杠杆率+gdp+nx+总资产回报率+收入增长率+研发投资+factor(industry)
FE_first_stage119<-plm(first_stage119,data=pdata1, model="within",effect = "twoways")
summary(FE_first_stage119)
x_predicted119 <- predict(FE_first_stage119,type = "fitted")

#二阶段回归climate2
library(data.table)
library(plm)

# 1. 主表：pdata → data.table 并拆列
DT <- as.data.table(pdata1)
idx <- index(pdata1)          # 直接拿 plm 索引
DT[, c("id", "year") := .(idx$id, idx$year)]
setkey(DT, id, year)

# 2. 估计样本：同样用 idx 拆列
est.sample <- as.data.table(model.frame(FE_first_stage119))
idx.est <- index(FE_first_stage119)   # 第一阶段索引
est.sample[, c("id", "year") := .(idx.est$id, idx.est$year)]
est.sample[, x_predicted119 := predict(FE_first_stage119, type = "fitted")]
est.sample <- est.sample[, .(id, year, x_predicted119)]
setkey(est.sample, id, year)

# 3. 右补回全样本
DT <- merge(DT, est.sample, by = c("id", "year"), all.x = TRUE)

# 4. 只删 x_predicted11 为 NA 的行
DT <- DT[!is.na(x_predicted119)]

# 5. 二阶段回归
second_stage11 <- c ~ log(pmax(x_predicted119, 1e-5)) +
  公司规模 + 杠杆率 + gdp + nx +
  总资产回报率 + 收入增长率 + 研发投资 +
  factor(industry)
FE_second_stage11 <- plm(second_stage11, data = DT,
                         model = "within", effect = "twoways",
                         index = c("id", "year"))
summary(FE_second_stage11)





data<- read_excel("C:/Users/HUAWEI/Desktop/实证/data.xlsx")
data_imputed <- data[, sapply(data, is.numeric)] %>%
  winsor(trim = 0.01, na.rm = TRUE) %>%
  as.data.frame()
data_imputed <- cbind(data_imputed, data[, !sapply(data, is.numeric)])
pdata <- pdata.frame(data,index = c("id","year"))

#中介效应
##绿色技术转型（GTI）climate
Y_formula <-green_tech_transformation~climate +公司规模+ 杠杆率 + 总资产回报率 + 收入增长率 + 研发投资 + gdp + nx +factor(industry)
model1.y <- plm(Y_formula, data = pdata, model = "within",effect = "twoways")  
summary(model1.y)

##绿色技术转型（GTI）climate2
Y_formula9 <- green_tech_transformation~climate2+ 公司规模+ 杠杆率 + 总资产回报率 + 收入增长率 + 研发投资 + gdp + nx +factor(industry)
model1.y9 <- plm(Y_formula9, data = pdata, model = "within",effect = "twoways")  
summary(model1.y9)
#调节效应
##投资者关注度（attention） climate
pdata$c<-pdata$climate*pdata$green_tech_transformation
model.Attention <- plm(green_tech_transformation~climate+c+attention+公司规模+杠杆率+总资产回报率+收入增长率+研发投资+gdp+nx+factor(industry), data = pdata, model = "within",effects="twoways")
summary(model.Attention)

##投资者关注度（attention） climate2
pdata$c9<-pdata$climate2*pdata$green_tech_transformation
model.Attention9 <- plm(green_tech_transformation~climate2+c+attention+公司规模+杠杆率+总资产回报率+收入增长率+研发投资+gdp+nx+factor(industry), data = pdata, model = "within",effects="twoways")
summary(model.Attention9)

