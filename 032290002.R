library(ISLR)
library(rpart)
library(rpart.plot)
library(dplyr)      # Veri manipülasyonu için
library(ggplot2)    # Görselleştirme için
library(vip)        # Öznitelik önemi için
library(ipred)      # Bagging için (bagging fonksiyonu)
library(caret)      # Model değerlendirme ve karşılaştırma için

# Bölüm 1
library(ISLR)
data("Carseats")

str(Carseats)       # Veri türlerini inceleme
summary(Carseats)   # Özet istatistikler
head(Carseats)      # İlk 6 satır



# Bölüm 2
# Modeli kurma
library(rpart)
set.seed(123)
carseats_tree <- rpart(Sales ~ ., data = Carseats, method = "anova")

print(carseats_tree)

#Agaci cizme
library(rpart.plot)
rpart.plot(carseats_tree, type = 3, extra = 101, fallen.leaves = TRUE, cex = 0.8)


#Karmaşıklık Grafiği (Budama için)
plotcp(carseats_tree)


# Budama Tablosu:
print(carseats_tree$cptable)


# Öznitelik Önemi
library(vip)
vip(carseats_tree, num_features = 5, bar = FALSE, aesthetics = list(size = 3))



# 3. Bölüm
# Bagged Modeli Kurma
library(ipred)
set.seed(456)
carseats_bagged <- bagging(
  formula = Sales ~ .,
  data = Carseats,
  nbagg = 100,
  coob = TRUE,
  control = rpart.control(minsplit = 2, cp = 0)
)

print(carseats_bagged)




# Bölüm 4
