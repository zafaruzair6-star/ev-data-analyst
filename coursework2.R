ev_data <- read.csv("ev-data.csv", row.names = 1)
dim(ev_data)
names(ev_data)
ncol(ev_data)
str(ev_data)
library(factoextra)
library(PerformanceAnalytics)
library(corrplot)
cov(ev_data[,c("Battery","Price","Range")])
cor(ev_data[,c("Battery","Price","Range")])
chart.Correlation (ev_data [ ,c("Battery","Range","Price") ] , histogram = TRUE )

km <- kmeans (scale(ev_data) , centers = 5)
fviz_cluster ( km , data = scale (ev_data) , repel = TRUE )
hc <- hcut ( scale (ev_data) , k = 5)
fviz_dend ( hc , rect = TRUE )


d <- dist ( scale (ev_data) , method = "euclidean")
fviz_dist(ev_data)
plot ( hclust ( d ) )
rect.hclust ( hclust ( d ) , k = 5)


hc <- hcut ( scale (ev_data) , k = 5)
fviz_dend ( hc , rect = TRUE )
plot(hc)
fviz_cluster ( hc , repel = TRUE )
fviz_pca_ind ( pc , repel = TRUE )
fviz_pca_var( pc)
pc <- prcomp ( scale (as.matrix ( ev_data) ) )
fviz_pca_biplot( pc )
fviz_pca_ind ( pc )

library(kohonen)

som_grid <- somgrid ( xdim = 5 , ydim = 5)
som_model <- som ( scale (ev_data) , grid = som_grid , rlen =1000)
plot(som_model)

ev_data <- ev_data[, sapply(ev_data, is.numeric)]

ev_data <- scale(ev_data)

plot ( som_model , type = "mapping", bgcol = rainbow (5) [ som.km ] ,
       labels = rownames (ev_data) , cex = .5 , shape = "straight")

ev_data[, c("TopSpeed", "Price")]
head(ev_data, 10)

set.seed(42)
train.rows <- sample(1:nrow(ev_data), round(nrow(ev_data) * 0.8))
train.set <- ev_data[train.rows, ]
test.set  <- ev_data[-train.rows, ]
dim(train.set)
dim(test.set)

z <- lm(Price ~ TopSpeed, data = train.set)

plot(train.set[, c("TopSpeed", "Price")], col = "blue")
points(test.set[, c("TopSpeed", "Price")], col = "darkgreen")
predicted.Price <- z$coefficients[1] + z$coefficients[2] * test.set$TopSpeed
predicted.Price
errors <- test.set$Price - predicted.Price
errors
sqrt(mean(errors^2))
cor(test.set$Price, predicted.Price)


library(pls)
z.pcr <- pcr (Price ~ . , ncomp = 3 , data = ev_data )
head ( z.pls$scores )
head ( z.pls$loadings )
set.seed (42)
train.rows <- sample (1: nrow (ev_data) , round ( nrow (ev_data)*.8) )
train.set <- ev_data [ train.rows ,]
test.set <- ev_data[ - train.rows ,]
z.pcr <- pcr (Price ~ . , ncomp = 3 , data = train.set)
pred.values <- predict ( z.pcr , ncomp = 3 , newdata = test.set)
errors <- test.set$Price - pred.values
sqrt ( mean ( errors ^2) )
cor ( pred.values , test.set$Price )
