file.choose()
data=sjlabelled::read_spss("/home/fattabby-aux/Dropbox/multivariateanalysis/homework10/HBAT.sav")

data=data[,-1]
attach(data)
sjPlot::view_df(data, show.na=T, show.frq=T, show.prc = T)
#or
View(data)


data_cluster<-data[,c(7,9,13,16,19)]
sjPlot::view_df(data_cluster, show.na=T, show.frq=T, show.prc = T)

library(factoextra)
library(cluster)
library(ggplot2)
library(pvclust)

E.dist<-factoextra::get_dist(data_cluster, method="euclidean")
View(E.dist) #replication SPSS approved

HC<-hclust(E.dist, method="ward.D2")
#method= the agglomeration method to be used. This should be (an unambiguous abbreviation of) one of "ward.D", "ward.D2", "single", "complete", "average" (= UPGMA), "mcquitty" (= WPGMA), "median" (= WPGMC) or "centroid" (= UPGMC).
plot(HC)
clusterCut <- cutree(HC, 4)
rect.hclust(HC, k=4, border = 2:5)
fviz_dend(HC, k=4, show_labels=F, rect=T, rect_fill=T, labels_track_height=0, palette="ucscgb", rect_border="ucscgb") # 分幾群自己決定
table(clusterCut)
table(clusterCut, x6)
a=table(clusterCut, x6)
View(a) #要算各種交叉表的值等，建議是拉到excel或calc上處理會比較簡便



#k-means luowei
fviz_nbclust(data_cluster, FUNcluster=kmeans, method="wss") + geom_vline(xintercept = 4, linetype = 2)# 用Elbow method找最佳分群數，類似陡坡圖
fviz_nbclust(data_cluster, FUNcluster=kmeans, method="silhouette") # 用Average Silhouette method找最佳分群數
gap_stat <- clusGap(data_cluster, FUN=hcut, K.max=10, B=50) # 用Gap statistic method找最佳分群數
fviz_gap_stat(gap_stat)

KM<-kmeans(data_cluster, centers=4, nstart=25)
KM
KM$withinss
fviz_cluster(KM, data=data_cluster, geom="point", stand=T, ellipse.type="norm")

#kmeans(Textbook)
kmeans.result<-kmeans(data_cluster, 4 , algorithm = "MacQueen")
kmeans.result
# View(kmeans.result$cluster)
table(kmeans.result$cluster)

#decision tree
library(rpart)
customer_region=rpart(x4~x6+x8+x12+x15, method="class", data=data)
customer_region
summary(customer_region)
plot(customer_region);text(customer_region)

require(rpart.plot)
#recommended
prp(customer_region, faclen=0, fallen.leaves=TRUE, shadow.col="gray",extra=2)


#not recommend to use
prp(customer_region,         # 模型
    + faclen=0,           # 呈現的變數不要縮寫
    + fallen.leaves=TRUE, # 讓樹枝以垂直方式呈現
    + shadow.col="gray",  # 最下面的節點塗上陰影
    + # number of correct classifications / number of observations in that node
      + extra=2)


