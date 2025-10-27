#Section 0
#写在最前面，这篇东西主要是用来探讨R高阶画图对金蝶-云之家数据的商业价值。所以基础的R画图教程并没有被列入
#如果有任何困惑请随时告诉我，谢谢




install.packages("igraph")
library("igraph")                                                   #在R里面有很多不同的open source package, library是用来从网上下载
require("igraph") 
setwd("~/Desktop/金蝶/polnet2016/Data files")                                            #改变读取和存储Data Source的路径

#以下code来自 http://kateto.net/network-visualization
#所用的数据来自 http://www.kateto.net/wordpress/wp-content/uploads/2016/06/polnet2016.zip

############################################################################################################################################
#Section 1

nodes <- read.csv("Dataset1-Media-Example-NODES.csv",header = T, as.is = T)               #从文件里面读取数据
links <- read.csv("Dataset1-Media-Example-EDGES.csv",header = T, as.is = T)               

nodes2 <- read.csv("Dataset2-Media-User-Example-NODES.csv",header=T,as.is = T)            #同样是读取数据，之后会用到
links2 <- read.csv("Dataset2-Media-User-Example-EDGES.csv",header = T,row.names = 1)

links <- aggregate(links[,3],links[,-3],sum)
links <- links[order(links$from,links$to),]
colnames(links)[4] <- "weight"                                                           #改变第4列的命名为 weight
rownames(links) <- NULL
net <- graph_from_data_frame(d=links, vertices = nodes, directed = T)   #将之前两个csv中的数据转化成矩阵的形式存储，方便作图
plot(net)                                                               #画图

dev.off()                                                               #清理图片，变为空白
                                                    #注：每次生成图片的分布都是随机的，之后会介绍能一直得到相同图的方法
############################################################################################################################################
#Section 2
net <- simplify(net, remove.multiple = T, remove.loops = T)            #将之前的图简化一下，去掉重复的链接箭头

par(mfrow=c(1,2))
plot(net)

plot(net,edge.arrow.size=.4, vertex.label=NA)                         #去掉label,并且改变肩头大小

net2 <- graph_from_incidence_matrix(links2)         #能将矩阵格式的数据直接读取成箭头图格式，在R里面存储,之后会用到

table(V(net2)$type)           #这行code和画图没有关系

par(mfrow=c(1,1))
plot(net, edge.arrow.size=0.2, edge.color="orange", vertex.color="orange", vertex.frame.color="#ffffff",vertex.label=V(net)$media, vertex.label.color="black")
#将肩头变成大小，颜色统一。现实每个Node的media名称

dev.off()
############################################################################################################################################
#Section 3
#Change Weight Color and Size
colrs <- c("gray50","tomato","gold")

V(net)$color <- colrs[V(net)$media.type]   #将Node的颜色根据media type进行分配

V(net)$size <- deg*3                       #Node（圆）的大小和degree进行挂钩
V(net)$size <- V(net)$audience.size*0.6    #Node（圆）的大小也可以和audience size挂钩
E(net)$width <- 1+E(net)$weight/6          #连接线的粗细
E(net)$arrow.size <- 0.2                   #肩头大小
E(net)$edge.color <- "gray80"              #颜色

par(mfrow=c(1,2))
plot(net)
legend(x=-1.5, y=-1.1, c("Newspaper", "Television", "Onine News"), pch = 21, col = "#777777", border="#666666",pt.bg = colrs, pt.cex = 2, cex = .8, bty="o",ncol=1)
#在左下角加上标签，说明哪个颜色是哪一种

plot(net, vertex.shape="none", vertex.label=V(net)$media, vertex.label.font=2, vertex.label.color="gray40",vertex.label.cex=.7,edge.color="gray85",edge.arrow.size=0)
#变沉纯文字模式

par(mfrow=c(1,1))
edge.start <- ends(net,es=E(net), names=F)[,1] #调出每一次连接是从哪个Node开始的
edge.col <- V(net)$color[edge.start]           #假如是从S1 -> S2,那么现在连接的肩头颜色会和S1相同

E(net)$arrow.size <- 1                         #改变肩头大小
plot(net,edge.color=edge.col, edge.curved=0.2) #画图，给连接线稍微加一点弧度

dev.off()

############################################################################################################################################
#Section 4
##Network Layouts
install.packages('visNetwork')                #安装另外一个package
library('visNetwork')                         #导入R之中，之后就可以使用了

#Example <- sample_pa(50)    #无关
#dE <- degree(Example, mode = "all")   #无关
#V(Example)$size <- dE*3     #无关
#plot(Example)               #无关
#visNetwork(Example)         #无关

net.bg <- sample_pa(100) ### 随机产生100个数据
V(net.bg)$size <- 3
V(net.bg)$frame.color <- "white"
V(net.bg)$color <- "orange"
V(net.bg)$label <- ""
E(net.bg)$arrow.mode <- 0
E(net.bg)$arrow.size <- 0.6

par(mfrow=c(1,2))
plot(net.bg)              #画图

plot(net.bg, layout=layout_randomly)         #同一组图，画法变为随机

par(mfrow=c(3,2))
#layout_on/as/in....这些就是visNetwork里面算法，给了很多种点分布的选择，我来举例子
l <- layout_on_sphere(net.bg)   #画为球体
plot(net.bg, layout=l)

l <- layout_as_star(net.bg) #选其中一个点为中心，看连接状况，默认应该是第一个
plot(net.bg, layout=l)

V(net.bg)$label <- c(1:100)
V(net.bg)$color <- c("red", c(rep("white",99)))
E(net.bg)$color <- "white"
edgE.start <- ends(net.bg,es=E(net.bg), names=F)[,2] #调出每一次连接是从哪个Node开始的
edgE.col <- V(net.bg)$color[edgE.start]

l <- layout_as_star(net.bg) #选其中一个点为中心，看连接状况，默认应该是第一个
plot(net.bg, edge.color=edgE.col, layout=l)

net.bg <- sample_pa(100) ### 随机产生100个数据
V(net.bg)$size <- 3
V(net.bg)$frame.color <- "white"
V(net.bg)$color <- "orange"
V(net.bg)$label <- ""
E(net.bg)$arrow.mode <- 0
E(net.bg)$arrow.size <- 0.6

l <- layout_as_star(net.bg, center=V(net.bg)[50],order=NULL) #选第50个点为中心
plot(net.bg, layout=l)

l <- layout_in_circle(net.bg)   #没有中心，所有点分布在圆的周长上
plot(net.bg, layout=l)

l <- cbind(1:vcount(net.bg),c(1,vcount(net.bg):2))  #将第一个点单独拿出来，看和其他点的连接情况
plot(net.bg,layout=l)

l <- layout_with_fr(net.bg) #Package的其中一种算法
plot(net.bg, layout=l)

#上面这些可能因为太小看不清，下面我给大家详细的一个一个的画

par(mfrow=c(1,1))
l <- layout_on_sphere(net.bg)   #画为球体
plot(net.bg, layout=l,main="Layout Sphere")

l <- layout_as_star(net.bg) #选其中一个点为中心，看连接状况，默认应该是第一个
plot(net.bg, layout=l,main="Layout Star")

l <- layout_as_star(net.bg, center=V(net.bg)[50],order=NULL) #选第50个点为中心
plot(net.bg, layout=l,main="Layout Star with 50th as Center")

l <- layout_in_circle(net.bg)   #没有中心，所有点分布在圆的周长上
plot(net.bg, layout=l, main="Layout Circle with no Center")

l <- cbind(1:vcount(net.bg),c(1,vcount(net.bg):2))  #将第一个点单独拿出来，看和其他点的连接情况
plot(net.bg,layout=l, main="A Dot and a line")

l <- layout_with_fr(net.bg) #Package的其中一种算法
plot(net.bg, layout=l, main="Layout FR")


par(mfrow=c(2,2), mar=c(1,1,1,1)) #同时显示4幅图
plot(net.bg, layout=layout_with_fr) #这一行和下一行code的layout都是每次重新生成的，所以会不一样
plot(net.bg, layout=layout_with_fr)

#l <- layout_with_fr(net.bg)
plot(net.bg, layout=l)  #这一行和下一行code的layout都是预先生成好的，所以会一模一样
plot(net.bg, layout=l)

dev.off()        #清理图片，变空白

l <- layout_with_fr(net.bg) #选择fr这种layout
l <- norm_coords(l, ymin = -1, ymax = 1, xmin = -1, xmax = 1) #限定x,y轴的范围，从-1到1

par(mfrow=c(2,2), mar=c(1,1,1,1)) #同时显示4张图，两行两列
plot(net.bg, rescale=F, layout=l*0.4) #缩放率0.4
plot(net.bg, rescale=F, layout=l*0.6) #缩放率0.6
plot(net.bg, rescale=F, layout=l*0.8) #缩放率0.8
plot(net.bg, rescale=F, layout=l*1.0) #缩放率1.0

dev.off()

par(mfrow=c(1,3),mar=c(3,3,1,1))   #同时显示3张图，一行三列
l <- layout_with_kk(net.bg)
plot(net.bg, layout=l,main="layout l")

plot(net.bg, layout=layout_with_lgl, main="layout lgl")

plot(net.bg, layout=layout_with_mds,main="layout mds")

dev.off()

#####################################################################################################################
#Section 5
# Example
net.bg <- sample_pa(1000) ### 随机生成1000个数据
V(net.bg)$size <- 3
V(net.bg)$frame.color <- "white"
V(net.bg)$color <- "orange"
V(net.bg)$label <- ""
E(net.bg)$arrow.mode <- 0
E(net.bg)$arrow.size <- 0.2
plot(net.bg)      #普通的画法

plot(net.bg, layout=layout_randomly)   #用算法进行随机分配

par(mfrow=c(2,2), mar=c(1,1,1,1))
layouts <- grep("^layout_", ls("package:igraph"),value=TRUE)[-1]   #读取所有的layout,除了第一个，因为不是layout
layouts <- layouts[grepl("fr|kk|lgl|mds", layouts)]                #找到fr,kk,lgl,mds这4种
for(layout in layouts){
  print(layout)     #列出这几种layout的全名
  l <- do.call(layout,list(net.bg))       #对这4种进行应用
  plot(net.bg,edge.arrow.mode=0, layout=l, main=layout)
}
dev.off()

################################################################################################
#Section 6
#Summary
layouts <- grep("^layout_", ls("package:igraph"),value=TRUE)[-1]  #读取所有的layout,除了第一个，因为不是layout
layouts <- layouts[!grepl("bipartite|merge|norm|sugiyama|tree", layouts)] ###grepl is using as matching location
                                                                          ###除了bipartite, merge, norm, sugiyama, tree，其他的都画出来
par(mfrow=c(4,4), mar=c(1,1,1,1))     #分成4行4列，一共显示16张图的位置
for(layout in layouts){
  print(layout)
  l <- do.call(layout,list(net))
  plot(net,edge.arrow.mode=0, layout=l, main=layout)
}
dev.off()
################################################################################################
#Section 7
#Highlighting Aspect of the network
hist(links$weight)
mean(links$weight)
sd(links$weight)

##Example
cut.off <- mean(links$weight)     #设定风水岭，对数值进行筛选
net.sp <- delete_edges(net, E(net)[weight<cut.off])   #删掉小于cut off的
plot(net.sp)


E(net)$width <- 1.5      #无关
plot(net, edge.color=c("dark red", "slategrey")[(E(net)$type=="hyperlink")+1],vertex.color="gray40", layout=layout_in_circle, edge.curved=.3)

##Example
dev.off()
net.m <- net - E(net)[E(net)$type=="hyperlink"]   #将Node进行分类，这里是找出type为hyperlink的
net.h <- net - E(net)[E(net)$type=="mention"]     #将Node进行分类，这里是找出type为mention的

par(mfrow=c(1,2))
plot(net.h, vertex.color="orange", main="Tie: Hyperlink")   #Hyperlink是橙色
plot(net.m, vertex.color="lightsteelblue2", main="Tie: Mention")  #Mention是浅蓝

## To Make Sure Node Stay in the Same Location
l <- layout_with_fr(net)             #预先读取好layout,这样Node的位置就不再会变，方便比较
plot(net.h, vertex.color="orange", layout=l, main="Tie: Hyperlink")
plot(net.m, vertex.color="lightsteelblue2", layout=l, main="Tie: Mention")

## Showing the Communities
dev.off()  
par(mfrow=c(1,2))
clp <- cluster_label_prop(net)       #通过各种要求分成不同的communities
class(clp)

plot(clp,net,main="Label Communities")
V(net)$community <- clp$membership ####Need to know how they are divided in group
colrs <- adjustcolor(c("gray50", "tomato", "gold", "yellowgreen"),alpha=0.6)
plot(net,vertex.color=colrs[V(net)$community],main="Generate based on membership")

dev.off()

############################################################################################################
#Section 8
#Highlighting specific Nodes or Links
#在R里面有自带的算法能够算出最短路径，但是我不确定这个算法到底时候多优秀。不管怎么样，我都在这里为大家展示
#Distance这个函数可以算出指定两个Vertex之间的最短线路

dist.from.NYT <- distances(net, v=V(net)[media=="NY Times"],
                           to=V(net),weights = NA)
#设定颜色来表示距离，最近的为暗红色，远的为金色
oranges <- colorRampPalette(c("dark red","gold"))
col <- oranges(max(dist.from.NYT)+1)
col <- col[dist.from.NYT+1]

plot(net, vertex.color=col, vertex.label=dist.from.NYT, edge.arrow.size=.6,
     vertex.label.color="black")
#NY Times是0，然后离得最近的为1，最远的为3

#我们也可以标出特定两个Vertex之间的最短路线
news.path <- shortest_paths(net, from = V(net)[media=="MSNBC"], to = V(net)[media=="New York Post"], output = "both") # Edges和Nodes都highlight

ecol <- rep("gray80", ecount(net)) #不算是最短路径的部分是灰色
ecol[unlist(news.path$epath)] <- "orange"   #最短路径的部分是橙色的

ew <- rep(2, ecount(net))        #不算是最短路径的部分线宽是正常的
ew[unlist(news.path$epath)] <- 4   #最短路径的那部分线款是加粗的

vcol <- rep("gray40", vcount(net))     
vcol[unlist(news.path$vpath)] <- "gold"    #最短路径的部分，颜色会变成橙色

plot(net, vertex.color=vcol, edge.color=ecol, edge.width=ew, edge.arrow.mode=0)


############################################################################################################
#Section 9
#Plotting two-mode networks 
#在nodes2和links2的数据中同时出现了Network和其用户的信息，那么单纯的用之前的表示方法就无法特别有效的表现出来
#例子1，为了能更加清晰的阐述我的意思，我用之前的方法为大家先���画一幅图
head(nodes2)    #读取nodes2前6行的数据
head(links2)    #读取links2前6行的数据

par(mfrow=c(1,1))
net2
plot(net2,vertex.label=NA)    #在这幅图里面，是没法区分那些圆是data source，哪些是user
plot(net2)    #这幅图里面就可以看出一些是Source而另外一些是User,但是其实我们是有更好的方法的，例如下面这种方法

#Media outlets are blue squares, audience nodes are orange circles:
V(net2)$color <- c("steel blue", "orange")[V(net2)$type+1]  #这行是给net2这个table专门新建一个column叫color。c("steel blue","orange")是一个vector,里面包含着两种颜色。  
#[V(net2)$type+1]返还的是一连串位置。本身[V(net2)$type+1]返还的是TRUE或者FALSE,+1之后变成2或者1
V(net2)$shape <- c("square","circle")[V(net2)$type+1]    #一部分形状被assign成square，另一部分变成circle

#Media outlets will have name labels, audience members will not:
V(net2)$label <- ""
V(net2)$label[V(net2)$type==F] <- nodes2$media[V(net2)$type==F] #用Booleen判断方法过滤掉user那一部分的label
V(net2)$label.cex=.6      #调整大小
V(net2)$label.font=2

plot(net2,vertex.label.color="white", vertex.size=(2-V(net2)$type)*7)

#在igraph package里面，还有bipartite这种图片,包括树状图
plot(net2, vertex.size=7, layout=layout.bipartite) #无标签版 bipartite
plot(net2, vertex.label=nodes2$media,vertex.size=7, layout=layout.bipartite) #有标签版 bipartite
plot(net2,vertex.label=NA, vertex.size=7, layout=layout_as_bipartite)
plot(net2, vertex.size=7, layout=layout_as_tree) #部分标签版，书状图

plot(net2, vertex.shape="none", vertex.label=nodes2$media, vertex.label.color=V(net2)$color, vertex.label.font=2,
     vertex.label.cex=.6, edge.color="gray70", edge.width=2) #非常有用的一张图

install.packages('png')
library('png')

img.1 <- readPNG("~/Desktop/金蝶/polnet2016/Data files/Images/news.png") #导入两张Png的图片
img.2 <- readPNG("~/Desktop/金蝶/polnet2016/Data files/Images/user.png")

V(net2)$raster <- list(img.1, img.2)[V(net2)$type+1]

plot(net2, vertex.shape="raster", vertex.label=nodes2$media, vertex.label.font=2,
     vertex.label.cex=.6, edge.color="gray70", edge.width=2) #非常有用的一张图，替换了图标

img.3 <- readPNG("~/Desktop/金蝶/polnet2016/Data files/Images/puppy.png")
par(mar=c(0,0,0,0))
rasterImage(img.3, xleft=-2.5, xright = 0, ybottom = -2.5, ytop=0) #插入了一张狗狗(puppy)的图片

#现在将news和users分开来作图
par(mfrow=c(1,2))
net2.bp <- bipartite.projection(net2)

plot(net2.bp$proj1, vertex.label.color="black",vertex.shape="square", vertex.color="blue",vertex.label.dist=1,vertex.label.cex=.6,vertex.size=7, vertex.label.font=2,
     vertex.label=nodes2$media[!is.na(nodes2$media.type)])  #is.na()是一个booleen判断，这里先过滤出news的

plot(net2.bp$proj2, vertex.label.color="black", vertex.label.dist=1,vertex.label.cex=.6, vertex.size=7, vertex.label.font=2,
     vertex.label=nodes2$media[is.na(nodes2$media.type)])

par(mfrow=c(1,1))
dev.off() 
detach('package:png')
detach('package:igraph')

############################################################################################################
#Section 10
#Interactive JS visualization with visNetwork
install.packages('visNetwork')
library('visNetwork')
visNetwork(nodes, links, width="100%", height="600px", main="Network!")
#关于更多详细信息，参见 ?visNodes和?visEdges
?visNodes
?visEdges

#着下面开始，我们将更过数据本身的数据和图像挂钩，例如订阅量来决定Vertex的大小
nodes$shape <- "dot"        #这些都是一些调整Noded的属性
nodes$shadow <- TRUE
nodes$title <- nodes$media
nodes$label <- nodes$type.label
nodes$size <- nodes$audience.size
nodes$borderWidth <- 2

nodes$color.background <- c("slategrey", "tomato", "gold")[nodes$media.type] #给三种不同的media type不同的颜色
nodes$color.border <- "black"
nodes$color.highlight.background <- "orange"
nodes$color.highlight.border <- "darkred"

visNetwork(nodes, links) ##Example 1

#还可以将中间链接的线完全换成箭头
links$width <- 1+links$weight/8    #进一步对线宽，颜色之类的属性进行调整
links$color <- "gray"
links$arrows <- "middle"
links$smooth <- FALSE
links$shadow <- FALSE
visNetwork(nodes,links)

#并且我们可以让这个更人性化一些，例如用户可以选择看哪一部分，并且显示所点击最相邻的Vertex
visNetwork(nodes, links) %>%
  visOptions(highlightNearest = TRUE, 
             selectedBy = "type.label")


dev.off()
detach('package:visNetwork') #解除和visNetwork package的连接
########################################################################################################################
#Section 11
#Interactive and Dynamic Networks with ndtv-d3
install.packages('ndtv',dependencies = T)
install.packages('animation')
install.packages('statnet')
install.packages('networkDynamic')
library('statnet')
library('network')
library('ndtv')
library('animation')
net3 <- network(links, vertex.attr=nodes,matrix.type="edgelist",loop=F,multiple=F,ignore.eval=F)
net3[,]
net3 %n% "net.name" <- "Media Network"
net3 %v% "media"
net3 %n% "type"
net3 %v% "col" <- c("gray70","tomato","gold")[net3 %v% "media.type"]
plot(net3, vertex.cex=(net3 %v% "audience.size")/7, vertex.col="col")
plot(net3, vertex.cex=(net3 %v% "audience.size")/7, vertex.col="col",interactive=T)

par(mar=c(0,0,0,0))

render.d3movie(net3, usearrows = F, displaylabels = F,bg="#111111",
               vertex.border="#ffffff", vertex.col= net3 %v% "col",
               vertex.cex = (net3 %v% "audience.size")/8,
               edge.lwd = (net3 %e% "weight")/3, edge.col = '#55555599',
               vertex.tooltip = paste("<b>Name:</b>", (net3 %v% 'media'), "<br>",
                                      "<b>Type:</b>", (net3 %v% 'type.label')),
               edge.tooltip = paste("<b>Edge type:</b>", (net3 %e% 'type'), "<br>",
                                    "<b>Edge weight:</b>", (net3 %e% 'weight')),
               launchBrowser=F, filename="Media-Network.html")

#上面这个Media-Network.html会被生成文件，然后保存在所读取的文件夹里面
# ?plot.network 可以参考这个看看network具体是怎么用的

########################################################################################################################
#Section 12
#Network Evolution Animations
data(short.stergm.sim) #读取一个网上的数据，用于画动图的演示。详细的数据信息请参见:http://statnet.csde.washington.edu/workshops/SUNBELT/current/ndtv/ndtv_workshop.html
short.stergm.sim
plot(short.stergm.sim)
plot(network.extract(short.stergm.sim, at=1))
plot(network.extract(short.stergm.sim, at=2))
plot(network.extract(short.stergm.sim, at=3))
plot(network.extract(short.stergm.sim, at=4))
plot(network.extract(short.stergm.sim, at=5))

plot(network.extract(short.stergm.sim, onset=1, terminus = 5, rule="all"))

render.d3movie(short.stergm.sim,displaylabels=TRUE) #根据网上数据画出来的动图例子

