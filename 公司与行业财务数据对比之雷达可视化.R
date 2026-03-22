

library(ggradar)
library(fmsb)

library(reshape2)
library(ggplot2)
library(scales)

maxmin <- data.frame(
  total  = c(5, 1),
  phys   = c(15, 3),
  psycho = c(3, 0),
  social = c(5, 1),
  env    = c(5, 1)
)
dat <- data.frame(
  total  = runif(3, 1, 5),
  phys   = rnorm(3, 10, 2),
  psycho = c(0.5, NA, 3),
  social = runif(3, 1, 5),
  env    = c(5, 2.5, 4)
)

normalised_dat <- as.data.frame(mapply(
  function(x, mm)
  {
    (x - mm[2]) / (mm[1] - mm[2])
  },
  dat,
  maxmin
))

normalised_dat$id <- factor(seq_len(nrow(normalised_dat)))
long_dat <- melt(normalised_dat, id.vars = "id")

ggplot(long_dat, aes(x = variable, y = value, colour = id, group = id)) +
  geom_line() +
  coord_polar(theta = "x", direction = -1) +
  scale_y_continuous(labels = percent)


CalculateGroupPath4 <- function(df) {
  angles = seq(from=0, to=2*pi, by=(2*pi)/(ncol(df)-1)) # find increment
  xx<-c(rbind(t(plot.data.offset[,-1])*sin(angles[-ncol(df)]),
              t(plot.data.offset[,2])*sin(angles[1])))
  yy<-c(rbind(t(plot.data.offset[,-1])*cos(angles[-ncol(df)]), 
              t(plot.data.offset[,2])*cos(angles[1])))
  graphData<-data.frame(group=rep(df[,1],each=ncol(df)),x=(xx),y=(yy))
  return(graphData)
}
CalculateGroupPath5 <- function(mydf) {
  df<-cbind(mydf[,-1],mydf[,2])
  myvec<-c(t(df))
  angles = seq(from=0, to=2*pi, by=(2*pi)/(ncol(df)-1)) # find increment
  xx<-myvec*sin(rep(c(angles[-ncol(df)],angles[1]),nrow(df)))
  yy<-myvec*cos(rep(c(angles[-ncol(df)],angles[1]),nrow(df)))
  graphData<-data.frame(group=rep(mydf[,1],each=ncol(mydf)),x=(xx),y=(yy))
  return(graphData)
}

microbenchmark::microbenchmark(CalculateGroupPath(plot.data.offset),
                               CalculateGroupPath4(plot.data.offset),
                               CalculateGroupPath5(plot.data.offset), times=1000L)
Unit: microseconds


###################################
##Radar Plot Code
##########################################
##Assumes d is in the form:
# seg  meanAcc sdAcc   meanAccz sdAccz meanSpd   sdSpd   cluster
# 388  -0.038   1.438   -0.571  0.832  -0.825   0.095       1
##where seg is the individual instance identifier
##cluster is the cluster membership
##and the variables from meanACC to sdSpd are used for the clustering
##and thus should be individual lines on the radar plot
radarFix = function(d){
  ##assuming the passed in data frame 
  ##includes only variables you would like plotted and segment label
  d$seg=as.factor(d$seg)
  ##find increment
  angles = seq(from=0, to=2*pi, by=(2*pi)/(ncol(d)-2))
  ##create graph data frame
  graphData= data.frame(seg="", x=0,y=0)
  graphData=graphData[-1,]
  
  
  
  for(i in levels(d$seg)){
    segData= subset(d, seg==i)
    for(j in c(2:(ncol(d)-1))){
      ##set minimum value such that it occurs at 0. (center the data at -3 sd)
      segData[,j]= segData[,j]+3
      
      graphData=rbind(graphData, data.frame(seg=i, 
                                            x=segData[,j]*cos(angles[j-1]),
                                            y=segData[,j]*sin(angles[j-1])))
    }
    ##completes the connection
    graphData=rbind(graphData, data.frame(seg=i, 
                                          x=segData[,2]*cos(angles[1]),
                                          y=segData[,2]*sin(angles[1])))
    
  }
  graphData
  
}

radarData = ddply(clustData, .(cluster), radarFix)
ggplot(radarData, aes(x=x, y=y, group=seg))+
  geom_path(alpha=0.5,colour="black")+
  geom_point(alpha=0.2, colour="blue")+
  facet_wrap(~cluster)



devtools::install_github("ricardo-bion/ggradar", dependencies=TRUE)
library(ggradar)

suppressPackageStartupMessages(library(dplyr))
library(scales)
library(tibble)

mtcars %>%
  rownames_to_column( var = "group" ) %>%
  mutate_at(vars(-group),funs(rescale)) %>%
  tail(4) %>% select(1:10) -> mtcars_radar

ggradar(mtcars_radar) 



library(dplyr);
library(tidyr);
library(ggplot2)
#make some data
data = mtcars[c(27,19,16),]
data$model=row.names(data)

#connvert data to long format and also rescale it into 0-1 scales
data1 <- data %>% gather(measure,value,-model) %>% group_by(measure) %>% mutate(value1=(value-min(value))/(max(value)-min(value)))

is.linear.polar <- function(coord) TRUE
ggplot(data1,aes(x=measure,y=value1,color=model,group=model))+geom_line()+coord_polar()


library(fmsb)
# Data must be given as the data frame, where the first cases show maximum.
maxmin <- data.frame(
  total=c(5, 1),
  phys=c(15, 3),
  psycho=c(3, 0),
  social=c(5, 1),
  env=c(5, 1))
# data for radarchart function version 1 series, minimum value must be omitted from above.
RNGkind("Mersenne-Twister")
set.seed(123)
dat <- data.frame(
  total=runif(3, 1, 5),
  phys=rnorm(3, 10, 2),
  psycho=c(0.5, NA, 3),
  social=runif(3, 1, 5),
  env=c(5, 2.5, 4))
dat <- rbind(maxmin, dat)
VARNAMES <- c("Total\nQOL", "Physical\naspects", "Phychological\naspects", 
              "Social\naspects", "Environmental\naspects")
op <- par(mar=c(1, 2, 2, 1), mfrow=c(2, 3))
radarchart(dat, axistype=1, seg=5, plty=1, vlabels=VARNAMES, 
           title="(axis=1, 5 segments, with specified vlabels)", vlcex=0.5)
radarchart(dat, axistype=2, pcol=topo.colors(3), plty=1, pdensity=c(5, 10, 30), 
           pangle=c(10, 45, 120), pfcol=topo.colors(3), 
           title="(topo.colors, fill with hatching, axis=2)")
radarchart(dat, axistype=2, pcol=topo.colors(3), plty=1, 
           pfcol=adjustcolor(topo.colors(3), 0.3), 
           title="(topo.colors, fill with transparency, axis=2)")
radarchart(dat, axistype=3, pty=32, plty=1, axislabcol="grey", na.itp=FALSE,
           title="(no points, axis=3, na.itp=FALSE)")
radarchartcirc(dat, axistype=3, pty=32, plty=1, axislabcol="grey", na.itp=FALSE,
               title="(no points, axis=3, na.itp=FALSE, circular radar grid)")
radarchart(dat, axistype=1, plwd=1:5, pcol=1, centerzero=TRUE, 
           seg=4, caxislabels=c("worst", "", "", "", "best"),
           title="(use lty and lwd but b/w, axis=1,\n centerzero=TRUE, with centerlabels)")
par(op)


library(ggradar)
library(dplyr)

# 数据准备（假设为教育、医疗、基础设施三个指标）
data_radar <- data.frame(
  地区 = c("青海", "陕西", "甘肃", "宁夏", "新疆"),
  教育 = c(5, 8, 6, 4, 7),
  医疗 = c(6, 7, 5, 6, 8),
  基础设施 = c(4, 9, 5, 5, 6)
)

# 标准化到0-1范围
data_scaled <- data_radar %>%
  mutate(across(where(is.numeric), ~ scales::rescale(., to = c(0, 1))))

ggradar(data_scaled,
           axis.label.size = 4,
           group.colors = c("#1B9E77", "#D95F02", "#7570B3", "#E7298A"),
           legend.position = "bottom") +
           labs(title = "西北地区标准化指标对比")


library(plotly)

# 示例数据（新疆与其他地区对比）
data_plotly <- data.frame(
  指标 = c("教育", "医疗", "基础设施", "人口增长"),
  新疆 = c(7, 8, 6, 8),
  青海 = c(5, 6, 4, 7)
)

# 绘制交互式雷达图
fig <- plot_ly(
  type = 'scatterpolar',
  fill = 'toself'
) 
fig <- fig %>%
  add_trace(
    r = data_plotly$新疆,
    theta = data_plotly$指标,
    name = '新疆'
  ) %>%
  add_trace(
    r = data_plotly$青海,
    theta = data_plotly$指标,
    name = '青海'
  ) %>%
  layout(
    polar = list(radialaxis = list(visible = T, range = c(0,10))),
    title = "新疆 vs 青海 - 发展指标对比"
  )
fig


library(ggiraphExtra)

# 数据示例（宁夏、甘肃、陕西的指标）
data_gg <- data.frame(
  地区 = rep(c("宁夏", "甘肃", "陕西"), each = 3),
  指标 = rep(c("教育", "医疗", "基础设施"), 3),
  值 = c(4, 6, 5, 6, 5, 5, 8, 7, 9)
)

# 绘制雷达图
ggRadar(
  data = data_gg,
  aes(group = 地区, colour = 地区, facet = 指标),
  interactive = TRUE  # 启用交互
) +
  theme_minimal() +
  labs(title = "西北地区分面雷达图")


# 安装与加载
devtools::install_github("andreacirilloac/radar")
library(radar)

# 数据输入（直接向量形式）
values <- c(教育 = 7, 医疗 = 8, 基础设施 = 6, 人口 = 9)
radar(values)


library(radarchart)

labs <- c("Communicator", "Data Wangler", "Programmer",
          "Technologist",  "Modeller", "Visualizer")

scores <- list(
  "Rich" = c(9, 7, 4, 5, 3, 7),
  "Andy" = c(7, 6, 6, 2, 6, 9),
  "Aimee" = c(6, 5, 8, 4, 7, 6)
)

chartJSRadar(scores = scores, labs = labs, maxScale = 10)

