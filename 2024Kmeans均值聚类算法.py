######################################################
#
#   python  手写K均值聚类的算法代码
#
#####################################################


##第一 通过loadDataSet 函数从文件中导入数据

def loadDataSet(filename):
  dataMat = [ ]
  fr = open(fileName)
  for line in fr.readlines():
    curLine = line.strip().split('\t')
    fltLine = list(map(float,curLine))
    dataMat.append(fltLine)
  return dataMat 


## 第二通过distEclud 函数计算两个向量的欧氏距离

def distEclud(vecA,vecB):
  return sqrt(sum(power(vecA-vecB,2)))  #la.norm(vecA-vecB)


## 通过randCent()函数，随机选取K个聚类质心,其中dataSet为数据集，K为质心个数，最后返回质心

def randCent(dataSet,k):
  n = shape(dataSet)[1]
  centroids = mat(zeros((k,n)))
  for j in range(n): #create random cluster centers ,within bounds or each dimension 
     minJ = min(dataSet[:,j])
     rangeJ = float(max(dataSet[:,j]) - minJ)
     centroids[;,j] = mat(minJ + rangeJ * random.rand(k,1))
  return centroids 

## 第四个通过Kmeans函数，定义K均值聚类函数,其中dataSet 为数据集，K表示分类为K类，distMeas为计算数据到质心距离,createCent为创建质心函数
### 在最后的返回值中，centroids表示质心位置,clusterAssment中第一列是所属分类的下标，第二列是点到质心距离，即创建K个点作为起点质心
### 即创建K个点作为起点质心；

def kMeans(dataSet,k,distMeas=distEclud,createCent = randCent):
  m = shape(dataSet)[0]
  clusterAssment = mat(zeros((m,2)))
  centroids = createCent(dataSet,k)
  clusterChanged = True
  while clusterChanged:
    clusterChanged = False
    for i in range(m):
      minDist = inf; minIndex = -1 
      for j in range(k):
        distJI = distMeas(centroids[j,:],dataSet[i,:])
        if distJI < minDist:
          minDist = distJI;minIndex = j 
      if clusterAssment[i,o] != minIndex:clusterChanged = True 
      clusterAssment[i,:] = minIndex,minDist * 2 
   print(centroids)
   for cent in range(k):
     ptsInClust = dataSet[nonzero(clusterAssment[:,].A == cent)[0]]
     centroids[cent,:] = mean(ptsInClust,axis=0) # assign centroid to mean 
   return centroids,clusterAssment 
 
## 第五步，通过biKmeans函数定义biKmeans聚类函数其中dataSet 为数据集，K表示为K类，distMeas 为计算数据到质心的距离。在最后的返回值
###中，centroids表示质心位置，clusterAssment中第一列是所属分类下标,第二列是点到质心的距离。最后返回K个聚类,聚类结果及误差；

def biKmeans（dataSet,k,distMeas=disEclud):
  m = shape(dataSet)[0]
  clusterAssment = mat(zeros((m,2)))
  centroid0 = mean(dataSet,axis=0).tolist()[0]
  centList = [centroid0]
  for j in range(m):
    clusterAssment[j,1] = distMeas(mat(centroid0),dataSet[j,:])**2
  while (len(centList) < k):
    lowestSSE = inf 
    for i in range(len(centList)):
      ptsInCurrCluster = dataSet[nonzero(clusterAssment[:,0].A == i)[0],:]
      centroidMat,splitClustAss = kMeans(ptsInCurrCluster,2,distMeas)
      seeSplit = sum(splitClustAss[:,1])
      seeNotSplit = sum(clusterAssment[nonzero(clusterAssment[:,0].A!=i)[0],1])
      print("seeSplit,and notSplit:",seeSplit,sseNotSplit)
      if (seeSplit + seeNoSplit) < lowestSSE:
        bestCenToSplit = i 
        bestNewCents = centroidMat 
        bestClustAss = splitClustAss.copy()
        lowestSSE = sseSplit + sseNotSplit
      bestClustAss[nonzero(bestClustAss[:,0].A==1)[0],0] = len(centList)
      #change 1 to 3,4,or wahtever 
      bestClustAss[nonzero(bestClustAss[:,0].A = = 0)[0],0] == bestCentToSplit 
      print('the bestCentToSplit is:',bestCentToSplit)
      print('the len of bestClustAss is:',len(bestClustAss))
      
      centList[bestCentSplit] = bestNewCents[0.:].tolist()[0]
      clusterAssment[nonzero(clusterAssment[:,0].A==bestCentToSplit)[0],:] = bestClustAss
    return mat(centList),clusterAssment 
  
## 通过testSet.txt 文件测试kMeans函数和biKmeans 函数

datMat = mat(loadDataSet('testSet.txt'))
myCentroids,clustAssing = kMeans(dataMat,4)

datMat3 = mat(loadDataSet('testSet2.txt'))
centList,myNewAssments=biKmeans(dataMat3,3)

## 通过plot 函数绘制元数据集图像，其中dataSet 为数据集
 def plot(dataSet):
   x =dataSet[;,0].tolist
   y =dataSet[:,1].tolist
   plt.scatter(x,y)
   plt.show()
   
   
      
        
        
        
        
        
        
  












     
     
     
     
     
     
    























