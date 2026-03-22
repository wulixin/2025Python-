######################################################
#
#   python  手写AdaBoost自适应增强算法
#
#####################################################



## 第一通过loadSimpData 函数创建单层鞠策书的数据集，最后返回的dataMat表示数据矩阵，classLabels表示数据标签；

def loadSimpleData():
  datMat = matrix([[1.,2.1],
     [2.,1.1],
     [1.3,1.],
     [1.,1.],
     [2.,1.]])
  classLabels = [1.0,1.0,-1.0,-1.0,1.0]
  return datMat,calssLabels 

## 通过定义loadDataSet 函数从文件中读取数据集。

def loadDataSet(filename):
  numFeat = len(open(fileName).readline().split('\t'))
  dataMat = [];labelMat = []
  fr = open(fileName)
  for line in fr.readlines():
    lineArr = []
    curLine = line.strip().split('\t')
    for i in range(numFeat-1):
      lineArr.append(float(curLine[i]))
    dataMat.append(lineArr)
    labelMat.append(float(curLine[-1]))
  return dataMat,labelMat 

## 第三步 通过stumpClassify函数这一单层决策树分类函数，软分类器，基本分类器，来进行分类，其中dataMatrix为数据矩阵，dimen表示
###第dimen列，也就是第几个特征，threshVal为阈值，threshIneq为标签，最后返回retArray为分类结果.
def stumpClassify(dataMatrix,dimen,threshVal,threshIneq):
the data 
      retArray = ones((shape(dataMatrix)[0],1))
    if threshIneq == 'lt':
      retArray[dataMatrix[:,dimen] <= threshVal] = -1.0
    else:
      retArray[dataMatrix[:,dimen] >= threshVal] = -1.0 
    return retArray 
  
  
##通过buildStump 函数来找到数据集上最佳的单层决策树，单层决策树是指考虑其中的一个特征，在该特征的基础上进行分类，寻找分类错误最低的
###的阈值即可，其中dataArr为数据矩阵，classLabels表示数据标签，D为样本权重，在最后的返回值中，bestStump是最佳单层决策树信息，minError
###为最小误差，bestClasEst 为最佳的分类结果，再函数中，最小误差初始化为无穷大，然后遍历所有特征，找到特征中的最小值和最大值。
###计算阈值查询的步长，在该阈值下，如果小于阈值，则分类为-1，大于和小于阈值的情况，均需要遍历所有特征。接下来计算阈值和分类结果。
### 初始化误差矩阵，分类正确的，设为0，基于权重向量D而不是其他错误计算指标来评价分类器，不同的分类器计算方法不一样。
### 找到误差最小的分类方法，即找到当前最好的弱分类器。

def buildStump(dataArr,classLabels,D):
  dataMatrix = mat(dataArr); labelMat = mat(classLabels).T
  m,n = shape(dataMatrix)
  numSteps = 10.0; bestStump = { };bestClasEst = mat(zeros((m,1)))
  minError = inf 
  for i in range(n):
    rangeMin = dataMatrix[:,i].min()
    rangeMax = dataMatrix[:,i].max()
    
    stepSize = (rangeMax - rangeMin)/numSteps
    for j in range(-1,int(numSteps)+1):
      for inequal in ['lt','gt']:
        threshVal = (rangeMin + float(j)*stepSize)
        predictedVals = stumpClassify(dataMatrix,i,threshVal,inequal)
        errArr=mat(ones((m,1)))
        errArr[predictedVals == labelMat] = 0 
        weightedError = D.T*errArr
        #print 'split:dim %d,thresh % .2f,thresh inequal: % s,the weighted error %.3f' %(i,threshVal,inequal,weightedError)
        if weightedError = weightedError 
        bestClassEst = predictedVals.copy()
        bestStump['dim'] = i 
        bestStump['thresh'] = threshVal 
        bestStump['indeq'] = inequal 
    return bestStump,minError,bestClasEst
  

##第五 定义AdaBoost的核心函数AdaBoostTrainDS设置训练过程，并使用AdaBoost算法提升弱分类器的性能，其中dataArr为数据矩阵
###classLabels 表示数据标签，numIt为最大迭代次数。在最后的饿返回值中，weakclassArr是训练好的分类器.aggClassEst为类别估计累计值；
###在函数中，定义一个数组存储每一个弱分类器计算的结果，默认存储错误率全部为0，构建单个单层决策树，计算弱学习算法权重alpha，
###使得error不等于0，因为分母不能等于0.存储弱学习算法权重和单层决策树.计算E的指数项，根据样本权重公式，跟新权重，计算AdaBoost误差
### 当误差为0的时候，退出循环，计算类别估计累计值，注意，这里包括了目前已经训练好的每一个弱分类器。机损目标的集成分类器分类错误率
### 如果错误率为O，则整个集成算法停止，训练完成。

def AdaBoostTrainDS(dataArr,classLabels,numIt=40):
  weakClassArr = { }
  m = shape(dataArr)[0]
  D = mat(ones((m,1))/m)
  aggClassEst = mat(zeros((m,1)))
  for i in range(numIt):
    bestStump,error,classEst = buildStump(dataArr,classLabels,D)
    #print "D:",D.T
    alpha = float(0.5*log((1.0-error)/max(error,le-16)))
    bestStump['alpha'] = alpha
    weakClassArr.append(bestStump)
    # print "calssEst:",classEst.T
    expon = multiply(-1*alpha*mat(classLabels).T,classEst)
    D = multiply(D,exp(expon))
    D = D/D.sum()
    aggClassEst += alpha*classEst
    #print "aggClassEst:",aggClassEst.T
    aggErrors = multiply(sign(aggClassEst)) != mat(classLabels).T,ones((m,1))
    errorRate = aggErrors.sum()/m
    print("total error:",errorRate)
    if errorRate == 0.0:break 
  return weakClassArr,aggClassEst 

## 第六步定义AdaBoost分类函数adaClassify函数，其中，datToClass为带分类样例,classifierArr是训练好的分类器最后返回分类结果。

def adaClassify(datToClass,classifierArr):
  dataMatrix = mat(datToClass) #do stuff similar to last aggClassEst in AdaBoostTrainDS
  m = shape(dataMatrix)[0]
  aggClassEst = mat(zeros((m,1)))
  for i in range(len(classifierArr)):
    classEst = stumpClassify(dataMatrix,classifierArr[i]['dim'],\
                    classifierArr[i]['thresh'],\
                    classifierArr[i]['ineq']) #call stump classify 
    aggClassEst += classifierArr[i]['alpha'] *classEst 
    print(aggClassEst)
  return sign(aggClassEst)

if __name__ == '__main__':
  dataArr,classLabels = loadSimpData()
  weakClassArr,aggClassEst = AdaBoostTrainDS(dataArr,classLabels)
  print(adaClassify([[0,0],[5,5]],weakClassArr))
  
  
  
  
  
  
  
  
  
  



                    
  








    
    
    
    
    
    
    
    
    
    
  
  
  
  
  
  
  
  
  
  
  









        
        
        
        
        
    
    
    
    
    
  
  
  
  
  
  
  
  
  
  















  
  
  
  
  
  
  
  
  
  










