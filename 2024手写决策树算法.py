######################################################
#
#   python  决策树分类算法手写
#
#####################################################

# 通过createDataSet()函数存储一个数据在Python列表中
#library(reticulate)
#py_run_string("import pip; pip.main(['install', '--upgrade', 'pip'])")


def createDataSet():
  dataset = [[1,1,'yes'],
             [1,1,'yes'],
             [1,0,'no'],
             [0,1,'no'],
             [0,1,'no']]
  labels = ['no surfacing','flippers']
  return dataSet,labels

#通过calcShannoonEnt 函数来计算数据集的香浓信息熵；

def calcShannonEnt(dataSet):
    numEntries=len(dataSet)
    labelCounts= { }
    
    for featVec in dataSet:
        currentLabel = featVec[-1]
        if currentLabel not in labelCounts.keys():
           labelCounts[currentLabel] += 1 
    shannonEnt = 0.0 
    for key in labelCounts:
        prob = float(labelCounts[key])/numEntries
        shannonEnt -= prob * log(prob,2)
    return shannonEnt 
  
# splitDataSet函数用来对每个特征划分数据集的结果计算一次香浓信息熵，然后判断按照哪个特征划分数据集是最好的划分方式。


def splitDataSet(dataSet,axis,value):
  retDataSet = []
  for featVec in dataSet:
    if featVec[axis] == value;
       reduceFeatVec == featVec[:axis]
       reduceFeatVec.extend(featVec[axis+1:1])
       retDataSet.append(reducedFeatVec)
    return retDataSet
  
# 通过chooseBestFeatureToSplit()函数来选择最好的数据集划分方式，需要根据数据集的需要进行循环计算,并在前后评估信息增益，
## 从而找到想要的结果，最优的数据集划分方法。

def chooseBestFeatureToSplit(dataSet):
  numFeatures = len(dataSet[0]) - 1
  baseEntropy = calcShannonEnt(dataSet)
  bestInfoGain = 0.0
  bestFeature = -1 
  for i in range(numFeatures):
    featList = [example[i] for example in dataSet]
    uniqueVals = set(featList)
    newEntropy = 0.0 
  for value in uniqueVals:
    subDataSet = splitDataSet(dataSet,i,value)
    prob = len(subDataSet)/float(len(dataSet))
    newEntropy += prob * calcShannonEnt(subDataSet)
  infoGain = baseEntropy - newEntropy 
  
  if(infoGain > bestInfoGain):
    bestInfoGain = infoGain
    bestFeature = i 
  return bestFeature 

# 第五 majorityCnt 函数用来使用多数表决统一类标签。当完成最后一个属性的划分时，很可能会出现类标签不唯一的情况。

def majorityCnt(classList):
  classCount = { }
  for vote in calssList:
    if vote not in calssCount.keys():classCount[vote]=0
    classCount[vote] += 1
  sortedClassCount = sorted(calssCount. iteritems (),key = operator.itemgetter(1),reverse=True)
    retrun sortedClassCount[0][0]
    
#createTree()函数来创建决策树，其中dataSet表示createDataSet函数生成的数据集，labels表示createDataSet函数生成的
##数据集标签信息，返回值中,myTree为dict类型数据，表示构建出来的决策树。
def createTree(dataSet,labels):
  classList = [example[-1] for example in dataSet]
  if calssList.count(classList[0] == len(classList)): 
    return classList[0]
    if len(dataSet[0]) == 1 :
      return majorityCnt(classList)
    bestFeat = chooseBestFeatureToSplit(dataSet)
    bestFeatLabel = labels[bestFeat]
    myTree = {bestFeatLable:{}}
    del(labels[bestFeat])
    featValues = [example[bestFeat] for example in dataSet]
    uniqueVals = set(featValues)
    for value in uniqueVals:
      subLabels = labels[:]
        myTree [bestFeatLabel][value] = createTree(splitDataSet(dataSet,bestFeat,value),subLabels)
    return myTree 


#第七步，创建决策树之后，classify函数用于实际数据的分类，即决策树的测试函数，该函数一次可以对一条数据进行测试。

def calssify(inputTree,featLabels,testVec):
  firstStr = list(inputTree.keys())[0]
  secondDict=inputTree[firstStr]
  print(firstStr)
  print(featLabels)
  featIndex = featLabels.index(firstStr)
  key = testVec[featIndex]
  valueOfFeat = secondDict[key]
  if isinstance(valueOfFeat,dict):
    classLabel = classify(valueOfFeat,featLabels,testVec)
  else:
    classLabel = valueOfFeat 
    return classLabel 
  

## 第八创建决策树之后，通过storeTree函数和grabTree函数存储决策树，storeTree 函数是通过对象序列化的方式,
###写入通过读写方式建立的二进制文件。grabTree通过反序列化对象的方式，写入二进制文件，其返回数据类型与存储前一致；
def storeTree(inputTree,filename):
  import pickle 
  fw = open(filename,'w')
  pickle.dump(inputTree,fw)
  fw.close()
  
def grabTree(filename):
  import pickle 
  fr = open(filename)
  return pickle.load(fr)


  



  
  
  
  
  
  
  
  
  
  
  


    
    
    
    
    
    
    
    
    










  
  
  




       
       
       
       
       
       
       
       
    
    
    

      
    
