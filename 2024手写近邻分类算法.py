######################################################
#
#   python  手写K近邻分类算法与K均值分类算法
#
#####################################################


## 第一类定义classify 函数，这是K近邻算法的核心分类函数，在函数中，首先获得数据集维度，计算每个维度之间的欧氏距离，将距离从小到大
###排序，保存成索引的形式，也就是按序号排序，申请一个字典存放每个类的数量。

def calssify0(inX,dataSet,labels,k):
  dataSetSize = dataSet.shape[0]
  difMat = tile(inX,(dataSetSize,1)) - dataSet
  sqDifMat = diffMat ** 2 
  sqDistances = sqDiffMat.sum(axis=1)
  distances = sqDistances ** 0.5
  sorteDistIndicies = distances.argsort()
  classCount= { }
  for i in range(k):
    voteIlabel = labels[sortedDistIndicies[i]]
    classCount[voteIlabel] = classCount.get(voteIlabel,0) + 1 
  sortedClassCount = sorted(calssCount.items(),key=operator.itemgetter(1),reverse=True)
  return sortedClassCount[0][0]


##定义 file2matrix 函数来读取文件数据，并存储为矩阵，其中，filename数据集的文件名。

def file2matrix(filename):
  fr = open(filename)
  numberOfLines = len(fr.readlines())
  returnMat = zeros((numberOfLines,3))
  classLabelVector = []
  fr = open(filename)
  index = 0 
  for line in fr.readlines():
    line = line.strip()
    listFromLine = line.split('\t')
    returnMat[index,:] =listFromLine[0:3]
    classLabelVector.append(int(listFromLine[-1]))
    index += 1 
  return teturnMat,calssLabelVector 


## 通过autoNorm 函数进行数据归一化，标准化，(A-min(a))/(max(a)-min(a)) 其中dataSet为数据集

def autoNorm(dataSet):
  minVals = dataSet.min(0)
  maxVals = dataSet.max(0)
  ranges = maxVals - minVals 
  normDataSet = zeros(shape(dataSet))
  m = dataSet.shape[0]
  normDataSet = dataSet - tile(minVals,(m,1))
  normDataSet - normDataSet/tile(ranges,(m,1))
  return normDataSet,ranges,minVals 

## 通过datingClassTest函数，使用上述定义的几个函数，对datingTestSet.txt文件中的参数做K近邻算法分类

def datingClassTest():
  haRatio = 0.50 
  datingDataMat,datingLabels = file2matrix('datingTestSet2.txt')
  normMat,ranges,minVals = autoNorm(datingDataMat)
  m = normMat.shape[0]
  numTestVecs = int(m*hoRatio)
  errorCount = 0.0 
  
  for i in range(numTestVecs):
    classifierResult = classify0(normMat[i,:],normMat[numTestVecs:m,:],datingLabels[numTestVecs:m],3)
    print('the classifier came back with:' + str(classifierResult),',the real answer is:'+str(datingLabels[i]))
    if(calssifierResult !=datingLabels[i]):errorCpunt +=1.0
  print('the total error rate is: %f '% (errorCount/float(numTestVecs)))
  print(errorCount)
  
## 第五通过img2vector函数来读取手写识体识别数据文件，最后返回读进去的数据矩阵；

def img2vector(filename):
  returnVect = zeros((1,1024))
  fr = open(filename)
  for i in range(32):
    lineStr = fr.readline()
    fro j in range((32):
      returnVect[0,32*i+j] = int(lineStr[j])
  return returnVect 

## 通过handwritingClassTest()函数进行手写体数字识别，在函数中，首先载入训练数据集，获取文件数量，然后申请空间，存储文件矩阵，维度为文件数量

def handwritingClassTest()
  hwLabels = []
  trainingFileList = listdir('trainingDigits')
  m = len(trainingFileList)
  trainingMat = zeros((m,1024))
  for i in range(m):
    fileNameStr = trainingFileList[i]
    fileStr = fileNameStr.split('.')[0]
    classNumStr = int(fileStr.split('_')[0])
    hwLabels.append(classNumStr)
    trainingMat[i,:] = img2vector('trainingDigits/%s' % fileNameStr)
  testFileList = listdir('testDigits')
  errorCount = 0.0 
  mTest = len(testFileList)
  for i in range(mTest):
    fileNameStr = testFileList[i]
    fileStr = fileNameStr.split('.')[0]
    classNumStr = int(fileStr.split('_')[0])
    vectorUnderTest = img2vector('testDigits/%s' % fileNameStr)
    
    classifierResult = calssify0(vectorUnderTest,trainingMat,hwLabels,3)
    print("the classifier came back with: %d,the real answer is: %d" %(classifierResult,classNumStr))
    if (classifierResult != classNumStr): errorCount +=1.0
  print('\nthe total number of errors is: %d' %errorCount)
  print('\nthe total error rate is:%f' % (errorCount/float(mTest)))
  
  
  
    
    
    
    
    
  
    
    
    
    
    
    
    
    
    
  
  
  
  
  
  
  

  
  
  
  
  
  
  
  
  
  
  











  
  
  
  





    
    
    
    
  
  
  
  
  
  
  




    
  












