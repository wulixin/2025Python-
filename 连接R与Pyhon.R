# 1. 安装或加载 reticulate
if (!require("reticulate")) install.packages("reticulate")
library(reticulate)

# 2. 明确告诉 reticulate 使用哪个 Python 环境
use_virtualenv("/Users/wulixin/.virtualenvs/r-reticulate", required = TRUE)

# 3. 验证是否成功
py_config()

# 在 R 中调用系统命令
system("source /Users/wulixin/.virtualenvs/r-reticulate/bin/activate && pip install jupyter pyyaml ipykernel pandas")

# 或者使用 reticulate 直接安装（实验性）
# py_install(c("jupyter", "pyyaml", "ipykernel"), envname = "r-reticulate")

# 1. 重新安装 reticulate（可选，如果存在问题）
if (!require("reticulate")) install.packages("reticulate")

# 2. 加载并明确指定使用 r-reticulate 环境
library(reticulate)
use_virtualenv("/Users/wulixin/.virtualenvs/r-reticulate", required = TRUE)

# 3. 关键：测试 Python 是否能被调用
py_config() # 应该指向 r-reticulate 的 python
py_run_string("print('Hello from Python!')") # 测试执行
