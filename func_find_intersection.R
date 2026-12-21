
# 1. 定義固定斜直線的係數 (y-1 = 1/2(x-1) => -0.5x + y = 0.5, stronger feedback)
# y-1 = 2(x-1) => 2x-2 = y-1 => 2x-y = 1 => -2x + y = -1 (weaker feedback)
#x_c <- -1/2
#y_c <- 1
#equal <- 1/2

find_intersection <- function(c_val, x_c = -0.5, y_c = 1, equal = 0.5) {
  # 係數矩陣 A (第一列是平行線，第二列是固定斜線)
  A <- matrix(c(0.2, 0.8, 
                x_c,  y_c), nrow = 2, byrow = TRUE)
  
  # 常數向量 B
  B <- c(c_val, equal)
  
  # 解方程組 Ax = B
  # solve 會回傳一個長度為 2 的向量 [x, y]
  return(solve(A, B))
}

#test_point <- t(sapply(test_value, find_intersection))