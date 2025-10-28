## MÔ TẢ TỔNG QUAN: 
## Các hàm trong tệp này được thiết kế để tạo và quản lý một đối tượng 
## ma trận đặc biệt, cho phép lưu trữ (cache) ma trận nghịch đảo 
## để tránh tính toán lặp lại, giúp tiết kiệm thời gian.
## makeCacheMatrix: Hàm tạo ra một "đối tượng ma trận đặc biệt" 
## có khả năng lưu trữ ma trận nghịch đảo (inverse) của chính nó.
makeCacheMatrix <- function(x = matrix()) {
  m <- NULL 
  set <- function(y) {
    x <<- y   
    m <<- NULL 
  }
  
  get <- function() {
    x
  }
  setsolve <- function(solve) {
    m <<- solve
  }
  getsolve <- function() {
    m
  }
  list(set = set, get = get,
       setsolve = setsolve,
       getsolve = getsolve)
}

## cacheSolve: Hàm tính toán ma trận nghịch đảo của đối tượng ma trận 
## đặc biệt được tạo bởi makeCacheMatrix. 
## Nếu nghịch đảo đã được tính và cache, nó sẽ trả về kết quả đã cache.
cacheSolve <- function(x, ...) {
  m <- x$getsolve()
  if(!is.null(m)) {
    message("getting cached data") 
    return(m)
  }
  data <- x$get()
  m <- solve(data, ...)
  x$setsolve(m)
  m
}
dm <- matrix(c(1, 2, 3, 4), 2, 2)
cachedm <- makeCacheMatrix(dm)
inversematrix <- cacheSolve(cachedm)
