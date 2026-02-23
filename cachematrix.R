## These functions allow for the creation of a special matrix object 
## that can cache its inverse, saving computation time for repeated use.

## 1. makeCacheMatrix: This function creates a special "matrix" object 
##    that can store (cache) its inverse.

makeCacheMatrix <- function(x = matrix()) {
    inv <- NULL
    set <- function(y) {
        x <<- y
        inv <<- NULL
    }
    get <- function() x
    setInverse <- function(inverse) inv <<- inverse
    getInverse <- function() inv
    list(set = set, get = get,
         setInverse = setInverse,
         getInverse = getInverse)
}

## 2. cacheSolve: This function computes the inverse of the matrix 
##    returned by makeCacheMatrix. If the inverse has already been 
##    calculated (and the matrix hasn't changed), it retrieves the 
##    inverse from the cache.

cacheSolve <- function(x, ...) {
    ## Check if the inverse is already cached
    inv <- x$getInverse()
    
    if (!is.null(inv)) {
        message("getting cached data")
        return(inv)
    }
    
    ## If not cached, get the matrix data
    data <- x$get()
    
    ## Calculate the inverse using the solve() function
    inv <- solve(data, ...)
    
    ## Store the calculated inverse in the cache
    x$setInverse(inv)
    
    ## Return the result
    inv
}
