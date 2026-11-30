## Caching the inverse of a matrix
##
## Inverting a matrix can be expensive, so these two functions store
## (cache) the inverse the first time it is computed. If the inverse is
## needed again and the matrix has not changed, the cached value is
## returned instead of being recalculated. This uses R's lexical scoping
## and the <<- operator to keep state inside the special "matrix" object.

## makeCacheMatrix: creates a special "matrix" object, which is a list of
## four functions:
##   set(y)          - store a new matrix (and clear any cached inverse)
##   get()           - return the stored matrix
##   setinverse(inv) - store the inverse in the cache
##   getinverse()    - return the cached inverse (NULL if not yet computed)

makeCacheMatrix <- function(x = matrix()) {
        inv <- NULL
        set <- function(y) {
                x <<- y
                inv <<- NULL
        }
        get <- function() x
        setinverse <- function(inverse) inv <<- inverse
        getinverse <- function() inv
        list(set = set, get = get,
             setinverse = setinverse,
             getinverse = getinverse)
}


## cacheSolve: returns the inverse of the special "matrix" created by
## makeCacheMatrix. If the inverse has already been calculated (and the
## matrix has not changed), it is retrieved from the cache with a message.
## Otherwise it is computed with solve(), stored in the cache, and returned.
## Assumes the matrix supplied is always invertible.

cacheSolve <- function(x, ...) {
        ## Return a matrix that is the inverse of 'x'
        inv <- x$getinverse()
        if (!is.null(inv)) {
                message("getting cached data")
                return(inv)
        }
        data <- x$get()
        inv <- solve(data, ...)
        x$setinverse(inv)
        inv
}


## Example usage:
## m <- makeCacheMatrix(matrix(c(2, 1, 1, 3), nrow = 2))
## cacheSolve(m)   # computes and caches the inverse
## cacheSolve(m)   # prints "getting cached data" and returns the cached inverse
