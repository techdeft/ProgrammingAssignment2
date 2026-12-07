## These two functions cache the inverse of a matrix, so the costly
## solve() call runs only once per matrix. makeCacheMatrix wraps a matrix
## in a list of getter/setter functions; cacheSolve returns the inverse,
## computing it only when no cached value exists.

## makeCacheMatrix: creates a special "matrix" object (a list of functions)
## that stores a matrix and can cache its inverse. Setting a new matrix
## clears the cached inverse.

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


## cacheSolve: returns the inverse of the special "matrix" made by
## makeCacheMatrix. If the inverse is already cached (and the matrix has
## not changed), it returns the cached value instead of recomputing it.

cacheSolve <- function(x, ...) {
        ## Return a matrix that is the inverse of 'x'
        inv <- x$getinverse()
        if(!is.null(inv)) {
                message("getting cached data")
                return(inv)
        }
        data <- x$get()
        inv <- solve(data, ...)
        x$setinverse(inv)
        inv
}
