## The function "makeCachematrix" creates a special “matrix” object that can store a matrix and cache its inverse, providing methods to access or update both.

makeCacheMatrix <- function(x = matrix()) { ## "x" holds the original matrix
        m <- NULL ## m will hold the cached inverse if it exists, or NULL if it hasn’t been calculated yet.
        set <- function(y) {
                x <<- y    ## Updates the matrix x with a new matrix y.
                m <<- NULL ## Resets m to NULL because the inverse of the new matrix is not calculated yet.
        }
        get <- function() x ## Returns the current matrix x
        setInverse <- function(inverse) m <<- inverse  ## Stores the inverse matrix inverse in m.
        getInverse <- function() m ## Returns the cached inverse m
        list(set = set, get = get, setInverse = setInverse, getInverse = getInverse) ## these act as methods for the special matrix object
}

## The function "cacheSolve" computes the inverse of the special “matrix” created by makeCacheMatrix, using the cached value if available.

cacheSolve <- function(x, ...) {
        m <- x$getInverse() ## Calls the getInverse() method from the special matrix object x.
        if(!is.null(m)) { ## checks whether the inverse already exists in cache.
                message("getting cached data")
                return(m)
        }
        data <- x$get() ## Calls the get() method from the special matrix object.
        m <- solve(data, ...)   ## Uses R’s solve() function to compute the inverse of data.
        x$setInverse(m) ## method to store the calculated inverse in the special matrix object.
        m ## Returns the inverse, either from cache or freshly computed.
}


        