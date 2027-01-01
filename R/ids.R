# this should return TRUE if we have something that looks bodyid ish
looks_like_bodyid <- function(x) {
  if(is.character(x) && any(!grepl("^-?[0-9]+$", x[!is.na(x)])))
    return(FALSE)
  all(is.finite(bit64::as.integer64(x)))
}

# this is more stringent
valid_id <- function(x) {
  converted=tryCatch(id2bit64(x), error=function(e) NA)
  length(converted)>0 && !any(is.na(converted))
}


# private function to convert 1 or more 64 bit ids (e.g. body ids) to JSON
id2json <- function(x, uniqueids=FALSE, ...) {
  bx=id2bit64(x)
  if(any(is.na(bx))) stop("cannot reliably JSON encode NA ids!")
  if(isTRUE(uniqueids)) bx=unique(bx)
  jsonlite::toJSON(bx, ...)
}

# ... this bit might also be useful
id2bit64 <- function(x) {
  if(is.null(x) || length(x)==0) return(bit64::integer64())
  if(is.data.frame(x)) {
    nx=tolower(names(x))
    if('bodyid' %in% nx)
      x=x[[match('bodyid', nx)]]
    else
      stop("If you pass a data.frame, it must contain a `bodyid` column!")
  }
  x=unlist(x, use.names = FALSE)
  if(is.factor(x)) x=as.character(x)

  bx <- suppressWarnings(nat.utils::id2int64(x))
  # text that isn't a number just becomes NA, but we mustn't lose a numeric id
  isnum <- if(is.character(x)) grepl("^\\s*[+-]?[0-9]+\\s*$", x) else !is.na(x)
  # this is the largest integer64, which we have never accepted as an id
  toobig <- bx>=bit64::as.integer64('9223372036854775807')
  if(any(isnum & (is.na(bx) | toobig)))
    stop("I can only cope with whole number ids < 9223372036854775807.\n",
         "Please use character or bit64 for ids >= 2^53 as these cannot be ",
         "exactly represented as floating point (double) numbers!")
  if(any(bx < 0, na.rm = TRUE))
    stop("Invalid id!")
  bx
}

# this is the easiest thing to use in your functions as character vectors
# never get munged (unlike 64 bit ints, which occasionally lose their class)
id2char <- function(x) {
  as.character(id2bit64(x))
}
