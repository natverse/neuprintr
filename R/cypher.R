#' @title Use a cypher to make a custom query to the neuPrint server specifying
#'   the information you want to obtain
#'
#' @description  Get summary information about the datasets hosted by the
#'   neuPrint server in which you are interested
#' @details Recent versions of Neo4j, the database behind neuPrint, have dropped
#'   the \code{exists(n.property)} syntax. This is translated to the equivalent
#'   \code{n.property IS NOT NULL}, which works on all versions, with a warning
#'   at most once an hour. The same applies to \code{where:} queries passed to
#'   functions such as \code{\link{neuprint_ids}} and
#'   \code{\link{neuprint_search}}.
#' @param cypher the cypher by which to make your search, the default returns
#'   the available datasets and the servers that host their associated mesh data
#' @param cache if \code{TRUE} will use memoisation to cache the result of the
#'   call for 24 hours.
#' @param conn optional, a neuprintr connection object, which also specifies the
#'   neuPrint server. If NULL, the defaults set in your
#'   \code{\link[=Startup]{.Rprofile}} or \code{\link[=Startup]{.Renviron}} are
#'   used. See \code{\link{neuprint_login}} for details.
#' @param dataset optional, a dataset you want to query. If \code{NULL}, the
#'   default specified by your R environ file is used or, failing that the
#'   current connection, is used. See \code{\link{neuprint_login}} for details.
#' @param ... methods passed to \code{neuprint_login}
#' @seealso \code{\link{neuprint_login}}, \code{\link{neuprint_available}}
#' @export
#' @rdname neuprint_fetch_custom
neuprint_fetch_custom <- function(cypher = "MATCH (n:Meta) RETURN n.dataset, n.meshHost",
                                  dataset = NULL, conn = NULL, cache=FALSE, ...){
  conn=neuprint_login(conn)
  dataset = check_dataset(dataset, conn=conn)
  cypher <- translate_exists(cypher)
  Payload <- sprintf('{"cypher":"%s","dataset":"%s"}', cypher, dataset)
  class(Payload) <- "json"
  neuprint_fetch(path = 'api/custom/custom',
                 body = Payload,
                 conn = conn,
                 cache=cache,
                 ...)
}

# Translate exists(n.property), which was dropped in Neo4j 5.
# Leaves quoted strings and exists() for patterns / subqueries alone.
translate_exists <- function(cypher) {
  name="(?:\\w+|`[^`]+`)"
  # NB (*SKIP)(*F) steps over quoted strings
  pattern=paste0("(?:\"[^\"]*\"|'[^']*')(*SKIP)(*F)|",
                 "(?<![\\w.`])exists\\s*\\(\\s*(", name, "\\s*\\.\\s*", name, ")\\s*\\)")
  res=gsub(pattern, "(\\1 IS NOT NULL)", cypher, perl = TRUE, ignore.case = TRUE)
  if(!identical(as.character(res), as.character(cypher))) warn_exists()
  res
}

# memoised so that the warning appears at most once an hour
warn_exists <- memoise::memoise(function() {
  warning("Translating `exists(n.property)` to `n.property IS NOT NULL` in cypher query.\n",
          "Please update your code as recent Neo4j versions no longer support exists().\n",
          "This warning is displayed at most once an hour.", call. = FALSE)
  invisible(TRUE)
}, ~memoise::timeout(3600))
