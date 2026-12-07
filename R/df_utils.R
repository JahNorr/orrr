

#############################################################
##
##  this creates a vertical list of column names
##    that are quoted and separated by commas
##    useful for getting a usable list for copying and pasting
##

#' Pretty Column Names
#' this prints a vertical list of column names
#'   that are quoted and separated by commas
#'    useful for getting a usable list for copying and pasting
#'
#' @param df - a data.frame
#' @param sort - logical - sort names?
#' @param quotes - logical - names are quoted?
#' @param vert - logical - separate names by a newline?
#' @param sep - character - character to separate names by, default = ","
#' @param colwid - integer - width of the string holding each column name (uses padding)
#'
#' @return - nothing
#' @export
#'
#' @examples
#' colnames.pretty(mtcars)
#' colnames.pretty(mtcars,vert=TRUE)
#'
colnames.pretty<-function(df,sort = FALSE, quotes = FALSE, vert = FALSE,
                          sep=", ", colwid = NULL) {

  cnames<-colnames(df)
  if(!is.null(colwid)) cnames <- stringr::str_pad(cnames,colwid)
  if(sort) cnames <- sort(cnames)
  if(vert) vchar<-"\n" else vchar<-""
  if(quotes) qchar<-"\"" else qchar<-""

  x<-paste0(cnames,collapse = paste0(qchar,sep,vchar,qchar)) %>%
    paste0(qchar,.,qchar)

  cat(x)
}



#' Column Content Change Index
#'
#' Inspect a column of a data.frame to get the rows where it changes. Useful when a
#' horizontal line might be drawn in a table when it changes to a different year, or different quarter.
#' Used as a visual grouping in tools like flextable.
#'
#' @param df a data.frame
#' @param col the column to inspect, either the name or the index. The default is 1, the first column.
#' @param f the function (either lead or lag) to use for comparison. The default is lead, a look ahead.
#' If look behind is preferred, f should be set to lag.
#'
#' @returns -  an integer vector of rows where the change occurs
#' @export
#'
#' @examples
#' df <- mtcars |> dplyr::arrange(cyl, disp)
#' hl <- col_change(df = df,  col = "cyl")
#' flextable::flextable(df) |>
#' flextable::hline(i = hl)
#'
col_change <- function(df, col = 1, f = lead) {

  if(is.character(col)) {

    col <- which(colnames(df) == col)
  }

  if(!dplyr::between(col,1,ncol(df))) return(NULL)

  x <- df[[col]]

  x0 <- do.call(f, args = list(x))

  which(x != x0)
}
