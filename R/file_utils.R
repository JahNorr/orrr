
library(dplyr)

#' returns the lines of a file as a character vector
#'
#' @param filename - character - name of file to readLoines from
#'
#' @return character - the lines of the file minus blank lines
#' @export
#'
getLines<-function(filename) {
  conn <- file(filename,open="r")
  opt<-getOption("warn")
  options(warn=-1)
  lines <-readLines(conn,ok = T)
  options(warn=opt)
  close(conn)

  lines<-as.character(sapply(lines,function(line) {
    as.character(gsub(pattern = "\\t","",line))
  }))

  #
  #   get rid of lines that are blank or just spaces
  #
  as.vector(lines[grep("^ {0,}$",lines,invert=T)])

}


#' sources the file (usually a script file of r functions)
#'
#' @param libname - character - name of file to readLoines from
#' @param proj_path - character - path to the project,  passed to orrr::dir.project; default value= "orrr::dir.project()"
#' @param lib_path - character - path to the project,  passed to orrr::dir.project; default value= "code/libs/"
#' @param prefix - character - prefix added to lib to get filename; default value = "lib_"
#' @param verbose - logical - cat the filename; default value = FALSE
#'
#' @return the value of the sourcing of the file
#' @export
#'

source_lib<-function(libname, proj_path = orrr::dir.project(), lib_path = "code/libs/",prefix="lib_", verbose=FALSE) {

  if(!grepl("/$",proj_path)) proj_path <- paste0(proj_path,"/")

  file<-paste0(proj_path, lib_path,prefix,libname,".R")

  if(! file.exists(file)){
    warning(paste0("The file you are trying to source (",file,") does not exist"))
  } else {
    if(verbose) cat(paste0("[",file,"]","\n"))
    source(file)
  }
}



# source_lib<-function(lib,path=c("code","libs"),prefix="lib_") {
#
#   #
#   #   set the filename
#   #
#   filename<-paste0(orrr::dir.project(path),prefix,lib,".R")
#
#   if(!file.exists(filename)) {
#     warning(paste0("The file you are trying to source (",filename,") does not exist"))
#   } else {
#     source(filename)
#   }
# }


#' R File Search
#'
#' @param find - character: text to search for
#'
#' @return vector of results
#' @export
#'
#' @examples
#' search_r_files("foobar")
#'
#'

#' Jump to a File and Line
#' @export
#' @keywords internal
go_to <- function(path, line) {
  # 1. Force a local assignment inside the function environment
  # This stops the hex code from being passed up to the caller
  .trash <- rstudioapi::navigateToFile(path, line = as.numeric(line))

  # 2. Return an absolute empty execution state to the console print layer
  return(invisible(NULL))
}

#' R File Search
#'
#'  Sends formatted text to command line showing results for the search
#'
#' @param find - character: text to search for
#' @param ext - character - extension (default: .R)
#' @param r_root - character - folder root for searching for .R files
#' @param file_col - character - filename text color (use #hhhhhh format )
#' @param results_col - character - results text color (use #hhhhhh format )
#' @param date_col - character - file date text color (use #hhhhhh format )
#' @param results_bg - character - results bg color (use #hhhhhh format )
#' @param ignore_comments - logical - ignore all lines that are comments (start with #)
#' @param ... - unused
#'
#' @return
#' @export
#'
#' @importFrom magrittr "%>%"

#' @examples
#' search_r_files("foobar")
search_r_files <- function(find = NULL, ext = "R", r_root =  NULL,
                           file_color = "#4444ff", results_color = "red",
                           date_color = "#669977", results_bg = "#f7f7f7",
                           hyph_count = 90, ignore_comments = TRUE, ...) {

  if(is.null(r_root)) r_root <-
      rstudioapi::readRStudioPreference("default_open_project_location", NULL)

  if(is.null(r_root)) r_root <- normalizePath(here::here("..")) # paste0("../", here::here())

  wd <- getwd()
  setwd(r_root)

  files <- list.files(recursive = TRUE) %>%
    grep(paste0("[.]", ext, "$"), ., value = TRUE) %>%
    grep("renv/library", ., invert = TRUE, value = TRUE)

  ndirs <- files %>% dirname() %>% unique() %>% length()

  if(grepl("^#",results_color)) {
    results_col <- cli::make_ansi_style(results_color)
  } else {
    results_col <- paste0("cli::col_", results_color)
  }

  if(grepl("^#",file_color)) {
    file_col <- cli::make_ansi_style(file_color)
  } else {
    file_col <- paste0("cli::col_", file_color)
  }

  if(grepl("^#",date_color)) {
    date_col <- cli::make_ansi_style(date_color)
  } else {
    date_col <- paste0("cli::col_", date_color)
  }

  if(grepl("^#",results_bg)) {
    results_bg <- cli::make_ansi_style(results_bg, bg = TRUE)
  } else {
    results_bg <- paste0("bg_", results_bg)
  }

  x <- purrr::map(files, function(file) {

    f <- gsub(".*/","",file)

    #if(f == "r6_stats_mgr.R") browser()

    lines <- readLines(file, warn = FALSE)

    fok <- grep(find, lines)


    if(length(fok) > 0) {

      abs_path <- normalizePath(file, winslash = "/")

      df_fok <- data.frame(line = fok, fok = stringr::str_trim(lines[fok])) %>%
        mutate(is_comment = substring(fok, 1,1)== "#")


      if(ignore_comments) {
        df_fok <- df_fok %>% dplyr::filter(!is_comment)
      }

      if(nrow(df_fok) > 0) {
        file_dt <- file.info(file)$mtime %>%
          format("%Y-%m-%d %H:%M %Z" ) %>%
          paste0("[",.,"]")

        fok <- tryCatch(df_fok$fok,
                        error = function(e) {
                          browser()
                        }
        )
        line_num <- df_fok$line

        file_date_txt <- do.call(date_col, list(file_dt) )

        #do.call(eval(parse(text="lme4::lmer")), ...)
        txt_bold <- paste0("cli::style_", "bold")
        txt_italic <- paste0("cli::style_", "italic")

        file_date_txt <- do.call(eval(parse(text= txt_bold)),
                                 args = list(file_date_txt) )

        file_txt <- do.call(file_col, list(file) )
        file_txt <- do.call(eval(parse(text= txt_bold)),
                            args = list(file_txt) )


        r_cmd <- sprintf("orrr::go_to('%s',%d)", abs_path, line_num)

        # Put back the stable protocol
        run_url <- paste0("x-r-run:", r_cmd)

        res_txt <- paste0("[",
                          cli::style_bold(
                            cli::style_hyperlink(text = line_num, url = run_url)
                          ),
                          "] ", fok, sep = "\n")
        res_txt <- do.call(eval(parse(text= results_col)), list(res_txt) )
        res_txt <- do.call(eval(parse(text= txt_italic)), list(res_txt) )

        rep_txt <- do.call(results_bg, list(find) )
        #rep_txt <- do.call(paste0("col_", "white"), list(rep_txt) )

        #rep_txt <- find
        res_txt <- gsub(find, rep_txt,res_txt)

        file_url <- paste0("file://", abs_path)

        txt <-  c(paste0(paste0(rep("=",hyph_count), collapse = ""),"\n"),
                  cli::style_hyperlink(text = cli::style_bold(do.call(file_col, list(file))) , url = file_url),
                  " ", file_date_txt, "\n",
                  res_txt)

        return(txt)
      } else {
        return(NULL)
      }
    } else
      return(NULL)
  })

  # })

  setwd(wd)

  hdr <- paste0("\n",paste0(rep("=",hyph_count), collapse = ""),
                "\n\nSearched ", length(files), " files in ", ndirs, " folders\n\n")

  x <- c(hdr, x)

  unname(x) %>% unlist() %>% cat()
}

