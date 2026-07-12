##create output directory

create_outpath <- function(filePath){
  pathFigs <- file.path(filePath)
  if (!dir.exists(pathFigs)){
    dir.create(pathFigs)
  } else {
    print("Dir already exists!")
  }
}