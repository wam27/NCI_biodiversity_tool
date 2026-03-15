library(rvest)
library(stringr)

get_parent_species <- function(id){
  
  url <- paste0(
    "https://avibase.bsc-eoc.org/species.jsp?avibaseid=",
    id
  )
  
  tryCatch({
    
    page <- read_html(url)
    
    tax_info <- page |>
      html_elements(xpath="//*[contains(text(),'Species status')]/following::p[1]") |>
      html_text()
    
    if(length(tax_info)==0) return(NA)
    
    tax_info <- str_squish(tax_info)
    
    result <- str_match(
      tax_info,
      "([A-Z][a-z]+) \\[([^,\\s]+)"
    )
    
    if(is.na(result[1,2])) return(NA)
    
    paste(result[1,2], result[1,3])
    
  }, error=function(e) NA)
  
}