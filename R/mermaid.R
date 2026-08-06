#' Export a cohort flow as Mermaid
#'
#' @param x A `CohortFlow` object.
#' @param direction Mermaid flow direction: top-to-bottom or left-to-right.
#' @param final_label Label for the final analysis sample.
#' @param big.mark Thousands separator.
#'
#' @return A character scalar containing a Quarto Mermaid code block.
#' @export
as_mermaid <- function(x, direction = c("TB", "LR"),
                       final_label = "Analysis sample", big.mark = "'") {
  .check_flow(x); direction <- match.arg(direction)
  z <- x$log[x$log$type %in% c("start","exclude"),,drop=FALSE]
  out <- c("```{mermaid}",paste("flowchart",direction),
    "  classDef keep fill:#dff0d8,stroke:#86b875,color:#111;",
    "  classDef remove fill:#f8d7da,stroke:#d98282,color:#111;",
    "  classDef decision fill:#fff,stroke:#666,color:#111;",
    sprintf('  N0["%s<br/>n = %s"]:::keep',.mermaid_escape(z$label[1L]),.format_n(z$n_remaining[1L],big.mark)))
  previous<-"N0"; k<-0L
  if(nrow(z)>1L) for(i in 2:nrow(z)){
    k<-k+1L; d<-paste0("D",k); r<-paste0("N",k); e<-paste0("X",k)
    out<-c(out,sprintf('  %s{"%s?"}:::decision',d,.mermaid_escape(z$label[i])),sprintf('  %s["Excluded<br/>n = %s"]:::remove',e,.format_n(z$n_removed[i],big.mark)),sprintf('  %s["Remaining<br/>n = %s"]:::keep',r,.format_n(z$n_remaining[i],big.mark)),sprintf("  %s --> %s",previous,d),sprintf("  %s -->|Yes| %s",d,e),sprintf("  %s -->|No| %s",d,r)); previous<-r
  }
  f<-paste0("N",k+1L); out<-c(out,sprintf('  %s["%s<br/>n = %s"]:::keep',f,.mermaid_escape(final_label),.format_n(nrow(x$data),big.mark)),sprintf("  %s --> %s",previous,f)); previous<-f
  if(length(x$decisions)) for(j in seq_along(x$decisions)){
    q<-x$decisions[[j]]; d<-paste0("Q",j); y<-paste0("QY",j); n<-paste0("QN",j)
    out<-c(out,sprintf('  %s{"%s?"}:::decision',d,.mermaid_escape(q$label)),sprintf('  %s["%s<br/>n = %s"]:::remove',y,.mermaid_escape(q$yes),.format_n(q$n_yes,big.mark)),sprintf('  %s["%s<br/>n = %s"]:::keep',n,.mermaid_escape(q$no),.format_n(q$n_no,big.mark)),sprintf("  %s --> %s",previous,d),sprintf("  %s -->|Yes| %s",d,y),sprintf("  %s -->|No| %s",d,n)); if(!q$terminal) previous<-n
  }
  paste(c(out,"```"),collapse="\n")
}

#' Write Mermaid output
#' @inheritParams as_mermaid
#' @param file Output path.
#' @return The normalized output path, invisibly.
#' @export
write_mermaid <- function(x,file,...){writeLines(as_mermaid(x,...),file,useBytes=TRUE);invisible(normalizePath(file,mustWork=FALSE))}
