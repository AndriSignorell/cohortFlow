.mx_cell <- function(id, value = "", style = "", vertex = FALSE,
                     edge = FALSE, parent = "1", source = NULL, target = NULL,
                     x = NULL, y = NULL, width = NULL, height = NULL) {
  attrs <- c(sprintf('id="%s"', .xml_escape(id)),
             if (nzchar(value)) sprintf('value="%s"', .xml_escape(value)),
             if (nzchar(style)) sprintf('style="%s"', .xml_escape(style)),
             if (vertex) 'vertex="1"', if (edge) 'edge="1"',
             sprintf('parent="%s"', parent),
             if (!is.null(source)) sprintf('source="%s"', source),
             if (!is.null(target)) sprintf('target="%s"', target))
  attrs <- attrs[!vapply(attrs, is.null, logical(1))]
  geom <- if (vertex) {
    sprintf('<mxGeometry x="%s" y="%s" width="%s" height="%s" as="geometry"/>',
            x, y, width, height)
  } else if (edge) '<mxGeometry relative="1" as="geometry"/>' else ""
  sprintf("      <mxCell %s>%s</mxCell>", paste(attrs, collapse = " "), geom)
}

#' Export a cohort flow to draw.io XML
#'
#' Creates an editable diagrams.net document. Excluded or `yes` outcomes leave
#' each decision diamond horizontally to the right, while the remaining or
#' `no` path continues vertically.
#'
#' @param x A `CohortFlow` object.
#' @param final_label Label for the final analysis sample.
#' @param final_note Optional note for the final sample.
#' @param show_percent Logical; include percentages in count boxes.
#' @param percent_digits Number of decimal places for percentages.
#' @param percent_basis Use the current step or initial population as denominator.
#' @param decimal.mark,big.mark Number-formatting marks.
#' @param page_name Name of the draw.io page.
#' @param x_main,x_side Horizontal coordinates of the main and side paths.
#' @param y_start,vertical_gap Initial vertical coordinate and step spacing.
#' @param box_width,box_height Dimensions of main-path boxes.
#' @param diamond_width,diamond_height Dimensions of decision diamonds.
#' @param side_width,side_height Dimensions of side-path boxes.
#'
#' @return A character scalar containing draw.io XML.
#' @export
as_drawio <- function(x, final_label = "Analysis sample", final_note = NULL,
                      show_percent = FALSE, percent_digits = 1L,
                      percent_basis = c("step", "initial"),
                      decimal.mark = ".", big.mark = "'",
                      page_name = "Cohort flow", x_main = 120, x_side = 500,
                      y_start = 40, vertical_gap = 170,
                      box_width = 260, box_height = 85,
                      diamond_width = 260, diamond_height = 110,
                      side_width = 280, side_height = 105) {
  .check_flow(x)
  percent_basis <- match.arg(percent_basis)
  z <- x$log[x$log$type %in% c("start", "exclude"), , drop = FALSE]
  initial_n <- z$n_in[1L]
  pct <- function(n, denominator) 100 * n / denominator
  green <- "rounded=1;whiteSpace=wrap;html=1;fillColor=#d5e8d4;strokeColor=#82b366;fontSize=13;"
  red <- "rounded=1;whiteSpace=wrap;html=1;fillColor=#f8cecc;strokeColor=#b85450;fontSize=13;"
  diamond <- "rhombus;whiteSpace=wrap;html=1;fillColor=#ffffff;strokeColor=#666666;fontSize=13;"
  down <- "edgeStyle=orthogonalEdgeStyle;rounded=0;html=1;endArrow=block;endFill=1;exitX=0.5;exitY=1;entryX=0.5;entryY=0;"
  right <- "edgeStyle=orthogonalEdgeStyle;rounded=0;html=1;endArrow=block;endFill=1;exitX=1;exitY=0.5;entryX=0;entryY=0.5;"
  cells <- c('      <mxCell id="0"/>', '      <mxCell id="1" parent="0"/>')
  y <- y_start
  start_text <- .node_text(z$label[1L], z$n_remaining[1L], z$note[1L],
                           100, show_percent, percent_digits,
                           decimal.mark, big.mark)
  cells <- c(cells, .mx_cell("start", start_text, paste0(green,"fontStyle=1;"),
                             TRUE, x=x_main, y=y, width=box_width, height=box_height))
  previous <- "start"; eid <- 0L
  if (nrow(z) > 1L) for (i in 2:nrow(z)) {
    y <- y + vertical_gap
    did <- paste0("exclude_decision_",i-1L); xid <- paste0("excluded_",i-1L); rid <- paste0("remaining_",i-1L)
    den <- if (percent_basis == "step") z$n_in[i] else initial_n
    cells <- c(cells,
      .mx_cell(did,paste0(z$label[i],"?"),diamond,TRUE,x=x_main,y=y,width=diamond_width,height=diamond_height),
      .mx_cell(xid,.node_text("Excluded",z$n_removed[i],z$note[i],pct(z$n_removed[i],den),show_percent,percent_digits,decimal.mark,big.mark),red,TRUE,x=x_side,y=y+3,width=side_width,height=side_height))
    eid<-eid+1L; cells<-c(cells,.mx_cell(paste0("edge_",eid),style=down,edge=TRUE,source=previous,target=did))
    eid<-eid+1L; cells<-c(cells,.mx_cell(paste0("edge_",eid),"Yes",right,edge=TRUE,source=did,target=xid))
    y <- y + vertical_gap
    rden <- if (percent_basis == "step") z$n_in[i] else initial_n
    cells<-c(cells,.mx_cell(rid,.node_text("Remaining",z$n_remaining[i],NULL,pct(z$n_remaining[i],rden),show_percent,percent_digits,decimal.mark,big.mark),green,TRUE,x=x_main,y=y,width=box_width,height=box_height))
    eid<-eid+1L; cells<-c(cells,.mx_cell(paste0("edge_",eid),"No",down,edge=TRUE,source=did,target=rid)); previous<-rid
  }
  y<-y+vertical_gap; fid<-"analysis_sample"
  cells<-c(cells,.mx_cell(fid,.node_text(final_label,nrow(x$data),final_note,pct(nrow(x$data),initial_n),show_percent,percent_digits,decimal.mark,big.mark),green,TRUE,x=x_main,y=y,width=box_width,height=box_height))
  eid<-eid+1L; cells<-c(cells,.mx_cell(paste0("edge_",eid),style=down,edge=TRUE,source=previous,target=fid)); previous<-fid
  if (length(x$decisions)) for (j in seq_along(x$decisions)) {
    d<-x$decisions[[j]]; y<-y+vertical_gap; did<-paste0("decision_",j); yid<-paste0("decision_yes_",j); nid<-paste0("decision_no_",j)
    den<-if(percent_basis=="step") d$n else initial_n
    dl<-if(is.na(d$note)) d$label else paste(d$label,d$note,sep="\n")
    cells<-c(cells,.mx_cell(did,paste0(dl,"?"),diamond,TRUE,x=x_main,y=y,width=diamond_width,height=diamond_height),.mx_cell(yid,.node_text(d$yes,d$n_yes,NULL,pct(d$n_yes,den),show_percent,percent_digits,decimal.mark,big.mark),red,TRUE,x=x_side,y=y+3,width=side_width,height=side_height))
    eid<-eid+1L; cells<-c(cells,.mx_cell(paste0("edge_",eid),style=down,edge=TRUE,source=previous,target=did)); eid<-eid+1L; cells<-c(cells,.mx_cell(paste0("edge_",eid),"Yes",right,edge=TRUE,source=did,target=yid))
    y<-y+vertical_gap; cells<-c(cells,.mx_cell(nid,.node_text(d$no,d$n_no,NULL,pct(d$n_no,den),show_percent,percent_digits,decimal.mark,big.mark),green,TRUE,x=x_main,y=y,width=box_width,height=box_height)); eid<-eid+1L; cells<-c(cells,.mx_cell(paste0("edge_",eid),"No",down,edge=TRUE,source=did,target=nid)); if(!d$terminal) previous<-nid
  }
  graph<-paste(c('<mxGraphModel dx="1200" dy="800" grid="1" gridSize="10" guides="1" tooltips="1" connect="1" arrows="1" fold="1" page="1" pageScale="1" pageWidth="1169" pageHeight="1654" math="0" shadow="0">','  <root>',cells,'  </root>','</mxGraphModel>'),collapse="\n")
  paste0('<mxfile host="app.diagrams.net">\n  <diagram id="cohort-flow" name="',.xml_escape(page_name),'">\n',graph,'\n  </diagram>\n</mxfile>\n')
}

#' Write a draw.io file
#' @inheritParams as_drawio
#' @param file Output path. `.drawio` is added when missing.
#' @return The normalized output path, invisibly.
#' @export
write_drawio <- function(x, file, ...) {
  if (!grepl("\\.drawio$", file, ignore.case=TRUE)) file<-paste0(file,".drawio")
  writeLines(as_drawio(x,...),file,useBytes=TRUE)
  invisible(normalizePath(file,mustWork=FALSE))
}
