# Render the publication figures from the frozen, aggregate plotting coordinates.
suppressPackageStartupMessages({library(ggplot2); library(gridExtra)})
args <- commandArgs(TRUE)
if (length(args) != 2L) stop("Usage: Rscript reproduction/figures.R RESULTS_FIGURE_DATA OUTPUT_DIR")
input <- normalizePath(args[1], mustWork = TRUE)
out <- normalizePath(args[2], mustWork = TRUE)
read <- function(name) read.csv(file.path(input, name), check.names = FALSE)
near <- function(x,y) stopifnot(isTRUE(all.equal(as.numeric(x),as.numeric(y),tolerance=1e-12)))
assert_equal <- near
aliases <- c("Baseline","All Texts","Top 5")
colors <- setNames(c("#000000","#e7298a","#66a61e"),aliases)
for (fig in c(2L, 3L)) {
  human <- fig == 2L
  data <- read(paste0("Figure_", fig, "_plotted_values.csv"))
  stopifnot(nrow(data) == 726L)
  panel_titles <- c("A. Theta Estimation","B. Estimation Precision",
                    if(human)"C. Divergence from Baseline Estimates" else "C. Accuracy",
                    if(human)"D. Convergent Validity" else "D. Bias",
                    "E. Total Test Information","F. Information From LLM Items vs. Average Closed Item")
  labels <- list(expression("Mean "*theta*" estimate"),
                 expression("Mean standard error of "*theta*" estimates"),
                 if(human) expression("Mean abs. divergence "*abs(hat(theta)[est]-hat(theta)["baseline-final"])) else expression("Mean abs. error "*abs(hat(theta)-theta[true])),
                 if(human)expression("Variance explained in suicidality ("*R^2*")") else expression("Mean bias ("*hat(theta)-theta[true]*")"),
                 "Information","Information")
  plots <- lapply(1:6,function(i) {
    d<-data[data$panel==LETTERS[i] & is.finite(data$value),]
    d$condition<-factor(d$condition,levels=if(human) aliases[c(2,3,1)] else aliases)
    p<-ggplot(d,aes(x,value,color=condition,linetype=condition))+
      geom_line(linewidth=.85)+
      scale_color_manual(values=colors,breaks=aliases)+
      scale_linetype_manual(values=setNames(c("dashed","solid","solid"),aliases),breaks=aliases)+
      labs(title=panel_titles[i],y=labels[[i]],x=if(i<=4)"Closed Items Administered" else expression(theta),
           color="Approach",linetype="Approach")+
      theme_minimal(base_size=11)+
      theme(plot.title=element_text(size=12,margin=margin(b=5)),
            panel.border=element_rect(color="black",fill=NA,linewidth=.65),
            legend.position="none",plot.margin=margin(5,8,5,5))
    if(i<=4)p<-p+geom_point(size=1.55)
    if(i==2)p<-p+theme(legend.position="inside",legend.position.inside=c(.78,.73),
                      legend.background=element_rect(fill="white",color="black",linewidth=.5),
                      legend.title=element_text(size=9),legend.text=element_text(size=8),
                      legend.key.height=grid::unit(.18,"in"),legend.margin=margin(3,4,3,4))
    built<-ggplot_build(p)$data[[1]]
    stopifnot(nrow(built)==nrow(d))
    assert_equal(sort(built$y),sort(d$value))
    p
  })
  g<-arrangeGrob(grobs=plots,ncol=2)
  draw <- function() {grid::grid.newpage(); grid::grid.draw(g)}
  pdf(file.path(out,paste0("Figure_",fig,".pdf")),width=10,height=10.15,useDingbats=FALSE)
  draw(); invisible(dev.off())
  ragg::agg_png(file.path(out,paste0("Figure_",fig,".png")),width=10,height=10.15,units="in",res=400,background="white")
  draw(); invisible(dev.off())
}

pal <- c(Baseline="#000000",Jev="#006E69",DeepSeek="#355CA6",Qwen="#AB5017",Historical="#783F86")
h <- read("human_plotted_values.csv")
s <- read("synthetic_plotted_values.csv")
rp <- read("repeatability_plotted_values.csv")
metrics <- c("information_equivalence", "mean_SE_reduction_pct_1_19", "mean_delta_R2_1_19")
stopifnot(nrow(h) == 200L, nrow(s) == 200L, nrow(rp) == 36L)
style <- theme_minimal(base_size=10)+theme(
  plot.title=element_text(size=11,margin=margin(b=4)),
  axis.title=element_text(size=9),axis.text=element_text(size=8),
  panel.border=element_rect(color="black",fill=NA,linewidth=.6),
  legend.text=element_text(size=8),legend.title=element_text(size=8.5),
  legend.background=element_rect(fill="white",color="black",linewidth=.4),
  legend.margin=margin(2,5,2,5),legend.position="bottom",
  plot.margin=margin(4,8,4,5))
legend <- function(p) {
  g <- ggplotGrob(p); i<-which(g$layout$name=="guide-box-bottom")
  stopifnot(length(i)==1,!inherits(g$grobs[[i]],"zeroGrob"));g$grobs[[i]]
}
save_plot <- function(g,name,w,h) {
  render<-function(){grid::grid.newpage();grid::grid.draw(g)}
  pdf(file.path(out,paste0(name,".pdf")),width=w,height=h,useDingbats=FALSE);render();invisible(dev.off())
  ragg::agg_png(file.path(out,paste0(name,".png")),width=w,height=h,units="in",res=450,background="white")
  render();invisible(dev.off())
}
se_lim <- range(h$se,s$se,na.rm=TRUE)
comparison <- function(d,synthetic) {
 d$pipeline<-factor(d$pipeline,levels=names(pal))
 labels<-c("Baseline","Jev direct","DeepSeek direct","Qwen direct",
           "Original English")
 other_lim <- range(d$other,na.rm=TRUE)
 p <- lapply(1:4,function(i){
   metric<-if(i%%2) "se" else "other"
   title_metric <- if (i%%2) "Estimation Precision" else if (synthetic) "Accuracy" else "Convergent Validity"
   v<-if(i<=2)"All Texts" else "Top 5"
   lim<-if(i%%2)se_lim else other_lim
   sub<-d[d$variant==v & is.finite(d[[metric]]),]
   g<-ggplot(sub,aes(k,.data[[metric]],color=pipeline,linetype=pipeline))+
     geom_line(linewidth=.85)+geom_point(size=1.25,show.legend=FALSE)+
     scale_color_manual(values=pal,labels=labels)+
     scale_linetype_manual(values=setNames(c("longdash",rep("solid",3),"dotdash"),names(pal)),labels=labels)+
     scale_x_continuous(breaks=c(0,5,10,15,19))+
     scale_y_continuous(limits=lim,breaks=scales::breaks_pretty(5))+
     labs(title=sprintf("%s. %s (%s)",LETTERS[i],title_metric,v),x=if(i>2)"Closed-ended items administered" else NULL,
          y=if(i%%2)expression("Mean standard error of "*theta*" estimates") else
              if(synthetic)"Mean absolute error" else expression("Convergent validity ("*R^2*")"),
          color="Approach",linetype="Approach")+style
   for(vals in ggplot_build(g)$data[1:2]) {
     stopifnot(nrow(vals)==99L)
     near_order <- order(vals$x,vals$colour)
     known_order <- order(sub$k,unname(pal[as.character(sub$pipeline)]))
     stopifnot(identical(as.numeric(vals$x[near_order]),as.numeric(sub$k[known_order])))
     near(vals$y[near_order],sub[[metric]][known_order])
   }
   g
 })
 p <- lapply(p,function(x)x+theme(legend.position="none"))
 p[[1]] <- p[[1]]+theme(legend.position="inside",legend.position.inside=c(.98,.98),legend.justification.inside=c(1,1),legend.key.height=grid::unit(.15,"in"))
 arrangeGrob(arrangeGrob(grobs=p,ncol=2),grid::nullGrob(),ncol=1,heights=grid::unit.c(grid::unit(1,"null"),grid::unit(.45,"in")))
}

save_plot(comparison(h,FALSE),"Supplementary_Human_Pipelines",7.15,5.4)
save_plot(comparison(s,TRUE),"Supplementary_Synthetic_Pipelines",7.15,5.4)
rpal <- c(jev_mandarin=pal[["Jev"]],jev_english="#69ADA2",deepseek_mandarin=pal[["DeepSeek"]],
          deepseek_english="#829DE7",qwen_mandarin=pal[["Qwen"]],qwen_english="#DD9D51")
rlabels <- c("Jev direct","Qwen English / Jev","DeepSeek direct","DeepSeek English / DeepSeek","Qwen direct","Qwen English / Qwen")
rplot <- lapply(1:3,function(i){
  d<-rp[rp$metric==metrics[i],];d$pipeline<-factor(d$pipeline,levels=names(rpal))
  d$variant<-factor(d$variant,levels=c("All Texts","Top 5"))
  lim<-range(d$original,d$independent_repeat);lim<-lim+c(-1,1)*diff(lim)*.07
  g<-ggplot(d,aes(original,independent_repeat,fill=pipeline,shape=variant))+
    geom_abline(intercept=0,slope=1,linetype="dashed",colour="grey55",linewidth=.42)+
    geom_point(size=2.65,stroke=.48,colour="#303438")+
    scale_fill_manual(values=rpal,labels=rlabels,guide=guide_legend(ncol=1,byrow=TRUE,order=1,override.aes=list(shape=21,size=3)) )+
    scale_shape_manual(values=c("All Texts"=21,"Top 5"=24),guide=guide_legend(nrow=1,order=2))+
    coord_equal(xlim=lim,ylim=lim)+
    labs(title=c("A. Information equivalence (items)","B. Mean SE reduction (%)",expression("C. Mean "*Delta*R^2))[[i]],
         x="Initial run",y="Independent repeat",fill=NULL,shape=NULL)+style+
    theme(legend.box="vertical",legend.background=element_blank(),legend.box.background=element_blank(),legend.box.margin=margin(2,5,2,5),legend.key.height=grid::unit(.16,"in"),legend.spacing.y=grid::unit(5,"pt"),legend.margin=margin(0,0,0,0))
  b<-ggplot_build(g)$data[[2]];stopifnot(nrow(b)==12);near(b$x,d$original);near(b$y,d$independent_repeat)
  g
})
# Physical panel sizes are set explicitly, then surrounding strips are aligned.
repeat_grobs <- lapply(rplot,function(plot) {
  g <- ggplotGrob(plot+theme(legend.position="none"))
  panel <- g$layout[g$layout$name=="panel",]
  stopifnot(nrow(panel)==1L,panel$l==panel$r,panel$t==panel$b)
  g$widths[panel$l] <- grid::unit(2.48,"in")
  g$heights[panel$t] <- grid::unit(2.48,"in")
  g
})
widths <- do.call(grid::unit.pmax,lapply(repeat_grobs,function(g)g$widths))
heights <- do.call(grid::unit.pmax,lapply(repeat_grobs,function(g)g$heights))
repeat_grobs <- lapply(repeat_grobs,function(g) {
  g$widths <- widths; g$heights <- heights
  panel <- g$layout[g$layout$name=="panel",]
  stopifnot(abs(grid::convertWidth(g$widths[panel$l],"in",valueOnly=TRUE)-2.48)<1e-10,
            abs(grid::convertHeight(g$heights[panel$t],"in",valueOnly=TRUE)-2.48)<1e-10)
  g
})
# Center the compact legend at the center of the fourth quadrant.
legend_y <- grid::unit(.5,"npc") + grid::unit((c(10,9,8,7,6,5,3,2)-6)*.184,"in")
repeat_key <- grid::grobTree(
  grid::pointsGrob(x=grid::unit(rep(.13,8),"in"),y=legend_y,pch=c(rep(21,7),24),
    size=grid::unit(2.65,"mm"),gp=grid::gpar(col="#303438",fill=c(unname(rpal),"white","white"))),
  grid::textGrob(c(rlabels,"All Texts","Top 5"),x=grid::unit(.29,"in"),y=legend_y,
    just="left",gp=grid::gpar(fontsize=8.8)),vp=grid::viewport(width=grid::unit(2.35,"in")))
layout <- arrangeGrob(grobs=c(repeat_grobs,list(repeat_key)),ncol=2,nrow=2)
save_plot(layout,"Supplementary_Repeatability",7.15,6.65)
