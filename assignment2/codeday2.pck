codeday1.pck <-
c("codeday1.pck", "my.dat.plot0", "gui.datplot", "NOAA", "gui.datplot1", 
"NOAAnew", "my.dat.plot1")
my.dat.plot0 <-
function(mat=NOAA,i=3,j=2,zxlab,zylab,zmain,zcol){
#plot(NOAA[,3],NOAA[,2])
#lines(smooth(NOAA[,3],NOAA[,2]))#MISTAKE
#traceback()
#lines(smooth.spline(NOAA[,3],NOAA[,2]))
plot(mat[,i],mat[,j],xlab=zxlab,ylab=zylab,main=zmain)
lines(smooth.spline(mat[,i],mat[,j]),col=zcol)
}
gui.datplot <-
function(){
library(tcltk)
inputs <- function(){

   x <- tclVar("NOAA")
   y <- tclVar("1")
   z <- tclVar("2")
   w<-tclVar("\"delta temp\"") 
wa<-tclVar("\"disasters\"")
wb<-tclVar("\"Disasters vs warming\"")
zc<-tclVar("2")

   tt <- tktoplevel()
   tkwm.title(tt,"Choose parameters for new function                   ")
   x.entry <- tkentry(tt, textvariable=x)
   y.entry <- tkentry(tt, textvariable=y)
   z.entry <- tkentry(tt, textvariable=z)
   w.entry<-tkentry(tt, textvariable=w)  
wa.entry<-tkentry(tt,textvariable=wa)
wb.entry<-tkentry(tt,textvariable=wb)
zc.entry<-tkentry(tt,textvariable=zc)
   reset <- function()
    {
     tclvalue(x)<-""
     tclvalue(y)<-""
     tclvalue(z)<-""
	tclvalue(w)<-""
tclvalue(wa.entry)<-""
tclvalue(wb.entry)<-""
tclvalue(zc.entry)<-""
       }

   reset.but <- tkbutton(tt, text="Reset", command=reset)

   submit <- function() {
     x <- tclvalue(x)
     y <- tclvalue(y)
     z <- tclvalue(z)
       w<-tclvalue(w)
	wa<-tclvalue(wa)
	wb<-tclvalue(wb)
	zc<-tclvalue(zc)  
     e <- parent.env(environment())
     e$x <- x
     e$y <- y
     e$z <- z
e$w<-w
e$wa<-wa
e$wb<-wb
e$zc<-zc
        tkdestroy(tt)
   }

   submit.but <- tkbutton(tt, text="start", command=submit)
   tkgrid(tklabel(tt,text="Input data matrix"),columnspan=2)
   tkgrid(tklabel(tt,text="data"), x.entry, pady=10, padx =30)


   tkgrid(tklabel(tt,text="Input X column"),columnspan=2)
   tkgrid(tklabel(tt,text="i"), y.entry, pady=10, padx =30)


   tkgrid(tklabel(tt,text="Input Y column"),columnspan=2)
   tkgrid(tklabel(tt,text="j"), z.entry, pady=10, padx =30)

  tkgrid(tklabel(tt,text="Input xaxis label"),columnspan=2)
   tkgrid(tklabel(tt,text="Xaxis"), w.entry, pady=10, padx =30)

 tkgrid(tklabel(tt,text="Input yaxis label"),columnspan=2)
   tkgrid(tklabel(tt,text="Yaxis"), wa.entry, pady=10, padx =30)

 tkgrid(tklabel(tt,text="Input plot title"),columnspan=2)
   tkgrid(tklabel(tt,text="Plot title"), wb.entry, pady=10, padx =30)

 tkgrid(tklabel(tt,text="Input color code"),columnspan=2)
   tkgrid(tklabel(tt,text="Color code"),zc.entry, pady=10, padx =30)
   
   tkgrid(submit.but, reset.but)

  tkwait.window(tt)
  return(c(x,y,z,w,wa,wb,zc))
}
#Now run the function like:
predictor_para <- inputs()
print(predictor_para)
mat<-eval(parse(text=predictor_para[1]))
ind1<-eval(parse(text=predictor_para[2]))
ind2<-eval(parse(text=predictor_para[3]))
xlab<-eval(parse(text=predictor_para[4]))
ylab<-eval(parse(text=predictor_para[5]))
maintitle<-eval(parse(text=predictor_para[6]))
zcol<-eval(parse(text=predictor_para[7]))
my.dat.plot0(mat,ind1,ind2,xlab,ylab, maintitle,zcol)

}
NOAA <-
structure(list(year = 1980:2016, X.disaster = c(3L, 1L, 3L, 5L, 
2L, 5L, 2L, 0L, 1L, 5L, 3L, 4L, 6L, 4L, 6L, 4L, 4L, 3L, 9L, 5L, 
2L, 2L, 4L, 7L, 5L, 5L, 6L, 5L, 11L, 7L, 5L, 16L, 11L, 9L, 8L, 
10L, 15L), delta.temp = c(0.27000000000000002, 0.33000000000000002, 
0.13, 0.29999999999999999, 0.16, 0.12, 0.19, 0.33000000000000002, 
0.40999999999999998, 0.28999999999999998, 0.44, 0.42999999999999999, 
0.23000000000000001, 0.23999999999999999, 0.32000000000000001, 
0.45000000000000001, 0.34999999999999998, 0.47999999999999998, 
0.63, 0.41999999999999998, 0.41999999999999998, 0.54000000000000004, 
0.63, 0.62, 0.55000000000000004, 0.68999999999999995, 0.64000000000000001, 
0.66000000000000003, 0.54000000000000004, 0.65000000000000002, 
0.71999999999999997, 0.60999999999999999, 0.64000000000000001, 
0.66000000000000003, 0.75, 0.87, 0.98999999999999999)), class = "data.frame", row.names = c(NA, 
-37L))
gui.datplot1 <-
function(){
library(tcltk)
inputs <- function(){

   x <- tclVar("NOAA")
   y <- tclVar("1")
   z <- tclVar("2")
   w<-tclVar("\"delta temp\"") 
wa<-tclVar("\"disasters\"")
wb<-tclVar("\"Disasters vs warming\"")
zc<-tclVar("2")
qc<-tclVar("F")

   tt <- tktoplevel()
   tkwm.title(tt,"Choose parameters for new function                   ")
   x.entry <- tkentry(tt, textvariable=x)
   y.entry <- tkentry(tt, textvariable=y)
   z.entry <- tkentry(tt, textvariable=z)
   w.entry<-tkentry(tt, textvariable=w)  
wa.entry<-tkentry(tt,textvariable=wa)
wb.entry<-tkentry(tt,textvariable=wb)
zc.entry<-tkentry(tt,textvariable=zc)
qc.entry<-tkentry(tt,textvariable=qc)
   reset <- function()
    {
     tclvalue(x)<-""
     tclvalue(y)<-""
     tclvalue(z)<-""
	tclvalue(w)<-""
tclvalue(wa.entry)<-""
tclvalue(wb.entry)<-""
tclvalue(zc.entry)<-""
tclvalue(qc.entry)<-""
       }

   reset.but <- tkbutton(tt, text="Reset", command=reset)

   submit <- function() {
     x <- tclvalue(x)
     y <- tclvalue(y)
     z <- tclvalue(z)
       w<-tclvalue(w)
	wa<-tclvalue(wa)
	wb<-tclvalue(wb)
	zc<-tclvalue(zc)  
	qc<-tclvalue(qc)
     e <- parent.env(environment())
     e$x <- x
     e$y <- y
     e$z <- z
e$w<-w
e$wa<-wa
e$wb<-wb
e$zc<-zc
e$qc<-qc
        tkdestroy(tt)
   }

   submit.but <- tkbutton(tt, text="start", command=submit)
   tkgrid(tklabel(tt,text="Input data matrix"),columnspan=2)
   tkgrid(tklabel(tt,text="data"), x.entry, pady=10, padx =30)


   tkgrid(tklabel(tt,text="Input X column"),columnspan=2)
   tkgrid(tklabel(tt,text="i"), y.entry, pady=10, padx =30)


   tkgrid(tklabel(tt,text="Input Y column"),columnspan=2)
   tkgrid(tklabel(tt,text="j"), z.entry, pady=10, padx =30)

  tkgrid(tklabel(tt,text="Input xaxis label"),columnspan=2)
   tkgrid(tklabel(tt,text="Xaxis"), w.entry, pady=10, padx =30)

 tkgrid(tklabel(tt,text="Input yaxis label"),columnspan=2)
   tkgrid(tklabel(tt,text="Yaxis"), wa.entry, pady=10, padx =30)

 tkgrid(tklabel(tt,text="Input plot title"),columnspan=2)
   tkgrid(tklabel(tt,text="Plot title"), wb.entry, pady=10, padx =30)

 tkgrid(tklabel(tt,text="Input color code"),columnspan=2)
   tkgrid(tklabel(tt,text="Color code"),zc.entry, pady=10, padx =30)

tkgrid(tklabel(tt,text="Input sqrt indicator"),columnspan=2)
   tkgrid(tklabel(tt,text="Sqrt=T"),qc.entry, pady=10, padx =30)
   
   tkgrid(submit.but, reset.but)

  tkwait.window(tt)
  return(c(x,y,z,w,wa,wb,zc,qc))
}
#Now run the function like:
predictor_para <- inputs()
print(predictor_para)
mat<-eval(parse(text=predictor_para[1]))
ind1<-eval(parse(text=predictor_para[2]))
ind2<-eval(parse(text=predictor_para[3]))
xlab<-eval(parse(text=predictor_para[4]))
ylab<-eval(parse(text=predictor_para[5]))
maintitle<-eval(parse(text=predictor_para[6]))
zcol<-eval(parse(text=predictor_para[7]))
zsqrt<-eval(parse(text=predictor_para[8]))
my.dat.plot1(mat,ind1,ind2,xlab,ylab, maintitle,zcol,zsqrt)

}
NOAAnew <-
structure(list(year = 1980:2022, X.disaster = c(3L, 1L, 3L, 5L, 
2L, 5L, 2L, 0L, 1L, 5L, 3L, 4L, 6L, 4L, 6L, 4L, 4L, 3L, 9L, 5L, 
2L, 2L, 4L, 7L, 5L, 5L, 6L, 5L, 11L, 7L, 5L, 16L, 11L, 9L, 8L, 
10L, 15L, 16L, 14L, 14L, 22L, 20L, 18L), delta.temp = c(0.27000000000000002, 
0.33000000000000002, 0.13, 0.29999999999999999, 0.16, 0.12, 0.19, 
0.33000000000000002, 0.40999999999999998, 0.28999999999999998, 
0.44, 0.42999999999999999, 0.23000000000000001, 0.23999999999999999, 
0.32000000000000001, 0.45000000000000001, 0.34999999999999998, 
0.47999999999999998, 0.63, 0.41999999999999998, 0.41999999999999998, 
0.54000000000000004, 0.63, 0.62, 0.55000000000000004, 0.68999999999999995, 
0.64000000000000001, 0.66000000000000003, 0.54000000000000004, 
0.65000000000000002, 0.72999999999999998, 0.60999999999999999, 
0.64000000000000001, 0.66000000000000003, 0.75, 0.90000000000000002, 
1.02, 0.93000000000000005, 0.84999999999999998, 0.98999999999999999, 
1.02, 0.84999999999999998, 0.89000000000000001)), class = "data.frame", row.names = c(NA, 
-43L))
my.dat.plot1 <-
function(mat=NOAA,i=3,j=2,zxlab,zylab,zmain,zcol,do.sqrt=F){
#plot(NOAA[,3],NOAA[,2])
#lines(smooth(NOAA[,3],NOAA[,2]))#MISTAKE
#traceback()
#lines(smooth.spline(NOAA[,3],NOAA[,2]))
if(!do.sqrt){
plot(mat[,i],mat[,j],xlab=zxlab,ylab=zylab,main=zmain)
lines(smooth.spline(mat[,i],mat[,j]),col=zcol)
}else{
plot(mat[,i],sqrt(mat[,j]),xlab=zxlab,ylab=zylab,main=zmain)
lines(smooth.spline(mat[,i],sqrt(mat[,j])),col=zcol)
}

}
codeday2.pck <-
c("codeday1.pck", "my.dat.plot0", "gui.datplot", "NOAA", "gui.datplot1", 
"NOAAnew", "my.dat.plot1", "codeday2.pck")
