suppressPackageStartupMessages({library(mirt);library(ltm);library(TAM);library(eRm)})
run <- function(l,e){cat("####",l,"\n");t<-system.time(r<-tryCatch(suppressWarnings(e),error=function(x){cat("ERR",conditionMessage(x),"\n");NULL}))[3];cat("sec",t,"\n");if(!is.null(r))print(if(is.numeric(r))round(r,3) else r);invisible(r)}
L <- as.data.frame(expand.table(LSAT6)); names(L)<-paste0("i",1:5)
S <- as.data.frame(mirt::Science); names(S)<-paste0("i",1:4); S0<-S-1
ir <- function(m) as.matrix(coef(m,IRTpars=TRUE,simplify=TRUE)$items)
tam <- function(m){x<-m$item_irt; x<-as.data.frame(x); x$item<-NULL; round(as.matrix(x[sapply(x,is.numeric)]),3)}
m2<-mirt(L,1,verbose=FALSE); l2<-ltm(L~z1)
t2<-tam.mml.2pl(L,irtmodel="2PL",verbose=FALSE)
run("TAM 2PL",tam(t2)); run("TAM 2PL var, ll",c(t2$variance,logLik(t2)))
run("TAM 1PL common slope est via 2PL group",{x<-tam.mml.2pl(L,irtmodel="2PL.groups",est.slopegroups=rep(1,5),verbose=FALSE);print(tam(x));c(x$variance,logLik(x))})
g<-run("TAM GPCM",{x<-tam.mml.2pl(S0,irtmodel="GPCM",verbose=FALSE);print(tam(x));print(names(x$item_irt));c(x$variance,logLik(x))})
run("TAM PCM",{x<-tam.mml(S0,irtmodel="PCM",verbose=FALSE);print(tam(x));print(round(x$xsi,3));c(x$variance,logLik(x))})
run("mirt PCM",{x<-mirt(S,1,"Rasch",verbose=FALSE);print(ir(x));coef(x,simplify=TRUE)$cov})
run("eRm PCM thresholds",{x<-PCM(S0);thresholds(x)$threshtable})
run("mirt GRM 21 vs 61 vs 121 quad",sapply(c(21,61,121),function(q)ir(mirt(S,1,"graded",quadpts=q,verbose=FALSE))[3,1]))
run("ltm grm GHk 15 21 41",sapply(c(15,21,41),function(q)coef(grm(S,control=list(GHk=q)))[3,4]))
run("ltm gpcm GHk 15 21 41",sapply(c(15,21,41),function(q)coef(gpcm(S,control=list(GHk=q)))[3,4]))
cat("#### scores first patterns 2PL\n")
p<-c(1,50,200,500,900,1000)
print(round(cbind(mirtEAP=fscores(m2)[p],mirtMAP=fscores(m2,method="MAP")[p],mirtWLE=fscores(m2,method="WLE")[p],TAM_EAP=t2$person$EAP[p],TAM_WLE=tam.wle(t2,progress=FALSE)$theta[p],
 ltmEB=factor.scores(l2,resp.patterns=L[p,])$score.dat$z1,ltmEAP=factor.scores(l2,resp.patterns=L[p,],method="EAP")$score.dat$z1),3))
run("SE mirt Oakes",{x<-mirt(L,1,SE=TRUE,verbose=FALSE);sapply(coef(x,IRTpars=TRUE,printSE=TRUE)[1:5],function(z)z[2,1:2])})
run("SE ltm",summary(l2)$coefficients); run("SE TAM",cbind(t2$xsi$se.xsi,t2$se.B[,2,1]))
K<-key2binary(SAT12,key=c(1,4,5,2,3,1,2,1,3,1,2,4,2,1,5,3,4,4,1,4,3,3,4,1,3,5,1,3,1,5,4,5)); K<-as.data.frame(K);names(K)<-paste0("i",1:32); K<-K[1:15]
a<-run("3PL mirt",ir(mirt(K,1,"3PL",verbose=FALSE,technical=list(NCYCLES=2000)))[,1:3])
b<-run("3PL ltm tpm",{x<-tpm(K,IRT.param=TRUE);print(x$convergence);coef(x)})
run("3PL TAM",{x<-tam.mml.3pl(K,irtmodel="2PL",est.guess=1:15,guess=rep(.2,15),verbose=FALSE);round(x$item,3)})
run("fit mirt M2",M2(m2)); run("itemfit mirt",itemfit(m2)); run("itemfit ltm",ltm::item.fit(l2)); run("TAM fit",tam.modelfit(t2,progress=FALSE)$statlist)
run("TAM infit",tam.fit(tam.mml(L,verbose=FALSE),progress=FALSE)$itemfit); r1<-mirt(L,1,"Rasch",verbose=FALSE)
run("mirt infit",itemfit(r1,"infit")); run("eRm infit",eRm::itemfit(person.parameter(RM(L))))
M<-L; set.seed(1); M[sample(5000,250)]<-NA
run("missing mirt",ir(mirt(M,1,verbose=FALSE))[,1:2]); run("missing ltm",coef(ltm(M~z1))); run("missing TAM",tam(tam.mml.2pl(M,verbose=FALSE)))
cat("#### defaults\n"); print(formals(mirt::fscores)$method); str(formals(ltm::ltm)$control); str(formals(ltm::factor.scores)); cat("TAM nodes", length(t2$theta),"\n"); print(l2$control$GHk); print(m2@Options$quadpts)
