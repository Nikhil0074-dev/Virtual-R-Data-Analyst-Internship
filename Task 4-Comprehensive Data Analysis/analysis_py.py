import numpy as np, pandas as pd, matplotlib; matplotlib.use('Agg')
import matplotlib.pyplot as plt
from scipy import stats
from sklearn.datasets import load_breast_cancer
d=load_breast_cancer(as_frame=True); f=d.frame
cols=[c for c in f.columns if c!='target']
df=f[cols].copy(); df.columns=[(c.replace('mean ','')+'_mean' if c.startswith('mean ') else c).replace(' ','_') for c in cols]
df.insert(0,'diagnosis',np.where(f.target==0,'M','B'))
df.to_csv('data/breast_cancer.csv',index=False)
y=(df.diagnosis=='M').astype(int).values
V=['radius_mean','texture_mean','smoothness_mean','compactness_mean','concave_points_mean','symmetry_mean']
print('\n@@1')
print('Rows:',len(df),' Columns:',df.shape[1]);print('Missing values (6 features):');print(df[V].isna().sum().to_string());print(df.diagnosis.value_counts().to_string())
print('\n@@2')
print(df[V].describe().T.round(4).to_string())
print(df.groupby('diagnosis')[V].agg(['mean','median','std']).T.round(4).to_string())
print('\n@@4')
ps=[]
for v in V:
    m,b=df[v][y==1],df[v][y==0]
    sm,sb=stats.shapiro(m),stats.shapiro(b); F=m.var()/b.var()
    pf=2*min(stats.f.sf(F,len(m)-1,len(b)-1),stats.f.cdf(F,len(m)-1,len(b)-1))
    t=stats.ttest_ind(m,b,equal_var=False); u=stats.mannwhitneyu(m,b)
    pooled=np.sqrt(((len(m)-1)*m.var()+(len(b)-1)*b.var())/(len(y)-2))
    ps.append(u.pvalue)
    print(v+'\n  Shapiro-Wilk  M: W=%.4f p=%.3g   B: W=%.4f p=%.3g\n  F test: F=%.3f p=%.3g\n  Welch t=%.3f df=%.1f p=%.3g\n  Mann-Whitney W=%.0f p=%.3g\n  Cohen d=%.3f   r=%.3f'%(sm.statistic,sm.pvalue,sb.statistic,sb.pvalue,F,pf,t.statistic,t.df,t.pvalue,u.statistic,u.pvalue,(m.mean()-b.mean())/pooled,np.corrcoef(df[v],y)[0,1]))
o=np.argsort(ps); h=np.maximum.accumulate(np.array(ps)[o]*(len(ps)-np.arange(len(ps))));print('Holm-adjusted Mann-Whitney p:')
for n_,p_ in zip(np.array(V)[o],h): print('  %-20s %.3g'%(n_,p_))
tab=pd.crosstab(df.radius_mean>df.radius_mean.median(),df.diagnosis);c=stats.chi2_contingency(tab);print(tab);print('Chi-square=%.2f  p=%.3g'%(c.statistic,c.pvalue))
print('\n@@5')
X=df[V]; C=X.corr(); short=['radius','texture','smooth','compact','concave','symmetry'];print(C.round(3).set_axis(short,axis=0).set_axis(short,axis=1).to_string())
def vif(cs): return {c_:float(v_) for c_,v_ in zip(cs,np.diag(np.linalg.inv(df[cs].corr().values)).round(2))}
def show(t_,d_):
    print(t_)
    for k_,v_ in d_.items(): print('  %-20s %8.2f'%(k_,v_))
show('VIF (six predictors)',vif(V))
show('VIF (size variables)',vif(['radius_mean','perimeter_mean','area_mean']))
# split: within each class, every 5th row is test; training rows get folds 1..10 cyclically
test=np.zeros(len(y),bool); fold=np.zeros(len(y),int)
for k in (0,1):
    i=np.where(y==k)[0]; test[i[4::5]]=True
    tr=i[~test[i]]; fold[tr]=np.arange(len(tr))%10+1
tr=~test
def fit(A,t):
    A=np.c_[np.ones(len(A)),A]; b=np.zeros(A.shape[1])
    for _ in range(50):
        p=1/(1+np.exp(-A@b)); H=(A*(p*(1-p))[:,None]).T@A; s=np.linalg.solve(H,A.T@(t-p)); b+=s
        if abs(s).max()<1e-9: break
    return b,np.sqrt(np.diag(np.linalg.inv(H)))
pred=lambda b,A:1/(1+np.exp(-np.c_[np.ones(len(A)),A]@b))
def ll(t,p): p=np.clip(p,1e-15,1-1e-15); return (t*np.log(p)+(1-t)*np.log(1-p)).sum()
def auc(t,p): return stats.mannwhitneyu(p[t==1],p[t==0]).statistic/((t==1).sum()*(t==0).sum())
def met(t,p,th=.5):
    q=p>=th; tp=(q&(t==1)).sum(); tn=(~q&(t==0)).sum(); fp=(q&(t==0)).sum(); fn=(~q&(t==1)).sum()
    return dict(TP=tp,TN=tn,FP=fp,FN=fn,acc=(tp+tn)/len(t),sens=tp/(tp+fn),spec=tn/(tn+fp),prec=tp/(tp+fp),f1=2*tp/(2*tp+fp+fn),auc=auc(t,p))
print('\n@@6')
print(pd.crosstab(np.where(test,'test','train'),df.diagnosis,rownames=['set']))
R=['radius_mean','texture_mean','smoothness_mean','concave_points_mean']
for name,cs in [('full',V),('reduced',R)]:
    print('\n@@'+('7' if name=='full' else '7b'))
    A=df[cs].values; b,se=fit(A[tr],y[tr]); p=pred(b,A[tr])
    dev=-2*ll(y[tr],p); null=-2*ll(y[tr],np.full(tr.sum(),y[tr].mean()))
    print(name.upper(),'MODEL\nResidual deviance %.2f  Null deviance %.2f\nAIC %.2f  McFadden R2 %.3f'%(dev,null,dev+2*len(b),1-dev/null));print('%-22s%12s%11s%8s%11s'%('term','estimate','std.err','z','p'),'    OR/SD')
    for n,bb,s in zip(['int']+cs,b,se): print(f'{n:22s}{bb:12.4f}{s:11.4f}{bb/s:8.3f}{2*stats.norm.sf(abs(bb/s)):11.3g}{(format(np.exp(bb*df[n][tr].std()),".2f") if n!="int" else "-"):>9}')
    print('\n@@'+('8' if name=='full' else '8b'));print(name.upper(),'MODEL: 10-fold cross-validation')
    cv=[];oof=np.zeros(len(y))
    for k in range(1,11):
        a=tr&(fold!=k);v=fold==k; bk,_=fit(A[a],y[a]); oof[v]=pred(bk,A[v]); cv.append(met(y[v],oof[v]))
    cv=pd.DataFrame(cv).astype(float);cv.index=range(1,11);print(cv.round(3).to_string());print('Mean');print(cv[['acc','sens','spec','auc']].mean().round(4).to_string());print('SD');print(cv[['acc','sens','spec','auc']].std().round(4).to_string())
    print('Out-of-fold threshold comparison')
    for th in [.2,.3,.4,.5,.6]: m_=met(y[tr],oof[tr],th);print('  th=%.1f accuracy=%.4f sensitivity=%.4f specificity=%.4f'%(th,m_['acc'],m_['sens'],m_['spec']))
    print('\n@@'+('9' if name=='full' else '9b'));print(name.upper(),'MODEL: test set')
    for th in [.5,.3]:
        print('Threshold',th)
        for k_,v_ in met(y[test],pred(b,A[test]),th).items(): print('  %-5s %g'%(k_,round(float(v_),4)))
    print('Brier score %.4f'%np.mean((pred(b,A[test])-y[test])**2))
dev_r=None
bf,_=fit(df[V].values[tr],y[tr]);br,_=fit(df[R].values[tr],y[tr])
lr=2*(ll(y[tr],pred(bf,df[V].values[tr]))-ll(y[tr],pred(br,df[R].values[tr])));print('\n@@7c');print('Likelihood-ratio test: chi-square=%.2f df=2 p=%.3f'%(lr,stats.chi2.sf(lr,2)))
# diagnostics on reduced model
A=df[R].values[tr];t=y[tr];b,se=fit(A,t);p=np.clip(pred(b,A),1e-12,1-1e-12);Z=np.c_[np.ones(len(A)),A]
w=p*(1-p);lev=w*np.einsum('ij,jk,ik->i',Z,np.linalg.inv((Z*w[:,None]).T@Z),Z)
pr=(t-p)/np.sqrt(w);cook=pr**2*lev/(len(b)*(1-lev)**2);dr=np.sign(t-p)*np.sqrt(-2*(t*np.log(p)+(1-t)*np.log(1-p)))
print('\n@@10');print("Max Cook's distance %.3f\nPoints above 4/n: %d\n|deviance residual| > 2: %d"%(cook.max(),(cook>4/len(t)).sum(),(abs(dr)>2).sum()));show('VIF (final model)',vif(R))
# Box-Tidwell, one predictor at a time
for j,n in enumerate(R):
    x=A[:,j];bb,s=fit(np.c_[A,x*np.log(np.where(x>0,x,1e-6))],t);print('Box-Tidwell %-20s p=%.4f'%(n,2*stats.norm.sf(abs(bb[-1]/s[-1]))))
g=pd.qcut(p,10,labels=False);hl=sum((t[g==k].sum()-p[g==k].sum())**2/(p[g==k].sum()*(1-p[g==k]/1).mean()) for k in range(10));print('Hosmer-Lemeshow=%.2f df=8 p=%.3f'%(hl,stats.chi2.sf(hl,8)))
def save(n): plt.tight_layout();plt.savefig(f'figures/{n}.png',dpi=160);plt.close()
fig,ax=plt.subplots(2,3,figsize=(10,6))
for a,v in zip(ax.flat,V): a.hist([df[v][y==0],df[v][y==1]],bins=25,label=['Benign','Malignant'],stacked=False,histtype='stepfilled',alpha=.6);a.set_title(v)
ax[0,0].legend();save('hist')
fig,ax=plt.subplots(2,3,figsize=(10,6))
for a,v in zip(ax.flat,V): stats.probplot(df[v],plot=a);a.set_title(v)
save('qq')
plt.figure(figsize=(7,6));plt.imshow(C,vmin=-1,vmax=1,cmap='RdBu_r');plt.colorbar();plt.xticks(range(6),V,rotation=45,ha='right');plt.yticks(range(6),V)
for i in range(6):
    for j in range(6): plt.text(j,i,f'{C.iat[i,j]:.2f}',ha='center',va='center',fontsize=8)
save('corr')
fig,ax=plt.subplots(1,2,figsize=(10,4));ax[0].scatter(p,dr,c=t,s=10);ax[0].set(xlabel='Fitted probability',ylabel='Deviance residual',title='Residuals vs fitted')
ax[1].stem(cook,markerfmt='.');ax[1].axhline(4/len(t),ls='--');ax[1].set(title="Cook's distance",xlabel='Training observation');save('diag')
from sklearn.metrics import roc_curve,ConfusionMatrixDisplay,confusion_matrix
pt=pred(b,df[R].values[test]);fp_,tp_,_=roc_curve(y[test],pt)
fig,ax=plt.subplots(1,2,figsize=(10,4));ax[0].plot(fp_,tp_);ax[0].plot([0,1],[0,1],'--');ax[0].set(xlabel='1 - Specificity',ylabel='Sensitivity',title='Test ROC curve')
ConfusionMatrixDisplay(confusion_matrix(y[test],pt>=.5),display_labels=['Benign','Malignant']).plot(ax=ax[1],colorbar=False);ax[1].set_title('Test confusion matrix (0.5)');save('roc_cm')

fig,ax=plt.subplots(2,3,figsize=(10,6))
for a,v in zip(ax.flat,V): a.boxplot([df[v][y==0],df[v][y==1]]);a.set_xticks([1,2],['B','M']);a.set_title(v)
save('boxplots')
