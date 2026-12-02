import numpy as np, pandas as pd, matplotlib; matplotlib.use('Agg')
import matplotlib.pyplot as plt
from sklearn.linear_model import LogisticRegression
from sklearn.model_selection import RepeatedStratifiedKFold, cross_validate
df = pd.read_csv('data/breast_cancer.csv')
V = ['radius_mean','texture_mean','smoothness_mean','compactness_mean','concave_points_mean','symmetry_mean']
R = ['radius_mean','texture_mean','smoothness_mean','concave_points_mean']
num = df.drop(columns='diagnosis'); y = (df.diagnosis=='M').astype(int)
print('@@audit')
print('Rows x columns:', df.shape)
print('Missing cells:', int(df.isna().sum().sum()))
print('Duplicate rows:', int(df.duplicated().sum()))
print('Non-numeric feature columns:', int(sum(not pd.api.types.is_numeric_dtype(t) for t in num.dtypes)))
print('Infinite values:', int(np.isinf(num.values).sum()))
print('Negative values:', int((num.values<0).sum()))
print('Diagnosis labels:', sorted(df.diagnosis.unique().tolist()))
print('Rows with concave_points_mean == 0:', int((df.concave_points_mean==0).sum()))
print('  of which benign:', int(((df.concave_points_mean==0)&(y==0)).sum()))
print('  of which concavity_mean also 0:', int(((df.concave_points_mean==0)&(df.concavity_mean==0)).sum()))
print('@@outlier')
print('1.5 x IQR outlier flags')
print('%-20s %5s %7s %9s'%('feature','total','benign','malignant'))
flag = pd.DataFrame(index=df.index)
for v in V:
    q1,q3 = df[v].quantile([.25,.75]); i=q3-q1
    flag[v] = (df[v]<q1-1.5*i)|(df[v]>q3+1.5*i)
    print('%-20s %5d %7d %9d'%(v,flag[v].sum(),(flag[v]&(y==0)).sum(),(flag[v]&(y==1)).sum()))
a = flag.any(axis=1)
print('Rows with any flag: %d (benign %d, malignant %d)'%(a.sum(),(a&(y==0)).sum(),(a&(y==1)).sum()))
print('Malignant share: flagged %.1f%%, all rows %.1f%%'%(100*y[a].mean(),100*y.mean()))
print('@@skew')
print('%-20s %9s %11s'%('feature','raw skew','log1p skew'))
for v in V: print('%-20s %9.3f %11.3f'%(v,df[v].skew(),np.log1p(df[v]).skew()))
print('@@repeat')
print('Repeated stratified 10-fold CV (20 repeats, seed 42), all 569 rows')
cv = RepeatedStratifiedKFold(n_splits=10,n_repeats=20,random_state=42)
for name,cs in [('Full (6)',V),('Reduced (4)',R)]:
    m = LogisticRegression(C=np.inf,solver='newton-cholesky',max_iter=1000,tol=1e-8)
    s = cross_validate(m,df[cs],y,cv=cv,scoring=['accuracy','recall','roc_auc'],error_score='raise')
    print(name)
    for k,l in [('accuracy','accuracy'),('recall','sensitivity'),('roc_auc','AUC')]:
        print('  %-12s mean %.4f  SD %.4f'%(l,s['test_'+k].mean(),s['test_'+k].std(ddof=1)))
print('@@ci')
print('95% Wilson intervals, reduced model, test set, threshold 0.5')
for l,k,n in [('accuracy',104,113),('sensitivity',38,42),('specificity',66,71),('precision',38,43)]:
    z=1.959964;p=k/n;d=1+z*z/n;c=(p+z*z/(2*n))/d;h=z*np.sqrt(p*(1-p)/n+z*z/(4*n*n))/d
    print('  %-12s %d/%d = %.3f  [%.3f, %.3f]'%(l,k,n,p,c-h,c+h))
def save(n): plt.tight_layout();plt.savefig(f'figures/{n}.png',dpi=160);plt.close()
plt.figure(figsize=(6,3.5));c=df.diagnosis.value_counts()[['B','M']];b=plt.bar(['Benign','Malignant'],c.values,color=['#2a78d6','#eb6834']);plt.bar_label(b);plt.ylabel('Cases');plt.title('Class distribution');save('classes')
plt.figure(figsize=(7,4.5))
for k,l,col,mk in [('B','Benign','#2a78d6','o'),('M','Malignant','#eb6834','^')]:
    d=df[df.diagnosis==k];plt.scatter(d.radius_mean,d.concave_points_mean,s=14,alpha=.6,label=l,color=col,marker=mk)
plt.xlabel('radius_mean');plt.ylabel('concave_points_mean');plt.legend();plt.title('Size and concavity by diagnosis');save('scatter')
Z=(df[V]-df[V].mean())/df[V].std();g=Z.groupby(df.diagnosis).mean()
x=np.arange(6);plt.figure(figsize=(8,4));plt.bar(x-.2,g.loc['B'],.4,label='Benign',color='#2a78d6');plt.bar(x+.2,g.loc['M'],.4,label='Malignant',color='#eb6834',hatch='//');plt.axhline(0,color='black',lw=.8);plt.xticks(x,[v.replace('_mean','').replace('_',' ') for v in V]);plt.ylabel('Mean (standard units)');plt.legend();plt.title('Standardised group means');save('zmeans')
