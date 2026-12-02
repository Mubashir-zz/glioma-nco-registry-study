import numpy as np
from scipy.optimize import brentq
from scipy.stats import chi2
def pll(X,y,b):
    eta=X@b; p=1/(1+np.exp(-eta)); W=p*(1-p)
    ll=np.sum(y*eta-np.log1p(np.exp(eta)))
    I=X.T@(X*W[:,None]); s,ld=np.linalg.slogdet(I)
    return ll+0.5*ld
def fit(X,y,fixed=None,start=None,iters=200):
    # fixed: dict {j: value}
    k=X.shape[1]; b=np.zeros(k) if start is None else start.copy()
    free=[j for j in range(k) if not fixed or j not in fixed]
    if fixed:
        for j,v in fixed.items(): b[j]=v
    for it in range(iters):
        eta=X@b; p=1/(1+np.exp(-eta)); W=p*(1-p)
        I=X.T@(X*W[:,None]); Iinv=np.linalg.inv(I)
        H=np.einsum('ij,jk,ik->i',X*np.sqrt(W)[:,None],Iinv,X*np.sqrt(W)[:,None])
        U=X.T@(y-p+H*(0.5-p))
        Uf=U[free]; If=I[np.ix_(free,free)]
        step=np.linalg.solve(If,Uf)
        mx=np.max(np.abs(step))
        if mx>5: step*=5/mx
        # step halving on penalized loglik
        old=pll(X,y,b); t=1.0
        while True:
            nb=b.copy(); nb[free]+=t*step
            if pll(X,y,nb)>=old-1e-12 or t<1e-6: break
            t/=2
        b=nb
        if np.max(np.abs(t*step))<1e-10: break
    return b
def firth(X,y,names):
    b=fit(X,y); L=pll(X,y,b); out=[]
    for j in range(1,X.shape[1]):
        bj=fit(X,y,fixed={j:0.0},start=b); p=chi2.sf(2*(L-pll(X,y,bj)),1)
        f=lambda v: 2*(L-pll(X,y,fit(X,y,fixed={j:v},start=b)))-chi2.ppf(.95,1)
        lo=brentq(f,b[j]-10,b[j]); hi=brentq(f,b[j],b[j]+10)
        out.append((names[j],np.exp(b[j]),np.exp(lo),np.exp(hi),p))
    b0=fit(X,y,fixed={j:0.0 for j in range(1,X.shape[1])})
    lr=2*(L-pll(X,y,b0))
    return out,lr
