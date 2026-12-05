import json,math,os
from bisect import bisect_left as bl

def q(a,p=.5):
 s=sorted(a)
 return s[int(p*(len(s)-1))]

def l1(a,c):
 return sum(abs(x-c)for x in a)

def md(a,c):
 return max(.02,q([abs(x-c)for x in a]))

def sm(a):
 return[q(a[max(0,i-1):i+2])for i in range(len(a))]

def fit(t,y,t0,tm,t1):
 n=len(t)
 w1,w2=tm-t0,t1-tm
 r=[min(1,max(0,(x-t0)/w1))for x in t]
 u=[max(0,(x-tm)/w2)for x in t]
 mr,mu,my=sum(r)/n,sum(u)/n,sum(y)/n
 a=b=c=p=g=0
 for i,j,z in zip(r,u,y):
  i-=mr;j-=mu;z-=my
  a+=i*i;b+=i*j;c+=j*j;p+=i*z;g+=j*z
 d=a*c-b*b
 d1,d2=((c*p-b*g)/d,(a*g-b*p)/d)if d>1e-9 else(0,0)
 if d2<0:d1,d2=(p/a if a>1e-9 else 0),0
 if d1<=1e-9 or d2>0 and d1/w1<.1*d2/w2:return 1e9,0
 b0=my-d1*mr-d2*mu
 return sum(abs(z-b0-d1*i-d2*j)for i,j,z in zip(r,u,y)),d2

def solve(t,v):
 n=len(v)
 y=[math.log(x)for x in v]
 s=sorted(y)
 fl=[]
 for g,k in sorted([(s[k+1]-s[k],k)for k in range(n-3)if s[k+1]-s[k]>=.4],reverse=1)[:6]:
  h={i for i in range(n)if y[i]>s[k]}
  f=lambda d:[t[i]for i in h if(i-1 in h)+(i+1 in h)>=d]
  a=f(2)or f(1)
  if a and(len(h)>=max(4,n//5)or len(a)>2):
   r=s[k+1+len(h)//4]-s[k//2]
   e=[t[i]for i in range(n)if i not in h]
   u,w=min(a),max(a)
   if any(u<x<w for x in e)and r>=1 or g>=1.1 and(r>=1.8 or w-u<14 and r>=1.2):
    fl=e
    t,y=zip(*[(t[i],y[i])for i in range(n)if i in h]);break
 m=len(t)
 if m<15 or t[-1]-t[0]<14:return"insufficient_data",None
 g=max(.5,5.5*md([y[i+1]-y[i]for i in range(m-1)],0))
 ci=[]
 for i in range(m):
  a,b=(y[1],q(y[1:5]))if i<1 else(y[-2],q(y[-5:-1]))if i==m-1 else(y[i-1],y[i+1])
  u,w=y[i]-a,y[i]-b
  if not(u*w>0 and abs(u)>g<abs(w)):ci.append(i)
 if len(ci)<10:return"no_change",None
 tr,yr=[t[i]for i in ci],[y[i]for i in ci]
 sp=tr[-1]-tr[0]
 gp=max(3,5*sp/len(tr))
 ia=lambda a,b:b-a>=gp or bl(fl,b)>bl(fl,a+1e-9)
 bw=max(.2,sp/120 if len(tr)>150 else 0)
 ct,cy=[],[]
 i=0
 while i<len(tr):
  j=i+1
  while j<len(tr)and tr[j]-tr[i]<bw:j+=1
  ct.append(q(tr[i:j]));cy.append(q(yr[i:j]));i=j
 mc=len(ct)
 t1=ct[-1]
 l0=l1(cy,q(cy))
 rm=sm(cy)
 el=lambda x:(k:=bl(t,x))>5 and m-k>6 and t[k-1]-t[0]>=9.8 and(t[-1]-t[k]>=12 or t[-1]-x>=13)
 bs=(l0,0)
 br=(l0,0,0)
 for i in range(1,mc):
  a,b=cy[:i],cy[i:]
  b0,b1=q(a),q(b)
  if b1>b0:bs=min(bs,(l1(a,b0)+l1(b,b1),i))
  t0=.5*(ct[i-1]+ct[i])
  if i>2 and mc-i>4 and el(t0):
   for f in(.22,.5):
    lr,d=fit(ct,cy,t0,t0+f*(t1-t0),t1)
    if lr<br[0]:br=(lr,t0,d)
 lr,ta=bs[0],0
 if bs[1]:
  k=bs[1];a=cy[:max(3,k*3//4)];b0=q(a);c=md(a,b0);b1=q(cy[k:]);p=q(a,.85)
  h=max(b0+max(.1,2*c,.15*(b1-b0)),p+c if p-b0>max(.1,2.5*c)else-9)
  i=k
  while i>1 and(rm[i-1]>h or cy[i-1]>h and cy[i]>h):i-=1
  ta=.5*(ct[i-1]+ct[i])
  w=max(1e-9,ct[k]-ta)
  b0=q(cy[:i])
  lr=min(lr,sum(abs(z-b0-(b1-b0)*min(1,max(0,(x-ta)/w)))for x,z in zip(ct,cy)))
 bp=(l0,0)
 for i in range(4,mc-4):
  t0=.5*(ct[i-1]+ct[i])
  if not el(t0):continue
  p0=cy[:i];b0=q(p0);c=md(p0,b0)
  if cy[i]<b0+max(.2,3*c):continue
  for j in range(i+2,mc-3):
   d=ct[j]-ct[i]
   if d<1.2 and ct[j+1]-ct[i]<1.8:continue
   if d>.5*sp:break
   a=cy[i:j+1];s=q(a);p2=cy[j+1:]
   if p2[0]>b0+.7*(s-b0)or s-b0<max(.22,4*c):continue
   h,b=q(a,.75),q(p2)
   if h-b<.55*(h-b0)or s-b<.45*(s-b0):continue
   if ia(ct[i-1],ct[i])and d<=3 and cy[i]>=max(a)-.1 and cy[i]>cy[j]:continue
   o=[rm[k]for k in range(mc)if not i-1<=k<=j+1 and not(k and ia(ct[k-1],ct[k]))]
   if o and s<q(o,.92)+max(.15,2.5*c):continue
   bp=min(bp,(l1(p0,b0)+l1(a,s)+l1(p2,b),t0))
 ps=0
 ri,ti,d=br
 lb,tb=(ri,ti)if ri<lr and ti else(lr,ta)
 if tb:
  i=bl(ct,tb)
  if i>2 and mc-i>3:
   a,b=cy[:i],cy[i:]
   b0,b1=q(a),q(b)
   r=t1-tb
   e=cy[bl(ct,tb+.65*r):]or b[-3:]
   em,c=q(e),md(a,b0)
   if em-b0>=.15 and max(b1-b0,em-b0)>=max(.18,3.5*c)and lb<=.82*l0 and(q(b,.85)-q(a,.85)>=.12 or q(b,.25)-q(a,.25)>=.12)and el(tb):
    p=[q(cy[bl(ct,tb+k*r/3):bl(ct,tb+(k+1)*r/3+(k>1))]or[b1])for k in range(3)]
    c=md(e,p[2])
    u=p[2]-p[1]>=max(.07,1.8*c)and p[2]-p[0]>=max(.15,3*c)and d>=.12
    ps=(ri,"sustained_rise",ti)if u else(lr,"step_stable",ta if ta and el(ta)else tb)
 if bp[1]and(not ps or bp[0]<ps[0]*.95):return"spike_recovery",bp[1]
 if ps:return ps[1],ps[2]
 for k in 5,4,3,2:
  if len(ci)<=k+5:continue
  i=ci[-k]
  if i<1 or t[-1]-.5*(t[i-1]+t[i])>=7:continue
  a,b=yr[:-k],yr[-k:]
  c=q(a);d=md(a,c)
  h=max(c+max(.3,5*d),q(sm(a),.92)+max(.2,3*d))
  if min(b)>h and a[-1]<=h and not(ia(t[i-1],t[i])and b[0]>b[-1]+.1):return"insufficient_data",None
 return"no_change",None

g=os.environ.get
a,b=g("MAKEFUN_INPUT_DIR","/input"),g("MAKEFUN_OUTPUT_DIR","/output")
os.makedirs(b,exist_ok=1)
for f in os.listdir(a):
 if f.endswith(".in"):
  d=json.load(open(a+"/"+f))
  l,o=solve(d["timestamps"],d["values"])
  json.dump({"label":l,"onset_time":o},open(b+"/"+f[:-2]+"out","w"))
