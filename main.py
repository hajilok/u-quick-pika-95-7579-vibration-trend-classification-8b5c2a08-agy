import math
import os
import json
def l(a,p=.5):
	return sorted(a)[int(p*(len(a)-1))]
def f(a):
	c=l(a)
	return sum(abs(x-c)for x in a)
def m(a):
	c=l(a)
	return max(.02,l([abs(x-c)for x in a]))
def solve(t,v):
	y=[math.log(x)for x in v]
	s=sorted(y)
	n=len(y)
	g,k=max((s[i+1]-s[i],i)for i in range(n*9//10))
	c=s[k]+.2
	r=s[(n+k)//2]-s[k//2]
	a=[t[i]for i in range(1,n-1)if min(y[i-1:i+2])>c]
	if g>.4 and r>1 and a and(r>2 or any(a[0]<x<a[-1]for x,z in zip(t,y)if z<c)):
		t,y=zip(*[(x,z)for x,z in zip(t,y)if z>c])
	n=len(t)
	s=t[-1]-t[0]
	if n<15 or s<14:
		return 1,None
	p=[y[2],*y,y[-3]]
	r=[y[i]if abs(y[i]-(z:=l(p[i:i+3])))<1 else z for i in range(n)]
	c=[]
	e=[]
	i=0
	while i<n:
		j=i
		while j<n and t[j]<t[i]+s/120:
			j+=1
		c+=[t[i]]
		e+=[l(r[i:j])]
		i=j
	n=len(c)
	w=f(e)
	d=max(t[5],t[0]+10)
	h=min(t[-7],t[-1]-13)
	a=.85*w,0
	p=w,0,None
	for i in range(1,n-3):
		x,z=e[:i],e[i:]
		b=l(x)
		k=f(x)
		if l(z)>b:
			a=min(a,(k+f(z),i))
		if d<c[i]<h and e[i]>b+.2:
			v=m(x)
			for j in range(i+3,n-2):
				o=c[j-1]-c[i]
				y=l(e[i:j])
				if o<.5*s and 2*l(e[j:])<y+b and(c[i]-c[i-1]<3 or o>3)and y>l(e[:i-1]+e[j+1:],.9)+max(.2,2*v):
					p=min(p,(k+f(e[i:j])+f(e[j:]),4,.5*(c[i-1]+c[i])))
	if i:=a[1]:
		x=e[:i*3//4+1]
		g=l(x,.9)+m(x)
		while i>1 and l(e[i-2:i+1])>g:
			i-=1
		if d<c[i]<h:
			x,z=e[:i],e[i:]
			b=l(x)
			o=len(z)//3
			u=z[2*o:]
			y=l(z[:o])
			k=l(z[o:2*o])
			j=l(u)
			if j-b>max(.2,3*m(x)):
				v=j-k>2*m(u)and j-y>.15
				if v:
					while i>2 and l(e[i-2:i+1])>max(b+.02,l(x,.85))and c[i-1]>d:
						i-=1
				p=min(p,(a[0],3-v,c[i-1]if v else.5*(c[i-1]+c[i])))
	if not p[1]:
		for k in range(2,6):
			if t[-1]-.5*(t[-k-1]+t[-k])<7:
				x,z=r[:-k],r[-k:]
				if min(z)>l(e[:-1],.9)+3*m(x)>x[-1]:
					return 1,None
	return p[1],p[2]
a=os.environ.get("MAKEFUN_INPUT_DIR","/input")
b=os.environ.get("MAKEFUN_OUTPUT_DIR","/output")
for x in os.listdir(a):
	if x[-3:]==".in":
		d=json.load(open(a+"/"+x))
		k,o=solve(d["timestamps"],d["values"])
		json.dump({"label":"no_change insufficient_data sustained_rise step_stable spike_recovery".split()[k],"onset_time":o},open(b+"/"+x[:-2]+"out","w"))
