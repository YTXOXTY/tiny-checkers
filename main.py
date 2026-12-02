import json,os,urllib.request as u
U=os.environ["MAKEFUN_ENV_URL"]
D=(1,-1)
S=lambda r,f:r*4+(f-r%2)//2 if 0<=r<8 and 0<=f<8 else -1
N=[];A=[];V=[0,0,2,4,7,11,16,0];M=[];K=[]
for i in range(32):
 r=i//4;f=(i%4)*2+r%2;A.append(chr(97+f)+str(r+1));N.append([(S(r+a,f+b),S(r+2*a,f+2*b)) for a in D for b in D]);m=V[r]+3*(1<r<6 and 1<f<6)-(f%7==0)+[0,0,8,0,4,0,8,0][f]*(r==0);M.append(m);K.append(3*(min(f,7-f)+min(r,7-r))-6)
def I(m):
 while m:
  x=m&-m;yield x.bit_length()-1;m^=x
def Z(b,w,k,d,s,m,l):
 y=(k>>s)&1
 if d:w^=(1<<s)|(1<<l);b^=1<<m
 else:b^=(1<<s)|(1<<l);w^=1<<m
 k&=~(1<<m)
 if y:k^=(1<<s)|(1<<l)
 return b,w,k
def W(d,y,l):return not y and l//4==7-7*d
def J(b,w,k,d,s,t,o):
 y=(k>>s)&1;z=0;h=w if d==0 else b
 for m,l in N[s] if y else N[s][:2] if d==0 else N[s][2:]:
  if m<0 or l<0:continue
  if not (h>>m)&1 or (b|w)>>l&1:continue
  z=1
  if W(d,y,l):o.append(t+(l,))
  else:J(*Z(b,w,k,d,s,m,l),d,l,t+(l,),o)
 if not z:o.append(t)
def G(b,w,k,d):
 c=[];q=[];u=b if d==0 else w;h=w if d==0 else b;o=b|w
 for s in I(u):
  y=(k>>s)&1
  for m,l in N[s] if y else N[s][:2] if d==0 else N[s][2:]:
   if m<0:continue
   if not (o>>m)&1:q.append((s,m))
   elif (h>>m)&1 and l>=0 and not (o>>l)&1:
    if W(d,y,l):c.append((s,l))
    else:J(*Z(b,w,k,d,s,m,l),d,l,(s,l),c)
 return c or q
def P(b,w,k,d,t):
 s=t[0];y=(k>>s)&1;u,v=(b,w) if d==0 else (w,b);u^=1<<s
 for a,z in zip(t,t[1:]):
  if abs(a//4-z//4)==2:
   x=next(m for m,l in N[a] if l==z);v^=1<<x;k&=~(1<<x)
 l=t[-1];u|=1<<l
 if y:k^=(1<<s)|(1<<l)
 elif W(d,y,l):k|=1<<l
 return (u,v,k) if d==0 else (v,u,k)
def E(b,w,k):
 v=0;a=0;n=0
 for s in I(b):
  n+=1
  if (k>>s)&1:v+=130+K[s];a+=130
  else:v+=100+M[s];a+=100
 for s in I(w):
  n+=1
  if (k>>s)&1:v-=130+K[31-s];a-=130
  else:v-=100+M[31-s];a-=100
 return v+a*(24-n)//96
C=0;L=30000;T={};R=[0]*256;H=[0]*2048
X=Exception
def O(v,b,w,k,d,t,y):
 def f(m):
  if m==t:return (0,0,0)
  c=(len(m)-1)*(abs(m[0]//4-m[1]//4)==2)
  if c:return (1,-c,-W(d,(k>>m[0])&1,m[-1]))
  if m in(R[2*y],R[2*y+1]):return (2,0,0)
  return (3,-H[d*1024+m[0]*32+m[-1]],0)
 return sorted(v,key=f)
def Q(b,w,k,d,a,c,y):
 global C;C+=1
 if C>L:raise X
 s=E(b,w,k)*(1,-1)[d]+5
 if s>=c:return c
 if s>a:a=s
 v=G(b,w,k,d)
 if not v:return -100000+y
 if abs(v[0][0]//4-v[0][1]//4)!=2:return a
 for m in O(v,b,w,k,d,0,y):
  s=-Q(*P(b,w,k,d,m),1-d,-c,-a,y+1)
  if s>a:
   a=s
   if a>=c:break
 return a
def F(b,w,k,s,p,a,c,y):
 global C;C+=1
 if C>L:raise X
 if p<=0:return Q(b,w,k,s,a,c,y)
 e=T.get((b,w,k,s));t=0
 if e and e[0]>=p:
  t=e[3]
  if e[2]==0 or e[2]==1 and e[1]>=c or e[2]==2 and e[1]<=a:return e[1]
 v=G(b,w,k,s)
 if not v:return -100000+y
 v=O(v,b,w,k,s,t,y);o=-10**9;m=v[0];z=a
 for x in v:
  q=-F(*P(b,w,k,s,x),1-s,p-1,-c,-z,y+1)
  if q>o:o=q;m=x
  if o>z:
   z=o
   if z>=c:
    if abs(x[0]//4-x[1]//4)!=2:
     if x!=R[2*y]:R[2*y+1]=R[2*y];R[2*y]=x
     H[s*1024+x[0]*32+x[-1]]+=p*p
    break
 f=2 if o<=a else 1 if o>=c else 0
 if -99000<o<99000:T[(b,w,k,s)]=(p,o,f,m)
 return o
def B(b,w,k,s):
 global C,L
 v=G(b,w,k,s)
 if not v:return 0
 if len(v)==1:return v[0]
 n=(b|w).bit_count();L=20000 if n>=20 else 40000 if n>=12 else 60000
 if len(T)>300000:T.clear()
 C=0;z=v[0]
 for d in range(1,17):
  try:
   a=-10**9;r=0
   for x in O(v,b,w,k,s,z,0):
    q=-F(*P(b,w,k,s,x),1-s,d-1,-10**9,-a,1)
    if q>a:a=q;r=x
   z=r
  except X:break
 return z
def post(p,y):
 return json.load(u.urlopen(U+p,json.dumps(y).encode()))
while 1:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  t=g["position"].split();b=w=k=0
  for i,ch in enumerate(t[0]):
   p=".bBwW".index(ch)
   if p:(b:=b|1<<i) if p<3 else (w:=w|1<<i);k|=1<<i if p%2==0 else 0
  m=B(b,w,k,0 if t[1]=="b" else 1)
  s="".join(A[i] for i in m) if m else g["legal_moves"][0]
  if s not in g["legal_moves"]:s=g["legal_moves"][0]
  try: g=post("/move",{"game":g["game"],"move":s})
  except Exception:g=post("/move",{"game":g["game"],"move":g["legal_moves"][0]})
