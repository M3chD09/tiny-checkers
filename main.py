import json,os,urllib.request as u
E=os.environ["MAKEFUN_ENV_URL"]
def P(p,b):
 with u.urlopen(u.Request(E+p,data=json.dumps(b).encode()))as s:return json.load(s)
S=[[-1]*4 for _ in range(32)]
for q in range(32):
 r,f=q>>2,(q&3)*2+(q>>2&1)
 for d,(a,b) in enumerate(((1,-1),(1,1),(-1,-1),(-1,1))):
  x,y=r+a,f+b
  if 0<=x<8 and 0<=y<8:S[q][d]=x*4+(y>>1)
J=[[S[S[q][d]][d]if S[q][d]>=0 else-1 for d in range(4)]for q in range(32)]
M=(-1,8,4,8,0,0,0,-1,1,5,5,2,4,7,7,3,6,10,10,7,11,14,14,10,15,16,16,16,0,0,0,-1)
G=(-6,0,3,-3,0,6,3,-3,0,6,9,3,6,12,9,3,3,9,12,6,3,9,6,0,-3,3,6,0,-3,3,0,-6)
C=(15<<28,15);N=25000;T={};H=[0]*2048;V=[0]
X=Exception
def gen(us,them,K,side):
 o=us|them;w=C[side];f=2*side;v=[]
 def jp(sq,kg,a,b,o2,t2,t,p):
  y=False
  for d in range(a,b+1):
   l=J[sq][d]
   if l<0 or o2>>l&1:continue
   m=S[sq][d]
   if not t2>>m&1:continue
   y=True;t=t|1<<m
   if not kg and w>>l&1:v.append((p+(l,),t,1))
   else:jp(l,kg,a,b,o2&~(1<<m),t2&~(1<<m),t,p+(l,))
  if not y and t:v.append((p,t,0))
 m=us
 while m:
  l=m&-m;q=l.bit_length()-1;m^=l;k=K>>q&1;a,b=(0,3)if k else(f,f+1);jp(q,k,a,b,o&~(1<<q),them,0,(q,))
 if v:return v
 m=us
 while m:
  l=m&-m;q=l.bit_length()-1;m^=l;k=K>>q&1;a,b=(0,3)if k else(f,f+1)
  for d in range(a,b+1):
   t=S[q][d]
   if t>=0 and not o>>t&1:v.append(((q,t),0,1 if not k and w>>t&1 else 0))
 return v
def ap(B,W,K,side,mv):
 p,c,cr=mv;f,t=p[0],p[-1]
 us,them=(B,W) if side==0 else (W,B)
 k=(K&~(1<<f)&~c)|(1<<t if K>>f&1 or cr else 0)
 us=us^1<<f|1<<t;them=them&~c
 return(us,them,k)if side==0 else(them,us,k)
def ev(B,W,K,side):
 a=0;p=0;m=B
 while m:
  l=m&-m;q=l.bit_length()-1;m^=l
  if K>>q&1:a+=130;p+=G[q]
  else:a+=100;p+=M[q]
 m=W
 while m:
  l=m&-m;q=l.bit_length()-1;m^=l
  if K>>q&1:a-=130;p-=G[31-q]
  else:a-=100;p-=M[31-q]
 n=(B|W).bit_count();s=a+p+a*(24-n)//96
 return s if side==0 else -s
def qs(B,W,K,side,al,be,pl):
 V[0]+=1
 if V[0]>N:raise X
 s=ev(B,W,K,side)
 if s>=be:return be
 if s>al:al=s
 us,them=(B,W) if side==0 else (W,B)
 v=[x for x in gen(us,them,K,side)if x[1]]
 if not v:return al
 for mv in v:
  B2,W2,K2=ap(B,W,K,side,mv);s=-qs(B2,W2,K2,1-side,-be,-al,pl+1)
  if s>=be:return be
  if s>al:al=s
 return al
def sr(B,W,K,side,d,al,be,pl):
 V[0]+=1
 if V[0]>N:raise X
 if d<=0:return qs(B,W,K,side,al,be,pl)
 k=(B,W,K,side);e=T.get(k);t=None
 if e and e[0]>=d:
  _,f,s,t=e
  if f==1:return s
  if f==2 and s>al:al=s
  elif f==3 and s<be:be=s
  if al>=be:return s
 us,them=(B,W) if side==0 else (W,B);v=gen(us,them,K,side)
 if not v:return -100000+pl
 def h(p):return side*1024+(p[0]&31|(p[-1]&31)<<5)
 def ok(mv):
  p,c,cr=mv;z=0;x=c
  while x:
   l=x&-x;q=l.bit_length()-1;x^=l;z+=130 if K>>q&1 else 100
  return(mv==t,z,cr,H[h(p)])
 v.sort(key=ok,reverse=True);bs=-100000;bm=v[0];fl=3;a=al
 for mv in v:
  B2,W2,K2=ap(B,W,K,side,mv);s=-sr(B2,W2,K2,1-side,d-1,-be,-a,pl+1)
  if s>bs:
   bs=s;bm=mv
   if s>a:
    a=s
    if a>=be:
     fl=2
     if not mv[1]:H[h(mv[0])]+=d*d
     break
 fl=3 if bs<=al else 2 if bs>=be else 1
 T[k]=(d,fl,bs,bm)
 return bs
def bm(B,W,K,side,seen):
 us,them=(B,W) if side==0 else (W,B);v=gen(us,them,K,side)
 if len(v)==1:return v[0]
 V[0]=0;bs=v[0];sc=[]
 for d in range(1,65):
  try:
   s=[];a=-100000
   for mv in v:
    B2,W2,K2=ap(B,W,K,side,mv);x=-sr(B2,W2,K2,1-side,d-1,-100000,-a,1);s.append((x,mv))
    if x>a:a=x
   sc=sorted(s,key=lambda z:-z[0]);bs=sc[0][1]
  except X:break
 if seen and len(sc)>1:
  z=[]
  for x,mv in sc:
   B2,W2,K2=ap(B,W,K,side,mv);r=(B2,W2,K2)in seen;z.append((x-40 if r and x>=0 else x+40 if r else x,mv))
  z.sort(key=lambda z:-z[0]);bs=z[0][1]
 return bs
def nm(q):
 r=q>>2;return chr(97+(q&3)*2+r%2)+str(r+1)
while True:
 g=P("/game",{})
 if g["status"]=="done":break
 sn=set()
 while g["status"]=="your_move":
  s=g["position"].split();B=W=K=0
  for i,ch in enumerate(s[0]):
   if ch!=".":
    if ch in"bB":B|=1<<i
    else:W|=1<<i
    if ch.isupper():K|=1<<i
  sd=s[1]!="b";sn.add((B,W,K))
  mv=bm(B,W,K,sd,sn);t="".join(nm(q)for q in mv[0])
  L=g["legal_moves"]
  if t not in L:t=L[0]
  g=P("/move",{"game":g["game"],"move":t})
