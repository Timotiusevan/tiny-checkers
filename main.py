import json,os
from urllib.request import Request as Q,urlopen as O
from urllib.error import HTTPError as H
U=os.getenv("MAKEFUN_ENV_URL","")
F="abcdefgh"
I=10**9
B=24000
N=[0]
T={}
K=[[0,0]for _ in range(64)]
D=((1,1),(1,-1),(-1,1),(-1,-1))
J=[];V=[]
for s in range(64):
 r,f=s>>3,s&7
 J.append(tuple((s+a*8+b,s+2*a*8+2*b)if 0<=r+2*a<8 and 0<=f+2*b<8 else(-1,-1)for a,b in D))
 V.append(tuple(s+a*8+b if 0<=r+a<8 and 0<=f+b<8 else-1 for a,b in D))
class A(Exception):pass
def P(p,b):
 r=Q(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 with O(r)as x:return json.load(x)
def parse(q):
 a,v,n=q.split()
 b=w=k=0
 for i,c in enumerate(a):
  if c==".":continue
  r=i//4;f=(i%4)*2+(r&1);z=r*8+f
  if c in"bB":b|=1<<z
  else:w|=1<<z
  if c in"BW":k|=1<<z
 return b,w,k,0 if v=="b" else 1,int(n)
def ev(b,w,k,sd):
 s=0
 for m,g in((b,1),(w,-1)):
  while m:
   l=m&-m;i=l.bit_length()-1;m^=l
   r=i>>3;f=i&7
   if g<0:r=7-r
   s+=g*((280+6-(abs(2*f-7)+abs(2*r-7))//2)if(k>>i)&1 else 100+2*r+(2 if 2<f<5 else 0)+4*(r==0))
 return s if sd==0 else -s
def C(b,w,k,sd,s,pa,cp,out):
 fo=w if sd==0 else b
 kg=(k>>s)&1
 js=J[s] if kg else J[s][:2] if sd==0 else J[s][2:]
 aj=0
 for m,l in js:
  if m>=0 and(fo>>m)&1 and not((b|w)>>l)&1:
   aj=1
   if sd==0:nb=(b^(1<<s))|(1<<l);nw=w^(1<<m)
   else:nw=(w^(1<<s))|(1<<l);nb=b^(1<<m)
   cr=(l>>3==7 and sd==0)or(l>>3==0 and sd==1)
   if not kg and cr:out.append((tuple(pa+[l]),cp|(1<<m),1))
   else:
    nk=(k&~(1<<s))|((1<<l)if kg else 0)
    C(nb,nw,nk,sd,l,pa+[l],cp|(1<<m),out)
 if not aj and len(pa)>1:out.append((tuple(pa),cp,0))
def G(b,w,k,sd):
 me=b if sd==0 else w
 out=[]
 m=me
 while m:
  l=m&-m;s=l.bit_length()-1;m^=l
  C(b,w,k,sd,s,[s],0,out)
 if out:return out
 oc=b|w;m=me
 while m:
  l=m&-m;s=l.bit_length()-1;m^=l
  kg=(k>>s)&1
  ts=V[s] if kg else V[s][:2] if sd==0 else V[s][2:]
  for t in ts:
   if t>=0 and not((oc>>t)&1):out.append(((s,t),0,(t>>3==7 and sd==0)or(t>>3==0 and sd==1)))
 return out
def Ap(b,w,k,sd,mv):
 pa,cp,cr=mv
 s,t=pa[0],pa[-1]
 if sd==0:nb=(b^(1<<s))|(1<<t);nw=w&~cp
 else:nw=(w^(1<<s))|(1<<t);nb=b&~cp
 nk=k&~(1<<s)
 if cr or(k>>s)&1:nk|=1<<t
 return nb,nw,nk
def S(b,w,k,sd,nc,d,al,be,ply):
 N[0]+=1
 if N[0]>B:raise A
 if nc>=40:return 0
 y=(b,w,k,sd)
 e=T.get(y)
 if e and e[0]>=d:
  if e[1]==0:return e[2]
  if e[1]==1 and e[2]>=be:return e[2]
  if e[1]==2 and e[2]<=al:return e[2]
 mv=G(b,w,k,sd)
 if not mv:return -100000+ply
 if d<=0 and not mv[0][1]:return ev(b,w,k,sd)
 if not mv[0][1]:
  for q in K[ply]:
   if q and q in mv:mv.remove(q);mv.insert(0,q)
 if e and e[3] in mv:mv.remove(e[3]);mv.insert(0,e[3])
 a0=al;best=-I;bm=None
 for m in mv:
  nb,nw,nk=Ap(b,w,k,sd,m)
  sc=-S(nb,nw,nk,1-sd,0 if m[1]else nc+1,d-1,-be,-al,ply+1)
  if sc>best:best,bm=sc,m
  if sc>al:al=sc
  if al>=be:
   if not m[1]:K[ply][1]=K[ply][0];K[ply][0]=m
   break
 fl=2 if best<=a0 else 1 if best>=be else 0
 T[y]=(d,fl,best,bm)
 if len(T)>200000:T.clear()
 return best
def R(b,w,k,sd,nc):
 mv=G(b,w,k,sd)
 if len(mv)==1:return mv[0]
 mv.sort(key=lambda m:-m[1].bit_count())
 best=mv[0];N[0]=0
 try:
  for d in range(1,40):
   sc=[];al=-I
   for m in mv:
    nb,nw,nk=Ap(b,w,k,sd,m)
    v=-S(nb,nw,nk,1-sd,0 if m[1]else nc+1,d-1,-I,-al,1)
    sc.append((v,m))
    if v>al:al=v
   sc.sort(key=lambda x:-x[0])
   best=sc[0][1];mv=[m for _,m in sc]
   if sc[0][0]>90000:break
 except A:pass
 return best
def M(mv):
 return"".join(F[s%8]+str(s//8+1)for s in mv[0])
if __name__=="__main__":
 while 1:
  g=P("/game",{})
  if g.get("status")=="done":break
  while g.get("status")=="your_move":
   b,w,k,sd,nc=parse(g["position"])
   mv=R(b,w,k,sd,nc)
   try:g=P("/move",{"game":g["game"],"move":M(mv)})
   except H:g=P("/move",{"game":g["game"],"move":g["legal_moves"][0]})
