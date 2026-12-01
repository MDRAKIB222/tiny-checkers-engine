import json,os,sys,urllib.request as u
E=os.environ.get("MAKEFUN_ENV_URL")or sys.exit()
def P(p,b):
 r=u.Request(E+p,data=json.dumps(b).encode())
 return json.load(u.urlopen(r))
R=[s//4 for s in range(32)]
F=[(s%4)*2+R[s]%2 for s in range(32)]
S=[[-1]*4 for _ in range(32)]
J=[[-1]*4 for _ in range(32)]
D=((1,-1),(1,1),(-1,-1),(-1,1))
DS=((0,1,2,3),(0,1),(2,3))
for s in range(32):
 for d,(a,b) in enumerate(D):
  x=R[s]+a;y=F[s]+b
  if 0<=x<8 and 0<=y<8:S[s][d]=x*4+y//2
  if 0<=x+a<8 and 0<=y+b<8:J[s][d]=(x+a)*4+(y+b)//2
MP=[0,5,10,16,24,34,46,60]
KP=[0,4,8,10,10,8,4,0]
KF=[0,3,5,6,6,5,3,0]
INF=10**9
MATE=100000
BUD=15000
N=[0]
T={}
K={}
class A(Exception):pass
def ap(B,sd,pa,tk):
 bm,bk,wm,wk=B
 sq=pa[0];l=pa[-1]
 if sd==0:m,k,fm,fk=bm,bk,wm,wk
 else:m,k,fm,fk=wm,wk,bm,bk
 if (k>>sq)&1:k^=(1<<sq)|(1<<l)
 else:
  m&=~(1<<sq)
  if R[l]==7-7*sd:k|=1<<l
  else:m|=1<<l
 fm&=~tk;fk&=~tk
 return (m,k,fm,fk) if sd==0 else (fm,fk,m,k)
def cp(B,sd,sq,kg,pa,tk,out):
 bm,bk,wm,wk=B
 own=bm|bk if sd==0 else wm|wk
 foe=wm|wk if sd==0 else bm|bk
 ds=DS[0] if kg else DS[1+sd]
 an=0
 for d in ds:
  m=S[sq][d];l=J[sq][d]
  if l>=0 and (foe>>m)&1 and not ((own|foe)>>l)&1:
   an=1
   if R[l]==7-7*sd:out.append((pa+(l,),tk|(1<<m)))
   else:
    nb=ap(B,sd,(sq,l),1<<m)
    cp(nb,sd,l,kg,pa+(l,),tk|(1<<m),out)
 if not an and len(pa)>1:out.append((pa,tk))
def gn(B,sd):
 bm,bk,wm,wk=B
 om=bm if sd==0 else wm
 ok=bk if sd==0 else wk
 c2=[]
 m=om|ok
 while m:
  l=m&-m;sq=l.bit_length()-1;m^=l
  cp(B,sd,sq,(ok>>sq)&1,(sq,),0,c2)
 if c2:return c2
 mv=[];oc=bm|bk|wm|wk;m=om|ok
 while m:
  l=m&-m;sq=l.bit_length()-1;m^=l
  kg=(ok>>sq)&1
  for d in DS[0] if kg else DS[1+sd]:
   t=S[sq][d]
   if t>=0 and not (oc>>t)&1:mv.append(((sq,t),0))
 return mv
def ev(B,sd):
 bm,bk,wm,wk=B
 s=0;n=0
 for m,sg,kg in ((bm,1,0),(bk,1,1),(wm,-1,0),(wk,-1,1)):
  while m:
   l=m&-m;b=l.bit_length()-1;m^=l;n+=1
   r=R[b] if sg>0 else 7-R[b]
   s+=sg*(100+MP[r] if not kg else 130+KP[r]+KF[F[b]])
 s+=s*(24-n)//16
 s+=4*((bm&15).bit_count()-(wm>>28).bit_count())
 return s if sd==0 else -s
def Z(B,sd,d,a,b,pl,q):
 N[0]+=1
 if N[0]>=BUD:raise A
 if q>=40:return 0
 mv=gn(B,sd)
 if not mv:return -MATE+pl
 bm,bk,wm,wk=B
 ky=bm|bk<<32|wm<<64|wk<<96|sd<<128|q<<129
 e=T.get(ky)
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>=b:return e[1]
  if e[2]==2 and e[1]<=a:return e[1]
 if d<=0:
  cs=[x for x in mv if x[1]]
  if not cs:return ev(B,sd)
  mv=cs
 tm=e[3] if e else None
 def ok(x):
  if tm and x[0]==tm:return -10**9
  if x[1]:return -1000-x[1].bit_count()*100
  if K.get(pl)==x[0]:return -500
  return 0
 mv.sort(key=ok)
 bs=-INF;bmv=None;fl=2
 for i,x in enumerate(mv):
  nb=ap(B,sd,x[0],x[1])
  nq=0 if x[1] else q+1
  if i==0:
   sc=-Z(nb,1-sd,d-1,-b,-a,pl+1,nq)
  else:
   rd=d-1
   if d>=3 and not x[1] and i>=3:rd=d-2
   sc=-Z(nb,1-sd,rd,-a-1,-a,pl+1,nq)
   if sc>a and rd<d-1:
    sc=-Z(nb,1-sd,d-1,-a-1,-a,pl+1,nq)
   if sc>a:
    sc=-Z(nb,1-sd,d-1,-b,-a,pl+1,nq)
  if sc>bs:bs=sc;bmv=x[0]
  if bs>a:
   a=bs;fl=0
   if a>=b:
    fl=1
    if not x[1]:K[pl]=x[0]
    break
 T[ky]=(d,bs,fl,bmv)
 return bs
def best(pos,legal):
 f=pos.split()
 B=[0]*4
 for i,ch in enumerate(f[0]):
  if ch!='.':B['bBwW'.index(ch)]|=1<<i
 B=tuple(B)
 sd=0 if f[1]=='b' else 1
 q=int(f[2])
 if len(legal)==1:return legal[0]
 mv=gn(B,sd)
 d={}
 for x in mv:
  t="".join(chr(97+F[s])+str(R[s]+1) for s in x[0])
  if t in legal:d[t]=x
 if not d:return legal[0]
 bv=None
 N[0]=0
 if len(T)>250000:T.clear()
 for dep in range(1,13):
  try:
   cur=None;a=-INF
   for t in sorted(d,key=lambda t:0 if t==bv else 1):
    x=d[t]
    nb=ap(B,sd,x[0],x[1])
    nq=0 if x[1] else q+1
    sc=-Z(nb,1-sd,dep-1,-INF,-a,1,nq)
    if sc>a:a=sc;cur=t
   bv=cur
  except A:
   break
 return bv or legal[0]
while True:
 g=P("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  g=P("/move",{"game":g["game"],"move":best(g["position"],g["legal_moves"])})
 print("game",g["game"],g.get("outcome"),g.get("reason"),file=sys.stderr)
print("done",g.get("wins"),g.get("draws"),g.get("losses"),file=sys.stderr)
