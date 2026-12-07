import json,os,sys,urllib.request as R
U=os.environ.get("MAKEFUN_ENV_URL")
ST=[];JP=[]
for s in range(32):
 r,f=s>>2,(s&3)*2+(s>>2&1);a=[];b=[]
 for dr,df in((1,-1),(1,1),(-1,-1),(-1,1)):
  p,q=r+dr,f+df;a.append(p*4+(q>>1)if 0<=p<8 and 0<=q<8 else-1);p+=dr;q+=df;b.append(p*4+(q>>1)if 0<=p<8 and 0<=q<8 else-1)
 ST.append(a);JP.append(b)
def sq(t):return(int(t[1])-1)*4+((ord(t[0])-97)>>1)
def CR(side,s):return s>=28 if side==0 else s<4
_T=";D@D<<<;=AA>@CC?BFFCGJJFKLLL<<<;6<?9<B?9<BE?BHE??EHB?EB<9?B<9?<6"
PM=[ord(c)-60 for c in _T[:32]];PK=[ord(c)-60 for c in _T[32:]]
def bits(m):
 while m:l=m&-m;yield l.bit_length()-1;m^=l
def J(s0,s,king,side,occ,them,taken,out):
 any_=0
 for d in(range(4)if king else((0,1)if side==0 else(2,3))):
  land=JP[s][d]
  if land<0 or occ>>land&1:continue
  mid=ST[s][d]
  if not them>>mid&1:continue
  any_=1;t=taken|1<<mid
  if not king and CR(side,land):out.append((s0,land,t,1))
  else:J(s0,land,king,side,occ&~(1<<mid),them&~(1<<mid),t,out)
 if not any_ and taken:out.append((s0,s,taken,0))
def G(P,side):
 us=P[side*2]|P[side*2+1];them=P[2-side*2]|P[3-side*2];occ=us|them;out=[]
 for s in bits(us):J(s,s,(P[side*2+1]>>s)&1,side,occ&~(1<<s),them,0,out)
 if out:return out
 for s in bits(us):
  king=(P[side*2+1]>>s)&1
  for d in(range(4)if king else((0,1)if side==0 else(2,3))):
   to=ST[s][d]
   if to>=0 and not occ>>to&1:out.append((s,to,0,not king and CR(side,to)))
 return out
def MK(P,side,mv):
 frm,to,caps,crown=mv;Q=P[:];i=side*2;j=2-i;k=(Q[i+1]>>frm)&1;Q[i+k]&=~(1<<frm)
 for s in bits(caps):Q[j+((Q[j+1]>>s)&1)]&=~(1<<s)
 Q[i+1 if crown or k else i]|=1<<to
 return Q
def EV(P,side):
 a=b=n=0
 for i in range(4):
  sg=1-(i//2)*2;T=PK if i&1 else PM;v=165 if i&1 else 100
  for s in bits(P[i]):n+=1;a+=sg*v;b+=sg*(T[s]if i<2 else-T[31-s])
 return(a+b)if side==0 else-(a+b)
MATE=100000;TT={};ND=[0]
class AB(Exception):pass
def S(P,side,depth,alpha,beta,ply,quiet):
 ND[0]+=1
 if ND[0]>BUDGET:raise AB
 if quiet>=40:
  e=EV(P,side);return-12 if e>50 else 8 if e<-50 else 0
 mv=G(P,side)
 if not mv:return-MATE+ply
 if depth<=0 and not mv[0][2]:return EV(P,side)
 key=(*P,side,quiet);e=TT.get(key);ttm=None
 if e:
  if e[0]>=depth and(e[1]==0 or(e[1]==1 and e[2]>=beta)or(e[1]==2 and e[2]<=alpha)):return e[2]
  ttm=e[3]
 ok=P[3-side*2]
 mv.sort(key=lambda m:(m==ttm,bool(m[2]),m[2].bit_count()*2+(1 if m[2]&ok else 0)+(1 if m[3] else 0),bool(m[3])),reverse=True)
 a0=alpha;best=-MATE-1;bmv=mv[0]
 for m in mv:
  sc=-S(MK(P,side,m),1-side,depth-1,-beta,-alpha,ply+1,0 if m[2] else quiet+1)
  if sc>best:best=sc;bmv=m
  if sc>alpha:alpha=sc
  if alpha>=beta:break
 TT[key]=(depth,0 if a0<best<beta else 1 if best>=beta else 2,best,bmv)
 return best
def RT(P,side,quiet):
 global BUDGET
 mv=G(P,side)
 if len(mv)==1:return mv[0]
 BUDGET=16000 if sum(x.bit_count()for x in P)<=10 else 11000
 best=mv[0];order=mv;ND[0]=0
 for d in range(1,48):
  try:
   alpha=-MATE-1;res=[]
   for m in order:
    sc=-S(MK(P,side,m),1-side,d-1,-MATE-1,-alpha,1,0 if m[2] else quiet+1);res.append((sc,m))
    if sc>alpha:alpha=sc
  except AB:break
  res.sort(key=lambda x:-x[0]);order=[m for _,m in res];best=order[0]
  if alpha>=MATE-200:break
 return best
def parse(pos):
 f=pos.split();P=[0,0,0,0]
 for i,ch in enumerate(f[0]):
  if ch!=".":P["bBwW".index(ch)]|=1<<i
 return P,0 if f[1]=="b" else 1,int(f[2])
def choose(pos,legal):
 P,side,quiet=parse(pos);bm=RT(P,side,quiet);d={}
 for t in legal:
  ss=[sq(t[i:i+2])for i in range(0,len(t),2)];caps=0
  for a,b in zip(ss,ss[1:]):
   if abs((b>>2)-(a>>2))==2:caps|=1<<ST[a][JP[a].index(b)]
  d[(ss[0],ss[-1],caps)]=t
 return d.get(bm[:3])or legal[0]
def post(p,b):
 q=R.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 with R.urlopen(q)as x:return json.load(x)
if __name__=="__main__":
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   try:g=post("/move",{"game":g["game"],"move":choose(g["position"],g["legal_moves"])})
   except Exception:g=post("/move",{"game":g["game"],"move":g["legal_moves"][0]})
