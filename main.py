import json,os,urllib.request
U=os.environ["MAKEFUN_ENV_URL"]
def post(p,b):
 q=urllib.request.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 with urllib.request.urlopen(q) as r:return json.load(r)
ST=[];JU=[]
def sq(r,f):return r*4+(f>>1) if 0<=r<8 and 0<=f<8 else -1
for s in range(32):
 r,f=s//4,(s%4)*2+(s//4)%2
 for dr,df in((1,-1),(1,1),(-1,-1),(-1,1)):
  ST.append(sq(r+dr,f+df));JU.append(sq(r+2*dr,f+2*df))
NM=[chr(97+(s%4)*2+s//4%2)+str(s//4+1) for s in range(32)]
ADV=[0,0,2,4,7,11,16,0]
def pst(i,king,black):
 r,f=i//4,(i%4)*2+(i//4)%2
 if not black:r,f=7-r,7-f
 if king:return 3*(min(f,7-f)+min(r,7-r))-6
 v=ADV[r]
 if 1<r<6 and 1<f<6:v+=3
 if f%7==0:v-=1
 if r==0:v+=8*(f%4==2) or 4*(f==4)
 return v
class G:
 def __init__(s,pos):
  f=pos.split();s.b=s.w=s.k=0
  for i,c in enumerate(f[0]):
   if c in"bB":s.b|=1<<i
   if c in"wW":s.w|=1<<i
   if c in"BW":s.k|=1<<i
  s.sd=0 if f[1]=="b" else 1;s.q=int(f[2])
 def moves(s):
  us=s.b if s.sd==0 else s.w;them=s.w if s.sd==0 else s.b;occ=us|them;out=[];caps=[]
  for i in range(32):
   if us>>i&1:s.jumps(i,s.k>>i&1,them,occ&~(1<<i),[i],0,caps)
  if caps:return caps
  for i in range(32):
   if us>>i&1:
    for x in(range(4) if s.k>>i&1 else((0,1) if s.sd==0 else(2,3))):
     t=ST[i*4+x]
     if t>=0 and not occ>>t&1:out.append(([i,t],0))
  return out
 def jumps(s,i,king,them,occ,path,cap,out):
  any=0
  for x in(range(4) if king else((0,1) if s.sd==0 else(2,3))):
   m=ST[i*4+x];l=JU[i*4+x]
   if l<0 or occ>>l&1 or not them>>m&1:continue
   any=1;path.append(l)
   if not king and(l>=28 if s.sd==0 else l<4):out.append((list(path),cap|(1<<m)))
   else:s.jumps(l,king,them&~(1<<m),occ&~(1<<m),path,cap|(1<<m),out)
   path.pop()
  if not any and cap:out.append((list(path),cap))
 def do(s,mv):
  path,cap=mv;a=path[0];z=path[-1];ck=s.k&cap
  us=s.b if s.sd==0 else s.w;king=s.k>>a&1
  us=us&~(1<<a)|(1<<z)
  crown=not king and(z>=28 if s.sd==0 else z<4)
  if king or crown:s.k|=1<<z
  if king:s.k&=~(1<<a)
  them=(s.w if s.sd==0 else s.b)&~cap;s.k&=~cap
  s.b,s.w=(us,them) if s.sd==0 else(them,us)
  old=s.q;s.q=0 if cap else s.q+1;s.sd^=1
  return ck,old,crown
 def undo(s,mv,st):
  path,cap=mv;a=path[0];z=path[-1];ck,old,crown=st;ms=s.sd^1
  us=s.b if ms==0 else s.w;king=(s.k>>z&1)and not crown
  us=us&~(1<<z)|(1<<a)
  if king or crown:s.k&=~(1<<z)
  if king:s.k|=1<<a
  them=(s.w if ms==0 else s.b)|cap;s.k|=ck
  s.b,s.w=(us,them) if ms==0 else(them,us)
  s.q=old;s.sd=ms
 def eval(s):
  sc=0;n=0
  for m,sg in((s.b,1),(s.w,-1)):
   while m:
    l=m&-m;i=l.bit_length()-1;m^=l;n+=1
    sc+=sg*((300 if s.k>>i&1 else 100)+pst(i,s.k>>i&1,sg>0))
  sc+=sc*(24-n)//96
  return sc if s.sd==0 else -sc
TT={};ND=[0];BUD=16000
def search(s,depth,alpha,beta):
 ND[0]+=1
 if s.q>=40:return 0
 mv=s.moves()
 if not mv:return -100000
 if depth<=0 and mv[0][1]==0:return s.eval()
 if ND[0]>=BUD:return s.eval()
 key=(s.b,s.w,s.k,s.sd,s.q);tt=TT.get(key);tm=None
 if tt:
  if tt[0]>=depth:
   if tt[1]==0:return tt[2]
   if tt[1]==1 and tt[2]>=beta:return tt[2]
   if tt[1]==2 and tt[2]<=alpha:return tt[2]
  tm=tt[3]
 mv.sort(key=lambda m:m[1].bit_count()+2*(m[1]&s.k).bit_count(),reverse=True)
 if tm:
  for i,m in enumerate(mv):
   if m==tm:mv.insert(0,mv.pop(i));break
 best=-10**9;bm=None;a0=alpha
 for m in mv:
  st=s.do(m);v=-search(s,depth-1,-beta,-alpha);s.undo(m,st)
  if v>best:best,bm=v,m
  if v>alpha:alpha=v
  if alpha>=beta:break
 if ND[0]<BUD:TT[key]=(depth,1 if best>=beta else 2 if best<=a0 else 0,best,bm)
 return best
def choose(pos,legal):
 g=G(pos);mv=g.moves()
 if len(mv)==1:return "".join(NM[x] for x in mv[0][0])
 TT.clear();ND[0]=0;best=mv[0];depth=2
 while ND[0]<BUD:
  a=-10**9;b2=None
  for m in mv:
   st=g.do(m);v=-search(g,depth-1,-10**9,-a);g.undo(m,st)
   if v>a:a,b2=v,m
  if ND[0]<BUD:best=b2
  depth+=1
 t="".join(NM[x] for x in best[0])
 return t if t in legal else legal[0]
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  g=post("/move",{"game":g["game"],"move":choose(g["position"],g["legal_moves"])})
