import os,json,sys,urllib.request as U
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit(1)
F="abcdefgh"
S=[];J=[]
for q in range(32):
 r=q//4;f=(q%4)*2+r%2;s=[];j=[]
 for dr,df in((1,-1),(1,1),(-1,-1),(-1,1)):
  a,b=r+dr,f+df;s.append(a*4+(b>>1) if 0<=a<8 and 0<=b<8 else -1)
  a,b=r+2*dr,f+2*df;j.append(a*4+(b>>1) if 0<=a<8 and 0<=b<8 else -1)
 S.append(s);J.append(j)
D={1:(0,1),2:(0,1,2,3),3:(2,3),4:(0,1,2,3)}
MP={".":0,"b":1,"B":2,"w":3,"W":4}
def nm(q):return F[(q%4)*2+(q//4)%2]+str(q//4+1)
def caps(b,q,p,pa,o):
 h=0
 for d in D[p]:
  m=S[q][d];l=J[q][d]
  if m<0 or l<0:continue
  v=b[m]
  if v and (v>2)!=(p>2) and b[l]==0:
   h=1;b[q]=0;b[m]=0;b[l]=p
   if p==1 and l>=28 or p==3 and l<4:o.append(tuple(pa+[l]))
   else:caps(b,l,p,pa+[l],o)
   b[q]=p;b[m]=v;b[l]=0
 if not h and len(pa)>1:o.append(tuple(pa))
def gen(b,sd):
 o=[]
 for q in range(32):
  p=b[q]
  if p and (p>2)==bool(sd):caps(b,q,p,[q],o)
 if o:return o
 for q in range(32):
  p=b[q]
  if p and (p>2)==bool(sd):
   for d in D[p]:
    t=S[q][d]
    if t>=0 and b[t]==0:o.append((q,t))
 return o
def do(b,m):
 p=b[m[0]];b[m[0]]=0;rm=[]
 for i in range(len(m)-1):
  a,c=m[i],m[i+1]
  if abs(a//4-c//4)==2:
   for d in range(4):
    if J[a][d]==c:md=S[a][d];rm.append((md,b[md]));b[md]=0;break
 b[m[-1]]=2 if p==1 and m[-1]>=28 else 4 if p==3 and m[-1]<4 else p
 return rm,p
def un(b,m,rm,p):
 b[m[-1]]=0;b[m[0]]=p
 for md,v in rm:b[md]=v
def ev(b,sd):
 s=0;n=0
 for q in range(32):
  p=b[q]
  if not p:continue
  n+=1;r=q//4;f=(q%4)*2+r%2;c=3-abs(2*f-7)//2
  if p==1:s+=100+r*5+c*2+(6 if r==0 else 0)
  elif p==2:s+=250+c*4
  elif p==3:s-=100+(7-r)*5+c*2+(6 if r==7 else 0)
  else:s-=250+c*4
 s+=s*(24-n)//16
 return s if sd==0 else -s
TT={};ND=0;CAP=25000
def vv(b,m):
 s=0
 for i in range(len(m)-1):
  a,c=m[i],m[i+1]
  if abs(a//4-c//4)==2:
   for d in range(4):
    if J[a][d]==c:s+=250 if b[S[a][d]]in(2,4)else 100;break
 return s
class X(Exception):pass
def qs(b,sd,a,be,ply,nc,tot):
 global ND;ND+=1
 if ND>CAP:raise X
 if nc>=40 or tot>=400:return 0
 ms=gen(b,sd)
 if not ms:return -100000+ply
 if abs(ms[0][0]//4-ms[0][1]//4)!=2:return ev(b,sd)
 ms.sort(key=lambda m:-vv(b,m))
 for m in ms:
  rm,p=do(b,m);v=-qs(b,1-sd,-be,-a,ply+1,0,tot+1);un(b,m,rm,p)
  if v>a:a=v
  if a>=be:break
 return a
def sc(b,sd,dp,a,be,ply,nc,tot):
 global ND;ND+=1
 if ND>CAP:raise X
 if nc>=40 or tot>=400:return 0
 if dp<=0:return qs(b,sd,a,be,ply,nc,tot)
 k=(bytes(b),sd);t=TT.get(k);bm=None
 if t and t[0]>=dp:
  if t[2]==0:return t[1]
  if t[2]==1:a=max(a,t[1])
  else:be=min(be,t[1])
  if a>=be:return t[1]
  bm=t[3]
 ms=gen(b,sd)
 if not ms:return -100000+ply
 ms.sort(key=lambda m:(m!=bm,-vv(b,m),-len(m)))
 a0=a;bv=-10**9
 for m in ms:
  rm,p=do(b,m);v=-sc(b,1-sd,dp-1,-be,-a,ply+1,0 if rm else nc+1,tot+1);un(b,m,rm,p)
  if v>bv:bv=v;bm=m
  if v>a:a=v
  if a>=be:break
 TT[k]=(dp,bv,0 if a0<bv<be else 2 if bv<=a0 else 1,bm)
 return bv
def choose(g):
 ps=g["position"].split();b=[MP[c] for c in ps[0]];sd=0 if ps[1]=="b" else 1;nc=int(ps[2]);tot=g["plies"]
 ms=gen(b,sd)
 if len(ms)==1:return "".join(nm(q) for q in ms[0])
 global ND,TT;TT={};ND=0;best=ms[0]
 for dp in range(1,24):
  a=-10**9;be=10**9;cb=best
  try:
   for m in ms:
    rm,p=do(b,m);v=-sc(b,1-sd,dp-1,-be,-a,1,0 if rm else nc+1,tot+1);un(b,m,rm,p)
    if v>a:a=v;cb=m
   best=cb
  except X:break
 return "".join(nm(q) for q in best)
def post(p,o):
 r=U.Request(E+p,data=json.dumps(o).encode(),headers={"content-type":"application/json"})
 return json.load(U.urlopen(r))
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  try:mv=choose(g)
  except Exception:mv=g["legal_moves"][0]
  if mv not in g["legal_moves"]:mv=g["legal_moves"][0]
  g=post("/move",{"game":g["game"],"move":mv})
print("done",file=sys.stderr)
