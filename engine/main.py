import json,os,sys,urllib.request as V,urllib.error as U;E=os.environ.get("MAKEFUN_ENV_URL")
if not E:sys.exit(2)
def call(p,b):
 r=V.Request(E+p,data=json.dumps(b).encode(),headers={"Content-Type":"application/json"},method="POST")
 try:
  with V.urlopen(r,timeout=30) as q:return q.status,json.loads(q.read() or b"{}")
 except U.HTTPError as e:
  try:return e.code,json.loads(e.read() or b"{}")
  except:return 0,{}
R=range(32);F="abcdefgh";NM=[];NB=[];CT=[0]*32
for sq in R:
 r=sq>>2;f=((sq&3)<<1)|(r&1);NM.append(F[f]+str(r+1))
 NB.append([r2*4+(f2>>1)if 0<=r2<8 and 0<=f2<8 else-1 for r2,f2 in((r+1,f-1),(r+1,f+1),(r-1,f-1),(r-1,f+1))])
 CT[sq]=(2<=r<=5)+(2<=f<=5)
def dirs(p):return(0,1,2,3)if p in"BW"else((0,1)if p=="b"else(2,3))
def caps(bd,sq,p,path,pc,out):
 g=0;en="wW"if p in"bB"else"bB"
 for d in dirs(p):
  m=NB[sq][d]
  if m<0 or bd[m] not in en:continue
  l=NB[m][d]
  if l<0 or bd[l]!=".":continue
  g=1;nb=bd[:];nb[sq]=".";nb[m]="."
  if(p=="b"and l>=28)or(p=="w"and l<4):out.append((path+[l],pc+[m]))
  else:caps(nb,l,p,path+[l],pc+[m],out)
 if not g and len(path)>1:out.append((path,pc))
def gen(bd,s):
 mine="bB"if s=="b"else"wW";cap=[];qt=[]
 for sq in R:
  p=bd[sq]
  if p not in mine:continue
  caps(bd,sq,p,[sq],[],cap)
  for d in dirs(p):
   t=NB[sq][d]
   if t>=0 and bd[t]==".":qt.append(([sq,t],[]))
 return cap if cap else qt
def app(bd,s,mv,nc):
 path,pc=mv;nb=bd[:];p=nb[path[0]]
 for c in pc:nb[c]="."
 nb[path[0]]=".";l=path[-1];cr=(p=="b"and l>=28)or(p=="w"and l<4)
 nb[l]=p.upper()if cr else p;return nb,(0 if pc or cr else nc+1)
def ev(bd,s):
 t=0;n=0;bk=0;wk=0
 for sq in R:
  p=bd[sq]
  if p==".":continue
  n+=1;r=sq>>2
  if p=="b":t+=100+4*r+CT[sq]
  elif p=="B":t+=155+CT[sq];bk+=1
  elif p=="w":t-=100+4*(7-r)+CT[sq]
  else:t-=155+CT[sq];wk+=1
 kx=max(0,16-n)*2;t+=(bk-wk)*kx
 if bk and not wk:t+=25
 elif wk and not bk:t-=25
 if t:t+=(24-n)//3*(4 if t>0 else-4)
 return t if s=="b"else-t
M=1<<20;LIM=5000;N=0;TT={};KL=[None]*24
class A(Exception):pass
def pf(o,x):
 for i,m in enumerate(o):
  if m[0]==x[0] and m[1]==x[1]:o.insert(0,o.pop(i));break
def neg(bd,s,nc,ply,dep,al,be):
 global N;N+=1
 if N>LIM:raise A
 ms=gen(bd,s)
 if nc>=40:return 0
 if ply>=400 and ms:return 0
 if not ms:return-(M-ply)
 if dep<=0 and not ms[0][1]:return ev(bd,s)
 k="".join(bd)+s+str(nc);e=TT.get(k);bm=None
 if e:
  ed,ef,es,em=e;bm=em
  if ed>=dep:
   if ef==0:return es
   if ef==1 and es>=be:return es
   if ef==2 and es<=al:return es
 o=sorted(ms,key=lambda m:(-len(m[1]),-CT[m[0][-1]]))
 if bm:pf(o,bm)
 kl=KL[dep]if 0<=dep<24 else None
 if kl:pf(o,kl)
 q="w"if s=="b"else"b";a0=al;v=-(M+1)
 for i,mv in enumerate(o):
  nb,nnc=app(bd,s,mv,nc)
  if i==0:t=-neg(nb,q,nnc,ply+1,dep-1,-be,-al)
  else:
   t=-neg(nb,q,nnc,ply+1,dep-1,-al-1,-al)
   if al<t<be:t=-neg(nb,q,nnc,ply+1,dep-1,-be,-al)
  if t>v:v=t;bst=mv
  if t>al:al=t
  if al>=be:
   if 0<=dep<24 and not mv[1]:KL[dep]=mv
   break
 TT[k]=(dep,1 if v>=be else(2 if v<=a0 else 0),v,bst)
 return v
def think(pos,ply):
 b,s,nc=pos.split();b=list(b);nc=int(nc);ms=gen(b,s)
 if len(ms)<2:return["".join(NM[x]for x in m[0])for m in ms]
 global N;TT.clear();KL[:]=([None]*24);order=ms[:]
 for dep in range(1,24):
  N=0;sc=[]
  try:
   for mv in order:
    nb,nnc=app(b,s,mv,nc);sc.append(-neg(nb,"w"if s=="b"else"b",nnc,ply+1,dep-1,-M,M))
  except A:break
  if len(sc)==len(order):
   io=sorted(range(len(order)),key=lambda i:-sc[i]);order=[order[i]for i in io]
   if sc[io[0]]>=M-100 or sc[io[0]]<=-(M-100):break
 return["".join(NM[x]for x in m[0])for m in order]
def main():
 while True:
  st,g=call("/game",{})
  if st!=200 or g.get("status")=="done":break
  n=g.get("game")
  while g.get("status")=="your_move":
   ml=think(g["position"],g.get("plies",0))
   if not ml:call("/resign",{"game":n});break
   sent=False
   for mv in ml:
    st,r=call("/move",{"game":n,"move":mv})
    if st==200:sent=True;g=r;break
   if not sent:call("/resign",{"game":n});break
if __name__=="__main__":main()
