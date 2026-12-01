import json,os,sys,urllib.request
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("MAKEFUN_ENV_URL is not set")
F="abcdefgh"
XY=[((i%4)*2+(i//4)%2,i//4) for i in range(32)]
ID={(x,y):y*4+x//2 for y in range(8) for x in range(8) if (x+y)%2==0}
ST=[];JP=[]
for x,y in XY:
 a=[];b=[]
 for dx,dy in ((1,1),(-1,1),(1,-1),(-1,-1)):
  m=ID.get((x+dx,y+dy));l=ID.get((x+2*dx,y+2*dy))
  if m is not None:a.append((dy,m))
  if l is not None:b.append((dy,m,l))
 ST.append(a);JP.append(b)
MP=[y*7+(3-abs(2*x-7)//2)*3+(2 if y==0 else 0) for x,y in XY]
KP=[(7-abs(2*x-7)-abs(2*y-7))*2 for x,y in XY]
INF=10**9
class Stop(Exception):pass
TT={};N=0;LIM=30000

def post(p,b):
 r=urllib.request.Request(E+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 with urllib.request.urlopen(r) as z:return json.load(z)

def jumps(b,i,s,path,cap):
 p=b[i];o=[]
 for dy,m,l in JP[i]:
  if abs(p)==1 and dy!=s:continue
  q=b[m]
  if q and (q>0)!=(s>0) and not b[l]:
   nb=b[:];nb[i]=0;nb[m]=0
   cr=abs(p)==1 and XY[l][1]==(7 if s>0 else 0)
   nb[l]=2*s if cr else p
   if cr:o.append((path+(l,),cap+(m,),1))
   else:
    z=jumps(nb,l,s,path+(l,),cap+(m,))
    o+=z if z else [(path+(l,),cap+(m,),0)]
 return o

def moves(b,s):
 o=[]
 for i,p in enumerate(b):
  if p and (p>0)==(s>0):o+=jumps(b,i,s,(i,),())
 if o:return o
 for i,p in enumerate(b):
  if p and (p>0)==(s>0):
   for dy,j in ST[i]:
    if abs(p)==1 and dy!=s:continue
    if not b[j]:o.append(((i,j),(),1 if abs(p)==1 and XY[j][1]==(7 if s>0 else 0) else 0))
 return o

def apply(b,m,s):
 path,cap,cr=m;nb=b[:];p=nb[path[0]];nb[path[0]]=0
 for c in cap:nb[c]=0
 nb[path[-1]]=2*s if cr else p
 return nb

def ev(b):
 sc=0;mat=0;pc=0
 for i,p in enumerate(b):
  if p:
   a=abs(p);v=100 if a==1 else 210
   v+=(MP[i] if a==1 else KP[i]) if p>0 else (MP[31-i] if a==1 else KP[31-i])
   if p>0:sc+=v;mat+=100 if a==1 else 210
   else:sc-=v;mat-=100 if a==1 else 210
   pc+=1
 return sc+mat*(24-pc)//16

def order(b,ms,s,ttm=None):
 def k(m):
  path,cap,cr=m;v=sum(210 if abs(b[c])==2 else 100 for c in cap)+cr*45
  t=MP if abs(b[path[0]])==1 else KP
  return (m==ttm,v+t[path[-1]]-t[path[0]])
 return sorted(ms,key=k,reverse=True)

def q(b,s,a,be,nc,ply):
 global N;N+=1
 if N>LIM:raise Stop
 if nc>=40:return 0
 ms=moves(b,s)
 if not ms:return -100000+ply
 if ply>=400:return 0
 st=ev(b)*s
 if st>a:a=st
 if a>=be:return a
 if not ms[0][1]:return a
 for m in order(b,ms,s):
  v=-q(apply(b,m,s),-s,-be,-a,0,ply+1)
  if v>a:a=v
  if a>=be:break
 return a

def search(b,s,d,a,be,nc,ply):
 global N;N+=1
 if N>LIM:raise Stop
 if nc>=40:return 0
 if d==0:return q(b,s,a,be,nc,ply)
 key=(tuple(b),s,nc>31)
 t=TT.get(key);ttm=None
 if t and t[0]>=d:
  _,v,fl,ttm=t
  if fl==0:return v
  if fl==1 and v>a:a=v
  if fl==2 and v<be:be=v
  if a>=be:return v
 ms=moves(b,s)
 if not ms:return -100000+ply
 if ply>=400:return 0
 a0=a;best=-INF;bm=ms[0]
 for m in order(b,ms,s,ttm):
  v=-search(apply(b,m,s),-s,d-1,-be,-a,0 if m[1] else nc+1,ply+1)
  if v>best:best=v;bm=m
  if v>a:a=v
  if a>=be:break
 TT[key]=(d,best,1 if best>=be else 2 if best<=a0 else 0,bm)
 return best

def name(m):return "".join(F[XY[i][0]]+str(XY[i][1]+1) for i in m[0])

def choose(g):
 global LIM,N,TT
 pos=g["position"].split();mp={".":0,"b":1,"B":2,"w":-1,"W":-2}
 b=[mp[c] for c in pos[0]];s=1 if pos[1]=="b" else -1;nc=int(pos[2]);ply=g.get("plies",0);legal=g["legal_moves"]
 if len(legal)==1:return legal[0]
 ms=moves(b,s);by={name(m):m for m in ms};ms=[by[x] for x in legal if x in by] or ms
 pc=sum(1 for p in b if p)
 LIM=11000 if pc>=20 else 17000 if pc>=12 else 28000
 TT={};N=0;best=order(b,ms,s)[0]
 for d in range(1,13):
  a=-INF;cur=best;bv=-INF
  try:
   for m in order(b,ms,s,best):
    v=-search(apply(b,m,s),-s,d-1,-INF,-a,0 if m[1] else nc+1,ply+1)
    if v>bv:bv=v;cur=m
    if v>a:a=v
  except Stop:break
  best=cur
  if bv>90000:break
 return name(best)

def main():
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":g=post("/move",{"game":g["game"],"move":choose(g)})

if __name__=="__main__":main()
