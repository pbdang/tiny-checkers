import json,os,urllib.request
E=os.environ["MAKEFUN_ENV_URL"];M=10**5
N=[chr(97+((i%4)*2+i//4%2))+str(i//4+1) for i in range(32)]
def ix(r,f):return r*4+(f-r%2)//2
def ok8(r,f):return 0<=r<8 and 0<=f<8
S=[];J=[]
for i in range(32):
 r=i//4;f=(i%4)*2+r%2;s=[];j=[]
 for dr,df in((-1,-1),(-1,1),(1,-1),(1,1)):
  s.append(ix(r+dr,f+df)if ok8(r+dr,f+df)else-1)
  j.append((ix(r+dr,f+df),ix(r+2*dr,f+2*df))if ok8(r+2*dr,f+2*df)else None)
 S.append(s);J.append(j)
A=[0,3,6,10,15,22,34,0];FC=[-2,0,4,7,7,4,0,-2];KC=[0,2,4,6,6,4,2,0];PM=[];PK=[]
for i in range(32):
 r=i//4;f=(i%4)*2+r%2
 PM.append(A[r]+FC[f]+[6,2,0,0,0,0,0,0][r])
 PK.append(KC[f]+KC[r])
PMW=[PM[ix(7-i//4,7-((i%4)*2+i//4%2))]for i in range(32)]
PKW=[PK[ix(7-i//4,7-((i%4)*2+i//4%2))]for i in range(32)]
def bt(x):
 while x:
  b=x&-x;yield b.bit_length()-1;x^=b
def gen(bm,bk,wm,wk,sd):
 mn,kg,em,ek,md,far=(bm,bk,wm,wk,(2,3),7)if sd==0 else(wm,wk,bm,bk,(0,1),0)
 oc=bm|bk|wm|wk;cp=[]
 def nb(a,b,c,d):return(a,b,c,d)if sd==0 else(c,d,a,b)
 def dfs(cm,ck,cem,cek,cur,k,path,cv):
  co=cm|ck|cem|cek;ce=cem|cek;n0=len(cp)
  for d in range(4)if k else md:
   j=J[cur][d]
   if not j:continue
   mid,ld=j
   if ce>>mid&1>co>>ld&1:
    nm,nk,nem,nek=cm,ck,cem,cek
    if k:nk=(nk^1<<cur)|1<<ld
    else:nm=(nm^1<<cur)|1<<ld
    v=175 if cek>>mid&1 else 100
    if nem>>mid&1:nem^=1<<mid
    else:nek^=1<<mid
    np=path+(ld,)
    if not k and ld//4==far:
     nm^=1<<ld;nk|=1<<ld
     cp.append((np,nb(nm,nk,nem,nek),cv+v,True))
    else:dfs(nm,nk,nem,nek,ld,k,np,cv+v)
  if len(cp)==n0 and cv:cp.append((path,nb(cm,ck,cem,cek),cv,False))
 for bb,k in((mn,0),(kg,1)):
  for s in bt(bb):dfs(mn,kg,em,ek,s,k,(s,),0)
 if cp:return cp
 mv=[]
 for bb,ds,k in((mn,md,0),(kg,range(4),1)):
  for s in bt(bb):
   for d in ds:
    t=S[s][d]
    if t>=0 and not oc>>t&1:
     nm=mn;nk=kg;cr=False
     if k:nk=(kg^1<<s)|1<<t
     else:
      nm=(mn^1<<s)|1<<t;cr=t//4==far
      if cr:nm^=1<<t;nk|=1<<t
     mv.append(((s,t),nb(nm,nk,em,ek),0,cr))
 return mv
def ev(bm,bk,wm,wk):
 s=0;oc=bm|bk|wm|wk;mo=0
 for bb,tb,v,sg,ds in((bm,PM,100,1,(2,3)),(bk,PK,175,1,range(4)),(wm,PMW,100,-1,(0,1)),(wk,PKW,175,-1,range(4))):
  for i in bt(bb):
   s+=sg*(v+tb[i])
   for d in ds:
    t=S[i][d]
    if t>=0 and not oc>>t&1:mo+=sg
 return s+mo*2
TT={};nd=0;bg=0
def ok(m,t):return(0 if m[0]==t else 1,-m[2],0 if m[3]else 1)
def sr(bm,bk,wm,wk,sd,nc,dp,al,be,pl):
 global nd;nd+=1
 if nd>bg:raise ArithmeticError
 if nc>=40:return 0
 mv=gen(bm,bk,wm,wk,sd)
 if not mv:return-M+pl
 if dp<=0 and mv[0][2]==0:
  v=ev(bm,bk,wm,wk);return v if sd==0 else-v
 ky=(bm,bk,wm,wk,sd,nc);tm=None;en=TT.get(ky)
 if en and dp>0:
  ed,vl,tm=en
  if ed>=dp:return vl
 mv.sort(key=lambda m:ok(m,tm))
 bs=-M-1;bmv=mv[0][0];a0=al
 for p,nb,cv,cr in mv:
  v=-sr(nb[0],nb[1],nb[2],nb[3],sd^1,0 if cv else nc+1,dp-1,-be,-al,pl+1)
  if v>bs:bs=v;bmv=p
  if v>al:al=v
  if al>=be:break
 if dp>0 and a0<bs<be:TT[ky]=(dp,bs,bmv)
 return bs
def ch(pos,legal):
 global nd,bg
 pt=pos.split();bb=[0,0,0,0];mp={"b":0,"B":1,"w":2,"W":3}
 for i,c in enumerate(pt[0]):
  if c in mp:bb[mp[c]]|=1<<i
 bm,bk,wm,wk=bb
 sd=0 if pt[1]=="b"else 1;nc=int(pt[2])
 mv=[m for m in gen(bm,bk,wm,wk,sd)if"".join(N[s]for s in m[0])in set(legal)]
 if not mv:return legal[0]
 if len(mv)==1:return"".join(N[s]for s in mv[0][0])
 pc=(bm|bk|wm|wk).bit_count()
 bg=(60000,28000,14000,8000)[(pc>=7)+(pc>=13)+(pc>=20)]
 if len(TT)>300000:TT.clear()
 nd=0;bs=mv[0]
 try:
  for dp in range(1,40):
   al=-M-1;cur=None
   mv.sort(key=lambda m:ok(m,bs[0]))
   for m in mv:
    nb=m[1];v=-sr(nb[0],nb[1],nb[2],nb[3],sd^1,0 if m[2]else nc+1,dp-1,-M-1,M+1,1)
    if cur is None or v>al:al=v;cur=m
   bs=cur
 except ArithmeticError:pass
 return"".join(N[s]for s in bs[0])
def post(p,b):
 q=urllib.request.Request(E+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 with urllib.request.urlopen(q)as r:return json.load(r)
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":g=post("/move",{"game":g["game"],"move":ch(g["position"],g["legal_moves"])})
