import json,os,sys,time,urllib.request as u
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit()
def post(p,b):
 r=u.Request(E+p,json.dumps(b).encode(),{"content-type":"application/json"})
 try:
  with u.urlopen(r,timeout=5) as x:return json.load(x)
 except Exception:
  with u.urlopen(r,timeout=5) as x:return json.load(x)
def nm(i):return chr(97+(i%4)*2+i//4%2)+str(i//4+1)
DS=((1,1),(-1,1),(1,-1),(-1,-1))
def ev(b):
 m=p=n=0
 for i,x in enumerate(b):
  if not x:continue
  r=i//4;f=(i%4)*2+r%2;g=1 if x<3 else -1;n+=1
  if x&1:
   j=i if x==1 else 31-i;rr=j//4;ff=(j%4)*2+rr%2
   m+=g*100;p+=g*(AD[rr]+3*(2<=rr<=5)*(2<=ff<=5)-(ff<1 or ff>6)+BK[ff]*(rr==0))
  else:m+=g*130;p+=g*(3*(min(f,7-f)+min(r,7-r))-6)
 t=abs(m)*(24-n)//96
 return m+p+(t if m>=0 else -t)
AD=(0,0,2,4,7,11,16,0);BK=(0,0,8,0,4,0,8,0)
D4=((1,1),(-1,1),(1,-1),(-1,-1))
DI=((),(0,1),(0,1,2,3),(2,3),(0,1,2,3))
NB=[]
for _i in range(32):
 _r=_i//4;_f=(_i%4)*2+_r%2
 NB.append(tuple(((_r+dr)*4+(_f+df)//2 if 0<=_r+dr<8 and 0<=_f+df<8 else -1,(_r+2*dr)*4+(_f+2*df)//2 if 0<=_r+2*dr<8 and 0<=_f+2*df<8 else -1,_r+2*dr) for df,dr in D4))
def gen(b,s):
 own=(1,2) if s==0 else (3,4);foe=(3,4) if s==0 else (1,2)
 cap=[];mv=[]
 for i,p in enumerate(b):
  if p not in own:continue
  di=DI[p];nb=NB[i]
  st=[(i,b,(i,))]
  while st:
   q,bb,pa=st.pop()
   nq=NB[q];ex=False
   for j in di:
    mi,li,lr=nq[j]
    if mi<0 or bb[mi] not in foe or li<0 or bb[li]:continue
    nbb=bytearray(bb);nbb[mi]=0;nbb[q]=0;nbb[li]=p
    if (p==1 and lr==7) or (p==3 and lr==0):cap.append(pa+(li,));ex=True;continue
    ex=True;st.append((li,bytes(nbb),pa+(li,)))
   if not ex and len(pa)>1:cap.append(pa)
  for j in di:
   mi=nb[j][0]
   if mi>=0 and not b[mi]:mv.append((i,mi))
 return cap if cap else mv

def apply(b,pa,s):
 nb=bytearray(b);p=nb[pa[0]];nb[pa[0]]=0
 for a,c in zip(pa,pa[1:]):
  if abs(c-a)>5:nb[(a+c)//2+a//4%2]=0
  nb[c]=p;nb[a]=0
 if p==1 and pa[-1]//4==7:nb[pa[-1]]=2
 if p==3 and pa[-1]//4==0:nb[pa[-1]]=4
 return bytes(nb)
TT={};H={};K={};N=[0];BUD=12000
def srch(b,s,d,a,be,ply):
 N[0]+=1
 if N[0]>BUD:raise TimeoutError
 k=(b,s)
 e=TT.get(k)
 if e and e[0]>=d:
  if e[1]==0:return e[2]
  if e[1]==1 and e[2]>=be:return e[2]
  if e[1]==-1 and e[2]<=a:return e[2]
 mv=gen(b,s)
 if not mv:return -100000+ply
 if d<=0:
  if not any(abs(m[1]-m[0])>5 for m in mv):return ev(b) if s==0 else -ev(b)
  v=-10**9
  for m in mv:
   if abs(m[1]-m[0])<=5:continue
   v=max(v,-srch(apply(b,m,s),1-s,0,-be,-a,ply+1))
  return v
 bm=e[3] if e else None
 mv.sort(key=lambda m:(m!=bm,m!=K.get(ply),-H.get(m,0),-len(m),m))
 v=-10**9;best=mv[0];fl=1;a0=a
 for j,m in enumerate(mv):
  nb=apply(b,m,s)
  if j and d>2 and len(m)==2 and abs(m[1]-m[0])<=5:
   sc=-srch(nb,1-s,d-2,-a-1,-a,ply+1)
   if sc>a:sc=-srch(nb,1-s,d-1,-be,-a,ply+1)
  else:sc=-srch(nb,1-s,d-1,-be,-a,ply+1)
  if sc>v:v=sc;best=m
  if v>a:a=v
  if a>=be:
   if len(m)==2 and abs(m[1]-m[0])<=5:H[m]=H.get(m,0)+d;K[ply]=m
   break
 else:fl=-1 if v<=a0 else 0
 TT[k]=(d,fl,v,best)
 return v
def choose(pos,side):
 s=(str(pos).split() or [""])[0]
 if len(s)!=32 or any(c not in ".bBwW" for c in s):return ""
 b=bytes(".bBwW".find(c) for c in s)
 mv=gen(b,side)
 if not mv:return ""
 if len(mv)==1:return "".join(nm(i) for i in mv[0])
 best=mv[0];N[0]=0
 if len(TT)>200000:TT.clear()
 for d in (2,4,6,8,10,12):
  try:
   v=-10**9;bb=mv[0]
   for m in mv:
    sc=-srch(apply(b,m,side),1-side,d-1,-10**9,10**9,1)
    if sc>v:v=sc;bb=m
   best=bb
  except TimeoutError:break
 return "".join(nm(i) for i in best)
while True:
 try:
  g=post("/game",{})
  if g.get("status")=="done":break
  while g.get("status")=="your_move":
   side=0 if g.get("colour")=="black" else 1
   m=choose(g.get("position",""),side)
   lm=g.get("legal_moves") or []
   if m not in lm:m=lm[0] if lm else ""
   if not m:time.sleep(.5);break
   g=post("/move",{"game":g.get("game"),"move":m})
 except Exception:time.sleep(.5)
