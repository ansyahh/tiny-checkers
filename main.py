import json,os,sys,time,urllib.request
E=os.getenv("MAKEFUN_ENV_URL") or sys.exit(1)
F="abcdefgh"
R=[s//4 for s in range(32)]
C=[(s%4)*2+R[s]%2 for s in range(32)]
A=[];M=[[-1]*32 for _ in range(32)]
PV=[[0]*32 for _ in range(5)]
AD=[0,0,2,5,8,12,17,0]
def SI(r,f):return r*4+(f-r%2)//2 if 0<=r<8 and 0<=f<8 else -1
for s in range(32):
 r=R[s];f=C[s];d=[]
 for dr,df in((1,-1),(1,1),(-1,-1),(-1,1)):
  a,b=r+dr,f+df;m=SI(a,b);a+=dr;b+=df;l=SI(a,b)
  d.append((m,l))
  if m>=0 and l>=0:M[s][l]=m
 A.append(d)
 c=3 if 2<=r<=5 and 1<f<6 else 0
 e=-1 if f in(0,7) else 0
 k=2*(min(f,7-f)+min(r,7-r))-4
 PV[1][s]=AD[r]+c+e+(int("00603060"[f]) if r==0 else 0)
 PV[2][s]=k
 PV[3][s]=-(AD[7-r]+c+e+(int("06030600"[f]) if r==7 else 0))
 PV[4][s]=-k
DD={1:(0,1),2:range(4),3:(2,3),4:range(4)}
MV=(0,100,180,-100,-180)
def EV(b):
 s=0;m=0;n=0
 for i,p in enumerate(b):
  if p:
   s+=PV[p][i];n+=1;m+=MV[p]
 return s+m+m*(24-n)//96
def JP(b,s,sd,pa,ou):
 p=b[s];a=0
 for d in DD[p]:
  m,l=A[s][d]
  if m<0 or l<0 or b[l] or not b[m]:continue
  q=b[m]
  if (q<3)==(sd>0):continue
  a=1;b[s]=0;b[m]=0;b[l]=p
  if l>27 and p==1 or l<4 and p==3:
   b[l]=p+1;ou.append(pa+(l,));b[l]=p
  else:JP(b,l,sd,pa+(l,),ou)
  b[s]=p;b[m]=q;b[l]=0
 if not a and len(pa)>1:ou.append(pa)
def QM(b,sd):
 ou=[]
 for s in range(32):
  p=b[s]
  if p and (p<3)==(sd>0):
   for d in DD[p]:
    m,l=A[s][d]
    if m>=0 and not b[m]:ou.append((s,m))
 return ou
def GN(b,sd):
 ou=[]
 for s in range(32):
  p=b[s]
  if p and (p<3)==(sd>0):JP(b,s,sd,(s,),ou)
 return ou or QM(b,sd)
def AP(b,mv):
 p=b[mv[0]];b[mv[0]]=0;c=[]
 for a,z in zip(mv,mv[1:]):
  if abs(R[z]-R[a])==2:
   m=M[a][z];c.append((m,b[m]));b[m]=0
 e=mv[-1];o=p
 if e>27 and p==1 or e<4 and p==3:p+=1
 b[e]=p
 return c,o
def UN(b,mv,c,o):
 b[mv[-1]]=0;b[mv[0]]=o
 for m,q in c:b[m]=q
N=0;LM=1;TOT=0;TT={};t=0
def TM(mv,e):
 if e and e[3] in mv:mv.remove(e[3]);mv.insert(0,e[3])
def KY(b,sd):return bytes(b)+bytes([sd>0])
def SO(mv,sd):mv.sort(key=lambda m:(-len(m),-(R[m[-1]]*sd)))
def QS(b,sd,al,be,pl):
 global N
 N+=1
 if N>LM:raise KeyError
 st=sd*EV(b)
 if st>=be:return be
 if st>al:al=st
 mv=GN(b,sd)
 if not mv:return -99999+pl
 if abs(R[mv[0][1]]-R[mv[0][0]])<2:return al
 for m in mv:
  c,o=AP(b,m);sc=-QS(b,-sd,-be,-al,pl+1);UN(b,m,c,o)
  if sc>=be:return be
  if sc>al:al=sc
 return al
def SR(b,sd,d,al,be,pl):
 global N
 N+=1
 if N>LM:raise KeyError
 if d<=0:return QS(b,sd,al,be,pl)
 k=KY(b,sd)
 e=TT.get(k)
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1:al=max(al,e[1])
  else:be=min(be,e[1])
  if al>=be:return e[1]
 mv=GN(b,sd)
 if not mv:return -99999+pl
 SO(mv,sd)
 TM(mv,e)
 bs=-999999;bm=mv[0];a0=al
 for m in mv:
  c,o=AP(b,m);sc=-SR(b,-sd,d-1,-be,-al,pl+1);UN(b,m,c,o)
  if sc>bs:bs=sc;bm=m
  if sc>al:al=sc
  if al>=be:break
 if len(TT)>300000:TT.clear()
 TT[k]=(d,bs,0 if a0<bs<be else 1 if bs>=be else 2,bm)
 return bs
def TH(b,sd,rt,pl,mv):
 global N,LM,TOT
 L=1000*(5,20,50,150)[(rt>=700)+(rt>=1000)+(rt>=1250)]
 L//=4 if TOT>2e7 else 2 if TOT>1.4e7 else 1
 LM=L;N=0
 SO(mv,sd)
 e=TT.get(KY(b,sd))
 TM(mv,e)
 for d in range(1,15):
  try:
   bs=-999999;bt=mv[0]
   for m in mv:
    c,o=AP(b,m);sc=-SR(b,-sd,d-1,-999999,999999,1);UN(b,m,c,o)
    if sc>bs:bs=sc;bt=m
   mv.remove(bt);mv.insert(0,bt)
   if N>=LM:break
  except KeyError:break
 TOT+=N
 return mv
def PS(p,bo):
 try:return json.load(urllib.request.urlopen(E+p,json.dumps(bo).encode()))
 except Exception:return None
def BD(f):return bytearray(map(b".bBwW".index,f.encode()))
def MS(mv):return "".join(F[C[s]]+str(R[s]+1) for s in mv)
while True:
 g=PS("/game",{})
 if not g:
  if (t:=t+1)>9:sys.exit(1)
  time.sleep(1);continue
 if g.get("status")=="done":break
 while g.get("status")=="your_move":
  q=g["position"].split();b=BD(q[0]);sd=1-2*(q[1]=="w")
  mv=GN(b,sd);lg=g["legal_moves"]
  if set(map(MS,mv))!=set(lg):
   g=PS("/move",{"game":g["game"],"move":lg[0]}) or sys.exit(1);continue
  cs=TH(b,sd,g["opponent_rating"],g["plies"],mv) if len(mv)>1 else mv
  n=g["game"]
  for m in cs:
   g=PS("/move",{"game":n,"move":MS(m)})
   if g:break
  else:sys.exit(1)
