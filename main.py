import json,os,urllib.request as u
U=os.environ["MAKEFUN_ENV_URL"]
T=[]
for i in range(32):
 r=i//4;f=(i%4)*2+(r&1);s=[];j=[]
 for dr,df in((-1,-1),(-1,1),(1,-1),(1,1)):
  a=r+dr;b=f+df;s.append(a*4+b//2 if 0<=a<8 and 0<=b<8 else -1);a+=dr;b+=df;j.append(a*4+b//2 if 0<=a<8 and 0<=b<8 else -1)
 T.append(tuple(zip(s,j)))
PM=tuple(4*(i//4)+[5,0,0,2,2,0,0,0][i//4] for i in range(32))
PK=tuple(3*(2<=i//4<=5 and 2<=(i%4)*2+(i//4&1)<=5) for i in range(32))
def N(i):r=i//4;return chr(97+(i%4)*2+(r&1))+str(r+1)
def G(bm,bk,wm,wk,sd):
 mm,kk,om,ok=(bm,bk,wm,wk)if sd==0 else(wm,wk,bm,bk);fw=(2-2*sd,3-2*sd)
 oc=bm|bk|wm|wk;out=[];st=[]
 def Jp(sq,k,oc,em,ek,pa,cm,ck,cv):
  a=False
  for d in((0,1,2,3) if k else fw):
   m,l=T[sq][d]
   if m>=0 and l>=0 and ((em|ek)>>m)&1 and not(oc>>l)&1:
    a=True;b=1<<m
    if(ek>>m)&1:cm2,ck2=cm,ck|b;cv2=cv+200
    else:cm2,ck2=cm|b,ck;cv2=cv+100
    if not k and l//4==7-7*sd:out.append((pa+(l,),cm2,ck2,cv2))
    else:Jp(l,k,oc,em&~b,ek&~b,pa+(l,),cm2,ck2,cv2)
  if not a and(cm|ck):out.append((pa,cm,ck,cv))
 pc=mm|kk
 while pc:
  b=pc&-pc;sq=b.bit_length()-1;pc^=b;k=(kk>>sq)&1
  Jp(sq,k,oc&~b,om,ok,(sq,),0,0,0)
  for d in((0,1,2,3) if k else fw):
   t=T[sq][d][0]
   if t>=0 and not(oc>>t)&1:st.append(((sq,t),0,0,0))
 if out:return out,True
 return st,False
def D(p,mv):
 b=list(p[:4]);sd=p[4];pa,cm,ck,_=mv;a=pa[0];t=pa[-1];i=sd*2;j=2-i
 if(b[i+1]>>a)&1:b[i+1]^=(1<<a)|(1<<t)
 elif t//4==7-7*sd:b[i]^=1<<a;b[i+1]|=1<<t
 else:b[i]^=(1<<a)|(1<<t)
 b[j]&=~cm;b[j+1]&=~ck
 return(b[0],b[1],b[2],b[3],1-sd)
def E(bm,bk,wm,wk,sd):
 m=0;p=0;n=0;x=bm|bk
 while x:b=x&-x;i=b.bit_length()-1;x^=b;n+=1;k=(bk>>i)&1;m+=100+80*k;p+=PK[i] if k else PM[i]
 x=wm|wk
 while x:b=x&-x;i=b.bit_length()-1;x^=b;n+=1;k=(wk>>i)&1;m-=100+80*k;p-=PK[i] if k else PM[31-i]
 s=m+p+m*(24-n)//96
 return s if sd==0 else -s
MA=100000;TT={};HI={};ND=[0];LM=[10000]
AB=Exception
def R(p,d,a,b,pl,q,rp,qd=12):
 ND[0]+=1
 if ND[0]>LM[0]:raise AB
 if q>=40 or rp+pl>=400:return 0
 bm,bk,wm,wk,sd=p
 k=(bm,bk,wm,wk,sd,q);e=TT.get(k);tm=None
 if e and e[0]>=d:
  v=e[2]
  if e[1]==0:return v
  if e[1]==1 and v>=b:return v
  if e[1]==2 and v<=a:return v
  tm=e[3]
 mv,cp=G(bm,bk,wm,wk,sd)
 if not mv:return -MA+pl
 if d<=0:
  if not cp:return E(bm,bk,wm,wk,sd)+len(mv)*3
  s=E(bm,bk,wm,wk,sd)
  if s>=b:return b
  if s>a:a=s
  if qd<=0:return a
  mv.sort(key=lambda m:m[3],reverse=True)
  for m in mv:
   np=D(p,m);nw,c2=G(np[0],np[1],np[2],np[3],np[4])
   if not nw:v=MA-pl-1
   elif not c2:v=-E(np[0],np[1],np[2],np[3],np[4])
   else:v=-R(np,0,-b,-a,pl+1,0,rp,qd-1)
   if v>a:a=v
   if a>=b:break
  return a
 H=HI.get
 mv.sort(key=lambda m:m[3]*64+H(m[0][0]*32+m[0][-1],0),reverse=True)
 try:j=mv.index(tm);mv[0],mv[j]=mv[j],mv[0]
 except ValueError:tm=None
 a0=a;be=-MA-1;bmv=mv[0]
 for m in mv:
  v=-R(D(p,m),d-1,-b,-a,pl+1,0 if m[1]|m[2] else q+1,rp)
  if v>be:be=v;bmv=m
  if v>a:a=v
  if a>=b:
   if not m[1]|m[2]:
    h=m[0][0]*32+m[0][-1];HI[h]=HI.get(h,0)+d*d
   break
 TT[k]=(d,2 if be<=a0 else 1 if be>=b else 0,be,bmv)
 return be
def B(p,q,rp):
 bm,bk,wm,wk,sd=p;mv,cp=G(bm,bk,wm,wk,sd)
 if not mv:return None
 if len(mv)==1:return mv[0]
 ND[0]=0;bmv=mv[0]
 mv.sort(key=lambda m:m[3],reverse=True)
 for d in range(1,10):
  try:
   al=-MA-1;bd=bmv
   for m in mv:
    v=-R(D(p,m),d-1,-MA-1,-al,1,0 if m[1]|m[2] else q+1,rp)
    if v>al:al=v;bd=m
   bmv=bd
  except AB:break
 return bmv
def P(t):
 f=t.split();b=[0,0,0,0]
 for i,c in enumerate(f[0]):
  if c in 'bBwW':b['bBwW'.index(c)]|=1<<i
 return *b,f[1]!='b',int(f[2])
def O(pt,bd):
 try:
  with u.urlopen(u.Request(U+pt,data=json.dumps(bd).encode(),headers={"content-type":"application/json"})) as s:return json.load(s)
 except Exception:return None
while True:
 g=O("/game",{})
 if not g or g.get("status")=="done":break
 while g.get("status")=="your_move":
  L=g["legal_moves"]
  try:bm,bk,wm,wk,sd,q=P(g["position"]);m=B((bm,bk,wm,wk,sd),q,g["plies"]);ms=''.join(N(i) for i in m[0])
  except Exception:ms=L[0]
  if ms not in L:ms=L[0]
  g=O("/move",{"game":g["game"],"move":ms})
  if not g:break
 if not g:break
