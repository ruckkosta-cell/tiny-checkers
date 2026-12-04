import json,os
from urllib.request import*
U=os.getenv("MAKEFUN_ENV_URL")
def P(p,b):
 with urlopen(Request(U+p,data=json.dumps(b).encode()))as x:return json.load(x)
ST=[];NM={}
for s in range(32):
 r,f=s//4,2*(s%4)+(s//4&1);NM["abcdefgh"[f]+str(r+1)]=s
 ST.append(tuple((r+dr)*4+(f+df-((r+dr)&1))//2 if 0<=f+df<8 and 0<=r+dr<8 else-1 for df,dr in((1,1),(-1,1),(1,-1),(-1,-1))))
ST+=[(-1,)*4]
JU=[tuple((ST[s][d],ST[ST[s][d]][d])for d in range(4))for s in range(32)]
FW=((0,1),(2,3))
PM=b"....,44,.22006822860022.,44,(((("
PK=b"(,,(,22,,26,,46,,64,,62,,22,(,,("
V,KV=[[[b+T[i]-40 for i in range(32)],[-(b+T[31-i]-40)for i in range(32)]]for b,T in((100,PM),(165,PK))]
def D(b,w,k,s,sd,o,cd,n):
 kg=(k>>s)&1;Km=KV[sd];gr=False
 for d in(range(4)if kg else FW[sd]):
  ov,la=JU[s][d]
  if la<0:continue
  if((w if sd==0 else b)>>ov)&1 and not(b|w)>>la&1:
   gr=True;d2=cd-(KV[sd^1][ov]if(k>>ov)&1 else V[sd^1][ov]);nk=k&~(1<<ov)&~(1<<s)
   nb,nw=(b&~(1<<s)|(1<<la),w&~(1<<ov))if sd==0 else(b&~(1<<ov),w&~(1<<s)|(1<<la))
   if not kg and la//4==(7 if sd==0 else 0):o.append((nb,nw,nk|(1<<la),d2+Km[la]))
   else:D(nb,nw,nk|(1<<la)if kg else nk,la,sd,o,d2,n+1)
 if not gr and n:o.append((b,w,k,cd+(Km[s]if kg else V[sd][s])))
def G(B,W,K,sd):
 own=B if sd==0 else W;o=[];Vl,Kl=V[sd],KV[sd];m=own
 while m:
  l=m&-m;s=l.bit_length()-1;m^=l;D(B,W,K,s,sd,o,-(Kl[s]if(K>>s)&1 else Vl[s]),0)
 if o:return o,True
 occ=B|W;m=own
 while m:
  l=m&-m;s=l.bit_length()-1;m^=l;kg=(K>>s)&1;bs=Kl[s]if kg else Vl[s]
  for d in(range(4)if kg else FW[sd]):
   t=ST[s][d]
   if t<0 or(occ>>t)&1:continue
   nk=K&~(1<<s)
   if kg or t//4==(7 if sd==0 else 0):nk|=1<<t
   nb,nw=(B&~(1<<s)|(1<<t),W)if sd==0 else(B,W&~(1<<s)|(1<<t))
   o.append((nb,nw,nk,(Kl[t]if nk>>t&1 else Vl[t])-bs))
 return o,False
TT={};nd=0
X=Exception
def R(B,W,K,S,sd,dp,al,be,pl,nc):
 global nd;nd+=1
 if nd>bg:raise X
 if nc>=40:return 0
 key=B|W<<32|K<<64|sd<<96;en=TT.get(key);tm=None
 if en:
  d0,v0,f0,tm=en
  if d0>=dp:
   if f0==0:return v0
   if f0==1:al=max(al,v0)
   else:be=min(be,v0)
   if al>=be:return v0
 ms,ic=G(B,W,K,sd)
 if not ms:return-100000+pl
 if dp<=0 and not ic:return S if sd==0 else-S
 def mk(mv):
  if mv[:3]==tm:return(2,0)
  return(1,abs(mv[3]))if ic else(0,mv[3])
 ms.sort(key=mk,reverse=True)
 bst,bp,a=-1e9,None,al
 for nb,nw,nk,dl in ms:
  v=-R(nb,nw,nk,S+dl,sd^1,dp-1,-be,-a,pl+1,0 if ic else nc+1)
  if v>bst:bst,bp=v,(nb,nw,nk)
  if bst>a:a=bst
  if a>=be:break
 fl=2 if bst<=al else(1 if bst>=be else 0)
 TT[key]=(dp,bst,fl,bp)
 return bst
def AP(B,W,K,mv):
 sq=[NM[mv[i:i+2]]for i in range(0,len(mv),2)]
 b,w,k=B,W,K;pc=1-(B>>sq[0]&1);kg=(K>>sq[0])&1;c=sq[0]
 for a,c in zip(sq,sq[1:]):
  if pc==0:b=b&~(1<<a)|(1<<c)
  else:w=w&~(1<<a)|(1<<c)
  if kg:k=k&~(1<<a)|(1<<c)
  if abs(c//4-a//4)==2:
   ov=dict((l,o)for o,l in JU[a]).get(c,-1)
   if ov>=0:b&=~(1<<ov);w&=~(1<<ov);k&=~(1<<ov)
 if not kg and c//4==(7 if pc==0 else 0):k|=1<<c
 return b,w,k
def H(pos,L):
 z,s2,n2=pos.split();B=W=K=0
 for i,ch in enumerate(z):
  if ch in"bB":B|=1<<i
  if ch in"wW":W|=1<<i
  if ch in"BW":K|=1<<i
 sd=0 if s2=="b"else 1;nc=int(n2)
 global nd,bg
 ms,ic=G(B,W,K,sd)
 tg=ms[0][:3]
 if len(ms)>1:
  S0=0
  for m,t in((B,0),(W,1)):
   while m:
    l=m&-m;i=l.bit_length()-1;m^=l;S0+=KV[t][i]if(K>>i)&1 else V[t][i]
  bg=10500*(3 if(B|W).bit_count()<=6 else 2 if(B|W).bit_count()<=10 else 1);nd=0;dp=1
  while dp<=60:
   try:
    sc=[];al=-1e9
    for mv in ms:
     nb,nw,nk,dl=mv
     v=-R(nb,nw,nk,S0+dl,sd^1,dp-1,-10**9,-al,1,nc+1 if(B|W)==(nb|nw)else 0)
     sc.append((v,mv));al=max(al,v)
    sc.sort(key=lambda t:-t[0]);tg=sc[0][1][:3];ms=[m for _,m in sc]
   except X:break
   dp+=1
 for m in L:
  if AP(B,W,K,m)==tg:return m
 return L[0]
while True:
 g=P("/game",{})
 while g["status"]=="your_move":
  lg=g["legal_moves"]
  g=P("/move",{"game":g["game"],"move":lg[0]if len(lg)==1 else H(g["position"],lg)})
 if g["status"]=="done":break
