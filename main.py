import json,os,urllib.request as U
E=os.environ["MAKEFUN_ENV_URL"];D=0x551555455551555455
A=[0,3,6,11,18,30,52,0];PB=[0]*72;PW=[0]*72;PK=[0]*72
for i in range(72):
 r,f=i//9,i%9;c=3-abs(2*f-7)//2;PB[i]=100+A[r]+c+(7 if r==0 else 0);PW[i]=100+A[7-r]+c+(7 if r==7 else 0);PK[i]=223-abs(2*r-7)//2+c
def gen(B,W,K,t):
 o,e=(B,W)if t==0 else(W,B);x=D&~(B|W);n=o&~K;k=o&K;u=[];s=0;sp=((n,8),(n,10))if t==0 else((n,-8),(n,-10))
 if k:sp+=((k,8),(k,10),(k,-8),(k,-10))
 sh=lambda p,d:p<<d if d>0 else p>>-d
 for p,d in sp:a=sh(p,d)&e;l=sh(a,d)&x;s|=l>>2*d if d>0 else l<<-2*d
 if s:
  dr=(8,10)if t==0 else(-8,-10)
  def cap(p,e,x,c,kg,rt):
   z=0
   for d in((8,10,-8,-10)if kg else dr):
    md=p+d;ld=p+2*d
    if 0<=ld<72:
     mb=1<<md;lb=1<<ld
     if e&mb and x&lb:
      z=1
      if not kg and(ld>62 if t==0 else ld<9):u.append(rt|ld<<7|(c|mb)<<14)
      else:cap(ld,e^mb,(x|(1<<p)|mb)&~lb,c|mb,kg,rt)
   if c and not z:u.append(rt|p<<7|c<<14)
  y=s&o
  while y:b=y&-y;p=b.bit_length()-1;y^=b;cap(p,e,x,0,b&K,p)
  return u
 for p,d in sp:
  z=sh(p,d)&x
  while z:b=z&-z;to=b.bit_length()-1;z^=b;u.append((to-d)|to<<7)
 return u
TT={};KL=[0]*99;ND=[0];LM=[0];RP=set();SP=[0];GN=[1]
def sr(B,W,K,t,nc,S,dp,al,be,py):
 ND[0]+=1
 if ND[0]>LM[0]:1/0
 if nc>=40:return 0
 ky=(B|t<<1,W,K);en=TT.get(ky);tm=en[3]if en else 0
 if en and py and dp>0 and en[0]>=dp:
  if en[1]==0:return en[2]
  if en[1]<0:be=min(be,en[2])
  else:al=max(al,en[2])
  if al>=be:return en[2]
 M=gen(B,W,K,t)
 if not M:return-100000+py
 cp=M[0]>>14>0
 if dp<=0 and not cp:
  v=S+(3*len(M)if t==0 else-3*len(M));return v if t==0 else-v
 if dp<=3 and py and not cp and(S if t==0 else-S)-90*dp>=be:return(S if t==0 else-S)-90*dp
 if len(M)>1:kl=KL[py];M.sort(key=lambda m:(m!=tm,-(m>>14).bit_count(),m!=kl))
 bs=-10**9;bm=M[0];a0=al
 for i,m in enumerate(M):
  f=m&127;to=m>>7&127;c=m>>14;fb=1<<f;tb=1<<to;kg=K&fb;cr=not kg and(to>62 if t==0 else to<9);K2=((K^fb^tb)if kg else(K|tb)if cr else K)&~c;q=PK if kg else(PB if t==0 else PW);d=(PK[to]if cr else q[to])-q[f];cc=c
  while cc:cb=cc&-cc;ci=cb.bit_length()-1;cc^=cb;d+=PK[ci]if K&cb else(PW[ci]if t==0 else PB[ci])
  S2=S+d if t==0 else S-d;B2,W2=(B^fb^tb,W&~c)if t==0 else(B&~c,W^fb^tb)
  if py>3 and not c and(B2|(t^1)<<1,W2,K2)in RP:v=0
  elif i==0:v=-sr(B2,W2,K2,t^1,0 if c else nc+1,S2,dp-1,-be,-al,py+1)
  else:
   r=1 if dp>=3 and i>=3 and not c else 0;v=-sr(B2,W2,K2,t^1,0 if c else nc+1,S2,dp-1-r,-al-1,-al,py+1)
   if v>al and(r or v<be):v=-sr(B2,W2,K2,t^1,0 if c else nc+1,S2,dp-1,-be,-al,py+1)
  if v>bs:bs,bm=v,m
  if v>al:al=v
  if al>=be:
   if not c:KL[py]=m
   break
 TT[ky]=(dp,0 if a0<bs<be else(-1 if bs<=a0 else 1),bs,bm);return bs
def pt(m,K,t):
 f,to,c=m&127,m>>7&127,m>>14
 if not c:return[f,to]
 dr=(8,10,-8,-10)if K>>f&1 else((8,10)if t==0 else(-8,-10));r=[]
 def dfs(p,c,ac):
  if p==to and not c:r.extend(ac);return 1
  for d in dr:
   md=p+d
   if 0<=md<72 and c>>md&1 and dfs(p+2*d,c^(1<<md),ac+[p+2*d]):return 1
  return 0
 dfs(f,c,[f]);return r
def ch(pos,legal,rt):
 B=W=K=S=0;ps=pos.split()
 for i,cc in enumerate(ps[0]):
  r=i//4;sq=r*9+(i%4)*2+r%2;b=1<<sq
  if cc in'bB':B|=b;S+=PK[sq]if cc=='B'else PB[sq]
  if cc in'wW':W|=b;S-=PK[sq]if cc=='W'else PW[sq]
  if cc.isupper():K|=b
 t=0 if ps[1]=='b'else 1;nc=int(ps[2]);RP.add((B|t<<1,W,K));M=gen(B,W,K,t);nm={m:''.join('abcdefgh'[p%9]+str(p//9+1)for p in pt(m,K,t))for m in M};M=[m for m in M if nm[m]in legal]or M
 if len(M)==1:return nm[M[0]]
 LM[0]=max(3000,min(45000,int((11000000-SP[0])//((25-GN[0])*30)*(0.5+rt/2000)*(1.5 if(B|W).bit_count()<=8 else 1))));ND[0]=0;bs=M[0]
 for dp in range(1,42):
  try:vl=sr(B,W,K,t,nc,S,dp,-10**9,10**9,0);bs=TT[(B|t<<1,W,K)][3]
  except Exception:break
  if abs(vl)>90000:break
 SP[0]+=ND[0];return nm[bs]
ps=lambda p,b:json.load(U.urlopen(U.Request(E+p,data=json.dumps(b).encode(),headers={'content-type':'application/json'})))
while True:
 g=ps('/game',{});RP=set()
 if g['status']=='done':break
 while g['status']=='your_move':GN[0]=g['game'];g=ps('/move',{'game':g['game'],'move':ch(g['position'],set(g['legal_moves']),g['opponent_rating'])})
