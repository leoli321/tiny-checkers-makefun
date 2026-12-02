import json,os,sys,urllib.request as U
E=os.environ.get('MAKEFUN_ENV_URL')or exit(1)
def P(p,b):
    try:return json.load(U.urlopen(U.Request(E+p,bytes(json.dumps(b)),'content-type:application/json')))
    except Exception:exit(0)
AB="abcdefgh"
ST=[-1]*128;JU=[-1]*128
for q in range(32):
    r=q>>2;f=(q&3)*2+(q>>2&1)
    for d in range(4):
        dr=1 if d<2 else-1;df=-1 if d%2<1 else 1
        if 0<=r+dr<8 and 0<=f+df<8:ST[q*4+d]=(r+dr)*4+((f+df)>>1)
        if 0<=r+2*dr<8 and 0<=f+2*df<8:JU[q*4+d]=(r+2*dr)*4+((f+2*df)>>1)
CR=[4026531840,15];MA=90000
MP=[0]*32;KP=[0]*32
for i in range(32):
    r=i>>2;f=(i&3)*2+i>>2&1
    a=[0,2,4,7,7,4,2,0][r]+3*(2<=r<6)*(2<=f<6)-(f in(0,7))
    if r in(0,7):a+=8 if f in(2,5)else 4*(f in(3,4))
    MP[i]=a;KP[i]=3*min(f,7-f,r,7-r)-6
def EV(b,w,k):
    s=0
    for i in range(32):
        if w>>i&1:s+=100+MP[31-i]+34*(k>>i&1)+3*KP[31-i]
        if b>>i&1:s-=100+MP[i]+34*(k>>i&1)+3*KP[i]
    return s
def GL(us,th,kk,stm):
    o=us|th;cw=CR[stm];caps=[]
    def rc(sq,tak,fi,la,path):
        o2=o&~tak;ad=0
        for d in range(fi,la+1):
            ld=JU[sq*4+d];md=ST[sq*4+d]
            if ld<0 or o2>>ld&1 or not(th&~tak)>>md&1:continue
            ad=1;t2=tak|1<<md;p2=path+[ld]
            if not cw>>ld&1:caps.append([sq and m,ld,1,t2,p2])
            else:rc(ld,t2,fi,la,p2)
        if not ad and tak:caps.append([path[0],sq,0,tak,path])
    for m in range(32):
        if not us>>m&1:continue
        fi,la=0,3
        for d in range(fi,la+1):
            ld=JU[m*4+d];md=ST[m*4+d]
            if ld<0 or o>>ld&1 or not th>>md&1:continue
            if not cw>>ld&1:caps.append([m,ld,1,1<<md,[m,ld]])
            else:rc(ld,1<<md,fi,la,[m,ld])
    if caps:return caps
    res=[]
    for m in range(32):
        if not us>>m&1:continue
        for d in((0,1,2,3)if kk>>m&1 else (stm*2,stm*2+1)):
            to=ST[m*4+d]
            if to>=0 and not o>>to&1:res.append([m,to,0,0,[m,to]])
    return res
def GN(b,w,k,stm):return GL(w,b,k,stm)if stm else GL(b,w,k,0)
def AP(b,w,kk,stm,m):
    fr,to,cr,tak=m[0],m[1],m[2],m[3];s=1<<fr
    if not stm:nb=b&~s|1<<to;nw=w&~tak
    else:nw=w&~s|1<<to;nb=b&~tak
    nk=kk&~tak
    if cr or kk>>fr&1:nk|=1<<to
    if kk>>fr&1:nk&=~s
    return nb,nw,nk,stm^1
N=[0];BU=[0];DD=[0]
def NX(b,w,k,stm,d,a,be):
    N[0]+=1
    if N[0]>BU[0]:DD[0]=1;return 0
    mv=GN(b,w,k,stm)
    if not mv:return-MA
    if d<=0:
        bv=EV(b,w,k)if stm else-EV(b,w,k)
        if not mv[0][3]:return bv
        best=bv
        for m in mv:
            sc=-NX(*AP(b,w,k,stm,m),0,-MA,MA)
            if DD[0]:return bv
            if sc>best:best=sc
        return best
    best=-MA
    for m in sorted(mv,key=lambda m:m[3].bit_count(),reverse=True):
        sc=-NX(*AP(b,w,k,stm,m),d-1,-be,-a)
        if DD[0]:return 0
        if sc>best:best=sc
        if sc>a:a=sc
        if a>=be:break
    return best
def RN(b,w,k,stm,dep,bud):
    BU[0]=bud;N[0]=0;DD[0]=0
    mv=sorted(GN(b,w,k,stm),key=lambda m:m[3].bit_count(),reverse=True)
    sc={}
    for d in range(1,dep+1):
        ok=1
        for m in mv:
            sc[tuple(m[4])]=-NX(*AP(b,w,k,stm,m),d-1,-MA,MA)
            if DD[0]:ok=0;break
        if ok:mv.sort(key=lambda m:-sc[tuple(m[4])])
        else:break
    return max(mv,key=lambda m:sc[tuple(m[4])])
def TX(p):return"".join(AB[(x&3)*2+(x>>2&1)]+str((x>>2)+1)for x in p)
def PS(pos):
    b=w=k=0;p=pos.split()
    for i,c in enumerate(p[0]):
        if c in'bB':b|=1<<i
        elif c in'wW':w|=1<<i
        elif c in'BW':k|=1<<i
    return b,w,k,p[1]=='w'
def CH(pos,legal,dep,bud):
    b,w,k,stm=PS(pos)
    if len(legal)<2:return legal[0]
    bm=RN(b,w,k,stm,dep,bud)or legal[0]
    t=TX(bm[4])
    return t if t in legal else legal[0]
def main():
    g=P('/game',{})
    while True:
        while g['status']=='your_move':
            lg=g['legal_moves']
            if lg:g=P('/move',{'game':g['game'],'move':CH(g['position'],lg,12,12000)})
            else:g=P('/resign',{'game':g['game']})
        if g['status']=='done':return
        g=P('/game',{})
if __name__=='__main__':main()
