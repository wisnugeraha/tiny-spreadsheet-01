import*as fs from'node:fs';
const e=process.env,I=e.MAKEFUN_INPUT_DIR??'/input',O=e.MAKEFUN_OUTPUT_DIR??'/output';
const[V,A,R,N,Q,M,K]='#VALUE!|#N/A|#REF!|#NUM!|#DIV/0!|#NAME?|#CIRC!'.split('|').map(e=>({e}));
const isE=v=>v&&v.e,EP=-22091616e5,H=Math;
const at=s=>{s=s.replace(/\$/g,'');return[s.charCodeAt(0)-64,+s.slice(1)]};
const RX=/\s*(?:([\d.]+)|("(?:[^"]|"")*")|(\$?[A-Z]\$?\d{1,3})(?![\w.(])|([\w.]+)|(<>|<=|>=|[-+*/^&=<>%(),:]))/g;
const parse=src=>{const ts=[...src.matchAll(RX)].map(m=>[m.findIndex((v,i)=>i&&v),m.find((v,i)=>i&&v)]);let i=0;
const op=v=>ts[i]?.[1]==v&&(i++,1);
const bin=(nx,ops)=>()=>{let a=nx();while(ops.includes(ts[i]?.[1]))a=['b',ts[i++][1],a,nx()];return a};
const prim=()=>{const t=ts[i++]||[0,0];
if(t[0]<3)return['l',t[0]==1?+t[1]:t[1].slice(1,-1).replace(/""/g,'"')];
if(t[0]==3){const p=at(t[1]);if(!op(':'))return['r',...p];const q=at(ts[i++][1]);return['g',H.min(p[0],q[0]),H.min(p[1],q[1]),H.max(p[0],q[0]),H.max(p[1],q[1])]}
if(t[0]==4){const w=t[1];if(op('(')){const a=[];if(!op(')')){do a.push(cmp());while(op(','));op(')')}return['f',w,a]}return w=='TRUE'||w=='FALSE'?['l',w=='TRUE']:['m',w]}
if(t[1]=='('){const e=cmp();return i++,e}throw 0};
const pc=()=>{let a=op('-')?['u',pc()]:op('+')?pc():prim();for(;op('%');)a=['p',a];return a};
const cmp=bin(bin(bin(bin(bin(pc,'^'),'*/'),'+-'),'&'),'<><=>=');
return cmp()};
const wb=text=>{const cells={},ord=[];
for(const line of text.split('\n').filter(Boolean)){const[ref,s]=line.split('\t'),[c,r]=at(ref),x={c,r,ref};
if(s[0]=='='){x.a=parse(s.slice(1));ord.push(x)}else x.v=s[0]=="'"?s.slice(1):s=='TRUE'||s=='FALSE'?s=='TRUE':/^-?[\d.]+$/.test(s)?+s:s;
cells[r*32+c]=x}
for(const f of ord){const out=new Set();
const walk=n=>{if(n[0]=='r'){const g=cells[n[2]*32+n[1]];if(g?.a)out.add(g)}
else if(n[0]=='g'){for(const g of ord)if(g.c>=n[1]&&g.c<=n[3]&&g.r>=n[2]&&g.r<=n[4])out.add(g)}
else n.forEach(w=>Array.isArray(w)&&walk(w))};
walk(f.a);f.d=[...out]}
const circ=new Set();
for(const f of ord){const seen=new Set();const dfs=w=>w===f||!seen.has(w)&&seen.add(w)&&w.d.some(dfs);if(f.d.some(dfs))circ.add(f)}
const get=(c,r)=>{const x=cells[r*32+c];if(!x)return null;if(circ.has(x))return K;if(x.a)x.v??=ev(x.a)??0;return x.v};
const NR=/^\s*([+-]?(?:\d+\.?\d*|\.\d+)(?:[eE][+-]?\d+)?)\s*(%?)\s*$/;
const tn=v=>typeof v=='number'?v:v==null?0:isE(v)?v:typeof v=='boolean'?v?1:0:(m=>m?m[2]?+m[1]/100:+m[1]:V)(NR.exec(v));
const tx=v=>typeof v=='string'?v:v==null?'':isE(v)?v:v===true?'TRUE':v===false?'FALSE':''+ +v.toPrecision(15);
const tb=v=>typeof v=='boolean'?v:isE(v)?v:v==null?false:typeof v=='number'?v!=0:({TRUE:true,FALSE:false}[v.toUpperCase()]??V);
const rk=v=>({number:0,string:1}[typeof v]??2);
const nz=(v,o)=>v==null?({number:0,string:''}[typeof o]??false):v;
const cm=(a,b)=>{a=nz(a,b);b=nz(b,a);const x=rk(a),y=rk(b);if(x!=y)return x<y?-1:1;if(x==1)return(a=a.toLowerCase())<(b=b.toLowerCase())?-1:a>b?1:0;return a<b?-1:a>b?1:0};
const fin=x=>isFinite(x)?x:N;
const wh=v=>isE(v)?v:H.trunc(v);
const wi=a=>wh(tn(ev(a)));
const C=(f,l,h)=>a=>a.length>=l&&a.length<=h?f(a):V;
const ev=n=>{const k=n[0];
if(k=='r')return get(n[1],n[2]);
const v={l:n[1],g:V,m:M}[k];if(v!=null)return v;
if(k=='u'){const x=tn(ev(n[1]));return isE(x)?x:-x||0}
if(k=='p'){const x=tn(ev(n[1]));return isE(x)?x:x/100}
if(k=='f')return(FN[n[1]]||(()=>M))(n[2]);
const o=n[1],a=ev(n[2]),b=ev(n[3]);
if(o=='&'){const s=tx(a),t=tx(b);return isE(s)?s:isE(t)?t:s+t}
if(isE(a))return a;if(isE(b))return b;
if('<><=>='.includes(o)){const c=cm(a,b);return{'=':c==0,'<>':c!=0,'<':c<0,'>':c>0,'<=':c<=0,'>=':c>=0}[o]}
const x=tn(a),y=tn(b);
if(isE(x))return x;if(isE(y))return y;
if(o=='/')return y?fin(x/y):Q;
if(o!='^')return fin({'+':x+y,'-':x-y,'*':x*y}[o]);
if(x==0&&y==0)return N;if(x==0&&y<0)return Q;const p=H.pow(x,y);return isNaN(p)?N:fin(p)};
const rc=n=>n[0]=='g'?n:n[0]=='r'?[0,n[1],n[2],n[1],n[2]]:null;
const cellsOf=q=>{const o=[];for(let r=q[2];r<=q[4];r++)for(let c=q[1];c<=q[3];c++)o.push(get(c,r));return o};
const lk=(v,l,t)=>{let f=-1;for(let k=0;k<l.length;k++){const x=l[k];if(x==null||isE(x)||rk(x)!=rk(v))continue;const o=cm(x,v);if(!t){if(!o)return k}else if(o*t<=0)f=k;else break}return f};
const nums=a=>{const o=[];for(const n of a){const q=rc(n);if(q){for(const v of cellsOf(q)){if(isE(v))return v;if(typeof v=='number')o.push(v)}}else{const v=tn(ev(n));if(isE(v))return v;o.push(v)}}return o};
const S=f=>a=>{const x=nums(a);return isE(x)?x:f(x)};
const sm=x=>x.reduce((s,v)=>s+v,0);
const side=(a,l)=>{const t=tx(ev(a[0]));if(isE(t))return t;const n=a.length==2?wi(a[1]):1;if(isE(n))return n;if(n<0)return V;return l?t.slice(0,n):t.slice(-n||1/0)};
const part=(a,k)=>{let n=tn(ev(a[0]));if(isE(n))return n;n=H.floor(n);if(n<61||n>2958465)return N;return new Date(EP+n*864e5).toJSON().slice(0,10).split('-').map(Number)[k]};
const gv=a=>(v=>v==null?A:v)(ev(a[0]));
const FN={__proto__:null,
SUM:S(x=>fin(sm(x))),
AVERAGE:S(x=>x.length?fin(sm(x)/x.length):Q),
MIN:S(x=>x.length?H.min(...x):0),
MAX:S(x=>x.length?H.max(...x):0),
COUNT:a=>{let n=0;for(const x of a){const q=rc(x);if(q)for(const v of cellsOf(q))n+=typeof v=='number';else{const v=ev(x);n+=v!=null&&!isE(tn(v))}}return n},
IF:C(a=>{const c=tb(ev(a[0]));if(isE(c))return c;return c?ev(a[1]):a.length==3?ev(a[2]):false},2,3),
VLOOKUP:C(a=>{const v=gv(a);if(isE(v))return v;const q=rc(a[1]);if(!q)return V;const c=wi(a[2]);if(isE(c))return c;const ap=tb(a.length==4?ev(a[3]):true);if(isE(ap))return ap;const k=lk(v,cellsOf([0,q[1],q[2],q[1],q[4]]),ap?1:0);return c<1?V:c>q[3]-q[1]+1?R:k<0?A:get(q[1]+c-1,q[2]+k)},3,4),
INDEX:C(a=>{const q=rc(a[0]);if(!q)return V;let r=wi(a[1]);if(isE(r))return r;let c=a.length==3?wi(a[2]):1;if(isE(c))return c;if(a.length<3&&q[2]==q[4]&&q[3]>q[1]){c=r;r=1}return r<1||c<1?V:r>q[4]-q[2]+1||c>q[3]-q[1]+1?R:get(q[1]+c-1,q[2]+r-1)},2,3),
MATCH:C(a=>{const v=gv(a);if(isE(v))return v;const q=rc(a[1]);if(!q)return V;let t=1;if(a.length==3){t=wi(a[2]);if(isE(t))return t;t=H.sign(t)}if(q[2]!=q[4]&&q[1]!=q[3])return A;const k=lk(v,cellsOf(q),t);return k<0?A:k+1},2,3),
CONCAT:a=>{let s='';for(const x of a){const q=rc(x);for(const v of q?cellsOf(q):[ev(x)]){const t=tx(v);if(isE(t))return t;s+=t}}return s},
LEFT:C(a=>side(a,1),1,2),
RIGHT:C(a=>side(a,0),1,2),
LEN:C(a=>{const t=tx(ev(a[0]));return isE(t)?t:t.length},1,1),
DATE:C(a=>{const p=a.map(wi),w=p.find(isE);if(w)return w;const[y,m,d]=p;if(y<1900||y>9999)return N;const s=(Date.UTC(y,m-1,d)-EP)/864e5;return s<61||s>2958465||s!=s?N:s},3,3),
YEAR:C(a=>part(a,0),1,1),
MONTH:C(a=>part(a,1),1,1),
DAY:C(a=>part(a,2),1,1)};
const fmt=v=>isE(v)?v.e:v===true?'TRUE':v===false?'FALSE':typeof v=='string'?JSON.stringify(v):''+(v||0);
return ord.map(x=>x.ref+'\t'+fmt(get(x.c,x.r))+'\n').join('')}
for(const id of fs.readdirSync(I)){fs.mkdirSync(O+'/'+id,{recursive:true});fs.writeFileSync(O+'/'+id+'/values.txt',wb(fs.readFileSync(I+'/'+id+'/workbook.txt','utf8')))}
