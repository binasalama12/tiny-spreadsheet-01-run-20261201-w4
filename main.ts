// w4 tiny-spreadsheet evaluator.
import * as fs from "node:fs";
const E=s=>({err:s});
const[D0,VA,RF,NM,NA,NU,CI]=["#DIV/0!","#VALUE!","#REF!","#NAME?","#N/A","#NUM!","#CIRC!"].map(E);
const isE=v=>v!==null&&typeof v=="object";const isN=v=>typeof v=="number",isS=v=>typeof v=="string",isB=v=>typeof v=="boolean";
const NR=/^\s*([+-]?(?:\d+\.?\d*|\.\d+)(?:[eE][+-]?\d+)?)\s*(%?)\s*$/;
const tn=v=>isN(v)?v:isB(v)?v?1:0:v===null?0:isE(v)?v:(m=>m?+m[1]/(m[2]?100:1):VA)(NR.exec(v));
const tx=v=>isS(v)?v:v===null?"":isB(v)?v?"TRUE":"FALSE":isE(v)?v:String(Number(v.toPrecision(15)));
const tb=v=>isB(v)?v:isE(v)?v:v===null?false:isN(v)?v!==0:({true:true,false:false})[v.toLowerCase()]??VA;
const RK={number:0,string:1,boolean:2};
function cmp(a,b){
if(a===null)a=b===null?0:isN(b)?0:isS(b)?"":false;
if(b===null)b=isN(a)?0:isS(a)?"":false;
const x=RK[typeof a],y=RK[typeof b];
if(x!=y)return x<y?-1:1;
if(x==0)return a<b?-1:a>b?1:0;
if(x==1)return(a=a.toLowerCase())<(b=b.toLowerCase())?-1:a>b?1:0;
return a==b?0:a?1:-1;
}
const TRE=/\s*(?:(\d+(?:\.\d+)?)|"((?:[^"]|"")*)"|\$?([A-Za-z])\$?(\d+)(?::\$?([A-Za-z])\$?(\d+))?|([A-Za-z]+)|(<>|<=|>=|[-+*/^&=<>%(),:]))/gy;
const CL=s=>s.toUpperCase().charCodeAt(0)-64;
const PR={"=":1,"<>":1,"<":1,">":1,"<=":1,">=":1,"&":2,"+":3,"-":3,"*":4,"/":4,"^":5};
const CM={"=":c=>c==0,"<>":c=>c!=0,"<":c=>c<0,">":c=>c>0,"<=":c=>c<=0,">=":c=>c>=0};
const unT=(n,f)=>()=>{const v=n();if(isE(v))return v;const x=tn(v);return isE(x)?x:f(x);};
function bin2(o,l,r){
l=l();r=r();
if(isE(l))return l;if(isE(r))return r;
if(o=="&")return tx(l)+tx(r);
if(CM[o])return CM[o](cmp(l,r));
const a=tn(l),b=tn(r);
if(isE(a))return a;if(isE(b))return b;
let z;
if(o=="+")z=a+b;else if(o=="-")z=a-b;else if(o=="*")z=a*b;else if(o=="/"){if(b==0)return D0;z=a/b;}
else{if(a==0&&b==0)return NU;if(a==0&&b<0)return D0;z=Math.pow(a,b);if(z!==z)return NU;}
return isFinite(z)?z:NU;}
function ps(s){
const T=[...s.matchAll(TRE)];let p=0;const op=()=>T[p]?.[8]??null;
function ex(mn){
let l=un();for(;;){const o=op(),pv=PR[o];if(!pv||pv<mn)break;p++;const ll=l,r=ex(pv+1);l=()=>bin2(o,ll,r);}
return l;
}
function un(){
const o=op();if(o=="-"||o=="+"){p++;const n=un();return o=="-"?unT(n,x=>x==0?0:-x):n;}
let n=pr();while(op()=="%"){p++;n=unT(n,x=>x/100);}
return n;
}
function pr(){
const t=T[p++];if(t[1]!==undefined){const v=+t[1];return()=>v;}
if(t[2]!==undefined){const v=t[2].replaceAll('""','"');return()=>v;}
if(t[3]!==undefined){
const a=CL(t[3]),b=+t[4];
if(t[5]===undefined){const f=()=>cv(a,b);f.r=[a,b,a,b];return f;}
const c=CL(t[5]),d=+t[6];const f=()=>VA;f.r=[a<c?a:c,b<d?b:d,a>c?a:c,b>d?b:d];return f;
}
if(t[7]!==undefined){
const w=t[7].toUpperCase();
if(op()=="("){p++;const a=[];if(op()!=")"){a.push(ex(1));while(op()==","){p++;a.push(ex(1));}}p++;return()=>call(w,a);}
return w=="TRUE"?()=>true:w=="FALSE"?()=>false:()=>NM;
}
const e=ex(1);p++;return e;
}
return ex(1);}
let AS,MM,SK;function cv(c,r){
const k=c*1000+r;
if(MM.has(k))return MM.get(k);if(!AS.has(k))return null;
const i=SK.indexOf(k);if(i>=0){for(let j=i;j<SK.length;j++)MM.set(SK[j],CI);return CI;}
SK.push(k);
let v=AS.get(k)();SK.pop();
if(MM.has(k))v=CI;
if(v===null)v=0;MM.set(k,v);return v;}
const gv=a=>{
if(!a.r)return a();
const[c1,r1,c2,r2]=a.r,o=[];
for(let r=r1;r<=r2;r++)for(let c=c1;c<=c2;c++)o.push(cv(c,r));
return o;};function lk(V,v,t){
let f=-1;
for(let i=0;i<V.length;i++){
const x=V[i];
if(x===null||isE(x)||typeof x!=typeof v)continue;
const c=cmp(x,v);
if(t==0&&c==0)return i;
if(t==1){if(c<=0)f=i;else break;}
if(t==-1){if(c>=0)f=i;else break;}
}
return f;}
function agg(nm,A){
let s=0,c=0,lo=1/0,hi=-1/0;const tk=x=>{s+=x;c++;if(x<lo)lo=x;if(x>hi)hi=x;};
for(const a of A){
const v=gv(a);
if(Array.isArray(v)){for(const x of v){if(isE(x))return x;if(isN(x))tk(x);}}
else{if(isE(v))return v;const x=tn(v);if(isE(x))return x;tk(x);}
}
if(nm=="SUM")return isFinite(s)?s:NU;
if(nm=="AVERAGE")return c?(isFinite(s/c)?s/c:NU):D0;
return nm=="MIN"?(c?lo:0):(c?hi:0);}
const TI=a=>{const x=tn(a());return isE(x)?x:Math.trunc(x);};function look(nm,A){
const L=A.length;
if(nm=="INDEX"){
const q=A[0].r;if(!q)return VA;
const a1=TI(A[1]);if(isE(a1))return a1;
const w=q[2]-q[0]+1,h=q[3]-q[1]+1,sw=L==2&&h==1&&w>1,row=sw?1:a1,col=sw?a1:L==2?1:TI(A[2]);
if(isE(col))return col;
if(row<1||col<1)return VA;if(row>h||col>w)return RF;
return cv(q[0]+col-1,q[1]+row-1);
}
const v=A[0]();
if(isE(v))return v;if(v===null)return NA;
const q=A[1].r;if(!q)return VA;
const w=q[2]-q[0]+1;
if(nm=="MATCH"){
let t=1;
if(L==3){const x=TI(A[2]);if(isE(x))return x;t=x>0?1:x<0?-1:0;}
const vs=gv(A[1]);if(vs.length/w>1&&w>1)return NA;
const i=lk(vs,v,t);return i<0?NA:i+1;
}
const col=TI(A[2]);if(isE(col))return col;const ap=L==4?tb(A[3]()):true;if(isE(ap))return ap;
if(col<1)return VA;if(col>w)return RF;
const fc=[];for(let r=q[1];r<=q[3];r++)fc.push(cv(q[0],r));
const i=lk(fc,v,ap?1:0);return i<0?NA:cv(q[0]+col-1,q[1]+i);}
function call(nm,A){
const L=A.length;
switch(nm){
case"SUM":case"AVERAGE":case"MIN":case"MAX":return agg(nm,A);
case"COUNT":{let n=0;for(const a of A){const v=gv(a);if(Array.isArray(v)){for(const x of v)if(isN(x))n++;}else if(!isE(v)){if(isN(v)||isB(v))n++;else if(isS(v)&&!isE(tn(v)))n++;}}return n;}
case"CONCAT":{let o="";for(const a of A){const v=gv(a);if(Array.isArray(v)){for(const x of v){if(isE(x))return x;o+=tx(x);}}else{if(isE(v))return v;o+=tx(v);}}return o;}
case"IF":{const c=tb(A[0]());if(isE(c))return c;return c?A[1]():L==3?A[2]():false;}
case"VLOOKUP":case"MATCH":case"INDEX":return look(nm,A);
case"LEFT":case"RIGHT":case"LEN":{
const s=tx(A[0]());if(isE(s))return s;
if(nm=="LEN")return s.length;
const n=L==2?TI(A[1]):1;if(isE(n))return n;
if(n<0)return VA;return nm=="LEFT"?s.slice(0,n):n==0?"":s.slice(-n);
}
case"DATE":{const p=A.map(a=>TI(a));for(const x of p)if(isE(x))return x;if(p[0]<1900||p[0]>9999)return NU;const s=Date.UTC(p[0],p[1]-1,p[2])/864e5+25569;return s<61||s>2958465?NU:s;}
case"YEAR":case"MONTH":case"DAY":{const x=tn(A[0]());if(isE(x))return x;const s=Math.floor(x);if(s<61||s>2958465)return NU;const d=new Date((s-25569)*864e5);return nm=="YEAR"?d.getUTCFullYear():nm=="MONTH"?d.getUTCMonth()+1:d.getUTCDate();}
default:return NM;
}
}
const{readdirSync,readFileSync,mkdirSync,writeFileSync}=fs;
const ID=process.env.MAKEFUN_INPUT_DIR||"/input",OD=process.env.MAKEFUN_OUTPUT_DIR||"/output";for(const id of readdirSync(ID)){
AS=new Map();MM=new Map();SK=[];const o=[];
for(const ln of readFileSync(ID+"/"+id+"/workbook.txt","utf8").split("\n")){
if(!ln)continue;const[rf,ct]=ln.split("\t"),c=CL(rf),r=+rf.slice(1),k=c*1000+r;
if(ct[0]=="="){AS.set(k,ps(ct.slice(1)));o.push([rf,c,r]);}
else MM.set(k,ct[0]=="'"?ct.slice(1):ct=="TRUE"?true:ct=="FALSE"?false:/^-?\d+(\.\d+)?$/.test(ct)?+ct:ct);
}
const ls=o.map(([rf,c,r])=>{const v=cv(c,r);return rf+"\t"+(isE(v)?v.err:isB(v)?v?"TRUE":"FALSE":isS(v)?JSON.stringify(v):String(v));});
mkdirSync(OD+"/"+id,{recursive:true});writeFileSync(OD+"/"+id+"/values.txt",ls.join("\n")+"\n");
}
