const {readFileSync:read,readdirSync:ls,mkdirSync:mkdir,writeFileSync:write}=require('fs')
const errors='#VALUE! #DIV/0! #N/A #REF! #NUM! #NAME? #CIRC!'.split(' ')
const fail=(e=1)=>{throw e}
const type=x=>(typeof x)[0],bool=x=>x?'TRUE':'FALSE'
function num(x){
 if(type(x)!='s')return +x
 const m=x.match(/^\s*([+-]?(?:\d+\.?\d*|\.\d+)(?:e[+-]?\d+)?)\s*(%?)\s*$/i)
 return m?+m[1]/(m[2]?100:1):fail()
}
const text=x=>x===null?'':type(x)=='b'?bool(x):type(x)=='n'?String(+x.toPrecision(15)):x
const truth=x=>type(x)!='s'?!!x:/^true$/i.test(x)||!/^false$/i.test(x)&&fail()
const int=x=>Math.trunc(num(x)),fin=x=>isFinite(x)?x:fail(5)
const zero=x=>type(x)=='s'?'':type(x)=='b'?false:0
function compare(x,y){
 x??=zero(y);y??=zero(x)
 const t=type(x),u=type(y)
 if(t!=u)return 'nsb'.indexOf(t)-'nsb'.indexOf(u)
 if(t=='s'){x=x.toLowerCase();y=y.toLowerCase()}
 return +(x>y)-(x<y)
}
const ops='= <> < > <= >= & + - * / ^ %'.split(' '),levels=[1,1,1,1,1,1,2,3,3,4,4,5,6]
function binary(k,a,b){
 const x=a()
 if(k==6)return text(x)+text(b())
 if(k<6){
  const c=compare(x,b())
  return [!c,!!c,c<0,c>0,c<=0,c>=0][k]
 }
 const n=num(x),m=num(b())
 if(k==10&&!m||k==11&&!n&&m<0)fail(2)
 if(k==11&&!n&&!m)fail(5)
 return fin(k==7?n+m:k==8?n-m:k==9?n*m:k==10?n/m:n**m)
}
function* cells([p,w,h]){
 for(let i=0;i<w*h;i++)yield p+(i/w|0)*32+i%w
}
const addr=s=>32*s.slice(1)+s.charCodeAt(0)-65
function bounds(s){
 const [a,b=a]=s.replaceAll('$','').split(':').map(addr)
 return [(Math.min(a>>5,b>>5)<<5)+Math.min(a%32,b%32),Math.abs(a%32-b%32)+1,Math.abs((a>>5)-(b>>5))+1]
}
const names='SUM AVERAGE MIN MAX COUNT CONCAT IF INDEX MATCH VLOOKUP LEFT RIGHT LEN DATE YEAR MONTH DAY'.split(' ')
const arity='23 23 23 34 12 12 11 33 11 11 11'.split(' ')
function solve(input){
 const values=[],code=[],deps=[],errorsAt=[],answers=[]
 function get(i){
  if(errorsAt[i])fail(errorsAt[i])
  if(code[i]){
   const f=code[i];code[i]=0
   try{values[i]=f()??0}catch(e){errorsAt[i]=e;throw e}
  }
  return values[i]??null
 }
 const rect=f=>f.r||fail()
 function call(k,a){
  const n=a.length,l=arity[k-6]
  if(k<0)fail(6)
  if(l&&(n<l[0]||n>l[1]))fail()
  if(k<6){
   let s=0,c=0,m,t=''
   for(const f of a)for(const i of f.r?cells(f.r):[-1]){
    try{
     const x=i<0?f():get(i)
     if(k==5)t+=text(x)
     else if(i<0?k!=4||x!==null:type(x)=='n'){
      const y=num(x);s+=y
      if(!c||k==2&&y<m||k==3&&y>m)m=y
      c++
     }
    }catch(e){if(k!=4)throw e}
   }
   return k==5?t:k==4?c:k==0?fin(s):k==1?c?fin(s/c):fail(2):m??0
  }
  if(k==6)return truth(a[0]())?a[1]():a[2]?a[2]():false
  if(k==7){
   const [p,w,h]=rect(a[0])
   let y=int(a[1]()),x=a[2]?int(a[2]()):1
   if(n==2&&h==1&&w>1){x=y;y=1}
   if(Math.min(x,y)<1)fail()
   if(y>h||x>w)fail(4)
   return get(p+(y-1)*32+x-1)
  }
  if(k<10){
   const v=a[0]()
   if(v===null)fail(3)
   const [p,w,h]=rect(a[1]),vertical=k==9
   const col=vertical?int(a[2]()):1
   const mode=vertical?a[3]?+truth(a[3]()):1:a[2]?Math.sign(int(a[2]())):1
   if(col<1)fail()
   if(col>w)fail(4)
   if(!vertical&&w>1&&h>1)fail(3)
   let j=0,best=0
   for(const i of cells([p,vertical?1:w,h])){
    j++
    let x
    try{x=get(i)}catch{continue}
    if(x===null||type(x)!=type(v))continue
    const c=compare(x,v)
    if(mode?c*mode<=0:!c){best=j;if(!mode)break}
    else if(mode)break
   }
   if(!best)fail(3)
   return vertical?get(p+(best-1)*32+col-1):best
  }
  if(k<13){
   const s=text(a[0]())
   if(k==12)return s.length
   const x=a[1]?int(a[1]()):1
   if(x<0)fail()
   return k==10?s.slice(0,x):s.slice(Math.max(0,s.length-x))
  }
  const day=864e5,epoch=25569,valid=s=>s<61||s>2958465?fail(5):s
  if(k==13){
   const [y,m,d]=a.map(f=>int(f()))
   if(y<1900||y>9999)fail(5)
   return valid(fin(Date.UTC(y,m-1,d)/day+epoch))
  }
  const d=new Date((valid(Math.floor(num(a[0]())))-epoch)*day)
  return [d.getUTCFullYear(),d.getUTCMonth()+1,d.getUTCDate()][k-14]
 }
 for(const line of input.split('\n')){
  if(!line)continue
  const [s,v]=line.split('\t'),i=addr(s)
  if(v[0]!='='){
   values[i]=v[0]=="'"?v.slice(1):v=='TRUE'||v=='FALSE'?v=='TRUE':/^-?\d+(\.\d+)?$/.test(v)?+v:v
   continue
  }
  answers.push([s,i])
  const links=deps[i]=[]
  const tokens=v.slice(1).match(/"(?:[^"]|"")*"|\$?[A-Z]\$?[1-9]\d{0,2}(?::\$?[A-Z]\$?[1-9]\d{0,2})?(?![\w.(])|\d+(?:\.\d+)?|[A-Za-z_][\w.]*|<>|<=|>=|\S/g)
  let j=0
  function parse(p=1){
   const t=tokens[j++],u=t.toUpperCase()
   let f
   if(t=='('){f=parse();j++}
   else if(t=='+'||t=='-'){const a=parse(7);f=()=>t=='-'?-num(a()):a()}
   else if(t[0]=='"')f=()=>t.slice(1,-1).replaceAll('""','"')
   else if(/^\d/.test(t))f=()=>+t
   else if(tokens[j]=='('){
    j++
    const a=[]
    if(tokens[j]==')')j++
    else do{a.push(parse())}while(tokens[j++]==',')
    f=()=>call(names.indexOf(u),a)
   }else if(/^\$?[A-Z]\$?[1-9]\d{0,2}(?::|$)/.test(t)){
    const r=bounds(t)
    for(const x of cells(r))links.push(x)
    f=()=>t.includes(':')?fail():get(r[0])
    f.r=r
   }else f=()=>u=='TRUE'||u=='FALSE'?u=='TRUE':fail(6)
   let k
   while(levels[k=ops.indexOf(tokens[j])]>=p){
    j++
    const a=f,b=k==12?null:parse(levels[k]+1),op=k
    f=()=>b?binary(op,a,b):num(a())/100
   }
   return f
  }
  code[i]=parse()
 }
 for(const [,i] of answers){
  const seen=new Set([i])
  function reaches(j){
   if(j==i)return true
   if(seen.has(j))return false
   seen.add(j)
   return deps[j]?.some(reaches)
  }
  if(deps[i].some(reaches))errorsAt[i]=7
 }
 return answers.map(([s,i])=>{
  let v
  try{
   const x=get(i)
   v=type(x)=='s'?JSON.stringify(x):type(x)=='b'?bool(x):fin(x)
  }catch(e){if(!errors[e-1])throw e;v=errors[e-1]}
  return s+'\t'+v+'\n'
 }).join('')
}
for(const i of ls('/input')){
 const d='/output/'+i
 mkdir(d,{recursive:true})
 write(d+'/values.txt',solve(read('/input/'+i+'/workbook.txt','utf8')))
}
