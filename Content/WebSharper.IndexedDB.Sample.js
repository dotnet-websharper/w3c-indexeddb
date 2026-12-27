import Runtime from "./WebSharper.Core.JavaScript/Runtime.js"
Runtime.ScriptBasePath="/Scripts/";
import { Each, IdentityHash, MarkResizable, SetOptional, Create as Create_1, IteratorOf, Lazy, EnumerableOf, GetOptional, CreateFuncWithArgs, DeleteEmptyFields } from "./WebSharper.Core.JavaScript/Runtime.js"
function isIDisposable(x){
  return x!==null&&"Dispose"in x;
}
function Main(){
  logDatabases("Initial database list: ");
  run();
  const p=Doc.Convert((x) => x, progressList().View);
  const this_1=new ProviderBuilder("New");
  this_1.h.push(new TextView("status", status().View));
  this_1.h.push(new Elt("progress", p));
  const builder=this_1;
  const p_1=CompleteHoles(builder.k, builder.h, []);
  builder.i=new TemplateInstance(p_1[1], RunFullDocTemplate(p_1[0]));
}
function logDatabases(msg){
  return new Promise((_1) => {
    _1((updateProgress(msg),globalThis.indexedDB.databases().then((a) => {
      let _2;
      if(Equals(a, null)||a.length===0)_2=Doc.Element("div", [], [Doc.TextNode("No databases found.")]);
      else {
        const l=FSharpList.Cons(void 0, void 0);
        let last=l;
        const c=FSharpList.Cons(Doc.Element("tr", [], [Doc.Element("th", [], [Doc.TextNode("Name")]), Doc.Element("th", [], [Doc.TextNode("Version")])]), void 0);
        last.$1=c;
        last=c;
        for(const x of Each(map((dbinfo) => Doc.Element("tr", [], [Doc.Element("td", [], [Doc.TextNode(dbinfo.name)]), Doc.Element("td", [], [Doc.TextNode(String(dbinfo.version))])]), a))){
          const c_1=FSharpList.Cons(x, void 0);
          last.$1=c_1;
          last=c_1;
        }
        last.$1=FSharpList.Empty;
        _2=Doc.Element("table", [], l.$1);
      }
      updateProgressList(_2);
      return Promise.resolve(void 0);
    })));
  })["catch"]((exn) => {
    updateProgressList(Doc.Element("div", [], [Doc.TextNode("Error: "+toStr(exn))]));
    return console.error(exn);
  });
}
function run(){
  try {
    const dbEvt=globalThis.indexedDB.open("db1", 1);
    dbEvt.onupgradeneeded=(e) => {
      let r, r_1;
      const db1=dbEvt.result;
      if(e.oldVersion<1){
        const keyPath="Name";
        const store1=db1.createObjectStore("store1", (r={},r.keyPath=keyPath,r.autoIncrement=false,r)).createIndex("personName", keyPath, (r_1={},r_1.unique=false,r_1)).objectStore;
        store1.add(New("Philip", 35));
        store1.add(New("Joe", 17));
        map((a) => store1.add(a), [New("Lucy", 24), New("Matt", 19), New("Anna", 44)]);
        updateProgress("Initialized database and added members to \"store1\" ");
        logDatabases("Database list after db1 init: ");
        return;
      }
      else return;
    };
    dbEvt.onsuccess=() => {
      const transaction=dbEvt.result.transaction(["store1"], "readwrite", {durability:"strict"});
      const transactionQuery=transaction.objectStore("store1").getAll();
      transactionQuery.onsuccess=() => {
        updateProgressList(Doc.Element("h3", [], [Doc.TextNode("GetAll query test below: ")]));
        const l=FSharpList.Cons(void 0, void 0);
        let last=l;
        const c=FSharpList.Cons(Doc.Element("tr", [], [Doc.Element("th", [], [Doc.TextNode("Name")]), Doc.Element("th", [], [Doc.TextNode("Age")])]), void 0);
        last.$1=c;
        last=c;
        for(const x of Each(map((person) => Doc.Element("tr", [], [Doc.Element("td", [], [Doc.TextNode(person.Name)]), Doc.Element("td", [], [Doc.TextNode(String(person.Age))])]), transactionQuery.result))){
          const c_1=FSharpList.Cons(x, void 0);
          last.$1=c_1;
          last=c_1;
        }
        last.$1=FSharpList.Empty;
        return updateProgressList(Doc.Element("table", [], l.$1));
      };
      transaction.oncomplete=() => {
        console.log("Transaction completed");
        const delEvt=globalThis.indexedDB.deleteDatabase("db1");
        delEvt.onblocked=() => {
          updateProgressList(Doc.Element("div", [], [Doc.TextNode("On database deletion, you have to listen to its onblocked event instead of onsuccess")]));
          logDatabases("After test database deletion : ");
        };
        delEvt.onerror=() => updateProgressList(Doc.Element("div", [], [Doc.TextNode("Error: "+toStr(delEvt.error))]));
      };
    };
  }
  catch(e){
    console.error(e);
  }
}
function status(){
  return _c.status;
}
function progressList(){
  return _c.progressList;
}
function updateProgressList(doc){
  progressList().Update((l) => insertAt(l.Length-1|0, doc, l));
}
function updateProgress(msg){
  console.log(msg);
  status().Set(msg);
  progressList().Update((l) => insertAt(l.Length-1|0, Doc.Element("div", [], [Doc.TextNode(msg)]), l));
}
function toStr(x){
  return x==null?"":typeof x=="boolean"?x?"True":"False":String(x);
}
function FailWith(msg){
  throw new Error(msg);
}
function InvalidArg(arg, msg){
  throw new ArgumentException(msg, arg, null);
}
function KeyValue(kvp){
  return[kvp.K, kvp.V];
}
function range(min, max_1){
  const count=1+max_1-min;
  return count<=0?[]:init_1(count, (x) => x+min);
}
function get(arr, n){
  checkBounds(arr, n);
  return arr[n];
}
function checkBounds(arr, n){
  if(n<0||n>=arr.length)throw new IndexOutOfRangeException(null);
}
function set(arr, n, x){
  checkBounds(arr, n);
  arr[n]=x;
}
class Object_1 {
  Equals(obj){
    return this===obj;
  }
  GetHashCode(){
    return IdentityHash(this);
  }
}
class ProviderBuilder extends Object_1 {
  i;
  k;
  h;
  s;
  constructor(i){
    let c;
    super();
    this.i=null;
    this.k=(c=NewGuid(),toStr(c));
    this.h=MarkResizable([]);
    SetOptional(this, "s", null);
  }
}
class TemplateHole extends Object_1 {
  ForTextView(){
    console.warn("Content hole filled with attribute data", this.Name);
    return null;
  }
  AddAttribute(a, a_1){
    console.warn("Var hole filled with non-Var data", this.Name);
  }
  get AsChoiceView(){
    console.warn("Attribute value hole filled with non-text data", this.Name);
    return Choice1Of2("");
  }
}
class Var extends Object_1 { }
function Equals(a, b){
  if(a===b)return true;
  else {
    const m=typeof a;
    if(m=="object"){
      if(a===null||a===void 0||b===null||b===void 0||!Equals(typeof b, "object"))return false;
      else if("Equals"in a)return a.Equals(b);
      else if("Equals"in b)return false;
      else if(a instanceof Array&&b instanceof Array)return arrayEquals(a, b);
      else if(a instanceof Date&&b instanceof Date)return dateEquals(a, b);
      else if(typeof a.comparedTo=="function"&&typeof b.comparedTo=="function")return a.comparedTo(b)===0;
      else if(a instanceof Error&&(a.constructor!==b.constructor||a.constructor===Error||a.message!==b.message))return false;
      else {
        let eqR=true;
        for(const k in a)if(((k_1) => {
          eqR=!a.hasOwnProperty(k_1)||b.hasOwnProperty(k_1)&&Equals(a[k_1], b[k_1]);
          return!eqR;
        })(k))break;
        if(eqR){
          for(const k_1 in b)if(((k_2) => {
            eqR=!b.hasOwnProperty(k_2)||a.hasOwnProperty(k_2);
            return!eqR;
          })(k_1))break;
        }
        return eqR;
      }
    }
    else return m=="function"&&("$Func"in a?a.$Func===b.$Func&&a.$Target===b.$Target:"$Invokes"in a&&"$Invokes"in b&&arrayEquals(a.$Invokes, b.$Invokes));
  }
}
function arrayEquals(a, b){
  let eq, i;
  if(a.length===b.length){
    eq=true;
    i=0;
    while(eq&&i<a.length)
      {
        !Equals(get(a, i), get(b, i))?eq=false:void 0;
        i=i+1|0;
      }
    return eq;
  }
  else return false;
}
function dateEquals(a, b){
  return a.getTime()===b.getTime();
}
function Hash(o){
  const m=typeof o;
  return m=="function"?0:m=="boolean"?o?1:0:m=="number"?o:m=="string"?hashString(o):m=="object"?o==null?0:o instanceof Array?hashArray(o):typeof o.comparedTo=="function"?hashString(toStr(o)):hashObject(o):m=="bigint"?hashString(toStr(o)):m=="symbol"?hashString(o.description):0;
}
function hashString(s){
  let hash;
  if(s===null)return 0;
  else {
    hash=5381;
    for(let i=0, _1=s.length-1|0;i<=_1;i++)hash=hashMix(hash, s[i].charCodeAt(0));
    return hash;
  }
}
function hashArray(o){
  let h=-34948909;
  for(let i=0, _1=o.length-1|0;i<=_1;i++)h=hashMix(h, Hash(get(o, i)));
  return h;
}
function hashObject(o){
  if("GetHashCode"in o)return o.GetHashCode();
  else {
    let h=0;
    for(const k in o)if(((key) => {
      h=hashMix(hashMix(h, hashString(key)), Hash(o[key]));
      return false;
    })(k))break;
    return h;
  }
}
function hashMix(x, y){
  return((x<<5)+x|0)+y|0;
}
function Compare(a, b){
  if(a===b)return 0;
  else {
    const m=typeof a;
    switch(m=="boolean"?1:m=="number"?1:m=="bigint"?1:m=="string"?1:m=="object"?2:m=="function"?3:m=="symbol"?4:0){
      case 0:
        return typeof b=="undefined"?0:-1;
      case 1:
        return a<b?-1:a>b?1:a===a?1:b===b?-1:0;
      case 2:
        if(a===null)return -1;
        else if(b===null)return 1;
        else if("CompareTo"in a)return a.CompareTo(b);
        else if("CompareTo0"in a)return a.CompareTo0(b);
        else if(a instanceof Array&&b instanceof Array)return compareArrays(a, b);
        else if(a instanceof Date&&b instanceof Date)return compareDates(a, b);
        else if(typeof a.comparedTo=="function"&&typeof b.comparedTo=="function")return a.comparedTo(b);
        else {
          let cmp=0;
          for(const k in a)if(((k_1) =>!a.hasOwnProperty(k_1)?false:!b.hasOwnProperty(k_1)?(cmp=1,true):(cmp=Compare(a[k_1], b[k_1]),cmp!==0))(k))break;
          if(cmp===0){
            for(const k_1 in b)if(((k_2) =>!b.hasOwnProperty(k_2)?false:!a.hasOwnProperty(k_2)&&(cmp=-1,true))(k_1))break;
          }
          return cmp;
        }
        break;
      case 3:
        return FailWith("Cannot compare function values.");
      case 4:
        return FailWith("Cannot compare symbol values.");
    }
  }
}
function compareArrays(a, b){
  let cmp, i;
  if(a.length<b.length)return -1;
  else if(a.length>b.length)return 1;
  else {
    cmp=0;
    i=0;
    while(cmp===0&&i<a.length)
      {
        cmp=Compare(get(a, i), get(b, i));
        i=i+1|0;
      }
    return cmp;
  }
}
function compareDates(a, b){
  return Compare(a.getTime(), b.getTime());
}
class FSharpList {
  static Cons(Head, Tail){
    return Create_1(FSharpList, {
      $:1, 
      $0:Head, 
      $1:Tail
    });
  }
  static Empty=Create_1(FSharpList, {$:0});
  get Length(){
    return length(this);
  }
  GetEnumerator(){
    return new T(this, null, (e) => {
      const m=e.s;
      return m.$==0?false:(e.c=m.$0,e.s=m.$1,true);
    }, void 0);
  }
  [Symbol.iterator](){
    return IteratorOf(this.GetEnumerator());
  }
  $;
  $0;
  $1;
}
function map(f, arr){
  const r=new Array(arr.length);
  for(let i=0, _1=arr.length-1|0;i<=_1;i++)r[i]=f(arr[i]);
  return r;
}
function choose(f, arr){
  const q=[];
  for(let i=0, _1=arr.length-1|0;i<=_1;i++){
    const m=f(arr[i]);
    if(m==null){ }
    else q.push(m.$0);
  }
  return q;
}
function tryFindIndex(f, arr){
  let res=null;
  let i=0;
  while(i<arr.length&&res==null)
    {
      f(arr[i])?res=Some(i):void 0;
      i=i+1|0;
    }
  return res;
}
function tryPick(f, arr){
  let res=null;
  let i=0;
  while(i<arr.length&&res==null)
    {
      const m=f(arr[i]);
      if(m!=null&&m.$==1)res=m;
      i=i+1|0;
    }
  return res;
}
function ofSeq(xs){
  if(xs instanceof Array)return xs.slice();
  else if(xs instanceof FSharpList)return ofList(xs);
  else {
    const q=[];
    const o=Get(xs);
    try {
      while(o.MoveNext())
        q.push(o.Current);
      return q;
    }
    finally {
      if(typeof o=="object"&&isIDisposable(o))o.Dispose();
    }
  }
}
function exists(f, x){
  let e=false;
  let i=0;
  const l=x.length;
  while(!e&&i<l)
    if(f(x[i]))e=true;
    else i=i+1|0;
  return e;
}
function ofList(xs){
  const q=[];
  let l=xs;
  while(!(l.$==0))
    {
      q.push(head(l));
      l=tail(l);
    }
  return q;
}
function filter(f, arr){
  const r=[];
  for(let i=0, _1=arr.length-1|0;i<=_1;i++)if(f(arr[i]))r.push(arr[i]);
  return r;
}
function iter(f, arr){
  for(let i=0, _1=arr.length-1|0;i<=_1;i++)f(arr[i]);
}
function foldBack(f, arr, zero){
  let acc=zero;
  const len=arr.length;
  for(let i=1, _1=len;i<=_1;i++)acc=f(arr[len-i|0], acc);
  return acc;
}
function tryFind(f, arr){
  let res=null;
  let i=0;
  while(i<arr.length&&res==null)
    {
      f(arr[i])?res=Some(arr[i]):void 0;
      i=i+1|0;
    }
  return res;
}
function forall(f, x){
  let a=true;
  let i=0;
  const l=x.length;
  while(a&&i<l)
    if(f(x[i]))i=i+1|0;
    else a=false;
  return a;
}
function create(size, value){
  const r=new Array(size);
  for(let i=0, _1=size-1|0;i<=_1;i++)r[i]=value;
  return r;
}
function init(size, f){
  if(size<0)throw new ArgumentException("The input must be non-negative.", null, null);
  const r=new Array(size);
  for(let i=0, _1=size-1|0;i<=_1;i++)r[i]=f(i);
  return r;
}
class Dictionary extends Object_1 {
  equals;
  hash;
  count;
  version;
  data;
  set_Item(k, v){
    this.set(k, v);
  }
  set(k, v){
    const h=this.hash(k);
    const d=this.data.get(h);
    if(d==null){
      this.count=this.count+1|0;
      this.version=this.version+1|0;
      this.data.set(h, new Array({K:k, V:v}));
    }
    else {
      const m=tryFindIndex((a) => this.equals.apply(null, [(KeyValue(a))[0], k]), d);
      if(m==null){
        this.count=this.count+1|0;
        this.version=this.version+1|0;
        d.push({K:k, V:v});
      }
      else {
        const i=m.$0;
        d[i]={K:d[i].K, V:v};
      }
    }
  }
  TryGetValue(k, res){
    const d=this.data.get(this.hash(k));
    if(d==null)return false;
    else {
      const v=tryPick((a) => {
        const a_1=KeyValue(a);
        return this.equals.apply(null, [a_1[0], k])?Some(a_1[1]):null;
      }, d);
      return v!=null&&v.$==1&&(res.set(v.$0),true);
    }
  }
  ContainsKey(k){
    const d=this.data.get(this.hash(k));
    return d==null?false:exists((a) => this.equals.apply(null, [(KeyValue(a))[0], k]), d);
  }
  Item(k){
    return this.get(k);
  }
  GetEnumerator(){
    return new BucketsEnumerator(this.data, (_1, _2) => _1.K===_2.K, () => this.version);
  }
  add(k, v){
    const h=this.hash(k);
    const d=this.data.get(h);
    if(d==null){
      this.count=this.count+1|0;
      this.version=this.version+1|0;
      this.data.set(h, new Array({K:k, V:v}));
    }
    else {
      exists((a) => this.equals.apply(null, [(KeyValue(a))[0], k]), d)?alreadyAdded():void 0;
      this.count=this.count+1|0;
      this.version=this.version+1|0;
      d.push({K:k, V:v});
    }
  }
  get Values(){
    return new ValueCollection(this);
  }
  get(k){
    const d=this.data.get(this.hash(k));
    if(d==null)return notPresent(k);
    else {
      const m=tryPick((a) => {
        const a_1=KeyValue(a);
        return this.equals.apply(null, [a_1[0], k])?Some(a_1[1]):null;
      }, d);
      return m==null?notPresent(k):m.$0;
    }
  }
  RemoveKey(k){
    return this.remove(k);
  }
  get Keys(){
    return new KeyCollection(this);
  }
  remove(k){
    const h=this.hash(k);
    const d=this.data.get(h);
    if(d==null)return false;
    else {
      const r=filter((a) =>!this.equals.apply(null, [(KeyValue(a))[0], k]), d);
      return r.length<d.length&&(this.count=this.count-1|0,r.length===0?this.data["delete"](h):this.data.set(h, r),true);
    }
  }
  [Symbol.iterator](){
    return IteratorOf(this.GetEnumerator());
  }
  constructor(i, init_2, equals, hash){
    if(i=="New"){
      init_2=[];
      equals=Equals;
      hash=Hash;
    }
    super();
    this.equals=equals;
    this.hash=hash;
    this.count=0;
    this.version=0;
    this.data=new Map();
    for(const x of Each(init_2))this.add(x.K, x.V);
  }
}
function New(Name, Age){
  return{Name:Name, Age:Age};
}
class TemplateInstance extends Object_1 {
  doc;
  allVars;
  anchorRoot;
  constructor(c, doc){
    super();
    this.doc=doc;
    this.allVars=c.$==0?c.$0:FailWith("Should not happen");
    this.anchorRoot=null;
  }
}
class Elt extends TemplateHole {
  name;
  fillWith;
  get Name(){
    return this.name;
  }
  get Value(){
    return this.fillWith;
  }
  constructor(name, fillWith){
    super();
    this.name=name;
    this.fillWith=fillWith;
  }
}
class Text extends TemplateHole {
  name;
  fillWith;
  get Name(){
    return this.name;
  }
  get Value(){
    return this.fillWith;
  }
  get AsChoiceView(){
    return Choice1Of2(this.fillWith);
  }
  constructor(name, fillWith){
    super();
    this.name=name;
    this.fillWith=fillWith;
  }
}
class TextView extends TemplateHole {
  name;
  fillWith;
  get Name(){
    return this.name;
  }
  ForTextView(){
    return Some(this.fillWith);
  }
  get AsChoiceView(){
    return Choice2Of2(this.fillWith);
  }
  constructor(name, fillWith){
    super();
    this.name=name;
    this.fillWith=fillWith;
  }
}
let _c=Lazy((_i) => class $StartupCode_Client {
  static {
    _c=_i(this);
  }
  static status;
  static progressList;
  static {
    this.progressList=_c_1.Create_1(ofArray([Doc.Element("h2", [], [Doc.TextNode("IndexedDB insert + remove sample")])]));
    this.status=_c_1.Create_1("Ready.");
  }
});
function NewGuid(){
  return"xxxxxxxx-xxxx-4xxx-yxxx-xxxxxxxxxxxx".replace(new RegExp("[xy]", "g"), (c) => {
    let v;
    const r=Math.random()*16|0;
    v=c=="x"?r:r&3|8;
    return v.toString(16);
  });
}
class Doc extends Object_1 {
  docNode;
  updates;
  static Convert(render, view){
    return Doc.Flatten(MapSeqCached(render, view));
  }
  static TextNode(v){
    return Doc.Mk(TextNodeDoc(globalThis.document.createTextNode(v)), Const(void 0));
  }
  static Flatten(view){
    return Doc.EmbedView(Map_1((x) => Doc.Concat(x), view));
  }
  static Element(name, attr, children){
    const a=Attr.Concat(attr);
    const c=Doc.Concat(children);
    return Elt_1.New_1(globalThis.document.createElement(name), a, c);
  }
  static Mk(node, updates){
    return new Doc(node, updates);
  }
  static Concat(xs){
    const x=ofSeqNonCopying(xs);
    return TreeReduce(Doc.Empty, Doc.Append, x);
  }
  static EmbedView(view){
    const node=CreateEmbedNode();
    return Doc.Mk(EmbedDoc(node), Map_1(() => { }, Bind((doc) => {
      UpdateEmbedNode(node, doc.docNode);
      return doc.updates;
    }, view)));
  }
  static RunInPlace(childrenOnly, parent, doc){
    const st=CreateRunState(parent, doc.docNode);
    Sink(get_UseAnimations()||BatchUpdatesEnabled()?StartProcessor(PerformAnimatedUpdate(childrenOnly, st, doc.docNode)):() => {
      PerformSyncUpdate(childrenOnly, st, doc.docNode);
    }, doc.updates);
  }
  static Append(a, b){
    return Doc.Mk(AppendDoc(a.docNode, b.docNode), Map2Unit(a.updates, b.updates));
  }
  static get Empty(){
    return Doc.Mk(null, Const(void 0));
  }
  static TextView(txt){
    const node=CreateTextNode();
    return Doc.Mk(TextDoc(node), Map_1((t) => {
      UpdateTextNode(node, t);
    }, txt));
  }
  constructor(docNode, updates){
    super();
    this.docNode=docNode;
    this.updates=updates;
  }
}
function insertAt(index, item, l){
  let l_1, r, i;
  if(index>=0){
    l_1=l;
    const res=Create_1(FSharpList, {$:1});
    r=res;
    i=0;
    while(i<index)
      if(l_1.$==1){
        const lt=l_1.$1;
        const lh=l_1.$0;
        r.$0=lh;
        const t=Create_1(FSharpList, {$:1});
        r=(r.$1=t,t);
        l_1=lt;
        i=i+1|0;
      }
      else outOfBounds();
    r.$0=item;
    r.$1=l_1;
    return res;
  }
  else return outOfBounds();
}
function ofArray(arr){
  let r=FSharpList.Empty;
  for(let i=arr.length-1|0, _1=0;i>=_1;i--)r=FSharpList.Cons(get(arr, i), r);
  return r;
}
function length(l){
  let r=l;
  let i=0;
  while(r.$==1)
    {
      r=tail(r);
      i=i+1|0;
    }
  return i;
}
function tail(l){
  return l.$==1?l.$1:listEmpty();
}
function listEmpty(){
  throw new ArgumentException("The input list was empty.", null, null);
}
function head(l){
  return l.$==1?l.$0:listEmpty();
}
function Get(x){
  return x instanceof Array?ArrayEnumerator(x):Equals(typeof x, "string")?StringEnumerator(x):x.GetEnumerator();
}
function ArrayEnumerator(s){
  return new T(0, null, (e) => {
    const i=e.s;
    return i<s.length&&(e.c=get(s, i),e.s=i+1|0,true);
  }, void 0);
}
function StringEnumerator(s){
  return new T(0, null, (e) => {
    const i=e.s;
    return i<s.length&&(e.c=s[i],e.s=i+1|0,true);
  }, void 0);
}
function CompleteHoles(key, filledHoles, vars){
  const allVars=new Dictionary("New");
  const filledVars=new HashSet("New");
  for(const h of Each(filledHoles)){
    const n=h.Name;
    filledVars.SAdd(n);
    allVars.set_Item(n, h);
  }
  return[append(filledHoles, choose((_1) => {
    const name=_1[0];
    const ty=_1[1];
    const d=_1[2];
    if(filledVars.Contains(name))return null;
    else {
      const r=ty===0?_c_2.GetOrAddHoleFor(key, name, () => {
        const o=d==null?null:Some(d.$0);
        return new VarStr(name, _c_1.Create_1(o==null?"":o.$0));
      }):ty===1?_c_2.GetOrAddHoleFor(key, name, () => {
        const o=d==null?null:Some(d.$0);
        return new VarFloatUnchecked(name, _c_1.Create_1(o==null?0:o.$0));
      }):ty===2?_c_2.GetOrAddHoleFor(key, name, () => {
        const o=d==null?null:Some(d.$0);
        return new VarBool(name, _c_1.Create_1(o==null?false:o.$0));
      }):ty===3?_c_2.GetOrAddHoleFor(key, name, () => {
        const x=d==null?null:Some(d.$0);
        const v=CreateUnchecked(1, 1, 1, 0, 0, 0, 0);
        return new VarDateTime(name, _c_1.Create_1(x==null?v:x.$0));
      }):ty===4?_c_2.GetOrAddHoleFor(key, name, () => new VarFile(name, _c_1.Create_1([]))):ty===5?_c_2.GetOrAddHoleFor(key, name, () => new VarDomElement(name, _c_1.Create_1(Some(globalThis.document.querySelector("[ws-dom="+name+"]"))))):ty===6?_c_2.GetOrAddHoleFor(key, name, () => {
        const o=d==null?null:Some(d.$0);
        return new VarStrList(name, _c_1.Create_1(o==null?[]:o.$0));
      }):FailWith("Invalid kind for template Var type: "+FormatEnum(ty, [0, "String", 1, "Number", 2, "Bool", 3, "DateTime", 4, "File", 5, "DomElement", 6, "StringList"], false));
      allVars.set_Item(name, r);
      return Some(r);
    }
  }, vars)), {$:0, $0:allVars}];
}
function Some(Value_1){
  return{$:1, $0:Value_1};
}
let _c_1=Lazy((_i) => class Var_1 extends Object_1 {
  static {
    _c_1=_i(this);
  }
  static Create_1(v){
    return new ConcreteVar(false, {s:Ready(v, [])}, v);
  }
  static { }
});
function MapSeqCached(conv, view){
  return MapSeqCachedBy((x) => x, conv, view);
}
function Const(x){
  const o={s:Forever(x)};
  return() => o;
}
function MapSeqCachedBy(key, conv, view){
  let state=new Dictionary("New");
  return Map_1((xs) => {
    const prevState=state;
    const newState=new Dictionary("New");
    const result=mapInPlace((x) => {
      const k=key(x);
      const res=prevState.ContainsKey(k)?prevState.Item(k):conv(x);
      newState.set_Item(k, res);
      return res;
    }, ofSeq(xs));
    state=newState;
    return result;
  }, view);
}
function Map_1(fn, a){
  return CreateLazy(() => Map_2(fn, a()));
}
function CreateLazy(observe){
  const lv={c:null, o:observe};
  return() => {
    let c=lv.c;
    if(c===null){
      c=lv.o();
      lv.c=c;
      const _1=c.s;
      if(_1!=null&&_1.$==0)lv.o=null;
      else WhenObsoleteRun(c, () => {
        lv.c=null;
      });
      return c;
    }
    else return c;
  };
}
function Bind(fn, view){
  return Join(Map_1(fn, view));
}
function Sink(act, a){
  function loop(){
    WhenRun(a(), act, () => {
      scheduler().Fork(loop);
    });
  }
  scheduler().Fork(loop);
}
function Map2Unit(a, a_1){
  return CreateLazy(() => Map2Unit_1(a(), a_1()));
}
function Join(a){
  return CreateLazy(() => Join_1(a()));
}
function Map3(fn, a, a_1, a_2){
  return CreateLazy(() => Map3_1(fn, a(), a_1(), a_2()));
}
function Sequence(views){
  return CreateLazy(() => Sequence_1(map_1((a) => a(), views)));
}
function Map2(fn, a, a_1){
  return CreateLazy(() => Map2_1(fn, a(), a_1()));
}
function outOfBounds(){
  return InvalidArg("index", "index must be within bounds");
}
function insufficientArg(){
  throw new ArgumentException("The input sequence has an insufficient number of elements.", null, null);
}
function arrContains(item, arr){
  let c=true;
  let i=0;
  const l=arr.length;
  while(c&&i<l)
    if(Equals(arr[i], item))c=false;
    else i=i+1|0;
  return!c;
}
function nonNegative(){
  throw new ArgumentException("The input must be non-negative.", null, null);
}
function insufficient(){
  throw new InvalidOperationException("The input sequence has an insufficient number of elements.", null);
}
function TextNodeDoc(Item){
  return{$:5, $0:Item};
}
function EmbedDoc(Item){
  return{$:2, $0:Item};
}
function TreeDoc(Item){
  return{$:6, $0:Item};
}
function AppendDoc(Item1, Item2){
  return{
    $:0, 
    $0:Item1, 
    $1:Item2
  };
}
function ElemDoc(Item){
  return{$:1, $0:Item};
}
function TextDoc(Item){
  return{$:4, $0:Item};
}
function ParseHTMLIntoFakeRoot(elem){
  const root=globalThis.document.createElement("div");
  if(!rhtml().test(elem)){
    root.appendChild(globalThis.document.createTextNode(elem));
    return root;
  }
  else {
    const m=rtagName().exec(elem);
    const tag=Equals(m, null)?"":get(m, 1).toLowerCase();
    const w=(wrapMap())[tag];
    const p=w?w:defaultWrap();
    root.innerHTML=p[1]+elem.replace(rxhtmlTag(), "<$1></$2>")+p[2];
    function unwrap(elt, a){
      while(true)
        if(a===0)return elt;
        else {
          const i=a;
          elt=elt.lastChild;
          a=i-1|0;
        }
    }
    return unwrap(root, p[0]);
  }
}
function rhtml(){
  return _c_7.rhtml;
}
function wrapMap(){
  return _c_7.wrapMap;
}
function defaultWrap(){
  return _c_7.defaultWrap;
}
function rxhtmlTag(){
  return _c_7.rxhtmlTag;
}
function rtagName(){
  return _c_7.rtagName;
}
function IterSelector(el, selector, f){
  const l=el.querySelectorAll(selector);
  for(let i=0, _1=l.length-1|0;i<=_1;i++)f(l[i]);
}
function ChildrenArray(element){
  const a=[];
  for(let i=0, _1=element.childNodes.length-1|0;i<=_1;i++)a.push(element.childNodes[i]);
  return a;
}
function IterSelectorDoc(selector, f){
  const l=globalThis.document.querySelectorAll(selector);
  for(let i=0, _1=l.length-1|0;i<=_1;i++)f(l[i]);
}
function InsertAt(parent, pos, node){
  let _1;
  if(node.parentNode===parent){
    const m=node.nextSibling;
    _1=pos===(Equals(m, null)?null:m);
  }
  else _1=false;
  if(!_1)parent.insertBefore(node, pos);
}
function RemoveNode(parent, el){
  if(el.parentNode===parent)parent.removeChild(el);
}
class HashSet extends Object_1 {
  equals;
  hash;
  data;
  count;
  version;
  SAdd(item){
    return this.add(item);
  }
  Contains(item){
    const arr=this.data.get(this.hash(item));
    return arr==null?false:this.arrContains(item, arr);
  }
  add(item){
    const h=this.hash(item);
    const arr=this.data.get(h);
    return arr==null?(this.data.set(h, [item]),this.count=this.count+1|0,this.version=this.version+1|0,true):this.arrContains(item, arr)?false:(arr.push(item),this.count=this.count+1|0,this.version=this.version+1|0,true);
  }
  arrContains(item, arr){
    let c=true;
    let i=0;
    const l=arr.length;
    while(c&&i<l)
      if(this.equals.apply(null, [arr[i], item]))c=false;
      else i=i+1|0;
    return!c;
  }
  GetEnumerator(){
    return new BucketsEnumerator(this.data, (_1, _2) => _1===_2, () => this.version);
  }
  ExceptWith(xs){
    for(const item of Each(xs))this.Remove(item);
  }
  get Count(){
    return this.count;
  }
  IntersectWith(xs){
    const other=new HashSet("Init", xs, this.equals, this.hash);
    const all=Array.prototype.concat.apply([], Array.from(this.data.values()));
    for(let i=0, _1=all.length-1|0;i<=_1;i++){
      const item=all[i];
      if(!other.Contains(item))this.Remove(item);
    }
  }
  Remove(item){
    const h=this.hash(item);
    const arr=this.data.get(h);
    return arr==null?false:this.arrRemove(item, arr)&&(this.count=this.count-1|0,arr.length===0?this.data["delete"](h):void 0,true);
  }
  CopyTo(arr, index){
    const all=Array.prototype.concat.apply([], Array.from(this.data.values()));
    for(let i=0, _1=all.length-1|0;i<=_1;i++)set(arr, i+index|0, all[i]);
  }
  arrRemove(item, arr){
    let c=true;
    let i=0;
    const l=arr.length;
    while(c&&i<l)
      if(this.equals.apply(null, [arr[i], item])){
        arr.splice(i, 1);
        c=false;
      }
      else i=i+1|0;
    return!c;
  }
  [Symbol.iterator](){
    return IteratorOf(this.GetEnumerator());
  }
  constructor(i, init_2, equals, hash){
    if(i=="New"){
      init_2=[];
      equals=Equals;
      hash=Hash;
    }
    if(i=="FromEnumerable"){
      equals=Equals;
      hash=Hash;
    }
    super();
    this.equals=equals;
    this.hash=hash;
    this.data=new Map();
    this.count=0;
    this.version=0;
    for(const x of Each(init_2))this.add(x);
  }
}
function append(s1, s2){
  return EnumerableOf(() => {
    const e1=Get(s1);
    let first=true;
    return new T(e1, null, (x) => {
      if(x.s.MoveNext()){
        x.c=x.s.Current;
        return true;
      }
      else {
        const x_1=x.s;
        if(!Equals(x_1, null))x_1.Dispose();
        x.s=null;
        return first&&(first=false,x.s=Get(s2),x.s.MoveNext()?(x.c=x.s.Current,true):(x.s.Dispose(),x.s=null,false));
      }
    }, (x) => {
      const x_1=x.s;
      if(!Equals(x_1, null))x_1.Dispose();
    });
  });
}
function head_1(s){
  const e=Get(s);
  try {
    return e.MoveNext()?e.Current:insufficientArg();
  }
  finally {
    if(typeof e=="object"&&isIDisposable(e))e.Dispose();
  }
}
function fold(f, x, s){
  let r=x;
  const e=Get(s);
  try {
    while(e.MoveNext())
      r=f(r, e.Current);
    return r;
  }
  finally {
    if(typeof e=="object"&&isIDisposable(e))e.Dispose();
  }
}
function iter_1(p, s){
  const e=Get(s);
  try {
    while(e.MoveNext())
      p(e.Current);
  }
  finally {
    if(typeof e=="object"&&isIDisposable(e))e.Dispose();
  }
}
function map_1(f, s){
  return EnumerableOf(() => {
    const en=Get(s);
    return new T(void 0, null, (e) => en.MoveNext()&&(e.c=f(en.Current),true), () => {
      en.Dispose();
    });
  });
}
function init_1(n, f){
  return take(n, initInfinite(f));
}
function max(s){
  const e=Get(s);
  try {
    if(!e.MoveNext())seqEmpty();
    let m=e.Current;
    while(e.MoveNext())
      {
        const x=e.Current;
        if(Compare(x, m)===1)m=x;
      }
    return m;
  }
  finally {
    if(typeof e=="object"&&isIDisposable(e))e.Dispose();
  }
}
function take(n, s){
  n<0?nonNegative():void 0;
  return EnumerableOf(() => {
    let e=Get(s);
    return new T(0, null, (o) => {
      o.s=o.s+1|0;
      if(o.s>n)return false;
      else {
        const en=e;
        return Equals(en, null)?insufficient():en.MoveNext()?(o.c=en.Current,o.s===n?(en.Dispose(),e=null):void 0,true):(en.Dispose(),e=null,insufficient());
      }
    }, () => {
      const x=e;
      if(!Equals(x, null))x.Dispose();
    });
  });
}
function initInfinite(f){
  return EnumerableOf(() => new T(0, null, (e) => {
    e.c=f(e.s);
    e.s=e.s+1|0;
    return true;
  }, void 0));
}
function forall_1(p, s){
  return!exists_1((x) =>!p(x), s);
}
function seqEmpty(){
  throw new ArgumentException("The input sequence was empty.", null, null);
}
function exists_1(p, s){
  const e=Get(s);
  try {
    let r=false;
    while(!r&&e.MoveNext())
      r=p(e.Current);
    return r;
  }
  finally {
    if(typeof e=="object"&&isIDisposable(e))e.Dispose();
  }
}
let _c_2=Lazy((_i) => class TemplateInitializer extends Object_1 {
  static {
    _c_2=_i(this);
  }
  id;
  vars;
  static initialized;
  static instances;
  static GetOrAddHoleFor(id, holeName, initHole){
    const d=_c_2.GetHolesFor(id);
    let o=null;
    const m=[d.TryGetValue(holeName, {get:() => o, set:(v) => {
      o=v;
    }}), o];
    if(m[0])return m[1];
    else {
      const h=initHole();
      d.set_Item(holeName, h);
      return h;
    }
  }
  static GetHolesFor(id){
    let o=null;
    const m=[_c_2.initialized.TryGetValue(id, {get:() => o, set:(v) => {
      o=v;
    }}), o];
    if(m[0])return m[1];
    else {
      const d=new Dictionary("New");
      _c_2.initialized.set_Item(id, d);
      return d;
    }
  }
  static {
    _c_2.initialized=new Dictionary("New");
    _c_2.instances=new Dictionary("New");
  }
});
class VarStr extends TemplateHole {
  name;
  fillWith;
  get Name(){
    return this.name;
  }
  ForTextView(){
    return Some(this.fillWith.View);
  }
  AddAttribute(addAttr, el){
    (addAttr(el))(Value(this.fillWith));
  }
  get AsChoiceView(){
    return Choice2Of2(Map_1((v) => v??"", this.fillWith.View));
  }
  constructor(name, fillWith){
    super();
    this.name=name;
    this.fillWith=fillWith;
  }
}
class VarFloatUnchecked extends TemplateHole {
  name;
  fillWith;
  get Name(){
    return this.name;
  }
  ForTextView(){
    return Some(Map_1(String, this.fillWith.View));
  }
  AddAttribute(addAttr, el){
    (addAttr(el))(FloatValueUnchecked(this.fillWith));
  }
  get AsChoiceView(){
    return Choice2Of2(Map_1(String, this.fillWith.View));
  }
  constructor(name, fillWith){
    super();
    this.name=name;
    this.fillWith=fillWith;
  }
}
class VarBool extends TemplateHole {
  name;
  fillWith;
  get Name(){
    return this.name;
  }
  ForTextView(){
    return Some(Map_1((v) => v?"True":"False", this.fillWith.View));
  }
  AddAttribute(addAttr, el){
    (addAttr(el))(Checked(this.fillWith));
  }
  get AsChoiceView(){
    return Choice2Of2(Map_1((v) => v?"True":"False", this.fillWith.View));
  }
  constructor(name, fillWith){
    super();
    this.name=name;
    this.fillWith=fillWith;
  }
}
class VarDateTime extends TemplateHole {
  name;
  fillWith;
  get Name(){
    return this.name;
  }
  ForTextView(){
    return Some(Map_1((v) =>(new Date(v)).toLocaleString(), this.fillWith.View));
  }
  AddAttribute(addAttr, el){
    (addAttr(el))(DateTimeValue(this.fillWith));
  }
  get AsChoiceView(){
    return Choice2Of2(Map_1((v) =>(new Date(v)).toLocaleString(), this.fillWith.View));
  }
  constructor(name, fillWith){
    super();
    this.name=name;
    this.fillWith=fillWith;
  }
}
class VarFile extends TemplateHole {
  name;
  fillWith;
  get Name(){
    return this.name;
  }
  ForTextView(){
    return Some(Map_1(toStr, this.fillWith.View));
  }
  AddAttribute(addAttr, el){
    (addAttr(el))(FileValue(this.fillWith));
  }
  get AsChoiceView(){
    return Choice2Of2(Map_1(toStr, this.fillWith.View));
  }
  constructor(name, fillWith){
    super();
    this.name=name;
    this.fillWith=fillWith;
  }
}
class VarDomElement extends TemplateHole {
  name;
  fillWith;
  get Name(){
    return this.name;
  }
  get Value(){
    return this.fillWith;
  }
  constructor(name, fillWith){
    super();
    this.name=name;
    this.fillWith=fillWith;
  }
}
class VarStrList extends TemplateHole {
  name;
  fillWith;
  get Name(){
    return this.name;
  }
  ForTextView(){
    return Some(Map_1((l) => concat(",", l), this.fillWith.View));
  }
  AddAttribute(addAttr, el){
    (addAttr(el))(StringListValue(this.fillWith));
  }
  get AsChoiceView(){
    return Choice2Of2(Map_1(toStr, this.fillWith.View));
  }
  constructor(name, fillWith){
    super();
    this.name=name;
    this.fillWith=fillWith;
  }
}
function FormatEnum(value, names, isFlags){
  let rest, parts;
  let res=null;
  let i=0;
  while(res==null&&i<names.length)
    {
      get(names, i)==value?res=get(names, i+1|0):void 0;
      i=i+2|0;
    }
  if(!(res==null))return res;
  else if(!isFlags)return String(value);
  else {
    const v=Number(value);
    if(v===0)return String(value);
    else {
      const pairs=flagPairs(names);
      rest=v;
      parts=[];
      for(const p of pairs){
        const f=Number(get(p, 0));
        if(f!==0&&(rest&f)===f){
          rest=rest&~f;
          parts=[get(p, 1)].concat(parts);
        }
      }
      return rest!==0||parts.length===0?String(value):parts.join(", ");
    }
  }
}
function flagPairs(names){
  const r=[];
  for(let i=0;i<names.length;i+=2)r.push([names[i], names[i+1]]);
  return r.sort((a, b) => Number(b[0])-Number(a[0]));
}
class Exception extends Object_1 { }
function RunFullDocTemplate(fillWith){
  if(RenderedFullDocTemplate()==null){
    LoadLocalTemplates("");
    PrepareTemplateStrict("", null, globalThis.document.body, null);
    const x=ChildrenTemplate(globalThis.document.body, fillWith);
    const p=globalThis.document.body;
    (((d_1) => {
      Doc.RunInPlace(true, p, d_1);
    })(x));
    const d=x;
    set_RenderedFullDocTemplate(Some(d));
    return d;
  }
  else return RenderedFullDocTemplate().$0;
}
function RenderedFullDocTemplate(){
  return _c_3.RenderedFullDocTemplate;
}
function LoadLocalTemplates(baseName){
  !LocalTemplatesLoaded()?(set_LocalTemplatesLoaded(true),LoadNestedTemplates(globalThis.document.body, "")):void 0;
  LoadedTemplates().set_Item(baseName, LoadedTemplateFile(""));
}
function PrepareTemplateStrict(baseName, name, fakeroot, prepareLocalTemplate){
  const processedHTML5Templates=new HashSet("New");
  function recF(recI, _1){
    while(true)
      switch(recI){
        case 0:
          if(_1!==null){
            const next=_1.nextSibling;
            if(Equals(_1.nodeType, Node.TEXT_NODE))convertTextNode(_1);
            else if(Equals(_1.nodeType, Node.ELEMENT_NODE))convertElement(_1);
            _1=next;
          }
          else return;
          break;
        case 1:
          const name_2=string(_1.nodeName, Some(3), null).toLowerCase();
          const m=name_2.indexOf(".");
          const p=m===-1?[baseName, name_2]:[string(name_2, null, Some(m-1|0)), string(name_2, Some(m+1|0), null)];
          const instName=p[1];
          const instBaseName=p[0];
          if(instBaseName!=""&&!LoadedTemplates().ContainsKey(instBaseName))return failNotLoaded(instName);
          else {
            if(instBaseName==""&&prepareLocalTemplate!=null)prepareLocalTemplate.$0(instName);
            const d=LoadedTemplates().Item(instBaseName);
            if(!d.ContainsKey(instName))return failNotLoaded(instName);
            else {
              const t=d.Item(instName);
              const instance=t.cloneNode(true);
              const usedHoles=new HashSet("New");
              const mappings=new Dictionary("New");
              const attrs=_1.attributes;
              for(let i=0, _2=attrs.length-1|0;i<=_2;i++){
                const name_3=attrs.item(i).name.toLowerCase();
                const m_1=attrs.item(i).nodeValue;
                mappings.set_Item(name_3, m_1==""?name_3:m_1.toLowerCase());
                if(!usedHoles.SAdd(name_3))console.warn("Hole mapped twice", name_3);
              }
              for(let i_1=0, _3=_1.childNodes.length-1|0;i_1<=_3;i_1++){
                const n=_1.childNodes[i_1];
                if(Equals(n.nodeType, Node.ELEMENT_NODE))if(!usedHoles.SAdd(n.nodeName.toLowerCase()))console.warn("Hole filled twice", instName);
              }
              const singleTextFill=_1.childNodes.length===1&&Equals(_1.firstChild.nodeType, Node.TEXT_NODE);
              if(singleTextFill){
                const x=fillTextHole(instance, _1.firstChild.textContent, instName);
                const f=((usedHoles_1) =>(i_2) => usedHoles_1.SAdd(i_2))(usedHoles);
                ((((a) =>(o) => {
                  if(o!=null)a(o.$0);
                })((x_1) => {
                  f(x_1);
                }))(x));
              }
              removeHolesExcept(instance, usedHoles);
              if(!singleTextFill){
                for(let i_2=0, _4=_1.childNodes.length-1|0;i_2<=_4;i_2++){
                  const n_1=_1.childNodes[i_2];
                  if(Equals(n_1.nodeType, Node.ELEMENT_NODE))if(n_1.hasAttributes())fillInstanceAttrs(instance, n_1);
                  else fillDocHole(instance, n_1);
                }
              }
              mapHoles(instance, mappings);
              fill(instance, _1.parentNode, _1);
              _1.parentNode.removeChild(_1);
              return;
            }
          }
          break;
      }
  }
  function fillDocHole(instance, fillWith){
    const name_2=fillWith.nodeName.toLowerCase();
    const fillHole=(p, n) => {
      if(name_2=="title"&&fillWith.hasChildNodes()){
        const parsed=ParseHTMLIntoFakeRoot(fillWith.textContent);
        fillWith.removeChild(fillWith.firstChild);
        while(parsed.hasChildNodes())
          fillWith.appendChild(parsed.firstChild);
      }
      convertElement(fillWith);
      return fill(fillWith, p, n);
    };
    foreachNotPreserved(instance, "[ws-attr-holes]", (e) => {
      const holeAttrs=SplitChars(e.getAttribute("ws-attr-holes"), [" "], 1);
      for(const attrName of holeAttrs){
        const this_1=new RegExp("\\${"+name_2+"}", "ig");
        const str=e.getAttribute(attrName);
        const newSubStr=fillWith.textContent;
        e.setAttribute(attrName, str.replace(this_1, newSubStr));
      }
    });
    const m=instance.querySelector("[ws-hole="+name_2+"]");
    if(Equals(m, null)){
      const m_1=instance.querySelector("[ws-replace="+name_2+"]");
      if(Equals(m_1, null)){
        const m_2=instance.querySelector("slot[name="+name_2+"]");
        return instance.tagName.toLowerCase()=="template"?(fillHole(m_2.parentNode, m_2),void m_2.parentNode.removeChild(m_2)):void 0;
      }
      else {
        fillHole(m_1.parentNode, m_1);
        m_1.parentNode.removeChild(m_1);
        return;
      }
    }
    else {
      while(m.hasChildNodes())
        m.removeChild(m.lastChild);
      m.removeAttribute("ws-hole");
      return fillHole(m, null);
    }
  }
  function convertElement(el){
    if(!el.hasAttribute("ws-preserve"))if(StartsWith(el.nodeName.toLowerCase(), "ws-"))convertInstantiation(el);
    else {
      convertAttrs(el);
      convertNodeAndSiblings(el.firstChild);
    }
  }
  function convertNodeAndSiblings(n){
    return recF(0, n);
  }
  function convertInstantiation(el){
    return recF(1, el);
  }
  function convertNestedTemplates(el){
    while(true)
      {
        const m=el.querySelector("[ws-template]");
        if(Equals(m, null)){
          const m_1=el.querySelector("[ws-children-template]");
          if(Equals(m_1, null)){
            const idTemplates=el.querySelectorAll("template[id]");
            for(let i=1, _1=idTemplates.length-1|0;i<=_1;i++){
              const n=idTemplates[i];
              if(!processedHTML5Templates.Contains(n)){
                PrepareTemplateStrict(baseName, Some(n.getAttribute("id")), n, null);
                processedHTML5Templates.SAdd(n);
              }
            }
            const nameTemplates=el.querySelectorAll("template[name]");
            for(let i_1=1, _2=nameTemplates.length-1|0;i_1<=_2;i_1++){
              const n_1=nameTemplates[i_1];
              if(!processedHTML5Templates.Contains(n_1)){
                PrepareTemplateStrict(baseName, Some(n_1.getAttribute("name")), n_1, null);
                processedHTML5Templates.SAdd(n_1);
              }
            }
            return;
          }
          else {
            const name_2=m_1.getAttribute("ws-children-template");
            m_1.removeAttribute("ws-children-template");
            PrepareTemplateStrict(baseName, Some(name_2), m_1, null);
            el=el;
          }
        }
        else {
          const name_3=m.getAttribute("ws-template");
          (PrepareSingleTemplate(baseName, Some(name_3), m))(null);
          el=el;
        }
      }
  }
  const name_1=(name==null?"":name.$0).toLowerCase();
  LoadedTemplateFile(baseName).set_Item(name_1, fakeroot);
  if(fakeroot.hasChildNodes()){
    convertNestedTemplates(fakeroot);
    convertNodeAndSiblings(fakeroot.firstChild);
  }
}
function ChildrenTemplate(el, fillWith){
  const p=InlineTemplate(el, append(fillWith, GlobalHoles().Values));
  const updates=p[1];
  const docTreeNode=p[0];
  const m=docTreeNode.Els;
  return!Equals(m, null)&&m.length===1&&(get(m, 0)instanceof Node&&(Equals(get(m, 0).nodeType, Node.ELEMENT_NODE)&&(get(m, 0),true)))?Elt_1.TreeNode(docTreeNode, updates):Doc.Mk(TreeDoc(docTreeNode), updates);
}
function set_RenderedFullDocTemplate(_1){
  _c_3.RenderedFullDocTemplate=_1;
}
function LocalTemplatesLoaded(){
  return _c_3.LocalTemplatesLoaded;
}
function set_LocalTemplatesLoaded(_1){
  _c_3.LocalTemplatesLoaded=_1;
}
function LoadNestedTemplates(root, baseName){
  const loadedTpls=LoadedTemplateFile(baseName);
  const rawTpls=new Dictionary("New");
  const wsTemplates=root.querySelectorAll("[ws-template]");
  for(let i=0, _1=wsTemplates.length-1|0;i<=_1;i++){
    const node=wsTemplates[i];
    const name=node.getAttribute("ws-template").toLowerCase();
    node.removeAttribute("ws-template");
    rawTpls.set_Item(name, FakeRootSingle(node));
  }
  const wsChildrenTemplates=root.querySelectorAll("[ws-children-template]");
  for(let i_1=0, _2=wsChildrenTemplates.length-1|0;i_1<=_2;i_1++){
    const node_1=wsChildrenTemplates[i_1];
    const name_1=node_1.getAttribute("ws-children-template").toLowerCase();
    node_1.removeAttribute("ws-children-template");
    rawTpls.set_Item(name_1, FakeRoot(node_1));
  }
  const html5TemplateBasedTemplates=root.querySelectorAll("template[id]");
  for(let i_2=0, _3=html5TemplateBasedTemplates.length-1|0;i_2<=_3;i_2++){
    const node_2=html5TemplateBasedTemplates[i_2];
    rawTpls.set_Item(node_2.getAttribute("id").toLowerCase(), FakeRootFromHTMLTemplate(node_2));
  }
  const html5TemplateBasedTemplates_1=root.querySelectorAll("template[name]");
  for(let i_3=0, _4=html5TemplateBasedTemplates_1.length-1|0;i_3<=_4;i_3++){
    const node_3=html5TemplateBasedTemplates_1[i_3];
    rawTpls.set_Item(node_3.getAttribute("name").toLowerCase(), FakeRootFromHTMLTemplate(node_3));
  }
  const instantiated=new HashSet("New");
  function prepareTemplate(name_2){
    if(!loadedTpls.ContainsKey(name_2)){
      let o=null;
      const m=[rawTpls.TryGetValue(name_2, {get:() => o, set:(v) => {
        o=v;
      }}), o];
      if(m[0]){
        instantiated.SAdd(name_2);
        rawTpls.RemoveKey(name_2);
        PrepareTemplateStrict(baseName, Some(name_2), m[1], Some(prepareTemplate));
      }
      else console.warn(instantiated.Contains(name_2)?"Encountered loop when instantiating "+name_2:"Local template does not exist: "+name_2);
    }
  }
  while(rawTpls.count>0)
    prepareTemplate(head_1(rawTpls.Keys));
}
function LoadedTemplates(){
  return _c_3.LoadedTemplates;
}
function LoadedTemplateFile(name){
  let o=null;
  const m=[LoadedTemplates().TryGetValue(name, {get:() => o, set:(v) => {
    o=v;
  }}), o];
  if(m[0])return m[1];
  else {
    const d=new Dictionary("New");
    LoadedTemplates().set_Item(name, d);
    return d;
  }
}
function foreachNotPreserved(root, selector, f){
  IterSelector(root, selector, (p) => {
    if(p.closest("[ws-preserve]")==null)f(p);
  });
}
function PrepareSingleTemplate(baseName, name, el){
  const root=FakeRootSingle(el);
  return(p) => {
    PrepareTemplateStrict(baseName, name, root, p);
  };
}
function InlineTemplate(el, fillWith){
  let _1;
  const holes=[];
  const updates=[];
  const attrs=[];
  const afterRender=[];
  const fw=new Dictionary("New");
  for(const x of Each(fillWith))fw.set_Item(x.Name, x);
  let els=ChildrenArray(el);
  const addAttr=(el_1, attr) => {
    const attr_1=Insert(el_1, attr);
    updates.push(Updates_1(attr_1));
    attrs.push([el_1, attr_1]);
    const m=GetOptional(attr_1.OnAfterRender);
    if(m==null)return;
    else {
      const f=m.$0;
      afterRender.push(() => {
        f(el_1);
      });
      return;
    }
  };
  const tryGetAsDoc=(name) => {
    let o=null;
    const m=[fw.TryGetValue(name, {get:() => o, set:(v) => {
      o=v;
    }}), o];
    if(m[0]){
      const th=m[1];
      if(th instanceof Elt)return Some(th.Value);
      else if(th instanceof Text)return Some(Doc.TextNode(th.Value));
      else {
        const o_1=th.ForTextView();
        return o_1==null?null:Some(Doc.TextView(o_1.$0));
      }
    }
    else return null;
  };
  foreachNotPreserved(el, "[ws-hole]", (p) => {
    const name=p.getAttribute("ws-hole");
    p.removeAttribute("ws-hole");
    while(p.hasChildNodes())
      p.removeChild(p.lastChild);
    const m=tryGetAsDoc(name);
    if(m!=null&&m.$==1){
      const doc=m.$0;
      LinkElement(p, doc.docNode);
      holes.push(DocElemNode.New(Empty(p), doc.docNode, null, p, Int(), null));
      updates.push(doc.updates);
    }
  });
  foreachNotPreserved(el, "[ws-replace]", (e) => {
    const m=tryGetAsDoc(e.getAttribute("ws-replace"));
    if(m!=null&&m.$==1){
      const doc=m.$0;
      const p=e.parentNode;
      const after=globalThis.document.createTextNode("");
      p.replaceChild(after, e);
      const before=InsertBeforeDelim(after, doc.docNode);
      els=ChildrenArray(el);
      const o=tryFindIndex((y) => e===y, els);
      if(!(o==null))set(els, o.$0, doc.docNode);
      holes.push(DocElemNode.New(Empty(p), doc.docNode, Some([before, after]), p, Int(), null));
      updates.push(doc.updates);
    }
  });
  let isDefaultSlotProcessed=false;
  foreachNotPreserved(el, "slot", (p) => {
    const name=p.getAttribute("name");
    const name_1=name==""||name==null?"default":name.toLowerCase();
    if(!(isDefaultSlotProcessed&&name_1=="default"||!Equals(el.parentElement, null))){
      while(p.hasChildNodes())
        p.removeChild(p.lastChild);
      if(name_1=="default")isDefaultSlotProcessed=true;
      const m=tryGetAsDoc(name_1);
      if(m!=null&&m.$==1){
        const doc=m.$0;
        LinkElement(p, doc.docNode);
        holes.push(DocElemNode.New(Empty(p), doc.docNode, null, p, Int(), null));
        updates.push(doc.updates);
      }
    }
  });
  foreachNotPreserved(el, "[ws-attr]", (e) => {
    const name=e.getAttribute("ws-attr");
    e.removeAttribute("ws-attr");
    let o=null;
    const m=[fw.TryGetValue(name, {get:() => o, set:(v) => {
      o=v;
    }}), o];
    if(m[0]){
      const th=m[1];
      if(th instanceof Attribute)addAttr(e, th.Value);
      else console.warn("Attribute hole filled with non-attribute data", name);
    }
  });
  foreachNotPreserved(el, "[ws-on]", (e) => {
    addAttr(e, Attr.Concat(choose((x_1) => {
      const a=SplitChars(x_1, [":"], 1);
      let o=null;
      const m=[fw.TryGetValue(get(a, 1), {get:() => o, set:(v) => {
        o=v;
      }}), o];
      if(m[0]){
        const th=m[1];
        return th instanceof Event?Some(Handler(get(a, 0), th.Value)):th instanceof EventQ?Some(Attr.HandlerImpl(get(a, 0), th.Value)):(console.warn("Event hole on"+get(a, 0)+" filled with non-event data", get(a, 1)),null);
      }
      else return null;
    }, SplitChars(e.getAttribute("ws-on"), [" "], 1))));
    e.removeAttribute("ws-on");
  });
  foreachNotPreserved(el, "[ws-onafterrender]", (e) => {
    const name=e.getAttribute("ws-onafterrender");
    let o=null;
    const m=[fw.TryGetValue(name, {get:() => o, set:(v) => {
      o=v;
    }}), o];
    if(m[0]){
      const th=m[1];
      if(th instanceof AfterRender_1){
        e.removeAttribute("ws-onafterrender");
        addAttr(e, OnAfterRender(th.Value));
      }
      else if(th instanceof AfterRenderQ){
        e.removeAttribute("ws-onafterrender");
        addAttr(e, OnAfterRender(th.Value));
      }
      else console.warn("onafterrender hole filled with non-onafterrender data", name);
    }
  });
  foreachNotPreserved(el, "[ws-var]", (e) => {
    const name=e.getAttribute("ws-var");
    e.removeAttribute("ws-var");
    let o=null;
    const m=[fw.TryGetValue(name, {get:() => o, set:(v) => {
      o=v;
    }}), o];
    if(m[0])m[1].AddAttribute((_4) =>(_5) => addAttr(_4, _5), e);
  });
  const wsdomHandling=() => {
    foreachNotPreservedwsDOM("[ws-dom]", (e) => {
      let toWatch, r;
      let o=null;
      const m=[fw.TryGetValue(e.getAttribute("ws-dom").toLowerCase(), {get:() => o, set:(v) => {
        o=v;
      }}), o];
      if(m[0]){
        const th=m[1];
        if(th instanceof VarDomElement){
          const var_1=th.Value;
          e.removeAttribute("ws-dom");
          toWatch=e;
          const mo=new MutationObserver((_4, mo_1) => {
            iter((mr) => {
              mr.removedNodes.forEach(CreateFuncWithArgs((_5) => _5[0]===toWatch&&mr.addedNodes.length!==1?(var_1.SetFinal(null),mo_1.disconnect()):void 0), null);
            }, _4);
          });
          if(e.parentElement!==null)mo.observe(e.parentElement, (r={},r.childList=true,r));
          var_1.Set(Some(e));
          Sink((nel) => {
            if(nel!=null&&nel.$==1){
              const nel_1=nel.$0;
              if(!(toWatch===nel_1)){
                toWatch.replaceWith(nel_1);
                toWatch=nel_1;
              }
            }
            else {
              toWatch.remove();
              mo.disconnect();
            }
          }, var_1.View);
        }
      }
    });
  };
  foreachNotPreserved(el, "[ws-attr-holes]", (e) => {
    const re=new RegExp(TextHoleRE(), "g");
    const holeAttrs=SplitChars(e.getAttribute("ws-attr-holes"), [" "], 1);
    e.removeAttribute("ws-attr-holes");
    for(const attrName of holeAttrs){
      let _4;
      const s=e.getAttribute(attrName);
      let m=null;
      let lastIndex=0;
      const res=[];
      while(m=re.exec(s),m!==null)
        {
          const textBefore=string(s, Some(lastIndex), Some((re.lastIndex-get(m, 0).length|0)-1|0));
          lastIndex=re.lastIndex;
          res.push([textBefore, get(m, 1)]);
        }
      const finalText=string(s, Some(lastIndex), null);
      re.lastIndex=0;
      const value=foldBack((_5, _6) =>(((t) => {
        const textBefore_1=t[0];
        const holeName=t[1];
        return(t_1) => {
          const textAfter=t_1[0];
          const views=t_1[1];
          let o=null;
          const m_1=[fw.TryGetValue(holeName, {get:() => o, set:(v) => {
            o=v;
          }}), o];
          const holeContent=m_1[0]?m_1[1].AsChoiceView:Choice1Of2("");
          return holeContent.$==1?[textBefore_1, FSharpList.Cons(textAfter==""?holeContent.$0:Map_1((s_5) => s_5+textAfter, holeContent.$0), views)]:[textBefore_1+holeContent.$0+textAfter, views];
        };
      })(_5))(_6), res, [finalText, FSharpList.Empty]);
      if(value[1].$==1){
        if(value[1].$1.$==1){
          if(value[1].$1.$1.$==1){
            if(value[1].$1.$1.$1.$==0){
              const s_1=value[0];
              _4=Dynamic_1(attrName, Map3((_5, _6, _7) => s_1+_5+_6+_7, value[1].$0, value[1].$1.$0, value[1].$1.$1.$0));
            }
            else {
              const s_2=value[0];
              _4=Dynamic_1(attrName, Map_1((vs) => s_2+concat("", vs), Sequence(value[1])));
            }
          }
          else {
            const s_3=value[0];
            _4=Dynamic_1(attrName, Map2((_5, _6) => s_3+_5+_6, value[1].$0, value[1].$1.$0));
          }
        }
        else if(value[0]=="")_4=Dynamic_1(attrName, value[1].$0);
        else {
          const s_4=value[0];
          _4=Dynamic_1(attrName, Map_1((v) => s_4+v, value[1].$0));
        }
      }
      else _4=Attr.Create(attrName, value[0]);
      addAttr(e, _4);
    }
  });
  const R=afterRender.length==0?Some(() => {
    wsdomHandling();
  }):Some((el_1) => {
    wsdomHandling();
    iter((f) => {
      f(el_1);
    }, afterRender);
  });
  const _2=els;
  const _3=!Equals(els, null)&&els.length===1&&(get(els, 0)instanceof Node&&(get(els, 0)instanceof Element&&(_1=get(els, 0),true)))?Some(_1):null;
  return[DeleteEmptyFields({
    Els:_2, 
    Dirty:true, 
    Holes:holes, 
    Attrs:attrs, 
    Render:R?R.$0:void 0, 
    El:_3?_3.$0:void 0
  }, ["Render", "El"]), TreeReduce(Const(void 0), Map2Unit, updates)];
}
function GlobalHoles(){
  return _c_3.GlobalHoles;
}
function FakeRootSingle(el){
  el.removeAttribute("ws-template");
  const m=el.getAttribute("ws-replace");
  if(!(m==null)){
    el.removeAttribute("ws-replace");
    const m_1=el.parentNode;
    if(!Equals(m_1, null)){
      const n=globalThis.document.createElement(el.tagName);
      n.setAttribute("ws-replace", m);
      m_1.replaceChild(n, el);
    }
  }
  const fakeroot=globalThis.document.createElement("div");
  fakeroot.appendChild(el);
  return fakeroot;
}
function FakeRoot(parent){
  const fakeroot=globalThis.document.createElement("div");
  while(parent.hasChildNodes())
    fakeroot.appendChild(parent.firstChild);
  return fakeroot;
}
function FakeRootFromHTMLTemplate(parent){
  const fakeroot=globalThis.document.createElement("div");
  const content=parent.content;
  for(let i=0, _1=content.childNodes.length-1|0;i<=_1;i++)fakeroot.appendChild(content.childNodes[i].cloneNode(true));
  return fakeroot;
}
function TextHoleRE(){
  return _c_3.TextHoleRE;
}
function foreachNotPreservedwsDOM(selector, f){
  IterSelectorDoc(selector, (p) => {
    if(p.closest("[ws-preserve]")==null)f(p);
  });
}
class View { }
class ConcreteVar extends Var {
  isConst;
  current;
  snap;
  view;
  id;
  get View(){
    return this.view;
  }
  Update(f){
    this.Set(f(this.Get()));
  }
  Set(v){
    if(this.isConst)(((_1) => _1("WebSharper.UI: invalid attempt to change value of a Var after calling SetFinal"))((s) => {
      console.log(s);
    }));
    else {
      Obsolete(this.snap);
      this.current=v;
      this.snap={s:Ready(v, [])};
    }
  }
  Get(){
    return this.current;
  }
  SetFinal(v){
    if(this.isConst)(((_1) => _1("WebSharper.UI: invalid attempt to change value of a Var after calling SetFinal"))((s) => {
      console.log(s);
    }));
    else {
      Obsolete(this.snap);
      this.isConst=true;
      this.current=v;
      this.snap={s:Forever(v)};
    }
  }
  UpdateMaybe(f){
    const m=f(this.Get());
    if(m!=null&&m.$==1)this.Set(m.$0);
  }
  constructor(isConst, initSnap, initValue){
    super();
    this.isConst=isConst;
    this.current=initValue;
    this.snap=initSnap;
    this.view=() => this.snap;
    this.id=Int();
  }
}
function Map_2(fn, sn){
  const m=sn.s;
  if(m!=null&&m.$==0)return{s:Forever(fn(m.$0))};
  else {
    const res={s:Waiting([], [])};
    When(sn, (a) => {
      MarkDone(res, sn, fn(a));
    }, res);
    return res;
  }
}
function WhenObsoleteRun(snap, obs){
  const m=snap.s;
  if(m==null)obs();
  else m!=null&&m.$==2?m.$1.push(obs):m!=null&&m.$==3?m.$1.push(obs):void 0;
}
function When(snap, avail, obs){
  const m=snap.s;
  if(m==null)Obsolete(obs);
  else m!=null&&m.$==2?(EnqueueSafe(m.$1, obs),avail(m.$0)):m!=null&&m.$==3?(m.$0.push(avail),EnqueueSafe(m.$1, obs)):avail(m.$0);
}
function MarkDone(res, sn, v){
  const _1=sn.s;
  if(_1!=null&&_1.$==0)MarkForever(res, v);
  else MarkReady(res, v);
}
function WhenRun(snap, avail, obs){
  const m=snap.s;
  if(m==null)obs();
  else m!=null&&m.$==2?(m.$1.push(obs),avail(m.$0)):m!=null&&m.$==3?(m.$0.push(avail),m.$1.push(obs)):avail(m.$0);
}
function EnqueueSafe(q, x){
  q.push(x);
  if(q.length%20===0){
    const qcopy=q.slice(0);
    Clear(q);
    for(let i=0, _1=qcopy.length-1|0;i<=_1;i++){
      const o=get(qcopy, i);
      if(typeof o=="object")(((sn) => {
        if(sn.s)q.push(sn);
      })(o));
      else(((f) => {
        q.push(f);
      })(o));
    }
  }
}
function MarkForever(sn, v){
  const m=sn.s;
  if(m!=null&&m.$==3){
    sn.s=Forever(v);
    const qa=m.$0;
    for(let i=0, _1=qa.length-1|0;i<=_1;i++)(get(qa, i))(v);
  }
}
function MarkReady(sn, v){
  const m=sn.s;
  if(m!=null&&m.$==3){
    sn.s=Ready(v, m.$1);
    const qa=m.$0;
    for(let i=0, _1=qa.length-1|0;i<=_1;i++)(get(qa, i))(v);
  }
}
function Map2Unit_1(sn1, sn2){
  const _1=sn1.s;
  const _2=sn2.s;
  if(_1!=null&&_1.$==0)return _2!=null&&_2.$==0?{s:Forever(void 0)}:sn2;
  else if(_2!=null&&_2.$==0)return sn1;
  else {
    const res={s:Waiting([], [])};
    const cont=() => {
      const m=res.s;
      if(!(m!=null&&m.$==0||m!=null&&m.$==2)){
        const _3=ValueAndForever(sn1);
        const _4=ValueAndForever(sn2);
        if(_3!=null&&_3.$==1)if(_4!=null&&_4.$==1)if(_3.$0[1]&&_4.$0[1])MarkForever(res, void 0);
        else MarkReady(res, void 0);
      }
    };
    When(sn1, cont, res);
    When(sn2, cont, res);
    return res;
  }
}
function Join_1(snap){
  const res={s:Waiting([], [])};
  When(snap, (x) => {
    const y=x();
    When(y, (v) => {
      let _1;
      const _2=y.s;
      if(_2!=null&&_2.$==0){
        const _3=snap.s;
        _1=_3!=null&&_3.$==0;
      }
      else _1=false;
      if(_1)MarkForever(res, v);
      else MarkReady(res, v);
    }, res);
  }, res);
  return res;
}
function Copy(sn){
  const m=sn.s;
  if(m==null)return sn;
  else if(m!=null&&m.$==2){
    const res={s:Ready(m.$0, [])};
    WhenObsolete(sn, res);
    return res;
  }
  else if(m!=null&&m.$==3){
    const res_1={s:Waiting([], [])};
    When(sn, (v) => {
      MarkDone(res_1, sn, v);
    }, res_1);
    return res_1;
  }
  else return sn;
}
function Map3_1(fn, sn1, sn2, sn3){
  const _1=sn1.s;
  const _2=sn2.s;
  const _3=sn3.s;
  if(_1!=null&&_1.$==0)return _2!=null&&_2.$==0?_3!=null&&_3.$==0?{s:Forever(fn(_1.$0, _2.$0, _3.$0))}:Map3Opt1(fn, _1.$0, _2.$0, sn3):_3!=null&&_3.$==0?Map3Opt2(fn, _1.$0, _3.$0, sn2):Map3Opt3(fn, _1.$0, sn2, sn3);
  else if(_2!=null&&_2.$==0)return _3!=null&&_3.$==0?Map3Opt4(fn, _2.$0, _3.$0, sn1):Map3Opt5(fn, _2.$0, sn1, sn3);
  else if(_3!=null&&_3.$==0)return Map3Opt6(fn, _3.$0, sn1, sn2);
  else {
    const res={s:Waiting([], [])};
    const cont=() => {
      const m=res.s;
      if(!(m!=null&&m.$==0||m!=null&&m.$==2)){
        const _4=ValueAndForever(sn1);
        const _5=ValueAndForever(sn2);
        const _6=ValueAndForever(sn3);
        if(_4!=null&&_4.$==1)if(_5!=null&&_5.$==1)if(_6!=null&&_6.$==1)if(_4.$0[1]&&_5.$0[1]&&_6.$0[1])MarkForever(res, fn(_4.$0[0], _5.$0[0], _6.$0[0]));
        else MarkReady(res, fn(_4.$0[0], _5.$0[0], _6.$0[0]));
      }
    };
    When(sn1, cont, res);
    When(sn2, cont, res);
    When(sn3, cont, res);
    return res;
  }
}
function Sequence_1(snaps){
  const snaps_1=ofSeq(snaps);
  if(snaps_1.length==0)return{s:Forever([])};
  else {
    const res={s:Waiting([], [])};
    let w=snaps_1.length-1|0;
    const cont=() => {
      if(w===0){
        const vs=map((s) => {
          const m=s.s;
          return m!=null&&m.$==0?m.$0:m!=null&&m.$==2?m.$0:FailWith("value not found by View.Sequence");
        }, snaps_1);
        if(forall((s) => {
          const _1=s.s;
          return _1!=null&&_1.$==0;
        }, snaps_1))MarkForever(res, vs);
        else MarkReady(res, vs);
      }
      else w=w-1|0;
    };
    iter((s) => {
      When(s, cont, res);
    }, snaps_1);
    return res;
  }
}
function Map2_1(fn, sn1, sn2){
  const _1=sn1.s;
  const _2=sn2.s;
  if(_1!=null&&_1.$==0)return _2!=null&&_2.$==0?{s:Forever(fn(_1.$0, _2.$0))}:Map2Opt1(fn, _1.$0, sn2);
  else if(_2!=null&&_2.$==0)return Map2Opt2(fn, _2.$0, sn1);
  else {
    const res={s:Waiting([], [])};
    const cont=() => {
      const m=res.s;
      if(!(m!=null&&m.$==0||m!=null&&m.$==2)){
        const _3=ValueAndForever(sn1);
        const _4=ValueAndForever(sn2);
        if(_3!=null&&_3.$==1)if(_4!=null&&_4.$==1)if(_3.$0[1]&&_4.$0[1])MarkForever(res, fn(_3.$0[0], _4.$0[0]));
        else MarkReady(res, fn(_3.$0[0], _4.$0[0]));
      }
    };
    When(sn1, cont, res);
    When(sn2, cont, res);
    return res;
  }
}
function ValueAndForever(snap){
  const m=snap.s;
  return m!=null&&m.$==0?Some([m.$0, true]):m!=null&&m.$==2?Some([m.$0, false]):null;
}
function WhenObsolete(snap, obs){
  const m=snap.s;
  if(m==null)Obsolete(obs);
  else m!=null&&m.$==2?EnqueueSafe(m.$1, obs):m!=null&&m.$==3?EnqueueSafe(m.$1, obs):void 0;
}
function Map3Opt1(fn, x, y, sn3){
  return Map_2((z) => fn(x, y, z), sn3);
}
function Map3Opt2(fn, x, z, sn2){
  return Map_2((y) => fn(x, y, z), sn2);
}
function Map3Opt3(fn, x, sn2, sn3){
  return Map2_1((_1, _2) => fn(x, _1, _2), sn2, sn3);
}
function Map3Opt4(fn, y, z, sn1){
  return Map_2((x) => fn(x, y, z), sn1);
}
function Map3Opt5(fn, y, sn1, sn3){
  return Map2_1((_1, _2) => fn(_1, y, _2), sn1, sn3);
}
function Map3Opt6(fn, z, sn1, sn2){
  return Map2_1((_1, _2) => fn(_1, _2, z), sn1, sn2);
}
function Map2Opt1(fn, x, sn2){
  return Map_2((y) => fn(x, y), sn2);
}
function Map2Opt2(fn, y, sn1){
  return Map_2((x) => fn(x, y), sn1);
}
class T extends Object_1 {
  s;
  c;
  n;
  d;
  e;
  MoveNext(){
    const m=this.n(this);
    this.e=m?1:2;
    return m;
  }
  get Current(){
    return this.e===1?this.c:NoCurrent(this.e===2);
  }
  Dispose(){
    if(this.d)this.d(this);
  }
  constructor(s, c, n, d){
    super();
    this.s=s;
    this.c=c;
    this.n=n;
    this.d=d;
    this.e=0;
  }
}
class Attr {
  static Concat(xs){
    const x=ofSeqNonCopying(xs);
    return TreeReduce(EmptyAttr(), (_1, _2) => AppendTree(_1, _2), x);
  }
  static HandlerImpl(event, q){
    return Attr.A3((el) => {
      el.addEventListener(event, (o) =>(q(el))(o), false);
    });
  }
  static Create(name, value){
    return Attr.A3((el) => {
      el.setAttribute(name, value);
    });
  }
  static A2(Item1, Item2){
    return Create_1(Attr, {
      $:2, 
      $0:Item1, 
      $1:Item2
    });
  }
  static A4(onAfterRender){
    return Create_1(Attr, {$:4, $0:onAfterRender});
  }
  static A3(init_2){
    return Create_1(Attr, {$:3, $0:init_2});
  }
  static A1(Item){
    return Create_1(Attr, {$:1, $0:Item});
  }
  $;
  $0;
  $1;
}
function TryParse(s, r){
  return TryParse_2(s, -2147483648, 2147483647, r);
}
function alreadyAdded(){
  throw new ArgumentException("An item with the same key has already been added.", null, null);
}
function notPresent(key){
  throw new KeyNotFoundException("The given key '"+toStr(key)+"' was not present in the dictionary.");
}
function CreateUnchecked(y, mo, d, h, m, s, ms){
  const d_1=new Date(y, mo-1, d, h, m, s, ms);
  if(y<100)d_1.setFullYear(y);
  return d_1.getTime();
}
function TryParseTo(s, res){
  const m=TryParse_1(s);
  return m!=null&&m.$==1?(res.set(m.$0),true):(res.set(CreateUnchecked(1, 1, 1, 0, 0, 0, 0)),false);
}
function TryParse_1(s){
  const d=Date.parse(s);
  return isNaN(d)?null:Some(d);
}
class DocElemNode {
  Attr;
  Children;
  Delimiters;
  El;
  ElKey;
  Render;
  Equals(o){
    return this.ElKey===o.ElKey;
  }
  GetHashCode(){
    return this.ElKey;
  }
  static New(Attr_1, Children_1, Delimiters, El, ElKey, Render){
    const _1={
      Attr:Attr_1, 
      Children:Children_1, 
      El:El, 
      ElKey:ElKey
    };
    SetOptional(_1, "Delimiters", Delimiters);
    SetOptional(_1, "Render", Render);
    return Create_1(DocElemNode, _1);
  }
}
function Int(){
  set_counter(counter()+1|0);
  return counter();
}
function set_counter(_1){
  _c_5.counter=_1;
}
function counter(){
  return _c_5.counter;
}
function Ready(Item1, Item2){
  return{
    $:2, 
    $0:Item1, 
    $1:Item2
  };
}
function Forever(Item){
  return{$:0, $0:Item};
}
function Waiting(Item1, Item2){
  return{
    $:3, 
    $0:Item1, 
    $1:Item2
  };
}
function mapInPlace(f, arr){
  for(let i=0, _1=arr.length-1|0;i<=_1;i++)arr[i]=f(arr[i]);
  return arr;
}
function ofSeqNonCopying(xs){
  if(xs instanceof Array)return xs;
  else if(xs instanceof FSharpList)return ofList(xs);
  else if(xs===null)return[];
  else {
    const q=[];
    const o=Get(xs);
    try {
      while(o.MoveNext())
        q.push(o.Current);
      return q;
    }
    finally {
      if(typeof o=="object"&&isIDisposable(o))o.Dispose();
    }
  }
}
function TreeReduce(defaultValue, reduction, array){
  const l=array.length;
  function loop(off){
    return(len) => {
      switch(len<=0?0:len===1?off>=0&&off<l?1:2:2){
        case 0:
          return defaultValue;
        case 1:
          return get(array, off);
        case 2:
          const l2=len/2>>0;
          return reduction((loop(off))(l2), (loop(off+l2|0))(len-l2|0));
      }
    };
  }
  return(loop(0))(l);
}
function MapTreeReduce(mapping, defaultValue, reduction, array){
  const l=array.length;
  function loop(off){
    return(len) => {
      switch(len<=0?0:len===1?off>=0&&off<l?1:2:2){
        case 0:
          return defaultValue;
        case 1:
          return mapping(get(array, off));
        case 2:
          const l2=len/2>>0;
          return reduction((loop(off))(l2), (loop(off+l2|0))(len-l2|0));
      }
    };
  }
  return(loop(0))(l);
}
function CreateEmbedNode(){
  return{Current:null, Dirty:false};
}
function UpdateEmbedNode(node, upd){
  node.Current=upd;
  node.Dirty=true;
}
function CreateRunState(parent, doc){
  return New_2(get_Empty_1(), CreateElemNode(parent, EmptyAttr(), doc));
}
function PerformAnimatedUpdate(childrenOnly, st, doc){
  return get_UseAnimations()?Delay(() => {
    const cur=FindAll(doc);
    const change=ComputeChangeAnim(st, cur);
    const enter=ComputeEnterAnim(st, cur);
    return Bind_1(Play(Append(change, ComputeExitAnim(st, cur))), () => Bind_1(SyncElemNodesNextFrame(childrenOnly, st), () => Bind_1(Play(enter), () => {
      st.PreviousNodes=cur;
      return Return(void 0);
    })));
  }):SyncElemNodesNextFrame(childrenOnly, st);
}
function PerformSyncUpdate(childrenOnly, st, doc){
  const cur=FindAll(doc);
  SyncElemNode(childrenOnly, st.Top);
  st.PreviousNodes=cur;
}
function CreateElemNode(el, attr, children){
  LinkElement(el, children);
  const attr_1=Insert(el, attr);
  return DocElemNode.New(attr_1, children, null, el, Int(), GetOptional(attr_1.OnAfterRender));
}
function LinkElement(el, children){
  InsertDoc(el, children, null);
}
function InsertBeforeDelim(afterDelim, doc){
  const p=afterDelim.parentNode;
  const before=globalThis.document.createTextNode("");
  p.insertBefore(before, afterDelim);
  LinkPrevElement(afterDelim, doc);
  return before;
}
function SyncElemNodesNextFrame(childrenOnly, st){
  if(BatchUpdatesEnabled()){
    const c=(ok) => {
      requestAnimationFrame(() => {
        SyncElemNode(childrenOnly, st.Top);
        ok();
      });
    };
    return FromContinuations((_1, _2, _3) => c.apply(null, [_1, _2, _3]));
  }
  else {
    SyncElemNode(childrenOnly, st.Top);
    return Return(void 0);
  }
}
function ComputeExitAnim(st, cur){
  return Concat(map((n) => GetExitAnim(n.Attr), ToArray(Except(cur, Filter((n) => HasExitAnim(n.Attr), st.PreviousNodes)))));
}
function ComputeEnterAnim(st, cur){
  const x=Filter((n) => HasEnterAnim(n.Attr), cur);
  return Concat(map((n) => GetEnterAnim(n.Attr), ToArray(Except(st.PreviousNodes, x))));
}
function ComputeChangeAnim(st, cur){
  const f=(n) => HasChangeAnim(n.Attr);
  const relevant=(a) => Filter(f, a);
  return Concat(map((n) => GetChangeAnim(n.Attr), ToArray(Intersect(relevant(st.PreviousNodes), relevant(cur)))));
}
function SyncElemNode(childrenOnly, el){
  !childrenOnly?SyncElement(el):void 0;
  Sync(el.Children);
  AfterRender(el);
}
function CreateTextNode(){
  return{
    Text:globalThis.document.createTextNode(""), 
    Dirty:false, 
    Value:""
  };
}
function UpdateTextNode(n, t){
  n.Value=t;
  n.Dirty=true;
}
function InsertDoc(parent, doc, pos){
  while(true)
    {
      if(doc!=null&&doc.$==1){
        const e=doc.$0;
        return InsertNode(parent, e.El, pos);
      }
      else if(doc!=null&&doc.$==2){
        const d=doc.$0;
        d.Dirty=false;
        doc=d.Current;
      }
      else if(doc==null)return pos;
      else if(doc!=null&&doc.$==4){
        const t=doc.$0;
        return InsertNode(parent, t.Text, pos);
      }
      else if(doc!=null&&doc.$==5){
        const t_1=doc.$0;
        return InsertNode(parent, t_1, pos);
      }
      else if(doc!=null&&doc.$==6)return foldBack((_1, _2) =>((((parent_1) =>(el) =>(pos_1) => el==null||el.constructor===Object?InsertDoc(parent_1, el, pos_1):InsertNode(parent_1, el, pos_1))(parent))(_1))(_2), doc.$0.Els, pos);
      else {
        const b=doc.$1;
        const a=doc.$0;
        doc=a;
        pos=InsertDoc(parent, b, pos);
      }
    }
}
function LinkPrevElement(el, children){
  InsertDoc(el.parentNode, children, el);
}
function SyncElement(el){
  function hasDirtyChildren(el_1){
    function dirty(doc){
      while(true)
        {
          if(doc!=null&&doc.$==0){
            const b=doc.$1;
            const a=doc.$0;
            if(dirty(a))return true;
            else doc=b;
          }
          else if(doc!=null&&doc.$==2){
            const d=doc.$0;
            if(d.Dirty)return true;
            else doc=d.Current;
          }
          else if(doc!=null&&doc.$==6){
            const t=doc.$0;
            return t.Dirty||exists(hasDirtyChildren, t.Holes);
          }
          else return false;
        }
    }
    return dirty(el_1.Children);
  }
  Sync_1(el.El, el.Attr);
  if(hasDirtyChildren(el))DoSyncElement(el);
}
function Sync(doc){
  while(true)
    {
      if(doc!=null&&doc.$==1)return SyncElemNode(false, doc.$0);
      else if(doc!=null&&doc.$==2){
        const n=doc.$0;
        doc=n.Current;
      }
      else if(doc==null)return;
      else if(doc!=null&&doc.$==5)return;
      else if(doc!=null&&doc.$==4){
        const d=doc.$0;
        return d.Dirty?(d.Text.nodeValue=d.Value,d.Dirty=false):void 0;
      }
      else if(doc!=null&&doc.$==6){
        const t=doc.$0;
        iter((h) => {
          SyncElemNode(false, h);
        }, t.Holes);
        iter((t_1) => {
          Sync_1(t_1[0], t_1[1]);
        }, t.Attrs);
        return AfterRender(t);
      }
      else {
        const b=doc.$1;
        const a=doc.$0;
        Sync(a);
        doc=b;
      }
    }
}
function AfterRender(el){
  const m=GetOptional(el.Render);
  if(m!=null&&m.$==1){
    m.$0(el.El);
    SetOptional(el, "Render", null);
  }
}
function InsertNode(parent, node, pos){
  InsertAt(parent, pos, node);
  return node;
}
function DoSyncElement(el){
  const m=GetOptional(el.Delimiters);
  const parent=m==null?el.El:m.$0[1].parentNode;
  function ins(doc, pos){
    while(true)
      {
        if(doc!=null&&doc.$==1)return doc.$0.El;
        else if(doc!=null&&doc.$==2){
          const d=doc.$0;
          if(d.Dirty){
            d.Dirty=false;
            return InsertDoc(parent, d.Current, pos);
          }
          else doc=d.Current;
        }
        else if(doc==null)return pos;
        else if(doc!=null&&doc.$==4)return doc.$0.Text;
        else if(doc!=null&&doc.$==5)return doc.$0;
        else if(doc!=null&&doc.$==6){
          const t=doc.$0;
          if(t.Dirty)t.Dirty=false;
          return foldBack((_2, _3) => _2==null||_2.constructor===Object?ins(_2, _3):_2, t.Els, pos);
        }
        else {
          const b=doc.$1;
          const a=doc.$0;
          doc=a;
          pos=ins(b, pos);
        }
      }
  }
  Iter((e) => {
    RemoveNode(parent, e);
  }, Except_2(DocChildren(el), Children(parent, GetOptional(el.Delimiters))));
  const _1=el.Children;
  const m_1=GetOptional(el.Delimiters);
  ins(_1, m_1!=null&&m_1.$==1?m_1.$0[1]:null);
}
class ArgumentException extends Error {
  paramName;
  constructor(message, paramName, innerExn){
    super((message==null?"Value does not fall within the expected range.":message)+(paramName==null?"":" (Parameter '"+paramName+"')"));
    this.inner=innerExn;
    this.paramName=paramName;
  }
}
class Elt_1 extends Doc {
  docNode_1;
  updates_1;
  elt;
  rvUpdates;
  static New_1(el, attr, children){
    const node=CreateElemNode(el, attr, children.docNode);
    const rvUpdates=Updates.Create(children.updates);
    return new Elt_1(ElemDoc(node), Map2Unit(Updates_1(node.Attr), rvUpdates.v), el, rvUpdates);
  }
  static TreeNode(tree, updates){
    const rvUpdates=Updates.Create(updates);
    const x=map((_1) => Updates_1(_1[1]), tree.Attrs);
    return new Elt_1(TreeDoc(tree), Map2Unit(TreeReduce(Const(void 0), Map2Unit, x), rvUpdates.v), get(tree.Els, 0), rvUpdates);
  }
  constructor(docNode, updates, elt, rvUpdates){
    super(docNode, updates);
    this.docNode_1=docNode;
    this.updates_1=updates;
    this.elt=elt;
    this.rvUpdates=rvUpdates;
  }
}
class IndexOutOfRangeException extends Error {
  constructor(message){
    super(message==null?"Index was outside the bounds of the array.":message);
  }
}
let _c_3=Lazy((_i) => class $StartupCode_Templates {
  static {
    _c_3=_i(this);
  }
  static RenderedFullDocTemplate;
  static TextHoleRE;
  static GlobalHoles;
  static LocalTemplatesLoaded;
  static LoadedTemplates;
  static {
    this.LoadedTemplates=new Dictionary("New");
    this.LocalTemplatesLoaded=false;
    this.GlobalHoles=new Dictionary("New");
    this.TextHoleRE="\\${([^}]+)}";
    this.RenderedFullDocTemplate=null;
  }
});
function convertTextNode(n){
  let m=null;
  let li=0;
  const s=n.textContent;
  const strRE=new RegExp(TextHoleRE(), "g");
  while(m=strRE.exec(s),m!==null)
    {
      n.parentNode.insertBefore(globalThis.document.createTextNode(string(s, Some(li), Some((strRE.lastIndex-get(m, 0).length|0)-1|0))), n);
      li=strRE.lastIndex;
      const hole=globalThis.document.createElement("span");
      hole.setAttribute("ws-replace", get(m, 1).toLowerCase());
      n.parentNode.insertBefore(hole, n);
    }
  strRE.lastIndex=0;
  n.textContent=string(s, Some(li), null);
}
function failNotLoaded(name){
  console.warn("Instantiating non-loaded template", name);
}
function fillTextHole(instance, fillWith, templateName){
  const m=instance.querySelector("[ws-replace]");
  return Equals(m, null)?(console.warn("Filling non-existent text hole", templateName),null):(m.parentNode.replaceChild(globalThis.document.createTextNode(fillWith), m),Some(m.getAttribute("ws-replace")));
}
function removeHolesExcept(instance, dontRemove){
  const run_1=(attrName) => {
    foreachNotPreserved(instance, "["+attrName+"]", (e) => {
      if(!dontRemove.Contains(e.getAttribute(attrName)))e.removeAttribute(attrName);
    });
  };
  run_1("ws-attr");
  run_1("ws-onafterrender");
  run_1("ws-var");
  foreachNotPreserved(instance, "[ws-hole]", (e) => {
    if(!dontRemove.Contains(e.getAttribute("ws-hole"))){
      e.removeAttribute("ws-hole");
      while(e.hasChildNodes())
        e.removeChild(e.lastChild);
    }
  });
  foreachNotPreserved(instance, "[ws-replace]", (e) => {
    if(!dontRemove.Contains(e.getAttribute("ws-replace")))e.parentNode.removeChild(e);
  });
  foreachNotPreserved(instance, "[ws-on]", (e) => {
    e.setAttribute("ws-on", concat(" ", filter((x) => dontRemove.Contains(get(SplitChars(x, [":"], 1), 1)), SplitChars(e.getAttribute("ws-on"), [" "], 1))));
  });
  foreachNotPreserved(instance, "[ws-attr-holes]", (e) => {
    const holeAttrs=SplitChars(e.getAttribute("ws-attr-holes"), [" "], 1);
    for(const attrName of holeAttrs){
      const this_1=new RegExp(TextHoleRE(), "g");
      e.setAttribute(attrName, e.getAttribute(attrName).replace(this_1, (_1, _2) => dontRemove.Contains(_2)?_1:""));
    }
  });
}
function fillInstanceAttrs(instance, fillWith){
  convertAttrs(fillWith);
  const name=fillWith.nodeName.toLowerCase();
  const m=instance.querySelector("[ws-attr="+name+"]");
  if(Equals(m, null))console.warn("Filling non-existent attr hole", name);
  else {
    m.removeAttribute("ws-attr");
    for(let i=0, _1=fillWith.attributes.length-1|0;i<=_1;i++){
      const a=fillWith.attributes.item(i);
      if(a.name=="class"&&m.hasAttribute("class"))m.setAttribute("class", m.getAttribute("class")+" "+a.nodeValue);
      else m.setAttribute(a.name, a.nodeValue);
    }
  }
}
function mapHoles(t, mappings){
  const run_1=(attrName) => {
    foreachNotPreserved(t, "["+attrName+"]", (e) => {
      let o=null;
      const m=[mappings.TryGetValue(e.getAttribute(attrName).toLowerCase(), {get:() => o, set:(v) => {
        o=v;
      }}), o];
      if(m[0])e.setAttribute(attrName, m[1]);
    });
  };
  run_1("ws-hole");
  run_1("ws-replace");
  run_1("ws-attr");
  run_1("ws-onafterrender");
  run_1("ws-var");
  foreachNotPreserved(t, "[ws-on]", (e) => {
    e.setAttribute("ws-on", concat(" ", map((x) => {
      const a=SplitChars(x, [":"], 1);
      let o=null;
      const m=[mappings.TryGetValue(get(a, 1), {get:() => o, set:(v) => {
        o=v;
      }}), o];
      return m[0]?get(a, 0)+":"+m[1]:x;
    }, SplitChars(e.getAttribute("ws-on"), [" "], 1))));
  });
  foreachNotPreserved(t, "[ws-attr-holes]", (e) => {
    const holeAttrs=SplitChars(e.getAttribute("ws-attr-holes"), [" "], 1);
    for(const attrName of holeAttrs)e.setAttribute(attrName, fold((_1, _2) => {
      const a=KeyValue(_2);
      return _1.replace(new RegExp("\\${"+a[0]+"}", "ig"), "${"+a[1]+"}");
    }, e.getAttribute(attrName), mappings));
  });
}
function fill(fillWith, p, n){
  while(true)
    if(fillWith.hasChildNodes())n=p.insertBefore(fillWith.lastChild, n);
    else return;
}
function convertAttrs(el){
  const attrs=el.attributes;
  const toRemove=[];
  const events=[];
  const holedAttrs=[];
  for(let i=0, _1=attrs.length-1|0;i<=_1;i++){
    const a=attrs.item(i);
    if(StartsWith(a.nodeName, "ws-on")&&a.nodeName!="ws-onafterrender"&&a.nodeName!="ws-on"){
      toRemove.push(a.nodeName);
      events.push(string(a.nodeName, Some("ws-on".length), null)+":"+a.nodeValue.toLowerCase());
    }
    else if(!StartsWith(a.nodeName, "ws-")&&(new RegExp(TextHoleRE())).test(a.nodeValue)){
      const this_1=new RegExp(TextHoleRE(), "g");
      a.nodeValue=a.nodeValue.replace(this_1, (_2, _3) =>"${"+_3.toLowerCase()+"}");
      holedAttrs.push(a.nodeName);
    }
  }
  if(!(events.length==0))el.setAttribute("ws-on", concat(" ", events));
  if(!(holedAttrs.length==0))el.setAttribute("ws-attr-holes", concat(" ", holedAttrs));
  const lowercaseAttr=(name) => {
    const m=el.getAttribute(name);
    if(m==null){ }
    else el.setAttribute(name, m.toLowerCase());
  };
  lowercaseAttr("ws-hole");
  lowercaseAttr("ws-replace");
  lowercaseAttr("ws-attr");
  lowercaseAttr("ws-onafterrender");
  lowercaseAttr("ws-var");
  iter((a_1) => {
    el.removeAttribute(a_1);
  }, toRemove);
}
function string(source, start, finish){
  if(start==null){
    if(finish!=null&&finish.$==1){
      const f=finish.$0;
      return f<0?"":source.slice(0, f+1|0);
    }
    else return"";
  }
  else if(finish==null)return source.slice(start.$0);
  else {
    const f_1=finish.$0;
    return f_1<0?"":source.slice(start.$0, f_1+1|0);
  }
}
function get_UseAnimations(){
  return UseAnimations();
}
function Play(anim){
  return Delay(() => Bind_1(Run(() => { }, Actions(anim)), () => {
    Finalize(anim);
    return Return(void 0);
  }));
}
function Append(a, a_1){
  return Anim(Append_1(a.$0, a_1.$0));
}
function Run(k, anim){
  const dur=anim.Duration;
  if(dur===0)return Zero();
  else {
    const c=(ok) => {
      function loop(start){
        return(now) => {
          const t=now-start;
          anim.Compute(t);
          k();
          return t<=dur?void requestAnimationFrame((t_1) => {
            (loop(start))(t_1);
          }):ok();
        };
      }
      requestAnimationFrame((t) => {
        (loop(t))(t);
      });
    };
    return FromContinuations((_1, _2, _3) => c.apply(null, [_1, _2, _3]));
  }
}
function Anim(Item){
  return{$:0, $0:Item};
}
function Concat(xs){
  return Anim(Concat_1(map_1(List, xs)));
}
function get_Empty(){
  return Anim(Empty_1());
}
function BatchUpdatesEnabled(){
  return _c_4.BatchUpdatesEnabled;
}
function StartProcessor(procAsync){
  let st=0;
  function work(){
    return Delay(() => Bind_1(procAsync, () => {
      const m=st;
      return m===1?(st=0,Zero()):m===2?(st=1,work()):Zero();
    }));
  }
  return() => {
    const m=st;
    if(m===0){
      st=1;
      Start(work(), null);
    }
    else m===1?st=2:void 0;
  };
}
function New_1(DynElem, DynFlags, DynNodes, OnAfterRender_1){
  const _1={
    DynElem:DynElem, 
    DynFlags:DynFlags, 
    DynNodes:DynNodes
  };
  SetOptional(_1, "OnAfterRender", OnAfterRender_1);
  return _1;
}
function Obsolete(sn){
  let _1;
  const m=sn.s;
  if(!(m==null||(m!=null&&m.$==2?(_1=m.$1,false):m!=null&&m.$==3?(_1=m.$1,false):true))){
    sn.s=null;
    for(let i=0, _2=_1.length-1|0;i<=_2;i++){
      const o=get(_1, i);
      if(typeof o=="object")(((sn_1) => {
        Obsolete(sn_1);
      })(o));
      else o();
    }
  }
}
class BucketsEnumerator extends Object_1 {
  buckets;
  same;
  version;
  start;
  entries;
  hash;
  items;
  i;
  current;
  started;
  hasCurrent;
  MoveNext(){
    if(this.version()!==this.start)throw new InvalidOperationException("Collection was modified; enumeration operation may not execute.", null);
    let found=false;
    let next=true;
    while(next)
      {
        this.i=this.i+1|0;
        if(this.i<this.items.length){
          if(this.i===0){
            this.current=get(this.items, 0);
            found=true;
          }
          else {
            const bucket=this.buckets.get(this.hash);
            if(bucket!=null){
              const m=tryFind((x) => this.same.apply(null, [x, get(this.items, this.i)]), bucket);
              if(m==null){ }
              else {
                this.current=m.$0;
                found=true;
              }
            }
          }
          next=!found;
        }
        else {
          const entry=this.entries.next();
          if(entry.done)next=false;
          else {
            this.hash=entry.value[0];
            this.items=entry.value[1].slice();
            this.i=-1;
          }
        }
      }
    this.started=true;
    this.hasCurrent=found;
    return found;
  }
  get Current(){
    return this.hasCurrent?this.current:NoCurrent(this.started);
  }
  Dispose(){ }
  constructor(buckets, same, version){
    super();
    this.buckets=buckets;
    this.same=same;
    this.version=version;
    this.start=this.version();
    this.entries=this.buckets.entries();
    this.hash=0;
    this.items=[];
    this.i=0;
    this.current=void 0;
    this.started=false;
    this.hasCurrent=false;
  }
}
function NoCurrent(started){
  return started?FailWith("Enumeration already finished."):FailWith("Enumeration has not started. Call MoveNext.");
}
class Updates {
  c;
  s;
  v;
  static Create(v){
    let var_1=null;
    var_1=Updates.New(v, null, () => {
      let c=var_1.s;
      return c===null?(c=Copy(var_1.c()),var_1.s=c,WhenObsoleteRun(c, () => {
        var_1.s=null;
      }),c):c;
    });
    return var_1;
  }
  static New(Current, Snap, VarView){
    return Create_1(Updates, {
      c:Current, 
      s:Snap, 
      v:VarView
    });
  }
}
function Updates_1(dyn){
  return MapTreeReduce((x) => x.NChanged, Const(void 0), Map2Unit, dyn.DynNodes);
}
function AppendTree(a, b){
  if(a===null)return b;
  else if(b===null)return a;
  else {
    const x=Attr.A2(a, b);
    SetFlags(x, Flags(a)|Flags(b));
    return x;
  }
}
function EmptyAttr(){
  return _c_6.EmptyAttr;
}
function Insert(elem, tree){
  const nodes=[];
  const oar=[];
  function loop(node){
    while(true)
      {
        if(!(node===null)){
          if(node!=null&&node.$==1)return nodes.push(node.$0);
          else if(node!=null&&node.$==2){
            const b=node.$1;
            const a=node.$0;
            loop(a);
            node=b;
          }
          else return node!=null&&node.$==3?node.$0(elem):node!=null&&node.$==4?oar.push(node.$0):void 0;
        }
        else return;
      }
  }
  loop(tree);
  const arr=nodes.slice(0);
  return New_1(elem, Flags(tree), arr, oar.length===0?null:Some((el) => {
    iter_1((f) => {
      f(el);
    }, oar);
  }));
}
function Empty(e){
  return New_1(e, 0, [], null);
}
function SetFlags(a, f){
  a.flags=f;
}
function Flags(a){
  return a!==null&&a.hasOwnProperty("flags")?a.flags:0;
}
function Dynamic(view, set_1){
  return Attr.A1(new DynamicAttrNode(view, set_1));
}
function HasExitAnim(attr){
  const flag=2;
  return(attr.DynFlags&flag)===flag;
}
function GetExitAnim(dyn){
  return GetAnim(dyn, (_1, _2) => _1.NGetExitAnim(_2));
}
function HasEnterAnim(attr){
  const flag=1;
  return(attr.DynFlags&flag)===flag;
}
function GetEnterAnim(dyn){
  return GetAnim(dyn, (_1, _2) => _1.NGetEnterAnim(_2));
}
function HasChangeAnim(attr){
  const flag=4;
  return(attr.DynFlags&flag)===flag;
}
function GetChangeAnim(dyn){
  return GetAnim(dyn, (_1, _2) => _1.NGetChangeAnim(_2));
}
function GetAnim(dyn, f){
  return Concat(map((n) => f(n, dyn.DynElem), dyn.DynNodes));
}
function Sync_1(elem, dyn){
  iter((d) => {
    d.NSync(elem);
  }, dyn.DynNodes);
}
function concat(separator, strings){
  return ofSeq(strings).join(separator);
}
function SplitChars(s, sep, opts){
  return Split(s, new RegExp(sep==null||sep.length==0?"\\s":"["+RegexEscape(sep.join(""))+"]"), opts);
}
function StartsWith(t, s){
  return t.substring(0, s.length)==s;
}
function Split(s, pat, opts){
  return(opts&1)!==0?filter((x) => x!=="", (opts&2)!==0?map((x) => x.trim(), s.split(pat)):s.split(pat)):(opts&2)!==0?map((x) => x.trim(), s.split(pat)):s.split(pat);
}
function RegexEscape(s){
  return s.replace(new RegExp("[-\\/\\\\^$*+?.()|[\\]{}]", "g"), "\\$&");
}
function forall_2(f, s){
  return forall_1(f, protect(s));
}
function protect(s){
  return s==null?"":s;
}
class Attribute extends TemplateHole {
  name;
  fillWith;
  get Value(){
    return this.fillWith;
  }
  get Name(){
    return this.name;
  }
}
class Event extends TemplateHole {
  name;
  fillWith;
  get Value(){
    return this.fillWith;
  }
  get Name(){
    return this.name;
  }
}
function Handler(name, callback){
  return Attr.A3((el) => {
    el.addEventListener(name, (o) =>(callback(el))(o), false);
  });
}
function OnAfterRender(callback){
  return Attr.A4(callback);
}
function Dynamic_1(name, view){
  return Dynamic(view, (el) =>(v) => el.setAttribute(name, v));
}
function Value(var_1){
  return ValueWith(StringApply(), var_1);
}
function FloatValueUnchecked(var_1){
  return ValueWith(FloatApplyUnchecked(), var_1);
}
function Checked(var_1){
  return ValueWith(BoolCheckedApply(), var_1);
}
function DateTimeValue(var_1){
  return ValueWith(DateTimeApplyUnchecked(), var_1);
}
function FileValue(var_1){
  return ValueWith(FileApplyUnchecked(), var_1);
}
function StringListValue(var_1){
  return ValueWith(StringListApply(), var_1);
}
function ValueWith(bind, var_1){
  const p=bind(var_1);
  return AppendTree(Attr.A3(p[0]), DynamicCustom(p[1], p[2]));
}
function DynamicCustom(set_1, view){
  return Dynamic(view, set_1);
}
class EventQ extends TemplateHole {
  name;
  key;
  fillWith;
  get Value(){
    return this.fillWith;
  }
  get Name(){
    return this.name;
  }
}
class AfterRender_1 extends TemplateHole {
  name;
  fillWith;
  get Value(){
    return this.fillWith;
  }
  get Name(){
    return this.name;
  }
}
class AfterRenderQ extends TemplateHole {
  name;
  key;
  fillWith;
  get Value(){
    return this.fillWith;
  }
  get Name(){
    return this.name;
  }
}
function Choice1Of2(Item){
  return{$:0, $0:Item};
}
function Choice2Of2(Item){
  return{$:1, $0:Item};
}
class ValueCollection extends Object_1 {
  d;
  GetEnumerator(){
    return Get(map_1((kvp) => kvp.V, this.d));
  }
  [Symbol.iterator](){
    return IteratorOf(this.GetEnumerator());
  }
  constructor(d){
    super();
    this.d=d;
  }
}
function New_2(PreviousNodes, Top){
  return{PreviousNodes:PreviousNodes, Top:Top};
}
function get_Empty_1(){
  return NodeSet(new HashSet("New"));
}
function FindAll(doc){
  const q=[];
  function recF(recI, _1){
    while(true)
      switch(recI){
        case 0:
          if(_1!=null&&_1.$==0){
            const b=_1.$1;
            const a=_1.$0;
            recF(0, a);
            _1=b;
          }
          else if(_1!=null&&_1.$==1){
            const el=_1.$0;
            _1=el;
            recI=1;
          }
          else if(_1!=null&&_1.$==2){
            const em=_1.$0;
            _1=em.Current;
          }
          else if(_1!=null&&_1.$==6){
            const x=_1.$0.Holes;
            return(((a_1) =>(a_2) => {
              iter(a_1, a_2);
            })(loopEN))(x);
          }
          else return;
          break;
        case 1:
          q.push(_1);
          _1=_1.Children;
          recI=0;
          break;
      }
  }
  function loop(node){
    return recF(0, node);
  }
  function loopEN(el){
    return recF(1, el);
  }
  loop(doc);
  return NodeSet(new HashSet("FromEnumerable", q));
}
function NodeSet(Item){
  return{$:0, $0:Item};
}
function Filter(f, a){
  return NodeSet(Filter_1(f, a.$0));
}
function Except(a, a_1){
  return NodeSet(Except_1(a.$0, a_1.$0));
}
function ToArray(a){
  return ToArray_2(a.$0);
}
function Intersect(a, a_1){
  return NodeSet(Intersect_1(a.$0, a_1.$0));
}
function Delay(mk){
  return(c) => {
    try {
      (mk())(c);
    }
    catch(e){
      c.k(No(e));
    }
  };
}
function Bind_1(r, f){
  return checkCancel((c) => {
    r(New_3((a) => {
      if(a.$==0){
        const x=a.$0;
        scheduler().Fork(() => {
          try {
            (f(x))(c);
          }
          catch(e){
            c.k(No(e));
          }
        });
      }
      else scheduler().Fork(() => {
        c.k(a);
      });
    }, c.ct));
  });
}
function Zero(){
  return _c_9.Zero;
}
function Start(c, ctOpt){
  const d=(defCTS())[0];
  const ct=ctOpt==null?d:ctOpt.$0;
  scheduler().Fork(() => {
    if(!ct.c)c(New_3((a) => {
      if(a.$==1)UncaughtAsyncError(a.$0);
    }, ct));
  });
}
function Return(x){
  return(c) => {
    c.k(Ok(x));
  };
}
function scheduler(){
  return _c_9.scheduler;
}
function checkCancel(r){
  return(c) => {
    if(c.ct.c)cancel(c);
    else r(c);
  };
}
function defCTS(){
  return _c_9.defCTS;
}
function UncaughtAsyncError(e){
  console.log("WebSharper: Uncaught asynchronous exception", e);
}
function FromContinuations(subscribe){
  return(c) => {
    let continued=false;
    const once=(cont) => {
      if(continued)FailWith("A continuation provided by Async.FromContinuations was invoked multiple times");
      else {
        continued=true;
        scheduler().Fork(cont);
      }
    };
    subscribe((a) => {
      once(() => {
        c.k(Ok(a));
      });
    }, (e) => {
      once(() => {
        c.k(No(e));
      });
    }, (e) => {
      once(() => {
        c.k(Cc(e));
      });
    });
  };
}
function cancel(c){
  c.k(Cc(new OperationCanceledException(null, null, c.ct)));
}
function UseAnimations(){
  return _c_8.UseAnimations;
}
function Actions(a){
  return ConcatActions(choose((a_1) => a_1.$==1?Some(a_1.$0):null, ToArray_1(a.$0)));
}
function Finalize(a){
  iter((a_1) => {
    if(a_1.$==0)a_1.$0();
  }, ToArray_1(a.$0));
}
function ConcatActions(xs){
  const xs_1=ofSeqNonCopying(xs);
  const m=xs_1.length;
  if(m===0)return Const_1(void 0);
  else if(m===1)return get(xs_1, 0);
  else {
    const dur=max(map_1((anim) => anim.Duration, xs_1));
    const xs_2=map((x) => Prolong(dur, x), xs_1);
    return Def(dur, (t) => {
      iter((anim) => {
        anim.Compute(t);
      }, xs_2);
    });
  }
}
function List(a){
  return a.$0;
}
function Const_1(v){
  return Def(0, () => v);
}
function Def(d, f){
  return{Compute:f, Duration:d};
}
function Prolong(nextDuration, anim){
  const comp=anim.Compute;
  const dur=anim.Duration;
  const last=Create(() => anim.Compute(anim.Duration));
  return{Compute:(t) => t>=dur?last.f():comp(t), Duration:nextDuration};
}
let _c_4=Lazy((_i) => class Proxy {
  static {
    _c_4=_i(this);
  }
  static BatchUpdatesEnabled;
  static {
    this.BatchUpdatesEnabled=true;
  }
});
let _c_5=Lazy((_i) => class $StartupCode_Abbrev {
  static {
    _c_5=_i(this);
  }
  static counter;
  static {
    this.counter=0;
  }
});
let _c_6=Lazy((_i) => class Client {
  static {
    _c_6=_i(this);
  }
  static FloatApplyChecked;
  static FloatGetChecked;
  static FloatSetChecked;
  static FloatApplyUnchecked;
  static FloatGetUnchecked;
  static FloatSetUnchecked;
  static IntApplyChecked;
  static IntGetChecked;
  static IntSetChecked;
  static IntApplyUnchecked;
  static IntGetUnchecked;
  static IntSetUnchecked;
  static FileApplyUnchecked;
  static FileGetUnchecked;
  static FileSetUnchecked;
  static DateTimeApplyUnchecked;
  static DateTimeGetUnchecked;
  static DateTimeSetUnchecked;
  static StringListApply;
  static StringListGet;
  static StringListSet;
  static StringApply;
  static StringGet;
  static StringSet;
  static BoolCheckedApply;
  static EmptyAttr;
  static {
    this.EmptyAttr=null;
    this.BoolCheckedApply=(var_1) =>[(el) => {
      el.addEventListener("change", () => var_1.Get()!=el.checked?var_1.Set(el.checked):void 0);
    }, (_1) =>(_2) => _2!=null&&_2.$==1?void(_1.checked=_2.$0):void 0, Map_1(Some, var_1.View)];
    this.StringSet=(el) =>(s_8) => {
      el.value=s_8;
    };
    this.StringGet=(el) => Some(el.value);
    const g=StringGet();
    const s=StringSet();
    this.StringApply=(v) => ApplyValue(g, s, v);
    this.StringListSet=(el) =>(s_8) => {
      const options_=el.options;
      for(let i=0, _1=options_.length-1|0;i<=_1;i++){
        const option=options_.item(i);
        option.selected=arrContains(option.value, s_8);
      }
    };
    this.StringListGet=(el) => {
      const selectedOptions=el.selectedOptions;
      const a=[];
      for(const i of Each(range(0, selectedOptions.length-1|0))){
        const option=selectedOptions.item(i);
        a.push(option.value);
      }
      return Some(a);
    };
    const g_1=StringListGet();
    const s_1=StringListSet();
    this.StringListApply=(v) => ApplyValue(g_1, s_1, v);
    this.DateTimeSetUnchecked=(el) =>(i) => {
      el.value=(new Date(i)).toLocaleString();
    };
    this.DateTimeGetUnchecked=(el) => {
      let o;
      const s_8=el.value;
      if(isBlank(s_8))return Some(CreateUnchecked(1, 1, 1, 0, 0, 0, 0));
      else {
        o=0;
        const m=[TryParseTo(s_8, {get:() => o, set:(v) => {
          o=v;
        }}), o];
        return m[0]?Some(m[1]):null;
      }
    };
    const g_2=DateTimeGetUnchecked();
    const s_2=DateTimeSetUnchecked();
    this.DateTimeApplyUnchecked=(v) => ApplyValue(g_2, s_2, v);
    this.FileSetUnchecked=() =>() => { };
    this.FileGetUnchecked=(el) => {
      const files=el.files;
      const a=[];
      for(const i of Each(range(0, files.length-1|0)))a.push(files.item(i));
      return Some(a);
    };
    const g_3=FileGetUnchecked();
    const s_3=FileSetUnchecked();
    this.FileApplyUnchecked=(v) => FileApplyValue(g_3, s_3, v);
    this.IntSetUnchecked=(el) =>(i) => {
      el.value=String(i);
    };
    this.IntGetUnchecked=(el) => {
      const s_8=el.value;
      if(isBlank(s_8))return Some(0);
      else {
        const pd=+s_8;
        return pd!==pd>>0?null:Some(pd);
      }
    };
    const g_4=IntGetUnchecked();
    const s_4=IntSetUnchecked();
    this.IntApplyUnchecked=(v) => ApplyValue(g_4, s_4, v);
    this.IntSetChecked=(el) =>(i) => {
      const i_1=i.Input;
      return el.value!=i_1?void(el.value=i_1):void 0;
    };
    this.IntGetChecked=(el) => {
      let _1, o;
      const s_8=el.value;
      if(isBlank(s_8))_1=(el.checkValidity?el.checkValidity():true)?CheckedInput.Blank(s_8):CheckedInput.Invalid(s_8);
      else {
        o=0;
        const m=[TryParse(s_8, {get:() => o, set:(v) => {
          o=v;
        }}), o];
        _1=m[0]?CheckedInput.Valid(m[1], s_8):CheckedInput.Invalid(s_8);
      }
      return Some(_1);
    };
    const g_5=IntGetChecked();
    const s_5=IntSetChecked();
    this.IntApplyChecked=(v) => ApplyValue(g_5, s_5, v);
    this.FloatSetUnchecked=(el) =>(i) => {
      el.value=String(i);
    };
    this.FloatGetUnchecked=(el) => {
      const s_8=el.value;
      if(isBlank(s_8))return Some(0);
      else {
        const pd=+s_8;
        return isNaN(pd)?null:Some(pd);
      }
    };
    const g_6=FloatGetUnchecked();
    const s_6=FloatSetUnchecked();
    this.FloatApplyUnchecked=(v) => ApplyValue(g_6, s_6, v);
    this.FloatSetChecked=(el) =>(i) => {
      const i_1=i.Input;
      return el.value!=i_1?void(el.value=i_1):void 0;
    };
    this.FloatGetChecked=(el) => {
      let _1;
      const s_8=el.value;
      if(isBlank(s_8))_1=(el.checkValidity?el.checkValidity():true)?CheckedInput.Blank(s_8):CheckedInput.Invalid(s_8);
      else {
        const i=+s_8;
        _1=isNaN(i)?CheckedInput.Invalid(s_8):CheckedInput.Valid(i, s_8);
      }
      return Some(_1);
    };
    const g_7=FloatGetChecked();
    const s_7=FloatSetChecked();
    this.FloatApplyChecked=(v) => ApplyValue(g_7, s_7, v);
  }
});
class KeyCollection extends Object_1 {
  d;
  GetEnumerator(){
    return Get(map_1((kvp) => kvp.K, this.d));
  }
  [Symbol.iterator](){
    return IteratorOf(this.GetEnumerator());
  }
  constructor(d){
    super();
    this.d=d;
  }
}
let _c_7=Lazy((_i) => class $StartupCode_DomUtility {
  static {
    _c_7=_i(this);
  }
  static defaultWrap;
  static wrapMap;
  static rhtml;
  static rtagName;
  static rxhtmlTag;
  static {
    this.rxhtmlTag=new RegExp("<(?!area|br|col|embed|hr|img|input|link|meta|param)(([\\w:]+)[^>]*)\\/>", "gi");
    this.rtagName=new RegExp("<([\\w:]+)");
    this.rhtml=new RegExp("<|&#?\\w+;");
    const table=[1, "<table>", "</table>"];
    this.wrapMap=Object.fromEntries([["option", [1, "<select multiple='multiple'>", "</select>"]], ["legend", [1, "<fieldset>", "</fieldset>"]], ["area", [1, "<map>", "</map>"]], ["param", [1, "<object>", "</object>"]], ["thead", table], ["tbody", table], ["tfoot", table], ["tr", [2, "<table><tbody>", "</tbody></table>"]], ["col", [2, "<table><colgroup>", "</colgoup></table>"]], ["td", [3, "<table><tbody><tr>", "</tr></tbody></table>"]]]);
    this.defaultWrap=[0, "", ""];
  }
});
let _c_8=Lazy((_i) => class $StartupCode_Animation {
  static {
    _c_8=_i(this);
  }
  static UseAnimations;
  static CubicInOut;
  static {
    this.CubicInOut=Easing.Custom((t) => {
      const t2=t*t;
      return 3*t2-2*(t2*t);
    });
    this.UseAnimations=true;
  }
});
function Append_1(x, y){
  return x.$==0?y:y.$==0?x:{
    $:2, 
    $0:x, 
    $1:y
  };
}
function ToArray_1(xs){
  const out=[];
  function loop(xs_1){
    while(true)
      {
        if(xs_1.$==1)return out.push(xs_1.$0);
        else if(xs_1.$==2){
          const y=xs_1.$1;
          const x=xs_1.$0;
          loop(x);
          xs_1=y;
        }
        else return xs_1.$==3?iter((v) => {
          out.push(v);
        }, xs_1.$0):void 0;
      }
  }
  loop(xs);
  return out.slice(0);
}
function Concat_1(xs){
  const x=ofSeqNonCopying(xs);
  return TreeReduce(Empty_1(), Append_1, x);
}
function Empty_1(){
  return _c_10.Empty;
}
class KeyNotFoundException extends Error {
  constructor(message){
    super(message==null?"The given key was not present in the dictionary.":message);
  }
}
class InvalidOperationException extends Error {
  constructor(message, innerExn){
    super(message==null?"Operation is not valid due to the current state of the object.":message);
    this.inner=innerExn;
  }
}
function ApplyValue(get_1, set_1, var_1){
  let expectedValue=null;
  return[(el) => {
    const onChange=() => {
      var_1.UpdateMaybe((v) => {
        let _1;
        expectedValue=get_1(el);
        return expectedValue!=null&&expectedValue.$==1&&(!Equals(expectedValue.$0, v)&&(_1=[expectedValue, expectedValue.$0],true))?_1[0]:null;
      });
    };
    el.addEventListener("change", onChange);
    el.addEventListener("input", onChange);
    el.addEventListener("keypress", onChange);
  }, (x) => {
    const _1=set_1(x);
    return(_2) => _2==null?void 0:_1(_2.$0);
  }, Map_1((v) => expectedValue!=null&&expectedValue.$==1&&(Equals(expectedValue.$0, v)&&true)?null:Some(v), var_1.View)];
}
function StringSet(){
  return _c_6.StringSet;
}
function StringGet(){
  return _c_6.StringGet;
}
function StringListSet(){
  return _c_6.StringListSet;
}
function StringListGet(){
  return _c_6.StringListGet;
}
function DateTimeSetUnchecked(){
  return _c_6.DateTimeSetUnchecked;
}
function DateTimeGetUnchecked(){
  return _c_6.DateTimeGetUnchecked;
}
function FileApplyValue(get_1, set_1, var_1){
  let expectedValue=null;
  return[(el) => {
    el.addEventListener("change", () => {
      var_1.UpdateMaybe((v) => {
        let _1;
        expectedValue=get_1(el);
        return expectedValue!=null&&expectedValue.$==1&&(expectedValue.$0!==v&&(_1=[expectedValue, expectedValue.$0],true))?_1[0]:null;
      });
    });
  }, (x) => {
    const _1=set_1(x);
    return(_2) => _2==null?void 0:_1(_2.$0);
  }, Map_1((v) => expectedValue!=null&&expectedValue.$==1&&(Equals(expectedValue.$0, v)&&true)?null:Some(v), var_1.View)];
}
function FileSetUnchecked(){
  return _c_6.FileSetUnchecked;
}
function FileGetUnchecked(){
  return _c_6.FileGetUnchecked;
}
function IntSetUnchecked(){
  return _c_6.IntSetUnchecked;
}
function IntGetUnchecked(){
  return _c_6.IntGetUnchecked;
}
function IntSetChecked(){
  return _c_6.IntSetChecked;
}
function IntGetChecked(){
  return _c_6.IntGetChecked;
}
function FloatSetUnchecked(){
  return _c_6.FloatSetUnchecked;
}
function FloatGetUnchecked(){
  return _c_6.FloatGetUnchecked;
}
function FloatSetChecked(){
  return _c_6.FloatSetChecked;
}
function FloatGetChecked(){
  return _c_6.FloatGetChecked;
}
function StringApply(){
  return _c_6.StringApply;
}
function FloatApplyUnchecked(){
  return _c_6.FloatApplyUnchecked;
}
function BoolCheckedApply(){
  return _c_6.BoolCheckedApply;
}
function DateTimeApplyUnchecked(){
  return _c_6.DateTimeApplyUnchecked;
}
function FileApplyUnchecked(){
  return _c_6.FileApplyUnchecked;
}
function StringListApply(){
  return _c_6.StringListApply;
}
function isBlank(s){
  return forall_2(IsWhiteSpace, s);
}
class CheckedInput {
  get Input(){
    return this.$==1?this.$0:this.$==2?this.$0:this.$1;
  }
  static Blank(inputText){
    return Create_1(CheckedInput, {$:2, $0:inputText});
  }
  static Invalid(inputText){
    return Create_1(CheckedInput, {$:1, $0:inputText});
  }
  static Valid(value, inputText){
    return Create_1(CheckedInput, {
      $:0, 
      $0:value, 
      $1:inputText
    });
  }
  $;
  $0;
  $1;
}
class DynamicAttrNode extends Object_1 {
  push;
  value;
  dirty;
  updates;
  get NChanged(){
    return this.updates;
  }
  NGetExitAnim(parent){
    return get_Empty();
  }
  NGetEnterAnim(parent){
    return get_Empty();
  }
  NGetChangeAnim(parent){
    return get_Empty();
  }
  NSync(parent){
    if(this.dirty){
      (this.push(parent))(this.value);
      this.dirty=false;
    }
  }
  constructor(view, push){
    super();
    this.push=push;
    this.value=void 0;
    this.dirty=false;
    this.updates=Map_1((x) => {
      this.value=x;
      this.dirty=true;
    }, view);
  }
}
class Scheduler extends Object_1 {
  idle;
  robin;
  Fork(action){
    this.robin.push(action);
    this.idle?(this.idle=false,setTimeout(() => {
      this.tick();
    }, 0)):void 0;
  }
  tick(){
    const t=Date.now();
    let loop=true;
    while(loop)
      if(this.robin.length===0){
        this.idle=true;
        loop=false;
      }
      else {
        (Dequeue(this.robin))();
        Date.now()-t>40?(setTimeout(() => {
          this.tick();
        }, 0),loop=false):void 0;
      }
  }
  constructor(){
    super();
    this.idle=true;
    this.robin=[];
  }
}
class Easing extends Object_1 {
  transformTime;
  static Custom(f){
    return new Easing(f);
  }
  constructor(transformTime){
    super();
    this.transformTime=transformTime;
  }
}
function New_3(k, ct){
  return{k:k, ct:ct};
}
function No(Item){
  return{$:1, $0:Item};
}
function Ok(Item){
  return{$:0, $0:Item};
}
function Cc(Item){
  return{$:2, $0:Item};
}
let _c_9=Lazy((_i) => class $StartupCode_Concurrency {
  static {
    _c_9=_i(this);
  }
  static GetCT;
  static Zero;
  static defCTS;
  static scheduler;
  static noneCT;
  static {
    this.noneCT=New_4(false, []);
    this.scheduler=new Scheduler();
    this.defCTS=[new CancellationTokenSource()];
    this.Zero=Return(void 0);
    this.GetCT=(c) => {
      c.k(Ok(c.ct));
    };
  }
});
function New_4(IsCancellationRequested, Registrations){
  return{c:IsCancellationRequested, r:Registrations};
}
function Filter_1(ok, set_1){
  return new HashSet("FromEnumerable", filter(ok, ToArray_2(set_1)));
}
function Except_1(excluded, included){
  const set_1=new HashSet("FromEnumerable", ToArray_2(included));
  set_1.ExceptWith(ToArray_2(excluded));
  return set_1;
}
function ToArray_2(set_1){
  const arr=create(set_1.Count, void 0);
  set_1.CopyTo(arr, 0);
  return arr;
}
function Intersect_1(a, b){
  const set_1=new HashSet("FromEnumerable", ToArray_2(a));
  set_1.IntersectWith(ToArray_2(b));
  return set_1;
}
function Clear(a){
  a.splice(0, a.length);
}
function Dequeue(queue){
  if(queue.length===0)throw new InvalidOperationException("Queue empty.", null);
  return queue.shift();
}
function IsWhiteSpace(c){
  return c.match(new RegExp("\\s"))!==null;
}
function TryParse_2(s, min, max_1, r){
  const x=isInteger(s)?+s:NaN;
  const ok=x>=min&&x<=max_1;
  r.set(ok?x:0);
  return ok;
}
class CancellationTokenSource extends Object_1 {
  c;
  pending;
  r;
  constructor(){
    super();
    this.c=false;
    this.pending=null;
    this.r=[];
  }
}
function Children(elem, delims){
  let n;
  if(delims!=null&&delims.$==1){
    const rdelim=delims.$0[1];
    const a=[];
    n=delims.$0[0].nextSibling;
    while(n!==rdelim)
      {
        a.push(n);
        n=n.nextSibling;
      }
    return DomNodes(a);
  }
  else {
    const _1=elem.childNodes.length;
    const o=elem.childNodes;
    return DomNodes(init(_1, (i) => o[i]));
  }
}
function Except_2(a, a_1){
  const excluded=a.$0;
  return DomNodes(filter((n) => forall((k) =>!(n===k), excluded), a_1.$0));
}
function Iter(f, a){
  iter(f, a.$0);
}
function DocChildren(node){
  const q=[];
  function loop(doc){
    while(true)
      {
        if(doc!=null&&doc.$==2){
          const d=doc.$0;
          doc=d.Current;
        }
        else if(doc!=null&&doc.$==1)return q.push(doc.$0.El);
        else if(doc==null)return;
        else if(doc!=null&&doc.$==5)return q.push(doc.$0);
        else if(doc!=null&&doc.$==4)return q.push(doc.$0.Text);
        else if(doc!=null&&doc.$==6){
          const x=doc.$0.Els;
          return(((a_1) =>(a_2) => {
            iter(a_1, a_2);
          })((a_1) => {
            if(a_1==null||a_1.constructor===Object)loop(a_1);
            else q.push(a_1);
          }))(x);
        }
        else {
          const b=doc.$1;
          const a=doc.$0;
          loop(a);
          doc=b;
        }
      }
  }
  loop(node.Children);
  return DomNodes(ofSeqNonCopying(q));
}
function DomNodes(Item){
  return{$:0, $0:Item};
}
function isInteger(s){
  return(new RegExp("^[\\t-\\r ]*[+-]?\\d+[\\t-\\r ]*$")).test(s);
}
class OperationCanceledException extends Error {
  ct;
  constructor(message, inner, ct){
    super(message==null?"The operation was canceled.":message);
    this.inner=inner;
    this.ct=ct;
  }
}
function Create(f){
  return New_5(false, f, forceLazy);
}
function forceLazy(){
  const v=this.v();
  this.c=true;
  this.v=v;
  this.f=cachedLazy;
  return v;
}
function cachedLazy(){
  return this.v;
}
let _c_10=Lazy((_i) => class $StartupCode_AppendList {
  static {
    _c_10=_i(this);
  }
  static Empty;
  static {
    this.Empty={$:0};
  }
});
function New_5(created, evalOrVal, force){
  return{
    c:created, 
    v:evalOrVal, 
    f:force
  };
}
Main();

