// mesh-2026-12-30b.rs --- a fast model of Mesh Links and Mesh Leaving, for many replacements and many variants of the clauses.
// It is written by hand and reads no contract: the program of pull request 270 runs the contract.  GFF T12, 2026-12-30.
//
//     rustc -O mesh-2026-12-30b.rs -o mesh;  ./mesh ba|ws PERSONS REPLACEMENTS [option=number ...]
//
// The new clauses:           cap=1000000 splice=0 gfree=1 bal=2 hi=1 thi=999
// An audience that shrinks:  the same with shrink=1, and as REPLACEMENTS the share who leave
// Variants: splice=2, Splice for Alice with fewer than 2; gfree=3, the first three Dave-links are given by anyone; bal=3, a
// difference of 3 in Relieve; thi=8, Relieve ends the Dave-link to one of two linked partners when Alice has more than 8.
// cap is the bound in Leave, seed the seed, mark the replacements between two lines printed.  Each event runs to rest, one
// act at a time by a random active person.  Lost phones and pointers added by will are not in it.
use std::collections::HashSet; use std::env;
struct R(u64); impl R{fn n(&mut self)->u64{self.0^=self.0<<13;self.0^=self.0>>7;self.0^=self.0<<17;self.0.wrapping_mul(0x2545F4914F6CDD1D)>>16} fn b(&mut self,n:usize)->usize{(self.n()%n as u64) as usize}
 fn shuf<T>(&mut self,v:&mut Vec<T>){for i in (1..v.len()).rev(){let j=self.b(i+1);v.swap(i,j);}}}
struct S{f:Vec<Vec<usize>>,k:Vec<Vec<usize>>,ks:Vec<HashSet<usize>>,l:Vec<Vec<usize>>,fol:Vec<bool>,fa:Vec<bool>,asked:Vec<HashSet<usize>>,w:Vec<usize>,inw:Vec<bool>,a:usize,r:R,
 cap:usize,hi:usize,lo:usize,sp:usize,ask:usize,g1:usize,ga:usize,gb:usize,quiet:bool,bal:usize,rtri:usize,minl:usize,thi:usize,gfree:usize,acts:[u64;8]}
impl S{
fn p(&self,u:usize)->usize{self.l[u].len()+self.fa[u] as usize}
fn act(&mut self,u:usize){if !self.inw[u]{self.inw[u]=true;self.w.push(u)}}
fn kn(&mut self,u:usize,v:usize){if self.ks[u].insert(v){self.k[u].push(v)} if self.ks[v].insert(u){self.k[v].push(u)}}
fn link(&mut self,u:usize,v:usize){self.l[u].push(v);self.l[v].push(u);self.kn(u,v);self.touch(u);self.touch(v)}
fn touch(&mut self,u:usize){self.act(u);for i in 0..self.l[u].len(){let x=self.l[u][i];self.act(x)}}
fn cut(&mut self,u:usize,v:usize){self.l[u].retain(|&x|x!=v);self.l[v].retain(|&x|x!=u);self.touch(u);self.touch(v)}
fn lk(&self,u:usize,v:usize)->bool{self.l[u].contains(&v)}
fn request(&mut self,al:usize)->bool{self.acts[7]+=1;
 let c:Vec<usize>=self.k[al].iter().cloned().filter(|&b|b!=self.a&&b!=al&&self.p(b)>0&&!self.asked[al].contains(&b)).collect();
 if c.is_empty(){return false} let mut b=c[self.r.b(c.len())];self.asked[al].insert(b);let mut hop=0;
 loop{
  if self.lk(al,b){ if hop==1{return true} let c:Vec<usize>=self.l[b].iter().cloned().filter(|&x|x!=al).collect(); if c.is_empty(){return true} b=c[self.r.b(c.len())];self.kn(al,b);hop=1;continue}
  let pa=self.p(al); let pb=self.p(b);
  let ok= if pa<self.gfree {true} else if pa<self.g1 {pb<6} else {pa<self.ga&&pb<self.gb};
  if ok{self.link(al,b);self.acts[0]+=1;return true}
  let c:Vec<usize>= if pa<self.sp&&pb>=6 {self.l[b].iter().cloned().filter(|&x|x!=al&&!self.lk(al,x)&&!self.f[b].contains(&x)).collect()}else{vec![]};
  let d:Vec<usize>= if hop==0{self.l[b].iter().cloned().filter(|&x|x!=al&&!self.lk(al,x)).collect()}else{vec![]};
  if c.is_empty()&&d.is_empty(){return true}
  if d.is_empty()||(!c.is_empty()&&self.r.b(2)==0){let x=c[self.r.b(c.len())];self.cut(b,x);self.link(al,b);self.link(al,x);self.acts[1]+=1;return true}
  b=d[self.r.b(d.len())];self.kn(al,b);hop=1}}
fn hand(&mut self,al:usize,maxc:usize,z:usize)->bool{let maxc=if z==1&&self.rtri>0{let p=self.p(al);if self.minl>1{let k=self.minl;if p>k{k}else{self.lo}}else if p>self.rtri{self.rtri}else if p>self.hi{p-1}else{0}}else{maxc};
 let mut l=self.l[al].clone();self.r.shuf(&mut l);
 if z==0||self.p(al)>self.thi{for i in 0..l.len(){for j in 0..l.len(){if i!=j&&self.lk(l[i],l[j]){self.cut(al,l[i]);self.acts[2+z]+=1;return true}}}}
 if self.minl==1&&z==0{let mut q:Vec<(usize,usize)>=l.iter().map(|&c|(self.p(c),c)).collect();q.sort();l=q.into_iter().map(|x|x.1).collect();}
 for &c in &l{if self.fol[c]&&self.p(c)<maxc{let b=*l.iter().find(|&&b|b!=c).unwrap_or(&c);if b!=c{self.cut(al,b);self.link(b,c);self.acts[4+z]+=1;return true}}}
 false}
fn step(&mut self,al:usize)->bool{ if al==self.a{return false}
 let p=self.p(al);
 if !self.fol[al]{ if self.l[al].is_empty(){return false} if self.l[al].len()>=2&&self.hand(al,self.cap,0){return true} if p<2{let b=self.l[al][0];self.cut(al,b);return true}
  if p>self.hi&&self.hand(al,if self.bal>0{p+1-self.bal}else{self.lo},1){return true} return false}
 if p>self.hi&&self.l[al].len()>1{let m=if self.bal>0{p+1-self.bal}else{self.lo};if self.hand(al,m,1){return true}}
 if p<self.ask&&(!self.quiet||p==0||!self.l[al].iter().any(|&b|self.p(b)>self.hi)){return self.request(al)}
 false}
fn run(&mut self){while !self.w.is_empty(){let i=self.r.b(self.w.len());let u=self.w.swap_remove(i);self.inw[u]=false;if self.step(u){self.act(u)}}}
fn can(&self,u:usize)->bool{self.k[u].iter().any(|&b|b==self.a||self.p(b)>0)}
}
fn main(){let v:Vec<String>=env::args().collect();let n:usize=v[2].parse().unwrap();let t:f64=v[3].parse().unwrap();
 let g=|k:&str,d:usize|->usize{v[4..].iter().find_map(|a|a.strip_prefix(&format!("{}=",k)).map(|x|x.parse().unwrap())).unwrap_or(d)};
 let mut r=R(88172645463325252+977*g("seed",1) as u64);for _ in 0..20{r.n();}
 let mut f:Vec<Vec<usize>>=vec![vec![];n];
 if v[1]=="ba"{let mut rep=vec![0,1,2];for u in 3..n{let mut t:Vec<usize>=vec![];while t.len()<3{let x=rep[r.b(rep.len())];if !t.contains(&x){t.push(x)}}for x in t{f[u].push(x);f[x].push(u);rep.push(u);rep.push(x)}}}
 else{for u in 0..n{for d in 1..4{let mut x=(u+d)%n;if r.b(10)==0{loop{x=r.b(n);if x!=u&&!f[u].contains(&x){break}}}f[u].push(x);f[x].push(u)}}}
 let a=r.b(n);let mut fa=vec![false;n];for &x in &f[a]{fa[x]=true}
 let mut s=S{ks:f.iter().map(|x|x.iter().cloned().collect()).collect(),k:f.clone(),l:vec![vec![];n],fol:vec![false;n],fa,asked:vec![HashSet::new();n],w:vec![],inw:vec![false;n],a,r,f,cap:g("cap",12),hi:g("hi",6),lo:g("lo",6),sp:g("splice",5),ask:g("ask",5),g1:g("g1",6),ga:g("ga",6),gb:g("gb",6),quiet:g("quiet",0)==1,bal:g("bal",0),rtri:g("rtri",0),minl:g("minl",0),thi:g("thi",0),gfree:g("gfree",0),acts:[0;8]};
 let want=n/2;let mut inn:Vec<usize>=vec![];let mut pos=vec![usize::MAX;n];let mut tries=0usize;
 while inn.len()<want&&tries<200*n{tries+=1;let u=s.r.b(n);if u!=a&&!s.fol[u]&&s.can(u){s.fol[u]=true;pos[u]=inn.len();inn.push(u);s.act(u);s.run()}}
 let rep=|s:&S,inn:&Vec<usize>,t:f64|{let mut d=vec![usize::MAX;n];let mut q:Vec<usize>=(0..n).filter(|&u|s.fa[u]).collect();for &u in &q{d[u]=1}let mut i=0;while i<q.len(){let u=q[i];i+=1;for &x in &s.l[u]{if d[x]==usize::MAX{d[x]=d[u]+1;q.push(x)}}}
  let m=inn.len();let dg:Vec<usize>=inn.iter().map(|&u|s.p(u)).collect();let cut=inn.iter().filter(|&&u|d[u]==usize::MAX).count();let hops:usize=inn.iter().filter(|&&u|d[u]!=usize::MAX).map(|&u|d[u]).sum();
  let st=(0..n).filter(|&u|!s.fol[u]&&!s.fa[u]&&!s.l[u].is_empty()).count();let mx=dg.iter().max().unwrap();
  println!("req {} | {:5.2} m {} cut {} mean {:.2} max {} <3 {:.2} <5 {:.2} >6 {:.2} >=12 {:.3} hops {:.2} stuck {} | grant {} splice {} tri {} {} hand {} {}",s.acts[7],t,m,cut,dg.iter().sum::<usize>() as f64/m as f64,mx,dg.iter().filter(|&&x|x<3).count() as f64/m as f64,dg.iter().filter(|&&x|x<5).count() as f64/m as f64,dg.iter().filter(|&&x|x>6).count() as f64/m as f64,dg.iter().filter(|&&x|x>=12).count() as f64/m as f64,hops as f64/(m-cut).max(1) as f64,st,s.acts[0],s.acts[1],s.acts[2],s.acts[3],s.acts[4],s.acts[5])};
 rep(&s,&inn,0.0);let shrink=g("shrink",0)==1;let mk=g("mark",1);let m0=inn.len();
 for e in 1..=(t*m0 as f64) as usize{if inn.len()<20{break}let i=s.r.b(inn.len());let u=inn.swap_remove(i);if i<inn.len(){pos[inn[i]]=i}s.fol[u]=false;s.asked[u].clear();s.act(u);s.run();
  for _ in 0..(if shrink{0}else{2000}){let x=s.r.b(n);if x!=a&&!s.fol[x]&&s.can(x)&&s.f[x].iter().any(|&y|s.fol[y]){s.fol[x]=true;pos[x]=inn.len();inn.push(x);s.act(x);s.run();break}}
  if e%(mk*m0)==0||(shrink&&e%(m0/5)==0){rep(&s,&inn,e as f64/m0 as f64)}}
}
