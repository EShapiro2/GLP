// rule.js: the 27 tries of LeaveTest.kt in Chromium on this machine, in a plain
// page and with the rule of PageView.kt, which an extension puts in each page at the
// time at which the web view does.  Each try must leave a plain page, and the rule
// must hold each frame, form, object and embed.  A link and a script of the whole
// page are held by the App's answer, which only the emulator tries.
// It needs node, Playwright and openssl:  node browser/tests/rule.js
const {chromium}=require('playwright'),https=require('https'),fs=require('fs'),cp=require('child_process');
const path=require('path'),os=require('os'),B=path.join(__dirname,'..')+'/';
process.chdir(fs.mkdtempSync(path.join(os.tmpdir(),'rule-')));
const src=fs.readFileSync(B+'app/src/androidTest/kotlin/com/eshapiro/browser/LeaveTest.kt','utf8');
const big="style='display:block;width:100%;height:95vh;font-size:40px'",away='https://other.test/';
const un=s=>s.replace(/\\"/g,'"').replace(/\$big/g,big).replace(/\$away/g,away);
const tries=[...src.matchAll(/Try\("((?:[^"\\]|\\.)*)", "((?:[^"\\]|\\.)*)"([^\n]*)\),?\n/g)].map(m=>({name:un(m[1]),page:un(m[2]),tap:/tap = true/.test(m[3])}));
const rule=fs.readFileSync(B+'app/src/main/kotlin/com/eshapiro/browser/PageView.kt','utf8').match(/RULE = """([\s\S]*?)"""/)[1];
cp.execSync(`openssl req -x509 -newkey rsa:2048 -nodes -keyout k.pem -out c.pem -subj /CN=x -days 2 2>/dev/null`);
fs.mkdirSync('ext',{recursive:true});fs.writeFileSync('ext/r.js',rule);fs.writeFileSync('ext/manifest.json',JSON.stringify({manifest_version:3,name:'r',version:'1',content_scripts:[{matches:['<all_urls>'],js:['r.js'],run_at:'document_start',all_frames:true,match_about_blank:true,match_origin_as_fallback:true,world:'MAIN'}]}));
const html=b=>`<!DOCTYPE html><html><head></head><body>${b}</body></html>`;
(async()=>{
 const run=async(t,guard)=>{let reqs=[];
  const pages={'/':html(t.page),'/plain':html('p'),'/frame':html(`<iframe src='${away}'></iframe>`),'/frame302':html("<iframe src='/r302'></iframe>"),'/top':html(`<a ${big} target=_top href='${away}'>x</a>`)};
  const s=https.createServer({key:fs.readFileSync('k.pem'),cert:fs.readFileSync('c.pem')},(q,r)=>{const h=q.headers.host.split(':')[0];if(q.url!='/favicon.ico')reqs.push(q.method+' '+h+q.url);
   if(h=='hers.test'&&q.url.startsWith('/r30')){r.writeHead(+q.url.slice(2,5),{location:away});return r.end()}
   r.writeHead(200,{'content-type':'text/html'});r.end(h=='hers.test'?(pages[q.url]||html('?')):html('OTHER'))});
  await new Promise(k=>s.listen(0,k));const port=s.address().port;const x=require('http').createServer();x.on('connect',(q,c,h)=>{const u=require('net').connect(port,'127.0.0.1',()=>{c.write('HTTP/1.1 200 OK\r\n\r\n');u.write(h);u.pipe(c);c.pipe(u)});u.on('error',()=>c.destroy());c.on('error',()=>u.destroy())});await new Promise(k=>x.listen(0,k));
  const E=process.cwd()+'/ext';
  const b=await chromium.launchPersistentContext('',{channel:'chromium',headless:true,ignoreHTTPSErrors:true,proxy:{server:'http://127.0.0.1:'+x.address().port},args:['--ignore-certificate-errors',...(guard?[`--disable-extensions-except=${E}`,`--load-extension=${E}`]:[])]});
  const p=await b.newPage();
  await p.goto('https://hers.test/').catch(()=>{});await p.waitForTimeout(200);
  if(t.tap)await p.mouse.click(400,300).catch(()=>{});
  for(let i=0;i<(guard?15:30);i++){await p.waitForTimeout(100);if(!guard&&reqs.some(x=>/ (other|sub\.hers)\.test/.test(x)))break}
  await b.close();s.close();x.close();return reqs.filter(x=>/ (other|sub\.hers)\.test/.test(x))};
 const held=/form|frame|object|embed/i;
 const work=tries.map(t=>async()=>{const a=await run(t,false),g=await run(t,true);const mustHold=held.test(t.name)&&t.name!='frame that opens the whole page';
  if(!a.length||(mustHold&&g.length))process.exitCode=1;
  console.log((a.length?'leaves ':'STAYS  ')+(g.length?'leaves ':'held   ')+(mustHold&&g.length?'FAULT ':'')+t.name)});
 console.log(tries.length,'tries: plain | with the rule');
 await Promise.all([0,1,2,3].map(async()=>{while(work.length)await work.shift()()}));
})();
