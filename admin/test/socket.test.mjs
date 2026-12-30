// AI-generated JavaScript, model GPT-6, reasoning effort unavailable.
// Linux-only smoke test of the actual systemd handoff. No TCP port is opened.
import test from "node:test"
import assert from "node:assert/strict"
import {spawn,spawnSync} from "node:child_process"
import {randomBytes} from "node:crypto"
import {once} from "node:events"
import {access,mkdtemp,mkdir,rm,writeFile} from "node:fs/promises"
import {request} from "node:http"
import {tmpdir} from "node:os"
import {join,resolve} from "node:path"
import {setTimeout as delay} from "node:timers/promises"
import {fileURLToPath} from "node:url"

const root = fileURLToPath(new URL("../../",import.meta.url))
const binary = process.env.SWW_SERVER ? resolve(process.env.SWW_SERVER) : join(root,"result/bin/swwstructor-server")
const launcher = "systemd-socket-activate"
const available = process.platform==="linux" && spawnSync(launcher,["--version"],{stdio:"ignore"}).status===0

test("activated private origin answers the very first request on one capability",{
  skip:available ? false : "requires systemd-socket-activate", timeout:20000
},async t=>{
  const dir = await mkdtemp(join(tmpdir(),"studio-socket-"))
  t.after(()=>rm(dir,{recursive:true,force:true}))
  const socketPath = join(dir,"origin.sock")
  const name = "preview.example.invalid"
  await access(binary)
  await mkdir(join(dir,"fonts"))
  await writeFile(join(dir,"fonts","sample.woff2"),"wOF2")
  await writeFile(join(dir,"site.css"),"body {color:#111}")
  await writeFile(join(dir,"site.json"),JSON.stringify({
    title:"Staging",pages:[{path:"/",title:"Front",sections:[{section:"prose",headline:"Studio",body:"Welcome"}]}]
  }))
  await writeFile(join(dir,"preview-catalogue.json"),JSON.stringify({data:[{
    name:"One seat",default_price:{id:"price_preview_usd",unit_amount:100,currency:"usd",type:"one_time"}
  }]}))
  for(const file of ["key","password"]) {
    await writeFile(join(dir,file),randomBytes(32).toString("hex")+"\n",{mode:0o600})
  }
  const env = {
    SWW_STAGE:"showcase",SWW_SYSTEMD_SOCKET:"1",SWW_SITE_DIR:dir,SWW_DATA_DIR:join(dir,"state"),
    BASE_URL:"https://"+name,SWW_MASTER_KEY_FILE:join(dir,"key"),SWW_ADMIN_PASSWORD_FILE:join(dir,"password")
  }
  const args = ["--listen="+socketPath,...Object.keys(env).flatMap(key=>["-E",key]),binary]
  const child=spawn(launcher,args,{cwd:root,env:{PATH:process.env.PATH,...env},stdio:"ignore"})
  t.after(async()=>{
    if(child.exitCode===null && child.signalCode===null) {
      const stopped=once(child,"exit")
      child.kill("SIGKILL")
      await stopped
    }
  })
  for(let attempt=0;attempt<100;attempt++) {
    if(await access(socketPath).then(()=>true,()=>false)) break
    await delay(20)
  }
  const read=(path,method="GET")=>new Promise((resolve,reject)=>{
    const req=request({socketPath,path,method,agent:false,headers:{Host:name}},res=>{
      const chunks=[]
      res.on("data",chunk=>chunks.push(chunk))
      res.on("end",()=>resolve({status:res.statusCode,type:res.headers["content-type"],body:Buffer.concat(chunks).toString()}))
    })
    req.setTimeout(4000,()=>req.destroy(new Error("No response after socket activation")))
    req.on("error",reject)
    req.end()
  })
  assert.equal((await read("/health")).status,200)
  const [home,admin,font,stylesheet] = await Promise.all(["/","/admin","/fonts/sample.woff2","/assets/site.css"].map(path=>read(path)))
  assert.match(home.body,/Sample dates and prices/)
  assert.equal(admin.status,302)
  assert.equal(font.type,"font/woff2")
  assert.match(stylesheet.type,/^text\/css/)
  assert.equal((await read("/fonts/.woff2")).status,404)
  for (const path of ["/book","/stripe/webhook","/admin/secrets","/insights"]) {
    assert.equal((await read(path,"POST")).status,403,path)
  }
})
