// AI-generated JavaScript, model GPT-6, reasoning effort unavailable.
// An in-memory browser origin lets us pause saves and inject corrupt or
// unavailable storage without a running server, network or credentials.
import test from "node:test"
import assert from "node:assert/strict"
import {execFileSync} from "node:child_process"
import {fileURLToPath} from "node:url"
import {build} from "esbuild"
import {chromium} from "playwright"

const source = fileURLToPath(new URL("../src",import.meta.url))
async function bundle(contents,format) {
  const result = await build({stdin:{contents,resolveDir:source},format,bundle:true,write:false})
  return result.outputFiles[0].text
}

test("formatting survives adjacent spans, escaped links and list markers",async () => {
  const code = await bundle('export * from "./markdown"',"esm")
  const {schema:s,parseMarkdown,serialize} = await import("data:text/javascript;base64,"+Buffer.from(code).toString("base64"))
  const marks = [s.marks.link.create({href:"/tea(a)"}),s.marks.strong.create(),s.marks.em.create()]
  const check = doc => assert.ok(doc.eq(parseMarkdown(serialize(doc))),doc.toString())
  for (const text of ["a*[]"," xy "]) {
    for (let bits=0; bits<8**4; bits++) {
      const runs = [...text].map((c,i) => s.text(c,marks.filter((_,m) => bits & (1 << (3*i+m)))))
      check(s.node("doc",null,s.node("paragraph",null,runs)))
    }
  }
  for (const str of ["- Leaf","1) Tea","23. Cake","+ Sweets"]) {
    check(s.node("doc",null,s.node("paragraph",null,s.text(str))))
  }
  check(s.node("doc",null,s.node("bullet_list",null,s.node("list_item",null,
    s.node("paragraph",null,s.text("  Indented"))))))
  const brackets = "[".repeat(30000)+"]"
  assert.equal(parseMarkdown(brackets+" [tea](/tea)").textContent,brackets+" tea")
})

const key = "a".repeat(64)
const prefix = "studio.draft.v1/"+key+"/"
const origin = "https://studio.invalid"
const path = origin+"/admin/section?path=/&i=0"
const api = "/admin/editor/v1/drafts/"+key
const html = [
  '<form data-editor="section" action="/admin/section?path=/&amp;i=0">',
  '<input type="hidden" name="revision" value="'+key+'">',
  '<input name="headline" value="Original">',
  '<label><span>Story</span><textarea name="body">1) **First**\n2) Second</textarea></label>',
  '<label><span>Intro</span><textarea name="dek">Tea</textarea></label>',
  '<div class="edit-actions"><p class="save-status"></p><button value="save">Publish</button></div></form>'
].join("")

async function editor(t,browser,script) {
  const page = await browser.newPage()
  page.setDefaultTimeout(5000)
  const errors = []
  page.on("pageerror",err=>errors.push(err.message))
  t.after(async () => { await page.close(); assert.deepEqual(errors,[]) })
  const db = {online:false,version:0,state:null,archives:[],pause:null,refuse:false}
  const head = () => db.state === null ? "none" : db.version.toString(16).padStart(64,"0")
  await page.route("**/*",async route => {
    const req = route.request()
    const url = new URL(req.url())
    if (req.url() === path && req.method() === "GET")
      return route.fulfill({contentType:"text/html",body:html})
    if (url.origin !== origin || !db.online || ![api,api+"/archive"].includes(url.pathname))
      return route.abort()
    const expected = req.headers()["x-studio-draft"]
    const headers = () => ({"X-Studio-Draft":head()})
    if (req.method() === "GET") {
      if (db.pauseRead) await db.pauseRead()
      return route.fulfill(expected === head() ? {status:204,headers:headers()} :
        {status:200,headers:headers(),body:db.state || ""})
    }
    if (db.refuse) return route.fulfill({status:503,contentType:"text/plain",body:"Save interrupted"})
    if (db.pause) await db.pause()
    if (expected !== head()) return route.fulfill({status:409})
    if (url.pathname === api+"/archive") {
      db.archives.push(db.state)
      db.state = null
    } else db.state = req.postData()
    db.version++
    return route.fulfill({headers:headers(),body:"Saved"})
  })
  const open = async () => { await page.goto(path); await page.addScriptTag({content:script}) }
  const reconnect = async () => {
    db.online = true
    await page.evaluate(()=>window.dispatchEvent(new Event("online")))
  }
  const status = text => page.locator(".save-status").getByText(text,{exact:true}).waitFor()
  const pending = () => page.evaluate(()=>!dispatchEvent(new Event("beforeunload",{cancelable:true})))
  const journal = () => page.evaluate(()=>Object.values(localStorage))
  const headline = page.locator("[name=headline]")
  await open()
  return {page,db,open,reconnect,status,pending,journal,headline}
}

test("writing through interruptions", {timeout:60000},async t => {
  const script = await bundle('import {FormModel} from "./document"; import {connect} from "./drafts";' +
    'connect(new FormModel(document.querySelector("form")),()=>{})',"iife")
  const executablePath = process.env.CHROMIUM || execFileSync("which",["chromium"],{encoding:"utf8"}).trim()
  const browser = await chromium.launch({executablePath,headless:true,args:["--disable-dev-shm-usage"]})
  t.after(()=>browser.close())

  await t.test("offline photo replacements converge as a unit and accept existing drafts",async t=>{
    const page = await browser.newPage()
    t.after(()=>page.close())
    await page.setContent(`<form><fieldset>
      <div class="image-picker"><input name="img-src" value="/assets/start.jpg"></div>
      <input name="img-caption" value="A photo">
      <details class="photo-size"><input type="number" name="img-aspect" value="1.5">
        <input type="number" name="img-cap" value="360"></details>
    </fieldset></form>`)
    await page.addScriptTag({content:await bundle(`
      import * as Y from "yjs"
      import {FormModel,createDocument,patchText} from "./document"
      window.drafts = {Y,FormModel,createDocument,patchText}
    `,"iife")})
    const [legacy,undo,redo,a,b] = await page.evaluate(()=>{
      const {Y,FormModel,createDocument,patchText} = window.drafts
      const template = document.querySelector("form")
      // The previous Studio stored src as collaborative text and the
      // two numeric choices separately.
      const old = createDocument(template)
      patchText(old.getText("img-src"),"/assets/earlier.jpg")
      old.getMap("choices").set("img-cap","520")
      function author() {
        const model = new FormModel(template.cloneNode(true))
        model.doc.on("update",()=>model.refresh())
        Y.applyUpdate(model.doc,Y.encodeStateAsUpdate(old))
        return model
      }
      const one = author(), two = author()
      const values = model=>[...model.params().values()]
      const choose = (model,src,aspect,cap) => model.selectPhoto(model.form.elements["img-src"],{src,aspect,cap})
      const legacy = values(one)
      const caption = one.form.elements["img-caption"]
      caption.value = "A photo from class"
      caption.dispatchEvent(new Event("input",{bubbles:true}))
      choose(one,"/assets/portrait.jpg","0.625","1760")
      one.undo.undo()
      const undo = values(one)
      one.undo.redo()
      const redo = values(one)
      choose(two,"/assets/wide.jpg","2","550")
      const fromOne = Y.encodeStateAsUpdate(one.doc)
      const fromTwo = Y.encodeStateAsUpdate(two.doc)
      Y.applyUpdate(one.doc,fromTwo)
      Y.applyUpdate(two.doc,fromOne)
      return [legacy,undo,redo,values(one),values(two)]
    })
    assert.deepEqual(legacy,["/assets/earlier.jpg","A photo","1.5","520"])
    assert.deepEqual(undo,["/assets/earlier.jpg","A photo from class","1.5","520"])
    assert.deepEqual(redo,["/assets/portrait.jpg","A photo from class","0.625","1760"])
    assert.deepEqual(a,b)
    assert.deepEqual(a,a[0]===redo[0] ? redo : ["/assets/wide.jpg","A photo from class","2","550"])
  })

  await t.test("source and formatted views share per-field undo and preserve original spelling",async t => {
    const {page} = await editor(t,browser,script)
    const body = page.locator("[name=body]"), intro = page.locator("[name=dek]")
    const toggle = page.locator(".source-toggle")
    const original = await body.inputValue()
    await toggle.first().click()
    await body.fill("**Seasonal** sweets")
    await toggle.last().click()
    await intro.fill("Tea and mochi")
    await toggle.first().click()
    await page.getByRole("button",{name:"Undo writing"}).first().click()
    assert.equal(await body.inputValue(),original)
    assert.equal(await intro.inputValue(),"Tea and mochi")
    await page.getByRole("button",{name:"Redo writing"}).first().click()
    assert.equal(await body.inputValue(),"**Seasonal** sweets")
    await toggle.first().click()
    await body.press("Control+z")
    assert.equal(await body.inputValue(),original)
  })

  await t.test("an unreadable journal cannot hide valid offline edits",async t => {
    const {page,db,open,headline,status,reconnect,journal} = await editor(t,browser,script)
    await headline.fill("春の和菓子 🌸")
    const [valid] = await journal()
    await page.evaluate(({prefix,valid}) => {
      localStorage.clear()
      localStorage.setItem(prefix+"truncated","{")
      localStorage.setItem(prefix+"old",JSON.stringify({...JSON.parse(valid),state:"AQ=="}))
      localStorage.setItem(prefix+"valid",valid)
    },{prefix,valid})
    await open()
    assert.equal(await headline.inputValue(),"春の和菓子 🌸")
    await page.getByRole("button",{name:"Download originals"}).waitFor()
    await reconnect()
    await status("Draft synced")
    assert.equal(JSON.parse(db.state).fields.headline,"春の和菓子 🌸")
    assert.equal((await journal()).length,2)
  })

  await t.test("a delayed receipt cannot acknowledge a later keystroke",async t => {
    const {page,db,headline,status,reconnect,open,journal} = await editor(t,browser,script)
    const started = Promise.withResolvers(), release = Promise.withResolvers()
    db.pause = () => { started.resolve(); return release.promise }
    await headline.fill("First")
    await reconnect()
    await started.promise
    await headline.fill("First and second")
    db.refuse = true
    release.resolve()
    await page.getByText("Save interrupted",{exact:true}).waitFor()
    assert.equal(JSON.parse(db.state).fields.headline,"First")
    assert.equal(JSON.parse((await journal())[0]).fields.headline,"First and second")
    db.refuse = false
    await open()
    await status("Draft synced")
    assert.equal(JSON.parse(db.state).fields.headline,"First and second")
    assert.deepEqual(await journal(),[])
  })

  await t.test("a full device warns before closing until the server confirms",async t => {
    const {page,pending,headline,status,reconnect} = await editor(t,browser,script)
    await page.evaluate(()=>{ Storage.prototype.setItem = () => { throw new DOMException("Full","QuotaExceededError") } })
    await headline.fill("Keep me")
    await status("Keep tab open")
    assert.equal(await pending(),true)
    await reconnect()
    await status("Draft synced")
    assert.equal(await pending(),false)
  })

  await t.test("a peer edit arriving during Japanese input waits until the candidate is committed",async t => {
    const {page,db,headline,status,reconnect,open,journal} = await editor(t,browser,script)
    await headline.fill("Original on Saturday")
    const [peer] = await journal()
    await page.evaluate(()=>localStorage.clear())
    await open()
    await status("Offline")
    const started = Promise.withResolvers(), release = Promise.withResolvers()
    db.pauseRead = () => { started.resolve(); return release.promise }
    db.state = peer
    await reconnect()
    await started.promise
    await headline.evaluate(input => {
      input.focus()
      input.dispatchEvent(new CompositionEvent("compositionstart",{bubbles:true}))
      input.value = "春Original"
      input.dispatchEvent(new InputEvent("input",{bubbles:true,isComposing:true}))
    })
    const delivered = page.waitForResponse(r=>r.url().includes("/drafts/"))
    release.resolve()
    await (await delivered).finished()
    await page.evaluate(()=>new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve))))
    assert.equal(await headline.inputValue(),"春Original")
    assert.equal(db.state,peer)
    await headline.dispatchEvent("compositionend",{data:"春"})
    await status("Draft synced")
    assert.equal(await headline.inputValue(),"春Original on Saturday")
    assert.equal(JSON.parse(db.state).fields.headline,"春Original on Saturday")
  })

  await t.test("a damaged shared copy must be explicitly archived before replacement",async t => {
    const {page,db,headline,status,reconnect} = await editor(t,browser,script)
    const broken = db.state = '{"version":1'
    await headline.fill("Local work")
    await reconnect()
    await page.getByRole("button",{name:"Download shared original"}).waitFor()
    assert.equal(db.state,broken)
    page.once("dialog",dialog=>dialog.accept())
    await page.getByRole("button",{name:"Archive unreadable draft"}).click()
    await status("Draft synced")
    assert.deepEqual(db.archives,[broken])
    assert.equal(JSON.parse(db.state).fields.headline,"Local work")
  })
})
