// AI-generated TypeScript, model GPT-6, reasoning effort unavailable.
import * as Y from "yjs"
import {button, download, message, node, request, StudioError} from "./dom"
import type {FormModel} from "./document"

const remote = Symbol("server")
const prefix = "studio.draft.v1/"
const api = "/admin/editor/v1/drafts"
type Info = {key:string, title:string, url:string, edited:string}
type Copy = Info & {version:1, state:string, fields:Record<string,string>}
const revision = /^[0-9a-f]{64}$/

function base64(bytes:Uint8Array) {
  let binary = ""
  for (let i=0; i<bytes.length; i+=16384) binary += String.fromCharCode(...bytes.subarray(i,i+16384))
  return btoa(binary)
}
const update = (copy:Copy) => Uint8Array.from(atob(copy.state), c => c.charCodeAt(0))

function unpack(data:string,key:string): Copy {
  const copy = JSON.parse(data)
  if (copy?.version !== 1 || copy.key !== key || typeof copy.state !== "string" ||
      typeof copy.title !== "string" || typeof copy.url !== "string" ||
      typeof copy.edited !== "string" || copy.fields?.revision !== key)
    throw new Error("This draft needs a different version of Studio. Download a copy before continuing.")
  // Decode into a disposable document first. A truncated update can throw
  // partway through application. Do not let it touch the author's work.
  const check = new Y.Doc()
  try {
    Y.applyUpdate(check,update(copy))
    if (check.getMap("format").get("studio") !== 1) throw new Error("Unknown draft format.")
  } finally { check.destroy() }
  return copy
}

function localCopies(key = "") {
  const copies = new Map<string,Copy>()
  const unreadable = new Map<string,string>()
  try {
    for (let i=0; i<localStorage.length; i++) {
      const name = localStorage.key(i)
      if (!name?.startsWith(prefix)) continue
      const id = name.slice(prefix.length).split("/")[0]
      if (!revision.test(id) || (key && id !== key)) continue
      const bytes = localStorage.getItem(name)
      if (bytes === null) continue
      try { copies.set(name,unpack(bytes,id)) }
      catch { unreadable.set(name,bytes) }
    }
  } catch { /* Storage is unavailable. The next local edit reports this. */ }
  return {copies,unreadable}
}

function backups(unreadable:Map<string,string>) {
  const row = node("div","draft-row")
  row.append(node("span","hint warn","Some device drafts couldn’t be opened. Their originals are still on this device."),
    button("Download originals",()=>download("device-drafts.json",Object.fromEntries(unreadable)),"quiet"))
  return row
}

function forDownload(copy:Copy) {
  return {title:copy.title,editor:copy.url,updated:copy.edited,fields:copy.fields,version:copy.version,key:copy.key,state:copy.state}
}

function controls(form:HTMLFormElement, model:FormModel) {
  const actions = form.querySelector<HTMLElement>(".edit-actions")!
  const status = actions.querySelector<HTMLElement>(".save-status")!
  const notice = node("div","draft-message")
  notice.hidden = true
  notice.setAttribute("role","alert")
  const changes = node("div","draft-undo")
  const undo = button("Undo",() => model.undo.undo(),"quiet")
  const redo = button("Redo",() => model.undo.redo(),"quiet")
  changes.append(undo,redo)
  const update = () => {
    changes.hidden = !(model.undo.canUndo() || model.undo.canRedo())
    undo.disabled = !model.undo.canUndo()
    redo.disabled = !model.undo.canRedo()
  }
  update()
  const saveAs = button("Download",()=>{},"quiet")
  saveAs.title = "Download draft as JSON"
  saveAs.dataset.command = "Download this draft"
  saveAs.hidden = true
  const accessory = node("div","draft-meta")
  accessory.append(status,changes,saveAs)
  actions.prepend(accessory)
  actions.before(notice)
  return {saveAs,alert:(msg="") => {
    notice.textContent = msg
    notice.hidden = !msg
  },show:(msg:string,kind="") => {
    update()
    if (msg !== status.textContent) status.textContent = msg
    status.dataset.state = kind
  }}
}

export function target(form:HTMLFormElement) {
  const params = new URL(form.getAttribute("action")!,location.href).searchParams
  params.set("scope",form.dataset.editor!)
  if (form.dataset.editor === "title") params.set("path", (form.elements.namedItem("path") as HTMLInputElement).value)
  return params
}

export function connect(model:FormModel, preview:()=>void) {
  const {form,doc} = model
  const key = (form.elements.namedItem("revision") as HTMLInputElement).value
  if (!revision.test(key)) throw new Error("Unknown editor version.")
  const client = prefix + key + "/" + crypto.randomUUID()
  let journal = ""
  const path = api + "/" + key + "?" + target(form)
  const info = {key,title:document.querySelector(".edit-heading")?.textContent || document.title.replace(/ · Studio$/,""),
    url:form.dataset.editor === "site" ? "/admin#site-details" :
      location.pathname + location.search + (form.dataset.editor === "title" ? "#page-title" : "")}
  const {show,alert,saveAs} = controls(form,model)
  const {copies,unreadable} = localCopies(key)
  if (unreadable.size && !document.getElementById("studio-drafts")) form.before(backups(unreadable))
  const channel = typeof BroadcastChannel === "function" ? new BroadcastChannel(prefix+key) : null
  let generation = 0, synced = 0, reviewed = 0
  let head = "none", remembered = false, closed = false, publishing = false
  let composing = false
  let timer = 0, inFlight:Promise<void> | null = null
  const snapshot = ():Copy => ({...info,version:1,state:base64(Y.encodeStateAsUpdate(doc)),
    fields:Object.fromEntries(model.params()),edited:new Date().toISOString()})
  saveAs.onclick = () => download("draft-"+key.slice(0,8)+".json",forDownload(snapshot()))

  const keep = () => {
    // Immutable journal names prevent another tab acknowledging an older
    // copy from deleting our latest keystroke between getItem and removeItem.
    const next = client + "/" + generation
    try {
      localStorage.setItem(next,JSON.stringify(snapshot()))
      const prior = journal
      journal = next
      remembered = true
      if (prior) localStorage.removeItem(prior)
    } catch { remembered = false }
    saveAs.hidden = false
    if (remembered) show("Saved on device","local")
    else show("Keep tab open","warning")
  }
  const acknowledge = () => {
    // Only remove copies that we actually read and merged, and only if
    // the original tab has not replaced them since that read.
    try {
      if (journal) localStorage.removeItem(journal)
      journal = ""
      for (const [name,copy] of copies) {
        if (localStorage.getItem(name) === JSON.stringify(copy)) localStorage.removeItem(name)
      }
      copies.clear()
    } catch { /* The server has the durable copy. */ }
    saveAs.hidden = head === "none"
    show(head === "none" ? (target(form).has("new") ? "New draft" : "Published") : "Draft synced","synced")
  }

  let recovery:HTMLElement | undefined
  const clearRecovery = () => {
    recovery?.remove()
    recovery = undefined
  }
  const pull = async () => {
    const response = await request(path,{headers:{"X-Studio-Draft":head}})
    const next = response.headers.get("X-Studio-Draft")
    if (!next || (next !== "none" && !revision.test(next)) || (response.status === 204 && next !== head))
      throw new Error("Studio did not confirm your draft version.")
    if (response.status === 204) { clearRecovery(); return }
    if (next === "none" && head !== "none") {
      closed = true
      throw new StudioError(409,"This draft was archived. Download your work or reload the latest version.")
    }
    if (next !== "none") {
      const data = await response.text()
      // An in-flight request may have started before the input method.
      // Re-fetch after compositionend rather than replacing its active text.
      if (composing) return
      const before = model.params().toString()
      let saved:Copy
      try { saved = unpack(data,key) }
      catch {
        recover(data,next)
        throw new Error("Studio couldn’t open the shared draft. It hasn’t been replaced.")
      }
      Y.applyUpdate(doc,update(saved),remote)
      model.refresh()
      if (before !== model.params().toString()) {
        reviewed++
        preview()
      }
    }
    clearRecovery()
    head = next
  }

  const sync = async () => {
    for (let attempt=0; attempt<4; attempt++) {
      if (composing) return
      await pull()
      if (closed || composing) return
      if (synced === generation) { acknowledge(); return }
      const version = generation
      const payload = JSON.stringify(snapshot())
      if (new Blob([payload]).size > 1024*1024)
        throw new Error("This draft exceeds 1 MiB. Download a copy and split this section before publishing.")
      try {
        const res = await request(path, {method:"POST",body:payload,
          headers:{"X-Studio-Draft":head,"Content-Type":"application/octet-stream"}})
        const next = res.headers.get("X-Studio-Draft")
        if (!next || !revision.test(next)) throw new Error("No save receipt. Keep this tab open.")
        head = next
        synced = version
        channel?.postMessage("saved")
        if (synced === generation) { acknowledge(); return }
      } catch (e) {
        if (!(e instanceof StudioError) || e.status !== 409) throw e
        // Someone saved after our GET. Pull and merge, then CAS again.
      }
    }
    if (synced !== generation) throw new Error("Still merging edits. Review the draft and try again.")
  }
  const report = (error:unknown) => {
    if (error instanceof StudioError && error.status === 409) closed = true
    show(closed ? "Review changes" : synced !== generation ? remembered ? "On device only" : "Keep tab open" : "Offline","warning")
    alert(message(error))
    saveAs.hidden = false
  }
  const run = () => {
    if (inFlight) return inFlight
    inFlight = sync().finally(() => { inFlight = null })
    return inFlight
  }
  let failed = false
  const background = async () => {
    if (closed || publishing || inFlight) return
    try {
      await run()
      // A preview POST may have failed with the draft while access was
      // unavailable. Render the recovered version without another keystroke.
      if (failed) { alert(); failed = false; preview() }
    } catch (e) { failed = true; report(e) }
  }
  const schedule = (delay = 450) => {
    window.clearTimeout(timer)
    timer = window.setTimeout(background,delay)
  }
  const recover = (data:string,version:string) => {
    if (recovery?.dataset.version === version) return
    recovery?.remove()
    recovery = node("div","draft-row")
    recovery.dataset.version = version
    const archive = button("Archive unreadable draft",async () => {
      if (!confirm("Archive this shared version? It will be kept on the server. This tab’s work can then sync.")) return
      archive.disabled = true
      try {
        await request(api + "/" + key + "/archive",{method:"POST",headers:{"X-Studio-Draft":version}})
        // A valid draft may already have been loaded before a damaged
        // replacement appeared. Restore that work, too, on the next sync.
        if (head !== "none" && generation === synced) { generation++; keep() }
        head = "none"
        clearRecovery()
        schedule(0)
      } catch (e) {
        alert(message(e))
        archive.disabled = false
      }
    },"quiet")
    recovery.append(button("Download shared original",()=>download("shared-draft.json",{key,version,data}),"quiet"),archive)
    form.querySelector(".edit-actions")!.before(recovery)
  }
  doc.on("update",(_bytes:Uint8Array,origin:unknown) => {
    model.refresh()
    if (origin === remote) return
    generation++
    keep()
    preview()
    schedule()
  })
  if (copies.size) {
    for (const copy of copies.values()) Y.applyUpdate(doc,update(copy),remote)
    generation++
    model.refresh()
    keep()
    preview()
  } else show("Checking drafts…")
  if (channel) channel.onmessage = () => schedule(25)
  form.addEventListener("compositionstart",() => { composing = true })
  const finishedComposing = () => {
    if (composing) { composing = false; schedule(0) }
  }
  form.addEventListener("compositionend",finishedComposing)
  form.addEventListener("focusout",finishedComposing)
  window.addEventListener("online",() => schedule(0))
  window.addEventListener("focus",() => schedule(0))
  window.addEventListener("beforeunload",event => {
    if (synced !== generation && !remembered) { event.preventDefault(); event.returnValue = true }
  })
  window.setInterval(() => {
    if (!document.hidden || synced !== generation) void background()
  },2300)
  void background()

  const submit = async () => {
    if (publishing || closed || composing || !form.reportValidity()) return
    const prior = reviewed, start = generation
    publishing = true
    form.inert = true
    show("Publishing…")
    alert()
    try {
      if (inFlight) await inFlight
      await run()
      if (closed || synced !== generation || generation !== start || reviewed !== prior)
        throw new Error("The draft changed. Review the merged edits, then publish again.")
      const body = model.params()
      body.set("draftVersion", head)
      body.set("action","save")
      const res = await request(form.getAttribute("action")!,{method:"POST", body,headers:{"X-Studio":"1"}})
      const result = await res.json()
      if (typeof result.location !== "string" || !result.location.startsWith("/admin")) throw new Error("Missing publication receipt.")
      closed = true
      channel?.postMessage("published")
      show("Published","synced")
      const destination = new URL(result.location,location.origin)
      // Always load the new revision, even on an anchor-only navigation.
      if (location.pathname === destination.pathname && location.search === destination.search) {
        history.replaceState(null,"",destination)
        location.reload()
      } else location.assign(destination.href)
    } catch (e) {
      if (e instanceof StudioError && e.status === 409) {
        // A later draft may have arrived between sync and publication.
        try { await pull() } catch (error) { report(error); return }
      }
      show("Not published","warning")
      saveAs.hidden = false
      alert(message(e))
    } finally { form.inert = false; publishing = false }
  }
  form.onsubmit = event => { event.preventDefault(); void submit() }
  document.addEventListener("keydown",event => {
    if (!(event.ctrlKey || event.metaKey) || event.key.toLowerCase() !== "s") return
    event.preventDefault()
    if (!event.shiftKey) {
      // A familiar save shortcut is deliberately a draft save, not a
      // publication. Publishing is always an explicit, labelled action.
      if (!closed && !publishing) void run().catch(report)
    }
  })
}

export async function showDrafts() {
  const box = document.getElementById("studio-drafts")
  if (!box) return
  const {copies,unreadable} = localCopies()
  const items = new Map<string,Info>()
  let offline = false
  try {
    const entries:Info[] = await (await request(api)).json()
    for (const entry of entries) items.set(entry.key,entry)
  } catch { offline = true }
  for (const copy of copies.values()) items.set(copy.key,copy)
  if (!items.size && !offline && !unreadable.size) return
  box.classList.add("card","draft-list")
  box.append(node("h2","","Continue editing"))
  if (offline) box.append(node("p","hint","Server drafts are unavailable. Reconnect to check for more."))
  box.hidden = false
  if (unreadable.size) box.append(backups(unreadable))
  for (const item of items.values()) {
    const row = node("div","draft-row")
    const link = node("a","",item.title)
    const local = [...copies.values()].filter(c=>c.key === item.key)
    if (item.url.startsWith("/admin")) link.href = item.url
    const action = button("Download",async () => {
      action.disabled = true
      const documents:unknown[] = local.map(forDownload)
      try {
        if (!offline) {
          const data = await (await request(api + "/" + item.key)).text()
          if (data) {
            try { documents.push(forDownload(unpack(data,item.key))) }
            catch { documents.push({key:item.key,data}) }
          }
        }
        if (!documents.length) throw new Error("This draft is no longer available. Refresh the list.")
      } catch (e) { row.append(node("p","hint",message(e))) }
      finally { action.disabled = false }
      // Browsers often block multiple downloads from a single click.
      if (documents.length) download("draft-"+item.key.slice(0,8)+".json",
        documents.length === 1 ? documents[0] : {copies:documents})
    },"quiet")
    row.append(link,node("span","muted",local.length ? "On this device" : "Synced"),action)
    box.append(row)
  }
}
