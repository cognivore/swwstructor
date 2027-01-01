// AI-generated TypeScript, model GPT-6, reasoning effort unavailable.
import {all,button,node,request,message} from "./dom"
import {adjust, originalRatio, photos, searchTerms, thumbnail, usage, type Photo} from "./framing"
import {watchPlacements} from "./preview"
import {measurePhoto, placement} from "./placement"
import type {FormModel} from "./document"

async function optimized(file: File) {
  if (!/^image\/(jpeg|png|webp|heic|heif|avif)$/i.test(file.type)) return file
  try {
    const bitmap = await createImageBitmap(file)
    const ratio = Math.min(1,2000/Math.max(bitmap.width,bitmap.height))
    const canvas = node("canvas")
    canvas.width = Math.max(1,Math.round(bitmap.width * ratio))
    canvas.height = Math.max(1,Math.round(bitmap.height * ratio))
    const context = canvas.getContext("2d")
    if (!context) { bitmap.close(); return file }
    context.drawImage(bitmap,0,0,canvas.width,canvas.height)
    bitmap.close()
    const type = /png|webp|avif/.test(file.type) ? "image/webp" : "image/jpeg"
    const blob = await new Promise<Blob|null>(ok => canvas.toBlob(ok,type,0.87))
    if (!blob || (blob.size >= file.size && !/hei[cf]/.test(file.type))) return file
    return new File([blob],file.name.replace(/\.[^.]+$/,"") + (blob.type === "image/webp" ? ".webp" : ".jpg"),{type:blob.type})
  } catch { return file }
}

async function upload(file:File,shrink = true,cancel?:AbortSignal) {
  const data = new FormData()
  data.append("file",shrink ? await optimized(file) : file)
  const timeout = AbortSignal.timeout(120000)
  const signal = cancel ? AbortSignal.any([timeout,cancel]) : timeout
  const res = await request("/admin/upload?json=1",{method:"POST",body:data,signal})
  const result = await res.json()
  if (!result.saved?.[0]) throw new Error(result.errors?.join(" ") || "Upload failed.")
  return "/media/"+encodeURIComponent(result.saved[0])
}

export function library() {
  const form = document.getElementById("upload") as HTMLFormElement | null
  if (!form) return
  const choose = form.querySelector<HTMLInputElement>("#pick")!
  const drop = form.querySelector<HTMLElement>("#drop")!
  const log = form.querySelector<HTMLElement>("#uplog")!
  const shrink = form.querySelector<HTMLInputElement>("#docompress")!
  form.querySelector<HTMLElement>("#compress-row")!.hidden = false
  form.querySelector<HTMLButtonElement>("button")!.hidden = true
  choose.classList.add("studio-sr")
  const send = async (files:File[]) => {
    if (choose.disabled || !files.length) return
    choose.disabled = true
    let ok = 0
    log.replaceChildren()
    for (const file of files) {
      const li = node("li","","Uploading “"+file.name+"”…")
      log.append(li)
      try {
        const url = await upload(file,shrink.checked)
        li.textContent = file.name + " uploaded. "
        const copy = button("Copy URL",()=>{})
        copy.dataset.copyUrl = url
        li.append(copy)
        ok++
      } catch (error) { li.textContent = file.name + " · " + message(error) }
    }
    choose.value = ""
    choose.disabled = false
    if (ok === files.length) location.assign("/admin/media?uploaded="+ok+"#library")
    else if (ok) log.after(button("View uploads",()=>location.reload()))
  }
  choose.onchange = () => { void send(Array.from(choose.files || [])) }
  drop.ondragover = e => { e.preventDefault(); drop.classList.add("over") }
  drop.ondragleave = () => drop.classList.remove("over")
  drop.ondrop = e => {
    e.preventDefault()
    drop.classList.remove("over")
    void send(Array.from(e.dataTransfer?.files || []))
  }
  const search = document.getElementById("find-photo") as HTMLInputElement
  const cards = all(".mediacard")
  const count = node("span","hint")
  count.setAttribute("role","status")
  search.after(count)
  search.oninput = () => {
    const query = search.value.trim().toLowerCase()
    for (const card of cards) {
      const terms = card.dataset.terms || card.querySelector("code")?.textContent?.toLowerCase()
      card.hidden = !terms?.includes(query)
    }
    form.hidden = !!query && !choose.disabled && !log.childElementCount
    for (const group of all("#library .card")) {
      group.hidden = !!query && !group.querySelector(".mediacard:not([hidden])")
    }
    const found = cards.filter(card=>!card.hidden).length
    count.textContent = !query ? "" : found ? found+(found===1?" match":" matches") : "No photos match. Try a different filename or page."
  }
  search.placeholder = "Find by filename or page…"
  const retry = button("Retry",()=>void enable())
  const note = node("div","hint")
  note.setAttribute("role","status")
  form.after(note)
  // Retain the server-rendered links until the framing service is ready.
  async function enable() {
    note.replaceChildren()
    try {
      const list = new Map((await photos()).map(item=>[item.url,item]))
      for (const card of cards) {
        const link = card.querySelector("a")
        const item = list.get(link?.getAttribute("href") || "")
        if (!item || !link) continue
        let photo = item
        const opener = button("",()=>adjust(photo,refresh),"photo-edit")
        opener.setAttribute("aria-label","Adjust framing for "+photo.name)
        const used = node("span","photo-usage")
        card.querySelector(".meta")!.append(used)
        function refresh(next:Photo) {
          photo = next
          const label = node("span","photo-edit-label","Adjust framing")
          if (photo.frame.fit==="contain") label.append(node("span","","Whole photo"))
          else if (photo.frame.zoom>100) label.append(node("span","",photo.frame.zoom+"% zoom"))
          opener.replaceChildren(thumbnail(photo,"original"),label)
          used.textContent = usage(photo)
          used.title = usage(photo,Infinity)
          card.dataset.terms = searchTerms(photo)
        }
        refresh(photo)
        link.replaceWith(opener)
      }
      search.dispatchEvent(new Event("input"))
      note.remove()
    } catch (error) { note.append("Framing unavailable. "+message(error)+" ",retry) }
  }
  void enable()
}

function picker(target:ReturnType<typeof placement>, natural:number, visible:number|undefined, update:(list:Photo[])=>void) {
  const before = target.snapshot()
  const shape = visible || target.aspect.valueAsNumber || 1
  let follow = target.follow(natural,visible)
  const controller = new AbortController()
  const dialog = node("dialog","media-picker")
  dialog.setAttribute("aria-label","Choose an image")
  const head = node("div","page-head")
  const cancel = button("Cancel",()=>dialog.close(),"quiet")
  head.append(node("h2","","Choose an image"),cancel)
  const filter = node("input")
  filter.type = "search"
  filter.placeholder = "Search filenames or pages"
  filter.setAttribute("aria-label",filter.placeholder)
  const choose = node("input","studio-sr")
  choose.type = "file"
  choose.accept = "image/*,.heic,.heif,.avif"
  const add = node("label","button","Upload photo")
  add.append(choose)
  const controls = node("div","inline")
  controls.append(filter,add)
  const options = node("div","picker-options")
  const modes = node("div","frame-modes")
  modes.setAttribute("role","group")
  modes.setAttribute("aria-label","Frame for this image")
  const match = button("Match photo",()=>mode(true))
  const fixed = button("Keep frame",()=>mode(false))
  const hint = node("p","hint")
  hint.id = "placement-hint"
  modes.setAttribute("aria-describedby",hint.id)
  modes.append(match,fixed)
  options.append(modes,hint)
  const grid = node("div","picker-grid")
  const status = node("p","hint","Loading photos…")
  status.setAttribute("role","status")
  dialog.append(head,controls,options,status,grid)
  document.body.append(dialog)
  dialog.showModal()
  if (!matchMedia("(pointer: coarse)").matches) filter.focus()
  dialog.onclose = () => { controller.abort(); dialog.remove() }
  dialog.onkeydown = e => e.stopPropagation()
  let busy = false, ready = false, stale = false, generation = 0, list:Photo[] = []
  function mode(next:boolean) {
    follow = next
    match.setAttribute("aria-pressed",String(next))
    fixed.setAttribute("aria-pressed",String(!next))
    hint.textContent = next ? "The frame follows the photo’s proportions." : "Preview the photo in the current frame."
    if (ready) show(grid.scrollTop)
  }
  function show(scroll=0) {
    const query = filter.value.trim().toLowerCase()
    const results = list.filter(p=>searchTerms(p).includes(query))
    if (!busy) status.textContent = results.length ? results.length+(results.length===1?" photo":" photos") :
      "No photos found. Try another search or upload a new photo."
    grid.replaceChildren(...results.map(p => {
      const b = button(p.name,()=>void use(p.url),"quiet")
      const mat = node("span","picker-mat")
      const zoomed = p.frame.fit==="cover" && p.frame.zoom>100
      const view = thumbnail(p,follow && !zoomed ? "original" : "framed")
      if (!follow) view.style.setProperty("--aspect",String(shape))
      else if (zoomed) {
        const img = view.querySelector("img")!
        img.onload = () => originalRatio(img,r=>view.style.setProperty("--aspect",String(r)))
      }
      if (zoomed) b.append(node("span","hint",p.frame.zoom+"% zoom"))
      mat.append(view)
      b.prepend(mat)
      b.setAttribute("aria-pressed",String(p.url === before[0]))
      return b
    }))
    grid.scrollTop = scroll
  }
  async function load(uploaded=false) {
    const seq = ++generation
    try {
      const data = await photos()
      if (seq!==generation || !dialog.open) return
      // The user can open a gallery row before its lazy thumbnail loads.
      // Resolve the current photo before offering an initial choice. Never
      // fetch a free-form URL supplied in the draft to make that decision.
      if (!uploaded && waiting && data.some(p=>p.url===before[0])) {
        const ratio = await measurePhoto(before[0],controller.signal).catch(()=>0)
        if (!dialog.open) return
        mode(target.follow(ratio,visible))
      }
      list = data
      ready = true
      update(data)
      if (uploaded) filter.value = ""
      show()
    } catch (e) {
      if (uploaded) throw new Error("The photo was uploaded. Reopen the picker to find it in Media.")
      if (seq===generation && !busy) status.textContent = message(e)
    } finally {
      if (waiting) choose.disabled = modes.inert = false
    }
  }
  async function use(source:string|File) {
    if (busy || stale || !dialog.open) return
    busy = controls.inert = modes.inert = grid.inert = true
    status.textContent = typeof source==="string" ? "Checking photo…" : "Uploading…"
    try {
      const url = typeof source==="string" ? source : await upload(source,true,controller.signal)
      if (!dialog.open) return
      // Keep an uploaded file available even if placement fails.
      if (typeof source!=="string") await load(true)
      if (!dialog.open) return
      const ratio = follow ? await measurePhoto(url,controller.signal) : undefined
      if (!dialog.open) return
      if (!target.src.isConnected || target.snapshot().some((v,i)=>v!==before[i])) {
        stale = true
        status.textContent = "This frame changed while you were choosing. Review the latest draft before replacing it."
        cancel.focus()
        return
      }
      target.apply(url,ratio)
      dialog.close()
    } catch (e) { status.textContent = message(e) }
    finally {
      choose.value = ""
      busy = false
      controls.inert = modes.inert = grid.inert = stale
    }
  }
  choose.onchange = () => { if (choose.files?.[0]) void use(choose.files[0]) }
  filter.oninput = () => { if (ready) show() }
  filter.onkeydown = e => {
    if (e.isComposing || (e.key!=="ArrowDown" && e.key!=="Enter")) return
    e.preventDefault()
    const first = grid.querySelector("button")
    if (e.key==="Enter" && grid.childElementCount===1) first?.click()
    else first?.focus()
  }
  mode(follow)
  const waiting = target.gallery && !!before[0] && !natural
  if (waiting) choose.disabled = modes.inert = true
  void load()
}

export function imageFields(model:FormModel, preview:()=>void) {
  const catalog = new Map<string,Photo>()
  const tools = new WeakMap<HTMLElement,ReturnType<typeof attach>>()
  const update = (list:Photo[]) => {
    for (const photo of list) catalog.set(photo.url,photo)
    render()
  }
  function attach(box:HTMLElement) {
    const target = placement(model,box)
    const input = target.src
    const size = target.aspect.closest("details")!
    const description = node("span","hint")
    size.querySelector("summary")!.append(description)
    let visible:number|undefined, current:Photo|undefined, natural = 0
    let last = target.snapshot()
    const choose = button("Choose image",()=>picker(target,natural,visible,update))
    const framing = button("Adjust framing",()=>{
      const photo = catalog.get(input.value)
      if (photo) adjust(photo,next=>{update([next]);preview()},visible || target.aspect.valueAsNumber)
    })
    const frame = node("div","placed-photo")
    const strip = node("div","photo-actions")
    const match = button("Use photo ratio",()=>{
      if (natural<0.01 || natural>100) return
      target.apply(input.value,natural)
    },"quiet")
    match.title = "Match this frame to the photo’s proportions and allow room for its full height."
    strip.append(choose,framing,match)
    box.append(frame,strip)
    function refresh() {
      const next = catalog.get(input.value)
      const snapshot = target.snapshot()
      if (snapshot.some((v,i)=>last[i]!==v)) visible = undefined
      last = snapshot
      if (current?.url!==next?.url || current?.revision!==next?.revision) {
        current = next
        natural = 0
        frame.replaceChildren()
        if (next) {
          const thumb = thumbnail(next)
          const image = thumb.querySelector("img")!
          image.onload = () => originalRatio(image,aspect=>{
            if (current!==next) return
            natural = Number(aspect.toFixed(6))
            refresh()
          })
          frame.append(thumb)
        }
      }
      frame.hidden = framing.hidden = !current
      const ratio = visible || target.aspect.valueAsNumber
      if (ratio>0) frame.style.setProperty("--aspect",String(ratio))
      const fits = target.matches(natural,visible)
      const label = !natural ? "" : fits ? "Photo proportions" : "Custom frame"
      if (description.textContent!==label) description.textContent = label
      // Keep a repair available for a short cap, even if it only clips
      // at larger widths. Bring it forward whenever the crop is visible.
      match.hidden = natural<0.01 || natural>100 || fits && target.cap.valueAsNumber>=target.height(natural)
      const parent = fits ? size : strip
      if (match.parentElement!==parent) parent.append(match)
    }
    return {refresh,measure(ratio?:number) { visible=ratio; refresh() }}
  }
  let started = false
  function render() {
    for (const box of all(".image-picker",model.form)) {
      if (!tools.has(box)) tools.set(box,attach(box))
      tools.get(box)!.refresh()
      if (!started) {
        started = true
        void photos().then(update).catch(()=>{ started = false })
      }
    }
  }
  render()
  if (model.form.dataset.editor==="section")
    watchPlacements(model.form,(box,ratio)=>tools.get(box)?.measure(ratio))
  // FormModel refreshes local, undo and remote changes before this listener.
  model.doc.on("update",render)
}
