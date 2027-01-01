// AI-generated TypeScript, model GPT-6, reasoning effort unavailable.
import {all,button,node,request,message} from "./dom"
import {adjust, originalRatio, photos, searchTerms, thumbnail, usage, type Photo} from "./framing"
import {placementRatio} from "./preview"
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

async function upload(file:File,shrink = true) {
  const data = new FormData()
  data.append("file",shrink ? await optimized(file) : file)
  const res = await request("/admin/upload?json=1",{method:"POST",body:data,signal:AbortSignal.timeout(120000)})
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
          opener.replaceChildren(thumbnail(photo),node("span","photo-edit-label","Adjust framing"))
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

async function picker(field: HTMLInputElement, update:(list:Photo[])=>void) {
  const dialog = node("dialog","media-picker")
  dialog.setAttribute("aria-label","Choose an image")
  const head = node("header","page-head")
  head.append(node("h2","","Choose an image"),button("Cancel",()=>dialog.close(),"quiet"))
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
  const grid = node("div","picker-grid")
  const status = node("p","hint","Loading photos…")
  status.setAttribute("role","status")
  dialog.append(head,controls,status,grid)
  document.body.append(dialog)
  dialog.showModal()
  filter.focus()
  dialog.onclose = () => { dialog.remove(); field.focus({preventScroll:true}) }
  const use = (url:string) => {
    if (!dialog.open || !field.isConnected) return
    field.value = url
    field.dispatchEvent(new Event("input",{bubbles:true}))
    dialog.close()
  }
  let busy = false
  choose.onchange = async () => {
    if (!choose.files?.[0]) return
    busy = true
    status.textContent = "Uploading…"
    try {
      use(await upload(choose.files[0]))
      update(await photos())
    }
    catch (e) { status.textContent = message(e) }
    finally { busy = false }
  }
  try {
    const data = await photos()
    update(data)
    const show = () => {
      const query = filter.value.trim().toLowerCase()
      const photos = data.filter(p=>searchTerms(p).includes(query))
      if (!busy) status.textContent = photos.length ? photos.length+" photos" : "No photos found. Try another search or upload a new photo."
      grid.replaceChildren(...photos.map(p => {
        const b = button(p.name,()=>use(p.url),"quiet")
        b.prepend(thumbnail(p))
        b.setAttribute("aria-pressed",String(p.url === field.value))
        return b
      }))
    }
    filter.oninput = show
    show()
  } catch (e) { status.textContent = message(e) }
}

export function imageFields(model:FormModel, preview:()=>void) {
  const catalog = new Map<string,Photo>()
  const tools = new WeakMap<HTMLElement,()=>void>()
  const update = (list:Photo[]) => {
    for (const photo of list) catalog.set(photo.url,photo)
    render()
  }
  function attach(box:HTMLElement) {
    const input = box.querySelector("input")!
    const ratio = box.closest("fieldset")!.querySelector<HTMLInputElement>('input[name$="-aspect"]')!
    const choose = button("Choose image",()=>void picker(input,update))
    const framing = button("Adjust framing",()=>{
      const photo = catalog.get(input.value)
      if (photo) adjust(photo,next=>{update([next]);preview()},placementRatio(model.form,input) || ratio.valueAsNumber)
    })
    const frame = node("div","placed-photo")
    const strip = node("div","photo-actions")
    let current:Photo|undefined, natural = 0
    const match = button("Use photo ratio",()=>{
      if (natural<0.01 || natural>100) return
      ratio.value = String(natural)
      ratio.dispatchEvent(new Event("input",{bubbles:true}))
    },"quiet")
    match.title = "Match the original width and height proportions. The height limit still applies."
    strip.append(choose,framing,match)
    box.append(frame,strip)
    const refresh = () => {
      const next = catalog.get(input.value)
      if (current !== next) {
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
      match.hidden = natural<0.01 || natural>100 || Math.abs(natural-ratio.valueAsNumber)<0.000001
    }
    return refresh
  }
  let started = false
  function render() {
    for (const box of all(".image-picker",model.form)) {
      if (!tools.has(box)) tools.set(box,attach(box))
      tools.get(box)!()
      if (!started) {
        started = true
        void photos().then(update).catch(()=>{ started = false })
      }
    }
  }
  render()
  // FormModel refreshes local, undo and remote changes before this listener.
  model.doc.on("update",render)
}
