// AI-generated TypeScript, model GPT-6, reasoning effort unavailable.
import {all,button,node,request,message} from "./dom"

type Photo = {name:string,url:string,bytes:number}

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
    for (const card of cards) card.hidden = !card.querySelector("code")?.textContent?.toLowerCase().includes(search.value.trim().toLowerCase())
    count.textContent = search.value ? cards.filter(card=>!card.hidden).length + " matches" : ""
  }
}

async function picker(field: HTMLInputElement) {
  const dialog = node("dialog","media-picker")
  dialog.setAttribute("aria-label","Choose an image")
  const head = node("header","page-head")
  head.append(node("h2","","Choose an image"),button("Cancel",()=>dialog.close(),"quiet"))
  const filter = node("input")
  filter.type = "search"
  filter.placeholder = "Search filenames"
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
    try { use(await upload(choose.files[0])) }
    catch (e) { status.textContent = message(e) }
    finally { busy = false }
  }
  try {
    const data = await (await request("/admin/editor/v1/media")).json() as Photo[]
    const show = () => {
      const photos = data.filter(p=>p.name.toLowerCase().includes(filter.value.trim().toLowerCase()))
      if (!busy) status.textContent = photos.length ? photos.length+" photos" : "No photos found. Try another search or upload a new photo."
      grid.replaceChildren(...photos.map(p => {
        const b = button(p.name,()=>use(p.url),"quiet")
        const img = node("img")
        img.alt = ""
        img.loading = "lazy"
        img.src = p.url
        b.prepend(img)
        b.setAttribute("aria-pressed",String(p.url === field.value))
        return b
      }))
    }
    filter.oninput = show
    show()
  } catch (e) { status.textContent = message(e) }
}

export function imageFields(form:HTMLFormElement) {
  const add = () => {
    for (const box of all(".image-picker:not([data-ready])",form)) {
      box.dataset.ready = ""
      const input = box.querySelector("input")!
      box.append(button("Choose image",()=>void picker(input)))
    }
  }
  add()
  new MutationObserver(add).observe(form,{childList:true,subtree:true})
}
