// AI-assisted TypeScript, model GPT-6, reasoning effort unavailable.
import {button, message, node, request, StudioError} from "./dom"
import type {PhotoFrame as Frame} from "../../ts/src/content"

export type Photo = {
  name:string, url:string, bytes:number, frame:Frame, revision:string, pages:string[], ratios:number[]
}
const original:Frame = {x:50, y:50, zoom:100, fit:"cover"}
const same = (a:Frame,b:Frame) => a.x===b.x && a.y===b.y && a.fit===b.fit && a.zoom===b.zoom

export async function photos(): Promise<Photo[]> {
  return (await request("/admin/editor/v1/media")).json()
}

// The visitor renderer uses the same alignment and transform origin.
// No new image requests or pixel buffers are needed while dragging.
export function positionPhoto(img:HTMLImageElement, f:Frame) {
  const whole = f.fit === "contain"
  const point = whole ? "center" : f.x+"% "+f.y+"%"
  img.style.objectFit = f.fit
  img.style.objectPosition = img.style.transformOrigin = point
  img.style.transform = whole || f.zoom===100 ? "none" : "scale("+f.zoom/100+")"
}

export function thumbnail(photo:Photo) {
  const box = node("span","photo-thumb")
  const img = node("img")
  img.alt = ""
  img.loading = "lazy"
  img.src = photo.url
  positionPhoto(img,photo.frame)
  box.append(img)
  return box
}

// WebKit can report the rounded SVG viewport as the intrinsic size of
// an attached image. Read vector proportions outside the layout.
export function originalRatio(image:HTMLImageElement, ready:(ratio:number)=>void) {
  const report = (source:HTMLImageElement) => {
    if (source.naturalWidth && source.naturalHeight) ready(source.naturalWidth/source.naturalHeight)
  }
  if (/\.svg$/i.test(image.src)) {
    const source = new Image()
    source.onload = () => report(source)
    source.onerror = () => report(image)
    source.src = image.src
  } else report(image)
}

// Preserve only the four controls in this tab across a mobile background
// eviction or reload. Never store image bytes or touch the section draft.
function recovery(photo:Photo) {
  const key = "studio-framing:"+photo.url
  function store(frame?:Frame) {
    try {
      if (frame) sessionStorage.setItem(key,JSON.stringify({revision:photo.revision,frame}))
      else sessionStorage.removeItem(key)
      return true
    } catch { return false }
  }
  function read():Frame|undefined {
    try {
      const entry = JSON.parse(sessionStorage.getItem(key) || "null")
      if (!entry || entry.revision!==photo.revision) return
      const {x,y,zoom,fit} = entry.frame
      if ([x,y,zoom].every(Number.isInteger) && x>=0 && x<=100 && y>=0 && y<=100 &&
          zoom>=100 && zoom<=250 && (fit==="cover" || fit==="contain")) return {x,y,zoom,fit}
    } catch { /* Storage may be disabled. Keep working in memory. */ }
  }
  return {store,read}
}

function destinations(photo:Photo) {
  return photo.pages.map(path=>{
    const name = path.replace(/^\//,"").replaceAll("-"," ")
    return name ? name[0].toUpperCase()+name.slice(1) : "Home"
  })
}

export function searchTerms(photo:Photo) {
  return [photo.name,...photo.pages,...destinations(photo)].join(" ").toLowerCase()
}

export function usage(photo:Photo,limit=1) {
  const pages = destinations(photo)
  if (!pages.length) return "No linked pages"
  if (pages.length>limit) return "Used on "+pages.length+" pages"
  return "Used on "+new Intl.ListFormat("en").format(pages)
}

function slider(label:string, min:number, max:number, change:(value:number)=>void) {
  const row = node("label","frame-slider")
  const input = node("input")
  input.type = "range"
  input.min = String(min)
  input.max = String(max)
  input.oninput = () => change(input.valueAsNumber)
  const output = node("span")
  output.setAttribute("aria-hidden","true")
  row.append(label,input,output)
  return {row, update(value:number,disabled:boolean) {
    input.disabled = disabled
    input.value = String(value)
    input.setAttribute("aria-valuetext",value+"%")
    output.textContent = value+"%"
  }}
}

// Show exactly which part of the source is visible in the selected shape.
// Percentage positioning divides any overflow at the chosen focus point.
function outline(box:HTMLElement, frame:Frame, source:number, target:number) {
  const w = Math.min(1,target/source)*100/frame.zoom
  const h = Math.min(1,source/target)*100/frame.zoom
  box.style.width = w*100+"%"
  box.style.height = h*100+"%"
  box.style.left = frame.x*(1-w)+"%"
  box.style.top = frame.y*(1-h)+"%"
}

const clamp = (n:number) => Math.round(Math.max(0,Math.min(100,n)))
function bindFocus(surface:HTMLButtonElement, frame:Frame, draw:()=>void) {
  let pointer:number | undefined
  const move = (e:PointerEvent) => {
    if (e.pointerId!==pointer) return
    const rect = surface.getBoundingClientRect()
    frame.x = clamp(100*(e.clientX-rect.left)/rect.width)
    frame.y = clamp(100*(e.clientY-rect.top)/rect.height)
    draw()
  }
  surface.onpointerdown = e => {
    if (surface.disabled || pointer!==undefined || !e.isPrimary || e.button!==0) return
    pointer = e.pointerId
    surface.setPointerCapture(pointer)
    move(e)
  }
  surface.onpointermove = move
  surface.onpointerup = e => {
    move(e)
    if (pointer===e.pointerId) pointer = undefined
  }
  surface.onpointercancel = () => { pointer = undefined }
  surface.onlostpointercapture = e => { if (pointer===e.pointerId) pointer = undefined }
  surface.onkeydown = e => {
    const step = e.shiftKey ? 10 : 1
    switch (e.key) {
      case "ArrowLeft": frame.x = clamp(frame.x-step); break
      case "ArrowRight": frame.x = clamp(frame.x+step); break
      case "ArrowUp": frame.y = clamp(frame.y-step); break
      case "ArrowDown": frame.y = clamp(frame.y+step); break
      case "Home": frame.x = frame.y = 50; break
      default: return
    }
    e.preventDefault()
    draw()
  }
}

export function adjust(photo:Photo, saved:(next:Photo)=>void, aspect?:number) {
  const frame = recovery(photo).read() ?? {...photo.frame}
  const dialog = node("dialog","frame-editor")
  dialog.setAttribute("aria-labelledby","frame-title")
  dialog.setAttribute("aria-describedby","frame-scope")
  const header = node("header","frame-head")
  const title = node("h2","","Adjust framing")
  title.id = "frame-title"
  const full = node("a","","Open original ↗")
  full.href = photo.url
  full.target = "_blank"
  full.rel = "noopener"
  header.append(title,node("span","hint",photo.name),full)

  const body = node("div","frame-body")
  const left = node("div","frame-source")
  const stage = node("div","frame-stage")
  const surface = node("button","frame-surface")
  surface.type = "button"
  surface.setAttribute("aria-describedby","frame-tip")
  const img = node("img")
  img.alt = ""
  img.draggable = false
  const mask = node("span","frame-mask")
  const dot = node("span","frame-point")
  surface.append(img,mask,dot)
  stage.append(surface)
  const tip = node("p","hint")
  tip.id = "frame-tip"
  left.append(stage,tip)

  const controls = node("div","frame-controls")
  const modes = node("div","frame-modes")
  modes.setAttribute("role","group")
  modes.setAttribute("aria-label","How the photo fits")
  const fill = button("Fill frame",()=>{frame.fit="cover";draw()})
  const fit = button("Show whole photo",()=>{frame.fit="contain";draw()})
  modes.append(fill,fit)
  const zoom = slider("Zoom",100,250,z=>{frame.zoom=z;draw()})
  const fine = node("details","frame-fine")
  const x = slider("From left",0,100,n=>{frame.x=n;draw()})
  const y = slider("From top",0,100,n=>{frame.y=n;draw()})
  const center = button("Center focus",()=>{frame.x=frame.y=50;draw()},"quiet")
  fine.append(node("summary","","Fine-tune focus"),x.row,y.row,center)

  const previews = node("div","frame-previews")
  previews.setAttribute("role","group")
  previews.setAttribute("aria-label","Preview crop shapes")
  const shapes = [{label:"Wide",ratio:16/9},{label:"Square",ratio:1},{label:"Portrait",ratio:4/5}]
  const siteRatio = aspect && aspect>0 ? aspect : photo.ratios[0]
  if (siteRatio) shapes.unshift({label:aspect ? "Section" : "Site",ratio:siteRatio})
  let selected = shapes[0]
  const samples = shapes.map(shape=>{
    const pick = button("",()=>{selected=shape;draw()})
    const photoBox = thumbnail(photo)
    const sample = photoBox.querySelector("img")!
    sample.loading = "eager"
    photoBox.style.setProperty("--aspect",String(shape.ratio))
    pick.append(photoBox,node("span","",shape.label))
    previews.append(pick)
    return {shape,pick,sample,photoBox}
  })
  const sampleHeading = node("div","frame-preview-title")
  sampleHeading.append(node("h3","","Preview only"))
  if (!aspect && photo.ratios.length>1) {
    const select = node("select")
    select.setAttribute("aria-label","Site shape to preview")
    for (const ratio of photo.ratios) {
      const option = node("option","","Site · "+Number(ratio.toFixed(3))+" ∶ 1")
      option.value = String(ratio)
      select.append(option)
    }
    select.onchange = () => {
      const first = samples[0]
      first.shape.ratio = Number(select.value)
      first.photoBox.style.setProperty("--aspect",select.value)
      selected = first.shape
      draw()
    }
    sampleHeading.append(select)
  }
  controls.append(modes,zoom.row,sampleHeading,previews,fine)
  if (photo.pages.length>2) {
    const uses = node("details","frame-fine")
    uses.append(node("summary","",usage(photo)),node("p","hint",destinations(photo).join(" · ")))
    controls.append(uses)
  }
  body.append(left,controls)

  const footer = node("footer","frame-footer")
  const scope = node("p","hint",usage(photo,2)+". Saving changes the framing everywhere and keeps the original.")
  scope.id = "frame-scope"
  const status = node("div","frame-error")
  status.setAttribute("role","alert")
  const notice = node("div","frame-note hint")
  notice.setAttribute("role","status")
  if (!same(frame,photo.frame)) notice.textContent = "Recovered your unsaved framing from this tab."
  const actions = node("div","frame-actions")
  const reset = button("Reset crop",()=>{Object.assign(frame,original);draw()},"quiet")
  reset.title = "Center the focus and fill the frame at 100%"
  const cancel = button("Cancel",close)
  const save = button("Save framing",()=>void submit(),"primary")
  actions.append(reset,cancel,save)
  const confirm = node("div","frame-confirm")
  const keep = button("Keep editing",()=>{
    confirm.hidden = true
    actions.hidden = scope.hidden = status.hidden = body.inert = false
    cancel.focus()
  })
  confirm.append(node("strong","","Discard your adjustments?"),keep,button("Discard",()=>dialog.close(),"danger"))
  confirm.hidden = true
  footer.append(scope,status,notice,actions,confirm)
  dialog.append(header,body,footer)

  let sourceRatio = 0, busy = false, conflict = false
  function close() {
    if (busy) return
    if (!confirm.hidden) { keep.click(); return }
    if (same(frame,photo.frame)) { dialog.close(); return }
    actions.hidden = scope.hidden = status.hidden = body.inert = true
    confirm.hidden = false
    keep.focus()
  }
  function draw() {
    const whole = frame.fit==="contain"
    fill.setAttribute("aria-pressed",String(!whole))
    fit.setAttribute("aria-pressed",String(whole))
    const hint = whole ? "The entire photo stays visible. Some frames may have space around it."
      : "Tap or drag to keep your subject in view. Use arrow keys for precise adjustments."
    if (tip.textContent!==hint) tip.textContent = hint
    surface.disabled = !sourceRatio || whole
    surface.setAttribute("aria-label","Focus "+frame.x+"% from left, "+frame.y+"% from top. Press Enter to center.")
    dot.hidden = mask.hidden = !sourceRatio || whole
    dot.style.left = frame.x+"%"
    dot.style.top = frame.y+"%"
    if (sourceRatio && !whole) outline(mask,frame,sourceRatio,selected.ratio)
    zoom.update(whole ? 100 : frame.zoom,whole)
    x.update(frame.x,whole)
    y.update(frame.y,whole)
    fine.hidden = whole
    for (const {shape,pick,sample} of samples) {
      pick.setAttribute("aria-pressed",String(selected===shape))
      positionPhoto(sample,frame)
    }
    reset.disabled = busy || same(frame,original)
    cancel.disabled = busy
    save.disabled = busy || !sourceRatio || conflict || same(frame,photo.frame)
    const caption = busy ? "Saving…" : "Save framing"
    if (save.textContent!==caption) save.textContent = caption
    body.inert = busy || !confirm.hidden
  }
  function complete(next:Photo) {
    dialog.close()
    saved(next)
    const toast = document.getElementById("studio-toast")
    if (toast) {
      const text = "Framing saved for "+next.name
      toast.textContent = text
      setTimeout(()=>{if (toast.textContent===text) toast.textContent=""},3500)
    }
  }
  async function compare() {
    const current = (await photos()).find(p=>p.url===photo.url)
    if (!current) throw new Error("This photo is no longer in the library.")
    // A request can succeed just as its connection drops. A later retry is
    // already satisfied if this is the framing the server has on file.
    if (same(current.frame,frame)) return complete(current)
    conflict = true
    photo = current
    saved(current)
    const resolve = (mine:boolean) => {
      if (!mine) Object.assign(frame,photo.frame)
      conflict = false
      status.replaceChildren()
      draw()
      if (mine && !save.disabled) save.focus()
      else fill.focus()
    }
    const latest = thumbnail(current)
    latest.querySelector("img")!.alt = "Latest saved framing"
    const text = node("span","","Someone saved a different crop. Review it before saving yours.")
    const use = button("Use saved",()=>resolve(false))
    status.replaceChildren(latest,text,use,button("Keep my edits",()=>resolve(true)))
    use.focus()
  }
  async function submit() {
    if (save.disabled) return
    busy = true
    status.replaceChildren()
    draw()
    const body = new URLSearchParams({url:photo.url, revision:photo.revision, fit:frame.fit,
      x:String(frame.x), y:String(frame.y), zoom:String(frame.zoom)})
    try {
      const response = await request("/admin/editor/v1/media/frame",{method:"POST",body})
      complete(await response.json())
    } catch (error) {
      if (error instanceof StudioError && error.status===409) {
        try { return await compare() } catch (e) { error = e }
      }
      status.textContent = message(error)+" Your adjustments are still here."
    } finally { busy=false; draw() }
  }
  bindFocus(surface,frame,draw)
  surface.onclick = e => { if (!e.detail) center.click() }
  img.onload = () => originalRatio(img,ratio=>{
    sourceRatio = ratio
    surface.style.setProperty("--source",String(ratio))
    draw()
  })
  img.onerror = () => { status.textContent = "Couldn’t load this photo. Reopen it to try again." }
  dialog.oncancel = e => { e.preventDefault(); close() }
  const persist = () => recovery(photo).store(same(frame,photo.frame) ? undefined : frame)
  const onBackground = () => { if (document.hidden && dialog.open) persist() }
  dialog.onkeydown = e => {
    e.stopPropagation()
    if ((e.metaKey||e.ctrlKey) && e.key.toLowerCase()==="s") {
      e.preventDefault()
      if (confirm.hidden && !same(frame,photo.frame)) notice.textContent = persist()
        ? "Kept in this tab. Choose Save framing to apply your changes."
        : "This browser can’t keep a copy. Leave the tab open until you save."
    }
  }
  const leave = (e:BeforeUnloadEvent) => {
    if (dialog.open && (busy || !same(frame,photo.frame))) { persist(); e.preventDefault() }
  }
  document.addEventListener("visibilitychange",onBackground)
  window.addEventListener("beforeunload",leave)
  dialog.onclose = () => {
    recovery(photo).store()
    document.removeEventListener("visibilitychange",onBackground)
    window.removeEventListener("beforeunload",leave)
    dialog.remove()
  }
  draw()
  document.body.append(dialog)
  dialog.showModal()
  ;(frame.fit==="cover" ? fill : fit).focus({preventScroll:true})
  img.src = photo.url
}
