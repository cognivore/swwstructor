// AI-generated TypeScript, model GPT-6, reasoning effort unavailable.
import {all, message, node, request} from "./dom"
import type {FormModel} from "./document"
import {target} from "./drafts"

// Match repeated uses in authoring order. Read all visible photo boxes
// once per preview layout, never while typing, panning or zooming.
export function watchPlacements(form:HTMLFormElement, update:(box:HTMLElement,ratio?:number)=>void) {
  const frame = document.querySelector<HTMLIFrameElement>(".preview iframe")
  if (!frame) return
  function measure() {
    const doc = frame?.contentDocument
    if (!doc) return
    const sizes = new Map<string,number[]>()
    for (const img of all<HTMLImageElement>("[data-current] .sww-photo img",doc)) {
      const src = img.getAttribute("src")!
      const rect = img.parentElement!.getBoundingClientRect()
      if (!sizes.has(src)) sizes.set(src,[])
      sizes.get(src)!.push(rect.height ? rect.width/rect.height : 0)
    }
    for (const box of all(".image-picker",form)) {
      update(box,sizes.get(box.querySelector("input")!.value)?.shift())
    }
  }
  frame.addEventListener("load",measure)
  new ResizeObserver(measure).observe(frame)
}

export function preview(model?:FormModel) {
  const pane = document.querySelector<HTMLElement>(".preview")
  if (!pane) return () => {}
  const frame = pane.querySelector<HTMLIFrameElement>("iframe")!
  const wrapper = pane.querySelector<HTMLElement>(".preview-frame")!
  const hint = pane.querySelector<HTMLElement>(".hint")!
  const sizes = pane.querySelector<HTMLElement>(".preview-sizes")!
  const expand = pane.querySelector<HTMLButtonElement>("[data-expand]")!
  const options = all<HTMLButtonElement>("button[data-width]",sizes)
  let width = 0, scroll = 0, first = true, generation = 0, timer = 0
  const setSize = () => {
    const available = wrapper.clientWidth
    if (!available || !wrapper.clientHeight) return
    const scale = width ? Math.min(1,available/width) : 1
    frame.style.width = (width || available)+"px"
    frame.style.height = Math.ceil(wrapper.clientHeight / scale)+"px"
    frame.style.transform = "scale("+scale+")"
    frame.style.marginInlineStart = (available-(width || available)*scale)/2+"px"
    for (const btn of options) btn.setAttribute("aria-pressed",String(Number(btn.dataset.width) === width))
  }
  sizes.hidden = false
  expand.hidden = false
  const jump = () => {
    if (getComputedStyle(pane).position === "relative") pane.scrollIntoView({block:"start"})
  }
  for (const b of options) b.onclick = () => { width = Number(b.dataset.width); setSize(); jump() }
  if (model?.form.dataset.editor === "section" || model?.form.dataset.editor === "theme") {
    const toPreview = node("button","quiet jump-preview","Preview")
    toPreview.type = "button"
    toPreview.onclick = () => { jump(); expand.focus({preventScroll:true}) }
    model.form.querySelector(".edit-actions")?.prepend(toPreview)
    const back = node("button","quiet jump-preview","Edit")
    back.type = "button"
    back.onclick = () => {
      if (pane.classList.contains("is-expanded")) toggle()
      model.form.scrollIntoView({block:"start"})
    }
    expand.before(back)
  }
  const toggle = () => {
    const full = pane.classList.toggle("is-expanded")
    document.body.classList.toggle("previewing",full)
    expand.setAttribute("aria-label",full ? "Close full preview" : "Expand preview")
    expand.setAttribute("aria-pressed",String(full))
    if (full) expand.focus()
    setSize()
  }
  expand.onclick = toggle
  const escape = (e:KeyboardEvent) => { if (e.key === "Escape" && pane.classList.contains("is-expanded")) toggle() }
  document.addEventListener("keydown",escape)
  new ResizeObserver(setSize).observe(wrapper)
  setSize()
  const wire = () => {
    const doc = frame.contentDocument
    if (!doc || !doc.getElementById("studio-origins")) return
    const links = all<HTMLAnchorElement>("#studio-origins a",doc)
    const origin = (el:Element) => {
      const index = /^s(\d+)(?:-|$)/.exec(el.closest("[data-win]")?.getAttribute("data-win") || "")
      return index && links[Number(index[1])]?.getAttribute("href")
    }
    const isCurrent = (url:string) => {
      if (model?.form.dataset.editor !== "section") return false
      const p = new URL(url,location.origin).searchParams
      return p.get("i") === model.form.dataset.index && p.get("path") === model.form.dataset.path
    }
    const style = node("style")
    style.textContent = [
      "[data-win], [data-win] * {cursor:pointer!important}",
      "[data-win]:hover,[data-win]:focus-visible {outline:2px solid #006b54;outline-offset:-2px}",
      "[data-current] {position:relative;background-color:#079b690a}",
      "[data-current]::after {content:'';position:absolute;inset-block:0;inset-inline-start:-10px;width:3px;background:#0e926d;pointer-events:none}"
    ].join("\n")
    doc.head.append(style)
    const visited = new Set<string>()
    for (const win of all("[data-win]",doc)) {
      const url = origin(win)
      if (!url) continue
      if (!visited.has(url)) {
        win.tabIndex = 0
        win.title = isCurrent(url) ? "Editing this section" : "Edit this section"
        visited.add(url)
      }
      if (isCurrent(url)) win.dataset.current = ""
    }
    const select = (e:Event) => {
      e.preventDefault()
      const url = origin(e.target as Element)
      if (!url || !url.startsWith("/admin/section?")) return
      if (isCurrent(url)) {
        if (pane.classList.contains("is-expanded")) toggle()
        model?.form.querySelector<HTMLElement>("input:not([type=hidden]),.ProseMirror,textarea")?.focus()
      } else location.assign(url)
    }
    doc.addEventListener("click",select,true)
    doc.addEventListener("auxclick",e => e.preventDefault(),true)
    doc.addEventListener("submit",e => e.preventDefault(),true)
    doc.addEventListener("keydown",e => {
      if ((e.ctrlKey || e.metaKey) && e.key.toLowerCase() === "k") {
        e.preventDefault()
        if (pane.classList.contains("is-expanded")) toggle()
        document.querySelector<HTMLButtonElement>(".studio-search")?.click()
      } else if (e.key === "Enter") select(e)
      else escape(e)
    })
    if (first) {
      const current = doc.querySelector("[data-current]")
      if (current && frame.contentWindow) {
        const rect = current.getBoundingClientRect()
        frame.contentWindow.scrollBy(0,rect.top-Math.max(16,(frame.contentWindow.innerHeight-rect.height)/2))
      }
      first = !current && model?.form.dataset.editor === "section"
    } else frame.contentWindow?.scrollTo(0,scroll)
  }
  frame.addEventListener("load",wire)
  if (frame.contentDocument?.readyState === "complete") wire()
  const update = () => {
    if (!model || model.form.dataset.editor === "site") return
    const seq = ++generation
    window.clearTimeout(timer)
    timer = window.setTimeout(async () => {
      try {
        const res = await request("/admin/editor/v1/preview?"+target(model.form),{method:"POST",body:model.params()})
        const text = await res.text()
        if (seq !== generation) return
        if (!text.includes('id="studio-origins"')) throw new Error("The server returned an incomplete preview.")
        scroll = frame.contentWindow?.scrollY || 0
        frame.srcdoc = text
        hint.textContent = "Draft preview · Select a section to edit it."
        hint.classList.remove("warn")
      } catch (e) {
        if (seq !== generation) return
        hint.textContent = "Showing the last preview. " + message(e)
        hint.classList.add("warn")
      }
    },350)
  }
  const retry = () => { if (hint.classList.contains("warn")) update() }
  window.addEventListener("online",retry)
  window.addEventListener("focus",retry)
  if (model && target(model.form).has("new")) { frame.addEventListener("load",update,{once:true}); update() }
  return update
}
