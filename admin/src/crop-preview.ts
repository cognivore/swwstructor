// AI-assisted TypeScript, model GPT-6, reasoning effort unavailable.
import {all,node} from "./dom"

export type Shape = {label:string,ratio:number}
const devices = [
  {label:"Phone",width:390,height:844},
  {label:"Tablet",width:818,height:820},
  {label:"Desktop",width:1280,height:832}
]

// Measure the actual layout, including the theme, captions, height limits
// and container queries. The same script-free preview serves all sizes.
// Discard the document as soon as the measurements are available.
function measure(path:string,url:string,signal:AbortSignal) {
  return new Promise<Shape[][]>((resolve,reject)=>{
    const frame = node("iframe","frame-measure")
    frame.sandbox.add("allow-same-origin")
    frame.referrerPolicy = "no-referrer"
    frame.setAttribute("aria-hidden","true")
    frame.title = "Photo layout measurement"
    frame.tabIndex = -1
    const close = () => {
      frame.remove()
      clearTimeout(timer)
      signal.removeEventListener("abort",fail)
    }
    const fail = () => {close(); reject(new Error("Page preview unavailable."))}
    const timer = window.setTimeout(fail,10000)
    signal.addEventListener("abort",fail,{once:true})
    frame.onerror = fail
    frame.onload = async () => {
      try {
        const doc = frame.contentDocument
        if (!doc?.getElementById("studio-origins")) return fail()
        const uses = all<HTMLImageElement>(".sww-photo img",doc)
          .filter(img=>img.getAttribute("src")===url)
        if (!uses.length) return fail()
        const sizes = uses.map(()=>[] as Shape[])
        for (const {label,width,height} of devices) {
          frame.width = String(width)
          frame.height = String(height)
          await new Promise(requestAnimationFrame)
          await doc.fonts.ready
          if (!frame.isConnected) return
          for (const [i,img] of uses.entries()) {
            const rect = img.parentElement!.getBoundingClientRect()
            if (rect.width && rect.height) sizes[i].push({label,ratio:rect.width/rect.height})
          }
        }
        if (!sizes.some(group=>group.length)) return fail()
        close()
        resolve(sizes.filter(group=>group.length))
      } catch { fail() }
    }
    frame.src = "/admin/render?path="+encodeURIComponent(path)
    document.body.append(frame)
  })
}

// One source selector covers repeated uses, shared blocks and optional
// sample shapes. Switching it never changes the author's framing.
export function cropPreview(url:string,pages:string[],names:string[],ratios:number[],
    section:number|undefined, show:(shapes:Shape[])=>void) {
  const heading = node("div","frame-preview-title")
  heading.append(node("h3","","Preview"))
  const source = node("select")
  source.setAttribute("aria-label","Preview source")
  const status = node("p","hint frame-preview-status")
  status.setAttribute("role","status")
  const cache = new Map<number,Shape[][]>()
  let pending:AbortController|undefined
  const samples = (ratio?:number) => {
    const group = [{label:"Wide",ratio:16/9},{label:"Square",ratio:1},{label:"Portrait",ratio:4/5}]
    if (ratio) group.unshift({label:section && source.value==="section"?"Section":"Site",ratio})
    show(group)
  }
  function options() {
    source.replaceChildren()
    const add = (label:string,value:string) => {
      const option = node("option","",label)
      option.value = value
      source.append(option)
    }
    if (section) add("This section","section")
    for (const [i,name] of names.entries()) {
      const count = cache.get(i)?.length || 1
      for (let n=0;n<count;n++) add(count===1 ? name : name+" · "+(n+1)+" of "+count,i+"/"+n)
    }
    if (ratios.length>1) {
      for (const ratio of ratios) add("Shapes · "+Number(ratio.toFixed(3))+" ∶ 1",String(ratio))
    } else add("Sample shapes",String(ratios[0] || ""))
  }
  async function select() {
    pending?.abort()
    status.textContent = ""
    const key = source.value
    if (key==="section") return samples(section)
    if (!key.includes("/")) return samples(Number(key))
    const [page,index] = key.split("/").map(Number)
    const cached = cache.get(page)
    if (cached) return show(cached[index])
    const controller = pending = new AbortController()
    status.textContent = "Checking page sizes…"
    show([])
    try {
      const result = await measure(pages[page],url,controller.signal)
      if (controller.signal.aborted) return
      cache.set(page,result)
      options()
      source.value = key
      status.textContent = ""
      show(result[index])
    } catch {
      if (controller.signal.aborted) return
      source.value = String(ratios[0] || "")
      status.textContent = "Page preview unavailable. Showing sample shapes."
      samples(ratios[0])
    }
  }
  function start() {
    options()
    if (source.options.length>1) heading.append(source)
    source.onchange = () => void select()
    void select()
  }
  return {heading,status,start,close:()=>pending?.abort()}
}
