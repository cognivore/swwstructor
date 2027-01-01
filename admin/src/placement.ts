// AI-assisted TypeScript, model GPT-6, reasoning effort unavailable.
import type {FormModel} from "./document"

export type PhotoSelection = {src:string,aspect:string,cap:string}

export function photoFields(fieldset:HTMLElement) {
  return {
    src:fieldset.querySelector<HTMLInputElement>(".image-picker input")!,
    aspect:fieldset.querySelector<HTMLInputElement>('input[name$="-aspect"]')!,
    cap:fieldset.querySelector<HTMLInputElement>('input[name$="-cap"]')!
  }
}

// A placement owns the size of one figure in the draft. The shared focus
// and zoom belong to the asset and are never rewritten by a replacement.
export function placement(model:FormModel, box:HTMLElement) {
  const {src,aspect,cap} = photoFields(box.closest("fieldset")!)
  const gallery = box.closest<HTMLElement>('[data-list="images"]')
  const pageWidth = Number(model.form.dataset.pageWidth) || 1100
  const snapshot = () => [src.value,aspect.value,cap.value]
  function matches(ratio:number,visible?:number) {
    return Math.abs(aspect.valueAsNumber-ratio)<0.000001 &&
      (!visible || Math.abs(visible/ratio-1)<0.002)
  }
  function follow(ratio:number,visible?:number) {
    if (!gallery) return false
    if (!src.value) return aspect.valueAsNumber===1.5 && cap.valueAsNumber===360
    return matches(ratio,visible)
  }
  const height = (ratio:number) => Math.min(10000,Math.ceil(pageWidth/ratio))
  function apply(url:string, ratio?:number) {
    // Leave room for the widest possible column, even if all the other
    // photos are removed. Keep the caption independent of the selection.
    const next = {src:url,aspect:ratio ? String(ratio) : aspect.value,cap:ratio ? String(height(ratio)) : cap.value}
    if (src.value!==url || aspect.value!==next.aspect || cap.value!==next.cap) model.selectPhoto(src,next)
  }
  return {src,aspect,cap,snapshot,matches,follow,apply,height,gallery:!!gallery}
}

// Use intrinsic dimensions before inserting the image into the layout.
// WebKit reports viewport dimensions for some already-laid-out SVGs.
export function measurePhoto(url:string,signal:AbortSignal) {
  return new Promise<number>((resolve,reject)=>{
    const img = new Image()
    const stop = () => {
      img.onload = img.onerror = null
      clearTimeout(timer)
      signal.removeEventListener("abort",failed)
    }
    const failed = () => {
      stop()
      reject(new Error("Couldn’t read the photo size. Try again or choose Keep frame."))
    }
    const timer = window.setTimeout(failed,12000)
    img.onerror = failed
    img.onload = () => {
      stop()
      const ratio = Number((img.naturalWidth/img.naturalHeight).toFixed(6))
      if (ratio>=0.01 && ratio<=100) resolve(ratio)
      else reject(new Error("This photo is too tall or wide to match. Choose Keep frame."))
    }
    signal.addEventListener("abort",failed,{once:true})
    img.src = url
  })
}
