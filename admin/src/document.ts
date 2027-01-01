// AI-generated TypeScript, model GPT-6, reasoning effort unavailable.
import * as Y from "yjs"
import {all, button, type Field, inputs, message, node, request} from "./dom"
import {mountWriter, rich, seedWriter, type Writer} from "./writer"
import {photoFields,type PhotoSelection} from "./placement"

const local = Symbol("author")
const choice = (f: Field) => f instanceof HTMLSelectElement || f.type === "checkbox" ||
  ["number","date","time"].includes(f.type)
const value = (f: Field) => f instanceof HTMLInputElement && f.type === "checkbox" ? f.checked ? "on" : "" : f.value
const choices = (d: Y.Doc) => d.getMap<string>("choices")

// Keep edits to an ordinary input as short text splices. Two authors
// inserting at opposite ends must not replace one another's entire field.
export function patchText(text: Y.Text, next: string) {
  const prev = text.toString()
  if (prev === next) return
  let first = 0, end = prev.length, right = next.length
  while (first < end && first < right && prev[first] === next[first]) first++
  // A UTF-16 edit must not split a surrogate pair.
  if (first && /[\ud800-\udbff]/.test(prev[first-1])) first--
  while (end > first && right > first && prev[end-1] === next[right-1]) { end--; right-- }
  if (end < prev.length && /[\udc00-\udfff]/.test(prev[end])) { end++; right++ }
  if (end > first) text.delete(first,end-first)
  if (right > first) text.insert(first,next.slice(first,right))
}

function seed(doc: Y.Doc, field: Field, key: string) {
  const v = value(field)
  if (rich(field.name) && field instanceof HTMLTextAreaElement) seedWriter(doc,key,v)
  else if (choice(field)) choices(doc).set(key,v)
  else if (v) doc.getText(key).insert(0,v)
}

function rowName(field: Field) {
  return field.name.replace(/^[a-z]+-\d+-/i,"")
}
const rowKey = (list: string, id: string, f: Field) => list + "/" + id + "/" + rowName(f)
const baseFields = (form: HTMLFormElement) => inputs(form).filter(f => !f.closest("[data-list]"))
const order = (doc: Y.Doc, list:string) => doc.getMap<number>("rows:" + list)

// The same server revision starts with identical Yjs structure IDs, even
// if the two browsers are offline when they open it. Never reuse the seed
// client for actual edits or assign a shared identity to two writers.
export function createDocument(form: HTMLFormElement) {
  const initial = new Y.Doc()
  initial.clientID = 1
  initial.transact(() => {
    initial.getMap("format").set("studio",1)
    for (const f of baseFields(form)) seed(initial,f,f.name)
    for (const list of all("[data-list]",form)) {
      const name = list.dataset.list!
      all(".list-item",list).forEach((row,i) => {
        const id = "initial-" + i
        order(initial,name).set(id,i)
        for (const f of inputs(row)) seed(initial,f,rowKey(name,id,f))
      })
    }
  })
  const doc = new Y.Doc()
  Y.applyUpdate(doc,Y.encodeStateAsUpdate(initial))
  initial.destroy()
  return doc
}

export class FormModel {
  readonly doc: Y.Doc
  readonly undo: Y.UndoManager
  private writers = new Map<Field,Writer>()
  private fields = new Map<Field,string>()
  private images = new WeakMap<Field,{key:string,part:keyof PhotoSelection}>()
  private lists: FormList[] = []

  constructor(readonly form: HTMLFormElement) {
    this.doc = createDocument(form)
    this.undo = new Y.UndoManager(this.doc,{trackedOrigins:new Set([local])})
    for (const f of baseFields(form)) this.bind(f,f.name)
    this.lists = all("[data-list]",form).map(el => new FormList(this,el))
    for (const picker of all<HTMLInputElement>("input[data-color]",form)) {
      const field = form.elements.namedItem(picker.dataset.color!) as HTMLInputElement
      picker.oninput = () => {
        field.value = picker.value
        field.dispatchEvent(new Event("input",{bubbles:true}))
      }
    }
    this.refresh()
  }

  // One command can change several fields. Keep all its changes together
  // when syncing, and separate from any typing before or after it in Undo.
  command(change:()=>void) {
    this.undo.stopCapturing()
    this.doc.transact(change,local)
    this.undo.stopCapturing()
  }

  selectPhoto(src:HTMLInputElement, selection:PhotoSelection) {
    const key = this.fields.get(src)
    if (key) this.command(()=>this.doc.getMap<PhotoSelection>("placements").set(key,selection))
  }

  bind(f: Field, key: string) {
    this.fields.set(f,key)
    if (f instanceof HTMLTextAreaElement && rich(f.name)) {
      this.writers.set(f,mountWriter(this.doc,key,f))
      return
    }
    // Different photos are alternatives. Character-wise merging would
    // splice two filenames or attach one photo's size to the other one.
    // Keep the original seed order and fall back to the old fields until
    // the first selection, so existing drafts and row IDs stay intact.
    if (f instanceof HTMLInputElement && f.closest(".image-picker,.photo-size")) {
      const {src,aspect,cap} = photoFields(f.closest("fieldset")!)
      const part = f===src ? "src" : f===aspect ? "aspect" : "cap"
      const source = key.slice(0,-part.length)+"src"
      this.images.set(f,{key:source,part})
      f.addEventListener("input",()=>{
        this.doc.transact(()=>this.doc.getMap<PhotoSelection>("placements").set(source,
          {src:src.value,aspect:aspect.value,cap:cap.value}),local)
      })
      return
    }
    f.addEventListener("input", () => {
      this.doc.transact(() => {
        if (choice(f)) choices(this.doc).set(key,value(f))
        else patchText(this.doc.getText(key),f.value)
      },local)
    })
  }

  unbind(row: HTMLElement) {
    for (const f of inputs(row)) {
      this.writers.get(f)?.destroy()
      this.writers.delete(f)
      this.fields.delete(f)
    }
  }

  refresh() {
    for (const list of this.lists) list.refresh()
    for (const [f,key] of this.fields) {
      const writer = this.writers.get(f)
      if (writer) { writer.refresh(); continue }
      const entry = this.images.get(f)
      const selected = entry && this.doc.getMap<PhotoSelection>("placements").get(entry.key)
      const v = selected && entry ? selected[entry.part] :
        choice(f) ? choices(this.doc).get(key) ?? "" : this.doc.getText(key).toString()
      if (v === value(f)) continue
      if (f instanceof HTMLInputElement && f.type === "checkbox") f.checked = v === "on"
      else {
        const start = !(f instanceof HTMLSelectElement) && f.selectionStart
        const end = !(f instanceof HTMLSelectElement) && f.selectionEnd
        const delta = v.length - f.value.length
        const prefix = typeof start === "number" && v.startsWith(f.value.slice(0,start))
        f.value = v
        if (typeof start === "number" && typeof end === "number" && !(f instanceof HTMLSelectElement)) {
          const offset = prefix ? 0 : delta
          f.setSelectionRange(Math.max(0,start+offset),Math.max(0,end+offset))
        }
      }
    }
    for (const picker of all<HTMLInputElement>("input[data-color]",this.form)) {
      const field = this.form.elements.namedItem(picker.dataset.color!) as HTMLInputElement
      if (/^#[a-f\d]{6}$/i.test(field.value)) picker.value = field.value
    }
  }

  params() {
    return new URLSearchParams(Array.from(new FormData(this.form), ([k,v]) => [k,String(v)] as [string,string]))
  }
}

class FormList {
  readonly name: string
  readonly rows: HTMLElement
  readonly template: HTMLTemplateElement
  readonly ranks: Y.Map<number>
  readonly count: HTMLInputElement
  readonly items = new Map<string,HTMLElement>()
  private keys: string[] = []
  private label: string
  private addButton: HTMLButtonElement

  constructor(readonly model: FormModel, list: HTMLElement) {
    this.name = list.dataset.list!
    this.label = list.dataset.label!
    this.ranks = order(model.doc,this.name)
    this.rows = list.querySelector(".list-rows")!
    this.count = list.querySelector("input[type=hidden]")!
    this.template = list.querySelector("template")!
    this.addButton = list.querySelector("button[value^=add-]")!
    all(".list-item",this.rows).forEach((row,i) => this.attach("initial-"+i,row))
    this.addButton.type = "button"
    this.addButton.dataset.command = "Add " + this.label
    this.addButton.onclick = () => this.add([{}])
    if (this.name === "slots") this.generator()
    this.refresh()
  }

  private attach(id:string, row: HTMLElement) {
    this.items.set(id,row)
    for (const f of inputs(row)) this.model.bind(f,rowKey(this.name,id,f))
    const remove = row.querySelector<HTMLButtonElement>("button[value^=del-]")!
    remove.type = "button"
    remove.textContent = "Remove"
    remove.onclick = () => {
      this.model.command(() => this.ranks.delete(id))
      this.addButton.focus({preventScroll:true})
    }
    const nav = node("div","list-order")
    nav.append(button("↑",()=>this.move(id,-1),"quiet"),button("↓",()=>this.move(id,1),"quiet"),remove)
    row.append(nav)
  }

  private move(id:string,d:number) {
    const i = this.keys.indexOf(id), dest = i + d
    if (i < 0 || dest < 0 || dest >= this.keys.length) return
    const get = (at:number) => this.ranks.get(this.keys[at])
    const a = get(dest)!, b = get(dest+d) ?? a + d * 2
    const rank = (a+b)/2
    this.model.command(() => {
      if (rank === a || rank === b) {
        // Concurrent appends can share a rank. Rebalance without replacing
        // row contents or changing any field's CRDT identity.
        this.keys.forEach((k,j) => this.ranks.set(k,j))
        this.ranks.set(id,dest + d/2)
      } else this.ranks.set(id,rank)
    })
    this.items.get(id)?.scrollIntoView({block:"nearest"})
  }

  private clone() { return this.template.content.firstElementChild!.cloneNode(true) as HTMLElement }

  private add(data: Record<string,string>[]) {
    if (this.keys.length + data.length > 1000) throw new Error("A list can contain up to 1,000 items.")
    let rank = Math.max(-1,...this.ranks.values()), first = ""
    this.model.command(() => {
      for (const values of data) {
        const id = crypto.randomUUID()
        first ||= id
        this.ranks.set(id,++rank)
        const newRow = this.clone()
        for (const f of inputs(newRow)) {
          const name = rowName(f)
          if (Object.hasOwn(values,name)) f.value = values[name]
          if (this.name === "products" && name === "buy") f.value = "item-" + id.slice(0,8)
          seed(this.model.doc,f,rowKey(this.name,id,f))
        }
      }
    })
    const row = this.items.get(first)
    row?.scrollIntoView({block:"nearest"})
    row?.querySelector<HTMLElement>("input:not([type=hidden]),.ProseMirror")?.focus({preventScroll:true})
  }

  refresh() {
    const keys = [...this.ranks.keys()].sort((a,b) =>
      this.ranks.get(a)! - this.ranks.get(b)! || (a < b ? -1 : a > b ? 1 : 0))
    if (keys.length === this.keys.length && keys.every((k,i) => this.keys[i] === k)) return
    this.keys = keys
    for (const [id,row] of this.items) if (!this.ranks.has(id)) {
      this.model.unbind(row)
      row.remove()
      this.items.delete(id)
    }
    this.count.value = String(keys.length)
    this.addButton.disabled = keys.length >= 1000
    keys.forEach((id,i) => {
      if (!this.items.has(id)) {
        const row = this.clone()
        this.rows.append(row)
        this.attach(id,row)
      }
      const row = this.items.get(id)!
      if (this.rows.children[i] !== row) this.rows.insertBefore(row,this.rows.children[i] || null)
      for (const f of inputs(row)) f.name = this.name + "-" + i + "-" + rowName(f)
      const legend = row.querySelector("legend")
      if (legend) legend.textContent = this.label[0].toUpperCase() + this.label.slice(1) + " " + (i+1)
      const [up,down,remove] = all<HTMLButtonElement>(".list-order button",row)
      up.disabled = !i
      down.disabled = i === keys.length-1
      for (const [btn,label] of [[up,"Move up"],[down,"Move down"],[remove,"Remove"]] as const) {
        btn.setAttribute("aria-label",label + " " + this.label + " " + (i+1))
      }
    })
  }

  private generator() {
    const trigger = this.model.form.querySelector<HTMLButtonElement>("button[value=gen-slots]")
    if (!trigger) return
    trigger.type = "button"
    const feedback = node("p","hint")
    feedback.setAttribute("role","status")
    trigger.parentElement!.after(feedback)
    trigger.onclick = async () => {
      trigger.disabled = true
      try {
        const res = await request("/admin/editor/v1/generate",{method:"POST",body:this.model.params()})
        const rows = await res.json() as Record<string,string>[]
        this.add(rows)
        feedback.textContent = rows.length + " classes added to this draft."
      } catch (e) { feedback.textContent = message(e) }
      finally { trigger.disabled = false }
    }
  }
}
