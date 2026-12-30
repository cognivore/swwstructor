// AI-generated TypeScript, model GPT-6, reasoning effort unavailable.
import {EditorState, type Command} from "prosemirror-state"
import {EditorView} from "prosemirror-view"
import {baseKeymap, toggleMark} from "prosemirror-commands"
import {keymap} from "prosemirror-keymap"
import {inputRules, wrappingInputRule, undoInputRule} from "prosemirror-inputrules"
import {liftListItem, splitListItem, wrapInList} from "prosemirror-schema-list"
import type {MarkType, NodeType} from "prosemirror-model"
import {initProseMirrorDoc, prosemirrorToYXmlFragment, ySyncPlugin, yUndoPlugin, yUndoPluginKey, undoCommand, redoCommand} from "y-prosemirror"
import type * as Y from "yjs"
import {schema, parseMarkdown, serialize, safeLink} from "./markdown"
import {button, node} from "./dom"

export type Writer = ReturnType<typeof mountWriter>
export const rich = (name: string) => /(^|-)(dek|intro|body|blurb)$|^columns-\d+-text$/.test(name)

type Original = {source: string, canonical: string}
export function seedWriter(doc: Y.Doc, key: string, source: string) {
  const parsed = parseMarkdown(source)
  prosemirrorToYXmlFragment(parsed, doc.getXmlFragment(key))
  doc.getMap<Original>("spelling").set(key, {source,canonical:serialize(parsed)})
}

function marked(state: EditorState, type: MarkType) {
  const {from,to,empty,$from} = state.selection
  return empty ? !!type.isInSet(state.storedMarks || $from.marks()) : state.doc.rangeHasMark(from,to,type)
}
function inList(state: EditorState, type: NodeType) {
  const { $from } = state.selection
  for (let d = $from.depth; d > 0; d--) if ($from.node(d).type === type) return d
  return 0
}

function list(type: NodeType): Command {
  return (state, dispatch, view) => {
    if (inList(state, type)) return liftListItem(schema.nodes.list_item)(state, dispatch)
    const other = type === schema.nodes.bullet_list ? schema.nodes.ordered_list : schema.nodes.bullet_list
    const depth = inList(state, other)
    if (!depth) return wrapInList(type)(state,dispatch,view)
    dispatch?.(state.tr.setNodeMarkup(state.selection.$from.before(depth),type))
    return true
  }
}

export function mountWriter(doc: Y.Doc, key: string, field: HTMLTextAreaElement) {
  const label = field.closest("label")!
  const caption = label.querySelector("span")?.textContent || "Text"
  const box = node("div","field rich-field")
  const title = node("span","rich-caption",caption)
  // No interactive descendants of a label. Keep the named textarea as the
  // single successful form control, so no-JS forms and exports agree.
  label.replaceWith(box)
  const frame = node("div","writer")
  const toolbar = node("div","write-tools")
  toolbar.setAttribute("role","group")
  toolbar.setAttribute("aria-label", "Format " + caption)
  const surface = node("div","write-surface")
  box.append(title,frame)
  frame.append(toolbar,surface,field)
  field.hidden = true
  field.setAttribute("aria-label",caption + " Markdown")
  const fragment = doc.getXmlFragment(key)
  const spelling = doc.getMap<Original>("spelling")
  // A distinct origin keeps each writer's Markdown history independent,
  // even though their original spellings share one map.
  const source = Symbol("markdown")
  const {doc: initial, mapping} = initProseMirrorDoc(fragment,schema)
  const checks = new Map<HTMLButtonElement,(s:EditorState) => boolean>()
  let enteringSource = false
  const execute = (cmd: Command) => {
    view.focus()
    cmd(view.state, view.dispatch, view)
  }

  const linkDialog = () => {
    const state = view.state
    const {from, to, $from} = state.selection
    let start = from, end = to
    const mark = schema.marks.link.isInSet($from.marks()) ||
      schema.marks.link.isInSet($from.nodeAfter?.marks || [])
    if (mark && start === end) {
      const floor = $from.start(), ceiling = $from.end()
      while (start > floor && mark.isInSet(state.doc.resolve(start).nodeBefore?.marks || [])) start--
      while (end < ceiling && mark.isInSet(state.doc.resolve(end).nodeAfter?.marks || [])) end++
    }
    const dialog = node("dialog","studio-link")
    dialog.setAttribute("aria-label","Edit link")
    const form = node("form", "stack")
    const href = node("input")
    href.required = true
    href.placeholder = "/classes or https://…"
    href.value = mark?.attrs.href || ""
    const name = node("input")
    const selected = state.doc.textBetween(start,end," ")
    name.value = selected
    const linkField = node("label","","Address")
    const display = node("label","","Link text")
    linkField.append(href)
    display.append(name)
    const actions = node("div","actions")
    const submit = node("button","primary",mark ? "Update link" : "Insert link")
    const error = node("p","writer-error")
    error.setAttribute("role","alert")
    const apply = (remove = false) => {
      if (state.doc !== view.state.doc && !state.doc.eq(view.state.doc)) {
        error.textContent = "The text changed. Close this window and select the link again."
        return
      }
      const address = href.value.trim()
      if (!remove && !safeLink(address)) {
        error.textContent = "Enter a web address, email link, telephone link or local path."
        href.focus()
        return
      }
      const tr = view.state.tr.removeMark(start,end,schema.marks.link)
      if (!remove) {
        const text = name.value.trim() || address
        if (text !== selected) {
          tr.insertText(text,start,end)
          end = start + text.length
        }
        tr.addMark(start,end,schema.marks.link.create({href:address}))
      }
      view.dispatch(tr.scrollIntoView())
      dialog.close()
    }
    form.onsubmit = e => { e.preventDefault(); apply() }
    if (mark) actions.append(button("Remove link",() => apply(true),"danger"))
    actions.append(button("Cancel",() => dialog.close()),submit)
    form.append(node("h2","",mark ? "Edit link" : "Add link"),linkField,display,error,actions)
    dialog.append(form)
    dialog.onclose = () => { dialog.remove(); view.focus() }
    document.body.append(dialog)
    dialog.showModal()
    href.focus()
    href.select()
  }

  const state = EditorState.create({schema,doc:initial,plugins:[
    ySyncPlugin(fragment,{mapping}),yUndoPlugin({trackedOrigins:[source]}),
    inputRules({rules:[
      wrappingInputRule(/^\s*([-+*])\s$/,schema.nodes.bullet_list),
      wrappingInputRule(/^\s*\d+[.)]\s$/,schema.nodes.ordered_list)
    ]}),
    keymap({
      "Mod-b":toggleMark(schema.marks.strong), "Mod-i":toggleMark(schema.marks.em),
      "Mod-z":undoCommand, "Mod-y":redoCommand, "Mod-Shift-z":redoCommand,
      "Mod-Shift-7":list(schema.nodes.ordered_list), "Mod-Shift-8":list(schema.nodes.bullet_list),
      "Mod-Shift-k":() => { linkDialog(); return true },
      "Shift-Enter":(s,d) => {
        if (inList(s,schema.nodes.list_item)) return splitListItem(schema.nodes.list_item)(s,d)
        d?.(s.tr.replaceSelectionWith(schema.node("hard_break")).scrollIntoView())
        return true
      },
      "Enter":(s,d) => {
        if (!inList(s,schema.nodes.list_item)) return false
        return s.selection.$from.parent.content.size === 0 ?
          liftListItem(schema.nodes.list_item)(s,d) : splitListItem(schema.nodes.list_item)(s,d)
      },
      "Backspace":undoInputRule
    }), keymap(baseKeymap)
  ]})
  const undo = yUndoPluginKey.getState(state)!.undoManager
  undo.addToScope(spelling)
  const sync = (state: EditorState) => {
    if (!enteringSource) {
      const original = spelling.get(key)
      const normalized = serialize(state.doc)
      const value = original?.canonical === normalized ? original.source : normalized
      if (value !== field.value) {
        const start = field.selectionStart, end = field.selectionEnd
        field.value = value
        if (!field.hidden) field.setSelectionRange(start,end)
      }
    }
    for (const [control,active] of checks) control.setAttribute("aria-pressed", String(active(state)))
  }
  const view = new EditorView(surface,{
    state,
    attributes:{role:"textbox","aria-label":caption,"aria-multiline":"true",spellcheck:"true"},
    dispatchTransaction(this: EditorView, tr) {
      const next = this.state.apply(tr)
      this.updateState(next)
      sync(next)
    },
    handleClick:(_v,_pos,e) => {
      if ((e.target as Element).closest("a")) e.preventDefault()
      return false
    }
  })
  const tool = (label:string,text:string,action:()=>void,active?:(s:EditorState)=>boolean) => {
    const b = button(text,action,"quiet")
    b.setAttribute("aria-label",label)
    b.title = label
    b.onmousedown = event => event.preventDefault()
    if (active) checks.set(b,active)
    toolbar.append(b)
    return b
  }
  tool("Bold (Ctrl or ⌘ B)","B",()=>execute(toggleMark(schema.marks.strong)),s=>marked(s,schema.marks.strong)).classList.add("bold")
  tool("Italic (Ctrl or ⌘ I)","I",()=>execute(toggleMark(schema.marks.em)),s=>marked(s,schema.marks.em)).classList.add("italic")
  tool("Bulleted list","• ≡",()=>execute(list(schema.nodes.bullet_list)),s=>!!inList(s,schema.nodes.bullet_list))
  const numbered = tool("Numbered list","",()=>execute(list(schema.nodes.ordered_list)),s=>!!inList(s,schema.nodes.ordered_list))
  numbered.innerHTML = '<svg aria-hidden="true" width="17" height="17" viewBox="0 0 18 18" fill="none" stroke="currentColor" stroke-width="1.5" stroke-linecap="round"><path d="M7 5h9M7 13h9M2 3l1-.5V7m-1 4c.5-2 3-1.1 2 .7L2 15h2"/></svg>'
  tool("Insert or edit link (Ctrl or ⌘ Shift K)","Link",linkDialog,s=>marked(s,schema.marks.link))
  tool("Undo writing","↶",()=>execute(undoCommand))
  tool("Redo writing","↷",()=>execute(redoCommand))
  const toggle = tool("Switch between Markdown and formatted text","Markdown",() => {
    undo.stopCapturing()
    field.hidden = !field.hidden
    surface.hidden = !field.hidden
    for (const el of toolbar.querySelectorAll("button")) if (el !== toggle) el.hidden = !field.hidden
    toggle.textContent = field.hidden ? "Markdown" : "Formatted"
    if (field.hidden) view.focus()
    else field.focus()
  })
  toggle.classList.add("source-toggle")
  field.addEventListener("keydown",event => {
    if (event.isComposing || event.altKey || !(event.ctrlKey || event.metaKey)) return
    const key = event.key.toLowerCase()
    if (key !== "z" && key !== "y") return
    // Native textarea undo replaces the entire value, including peers'
    // changes. Both modes use the same local-only transaction history.
    event.preventDefault()
    if (key === "y" || event.shiftKey) undo.redo()
    else undo.undo()
  })
  field.addEventListener("input",() => {
    const raw = field.value
    const parsed = parseMarkdown(raw)
    enteringSource = true
    try {
      doc.transact(() => {
        spelling.set(key,{source:raw,canonical:serialize(parsed)})
        if (!view.state.doc.eq(parsed)) view.dispatch(view.state.tr.replaceWith(0,view.state.doc.content.size,parsed.content))
      },source)
    } finally { enteringSource = false }
  })
  sync(view.state)
  return {view, refresh: () => sync(view.state), destroy: () => view.destroy()}
}
