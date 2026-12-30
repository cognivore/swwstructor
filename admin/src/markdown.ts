// AI-generated TypeScript, model GPT-6, reasoning effort unavailable.
// A deliberately small schema matching Webmonad.Contrib.Markdown. Raw HTML,
// attributes, remote images and unsupported rich-paste marks are discarded.
import {Mark, Node as PMNode, Schema} from "prosemirror-model"

export const safeLink = (url: string) => {
  const probe = url.replace(/[\s\u0000-\u001f]+/g, "")
  return !!probe && !probe.startsWith("//") && !probe.includes("\\") &&
    (!/^[a-z][a-z0-9+.-]*:/i.test(probe) || /^(https?:\/\/|mailto:|tel:)/i.test(probe))
}

export const schema = new Schema({
  nodes: {
    doc: {content: "block+"},
    paragraph: {content: "inline*", group: "block", parseDOM: [{tag:"p"}], toDOM: () => ["p",0]},
    bullet_list: {content:"list_item+", group:"block", parseDOM:[{tag:"ul"}], toDOM: () => ["ul",0]},
    ordered_list: {content:"list_item+", group:"block", parseDOM:[{tag:"ol"}], toDOM: () => ["ol",0]},
    list_item: {content:"paragraph", defining:true, parseDOM:[{tag:"li"}], toDOM: () => ["li",0]},
    hard_break: {group:"inline", inline:true, selectable:false, parseDOM:[{tag:"br"}], toDOM: () => ["br"]},
    text: {group:"inline"}
  },
  marks: {
    link: {
      attrs: {href:{}}, inclusive:false,
      parseDOM: [{tag:"a[href]", getAttrs: el => {
        const href = el.getAttribute("href") || ""
        return safeLink(href) ? {href} : false
      }}],
      toDOM: mark => ["a", {href: safeLink(mark.attrs.href) ? mark.attrs.href : "#", rel:"noopener noreferrer"}, 0]
    },
    strong: {
      parseDOM: [{tag:"strong"}, {tag:"b"}, {style:"font-weight", getAttrs: weight => /^(bold(er)?|[6-9]00)$/.test(weight) && null}],
      toDOM: () => ["strong",0]
    },
    em: {parseDOM:[{tag:"em"},{tag:"i"},{style:"font-style=italic"}], toDOM: () => ["em",0]}
  }
})

function inline(text: string, allowLinks = true): PMNode[] {
  type Level = {mark: Mark, opening: string, parts: PMNode[]}
  const output: PMNode[] = [], stack: Level[] = []
  const parts = () => stack.at(-1)?.parts || output
  const literal = (s: string) => { if (s) parts().push(schema.text(s)) }
  const open = (n: number) => stack.push({
    mark: (n === 1 ? schema.marks.em : schema.marks.strong).create(), opening:"*".repeat(n), parts:[]
  })
  const emit = (list: PMNode[], mark: Mark) => {
    for (const fragment of list) parts().push(fragment.mark(mark.addToSet(fragment.marks)))
  }
  // Both loops advance monotonically even for an incomplete link or mark.
  const pattern = /\\([\\[\]*+.()\- ])|(\*+)|\[|[^*\\[]+|\\|./g
  const label = /((?:\\.|[^\]\\])*)\]/y
  const address = /\(((?:\\.|[^)\\])*)\)/y
  let found: RegExpExecArray | null
  let nextLink = allowLinks ? 0 : text.length
  while ((found = pattern.exec(text))) {
    if (found[1]) literal(found[1])
    else if (found[2]) {
      let count = found[2].length
      while (count && stack.length) {
        const top = stack.at(-1)!
        if (top.opening.length > count || (top.opening === "*" && count === 2)) break
        count -= top.opening.length
        stack.pop()
        emit(top.parts, top.mark)
      }
      if (!count) continue
      if (count === 3 && !stack.length) { open(2); open(1) }
      else if (count <= 2 && !stack.some(l => l.opening.length === count)) open(count)
      else literal("*".repeat(count))
    } else if (found[0] === "[" && found.index >= nextLink) {
      // A failed label is literal up to its closing bracket. Never rescan
      // its suffix for every '[' in a paste, even if it contains no URL.
      label.lastIndex = pattern.lastIndex
      const name = label.exec(text)
      nextLink = name ? label.lastIndex : text.length
      address.lastIndex = nextLink
      const url = name?.[1] && address.exec(text)
      if (!name || !url) {
        if (name?.[1] && text[nextLink] === "(") nextLink = text.length
        literal("[")
        continue
      }
      const href = url[1].trim().replace(/\\([\\()])/g, "$1")
      if (safeLink(href)) emit(inline(name[1], false), schema.marks.link.create({href}))
      else literal("[" + name[0] + url[0])
      pattern.lastIndex = address.lastIndex
    } else literal(found[0])
  }
  while (stack.length) {
    const level = stack.pop()!
    literal(level.opening)
    for (const part of level.parts) parts().push(part)
  }
  return output
}

const marker = /^\s*(?:[-*+] |(\d+)[.)] )\s*(.*)$/
export function parseMarkdown(text: string): PMNode {
  const lines = text.replace(/\r/g,"").split("\n")
  const blocks: PMNode[] = []
  for (let i = 0; i < lines.length;) {
    if (!lines[i].trim()) { i++; continue }
    const match = marker.exec(lines[i])
    const children: PMNode[] = []
    if (match) {
      const kind = match[1] ? "ordered_list" : "bullet_list"
      while (i < lines.length) {
        const item = marker.exec(lines[i])
        if (!item || Boolean(item[1]) !== Boolean(match[1])) break
        children.push(schema.node("list_item", null, schema.node("paragraph", null, inline(item[2]))))
        i++
      }
      blocks.push(schema.node(kind, null, children))
    } else {
      let first = true
      while (i < lines.length && lines[i].trim() && !marker.test(lines[i])) {
        if (!first) children.push(schema.node("hard_break"))
        first = false
        for (const part of inline(lines[i++])) children.push(part)
      }
      blocks.push(schema.node("paragraph", null, children))
    }
  }
  return schema.node("doc", null, blocks.length ? blocks : schema.node("paragraph"))
}

function prose(node: PMNode) {
  let out = ""
  let previous: readonly Mark[] = []
  const switchTo = (marks: readonly Mark[]) => {
    let n = 0
    while (n < previous.length && n < marks.length && previous[n].eq(marks[n])) n++
    for (let i = previous.length-1; i >= n; i--) {
      const m = previous[i]
      if (m.type === schema.marks.link) out += "](" + String(m.attrs.href).replace(/[\\()]/g, "\\$&") + ")"
      else out += m.type === schema.marks.strong ? "**" : "*"
    }
    for (const m of marks.slice(n)) {
      out += m.type === schema.marks.link ? "[" : m.type === schema.marks.strong ? "**" : "*"
    }
    previous = marks
  }
  node.forEach(child => {
    if (child.isText) {
      switchTo(child.marks)
      out += child.text!.replace(/[\\[\]*]/g,"\\$&")
    } else { switchTo([]); out += "\n" }
  })
  switchTo([])
  // Escape the space in a leading italic span. An unescaped "* " at
  // the beginning of a line is the start of a bulleted list.
  return out.replace(/^([^\S\n]*)\* /gm, "$1*\\ ")
    .replace(/^([^\S\n]*(?:\d+)?)([-+.)])(?= )/gm, "$1\\$2")
}

export function serialize(doc: PMNode) {
  const blocks: string[] = []
  doc.forEach(block => {
    if (block.isTextblock) blocks.push(prose(block))
    else {
      const items: string[] = []
      block.forEach((item, _, i) =>
        items.push((block.type === schema.nodes.ordered_list ? (i+1) + ". " : "- ") +
          prose(item.firstChild!).replaceAll("\n"," ").replace(/^ /,"\\ ")))
      blocks.push(items.join("\n"))
    }
  })
  return blocks.join("\n\n")
}
