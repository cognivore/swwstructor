// AI-generated TypeScript, model GPT-6, reasoning effort unavailable.
import {FormModel} from "./document"
import {connect,showDrafts} from "./drafts"
import {library,imageFields} from "./media"
import {preview} from "./preview"
import {all, node} from "./dom"

for (const row of all<HTMLDetailsElement>("details.row-options")) {
  row.ontoggle = () => {
    if (row.open) for (const other of all<HTMLDetailsElement>("details.row-options[open]")) if (row !== other) other.open = false
  }
}
document.addEventListener("click", e => {
  if (!(e.target as Element).closest("details.row-options")) {
    for (const row of all<HTMLDetailsElement>("details.row-options[open]")) row.open = false
  }
})
library()
void showDrafts()
const form = document.querySelector<HTMLFormElement>("form[data-editor]")
if (form) {
  try {
    const model = new FormModel(form)
    const update = preview(model)
    connect(model, update)
    imageFields(model, update)
  } catch (error) {
    const note = node("div","flash error","Draft tools could not start. Reload before editing to check for newer work.")
    note.setAttribute("role","alert")
    form.before(note)
    form.onsubmit = e => e.preventDefault()
    throw error
  }
} else preview()
