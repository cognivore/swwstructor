// AI-generated TypeScript, model GPT-6, reasoning effort unavailable.
export function node<K extends keyof HTMLElementTagNameMap>(tag: K, cls = "", text = "") {
  const el = document.createElement(tag)
  if (cls) el.className = cls
  if (text) el.textContent = text
  return el
}

export function button(label: string, action: () => void, cls = "") {
  const b = node("button", cls, label)
  b.type = "button"
  b.addEventListener("click", action)
  return b
}

export function all<T extends Element = HTMLElement>(selector: string, root: ParentNode = document) {
  return Array.from(root.querySelectorAll<T>(selector))
}

export type Field = HTMLInputElement | HTMLTextAreaElement | HTMLSelectElement
export const inputs = (el: ParentNode) =>
  all<Field>('input[name]:not([type=hidden]):not([type=file]):not([type=password]),select[name],textarea[name]', el)

export function request(url: string, options: RequestInit = {}) {
  // Never forward a draft through a login redirect or treat a 200 login
  // response as a successful save.
  return fetch(url, {
    cache: "no-store", credentials: "same-origin", mode: "same-origin", redirect: "manual",
    signal: AbortSignal.timeout(12000), ...options
  }).then(async response => {
    if (response.type === "opaqueredirect" || response.status === 401) {
      throw new Error("Your session expired. Sign in again in a new tab.")
    }
    if (!response.ok) {
      const reason = response.headers.get("content-type")?.includes("text/plain")
        ? (await response.text()).slice(0, 300) : "The server could not accept the request."
      throw new StudioError(response.status, reason)
    }
    return response
  })
}

export class StudioError extends Error {
  constructor(public status: number, message: string) { super(message) }
}

export function message(error: unknown) {
  return error instanceof Error && !(error instanceof TypeError) && error.name !== "TimeoutError"
    ? error.message : "Can’t reach the server. Check your connection."
}

export function download(name: string, value: unknown) {
  const a = node("a")
  a.href = URL.createObjectURL(new Blob([JSON.stringify(value, null, 2)], {type:"application/json"}))
  a.download = name
  a.click()
  setTimeout(() => URL.revokeObjectURL(a.href), 30000)
}
