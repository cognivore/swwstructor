// AI-generated JavaScript, model GPT-6, reasoning effort unavailable.
// A local-only order review. The host also refuses fulfilment on the server.
(() => {
  const node = (tag, text) => {
    const el = document.createElement(tag)
    if (text) el.textContent = text
    return el
  }
  function summary(title, details) {
    const dialog = node('dialog')
    dialog.className = 'sww-review'
    dialog.setAttribute('aria-labelledby', 'review-title')
    const heading = node('h2', title)
    heading.id = 'review-title'
    const done = node('button', 'Back to the preview')
    done.type = 'button'
    done.className = 'sww-buy'
    done.addEventListener('click', () => dialog.close())
    dialog.append(node('span', 'Private preview'), heading)
    for (const line of details) if (line) dialog.append(node('p', line))
    dialog.append(node('p', 'This is a demonstration. No information has been sent, no seat reserved and no payment taken.'), done)
    dialog.addEventListener('close', () => dialog.remove())
    document.body.append(dialog)
    dialog.showModal()
    done.focus()
  }

  const label = (root, query) => root?.querySelector(query)?.textContent?.trim()
  for (const form of document.querySelectorAll('.sww-stage form')) {
    if (form.matches('.sww-sched')) {
      const submit = form.querySelector('.sww-schedsubmit')
      if (submit) submit.textContent = 'Review my class'
      for (const [name, value] of [['name', 'Guest'], ['code', 'SAMPLE']]) {
        const field = form.elements.namedItem(name)
        if (field) { field.value = value; field.readOnly = true }
      }
    } else if (form.matches('.sww-class-book')) {
      form.dataset.bookLabel = 'Review'
      const submit = form.querySelector('.sww-class-submit')
      if (submit) submit.textContent = submit.textContent.replace(/^Book /, 'Review ')
      const places = form.querySelector('.sww-class-availability')
      if (places) places.textContent = places.textContent.split('.')[0] + ' · Sample availability'
    } else if (form.matches('.sww-buyform')) {
      const submit = form.querySelector('button')
      if (submit) submit.textContent = 'Review gift ticket'
    }
    form.addEventListener('submit', event => {
      event.preventDefault()
      if (form.matches('.sww-sched')) {
        const chosen = form.querySelector('input[name=slot]:checked')?.closest('[data-class-card]')
        if (chosen) summary('Review your class', [label(chosen,'.sww-slotcard-desc'),
          [label(chosen,'.sww-slotcard-day'),label(chosen,'.sww-slotcard-month')].join(' '),label(chosen,'.sww-slotcard-time'),label(chosen,'.sww-slotcard-area')])
      } else if (form.matches('.sww-class-book')) {
        const card = form.closest('[data-class-card]')
        summary('Review your booking', [label(card,'.sww-class-description'),
          label(card,'.sww-class-when :is(h2,h3)'),label(card,'.sww-class-when p'),
          label(card,'.sww-class-venue'),form.querySelector('input:checked')?.closest('label')?.textContent.trim()])
      } else {
        const item = form.closest('.sww-stack')
        summary('Review your selection', [label(item,'.sww-heading'),label(item,'.sww-price')])
      }
    })
  }
  for (const contact of document.querySelectorAll('.sww-reveal-btn')) {
    contact.textContent = 'Preview contact details'
    contact.addEventListener('click',()=>summary('Get in touch',['Private contact details are hidden here.']))
  }
})()
