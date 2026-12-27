// Old links to figures in index.org should still land on their headings.
if (/^#[A-Z0-9]{6}$/.test(location.hash))
  location.replace("design.html" + location.hash)

const scene = document.querySelector(".scene")
const gallery = document.querySelector(".gallery")
const caption = gallery.querySelector(".caption")
const scenes = [
  ["sanctuary", caption.textContent.trim(), scene.alt],
  ["mesa", "Luvcraft · The mesa", "Orange cliffs above green hills and snow"],
  ["village", "Luvcraft · The village", "A cluster of colourful buildings below the mountains"],
]
let current = 0

gallery.querySelectorAll(".arrow").forEach((button, i) => {
  button.onclick = () => {
    current = (current + (i ? 1 : -1) + scenes.length) % scenes.length
    const [file, name, alt] = scenes[current]
    scene.src = "home/" + file + ".webp"
    scene.alt = alt
    caption.querySelector("span").textContent = name
  }
})
gallery.hidden = false

const dialog = document.querySelector("dialog")
function expand(image) {
  const full = dialog.querySelector("img")
  full.src = image.src
  full.alt = image.alt
  dialog.showModal()
}
caption.onclick = () => expand(scene)
const bar = document.querySelector("#bar")
bar.onclick = event => {
  if (event.metaKey || event.ctrlKey || event.shiftKey) return
  event.preventDefault()
  expand({src: bar.href, alt: "Luvland’s command bar, with foot and Chromium open"})
}
dialog.onclick = event => {
  if (event.target === dialog) dialog.close()
}
document.querySelectorAll(".zoom").forEach(link => {
  link.onclick = event => {
    if (event.metaKey || event.ctrlKey || event.shiftKey) return
    event.preventDefault()
    expand(link.querySelector("img"))
  }
})

function switcher(selector, select) {
  const group = document.querySelector(selector + " .options")
  const buttons = group.querySelectorAll("button")
  buttons.forEach((button, i) => {
    button.onclick = () => {
      buttons.forEach(b => b.setAttribute("aria-pressed", b === button))
      select(button, i)
    }
  })
  group.hidden = false
}

const review = document.querySelector(".review a")
const details = [
  review.querySelector("img").alt,
  "The Talk prompt asks what should change while the proposed blocks stay in view.",
  "The gnome offers to add two light blue wool blocks.",
]
switcher(".review", (button, i) => {
  review.href = "home/" + button.dataset.image + ".webp"
  const image = review.querySelector("img")
  image.src = review.href
  image.alt = details[i]
})

const panes = document.querySelectorAll("#mcclim .examples > div")
switcher("#mcclim", (_, i) => {
  panes.forEach((pane, j) => { pane.hidden = i !== j })
})

const split = document.querySelector(".comparison input")
split.oninput = () => {
  split.parentElement.style.setProperty("--split", split.value + "%")
}
split.hidden = false
split.oninput()

switcher(".compiler", (_, i) => {
  document.querySelectorAll(".compiler pre").forEach((pre, j) => pre.hidden = i !== j)
})

// Sample the two smoothsteps in hal/shaderc/examples/sky.lisp as CSS stops.
// Layers add in sRGB, matching the shader's colour addition before clipping.
const sky = document.querySelector(".sky")
const sun = sky.querySelector("input")
const smooth = t => t * t * (3 - 2 * t)
const stops = fn => Array.from({length: 33}, (_, i) => fn(i / 32)).join(",")
const horizon = [255, 166, 119]
const zenith = [66, 52, 126]
const base = stops(t => {
  const rgb = horizon.map((h, i) => h + (zenith[i] - h) * smooth(t))
  return "rgb(" + rgb + ") " + t * 80 + "%"
})
const glow = stops(t => "rgba(255,217,153," + (1 - smooth(t)) + ")")
sky.style.backgroundImage = "linear-gradient(to top," + base + ")"
sun.oninput = () => {
  sky.style.setProperty("--sun",
    "radial-gradient(23% 23% at 68% " + (100 - sun.value) + "%," + glow + ")")
}
sun.parentElement.hidden = false
sun.oninput()

document.querySelectorAll(".commands div").forEach(row => {
  const button = document.createElement("button")
  const code = row.querySelector("code")
  button.textContent = "Copy"
  button.setAttribute("aria-label", "Copy " + row.querySelector("b").textContent + " command")
  button.setAttribute("aria-live", "polite")
  let timer
  button.onclick = async () => {
    try {
      await navigator.clipboard.writeText(code.textContent)
      button.textContent = "Copied"
    } catch {
      const range = document.createRange()
      range.selectNodeContents(code)
      const selection = getSelection()
      selection.removeAllRanges()
      selection.addRange(range)
      button.textContent = "Selected"
    }
    clearTimeout(timer)
    timer = setTimeout(() => button.textContent = "Copy", 1800)
  }
  row.append(button)
})
