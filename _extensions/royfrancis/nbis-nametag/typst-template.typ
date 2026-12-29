// functions

// convert hex string to color, the dollar sign is doubled for pandoc
#let parse-color(name, value) = {
  assert(
    type(value) == str and value.match(regex("^#([0-9a-fA-F]{3,4}|[0-9a-fA-F]{6}|[0-9a-fA-F]{8})$$")) != none,
    message: name + " must be a quoted hex color that starts with #, for example \"#2e4053\""
  )
  rgb(value)
}

// stop if a size has no unit or a unit that is not supported, or is negative
#let check-sizes(sizes, negative: false) = {
  for (name, value) in sizes {
    assert(
      type(value) == length,
      message: name + " needs a unit (mm, cm, in, pt or em), for example 5mm, 16pt or 0.5em"
    )
    assert(
      negative or (value.abs >= 0pt and value.em >= 0),
      message: name + " must not be negative"
    )
  }
}

// stop if a paper or nametag size is relative to the text size
#let check-absolute-sizes(sizes) = {
  for (name, value) in sizes {
    assert(
      type(value) == length and value.em == 0 and value > 0pt,
      message: name + " must be larger than zero and use mm, cm, in or pt, for example 90mm"
    )
  }
}

// image at the given height, smaller if it is wider than the available width, needs context
#let fit-image(source, height, max-width) = {
  let result = image(source.path, alt: source.alt, height: height)
  if measure(result).width > max-width {
    result = image(source.path, alt: source.alt, width: max-width)
  }
  result
}

// text styles for line1 to line5
#let line-styles = (
  (size: 1.2em, weight: 600),
  (size: 1em),
  (size: 0.9em),
  (size: 0.9em),
  (size: 0.9em),
)

// line1 to line5 with their text styles, without missing lines
#let styled-lines(item) = {
  line-styles.enumerate(start: 1).map(((i, style)) => {
    let line = item.at("line" + str(i))
    if line != none { text(..style, line) }
  }).filter(line => line != none)
}

// all lines of a nametag, icon is placed after line5, needs context
#let info-lines(item, icon-size, max-width) = {
  let lines = styled-lines(item).map(box)
  if item.icon != none {
    let icon = box(pad(bottom: -0.2mm, fit-image(item.icon, icon-size, max-width)))
    if item.line5 != none {
      icon = lines.pop() + h(2mm) + icon
    }
    lines.push(icon)
  }
  lines.join(linebreak())
}

// check if any word is wider than the available width, needs context
// the measured width is limited to the available width, so it is only reached by words that do not fit
#let overflows(it, width) = {
  measure(width: width, { set align(start); it }).width >= width - 0.001pt
}

// parts of similar length that fit the width, needs context
#let split-word(word, width) = {
  let letters = word.clusters()
  let count = letters.len()
  let parts = (word,)
  while parts.len() < count and parts.any(part => measure(part).width > width) {
    let n = parts.len() + 1
    parts = range(n).map(i =>
      letters.slice(calc.quo(i * count, n), calc.quo((i + 1) * count, n)).join()
    )
  }
  parts
}

// reduce text size in steps until it fits, down to half size
// text is centered, so moving it by dx and dy uses space on both sides
#let fit-lines(item, icon-size, dx, dy) = layout(area => {
  let remaining(length, shift) = {
    calc.max(length - 2 * calc.abs(shift.to-absolute()), length / 4)
  }
  let size = (width: remaining(area.width, dx), height: remaining(area.height, dy))
  // absolute, so that a size in em is not reduced twice
  let icon-size = icon-size.to-absolute()
  let lines(scale) = block(width: size.width, {
    set text(size: scale * 1em)
    info-lines(item, scale * icon-size, size.width)
  })
  let long-words(scale) = overflows({
    set text(size: scale * 1em)
    styled-lines(item).join(linebreak())
  }, size.width)
  let fits(scale) = {
    measure(width: size.width, lines(scale)).height <= size.height and not long-words(scale)
  }

  let scales = range(100, 45, step: -5).map(percent => percent / 100)
  let scale = scales.find(fits)
  if scale != none {
    return lines(scale)
  }

  // words that are still too long are split
  let scale = scales.last()
  if not long-words(scale) {
    return lines(scale)
  }
  show regex("[^ \\t\\n-]{2,}"): it => context {
    if overflows(it.text, size.width) {
      split-word(it.text, size.width).join(sym.zws)
    } else {
      it
    }
  }
  lines(scale)
})

// logo that fits the available width and height
#let fit-logo(source, height, max-height) = {
  if source != none {
    layout(size => {
      fit-image(source, calc.min(height.to-absolute(), calc.max(max-height.to-absolute(), 0pt)), size.width)
    })
  }
}

// main
#let sheet(

  info: (),
  title: none,
  lang: "en",
  region: none,
  logo-left: none,
  logo-right: none,
  logo-left-height: 5.5mm,
  logo-right-height: 5.5mm,
  font: "Lato",
  font-size: 16pt,
  leading: 0.5em,
  paper-height: 297mm,
  paper-width: 210mm,
  nametag-height: 55mm,
  nametag-width: 90mm,
  bg-image: none,
  trim-color: "#aeb6bf",
  text-color: "#2e4053",
  text-pos-x: 0mm,
  text-pos-y: 0mm,
  inset: 0.3em,
  icon-size: 4.5mm,
  fold: none

) = {

  check-sizes((
    logo-left-height: logo-left-height,
    logo-right-height: logo-right-height,
    font-size: font-size,
    leading: leading,
    inset: inset,
    icon-size: icon-size,
  ))
  check-sizes((text-pos-x: text-pos-x, text-pos-y: text-pos-y), negative: true)
  assert(font-size.abs > 0pt or font-size.em > 0, message: "font-size must be larger than zero")
  check-absolute-sizes((
    paper-height: paper-height,
    paper-width: paper-width,
    nametag-height: nametag-height,
    nametag-width: nametag-width,
  ))

  // a folded nametag has a back side above the front side
  let cell-height = if fold != none { 2 * nametag-height } else { nametag-height }

  // tolerance keeps rows and columns that fit the paper exactly
  let tolerance = 1e-6
  let rows = calc.floor(paper-height/cell-height + tolerance)
  let cols = calc.floor(paper-width/nametag-width + tolerance)
  assert(rows > 0, message: if fold != none {
    "nametag-height of both sides of a folded nametag is larger than paper-height"
  } else {
    "nametag-height is larger than paper-height"
  })
  assert(cols > 0, message: "nametag-width is larger than paper-width")

  let margin-x = calc.max((paper-width - (nametag-width * cols))/2, 0pt)
  let margin-y = calc.max((paper-height - (cell-height * rows))/2, 0pt)
  set document(title: title)
  set page(
    height: paper-height,
    width: paper-width,
    margin: (left: margin-x, right: margin-x, top: margin-y, bottom: margin-y),
    numbering: none,
    // styles that a brand file can change are set, so that the template keeps its own
    fill: auto,
    background: none
  )
  set text(
    font-size,
    font: font,
    weight: "regular",
    lang: lang,
    region: region,
    // the sheet is the same for all languages, only text uses the direction of the language
    dir: ltr
  )
  set par(leading: leading)

  let trim = if trim-color != none {
    (paint: parse-color("trim-color", trim-color), thickness: 0.4pt, dash: "dashed")
  }

  // one side of a nametag
  let side(item) = {
    // settings of the nametag are used before settings of the sheet
    let pick(key, default) = if item.at(key) == auto { default } else { item.at(key) }
    let logo-left = pick("logo-left", logo-left)
    let logo-right = pick("logo-right", logo-right)
    let bg-image = pick("bg-image", bg-image)
    let text-color = parse-color("text-color", pick("text-color", text-color))

    // at least half of the height is left for text
    let logo-max-height = (nametag-height - 2 * inset) / 2

    show link: set text(fill: text-color)
    let content = align(center + horizon,
      move(dx: text-pos-x, dy: text-pos-y,
        text(fill: text-color, dir: auto, fit-lines(item, icon-size, text-pos-x, text-pos-y))
      )
    )

    block(
      fill: if bg-image != none {
        tiling(
          image(bg-image.path, alt: bg-image.alt, height: nametag-height, width: nametag-width, fit: "cover")
        )
      },
      inset: inset,
      width: nametag-width,
      height: nametag-height,
      breakable: false,
      clip: true,
      if logo-left != none or logo-right != none {
        grid(
          columns: (1fr, 1fr),
          rows: (auto, 1fr),
          column-gutter: 2mm,
          align(left + horizon, fit-logo(logo-left, logo-left-height, logo-max-height)),
          align(right + horizon, fit-logo(logo-right, logo-right-height, logo-max-height)),
          grid.cell(colspan: 2, content),
        )
      } else {
        content
      }
    )
  }

  grid(
    columns: cols,
    rows: rows,
    ..info.enumerate().map(((i, item)) => {
      // right and bottom lines are only drawn where no nametag follows
      let col = calc.rem(i, cols)
      let row = calc.rem(calc.quo(i, cols), rows)
      let has-right = col < cols - 1 and i + 1 < info.len()
      let has-below = row < rows - 1 and i + cols < info.len()

      block(width: nametag-width, height: cell-height, breakable: false, {
        if fold != none {
          // the back side is upright after folding
          let back = if fold == "mirrored" { side(item) } else { block(width: nametag-width, height: nametag-height) }
          stack(rotate(180deg, back), side(item))
        } else {
          side(item)
        }
        place(top + left, block(width: 100%, height: 100%, stroke: (
          left: trim,
          top: trim,
          right: if not has-right { trim },
          bottom: if not has-below { trim },
        )))
        if fold != none and trim != none {
          place(top + left, dy: nametag-height, line(length: 100%, stroke: (..trim, dash: "dotted")))
        }
      })
    })
  )
}
