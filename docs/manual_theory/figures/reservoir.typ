// Figures of the reservoir chapter.
#import "../../manual_common/drawing.typ": *

#let _water = rgb("#8fbfe8")
#let _ground = rgb("#8fbf73")
#let _grey = luma(190)

// One panel: lake element on the left, channel link on the right. lake, channel: water depth above their beds in cm.
#let _panel(x, lake, channel, title, text-above, extra) = {
  node(x, 0, 5.2, 5.6, stroke: 0.5pt + luma(150))[]
  let bank = x + 3.2      // side of the channel next to the element
  let surface = 3.2       // ground surface of the element
  node(x + 0.4, surface, 2.8, 1.2, fill: _ground)[]
  node(x + 0.4, surface - lake, 2.8, lake, fill: _water, stroke: 0.4pt)[]
  node(bank, 3.9 - channel, 1.4, channel, fill: _water, stroke: 0.4pt)[]
  segment((bank, 2.3), (bank, 3.9), (bank + 1.4, 3.9), (bank + 1.4, 2.3), stroke: 1.6pt)
  // mark of the water level
  let level = surface - lake
  segment((x + 1.5, level - 0.25), (x + 1.9, level - 0.25), (x + 1.7, level), closed: true, fill: black)
  note(x + 1.8, 4.5, width: 2.8, size: 8pt)[Lake element]
  note(bank + 0.85, 4, width: 1.8, size: 7.5pt)[Channel link]
  note(x + 2.6, 0.12, width: 5, strong(title))
  note(x + 2.6, 5.05, width: 5, size: 8pt, text-above)
  extra
}

#let lake-boundaries = canvas(16, 5.7, {
  _panel(0, 0.45, 1.75, [a) Inflow], [Channel water spills over the bank],
    { arrow((3.9, 1.95), (3.9, 1.5), (2.4, 1.5), (2.4, 2.55)) })
  _panel(5.4, 1.15, 0.7, [b) Outflow without table], [Lake water spills over the bank],
    { arrow((7.9, 1.85), (7.9, 1.4), (9.3, 1.4), (9.3, 3)) })
  _panel(10.8, 1.15, 0.7, [c) Outflow with ZQ table], [Discharge depends on the lake level], {
    segment((13.65, 3.2), (13.85, 2.35), (14.25, 2.35), (14.45, 3.2), closed: true, fill: _grey)
    arrow((13.2, 2.2), (14.9, 2.2), (14.9, 3))
  })
})
