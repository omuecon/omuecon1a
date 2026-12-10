// 見出しと本文をはっきり分ける。アクセントは紺 1 色
#let accent = rgb("#1f4e79")
#show heading.where(level: 1): it => {
  pagebreak(weak: true)
  block(width: 100%, above: 0em, below: 1.2em, inset: (bottom: 6pt),
        stroke: (bottom: 2pt + accent))[
    #text(size: 18pt, weight: "bold", fill: accent)[#it.body]
  ]
}
#show heading.where(level: 2): it => block(
  width: 100%, above: 1.8em, below: 0.9em, inset: (left: 8pt, y: 5pt),
  fill: rgb("#eaf1f8"), stroke: (left: 4pt + accent))[
  #text(size: 13pt, weight: "bold", fill: black)[#it.body]
]
#show heading.where(level: 3): it => block(above: 1.4em, below: 0.7em)[
  #text(size: 11pt, weight: "bold", fill: accent)[#it.body]
]
