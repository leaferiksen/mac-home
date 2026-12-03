// --- Variables & Configuration ---
#let author = "Leaf Eriksen"
#let prof-name = "$professor$"
#let class = "$class$"
#let has-word-count = $if(word-count)$true$else$false$endif$
#let words = counter("words")

// --- Helper Functions ---
#let count-words(it) = {
  show text: it => {
    words.update(n => n + it.text.split().len())
    it
  }
  it
}

// --- Document Settings ---
#set page(
  paper: "us-letter",
  margin: 1in,
  header: context { align(right)[Eriksen #counter(page).display()] }
)

#set text(font: "Times New Roman", size: 12pt)

#set par(
  leading: 2em,
  spacing: 2em,
  justify: true,
  justification-limits: (tracking: (min: -0.01em, max: 0.02em)),
  linebreaks: "optimized"
)

#set table(inset: 6pt, stroke: none)
#show quote.where(block: true): it => pad(left: 0.5in, right: 0in, it.body)

#show heading: it => {
  set text(size: 12pt, weight: "regular")
  set align(center)
  set block(above: 2em, below: 2em)
  it
}

// --- Metadata Section ---
#author \
#if prof-name != "" [Professor #prof-name \ ]
#if class != "" [#class \ ]
#datetime.today().display("[day] [month repr:long] [year]")
#if has-word-count [\ Word Count: #context words.final().at(0)]

// --- Body ---
#set par(first-line-indent: (amount: 0.5in, all: true))
#if has-word-count [
  #show: count-words
  $body$
] else [
  $body$
]

$if(nocite)$
#place(hide[$nocite$])
$endif$

// --- Works Cited ---
#show bibliography: set par(first-line-indent: 0in, hanging-indent: 0.5in)
#set bibliography(style: "mla", title: none)

#context if query(cite).len() > 0 {
  pagebreak(weak: true)
  heading(level: 1, numbering: none, outlined: false)[Works Cited]
}
#bibliography("/references.bib")
