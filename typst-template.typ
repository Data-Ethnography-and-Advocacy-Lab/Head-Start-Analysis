#let report(
  title: none,
  date: none,
  subtitle: none,
  authors: (),
  thanks: none,
  code-repo:none,
  content,
) = {
  set page(
    paper: "us-letter",
    margin: (top: 0.5in, bottom: 1in, x: 0.75in),
    footer: {
      context {
          set text(size: 10pt, weight: "bold", fill: white)
          rect(  
            width: 100%,
            height: 100%,
            outset: (x: 15%),
            fill: rgb("#0063a6"),
            align(center + horizon)[
              #counter(page).display("1")
            ]
            )
          }
    },
  )
  set text(
    lang: "en",
    region: "US",
    font: "Lato",
    size: 10pt,
  )
  show heading: it => {
    let sizes = (
      "1": 16pt, // Heading level 1
      "2": 14pt, // Heading level 2
    )
    let level = str(it.level)
    let size = sizes.at(level)
    let formatted_heading = if level == "1" { upper(it) } else { it }
    let alignment = left

    set text(
      size: size,
      fill: rgb("#0063a6"),
      font: "Roboto",
      weight: "bold",
    )
    align(alignment)[#formatted_heading]
  }

  //image("logo.png", width: 4in)

 block(
    width: 100%,
    inset: (bottom: 20pt),
    //outset: (y: 1in),
    grid(
      columns: (1fr, auto),
      column-gutter: 1em,
      image("logo.png", width: 1.5in),
      align(right + horizon)[
        #text(
          subtitle,
          font: "Roboto",
          size: 18pt,
          weight: "bold",
        ) \
        #text(
          date,
          font: "Roboto",
          size: 14pt,
          weight: "regular",
        )
      ],
    )
  )
  
  block(
    width: 100%,
    fill: rgb("#0063a6"),
    inset: (y: 30pt),
    outset: (x: 1in),
    align(center)[
      #text(
        title,
        font: "Roboto",
        size: 20pt,
        fill: white,
        weight: "bold",
      )
    ]
  )
  v(2em)
  content
  
  block(
    width: 100%,
    fill: rgb("#dcdcdc"),
    inset: (x: 20pt, y: 20pt),
    align(left)[
      #text(
        [AUTHORS],
        font: "Roboto",
        size: 14pt,
        fill: black,
        weight: "bold",
      ) \
      #text(
        [#authors.join(", ")],
        fill: black,
      )
      #v(2em)
      #text(
        [ACKNOWLEDGEMENTS],
        font: "Roboto",
        size: 14pt,
        fill: black,
        weight: "bold",
      ) \
      #text(
        thanks,
        fill: black,
      )
      #v(2em)
      #grid(
        columns: (1fr, auto),
        column-gutter: 1em,
        align(left)[
          #text(
            [CODE REPOSITORY],
            font: "Roboto",
            size: 14pt,
            fill: black,
            weight: "bold",
          ) \
          #text(
            code-repo,
            fill: black,
          )],
        align(right)[
          #image("qrcode_github.png", width: 1in)
        ]
      )
    ]
  )
  
  block(
    width: 100%,
    fill: rgb("#0063a6"),
    inset: (x: 20pt, y: 20pt),
    align(left)[
      #text(
        [ABOUT THE LAB],
        font: "Roboto",
        size: 14pt,
        fill: white,
        weight: "bold",
      ), \
      #text(
        [The Data Ethnography and Advocacy Lab is a multi-disciplinary research group investigating the constitution, governance, and dissemination of public interest datasets in the United States. Through ethnographic studies of data production and use, along with exploratory data analysis, our work helps to identify opportunities for strengthening U.S. data collection programs, improving data documentation practices, and cultivating deeper data infrastructure literacy.],
        fill: white,
      )
        ]
  )
  
}

#let headline-box(stat-text: "", summary-text: "") = {
  let top_box = box(
    radius: 4pt,
    width: 100%,
    height: 1in,
    fill: rgb("#dcdcdc"),
    stroke: (left: 4pt + rgb("#0063a6")),
    inset: (x: 20pt, y: 20pt),
    align(left + horizon)[
      #text(font: "Roboto", fill: rgb("#0063a6"), weight: "bold", size: 18pt)[#stat-text] \
      #text(fill: black, weight: "bold", size: 10pt)[#summary-text]
    ],
  )

  top_box
}

#set bibliography(title: "References")