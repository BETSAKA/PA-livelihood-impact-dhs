// Simple numbering for non-book documents
#let equation-numbering = "(1)"
#let callout-numbering = "1"
#let subfloat-numbering(n-super, subfloat-idx) = {
  numbering("1a", n-super, subfloat-idx)
}

// Theorem configuration for theorion
// Simple numbering for non-book documents (no heading inheritance)
#let theorem-inherited-levels = 0

// Theorem numbering format (can be overridden by extensions for appendix support)
// This function returns the numbering pattern to use
#let theorem-numbering(loc) = "1.1"

// Default theorem render function
#let theorem-render(prefix: none, title: "", full-title: auto, body) = {
  if full-title != "" and full-title != auto and full-title != none {
    strong[#full-title.]
    h(0.5em)
  }
  body
}
// Some definitions presupposed by pandoc's typst output.
#let content-to-string(content) = {
  if content.has("text") {
    content.text
  } else if content.has("children") {
    content.children.map(content-to-string).join("")
  } else if content.has("body") {
    content-to-string(content.body)
  } else if content == [ ] {
    " "
  }
}

#let horizontalrule = line(start: (25%,0%), end: (75%,0%))

#let endnote(num, contents) = [
  #stack(dir: ltr, spacing: 3pt, super[#num], contents)
]

#show terms.item: it => block(breakable: false)[
  #text(weight: "bold")[#it.term]
  #block(inset: (left: 1.5em, top: -0.4em))[#it.description]
]

// Some quarto-specific definitions.

#show raw.where(block: true): set block(
    fill: luma(230),
    width: 100%,
    inset: 8pt,
    radius: 2pt
  )

#let block_with_new_content(old_block, new_content) = {
  let fields = old_block.fields()
  let _ = fields.remove("body")
  if fields.at("below", default: none) != none {
    // TODO: this is a hack because below is a "synthesized element"
    // according to the experts in the typst discord...
    fields.below = fields.below.abs
  }
  block.with(..fields)(new_content)
}

#let empty(v) = {
  if type(v) == str {
    // two dollar signs here because we're technically inside
    // a Pandoc template :grimace:
    v.matches(regex("^\\s*$")).at(0, default: none) != none
  } else if type(v) == content {
    if v.at("text", default: none) != none {
      return empty(v.text)
    }
    for child in v.at("children", default: ()) {
      if not empty(child) {
        return false
      }
    }
    return true
  }

}

// Subfloats
// This is a technique that we adapted from https://github.com/tingerrr/subpar/
#let quartosubfloatcounter = counter("quartosubfloatcounter")

#let quarto_super(
  kind: str,
  caption: none,
  label: none,
  supplement: str,
  position: none,
  subcapnumbering: "(a)",
  body,
) = {
  context {
    let figcounter = counter(figure.where(kind: kind))
    let n-super = figcounter.get().first() + 1
    set figure.caption(position: position)
    [#figure(
      kind: kind,
      supplement: supplement,
      caption: caption,
      {
        show figure.where(kind: kind): set figure(numbering: _ => {
          let subfloat-idx = quartosubfloatcounter.get().first() + 1
          subfloat-numbering(n-super, subfloat-idx)
        })
        show figure.where(kind: kind): set figure.caption(position: position)

        show figure: it => {
          let num = numbering(subcapnumbering, n-super, quartosubfloatcounter.get().first() + 1)
          show figure.caption: it => block({
            num.slice(2) // I don't understand why the numbering contains output that it really shouldn't, but this fixes it shrug?
            [ ]
            it.body
          })

          quartosubfloatcounter.step()
          it
          counter(figure.where(kind: it.kind)).update(n => n - 1)
        }

        quartosubfloatcounter.update(0)
        body
      }
    )#label]
  }
}

// callout rendering
// this is a figure show rule because callouts are crossreferenceable
#show figure: it => {
  if type(it.kind) != str {
    return it
  }
  let kind_match = it.kind.matches(regex("^quarto-callout-(.*)")).at(0, default: none)
  if kind_match == none {
    return it
  }
  let kind = kind_match.captures.at(0, default: "other")
  kind = upper(kind.first()) + kind.slice(1)
  // now we pull apart the callout and reassemble it with the crossref name and counter

  // when we cleanup pandoc's emitted code to avoid spaces this will have to change
  let old_callout = it.body.children.at(1).body.children.at(1)
  let old_title_block = old_callout.body.children.at(0)
  let children = old_title_block.body.body.children
  let old_title = if children.len() == 1 {
    children.at(0)  // no icon: title at index 0
  } else {
    children.at(1)  // with icon: title at index 1
  }

  // TODO use custom separator if available
  // Use the figure's counter display which handles chapter-based numbering
  // (when numbering is a function that includes the heading counter)
  let callout_num = it.counter.display(it.numbering)
  let new_title = if empty(old_title) {
    [#kind #callout_num]
  } else {
    [#kind #callout_num: #old_title]
  }

  let new_title_block = block_with_new_content(
    old_title_block,
    block_with_new_content(
      old_title_block.body,
      if children.len() == 1 {
        new_title  // no icon: just the title
      } else {
        children.at(0) + new_title  // with icon: preserve icon block + new title
      }))

  align(left, block_with_new_content(old_callout,
    block(below: 0pt, new_title_block) +
    old_callout.body.children.at(1)))
}

// 2023-10-09: #fa-icon("fa-info") is not working, so we'll eval "#fa-info()" instead
#let callout(body: [], title: "Callout", background_color: rgb("#dddddd"), icon: none, icon_color: black, body_background_color: white) = {
  block(
    breakable: false, 
    fill: background_color, 
    stroke: (paint: icon_color, thickness: 0.5pt, cap: "round"), 
    width: 100%, 
    radius: 2pt,
    block(
      inset: 1pt,
      width: 100%, 
      below: 0pt, 
      block(
        fill: background_color,
        width: 100%,
        inset: 8pt)[#if icon != none [#text(icon_color, weight: 900)[#icon] ]#title]) +
      if(body != []){
        block(
          inset: 1pt, 
          width: 100%, 
          block(fill: body_background_color, width: 100%, inset: 8pt, body))
      }
    )
}




#let article(
  title: none,
  subtitle: none,
  authors: none,
  keywords: (),
  date: none,
  abstract-title: none,
  abstract: none,
  thanks: none,
  cols: 1,
  lang: "en",
  region: "US",
  font: none,
  fontsize: 11pt,
  title-size: 1.5em,
  subtitle-size: 1.25em,
  heading-family: none,
  heading-weight: "bold",
  heading-style: "normal",
  heading-color: black,
  heading-line-height: 0.65em,
  mathfont: none,
  codefont: none,
  linestretch: 1,
  sectionnumbering: none,
  linkcolor: none,
  citecolor: none,
  filecolor: none,
  toc: false,
  toc_title: none,
  toc_depth: none,
  toc_indent: 1.5em,
  doc,
) = {
  // Set document metadata for PDF accessibility
  set document(title: title, keywords: keywords)
  set document(
    author: authors.map(author => content-to-string(author.name)).join(", ", last: " & "),
  ) if authors != none and authors != ()
  set par(
    justify: true,
    leading: linestretch * 0.65em
  )
  set text(lang: lang,
           region: region,
           size: fontsize)
  set text(font: font) if font != none
  show math.equation: set text(font: mathfont) if mathfont != none
  show raw: set text(font: codefont) if codefont != none

  set heading(numbering: sectionnumbering)

  show link: set text(fill: rgb(content-to-string(linkcolor))) if linkcolor != none
  show ref: set text(fill: rgb(content-to-string(citecolor))) if citecolor != none
  show link: this => {
    if filecolor != none and type(this.dest) == label {
      text(this, fill: rgb(content-to-string(filecolor)))
    } else {
      text(this)
    }
   }

  let has-title-block = title != none or (authors != none and authors != ()) or date != none or abstract != none
  if has-title-block {
    place(
      top,
      float: true,
      scope: "parent",
      clearance: 4mm,
      block(below: 1em, width: 100%)[

        #if title != none {
          align(center, block(inset: 2em)[
            #set par(leading: heading-line-height) if heading-line-height != none
            #set text(font: heading-family) if heading-family != none
            #set text(weight: heading-weight)
            #set text(style: heading-style) if heading-style != "normal"
            #set text(fill: heading-color) if heading-color != black

            #text(size: title-size)[#title #if thanks != none {
              footnote(thanks, numbering: "*")
              counter(footnote).update(n => n - 1)
            }]
            #(if subtitle != none {
              parbreak()
              text(size: subtitle-size)[#subtitle]
            })
          ])
        }

        #if authors != none and authors != () {
          let count = authors.len()
          let ncols = calc.min(count, 3)
          grid(
            columns: (1fr,) * ncols,
            row-gutter: 1.5em,
            ..authors.map(author =>
                align(center)[
                  #author.name \
                  #author.affiliation \
                  #author.email
                ]
            )
          )
        }

        #if date != none {
          align(center)[#block(inset: 1em)[
            #date
          ]]
        }

        #if abstract != none {
          block(inset: 2em)[
          #text(weight: "semibold")[#abstract-title] #h(1em) #abstract
          ]
        }
      ]
    )
  }

  if toc {
    let title = if toc_title == none {
      auto
    } else {
      toc_title
    }
    block(above: 0em, below: 2em)[
    #outline(
      title: toc_title,
      depth: toc_depth,
      indent: toc_indent
    );
    ]
  }

  doc
}

#set table(
  inset: 6pt,
  stroke: none
)
#let brand-color = (:)
#let brand-color-background = (:)
#let brand-logo = (:)

#set page(
  paper: "us-letter",
  margin: (x: 1.25in, y: 1.25in),
  numbering: "1",
  columns: 1,
)

#show: doc => article(
  title: [Supplementary Materials],
  subtitle: [Can Territorial Conservation Protect Nature without Impoverishing Rural Communities?],
  lang: "en",
  sectionnumbering: "1.1.a",
  toc_title: [Table of contents],
  toc_depth: 3,
  doc,
)

= Registration and analytical status
<registration-and-analytical-status>
The pre-analysis plan (PAP) was posted on OSF approximately eighteen months before this revision. It was not eligible for the #emph[Journal of Development Economics] registered-report route because the underlying surveys were already accessible. We nevertheless use the PAP as a binding record of the primary outcome, treatment radius, endpoint comparison, matching covariates, and three-hypothesis family. The manuscript distinguishes registered analyses, necessary corrections, and exploratory extensions rather than retrospectively presenting all decisions as planned.

#table(
  columns: (25%, 25%, 25%, 25%),
  align: (auto,auto,auto,auto,),
  table.header([Component], [PAP], [Final analysis], [Status and reason],),
  table.hline(),
  [Primary outcome], [Rural wealth percentile], [Same], [Registered],
  [Primary contrast], [Matched 2008-2021 DID], [Same], [Registered],
  [Treatment], [Rural cluster within 10 km of a PA created after 2008], [Legal treatment chronology reconstructed; 10 km retained], [Correction of dates and treatment onset],
  [Matching], [Genetic matching on five 2000 covariates], [Same, run separately by wave], [Registered method; implementation clarified],
  [H2], [Within-cluster wealth z-score], [Reproduced, plus five cluster-level dispersion outcomes], [Construct correction: the registered mean z-score is not dispersion],
  [H3], [Governance heterogeneity], [IUCN strict/multiple-use proxy], [Registered proxy retained, interpreted cautiously],
  [Additional waves], [Endpoint DHS waves], [MIS/MICS added for staggered DID], [Precision and dynamic extension],
  [Power], [Design-effect MDE of 7.45 percentiles], [Empirical cluster-robust MDEs of 17.4 and 11.9], [Correction documented below],
)
= What constitutes protected-area treatment?
<what-constitutes-protected-area-treatment>
The official creation manuals describe a sequence rather than a single act: feasibility and environmental assessment; socioeconomic inventories; identification of customary rights and consultation; temporary protection; management delegation; delimitation; a management and safeguard plan; and permanent classification. The 2008 collective temporary-protection order enabled the rapid expansion of the system, including regional management and delegation arrangements. In practice, the timing and completeness of these steps varied. We therefore interpret the estimated treatment as the bundle initiated by legally effective protection, not as a homogeneous enforcement or benefit-sharing program.

This distinction explains two analytical choices. First, treatment dates were reconstructed from legal and spatial records instead of treating the current WDPA year as error-free. Second, IUCN category is described as a coarse governance proxy. It cannot reveal whether consultation, compensation, enforcement, or delegated management occurred as envisaged in the manuals.

#figure([
#table(
  columns: (33.81%, 15.11%, 20.14%, 15.11%, 15.83%),
  align: (left,left,left,left,left,),
  table.header([Protected area], [Temporary protection], [First nominative instrument], [Permanent protection], [Current IUCN category],),
  table.hline(),
  [Complexe Tsimembo Manambolomaty], [2008-12-02], [2008-12-02], [2015-04-21], [V],
  [Complexe Zones Humides Mangoky Ihotry], [2008-12-02], [2008-12-02], [2015-04-21], [V],
  [Forêt Naturelle de Tsitongambarika], [2008-12-02], [2008-12-02], [2015-04-21], [VI],
  [Massif d'Ibity], [2008-12-02], [2008-12-02], [2015-04-28], [V],
  [Ranobe PK 32], [2008-12-02], [2008-12-02], [2015-05-05], [V],
  [Manjakatompo Ankaratra], [2013-07-18], [2013-07-18], [2015-04-21], [VI],
  [COMATSA Nord], [2015-04-28], [2013-08-13], [2015-04-28], [VI],
  [Loky Manambato], [2015-04-28], [2013-08-13], [2015-04-28], [V],
  [Ambatofotsy], [2015-04-21], [2015-04-21], [2015-04-21], [V],
  [Ampotaka Ankorabe], [2015-04-21], [2015-04-21], [2015-04-21], [V],
  [Beanka], [2015-04-21], [2015-04-21], [2015-04-21], [V],
  [Mandrozo], [2015-04-21], [2015-04-21], [2015-04-21], [V],
  [Mangabe-Ranomena-Sahasarotra], [2015-04-21], [2015-04-21], [2015-04-21], [VI],
  [Marolambo], [2015-04-21], [2015-04-21], [2015-04-21], [II],
  [Massif d'Itremo], [2015-04-21], [2015-04-21], [2015-04-21], [V],
  [Sahafina], [2015-04-21], [2015-04-21], [2015-04-21], [V],
  [Site Bioculturel d'Antrema], [2015-04-21], [2015-04-21], [2015-04-21], [VI],
  [Agnakatrika], [2015-04-28], [2015-04-28], [2015-04-28], [VI],
  [Agnalazaha], [2015-04-28], [2015-04-28], [2015-04-28], [VI],
  [Ampanganandehibe-Behasina], [2015-04-28], [2015-04-28], [2015-04-28], [V],
  [Ampasindava], [2015-04-28], [2015-04-28], [2015-04-28], [V],
  [Analabe-Betanatanana], [2015-04-28], [2015-04-28], [2015-04-28], [VI],
  [Analalava], [2015-04-28], [2015-04-28], [2015-04-28], [VI],
  [Analavelona], [2015-04-28], [2015-04-28], [2015-04-28], [III],
  [Andrafiamena Andavakoera], [2015-04-28], [2015-04-28], [2015-04-28], [V],
  [Andreba], [2015-04-28], [2015-04-28], [2015-04-28], [V],
  [Ankarabolava], [2015-04-28], [2015-04-28], [2015-04-28], [VI],
  [Bemanevika], [2015-04-28], [2015-04-28], [2015-04-28], [V],
  [COMATSA Sud], [2015-04-28], [2015-04-28], [2015-04-28], [V],
  [Complexe Lac Forêt Ambondrobe], [2015-04-28], [2015-04-28], [2015-04-28], [V],
  [Complexe des AP Ambohimirahavavy Marivorahona], [2015-04-28], [2015-04-28], [2015-04-28], [II],
  [Galoko Kalobinono], [2015-04-28], [2015-04-28], [2015-04-28], [V],
  [Mahialambo], [2015-04-28], [2015-04-28], [2015-04-28], [V],
  [Mahimborondro], [2015-04-28], [2015-04-28], [2015-04-28], [VI],
  [Makirovana Tsihomanaomby], [2015-04-28], [2015-04-28], [2015-04-28], [VI],
  [Maromizaha], [2015-04-28], [2015-04-28], [2015-04-28], [VI],
  [Nosy Antsoha], [2015-04-28], [2015-04-28], [2015-04-28], [V],
  [Oronjia], [2015-04-28], [2015-04-28], [2015-04-28], [V],
  [Rivière Nosivolo], [2015-04-28], [2015-04-28], [2015-04-28], [V],
  [Réserve spéciale Pointe à Larrée], [2015-04-28], [2015-04-28], [2015-04-28], [IV],
  [Tsinjoriake], [2015-04-28], [2015-04-28], [2015-04-28], [V],
  [Vohidava Betsimalao], [2015-04-28], [2015-04-28], [2015-04-28], [VI],
  [Ambararata Londa], [2015-05-05], [2015-05-05], [2015-05-05], [V],
  [Ambohidray], [2015-05-05], [2015-05-05], [2015-05-05], [V],
  [Angavo], [2015-05-05], [2015-05-05], [2015-05-05], [V],
  [Behara-Tranomaro], [2015-05-05], [2015-05-05], [2015-05-05], [V],
  [Bombetoka Beloboka], [2015-05-05], [2015-05-05], [2015-05-05], [V],
  [Sud-Ouest Ifotaky], [2015-05-05], [2015-05-05], [2015-05-05], [V],
  [Vohidefo], [2015-05-05], [2015-05-05], [2015-05-05], [V],
  [Anjajavy], [2017-07-28], [2017-07-28], [2018-04-17], [V],
  [Ankafobe], [2018-09-24], [2018-09-24], [2021-09-15], [V],
  [Ivohiboro], [2020-01-29], [2020-01-29], [NA], [V],
  [Tsinjoarivo Ambalaomby], [2020-01-29], [2020-01-29], [NA], [V],
)
], caption: figure.caption(
position: top, 
[
Legal chronology of protected areas in the analytical universe
]), 
kind: "quarto-float-tbl", 
supplement: "Table", 
)
<tbl-pa-legal-timeline>


The table distinguishes three dates. Temporary protection records a site-specific ministerial order where one is documented. The first nominative instrument is the main treatment date: the earliest verified order, decree, or delegation naming the site. Permanent protection records the first verified creation decree. The collective 2008 order is retained as a sensitivity chronology rather than assigned mechanically to all 97 proposals, because some sites were already temporarily protected, the annexes do not always support unambiguous spatial matching, and many proposals were never ultimately created.

= Matching, retention, and overlap
<matching-retention-and-overlap>
#table(
  columns: (4.55%, 16.36%, 14.55%, 11.82%, 10.91%, 10.91%, 15.45%, 15.45%),
  align: (right,right,right,right,right,right,right,right,),
  table.header([Year], [Treated available], [Treated matched], [Retained (%)], [Treated ESS], [Control ESS], [Treated clusters], [Control clusters],),
  table.hline(),
  [1997], [308], [308], [100], [286.3], [274.7], [10], [14],
  [2008], [1063], [1063], [100], [733.4], [849.0], [35], [48],
  [2011], [409], [409], [100], [179.2], [193.8], [14], [17],
  [2013], [724], [724], [100], [455.4], [419.0], [23], [28],
  [2016], [605], [605], [100], [394.2], [406.6], [19], [22],
  [2018], [996], [996], [100], [715.9], [821.9], [42], [61],
  [2021], [1502], [1502], [100], [1128.0], [1132.8], [49], [55],
)
#block[
#table(
  columns: (5.88%, 36.47%, 35.29%, 22.35%),
  align: (right,right,right,right,),
  table.header([Year], [Maximum |SMD| before], [Maximum |SMD| after], [Caliper multiplier],),
  table.hline(),
  [1997], [2.050], [0.039], [2.25],
  [2008], [1.735], [0.049], [1.00],
  [2011], [4.598], [0.046], [2.25],
  [2013], [7.303], [0.014], [2.25],
  [2016], [4.856], [0.062], [1.00],
  [2018], [0.840], [0.018], [1.00],
  [2021], [3.094], [0.076], [3.38],
)
]
#figure([
#box(image("figures/matching_love_plot.png", width: 95.0%))
], caption: figure.caption(
position: bottom, 
[
Covariate balance before and after genetic matching.
]), 
kind: "quarto-float-fig", 
supplement: "Figure", 
)


#figure([
#box(image("figures/propensity_overlap.png", width: 95.0%))
], caption: figure.caption(
position: bottom, 
[
Propensity-score overlap before matching. Scores are predicted from the five registered 2000 covariates: forest cover, slope, elevation, population density and travel time to the nearest city.
]), 
kind: "quarto-float-fig", 
supplement: "Figure", 
)


Matching retains all treated observations in the current files and reduces every reported absolute standardized mean difference below 0.1. The very large raw imbalances in some waves make the matched estimand explicitly a common-support estimand; they also motivate the alternative weighting and support analyses below.

= Primary estimates and design sensitivity
<primary-estimates-and-design-sensitivity>
#table(
  columns: (3.56%, 11.56%, 23.11%, 4%, 4.44%, 4%, 4%, 4.44%, 3.11%, 37.78%),
  align: (left,left,left,right,right,right,right,right,right,left,),
  table.header([spec\_id], [design], [outcome], [estimate], [std\_error], [clusters], [conf\_low], [conf\_high], [mde\_80], [note],),
  table.hline(),
  [C01], [2x2 DID (2008-2021)], [Relative rural wealth rank (centiles 0-100)], [13.054], [6.166], [187], [0.890], [25.218], [17.366], [Primary registered H1 outcome],
  [C03], [Staggered did2s (7 waves)], [Relative rural wealth rank (centiles 0-100)], [9.003], [4.228], [437], [0.716], [17.290], [11.871], [Main staggered H1 extension],
  [C15], [2x2 DID (2008-2021)], [Registered signed within-cluster z-score], [0.034], [0.017], [187], [0.000], [0.068], [0.048], [Transparency only; not an inequality measure (MDE does not measure inequality power)],
  [C15], [Staggered did2s (7 waves)], [Registered signed within-cluster z-score], [0.017], [0.011], [437], [-0.005], [0.038], [0.031], [Transparency only; not an inequality measure (MDE does not measure inequality power)],
  [C16], [2x2 DID (2008-2021)], [Village SD of rural wealth centiles (corrective H2)], [-2.125], [1.625], [187], [-5.331], [1.081], [4.577], [Corrective cluster-level dispersion measure (principal)],
  [C16], [Staggered did2s (7 waves)], [Village SD of rural wealth centiles (corrective H2)], [-1.880], [1.111], [437], [-4.063], [0.302], [3.118], [Corrective cluster-level dispersion measure (principal)],
  [C17], [2x2 DID (2008-2021)], [Village SD of pooled asset Index A (corrective H2)], [-0.024], [0.092], [187], [-0.205], [0.156], [0.258], [Corrective cluster-level dispersion measure (fixed-scale SD)],
  [C17], [Staggered did2s (7 waves)], [Village SD of pooled asset Index A (corrective H2)], [-0.001], [0.063], [437], [-0.125], [0.123], [0.177], [Corrective cluster-level dispersion measure (fixed-scale SD)],
)
#table(
  columns: (38.03%, 12.68%, 14.08%, 12.68%, 14.08%, 8.45%),
  align: (left,right,right,right,right,right,),
  table.header([specification], [estimate], [std\_error], [conf\_low], [conf\_high], [n],),
  table.hline(),
  [Registered matched DID], [13.054], [6.166], [0.890], [25.218], [5130],
  [Region-clustered inference], [13.054], [3.580], [5.630], [20.478], [5130],
  [Unmatched adjusted DID], [9.280], [5.363], [-1.248], [19.807], [22999],
  [Pooled entropy balancing], [9.468], [4.930], [-0.210], [19.146], [22999],
  [Common treated-PA support], [14.843], [6.242], [2.522], [27.163], [4750],
)
The point estimates remain positive and range from roughly 9 to 15 wealth percentiles. The registered matched estimate and common-site restriction exclude zero at conventional levels; the unmatched regression-adjusted and pooled entropy-balanced intervals narrowly include zero. Region-level clustering produces a smaller standard error than survey-cluster clustering in this sample and is therefore not presented as mechanically more conservative.

= Dynamic support
<dynamic-support>
#figure([
#box(image("supplementary_material_files/figure-typst/fig-sm-event-1.svg"))
], caption: figure.caption(
position: bottom, 
[
Event-study estimates. Dot area and interval precision reflect the sample contributing to each bin; labels report treated observations, clusters, and protected-area sites.
]), 
kind: "quarto-float-fig", 
supplement: "Figure", 
)
<fig-sm-event>


The event-study coefficients cannot be interpreted as a balanced panel of protected areas. Later bins contain earlier adopters, whereas bins close to treatment include a broader set of sites. The figure makes this changing support visible so that apparent dynamics are not confused with a within-site trajectory.

= Correction to the power calculation
<correction-to-the-power-calculation>
The PAP used a conventional design effect based on the outcome ICC, average cluster size, and a two-group comparison. That calculation did not reproduce the variance of the fitted DID interaction with unequal matching and survey weights, arm imbalance, and a finite number of treatment-assignment clusters. The final models do use cluster-robust inference; the mistake concerned the preregistered MDE, not their standard errors.

For a two-sided 5-percent test and 80-percent power, we calculate

$ M D E = (t_(0.975 \, G - 1) + t_(0.80 \, G - 1)) S E \( hat(tau) \) . $

The fitted endpoint model has $S E \( hat(tau) \) = 6.17$ and 187 cluster-by-wave units, implying an MDE of 17.4 wealth percentiles. The staggered model has $S E \( hat(tau) \) = 4.23$ and 419 cluster-by-wave units, implying 11.9 percentiles. These are ex-post, specification-conditional descriptions of precision. A statistically significant estimate can be smaller than an 80-percent MDE: significance describes the realised estimate, whereas the MDE describes repeated-sampling power under a posited true effect.

= Hypothesis 2: registered outcome and construct correction
<hypothesis-2-registered-outcome-and-construct-correction>
For household $i$ in survey cluster $c$, the PAP outcome is

$ Z_(i c) = frac(W_(i c) - macron(W)_c, s_c) . $

Its unweighted cluster mean is zero and its cluster variance is one by construction. A DID in its mean therefore cannot estimate whether the wealth distribution became more dispersed. Survey and matching weights can move the weighted mean away from zero, but that estimand is a weighted relative position, not inequality. We retain the registered analysis and add cluster-level standard deviation, interquartile range, mean absolute deviation, p90-p10 gap, and finite-sample-corrected Gini outcomes.

#table(
  columns: 5,
  align: (right,right,right,left,left,),
  table.header([year], [estimate], [se], [outcome], [period],),
  table.hline(),
  [2008], [-0.056], [2.410], [wealth\_sd\_cluster], [1997-2008 (placebo)],
  [2021], [0.306], [1.550], [wealth\_sd\_cluster], [2008-2021 (effect)],
  [2008], [-1.607], [5.307], [wealth\_iqr\_cluster], [1997-2008 (placebo)],
  [2021], [-0.324], [3.325], [wealth\_iqr\_cluster], [2008-2021 (effect)],
  [2008], [-0.488], [2.277], [wealth\_mad\_cluster], [1997-2008 (placebo)],
  [2021], [0.212], [1.456], [wealth\_mad\_cluster], [2008-2021 (effect)],
  [2008], [0.074], [7.849], [wealth\_p90\_p10\_cluster], [1997-2008 (placebo)],
  [2021], [2.716], [4.669], [wealth\_p90\_p10\_cluster], [2008-2021 (effect)],
  [2008], [0.041], [0.066], [wealth\_gini\_cluster], [1997-2008 (placebo)],
  [2021], [-0.094], [0.037], [wealth\_gini\_cluster], [2008-2021 (effect)],
)
Four main-period estimates are small relative to their standard errors. The Gini estimate is negative (-0.094, SE 0.037), which points toward compression rather than the preregistered prediction of widening. Because this is one of five corrective outcomes and was motivated after diagnosing the construct problem, it should be interpreted as suggestive.

= Child-health outcomes
<child-health-outcomes>
The earlier tracked manuscript added child health as a robustness family. We retain it here rather than in the main outcome hierarchy. Height-for-age z-scores (HAZ) measure chronic nutritional status relative to the 2006 WHO growth standards; under-five mortality indicates whether a child born during the survey's retrospective window died before interview. Child records are joined to the pre-existing matched household samples, so matching is not repeated at child level. Models use the same endpoint DID logic, add child sex where appropriate, and cluster standard errors by survey cluster-by-wave.

The 2008-2021 HAZ interaction is +0.087 SD (SE 0.270) and the mortality interaction is +0.0046 (SE 0.0166). Neither is statistically distinguishable from zero. The static staggered estimates are also imprecise: -0.05 SD for HAZ (95% CI -0.47-0.38), -0.32 SD for weight-for-age (95% CI -0.74-0.11), and +0.02 for mortality (95% CI -0.009-0.048). These intervals do not establish equivalence with zero, and one pre-treatment child-health coefficient is inconsistent with a clean parallel-trends interpretation.

#quarto_super(
kind: 
"quarto-float-fig"
, 
caption: 
[
Child-health robustness outcomes. Points are interaction coefficients and bars are 95% survey-cluster-by-wave confidence intervals.
]
, 
label: 
<fig-sm-child-health>
, 
position: 
bottom
, 
supplement: 
"Figure"
, 
subcapnumbering: 
"(a)"
, 
[
#grid(columns: 2, gutter: 2em,
  [
#block[
#figure([
#box(image("figures/fig-haz-2x2.png"))
], caption: figure.caption(
position: bottom, 
[
Matched 2x2 DID estimates for child height-for-age z-scores.
]), 
kind: "quarto-float-fig", 
supplement: "Figure", 
)


]
],
  [
#block[
#figure([
#box(image("figures/fig-mort-2x2.png"))
], caption: figure.caption(
position: bottom, 
[
Matched 2x2 DID estimates for under-five mortality.
]), 
kind: "quarto-float-fig", 
supplement: "Figure", 
)


]
],
)
]
)
= Migration outcome
<migration-outcome>
The PAP excluded migration from the control vector because it may be affected by both PA creation and local living standards. Conditioning on it could therefore block part of the treatment pathway or induce collider bias. Following the tracked revisions to the earlier manuscript, we analyse migration as an outcome. The indicator is derived from reported duration of residence and measures whether respondents moved to their current place of residence, not an annual migration flow. The 2011, 2013 and 2016 MIS waves do not contain usable residence-duration responses, so the analysis uses 1997, 2008, 2018 and 2021.

The 2008-2021 DID estimate is +0.020 (SE 0.041), approximately two percentage points, and is not statistically distinguishable from zero. The 1997-2008 placebo is -0.144 (SE 0.092). Male respondents are less likely to report migration than women, while completed higher education is strongly positively associated with migration; these conditional associations are not treatment effects.

#figure([
#box(image("figures/fig-migrant-2x2.png", width: 85.0%))
], caption: figure.caption(
position: bottom, 
[
Matched 2x2 DID estimates for having migrated to the current place of residence. Points are interaction coefficients and bars are 95% survey-cluster-by-wave confidence intervals.
]), 
kind: "quarto-float-fig", 
supplement: "Figure", 
)
<fig-sm-migration>


= Other sensitivity analyses
<other-sensitivity-analyses>
The analysis archive additionally reports alternative treatment radii and legal dates, governance interactions, pseudo-panel specifications, and Rosenbaum sensitivity calculations. These analyses are supplementary because they depart from the registered endpoint design or identify a different estimand. In particular, Rosenbaum bounds assess sensitivity of matched cross-sectional contrasts to hidden assignment bias; they neither establish parallel trends nor repair time-varying unobserved confounding.

= External relevance
<external-relevance>
Madagascar combines globally exceptional biodiversity, high rural poverty, rapid conservation expansion, and limited administrative capacity. The protocol describes it as a continent in miniature: ecological and institutional variation is unusually large within one national legal and survey environment. This makes the case informative for other conservation frontiers in the Congo Basin, Amazonia, and South Asia, where territorial restrictions, weak implementation capacity, and livelihood dependence on land also interact. Generalisation is analytical rather than statistical: the national setting helps reveal how a common formal policy can become heterogeneous local treatment, while avoiding the legal and measurement heterogeneity of a pooled cross-country design.

= Reproducibility note
<reproducibility-note>
All headline values in the manuscript and this supplement are read from files regenerated by the analysis documents. During the audit, stale manuscript values were detected because they disagreed with a clean rebuild of the derived wealth data. The submitted results use the rebuilt files; the earlier values are not mixed with the current analysis.

#bibliography(("references.bib"))

