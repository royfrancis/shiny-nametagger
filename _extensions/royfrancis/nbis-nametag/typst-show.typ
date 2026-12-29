#show: doc => sheet(

  $if(info)$
    info: (
    $for(info)$
    (
      line1: $if(it.line1)$[#[];$it.line1$]$else$none$endif$,
      line2: $if(it.line2)$[#[];$it.line2$]$else$none$endif$,
      line3: $if(it.line3)$[#[];$it.line3$]$else$none$endif$,
      line4: $if(it.line4)$[#[];$it.line4$]$else$none$endif$,
      line5: $if(it.line5)$[#[];$it.line5$]$else$none$endif$,
      icon: $if(it.icon)$ $it.icon$ $else$none$endif$,
      logo-left: $if(it.logo-left)$ $it.logo-left$ $else$auto$endif$,
      logo-right: $if(it.logo-right)$ $it.logo-right$ $else$auto$endif$,
      bg-image: $if(it.bg-image)$ $it.bg-image$ $else$auto$endif$,
      text-color: $if(it.text-color)$ $it.text-color$ $else$auto$endif$,
    )$sep$,
    $endfor$,
    ),
  $endif$

  $if(title)$
    title: [#[];$title$],
  $endif$

  $if(lang)$
    lang: "$lang$",
  $endif$

  $if(region)$
    region: "$region$",
  $endif$

  $if(logo-left)$
    logo-left: $logo-left$,
  $endif$

  $if(logo-right)$
    logo-right: $logo-right$,
  $endif$

  $if(logo-left-height)$
    logo-left-height: $logo-left-height$,
  $endif$

  $if(logo-right-height)$
    logo-right-height: $logo-right-height$,
  $endif$

  $if(font)$
    font: $font$,
  $endif$

  $if(font-size)$
    font-size: $font-size$,
  $endif$

  $if(leading)$
    leading: $leading$,
  $endif$

  $if(paper-height)$
    paper-height: $paper-height$,
  $endif$

  $if(paper-width)$
    paper-width: $paper-width$,
  $endif$

  $if(nametag-height)$
    nametag-height: $nametag-height$,
  $endif$

  $if(nametag-width)$
    nametag-width: $nametag-width$,
  $endif$

  $if(bg-image)$
    bg-image: $bg-image$,
  $endif$

  $if(trim-color)$
    trim-color: $trim-color$,
  $endif$

  $if(text-color)$
    text-color: $text-color$,
  $endif$

  $if(text-pos-x)$
    text-pos-x: $text-pos-x$,
  $endif$

  $if(text-pos-y)$
    text-pos-y: $text-pos-y$,
  $endif$

  $if(inset)$
    inset: $inset$,
  $endif$

  $if(icon-size)$
    icon-size: $icon-size$,
  $endif$

  $if(fold)$
    fold: $fold$,
  $endif$
)
