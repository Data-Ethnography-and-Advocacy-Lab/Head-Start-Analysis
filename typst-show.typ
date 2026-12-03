#show: body => report(
  title: [$title$],
  date: [$date$],
  subtitle: [$subtitle$],
  thanks: [$thanks$],
  $if(code-repo)$
    code-repo: link("$code-repo$")[$code-repo$]
  $endif$,
  body,
  $if(author)$
    authors: (
      $for(author)$
      "$author$",
      $endfor$
    ),
  $endif$
)