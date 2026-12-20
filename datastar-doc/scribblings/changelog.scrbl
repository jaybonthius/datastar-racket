#lang scribble/doc

@(require (for-label datastar
                     web-server-compress)
          "datastar.rkt")

@title[#:tag "changelog"]{Changelog}

@section[#:tag "changelog-0.5"]{Version 0.5}

Targets Datastar v1.0.5.

@itemlist[
  @item{Added @racket[query] for the @tt{@"@"query} action.}
  @item{Added @racket[#:view-transition-selector] to @racket[response/datastar-elements] and @racket[response/datastar-elements/xexprs].}
  @item{Added @racket[data-nonce] for Datastar's CSP mode.}
  @item{Added @racket[datastar-rocket-cdn-url] and @racket[datastar-rocket-cdn-map-url].}
]

@section[#:tag "changelog-0.4"]{Version 0.4}

Targets Datastar v1.0.2.

@itemlist[
  @item{Added @racket[#:view-transition-selector] to @racket[patch-elements] and @racket[patch-elements/xexprs].}
]

@section[#:tag "changelog-0.3"]{Version 0.3}

Targets Datastar v1.0.0.

@itemlist[
  @item{@bold{Breaking:} replaced @tt{datastar-response} with @racket[datastar-sse]. SSE helpers now take an @racket[sse?] as their first argument and send events directly instead of returning strings.}
  @item{@bold{Breaking:} boolean keywords now end in @tt{?} (for example, @racket[#:use-view-transitions?]), and modes and namespaces are symbols.}
  @item{Split into the @tt{datastar-lib}, @tt{datastar-doc}, and @tt{datastar-test} packages, with @racketmodname[datastar/http], @racketmodname[datastar/sugar], and @racketmodname[datastar/testing] modules.}
  @item{Added attribute and action helpers, one-shot responses, testing utilities, and compression through @racketmodname[web-server-compress].}
]

@section[#:tag "changelog-0.2"]{Version 0.2}

Targets Datastar v1.0.0-RC.7.

@itemlist[
  @item{Added @racket[#:namespace] to @racket[patch-elements].}
]

@section[#:tag "changelog-0.1"]{Version 0.1}

Targets Datastar v1.0.0-RC.4.

@itemlist[
  @item{Initial release with @racket[read-signals], @tt{datastar-response}, and SSE event helpers.}
]
