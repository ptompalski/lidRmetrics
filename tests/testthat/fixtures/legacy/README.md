# lidRmetrics 0.1.5 compatibility reference

`R/` is the complete, verbatim R source tree at commit
`aa9f66f957f99b4e938ff874e52936d79e6f3452`. Original authorship and GPL-3
terms apply. From a repository checkout, reproduce these files by extracting
the output of `git -c core.autocrlf=false archive aa9f66f957f99b4e938ff874e52936d79e6f3452 R` here.
Keep the fixture pinned even when the working package changes.

`helper-reference.R` evaluates the sources in a separate environment and
resolves legacy private package calls there. It supplies the public lidR and
standard R bindings that the legacy examples get through the search path.
The reference and candidate use the same installed dependencies. This isolates
changes to lidRmetrics. A dependency or R upgrade can still affect both results.
Hand-calculated tests anchor selected behaviours independently.
