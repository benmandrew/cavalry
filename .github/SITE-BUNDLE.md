# Site bundle

[benmandrew.com](https://benmandrew.com) embeds two things from this repository:
the odoc API documentation at `/docs/cavalry/`, and the browser verifier at
`/cavalry-verifier/`. This repository's CI builds both and publishes them as a
*site bundle*, a tarball on a GitHub release. The site's CI polls for a new
bundle and copies it in, so it never builds Cavalry itself. The site depends on
everything below, so a change to the layout or the URLs needs a matching change
in the site's `scripts/projects/cavalry.sh`.

## Release and assets

All assets sit on one long-lived prerelease tagged `site-bundle`, which is never
deleted.

- `bundle-<sha>.tar.gz` is the bundle for commit `<sha>`, the full 40-character
  commit hash.
- `bundle.sha` is one line, `<sha> <sha256>`, and names the newest bundle
  together with the SHA-256 of its tarball.

The URLs are:

```
https://github.com/benmandrew/cavalry/releases/download/site-bundle/bundle.sha
https://github.com/benmandrew/cavalry/releases/download/site-bundle/bundle-<sha>.tar.gz
```

A tarball is never overwritten: each name carries its commit, and a re-run of a
commit keeps the tarball already published. The site reads the commit from
`bundle.sha` and never from `git ls-remote`, because `main` moves before its
bundle exists.

GitHub cannot replace a release asset in place, so moving the pointer deletes
`bundle.sha` and uploads the new one. A read between the two gets a 404, and the
site must treat that as "no new bundle" and keep its last snapshot.

## Tarball layout

```
docs/   the contents of _build/default/_doc/_html (dune build @doc)
site/   the verifier page, as web/stage-site.sh lays it out:
          index.html  app.js  verify-core.js  favicon.svg
          verifier.bc.js  z3-built.js  z3-built.wasm
          dist/z3-api.js  dist/highlight.js  dist/examples.js
```

`site/` is the upstream page with nothing added. The site adds its own back-link
bar and social tags, and it serves the page with the cross-origin isolation
headers that threaded Z3 needs.

## When a bundle is published

The `site-bundle` job in `.github/workflows/ci.yml` runs only on a push to
`main`, and only after every other job has passed. It packs the output of the
`web` and `docs` jobs and builds nothing itself. It uploads the tarball first,
then moves `bundle.sha` only if the commit is still the head of `main`. After
that it deletes all but the newest 5 tarballs, and it never deletes the one
`bundle.sha` names.

A failed build publishes nothing, so the site keeps serving the last good
bundle.

