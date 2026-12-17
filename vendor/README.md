# httpun and h2, carried by httpc

httpc uses its own copies of [httpun](https://github.com/anmonteiro/httpun)
and [h2](https://github.com/anmonteiro/ocaml-h2), with the fixes and
additions it needs. These are proposed upstream, but neither project has
released them; until they do, httpc ships them.

They come from the forks [ocaml-sdks/httpun](https://github.com/ocaml-sdks/httpun)
and [ocaml-sdks/ocaml-h2](https://github.com/ocaml-sdks/ocaml-h2), at the
commits in `HTTPUN_VERSION` and `OCAML_H2_VERSION`. Only the libraries are
copied (httpun's `lib` and `types`, h2's `lib` and `hpack/src`) with their
licences, under other names: the libraries `httpc_httpun`,
`httpc_httpun_types`, `httpc_h2` and `httpc_hpack`, private to the httpc
package, whose main modules are `Httpc_httpun`, `Httpc_h2` and
`Httpc_hpack`. A program can then link httpc together with the released
httpun and h2. httpc's code reaches them through `httpc_vendored`, which
names them `Httpun`, `H2` and `Hpack` again.

The copies are not edited here. A change goes to the fork, on a branch
for upstream and in the integration branch that httpc uses; then the new
commit goes into the `*_VERSION` file, and `update.sh` copies again:

```sh
vendor/update.sh ../httpun ../ocaml-h2
```

Its arguments are clones of the forks that have those commits. CI checks
that the copies are what `update.sh` makes. To try a working tree of h2
without a commit, as `bench/run_h2.sh` does, `vendor/update.sh --h2-tree
DIR` copies it, and `git checkout vendor` undoes it.
