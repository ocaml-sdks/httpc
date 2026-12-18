# httpun and h2, in navette-wire

httpc uses its own copies of [httpun](https://github.com/anmonteiro/httpun)
and [h2](https://github.com/anmonteiro/ocaml-h2), with the fixes and
additions it needs, and httpd, the server to come, will use them too.
These are proposed upstream, but neither project has released them; until
they do, the `navette-wire` package ships them.

They come from the forks [ocaml-sdks/httpun](https://github.com/ocaml-sdks/httpun)
and [ocaml-sdks/ocaml-h2](https://github.com/ocaml-sdks/ocaml-h2), at the
commits in `HTTPUN_VERSION` and `OCAML_H2_VERSION`. Only the libraries are
copied (httpun's `lib` and `types`, h2's `lib` and `hpack/src`) with their
licences, under other names: the libraries `navette-wire.httpun`,
`navette-wire.httpun-types`, `navette-wire.h2` and `navette-wire.hpack`,
whose main modules are `Navette_httpun`, `Navette_httpun_types`,
`Navette_h2` and `Navette_hpack`. A program can then link httpc together with the
released httpun and h2. httpc's code reaches them through `navette-wire`,
whose module `Navette_wire`, in `wire/`, names them `Httpun`, `H2` and
`Hpack` again, next to the signature of the drivers' runners. The package
is for httpc and httpd only, and changes as the forks do.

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

`vendor/EIO_SSL_VERSION` records the development commit of `eio-ssl`
required by `navette-eio-ssl` (see the root `README.md`).
