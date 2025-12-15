The OFLAT application.

## Setup (so you don't keep reinstalling packages)

Use the repo-local `opam` switch from the repo root (recommended):

```bash
cd ..
opam switch create . 4.14.1
eval "$(opam env)"
opam install --deps-only . -y
```

Then build/run:

```bash
cd my-oflat
eval "$(opam env)"
make run
```
