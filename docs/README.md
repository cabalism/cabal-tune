## Cabal Tune Docs

### Watching

```
$ quarto preview docs
Preparing to preview

Watching files for changes
Browse at http://localhost:3054/
```

### Building

```
$ quarto render docs
[ 1/14] area.qmd
...
[14/14] settings.qmd

Output created: _site/index.html
```

`docs/_site` is ignored on `main`, so it survives a change of branch.

`cabal.xml` is the Cabal syntax definition from KDE's syntax-highlighting,
by Jonathan Poelen under the MIT licence, as shipped in `skylighting-core`
0.15. Quarto's own pandoc predates it. It names `cabal.project` among its
file types, so fences of project files and of `.cabal` files are both
`cabal`.

### Deploying

```
$ git checkout main
... (make changes and commit on main)
$ quarto render docs
$ git checkout site
$ cp -a docs/_site/. .
... (commit changes brought over from main via copy from _site)
$ git push
```
