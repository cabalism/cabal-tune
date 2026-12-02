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
