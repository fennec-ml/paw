# Publishing a version

## Before the first one

[hunt](https://github.com/ocaml/opam-repository/pull/31533) has to be on opam, since opam runs paw's tests with it. Everybody has to see the repository, and a mistake that endangers servers needs a
way to the maintainers alone:

```sh
gh repo edit fennec-ml/paw --visibility public --accept-visibility-change-consequences
gh api --method PUT repos/fennec-ml/paw/private-vulnerability-reporting
```

The [README](../README.md) says how to install paw without opam, and links to files of this repository. From the first version on that is `opam install paw`, and the links go to
<https://ocaml.org/p/paw/latest/doc>.

## Each one

[CHANGES.md](../CHANGES.md) begins with the version, without a "v", and below it says what is new for whoever uses paw. With that on `main`, and the tests green there:

```sh
version=0.1.0
git tag --annotate $version --message $version
git push origin $version
gh release create $version --notes "$(awk '/^# / { n++; next } n == 1' CHANGES.md)"
opam publish --tag $version fennec-ml/paw
```

The last line asks for a token of GitHub the first time, shows the package, and opens the pull request. Those who read it want to hear from a person, so its text is a few sentences by hand.

What is out stays as it is, for others have the checksums. A mistake in it is corrected by the next version.
