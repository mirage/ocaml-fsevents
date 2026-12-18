### 0.4.0 (2026-08-13)

- Remove `base-bytes` dependency (@Leonidas-from-XIV, #1)
- Update GitHUb actions scripts (@samoht, #4)
- Update to `cmdliner.1.1.0` (@samoht, #5)
- Apply `ocamlformat.0.27.0` (@MisterDA, @samoht, #3)
- Fix the compilation of fsevents-lwt (@panglesd, #13)
- Fix tests on MacOS by handling xattrs (@avsm, #11)

### 0.3.0 (2021-04-26)

* library renamed to `fsevents` from `osx-fsevents`
  with a new upstream at https://github.com/mirage (@avsm @samoht)
* switch to dune (@samoht)
* use dune-project opam file generation (@avsm).
* support building on non-macOS by just installing a
  stub library (@avsm)
* switch from Travis CI to GitHub Actions and ocaml-ci (@avsm)

### 0.2.0 (2016-08-15):

* Add `Fsevents.release` and `Fsevents_lwt.release`

### 0.1.2 (2016-08-08):

* Install .cmx files for OCaml 4.03.0+

### 0.1.1 (2016-08-08):

* Update for ctypes >= 0.6.0

### 0.1.0 (2016-05-31):

* Initial public release
