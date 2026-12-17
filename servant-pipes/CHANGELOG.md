0.16.2
------

- Require servant 0.21.
- Support GHC 9.12 and 9.14, and drop GHC 9.0 and older. [#1810](https://github.com/haskell-servant/servant/pull/1810) [#1778](https://github.com/haskell-servant/servant/pull/1778)
- Raise the lower bounds of dependencies [#1876](https://github.com/haskell-servant/servant/pull/1876), and remove unused ones.

0.16.1
------

- Compatibility with newer dependencies, and newers GHCs.

0.16
----

- Compatibility with mtl-2.3, used with GHC 9.6.

0.15.3
------

### Other changes

- Support GHC-9.0.1.
- Bump `bytestring` dependency.

0.15.2
------

0.15.1
------

- `FromSourceIO Proxy` (`ListT`) instance `fail`s in `IO`, not in `m`.
  This works around `MonadFail` proposal, and makes `servant-pipes`
  behave like `servant-conduit` and `servant-machines`.

0.15
----

- First release with support for `servant-0.15` `Stream` refactoring.
