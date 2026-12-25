# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](http://keepachangelog.com/en/1.0.0/)
and this project adheres to [PVP Versioning](https://pvp.haskell.org/).

## [0.2.12.0] - Unreleased

- Require servant 0.21, servant-swagger 1.2.4 and servant-auth 0.4.11.0.
- Support GHC 9.12 and 9.14, and drop GHC 9.0 and older. [#1810](https://github.com/haskell-servant/servant/pull/1810) [#1778](https://github.com/haskell-servant/servant/pull/1778)
- Raise the lower bounds of dependencies. [#1876](https://github.com/haskell-servant/servant/pull/1876)

## [0.2.11.0] - 2024-08-28

- Compatibility with newer dependencies and GHCs.

## [0.2.10.1] - 2020-10-06

### Changed

- Support GHC 8.10 @domenkozar
- Fix build with swagger 2.5.x @domenkozar

## [0.2.10.0] - 2018-06-18

### Added

- Support for GHC 8.4 by @phadej
- Changelog by @domenkozar
- #93: Add Cookie in SwaggerSpec API by @domenkozar
- #42: Add dummy AllHasSecurity Cookie instance by @sordina
