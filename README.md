# fedora-repoquery

A dnf wrapper to repoquery different Fedora releases,
caching repodata separately per release.
It also supports EPEL, Centos Stream and ELN repos.

## Usage
Usage examples:

`$ fedora-repoquery rawhide firefox`

```
firefox-161.0-1.fc46.x86_64 (fedora-rawhide)
```
(note it is shorter to write `fedora-repoquery 46`).

`$ fedora-repoquery 44 --requires filesystem`

```
group(mail)
setup
```

`$ fedora-repoquery epel10 ghc`

```
ghc-9.6.6-146.el10_0.x86_64 (epel10)
```

`$ fedora-repoquery c10 bash`

```
bash-5.2.26-4.el10.x86_64 (c10s-BaseOS)
bash-5.2.26-6.el10.x86_64 (c10s-BaseOS)
bash-5.2.26-7.el10.x86_64 (c10s-BaseOS)
```

`$ fedora-repoquery eln kernel`

```
kernel-7.4.0-0.rc4.261125g4dce97c6c265.35.eln160.x86_64 (eln-BaseOS)
```

Without a release argument, the system yum repo configuration is used:

`$ fedora-repoquery pandoc-cli`

```
pandoc-cli-3.7.0.2-41.fc45.x86_64 (rawhide)
```

`$ fedora-repoquery --whatrequires pandoc`

```
openqa-devel-5^20260604git6376095-7.fc46.noarch (rawhide)
pandoc-pdf-3.7.0.2-41.fc45.x86_64 (rawhide)
python3-pypandoc-1.17-3.fc45.noarch (rawhide)
```

Use the --time (-T) option to display repo timestamps to stderr:
```
$ fedora-repoquery -T 45 fedrq
2026-11-03 19:32:59 +08 <https://mirror.freedif.org/fedora/fedora/linux/releases/45/>
2026-11-25 09:57:50 +08 <https://mirror.freedif.org/fedora/fedora/linux/updates/45/>

fedrq-1.8.0-1.fc45.noarch (f45)
fedrq-1.9.1-1.fc45.noarch (f45-updates)
```

Repo timestamp(s) are output when there are no query args
after the release version:

`$ fedora-repoquery 45`

```
2026-11-03 19:32:59 +08 <https://mirror.freedif.org/fedora/fedora/linux/releases/45/>
2026-11-28 10:08:45 +08 <https://mirror.freedif.org/fedora/fedora/linux/updates/45/>
```

One can also query multiple releases (or arch's):

`$ fedora-repoquery 44 45 python3.x86_64`

```
python3-3.14.10-1.fc44.x86_64 (f44-updates)
python3-3.14.3-2.fc44.x86_64 (f44)
python3-3.15.0-1.fc45.x86_64 (f45)
python3-3.15.2-1.fc45.x86_64 (f45-updates)
```

Since 1.0, a `--wrsrc` triple repoquery is supported:

`$ fedora-repoquery 45 --whatrequires-source mpich --latest-limit 1 | wc -l`

```
191
```
which uses the local system arch (use `--source` to limit to src packages).

There is an option to use the CloudFront cache:

`$ fedora-repoquery --cf 45 rust`

```
rust-1.100.0-1.fc45.x86_64 (f45-updates-cf)
rust-1.98.1-1.fc45.x86_64 (f45-cf)
```
which may be faster than dl.fp.o and fresher than other mirrors sometimes.

Querying of epel10 minor versions is supported:

`$ fedora-repoquery epel10.3 nix`

```
nix-2.31.6-1.el10_3.x86_64 (epel10.3)
```

## Help
`$ fedora-repoquery --version`

```
1.0.1
```

`$ fedora-repoquery --help`

```
fedora-repoquery tool for querying Fedora repos for packages.

Usage: fedora-repoquery [--version] [-4|--dnf4] [(-q|--quiet) | (-v|--verbose)]
                        [--dynamic] [-T|--time] [-K|--koji]
                        [(-m|--mirror URL) | --cf | (-d|--dl)]
                        [(-F|--all-fedora) | (-E|--all-epel) | --all-releases |
                          --all-centos] [--minor]
                        [(-s|--source) | (-A|--all-archs) |
                          [-a|--basearch ARCH]] [-t|--testing] [-D|--debug]
                        [(-z|--cache-size) | (-e|--cache-clean-empty) |
                          --list-releases | --help-dnf |
                          [--advisories ARG | --advisory-severities ARG |
                            --arch ARG | --available | --bugfix | --bzs ARG |
                            --cves ARG | --disable-modular-filtering |
                            --duplicates | --enhancement | --exactdeps |
                            --extras | (-f|--file ARG) | --installed |
                            --installed-from-repo ARG | --installonly |
                            --latest-limit ARG | --leaves | --newpackage |
                            --providers-of ARG | --recent | --recursive |
                            --security | --srpm | --unneeded | --upgrades |
                            --userinstalled | --whatconflicts ARG |
                            (--wd|--whatdepends ARG) | --whatenhances ARG |
                            (--whatobsoletes|--wo ARG) |
                            (--whatprovides|--wp ARG) | --whatrecommends ARG |
                            (--whatrequires|--wr ARG) | --whatsuggests ARG |
                            --whatsupplements ARG | --conflicts | --depends |
                            --enhances | --files | (-l|--list) | --obsoletes |
                            (-p|--provides) | --recommends | (-r|--requires) |
                            --requires-pre | --sourcerpm | --suggests |
                            --supplements | --location | (-i|--info) |
                            (--changelog|--changelogs) | --querytags |
                            (--qf|--queryformat ARG) |
                            (--whatrequires-source|--wrsrc)]
                          [[RELEASE]... [REPOQUERY_OPTS]... [PKGSPECIFIER]...]]

  where RELEASE is {fN or N (fedora), 'rawhide', epelN, epel10.x, epel9-next, cN
  (centos stream), 'eln'}, with N the release version number. Queryformat
  supports abbrevs: n,nv,nvr,nvra,envra,default,s,srpm.
  <https://github.com/juhp/fedora-repoquery#readme>

Available options:
  -h,--help                Show this help text
  --version                Show version
  -4,--dnf4                Use dnf4 instead of dnf5 (if available)
  -q,--quiet               Avoid output to stderr
  -v,--verbose             Show stderr from dnf repoquery
  --dynamic                Redirect each HTTP through mirror
  -T,--time                Show time-stamp of repos
  -K,--koji                Use Koji buildroot
  -m,--mirror URL          Fedora mirror [default:
                           https://download.fedoraproject.org/pub]
  --cf                     Use CloudFront cache
  -d,--dl                  Use dl.fp.o
  -F,--all-fedora          Query all current Fedora releases
  -E,--all-epel            Query all current EPEL releases
  --all-releases           Query all current releases
  --all-centos             Query all Centos Stream releases
  --minor                  Query active epel minor releases
  -s,--source              Query source repos
  -A,--all-archs           Query all arch repos
  -a,--basearch ARCH       Specify repo arch [default: x86_64]
  -t,--testing             Fedora updates-testing
  -D,--debug               Show some debug output
  -z,--cache-size          Show total dnf repo metadata cache disksize
  -e,--cache-clean-empty   Remove empty dnf caches
  --list-releases          List Fedora versions
  --help-dnf               Show dnf --help
```
The default arch is the system arch.

## Installation
fedora-repoquery is available in Fedora and EPEL:
<https://src.fedoraproject.org/rpms/fedora-repoquery>.

## Building from source
Use `stack install fedora-repoquery` or `cabal install fedora-repoquery`
to build the latest release.

To build from git: `stack install` or `cabal install` or `cabal-rpm install`.

Run `cabal test offline` to check release selection, repository layouts and
DNF arguments without network access. The integration suite (`cabal test test`)
requires DNF and access to the live repositories.

## Contributing
fedora-repoquery is distributed under the GPL license version 3 or later.

<https://github.com/juhp/fedora-repoquery>
