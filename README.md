<img align="left" src="hd/images/arbre_start.png" height="90" alt="GeneWeb">

# GeneWeb

## Open source genealogy software with a web interface written in OCaml
[![Build](https://github.com/geneweb/geneweb/actions/workflows/ci.yml/badge.svg)](https://github.com/geneweb/geneweb/actions/workflows/ci.yml)
[![Release](https://img.shields.io/github/v/release/geneweb/geneweb?label=latest)](https://github.com/geneweb/geneweb/releases/latest)
[![License](https://img.shields.io/badge/license-GPL--2.0-blue.svg)](LICENSE)

---

> [!IMPORTANT]
> **GeneWeb 7.1 writes a new database format, shared with Geneanet.**
> A base built by GeneWeb 7.0 or a 7.1 beta is still displayed, but it is
> read-only: the edit forms are refused until the base is rebuilt. Keep a
> copy of the base, export it with the `gwu` of the new version, then
> rebuild it with its `gwc`, which also writes the index of its
> dictionaries (`base.inx` and `base.dat`). A rebuilt base cannot be read
> by an older version. See [CHANGES.md](CHANGES.md) for details.

> [!WARNING]
> **Is your GeneWeb server open to the Internet? Update it.** All the
> versions published before 7.1.0-beta3 are affected, also the ones you
> downloaded long ago: a visitor can read some text files of the server and,
> behind a reverse proxy, take over the session of a wizard.
> The versions built from `master` before 23 December 2026 also gave the
> dates of private persons (since 10 May) and the password files (since
> 6 September): in this last case, change the passwords after the update.
> The fixes are in `master` and will be in 7.1.0-beta3. A GeneWeb used only
> at home is not concerned. See [CHANGES.md](CHANGES.md#security).

---

## Why GeneWeb?

Created by [Daniel de Rauglaudre](https://github.com/roglo) in 1998, GeneWeb is the engine behind some of the largest genealogical databases
in the world:

- **[Roglo](https://roglo.eu)** — Over **11 million individuals**, maintained
  collaboratively by nearly **300 contributors**
- **[Geneanet](https://www.geneanet.org)** — Used GeneWeb as its core engine
  for two decades

What sets GeneWeb apart:

| Feature | Description |
|---------|-------------|
| **Proven at scale** | Handles databases with millions of individuals |
| **Battle-tested** | Years of development, real-world refinement |
| **Advanced relationships** | Find connections across billions of possible paths |
| **Your data, your control** | Run locally on your computer or deploy as a web server |
| **Privacy built-in** | Granular access controls protect living persons’ information |
| **Standard formats** | Full GEDCOM import and export for interoperability |

---

## Getting started

**Want to try first?** Run GeneWeb directly in your browser with
[Google Colab](https://github.com/geneweb/geneweb/blob/master/geneweb_colab.ipynb)
— no installation required.

> [!WARNING]
> **Export backups of your databases in `.gw` format before installing a new version!**

<details>
<summary><strong>Building from source</strong></summary>

You need [OCaml](https://ocaml.org) 4.14.4+ and
[opam](https://opam.ocaml.org).

```sh
# Install dependencies and build
opam install . --deps-only
make distrib
```

</details>

### Download

**[Download the latest release](https://github.com/geneweb/geneweb/releases/latest)**
for Linux, macOS, or Windows.

With Docker, copy the example [docker-compose.yml](docker/docker-compose.yml).

### First steps

1. **Extract** the downloaded archive to a folder of your choice
2. **Launch** the application:
   - Linux: run `./gwd.sh` in a terminal
   - macOS: double-click `geneweb.command`
   - Windows: double-click `START.htm`
3. **Open** your browser at [http://localhost:2317](http://localhost:2317)

You're ready for your genealogical journey.

<details>
<summary><strong>macOS security note</strong></summary>

macOS may block applications from unidentified developers. To authorize GeneWeb:

1. Right-click on `gwd` and `gwsetup` in the `gw` folder
2. Select "Open" from the context menu
3. Click "Open" in the security dialog

This only needs to be done once. After that, `geneweb.command` will work
normally.

</details>

<details>
<summary><strong>Running on port 80</strong></summary>

On Unix systems, ports below 1024 require elevated privileges.

**Linux** — use capabilities:
```sh
sudo setcap 'cap_net_bind_service=+ep' gwd
./gwd -p 80
```

**macOS** — use `launchd` to redirect port 80 to 2317.

</details>

---

## Hosting GeneWeb on a server

Run `gwd` behind an HTTPS reverse proxy, with the bases and any media in
persistent storage. Keep the `gwsetup` administration interface accessible
only to the operator. For a private tree, restrict who can reach `gwd` and
check what visitors can see before sharing the address.

For a hosted example, the [GeneWeb guide for Weeny Cloud](https://weeny.cloud/recipes/geneweb)
shows how to deploy on an x86-64 Linux server, import a GEDCOM, invite readers
to a private HTTPS address, and back up the bases.

## Documentation

- **[User documentation](https://geneweb.tuxfamily.org/wiki/GeneWeb)** —
  Getting started guides, tutorials, and reference
- **[API reference](https://a2line.github.io/geneweb/)** —
  Generated documentation for developers
- **[Architecture overview](https://geneweb.github.io/)** —
  Technical introduction (by [OCamlPro](https://ocamlpro.com/))

---

## Community

- **Forum**: [Geneanet GeneWeb forum](https://www.geneanet.org/forum/GeneWeb-85)
  (French and English)
- **Mailing list**: [geneweb@framalistes.org](https://framalistes.org/sympa/subscribe/geneweb)
- **IRC**: [#geneweb on Libera.Chat](irc://irc.libera.chat/geneweb)

Found a bug or have a feature request?
[Open an issue](https://github.com/geneweb/geneweb/issues) on GitHub.
For a security flaw, see [SECURITY.md](SECURITY.md) instead.

---

## Contributing

We welcome contributions from developers and translators.
See [CONTRIBUTING.md](CONTRIBUTING.md) for guidelines.

---

## License

GeneWeb is free software distributed under the
[GNU General Public License v2](LICENSE).

Copyright © 1998–2011 [INRIA](https://github.com/inria/).

---

<h3 align="center">Preserving family history, one generation at a time.</h3>