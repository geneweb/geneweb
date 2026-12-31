<!-- Text of the GitHub release, to rewrite for each one. release.yml replaces
@VERSION@, @TAG@ and @URL@ (the download address of the files). -->
GeneWeb is free genealogy software: your family tree as a web site, on your own computer or on a server. Written in OCaml, a language known for its reliability, and developed since 1998, it is the engine of [Roglo](https://roglo.eu): more than 11 million persons, edited by some 300 contributors, on GeneWeb 7 since October.

**This beta is the version to install today, for everyone.** It is the last one before the release candidate: please [report](https://github.com/geneweb/geneweb/issues) what does not work.

> [!WARNING]
> **Is your GeneWeb open to the Internet? Update it now.** In all the former versions, a visitor could take over the session of a wizard or read files of the server. If yours was built from `master` between 6 September and 23 December 2026, also change the passwords and delete `cnt/gwd_secret_salt.txt`. **At home too, replace your former version**: while its `gwsetup` is running, a page of any web site can act on your computer, and a malicious one can reach a base without password. [Details](https://github.com/geneweb/geneweb/blob/@TAG@/CHANGES.md#security)

## Download

| | Installer | Archive |
|---|---|---|
| **Windows** (64-bit) | [setup.exe](@URL@/geneweb-@VERSION@-windows-setup.exe) | [zip](@URL@/geneweb-@VERSION@-windows.zip) |
| **macOS**, Apple Silicon | [dmg](@URL@/geneweb-@VERSION@-macos-arm64.dmg) | [zip](@URL@/geneweb-@VERSION@-macos-arm64.zip) |
| **macOS**, Intel | [dmg](@URL@/geneweb-@VERSION@-macos-intel.dmg) | [zip](@URL@/geneweb-@VERSION@-macos-intel.zip) |
| **Linux** (x86-64, glibc 2.35 or later) | | [zip](@URL@/geneweb-@VERSION@-linux.zip) |
| **Docker** (x86-64, arm64) | | [image](https://github.com/a2line/geneweb/pkgs/container/geneweb), [example of docker-compose.yml](https://github.com/geneweb/geneweb/blob/@TAG@/docker/docker-compose.yml) |

- The files are not signed, so Windows and macOS warn at the first start. On Windows, choose "More info", then "Run anyway". On macOS, `GeneWeb_install.command` in the DMG installs GeneWeb without this warning.
- On Linux, extract the archive and run `./gwd.sh`: your genealogy is at `http://localhost:2317`. To create or import it, run `./gwsetup.sh`.
- The archives need the GMP library on Linux (`sudo apt-get install libgmp10`) and on macOS (`brew install gmp`).
- With Docker, copy the example of `docker-compose.yml` and follow the steps at its top: it downloads the image by itself. Without Compose: `docker pull ghcr.io/a2line/geneweb:@VERSION@`.

## New to GeneWeb?

1. Download the installer for your computer in the table above, and open it. The one for Windows weighs 30 MB, and still works on Windows 7.
2. GeneWeb opens in your web browser, as a web site does, but it is on your computer. Its companion `gwsetup` creates an empty base, as GeneWeb calls a genealogy, or imports the GEDCOM file that your present software can export.
3. Click on a name, and go from one person to the next.

There is no account to create and no subscription, it works without the Internet, and your data stay in your own files. The tablet or the other computers of your home can open your tree too, and change it as long as you set no password. In almost thirty years, GeneWeb has gathered a great many pages and settings: do not let them impress you, none of the settings is needed to begin. The [documentation](https://geneweb.tuxfamily.org/wiki/GeneWeb) and the [other users](https://github.com/geneweb/geneweb#community) will help you with the rest.

## You already use GeneWeb? Before you update

The format of the bases changes: an old base must be rebuilt, otherwise it is read-only (7.x) or refused (6.x and before).

> [!CAUTION]
> **macOS, if you already have `GeneWeb.app`: do not drag the new one over it.** The former versions keep your bases inside the application, and this one time they would be lost with it. Double-click `GeneWeb_install.command` in the DMG: it first copies them to `~/.local/share/geneweb/bases`, or next to it if this folder is already in use. A folder chosen with `BASES_DIR` in `~/.geneweb/config` does not change. The next updates will not touch your bases.

1. With your **present** version, export each base to a `.gw` file and keep it: it is also your backup, in plain text.
2. Install this version.
3. In `gwsetup`, create the base again from the `.gw` file.
4. To search in the notes of the persons, families and events, run `cache_files -notes <base>`, or the `cache_files` page of `gwsetup` with the box `-notes`. Do it again each time you rebuild the base.

The images and the `.gwf` file of a base are not in its `.gw` file: copy them too if the folder of the bases changes. An older version cannot read a rebuilt base.

> [!IMPORTANT]
> **Windows: the folder of the bases has changed.** It is now `geneweb\bases` in your Documents. Your bases are not lost: they are still in the `bases` folder of your former version, next to `gw`. Do not delete it before you have exported them.

> [!IMPORTANT]
> **macOS and Linux, with the archive: the folder of the bases has changed.** `gwd.sh`, `gwsetup.sh` and `geneweb.sh` (`.command` on macOS) now use `~/.local/share/geneweb/bases`. Your bases are not lost: they are still in the `bases` folder of your former version. Stop `gwd` and `gwsetup`, then copy them, nothing is overwritten:
>
> ```sh
> mkdir -p ~/.local/share/geneweb/bases
> rsync -av --ignore-existing /old/distribution/bases/ ~/.local/share/geneweb/bases/
> ```
>
> To keep the former folder, start with `-bd`: `./gwd.sh -bd /old/distribution/bases`, and the same for `gwsetup.sh`.

## What is new since 7.1.0-beta2

A whole year of work, about 600 pull requests. The most visible changes:

### Reading a genealogy

- **A renewed look** on every page, with a dark theme. Better contrasts and an easier use with the keyboard help the readers with poor sight.
- **Person page**: the time line tells a life in sentences, with the age of the person at each event and the events they witnessed. PDF, Word and OpenDocument files are listed with the images.
- **Trees**: cleaner drawings, adopted children, and the coat of arms when there is no portrait. The **fanchart** shows up to ten generations, the spouses and children of the central person, and prints from A4 to A0.
- **Search**: compound surnames are found by any part ("Vivier" finds "de Lagoutte du Vivier"), whatever the accents and apostrophes. A new search reads all the notes, and a new page explores the persons and surnames by place.
- **Notes**: images in the text, parts kept for the friends or the wizards (the readers and the editors who have a password), galleries of several images.
- **Your language**: the lists follow its alphabetical order. The German translation is nearly complete, and the Spanish one has more than doubled.

### Studying it

This is where GeneWeb goes further than most genealogy programs, for a family as for millions of persons:

- **Relationships**: GeneWeb finds the many paths between two persons, not only the shortest one, and draws them as a graph. It now names them all, with the coefficient of relationship and an estimate of the DNA shared.
- **Implexes and consanguinity**: a new page shows which ancestors come back in an ancestry, by how many lines, and how complete it is at each generation. The consanguinity of a whole base is computed 5 to 20 times faster.
- **Cousins** of every degree, now browsed without waiting for each page, and a matrix of the relationships of a whole group.
- **Statistics**: a new page with some twenty charts of the base: ages at marriage and at death, months of the births, most frequent names, trades and places.
- **Dates as in the records**: Gregorian, Julian, French republican and Hebrew calendars, dates "about", "before" or "between". Even incomplete, they are now compared and used for the ages.

### Entering data

- **Forms**: events, witnesses, children and titles are added, moved and removed without reloading the page, with many keyboard shortcuts. A person of the base is chosen from a list, by name and year.
- **Nothing typed is lost** when somebody else has changed the same person: "the base has changed" now shows both versions to compare.
- **Quick edit**: a magic wand corrects a name, a place or a source in the person page itself.
- **Places**: the subplace (parish, hamlet, street) has its own field, and the communes of France, former ones included, can be suggested and checked for the year of the event.
- **Events**: private and civil baptism, civil marriage, adoption, exhumation, urn deposit, scattering of ashes. A witness may carry a note, as on Geneanet, and godparents are now witnesses of the baptism.
- **Images** are dropped on the page or pasted, several at once; families, events and titles are reordered with the mouse.

### Checking a base

- **Anomalies** (a mother too young, a marriage before the birth…) are gathered in a report, where a wizard marks those that are not errors.
- **Dictionaries** of names, places, occupations and sources are corrected in place, compared with Wikidata and French sources; similar spellings are grouped, and places corrected in bulk.
- **Lists to clean up**: unknown persons, isolated persons, relatives whose death is not recorded, typing errors in the names and places.

### Under the hood

- **Its own web server**, small and fast: `gwd` needs no Apache or nginx, no PHP and no database server, on an old laptop as for the 11 million persons of Roglo. A reverse proxy is only of use to add HTTPS. It owes much to the work of Pierre Villemot, of OCamlPro: on Linux and other Unix systems, several processes answer in parallel, and can share a base kept in memory.
- **Built to last.** The security of the server was reviewed in December, with some forty corrections. Automatic tests now cover the pages, the notes, the images and the exports. The new tool `gwroundtrip` checks that a base exported then rebuilt has lost nothing.
- **Your data come first.** Rebuilding a base no longer risks erasing its images and notes when its `.gw` file has an error, and a form sent twice is saved once.
- **Open formats.** A `.gw` file is a text that any editor can read. GEDCOM keeps more: adoptions and foster parents, notes of the witnesses, texts of the sources, dates before Christ, letters of Central Europe.
- **Large bases** answer much faster in the dictionaries, the lists and the searches, which read an index instead of every person.
- **gwsetup** is redesigned, shows the progress of its operations and can stop them. Its tools also run in a terminal, for your scripts.
- **Installers** for Windows and macOS. On Windows, the bases are now in your Documents folder, which an update does not touch. On macOS, `GeneWeb.app` now keeps them in `~/.local/share/geneweb/bases`, no longer inside the application.

## Settings to get the most of it

GeneWeb adapts to very different bases through some 180 settings, all optional. They are in the `.gwf` file of your base (`mybase.gwf`, in the folder of the bases): open it with a text editor, add or change the lines you want, and reload the page. There is nothing to restart, and a line removed gives back the default.

> [!NOTE]
> **Do your trees stop too soon?** The pages now show 7 generations of ancestors and 5 of descendants at most, unless the file says more: `max_anc_level=12`, `max_desc_level=10`, and `max_anc_tree`, `max_desc_tree` for the trees.

The new ones most worth trying:

| To | Write |
|---|---|
| suggest and check the communes of France in the forms | `datalist_communes_fr=1` |
| see the occupations when two persons have the same name | `occu_in_homonyms=yes` |
| reduce the large images by themselves before sending them | `auto_size_adjust=on` |
| show the images and documents of a person as a grid | `show_documents=yes` |
| write in full only once a place repeated on the person page | `reduce_place=yes` |
| browse the regions and departments of France in the page of the places | `show_french_place_subdivisions=yes` |
| remove the underline of the links | `underline_hyperlink=no` |
| show a dead person to everybody one month after the death | `private_months_death=1` |

<details>
<summary><b>All the other new settings</b></summary>

| To | Write |
|---|---|
| **Entering data** | |
| write the communes of France in your own way | `communes_fr_format=commune, department, region, France` |
| leave out the department when the name of the commune is unique | `communes_fr_short=1` |
| give the children the first surnames of both parents (Spanish usage) | `child_surname=father_mother` |
| record as alive a person without death up to 90 years old, instead of 80 | `max_living_age=90` |
| accept documents up to 20 MB only, instead of 100 | `max_documents_size=20000000` |
| **Display** | |
| follow the alphabet of another language | `collation=sv` |
| offer the pages in some languages only | `languages=fr,en` |
| see the number that tells namesakes apart in the results of a search | `show_occ=yes` |
| change the width of the images in the grid | `documents_width=180` |
| hide the number of connected users | `hide_connections=yes` |
| choose the marks of the events in the lists by place | `evt_symbol_birth=*`, and `_baptism`, `_marriage`, `_death`, `_burial` |
| show more rows per page | `places_page_size=200`, `terms_page_size=200` |
| find more notes in a search, instead of 500 | `notes_search_max_results=1000` |
| detail more junctions in the page of the implexes, instead of 500 | `max_junctions=1000` |
| **Statistics and checks** | |
| start the charts in 1500 | `stats_year_min=1500` |
| add your own line to the chart of the growth | `weekly_stats_info=About 50 persons a week` |
| report the anomalies of the persons changed in the last year, instead of 6 months | `anomalies_recent_months=12` |
| choose the anomalies shown apart | `anomalies_hidden=UndefinedSex,DistantChildren` |
| **Wizards and server** | |
| keep the bulk corrections of places for some wizards | `bulk_corrections=anna,peter` |
| confirm a change of a dictionary beyond 50 records, instead of 150 | `book_bulk_confirm=50` |
| tell how to contact you when the base cannot be opened | `contact_url=mailto:me@example.org` |
| record the load of the server each hour | `stats_period=60` |
| log in by OpenID Connect (not on Windows) | `oidc_provider_url=…` and the other `oidc_*` |

</details>

The [model file](https://github.com/geneweb/geneweb/blob/@TAG@/etc/a.gwf) explains the settings one by one, and [CHANGES.md](https://github.com/geneweb/geneweb/blob/@TAG@/CHANGES.md#base-variables) lists the ones added, changed or removed.

## For the administrators of a server

- Behind a reverse proxy on another machine or container, start `gwd` with `--trusted-proxy <address>`: otherwise ten failed logins block everybody for 15 minutes.
- A base without wizard password, opened under a domain name, now needs a password or `--allowed-host <name>`.
- `--allowed-address` and the `.xcl` file take addresses, no longer host names.
- The name of a base may only hold unaccented letters, digits and `-`.
- In CGI mode, the directory `cnt` must be writable by the web server.
- Your own templates and scripts must be updated: Bootstrap 5 replaces Bootstrap 4, and the pages no longer load jQuery.
- New: login by OpenID Connect (not on Windows), statistics of the server, and `gwd --help` for all the options.

Everything else is in [CHANGES.md](https://github.com/geneweb/geneweb/blob/@TAG@/CHANGES.md), by subject.

## GeneWeb needs you

Two volunteers did most of the work of this version. For GeneWeb to live another thirty years, it needs more hands, and there is something for everyone:

- **Translate.** Only French, German, English and Spanish are nearly complete. Italian, Corsican and Portuguese are half done; Swedish, Norwegian, Dutch, Russian, Turkish, Polish and Finnish between a third and a half; most of the others a quarter. It asks for no programming: all the texts are in [one file](https://github.com/geneweb/geneweb/blob/master/hd/lang/lexicon.txt), one line per language. If you do not use git, send your lines in an [issue](https://github.com/geneweb/geneweb/issues).
- **Try this beta** with your own base, and tell us what is wrong, or only unclear.
- **Program**, in OCaml for the server, in HTML, CSS and JavaScript for the pages: the [open issues](https://github.com/geneweb/geneweb/issues) are waiting for you.
- **Write** documentation, answer the beginners, and tell others that GeneWeb exists.

Thanks to all those who took part this year: Henri Gouraud, Pierre Villemot (OCamlPro), Callixte de Vulpillières, Michel Normand, Falko Trojahn, vcarulla, colyas, deloit75, Theo McCabe, SAY-5, SiddharthSanch, and the users who report what does not work.
