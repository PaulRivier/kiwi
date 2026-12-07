# Kiwi

Kiwi is a minimalist content management system, using a database of
Markdown files managed by the user. Kiwi is optimized for text
contents. It aims to offer a powerful solution to handle all types of
notes you want to write for yourself or share with others, and remain
reliable and simple so that you feel comfortable with it.

Kiwi offers some nice features to render, index and browse your
content :
- powerful tags system, with tags-set and sub-tags navigation
- user-defined custom meta-data, with full indexing
- incremental metadata navigation
- full-text search with word stemming available in various languages
- automatic backlinks
- access control
- multi data sources
- an HTTP API and an MCP server for the AI agents (see
  [doc/AGENTS.md](doc/AGENTS.md))
- a dark theme embedded in the binary, its CSS and JavaScript can be
  changed (see [Development](#development))

Kiwi uses [CommonMark](<https://commonmark.org/>) flavor of Markdown
for contents, with these extensions: tables, footnotes, task lists,
strikethrough, autolinks and heading anchors. The *CommonMark* link at
the bottom of each page (`/commonmark`) shows the syntax. Raw HTML
(comments included) is not rendered: Kiwi shows it as code, so that no
page can hold a script or an element acting in the browser of its
readers. Only the scripts of the theme run (Content-Security-Policy
`script-src 'self'`).

Kiwi is beta software, use at your own risk.

# Install from released binaries (Linux)

Static binaries are provided for GNU/Linux x64 systems, you can find
them from https://github.com/PaulRivier/kiwi/releases . Follow the
deployment instructions from there, then come back to this page.

To update it later to the latest release, run `kiwi update` (or
`kiwi update --check` to only check for a new release). It needs
`bash`, `curl`, `tar` and `sha256sum`, and asks for a confirmation
before replacing the binary; the previous one is kept as `kiwi.old`.
Restart your kiwi servers afterwards.

To build Kiwi from source, see [Other install
methods](#other-install-methods) further down.



# Getting started

To get started, create an empty folder where you want to host your
future Kiwi contents. Let's pretend this folder is ~/Kiwi

    mkdir ~/Kiwi

Then run this command to init this folder 

    kiwi init ~/Kiwi

It will populate your folder with directory structure and
configuration file.

In case your folder is not empty, Kiwi will give up, only writing
*kiwi.ini.default* file to help you update your kiwi.ini file.

The theme (css, javascript, images) is embedded in the kiwi binary,
there is nothing to install.

Create your own user account and get admin privileges (this is
important, type 'admin' when prompted for your groups) :

    kiwi access ~/Kiwi/kiwi.ini --create YOUR_NAME

    # This should look like that (the password is not displayed)
    # Password:
    # Password again:
    # Groups (comma separated): admin
    # Account YOUR_NAME created. Running kiwi servers apply the change at
    # the next login or reload (admin reload button).

See [Accounts and access](#accounts-and-access) for more.

You are now ready to start Kiwi :

    kiwi serve ~/Kiwi/kiwi.ini

Open your browser to localhost:3456, and log-in with your account

Kiwi accepts command-line parameters that you can explore using the `--help` switch :

    kiwi --help
    kiwi serve --help
    (...)

`kiwi serve` accepts several config files, to run several kiwis at
once (each one on its own port). It checks them all before starting:
a missing or invalid config file, a missing content directory, or two
kiwis on the same port stop it. When a config file is invalid, a clean
*kiwi.ini.default* is written next to it to help you fix it. Once
started, a server that stops on an error (port already in use for
example) stops the others.

On error, `kiwi serve`, `kiwi init`, `kiwi access` and `kiwi reload` exit with code 1,
`kiwi update` with the code of the update script.


# Kiwi folder layout

In your kiwi folder you should have this layout.

- Kiwi
  - kiwi.ini
  - _accounts (created by `kiwi access`)
  - _pid (while `kiwi serve` runs)
  - _sessions (created at the first login)
  - content
    - my
      - Home.md
      - CommonMark.md
      - recipes
        - cake.md
        - cake__K3M9QW2TZ1.jpg

*content* is the folder that will contain all your *sources*. A
*source* is an independent module of content, with its own pages,
images and files. Kiwi can handle many *sources* in a single database,
and allow to browse their contents together.

You can have as many sources as you want. This can be really useful
for collaboration, aggregation or online publishing.

In a source, you arrange your pages, images and other files as you
like, in any subfolders: an image or a file usually goes next to the
page that links to it, so that moving or removing the folder of a page
takes its files along.

## kiwi.ini config file

This is the main configuration file and it is self documented. It is
read at startup: restart Kiwi after changing it.

`ui-lang` (english or french) only sets the language of the web
interface, see [Full-text search](#full-text-search) for the language
of the pages. Without `editor`, pages can not be opened in your local
editor from the web interface (see [Edit file with your local
editor](#edit-file-with-your-local-editor)); the editor of the browser
does not need it.

`bind` is the address Kiwi listens on. With `bind: 127.0.0.1` (the value
of a new *kiwi.ini*), only the computer running Kiwi can reach it: use it
for a personal Kiwi, or behind a reverse proxy. A name listens on all its
addresses (`localhost`: `127.0.0.1` and `::1`). Without `bind`, Kiwi
listens on all the network interfaces (IPv4). Kiwi opens its addresses
before it loads the pages: if one is in use, it stops at once.

If Kiwi is served through HTTPS (behind a reverse proxy for example),
set `secure-cookie: yes` in the `[kiwi]` section: the session cookie
will then only be sent over HTTPS connections. Keep it to `no` if you
access Kiwi with plain HTTP, or login will not work.

`max-upload-size` is the largest file that the editor of the browser can
send, in megabytes (20 by default, see [Files in the
editor](#files-in-the-editor)).

Sessions expire after one year, you then have to log in again.

The session cookie is named after the `name` and the `port` of the
kiwi (`kiwi-MyKiwi-3456`), so several kiwis can run on the same host
without mixing their sessions.

### Sources settings

Each source can have its own section in *kiwi.ini*, named after its
folder in *content* :

    [source dad-botanic]
    access: family

* **access** : default access of the pages of this source, comma
  separated groups, with their rights (`family:w`). It replaces the access of the `[metadata-default]`
  section for these pages, and a page with its own *access* header
  keeps it.
* **lang** : default language of the pages of this source, also used
  for the searches in this source, see [Full-text
  search](#full-text-search). It replaces the lang of the
  `[metadata-default]` section.
* **read-only** : `yes` or `no` (default). Kiwi writes in a source only
  when its folder is the top of a git repository (`git init` in the
  folder of the source), and commits each change there (see [Content
  versioning and backup](#content-versioning-and-backup)). With
  `read-only: yes`, or without a git repository at its top, Kiwi changes
  no file of the source: see [read-only sources](#read-only-sources).
* **new-page-auto-location** : `yes` (default) or `no`. Where a new page
  goes when its folder is not given (see [create pages in the
  browser](#create-pages-in-the-browser)): with `yes`, in the folder of
  the pages that look like it, else in `INBOX`; with `no`, in `INBOX`.

All these settings are optional.

## content folder

This folder contains all your *sources*. You can have only one source,
or several: each folder of *content* is a source.

### pages

Add your Markdown documents anywhere in the folder of a source to get
started. Kiwi only reads as pages the files whose name starts with a
letter or a digit and ends with `.md` or `.markdown`: other page files
(`-draft.md`) and the conflict copies of syncthing (a name holding
`.sync-conflict-`) are ignored, with a message in debug mode (`kiwi
serve --log-level debug`), as well as the hidden files and folders
(`.name`, such as `.git`) and those whose name starts with `_`
(`_drafts`). Other
files (images…) are not pages: see [images and
files](#images-and-files). Pages must be UTF-8
files, with Unix line endings (LF) and without byte order mark: other
files are not loaded, and are listed on the *Doctor* page.

Each page has a unique identifier in its source, its *uid*, written in
its metadata (`uid: 7KQ2M9XA3B`). Kiwi writes one in the pages that have
none, when it loads them: 10 random characters. It also gives a new uid
to a page whose uid is not valid, or is already the one of another page
of the source (a copied file, for example), and keeps the former one in
its *previous-uids* metadata. The file is then written again, its
metadata header in a normalized form (see [Edit pages in the
browser](#edit-pages-in-the-browser)), and committed (see [Content
versioning and backup](#content-versioning-and-backup)); Kiwi writes no
uid in a [read-only source](#read-only-sources).
You may choose a uid yourself (`uid: cake`): from 1 to 64 letters,
digits, `-` or `_`. The address of a page is `/page/SOURCE/UID`, and the
links to a page use its uid: they stay valid when its file is renamed
or moved.

Kiwi documents are composed of metadata and content. Metadata are
fields in the form

    field: value

and must all be at the very top of the file, without any blank line.

Document content starts after first empty line. In the metadata, a line
is a field (`field: value`, the field name is a single word of letters,
digits, `-` and `_`, or the name of one of your custom metadata) or a
separator made of `-` or `.` (`---`, `...`), so for example all this forms
of metadata headers are acceptable

```
title: The title
tags: tag1

# My document
...
```

```
title: The title
tags: tag1
...

# My document
...
```

```
---
title: The title
tags: tag1
---

# My document
...
```

But these are NOT acceptable, because of the lack of newlines, or
because of undue presence of ':'. A page whose first block is anything
else than metadata (a heading, some text) is an error: the page is not
loaded, a warning is logged, and its file is listed on the *Doctor* page.
A page without metadata starts with an empty line.

```
title: The title
tags: tag1
# My document
...
```

```
title: The title
tags: tag1
:::

# My document
...
```

Metadata should include at least a 'title' field in the header. See
Home.md for file format example.

Some metadata keys are reserved by kiwi :

* **title** : title of your page (optional, but a page without title
  gets the default one, *untitled*)
* **summary** : a short description of the page, on one line
  (optional). It is shown when the mouse is over a link to the page.
* **uid** : the identifier of the page, unique in its source (see
  above). Kiwi writes it when it is missing.
* **previous-uids** : the uids that Kiwi replaced on this page,
  separated by commas. Kept by Kiwi, don't change it.
* **tags** : powerful tags, see below (optional)
* **lang** : language of the content, for full-text search and for the
  `lang` attribute of the page in HTML (optional)
* **access** : access restriction, comma separated allowed groups,
  with their rights, see [Accounts and access](#accounts-and-access)
  (optional)
* **archive** : `yes` to archive the page, see below (optional)

Some metadata fields can have default values set in *kiwi.ini*
file. You can change these default values there. These values are then
overridden by page headers. These fields are :

* title
* tags
* access
* lang

When pages are loaded, Kiwi logs a warning for the unknown metadata
keys (a typo, or custom metadata not declared in *kiwi.ini*), and for
the invalid values (`archive: maybe`, an unknown `lang`, an invalid
*access* group, a custom metadata value not matching its type), which
are ignored.


**Links format :**

Link to a page of the same source, by its uid (the chainlink button of
a page copies a link to it; spaces around the uid are allowed:
`<page: cake>`). A page can not link to a page of another source.

    [link to a page](page:UID)

Link to a heading of a page, headings get an anchor from their text
(`## Baking time` gives `#baking-time`)

    [link to a section](page:UID#baking-time)
    [link to a section of this page](#baking-time)

Link to a file of the source (an image, a spreadsheet…) by its uid
(see [images and files](#images-and-files)): the link stays valid when
the file is renamed or moved in the source. A link to an image opens it
in the image viewer of the page, a link to another file in a new tab.

    [link to an image](file:K3M9QW2TZ1)
    [link to a file](file:XJD54PM77T)
    [link to a page of a PDF](file:XJD54PM77T#page=2)

Insert an image:

    ![a cake](file:K3M9QW2TZ1)

A file link whose target is not the uid of a file of the source is
broken.

Broken links get the `kiwi-link-broken` class, that the theme shows in
red with a dashed underline. For a reader, a link to a page they can
not read, or between an archived page and a non archived one (see
[Archives](#archives)), is broken too. The *Doctor* page (`/doctor`,
linked at the bottom of every page) lists the pages with broken links,
among those the reader can read, with these links (`file:` followed
by the target for a missing file). For admins, it also lists the files
that could not be loaded, with the reason (invalid metadata header,
file that is not UTF-8, file where Kiwi could not write the uid of the
page, file that Kiwi could not rename to give it a uid...), and the
files that no page links, archived pages included (Kiwi does not serve
them), each one with a button that copies a link to it
(`[cake.jpg](file:K3M9QW2TZ1)`).

### images and files

Images and other files go anywhere in the folder of the source, next to
the pages or in subfolders, as the pages.

Each file gets a uid, unique in its source, written in its name: when
Kiwi loads a file without one, it renames it, `cake.jpg` becoming
`cake__K3M9QW2TZ1.jpg` (10 characters of Crockford base32 after `__`,
before the first `.` of the name). The uid is read in the name: `__`,
then 10 upper case characters of the Crockford base32 alphabet, then
the end of the name or a character that is neither a letter nor a
digit. A file can then be renamed or moved anywhere in its source, as
long as it keeps this `__UID` part in its name: its links still work.
A copy of a file (`cake__K3M9QW2TZ1 (copy).jpg`) has the same uid: the
file already known keeps it (else the first one by path), the other
one gets a new uid, written in place of the former. The renamed files
are committed, as the pages whose uid is written (see [content
versioning](#content-versioning-and-backup)), first as they are, then
renamed. Kiwi renames no file in a [read-only source](#read-only-sources).

Kiwi serves a file (`/file/SOURCE/UID`, with its name without its uid)
only when a page links to it with a `file:` link, and only to the
readers of at least one of the pages that link to it (archived or
not): a file linked by a private page only is private, a file linked by
no page is never served. A reader who can not read any of these pages
gets the same answer as for a page (401, or 403 when logged in). As a
consequence, a writer of a page can make any file of the source
readable by the readers of this page, by linking to it.

Kiwi never gives a uid to, nor serves, these files, nor anything in a
folder whose name is one of those:

- the files of the pages (`.md`, `.markdown`) and the copies that
  editors leave next to them (`page.md~`, `#page.md#`, `page.md.orig`…:
  a name holding `.md` or `.markdown` followed by anything but a letter
  or a digit);
- the names that start with `.`, `_`, `#` or `~`, or end with `#` or
  `~` (temporary files of editors, of Office, of syncthing on Windows…);
- the conflict copies of syncthing (a name holding `.sync-conflict-`);
- the temporary and backup files, by their extension, in any case:
  `tmp`, `temp`, `part`, `partial`, `crdownload`, `download`, `swp`,
  `swo`, `bak`, `orig`, `rej`, `lock`, `lck`, `kiwi-migration`;
- `Thumbs.db` and `desktop.ini`.

These files are listed in debug mode (`kiwi serve --log-level debug`).
The text files are served as UTF-8. A file opened alone in the browser
(an HTML document, an SVG image…) runs no script: it is served in a
sandbox (`Content-Security-Policy: sandbox`), except the PDF files,
that the browsers do not show in a sandbox.

A file added to the disk gets its uid, and is served, once the pages
are reloaded.


# Documents reload

Documents are reloaded on demand. Logged in as an admin, click on the
reload button of the web interface: Kiwi reloads the new, modified,
renamed and removed pages, reads the accounts file again, then your
browser page is reloaded. If it fails (session expired, not an admin),
a message tells why.

The same reload can be asked from the command line, on the machine running
Kiwi (from a script, a git hook, a cron job...):

    kiwi reload ~/Kiwi/kiwi.ini

It sends a signal to the server of this kiwi, found by the *_pid* file that
`kiwi serve` writes next to *kiwi.ini*. The command does not wait for the
reload: its result is in the logs of the server. A server running several
kiwis reloads them all. For the same reason, `kiwi serve` refuses to start a
kiwi whose *_pid* file names a running server.

Changes to *kiwi.ini* need a restart.

# Tags

Tags are a powerful mean to organise information. With Kiwi, you are
encouraged to use tags on your documents. In the header of your files,
write for example :

    tags: tag1, tag2

That's it.

Kiwi also has a nice subtags mechanism, to help you organize better
your content and control tags proliferation. Use it as demonstrated
below :

    title: Japanese cake
    tags: cooking > recipe > cake, favorite, area > Japan

This will just work as you want it to work.

If you prefer you can span tags on multiple lines :

    tags: cooking > recipe > cake
    tags: favorite
    tags: area > Japan

Subtags sharing the same parent can be grouped between braces :

    tags: sport > {climbing, hiking}, area > {Alps, Pyrenees}

is the same as :

    tags: sport > climbing, sport > hiking, area > Alps, area > Pyrenees

Groups can be nested, and placed anywhere in a tag :

    tags: sport > {mountain > {climbing, hiking}, swimming}
    tags: {sport, leisure} > mountain

Also if you need to include a comma or a brace in your tag, escape it with a
backslash : `\,`, `\{` or `\}`. This is discouraged though.

Browsing files by tags should be intuitive from the web interface,
look for the button with labels. Don't forget to reload when you want.

# Custom metadata

You can use your own custom metadata. Declare them first in your *kiwi.ini*
file, with an entry similar to the following.


    [metadata category]
    type: text
    threshold: 0.8
    description: the kind of document

    [metadata authors]
    type: text
    threshold: 0.5

`threshold` defines when a custom filter for this metadata key will
show in the browsing interface. At `0.8`, it will appear as soon as
the number of pages having this metadata is more than 80% of the total
number of pages matching the current browsing filters. `description`,
optional, tells what the field is for: it is the tooltip of the field on
the *Metadata* page, and the agents get it with the facets.

Then restart Kiwi. You can use them in metadata section of pages like
so :

    category: Places
    authors: John, Jack

Custom metadata type can be `text`, `int`, `date` or `bool`. Values
are comma separated. Date format is "YYYY-MM-DD", bool values are
`yes`, `true`, `1`, `no`, `false` or `0`. A value that does not match
the type is ignored, with a warning in the logs.

The admins change the metadata of many pages at once with a script, in
the metadata editor (`/metadata-editor`, link at the top of the
*Metadata* page): its syntax is below its form, and in
[doc/AGENTS.md](doc/AGENTS.md#api) (`POST /api/metadata`).


# Archives

A page with `archive: yes` (or `true`, `1`) in its header is archived : it
is left out of the normal navigation (browsing, search, backlinks, metadata).
The "Archives" switch, at the right of the sources on the browse page, goes
to the archives : you then only navigate in the archived pages, the switch
is red, and a red "Archives" label is shown at the top of pages and search
results. Both navigations are separated : a link from a page to a page of
the other one is broken. Access restrictions apply to archives as usual.


# Full-text search

Documents are indexed with a full-text search engine that is
natural-language-aware. If your document is written in default
language, as set in *kiwi.ini* metadata configuration, you don't have
anything to add.

Otherwise, you will need to set the *lang* header to your documents
metadata. Acceptable languages are danish, dutch, english, finnish,
french, german, hungarian, italian, norwegian, portuguese, romanian,
russian, spanish, swedish and turkish.


    title: French fries : les Frites
    tags: cooking > recipe, area > France
    lang: french

Kiwi can also detect the language from the content of the pages, for
French, English and Spanish. Set it in the `[metadata-default]`
section of *kiwi.ini*, or in the settings of a source, with `auto`
followed by the language to use when the detection fails (too short or
mixed content, other language) :

    lang: auto/french

`auto` alone is the same as `auto/english`.

The search terms are processed in the language of the searched
sources (those selected in the navigation, or all of them): the `lang`
of their `[source …]` section, or else the one of the
`[metadata-default]` section, `auto/X` counting as X. When these
sources don't share a language, the one of the `[metadata-default]`
section is used. Inflected forms work best for pages in that language.
To search in another language, start your search with its code :

    es: canciones

Codes are da (danish), nl (dutch), en (english), fi (finnish), fr
(french), de (german), hu (hungarian), it (italian), no (norwegian),
pt (portuguese), ro (romanian), ru (russian), es (spanish), sv
(swedish) and tr (turkish). The results page shows the language used,
as in "Query [spanish]: es: canciones".

Pages and queries are split into words the same way, on spaces,
punctuation (apostrophes, hyphens, quotes…) and symbols: `chocolate-banana`
searches the words *chocolate* and *banana*. Case and accents don't
matter.

## Search by uid

A search that starts with `uid:` is not a full-text search: `uid:UID`
shows the page with this uid, the file with this uid (the one of its
name, see [images and files](#images-and-files)), and the pages that
link to this uid, with a `page:` or a `file:` link. It searches the
sources selected in the navigation (all of them if none), among the
archived pages or not as the navigation, and only the pages that you
can read:

    uid:K3M9QW2TZ1


# Edit pages in the browser

The users with the write right on a page (see [Accounts and
access](#accounts-and-access)), in a source where Kiwi writes (see
[read-only sources](#read-only-sources)), see a pen in the navigation bar: it
opens the page in a markdown editor, with a toolbar, a preview and a
side by side view. On a computer, a small pen also appears in the right
margin of the block under the mouse: it opens the editor at the line of
this block.

The editor shows the metadata header of the file in a text area of its
own, above the content, written in a normalized form: one line by key,
in a fixed order (title, uid, previous-uids, tags, access, lang,
archive, the custom metadata, then the other keys), the tags sorted. The
content is in the markdown editor. The *uid* and *previous-uids*
metadata are never shown, and are kept as they are in the file when the
page is saved, whatever the right. With the write right, the *access*
metadata is not shown either, and is kept the same way; with the admin
right, it can be changed.

While you type in the header, a bar below it suggests what can be
written, from the pages of the source that you can read (archives
included): the keys before the `:`, and after it the values of the key
that start with the text typed, then those that contain it, without
case nor accents. The tags come segment by segment: the tags at the top,
then, once one is written, its sub-tags (` > sub-tag`), also inside the
groups of the header (`a > {b, c}`). The rights of *access* follow a
`:`. The arrows choose a suggestion, Tab or Enter write it, a click too;
Escape hides the bar, Ctrl+Space shows it again. A value that matches
none is marked as new.

When the page is saved, Kiwi writes the file (atomically, with its
former permissions), and reloads the pages. The save is refused when
its header or its content has changed since the editor was opened (by
another editor, another user or an agent): keep a copy of your text, and
open the editor again. It is also refused when the page could not be
loaded (an invalid header, a blank line in the header). Until it is
saved, the header and the content are kept as drafts in your browser,
for this version of the file; logging out forgets the drafts.

Kiwi commits the saved file: see [Content versioning and
backup](#content-versioning-and-backup). The message written next to the
Save button, if any, is added to the one of the commit.

### Files in the editor

The *Files* frame below the content lists the files that the page links
(when the editor was opened), each one with an *Insert* button, which
writes its link at the cursor: `![name](file:UID)` for an image, which
the page then shows, `[name](file:UID)` for another file. Its *Send
files…* button sends files from your computer; a file dropped or pasted
(a screen capture…) in the content is sent too, and its link inserted
where it was dropped, or at the cursor. A file chosen with the button is
inserted with its *Insert* button only.

Kiwi writes each file sent next to the file of the page (in `INBOX` for
a new page, see below), under its name with
a new uid (`schema.png` becoming `schema__K3M9QW2TZ1.png`, see [images
and files](#images-and-files)), and commits it by *LOGIN via Kiwi*
(`Add file SOURCE:UID NAME (kiwi NAME)`). It needs the right to edit the
page, or to create a page in the source. Any type of file can be sent,
but not a name that Kiwi would not serve (a page file, a name starting
with `.` or `_`, a temporary file…), and no file larger than
`max-upload-size` megabytes of the `[kiwi]` section of *kiwi.ini* (20 by
default).

A file sent is served once a saved page links it, like any file; until
then, the preview shows the copy that your browser keeps. The files sent
since the editor was opened have a *Delete* button too, to remove a file
sent by mistake (committed as `Delete file SOURCE:UID NAME (kiwi NAME)`);
a file that a saved page links is not deleted. A file sent whose link was
not saved stays in the source, linked by no page: `/doctor` lists it for
the admins.

The save and preview requests from the pages of another site are
refused: behind a reverse proxy, keep the `Host` header of the requests
(or set `X-Forwarded-Host`).

## Create pages in the browser

The users who can write in a source (the write right in the access that a
page without header would get there: `access` of its `[source NAME]`
section, else of `[metadata-default]`; every source for the admins) see a
new page button in the navigation bar. It opens the form of a new page in
the source of the page shown (or the only source of the navigation
context), else the list of the sources where they can create a page
(`/new`; `/new/SOURCE` for the form of a source).

The form is the editor of the pages, with a header holding an empty
title: a new page needs a title. Kiwi gives the page its uid, and names
its file after its title (" (2)" is added when the name is taken). As in
the editor, the metadata that the user can not change are ignored, the
message of the change is added to the commit, and a draft is kept in the
browser.

Kiwi chooses the folder of the page (as for the pages created by the
[API](doc/AGENTS.md)), as described below. When it chooses none, the
page goes to `INBOX`, a folder at the top of the source: you file it
later. With `new-page-auto-location: no` in the section of the source,
every new page goes to `INBOX`.

The admins choose the file instead, below the content: its folder (the
folders of the source as suggestions; empty: `INBOX`; `/`: the top of the
source; its folders are made), with an *Auto* button that writes the
folder that Kiwi would choose for the page as written, and its name,
without extension (empty: after the title).

The files sent from the form go to `INBOX`, as the folder of the page is
only known when it is saved; then those that the new page links, and that
no other page links, follow the page wherever it goes (a folder, the top
of the source, or `INBOX`, where they stay), in the commit of the
creation. A file sent but not linked stays in `INBOX`: `/doctor` lists it
for the admins.

### How Kiwi chooses the folder of a new page

The pages of the source that look like the new one vote. Their
similarity is the one of the related pages shown below each page, from 0
(nothing in common) to 1, by their common tags (weight 5, the parent tags
included), keywords (weight 3), and custom fields with a `relating`
weight. Write the tags of the page before you save it: they weigh the
most.

- Only the pages filed by someone vote: not those at the top of the
  source, nor those of `INBOX`, nor the archived ones. Every page of the
  source counts, whatever the account that creates the page.
- A page votes when its similarity is at least **0.2** (as for the related
  pages), with its similarity, for its folder and each parent of it.
- From the top of the source, the choice goes down into the sub-folder
  that holds **more than half** of the votes of the folder where it is,
  while there is one. It stops in the deepest folder that the majority
  of the similar pages share.
- No folder is chosen (`INBOX`) when the sum of the votes is lower than
  **0.5** (one page very close, or a few pages rather close: one page
  barely similar is not enough), when no folder of the top holds more
  than half of the votes, or when the source has fewer than **20** pages
  that vote (too few pages filed to learn from).

For instance, the pages similar to a new page with the tag `cuisine >
desserts` are three pages of `cuisine/desserts` (0.9, 0.8 and 0.7), one of
`cuisine/plats` (0.4) and one of `sport` (0.2): `cuisine` holds 2.8 of the
3.0 votes, `cuisine/desserts` 2.4 of these 2.8, so the page goes to
`cuisine/desserts`. With two similar pages in `cuisine/desserts` and two
as close in `cuisine/plats`, it goes to `cuisine`.

These four values are constants of Kiwi (`Kiwi.Related`), not settings:
tell us how they work on your wiki.

## Delete pages in the browser

The users with the admin right on a page (see [Accounts and
access](#accounts-and-access)) find a link *Delete the page…* in its
editor. It opens a confirmation, which shows the pages linking to it
(their links will be broken, see `/doctor`) and the files that only this
page links (whatever the access of the other pages, archives included):
they are kept unless the box *Delete these files too* is checked, but
they are no longer served.

The deleted files stay in the history of the git repository of the
source. When the file of the page, or one
of the files deleted with it, differs from its last commit (or is not
tracked yet), Kiwi first commits it as it is, with *Kiwi* as author and
the message `Pre-delete commit of SOURCE:UID (kiwi NAME)`; a failure of
git (a file ignored by git, for example) stops the deletion. The deletion is then committed by *LOGIN via
Kiwi*, with the message `Delete SOURCE:UID TITLE (kiwi NAME)`, the
message of the user, if any, and the list of the files deleted with the
page. The deletion is refused when the page or its files changed since
the confirmation was shown (another file, a file now linked by another
page): the confirmation is shown again.

To restore a deleted page, find the commit that deleted it, and take its
file back from the commit before, in the repository:

    git log --diff-filter=D --format='%h %s' -- 'path/of/the/source/*.md'
    git checkout COMMIT^ -- 'path/of/the/source/Title of the page.md'

then reload the pages: the page comes back with its uid, so the links to
it work again. The files deleted with it are restored the same way.

# Edit file with your local editor

If you have set your editor in kiwi.ini, you can click on the open
picture to open your document in your editor. This button is only shown
to admins, and only when `editor` is set.

The editor is started by the Kiwi server, on the machine where it runs:
this is meant for a Kiwi running on your own computer. The `editor`
command is split on spaces, without any quoting, and the file path is
added as last argument; use a wrapper script for a path with spaces.
Your browser page is reloaded at once: click on the reload button once
the file is saved to see the changes.

# Copy link

Clicking on the chain link will copy a link to current page to your
clipboard (`[Title](page:UID)`), so that it is easier for you to link
between the documents of a source. This button is only shown to admins and to the users with the
write right on the page, and the browser only allows it over HTTPS or on
localhost.

# Accounts and access

Accounts are managed with `kiwi access`, and stored in the *_accounts*
file next to *kiwi.ini* :

    kiwi access ~/Kiwi/kiwi.ini --create LOGIN
    kiwi access ~/Kiwi/kiwi.ini --update LOGIN   # new password or groups
    kiwi access ~/Kiwi/kiwi.ini --remove LOGIN

Each line of *_accounts* starts with the version of its format, currently
`1:login:salt:hash:groups`. A line without a known version is ignored, with
a warning in the logs of the servers, and `kiwi access` refuses to change
the file until it is fixed or removed.

A login is made of letters, digits, `-` and `_`. With `--update`, an
empty answer keeps the current password or groups. Running servers read
the accounts again at each login and at each reload: there is no need
to restart them. A new password, or a removed account, closes the
sessions of the account once the servers have read the accounts again.

Kiwi does not limit the login attempts itself. A refused login is a
`POST /login` answered with the status 401 (a successful one is a
redirection, 302): use it to limit them in your reverse proxy, or with
fail2ban on the access logs of the proxy. Behind a proxy, the logs of Kiwi
(`login failed from ADDRESS`) only show the address of the proxy.

Each page is readable by the groups of its *access* metadata. The
`public` group means everyone, logged in or not, and members of the
`admin` group read all the pages. The default access of the pages is
set in the `[metadata-default]` section, or in the settings of their
source; without it, it is `admin`.

A group can also get a right on the page, after a colon :

    access: me:a, family:w, friends, public

* **r** (the default, `friends` is `friends:r`) : read the page ;
* **w** (or **rw**) : read and edit the page in the browser, its
  content and its metadata, except *access* and *archive* ;
* **a** : read and edit everything in the page, these metadata included
  (but not *uid* and *previous-uids*, kept by Kiwi).

`public` can only read. A group given several times gets its highest
right. An invalid item (`family:x`, `public:w`) gives no right at all,
not even to read, and is logged as an invalid value when the pages are
loaded; in *kiwi.ini*, it is an error. Members of the `admin` group have every
right on every page.

# AI agents

Kiwi has an HTTP API and an MCP server for the AI agents (Claude…) and
the scripts, with the rights of an account and its API token: see
[doc/AGENTS.md](doc/AGENTS.md).

# Content versioning and backup

Kiwi writes in a source only when the folder of the source is the top of
a git repository (one repository by source: a repository of the whole
content folder, or of the kiwi folder, does not count), and commits each
file it writes there. Kiwi does not push: push from a cron job or a git
hook to keep a backup elsewhere.

When a page is saved from the browser or the API, Kiwi commits this file
alone: a file not tracked yet is added, and what you have staged for
other files stays staged, out of the commit. The author of the commit is
*LOGIN via Kiwi* (without email), its committer is *Kiwi*, and its
message is `Edit SOURCE:UID (kiwi NAME)`. When the file differed from
its last commit before the save (changes not committed, or a file not
tracked yet), Kiwi first commits it as it was, with *Kiwi* as author and
the message `Pre-update commit of SOURCE:UID (kiwi NAME)`: the changes
made outside of Kiwi are not attributed to the user of the browser.

Kiwi commits the files it writes when it loads the pages (the uids it
writes, see [pages](#pages)) the same way: one commit by source, with
*Kiwi* as author and the message `Kiwi: uid assigned to N pages`, after
a commit `Kiwi: pre-update commit of N pages` of those that differed
from their last commit. The files of the sources that it renames to give
them a uid (see [images and files](#images-and-files)) are committed the
same way, with the messages `Kiwi: pre-update commit of N files` and
`Kiwi: uid assigned to N files`: git sees the renames.

The commits are made with the `git` program, within 60 seconds. When the
first commit fails (a file ignored by git, a hook that refuses the
commit, a merge in progress…), nothing is written: the save, the
creation, the deletion or the metadata script is refused, and the error
is logged. When the commit after the write fails, the file is written
anyway, the error is logged, and the next pre-update commit of the file
takes the change, with *Kiwi* as author. The files changed with your
local editor are not committed by Kiwi.

## read-only sources

A source is read-only when its section in *kiwi.ini* says
`read-only: yes`, or when its folder is not the top of a git repository
(a warning in the log; git not installed, or a repository that git
refuses, count as none). Kiwi checks it at each load of the pages (at
startup, and at each reload).

Kiwi changes no file of a read-only source, for no reason:

* nobody can edit, create or delete its pages, in the browser or with the
  API: every right on its pages is the read right at most, for the
  admins too (who then read the header of the pages, in the API, without
  the *access* and *archive* metadata);
* a page without a valid uid, or whose uid is already the one of another
  page of the source, is not loaded, and a file without a uid in its name
  (or whose uid is already used) is not served: Kiwi would have to write
  them;
* the *Doctor* page lists nothing of these sources.

The admins can still open its pages in their local editor (see [Edit file
with your local editor](#edit-file-with-your-local-editor)).

If Kiwi runs as another user than the owner of the repository, git
refuses to work in it, and the source is read-only, until the repository
is added to the `safe.directory` setting of this user, for example
`git config --global --add safe.directory /path/to/repository`.

Don't put *_accounts* and *_sessions* under version control: they hold
the password hashes and the sessions. Kiwi writes them readable by
their owner only.


# Other install methods

For released binaries, see [Install from released binaries
(Linux)](#install-from-released-binaries-linux).

## From source


### podman way (easy)

This is for GNU/Linux x64 builds, based on Alpine/musl/ghc with native
integers.

From the project directory, run :

    ./podman-build.sh
    
It should build the static binary in the `release` directory.

### Cabal way

Get the source code, check GHC compiler version from head of file `cabal.project`, and install it for example with `ghcup`.

Then, from source directory, run as user :

    cabal install

It uses the `cabal.project` file (optimized build). The other project
files are for development (`cabal.project.devel`, not optimized) and
for static release builds (`cabal.project.musl`).

You may need to install the following packages on your system :

- libgmp-dev
- zlib1g-dev
- pkg-config


# Development

The theme files (css, js, images) are embedded in the binary: a changed theme needs a new build. To work on them without building again, set `KIWI_THEME_DIR` to the theme folder when running kiwi : the files are then read from this folder at each request, and a page reload shows the changes.

    KIWI_THEME_DIR=static/themes/dark kiwi serve path/to/kiwi.ini


# License

Copyright (C) 2020 - Paul Rivier

Kiwi is free software, released under the GNU General Public License,
version 3 or later. See the *LICENSE* file.
