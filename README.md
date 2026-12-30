# cl-oembed

An [oEmbed](https://oembed.com) client for Common Lisp. Give it a link to a video, photo, post or page, and it returns the title, the author, a thumbnail and the code to embed it.

```lisp
(defvar *talk* (oembed:fetch "https://vimeo.com/76979871" :max-width 640))
;; => #<OEMBED:VIDEO "The New Vimeo Player (You Know, For Videos)" Vimeo>

(oembed:title *talk*)         ; => "The New Vimeo Player (You Know, For Videos)"
(oembed:author-url *talk*)    ; => "https://vimeo.com/staff"
(oembed:thumbnail-url *talk*) ; => "https://i.vimeocdn.com/video/..."
(oembed:html *talk*)          ; => "<iframe src=\"https://player.vimeo.com/video/76979871?...
```

It knows the 400 sites on oembed.com's list, among them YouTube, Vimeo, Flickr, SoundCloud, Spotify, TikTok, X and Bluesky. Any other page is read to see whether it names an oEmbed address itself, as WordPress, Mastodon and PeerTube sites do.

## Install

Clone it to where Quicklisp looks for your own projects:

```sh
git clone https://github.com/nodecode-ai/cl-oembed ~/quicklisp/local-projects/cl-oembed
```

```lisp
(ql:quickload "cl-oembed")
```

It runs on SBCL, CCL and ECL.

## What you get

`fetch` returns a `photo`, `video`, `link` or `rich`, all of them an `embed`:

| Function | |
| --- | --- |
| `title`, `author-name`, `provider-name` | Text, or `nil`. Escape it like any text from outside. |
| `author-url`, `provider-url`, `thumbnail-url`, `url` | A web address, or `nil`. `javascript:` and `data:` links are left out. |
| `html` | The code that shows a `video` or `rich` |
| `width`, `height`, `thumbnail-width`, `thumbnail-height` | Pixels, or `nil` |
| `cache-age` | How many seconds the site suggests to keep the answer, or `nil` |
| `(field embed "name")` | Anything else the site sent |

`url` is the picture of a `photo`.

`html` is the site's own code. Put it in a sandboxed iframe unless you trust the site.

## Links from users

Links that people type in can point anywhere, also into your own network. `fetch` only opens `http` and `https` links to public addresses, and checks again after every redirect. It reads at most 2 MB and waits at most 15 seconds. `*max-octets*`, `*timeout*` and `*allow-private-addresses*` change that.

The address is looked up once for the check and once more to connect. If somebody who controls a domain could gain from changing it in between, also block private addresses in your firewall.

With `:discover nil`, only the sites on the list are ever contacted.

## When it fails

Everything it signals is an `oembed-error`:

| Condition | |
| --- | --- |
| `no-endpoint` | The page offers no oEmbed |
| `request-failed` | The site did not answer with 200. `request-status` is 404 for a link it doesn't know, 401 for a private one. |
| `invalid-response` | The answer is not oEmbed |
| `refused-address` | The link is not on the public web |

## More

- `(endpoint url)` tells where a known site would be asked, without contacting it. `(discover url)` lists the addresses a page names.
- `(update-providers)` reads the current list from oembed.com. The built-in one is of 30 December 2026.
- `(parse-json text)` and `(parse-xml text)` read an answer you already have.
- `*http-get*` is the function that reads a URL. Bind it to add a cache or a proxy, or to use another client than [Dexador](https://github.com/fukamachi/dexador).

The list of sites comes from [iamcal/oembed](https://github.com/iamcal/oembed), MIT license, © Cal Henderson.

Made by [Nodecode](https://nodecode.ai). MIT license.
