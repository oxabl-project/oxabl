import { describe, expect, it } from "vitest";

import { ANCHOR_PREFIX, type PageContext, contentSecurityPolicy, linksOf, memberPage, panelHtml, sanitizePage, statusBody } from "./docsHtml";

const context: PageContext = {
  bundle: "abl-reference",
  page: "Start-statement.html",
  hosts: new Set(["docs-be.progress.com", "docs.progress.com"]),
};

const HOSTILE = [
  '<h1 id="top" onclick="alert(1)">Synthetic title</h1>',
  "<script>window.stolen = 1</script>",
  '<p onmouseover="alert(2)" style="background:url(javascript:alert(3))">text <b>bold</b></p>',
  '<a href="javascript:alert(4)">js</a>',
  '<a href="JaVaScRiPt&colon;alert(5)">entity</a>',
  '<a href="&#106;avascript:alert(6)">numeric</a>',
  '<a href="  \tjavascript:alert(7)">space</a>',
  '<a href="data:text/html,<script>alert(8)</script>">data</a>',
  '<iframe src="https://evil.example"></iframe>',
  '<object data="x"></object><embed src="x">',
  '<svg onload="alert(9)"><script>alert(10)</script></svg>',
  '<img src="x" onerror="alert(11)" alt="pic">',
  '<base href="https://evil.example/">',
  '<meta http-equiv="refresh" content="0;url=https://evil.example">',
  '<link rel="stylesheet" href="https://evil.example/a.css">',
  "<style>@import url(https://evil.example/x.css); body { display: none }</style>",
  '<form action="https://evil.example"><input name="q"><button>Go</button></form>',
  "<!-- <script>alert(12)</script> -->",
  "<noscript><script>alert(13)</script></noscript>",
  "<math><mi xlink:href=\"javascript:alert(14)\">x</mi></math>",
  '<a href="https://example.com/ok">external</a>',
  "<p>1 < 2 and <b>done</b>",
].join("\n");

const ALLOWED = new Set(["a", "b", "i", "p", "col", "br", "hr"]);

describe("a page that holds code", () => {
  const out = sanitizePage(HOSTILE, context);

  it("keeps no script, no frame, no style, no form and no event handler", () => {
    expect(out).not.toMatch(/<script/i);
    expect(out).not.toMatch(/<(iframe|object|embed|svg|math|style|link|meta|base|form|input|img|noscript)/i);
    expect(out).not.toMatch(/\son[a-z]+\s*=/i);
    expect(out).not.toMatch(/javascript:/i);
    expect(out).not.toMatch(/\sstyle\s*=/i);
    expect(out).not.toContain("alert(");
    expect(out).not.toContain("evil.example");
  });

  it("keeps the text and the plain markup", () => {
    expect(out).toContain("Synthetic title");
    expect(out).toContain("<b>bold</b>");
    expect(out).toContain("1 &lt; 2");
  });

  it("gives every link a place for the view to open and no address to follow", () => {
    const anchors = out.match(/<a [^>]*>/g) ?? [];
    expect(anchors.length).toBeGreaterThan(0);
    for (const anchor of anchors) {
      expect(anchor).toMatch(/^<a href="#"( data-[a-z]+="[^"]*")*>$/);
    }
    expect(out).toContain('data-url="https://example.com/ok"');
  });

  it("writes only tags and attributes of the allow list, however the text is damaged", () => {
    const pieces = ["<", ">", '"', "'", "=", "/", "<a href=", "<script>", "</script>", "<img src=x onerror=y>", "&#x6a;", " on", "x"];
    let seed = 12345;
    const next = () => (seed = (seed * 1103515245 + 12345) & 0x7fffffff);
    for (let round = 0; round < 300; round++) {
      let text = "";
      for (let i = 0; i < 40; i++) {
        text += pieces[next() % pieces.length];
      }
      const result = sanitizePage(text, context);
      for (const tag of result.matchAll(/<(\/?)([A-Za-z0-9]+)([^>]*)>/g)) {
        expect(ALLOWED.has(tag[2]), `${tag[2]} in ${result}`).toBe(true);
        // Each attribute is a name from the list with a value in double quotes that holds no `<`.
        expect(tag[3], text).toMatch(/^( (id|class|colspan|rowspan|href|data-bundle|data-page|data-anchor|data-url)(="[^"<]*")?)*$/);
        expect(tag[3], text).not.toMatch(/javascript:/i);
      }
      expect(result, text).not.toMatch(/<script/i);
    }
  });
});

describe("the classes of a page", () => {
  const out = (value: string) => sanitizePage(`<div class="${value}">x</div>`, context);

  it("keep the names that are the page's own", () => {
    expect(out("note  wide-box")).toBe('<div class="note wide-box">x</div>');
  });

  it("lose the names of the view's own classes, so a page cannot take the place of its bar", () => {
    expect(out("ox-bar")).toBe("<div>x</div>");
    expect(out("note ox-bar OX-Status wide")).toBe('<div class="note wide">x</div>');
    expect(out("ox-note")).not.toContain("class");
  });
});

describe("the links of a page", () => {
  const link = (href: string) => sanitizePage(`<a href="${href}">x</a>`, context);

  it("open in the view when they name a page of the documentation", () => {
    expect(link("https://docs-be.progress.com/bundle/abl-reference/page/ACCUM-function.html#syntax")).toBe(
      '<a href="#" data-bundle="abl-reference" data-page="ACCUM-function.html" data-anchor="syntax">x</a>',
    );
    expect(link("ACCUM-function.html")).toBe(
      '<a href="#" data-bundle="abl-reference" data-page="ACCUM-function.html">x</a>',
    );
    expect(link("../page/ACCUM-function.html")).toBe(
      '<a href="#" data-bundle="abl-reference" data-page="ACCUM-function.html">x</a>',
    );
  });

  it("open in the browser when they name another place", () => {
    expect(link("https://example.com/a?b=1&amp;c=2")).toBe('<a href="#" data-url="https://example.com/a?b=1&amp;c=2">x</a>');
  });

  it("go when they name no web address", () => {
    expect(link("mailto:a@b.example")).toBe("<a>x</a>");
    expect(link("ftp://example.com/x")).toBe("<a>x</a>");
  });

  it("keep a docs link to another host out of the view", () => {
    expect(link("https://example.com/bundle/abl-reference/page/X.html")).toContain("data-url=");
  });

  it("prefix the id of an element, so it cannot take the place of an id of the view", () => {
    expect(sanitizePage('<h2 id="ox-page">x</h2>', context)).toBe(`<h2 id="${ANCHOR_PREFIX}ox-page">x</h2>`);
    expect(sanitizePage('<h2 id="a b">x</h2>', context)).toBe("<h2>x</h2>");
  });
});

describe("the structure of a page", () => {
  it("closes what the page leaves open and drops a stray closing tag", () => {
    expect(sanitizePage("<div><p>a</b></div></div>", context)).toBe("<div><p>a</p></div>");
    expect(sanitizePage("<div><p>a", context)).toBe("<div><p>a</p></div>");
  });

  it("limits the depth", () => {
    const out = sanitizePage("<div>".repeat(500), context);
    expect(out.match(/<div>/g)?.length).toBe(200);
    expect(out.match(/<\/div>/g)?.length).toBe(200);
  });
});

describe("the images of a page", () => {
  it("become boxes with no address, and are listed in their order", () => {
    const images: { src: string; alt: string }[] = [];
    const out = sanitizePage(
      '<p><img src="a.gif?x=1&amp;y=2" alt="A &quot;b&quot;" width="10" height="20"><img src=x onerror=y></p>',
      context,
      images,
    );
    expect(images).toEqual([
      { src: "a.gif?x=1&y=2", alt: 'A "b"' },
      { src: "x", alt: "" },
    ]);
    expect(out).not.toMatch(/src=|onerror/);
    expect(out).toContain('<img alt="A &quot;b&quot;" width="10" height="20">');
    expect(out).toContain('aria-label="Enlarge image: A &quot;b&quot;"');
    expect(out).toContain('data-ox-image="1"');
  });

  it("keep the alternative text while they load", () => {
    expect(sanitizePage('<img src="a.gif" alt="A button">', context, [])).toContain("Loading image: A button");
  });

  it("are no button inside a link, which the click opens", () => {
    const out = sanitizePage('<a href="https://example.com/"><img src="a.gif"></a>', context, []);
    expect(out).toContain("data-ox-image");
    expect(out).not.toContain("<button");
  });

  it("cannot be forged by the page", () => {
    const images: { src: string; alt: string }[] = [];
    const out = sanitizePage('<span class="ox-image" data-ox-image="0">x</span>', context, images);
    expect(out).toBe("<span>x</span>");
  });
});

describe("the document of the view", () => {
  const doc = panelHtml({
    nonce: "abc123",
    title: 'A <title> & "quotes"',
    notes: ["note <b>"],
    body: sanitizePage(HOSTILE, context),
    canBack: false,
    canForward: true,
    website: "https://docs.progress.com/bundle/x/page/y.html",
  });

  it("allows one script, the one of the extension, and no other", () => {
    const scripts = doc.match(/<script\b[^>]*>/gi) ?? [];
    expect(scripts).toEqual(['<script nonce="abc123">']);
  });

  it("sets a policy that lets only that script run", () => {
    const policy = contentSecurityPolicy("abc123");
    expect(policy).toContain("default-src 'none'");
    expect(policy).toContain("script-src 'nonce-abc123'");
    expect(policy).not.toContain("unsafe");
    expect(policy).not.toMatch(/script-src[^;]*(https?:|\*)/);
    expect(doc).toContain(`<meta http-equiv="Content-Security-Policy" content="${policy}">`);
  });

  it("escapes the title and the notes", () => {
    expect(doc).toContain("A &lt;title&gt; &amp; &quot;quotes&quot;");
    expect(doc).toContain("note &lt;b&gt;");
  });

  it("disables the buttons that have nowhere to go", () => {
    expect(doc).toMatch(/data-ox-action="back" disabled/);
    expect(doc).not.toMatch(/data-ox-action="forward" disabled/);
  });
});

describe("a status page", () => {
  it("writes the buttons with the data the webview posts and escapes the text", () => {
    const html = statusBody("A <b>", "text & more", [{ label: "Open in 12.8", action: "open", bundle: "b", page: "p.html" }]);
    expect(html).toContain("<h1>A &lt;b&gt;</h1>");
    expect(html).toContain('<button type="button" data-ox-action="open" data-bundle="b" data-page="p.html">Open in 12.8</button>');
  });
});

describe("the page of a member", () => {
  const classPage = [
    "<ul>",
    '<li><a href="https://docs-be.progress.com/bundle/abl-reference/page/ToString-method.html">ToString( )</a></li>',
    '<li><a href="https://docs-be.progress.com/bundle/abl-reference/page/Equals-method.html">Equals( )</a></li>',
    '<li><a href="https://docs-be.progress.com/bundle/abl-reference/page/Size-property.html">Size</a></li>',
    "</ul>",
  ].join("\n");

  it("is found from the link that carries its name", () => {
    expect(memberPage(classPage, "ToString", "method")).toBe("ToString-method.html");
    expect(memberPage(classPage, "tostring", "method")).toBe("ToString-method.html");
    expect(memberPage(classPage, "Size", "property")).toBe("Size-property.html");
  });

  it("is not found when the kind or the name differs", () => {
    expect(memberPage(classPage, "ToString", "property")).toBeUndefined();
    expect(memberPage(classPage, "Missing", "method")).toBeUndefined();
  });

  it("lists the links of a page, with their text", () => {
    expect(linksOf(classPage).map((l) => l.text)).toEqual(["ToString( )", "Equals( )", "Size"]);
  });
});
