// +firefox-bridge.js --- Emacs asks this Firefox for things, through Tridactyl
//
// Loaded by Tridactyl from its tridactylrc (lisp/+firefox.el installs both):
//
//   jsb -r emacs-bridge.js
//
// Firefox takes no requests from outside.  Tridactyl may run a program
// through its native messenger, one process per call, so this waits in
// one: `cat` on a named pipe.  Emacs writes a line of JSON into the pipe,
// the `cat` ends, the request is answered into a file beside the pipe, and
// the next `cat` is started.
//
//   $XDG_RUNTIME_DIR/emacs-firefox-bridge/cmd        the pipe
//   $XDG_RUNTIME_DIR/emacs-firefox-bridge/alive      touched before each wait
//   $XDG_RUNTIME_DIR/emacs-firefox-bridge/reply-ID   the answer to request ID
//
// The directory is the user's alone (mode 700).  A request names one of the
// operations below; nothing here evaluates what it is sent.
//
// `void': Tridactyl waits for what a line of its rc evaluates to, and this
// never ends; the lines after it would not be read.
void (async function () {
  // Sourced again: the loop started before ends after its current wait.
  const generation = (window.emacsBridgeGeneration = (window.emacsBridgeGeneration || 0) + 1);
  const sleep = ms => new Promise(resolve => setTimeout(resolve, ms));
  const quote = s => "'" + String(s).replace(/'/g, "'\\''") + "'";

  let dir;
  try {
    // Trimmed: the messenger ends what it returns with a newline.
    dir = (await tri.native.run(
      'printf %s "${EMACS_FIREFOX_BRIDGE_DIR:-${XDG_RUNTIME_DIR:-/tmp}/emacs-firefox-bridge}"')).content.trim();
  } catch (e) {
    console.error("emacs-bridge: Tridactyl's native messenger did not answer", e);
    return;
  }
  if (!dir) return;
  const pipe = dir + "/cmd";
  // At most 50 s a wait: a `cat` left over by a Firefox that is gone ends by itself.
  const wait = `umask 077; mkdir -p ${quote(dir)} && { [ -p ${quote(pipe)} ] || mkfifo ${quote(pipe)}; }` +
               ` && touch ${quote(dir + "/alive")} && exec timeout 50 cat ${quote(pipe)}`;

  const bare = url => url.replace(/#.*$/, "").replace(/\/$/, "");
  const tabInfo = t => ({ id: t.id, window: t.windowId, title: t.title, url: t.url, active: t.active,
                          pinned: t.pinned, lastAccessed: t.lastAccessed });

  const operations = {
    async ping() {
      return { bridge: 1, tridactyl: browser.runtime.getManifest().version };
    },
    // Show the tab that has URL; `found' says whether there was one.
    async switch({ url }) {
      // Asked for by its address first: going through every tab takes a
      // second with thousands of them.  Not every address is a pattern
      // Firefox accepts (about:, a fragment), hence the second way.
      let tab;
      try { tab = (await browser.tabs.query({ url: bare(url) })).find(t => t.url === url); } catch (e) {}
      if (!tab) {
        const tabs = await browser.tabs.query({});
        tab = tabs.find(t => t.url === url) || tabs.find(t => bare(t.url) === bare(url));
      }
      if (!tab) return { found: false };
      await browser.tabs.update(tab.id, { active: true });
      await browser.windows.update(tab.windowId, { focused: true });
      return { found: true, title: tab.title };
    },
    async tabs() {
      return { tabs: (await browser.tabs.query({})).map(tabInfo) };
    },
    async open({ url }) {
      const tab = await browser.tabs.create({ url });
      await browser.windows.update(tab.windowId, { focused: true });
      return {};
    },
    async close({ url }) {
      const tabs = (await browser.tabs.query({})).filter(t => t.url === url);
      await browser.tabs.remove(tabs.map(t => t.id));
      return { closed: tabs.length };
    },
    // Search with one of Firefox's engines, by its name, in a new tab.
    async search({ engine, query }) {
      await browser.search.search({ engine, query, disposition: "NEW_TAB" });
      return {};
    },
    async engines() {
      return { engines: (await browser.search.get()).map(e => ({ name: e.name, alias: e.alias || null,
                                                                  default: e.isDefault })) };
    },
  };

  while (window.emacsBridgeGeneration === generation) {
    const started = Date.now();
    let out = "";
    try {
      out = (await tri.native.run(wait)).content || "";
    } catch (e) {
      await sleep(5000);
      continue;
    }
    for (const line of out.split("\n")) {
      if (!line.trim()) continue;
      let request, reply;
      try { request = JSON.parse(line); } catch (e) { continue; }
      try {
        const operation = operations[request.op];
        if (!operation) throw new Error("unknown operation " + request.op);
        reply = Object.assign({ ok: true }, await operation(request));
      } catch (e) {
        reply = { ok: false, error: String(e) };
      }
      if (typeof request.id === "string" && /^[A-Za-z0-9-]+$/.test(request.id)) {
        try { await tri.native.write(dir + "/reply-" + request.id, JSON.stringify(reply)); } catch (e) {}
      }
    }
    // The wait ended at once with nothing (no pipe could be made): not in a tight loop.
    if (!out && Date.now() - started < 1000) await sleep(2000);
  }
})();
