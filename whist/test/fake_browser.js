// Minimal stand-in for the browser so the tests run under Node.
// Network requests and timers are queued until a test releases them.
(function (g) {
  g.window = g;
  function element(tag) {
    return {
      tagName: String(tag).toUpperCase(), childNodes: [], attributes: {},
      className: "", disabled: false,
      appendChild: function (c) { this.childNodes.push(c); return c; },
      setAttribute: function (k, v) {
        this.attributes[k] = String(v);
        if (k === "class") this.className = String(v);
      },
      focus: function () { g.fake.focused = this; }
    };
  }
  g.document = {
    createElement: element,
    createElementNS: function (_ns, tag) { return element(tag); },
    createTextNode: function (s) { return { text: String(s), childNodes: [] }; }
  };
  var timers = [], requests = [];
  g.setTimeout = function (f) { timers.push(f); return timers.length; };
  g.clearTimeout = function () {};
  g.XMLHttpRequest = function () {
    this.readyState = 0; this.status = 0; this.responseText = "";
    this.open = this._open = function () {};
    this.setRequestHeader = function () {};
    this.send = function (body) { this.body = String(body); requests.push(this); };
  };
  g.XMLHttpRequest.DONE = 4;
  g.fake = {
    focused: null,
    pending: function () { return requests.length; },
    body: function () { return requests.length ? requests[0].body : ""; },
    respond: function (status, text) {
      var r = requests.shift();
      if (!r) throw new Error("no pending request");
      r.readyState = 4; r.status = status; r.responseText = text;
      r.onreadystatechange({});
    },
    tick: function () { timers.splice(0).forEach(function (f) { f(); }); },
    reset: function () { timers.length = 0; requests.length = 0; this.focused = null; },
    click: function (el) {
      el.onclick({ stopPropagation: function () {}, preventDefault: function () {} });
    }
  };
})(globalThis);