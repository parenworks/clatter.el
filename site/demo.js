(() => {
  const get = id => document.getElementById(id);
  const viewer = get("compare");
  const views = viewer.querySelectorAll("[data-view]");

  function showCapture(project) {
    const source = get(project).querySelector(".capture img");
    const image = viewer.querySelector("img");
    image.src = get("full-size").href = source.src;
    image.alt = source.alt;
    views.forEach(button => button.setAttribute("aria-pressed", button.dataset.view === project));
    const label = project === "terminal" ? "CLatter / offline replay, newest first" : "clatter.el / original screenshot, oldest first";
    viewer.querySelector("p").textContent = `${label}. Select the image for full size.`;
  }

  if (viewer.showModal) {
    document.querySelectorAll(".capture, .compare").forEach(link => {
      link.addEventListener("click", event => {
        if (event.metaKey || event.ctrlKey || event.shiftKey || event.altKey) return;
        event.preventDefault();
        showCapture(link.pathname === "/emacs.png" ? "emacs" : "terminal");
        viewer.showModal();
      });
    });
    views.forEach(button => button.addEventListener("click", () => showCapture(button.dataset.view)));
    get("close-view").addEventListener("click", () => viewer.close());
    viewer.addEventListener("click", event => {
      if (event.target === viewer) viewer.close();
    });
  }

  const buttons = [...get("buffers").querySelectorAll("button")];
  const input = get("message");
  const lines = get("lines");
  const tell = text => { get("notice").textContent = text; };
  const incoming = [
    ["#clatter", "sol", "New build is up. Try the buffer switcher."],
    ["ada", "ada", "I saved a seat for you at the meetup."],
    ["#lisp", "pip", "The REPL is ready for the demo."],
    ["#clatter", "ada", "Works here. The unread markers survived the reconnect!"]
  ];
  let buffers, selected, online, queue, minutes;

  function append(name, nick, message, replay = false) {
    const b = buffers.get(name);
    const time = new Date(minutes++ * 60000).toISOString().slice(11, 16);
    b.history.push({time, nick, message, replay});
    if (b.history.length > 100) b.history.shift();
    if (name !== selected) b.unread++;
  }

  function render() {
    const b = buffers.get(selected);
    for (const button of buttons) {
      const name = button.dataset.name;
      const {unread} = buffers.get(name);
      button.textContent = unread ? `${name} (${unread})` : name;
      button.setAttribute("aria-pressed", name === selected);
    }
    get("topic").textContent = b.topic;
    get("buffer").textContent = `** ${selected} @ irc.example`;
    get("connection").textContent = online ? "Connected" : "Disconnected";
    get("toggle").textContent = online ? "Disconnect" : "Reconnect";
    get("queue").disabled = online || queue.length > incoming.length;
    input.disabled = input.form.querySelector("button").disabled = !online;
    input.value = b.draft;
    lines.replaceChildren();
    for (const {time, nick, message, replay} of b.history) {
      const row = document.createElement("div");
      const stamp = document.createElement("time");
      const who = document.createElement("strong");
      const text = document.createElement("span");
      stamp.textContent = time;
      who.textContent = nick;
      text.textContent = message;
      if (replay) row.className = "replay";
      row.append(stamp, who, text);
      lines.append(row);
    }
    lines.scrollTop = lines.scrollHeight;
  }

  function reset() {
    selected = "#clatter";
    minutes = 20 * 60 + 12;
    online = true;
    queue = [];
    buffers = new Map([
      ["#clatter", "Topic: IRC at home in Emacs"],
      ["#lisp", "Topic: Bring your favourite parentheses"],
      ["ada", "Private conversation with ada"]
    ].map(([name, topic]) => [name, {topic, history: [], draft: "", unread: 0}]));
    append("#clatter", "ada", "Evening! Anyone around for a quick test?");
    append("#clatter", "sol", "I'm here. Just rebuilt the client.");
    append("#clatter", "ada", "Try disconnecting. I'll keep talking while you're away.");
    append("#clatter", "sol", "The bouncer has the night shift.");
    append("#lisp", "pip", "Lightning talks tonight. Five minutes, one macro.");
    append("ada", "ada", "Hello guest! Are you coming to the meetup?");
    tell("Try /query ada or /join #lisp");
    render();
  }

  function select(name) {
    selected = name;
    buffers.get(name).unread = 0;
    render();
  }

  buttons.forEach(button => button.addEventListener("click", () => select(button.dataset.name)));
  input.addEventListener("input", () => { buffers.get(selected).draft = input.value; });
  input.form.addEventListener("submit", event => {
    event.preventDefault();
    const text = input.value.trim();
    if (!online || !text) return;
    const change = /^\/(?:join (#clatter|#lisp)|query (ada))$/i.exec(text);
    if (text.startsWith("/") && !change) {
      tell("Demo commands: /join #clatter, /join #lisp, /query ada");
      return;
    }
    buffers.get(selected).draft = "";
    if (change) {
      select((change[1] || change[2]).toLowerCase());
      tell(`Switched to ${selected}`);
    } else {
      append(selected, "guest", text);
      render();
      tell("Added to this simulated buffer only.");
    }
    input.focus();
  });
  get("queue").addEventListener("click", () => {
    queue.push(incoming[queue.length - 1]);
    get("queue").disabled = queue.length > incoming.length;
    tell(`${queue.length} queued at CLoak. Reconnect to read them.`);
  });
  get("toggle").addEventListener("click", () => {
    online = !online;
    if (!online) {
      // Always leave one missed line in the active buffer.
      queue = [[selected, selected === "#lisp" ? "pip" : "ada", "Testing playback. This arrived while you were away."]];
      tell("CLoak stayed online. 1 queued. Add more or reconnect.");
    } else {
      for (const message of queue) append(...message, true);
      tell(`Replayed ${queue.length} from CLoak. Look for the amber markers.`);
      queue = [];
    }
    render();
  });
  get("reset").addEventListener("click", reset);
  reset();
})();
