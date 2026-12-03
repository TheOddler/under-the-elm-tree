(() => {
  const logs = document.createElement('div');
  const toggle = document.createElement('button');
  toggle.textContent = 'Logs';
  toggle.onclick = () => logs.style.display =
    logs.style.display === 'none' ? 'block' : 'none';

  // Add styling
  Object.assign(logs.style, {
    position: 'fixed',
    inset: '1rem',
    zIndex: 999,
    background: 'rgb(from DarkOliveGreen r g b / 0.8)',
    padding: '0.5rem',
    overflow: 'auto',
    font: '12px monospace',
    display: 'none', // hide by default
    borderRadius: '1rem',
    pointerEvents: "none",
  });

  Object.assign(toggle.style, {
    position: 'fixed',
    bottom: '1rem',
    right: '1rem',
    zIndex: 9999, // On top of the logs
    padding: '1rem',
    background: 'DarkOliveGreen',
    color: 'orange',
    borderRadius: '1rem'
  });

  // Add to document
  document.body.append(logs, toggle);

  for (const type of ['log', 'warn', 'error', 'info', 'debug', 'trace', 'dir', 'table']) {
    const original = console[type];
    console[type] = (...args) => {
      // Also call normal logs, useful on desktop
      original.apply(console, args);

      // Add log to my on-page console for mobile
      const line = document.createElement('div');
      const time = new Date().toLocaleTimeString();
      const msg = args.map(a => typeof a === 'object' ? JSON.stringify(a) : String(a)).join(' ');
      line.textContent = `${time} [${type}] ${msg}`;
      switch (type) {
        case 'error':
          line.style.color = 'orangered';
          break;
        case 'warn':
          line.style.color = 'orange';
          break;
        default:
          line.style.color = 'lightgreen';
      }
      logs.append(line);
    };
  }
})();
