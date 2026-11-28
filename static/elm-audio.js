// A web component that wraps the standard audio to add stuff to control it from Elm.

class ElmAudio extends HTMLElement {
  constructor() {
    super();
  }

  // Observe the standard audio-element attributes
  static get observedAttributes() {
    return ["controls", "autoplay", "loop", "muted", "preload"];
  }

  connectedCallback() {
    // Elm doesn't like us creating elements in the constructor, so we do it here
    if (!this.audio) {
      this.audio = document.createElement("audio");
      this.appendChild(this.audio);

      for (const attr of ElmAudio.observedAttributes) {
        this._syncAttribute(attr);
      }
    }
  }

  attributeChangedCallback(name, oldValue, newValue) {
    if (oldValue !== newValue) {
      this._syncAttribute(name);
    }
  }

  _syncAttribute(name) {
    if (!this.audio) return;

    if (this.hasAttribute(name)) {
      this.audio.setAttribute(name, this.getAttribute(name) ?? "");
    } else {
      this.audio.removeAttribute(name);
    }
  }

  set file(value) {
    if (!this.audio) return;

    this.audio.src = URL.createObjectURL(value);
    this.audio.play();
    console.log("file:", value);
  }
}

customElements.define("elm-audio", ElmAudio);
