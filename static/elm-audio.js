// A web component that wraps the standard audio to add stuff to control it from Elm.
// I expect elm to add a child audio element.

class ElmAudio extends HTMLElement {
  constructor() {
    super();
  }

  set file(value) {
    const audio = this.querySelector("audio");
    console.log(audio, ".file(", value, ")");
    if (!audio) return;

    const oldSrc = audio.src;
    const newSrc = URL.createObjectURL(value);
    if (newSrc === oldSrc) return;

    if (oldSrc) {
      URL.revokeObjectURL(audio.src);
    }
    if (newSrc) {
      audio.src = newSrc;
    }
  }
}

customElements.define("elm-audio", ElmAudio);
