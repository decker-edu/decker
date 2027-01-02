/**
 * Live captions of the speaker: the browser's speech recognition transcribes,
 * a separate window shows the text, and an optional caption server
 * (caption-server) passes it on to the audience.
 *
 * Needs the Web Speech API (Chrome, Edge, Safari).
 *
 * @author Sebastian Lukas Hauer
 */
import bwipjs from "../examiner/bwip.js";

// restart the recognition if it delivers nothing for this long (it sometimes
// stalls without an error); short speech pauses must not trigger it
const SILENCE_LIMIT = 10000;
const SILENCE_CHECK_INTERVAL = 2000;

// minimal time between two updates sent to the caption server
const UPDATE_INTERVAL = 250;

// after network errors, restart after 1, 2, 4, ... seconds, at most 16
const RETRY_DELAY = 1000;
const MAX_RETRY_DELAY = 16000;

// the microphone remembered by name, shared with the explain plugin
const MICROPHONE_KEY = "decker-microphone";

// how often to check whether a language pack download has finished
const LOCAL_POLL_INTERVAL = 30000;

// errors of on-device recognition after which the server recognition is used
const LOCAL_FALLBACK_ERRORS = ["language-not-supported", "service-not-allowed"];

/** Icons telling where speech is recognized, in the start dialog */
const STATUS_ICONS = {
  available: "fa-laptop",
  downloadable: "fa-cloud",
  downloading: "fa-cloud-arrow-down",
  unavailable: "fa-cloud",
  unknown: "fa-circle-question"
};


let localization;

let SpeechRecognitionImpl = undefined;

/* Check if feature is available
 * Usage tutorial: https://developer.mozilla.org/en-US/docs/Web/API/Web_Speech_API/Using_the_Web_Speech_API */
if (
  !!window.SpeechRecognition ||
  !(typeof webkitSpeechRecognition === "undefined")
) {
  SpeechRecognitionImpl = window.SpeechRecognition || webkitSpeechRecognition;
}

// Language tag for the speech recognition from "de-DE", "de", "deu" or a
// language name ("Deutsch", "German", "English", ...); undefined if unknown.
function getLanguageCode(string) {
  string = String(string).trim();
  // two letters: already a language code
  if (/^[a-z]{2}$/i.test(string)) {
    return string.toLowerCase();
  }
  // BCP 47 language tag
  if (/^[a-z]{2}-[a-z]{2}$/i.test(string)) {
    return string;
  }
  switch (string.toLowerCase()) {
    case "deu":
    case "deutsch":
    case "german":
      return "de-DE";
    case "eng":
    case "englisch":
    case "english":
      return "en-GB";
  }
  return undefined;
}

// errors after which restarting the recognition cannot help
const FATAL_ERRORS = [
  "not-allowed",
  "service-not-allowed",
  "audio-capture",
  "language-not-supported"
];

/**
 * Plugin class to be registered so the activation-(decker-)button is at the right place.
 */
class LiveCaptioning {
  constructor(reveal) {
    this.reveal = reveal;

    this.record_button = document.createElement("button");
    this.record_button.className = "fa-button fas fa-closed-captioning";
    this.record_button.title = localization.start_captioning;
    this.record_button.setAttribute(
      "aria-label",
      localization.start_captioning
    );
    this.position = "TOP_RIGHT";

    this.record_button.addEventListener("click", () => this.toggleCaptioning());

    this.captioning = false;
    this.speechRecog = undefined;
    this.connection = undefined;

    this.defibrilator = undefined; // restarts a recognition that stalls
    this.lastEvent = undefined;

    // recognized text that is not final yet
    this.interimText = undefined;

    // requests to the caption server, sent one after another; an update
    // waiting to be sent ({ text }) takes newer text
    this.serverQueue = Promise.resolve();
    this.pendingUpdate = undefined;

    // the chosen microphone; undefined: the browser's default
    this.audioTrack = undefined;

    // on-device recognition: the language whose pack is ready for this site,
    // the running install, and the check for a download started earlier
    this.localReady = undefined;
    this.localInstall = undefined;
    this.localPoll = undefined;

    // consecutive network errors, and the pending delayed restart
    this.networkFailures = 0;
    this.restartTimer = undefined;

    this.popup = undefined;
    window.addEventListener("pagehide", () => this.popup?.close());
    // back online: no need to wait for the delayed restart
    window.addEventListener("online", () => {
      if (this.restartTimer) this.restart();
    });
  }

  isCaptioning() {
    return this.captioning;
  }

  /**
   * Asks for consent, telling where the speech will be recognized, and lets
   * the user pick the microphone (where the browser supports it).
   * @param {string} status on-device availability (localStatus)
   * @returns the chosen microphone ({ deviceId, label }, deviceId "" for the
   *   default), or undefined if the user declined
   */
  async askPermission(status) {
    const options = [
      { text: localization.start, value: "ACCEPT" },
      { text: localization.abort, value: "ABORT" }
    ];
    const content = document.createElement("div");
    content.className = "live-captioning-start";

    // where the speech is recognized
    const where = document.createElement("p");
    where.className = "live-captioning-where";
    const showStatus = (status) => {
      const icon = document.createElement("i");
      icon.className = `fas ${STATUS_ICONS[status] ?? STATUS_ICONS.unknown}`;
      icon.setAttribute("aria-hidden", "true");
      const text = document.createElement("span");
      text.textContent =
        localization.recognition[status] ?? localization.recognition.unknown;
      where.replaceChildren(icon, text);
    };
    showStatus(status);
    content.append(where);
    if (status === "downloadable") {
      where.append(this.installButton(showStatus));
    }

    const select = await this.microphoneSelect();
    if (select) {
      const label = document.createElement("label");
      label.className = "live-captioning-microphone";
      label.append(localization.microphone, select);
      content.append(label);
    }

    const disclaimer = document.createElement("p");
    disclaimer.className = "live-captioning-disclaimer";
    disclaimer.textContent = localization.disclaimer;
    content.append(disclaimer);

    const choice = await window.showQuestionDialog(
      localization.start_title,
      content,
      options
    );
    if (choice.submit !== "ACCEPT") return undefined;
    const deviceId = choice.microphone ?? "";
    const label = select?.selectedOptions[0]?.dataset.label ?? "";
    return { deviceId, label };
  }

  /**
   * A button that installs the language pack for on-device recognition. It
   * needs a click of its own: install() and opening the caption window both
   * consume the user activation of a click.
   * @param {function} showStatus shows where speech is recognized
   */
  installButton(showStatus) {
    const lang = this.recognitionLanguage();
    const button = document.createElement("button");
    button.type = "button";
    button.className = "multi-dialog-button live-captioning-install";
    button.textContent = localization.install_local;
    button.addEventListener("click", () => {
      // keyboard users continue with Start
      button
        .closest("dialog")
        ?.querySelector(".multi-dialog-buttons button")
        ?.focus();
      button.disabled = true;
      button.textContent = localization.installing_local;
      this.installLocal(lang).then((installed) => {
        if (installed) {
          showStatus("available");
        } else {
          button.textContent = localization.install_failed;
        }
      });
    });
    return button;
  }

  /**
   * Installs the language pack (needs a user gesture); once ready, running
   * captions switch to on-device recognition.
   * @returns a promise whether it was installed
   */
  installLocal(lang) {
    console.info("[LIVE CAPTIONING] installing on-device recognition", lang);
    this.localInstall ??= SpeechRecognitionImpl.install({
      langs: [lang],
      processLocally: true
    })
      .then((installed) => {
        if (installed) {
          this.switchToLocal(lang);
        } else {
          console.warn(
            "[LIVE CAPTIONING] on-device recognition not installed",
            lang
          );
        }
        return installed;
      })
      .catch((error) => {
        console.warn("[LIVE CAPTIONING]", error);
        return false;
      })
      .finally(() => {
        this.localInstall = undefined;
      });
    return this.localInstall;
  }

  /**
   * Uses on-device recognition from now on: restarts running captions with
   * it, the next start uses it anyway.
   */
  switchToLocal(lang) {
    this.localReady = lang;
    clearInterval(this.localPoll);
    this.localPoll = undefined;
    const recognition = this.speechRecog;
    if (!this.captioning || !recognition || recognition.processLocally) return;
    this.setLocal(lang);
    // restart with it (handleEnd)
    recognition.abort();
  }

  /**
   * A select with the microphones, the remembered one preselected; undefined
   * if the browser cannot use a chosen microphone for speech recognition.
   * Device names are only known after the microphone permission was granted,
   * until then there is only the default.
   */
  async microphoneSelect() {
    // start(audioTrack) came before on-device recognition (Chrome 135/139)
    if (
      !("processLocally" in SpeechRecognitionImpl.prototype) ||
      !navigator.mediaDevices?.enumerateDevices
    ) {
      return undefined;
    }
    const select = document.createElement("select");
    select.name = "microphone";
    select.add(new Option(localization.default_microphone, ""));
    let remembered = null;
    try {
      remembered = localStorage.getItem(MICROPHONE_KEY);
    } catch {}
    try {
      const devices = await navigator.mediaDevices.enumerateDevices();
      for (const device of devices) {
        // "default" and "communications" duplicate real devices
        if (
          device.kind !== "audioinput" ||
          !device.label ||
          device.deviceId === "default" ||
          device.deviceId === "communications"
        ) {
          continue;
        }
        const option = new Option(device.label, device.deviceId);
        option.dataset.label = device.label;
        option.selected = device.label === remembered;
        select.add(option);
      }
    } catch (error) {
      console.warn("[LIVE CAPTIONING]", error);
    }
    return select;
  }

  /**
   * Opens the chosen microphone with echo cancellation and noise suppression;
   * the default microphone is left to the speech recognition.
   */
  async openMicrophone({ deviceId, label }) {
    try {
      if (label) localStorage.setItem(MICROPHONE_KEY, label);
    } catch {}
    if (!deviceId) return;
    try {
      const stream = await navigator.mediaDevices.getUserMedia({
        audio: {
          deviceId: { exact: deviceId },
          echoCancellation: true,
          noiseSuppression: true,
          autoGainControl: true
        }
      });
      this.audioTrack = stream.getAudioTracks()[0];
      // unplugged: continue with the default microphone
      this.audioTrack.addEventListener("ended", () => {
        console.warn("[LIVE CAPTIONING] microphone gone, using the default");
        this.releaseMicrophone();
        if (this.captioning) this.speechRecog.abort();
      });
    } catch (error) {
      console.warn("[LIVE CAPTIONING] using the default microphone", error);
      this.audioTrack = undefined;
    }
  }

  /**
   * Starts the recognition, with the chosen microphone if there is one.
   */
  startRecognition() {
    if (this.audioTrack?.readyState === "live") {
      try {
        this.speechRecog.start(this.audioTrack);
        return;
      } catch (error) {
        if (error.name === "InvalidStateError") throw error;
        // no start(audioTrack) after all
        console.warn("[LIVE CAPTIONING] using the default microphone", error);
        this.releaseMicrophone();
      }
    }
    this.speechRecog.start();
  }

  releaseMicrophone() {
    this.audioTrack?.stop();
    this.audioTrack = undefined;
  }

  /**
   * Sets up the speech recognition of the browser and starts it. Also opens
   * a new window to present the recognized text in.
   */
  async startCaptioning() {
    const lang = this.recognitionLanguage();
    const status = await this.localStatus(lang);
    const microphone = await this.askPermission(status);
    if (!microphone) {
      return;
    }
    this.speechRecog = new SpeechRecognitionImpl();
    this.speechRecog.continuous = true;
    this.speechRecog.interimResults = true;
    if (lang) this.speechRecog.lang = lang;
    this.speechRecog.onstart = () => this.handleStart();
    this.speechRecog.onresult = (event) => this.handleResult(event);
    this.speechRecog.onerror = (event) => this.handleError(event);
    this.speechRecog.onend = () => this.handleEnd();
    this.useLocalRecognition(status, lang);

    // the caption window; closing it does not stop captioning, other clients
    // might be listening
    const page = new URL("live-captioning.html", import.meta.url);
    page.search = Date.now(); // prevent caching
    this.popup = window.open(
      page,
      "decker-captioning",
      "width=1920,height=1080"
    );

    // after opening the window, which needs the click on Accept
    await this.openMicrophone(microphone);

    let backend = window.Decker.meta["caption-server"];
    if (backend) {
      try {
        const response = await fetch(backend + "/api/session", {
          method: "POST"
        });
        const json = await response.json();
        if (json.session && json.token) {
          this.connection = json;
          if (!this.connection.server) {
            this.connection.server = backend;
          }
          this.connection.cors =
            window.location.origin !== new URL(this.connection.server).origin
              ? "cors"
              : "same-origin";
          this.showQRCode();
        }
      } catch (error) {
        console.error(error);
      }
    }

    this.startRecognition();
    this.captioning = true;
    this.record_button.classList.add("recording");
    this.record_button.title = localization.stop_captioning;
    this.record_button.setAttribute("aria-label", localization.stop_captioning);
  }

  /**
   * The language to recognize: the configured one, else the deck's or the
   * browser's (on-device language packs are per region, e.g. "de-DE").
   */
  recognitionLanguage() {
    const configured = Decker.meta["speech-recognition-language"];
    let lang;
    if (configured) {
      lang = getLanguageCode(configured);
      if (!lang) {
        console.error(
          "[LIVE CAPTIONING] 'speech-recognition-language' specified but unable to discern valid language code from it."
        );
      }
    }
    lang ||= document.documentElement.lang || navigator.language;
    if (/^[a-z]{2}$/i.test(lang) && navigator.language.startsWith(lang)) {
      return navigator.language;
    }
    return lang;
  }

  /**
   * Whether the language can be recognized on the device: "available",
   * "downloadable", "downloading" or "unavailable"; "unknown" if the browser
   * does not tell. Uses the browser's default model: on German read speech,
   * Chrome's default model was as accurate as its server recognition.
   */
  async localStatus(lang) {
    const Recognition = SpeechRecognitionImpl;
    if (
      typeof Recognition.available !== "function" ||
      !("processLocally" in Recognition.prototype)
    ) {
      return "unknown";
    }
    try {
      return await Recognition.available({
        langs: [lang],
        processLocally: true
      });
    } catch (error) {
      console.warn("[LIVE CAPTIONING]", error);
      return "unknown";
    }
  }

  /**
   * Switches the recognition to the device.
   */
  setLocal(lang) {
    this.speechRecog.lang = lang;
    this.speechRecog.processLocally = true;
    console.info("[LIVE CAPTIONING] on-device recognition", lang);
  }

  /**
   * Uses on-device recognition, where the browser offers it for the language:
   * no audio goes to a server, no network stalls. If the language pack first
   * needs to be downloaded, the server recognition runs until it is installed.
   */
  useLocalRecognition(status, lang) {
    if (status === "available" || this.localReady === lang) {
      this.setLocal(lang);
    } else if (status === "downloading" && !this.localInstall) {
      // a download started before (e.g. before reloading): check now and then
      clearInterval(this.localPoll);
      this.localPoll = setInterval(async () => {
        if ((await this.localStatus(lang)) === "available") {
          this.switchToLocal(lang);
        }
      }, LOCAL_POLL_INTERVAL);
    }
  }

  /**
   * QR code and link of the caption session, for the audience.
   */
  sessionElement() {
    const url = `${this.connection.server}/session/${this.connection.session}`;
    const container = document.createElement("div");
    container.className = "live-captioning-session";
    const qrcode = document.createElement("canvas");
    bwipjs.toCanvas(qrcode, {
      bcid: "qrcode",
      text: url,
      scale: 10,
      includetext: false,
      eclevel: "L",
      // dark on white with a quiet zone, also on dark slides
      backgroundcolor: "FFFFFF",
      padding: 8
    });
    container.appendChild(qrcode);
    const link = document.createElement("a");
    link.textContent = url;
    link.href = url;
    link.target = "_blank";
    container.appendChild(link);
    return container;
  }

  showQRCode() {
    return window.showInfoDialog(
      localization.qrcode_message,
      this.sessionElement()
    );
  }

  /**
   * Asks whether to stop, showing the session QR code if there is a caption
   * server.
   */
  showAbort() {
    const content = this.connection ? this.sessionElement() : null;
    let options = [
      { text: localization.stop, value: "true" },
      { text: localization.abort, value: "false" }
    ];
    return window.showWarningDialog(localization.stop_title, content, options);
  }

  /**
   * Stops the captioning and closes the popup if available.
   */
  stopCaptioning() {
    this.captioning = false;
    this.releaseMicrophone();
    clearInterval(this.localPoll);
    this.localPoll = undefined;
    clearTimeout(this.restartTimer);
    this.restartTimer = undefined;
    this.networkFailures = 0;

    this.speechRecog.stop();
    this.finalizeInterim();
    if (this.popup) {
      this.popup.close();
      this.popup = undefined;
    }
    this.connection = undefined;
    this.record_button.classList.remove("recording");
    this.record_button.title = localization.start_captioning;
    this.record_button.setAttribute(
      "aria-label",
      localization.start_captioning
    );
  }

  toggleCaptioning() {
    if (!this.captioning) {
      this.startCaptioning();
    } else {
      this.showAbort().then((data) => {
        if (data && data.submit === "true") {
          this.stopCaptioning();
        }
      });
    }
  }

  handleStart() {
    this.lastEvent = Date.now();
    this.defibrilator = setInterval(
      () => this.defibrilate(),
      SILENCE_CHECK_INTERVAL
    );
    this.postToPopup({ type: "status", value: "start" });
  }

  /**
   * Sends a message to the caption window, if it is still open.
   */
  postToPopup(message) {
    if (this.popup && !this.popup.closed) {
      this.popup.postMessage(JSON.stringify(message));
    }
  }

  /**
   * Aborts the recognition if no data came in for a while; handleEnd() then
   * restarts it.
   */
  defibrilate() {
    if (Date.now() - this.lastEvent > SILENCE_LIMIT) {
      this.speechRecog.abort();
    }
  }

  /**
   * Finalizes final results and shows the not yet final ones. No confidence
   * filter: a dropped final result would leave its interim text behind.
   * @param {*} event
   */
  handleResult(event) {
    this.lastEvent = Date.now();
    this.networkFailures = 0;
    let interim = "";
    for (let i = event.resultIndex; i < event.results.length; i++) {
      const result = event.results[i];
      if (result.isFinal) {
        this.finalizeCaptionContent(result[0].transcript);
      } else {
        interim += result[0].transcript;
      }
    }
    this.interimText = interim || undefined;
    this.updateCaptionContent(interim);
  }

  /**
   * Finalizes text that was still interim when the recognition ended.
   */
  finalizeInterim() {
    const text = this.interimText;
    this.interimText = undefined;
    this.finalizeCaptionContent(text);
  }

  /**
   * Finalizes the current text and logs the error. Falls back from on-device
   * to server recognition, delays the restart after network errors, and stops
   * captioning with a message if restarting cannot help (e.g. no access to
   * the microphone).
   * @param {*} event
   */
  handleError(event) {
    if (event.error === "aborted" || event.error === "no-speech") return;
    console.error("[LIVE CAPTIONING]", event.error, event.message);
    this.postToPopup({ type: "status", value: "inactive" });
    this.finalizeInterim();
    if (
      this.speechRecog.processLocally &&
      LOCAL_FALLBACK_ERRORS.includes(event.error)
    ) {
      console.info("[LIVE CAPTIONING] falling back to server recognition");
      this.speechRecog.processLocally = false;
      return;
    }
    if (event.error === "network") {
      this.networkFailures++;
      return;
    }
    if (this.audioTrack && event.error === "audio-capture") {
      console.warn("[LIVE CAPTIONING] microphone failed, using the default");
      this.releaseMicrophone();
      return;
    }
    if (FATAL_ERRORS.includes(event.error) && this.captioning) {
      this.stopCaptioning();
      const message = document.createElement("p");
      message.textContent =
        localization.errors[event.error] ?? localization.errors.default;
      window.showErrorDialog(localization.error_title, message);
    }
  }

  /**
   * Finalizes the current text and restarts the recognition if we still
   * want to caption, after network errors with a growing delay.
   */
  handleEnd() {
    clearInterval(this.defibrilator);
    this.finalizeInterim();
    if (!this.captioning) return;
    if (this.networkFailures > 0) {
      const delay = Math.min(
        MAX_RETRY_DELAY,
        RETRY_DELAY * 2 ** (this.networkFailures - 1)
      );
      clearTimeout(this.restartTimer);
      this.restartTimer = setTimeout(() => this.restart(), delay);
    } else {
      this.restart();
    }
  }

  /**
   * Starts the recognition again, unless captioning was stopped meanwhile.
   */
  restart() {
    clearTimeout(this.restartTimer);
    this.restartTimer = undefined;
    if (!this.captioning) return;
    try {
      this.startRecognition();
    } catch (error) {
      // still running (InvalidStateError): nothing to restart
      console.warn("[LIVE CAPTIONING]", error);
    }
  }

  /**
   * Sends text to the caption server, if there is one. Errors are logged.
   */
  async postToServer(connection, kind, text) {
    const { server, session, token, cors } = connection;
    try {
      await fetch(`${server}/api/session/${session}/${kind}`, {
        mode: cors,
        method: "POST",
        headers: { "Content-Type": "application/json" },
        body: JSON.stringify({ token, text })
      });
    } catch (error) {
      console.error("[LIVE CAPTIONING]", error);
    }
  }

  /**
   * Shows text that is not final yet, in the caption window and on the
   * caption server (at most every UPDATE_INTERVAL, newer text replaces an
   * update that is still waiting).
   * @param {*} text
   */
  updateCaptionContent(text) {
    if (!text) return;
    this.postToPopup({ type: "update", text: text });
    const connection = this.connection;
    if (!connection) return;
    if (this.pendingUpdate) {
      this.pendingUpdate.text = text;
      return;
    }
    const update = { text };
    this.pendingUpdate = update;
    this.serverQueue = this.serverQueue.then(async () => {
      // dropped if final text came in meanwhile
      if (this.pendingUpdate !== update) return;
      this.pendingUpdate = undefined;
      await this.postToServer(connection, "update", update.text);
      await new Promise((resolve) => setTimeout(resolve, UPDATE_INTERVAL));
    });
  }

  /**
   * Finalizes text, in the caption window and on the caption server (after
   * the requests before it; it replaces an update that is still waiting).
   * @param {*} text
   */
  finalizeCaptionContent(text) {
    if (!text) return;
    this.postToPopup({ type: "final", text: text });
    const connection = this.connection;
    if (!connection) return;
    this.pendingUpdate = undefined;
    this.serverQueue = this.serverQueue.then(() =>
      this.postToServer(connection, "final", text)
    );
  }

  addCCButton() {
    let anchors = this.reveal.getPlugin("ui-anchors");
    if (anchors) {
      anchors.placeButton(this.record_button, this.position);
    }
  }

  removeCCButton() {
    this.record_button.remove();
  }
}

const plugin = () => {
  return {
    id: "live-captioning",
    init(reveal) {
      if (!SpeechRecognitionImpl) {
        console.error("SpeechRecognition not available in this browser.");
        return;
      }

      localization = {
        start_captioning: "Start Live Captioning",
        stop_captioning: "Stop Live Captioning",
        start: "Start",
        start_title: "Start live captioning?",
        stop: "Stop Captioning",
        stop_title: "Stop live captioning?",
        abort: "Cancel",
        qrcode_message: "Live Captioning",
        microphone: "Microphone",
        default_microphone: "Default microphone",
        install_local: "Install language pack",
        installing_local: "Installing … until then, the server is used",
        install_failed: "The language pack could not be installed",
        recognition: {
          available:
            "The speech is recognized on this device: no audio leaves your computer.",
          downloadable:
            "The speech is recognized on a server of your browser's vendor: the audio is sent there. Recognition on this device needs a language pack:",
          downloading:
            "The speech is recognized on a server of your browser's vendor, until the language pack for recognition on this device is downloaded.",
          unavailable:
            "The speech is recognized on a server of your browser's vendor: the audio is sent there.",
          unknown:
            "Your browser does not tell whether the speech is recognized on this device or on a server."
        },
        error_title: "Live captioning stopped",
        errors: {
          "not-allowed": "The browser has no access to the microphone.",
          "audio-capture": "No microphone was found.",
          "service-not-allowed":
            "The speech recognition of the browser is not available.",
          "language-not-supported":
            "The speech recognition does not support the language of this deck (speech-recognition-language).",
          default: "The speech recognition failed."
        },
        disclaimer:
          "Decker uses the speech recognition of your browser and has no influence on how the browser or its vendor processes the audio."
      };
      let lang = Decker.uiLanguage();
      if (lang === "de") {
        localization = {
          start_captioning: "Live-Untertitelung aktivieren",
          stop_captioning: "Live-Untertitelung stoppen",
          start: "Starten",
          start_title: "Live-Untertitelung starten?",
          stop: "Untertitelung beenden",
          stop_title: "Untertitelung beenden?",
          abort: "Abbrechen",
          qrcode_message: "Live-Untertitel",
          microphone: "Mikrofon",
          default_microphone: "Standard-Mikrofon",
          install_local: "Sprachpaket installieren",
          installing_local: "Wird installiert … bis dahin wird der Server genutzt",
          install_failed: "Das Sprachpaket konnte nicht installiert werden",
          recognition: {
            available:
              "Die Sprache wird auf diesem Gerät erkannt: Es verlassen keine Audiodaten Ihren Computer.",
            downloadable:
              "Die Sprache wird auf einem Server Ihres Browser-Herstellers erkannt: Die Audiodaten werden dorthin gesendet. Für die Erkennung auf diesem Gerät wird ein Sprachpaket benötigt:",
            downloading:
              "Die Sprache wird auf einem Server Ihres Browser-Herstellers erkannt, bis das Sprachpaket für die Erkennung auf diesem Gerät heruntergeladen ist.",
            unavailable:
              "Die Sprache wird auf einem Server Ihres Browser-Herstellers erkannt: Die Audiodaten werden dorthin gesendet.",
            unknown:
              "Ihr Browser gibt nicht an, ob die Sprache auf diesem Gerät oder auf einem Server erkannt wird."
          },
          error_title: "Live-Untertitelung beendet",
          errors: {
            "not-allowed": "Der Browser hat keinen Zugriff auf das Mikrofon.",
            "audio-capture": "Es wurde kein Mikrofon gefunden.",
            "service-not-allowed":
              "Die Spracherkennung des Browsers ist nicht verfügbar.",
            "language-not-supported":
              "Die Spracherkennung unterstützt die Sprache dieses Foliensatzes nicht (speech-recognition-language).",
            default: "Die Spracherkennung ist fehlgeschlagen."
          },
          disclaimer:
            "Decker nutzt die Spracherkennung Ihres Browsers und hat keinen Einfluss darauf, wie der Browser oder dessen Hersteller die Audiodaten verarbeitet."
        };
      }

      const instance = new LiveCaptioning(reveal);

      reveal.addEventListener("ready", () => {
        Decker.addPresenterModeListener((on) => {
          if (on) {
            instance.addCCButton();
          } else {
            instance.removeCCButton();
          }
        });
      });
    }
  };
};

export default plugin;
