// Lean audio bridge for the Elm player.
//
// <pareto-audio> owns one HTMLAudioElement, Media Session, and remembered positions.
// Elm sets properties and renders the controls. Nothing is fetched before Elm sets src.

type Metadata = {
  title: string;
  artist: string;
  artwork: string;
};

type StateDetail = {
  src: string;
  currentTime: number;
  duration: number;
  paused: boolean;
  ended: boolean;
  playbackRate: number;
  volume: number;
  failed: boolean;
};

const POSITIONS_KEY = "pareto-audio-positions";
const MAX_POSITIONS = 200;
const SKIP_SECONDS = 15;
const TIME_EMIT_MS = 250;

function readPositions(): Record<string, number> {
  try {
    return JSON.parse(localStorage.getItem(POSITIONS_KEY) || "{}") || {};
  } catch {
    return {};
  }
}

function writePosition(src: string, seconds: number | null) {
  try {
    const positions = readPositions();
    delete positions[src];
    if (seconds !== null) positions[src] = Math.floor(seconds);
    const keys = Object.keys(positions);
    for (const key of keys.slice(0, Math.max(0, keys.length - MAX_POSITIONS))) delete positions[key];
    localStorage.setItem(POSITIONS_KEY, JSON.stringify(positions));
  } catch {
    // storage unavailable: playback works, the position is not kept
  }
}

class ParetoAudio extends HTMLElement {
  private audio: HTMLAudioElement | null = null;
  private currentSrc = "";
  private wantPlaying = false;
  private wantRate = 1;
  private wantVolume = 1;
  private seekId = 0;
  private appliedSeekId = 0;
  private seekTime = 0;
  private metadata: Metadata = { title: "", artist: "", artwork: "" };
  private failed = false;
  private lastSaved = 0;
  private lastEmit = 0;
  private restoreOnLoad: number | null = null;
  private syncQueued = false;

  set src(value: string) {
    const next = value || "";
    if (next === this.currentSrc) return;
    this.savePosition();
    this.currentSrc = next;
    this.failed = false;
    this.lastSaved = 0;
    this.restoreOnLoad = null;
    const audio = this.ensureAudio();
    if (!next) {
      audio.pause();
      audio.removeAttribute("src");
      audio.load();
      this.clearMediaSession();
      this.emit(true);
      return;
    }
    const remembered = readPositions()[next] || 0;
    this.restoreOnLoad = remembered > 5 ? remembered : null;
    audio.src = next;
    this.setMediaSession();
    this.scheduleSync();
  }

  get src(): string {
    return this.currentSrc;
  }

  set playing(value: boolean) {
    this.wantPlaying = Boolean(value);
    this.scheduleSync();
  }

  get playing(): boolean {
    return this.wantPlaying;
  }

  set playbackRate(value: number) {
    this.wantRate = Number(value) || 1;
    this.scheduleSync();
  }

  get playbackRate(): number {
    return this.wantRate;
  }

  set volume(value: number) {
    const next = Number(value);
    this.wantVolume = isFinite(next) ? Math.min(1, Math.max(0, next)) : 1;
    this.scheduleSync();
  }

  get volume(): number {
    return this.wantVolume;
  }

  set seek(value: { id?: number; time?: number } | null) {
    const id = value && typeof value.id === "number" ? value.id : 0;
    if (!id || id === this.seekId) return;
    this.seekId = id;
    this.seekTime = value && typeof value.time === "number" ? value.time : 0;
    this.scheduleSync();
  }

  set trackMetadata(value: Metadata | null) {
    this.metadata = {
      title: value?.title || "",
      artist: value?.artist || "",
      artwork: value?.artwork || "",
    };
    this.setMediaSession();
  }

  connectedCallback() {
    this.style.display = "none";
    this.setAttribute("aria-hidden", "true");
    window.addEventListener("pagehide", this.onPageHide);
  }

  disconnectedCallback() {
    window.removeEventListener("pagehide", this.onPageHide);
    this.savePosition();
  }

  private onPageHide = () => this.savePosition();

  private ensureAudio(): HTMLAudioElement {
    if (this.audio) return this.audio;
    const audio = new Audio();
    audio.preload = "metadata";
    audio.addEventListener("play", () => this.emit(true));
    audio.addEventListener("pause", () => {
      this.savePosition();
      this.emit(true);
    });
    audio.addEventListener("loadedmetadata", () => this.onLoadedMetadata());
    audio.addEventListener("durationchange", () => this.emit(true));
    audio.addEventListener("ratechange", () => this.emit(true));
    audio.addEventListener("volumechange", () => this.emit(true));
    audio.addEventListener("seeked", () => this.emit(true));
    audio.addEventListener("timeupdate", () => {
      if (this.currentSrc && Math.abs(audio.currentTime - this.lastSaved) >= 5) this.savePosition();
      this.emit(false);
    });
    audio.addEventListener("ended", () => {
      if (this.currentSrc) writePosition(this.currentSrc, null);
      this.wantPlaying = false;
      this.emit(true);
    });
    audio.addEventListener("error", () => {
      if (!this.currentSrc) return;
      this.failed = true;
      this.wantPlaying = false;
      this.emit(true);
    });
    this.audio = audio;
    return audio;
  }

  private scheduleSync() {
    if (this.syncQueued) return;
    this.syncQueued = true;
    queueMicrotask(() => {
      this.syncQueued = false;
      this.apply();
    });
  }

  private apply() {
    if (!this.currentSrc) return;
    const audio = this.ensureAudio();
    if (audio.playbackRate !== this.wantRate) audio.playbackRate = this.wantRate;
    if (audio.volume !== this.wantVolume) audio.volume = this.wantVolume;
    if (this.seekId && this.seekId !== this.appliedSeekId && isFinite(this.seekTime)) {
      this.appliedSeekId = this.seekId;
      const end = isFinite(audio.duration) ? audio.duration : this.seekTime;
      audio.currentTime = Math.min(end, Math.max(0, this.seekTime));
    }
    if (this.wantPlaying) {
      if (audio.paused) audio.play().catch(() => this.emit(true));
    } else if (!audio.paused) {
      audio.pause();
    }
    this.setMediaSession();
  }

  private onLoadedMetadata() {
    const audio = this.audio;
    if (!audio || !this.currentSrc) return;
    const remembered = this.restoreOnLoad;
    this.restoreOnLoad = null;
    if (remembered !== null && (!isFinite(audio.duration) || remembered < audio.duration - 5)) {
      audio.currentTime = remembered;
    }
    this.emit(true);
  }

  private savePosition() {
    if (!this.audio || !this.currentSrc || this.failed) return;
    this.lastSaved = this.audio.currentTime;
    if (this.audio.currentTime > 5) writePosition(this.currentSrc, this.audio.currentTime);
  }

  private emit(force: boolean) {
    const now = Date.now();
    if (!force && now - this.lastEmit < TIME_EMIT_MS) return;
    this.lastEmit = now;
    const audio = this.audio;
    const detail: StateDetail = {
      src: this.currentSrc,
      currentTime: audio ? audio.currentTime : 0,
      duration: audio && isFinite(audio.duration) ? audio.duration : 0,
      paused: !audio || audio.paused,
      ended: Boolean(audio && audio.ended),
      playbackRate: audio ? audio.playbackRate : this.wantRate,
      volume: audio ? audio.volume : this.wantVolume,
      failed: this.failed,
    };
    this.dispatchEvent(new CustomEvent("audiostate", { detail }));
    if ("mediaSession" in navigator) {
      navigator.mediaSession.playbackState = !this.currentSrc ? "none" : detail.paused ? "paused" : "playing";
    }
  }

  private setMediaSession() {
    if (!("mediaSession" in navigator) || !this.currentSrc) return;
    const session = navigator.mediaSession;
    session.metadata = new MediaMetadata({
      title: this.metadata.title,
      artist: this.metadata.artist,
      artwork: this.metadata.artwork ? [{ src: this.metadata.artwork }] : [],
    });
    const handlers: [MediaSessionAction, MediaSessionActionHandler][] = [
      ["play", () => {
        this.wantPlaying = true;
        this.audio?.play();
      }],
      ["pause", () => {
        this.wantPlaying = false;
        this.audio?.pause();
      }],
      ["seekbackward", (details) => this.skip(-(details.seekOffset || SKIP_SECONDS))],
      ["seekforward", (details) => this.skip(details.seekOffset || SKIP_SECONDS)],
      ["seekto", (details) => details.seekTime !== undefined && this.seekTo(details.seekTime)],
    ];
    for (const [action, handler] of handlers) {
      try {
        session.setActionHandler(action, handler);
      } catch {
        // action not supported by this browser
      }
    }
  }

  private skip(seconds: number) {
    if (!this.audio || !this.currentSrc) return;
    this.seekTo(this.audio.currentTime + seconds);
  }

  private seekTo(seconds: number) {
    if (!this.audio || !this.currentSrc) return;
    const end = isFinite(this.audio.duration) ? this.audio.duration : seconds;
    this.audio.currentTime = Math.min(end, Math.max(0, seconds));
  }

  private clearMediaSession() {
    if (!("mediaSession" in navigator)) return;
    navigator.mediaSession.metadata = null;
    navigator.mediaSession.playbackState = "none";
  }
}

if (!customElements.get("pareto-audio")) customElements.define("pareto-audio", ParetoAudio);
