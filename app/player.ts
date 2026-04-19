// Web Audio MIDI player using smplr's Soundfont sampler. Loads the
// FluidR3_GM acoustic grand piano on first play and reuses it for the rest
// of the session.

import { Soundfont } from "smplr";
import { eventsToIntervals, type SequencedEvent } from "@dsl/core";

export type PlayHandlers = {
  onProgress?: (elapsedSeconds: number, totalSeconds: number) => void;
  onEnded?: () => void;
  onLoadingChange?: (loading: boolean) => void;
};

export class MidiPlayer {
  private ctx: AudioContext | null = null;
  private piano: Soundfont | null = null;
  private pianoLoading: Promise<Soundfont> | null = null;
  private playing = false;
  private stopRequested = false;
  private startTime = 0;
  private duration = 0;
  private rafId = 0;
  private handlers: PlayHandlers = {};
  // Per-note StopFns returned by `Soundfont.start()`. We must keep these and
  // call them on stop, because `Soundfont.stop()` only reaches voices that
  // have already been instantiated by smplr's scheduler — it does NOT cancel
  // notes still sitting in the scheduler queue. The closure returned by
  // `start()`, by contrast, cancels both.
  private noteStops: Array<(time?: number) => void> = [];

  isPlaying(): boolean {
    return this.playing;
  }

  async play(
    events: SequencedEvent[],
    ticksPerBeat: number,
    microsecondsPerBeat: number,
    handlers: PlayHandlers = {},
  ): Promise<void> {
    // Cancel any in-flight playback but keep the AudioContext + Soundfont
    // alive so we don't re-download samples on every press.
    this.stop({ silent: true });
    this.handlers = handlers;
    this.stopRequested = false;

    if (!this.ctx) {
      const Ctor =
        window.AudioContext ||
        (window as unknown as { webkitAudioContext: typeof AudioContext })
          .webkitAudioContext;
      this.ctx = new Ctor();
    }
    if (this.ctx.state === "suspended") await this.ctx.resume();

    // Lazily build (and cache) the soundfont. Concurrent play() calls will
    // share the same in-flight load promise.
    if (!this.piano) {
      handlers.onLoadingChange?.(true);
      this.pianoLoading ??= (async () => {
        const sf = new Soundfont(this.ctx!, {
          instrument: "acoustic_grand_piano",
        });
        await sf.load;
        return sf;
      })();
      try {
        this.piano = await this.pianoLoading;
      } finally {
        this.pianoLoading = null;
        handlers.onLoadingChange?.(false);
      }
    }

    // The user may have clicked stop while we were loading the soundfont.
    if (this.stopRequested) return;

    const secondsPerTick = microsecondsPerBeat / 1_000_000 / ticksPerBeat;
    const t0 = this.ctx.currentTime + 0.08;
    this.startTime = t0;

    const intervals = eventsToIntervals(events);

    // Compute the total duration up front so the progress UI can start
    // counting immediately, even before every note has been scheduled.
    let endTime = t0;
    for (const iv of intervals) {
      const when = t0 + iv.start * secondsPerTick;
      const dur = Math.max(0.001, (iv.end - iv.start) * secondsPerTick);
      if (when + dur > endTime) endTime = when + dur;
    }
    this.duration = endTime - t0;
    this.playing = true;
    this.tick();

    // Schedule in chunks, yielding between batches so the main thread
    // stays responsive for transforms that produce tens of thousands of
    // intervals (e.g. flicker with a small period).
    const CHUNK_SIZE = 500;
    for (let i = 0; i < intervals.length; i += CHUNK_SIZE) {
      if (this.stopRequested) return;
      const batchEnd = Math.min(i + CHUNK_SIZE, intervals.length);
      for (let j = i; j < batchEnd; j++) {
        const iv = intervals[j];
        const when = t0 + iv.start * secondsPerTick;
        const dur = Math.max(0.001, (iv.end - iv.start) * secondsPerTick);
        const stopFn = this.piano.start({
          note: iv.note,
          time: when,
          velocity: iv.velocity,
          duration: dur,
        });
        this.noteStops.push(stopFn);
      }
      if (batchEnd < intervals.length) {
        await new Promise<void>((r) => setTimeout(r, 0));
      }
    }
  }

  stop(opts: { silent?: boolean } = {}): void {
    cancelAnimationFrame(this.rafId);
    this.rafId = 0;
    this.stopRequested = true;
    // Call every per-note StopFn from the current session. This both
    // cancels notes still queued in smplr's scheduler AND stops voices
    // that have already started — `Soundfont.stop()` only does the latter.
    for (const fn of this.noteStops) {
      try {
        fn();
      } catch {
        // Voice may already have ended naturally; ignore.
      }
    }
    this.noteStops = [];
    // Belt and suspenders: also call the instrument's broad stop, in case
    // any voice slipped through (e.g. registered without a stopFn we tracked).
    if (this.piano) this.piano.stop();
    const wasPlaying = this.playing;
    this.playing = false;
    const onEnded = this.handlers.onEnded;
    if (wasPlaying && !opts.silent) onEnded?.();
  }

  // Free the AudioContext entirely. Use this on unmount.
  destroy(): void {
    this.stop({ silent: true });
    if (this.piano) {
      this.piano.disconnect();
      this.piano = null;
    }
    if (this.ctx) {
      void this.ctx.close();
      this.ctx = null;
    }
  }

  private tick = (): void => {
    if (!this.ctx || !this.playing) return;
    const elapsed = this.ctx.currentTime - this.startTime;
    if (elapsed >= this.duration) {
      this.handlers.onProgress?.(this.duration, this.duration);
      this.stop();
      return;
    }
    if (elapsed >= 0) this.handlers.onProgress?.(elapsed, this.duration);
    this.rafId = requestAnimationFrame(this.tick);
  };
}
