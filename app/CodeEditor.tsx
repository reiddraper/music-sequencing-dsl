"use client";

// Tiny editable code view: a transparent <textarea> layered on top of a
// syntax-highlighted <pre>. Both share font, font-size, line-height, and
// padding so the textarea's caret/selection align with the rendered tokens
// underneath. ~150 lines, no editor library.

import { useEffect, useRef, type ReactNode } from "react";
import { flushSync } from "react-dom";

const ACCENT = "#117a3d";
const INK = "#0a0a0a";
const MUTED = "#737373";

const KEYWORDS = new Set([
  "function",
  "return",
  "export",
  "default",
  "const",
  "let",
  "var",
  "if",
  "else",
  "for",
  "while",
  "new",
  "true",
  "false",
  "null",
  "undefined",
]);

// Find the index of the first `//` that begins a line comment, skipping
// occurrences inside string literals. Returns -1 if there isn't one. This
// is the naive `indexOf("//")` fix: a minimal state machine that tracks
// whether the cursor is inside a `"`, `'`, or `` ` `` string, honoring
// backslash escapes. It doesn't handle template-literal interpolations or
// regex literals — those are rare enough in our one-page DSL that the
// simple version is worth the tradeoff.
function findLineCommentStart(line: string): number {
  let quote: '"' | "'" | "`" | null = null;
  for (let i = 0; i < line.length; i++) {
    const c = line[i];
    if (quote) {
      if (c === "\\") {
        i++; // skip the escaped char
        continue;
      }
      if (c === quote) quote = null;
      continue;
    }
    if (c === '"' || c === "'" || c === "`") {
      quote = c;
      continue;
    }
    if (c === "/" && line[i + 1] === "/") return i;
  }
  return -1;
}

// Render a single line of source as React nodes. Comments first; otherwise
// run the same tokenizer the original mockup used.
function renderLine(line: string): ReactNode {
  // Comment that starts the line (allowing leading whitespace).
  const m = line.match(/^(\s*)(\/\/.*)$/);
  if (m) {
    return (
      <>
        {m[1]}
        <span style={{ color: MUTED }}>{m[2]}</span>
      </>
    );
  }
  // Comment after some code — but only if `//` is not inside a string.
  const ci = findLineCommentStart(line);
  if (ci > 0) {
    return (
      <>
        {tokenize(line.slice(0, ci))}
        <span style={{ color: MUTED }}>{line.slice(ci)}</span>
      </>
    );
  }
  return tokenize(line);
}

function tokenize(src: string): ReactNode {
  // Split on whitespace and a small punctuation set; spans become token-coloured.
  const parts = src.split(/(\s+|[(){}\[\].,;])/);
  return parts.map((p, i) => {
    if (KEYWORDS.has(p)) {
      return (
        <span key={i} style={{ color: ACCENT, fontWeight: 500 }}>
          {p}
        </span>
      );
    }
    if (/^[+\-]?\d/.test(p)) {
      return (
        <span key={i} style={{ color: ACCENT }}>
          {p}
        </span>
      );
    }
    if (
      p === "=>" ||
      p === "===" ||
      p === "==" ||
      p === "*" ||
      p === "+" ||
      p === "-" ||
      p === "%"
    ) {
      return (
        <span key={i} style={{ color: ACCENT }}>
          {p}
        </span>
      );
    }
    return (
      <span key={i} style={{ color: INK }}>
        {p}
      </span>
    );
  });
}

export type CodeEditorProps = {
  value: string;
  onChange: (next: string) => void;
};

export function CodeEditor({ value, onChange }: CodeEditorProps) {
  const taRef = useRef<HTMLTextAreaElement>(null);
  const preRef = useRef<HTMLPreElement>(null);

  // Keep the pre's scroll position locked to the textarea's, so as the user
  // types past the visible area both layers move together.
  useEffect(() => {
    const ta = taRef.current;
    const pre = preRef.current;
    if (!ta || !pre) return;
    const sync = () => {
      pre.scrollTop = ta.scrollTop;
      pre.scrollLeft = ta.scrollLeft;
    };
    ta.addEventListener("scroll", sync);
    return () => ta.removeEventListener("scroll", sync);
  }, []);

  // Tab inserts two spaces instead of moving focus.
  const onKeyDown = (e: React.KeyboardEvent<HTMLTextAreaElement>) => {
    if (e.key === "Tab") {
      e.preventDefault();
      const ta = taRef.current!;
      const start = ta.selectionStart;
      const end = ta.selectionEnd;
      const next = value.slice(0, start) + "  " + value.slice(end);
      // flushSync forces React to commit the new value synchronously, so
      // the textarea's DOM is up to date *before* we set selection. rAF
      // can fire ahead of React's commit under concurrent rendering and
      // snap the cursor to the wrong place.
      flushSync(() => {
        onChange(next);
      });
      ta.selectionStart = ta.selectionEnd = start + 2;
    }
  };

  const lines = value.split("\n");

  // Shared metrics. Both layers must use exactly these values.
  const SHARED = {
    fontFamily: "var(--font-jetbrains-mono), ui-monospace, monospace",
    fontSize: "13px",
    lineHeight: "1.6em",
    fontFeatureSettings: "normal" as const,
  };

  // Padding around the code. Pre uses py-6 (1.5rem top/bottom). Textarea must
  // match. Pre's gutter (line numbers) is rendered inside each row at width
  // 2.5rem; textarea uses padding-left to start text at the same column.
  const VERTICAL_PAD = "1.5rem";
  const GUTTER_WIDTH = "2.5rem";
  const RIGHT_PAD = "1rem";

  return (
    <div className="relative" style={SHARED}>
      <pre
        ref={preRef}
        aria-hidden="true"
        className="m-0 overflow-hidden"
        style={{
          ...SHARED,
          padding: `${VERTICAL_PAD} 0`,
          color: INK,
          pointerEvents: "none",
        }}
      >
        {lines.map((line, i) => (
          <div
            key={i}
            className="flex items-start"
            style={{ minHeight: SHARED.lineHeight }}
          >
            <span
              className="inline-block text-right pr-3 select-none shrink-0"
              style={{ width: GUTTER_WIDTH, color: "#c4c4c4" }}
            >
              {String(i + 1).padStart(2, " ")}
            </span>
            <span
              className="flex-1"
              style={{
                paddingRight: RIGHT_PAD,
                whiteSpace: "pre",
              }}
            >
              {renderLine(line) || "\u00a0"}
            </span>
          </div>
        ))}
      </pre>

      <textarea
        ref={taRef}
        value={value}
        onChange={(e) => onChange(e.target.value)}
        onKeyDown={onKeyDown}
        spellCheck={false}
        autoCapitalize="off"
        autoComplete="off"
        autoCorrect="off"
        wrap="off"
        className="absolute inset-0 resize-none bg-transparent"
        style={{
          ...SHARED,
          padding: `${VERTICAL_PAD} ${RIGHT_PAD} ${VERTICAL_PAD} ${GUTTER_WIDTH}`,
          color: "transparent",
          caretColor: INK,
          border: "none",
          outline: "none",
          whiteSpace: "pre",
          overflowWrap: "normal",
          overflow: "auto",
        }}
        // Keep the rendered selection visible by tinting it green; the
        // textarea's text itself is transparent but the highlight box still
        // draws over the matching tokens in the pre below.
      />
    </div>
  );
}
