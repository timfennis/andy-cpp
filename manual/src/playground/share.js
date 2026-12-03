// Links to the playground that carry a program in their fragment, which never
// reaches the server. `#z=` holds the program compressed with DEFLATE (gzip's
// algorithm without its header) and `#code=` as it is; both in URL-safe base64.

/** A link to the playground page that opens with `code` in the editor,
 * uncompressed. Made synchronously, for a click that opens a window. */
export function playgroundUrl(code) {
  return url("code", new TextEncoder().encode(code));
}

/** The shortest link to the playground page that opens with `code`: the
 * compressed one, unless the browser can't compress or it comes out longer. */
export async function shareUrl(code) {
  const plain = playgroundUrl(code);
  let compressed;
  try {
    compressed = url("z", await transform(new TextEncoder().encode(code), new CompressionStream("deflate-raw")));
  } catch {
    // No CompressionStream, or one without "deflate-raw" (Chrome before 103).
    return plain;
  }
  return compressed.length < plain.length ? compressed : plain;
}

/** The code a playground link carries, or `null` when the page was opened
 * without one or with one that doesn't decode. */
export async function codeFromHash(hash = location.hash) {
  const params = new URLSearchParams(hash.slice(1));
  try {
    const compressed = params.get("z");
    if (compressed !== null) {
      const bytes = await transform(fromBase64(compressed), new DecompressionStream("deflate-raw"));
      return new TextDecoder("utf-8", { fatal: true }).decode(bytes);
    }
    const plain = params.get("code");
    if (plain !== null) return new TextDecoder("utf-8", { fatal: true }).decode(fromBase64(plain));
  } catch {
    // A link cut short or mangled: open the playground as if without one.
  }
  return null;
}

function url(key, bytes) {
  return new URL(`index.html#${key}=${toBase64(bytes)}`, import.meta.url).href;
}

async function transform(bytes, stream) {
  const response = new Response(new Blob([bytes]).stream().pipeThrough(stream));
  return new Uint8Array(await response.arrayBuffer());
}

function toBase64(bytes) {
  let binary = "";
  for (const byte of bytes) binary += String.fromCharCode(byte);
  return btoa(binary).replace(/\+/g, "-").replace(/\//g, "_").replace(/=+$/, "");
}

function fromBase64(text) {
  const binary = atob(text.replace(/-/g, "+").replace(/_/g, "/"));
  return Uint8Array.from(binary, (c) => c.charCodeAt(0));
}
