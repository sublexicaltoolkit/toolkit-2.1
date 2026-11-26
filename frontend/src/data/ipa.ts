// IPA <-> Toolkit pronunciation codes, from Appendix 8.1 of toolkit-guide.pdf.
// The palette shows IPA; searches still use the Toolkit's own codes (e.g. "cat" = k@t).
// ipa.test.ts checks that every phoneme unit in data/mappings/*.csv has a button here.

export type PaletteSymbol = { ipa: string; code: string; example: string };

export const IPA_VOWELS: PaletteSymbol[] = [
  { ipa: "i", code: "i", example: "neato" },
  { ipa: "ɪ", code: "1", example: "fit" },
  { ipa: "eɪ", code: "8", example: "weight" },
  { ipa: "ɛ", code: "E", example: "net" },
  { ipa: "æ", code: "@", example: "cat" },
  { ipa: "ɑ", code: "a", example: "father" },
  { ipa: "ɔ", code: "c", example: "force" },
  { ipa: "oʊ", code: "o", example: "ghost" },
  { ipa: "ʊ", code: "U", example: "look" },
  { ipa: "u", code: "u", example: "compute" },
  { ipa: "ʌ", code: "^", example: "mutt" },
  { ipa: "ə", code: "e", example: "about" },
  // The Toolkit writes this as 3r; in the mappings "3" is its own unit, always followed by r.
  { ipa: "ɝ", code: "3r", example: "third" },
  { ipa: "aɪ", code: "5", example: "light" },
  { ipa: "aʊ", code: "O", example: "wow" },
  { ipa: "ɔɪ", code: "2", example: "poise" },
];

export const IPA_CONSONANTS: PaletteSymbol[] = [
  { ipa: "p", code: "p", example: "please" },
  { ipa: "b", code: "b", example: "baby" },
  { ipa: "t", code: "t", example: "twin" },
  { ipa: "d", code: "d", example: "dude" },
  { ipa: "k", code: "k", example: "keep" },
  { ipa: "ɡ", code: "g", example: "igloo" },
  { ipa: "f", code: "f", example: "fig" },
  { ipa: "v", code: "v", example: "very" },
  { ipa: "θ", code: "T", example: "think" },
  { ipa: "ð", code: "D", example: "brother" },
  { ipa: "s", code: "s", example: "scythe" },
  { ipa: "z", code: "z", example: "maze" },
  { ipa: "ʃ", code: "S", example: "shell" },
  { ipa: "ʒ", code: "Z", example: "pleasure" },
  { ipa: "h", code: "h", example: "hello" },
  { ipa: "tʃ", code: "C", example: "watch" },
  { ipa: "dʒ", code: "G", example: "juggle" },
  { ipa: "m", code: "m", example: "money" },
  { ipa: "n", code: "n", example: "night" },
  { ipa: "ŋ", code: "N", example: "wing" },
  { ipa: "l", code: "l", example: "lazy" },
  { ipa: "ɹ", code: "r", example: "reach" },
  { ipa: "w", code: "w", example: "willow" },
  { ipa: "j", code: "j", example: "you" },
];

// Sequences the Toolkit maps to a grapheme as one unit (e.g. x = ks in "annex").
export const IPA_MULTI_UNITS: PaletteSymbol[] = [
  { ipa: "ju", code: "ju", example: "abuse" },
  { ipa: "jʊ", code: "jU", example: "bureau" },
  { ipa: "jə", code: "je", example: "accusation" },
  { ipa: "jɝ", code: "j3r", example: "accurate" },
  { ipa: "nj", code: "nj", example: "lasagna" },
  { ipa: "ks", code: "ks", example: "annex" },
  { ipa: "kʃ", code: "kS", example: "anxious" },
  { ipa: "ɡz", code: "gz", example: "exacerbate" },
  { ipa: "ɡʒ", code: "gZ", example: "luxurious" },
  { ipa: "ts", code: "ts", example: "nazi" },
];

export const ALL_SYMBOLS = [...IPA_VOWELS, ...IPA_CONSONANTS, ...IPA_MULTI_UNITS];

export const SYLLABLE_BREAK = ".";

// Longest IPA first, so "aɪ" becomes 5 rather than a + 1.
const IPA_TO_CODE: [string, string][] = [
  ...ALL_SYMBOLS.filter((s) => s.ipa !== s.code).map(
    (s) => [s.ipa, s.code] as [string, string],
  ),
  ...([
    ["ɚ", "3r"],
    ["ɜ", "3r"],
    ["ɒ", "a"],
    ["ʧ", "C"],
    ["ʤ", "G"],
    ["ˈ", ""],
    ["ˌ", ""],
  ] as [string, string][]),
].sort((a, b) => b[0].length - a[0].length);

// Toolkit code -> IPA, for showing pronunciations and mapping units on the results page.
// In the mappings "3r" is split into the units 3 + r, so a lone 3 (or j3) shows as ɜ.
const CODE_TO_IPA: [string, string][] = [
  ...ALL_SYMBOLS.map((s) => [s.code, s.ipa] as [string, string]),
  ["3", "ɜ"] as [string, string],
  ["j3", "jɜ"] as [string, string],
].sort((a, b) => b[0].length - a[0].length);

// "k@t" -> "kæt", "T3rd" -> "θɝd", unit "c" -> "ɔ". Unknown characters pass through unchanged.
// When two sounds would run together into a different one (t + ʃ reads as tʃ, ɔ + ɪ as ɔɪ),
// a syllable break goes between them: "hatSat" -> "hɑt.ʃɑt".
export function toolkitToIpa(code: string): string {
  const parts: [string, string][] = [];
  let rest = code;
  while (rest.length > 0) {
    const hit: [string, string] = CODE_TO_IPA.find(([toolkit]) => rest.startsWith(toolkit)) ?? [
      rest[0],
      rest[0],
    ];
    parts.push(hit);
    rest = rest.slice(hit[0].length);
  }
  return parts
    .map(([toolkit, ipa], i) => {
      const prev = parts[i - 1];
      const merges = prev && ipaToToolkit(prev[1] + ipa) !== prev[0] + toolkit;
      return merges ? SYLLABLE_BREAK + ipa : ipa;
    })
    .join("");
}

// "kæt" -> "k@t", "ˈsʌn.ʃaɪn" -> "s^n.S5n". Toolkit codes and plain letters pass through unchanged.
export function ipaToToolkit(text: string): string {
  let out = "";
  let rest = text.replace(/[/[\]]/g, "");
  while (rest.length > 0) {
    const hit = IPA_TO_CODE.find(([ipa]) => rest.startsWith(ipa));
    if (hit) {
      out += hit[1];
      rest = rest.slice(hit[0].length);
    } else {
      out += rest[0];
      rest = rest.slice(1);
    }
  }
  return out;
}
