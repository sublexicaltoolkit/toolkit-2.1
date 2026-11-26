// @vitest-environment node
import { readFileSync, readdirSync } from "node:fs";
import { fileURLToPath } from "node:url";
import Papa from "papaparse";
import { describe, expect, it } from "vitest";
import { ALL_SYMBOLS, ipaToToolkit, toolkitToIpa } from "./ipa";

const MAPPINGS_DIR = fileURLToPath(new URL("../../../data/mappings/", import.meta.url));

// Every phoneme unit the Toolkit uses, read straight from its mapping files.
function toolkitUnits(): Set<string> {
  const units = new Set<string>();
  for (const file of readdirSync(MAPPINGS_DIR).filter((f) => f.endsWith(".csv"))) {
    const rows = Papa.parse<{ phoneme: string }>(readFileSync(MAPPINGS_DIR + file, "utf8"), {
      header: true,
      skipEmptyLines: true,
    }).data;
    for (const row of rows) units.add(row.phoneme);
  }
  return units;
}

// The palette writes 3 as 3r (see ipa.ts), so a 3r button covers the 3 unit.
const paletteUnit = (code: string) => code.replace(/^(j?3)r$/, "$1");

describe("IPA palette", () => {
  const units = toolkitUnits();
  const buttons = new Set(ALL_SYMBOLS.map((s) => paletteUnit(s.code)));

  it("reads the Toolkit's phoneme units", () => {
    expect(units.size).toBeGreaterThan(40);
  });

  it.each([...units].sort())("has a button for unit %s", (unit) => {
    expect(buttons).toContain(unit);
  });

  it("has no buttons for units the Toolkit doesn't use", () => {
    expect([...buttons].filter((code) => !units.has(code))).toEqual([]);
  });

  it.each(ALL_SYMBOLS.map((s) => [s.ipa, s.code]))("converts button %s to %s", (ipa, code) => {
    expect(ipaToToolkit(ipa)).toBe(code);
  });
});

describe("ipaToToolkit", () => {
  it.each([
    ["kæt", "k@t"],
    ["laɪt", "l5t"],
    ["weɪt", "w8t"],
    ["θɪŋk", "T1Nk"],
    ["ˈsʌn.ʃaɪn", "s^n.S5n"],
    ["/ɡoʊst/", "gost"],
    ["fɑðɚ", "faD3r"],
    ["fɔɹs", "fcrs"],
    ["əˈnɛks", "enEks"],
    ["ˈæŋkʃəs", "@NkSes"],
    ["ˈwɑʧ", "waC"],
    ["k@t", "k@t"],
  ])("converts %s", (ipa, code) => {
    expect(ipaToToolkit(ipa)).toBe(code);
  });
});

describe("toolkitToIpa", () => {
  it.each([
    ["k@t", "kæt"],
    ["fcrs", "fɔɹs"],
    ["T3rd", "θɝd"],
    ["kempjut", "kəmpjut"],
    ["l5t", "laɪt"],
    ["c", "ɔ"],
    ["3", "ɜ"],
    ["r", "ɹ"],
    ["j3", "jɜ"],
    ["kS", "kʃ"],
    ["crs", "ɔɹs"],
    ["hatSat", "hɑt.ʃɑt"],
    ["drc1Nz", "dɹɔ.ɪŋz"],
    ["waC", "wɑtʃ"],
  ])("converts %s", (code, ipa) => {
    expect(toolkitToIpa(code)).toBe(ipa);
  });

  // Characters that only appear in Toolkit codes, never in the IPA we show.
  const TOOLKIT_ONLY = /[0-9@^A-Zc]/;

  it.each([...toolkitUnits()].sort())("shows unit %s in IPA", (unit) => {
    expect(toolkitToIpa(unit)).not.toMatch(TOOLKIT_ONLY);
  });

  // Converting back must give the same Toolkit code (syllable breaks aside), so no two
  // pronunciations look the same in IPA.
  it("round-trips every pronunciation in the word list", () => {
    const words = Papa.parse<{ spelling: string; pronunciation: string }>(
      readFileSync(fileURLToPath(new URL("../../../data/wordlist.csv", import.meta.url)), "utf8"),
      { header: true, skipEmptyLines: true },
    ).data;
    const broken = words
      .filter(({ pronunciation }) => ipaToToolkit(toolkitToIpa(pronunciation)).replaceAll(".", "") !== pronunciation)
      .map(({ spelling, pronunciation }) => `${spelling} ${pronunciation} -> ${toolkitToIpa(pronunciation)}`);
    expect(broken).toEqual([]);
  });
});
