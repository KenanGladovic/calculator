// Fælles for tools/*.mjs: hvor Chrome ligger, og en midlertidig profilmappe. Mac og Windows; CHROME kan sættes.
import os from "node:os";
import path from "node:path";
export const CHROME = process.env.CHROME || {
  win32: "C:/Program Files/Google/Chrome/Application/chrome.exe",
  darwin: "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
}[process.platform] || "google-chrome";
export const profileDir = name => path.join(os.tmpdir(), name);
