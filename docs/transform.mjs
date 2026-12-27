import { createHash } from "node:crypto";
import { readdir, readFile, writeFile } from "node:fs/promises";
import { dirname, join, relative, resolve, sep } from "node:path";

const siteDir = resolve(process.argv[2]);

const firaFonts = [
  { weight: "400", style: "normal", output: "fira-sans-400.woff2" },
  { weight: "400", style: "italic", output: "fira-sans-400-italic.woff2" },
  { weight: "500", style: "normal", output: "fira-sans-500.woff2" },
  { weight: "600", style: "normal", output: "fira-sans-600.woff2" },
  { weight: "700", style: "normal", output: "fira-sans-700.woff2" },
  { weight: "800", style: "normal", output: "fira-sans-800.woff2" },
];

const screenshotPattern =
  /<img\s+src="([^"]*screenshots\/light\/[^"]+)"\s+alt="([^"]*)"\s*\/?>/g;

function hashBuffer(buffer) {
  return createHash("sha256").update(buffer).digest("hex").slice(0, 12);
}

async function digest(file) {
  return hashBuffer(await readFile(file));
}

function pngSize(buffer) {
  if (buffer.readUInt32BE(0) !== 0x89504e47) {
    throw new Error("screenshot is not a PNG");
  }
  return {
    width: buffer.readUInt32BE(16),
    height: buffer.readUInt32BE(20),
  };
}

async function htmlFiles(dir) {
  const files = [];
  for (const entry of await readdir(dir, { withFileTypes: true })) {
    const full = join(dir, entry.name);
    if (entry.isDirectory()) {
      files.push(...(await htmlFiles(full)));
    } else if (entry.name.endsWith(".html")) {
      files.push(full);
    }
  }
  return files;
}

const sourceyCssHash = await digest(join(siteDir, "sourcey.css"));
const sourceyJsHash = await digest(join(siteDir, "sourcey.js"));

const fontFaces = [];
for (const font of firaFonts) {
  const hash = await digest(join(siteDir, "fonts", font.output));
  fontFaces.push(
    `@font-face{font-family:"Fira Sans";font-style:${font.style};font-weight:${font.weight};font-display:swap;src:url("__PREFIX__fonts/${font.output}?v=${hash}") format("woff2")}`,
  );
}
const materialFontHash = await digest(join(siteDir, "fonts", "material-symbols-outlined.woff2"));
fontFaces.push(
  `@font-face{font-family:"Material Symbols Outlined";font-style:normal;font-weight:100 700;font-display:block;src:url("__PREFIX__fonts/material-symbols-outlined.woff2?v=${materialFontHash}") format("woff2")}`,
);
const fontStyle = `${fontFaces.join("")}\nhtml{background-color:rgb(250 250 250);color-scheme:light}html.dark{background-color:rgb(30 30 30);color-scheme:dark}\n`;

const speculationRules = `<script type="speculationrules">${JSON.stringify({
  prefetch: [
    {
      where: {
        and: [
          { href_matches: "/*" },
          { not: { href_matches: "/api/*" } },
          { not: { href_matches: "/docs/api/*" } },
          { not: { href_matches: "/backend/*" } },
          { not: { href_matches: "/ingest/*" } },
        ],
      },
      eagerness: "moderate",
    },
  ],
})}</script>`;

async function screenshotInfo(src, alt, htmlFile) {
  const lightPath = src.startsWith("/")
    ? join(siteDir, src.slice(1))
    : resolve(dirname(htmlFile), src);
  const darkSrc = src.replace(/screenshots\/light\//, "screenshots/dark/");
  const darkPath = darkSrc.startsWith("/")
    ? join(siteDir, darkSrc.slice(1))
    : resolve(dirname(htmlFile), darkSrc);

  const [lightBuffer, darkBuffer] = await Promise.all([
    readFile(lightPath),
    readFile(darkPath),
  ]);
  const size = pngSize(lightBuffer);
  const lightHref = `${src}?v=${hashBuffer(lightBuffer)}`;
  const darkHref = `${darkSrc}?v=${hashBuffer(darkBuffer)}`;

  return {
    lightHref,
    darkHref,
    markup: `<noscript><img class="doc-screenshot-fallback" src="${lightHref}" alt="${alt}" width="${size.width}" height="${size.height}" /></noscript><img class="doc-screenshot" data-light-src="${lightHref}" data-dark-src="${darkHref}" alt="${alt}" width="${size.width}" height="${size.height}" /><script>(function(){var i=document.currentScript.previousElementSibling;i.src=document.documentElement.classList.contains("dark")?i.dataset.darkSrc:i.dataset.lightSrc})()</script>`,
  };
}

for (const htmlFile of await htmlFiles(siteDir)) {
  let html = await readFile(htmlFile, "utf8");
  const relativeDir = relative(siteDir, dirname(htmlFile));
  const depth = relativeDir === "" ? 0 : relativeDir.split(sep).length;
  const prefix = "../".repeat(depth);

  html = html.replace(
    /<link rel="preconnect" href="https:\/\/fonts\.(?:googleapis|gstatic)\.com"[^>]*>/g,
    "",
  );
  html = html.replace(
    /<link rel="stylesheet" href="https:\/\/fonts\.googleapis\.com\/[^"]*"[^>]*>/g,
    "",
  );
  html = html.replace(
    /<link rel="stylesheet" href="(?:\.\.\/)?stylesheets\/material-symbols\.css"\s*\/?>/g,
    "",
  );
  html = html.replace(
    /<script src="(?:\.\.\/)?javascripts\/theme-screenshots\.js" defer><\/script>/g,
    "",
  );

  html = html.replace(
    /(href="(?:\.\.\/)?sourcey\.css)"/g,
    `$1?v=${sourceyCssHash}"`,
  );
  html = html.replace(
    /(src="(?:\.\.\/)?sourcey\.js)"/g,
    `$1?v=${sourceyJsHash}"`,
  );

  const matches = [...html.matchAll(screenshotPattern)];
  const screenshots = [];
  for (const match of matches) {
    screenshots.push(await screenshotInfo(match[1], match[2], htmlFile));
  }

  let rebuilt = "";
  let cursor = 0;
  for (let index = 0; index < matches.length; index++) {
    const match = matches[index];
    rebuilt += html.slice(cursor, match.index);
    rebuilt += screenshots[index].markup;
    cursor = match.index + match[0].length;
  }
  rebuilt += html.slice(cursor);
  html = rebuilt;

  const preload = screenshots.length
    ? `<script>(function(){var d=document.documentElement.classList.contains("dark");var u=d?${JSON.stringify(screenshots.map((shot) => shot.darkHref))}:${JSON.stringify(screenshots.map((shot) => shot.lightHref))};u.forEach(function(h){var l=document.createElement("link");l.rel="preload";l.as="image";l.href=h;document.head.appendChild(l)})})()</script>`
    : "";

  html = html.replace(
    /(<meta charset="utf-8"\s*\/?>)/,
    (match) =>
      `${match}<style>${fontStyle.replaceAll("__PREFIX__", prefix)}</style><script>(function(){var r=document.documentElement;r.classList.add("sourcey-js");var d=localStorage.getItem("sourcey-theme")==="dark";if(d)r.classList.add("dark");r.style.colorScheme=d?"dark":"light"})()</script>${preload}`,
  );

  html = html.replace(
    /<\/body>/,
    (match) =>
      `<script>(function(){function s(){var d=document.documentElement.classList.contains("dark");document.querySelectorAll("img.doc-screenshot").forEach(function(i){var n=d?i.dataset.darkSrc:i.dataset.lightSrc;if(i.getAttribute("src")!==n)i.src=n})}new MutationObserver(s).observe(document.documentElement,{attributes:true,attributeFilter:["class"]})})()</script>${speculationRules}${match}`,
  );

  await writeFile(htmlFile, html);
}
