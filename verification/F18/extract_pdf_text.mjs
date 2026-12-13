import { createRequire } from "node:module";

const [pdfjsPath, pdfPath] = Deno.args;
if (Deno.args.length !== 2) {
  throw new Error("Supply the local PDF.js module and the PDF file.");
}

const pdfjs = createRequire(import.meta.url)(pdfjsPath);
console.error(`PDF.js ${pdfjs.version}`);
const pdf = await pdfjs.getDocument({
  data: await Deno.readFile(pdfPath),
  disableFontFace: true,
  isEvalSupported: false,
  verbosity: 0,
}).promise;

try {
  for (let pageNumber = 1; pageNumber <= pdf.numPages; pageNumber += 1) {
    const page = await pdf.getPage(pageNumber);
    const { items } = await page.getTextContent();
    console.log(items.map((item) => item.str).join(" "));
  }
} finally {
  await pdf.destroy();
}
