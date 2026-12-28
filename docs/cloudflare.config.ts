import { defineConfig } from "cf/config";

export default defineConfig({
  worker: {
    name: "campaign5",
    domains: ["campaign5.dekelpilli.com"],
    compatibilityDate: "2026-12-27",
    assets: { notFoundHandling: "404-page" },
  },
});
