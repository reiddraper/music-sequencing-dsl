/** @type {import('next').NextConfig} */
const nextConfig = {
  // Fully static export — no Node server in production. The whole DSL runs in
  // the browser, so the build artifact in `out/` can be served from any static
  // host (S3, GitHub Pages, Vercel static, etc.).
  output: "export",
  // We're not using next/image, so the optimizer would just fail at static-export
  // time. Disable it explicitly.
  images: { unoptimized: true },
};

export default nextConfig;
