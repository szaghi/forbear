import { withMermaid } from 'vitepress-plugin-mermaid'
import apiSidebar from '../api/_sidebar.json'

// one sidebar for every page but the API, in reading order: the "previous" and "next" links at the bottom of a page
// follow it, so the documentation reads from the first page to the last
const docs = [
  {
    text: 'Start here',
    items: [
      { text: 'Introduction', link: '/guide/' },
      { text: 'Installation', link: '/guide/install' },
    ],
  },
  {
    text: 'Tutorial',
    items: [
      { text: 'Overview',                         link: '/manual/' },
      { text: '1. A first bar',                   link: '/manual/tutorial/01-first-bar' },
      { text: '2. The look of the bar',           link: '/manual/tutorial/02-look' },
      { text: '3. Colours and styles',            link: '/manual/tutorial/03-colours' },
      { text: '4. What the bar reports',          link: '/manual/tutorial/04-reports' },
      { text: '5. Spinners and counters',         link: '/manual/tutorial/05-spinners' },
      { text: '6. Talking while the bar runs',    link: '/manual/tutorial/06-terminal' },
      { text: '7. Nested loops',                  link: '/manual/tutorial/07-nested' },
      { text: '8. Batch jobs and logs',           link: '/manual/tutorial/08-logs' },
      { text: '9. Layout templates',              link: '/manual/tutorial/09-templates' },
      { text: '10. Unknown ends',                 link: '/manual/tutorial/10-unknown-ends' },
      { text: '11. A 1980s dashboard',            link: '/manual/tutorial/11-dashboard' },
    ],
  },
  {
    text: 'Recipes',
    items: [
      { text: 'Cookbook', link: '/manual/cookbook' },
    ],
  },
  {
    text: 'Reference',
    items: [
      { text: 'Feature map',                link: '/guide/features' },
      { text: 'The bar object',             link: '/guide/bar' },
      { text: 'Colours and styles',         link: '/guide/styling' },
      { text: 'Spinners',                   link: '/guide/spinners' },
      { text: 'Layout templates',           link: '/guide/templates' },
      { text: 'Terminals and logs',         link: '/guide/terminals' },
      { text: 'Behaviour and limitations',  link: '/guide/limitations' },
    ],
  },
  {
    text: 'Project',
    items: [
      { text: 'Changelog',    link: '/guide/changelog' },
      { text: 'Contributing', link: '/guide/contributing' },
    ],
  },
]

export default withMermaid({
  title: 'forbear',
  description: 'Fortran (progress) B(e)ar environment',
  base: '/forbear/',
  head: [
    ['link', { rel: 'icon', type: 'image/svg+xml', href: '/forbear/favicon.svg' }],
    ['link', { rel: 'icon', type: 'image/png', sizes: '32x32', href: '/forbear/favicon-32.png' }],
    ['link', { rel: 'icon', type: 'image/png', sizes: '16x16', href: '/forbear/favicon-16.png' }],
    ['link', { rel: 'apple-touch-icon', sizes: '180x180', href: '/forbear/apple-touch-icon.png' }],
    ['link', { rel: 'preconnect', href: 'https://fonts.googleapis.com' }],
    ['link', { rel: 'preconnect', href: 'https://fonts.gstatic.com', crossorigin: '' }],
    ['link', { rel: 'stylesheet', href: 'https://fonts.googleapis.com/css2?family=Shippori+Mincho:wght@800&family=Inter:wght@400;500;600;700&display=swap' }],
  ],
  // the Open Graph card: the preview social sites and chats show for a link to these pages; the image,
  // docs/public/og.png, is made by scripts/og_card.py (and is also the GitHub social preview)
  transformHead({ pageData, siteData }) {
    const site = `https://szaghi.github.io${siteData.base}`
    const page = pageData.relativePath.replace(/(^|\/)index\.md$/, '$1').replace(/\.md$/, '.html')
    const title = pageData.title && pageData.title !== siteData.title ? `${pageData.title} | ${siteData.title}` : siteData.title
    return [
      ['meta', { property: 'og:type', content: 'website' }],
      ['meta', { property: 'og:site_name', content: siteData.title }],
      ['meta', { property: 'og:title', content: title }],
      ['meta', { property: 'og:description', content: pageData.description || siteData.description }],
      ['meta', { property: 'og:url', content: site + page }],
      ['meta', { property: 'og:image', content: `${site}og.png` }],
      ['meta', { property: 'og:image:width', content: '1280' }],
      ['meta', { property: 'og:image:height', content: '640' }],
      ['meta', { property: 'og:image:alt', content: `${siteData.title}: ${siteData.description}` }],
      ['meta', { name: 'twitter:card', content: 'summary_large_image' }],
    ]
  },

  markdown: {
    math: true,
    languages: ['fortran-free-form', 'fortran-fixed-form'],
    languageAlias: {
      fortran: 'fortran-free-form',
      f90: 'fortran-free-form',
      f03: 'fortran-free-form',
      f08: 'fortran-free-form',
    },
  },

  themeConfig: {
    logo: { light: '/logo-nav.svg', dark: '/logo-nav-dark.svg', alt: 'forbear' },
    nav: [
      { text: 'Home', link: '/' },
      { text: 'Start here', link: '/guide/', activeMatch: '^/guide/(index|install)' },
      { text: 'Tutorial', link: '/manual/tutorial/01-first-bar', activeMatch: '^/manual/(index|tutorial/)' },
      { text: 'Cookbook', link: '/manual/cookbook', activeMatch: '^/manual/cookbook' },
      {
        text: 'Reference',
        link: '/guide/features',
        activeMatch: '^/guide/(features|bar|styling|spinners|templates|terminals|limitations)',
      },
      { text: 'API', link: '/api/' },
      {
        text: 'Project',
        items: [
          { text: 'Changelog',    link: '/guide/changelog' },
          { text: 'Contributing', link: '/guide/contributing' },
        ],
      },
    ],

    sidebar: {
      '/guide/': docs,
      '/manual/': docs,
      '/api/': [
        {
          text: 'API Reference',
          items: [
            { text: 'Overview', link: '/api/' },
          ],
        },
        ...apiSidebar,
      ],
    },

    socialLinks: [
      { icon: 'github', link: 'https://github.com/szaghi/forbear' },
    ],

    search: {
      provider: 'local',
    },

    footer: {
      message: 'Released under the GPL v3, BSD 2-Clause, BSD 3-Clause or MIT License.',
      copyright: 'Copyright © 2017-2026 Stefano Zaghi',
    },
  },

  mermaid: {},

  vite: {
    // Build with an explicit modern JS target so the docs compile regardless of
    // which mermaid/vitepress/esbuild versions npm resolves. Vite's default
    // es2020 target forces esbuild to down-level modern syntax (e.g. the
    // destructuring mermaid 11.16+ emits), which it refuses to do and the build
    // dies. es2022 needs no lowering and is within VitePress's browser floor.
    build: {
      target: 'es2022',
    },
    // The dev server pre-bundles dependencies in a separate esbuild pass, whose
    // target defaults to es2020 too: without this, `vitepress dev` fails the
    // same way (minisearch, mark.js, @vueuse) while `vitepress build` works.
    // Pre-bundle mermaid itself in dev. vitepress-plugin-mermaid pre-bundles
    // only the CommonJS dependencies mermaid used to have (dayjs, debug,
    // cytoscape...) and serves mermaid raw, so a newer one breaks the dev site:
    // mermaid 11.17 imports fastdom (CommonJS), the browser finds no default
    // export, and the page is blank. Bundling mermaid converts all of them.
    optimizeDeps: {
      include: ['mermaid'],
      esbuildOptions: {
        target: 'es2022',
      },
    },
  },
})
