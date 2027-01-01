/**
 * Static authoring types for the constructor's unversioned SiteSpec JSON.
 *
 * The Haskell codec in `webmonad-contrib/src/Webmonad/Contrib/Content.hs`
 * owns decoding and defaults. Server-resolved data such as live availability
 * stays out of editor drafts.
 *
 * Optional fields (`?:`) may be omitted when authoring a draft. The encoder
 * writes some of these back with their default values.
 *
 * {@link SectionSpec} mirrors the section tags in the Haskell `SectionSpec` sum.
 * The layout engine computes geometry for {@link "./preview.js"}.
 */

/* -------------------------------------------------------------------------- */
/* Leaf content values                                                        */
/* -------------------------------------------------------------------------- */

/**
 * A figure: an optional real image source, a caption, and the engine's two
 * sizing knobs. `aspect` = width / height; `cap` = max rendered height in px.
 * The cap is load-bearing — an uncapped aspect dominates its column.
 *
 * (Haskell `ImageRef`.) The decoder defaults `aspect` to 1.5 and `cap` to 360
 * when omitted, but both are required on the wire form the encoder emits, so we
 * keep them required here for editor clarity.
 */
export interface ImageRef {
  /** Real image URL; absent for a caption-only placeholder figure. */
  src?: string;
  /** Caption text (required, may be empty). */
  caption: string;
  /** Aspect ratio width / height. */
  aspect: number;
  /** Crop / max rendered height in px. */
  cap: number;
}

/** One non-destructive setting for every use of a local photo. */
export interface PhotoFrame {
  /** Horizontal focus, whole percent of the original width from the left (0–100). */
  x: number;
  /** Vertical focus, whole percent of the original height from the top (0–100). */
  y: number;
  /** Whole percent of the cover scale (100–250). */
  zoom: number;
  /** Fill the available space or show the whole original image. */
  fit: "cover" | "contain";
}

export type PhotoUrl = `/assets/${string}` | `/media/${string}`;

/** A call-to-action link. (Haskell `Cta`.) */
export interface Cta {
  label: string;
  href: string;
}

/**
 * The site nav, `navStrip` and `ribbon` sections share the same link type.
 * (Haskell `NavLink` from `Webmonad.Contrib.Block`.)
 */
export interface NavLink {
  label: string;
  href: string;
}

/** The supported settlement currencies, as their lower-case ISO codes. */
export type Currency = "eur" | "gbp" | "usd" | "jpy";

/**
 * A price: an integer `amount` in minor units (cents) tagged with a
 * {@link Currency}. (Haskell `Price`, where the amount is `Cents` and the
 * currency is the lower-case ISO code Stripe expects.) The amount is never
 * client-set for a real charge — the server resolves it from the buy target.
 */
export interface Price {
  /** Integer minor units (e.g. euro cents). */
  amount: number;
  currency: Currency;
}

/**
 * A sellable item. `buy` is the stable id a buy button posts to; the server
 * resolves it to this priced line item. (Haskell `Product`.)
 */
export interface Product {
  name: string;
  blurb: string;
  price: Price;
  image?: ImageRef;
  /** Stable buy-target id the buy button posts to. */
  buy: string;
  /** Shown greyed out and not buyable. (Haskell `NotOffered`.) */
  notOffered?: boolean;
}

/**
 * An article atom: the editorial unit of an NYT-style front. Everything but the
 * headline is optional, so a one-line link and a full lead story are the same
 * shape at different fill levels. (Haskell `Story`.)
 */
export interface Story {
  kicker?: string;
  headline: string;
  href?: string;
  dek?: string;
  byline?: string;
  timestamp?: string;
  image?: ImageRef;
  /**
   * Pin the image while its story's text is read (the figure-pinning case,
   * bounded by the story container). Omitted/false means not sticky.
   */
  imageSticky?: boolean;
  body?: string;
}

/* -------------------------------------------------------------------------- */
/* Sections                                                                   */
/* -------------------------------------------------------------------------- */

/** Centered wordmark + optional tagline. (Haskell `Masthead`.) */
export interface MastheadSection {
  section: "masthead";
  title: string;
  tagline?: string;
}

/** Compact wordmark with a single-line tagline. */
export interface CompactMastheadSection {
  section: "compactMasthead";
  title: string;
  tagline?: string;
}

/** An owner-defined class time. The server supplies the reservation count. */
export interface SlotSpec {
  /** Site-local date in YYYY-MM-DD format. */
  date: string;
  /** Site-local start time in HH:MM format. */
  start: string;
  /** Site-local end time in HH:MM format. */
  end: string;
  area: string;
  /** Number of places. Defaults to 6, with a minimum of 1. */
  cap?: number;
  /** Optional inline Markdown shown on the class card. */
  description?: string;
}

/** A calendar where ticket holders choose a session. */
export interface ScheduleClassSection {
  section: "scheduleClass";
  title?: string;
  intro?: string;
  /** Maximum distinct sessions per week. Omit or use zero for no limit. */
  maxWeekly?: number;
  slots: SlotSpec[];
}

/** An owner-named venue chip: the label shown and the class area it selects. */
export interface AreaFilter {
  label: string;
  area: string;
}

/** Dated checkout. The server resolves offers from the schedule and catalogue. */
export interface UpcomingClassesSection {
  section: "upcomingClasses";
  title?: string;
  intro?: string;
  priceIds: string[];
  /** Optional venue filter chips under the date strip (omitted when none). */
  areaFilters?: AreaFilter[];
}

/** A nav bar; `sticky` pins it to the top for the whole page. (Haskell `NavStrip`.) */
export interface NavStripSection {
  section: "navStrip";
  links: NavLink[];
  sticky: boolean;
}

/** A thin link ribbon (the breaking-news strip). (Haskell `Ribbon`.) */
export interface RibbonSection {
  section: "ribbon";
  links: NavLink[];
}

/** A hero: copy column + figure rail. (Haskell `Hero`/`HeroContent`.) */
export interface HeroSection {
  section: "hero";
  kicker?: string;
  headline: string;
  dek?: string;
  body?: string;
  image?: ImageRef;
  cta?: Cta;
}

/**
 * The two-column front: `rho` (main column weight), `gutter` (px), the main
 * stories and the rail stories. Re-homes to one column on a phone.
 * (Haskell `FeatureSplit`.)
 */
export interface FeatureSplitSection {
  section: "featureSplit";
  rho: number;
  gutter: number;
  main: Story[];
  rail: Story[];
}

/** An equal-weight row of stories. (Haskell `StoryRow`.) */
export interface StoryRowSection {
  section: "storyRow";
  stories: Story[];
}

/** A product grid: optional title, optional intro, the catalogue. (Haskell `ProductGrid`.) */
export interface ProductGridSection {
  section: "productGrid";
  title?: string;
  intro?: string;
  products: Product[];
}

/** A live catalogue. The server fetches products and prices from Stripe. */
export interface StripeCatalogSection {
  section: "stripeCatalog";
  title?: string;
  intro?: string;
}

/** N prose columns under an optional title. (Haskell `RichColumns`.) */
export interface RichColumnsSection {
  section: "richColumns";
  title?: string;
  columns: string[];
}

/** An image gallery under an optional title. (Haskell `Gallery`.) */
export interface GallerySection {
  section: "gallery";
  title?: string;
  images: ImageRef[];
}

/** A call-to-action band: headline, optional body, optional button. (Haskell `CtaBand`.) */
export interface CtaBandSection {
  section: "ctaBand";
  headline: string;
  body?: string;
  cta?: Cta;
}

/** Contact: title, optional body, optional email. (Haskell `Contact`.) */
export interface ContactSection {
  section: "contact";
  title: string;
  body?: string;
  email?: string;
}

/**
 * A generic prose block: optional kicker, optional headline, body. (Haskell
 * `ProseSection`, whose wire tag is `"prose"`.)
 */
export interface ProseSection {
  section: "prose";
  kicker?: string;
  headline?: string;
  body: string;
}

/** A footer band. (Haskell `FooterBand`, whose wire tag is `"footer"`.) */
export interface FooterSection {
  section: "footer";
  text: string;
}

/** Insert a named partial in a page or another partial. */
export interface IncludeSection {
  section: "include";
  partial: string;
}

/**
 * The closed set of section kinds — a discriminated union on the `section` tag.
 * The server expands includes before applying `Webmonad.Contrib.Templates`.
 */
export type SectionSpec =
  | MastheadSection
  | CompactMastheadSection
  | ScheduleClassSection
  | UpcomingClassesSection
  | NavStripSection
  | RibbonSection
  | HeroSection
  | FeatureSplitSection
  | StoryRowSection
  | ProductGridSection
  | StripeCatalogSection
  | RichColumnsSection
  | GallerySection
  | CtaBandSection
  | ContactSection
  | ProseSection
  | FooterSection
  | IncludeSection;

/** The literal `section` tags, for editor pickers and exhaustiveness checks. */
export type SectionTag = SectionSpec["section"];

/* -------------------------------------------------------------------------- */
/* Theme                                                                      */
/* -------------------------------------------------------------------------- */

/** Vertical rhythm. `airy` is generous (editorial); `compact` is dense. */
export type Density = "airy" | "cozy" | "compact";

/**
 * A theme: palette, typography, density, and geometry. Branding lives in a
 * value, not in hard-coded CSS. (Haskell `Theme`.)
 *
 * Every field is optional here because the Haskell decoder falls back to the
 * default theme field-by-field — a partial theme object is always valid, and an
 * editor only overrides what it cares about. `fontUrl` may be explicitly `null`
 * to mean "no webfont" (the codec encodes `Nothing` as JSON `null`).
 */
export interface Theme {
  name?: string;
  /** Background colour (CSS colour literal). */
  bg?: string;
  /** Foreground / text colour. */
  fg?: string;
  /** Accent colour. */
  accent?: string;
  /** Muted / secondary text colour. */
  muted?: string;
  /** Hairline / rule colour. */
  border?: string;
  /** Font stack for the masthead wordmark. */
  mastFont?: string;
  /** Font stack for headlines. */
  displayFont?: string;
  /** Font stack for body copy. */
  bodyFont?: string;
  /** Optional webfont stylesheet href; `null` for none. */
  fontUrl?: string | null;
  density?: Density;
  /** Max content width in px. */
  maxWidth?: number;
  /** Corner radius (px) for figures and buttons; 0 for a hard newspaper look. */
  radius?: number;
}

/* -------------------------------------------------------------------------- */
/* Pages + site                                                               */
/* -------------------------------------------------------------------------- */

/** A page: its path (`"/"`, `"/classes"`…), a title, and its sections. (Haskell `PageSpec`.) */
export interface PageSpec {
  path: string;
  title: string;
  sections: SectionSpec[];
}

/**
 * A reusable group of sections. The server applies "header" and "footer"
 * to every page.
 */
export interface PartialSpec {
  name: string;
  sections: SectionSpec[];
}

/**
 * A whole site: metadata, theme, shared nav, footer, and pages. (Haskell
 * `SiteSpec`.) `description` and `theme` are optional here — the decoder fills
 * them with `""` and the default theme respectively when absent.
 */
export interface SiteSpec {
  title: string;
  description?: string;
  baseUrl?: string;
  theme?: Theme;
  nav: NavLink[];
  footer?: string;
  pages: PageSpec[];
  /** Older documents may omit this array. The decoder defaults it to []. */
  partials?: PartialSpec[];
  /** Each missing entry defaults to centered cover at 100% zoom. */
  frames?: Partial<Record<PhotoUrl, PhotoFrame>>;
}

/* -------------------------------------------------------------------------- */
/* Runtime helpers                                                            */
/* -------------------------------------------------------------------------- */

/**
 * A fresh, empty site: a single home page at `"/"` with no sections and an empty
 * nav. The minimal value an editor can start from; it satisfies
 * {@link isSiteSpec}.
 */
export function emptySite(): SiteSpec {
  return {
    title: "",
    nav: [],
    pages: [{ path: "/", title: "Home", sections: [] }],
  };
}

/**
 * Shallow compatibility check for trusted editor data. Checks only that `title`
 * is a string and `pages` is an array. Use the Haskell decoder for untrusted JSON.
 */
export function isSiteSpec(x: unknown): x is SiteSpec {
  if (typeof x !== "object" || x === null) return false;
  const o = x as Record<string, unknown>;
  return typeof o.title === "string" && Array.isArray(o.pages);
}
