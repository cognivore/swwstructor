import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { test } from "node:test";
import type {
  IncludeSection,
  PartialSpec,
  PhotoFrame,
  ScheduleClassSection,
  SectionSpec,
  SiteSpec,
  SlotSpec,
  StripeCatalogSection,
} from "../src/index.js";
import { emptySite } from "../src/content.ts";

const morning: SlotSpec = {
  date: "2030-05-11", start: "10:00", end: "12:00", area: "Riverside",
};
const evening: SlotSpec = {
  date: "2030-05-12", start: "18:00", end: "20:00", area: "Station",
  cap: 8, description: "An evening of **bread making**.",
};
const calendar: ScheduleClassSection = {
  section: "scheduleClass", title: "Use your ticket", maxWeekly: 2,
  slots: [morning, evening],
};
const catalogue: StripeCatalogSection = {
  section: "stripeCatalog", title: "Workshop tickets", intro: "Choose a gift.",
};
const dates: IncludeSection = { section: "include", partial: "dates" };
const shared: PartialSpec = {
  name: "dates",
  sections: [{
    section: "upcomingClasses",
    priceIds: ["price_workshop"],
    areaFilters: [{ label: "By the river", area: morning.area }],
  }],
};
const workshops = {
  title: "Weekend workshops",
  nav: [{ label: "Redeem", href: "/classes" }],
  frames: {
    "/assets/lesson.jpg": { x: 23, y: 85, zoom: 120, fit: "cover" },
    "/media/loaf.webp": { x: 50, y: 50, zoom: 100, fit: "contain" },
  },
  partials: [
    { name: "header", sections: [{ section: "compactMasthead", title: "Workshops" }] },
    shared,
    { name: "tickets", sections: [dates, catalogue] },
  ],
  pages: [
    { path: "/", title: "Home", sections: [{ section: "include", partial: "tickets" }] },
    { path: "/classes", title: "Bookings", sections: [calendar, dates] },
  ],
} satisfies SiteSpec;

// TypeScript checks these authoring errors before Node strips the types.
// @ts-expect-error Includes require a partial name.
const missingName: SectionSpec = { section: "include" };
// @ts-expect-error Reservation counts belong to the server.
const booked: SlotSpec = { ...morning, taken: 4 };
// @ts-expect-error Products are fetched from Stripe.
const prefilled: SectionSpec = { section: "stripeCatalog", products: [] };
// @ts-expect-error A schedule projection is transient.
const resolved: SectionSpec = { ...calendar, projection: {} };
// @ts-expect-error Dated checkout offers come from the server.
const offers: SectionSpec = { section: "upcomingClasses", priceIds: [], offers: [] };
// @ts-expect-error Stretching is not an available fit.
const stretched: PhotoFrame = { x: 5, y: 10, zoom: 100, fit: "stretch" };
// @ts-expect-error Remote images are outside the shared photo library.
const remote: SiteSpec["frames"] = { "https://example.com/lesson.jpg": workshops.frames["/assets/lesson.jpg"] };

test("the content codec preserves nested includes, class slots and catalogue settings", (t) => {
  const runGhc = process.env.SWW_RUN_GHC;
  if (!runGhc) {
    t.skip("set SWW_RUN_GHC to runghc to exercise the Haskell codec");
    return;
  }
  const result = spawnSync(runGhc, [
    "-XGHC2021", "-i../../stickywebwm/src", "-i../webmonad-contrib/src", "test/Codec.hs",
  ], {
    cwd: new URL("../", import.meta.url),
    input: JSON.stringify([emptySite(), workshops]),
    encoding: "utf8",
  });
  assert.ifError(result.error);
  assert.equal(result.status, 0, result.stderr);
  const [legacy, current] = JSON.parse(result.stdout);
  assert.deepEqual(legacy.partials, []);
  assert.equal(legacy.frames, undefined);
  assert.deepEqual(current.frames, workshops.frames);
  assert.deepEqual(current.partials, workshops.partials);
  assert.deepEqual(current.pages, [
    workshops.pages[0],
    {
      ...workshops.pages[1],
      sections: [{ ...calendar, slots: [{ ...morning, cap: 6 }, evening] }, dates],
    },
  ]);
});
