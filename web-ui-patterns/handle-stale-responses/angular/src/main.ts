import { bootstrapApplication } from '@angular/platform-browser';
import { appConfig } from './app/app.config';
import { Naive } from './app/naive';
import { SwitchAll } from './app/switch-all';

// One component per technique, picked by ?v= in the URL (naive by default):
//   http://127.0.0.1:4402/?v=naive   ?v=switch-all
const variants = { naive: Naive, 'switch-all': SwitchAll };
type Variant = keyof typeof variants;

const asked = new URLSearchParams(location.search).get('v');
const current: Variant = asked && asked in variants ? (asked as Variant) : 'naive';

const nav = document.createElement('nav');
nav.className = 'variants';
for (const v of Object.keys(variants)) {
  const a = nav.appendChild(document.createElement('a'));
  a.href = `?v=${v}`;
  a.textContent = v;
  if (v === current) a.setAttribute('aria-current', 'page');
}
document.body.prepend(nav);

bootstrapApplication(variants[current], appConfig).catch((err) => console.error(err));
