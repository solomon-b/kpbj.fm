{-# LANGUAGE QuasiQuotes #-}

-- | The Cloudflare Turnstile widget of a public form.
--
-- The widget puts a hidden @cf-turnstile-response@ field in its element, so
-- the element must be inside the form. The handler of the form reads the
-- field with 'Effects.Turnstile.WithCaptcha' and checks it with
-- 'Effects.Turnstile.verify'.
--
-- See <https://developers.cloudflare.com/turnstile/get-started/client-side-rendering/>.
module Component.Captcha
  ( -- * Widgets
    footerWidget,
    quietWidget,

    -- * Options
    Options (..),
    Appearance (..),
    Load (..),
    widget,
  )
where

--------------------------------------------------------------------------------

import Data.String.Interpolate (i)
import Data.Text (Text)
import Design (StyleBuilder, base, class_, tablet)
import Design.Tokens qualified as Tokens
import Lucid qualified
import Lucid.Alpine
import Turnstile.Types (SiteKey (..))

--------------------------------------------------------------------------------

-- | When the visitor can see the widget.
data Appearance
  = -- | From the start.
    Always
  | -- | Only when the visitor must do something. Most visitors do not see it.
    InteractionOnly
  deriving stock (Show, Eq)

-- | When the page loads the Turnstile script and starts the challenge.
data Load
  = -- | When the element arrives on the page.
    OnArrival
  | -- | When the focus first goes into the form of the element. A page that
    -- most visitors only read uses it, so that those visitors make no request
    -- to Cloudflare.
    OnFormFocus
  deriving stock (Show, Eq)

data Options = Options
  { oAppearance :: Appearance,
    oLoad :: Load,
    -- | The classes of the element that holds the widget
    oStyle :: StyleBuilder
  }

--------------------------------------------------------------------------------

-- | The widget for the footer row of a form, through
-- 'Lucid.Form.Builder.footerContent'.
--
-- Below the tablet width, the element fills the footer row and the submit
-- button is below it. From the tablet width up, the element is 300 px wide at
-- the left of the row, and the button is at the right.
footerWidget :: SiteKey -> Lucid.Html ()
footerWidget =
  widget
    Options
      { oAppearance = Always,
        oLoad = OnArrival,
        oStyle = base [Tokens.fullWidth, "mr-auto"] >> tablet ["max-w-[300px]"]
      }

-- | The widget for a small form, such as one field or one button. The
-- visitor sees it only when Cloudflare asks for an interaction.
quietWidget :: Load -> SiteKey -> Lucid.Html ()
quietWidget load =
  widget
    Options
      { oAppearance = InteractionOnly,
        oLoad = load,
        oStyle = base [Tokens.fullWidth]
      }

--------------------------------------------------------------------------------

-- | The element of the widget and the script that renders it.
--
-- The render is explicit because the element can arrive in an HTMX swap,
-- after the Turnstile script scanned the document. Alpine runs @x-init@ for a
-- full page load and for a swap. The script tag is added one time, so
-- @api.js@ loads one time for each full page load.
--
-- A submit can come before the widget has a token, for example from a
-- browser autofill and the Enter key. The script holds the HTMX request of
-- the form with the @htmx:confirm@ event and sends it when the widget gives a
-- token. The submit button is disabled during the hold. If the widget gives
-- an error, or the Turnstile script does not load, the request goes out with
-- no token and the server rejects it with a message. The same occurs after
-- 10 seconds with no answer from the widget. The limit does not apply while
-- the widget waits for the visitor.
--
-- HTMX can bring the element back from its history snapshot, with the markup
-- of the old widget and its old token. That markup has no live widget. So
-- the script empties the element first, and it keeps its state in variables
-- and not in the element.
--
-- The form builder sends a copy of the form fields that it makes at the
-- submit. That copy has an empty token, and HTMX lets it replace the value
-- in the form. So the script puts the token in the copy before it sends a
-- held request.
widget :: Options -> SiteKey -> Lucid.Html ()
widget Options {..} (SiteKey key) =
  Lucid.div_
    [ class_ oStyle,
      Lucid.data_ "sitekey" key,
      Lucid.data_ "theme" theme,
      Lucid.data_ "size" size,
      Lucid.data_ "appearance" (appearanceValue oAppearance),
      Lucid.data_ "load" (loadValue oLoad),
      xInit_
        [i|
const el = $el;
const form = el.closest('form');
const button = form.querySelector('[type="submit"]');
const holdLimit = 10000;
let token = null;
let settled = false;
let rendered = false;
let interactive = false;
let pending = null;
let holdTimer = null;
el.replaceChildren();
if (button) button.disabled = false;
const settle = () => {
  settled = true;
  clearTimeout(holdTimer);
  if (pending) {
    const send = pending;
    pending = null;
    if (button) button.disabled = false;
    send();
  }
};
const giveUp = () => { token = null; settle(); };
const render = () => {
  if (!document.body.contains(el) || rendered) return;
  rendered = true;
  turnstile.render(el, {
    sitekey: el.dataset.sitekey,
    theme: el.dataset.theme,
    size: el.dataset.size,
    appearance: el.dataset.appearance,
    callback: (t) => { token = t; settle(); },
    'error-callback': () => { giveUp(); return true; },
    'timeout-callback': giveUp,
    'unsupported-callback': giveUp,
    'expired-callback': () => { token = null; settled = false; },
    'before-interactive-callback': () => { interactive = true; clearTimeout(holdTimer); },
    'after-interactive-callback': () => { interactive = false; }
  });
};
const load = () => {
  if (window.turnstile) {
    render();
  } else {
    let script = document.getElementById('turnstile-script');
    if (!script) {
      script = document.createElement('script');
      script.id = 'turnstile-script';
      script.src = 'https://challenges.cloudflare.com/turnstile/v0/api.js?render=explicit';
      script.async = true;
      script.addEventListener('error', () => { script.dataset.failed = 'true'; });
      document.head.appendChild(script);
    }
    if (script.dataset.failed) {
      settle();
    } else {
      script.addEventListener('load', render);
      script.addEventListener('error', settle);
    }
  }
};
form.addEventListener('htmx:confirm', (e) => {
  if (e.target !== form || settled) return;
  e.preventDefault();
  pending = () => {
    const values = e.detail.etc && e.detail.etc.values;
    if (token && values instanceof FormData) values.set('cf-turnstile-response', token);
    e.detail.issueRequest();
  };
  if (button) button.disabled = true;
  if (!interactive) holdTimer = setTimeout(giveUp, holdLimit);
  load();
});
if (el.dataset.load === 'focus') {
  form.addEventListener('focusin', load, { once: true });
} else {
  load();
}
|]
    ]
    mempty

-- | The color theme of the widget: @auto@, @light@, or @dark@. @auto@ follows
-- the setting of the operating system, not the theme of the site.
theme :: Text
theme = "auto"

-- | The size of the widget: @normal@ (300 by 65 px), @flexible@ (the width of
-- its element, 300 px minimum), or @compact@ (150 by 140 px).
size :: Text
size = "flexible"

appearanceValue :: Appearance -> Text
appearanceValue = \case
  Always -> "always"
  InteractionOnly -> "interaction-only"

loadValue :: Load -> Text
loadValue = \case
  OnArrival -> "arrival"
  OnFormFocus -> "focus"
