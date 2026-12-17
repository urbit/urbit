!:
::  lighter than eyre
::
|=  our=ship
=,  eyre
::  internal data structures
::
=>  =~
::
::  internal data structures that won't go in zuse
::
|%
+$  move
  ::
  $:  ::  duct: request identifier
      ::
      =duct
      ::
      ::
      card=(wind note gift)
  ==
::  +note: private request from eyre to another vane
::
+$  note
  $%  [%a $>(?(%plea %keen %yawn) task:ames)]
      [%b $>(?(%rest %wait) task:behn)]
      [%c $>(?(%warp %ward) task:clay)]
      [%d $>(%flog task:dill)]
      [%g $>(%deal task:gall)]
  ==
::  +sign: private response from another vane to eyre
::
+$  sign
  $%  [%ames $>(?(%done %boon %lost %sage) gift:ames)]
      [%behn $>(%wake gift:behn)]
      [%gall gift:gall]
      [%clay gift:clay]
  ==
--
::  more structures
::
|%
++  axle
  $:  ::  date: date at which http-server's state was updated to this data structure
      ::
      date=%~2026.12.31
      ::  server-state: state of inbound requests
      ::
      =server-state
  ==
::  +server-state: state relating to open inbound HTTP connections
::
+$  server-state
  $:  ::  bindings: actions to dispatch to when a binding matches
      ::
      ::    Eyre is responsible for keeping its bindings sorted so that it
      ::    will trigger on the most specific binding first. Eyre should send
      ::    back an error response if an already bound binding exists.
      ::
      ::    only userspace bindings (%app and %gen) are stored in this list,
      ::    eyre-served endpoints (under /~) are resolved specially.
      ::
      ::    TODO: It would be nice if we had a path trie. We could decompose
      ::    the :binding into a (map (unit @t) (trie knot =action)).
      ::
      ::TODO  cleaner type
      bindings=(list [=binding =duct action=$~([%app %$] $>(?(%app %gen) action))])
      ::  cache: mapping from url to versioned entry
      ::
      cache=(map url=@t [aeon=@ud val=(unit [=desk cache-entry])])
      ::  connections: open http connections not fully complete
      ::
      connections=(map duct outstanding-connection)
      ::  auth: state managed by the +authentication core
      ::
      auth=authentication-state
      ::  channel-state: state managed by the +channel core
      ::
      =channel-state
      ::  domains: domain-names (without desk subdomain) that resolve to us
      ::
      domains=(set turf)
      ::  embedders: desks with [%eyre %embed ~] permission
      ::
      embedders=(set desk)
      ::  risk: true if access through bare ip address is allowed
      ::
      risk=_|
      ::  http-config: our server configuration
      ::
      =http-config
      ::  ports: live servers
      ::
      ports=[insecure=@ud secure=(unit @ud)]
      ::  outgoing-duct: to unix
      ::
      outgoing-duct=duct
      ::  verb: verbosity
      ::
      verb=@
      ::  re-init: set to true for ships prior to ~2025.01.31
      ::           who may have been affected by urbit/urbit#7103,
      ::           or for ships migrating into/past ~2026.12.31
      ::
      re-init=_|
  ==
::  channel-request: an action requested on a channel
::
+$  channel-request
  $%  ::  %ack: acknowledges that the client has received events up to :id
      ::
      [%ack event-id=@ud]
      ::  %poke: pokes an application, validating :noun against :mark
      ::
      [%poke request-id=@ud ship=@p app=term mark=@tas =noun]
      ::  %poke-json: pokes an application, translating :json to :mark
      ::
      [%poke-json request-id=@ud ship=@p app=term mark=@tas =json]
      ::  %watch: subscribes to an application path
      ::
      [%subscribe request-id=@ud ship=@p app=term =path]
      ::  %leave: unsubscribes from an application path
      ::
      [%unsubscribe request-id=@ud subscription-id=@ud]
      ::  %delete: kills a channel
      ::
      [%delete ~]
  ==
::  clog-timeout: the delay between acks after which clog-threshold kicks in
::
++  clog-timeout     ~s30
::  clog-threshold: maximum per-subscription event buildup, after clog-timeout
::
++  clog-threshold   50
::  channel-timeout: the delay before a channel should be reaped
::
++  channel-timeout  ~h12
::  session-timeout: the delay before an idle session expires
::
++  session-timeout  ^?
  |%
  ++  auth       ~d30
  ++  guest      ~d7
  ++  new-guest  ~m5
  ++  tmp        ~s5
  --
::  +tmp-token-timeout: the delay before a tmp subdomain auth token expires
::
++  tmp-token-timeout  ~s30
::  +tmp-code-timeout: the delay before an oauth authorization code expires
::
++  tmp-code-timeout  ~m10
::  eauth-timeout: max time we wait for remote scry response before serving 504
::  eauth-cache-rounding: scry case rounding for cache hits & clock skew aid
::
++  eauth-timeout         ~s50
++  eauth-cache-rounding  ~m5
--
::  utilities
::
=,  eyre-util
|%
++  ip-string
  |=  [ip=@if port=(unit @ud)]
  ^-  @t
  =+  t=(rsh 3 (scot %if ip))
  ?~  port  t
  (rap 3 t ':' (crip (a-co:co u.port)) ~)
::  +combine-octs: combine multiple octs into one
::
++  combine-octs
  |=  a=(list octs)
  ^-  octs
  :-  %+  roll  a
      |=  [=octs sum=@ud]
      (add sum p.octs)
  (can 3 a)
::  +coss: lowercase cord
::  +normalize-turf: ensure lowercase
::  +normalize-headers: ensure lowercase keys
::
++  coss
  |=  b=@t
  `@t`(run 3 b |=(a=@ ?.(&((gte a 'A') (lte a 'Z')) a (add 32 a))))
++  normalize-turf     (curr turn coss)
++  normalize-headers  (curr turn |=([k=@t v=@t] [(coss k) v]))
::  +make-vere-config: prepare for runtime consumption
::
++  make-vere-config
  |=  [domains=(set turf) risk=? config=http-config]
  ^-  vere-config
  =;  secure
    [%1 domains secure risk [log redirect]:config]
  %+  sort  ~(tap by secure.config)
  |=  [[a=turf *] [b=turf *]]
  =.  a  (flop a)
  =.  b  (flop b)
  ::  shorter before longer,
  ::  specifics before wildcards
  ::
  =+  [la lb]=[(lent a) (lent b)]
  ?:  (gth la lb)  |
  ?:  (gth lb la)  &
  |-  ^-  ?
  ?:  =(a b)  &
  ?~  a  |
  ?~  b  &
  ?:  =(%$ i.a)  |
  ?:  =(%$ i.b)  &
  $(a t.a, b t.b)
::  +parse-holm-url: the various /~/holm endpoints
::
++  parse-holm-url
  ^-  $-  nail
      %-  like
      $%  [%jump url=tape]
          [%sink =desk url=tape]
          [%gain tok=@uv]
      ==
  ;~  pose
    ;~(plug (cold %jump (jest '/~/holm/jump')) (star next))
    ;~(plug (cold %sink (jest '/~/holm/sink/')) sym fas (star next))
    ;~(plug (cold %gain (jest '/~/holm/gain/')) ;~(pfix (jest '0v') viz:ag))
  ==
::
++  cors
  |_  hez=header-list:http
  ++  method   (get-header:http 'access-control-request-method' hez)
  ++  headers  (get-header:http 'access-control-request-headers' hez)
  --
::
+$  target
  %+  each
    [[domain=turf port=(unit @ud)] desk=(unit desk)]
  [ip=@if port=(unit @ud)]
::
::  +prune-events: removes all items from the front of the queue up to :id
::
::    also produces, per request-id, the amount of events that have got acked,
::    for use with +subtract-acked-events.
::
++  prune-events
  =|  acked=(map @ud @ud)
  |=  [q=(qeu [id=@ud @ud channel-event]) id=@ud]
  ^+  [acked q]
  ::  if the queue is now empty, that's fine
  ::
  ?:  =(~ q)
    [acked ~]
  ::
  =/  next=[item=[id=@ud request-id=@ud channel-event] _q]  ~(get to q)
  ::  if the head of the queue is newer than the acknowledged id, we're done
  ::
  ?:  (gth id.item.next id)
    [acked q]
  ::  otherwise, note the ack, and check next item
  ::
  %_  $
    q  +:next
  ::
      acked
    =,  item.next
    %+  ~(put by acked)  request-id
    +((~(gut by acked) request-id 0))
  ==
::  +subtract-acked-events: update the subscription map's pending ack counts
::
++  subtract-acked-events
  |=  [acked=(map @ud @ud) unacked=(map @ud @ud)]
  ^+  unacked
  %+  roll  ~(tap by acked)
  |=  [[rid=@ud ack=@ud] unacked=_unacked]
  ?~  sus=(~(get by unacked) rid)
    unacked
  %+  ~(put by unacked)  rid
  ?:  (lte u.sus ack)  0
  (sub u.sus ack)
::  +find-channel-mode: deduce requested mode from headers
::
++  find-channel-mode
  |=  [met=method:http hes=header-list:http]
  ^-  ?(%json %jam)
  =+  ^-  [hed=@t jam=@t]
    ?:  ?=(%'GET' met)  ['x-channel-format' 'application/x-urb-jam']
    ['content-type' 'application/x-urb-jam']
  =+  typ=(bind (get-header:http hed hes) :(cork trip cass crip))
  ?:(=(`jam typ) %jam %json)
::  +parse-channel-request: parses a list of channel-requests
::
++  parse-channel-request
  |=  [mode=?(%json %jam) body=octs]
  ^-  (each (list channel-request) @t)
  ?-  mode
      %json
    ?~  maybe-json=(de:json:html q.body)
      |+'put body not json'
    ?~  maybe-requests=(parse-channel-request-json u.maybe-json)
      |+'invalid channel json'
    &+u.maybe-requests
  ::
      %jam
    ?~  maybe-noun=(bind (slaw %uw q.body) cue)
      |+'invalid request format'
    ?~  maybe-reqs=((soft (list channel-request)) u.maybe-noun)
      ~&  [%miss u.maybe-noun]
      |+'invalid request data'
    &+u.maybe-reqs
  ==
::  +parse-channel-request-json: parses a json list of channel-requests
::
::    Parses a json array into a list of +channel-request. If any of the items
::    in the list fail to parse, the entire thing fails so we can 400 properly
::    to the client.
::
++  parse-channel-request-json
  |=  request-list=json
  ^-  (unit (list channel-request))
  ::  parse top
  ::
  =,  dejs-soft:format
  =-  ((ar -) request-list)
  ::
  |=  item=json
  ^-  (unit channel-request)
  ::
  ?~  maybe-key=((ot action+so ~) item)
    ~
  ?:  =('ack' u.maybe-key)
    ((pe %ack (ot event-id+ni ~)) item)
  ?:  =('poke' u.maybe-key)
    %.  item
    %+  pe  %poke-json
    (ot id+ni ship+(su fed:ag) app+so mark+(su sym) json+some ~)
  ?:  =('subscribe' u.maybe-key)
    %.  item
    %+  pe  %subscribe
    (ot id+ni ship+(su fed:ag) app+so path+(su stap) ~)
  ?:  =('unsubscribe' u.maybe-key)
    %.  item
    %+  pe  %unsubscribe
    (ot id+ni subscription+ni ~)
  ?:  =('delete' u.maybe-key)
    `[%delete ~]
  ::  if we reached this, we have an invalid action key. fail parsing.
  ::
  ~
::  +eyre-html: html page response w/ security headers and standard head
::
++  eyre-html
  |=  [code=@ head=marl body=manx]
  ^-  simple-payload:http
  :-  :-  code
      :~  'content-type'^'text/html; charset=utf-8'
          'x-content-type-options'^'nosniff'
          'content-security-policy'^'frame-ancestors \'none\''
          'cache-control'^'no-store'  ::NOTE  slightly stronger than necessary
          'cross-origin-opener-policy'^'same-origin'  ::NOTE  only works on https
          ::NOTE  +fill-headers sets:
          ::      - cross-origin-resource-policy: same-origin
          ::      - content-security-policy: upgrade-insecure-requests (mb)
      ==
  %-  some
  %-  as-octt:mimes:html
  %+  weld  "<!DOCTYPE html>\0a"
  %-  en-xml:html
  =/  favicon  %+
    weld  "<svg width='10' height='10' viewBox='0 0 10 10' xmlns='http://www.w3.org/2000/svg'>"
          "<circle r='3.09' cx='5' cy='5' /></svg>"
  ;html
    ;head
      ;meta(charset "utf-8");
      ;meta(name "viewport", content "width=device-width, initial-scale=1, shrink-to-fit=no");
      ;link(rel "icon", type "image/svg+xml", href (weld "data:image/svg+xml;utf8," favicon));
      ;*  head
    ==
    ;+  body
  ==
::  +auth-styling: css for login and eauth pages
::
++  auth-styling
  ::TODO  self-host styles & fonts
  '''
  @import url("https://rsms.me/inter/inter.css");
  @font-face {
      font-family: "Source Code Pro";
      src: url("https://storage.googleapis.com/media.urbit.org/fonts/scp-regular.woff");
      font-weight: 400;
      font-display: swap;
  }
  :root {
    --red-soft: #FFEFEC;
    --red: #FF6240;
    --gray-100: #E5E5E5;
    --gray-400: #999999;
    --gray-800: #333333;
    --white: #FFFFFF;
  }
  html {
    font-family: Inter, sans-serif;
    height: 100%;
    margin: 0;
    width: 100%;
    background: var(--white);
    color: var(--gray-800);
    -webkit-font-smoothing: antialiased;
    line-height: 1.5;
    font-size: 16px;
    font-weight: 600;
    display: flex;
    flex-flow: row nowrap;
    justify-content: center;
  }
  body {
    display: flex;
    flex-flow: column nowrap;
    justify-content: center;
    max-width: 300px;
    padding: 1rem;
    width: 100%;
  }
  body.local #eauth,
  body.eauth #local {
    display: none;
    min-height: 100%;
  }
  #eauth input {
    /*NOTE dumb hack to get approx equal height with #local */
    margin-bottom: 15px;
  }
  body nav {
    background: var(--gray-100);
    border-radius: 2rem;
    display: flex;
    justify-content: space-around;
    overflow: hidden;
    margin-bottom: 1rem;
  }
  body nav div {
    width: 50%;
    padding: 0.5rem 1rem;
    text-align: center;
    cursor: pointer;
  }
  body.local nav div.local,
  body.eauth nav div.eauth {
    background: var(--gray-800);
    color: var(--white);
    cursor: default;
  }
  nav div.local {
    border-right: none;
    border-top-right-radius: 0;
    border-bottom-right-radius: 0;
  }
  nav div.eauth {
    border-left: none;
    border-top-left-radius: 0;
    border-bottom-left-radius: 0;
  }
  body > *,
  form > input {
    width: 100%;
  }
  form {
    display: flex;
    flex-flow: column;
    align-items: flex-start;
  }
  input {
    background: var(--gray-100);
    border: 2px solid transparent;
    padding: 0.5rem;
    border-radius: 0.5rem;
    font-size: inherit;
    color: var(--gray-800);
    box-shadow: none;
    width: 100%;
  }
  input:disabled {
    background: var(--gray-100);
    color: var(--gray-400);
  }
  input:focus {
    outline: none;
    background: var(--white);
    border-color: var(--gray-400);
  }
  input:invalid:not(:focus) {
    background: var(--red-soft);
    border-color: var(--red);
    outline: none;
    color: var(--red);
  }
  button[type=submit] {
    margin-top: 1rem;
  }
  button[type=submit], a.button {
    font-size: 1rem;
    padding: 0.5rem 1rem;
    border-radius: 0.5rem;
    background: var(--gray-800);
    color: var(--white);
    border: none;
    font-weight: 600;
    text-decoration: none;
  }
  input:invalid ~ button[type=submit] {
    border-color: currentColor;
    background: var(--gray-100);
    color: var(--gray-400);
    pointer-events: none;
  }
  span.guest, span.guest a {
    color: var(--gray-400);
  }
  span.failed {
    display: flex;
    flex-flow: row nowrap;
    height: 1rem;
    align-items: center;
    margin-top: 0.875rem;
    color: var(--red);
  }
  span.failed svg {
    height: 1rem;
    margin-right: 0.25rem;
  }
  span.failed path {
    fill: transparent;
    stroke-width: 2px;
    stroke-linecap: round;
    stroke: currentColor;
  }
  .mono {
    font-family: 'Source Code Pro', monospace;
  }
  @media all and (prefers-color-scheme: dark) {
  :root {
    --white: #000000;
    --gray-800: #E5E5E5;
    --gray-400: #808080;
    --gray-100: #333333;
    --red-soft: #7F1D1D;
  }
  }
  @media screen and (min-width: 30em) {
    html {
      font-size: 14px;
    }
  }
  '''
::  +login-page: internal page to login to an Urbit
::
++  login-page
  |=  $:  code=@ud
          [target-desk=(unit @t) redirect-url=(unit @t)]
          [our=@p identity=(unit identity) eauth=(unit ?) failed=?]
      ==
  ^-  simple-payload:http
  =+  redirect-str=?~(redirect-url "" (trip u.redirect-url))
  =+  desk-str=?~(target-desk "" (trip u.target-desk))
  %^  eyre-html  code
    :~
      ;title:"Urbit"
      ;style:"{(trip auth-styling)}"
      ;style:"{?^(eauth "" "nav \{ display: none; }")}"
      ;script:"our = '{(scow %p our)}';"
      ;script:'''
              let name, pass;
              function setup(isEauth) {
                name = document.getElementById('name');
                pass = document.getElementById('pass');
                if (isEauth) goEauth(); else goLocal();
              }
              function goLocal() {
                document.body.className = 'local';
                pass.focus();
              }
              function goEauth() {
                document.body.className = 'eauth';
                name.focus();
              }
              function doEauth() {
                if (name.value == our) {
                  event.preventDefault();
                  goLocal();
                }
              }
              '''
    ==
  ;body
    =class   "{?:(=(`& eauth) "eauth" "local")}"
    =onload  "setup({?:(=(`& eauth) "true" "false")})"
    ;div#local
      ;p:"Urbit ID"
      ;input(value "{(scow %p our)}", disabled "true", class "mono");
      ;+  ?:  ?=(?([~ [%ours ~] *] [~ [%real @] *]) identity)
          =/  name=tape
            ?.  ?=([~ [%real @] *] identity)  (scow %p our)
            (scow %p who.who.u.identity)
            ;div
              ;p:"Already authenticated as {name}"
              ;a.button/"{(trip (fall redirect-url '/'))}":"Continue"
            ==
      ;form(action "/~/login", method "post", enctype "application/x-www-form-urlencoded")
        ;p:"Access Key"
        ;input
          =type  "password"
          =name  "password"
          =id    "pass"
          =placeholder  "sampel-ticlyt-migfun-falmel"
          =class  "mono"
          =required  "true"
          =minlength  "27"
          =maxlength  "27"
          =pattern  "((?:[a-z]\{6}-)\{3}(?:[a-z]\{6}))";
        ;input(type "hidden", name "redirect", value redirect-str);
        ;input(type "hidden", name "desk", value desk-str);
        ;+  ?.  failed  ;span;
          ;span.failed
            ;svg(xmlns "http://www.w3.org/2000/svg", viewBox "0 0 16 16")
              ;path(d "m8 8 4-4M8 8 4 4m4 4-4 4m4-4 4 4");
            ==
            Key is incorrect
          ==
        ;button(type "submit"):"Continue"
      ==
    ==
    ;div#eauth
      ;form(action "/~/login", method "post", onsubmit "return doEauth()")
        ;p:"Urbit ID"
        ;input.mono
          =name  "name"
          =id    "name"
          =placeholder  "{(scow %p our)}"
          =required   "true"
          =minlength  "4"
          =maxlength  "57"
          =pattern    "~((([a-z]\{6})\{1,2}-\{0,2})+|[a-z]\{3})";
        ;p
          ; You will be redirected to your own web interface to authorize
          ; logging in to
          ;span.mono:"{(scow %p our)}"
          ; .
        ==
        ;input(type "hidden", name "redirect", value redirect-str);
        ;button(name "eauth", type "submit"):"Continue"
      ==
    ==
    ;*  ?:  ?=(?([~ [%ours ~] *] [~ [%real @] *]) identity)  ~
        =+  as="proceed as{?:(?=(?(~ [~ [%fake *] *]) identity) " guest" "")}"
        ;+  ;span.guest.mono
              ; Or try to
              ;a/"{(trip (fall redirect-url '/'))}":"{as}"
              ; .
            ==
    ;script:'''
            var failSpan = document.querySelector('.failed');
            if (failSpan) {
              document.querySelector("input[type=password]")
                .addEventListener('keyup', function (event) {
                  failSpan.style.display = 'none';
                });
            }
            '''
  ==
::  +logout-page: page w/ logout button
::
++  logout-page
  |=  [code=@ud redirect-url=(unit @t)]
  ^-  simple-payload:http
  =+  redirect-str=?~(redirect-url "" (trip u.redirect-url))
  %^  eyre-html  code
    :~
      ;title:"Urbit"
      ;style:"{(trip auth-styling)}"
    ==
  ;body
    ;div
      ;p:"Urbit ID"
      ;form(action "/~/logout", method "post", enctype "application/x-www-form-urlencoded")
        ;label(for "all")
          ;input
            =type     "checkbox"
            =id       "all"
            =name     "all"
            =value    "all"
            =style    "width: auto;";
          ; Log me out on all devices
        ==
        ;input(type "hidden", name "redirect", value redirect-str);
        ;button(type "submit"):"Log Out"
      ==
    ==
  ==
::  +eauth-error-page: render an eauth error reporting page
::
::    optionally redirects the user back to either the login page if we're
::    acting as server, or the host if we're the client.
::
++  eauth-error-page
  |=  $:  code=@ud
          $=  return
          $?  ~                  ::  no known return target
              [%server last=@t]  ::  we are the host, return to login
              [%client goal=@t]  ::  we are the client, return to host
      ==  ==
  ^-  simple-payload:http
  =/  return=(unit @t)
    ?-  return
      ~            ~
      [%server *]  %-  some
                   %^  cat  3  '/~/login?eauth&redirect='
                   (crip (en-urlt:html (trip last.return)))
      [%client *]  `goal.return  ::TODO  plus nonce? or abort?
    ==
  =/  msg=tape
    ?~  return  "Something went wrong!"
    "Something went wrong! You will be redirected back..."
  %^  eyre-html  code
    ^-  marl
    :*
      ;title:"Urbit"
      ;style:'''
             @import url("https://rsms.me/inter/inter.css");
             :root {
               --black60: rgba(0,0,0,0.6);
               --white: rgba(255,255,255,1);
             }
             html {
               font-family: Inter, sans-serif;
               height: 100%;
               margin: 0;
               width: 100%;
               background: var(--white);
               color: var(--black60);
               -webkit-font-smoothing: antialiased;
               line-height: 1.5;
               font-size: 12px;
               display: flex;
               flex-flow: row nowrap;
               justify-content: center;
             }
             body {
               display: flex;
               flex-flow: column nowrap;
               justify-content: center;
               max-width: 300px;
               padding: 1rem;
               width: 100%;
             }
             '''
      ?~  return  ~
      :_  ~
      ;meta(http-equiv "Refresh", content "5; url={(trip u.return)}");
    ==
  ;body:"{msg}"
::  +render-tang-to-marl: renders a tang and adds <br/> tags between each line
::
++  render-tang-to-marl
  |=  [wid=@u tan=tang]
  ^-  marl
  =/  raw=(list tape)  (zing (turn tan |=(a=tank (wash 0^wid a))))
  ::
  |-  ^-  marl
  ?~  raw  ~
  [;/(i.raw) ;br; $(raw t.raw)]
::  +render-tang-to-wall: renders tang as text lines
::
++  render-tang-to-wall
  |=  [wid=@u tan=tang]
  ^-  wall
  (zing (turn tan |=(a=tank (wash 0^wid a))))
::  +internal-server-error: 500 page, with a tang
::
++  internal-server-error  ::TODO  redundant with +error-page?
  |=  [authorized=? url=@t t=tang]
  ^-  simple-payload:http
  %^  eyre-html  500
    :~  ;title:"500 Internal Server Error"
    ==
  ;body
    ;h1:"Internal Server Error"
    ;p:"There was an error while handling the request for {(trip url)}."
    ;*  ?:  authorized
          ;=
            ;code:"*{(render-tang-to-marl 80 t)}"
          ==
        ~
  ==
::  +error-page: error page, with an error string if logged in
::
++  error-page
  |=  [code=@ud authorized=? url=@t t=tape]
  ^-  simple-payload:http
  =/  message=tape
    ?+  code  "{(scow %ud code)} Error"
      %400  "Bad Request"
      %403  "Forbidden"
      %404  "Not Found"
      %405  "Method Not Allowed"
      %500  "Internal Server Error"
    ==
  ::
  %^  eyre-html  code
    :~  ;title:"{(a-co:co code)} {message}"
    ==
  ;body
    ;h1:"{message}"
    ;p:"There was an error while handling the request for {(trip url)}."
    ;*  ?:  authorized
          ;=
            ;code:"{t}"
          ==
        ~
  ==
::  +find-suffix: returns [~ /tail] if :full is (weld :prefix /tail)
::
++  find-suffix
  |=  [prefix=path full=path]
  ^-  (unit path)
  ?~  prefix
    `full
  ?~  full
    ~
  ?.  =(i.prefix i.full)
    ~
  $(prefix t.prefix, full t.full)
::  +simplified-url-parser: returns [(each @if @t) (unit port=@ud)]
::
++  simplified-url-parser
  ;~  plug
    ;~  pose
      %+  stag  %ip
      =+  tod=(ape:ag ted:ab)
      %+  bass  256
      ;~(plug tod (stun [3 3] ;~(pfix dot tod)))
    ::
      (stag %site (cook crip (star ;~(pose dot alp))))
    ==
    ;~  pose
      (stag ~ ;~(pfix col dim:ag))
      (easy ~)
    ==
  ==
::  +host-sans-port: strip the :<port> from a host string
::
++  host-sans-port
  ;~  sfix
    %+  cook  crip
    %-  star
    ;~  less
      ;~(plug col (punt dem) ;~(less next (easy ~)))
      next
    ==
    (star next)
  ==
::  +per-server-event: per-event server core
::
++  per-server-event
  ~%  %eyre-per-server-event  ..part  ~
  ::  gate that produces the +per-server-event core from event information
  ::
  |=  [[eny=@ =duct now=@da rof=roof] state=server-state]
  =/  eyre-id  (scot %ta (cat 3 'eyre_' (scot %uv (sham duct))))
  |%
  ::  +request-local: bypass authentication for local lens connections
  ::
  ++  request-local
    |=  [secure=? =address =request:http]
    ^-  [(list move) server-state]
    ::
    =/  req=unpacked-request
      [secure request & [~ %have *@uv [[%ours ~] ~]]]
    ::
    %-  (trace 2 |.("{<duct>} creating local"))
    (request-to-app req %lens address)
  ::  +request: starts handling an inbound http request
  ::
  ++  request
    |=  [secure=? =address =request:http]
    ^-  [(list move) server-state]
    =*  headers  header-list.request
    =/  [secure=? host=(unit @t) =^address]
      =/  host=(unit @t)  (get-header:http 'host' headers)
      =*  same  [secure host address]
      ::  for requests from localhost, respect the "forwarded" header,
      ::  but only if a "via" header is also present, to prevent js request
      ::  forging shenanigans
      ::
      ?.  =([%ipv4 .127.0.0.1] address)        same
      ?~  (get-header:http 'via' headers)      same
      ?~  forwards=(params:forwarded headers)  same
      :+  (fall (secure:forwarded u.forwards) secure)
        (clap (host:forwarded u.forwards) host head)
      (fall (for:forwarded u.forwards) address)
    =*  proto-req  `unpacked-request`[secure request | ~ %drop ~]
    ::  according to spec, all http 1.1 connections must include a host header
    ::  (and for http 2 and 3, the same info should be in the ":authority"
    ::  pseudo-header). if they don't, we'll send a 400.
    ::
    ?.  ?=(^ host)
      ::TODO  should also make all other logic that has host=(unit @t) just be
      ::      host=@t, or better yet, host=turf
      ::
      %+  instant:response  proto-req
      (error-page 400 authenticated.proto-req url.request ~)
    =/  host=@t  u.host
    ::  parse the hostname from the request, then
    ::  either it's a naked ip address, or we
    ::  deduce the target scope from the known domain, based on known domains
    ::
    ::    example 1: request to mopfel.np.io:
    ::               `[domain=~['io' 'np' 'mopfel'] desk=~]
    ::    example 2: request to pals.mopfel.np.io:
    ::               `[domain=~['io' 'np' 'mopfel'] desk=`%pals]
    ::
    ::  .proto-target: request target, with separate host and scope
    ::             either accessed by domain name:
    ::               .domain: "root" hostname, known domain
    ::               .port: request port
    ::               .desk: subdomain/scope of the request, if any
    ::             or by ip address:
    ::               .ip: request ip target
    ::               .port: request port
    ::
    =/  proto-target=(unit target)
      (target-from-host:host-util domains.state host)
    =?  proto-target  &(!risk.state ?=([~ %| *] proto-target))  ~
    ?~  proto-target
      %+  instant:response  proto-req
      [[421 ~] `(as-octs:mimes:html 'bad host')]
    =*  target  u.proto-target
    ::
    =/  origin  (get-header:http 'origin' headers)
    ::  respond to CORS preeflight requests automatically: allow cross-origin
    ::  GETs, but only allow cross-origin unsafe methods if the two origins
    ::  actually point to the same desk on this ship
    ::
    ?:  ?&  ?=(%'OPTIONS' method.request)
            ?=(^ origin)
            ?=(^ ~(method cors headers))
        ==
      =*  reject  (instant:response proto-req [403 ~] ~)
      ::  options request without origin header is malformed, reject always
      ::
      ?:  ?|  =('null' u.origin)
            ::
              =/  or=(unit [sec=? port=(unit @ud) doom=(each turf @if)])
                (rush u.origin =>(de-purl:html ;~(plug htts thor)))
              !?=([~ * * %& *] or)
          ==
        reject
      ::  in ip mode, never cross-origin with ourselves, so the origin is
      ::  surely foreign, so we reject.
      ::
      ?:  ?=(%| -.target)  reject
      =/  method  ((soft method:http) (need ~(method cors headers)))
      ?~  method  reject
      =/  auth-level
        (respect:auth secure host u.method headers [domains embedders]:state)
      ?:  ?=([%reject *] auth-level)
        reject
      ::NOTE  200, not 204, to work around browser stupidity
      =-  (instant:response proto-req [200 -] ~)
      =-  (murn - same)
      ^-  (list (unit [@t @t]))
      :~  `'access-control-allow-origin'^u.origin
          `'access-control-allow-methods'^u.method
          (bind ~(headers cors headers) (lead 'access-control-allow-headers'))
          ?:  ?=(%drop auth-level)  ~
          `'access-control-allow-credentials'^'true'
      ==
    ::TMP  /session.js for docket-era backcompat
    ?:  =('/session.js' url.request)
      ~&  '/session.js deprecated, use /~/host (or /~/name)'
      %^  instant:response  proto-req
        :-  200
        :~  ['content-type' 'text/javascript']
            ['cache-control' 'max-age=604800']
        ==
      `(as-octs:mimes:html (rap 3 'window.ship = "' (rsh 3 (scot %p our)) '";' ~))
    ::
    =/  =action
      (get-action-for-binding url.request)
    ::  .pathowner: desk that the target path is bound to (~ for eyre)
    ::
    ::    if pathowner is ~, the target endpoint is available across all
    ::    subdomains.
    ::    if it is a desk value, the target endpoint is only available at that
    ::    desk's subdomain, and any requests for the endpoint outside of that
    ::    will be redirected to the appropriate subdomain.
    ::
    =/  pathowner=(unit desk)
      ::  /~ paths always owned by eyre
      ::
      ?:  =('/~/' (end 3^3 url.request))    ~
      ?:  =('/_~_/' (end 3^5 url.request))  ~
      ::  handle paths owned by desks cache
      ::
      =+  cached=(~(get by cache.state) url.request)
      ?:  ?=([~ * ~ *] cached)  `desk.u.val.u.cached
      ::  other paths owned by whatever their binding corresponds to
      ::  (could still be eyre!)
      ::
      ?+  -.action  ~
        %gen  `desk.generator.action
      ::
          %app
        ::  make an exception for spider: it doesn't need our cross-domain
        ::  protections, it will instead read the provenance from the sap.bowl.
        ::
        ?:  =(%spider app.action)  ~
        ::  we need to look this up by scry every time,
        ::  storing the result in state could get stale.
        ::  we need to look this up before the +get-action-for-binding call,
        ::  because ... shenanigans?
        ::
        ~|  app=app.action
        =/  res=(unit (unit (cask vase)))
          (rof [~ ~] /eyre %gd [our app.action da+now] /$)
        ::  .res could be [~ ~] if the agent has never been run.
        ::  that will crash this assertion, and that's fine: the request would
        ::  get a non-200 eventually anyway.
        ::
        ?>  ?=([~ ~ %desk *] res)
        `!<(desk q.u.u.res)
      ==
    ::
    ::  when dealing with requests to domains on paths with non-eyre owners,
    ::  if the request targets the base subdomain, redirect to root. or:
    ::  if the domain is known, but doesn't match the pathowner (either because
    ::  it's requesting at the wrong subdomain, or at top-level for a subdomain
    ::  path), redirect to the subdomain that "owns" the requested url/cache-entry/binding.
    ::  (but don't do that for base-desk requests on root domain!)
    ::
    ?:  ?&  ?=(%& -.target)  ?=(^ pathowner)
            ?|  ?=([~ %base] desk.p.target)
            ?&  !=(pathowner desk.p.target)
                !&(?=(~ desk.p.target) ?=(%base u.pathowner))  ::  base on root
            ==  ==
            ?=(~ (get-header:http 'eyre-no-desk-redirect' headers))
        ==
      =/  target-url=@t
        %+  rap  3
        :~  '//'  ?:(=(%base u.pathowner) '' (cat 3 u.pathowner '.'))
            (host-string:host-util -.p.target)  url.request
        ==
      %+  instant:response  proto-req
      ?:  ?=(?(%'GET' %'HEAD') method.request)
        [[307 ['location' target-url]~] ~]
      ::  for unsafe methods, we serve 421: a redirect would make them fail
      ::  the 'same-origin' .auth-level check above anyway, so better to
      ::  return failure early
      ::
      [[421 ~] `(as-octs:mimes:html 'url not in scope')]
    ::
    =/  auth=auth-res
      %-  extract:auth
      =+  req=[[secure host target] pathowner method.request headers]
      =-  [our now domains.state embedders.state req -]
      |=  sid=@uv
      ?~  ses=(~(get by sessions.auth.state) sid)  ~
      `[identity expiry-time]:u.ses
    =*  proto-req  `unpacked-request`[secure request | auth]
    ::  if illicit auth was detected, reject the request wholesale
    ::
    ?:  ?=(%reject +<.auth)
      %+  instant:response  proto-req
      [[403 ~] `(as-octs:mimes:html reason.auth)]
    ::  the request provided authentication that's not (or no longer) valid.
    ::  to make sure they're aware, tell them 401, and if they provided a
    ::  cookie, make sure they expire it.
    ::
    ?:  ?=(%invalid +<.auth)
      %+  instant:response  proto-req
      =/  bod
        %-  as-octs:mimes:html
        %+  rap  3
        ~['invalid auth: ' reason.auth '. refreshing...']
      :_  `bod
      :-  401
      :*  ['cache-control' 'no-store']
          ['content-length' (crip (a-co:co p.bod))]
          ['refresh' '0']
          ?~  sid.auth  ~
          ['set-cookie' (session-cookie-string:authentication u.sid.auth secure ~)]~
      ==
    ::
    =/  req=unpacked-request
      :^  secure  request
        ?=([* %have @ [%ours ~] *] auth)
      auth
    =*  send-instant-data      (cury instant-data req)
    =*  send-instant-response  (cury instant:response req)
    ::
    ::  allow unauthenticated requests only for /~/oauth?op=token
    ::
    =?  auth  ?=([%oauth %token] action)
      [-.auth %drop ~]
    ::  subdomain authentication flow (%holm)
    ::
    ::    the %holm flow is used to obtain scoped cookies on subdomains
    ::    through three sequential sub-endpoints:
    ::      /jump: on subdomain, redirect to root (on root, to login)
    ::      /sink: on root, redirect to subdomain with tmp-token
    ::      /gain: on subdomain, consume tmp-token to mint cookie
    ::
    ::    auth check resulting in %negotiate (outside of holm flow) is
    ::    equivalent to the %holm %jump endpoint.
    ::
    ::    %holm is handled before most other request processing branches,
    ::    because it takes priority over them: once you're in the holm flow
    ::    it must runs its course.
    ::
    =?  .  &(?=(%negotiate +<.auth) !=(%holm -.action))  ::NOTE  tmi
      =.  action       [%holm ~]
      =.  url.request  (cat 3 '/~/holm/jump' url.request)
      .
    ?:  ?=(%holm -.action)
      =/  msg=tape  "holm: fail"
      =*  fail
        %-  send-instant-response
        (error-page 400 & url.request msg)
      ?:  ?=(%drop +<.auth)
        =.(msg "holm: cross-origin forbidden" fail)
      =/  session=(unit @uv)
        ?-  +<.auth
          %have             (some sid.auth)
          %negotiate        sid.auth
          %miss             ~
        ==
      =*  drop
        ?~  session  ~
        ['set-cookie' (session-cookie-string:authentication u.session secure ~)]~
      ::
      ?:  ?=(%| -.target)
        =.(msg "holm: no domain" fail)
      ::
      =/  stop  (rush url.request parse-holm-url)
      ?~  stop  =.(msg "holm: illegal url shape" fail)
      =*  step  u.stop
      ::
      ?-  -.step
        ::  %jump: initiate auth negotiation from subdomain
        ::
        ::    redirects to the root domain/~/holm/sink/[subdomain](target-url)
        ::    (or, if we're on root already, to the login page)
        ::
          %jump
        ::  make sure we clean up the old session, we won't return to it.
        ::  but never log out a root session!
        ::
        =^  moz1  state
          ?~  session        [~ state]
          ?~  desk.p.target  [~ state]
          (close-session:authentication u.session |)
        =^  moz2  state
          %-  send-instant-response
          ::  unsafe methods would get their method & body dropped by the
          ::  redirects, so better to fail early
          ::
          ?.  ?=(?(%'GET' %'HEAD') method.request)
            [[401 drop] `(as-octs:mimes:html 'bad session auth, no jump')]
          ?~  desk.p.target
            [[303 ['location' (crip "/~/login?redirect={url.step}")]~] ~]
          :_  ~
          :-  303
          :_  [['cache-control' 'no-store'] drop]
          :-  'location'
          %+  rap  3
          :~  '//'
              (host-string:host-util -.p.target)
              '/~/holm/sink/'  u.desk.p.target
              ?:(=("" url.step) '/' (crip url.step))
          ==
        [(weld moz1 moz2) state]
      ::
        ::  %sink: obtain tmp-token for authenticating into subdomain
        ::
        ::    mints a tmp-token for the subdomain specified in the url and
        ::    redirects to the sub.domain/~/holm/gain/[tmp-token]
        ::
          %sink
        ::  these checks always hold _together_,
        ::  because we never negotiate on/from a root domain
        ::
        ?^  desk.p.target
          =.(msg "holm: can't sink from subdomain" fail)
        ?:  ?=(%negotiate +<.auth)
          =.(msg "holm: unexpected negotiation auth during sink" fail)
        ::  if they provided no auth, mint them a new guest session:
        ::  having a parent session on root is required for tmp-token flow
        ::
        =^  [sid=@uv =identity]  state
          (session-from-auth:authentication authentication.req)
        =?  +.authentication.req  ?=(%drop +<.authentication.req)
          [%drop ~ sid identity]
        =?  +.authentication.req  ?=(%miss +<.authentication.req)
          [%miss ~ sid identity]
        ::
        =/  expiry=@da  (add now tmp-token-timeout)
        =^  tmp-token=@uv  authlets.auth.state
          =+  t=(end 3^16 (shas %holm eny))
          :-  t
          %+  ~(put by authlets.auth.state)  t
          [sid [desk.step (crip url.step)] expiry]
        =/  expire=move
          [duct %pass /holm/(scot %uv tmp-token) %b %wait expiry]
        =/  redirect-url=tape
          "//{(trip desk.step)}.{(trip (host-string:host-util -.p.target))}/~/holm/gain/{(scow %uv tmp-token)}"
        =^  moz=(list move)  state
          %-  send-instant-response
          [[303 ['location' (crip redirect-url)]~] ~]
        [[expire moz] state]
      ::
        ::  %gain: validate tmp-token from url and mint new scoped session
        ::
        ::    mints a new session based on the provided tmp-token, gives that
        ::    cookie in the response, and redirects to the stored target url
        ::
          %gain
        ?~  desk.p.target
          =.(msg "holm: can't gain on root domain" fail)
        ?<  ?=(%miss +<.auth)  ::NOTE  we only %miss on root
        ?~  authlet=(~(get by authlets.auth.state) tok.step)
          =.(msg "holm: invalid gain token" fail)
        ?:  (gth now expiry.u.authlet)
          =.  authlets.auth.state  (~(del by authlets.auth.state) tok.step)
          =.(msg "holm: expired gain token" fail)
        ?.  =(u.desk.p.target desk.target.u.authlet)
          =.(msg "holm: invalid gain scope" fail)
        ?~  parent-session=(~(get by sessions.auth.state) parent.u.authlet)
          =.(msg "holm: invalid gain parent" fail)
        ?^  scope.identity.u.parent-session
          =.(msg "holm: invalid gain parent scope" fail)
        =/  new-id=identity
          identity.u.parent-session(scope desk.p.target)
        =.  authlets.auth.state  (~(del by authlets.auth.state) tok.step)
        =^  o  state
          (start-session:authentication new-id `parent.u.authlet)
        =.  +.authentication.req  [%miss ~ session identity]:o
        =.  authenticated.req     ?=(%ours -.identity.o)
        =^  moz=(list move)  state
          %-  send-instant-response
          [[303 ['location' (rap 3 '//' host url.target.u.authlet ~)]~] ~]
        [[give-session-tokens moz] state]
      ==
    ~|  auth=+<.auth
    ?<  ?=(%negotiate +<.auth)  ::NOTE  handled as %holm action above
    ::
    ?>  ?=(?(%drop %miss %have) +<.auth)
    ::
    ^-  [moz=(list move) sat=server-state]
    ::  if we have no eauth endpoint yet, and the request is authenticated,
    ::  deduce it from the hostname
    ::
    =?  endpoint.auth.state
        ?&  authenticated.req
            ?=(~ auth.endpoint.auth.state)
        ==
      %-  (trace 2 |.("eauth: storing endpoint at {(trip host)}"))
      :+  user.endpoint.auth.state
        `(cat 3 ?:(secure 'https://' 'http://') host)
      now
    ::  redirect to https if insecure, redirects enabled
    ::  and secure port live
    ::
    ?:  ?&  !secure
            redirect.http-config.state
            ?=(^ secure.ports.state)
        ==
      =/  location=@t
        %+  rap  3
        :~  'https://'
            (rash host host-sans-port)
            ?:  =(443 u.secure.ports.state)
              ''
            (crip ":{(a-co:co u.secure.ports.state)}")
            url.request
        ==
      %-  send-instant-response
      :*  :-  status-code=301
          headers=['location' location]~
          data=~
      ==
    ::  handle HTTP scries
    ::
    ::TODO  known broken, but runtime should've handled these requests
    ?:  =('/_~_/' (end [3 5] url.request))
      (handle-http-scry req)
    ::  handle requests to the cache, if a non-empty entry exists
    ::
    ::REVIEWzz  move to be before most request logic?
    =/  cached=(unit [aeon=@ud val=(unit [=desk cache-entry])])
      (~(get by cache.state) url.request)
    ?:  &(?=([~ @ ^] cached) ?=(%'GET' method.request))
      (handle-cache-req req +.u.val.u.cached)
    ::  now that we've finished all the prep, remove eyre-authentication
    ::  headers from the request, to prevent abusive introspection.
    ::  take care to clear both http and https cookie keys.
    ::
    =.  header-list.request.req
      %+  murn  header-list.request.req
      |=  [k=@t v=@t]
      ^-  (unit [@t @t])
      =*  keep  (some k v)
      ?:  =(k 'authorization')  ~  ::TODO  reconsider
      ?.  =(k 'cookie')  keep
      ::  strip urbauth cookies from the cookie header, dropping it entirely
      ::  if that would make it empty. we're very permissive here, retaining
      ::  all other fields regardless of spec-compliance
      ::
      =;  n=(list @t)
        ?~(n ~ `[k (crip (join '; ' n))])
      %+  murn
        ::NOTE  +rash is fine, this never fails to parse
        %+  rash  v
        =+  w=(star (mask ' ' '\09' '\0a' ~))
        ;~(pfix w (most ;~(sfix mic w) (star ;~(less mic next))))
      =+  p=;~(plug (punt (jest '__Host-')) (jest 'urbauth-~') fed:ag tis)
      |=  c=tape
      ^-  (unit @t)
      ?:  ?|(=("" c) ?=(^ =+((p [1 1] c) q)))  ~
      `(crip c)
    ::
    ?-    -.action
      %logout   (handle-logout:authentication req target)
      %eauth    (on-request:eauth:authentication req target)
      %channel  (handle-request:by-channel req)
      %scry     (handle-scry req)
      %name     (handle-name req)
      %ip       (handle-ip req address)
      %boot     (handle-boot req)
      %sponsor  (handle-sponsor req)
    ::
        %gen
      =/  bek=beak  [our desk.generator.action da+now]
      =/  sup=spur  path.generator.action
      =/  ski       (rof [~ ~] /eyre %ca bek sup)
      =/  cag=cage  (need (need ski))
      ?>  =(%vase p.cag)
      =/  gat=vase  !<(vase q.cag)
      ::
      =^  [sid=@uv =identity]  state
        (session-from-auth:authentication authentication.req)
      =?  +.authentication.req  ?=(%drop +<.authentication.req)
        [%drop `[sid identity]]
      =?  +.authentication.req  ?=(%miss +<.authentication.req)
        [%miss `[sid identity]]
      ^-  [(list move) _state]
      ::
      =/  res=toon
        %+  mock
          :_  [%9 2 %0 1]  |.
          %+  slam
            %+  slam  gat
            !>([[now=now eny=eny bek=bek] ~ ~])
          !>([identity request.req])
        =;  ruf=roof  (look ruf [~ ~] /eyre)
        |=  [lyc=gang pov=path =omen]
        ::NOTE  .lyc and .pov directly from above
        ?>  =([~ ~] lyc)
        ?>  =(/eyre pov)
        =+  res=(permissioned-scry now rof ``desk.generator.action [~ ~] omen)
        ::TODO  preserve ~ vs [~ ~] result disambiguation?
        ?-(-.res %& ``p.res, %| ~)
      ?:  ?=(%2 -.res)
        %-  send-instant-response
        %:  internal-server-error
            authenticated.req
            url.request
            leaf+"generator crashed"
            p.res
        ==
      ?:  ?=(%1 -.res)
        %-  send-instant-response
        %:  internal-server-error
            authenticated.req
            url.request
            leaf+"scry blocked on"
            (fall (bind (bind ((soft path) p.res) smyt) (late ~)) ~)
        ==
      =/  result  ;;(simple-payload:http +.p.res)
      ::  ensure we have a valid content-length header
      ::TODO  consolidate with other content-length behavior
      ::
      ::    We pass on the response and the headers the generator produces, but
      ::    ensure that we have a single content-length header set correctly in
      ::    the returned if this has a body, and has no content-length if there
      ::    is no body returned to the client.
      ::
      =.  headers.response-header.result
        ?~  data.result
          (delete-header:http 'content-length' headers.response-header.result)
        ::
        %^  set-header:http  'content-length'
          (crip (a-co:co p.u.data.result))
        headers.response-header.result
      (send-instant-response result)
    ::
        %app
      ::  if the agent isn't running, we synchronously serve a 503
      ::
      ?.  !<(? q:(need (need (rof [~ ~] /eyre %gu [our app.action da+now] /$))))
        %-  send-instant-response
        %:  error-page
          503
          authenticated.req
          url.request
          "%{(trip app.action)} not running"
        ==
      (request-to-app req app.action address)
    ::
        %authentication
      (handle-request:authentication req target address)
    ::
        %oauth
      ::  don't allow oauth usage on root domain, because in domain mode
      ::  the client needs to know how to make requests to the appropriate
      ::  subdomain anyway. this is a gentle push/encouragement in that
      ::  direction, helping them avoid needless redirects or such scenarios.
      ::
      ?:  ?=(?([%& * ^] [%| *]) target)
        ~(handle-request oauth:authentication req action)
      %+  instant:response  req
      (error-page 400 authenticated.req url.request ~)
    ::
        %host
      %+  instant-data  req
      :+  200  'text/plain'
      (as-octs:mimes:html (scot %p our))
    ::
        %four-oh-four
      =/  status=@ud  ?:(authenticated.req 404 403)
      %+  instant:response  req
      (error-page status authenticated.req url.request ~)
    ==
  ::  +handle-ip: respond with the requester's ip
  ::
  ++  handle-ip
    |=  [req=unpacked-request =address]
    ^-  (quip move server-state)
    ?.  =(%'GET' method.request.req)
      %+  instant:response  req
      (error-page 405 & url.request.req "may only GET ip")
    %+  instant-data  req
    :+  200  'text/plain'
    =/  ip=@t
      ?-    address
          [%ipv4 *]
        (crip (tail ~(rend co [%$ %if +.address])))
      ::
          [%ipv6 *]
        %-  crip
        %+  scan  ~(rend co [%$ %is +.address])
        ;~(pfix dot (star ;~(pose (cold ':' dot) next)))
      ==
    (as-octs:mimes:html ip)
  ::  Get current sponsor of ship
  ::
  ++  galaxy-for
    |=  =ship
    ^-  @p
    =/  next  (^^sein:title rof /eyre our now ship)
    ?:  ?=(%czar (clan:title next))
      next
    $(ship next)
  ::
  ++  handle-sponsor
    |=  req=unpacked-request
    ^-  (quip move server-state)
    =*  url  url.request.req
    =/  crumbs  q:(rash url apat:de-purl:html)
    ?.  ?=([@t @t @t ~] crumbs)
      %+  instant:response  req
      %:  error-page
        400
        &
        url
        "Invalid input: Expected /~/boot/<ship=@p>"
      ==
    =/  ship
      %+  slaw
        %p
      i.t.t.crumbs
    ?~  ship
      %+  instant:response  req
      %:  error-page
        400
        &
        url
        "Invalid input: Expected /~/boot/<ship=@p>"
      ==
    %+  instant-data  req
    :+  200  'text/plain'
    (as-octs:mimes:html (scot %p (galaxy-for u.ship)))
  ::  Returns peer-state data for verifying sync status between ship and network.
  ::  Takes two path parameters - ship=@p and optional bone=@u.
  ::
  ::  Responds with a @uw jam of a noun containing:
  ::  version, sponsor, rift, life, bone as a unit (null if not provided), and
  ::  the last-acked message-num of the provided ship and bone as a unit (null if
  ::  bone is not provided).
  ::
  ::  Responds with a 404 error-page if either:
  ::  - Peer is not %known
  ::  - Bone was not found under peer (assuming bone was provided)
  ::
  ::REVIEW  should instantly 403 or 404 for non-galaxy hosts?
  ::
  ++  handle-boot
    |=  req=unpacked-request
    ^-  (quip move server-state)
    =*  url  url.request.req
    ?.  =(%'GET' method.request.req)
      %+  instant:response  req
      (error-page 405 & url "may only GET boot data")
    =/  crumbs  q:(rash url apat:de-purl:html)
    =>  .(crumbs `(pole knot)`crumbs)
    ?.  ?=([%'~' %boot ship=@t req=*] crumbs)
      %+  instant:response  req
      %:  error-page
        400
        &
        url
        "Invalid input: Expected /~/boot/<ship=@p> or /~/boot/<ship=@p>/<bone=@u>"
      ==
    =/  ship=(unit ship)  (slaw %p ship.crumbs)
    =/  bone=(unit @ud)
      ?.  ?=([bone=@t ~] req.crumbs)  ~
      (rush bone.req.crumbs dem)
    ?:  ?|  ?=(~ ship)
            &(?=([bone=@ ~] req.crumbs) ?=(~ bone))
        ==
      %+  instant:response  req
      %:  error-page
        400
        &
        url
        "Invalid input: Expected /~/boot/<ship=@p> or /~/boot/<ship=@p>/<bone=@u>"
      ==
    ::
    =/  des=(unit (unit cage))
      %:  rof
        [~ ~]
        /eyre
        %ax
        [our %$ da+now]
        :+  %boot  (scot %p u.ship)
        ?~(bone ~ [(scot %ud u.bone) ~])  :: XX
      ==
    ?.  ?=([~ ~ %noun *] des)
      %+  instant:response  req
      (error-page 404 & url "Peer {(scow %p u.ship)} not found.")
    =+  !<  [rift=@ud life=@ud bone=(unit @ud) last-acked=(unit @ud)]  q.u.u.des
    %+  instant-data  req
    :+  200  'application/octet-stream'
    %-  as-octs:mimes:html
    %-  jam
    ^-  boot
    [%1 (galaxy-for u.ship) rift life bone last-acked]
  ::  +handle-name: respond with the requester's @p
  ::
  ++  handle-name
    |=  req=unpacked-request
    ^-  (quip move server-state)
    ?.  =(%'GET' method.request.req)
      %+  instant:response  req
      (error-page 405 & url.request.req "may only GET name")
    ::  requests for /~/name must always resolve to an identity.
    ::  if the request provided no auth, mint a guest identity.
    ::
    =^  [sid=@uv =identity]  state
      (session-from-auth:authentication authentication.req)
    ::  only associate the session with the request (and serve the matching
    ::  set-cookie header) if auth was respected in the first place. in %drop
    ::  cases we don't want to send cookies.
    ::
    =?  +.authentication.req  ?=(%drop +<.authentication.req)
      [%drop `[sid identity]]
    =?  +.authentication.req  ?=(%miss +<.authentication.req)
      [%miss `[sid identity]]
    ::
    %+  instant-data  req
    :+  200  'text/plain'
    =/  nom=@p
      ?+(-.who.identity who.who.identity %ours our)
    (as-octs:mimes:html (scot %p nom))
  ::  +handle-http-scry: respond with scry result
  ::
  ++  handle-http-scry
    |=  req=unpacked-request
    |^  ^-  (quip move server-state)
    ?.  authenticated.req  (error-response 403 ~)
    ?.  =(%'GET' method.request.req)
      (error-response 405 "may only GET scries")
    ?~  rul=(parse-request-line url.request.req)
      (error-response 400 "unparsable url")
    =/  fqp  (fully-qualified site.u.rul)
    =/  mym
      %:  scry-mime
        now    rof
        `scope:(need (identity-from-auth:authentication authentication.req))
        [~ ~]  ext.u.rul  site.u.rul
      ==
    ?:  ?=(%| -.mym)  (error-response 500 p.mym)
    =*  mime  p.mym
    %+  instant:response  req
    :*  :-  status-code=200
        ^=  headers
          :~  ['content-type' (rsh 3 (spat p.mime))]
              ['content-length' (crip (a-co:co p.q.mime))]
              ['cache-control' ?:(fqp 'private, max-age=31536000' 'no-cache')]
              ['content-disposition' 'attachment']
              ['x-content-type-options' 'nosniff']
              ['content-security-policy' 'sandbox']
          ==
        data=[~ q.mime]
    ==
    ::
    ++  fully-qualified
      |=  a=path
      ^-  ?
      ?.  ?=([%'_~_' @ @ @ *] a)  %.n
      =/  vez  (vang | (en-beam [our %base da+now] ~))
      ?=  [~ [^ ^ ^ *]]  (rush (spat t.t.a) ;~(pfix fas gash:vez))
    ::
    ++  error-response
      |=  [status=@ud =tape]
      ^-  (quip move server-state)
      %+  instant:response  req
      (error-page status authenticated.req url.request.req tape)
    --
  ::  +handle-cache-req: respond with cached value, 404 or 500
  ::
  ++  handle-cache-req
    |=  [req=unpacked-request entry=cache-entry]
    ^-  (quip move server-state)
    ?:  &(auth.entry !authenticated.req)
      %+  instant:response  req
      (error-page 403 [authenticated url.request ~]:req)
    =*  body  body.entry
    ?-    -.body
        %payload
      ::  we don't fill headers for responses from the cache, because they
      ::  should've gotten their headers filled when the entry was added,
      ::  and we want to stay consistent with that exact response.
      ::
      %-  =>(response instant(fill-heads |))
      [req simple-payload.body]
    ==
  ::  +handle-scry: respond with scry result, 404 or 500
  ::
  ++  handle-scry
    |=  ruq=unpacked-request
    |^  ^-  (quip move server-state)
    ?.  authenticated.ruq
      (error-response 403 ~)
    ?.  =(%'GET' method.request.ruq)
      (error-response 405 "may only GET scries")
    ::  make sure the path contains an app to scry into
    ::
    ?~  req=(parse-request-line url.request.ruq)
      (error-response 400 "unparsable url")
    =.  site.u.req
      ?>  ?=([%'~' %scry *] site.u.req)
      t.t.site.u.req
    ?.  ?=(^ site.u.req)
      (error-response 400 "scry path must start with app name")
    ::  attempt the scry that was asked for and
    ::  verify scoped desk scry permissions
    ::
    =/  scry-path  (snoc t.site.u.req (fall ext.u.req %mime))
    =/  err-scry=(unit [@ud tape])
      =+  identity=(need (identity-from-auth:authentication authentication.ruq))
      ?~  scope=scope.identity  ~
      =+  pes=(do-scry %cx %$ /bond/[u.scope])
      ?.  ?=([~ ~ %bond *] pes)
        `[500 "could not resolve scry for {<u.scope>} permissions"]
      =+  !<(=bond:ward:clay q.u.u.pes)
      =/  =omen  [%gx [our i.site.u.req da+now] scry-path]
      ?:  (rite:guard:gall our peg.bond omen)  ~
      `[403 "scry denied for {<u.scope>}: {<(en-omen omen)>}"]
    ?^  err-scry  (error-response u.err-scry)
    ::
    =/  res=(unit (unit cage))  (do-scry %gx i.site.u.req scry-path)
    ?~  res    (error-response 500 "failed scry")
    ?~  u.res  (error-response 404 "no scry result")
    =*  mark   p.u.u.res
    =*  vase   q.u.u.res
    =/  heads
      ::  these headers prevent scry responses from rendering as pages in the
      ::  browser. they could contain malicious client code even though we let
      ::  it be loaded at essentially arbitrary domains.
      ::
      :~  ['content-disposition' 'attachment']
          ['x-content-type-options' 'nosniff']
          ['content-security-policy' 'sandbox']
      ==
    ?:  =(%mime mark)
      =/  =mime  !<(mime vase)
      %^  instant:response  ruq
        [200 ['content-type' (rsh 3 (spat p.mime))] heads]
      `q.mime
    ::  attempt to find conversion gate to mime
    ::
    =/  tub=(unit tub=tube:clay)
      (find-tube i.site.u.req mark %mime)
    ?~  tub  (error-response 500 "no tube from {(trip mark)} to mime")
    ::  attempt conversion, then send results
    ::
    =/  mym=(each mime tang)
      (mule |.(!<(mime (tub.u.tub vase))))
    =^  cards  state
      ?-  -.mym
        %|  (error-response 500 "failed tube from {(trip mark)} to mime")
        %&  %^  instant:response  ruq
              [200 ['content-type' (rsh 3 (spat p.p.mym))] heads]
            `q.p.mym
      ==
    [cards state]
    ::
    ++  find-tube
      |=  [dap=term from=mark to=mark]
      ^-  (unit tube:clay)
      =/  des=(unit (unit cage))
        (do-scry %gd dap /$)
      ?.  ?=([~ ~ *] des)  ~
      =+  !<(=desk q.u.u.des)
      =/  tub=(unit (unit cage))
        (do-scry %cc desk /[from]/[to])
      ?.  ?=([~ ~ %tube *] tub)  ~
      :-  ~
      !<(tube:clay q.u.u.tub)
    ::
    ++  do-scry
      |=  [care=term =desk =path]
      ^-  (unit (unit cage))
      (rof [~ ~] /eyre care [our desk da+now] path)
    ::
    ++  error-response
      |=  [status=@ud =tape]
      ^-  (quip move server-state)
      %+  instant:response  ruq
      (error-page status authenticated.ruq url.request.ruq tape)
    --
  ::  +request-to-app: subscribe to app and poke it with request data
  ::
  ++  request-to-app
    |=  [unpacked-request app=term =address]
    ^-  [(list move) server-state]
    =*  req  +<-
    ::  requests into userspace must always have an associated identity.
    ::  if the request provided no auth, mint a guest identity.
    ::
    =^  [suv=@uv =identity]  state
      (session-from-auth:^authentication authentication)
    =?  +.authentication  ?=(%drop +<.authentication)
      [%drop ~ suv identity]
    =?  +.authentication  ?=(%miss +<.authentication)
      [%miss ~ suv identity]
    ::  the request will be handled outside of eyre ("asynchronously"),
    ::  so store the connection in state before dispatching
    ::
    =.  connections.state
      (~(put by connections.state) duct [req [%app app] ~ 0])
    ::  subscribe to the agent and poke it with the request
    ::
    :_  state
    :~  %+  deal-as
          /watch-response/[eyre-id]
        [identity our app %watch /http-response/[eyre-id]]
      ::
        %+  deal-as
          /run-app-request/[eyre-id]
        :^  identity  our  app
        :+  %poke  %handle-http-request
        !>  ^-  [@ta inbound-request:eyre]
        [eyre-id authenticated secure address request]
    ==
  ::  +cancel-request: handles a request being externally aborted
  ::
  ++  cancel-request
    ^-  [(list move) server-state]
    ::
    ?~  connection=(~(get by connections.state) duct)
      ::  nothing has handled this connection
      ::
      [~ state]
    ::
    =.   connections.state  (~(del by connections.state) duct)
    ::
    ?-    -.action.u.connection
        %gen  [~ state]
        %app
      :_  state
      :_  ~
      =,  u.connection
      %-  (trace 1 |.("leaving subscription to {<app.action>}"))
      ::  requests to userspace are guaranteed to have an identity/session
      ::
      =+  identity=(need (identity-from-auth:^authentication authentication))
      (deal-as /watch-response/[eyre-id] identity our app.action %leave ~)
    ::
        %eauth
      ::NOTE  expiry timer will clean up cancelled eauth attempts
      [~ state]
    ::
        %channel
      on-cancel-request:by-channel
    ::
        ?(%scry %four-oh-four %name %host %ip %boot %sponsor %holm %authentication %logout %oauth)
      ::  it should be impossible for these to be asynchronous,
      ::  but also no clean-up needed, so don't crash just in case.
      ::  (crashing during %born handling is Very Bad.)
      ::
      [~ state]
    ==
  ::  +return-static-data-on-duct: returns one piece of data all at once
  ::
  ::REVIEWyy  instant-data vs instant:response callsites
  ::REVIEWyy  move into +response ?
  ++  instant-data
    |=  [req=unpacked-request code=@ content-type=@t data=octs]
    ^-  [(list move) server-state]
    %^  instant:response  req
      :-  status-code=code
      ^=  headers
      :~  ['content-type' content-type]
          ['content-length' (crip (a-co:co p.data))]
      ==
    `data
  ++  async-data  ::TODOyy  caller must bookkeep!!!!!!!
    |=  [code=@ content-type=@t data=octs]
    ^-  [(list move) server-state]
    %-  async-easy:response
    :_  `data
    :-  code
    :~  ['content-type' content-type]
        ['content-length' (crip (a-co:co p.data))]
    ==
  ::  +authentication: per-event authentication as this Urbit's owner
  ::
  ::    Right now this hard codes the authentication page using the old +code
  ::    system, but in the future should be pluggable so we can use U2F or
  ::    WebAuthn or whatever is more secure than passwords.
  ::
  ++  authentication
    |%
    ::  +session-from-auth: extract from & mb mint session for $auth-res
    ::
    ++  session-from-auth
      |=  auth=auth-res
      ^-  [[sid=@uv =identity] server-state]
      ::  shouldn't call this utility in cases where request gets rejected
      ::
      ?:  ?=(?(%reject %invalid %negotiate) +<.auth)
        ~|(%oops-session-from-rejected-request !!)
      ::NOTE  the %drop and %miss branches always mint root sessions
      ::
      ::    that may seem alarming, but it's fine. it's effectively dead code.
      ::    %miss only ever happens on root, per +extract:auth.
      ::    %drop is short-lived and cookie not given, so root is fine.
      ::    additionally, at the callsites for this arm, %drop and %miss
      ::    effectively never happen, instead getting caught earlier.
      ::
      ?-  +<.auth
        %drop  ?^(tmp.auth [[sid identity]:u.tmp.auth state] (start-session %tmp ~))
        %miss  ?^(new.auth [[sid identity]:u.new.auth state] (start-session %new-guest ~))
        %have  [[sid identity]:auth state]
      ==
    ::
    ++  session-id-from-auth
      |=  auth=auth-res
      ^-  (unit @uv)
      (bind (sesh-from-auth auth) head)
    ++  identity-from-auth
      |=  auth=auth-res
      ^-  (unit identity)
      (bind (sesh-from-auth auth) tail)
    ::  +handle-request: handles an http request for the login page
    ::
    ++  handle-request
      |=  $:  req=unpacked-request
              target=(each [[domain=turf port=(unit @ud)] desk=(unit desk)] [ip=@if port=(unit @ud)])
              =address
          ==
      ^-  [(list move) server-state]
      =*  request  request.req
      =/  identity=(unit identity)
        (identity-from-auth authentication.req)
      ::  parse the arguments out of request uri
      ::
      ?~  request-line=(parse-request-line url.request)
        %+  instant:response  req
        (login-page 400 [~ ~] our identity ~ %.n)
      =/  target-desk  (get-header:http 'desk' args.u.request-line)
      =?  target-desk  =(`'' target-desk)  ~
      =/  redirect     (get-header:http 'redirect' args.u.request-line)
      =?  redirect     =(`'' redirect)  ~
      =/  with-eauth=(unit ?)
        ?:  =(~ eauth-url:eauth)  ~
        `?=(^ (get-header:http 'eauth' args.u.request-line))
      ::  drop weird redirect params, only absolute url paths allowed
      ::
      ?:  ?|  &(?=(^ target-desk) !((sane %tas) u.target-desk))
              &(?=(^ redirect) |(!=('/' (end 3^1 u.redirect)) !(sane-url u.redirect)))
          ==
        %+  instant:response  req
        (login-page 400 [~ ~] our identity with-eauth %.n)
      ::  all /~/login requests on subdomains must redirect to root,
      ::  which is the only legitimate place for authentication requests
      ::
      ?:  ?=([%& * ^] target)
        ::TODOxx  refactor redirects into dedicated arm?
        %+  instant:response  req
        =;  next=@t  [[303 ['location' next]~] data=~]
        %+  rap  3
        :~  '//'
            (host-string:host-util -.p.target)
            '/~/login'
            '?desk='  u.desk.p.target
            ?:(=(`& with-eauth) '&eauth' '')
            ?^(redirect (cat 3 '&redirect=' (crip (en-urlt:html (trip u.redirect)))) '')
        ==
      ::  if we received a simple get: show the login page
      ::
      ::NOTE  we never auto-redirect, to avoid redirect loops with apps that
      ::      send unprivileged users to the login screen
      ::
      ?:  =('GET' method.request)
        %+  instant:response  req
        (login-page 200 [target-desk redirect] our identity with-eauth %.n)
      ::  if we are not a post, return an error
      ::
      ?.  =('POST' method.request)
        %+  instant:response  req
        (login-page 405 [~ ~] our identity with-eauth %.n)
      ::  we are a post, and must process the body type as form data
      ::
      ?~  body.request
        %+  instant:response  req
        (login-page 400 [~ ~] our identity with-eauth %.n)
      ::
      =/  parsed=(unit (list [key=@t value=@t]))
        (rush q.u.body.request yquy:de-purl:html)
      ?~  parsed
        %+  instant:response  req
        (login-page 400 [~ ~] our identity with-eauth %.n)
      ::
      =/  target-desk=(unit @t)  (get-header:http 'desk' u.parsed)
      =?  target-desk            =(`'' target-desk)  ~
      =/  redirect=(unit @t)     (get-header:http 'redirect' u.parsed)
      =?  redirect               =(`'' redirect)  ~
      ::  drop weird redirect params, only absolute url paths allowed
      ::
      ?:  ?|  &(?=(^ target-desk) !((sane %tas) u.target-desk))
              &(?=(^ redirect) |(!=('/' (end 3^1 u.redirect)) !(sane-url u.redirect)))
          ==
        %+  instant:response  req
        (login-page 400 [~ ~] our identity with-eauth %.n)
      ?^  (get-header:http 'eauth' u.parsed)
        ?~  ship=(biff (get-header:http 'name' u.parsed) (cury slaw %p))
          %+  instant:response  req
          (login-page 400 [target-desk redirect] our identity `& %.n)
        ::TODO  redirect logic here and elsewhere is ugly
        =/  base=@t
          %^  cat  3
            ?:(secure.req 'https://' 'http://')
          ?-  -.target
            %&  (host-string:host-util -.p.target)
            %|  (ip-string p.target)
          ==
        (start:server:eauth req u.ship `base (fall redirect '/'))
      ::
      =.  with-eauth  (bind with-eauth |=(? |))
      ?~  password=(get-header:http 'password' u.parsed)
        %+  instant:response  req
        (login-page 400 [target-desk redirect] our identity with-eauth %.n)
      ::  check that the password is correct
      ::
      ?.  =(u.password code)
        %+  instant:response  req
        (login-page 400 [target-desk redirect] our identity with-eauth %.y)
      ::  clean up the session they're changing out from
      ::
      =^  moz  state
        ?~  sid=(session-id-from-auth authentication.req)  [~ state]
        (close-session u.sid |)
      ::  initialize the new session
      ::
      =^  ses  state  (start-session [[%ours ~] ~] ~)
      ::NOTE  this forgets the original +.$auth-res of the request
      =.  +.authentication.req  [%miss ~ session identity]:ses
      =.  authenticated.req     &
      =.  identity             `identity.ses  ::NOTE  doesn't matter but good form
      ::  store the hostname used for this login, later reuse it for eauth.
      ::  avoid overwriting public domains with localhost or local domains.
      ::  (only use "top level" domains for this, no desk-subdomains, but this
      ::  is already checked above.)
      ::
      =?  endpoint.auth.state
          ?&  |(?=(%& -.target) ?=(~ auth.endpoint.auth.state))
              !?=([%& [[%localhost ~] *] *] target)
              !?=([%& [[%local *] *] *] target)
              !?=([%| %.127.0.0.1 *] target)
          ==
        =/  new-auth=@t
          %^  cat  3  ?:(secure.req 'https://' 'http://')
          ?-  -.target
            %&  (en-turf:html domain.p.target)
            %|  (rsh 3^1 (scot %if ip.p.target))
          ==
        %-  (trace 2 |.("eauth: storing endpoint at {(trip new-auth)}"))
        =,  endpoint.auth.state
        :+  user  `new-auth
        ::  only update the timestamp if the derived endpoint visibly changed.
        ::  that is, it's not hidden behind a user-provided hardcoded url,
        ::  and the new value is different from the old.)
        ::
        ?:(|(?=(^ user) =(`new-auth auth)) time now)
      ::
      =;  out=[moves=(list move) server-state]
        out(moves [give-session-tokens (weld moz moves.out)])
      ::NOTE  that we don't provide a 'set-cookie' header here.
      ::      +response does that for us.
      ::TODO  that should really also handle the content-length header for us,
      ::      somewhat surprising that it doesn't...
      %+  instant:response  req
      =/  bod=octs
        (as-octs:mimes:html (scot %uv session.ses))
      =/  col=[key=@t value=@t]
        ['content-length' (crip (a-co:co p.bod))]
      ?~  (get-header:http 'redirect' u.parsed)
        [200^~[col] `bod]
      =/  actual-redirect=@t  ?~(redirect '/' u.redirect)
      =?  actual-redirect   ?&  ?=(^ target-desk)
                                !=('' u.target-desk)
                                ?=([%& *] target)
                            ==
        %+  rap  3
        :~  '//'
            (host-string:host-util -.p.target)
            '/~/holm/sink/'  u.target-desk
            actual-redirect
        ==
      [303^~['location'^actual-redirect col] `bod]
    ::  +handle-logout: handles an http request for logging out
    ::
    ++  handle-logout
      |=  $:  req=unpacked-request
              target=(each [[domain=turf port=(unit @ud)] desk=(unit desk)] [ip=@if port=(unit @ud)])
          ==
      ^-  [(list move) server-state]
      =*  request  request.req
      ::  all /~/logout requests on subdomains must redirect to root,
      ::  which is the only legitimate place for authentication requests
      ::
      ?:  ?=([%& * ^] target)
          %+  instant:response  req
          =/  next=@t
            %+  rap  3
            :~  '//'
                (host-string:host-util -.p.target)
                url.request
            ==
          [[303 ['location' next]~] data=~]
      ::
      ?~  rel=(parse-request-line url.request.req)
        (instant:response req (logout-page 400 ~))
      ?:  ?=(%'GET' method.request)
        (instant:response req (logout-page 200 (get-header:http 'redirect' args.u.rel)))
      ?.  ?=(%'POST' method.request)
        (instant:response req (logout-page 405 ~))
      =/  parsed=(unit (list [key=@t value=@t]))
        ?~  body.request  `~
        (rush q.u.body.request yquy:de-purl:html)
      ?~  parsed
        (instant:response req (logout-page 400 ~))
      ::  whatever we end up doing, we always respond with a redirect
      ::
      =/  payload=simple-payload:http
        =/  redirect=(unit @t)  (get-header:http 'redirect' u.parsed)
        =?  redirect            =(`'' redirect)  ~
        =?  redirect  &(?=(^ redirect) |(!=('/' (end 3^1 u.redirect)) !(sane-url u.redirect)))
          ~
        :*  response-header=[303 ['location' (fall redirect '/~/login')]~]
            data=~
        ==
      ::  read options from the body
      ::  all: log out all sessions with this identity?
      ::  sid: which session do we log out? (defaults to requester's)
      ::  hos: host to log out from, for eauth logins (sid signifies the nonce)
      ::
      =/  all=?
        ?=(^ (get-header:http 'all' u.parsed))
      =/  sid=(unit @uv)
        =*  siq  (session-id-from-auth authentication.req)
        ?.  authenticated.req                     siq
        ?~  sid=(get-header:http 'sid' u.parsed)  siq
        ::  if you provided the parameter, but it doesn't parse, we just
        ::  no-op. otherwise, a poorly-implemented frontend might result in
        ::  accidental log-outs, which would be very annoying.
        ::
        (slaw %uv u.sid)
      =/  hos=(unit @p)
        ?.  authenticated.req  ~
        (biff (get-header:http 'host' u.parsed) (cury slaw %p))
      ?~  sid
        (instant:response req payload)
      ::  if this is an eauth remote logout, send the %shut
      ::
      =*  auth  auth.state
      ?:  ?=(^ hos)
        =^  moz  state  (instant:response req payload)
        :-  [(send-plea:client:eauth u.hos %0 %shut u.sid) moz]
        =/  book  (~(gut by visiting.auth) u.hos *logbook)
        =.  qeu.book  (~(put to qeu.book) u.sid)
        =.  visiting.auth  (~(put by visiting.auth) u.hos book)
        state
      ::  if the requester is logging themselves out, make them drop the cookie
      ::
      =?  headers.response-header.payload
          =(sid (session-id-from-auth authentication.req))
        :+  ['set-cookie' (session-cookie-string u.sid secure.req ~)]
          ['cache-control' 'no-store']
        headers.response-header.payload
      ::  close the session as requested, then send the response
      ::
      =^  moz1  state  (close-session u.sid all)
      =^  moz2  state  (instant:response req payload)
      [[give-session-tokens (weld moz1 moz2)] state]
    ::  +start-session: create a new session with %local or %guest identity
    ::
    ::TODO  maybe should take a =duct or unpacked-request arg so it can do
    ::      the "associate the new session with ..." step
    ++  start-session
      |=  [identity=?(%new-guest %tmp identity) parent=(unit @uv)]
      ^-  [[session=@uv =^identity] server-state]
      ::TODO  consider also checking that if there's a parent,
      ::      it has the same identity (ie %ours vs %real vs %fake)
      ?.  ?|  &(?=(@ identity) ?=(~ parent))
              &(?=(^ identity) ?=(~ scope.identity) ?=(~ parent))
              &(?=(^ identity) ?=(^ scope.identity) ?=(^ parent))
          ==
        ~|(%eyre-session-with-without-parent !!)
      =;  [key=@uv sid=^identity]
        =/  timeout=@dr
          =,  session-timeout
          ?-  identity
            ^           ?:(?=(%fake -.who.sid) new-guest auth)
            %new-guest  new-guest
            %tmp        tmp
          ==
        :-  [key sid]
        =-  state(sessions.auth -)
        =?  sessions.auth.state  ?=(^ parent)
          ~|  %eyre-session-orphan
          %+  ~(jab by sessions.auth.state)  u.parent
          |=  s=session
          ?>  ?=(%& -.scopes.s)
          s(p.scopes (~(put in p.scopes.s) key))
        %+  ~(put by sessions.auth.state)  key
        [sid ?~(parent &+~ |+u.parent) (add now timeout) ~]
      ::  create a new session with a fake identity
      ::
      :-  new-session-key
      ?^  identity  identity
      :_  scope=~
      :-  %fake
      ::  pre-scramble our ship name into its displayed value, and
      ::  truncate it to be at most moon-length, so that we can overlay
      ::  it onto the end of a comet name for visual consistency.
      ::  to prevent escalation, make sure the guest identity isn't ours.
      ::
      |-
      =;  nom=@p
        ?.  =(our nom)  nom
        $(eny (shas %next-name eny))
      %+  end  3^16
      %^  cat  3
        (end 3^8 (fein:ob our))
      (~(raw og (shas %fake-name eny)) 128)
    ::  +close-session: delete a session and its associated channels
    ::
    ::    if :all is true, deletes all sessions that share the same identity.
    ::    if this closes an %ours session, the caller is responsible for
    ::    also calling +give-session-tokens afterwards.
    ::
    ::    you MUST NEVER delete from sessions.auth.state by hand!
    ::    you MUST ALWAYS go through +close-session!
    ::    it does important bookkeeping wrt channels, eauth, etc.
    ::
    ::NOTE  the factoring here isn't perf-optimal, but it's legibility-optimal
    ++  close-session
      |=  [session-id=@uv all=?]
      ^-  [(list move) server-state]
      ?~  ses=(~(get by sessions.auth.state) session-id)
        [~ state]
      ::  close child sessions if we have them
      ::
      =/  kiz=(list @uv)
        ?.  ?=(%& -.scopes.u.ses)  ~
        ~(tap in p.scopes.u.ses)
      =|  moves=(list move)
      |-
      ?^  kiz
        =^  moz=(list move)  state
          (close-session i.kiz |)
        $(moves (weld moves moz), kiz t.kiz)
      ::  find .all sister parent ("aunt"?) sessions and close them
      ::
      =/  siz=(list @uv)
        ?.  all  ~
        %+  murn  ~(tap by sessions.auth.state)
        |=  [sid=@uv s=session]
        ^-  (unit _sid)
        =-  ?:(- `sid ~)
        ?&  !=(sid session-id)  ::  not ourselves just yet!
            =(who.identity.s who.identity.u.ses)
            ?=(%& -.scopes.s)
        ==
      =/  sez=(set @uv)  (sy session-id siz)
      |-
      ?^  siz
        =^  moz=(list move)  state
          (close-session i.siz |)
        $(moves (weld moves moz), siz t.siz)
      ::  if we have a parent session that wasn't deleted above,
      ::  update it to forget us
      ::
      =?  sessions.auth.state
          ?&  ?=(%| -.scopes.u.ses)
              (~(has by sessions.auth.state) p.scopes.u.ses)
          ==
        %+  ~(jab by sessions.auth.state)  p.scopes.u.ses
        |=  s=session
        ?>  ?=(%& -.scopes.s)
        s(p.scopes (~(del in p.scopes.s) session-id))
      ::  delete our session from state
      ::
      =.  sessions.auth.state
        (~(del by sessions.auth.state) session-id)
      ::  close all affected channels and send their responses
      ::
      =/  channels  ~(tap in channels.u.ses)
      |-  ^-  (quip move server-state)
      ?^  channels
        %-  %+  trace  1
            |.("{(trip i.channels)} discarding channel due to closed session")
        =^  moz  state
          (discard-channel:by-channel i.channels |)
        $(moves (weld moves moz), channels t.channels)
      ::  lastly, %real root sessions require additional cleanup
      ::
      ?.  &(?=(%real -.who.identity.u.ses) ?=(%& -.scopes.u.ses))
        [moves state]
      =^  moz=(list move)  visitors.auth.state
        %+  roll  ~(tap by visitors.auth.state)
        |=  [[nonce=@uv visa=visitor] [moz=(list move) viz=(map @uv visitor)]]
        =*  keep  [moz (~(put by viz) nonce visa)]
        ?^  +.visa                     keep
        ?.  (~(has in sez) sesh.visa)  keep
        :_  viz
        %+  weld  moz
        ?~  duct.visa  ~
        [(send-boon:server:eauth(duct u.duct.visa) %0 %shut nonce)]~
      [(weld moves moz) state]
    ::  +code: returns the same as |code
    ::
    ++  code
      ^-  @ta
      =/  res=(unit (unit cage))
        (rof [~ ~] /eyre %j [our %code da+now] /(scot %p our))
      (rsh 3 (scot %p ;;(@ q.q:(need (need res)))))
    ::  +session-cookie-string: compose session cookie
    ::
    ++  session-cookie-string
      |=  [sid=@uv secure=? extend=(unit @da)]
      ^-  @t
      %-  crip
      =/  max-age=tape
        %-  a-co:co
        ?~  extend  0
        (div (msec:milly (sub u.extend now)) 1.000)
      ;:  weld
        ?:(secure "__Host-" "")                       ::  on https, host-only
        "urbauth-{(scow %p our)}={(scow %uv sid)}; "  ::  local key, value
        "Path=/; "                                    ::  required by __Host-
        ?:(secure "Secure; " "")                      ::  required by __Host-
        "HttpOnly; "                                  ::  defense-in-depth
        "SameSite=Lax; "                              ::  defense-in-depth
        "Max-Age={max-age}; "                         ::  lifetime
      ==
    ::
    ++  oauth
      |_  [req=unpacked-request action=$~([%oauth %bad] $>(%oauth action))]
      +*  request  request.req
      ::  +handle-request: handles an http request for the oauth flow
      ::
      ++  handle-request
        ^-  [(list move) server-state]
        =*  error  (error-response 400 "invalid request" ~)
        ?~  r=(parse-request-line url.request)  error
        =*  args  args.u.r
        ?-  +.action
            %start
          ::  must be authenticated as/on desk
          ::
          ?.  ?=([* %have @ [[%ours ~] *]] authentication.req)
            %-  send-instant-response
            [[303 ['location' (crip "/~/login?redirect={(en-urlt:html (trip url.request))}")]~] ~]
          ?+  method.request  (error-response 405 "method not allowed" ~)
              %'GET'
            =*  auth-scope  scope.identity.authentication.req
            =/  [valid=? redirect=(unit @t) method=(unit @t)]
              (validate-request args)
            =/  c-state      (get-header:http 'state' args)
            =*  params       (bind redirect (late c-state))
            ?.  valid        (error-response 400 "invalid_request" params)
            ::  reject missing or unsupported response type
            ::
            ?~  response-t=(get-header:http 'response_type' args)
              (error-response 400 "invalid_request" params)
            ?:  !=('code' u.response-t)
              (error-response 400 "unsupported_response_type" params)
            ::  grant whatever scope if asked for if the provided auth can
            ::  reach it, or grant at the provided auth's scope as long as
            ::  it's not root
            ::
            =/  scope=(unit desk)
              =/  uri-scope    (get-header:http 'scope' args)
              ?~  uri-scope    auth-scope
              ?~  auth-scope   `u.uri-scope
              ?.  =(u.uri-scope u.auth-scope)  ~
              `u.auth-scope
            ?~  scope
              (error-response 400 "invalid_scope" params)
            ::  request passes checks, handle it
            ::
            %+  allow-access-auth  u.scope
            [redirect method (get-header:http 'code_challenge' args) c-state]
            ::
              %'POST'  tmp-code-response
          ==
          ::
            %token
          ?:  ?=(%'POST' method.request)  callback
          (error-response 405 "method not allowed" ~)
          ::
          %bad  error
        ==
      ::  query parameters must include either a valid redirect_uri and a
      ::  code_challenge for PKCE flow, or neither
      ::
      ++  validate-request
        |=  args=(list [key=@t value=@t])
        ^-  [valid=? redirect=(unit @t) method=(unit @t)]
        =/  redirect    (get-header:http 'redirect_uri' args)
        =/  challenge   (get-header:http 'code_challenge' args)
        =/  method      (get-header:http 'code_challenge_method' args)
        =.  method      ?~  method  `'plain'
                        ?.  |(=('plain' u.method) =('S256' u.method))  ~
                        `u.method
        ?~  redirect  [?=(~ challenge) ~ ~]
        ::  validate redirect_uri (RFC6749, RFC8252)
        =/  valid-redirect
          ?:  =('' u.redirect)  |
          =/  parsed=(unit purl:eyre)  (de-purl:html u.redirect)
          ::  reject any scheme lacking a '.' character (RFC8252)
          ::  like 'javascript:' and 'data:', but allowing 'io.tlon://blah'
          ::
          =*  valid-scheme
            =/  scheme=(unit @t)
              %+  rust  (trip u.redirect)
              ;~(sfix scem:de-purl:html col (star next))
            ?~  scheme  |
            ?=(^ (find "." (trip u.scheme)))
          ::
          ?&  (sane-url u.redirect)
              ?|  ?=([~ [%& *] *] parsed)           ::  allow https
                  ?&  ?=([~ [%| * %| @] *] parsed)  ::  http only on loopback
                      =(.127.0.0.1 p.r.p.u.parsed)
                  ==
                  &(?=(~ parsed) valid-scheme)      ::  reject dangerous scheme
          ==  ==
        ?.  valid-redirect  [| ~ method]
        ::  unsupported code_challenge_method
        ?~  method  [| redirect method]
        [&(?=(^ challenge) !=('' u.challenge)) redirect method]
      ::  serve oauth consent form
      ::
      ++  allow-access-auth
        |=  $:  scope=desk
                redirect=(unit @t)
                method=(unit @t)
                challenge=(unit @t)
                c-state=(unit @t)
            ==
        ^-  [(list move) server-state]
        =/  msg=tape
          ?~  redirect  "Authenticate as {<our>} in {<scope>}"
          "Authenticate on {(trip u.redirect)} as {<our>} in {<scope>}"
        =/  style
          '''
          .row {
            display: grid;
            grid-auto-flow: column;
            grid-auto-columns: 1fr;
            gap: 1rem;
            align-self: center;
          }
          form.consent {
            align-items: center;
            text-align: center;
          }
          '''
        %-  send-instant-response
        %^  eyre-html  200
          :~  ;title:"oAuth-{(trip scope)}"
              ;style:"{(trip (cat 3 auth-styling style))}"
          ==
        ;body
          ;form(action "/~/oauth?op=start", method "post", enctype "application/x-www-form-urlencoded", class "consent")
            ;input(type "hidden", name "scope", value (trip scope));
            ;+  ?~  redirect  ;/("")
            ;input(type "hidden", name "redirect_uri", value (trip u.redirect));
            ;+  ?~  challenge  ;/("")
            ;input(type "hidden", name "code_challenge", value (trip u.challenge));
            ;+  ?~  method  ;/("")
            ;input(type "hidden", name "code_challenge_method", value (trip u.method));
            ;+  ?~  c-state  ;/("")
            ;input(type "hidden", name "state", value (trip u.c-state));
            ;p: {msg}
            ;div.row
              ;button(type "submit", name "auth", value "allow"):"approve"
              ;button(type "submit", name "auth", value "reject"):"reject"
            ==
          ==
        ==
      ::  issue the authorization code
      ::
      ++  tmp-code-response
        ^-  [(list move) server-state]
        ::NOTE  checked during +handle-request dispatch
        ?>  ?=([* %have @ [[%ours ~] *]] authentication.req)
        =*  auth  authentication.req
        =*  error  (error-response 400 "invalid request" ~)
        ?~  body.request.req  error
        =/  parsed=(unit (list [key=@t value=@t]))
          (rush q.u.body.request.req yquy:de-purl:html)
        ?~  parsed  error
        ::  state: optional, echoed back to the client (RFC 6749)
        =/  c-state      (get-header:http 'state' u.parsed)
        =/  maybe-scope  (get-header:http 'scope' u.parsed)
        =/  redirect     (get-header:http 'redirect_uri' u.parsed)
        ?~  maybe-scope
          ?~  redirect  error
          (error-response 302 "invalid_request" `[u.redirect c-state])
        =/  scope=desk   u.maybe-scope
        ?.  |(?=(~ scope.identity.auth) =(u.scope.identity.auth scope))
          (error-response 403 "invalid_scope" ?~(redirect ~ `[u.redirect c-state]))
        ?.  =(`'allow' (get-header:http 'auth' u.parsed))
          (error-response 403 "access_denied" ?~(redirect ~ `[u.redirect c-state]))
        =/  challenge  (get-header:http 'code_challenge' u.parsed)
        =/  method     (get-header:http 'code_challenge_method' u.parsed)
        =/  from=(unit [url=@t challenge=@t method=?(%plain %'S256')])
          ?.  ?&  ?=(^ redirect)
                  &(?=(^ challenge) !=('' u.challenge))
                  &(?=(^ method) ?=(?(%plain %'S256') u.method))
              ==
            ~
          `[u.redirect u.challenge u.method]
        =*  sid     sid.auth
        =*  expiry  (add now tmp-code-timeout)
        =^  tmp-code=@uv  o-authlets.auth.state
          =/  c=@uv
            |-  ^-  @uv
            =/  code=@uv  (~(raw og (shas %oauth-code eny)) 128)
            ?.  (~(has by o-authlets.auth.state) code)
              code
            $(eny (shas %try-again code))
          :-  c
          %+  ~(put by o-authlets.auth.state)  c
          [sid scope from expiry]
        =/  expire=move
          [duct %pass /oauth/(scot %uv tmp-code) %b %wait expiry]
        =^  moz=(list move)  state
          %-  send-instant-response
          ?~  from
            %^  eyre-html  200
              :~  ;title:"oauth ({<scope>})"
                  ;style:"{(trip auth-styling)}"
              ==
            ;body
              ;p:"Oauth temporary code for {<scope>}:"
              ;pre(style "user-select: all;"):"{<tmp-code>}"
            ==
          =-  [[302 ['location' -] 'cache-control'^'no-store' ~] ~]
          %+  construct-url  url.u.from
          :*  'code='
              (scot %uv tmp-code)
              ?~  c-state  ~
              ['&state=' (crip (en-urlt:html (trip u.c-state))) ~]
          ==
        [[expire moz] state]
      ::  verify code, session, challenge(PKCE), and respond with
      ::  a scoped authorisation token
      ::
      ++  callback
        ^-  [(list move) server-state]
        =*  error
          |=  [err=tape description=tape]
          %-  send-instant-response
          :-  :-  400
              :~  'content-type'^'application/json;charset=UTF-8'
                  'cache-control'^'no-store'
                  'pragma'^'no-cache'
              ==
          `(as-octs:mimes:html (crip "\{\"error\":\"{err}\",\"error_description\":\"{description}\"}"))
        ?~  body.request.req
          (error "invalid_request" "missing request body")
        ?~  parsed=(rush q.u.body.request.req yquy:de-purl:html)
          (error "invalid_request" "can't parse body")
        ::  grant_type=authorization_code required
        ::
        ?~  grant-type=(get-header:http 'grant_type' u.parsed)
          (error "invalid_request" "grant_type required")
        ?.  =('authorization_code' u.grant-type)
          (error "invalid_request" "only authorization_code is supported")
        ?~  code=(get-header:http 'code' u.parsed)
          (error "invalid_request" "code required")
        ?~  num=(slaw %uv u.code)
          (error "invalid_request" "malformed code")
        ?~  oauthlet=(~(get by o-authlets.auth.state) u.num)
          (error "invalid_grant" "unknown code")
        =.  o-authlets.auth.state
          (~(del by o-authlets.auth.state) u.num)
        ::  if redirect_uri was sent in the authorization request
        ::  token request must include the same value (RFC6749)
        ::
        =*  from  from.u.oauthlet
        ?.  ?|  ?=(~ from)
                =(`url.u.from (get-header:http 'redirect_uri' u.parsed))
            ==
          (error "invalid_grant" "redirect_uri mismatch")
        ?:  (gth now expiry.u.oauthlet)
          (error "invalid_grant" "code expired")
        ::  if the parent session expired in the mean time, reject
        ::
        ?~  par=(~(get by sessions.auth.state) session.u.oauthlet)
          (error "invalid_grant" "session expired")
        ?:  (gth now expiry-time.u.par)
          (error "invalid_grant" "session expired")
        ?.  ?=([[%ours ~] *] identity.u.par)
          (error "invalid_grant" "unexpected session")
        ::  validate the verifier, required only in the PKCE flow
        ::
        =/  invalid=(unit [err=tape des=tape])
          ?~  from  ~
          =/  verifier  (get-header:http 'code_verifier' u.parsed)
          ?~  verifier  `["invalid_request" "code_verifier required"]
          =-  ?:  -  ~  `["invalid_grant" "code_verifier mismatch"]
          ?-  method.u.from
            %plain   =(challenge.u.from u.verifier)
            %'S256'  (verify-s256 u.verifier challenge.u.from)
          ==
        ?^  invalid  (error u.invalid)
        ::  start a new root session
        =^  root-sesh=[session=@uv =identity]  state
          (start-session:authentication [[%ours ~] ~] ~)
        ::  start a scoped session
        =^  kid-sesh=[session=@uv =identity]  state
          (start-session:authentication [[%ours ~] `scope.u.oauthlet] `session.root-sesh)
        ::  send the access token
        ::
        =^  moz=(list move)  state
          %-  send-instant-response
          :-  :-  200
              :~  'content-type'^'application/json;charset=UTF-8'
                  'cache-control'^'no-store'
                  'pragma'^'no-cache'
              ==
          `(as-octs:mimes:html (crip "\{\"access_token\":\"{(scow %uv session.kid-sesh)}\",\"token_type\":\"Bearer\"}"))
        [[give-session-tokens moz] state]
      ::  check verifier against the challenge (S256)
      ::
      ++  verify-s256
        |=  [verifier=@t challenge=@t]
        ^-  ?
        .=  challenge
        %-  ~(en base64:mimes:html | &)
        [32 (shax verifier)]
      ::
      ++  send-instant-response
        (cury instant:response req)
      ::
      ++  construct-url
        |=  [uri=@t append=(list @t)]
        %^  rap  3  uri
        :_  append
        ?~((rush uri (star ;~(less wut next))) '&' '?')
      ::
      ++  error-response
        |=  [code=@ud msg=tape redirect=(unit [uri=@t c-state=(unit @t)])]
        ^-  (quip move server-state)
        %-  send-instant-response
        ?~  redirect
          (error-page code & url.request msg)
        =-  [[302 ['location' -] 'cache-control'^'no-store' ~] ~]
        =/  c-state=(list @t)
          ?~  c-state.u.redirect  ~
          ['&state=' (crip (en-urlt:html (trip u.c-state.u.redirect))) ~]
        (construct-url uri.u.redirect 'error=' (crip msg) c-state)
    --
    ::
    ::
    ++  eauth
      =*  auth  auth.state
      |%
      ++  server
        |%
        ::  +start: initiate an eauth login attempt for the :ship identity
        ::
        ++  start
          ::TODO  .base could become @t
          |=  [req=unpacked-request =ship base=(unit @t) last=@t]
          ^-  [(list move) server-state]
          %-  (trace 2 |.("eauth: starting eauth into {(scow %p ship)}"))
          =/  nonce=@uv
            |-
            =+  n=(~(raw og (shas %eauth-nonce eny)) 64)
            ?.  (~(has by visitors.auth) n)  n
            $(eny (shas %try-again n))
          =/  visit=visitor  [~ `[duct now] ship base last ~]
          =.  visitors.auth  (~(put by visitors.auth) nonce visit)
          =.  connections.state
            %+  ~(put by connections.state)  duct
            [req [%eauth ~] ~ 0]
          :_  state
          ::  we delay serving an http response until we receive a scry %tune
          ::
          :~  (send-keen %keen ship nonce now)
              (start-timeout /visitors/(scot %uv nonce))
          ==
        ::  +on-tune: receive a client-url remote scry result
        ::
        ++  on-tune
          |=  [ship=@p nonce=@uv url=@t]
          ^-  [(list move) server-state]
          %-  (trace 2 |.("eauth: %tune from {(scow %p ship)}"))
          ::  guarantee the ship still controls the nonce
          ::
          =/  visa=visitor  (~(got by visitors.auth) nonce)
          ?>  &(?=(^ +.visa) =(ship ship.visa))
          ::  redirect the visitor to their own confirmation page
          ::
          =.  visitors.auth  (~(put by visitors.auth) nonce visa(pend ~))
          %-  async-easy:response(duct http:(need pend.visa))
          =;  url=@t  [303^['location' url]~ ~]
          %+  rap  3
          :~  url
              '?server='  (scot %p our)
              '&nonce='   (scot %uv nonce)
          ==
        ::  +on-plea: receive an eauth network message from a client
        ::
        ++  on-plea
          |=  [=ship plea=eauth-plea]
          ^-  [(list move) server-state]
          %-  (trace 2 |.("eauth: {(trip +<.plea)} from {(scow %p ship)}"))
          =;  res=[(list move) server-state]
            =^  moz  state  res
            [[[duct %give %done ~] moz] state]
          ?-  +<.plea
              %open
            ::  this attempt may or may not have been started in +start yet
            ::
            =/  visa=visitor
              %+  ~(gut by visitors.auth)  nonce.plea
              [~ ~ ship ~ '/' ~]
            ?>  ?=(^ +.visa)
            ?>  =(ship ship.visa)
            ::NOTE  that token might still be empty, in which case the http
            ::      client will probably signal an abort when they return
            ::
            =.  duct.visa      `duct
            =.  toke.visa      token.plea
            =.  visitors.auth  (~(put by visitors.auth) nonce.plea visa)
            ::  if the eauth attempt was started on our side, we may know the
            ::  specific base url the user used; make sure they go back there
            ::
            =/  url=@t
              %-  need
              ?~  base.visa  eauth-url
              eauth-url(user.endpoint.auth base.visa)
            [[(send-boon %0 %okay nonce.plea url)]~ state]
          ::
              %shut
            ::  the visitor wants the associated session gone.
            ::  check to make sure it's a session that's theirs!
            ::  if the session was already fully set up, we can depend on
            ::  +close-session. if not, do the (smaller) cleanup ourselves.
            ::
            ?~  visa=(~(get by visitors.auth) nonce.plea)
              ::  even though we cleaned it up (or never had it) they appear
              ::  to still have it. let them know it's gone on our end.
              ::
              [[(send-boon %0 %shut nonce.plea)]~ state]
            ?>  =(`duct duct.u.visa)
            ?>  ?-  +.u.visa
                  ::NOTE  +got:by safe because @ visa implies session existence
                  @  =([%real ship] who.identity:(~(got by sessions.auth) sesh.u.visa))
                  ^  =(ship ship.u.visa)
                ==
            ?@  +.u.visa  (close-session sesh.u.visa |)
            =.  visitors.auth  (~(del by visitors.auth) nonce.plea)
            [[(send-boon %0 %shut nonce.plea)]~ state]
          ==
        ::  +cancel: the client aborted the eauth attempt, so clean it up
        ::
        ++  cancel
          |=  [req=unpacked-request nonce=@uv last=@t]
          ^-  [(list move) server-state]
          ::  if the eauth attempt doesn't exist, or it was already completed,
          ::  we cannot cancel it
          ::
          ?~  visa=(~(get by visitors.auth) nonce)  [~ state]
          ?@  +.u.visa  [~ state]
          ::  delete the attempt, and go back to the login page
          ::
          %-  (trace 2 |.("eauth: cancelling login"))
          =.  visitors.auth  (~(del by visitors.auth) nonce)
          =^  moz  state
            =/  url=@t
              %^  cat  3  '/~/login?eauth&redirect='
              (crip (en-urlt:html (trip last)))
            (instant:response req 303^['location' url]~ ~)
          :_  state
          %+  weld  moz
          ?~  duct.u.visa  ~
          [(send-boon(duct u.duct.u.visa) %0 %shut nonce)]~
        ::  +expire: host-side cancel an eauth attempt if it's still pending
        ::
        ++  expire
          |=  nonce=@uv
          ^-  [(list move) server-state]
          ?~  visa=(~(get by visitors.auth) nonce)
            [~ state]
          ?@  +.u.visa  [~ state]
          %-  (trace 2 |.("eauth: expiring"))
          =^  moz  state
            ?~  pend.u.visa  [~ state]
            ?.  (~(has by connections.state) http.u.pend.u.visa)  [~ state]
            %-  async-easy:response(duct http.u.pend.u.visa)
            (eauth-error-page 503 %server last.u.visa)
          =?  moz  ?=(^ pend.u.visa)
            [(send-keen %yawn ship.u.visa nonce keen.u.pend.u.visa) moz]
          =.  visitors.auth  (~(del by visitors.auth) nonce)
          :_  state
          %+  weld  moz
          ?~  duct.u.visa  ~
          [(send-boon(duct u.duct.u.visa) %0 %shut nonce)]~
        ::  +finalize: eauth attempt was approved: mint the client a new session
        ::
        ::    gives the http response on the current duct
        ::
        ++  finalize
          |=  [req=unpacked-request =plea=^duct nonce=@uv =ship last=@t]  ::REVIEW  .plea-duct unused??
          ^-  [(list move) server-state]
          %-  (trace 2 |.("eauth: finalizing login for {(scow %p ship)}"))
          ::  clean up the session they're changing out from,
          ::  mint the new session,
          ::  associate it with the nonce,
          ::  and the finalization request,
          ::  and send the visitor the cookie + final redirect
          ::
          =^  moz1  state
            =+  sid=(session-id-from-auth authentication.req)
            ?~  sid  [~ state]
            (close-session u.sid |)
          =^  [sid=@uv =identity]  state
            (start-session [[%real ship] ~] ~)
          =.  visitors.auth
            %+  ~(jab by visitors.auth)  nonce
            |=(v=visitor v(+ sid))
          ::NOTE  may cause misleading response metadata if auth _was_ provided
          =.  +.authentication.req  [%miss ~ sid identity]
          =^  moz2  state
            ::NOTE  the cookie will be set for us based on session.req
            (instant:response req 303^['location' last]~ ~)
          [:(weld moz1 moz2) state]
        ::  +on-fail: we crashed or received an empty %tune, clean up
        ::
        ++  on-fail
          |=  [=ship nonce=@uv]
          ^-  [(list move) server-state]
          ::  if the eauth attempt doesn't exist, or it was already completed,
          ::  we can no-op here
          ::
          ?~  visa=(~(get by visitors.auth) nonce)  [~ state]
          ?@  +.u.visa  [~ state]
          ::  delete the attempt, and go back to the login page
          ::
          %-  (trace 2 |.("eauth: failed login"))
          =.  visitors.auth  (~(del by visitors.auth) nonce)
          =^  moz  state
            ?~  pend.u.visa  [~ state]
            %-  async-easy:response(duct http.u.pend.u.visa)
            (eauth-error-page 503 %server last.u.visa)
          :_  state
          %+  weld  moz
          ?~  duct.u.visa  ~
          [(send-boon(duct u.duct.u.visa) %0 %shut nonce)]~
        ::
        ::TODO  +on-request?
        ::
        ++  send-keen
          |=  [kind=?(%keen %yawn) =ship nonce=@uv =time]
          ^-  move
          %-  (trace 2 |.("eauth: %{(trip kind)} into {(scow %p ship)}"))
          ::  we round down the time to make it more likely to hit cache,
          ::  at the expense of not working if the endpoint changed within
          ::  the last +eauth-cache-rounding.
          ::
          =/  =wire       /eauth/keen/(scot %p ship)/(scot %uv nonce)
          =.   time       (sub time (mod time eauth-cache-rounding))
          =/  =spar:ames  [ship /e/x/(scot:h136 %da time)//eauth/url]
          [duct %pass wire %a ?-(kind %keen keen+[~ spar], %yawn yawn+spar)]
        ::
        ++  send-boon
          |=  boon=eauth-boon
          ^-  move
          %-  (trace 2 |.("eauth: sending {(trip +<.boon)}"))
          [duct %give %boon boon]
        --
      ::
      ++  client
        |%
        ::  +start: as the client, approve or abort an eauth attempt
        ::
        ::    assumes the duct is of an incoming eauth start/approve request
        ::
        ++  start
          |=  [req=unpacked-request host=ship nonce=@uv grant=?]
          ^-  [(list move) server-state]
          =/  token=@uv  (~(raw og (shas %eauth-token eny)) 128)
          ::  we always send an %open, because we need to redirect the user
          ::  back to the host. and we always set a timeout, because we may
          ::  not get a response quickly enough.
          ::
          :-  :~  (send-plea host %0 %open nonce ?:(grant `token ~))
                  (start-timeout /visiting/(scot %p host)/(scot %uv nonce))
              ==
          ::  make sure we aren't attempting with this nonce already,
          ::  then remember the secret so we can include it in the redirect
          ::
          =/  book  (~(gut by visiting.auth) host *logbook)
          ?<  (~(has by map.book) nonce)
          =.  visiting.auth
            %+  ~(put by visiting.auth)  host
            :-  (~(put to qeu.book) nonce)
            (~(put by map.book) nonce [`duct ?:(grant `token ~)])
          =.  connections.state
            %+  ~(put by connections.state)  duct
            [req [%eauth ~] ~ 0]
          state
        ::  +on-done: receive n/ack for plea we sent
        ::
        ++  on-done
          |=  [host=ship good=?]
          ^-  [(list move) server-state]
          %-  %-  trace
              ?:  good
                [2 |.("eauth: ack from {(scow %p host)}")]
              [1 |.("eauth: nack from {(scow %p host)}")]
          =/  book  (~(gut by visiting.auth) host *logbook)
          ?~  ~(top to qeu.book)
            %.  [~ state]
            (trace 0 |.("eauth: done on empty queue from {(scow %p host)}"))
          =^  nonce=@uv  qeu.book  ~(get to qeu.book)
          ?:  good
            =.  visiting.auth
              ?:  =([~ ~] book)
                (~(del by visiting.auth) host)
              (~(put by visiting.auth) host book)
            [~ state]
          =/  port  (~(get by map.book) nonce)
          ?~  port  [~ state]
          ::  delete the attempt/session, serve response if needed
          ::
          =.  visiting.auth
            =.  map.book
              (~(del by map.book) nonce)
            ?:  =([~ ~] book)
              (~(del by visiting.auth) host)
            (~(put by visiting.auth) host book)
          ::
          ?@  u.port       [~ state]
          ?~  pend.u.port  [~ state]
          %-  async-easy:response(duct u.pend.u.port)
          (eauth-error-page 503 ~)
        ::  +on-boon: receive an eauth network response from a host
        ::
        ::    crashes on unexpected circumstances, in response to which we
        ::    should abort the eauth attempt
        ::
        ++  on-boon
          |=  [host=ship boon=eauth-boon]
          ^-  [(list move) server-state]
          %-  (trace 2 |.("eauth: %{(trip +<.boon)} from {(scow %p host)}"))
          ?-  +<.boon
              %okay
            =/  book  (~(got by visiting.auth) host)
            =/  port  (~(got by map.book) nonce.boon)
            ?>  ?=(^ port)
            ?>  ?=(^ pend.port)
            ::  update the outgoing sessions map, deleting if we aborted
            ::
            =.  visiting.auth
              ?^  toke.port
                %+  ~(put by visiting.auth)  host
                :-  qeu.book
                ::NOTE  optimistic
                (~(put by map.book) nonce.boon now)
              =.  map.book
                (~(del by map.book) nonce.boon)
              ?:  =([~ ~] book)
                (~(del by visiting.auth) host)
              (~(put by visiting.auth) host book)
            ::  always serve a redirect, with either the token, or abort signal
            ::
            =;  url=@t
              %-  async-easy:response(duct u.pend.port)
              [303^['location' url]~ ~]
            %+  rap  3
            :*  url.boon
                '?nonce='  (scot %uv nonce.boon)
                ?~  toke.port  ['&abort']~
                ~['&token=' (scot %uv u.toke.port)]
            ==
          ::
              %shut
            ::  the host has deleted the corresponding session
            ::
            =.  visiting.auth
              =/  book
                (~(gut by visiting.auth) host *logbook)
              =.  map.book
                (~(del by map.book) nonce.boon)
              ?:  =([~ ~] book)
                (~(del by visiting.auth) host)
              (~(put by visiting.auth) host book)
            [~ state]
          ==
        ::
        ++  expire
          |=  [host=ship nonce=@uv]
          ^-  [(list move) server-state]
          =/  book  (~(gut by visiting.auth) host *logbook)
          =/  port  (~(get by map.book) nonce)
          ::  if the attempt was completed, we don't expire it
          ::
          ?~  port    [~ state]
          ?@  u.port  [~ state]
          ::  delete pending attempts, serve response if needed
          ::
          %-  %+  trace  1
              |.("eauth: attempt into {(scow %p host)} expired")
          =.  visiting.auth
            =.  map.book
              (~(del by map.book) nonce)
            ?:  =([~ ~] book)
              (~(del by visiting.auth) host)
            (~(put by visiting.auth) host book)
          ::
          ?~  pend.u.port  [~ state]
          ?.  (~(has by connections.state) u.pend.u.port)  [~ state]
          %-  async-easy:response(duct u.pend.u.port)
          (eauth-error-page 503 ~)
        ::
        ++  send-plea
          |=  [=ship plea=eauth-plea]
          ^-  move
          ::NOTE  no nonce in the wire, to avoid proliferating flows
          =/  =wire  /eauth/plea/(scot %p ship)
          %-  (trace 2 |.("eauth: {(trip +<.plea)} into {(scow %p ship)}"))
          [[/eyre/eauth/synthetic]~ %pass wire %a %plea ship %e /eauth/0 plea]
        ::
        ++  confirmation-page
          |=  [server=ship nonce=@uv]
          %^  eyre-html  200
            :~
              ;title:"Urbit"
              ;style:"{(trip auth-styling)}"
              ;style:'''
                     form {
                       border: 1px solid var(--black20);
                       border-radius: 4px;
                       padding: 1rem;
                       align-items: stretch;
                       font-size: 14px;
                     }
                     .red {
                       background: var(--black05) !important;
                       color: var(--black60) !important;
                       border: 1px solid var(--black60) !important;
                     }
                     code {
                       font-weight: bold;
                       font-family: "Source Code Pro", monospace;
                     }
                     button {
                       display: inline-block;
                     }
                     '''
            ==
          ;body
            ;form(action "/~/eauth", method "post")
              ; Hello, {(scow %p our)}.
              ; You are trying to log in to:
              ;code:"{(scow %p server)}"
              ;input(type "hidden", name "server", value (scow %p server));
              ;input(type "hidden", name "nonce", value (scow %uv nonce));
              ;button(type "submit", name "grant", value "grant"):"approve"
              ;button(type "submit", name "reject", class "red"):"reject"
            ==
          ==
        --
      ::  +on-request: http request to the /~/eauth endpoint
      ::
      ++  on-request
        |=  $:  req=unpacked-request
                target=(each [[domain=turf port=(unit @ud)] desk=(unit desk)] [ip=@if port=(unit @ud)])
            ==
        ^-  [(list move) server-state]
        =*  request  request.req
        ::  all /~/eauth requests on subdomains must redirect to root,
        ::  which is the only legitimate place for authentication requests
        ::
        ?:  ?=([%& * ^] target)
          %+  instant:response  req
          =/  next=@t
            %+  rap  3
            :~  '//'
                (host-string:host-util -.p.target)
                url.request
            ==
          [[303 ['location' next]~] data=~]
        ::  we may need the requester to log in before proceeding
        ::
        =*  login
          =;  url=@t  (instant:response req 303^['location' url]~ ~)
          %^  cat  3  '/~/login?redirect='
          (crip (en-urlt:html (trip url.request)))
        ::  or give them a generic, static error page in unexpected cases
        ::
        =*  error
          %+  instant:response  req
          (eauth-error-page 400 ~)
        ?~  rel=(parse-request-line url.request.req)
          error
        ::  GET requests either render the confirmation page,
        ::  or finalize an eauth flow
        ::
        ?:  ?=(%'GET' method.request)
          =/  args=(map @t @t)  (malt args.u.rel)
          =/  server=(unit @p)  (biff (~(get by args) 'server') (cury slaw %p))
          =/  nonce=(unit @uv)  (biff (~(get by args) 'nonce') (cury slaw %uv))
          =/  token=(unit @uv)  (biff (~(get by args) 'token') (cury slaw %uv))
          =/  abort=?           (~(has by args) 'abort')
          ::
          ?~  nonce  error
          ::
          ?^  server
            ::  request for confirmation page.
            ::  we know it's %have because we're .authenticated.req
            ::
            ?.  authenticated.req  login
            =/  book  (~(gut by visiting.auth) u.server *logbook)
            =/  door  (~(get by map.book) u.nonce)
            ?~  door
              ::  nonce not yet used, render the confirmation page as normal
              ::
              %+  instant:response  req
              (confirmation-page:client u.server u.nonce)
            ::  if we're still awaiting a redirect target, we choose to serve
            ::  this latest request instead
            ::
            ?@  u.door         error
            ?~  pend.u.door    error
            ::  track the new request in state
            ::
            =.  map.book       (~(put by map.book) u.nonce u.door(pend `duct))
            =.  visiting.auth  (~(put by visiting.auth) u.server book)
            =.  connections.state
              %+  ~(put by connections.state)  duct
              [req [%eauth ~] ~ 0]
            ::  resolve the previous request gracefully
            ::
            %-  async-data(duct u.pend.u.door)
            [202 'text/plain' (as-octs:mimes:html 'continued elsewhere...')]
          ::  important to provide an error response for unexpected states
          ::
          =/  visa=(unit visitor)  (~(get by visitors.auth) u.nonce)
          ?~  visa         error
          ?@  +.u.visa     error
          =*  error  %+  instant:response  req
                     (eauth-error-page 400 %server last.u.visa)
          ::  request for finalization, must either abort or provide a token
          ::
          ::NOTE  yes, this means that unauthenticated clients can abort
          ::      any eauth attempt they know the nonce for, but that should
          ::      be pretty benign
          ?:  abort  (cancel:^server req u.nonce last.u.visa)
          ?~  token  error
          ::  if this request provides a token, but the client didn't, complain
          ::
          ?~  toke.u.visa  error
          ::  verify the request
          ::
          ?.  =(u.token u.toke.u.visa)
            %-  (trace 1 |.("eauth: token mismatch"))
            error
          ?~  duct.u.visa  error
          (finalize:^server req u.duct.u.visa u.nonce ship.u.visa last.u.visa)
        ::
        ?.  ?=(%'POST' method.request)
          %+  instant:response  req
          (eauth-error-page 405 ~)
        ?.  authenticated.req  login
        ::  POST requests are always submissions of the confirmation page
        ::
        =/  args=(map @t @t)
          (malt (fall (rush q:(fall body.request *octs) yquy:de-purl:html) ~))
        =/  server=(unit @p)  (biff (~(get by args) 'server') (cury slaw %p))
        =/  nonce=(unit @uv)  (biff (~(get by args) 'nonce') (cury slaw %uv))
        =/  grant=?           =(`'grant' (~(get by args) 'grant'))
        ::
        =*  error   %+  instant:response  req
                    (eauth-error-page 400 ~)
        ?~  server  error
        ?~  nonce   error
        =/  book    (~(gut by visiting.auth) u.server *logbook)
        ?:  (~(has by map.book) u.nonce)  error
        (start:client req u.server u.nonce grant)
      ::
      ++  eauth-url
        ^-  (unit @t)
        =/  end=(unit @t)  (clap user.endpoint.auth auth.endpoint.auth head)
        ?~  end  ~
        `(cat 3 u.end '/~/eauth')
      ::
      ++  start-timeout
        |=  =path
        ^-  move
        [duct %pass [%eauth %expire path] %b %wait (add now eauth-timeout)]
      --
    --
  ::  +channel: per-event handling of requests to the channel system
  ::
  ::    Eyre offers a remote interface to gall through channels, which
  ::    are persistent connections on the server which can be disconnected and
  ::    reconnected on the client.
  ::
  ++  by-channel
    ::  moves: the moves to be sent out at the end of this event, reversed
    ::
    =|  moves=(list move)
    |%
    ::  +handle-request: handles an http request for the subscription system
    ::
    ++  handle-request
      |=  req=unpacked-request
      ^-  [(list move) server-state]
      =*  request  request.req
      ::  parse out the path key the subscription is on
      ::
      =+  request-line=(parse-request-line url.request)
      ?.  ?=([~ [* [@t @t @t ~]] *] request-line)
        ::  url is unparsable, or not of the form '/~/channel/'
        ::
        %+  instant:response  req
        (error-page 400 & url.request "malformed channel url")
      ::  channel-id: unique channel id parsed out of url
      ::
      =+  channel-id=i.t.t.site.u.request-line
      ::
      ?:  =('PUT' method.request)
        ::  PUT methods starts/modifies a channel, and returns a result immediately
        ::
        (on-put-request req channel-id)
      ::
      ?:  =('GET' method.request)
        (on-get-request req channel-id)
      ?:  =('POST' method.request)
        ::  POST methods are used solely for deleting channels
        (on-put-request req channel-id)
      ::
      %-  (trace 0 |.("session not a put"))
      %+  instant:response  req
      (error-page 405 & url.request "bad method for session endpoint")
    ::  +on-cancel-request: cancels an ongoing subscription
    ::
    ::    One of our long lived sessions just got closed. We put the associated
    ::    session back into the waiting state.
    ::
    ++  on-cancel-request
      ^-  [(list move) server-state]
      ::  lookup the session id by duct
      ::
      %-  (trace 1 |.("{<duct>} moving channel to waiting state"))
      ::
      ?~  maybe-channel-id=(~(get by duct-to-key.channel-state.state) duct)
        ((trace 0 |.("{<duct>} no channel to move")) `state)
      ::
      =/  maybe-session
        (~(get by session.channel-state.state) u.maybe-channel-id)
      ?~  maybe-session
        ((trace 1 |.("{<maybe-session>} session doesn't exist")) `state)
      ::
      =/  heartbeat-cancel=(list move)
        ?~  heartbeat.u.maybe-session  ~
        :~  %^  cancel-heartbeat-move
              u.maybe-channel-id
            date.u.heartbeat.u.maybe-session
          duct.u.heartbeat.u.maybe-session
        ==
      ::
      =/  expiration-time=@da  (add now channel-timeout)
      ::
      :-  %+  weld  heartbeat-cancel
        [(set-timeout-move u.maybe-channel-id expiration-time) moves]
      %_    state
          session.channel-state
        %+  ~(jab by session.channel-state.state)  u.maybe-channel-id
        |=  =channel
        ::  if we are canceling a known channel, it should have a listener
        ::
        ?>  ?=([%| *] state.channel)
        channel(state [%& [expiration-time duct]], heartbeat ~)
      ::
          duct-to-key.channel-state
        (~(del by duct-to-key.channel-state.state) duct)
      ==
    ::  +update-timeout-timer-for: sets a timeout timer on a channel
    ::
    ::    This creates a channel if it doesn't exist, cancels existing timers
    ::    if they're already set (we cannot have duplicate timers), and (if
    ::    necessary) moves channels from the listening state to the expiration
    ::    state.
    ::
    ++  update-timeout-timer-for
      |=  [mode=?(%json %jam) =identity channel-id=@t]
      ^+  ..update-timeout-timer-for
      ::  when our callback should fire
      ::
      =/  expiration-time=@da  (add now channel-timeout)
      ::  if the channel doesn't exist, create it and set a timer
      ::
      ?~  maybe-channel=(~(get by session.channel-state.state) channel-id)
        ::
        %_    ..update-timeout-timer-for
            session.channel-state.state
          %+  ~(put by session.channel-state.state)  channel-id
          [mode identity [%& expiration-time duct] 0 now ~ ~ ~ ~]
        ::
            moves
          [(set-timeout-move channel-id expiration-time) moves]
        ==
      ::  if the channel has an active listener, we aren't setting any timers
      ::
      ?:  ?=([%| *] state.u.maybe-channel)
        ..update-timeout-timer-for
      ::  we have a previous timer; cancel the old one and set the new one
      ::
      %_    ..update-timeout-timer-for
          session.channel-state.state
        %+  ~(jab by session.channel-state.state)  channel-id
        |=  =channel
        channel(state [%& [expiration-time duct]])
      ::
          moves
        :*  (cancel-timeout-move channel-id p.state.u.maybe-channel)
            (set-timeout-move channel-id expiration-time)
            moves
        ==
      ==
    ::
    ++  set-heartbeat-move
      |=  [channel-id=@t heartbeat-time=@da]
      ^-  move
      :^  duct  %pass  /channel/heartbeat/[channel-id]
      [%b %wait heartbeat-time]
    ::
    ++  cancel-heartbeat-move
      |=  [channel-id=@t heartbeat-time=@da =^duct]
      ^-  move
      :^  duct  %pass  /channel/heartbeat/[channel-id]
      [%b %rest heartbeat-time]
    ::
    ++  set-timeout-move
      |=  [channel-id=@t expiration-time=@da]
      ^-  move
      [duct %pass /channel/timeout/[channel-id] %b %wait expiration-time]
    ::
    ++  cancel-timeout-move
      |=  [channel-id=@t expiration-time=@da =^duct]
      ^-  move
      :^  duct  %pass  /channel/timeout/[channel-id]
      [%b %rest expiration-time]
    ::  +on-get-request: handles a GET request
    ::
    ::    GET requests connect to a channel for the server to send events to
    ::    the client in text/event-stream format.
    ::
    ++  on-get-request
      |=  [req=unpacked-request channel-id=@t]
      ^-  [(list move) server-state]
      =*  request  request.req
      ::  if the channel doesn't exist, we cannot serve it.
      ::  this 404 also lets clients know if their channel was reaped since
      ::  they last connected to it.
      ::
      ?.  (~(has by session.channel-state.state) channel-id)
        %+  instant:response  req
        (error-page 404 | url.request ~)
      ::
      =/  mode=?(%json %jam)
        (find-channel-mode %'GET' header-list.request)
      =^  [exit=? c=cord moves=(list move)]  state
        ::  the request may include a 'Last-Event-Id' header
        ::
        =/  maybe-last-event-id=(unit @ud)
          ?~  maybe-raw-header=(get-header:http 'last-event-id' header-list.request)
            ~
          (rush u.maybe-raw-header dum:ag)
        =/  channel
          (~(got by session.channel-state.state) channel-id)
        ::  we put some demands on the get request, and may need to do some
        ::  cleanup for prior requests.
        ::
        ::  make sure the requester's identity matches the channel creator's
        ::
        ?.  =(`identity.channel (identity-from-auth:authentication authentication.req))
          =^  mos  state
            %+  instant:response  req
            (error-page 403 | url.request ~)
          [[& '' mos] state]
        ::  make sure the request "mode" doesn't conflict with a prior request
        ::
        ::TODO  or could we change that on the spot, given that only a single
        ::      request will ever be listening to this channel?
        ?.  =(mode mode.channel)
          =^  mos  state
            %+  instant:response  req
            =;  msg=tape  (error-page 406 %.y url.request msg)
            "channel already established in {(trip mode.channel)} mode"
          [[& '' mos] state]
        ::  when opening an event-stream, we must cancel our timeout timer
        ::  if there's no duct already bound. else, kill the old request,
        ::  we will replace its duct at the end of this arm
        ::
        =^  cancel-moves  state
          ?:  ?=([%& *] state.channel)
            :_  state
            (cancel-timeout-move channel-id p.state.channel)^~
          =.  duct-to-key.channel-state.state
            (~(del by duct-to-key.channel-state.state) p.state.channel)
          =/  cancel-heartbeat
            ?~  heartbeat.channel  ~
            :_  ~
            %+  cancel-heartbeat-move  channel-id
            [date duct]:u.heartbeat.channel
          =-  [(weld cancel-heartbeat -<) ->]
          (async:response(duct p.state.channel) [%cancel ~])
        ::  flush events older than the passed in 'Last-Event-ID'
        ::
        =?  state  ?=(^ maybe-last-event-id)
          (acknowledge-events channel-id u.maybe-last-event-id)
        ::TODO  that did not remove them from the channel queue though!
        ::      we may want to account for maybe-last-event-id, for efficiency.
        ::      (the client _should_ ignore events it heard previously if we do
        ::      end up re-sending them, but _requiring_ that feels kinda risky)
        ::
        ::  combine the remaining queued events to send to the client
        ::
        =;  event-replay=cord
          [[| - cancel-moves] state]
        %-  roll  :_
          |=([a=cord b=cord] (cat 3 a b))
        =/  queue  events.channel
        =|  events=(list cord)
        |-
        ^+  events
        ?:  =(~ queue)
          events
        =^  head  queue  ~(get to queue)
        =,  p.head
        ::NOTE  these will only fail if the mark and/or json types changed,
        ::      since conversion failure also gets caught during first receive.
        ::      we can't do anything about this, so consider it unsupported.
        =/  said
          (channel-event-to-cord channel request-id channel-event)
        ?~  said  $
        $(events [(event-cord-to-event-stream id u.said) events])
      ?:  exit  [moves state]
      ::  send the start event to the client
      ::
      =^  http-moves  state
        ::  this is a long-lasting request/response,
        ::  so do the necessary bookkeeping
        ::
        =.  connections.state
          %+  ~(put by connections.state)  duct
          [req [%channel ~] ~ 0]
        %-  async:response
        :*  %start
            :-  200
            :~  ['content-type' 'text/event-stream']
                ['cache-control' 'no-cache']
                ['connection' 'keep-alive']
            ==
          ::
            ::  if we wouldn't otherwise send any data, send an early heartbeat
            ::  instead. some clients won't consider the connection established
            ::  until they've heard some bytes come over the wire.
            ::
            ?.  =(~ c)  (some (as-octs:mimes:html c))
            (some (as-octs:mimes:html ':\0a'))
          ::
            complete=%.n
        ==
      ::  associate this duct with this session key
      ::
      =.  duct-to-key.channel-state.state
        (~(put by duct-to-key.channel-state.state) duct channel-id)
      ::  associate this channel with the session cookie
      ::
      =.  sessions.auth.state
        %+  ~(jab by sessions.auth.state)
          (need (session-id-from-auth:authentication authentication.req))
        |=  =session
        session(channels (~(put in channels.session) channel-id))
      ::  initialize sse heartbeat
      ::
      =/  heartbeat-time=@da  (add now ~s20)
      =/  heartbeat  (set-heartbeat-move channel-id heartbeat-time)
      ::  record the mode & duct for future output,
      ::  and record heartbeat-time for possible future cancel
      ::
      =.  session.channel-state.state
        %+  ~(jab by session.channel-state.state)  channel-id
        |=  =channel
        %_  channel
          mode       mode
          state      [%| duct]
          heartbeat  (some [heartbeat-time duct])
        ==
      ::
      [[heartbeat :(weld http-moves moves)] state]
    ::  +acknowledge-events: removes events before :last-event-id on :channel-id
    ::
    ++  acknowledge-events
      |=  [channel-id=@t last-event-id=@u]
      ^-  server-state
      %_    state
          session.channel-state
        %+  ~(jab by session.channel-state.state)  channel-id
        |=  =channel
        ^+  channel
        =^  acked  events.channel
          (prune-events events.channel last-event-id)
        =.  unacked.channel
          (subtract-acked-events acked unacked.channel)
        channel(last-ack now)
      ==
    ::  +on-put-request: handles a PUT request
    ::
    ::    PUT requests send commands from the client to the server. We receive
    ::    a set of commands in JSON format in the body of the message.
    ::    channels don't exist until a PUT request is sent. it's valid for
    ::    this request to contain an empty list of commands.
    ::
    ++  on-put-request
      |=  [req=unpacked-request channel-id=@t]
      ^-  [(list move) server-state]
      =*  request  request.req
      ::  if the channel already exists, and is not of this identity, 403
      ::
      ::    the creation case happens in the +update-timeout-timer-for below
      ::
      ?:  ?~  c=(~(get by session.channel-state.state) channel-id)  |
          !=(`identity.u.c (identity-from-auth:authentication authentication.req))
        %+  instant:response  req
        (error-page 403 | url.request ~)
      ::  error when there's no body
      ::
      ?~  body.request
        %+  instant:response  req
        (error-page 400 %.y url.request "no put body")
      ::
      =/  mode=?(%json %jam)
        (find-channel-mode %'PUT' header-list.request)
      ::  if we cannot parse requests from the body, give an error
      ::
      =/  maybe-requests=(each (list channel-request) @t)
        (parse-channel-request mode u.body.request)
      ?:  ?=(%| -.maybe-requests)
        %+  instant:response  req
        (error-page 400 & url.request (trip p.maybe-requests))
      ::  if the requester provided no auth, mint them a new session
      ::  so that their channel has an identity associated with it
      ::
      =^  [sid=@uv =identity]  state
        (session-from-auth:authentication authentication.req)
      =?  +.authentication.req  ?=(%drop +<.authentication.req)
        [%drop ~ sid identity]
      =?  +.authentication.req  ?=(%miss +<.authentication.req)
        [%miss ~ sid identity]
      ::  check for the existence of the channel-id
      ::
      ::    if we have no session, create a new one set to expire in
      ::    :channel-timeout from now. if we have one which has a timer, update
      ::    that timer.
      ::
      =.  ..on-put-request  (update-timeout-timer-for mode identity channel-id)
      ::  for each request, execute the action passed in
      ::
      =+  requests=p.maybe-requests
      ::  gall-moves: put moves here first so we can flop for ordering
      ::  errors: if we accumulate any, discard the gall-moves and revert
      ::
      =|  gall-moves=(list move)
      =|  errors=(map @ud @t)
      =/  og-state  state
      =/  from=ship
        ?+(-.who.identity who.who.identity %ours our)
      |-
      ::
      ?~  requests
        ?:  =(~ errors)
          ::  everything succeeded, mark the request as completed
          ::
          =^  http-moves  state
            %+  instant:response  req
            :*  [status-code=204 headers=~]
                data=~
            ==
          ::
          [:(weld (flop gall-moves) http-moves moves) state]
        ::  some things went wrong. revert all operations & give 400
        ::
        %-  (trace 1 |.("{<channel-id>} reverting due to errors"))
        =.  state  og-state
        =^  http-moves  state
          %+  instant-data  req
          :+  400  'text/html'
          %-  as-octs:mimes:html
          %+  rap  3
          %+  turn  (sort ~(tap by errors) dor)
          |=  [id=@ud er=@t]
          (rap 3 (crip (a-co:co id)) ': ' er '<br/>' ~)
        [(weld http-moves moves) state]
      ::
      ?-    -.i.requests
          %ack
        ::  client acknowledges that they have received up to event-id
        ::
        %_  $
          state     (acknowledge-events channel-id event-id.i.requests)
          requests  t.requests
        ==
      ::
          ?(%poke %poke-json)
        =,  i.requests
        ::
        ?.  |(=(from our) =(ship our))
          =+  [request-id 'non-local operation']
          $(errors (~(put by errors) -), requests t.requests)
        ::
        =.  gall-moves
          =/  =wire  /channel/poke/[channel-id]/(scot %ud request-id.i.requests)
          :_  gall-moves
          ^-  move
          %+  deal-as
            /channel/poke/[channel-id]/(scot %ud request-id)
          :^  identity  ship  app
          ^-  task:agent:gall
          :+  %poke-as  mark
          ?-  -.i.requests
            %poke       [%noun !>(noun)]
            %poke-json  [%json !>(json)]
          ==
        ::
        $(requests t.requests)
      ::
          %subscribe
        =,  i.requests
        ::
        ?.  |(=(from our) =(ship our))
          =+  [request-id 'non-local operation']
          $(errors (~(put by errors) -), requests t.requests)
        ::
        ::TODO  could error if the subscription is a duplicate
        =.  gall-moves
          :_  gall-moves
          ^-  move
          %-  (trace 1 |.("subscribing to {<app>} on {<path>}"))
          %+  deal-as
            (subscription-wire channel-id request-id from ship app)
          [identity ship app %watch path]
        ::
        =.  session.channel-state.state
          %+  ~(jab by session.channel-state.state)  channel-id
          |=  =channel
          =-  channel(subscriptions -)
          %+  ~(put by subscriptions.channel)
            request-id
          [ship app path duct]
        ::
        $(requests t.requests)
      ::
          %unsubscribe
        =,  i.requests
        ::
        ?.  |(=(from our) =(ship our))
          =+  [request-id 'non-local operation']
          $(errors (~(put by errors) -), requests t.requests)
        ::
        =/  usession  (~(get by session.channel-state.state) channel-id)
        ?~  usession
          $(requests t.requests)
        =/  subscriptions  subscriptions:u.usession
        ::
        ?~  maybe-subscription=(~(get by subscriptions) subscription-id)
          ::  the client sent us a weird request referring to a subscription
          ::  which isn't active.
          ::
          %.  $(requests t.requests)
          =*  msg=tape  "{(trip channel-id)} {<subscription-id>}"
          (trace 0 |.("missing subscription in unsubscribe {msg}"))
        ::
        =.  gall-moves
          :_  gall-moves
          ^-  move
          =,  u.maybe-subscription
          %-  (trace 1 |.("leaving subscription to {<app>}"))
          %+  deal-as(duct duc)
            (subscription-wire channel-id subscription-id from ship app)
          [identity ship app %leave ~]
        ::
        =.  session.channel-state.state
          %+  ~(jab by session.channel-state.state)  channel-id
          |=  =channel
          %_  channel
            subscriptions  (~(del by subscriptions.channel) subscription-id)
            unacked        (~(del by unacked.channel) subscription-id)
          ==
        ::
        $(requests t.requests)
      ::
          %delete
        %-  (trace 1 |.("{<channel-id>} discarding due to %delete PUT"))
        =^  moves  state
          (discard-channel channel-id |)
        =.  gall-moves
          (weld gall-moves moves)
        $(requests t.requests)
      ::
      ==
    ::  +on-gall-response: sanity-check a gall response, send as event
    ::
    ++  on-gall-response
      |=  [channel-id=@t request-id=@ud extra=wire =sign:agent:gall]
      ^-  [(list move) server-state]
      ::  if the channel doesn't exist, we should clean up subscriptions
      ::
      ::    this is a band-aid solution. you really want eyre to have cleaned
      ::    these up on-channel-delete in the first place.
      ::    until the source of that bug is discovered though, we keep this
      ::    in place to ensure a slightly tidier home.
      ::
      ?.  ?&  !(~(has by session.channel-state.state) channel-id)
              ?=(?(%fact %watch-ack) -.sign)
              ?=([@ @ *] extra)
          ==
        (emit-event channel-id request-id sign)
      =/  =ship     (slav %p i.extra)
      =*  app=term  i.t.extra
      =*  msg=tape  "{(trip channel-id)} {(trip app)}"
      %-  (trace 0 |.("removing watch for non-existent channel {msg}"))
      :_  state
      :_  ~
      ^-  move
      =/  [as=@p old=?]
        ?+  t.t.extra  ~|([%strange-wire extra] !!)
          ~      [our &]
          [@ ~]  [(slav %p i.t.t.extra) |]
        ==
      =/  =wire  (subscription-wire channel-id request-id as ship app)
      %+  deal-as
        ::NOTE  we previously used a wire format that had the local identity
        ::      implicit, instead of explicit at the end of the wire. if we
        ::      detect we used the old wire here, we must re-use that format
        ::      (without id in the wire) for sending the %leave.
        ?:(old (snip wire) wire)
      [as ship app %leave ~]
    ::  +emit-event: records an event occurred, possibly sending to client
    ::
    ::    When an event occurs, we need to record it, even if we immediately
    ::    send it to a connected browser so in case of disconnection, we can
    ::    resend it.
    ::
    ::    This function is responsible for taking the event sign and converting
    ::    it into a text/event-stream. The :sign then may get sent, and is
    ::    stored for later resending until acknowledged by the client.
    ::
    ++  emit-event
      |=  [channel-id=@t request-id=@ud =sign:agent:gall]
      ^-  [(list move) server-state]
      ::
      =/  channel=(unit channel)
        (~(get by session.channel-state.state) channel-id)
      ?~  channel
        :_  state  :_  ~
        [duct %pass /flog %d %flog %crud %eyre-no-channel >id=channel-id< ~]
      ::  it's possible that this is a sign emitted directly alongside a fact
      ::  that triggered a clog & closed the subscription. in that case, just
      ::  drop the sign.
      ::  poke-acks are not paired with subscriptions, so we can process them
      ::  regardless.
      ::
      ?:  ?&  !?=(%poke-ack -.sign)
              !(~(has by subscriptions.u.channel) request-id)
          ==
        [~ state]
      ::  attempt to convert the sign to json.
      ::  if conversion succeeds, we *can* send it. if the client is actually
      ::  connected, we *will* send it immediately.
      ::
      =/  maybe-channel-event=(unit channel-event)
        (sign-to-channel-event sign u.channel request-id)
      ?~  maybe-channel-event  [~ state]
      =/  =channel-event  u.maybe-channel-event
      =/  said=(unit cord)
        (channel-event-to-cord u.channel request-id channel-event)
      =*  sending  &(?=([%| *] state.u.channel) ?=(^ said))
      ::
      =/  next-id  next-id.u.channel
      ::  if we can send it, store the event as unacked
      ::
      =?  events.u.channel  ?=(^ said)
        %-  ~(put to events.u.channel)
        [next-id request-id channel-event]
      ::  if it makes sense to do so, send the event to the client
      ::
      =?  moves  sending
        ^-  (list move)
        :_  moves
        ::NOTE  assertions in this block because =* is flimsy
        ?>  ?=([%| *] state.u.channel)
        :+  p.state.u.channel  %give
        ^-  gift
        :*  %response  %continue
        ::
            ^=  data
            :-  ~
            %-  as-octs:mimes:html
            (event-cord-to-event-stream next-id (need said))
        ::
            complete=%.n
        ==
      =?  next-id  ?=(^ said)  +(next-id)
      ::  update channel's unacked counts, find out if clogged
      ::
      =^  clogged  unacked.u.channel
        ::  only apply clog logic to facts.
        ::  and of course don't count events we can't send as unacked.
        ::
        ?:  ?|  !?=(%fact -.sign)
                ?=(~ said)
            ==
          [| unacked.u.channel]
        =/  num=@ud
          (~(gut by unacked.u.channel) request-id 0)
        :_  (~(put by unacked.u.channel) request-id +(num))
        ?&  (gte num clog-threshold)
            (lth (add last-ack.u.channel clog-timeout) now)
        ==
      ::  if we're clogged, or we ran into an event we can't serialize,
      ::  kill this gall subscription.
      ::
      =*  msg=tape  "on {(trip channel-id)} for {(scow %ud request-id)}"
      =/  kicking=?
        ?:  clogged
          ((trace 0 |.("clogged {msg}")) &)
        ?.  ?=(~ said)  |
        ((trace 0 |.("can't serialize event, kicking {msg}")) &)
      =?  moves      kicking
        :_  moves
        ::NOTE  this shouldn't crash because we
        ::      - never fail to serialize subscriptionless signs (%poke-ack),
        ::      - only clog on %facts, which have a subscription associated,
        ::      - and already checked whether we still have that subscription.
        =+  (~(got by subscriptions.u.channel) request-id)
        %-  (trace 1 |.("leaving subscription to {<app>}"))
        %+  deal-as
          (subscription-wire channel-id request-id identity.u.channel ship app)
        [identity.u.channel ship app %leave ~]
      ::  update channel state to reflect the %kick
      ::
      =?  u.channel  kicking
        %_  u.channel
          subscriptions  (~(del by subscriptions.u.channel) request-id)
          unacked        (~(del by unacked.u.channel) request-id)
          events         %-  ~(put to events.u.channel)
                         :+  next-id
                           request-id
                         (need (sign-to-channel-event [%kick ~] u.channel request-id))
        ==
      ::  if a client is connected, send the kick event to them
      ::
      =?  moves  &(kicking ?=([%| *] state.u.channel))
        :_  moves
        :+  p.state.u.channel  %give
        ^-  gift
        :*  %response  %continue
        ::
            ^=  data
            :-  ~
            %-  as-octs:mimes:html
            %+  event-cord-to-event-stream  next-id
            (need (channel-event-to-cord u.channel request-id %kick ~))
        ::
            complete=%.n
        ==
      =?  next-id   kicking  +(next-id)
      ::
      :-  (flop moves)
      %_    state
          session.channel-state
        %+  ~(put by session.channel-state.state)  channel-id
        u.channel(next-id next-id)
      ==
    ::  +sign-to-channel-event: strip the vase from a sign:agent:gall
    ::
    ++  sign-to-channel-event
      |=  [=sign:agent:gall =channel request-id=@ud]
      ^-  (unit channel-event)
      ?.  ?=(%fact -.sign)  `sign
      ?~  desk=(app-to-desk channel request-id)  ~
      :-  ~
      [%fact u.desk [p q.q]:cage.sign]
    ::  +app-to-desk
    ::
    ++  app-to-desk
      |=  [=channel request-id=@ud]
      ^-  (unit desk)
      =/  sub  (~(get by subscriptions.channel) request-id)
      ?~  sub
        ((trace 0 |.("no subscription for request-id {(scow %ud request-id)}")) ~)
      =/  des=(unit (unit cage))
        (rof [~ ~] /eyre %gd [our app.u.sub da+now] /$)
      ?.  ?=([~ ~ *] des)
        ((trace 0 |.("no desk for app {<app.u.sub>}")) ~)
      `!<(=desk q.u.u.des)
    ::  +channel-event-to-cord: render channel-event from request-id in specified mode
    ::
    ++  channel-event-to-cord
      |=  [=channel request-id=@ud =channel-event]
      ^-  (unit cord)
      ?-  mode.channel
        %json  %+  bind  (channel-event-to-json channel request-id channel-event)
               |=(j=json (en:json:html j))
        %jam   =-  `(scot %uw (jam -))
               [request-id channel-event]
      ==
    ::  +channel-event-to-json: render channel event as json channel event
    ::
    ++  channel-event-to-json
      ~%  %eyre-channel-event-to-json  ..part  ~
      |=  [=channel request-id=@ud event=channel-event]
      ^-  (unit json)
      ::  for facts, we try to convert the result to json
      ::
      =/  [from=(unit [=desk =mark]) jsyn=(unit sign:agent:gall)]
        ?.  ?=(%fact -.event)       [~ `event]
        ?:  ?=(%json mark.event)
          ?~  jsin=((soft json) noun.event)
            %.  [~ ~]
            (slog leaf+"eyre: dropping fake json for {(scow %ud request-id)}" ~)
          [~ `[%fact %json !>(u.jsin)]]
        ::  find and use tube from fact mark to json
        ::
        ::
        =*  have=mark  mark.event
        =/  convert=(unit vase)
          =/  cag=(unit (unit cage))
            (rof [~ ~] /eyre %cf [our desk.event da+now] /[have]/json)
          ?.  ?=([~ ~ *] cag)  ~
          `q.u.u.cag
        ?~  convert
          ((trace 0 |.("no convert from {(trip have)} to json")) [~ ~])
        ~|  "conversion failed from {(trip have)} to json"
        [`[desk.event have] `[%fact %json (slym u.convert noun.event)]]
      ?~  jsyn  ~
      %-  some
      =*  sign  u.jsyn
      =,  enjs:format
      %-  pairs
      ^-  (list [@t json])
      :-  ['id' (numb request-id)]
      ?-    -.sign
          %poke-ack
        :~  ['response' [%s 'poke']]
          ::
            ?~  p.sign
              ['ok' [%s 'ok']]
            ['err' (wall (render-tang-to-wall 100 u.p.sign))]
        ==
      ::
          %fact
        :+  ['response' [%s 'diff']]
          :-  'json'
          ~|  [%unexpected-fact-mark p.cage.sign]
          ?>  =(%json p.cage.sign)
          !<(json q.cage.sign)
        ::
        ?~  from  ~
        ['mark' [%s mark.u.from]]~
      ::
          %kick
        ['response' [%s 'quit']]~
      ::
          %watch-ack
        :~  ['response' [%s 'subscribe']]
          ::
            ?~  p.sign
              ['ok' [%s 'ok']]
            ['err' (wall (render-tang-to-wall 100 u.p.sign))]
        ==
      ==
    ::
    ++  event-cord-to-event-stream
      ~%  %eyre-cord-to-event-stream  ..part  ~
      |=  [event-id=@ud data=cord]
      ^-  cord
      %^  cat  3
      (cat 3 (cat 3 'id: ' (crip (a-co:co event-id))) '\0a')
      (cat 3 (cat 3 'data: ' data) '\0a\0a')
    ::
    ++  on-channel-heartbeat
      |=  channel-id=@t
      ^-  [(list move) server-state]
      ::
      =/  res
        %-  async:response
        :*  %continue
            data=(some (as-octs:mimes:html ':\0a'))
            complete=%.n
        ==
      =/  http-moves  -.res
      =/  new-state  +.res
      =/  heartbeat-time=@da  (add now ~s20)
      :_  %_    new-state
              session.channel-state
            %+  ~(jab by session.channel-state.state)  channel-id
            |=  =channel
            channel(heartbeat (some [heartbeat-time duct]))
          ==
      (snoc http-moves (set-heartbeat-move channel-id heartbeat-time))
    ::  +discard-channel: remove a channel from state
    ::
    ::    cleans up state, timers, and gall subscriptions of the channel
    ::
    ++  discard-channel
      |=  [channel-id=@t expired=?]
      ^-  [(list move) server-state]
      ::
      =/  usession=(unit channel)
        (~(get by session.channel-state.state) channel-id)
      ?~  usession
        [~ state]
      =/  session=channel  u.usession
      ::
      :_  %_    state
              session.channel-state
            (~(del by session.channel-state.state) channel-id)
          ::
              duct-to-key.channel-state
            ?.  ?=(%| -.state.session)  duct-to-key.channel-state.state
            (~(del by duct-to-key.channel-state.state) p.state.session)
          ==
      =/  heartbeat-cancel=(list move)
        ?~  heartbeat.session  ~
        :~  %^  cancel-heartbeat-move
              channel-id
            date.u.heartbeat.session
          duct.u.heartbeat.session
        ==
      =/  expire-cancel=(list move)
        ?:  expired  ~
        ?.  ?=(%& -.state.session)  ~
        =,  p.state.session
        [(cancel-timeout-move channel-id date duct)]~
      %+  weld  heartbeat-cancel
      %+  weld  expire-cancel
      ::  produce a list of moves which cancels every gall subscription
      ::
      %+  turn  ~(tap by subscriptions.session)
      |=  [request-id=@ud ship=@p app=term =path duc=^duct]
      ^-  move
      %-  (trace 1 |.("{<channel-id>} leaving subscription to {<app>}"))
      %+  deal-as(duct duc)
        (subscription-wire channel-id request-id identity.session ship app)
      [identity.session ship app %leave ~]
    --
  ::  +handle-gall-error: %poke or %watch got nacked, or bad mark %fact
  ::
  ++  handle-gall-error
    |=  =tang
    ^-  [(list move) server-state]
    ::
    ?~  connection-state=(~(get by connections.state) duct)
      %.  `state
      (trace 0 |.("{<duct>} error on invalid outstanding connection"))
    =*  connection  u.connection-state
    =/  moves-1=(list move)
      ?.  ?=(%app -.action.connection)
        %.  ~
        (trace 0 |.("{<duct>} poke-nack on non-app action: {<action.connection>}"))
      :_  ~
      =,  connection
      %-  (trace 1 |.("leaving subscription to {<app.action>}"))
      ::  requests to userspace are guaranteed to have an identity/session
      ::
      =+  identity=(need (identity-from-auth:^authentication authentication))
      (deal-as /watch-response/[eyre-id] identity our app.action %leave ~)
    ::
    =^  moves-2  state
      %-  async-easy:response
      %:  internal-server-error
          authenticated.connection
          url.request.connection
          tang
      ==
    [(weld moves-1 moves-2) state]
  ::  +response: xx check a response for correctness and send to earth
  ::
  ::    All outbound responses including %http-server generated responses need to go
  ::    through this interface because we want to have one centralized place
  ::    where we perform logging and state cleanup for connections that we're
  ::    done with.
  ::
  ++  response
    =/  fill-heads=?  &
    =;  response-engine
      |%
      ::  +instant:    fully respond to .request
      ::  +async-easy: fully respond to duct's request (MUST be in state)
      ::  +async:      potentially partial response to duct's request (ditto)
      ::
      ++  instant
        |=  [request=unpacked-request simple-payload:http]
        ^-  [(list move) server-state]
        (response-engine request %start response-header data complete=&)
      ++  async-easy
        |=  simple-payload:http
        (async %start response-header data &)
      ++  async  ::NOTE  *must* have put connection into state prior
        |=  =http-event:http
        (response-engine %async http-event)
      --
    |=  [request=$@(%async unpacked-request) =http-event:http]
    ^-  [(list move) server-state]
    ::  if a sync-handled request was passed in, response must be complete
    ::
    ?>  |(?=(%async request) ?=([%start * * %&] http-event))
    ::
    ?:  &(?=(%async request) !(~(has by connections.state) duct))
      ((trace 0 |.("{<duct>} unknown outstanding connection")) `state)
    =/  [req=unpacked-request res=[h=(unit response-header:http) b=@ud]]
      ?:  ?=(%async request)
        [- +>]:(~(got by connections.state) duct)
      ~|  %sync-start-bookkept-connection
      ?<  (~(has by connections.state) duct)
      [request ~ 0]
    ::
    |^  ^-  [(list move) server-state]
        ::
        ?-    -.http-event
        ::
            %start
          ?^  h.res
            ((trace 0 |.("{<duct>} error multiple start")) cancel-response)
          =*  headers  headers.response-header.http-event
          ::  auto-fill basic & important headers (content-length, cors...)
          ::
          =?  headers  fill-heads
            (fill-headers http-event req)
          ::  if at this point there's still a session associated with the
          ::  request, consider it live and, as necessary, extend that
          ::  session's + cookie's life if they were close to expiring.
          ::
          =^  nuh  sessions.auth.state
            %+  refresh-session
              headers
            [secure authentication]:req
          =.  headers  nuh
          ::  book-keep the connection's state:
          ::  if we're done responding, clear it from state if it was there,
          ::  if we may still continue, update the existing entry.
          ::
          =.  connections.state
            ?:  complete.http-event
              ::NOTE  technically always safe to delete
              ::      (and not necessary if ?=(^ request) aka "instant")
              ::      but this reiterates semantics nicely
              ?^  request  connections.state
              (~(del by connections.state) duct)
            ::
            ?>  ?=(%async request)  ::  see ?> above
            %-  (trace 2 |.("{<duct>} start"))
            %+  ~(jab by connections.state)  duct
            |=  connection=outstanding-connection
            %=  connection
              response-header  `response-header.http-event
              bytes-sent       ?~(data.http-event 0 p.u.data.http-event)
            ==
          ::
          pass-response
        ::
            %continue
          ?>  ?=(%async request)
          ?~  h.res
            %.  cancel-response
            (trace 0 |.("{<duct>} error continue without start"))
          ::
          =.  connections.state
            ?:  complete.http-event
              %-  (trace 2 |.("{<duct>} completed"))
              (~(del by connections.state) duct)
            ::
            %-  (trace 2 |.("{<duct>} continuing"))
            ?~  data.http-event
              connections.state
            ::
            %+  ~(jab by connections.state)  duct
            |=  connection=outstanding-connection
            =*  size  p.u.data.http-event
            connection(bytes-sent (add size bytes-sent.connection))
          ::
          pass-response
        ::
            %cancel
          ::  todo: log this differently from an ise.
          ::
          ((trace 1 |.("cancel http event")) cancel-response)
        ==
    ::
    ++  pass-response
      ^-  [(list move) server-state]
      [[duct %give %response http-event]~ state]
    ::
    ++  cancel-response
      ::  all +cancel-response call-sites should be for asynchronous responses
      ::  which should have a connection in state
      ::
      ?~  con=(~(get by connections.state) duct)
        %-  (trace 0 |.("{<duct>} cancelling unknown connection"))
        [[duct %give %response %cancel ~]~ state]
      ::  clean connection from state,
      ::  tell runtime to cancel response/close connection,
      ::  and if request went to an agent, leave the response subscription
      ::
      ^-  [(list move) server-state]
      :_  state(connections (~(del by connections.state) duct))
      :-  [duct %give %response %cancel ~]
      ?.  ?=(%app -.action.u.con)
        ~
      :_  ~
      =,  u.con
      %-  %+  trace  1
          |.("leaving subscription to {<app.action>}")
      ::  requests to userspace are guaranteed to have an identity/session
      ::
      =+  identity=(need (identity-from-auth:^authentication authentication))
      (deal-as /watch-response/[eyre-id] identity our app.action %leave ~)
    --
  ::  +fill-headers: xx
  ::
  ++  fill-headers
    |=  $:  http-event=$~([%start [500 ~] ~ &] $>(%start http-event:http))
            unpacked-request
        ==
    ^-  header-list:http
    =*  headers           headers.response-header.http-event
    =/  origin=(unit @t)  (get-header:http 'origin' header-list.request)
    ::  for developer debugging convenience, put info about how and what eyre
    ::  deduced about the request's authentication state.
    ::  note that this may include modifications eyre did on the auth, in
    ::  addition to what the requester provided.
    ::
    =.  headers
      :_  headers
      :-  'eyre-auth-info'
      %+  rap  3
      =*  a  authentication
      :^  'read='  =>(a ?~(from 'none' u.from))  '; '
      :^  'tag='   +<.a  '; '
      ?-  +<.authentication
        %reject     ['reason=' reason.a ~]
        %invalid    ['reason=' reason.a ?~(sid.a ~ ['; ' 'sid=' (scot %uv u.sid.a) ~])]
        %negotiate  ?~(sid.a ~ ['sid=' (scot %uv u.sid.a) ~])
        %drop       ['tmp=' ?~(tmp.a 'none' 'minted') ~]
        %miss       ['new=' ?~(new.a 'none' 'minted') ~]
        %have       ['kind=' -.who.identity.a ~]
      ==
    ::REVIEWyy  content-length headers behavior
    ::  ensure we have a matching content-length header
    ::
    :: =.  headers
    ::   ?.  ?&(complete.http-event ?=(^ data.http-event))
    ::     (delete-header:http 'content-length' headers)
    ::   %^  set-header:http  'content-length'
    ::     (crip (a-co:co p.u.data.http-event))
    ::   headers
    ::
    ::  if we're responding to a secure request, ensure that the client knows
    ::  to stick to the secure. userspace can opt out of this policy by setting
    ::  an eyre-no-uir header in the response
    ::
    =/  no-uir=?  ?=(^ (get-header:http 'eyre-no-uir' headers))
    =?  headers  &(secure !no-uir)
      ['content-security-policy'^'upgrade-insecure-requests' headers]
    =?  headers  no-uir
      (delete-header:http 'eyre-no-uir' headers)
    ::  ensure documents are treated as origin-keyed (not site-keyed)
    ::
    ::    browsers aren't _required_ to honor this, but it's defense-in-depth
    ::    against SharedArrayBuffer, WebAssembly.Memory sharing etc.
    ::    this prevents setting document.domain, but that's deprecated anyway.
    ::
    =.  headers
      (set-header:http 'origin-agent-cluster' '?1' headers)
    ::
    ::  if no cross-origin-resource-policy was specified,
    ::  default to strict same-origin
    ::
    =?  headers
        ?=(~ (get-header:http 'cross-origin-resource-policy' headers))
      ['cross-origin-resource-policy'^'same-origin' headers]
    ::
    headers
  ::  +refresh-session: if .sid is live but old, refresh it & add set-cookie
  ::
  ::    if .sid points to a session that still exists, and that session is
  ::    not super fresh anymore, refresh it and send the appropriate set-cookie
  ::    header. note that if we add set-cookie, we must also make the response
  ::    uncacheable for security reasons.
  ::
  ++  refresh-session
    |=  [headers=header-list:http secure=? auth=auth-res]
    ^-  [header-list:http _sessions.auth.state]
    =*  sessions    sessions.auth.state
    ::  if the session has expired since the request was opened,
    ::  tough luck, we don't create/revive sessions here
    ::
    =+  sid=(session-id-from-auth:authentication auth)
    ?~  ses=(biff sid ~(get by sessions))
      [headers sessions]
    ?:  (gth now expiry-time.u.ses)
      [headers sessions]
    ::
    =/  kind  ?:(?=(%fake -.who.identity.u.ses) %guest %auth)
    =/  timeout
      =,  session-timeout
      ?:(?=(%guest kind) guest auth)
    ::  if the session is temporary, or
    ::  if the session existed and isn't close to expiring yet, no-op
    ::
    ?:  ?|  ?=(%drop +<.auth)
        ?&  ?=(%have +<.auth)
            (gth (sub expiry-time.u.ses now) (div timeout 2))
        ==  ==
      ::TODOxx  delete from sessions if drop?
      [headers sessions]
    ::  only refresh a session on re-use.
    ::  if we're refreshing a child session, ensure its parent outlives it.
    ::
    =?  expiry-time.u.ses  ?=(%have +<.auth)
      (add now timeout)
    =?  sessions  ?=(%| -.scopes.u.ses)
      ~|  %eyre-bad-session-bookkeeping
      =+  par=(~(got by sessions) p.scopes.u.ses)
      ::NOTE  +max not strictly necessary, .expiry-time.u.ses _should_ always
      ::      be latest, since both sessions' expiry gets keyed off their .kind
      ::      but this is more robust against future changes
      =.  expiry-time.par  (max expiry-time.par expiry-time.u.ses)
      (~(put by sessions) p.scopes.u.ses par)
    :_  (~(put by sessions) (need sid) u.ses)
    ::  if we're sending a set-cookie header, we must signal that the response
    ::  isn't cacheable.
    ::  note that we overwrite existing cache-control headers, but leave
    ::  existing set-cookie headers in place.
    ::
    =.  headers  (set-header:http 'cache-control' 'no-store' headers)
    ::  bumping the parents of child sessions means that during normal usage
    ::  it's possible we never re-send the root cookie after first mint
    ::  (because most of the interactions happen on subdomains, and we only
    ::  re-send the cookie if the session used was close to expiry).
    ::  to mitigate risk of the browser dropping the root cookie early, always
    ::  send the root cookie with a far-future expiry time, even on first mint.
    ::  this doesn't conflict with initial short life of guest sessions, since
    ::  that's about eyre-side state for clients that don't remember cookies.
    ::  (in practice, most browsers limit cookie age to max 400 days...)
    ::
    =/  cookie-expiry
      ?^  scope.identity.u.ses  expiry-time.u.ses
      (add expiry-time.u.ses ~d9999)
    [['set-cookie' (session-cookie-string:authentication (need sid) secure `cookie-expiry)] headers]
  ::  +set-response: remember (or update) a cache mapping
  ::
  ++  set-response
    |=  [=desk url=@t entry=(unit cache-entry)]
    ^-  [(list move) server-state]
    ::  prevent setting responses in reserved namespaces
    ::
    ?<  =('/~/' (end 3^3 url))
    ?<  =('/~_~/' (end 3^5 url))
    ?<  =('/_~_/' (end 3^5 url))
    =/  prev  (~(get by cache.state) url)
    ::  if a cache entry already exists, but a different desk want to touch it,
    ::  prevent that: the original desk "owns" that part of cache namespace rn.
    ::
    ?:  &(?=([~ * ~ *] prev) !=(desk desk.u.val.u.prev))
      ~|  [%eyre %set-response-clash url=url from=desk.u.val.u.prev next=desk]
      !!  ::REVIEWxx, maybe notify caller with equivalent of %bound instead
    ::  apply +fill-headers. we can't guarantee a secure connection, so pretend
    ::  this is in response to an insecure request.
    ::
    =?  entry  ?=([~ ? %payload *] entry)
      =*  headers  headers.response-header.simple-payload.body.u.entry
      =.  headers  (normalize-headers headers)
      ::REVIEWyy  content-length headers behavior
      ::NOTE  will put in a static eyre-auth-info header...
      =.  headers
        %+  fill-headers
          [%start response-header data &]:simple-payload.body.u.entry
        %*(. *unpacked-request secure |, authenticated auth.u.entry)
      entry
    ::
    =/  aeon  ?^(prev +(aeon.u.prev) 1)
    =.  cache.state  (~(put by cache.state) url [aeon (bind entry (lead desk))])
    :_  state
    ::NOTE  during boot, userspace might've sent us this before we received
    ::      our first %born, with which we initialize the outgoing-duct.
    ::      it's fine to hold off on the %grow here, we'll re-send them
    ::      whenever we finally receive the %born.
    ?:  =(~ outgoing-duct.state)  ~
    [outgoing-duct.state %give %grow /cache/(scot %ud aeon)/(scot %t url)]~
  ::  +add-binding: conditionally add a pairing between binding and action
  ::
  ::    Adds =binding =action if there is no conflicting bindings.
  ::
  ++  add-binding
    |=  [=binding action=$~([%app %$] $>(?(%app %gen) action))]
    ^-  [(list move) server-state]
    =/  og-binding=(unit [=_binding =_duct _action])
      |-  ?~  bindings.state  ~
      ?:  =(path.binding path.binding.i.bindings.state)
        `i.bindings.state
      $(bindings.state t.bindings.state)
    =^  success  bindings.state
      ::  prevent binding in reserved namespaces
      ::
      ?:  ?|  ?=([%'~' *] path.binding)    ::  eyre
              ?=([%'~_~' *] path.binding)  ::  runtime
              ?=([%'_~_' *] path.binding)  ::  scries
          ==
        [| bindings.state]
      [& (insert-binding [binding duct action] bindings.state)]
    ::
    :_  state
    :-  [duct %give %bound success binding]
    ?.  ?&(success ?=(^ og-binding))  ~
    [[duct %give %bound | binding]:u.og-binding ~]
  ::  +remove-binding: removes a binding if it exists and is owned by this duct
  ::
  ++  remove-binding
    |=  =binding
    ::
    ^-  server-state
    %_    state
        bindings
      %+  skip  bindings.state
      |=  [item-binding=^binding item-duct=^duct =action]
      ^-  ?
      &(=(item-binding binding) =(item-duct duct))
    ==
  ::  +get-action-for-binding: finds an action for an incoming web request
  ::
  ++  get-action-for-binding
    |=  url=@t
    ^-  action
    ::  url is the raw thing passed over the 'Request-Line'.
    ::
    ::    todo: this is really input validation, and we should return a 500 to
    ::    the client.
    ::
    ?~  request-line=(parse-request-line url)
      [%four-oh-four ~]
    =/  parsed-url=(list @t)  site.u.request-line
    ::  resolve eyre namespace manually
    ::
    ?:  ?=([%'~' *] parsed-url)
      ?+  t.parsed-url  [%four-oh-four ~]
        [%login ~]      [%authentication ~]
        [%eauth ~]      [%eauth ~]
        [%holm *]       [%holm ~]
        [%logout ~]     [%logout ~]
        [%channel *]    [%channel ~]
        [%scry *]       [%scry ~]
        [%name ~]       [%name ~]
        [%host ~]       [%host ~]
        [%ip ~]         [%ip ~]
        [%boot *]       [%boot ~]
        [%sponsor *]    [%sponsor ~]
      ::
          [%oauth ~]
        =/  op  (get-header:http 'op' args.u.request-line)
        ?+  op  [%oauth %bad]
          [~ %start]  [%oauth %start]
          [~ %token]  [%oauth %token]
        ==
      ::
        [%spider *]     [%app %spider]
        [%perm-man *]   [%app %perm-man]
      ==
    ::  resolve broader namespace by userspace bindings map
    ::
    =/  bindings  bindings.state
    |-
    ::
    ?~  bindings  [%four-oh-four ~]
    ::
    ?~  (find-suffix path.binding.i.bindings parsed-url)
      $(bindings t.bindings)
    action.i.bindings
  ::  +give-session-tokens: send valid session tokens to unix
  ::
  ++  give-session-tokens
    ^-  move
    :-  outgoing-duct.state
    :+  %give  %sessions
    %+  roll  ~(tap by sessions.auth.state)
    |=  [[sid=@uv session] m=(map @uv [identity @da])]
    ?:  (lte expiry-time now)     m
    (~(put by m) sid identity expiry-time)
  ::  +new-session-key
  ::
  ++  new-session-key
    |-  ^-  @uv
    =/  candidate=@uv  (~(raw og (shas %session-key eny)) 128)
    ?.  (~(has by sessions.auth.state) candidate)
      candidate
    $(eny (shas %try-again candidate))
  ::  +deal-as: interact with gall agent as .identity
  ::
  ::    importantly, .identity specifies _both_ the src.bowl
  ::    _and_ the provenance path (which ends up in sap.bowl).
  ::    passing a @p .identity means eyre does the task on behalf of
  ::    itself: the resulting provenance path is /eyre, and
  ::    gall _does not_ check permissions on the task.
  ::    passing a full-fledged $identity means eyre does the task on
  ::    behalf of the desk inside of the scope.identity: the
  ::    resulting path is /eyre/[desk] (or still /eyre for "root"), and
  ::    gall _does_ check permission on that task.
  ::
  ++  deal-as
    |=  [=wire identity=$@(@p identity) =ship =dude:gall =task:agent:gall]
    ^-  move
    =/  from=@p
      ?@  identity  identity
      ?+(-.who.identity who.who.identity %ours our)
    =/  sap=path
      ?@  identity                    /eyre
      ?~  scope.identity              /eyre
      ?:  ?=(%base u.scope.identity)  /eyre
      /eyre/[u.scope.identity]
    [duct %pass wire %g %deal [from ship sap] dude task]
  ::
  ++  trace
    |=  [pri=@ print=(trap tape)]
    ?:  (lth verb.state pri)  same
    (slog leaf+"eyre: {(print)}" ~)
  --
::
++  sane-url  ::  ascii w/o ctrl chars or newlines or del
  |=  url=@t
  (levy (rip 3 url) |=(a=@ &((gte a 32) !=(a 0x7f))))
::
++  parse-request-line
  |=  url=@t
  ^-  (unit [[ext=(unit @ta) site=(list @t)] args=(list [key=@t value=@t])])
  (rush url ;~(plug apat:de-purl:html yque:de-purl:html))
::  +insert-binding: add a new binding, replacing any existing at its path
::
++  insert-binding
  |=  $:  new=[=binding =duct action=$~([%app %$] $>(?(%app %gen) action))]
          bindings=(list [=binding =duct action=$~([%app %$] $>(?(%app %gen) action))])
      ==
  ^+  bindings
  ?~  bindings  [new]~
  =*  bid  binding.i.bindings
  ::  replace already bound paths
  ::
  ?:  =(path.bid path.binding.new)
    ~>  %slog.[0 leaf+"eyre: replacing existing binding at {<`path`path.bid>}"]
    [new t.bindings]
  ::  if new comes before bid, prepend it.
  ::  otherwise, continue our search.
  ::
  =;  new-before-bid=?
    ?:  new-before-bid  [new bindings]
    [i.bindings $(bindings t.bindings)]
  (aor path.bid path.binding.new)
::
++  channel-wire
  |=  [channel-id=@t request-id=@ud]
  ^-  wire
  /channel/subscription/[channel-id]/(scot %ud request-id)
::
++  subscription-wire
  |=  [channel-id=@t request-id=@ud as=$@(@p identity) =ship app=term]
  ^-  wire
  =/  from=@p
    ?@  as  as
    ?+(-.who.as who.who.as %ours our)
  %+  weld  (channel-wire channel-id request-id)
  ::NOTE  including the originating identity is important for the band-aid
  ::      solution currently present in +on-gall-response, where we may
  ::      need to issue a %leave after we've forgotten the identity with
  ::      which the subscription was opened.
  /(scot %p ship)/[app]/(scot %p from)
::
++  permissioned-scry
  |=  [now=@da rof=roof prov=(unit (unit desk)) =gang =omen]
  ^-  (each cage tape)
  ::  we must have _some_ form of permissioning control
  ::
  ?:  &(?=(~ gang) ?=(~ prov))
    [%| "unpermissioned scry"]
  ::  if there is a non-root provenance scope,
  ::  it must have sufficient permissions
  ::
  ?:  ?&  ?=([~ ~ *] prov)
        ::
          ?:  =(%base u.u.prov)  |
          =;  =bond:ward:clay  !(rite:guard:gall our peg.bond omen)
          =+  r=(rof [~ ~] /eyre %cx [our %$ da+now] /bond/[u.u.prov])
          ?>  ?=([~ ~ %bond *] r)
          !<(bond:ward:clay q.u.u.r)
      ==
    [%| "no permission for scry"]
  ::
  ?~  res=(rof gang /eyre omen)  [%| "failed scry"]
  ?~  u.res                   [%| "no scry result"]
  &+u.u.res
::
++  scry-mime
  |=  [now=@da rof=roof prov=(unit (unit desk)) =gang ext=(unit @ta) pax=path]
  |^  ^-  (each mime tape)
  ::  parse
  ::
  =/  u=(unit [view=term bem=beam])
    ?.  ?=([@ @ @ @ *] pax)    ~
    ?~  view=(slaw %tas i.t.pax)    ~
    ?~  path=(expand-path t.t.pax)  ~
    ?~  beam=(de-beam u.path)       ~
    `[u.view u.beam]
  ?~  u  [%| "invalid scry path"]
  ::
  =/  res   (permissioned-scry now rof prov gang u.u)
  ?:  ?=(%| -.res)  res
  =*  mark  p.p.res
  =*  vase  q.p.res
  ::  convert to mime via ext
  ::
  =/  dysk  (conversion-desk u.u)
  ?:  ?=(%| -.dysk)  [%| p.dysk]
  =/  ext  (fall ext %mime)
  =/  mym  (convert vase mark ext p.dysk)
  ?:  ?=(%| -.mym)  [%| p.mym]
  =/  mym  (convert p.mym ext %mime p.dysk)
  ?:  ?=(%| -.mym)  [%| p.mym]
  [%& !<(mime p.mym)]
  ::
  ++  expand-path
    |=  a=path
    ^-  (unit path)
    =/  vez  (vang | (en-beam [our %base da+now] ~))
    (rush (spat a) (sear plex:vez (stag %clsg ;~(pfix fas poor:vez))))
  ::
  ++  conversion-desk
    |=  [view=term =beam]
    ^-  (each desk tape)
    ?:  =(%$ q.beam)  [%& %base]
    ?+  (end 3 view)  [%& %base]
        %c
      [%& q.beam]
        %g
      =/  res  (rof [~ ~] /eyre %gd [our q.beam da+now] /$)
      ?.  ?=([~ ~ *] res)
        [%| "no desk for app {<q.beam>}"]
      [%& !<(=desk q.u.u.res)]
    ==
  ::
  ++  convert
    |=  [=vase from=mark to=mark =desk]
    ^-  (each ^vase tape)
    ?:  =(from to)  [%& vase]
    =/  tub  (rof [~ ~] /eyre %cc [our desk da+now] /[from]/[to])
    ?.  ?=([~ ~ %tube *] tub)
      [%| "no tube from {(trip from)} to {(trip to)}"]
    =/  tube  !<(tube:clay q.u.u.tub)
    =/  res  (mule |.((tube vase)))
    ?:  ?=(%| -.res)
      [%| "failed tube from {(trip from)} to {(trip to)}"]
    [%& +.res]
  --
--
::  end the =~
::
.  ==
::  begin with a default +axle as a blank slate
::
=|  ax=axle
::  a vane is activated with current date, entropy, and a namespace function
::
|=  [now=@da eny=@uvJ rof=roof]
::  allow jets to be registered within this core
::
~%  %http-server  ..part  ~
|%
++  call
  ~/  %eyre-call
  |=  [=duct dud=(unit goof) wrapped-task=(hobo task)]
  ^-  [(list move) _http-server-gate]
  ~>  %spin.['call/eyre']
  ::
  =/  task=task  ((harden task) wrapped-task)
  ::
  ::  XX handle more error notifications
  ::
  ?^  dud
    :_  http-server-gate
    ::  always print the error trace
    ::
    :-  [duct %slip %d %flog %crud [-.task tang.u.dud]]
    ^-  (list move)
    ::  if a request caused the crash, respond with a 500
    ::
    ?.  ?=(?(%request %request-local) -.task)  ~
    ^~
    =/  data  (as-octs:mimes:html 'crud!')
    =/  head
      :~  ['content-type' 'text/html']
          ['content-length' (crip (a-co:co p.data))]
      ==
    [duct %give %response %start 500^head `data &]~
  ::  due to an error handling bug in earlier versions of +take,
  ::  we may need to make sure the timeout timer for sessions still exists.
  ::  see also urbit/urbit#7103
  ::
  ?:  re-init.server-state.ax
    ::  we do this (re)initialization exactly once
    ::
    =.  re-init.server-state.ax  |
    ::  if there are no sessions after running the +call,
    ::  we don't need a timer, so we don't need to set it
    ::
    ::NOTE  hazard, must get state from .etc going forward
    =/  [moz=(list move) etc=_http-server-gate]  $
    ::NOTE  we can set the timer unconditionally because it self-deduplicates
    ::      eventually thanks to the synthetic duct and the new timer (at some
    ::      point) coming from state
    :_  etc
    ^-  (list move)
    :*  [[/eyre/session-expiry/synthetic]~ %pass /sessions/expire %b %wait now]
        [[/eyre/permissions/synthetic]~ %pass /permissions %c %ward ~]
        moz
    ==
  ::  %init: tells us what our ship name is
  ::
  ?:  ?=(%init -.task)
    ::  set up always-known domains,
    ::  session expiry timer,
    ::  and clay permission subscription
    ::
    =.  domains.server-state.ax
      (~(put in domains.server-state.ax) 'localhost' ~)
    :_  http-server-gate
    :~  [[/eyre/session-expiry/synthetic]~ %pass /sessions/expire %b %wait (add now ~d1)]
        [[/eyre/permissions/synthetic]~ %pass /permissions %c %ward ~]
    ==
  ::  %trim: in response to memory pressure
  ::
  ::    Cancel all inactive channels
  ::    XX cancel active too if =(0 trim-priority) ?
  ::
  ?:  ?=(%trim -.task)
    =*  event-args  [[eny duct now rof] server-state.ax]
    =*  by-channel  by-channel:(per-server-event event-args)
    =*  channel-state  channel-state.server-state.ax
    ::
    =/  inactive=(list @t)
      =/  full=(set @t)  ~(key by session.channel-state)
      =/  live=(set @t)
        (~(gas in *(set @t)) ~(val by duct-to-key.channel-state))
      ~(tap in (~(dif in full) live))
    ::
    ?:  =(~ inactive)
      [~ http-server-gate]
    ::
    =/  len=tape  (scow %ud (lent inactive))
    ~>  %slog.[0 leaf+"eyre: trim: closing {len} inactive channels"]
    ::
    =|  moves=(list (list move))
    |-  ^-  [(list move) _http-server-gate]
    =*  channel-id  i.inactive
    ?~  inactive
      [(zing (flop moves)) http-server-gate]
    ::  discard channel state, and cancel any active gall subscriptions
    ::
    =^  mov  server-state.ax  (discard-channel:by-channel channel-id |)
    $(moves [mov moves], inactive t.inactive)
  ::
  ::  %vega: notifies us of a completed kernel upgrade
  ::
  ?:  ?=(%vega -.task)
    ::  the runtime still holds what the previous eyre gave it
    ::
    =*  out  outgoing-duct.server-state.ax
    ?:  =(~ out)  [~ http-server-gate]
    :_  http-server-gate
    :*  :^  out  %give  %set-config
        (make-vere-config [domains risk http-config]:server-state.ax)
      ::
        =<  give-session-tokens
        (per-server-event [eny out now rof] server-state.ax)
      ::
        [out %give %embedders embedders.server-state.ax]
      ::
        %+  turn  ~(tap by cache.server-state.ax)
        |=  [url=@t cache-val=[aeon=@ud val=*]]
        [out %give %grow /cache/(scot %u aeon.cache-val)/(scot %t url)]
    ==
  ::  %born: new unix process
  ::
  ?:  ?=(%born -.task)
    ::  close previously open connections
    ::
    ::    When we have a new unix process, every outstanding open connection is
    ::    dead. For every duct, send an implicit close connection.
    ::
    =^  closed-connections=(list move)  server-state.ax
      =/  connections=(list [=^duct *])
        ~(tap by connections.server-state.ax)
      ::
      =|  closed-connections=(list move)
      |-
      ?~  connections
        [closed-connections server-state.ax]
      ::
      =/  event-args
        [[eny duct.i.connections now rof] server-state.ax]
      =/  cancel-request  cancel-request:(per-server-event event-args)
      =^  moves  server-state.ax  cancel-request
      ::
      $(closed-connections (weld moves closed-connections), connections t.connections)
    ::  save duct for future %give to unix
    ::
    =.  outgoing-duct.server-state.ax  duct
    ::  send all cache mappings to runtime
    ::
    =/  cache-moves=(list move)
      %+  turn  ~(tap by cache.server-state.ax)
      |=  [url=@t cache-val=[aeon=@ud val=*]]
      [duct %give %grow /cache/(scot %u aeon.cache-val)/(scot %t url)]
    ::
    :_  http-server-gate
    :*  ::  hand back default configuration for now
        ::
        :^  duct  %give  %set-config
        (make-vere-config [domains risk http-config]:server-state.ax)
        ::  provide a list of valid auth tokens
        ::
        =<  give-session-tokens
        (per-server-event [eny duct now rof] server-state.ax)
      ::
        [outgoing-duct %give %embedders embedders]:server-state.ax
      ::
        (zing ~[closed-connections cache-moves])
    ==
  ::
  ?:  ?=(%code-changed -.task)
    ~>  %slog.[0 leaf+"eyre: code-changed: throwing away local sessions"]
    =*  event-args  [[eny duct now rof] server-state.ax]
    ::  find all the %ours sessions, we must close them
    ::
    =/  siz=(list @uv)
      %+  murn  ~(tap by sessions.auth.server-state.ax)
      |=  [sid=@uv session]
      ?:(?=(%ours -.who.identity) (some sid) ~)
    =|  moves=(list (list move))
    |-  ^-  [(list move) _http-server-gate]
    ?~  siz
      [(zing (flop moves)) http-server-gate]
    ::  discard the session, clean up its channels
    ::
    =^  mov  server-state.ax
      (close-session:authentication:(per-server-event event-args) i.siz |)
    $(moves [mov moves], siz t.siz)
  ::
  ?:  ?=(%eauth-host -.task)
    ?:  =(user.endpoint.auth.server-state.ax host.task)
      [~ http-server-gate]
    =.  user.endpoint.auth.server-state.ax  host.task
    =.  time.endpoint.auth.server-state.ax  now
    [~ http-server-gate]
  ::
  ::  all other commands operate on a per-server-event
  ::
  =/  event-args  [[eny duct now rof] server-state.ax]
  =/  server  (per-server-event event-args)
  ::
  ?-    -.task
      ::  %live: notifies us of the ports of our live http servers
      ::
      %live
    =.  ports.server-state.ax  +.task
    ::  enable http redirects if https port live and cert set
    ::
    =.  redirect.http-config.server-state.ax
      &(?=(^ secure.task) ?=(^ secure.http-config.server-state.ax))
    [~ http-server-gate]
      ::  %rule: updates our http configuration
      ::
      %rule
    =*  update
      =*  out-duct  outgoing-duct.server-state.ax
      ?~  out-duct  ~
      =,  server-state.ax
      [out-duct %give %set-config (make-vere-config domains risk http-config)]~
    ?-  -.http-rule.task
        ::  %cert: install tls certificate
        ::
        %cert
      =*  config  http-config.server-state.ax
      =^  changed=?  secure.config
        =*  turf  turf.http-rule.task
        =.  turf  (normalize-turf turf)
        ?~  cert.http-rule.task
          :-  (~(has by secure.config) turf)
          (~(del by secure.config) turf)
        :-  !=(cert.http-rule.task (~(get by secure.config) turf))
        (~(put by secure.config) turf u.cert.http-rule.task)
      ?.  changed  [~ http-server-gate]
      =.  redirect.config
        ?&  ?=(^ secure.ports.server-state.ax)
            ?=(^ cert.http-rule.task)
        ==
      [update http-server-gate]
    ::
        ::  %turf: add or remove domain name
        ::
        %turf
      =*  domains  domains.server-state.ax
      ::  ensure the provided turfs are all lowercased/normalized
      ::
      =.  action.http-rule.task
        ?-  -.action.http-rule.task
          %put  [%put (normalize-turf turf.action.http-rule.task)]
          %del  [%del (normalize-turf turf.action.http-rule.task)]
          %new  [%new (~(run in turfs.action.http-rule.task) normalize-turf)]
        ==
      =/  next
        ?-  -.action.http-rule.task
          %put  (~(put in domains) turf.action.http-rule.task)
          %del  (~(del in domains) turf.action.http-rule.task)
          %new  turfs.action.http-rule.task
        ==
      ?:  =(next domains)  [~ http-server-gate]
      =.  domains  next
      [update http-server-gate]
    ::
        ::  %risk: turn bare ip access on or off
        ::
        %risk
      ?:  =(risk.server-state.ax on.http-rule.task)
        [~ http-server-gate]
      =.  risk.server-state.ax  on.http-rule.task
      [update http-server-gate]
    ==
  ::
      %plea
    ~|  path.plea.task
    ?>  ?=([%eauth %'0' ~] path.plea.task)
    =+  plea=;;(eauth-plea payload.plea.task)
    =^  moves  server-state.ax
      (on-plea:server:eauth:authentication:server ship.task plea)
    [moves http-server-gate]
  ::
      %request
    =^  moves  server-state.ax  (request:server +.task)
    [moves http-server-gate]
  ::
      %request-local
    =^  moves  server-state.ax  (request-local:server +.task)
    [moves http-server-gate]
  ::
      %cancel-request
    =^  moves  server-state.ax  cancel-request:server
    [moves http-server-gate]
  ::
      %connect
    =^  moves  server-state.ax
      %+  add-binding:server  binding.task
      [%app app.task]
    [moves http-server-gate]
  ::
      %serve
    =^  moves  server-state.ax
      %+  add-binding:server  binding.task
      [%gen generator.task]
    [moves http-server-gate]
  ::
      %disconnect
    =.  server-state.ax  (remove-binding:server binding.task)
    [~ http-server-gate]
  ::
      %spew
    =.  verb.server-state.ax  veb.task
    `http-server-gate
  ::
      %set-response
    =^  moves  server-state.ax  (set-response:server +.task)
    [moves http-server-gate]
  ==
::
++  take
  ~/  %eyre-take
  |=  [=wire =duct dud=(unit goof) =sign]
  ^-  [(list move) _http-server-gate]
  ~>  %spin.['take/eyre']
  =>  %=    .
          sign
        ?:  ?=(%gall -.sign)
          ?>  ?=(%unto +<.sign)
          sign
        sign
      ==
  ::  :wire must at least contain two parts, the type and the build
  ::
  ?>  ?=([@ *] wire)
  ::
  |^  ^-  [(list move) _http-server-gate]
      ::
      ?:  ?=(%eauth i.wire)
        eauth
      ?^  dud
        ~|(%eyre-take-dud (mean tang.u.dud))
      ?+    i.wire
          ~|([%bad-take-wire wire] !!)
      ::
        %run-app-request   run-app-request
        %watch-response    watch-response
        %sessions          sessions
        %permissions       permissions
        %holm              holm
        %oauth             oauth
        %channel           channel
        %acme              acme-ack
        %conversion-cache  `http-server-gate
      ==
  ::
  ++  run-app-request
    ::
    ?>  ?=([%gall %unto *] sign)
    ::
    ::
    ?>  ?=([%poke-ack *] p.sign)
    ?>  ?=([@ *] t.wire)
    ?~  p.p.sign
      ::  received a positive acknowledgment: take no action
      ::
      [~ http-server-gate]
    ::  we have an error; propagate it to the client
    ::
    =/  event-args  [[eny duct now rof] server-state.ax]
    =/  handle-gall-error
      handle-gall-error:(per-server-event event-args)
    =^  moves  server-state.ax
      (handle-gall-error u.p.p.sign)
    [moves http-server-gate]
  ::
  ++  watch-response
    ::
    =/  event-args  [[eny duct now rof] server-state.ax]
    ::
    ?>  ?=([@ *] t.wire)
    ?:  ?=([%gall %unto %watch-ack *] sign)
      ?~  p.p.sign
        ::  received a positive acknowledgment: take no action
        ::
        [~ http-server-gate]
      ::  we have an error; propagate it to the client
      ::
      =/  handle-gall-error
        handle-gall-error:(per-server-event event-args)
      =^  moves  server-state.ax  (handle-gall-error u.p.p.sign)
      [moves http-server-gate]
    ::
    ?:  ?=([%gall %unto %kick ~] sign)
      =^  moves  server-state.ax
        ::REVIEW  what if we never received %start to begin with
        (async:response:(per-server-event event-args) %continue ~ &)
      [moves http-server-gate]
    ::
    ?>  ?=([%gall %unto %fact *] sign)
    =/  =mark  p.cage.p.sign
    =/  =vase  q.cage.p.sign
    ?.  ?=  ?(%http-response-header %http-response-data %http-response-cancel)
        mark
      =/  handle-gall-error
        handle-gall-error:(per-server-event event-args)
      =^  moves  server-state.ax
        (handle-gall-error leaf+"eyre bad mark {(trip mark)}" ~)
      [moves http-server-gate]
    ::
    =/  =http-event:http
      ?-  mark
        %http-response-header  =+  !<(response-header:http vase)
                               =.  headers  (normalize-headers headers)
                               [%start [status-code headers] ~ |]
        %http-response-data    [%continue !<((unit octs) vase) |]
        %http-response-cancel  [%cancel ~]
      ==
    =^  moves  server-state.ax
      (async:response:(per-server-event event-args) http-event)
    [moves http-server-gate]
  ::
  ++  channel
    ::
    =/  event-args  [[eny duct now rof] server-state.ax]
    ::  channel callback wires are triples.
    ::
    ?>  ?=([@ @ @t *] wire)
    ::
    ?+    i.t.wire
        ~|([%bad-channel-wire wire] !!)
    ::
        %timeout
      ?>  ?=([%behn %wake *] sign)
      ?^  error.sign
        [[duct %slip %d %flog %crud %wake u.error.sign]~ http-server-gate]
      =*  id  i.t.t.wire
      %-  %+  trace:(per-server-event event-args)  1
          |.("{(trip id)} cancelling channel due to timeout")
      =^  moves  server-state.ax
        (discard-channel:by-channel:(per-server-event event-args) id &)
      [moves http-server-gate]
    ::
        %heartbeat
      =/  on-channel-heartbeat
        on-channel-heartbeat:by-channel:(per-server-event event-args)
      =^  moves  server-state.ax
        (on-channel-heartbeat i.t.t.wire)
      [moves http-server-gate]
    ::
        ?(%poke %subscription)
      ?>  ?=([%gall %unto *] sign)
      ~|  eyre-sub=wire
      ?>  ?=([@ @ @t @ *] wire)
      ?<  ?=(%raw-fact -.p.sign)
      =*  channel-id  i.t.t.wire
      =*  request-id  i.t.t.t.wire
      =*  extra-wire  t.t.t.t.wire
      =/  on-gall-response
        on-gall-response:by-channel:(per-server-event event-args)
      ::  ~&  [%gall-response sign]
      =^  moves  server-state.ax
        %-  on-gall-response
        [channel-id (slav %ud request-id) extra-wire p.sign]
      [moves http-server-gate]
    ==
  ::
  ++  sessions
    ::
    ?>  ?=([%behn %wake *] sign)
    ::
    ?^  error.sign
      :_  http-server-gate
      ::  we must not drop the timer! so we kick the can down the road a day,
      ::  and hope it will run successfully later...
      ::
      :~  [duct %slip %d %flog %crud %wake u.error.sign]
          [[/eyre/session-expiry/synthetic]~ %pass /sessions/expire %b %wait (add now ~d1)]
      ==
    ::  remove sessions that have expired
    ::
    =*  sessions  sessions.auth.server-state.ax
    =/  [ded=(list @uv) nex=@da]
      %-  ~(rep by sessions)
      |=  [[sid=@uv session] ded=(list @uv) nex=$~((add now ~d1) @da)]
      ?:  (lte expiry-time now)
        [[sid ded] nex]
      [ded (min expiry-time nex)]
    =|  moves=(list move)
    |-
    ?^  ded
      =^  moz=(list move)  server-state.ax
        %.  [i.ded |]
        =<  close-session:authentication
        (per-server-event [eny duct now rof] server-state.ax)
      =.  moves  (weld moz moves)
      $(ded t.ded)
    ::  update the runtime about the changes to active sessions,
    ::  and set a timer for the next expected expiry, or next day if none.
    ::  (if we ever set multiple timers accidentally, eventually we will set
    ::  them to the same .nex, deduplicating)
    ::
    ^-  [(list move) _http-server-gate]
    :_  http-server-gate
    :-  =<  give-session-tokens
        (per-server-event [eny duct now rof] server-state.ax)
    :_  moves
    [[/eyre/session-expiry/synthetic]~ %pass /sessions/expire %b %wait nex]
  ::
  ++  permissions
    ?>  ?=([%clay %ward *] sign)
    ?.  ?=(%have -.cast.sign)  [~ http-server-gate]
    =*  embedders  embedders.server-state.ax
    =^  changed=?  embedders
      =*  had=?  (~(has in embedders) desk.cast.sign)
      ?:  (~(has in peg.cast.sign) [%eyre %embed ~])
        [!had (~(put in embedders) desk.cast.sign)]
      [had (~(del in embedders) desk.cast.sign)]
    :_  http-server-gate
    ?.  changed  ~
    [outgoing-duct.server-state.ax %give %embedders embedders]~
  ::
  ++  holm
    ?>  ?=([%behn %wake *] sign)
    =*  tokens  authlets.auth.server-state.ax
    ?^  error.sign
      %-  (slog 'eyre: holm wake crashed, nuking tmp tokens' ~)
      =.  tokens  ~
      [~ http-server-gate]
    ?>  ?=([@ ~] t.wire)
    =/  token=@uv  (slav %uv i.t.wire)
    =.  tokens  (~(del by tokens) token)
    [~ http-server-gate]
  ::
  ++  oauth
    ?>  ?=([%behn %wake *] sign)
    =*  o-authlets  o-authlets.auth.server-state.ax
    ?^  error.sign
      %-  (slog 'eyre: holm wake crashed, nuking tmp codes' ~)
      =.  o-authlets  ~
      [~ http-server-gate]
    ?>  ?=([@ ~] t.wire)
    =/  code=@uv    (slav %uv i.t.wire)
    =.  o-authlets  (~(del by o-authlets) code)
    [~ http-server-gate]
  ::
  ++  eauth
    =*  auth  auth.server-state.ax
    =*  args  [[eny duct now rof] server-state.ax]
    ^-  [(list move) _http-server-gate]
    ~|  [wire +<.sign]
    ?+  t.wire  !!
        [%plea @ ~]
      =/  =ship  (slav %p i.t.t.wire)
      ::
      ?:  |(?=(^ dud) ?=([%ames %lost *] sign))
        %-  %+  trace:(per-server-event args)  0
            ?~  dud  |.("eauth: lost boon from {(scow %p ship)}")
            |.("eauth: crashed on %{(trip +<.sign)} from {(scow %p ship)}")
        ::NOTE  when failing on pending attempts, we just wait for the timer
        ::      to clean up. when failing on live sessions, well, we should
        ::      just be careful not to crash when receiving %shut boons.
        ::      (we do not want to have the nonce in the wire, so this is the
        ::      best handling we can do. the alternative is tracking)
        [~ http-server-gate]
      ::
      ?:  ?=([%ames %done *] sign)
        =^  moz  server-state.ax
          %.  [ship ?=(~ error.sign)]
          on-done:client:eauth:authentication:(per-server-event args)
        [moz http-server-gate]
      ::
      ?>  ?=([%ames %boon *] sign)
      =/  boon  ;;(eauth-boon payload.sign)
      =^  moz  server-state.ax
        %.  [ship boon]
        on-boon:client:eauth:authentication:(per-server-event args)
      [moz http-server-gate]
    ::
        [%keen @ @ ~]
      =/  client=@p  (slav %p i.t.t.wire)
      =/  nonce=@uv  (slav %uv i.t.t.t.wire)
      ::
      ?^  dud
        =^  moz  server-state.ax
          %.  [client nonce]
          on-fail:server:eauth:authentication:(per-server-event args)
        [moz http-server-gate]
      ::
      ?>  ?&  ?=([%ames %sage *] sign)
              =(client ship.p.sage.sign)
          ==
      =/  url=(unit @t)
        ?~  q.sage.sign  ~
        ;;((unit @t) q.q.sage.sign)
      =^  moz  server-state.ax
        ?~  url
          %.  [client nonce]
          on-fail:server:eauth:authentication:(per-server-event args)
        %.  [client nonce u.url]
        on-tune:server:eauth:authentication:(per-server-event args)
      [moz http-server-gate]
    ::
        [%expire %visiting @ @ ~]
      ?>  ?=([%behn %wake *] sign)
      =/  server=@p  (slav %p i.t.t.t.wire)
      =/  nonce=@uv  (slav %uv i.t.t.t.t.wire)
      =^  moz  server-state.ax
        %.  [server nonce]
        expire:client:eauth:authentication:(per-server-event args)
      [moz http-server-gate]
    ::
        [%expire %visitors @ ~]
      =/  nonce=@uv  (slav %uv i.t.t.t.wire)
      =^  moz  server-state.ax
        (expire:server:eauth:authentication:(per-server-event args) nonce)
      [moz http-server-gate]
    ==
  ::
  ++  acme-ack
    ?>  ?=([%gall %unto *] sign)
    ::
    ?>  ?=([%poke-ack *] p.sign)
    ?~  p.p.sign
      ::  received a positive acknowledgment: take no action
      ::
      [~ http-server-gate]
    ::  received a negative acknowledgment: XX do something
    ::
    [((slog u.p.p.sign) ~) http-server-gate]
  --
::
++  http-server-gate  ..$
::  +load: migrate old state to new state (called on vane reload)
::
++  load
  =>  |%
      +$  axle-any
        $%  [date=%~2020.10.18 server-state=server-state-0]
            [date=%~2022.7.26 server-state=server-state-0]
            [date=%~2023.2.17 server-state=server-state-1]
            [date=%~2023.3.16 server-state=server-state-2]
            [date=%~2023.4.11 server-state-3]
            [date=%~2023.5.15 server-state-4]
            [date=%~2024.8.20 server-state-4]
            [date=%~2025.1.31 server-state-5]
            [date=%~2026.12.31 server-state]
        ==
      ::
      +$  server-state-0
        $:  bindings=(list [=binding-5 =duct =action])
            cors-registry=*
            connections=(map duct outstanding-connection-3)
            auth=authentication-state-3
            channel-state=channel-state-2
            domains=(set turf)
            http-config=http-config-5
            ports=[insecure=@ud secure=(unit @ud)]
            outgoing-duct=duct
        ==
      ::
      +$  server-state-1
        $:  bindings=(list [=binding-5 =duct =action])
            cors-registry=*
            connections=(map duct outstanding-connection-3)
            auth=authentication-state-3
            channel-state=channel-state-2
            domains=(set turf)
            http-config=http-config-5
            ports=[insecure=@ud secure=(unit @ud)]
            outgoing-duct=duct
            verb=@                                                ::  <-  new
        ==
      ::
      +$  server-state-2
        $:  bindings=(list [=binding-5 =duct =action])
            cache=(map url=@t [aeon=@ud val=(unit cache-entry)])  ::  <- new
            cors-registry=*
            connections=(map duct outstanding-connection-3)
            auth=authentication-state-3
            channel-state=channel-state-2
            domains=(set turf)
            http-config=http-config-5
            ports=[insecure=@ud secure=(unit @ud)]
            outgoing-duct=duct
            verb=@
        ==
      +$  channel-state-2
        $:  session=(map @t channel-2)
            duct-to-key=(map duct @t)
        ==
      +$  channel-2
        $:  state=(each timer duct)
            next-id=@ud
            last-ack=@da
            events=(qeu [id=@ud request-id=@ud channel-event=channel-event-2])
            unacked=(map @ud @ud)
            subscriptions=(map @ud [ship=@p app=term =path duc=duct])
            heartbeat=(unit timer)
        ==
      +$  channel-event-2
        $%  $>(%poke-ack sign:agent:gall)
            $>(%watch-ack sign:agent:gall)
            $>(%kick sign:agent:gall)
            [%fact =mark =noun]
        ==
      ::
      +$  server-state-3
        $:  bindings=(list [=binding-5 =duct =action])
            cache=(map url=@t [aeon=@ud val=(unit cache-entry)])
            cors-registry=*
            connections=(map duct outstanding-connection-3)
            auth=authentication-state-3
            channel-state=channel-state-3
            domains=(set turf)
            http-config=http-config-5
            ports=[insecure=@ud secure=(unit @ud)]
            outgoing-duct=duct
            verb=@
        ==
      +$  outstanding-connection-3
        $:  =action
            =inbound-request
            response-header=(unit response-header:http)
            bytes-sent=@ud
        ==
      +$  authentication-state-3  sessions=(map @uv session-3)
      +$  session-3
        $:  expiry-time=@da
            channels=(set @t)
        ==
      +$  channel-state-3
        $:  session=(map @t channel-3)
            duct-to-key=(map duct @t)
        ==
      +$  channel-3
        $:  mode=?(%json %jam)
            state=(each timer duct)
            next-id=@ud
            last-ack=@da
            events=(qeu [id=@ud request-id=@ud =channel-event])
            unacked=(map @ud @ud)
            subscriptions=(map @ud [ship=@p app=term =path duc=duct])
            heartbeat=(unit timer)
        ==
      ::
      +$  server-state-4
        $:  bindings=(list [=binding-5 =duct =action])
            cache=(map url=@t [aeon=@ud val=(unit cache-entry)])
            cors-registry=*
            connections=(map duct outstanding-connection-5)
            auth=authentication-state-5
            channel-state=channel-state-5
            domains=(set turf)
            http-config=http-config-5
            ports=[insecure=@ud secure=(unit @ud)]
            outgoing-duct=duct
            verb=@
        ==
      ::
      ::TODO  rewrite as change on latest types where possible?
      +$  server-state-5
        $:  bindings=(list [binding=binding-5 =duct =action])
            cache=(map url=@t [aeon=@ud val=(unit cache-entry)])
            cors-registry=*
            connections=(map duct outstanding-connection-5)
            auth=authentication-state-5
            channel-state=channel-state-5
            domains=(set turf)
            http-config=http-config-5
            ports=[insecure=@ud secure=(unit @ud)]
            outgoing-duct=duct
            verb=@
            re-init=_|
        ==
      +$  http-config-5
        $:  secure=(unit [key=wain cert=wain])
            proxy=_|
            log=?
            redirect=?
        ==
      +$  binding-5  path=(list @t)
      +$  outstanding-connection-5
        $:  =action
            =inbound-request
            [session-id=@uv identity=identity-5]
            response-header=(unit response-header:http)
            bytes-sent=@ud
        ==
      +$  authentication-state-5
        $:  sessions=(map @uv session-5)
            visitors=(map @uv visitor)
            visiting=(map ship logbook)
            endpoint=[user=(unit @t) auth=(unit @t) =time]
        ==
      +$  channel-state-5
        $:  session=(map @t channel-5)
            duct-to-key=(map duct @t)
        ==
      +$  channel-5  _%*(. *channel identity *identity-5)
      +$  session-5
        $:  identity=identity-5
            expiry-time=@da
            channels=(set @t)
        ==
      +$  identity-5  _who:*identity
      --
  |=  old=axle-any
  ^+  http-server-gate
  ~>  %spin.['load/eyre']
  ?-    -.old
  ::
  ::  adds /~/name (later deprecated by general /~ resolution)
  ::
      %~2020.10.18
    %=  $
        date.old  %~2022.7.26
    ==
  ::
  ::  enables https redirects if certificate configured
  ::  inits .verb
  ::
      %~2022.7.26
    =.  redirect.http-config.server-state.old
      ?&  ?=(^ secure.ports.server-state.old)
          ?=(^ secure.http-config.server-state.old)
      ==
    $(old [%~2023.2.17 server-state.old(|8 [|8 verb=0]:server-state.old)])
  ::
  ::  inits .cache
  ::
      %~2023.2.17
    $(old [%~2023.3.16 [bindings ~ +]:server-state.old])
  ::
  ::  inits channel mode and desks in unacked events
  ::
      %~2023.3.16
  ::
  ::  Prior to this desks were not part of events.channel.
  ::  When serializing we used to rely on the desk stored in
  ::  subscriptions.channel, but this state is deleted when we clog.
  ::  This migration adds the desk to events.channel, but we can not
  ::  scry in +load to populate the desks in the old events,
  ::  so we just kick all subscriptions on all channels.
    %=    $
        date.old  %~2023.4.11
    ::
        server-state.old
      %=  server-state.old
          session.channel-state
        %-  ~(run by session.channel-state.server-state.old)
        |=  c=channel-2
        =;  new-events
          :-  %json
          c(events new-events, unacked ~, subscriptions ~)
        =|  events=(qeu [id=@ud request-id=@ud =channel-event])
        =/  l  ~(tap in ~(key by subscriptions.c))
        |-
        ?~  l  events
        %=  $
          l          t.l
          next-id.c  +(next-id.c)
          events     (~(put to events) [next-id.c i.l %kick ~])
        ==
      ==
    ==
  ::
  ::  guarantees & stores a session for each request, and a @p identity for
  ::  each session and channel
  ::
      %~2023.4.11
    %=  $
      date.old  %~2023.5.15
    ::
        connections.old
      %-  ~(run by connections.old)
      |=  outstanding-connection-3
      ^-  outstanding-connection-5
      [action inbound-request [*@uv [%ours ~]] response-header bytes-sent]
    ::
        auth.old
      :_  [~ ~ [~ ~ now]]
      %-  ~(run by sessions.auth.old)
      |=  s=session-3
      ^-  session-5
      [[%ours ~] s]
    ::
        session.channel-state.old
      %-  ~(run by session.channel-state.old)
      |=  c=channel-3
      ^-  channel-5
      [-.c [%ours ~] +.c]
    ==
  ::
  ::  added /~/boot, /~/sponsor and /~/ip,
  ::  but those were later deprecated by general /~ resolution
  ::
      %~2023.5.15
    %=($ date.old %~2024.8.20)
  ::
      %~2024.8.20
    %=  $
      date.old  %~2025.1.31
      verb.old  [verb.old re-init=&]
    ==
  ::
  ::  eyre security migration, dropping all cache entries, changing binding
  ::  and session/identity types
  ::
      %~2025.1.31
    =;  new=server-state  $(old [%~2026.12.31 new])
    :*
      ^=  bindings
      ::  kernel bindings got removed from the binding map,
      ::  and get resolved specially
      ::
      %+  murn  bindings.old
      |=  [binding=binding-5 =duct =action]
      ^-  (unit [^binding _duct $>(?(%app %gen) ^action)])
      ?:  ?=([?(%'~' %'~_~' %'_~_') *] path.binding)  ~
      ?.  ?=(?(%app %gen) -.action)  ~
      `[path.binding duct action]
    ::
      ^=  cache
      ::  we can't recover the original desk to add it,
      ::  so we drop cache entries wholesale,
      ::  but must take care not to lose the aeons,
      ::  and increment them if we make a change
      ::
      %-  ~(run by cache.old)
      |=  [aeon=@ud val=(unit cache-entry)]
      [?~(val aeon +(aeon)) ~]
    ::
      ^=  connections
      ::  instead of the $inbound-request, we store an $unpacked-request.
      ::  we can safely assume a specific $auth-res
      ::
      %-  ~(run by connections.old)
      |=  outstanding-connection-5
      ^-  outstanding-connection
      =,  inbound-request
      :-  [secure request authenticated auth-res=[`%cookie %have session-id [identity ~]]]
      [action response-header bytes-sent]
    ::
      ^=  auth
      ::  tmp auth tokens were added
      ::
      =,  auth.old
      :*  %-  ~(run by sessions.auth.old)
          |=(session-5 `session`[[identity ~] &+~ expiry-time channels])
          authlets=~
        ::
          visitors
          visiting
          o-authlets=~
          endpoint
      ==
    ::
      ^=  channel-state
      :_  duct-to-key.channel-state.old
      %-  ~(run by session.channel-state.old)
      |=(c=channel-5 c(identity [identity.c ~]))
    ::
      (~(put in domains.old) /localhost)
      embedders=~
      risk=|
    ::
      ^=  http-config
      :_  [log redirect]:http-config.old
      ?~  secure.http-config.old  ~
      ::REVIEW  wildcard sanity
      [[/$ u.secure.http-config.old] ~ ~]
    ::
      ports.old
      outgoing-duct.old
      verb.old
      re-init=&
    ==
  ::
      %~2026.12.31
    http-server-gate(ax old)
  ==
::  +stay: produce current state
::
++  stay  `axle`ax
::  +scry: request a path in the urbit namespace
::
++  scry
  ~/  %eyre-scry
  ^-  roon
  |=  [lyc=gang pov=path car=term bem=beam]
  ^-  (unit (unit cage))
  ~>  %spin.['scry/eyre']
  =*  ren  car
  =*  why=shop  &/p.bem
  =*  syd  q.bem
  =/  lot=coin  $/r.bem
  =*  tyl  s.bem
  ::
  ?.  ?=(%& -.why)
    ~
  =*  who  p.why
  ::
  ?.  ?=(%$ -.lot)
    [~ ~]
  ?.  =(our who)
    ?.  =([%da now] p.lot)
      ~
    ~&  [%r %scry-foreign-host who]
    ~
  ::
  ?:  ?=([%eauth %url ~] tyl)
    ?.  &(?=(%x ren) ?=(%$ syd))  ~
    =*  endpoint  endpoint.auth.server-state.ax
    ?.  ?=(%da -.p.lot)  [~ ~]
    ::  we cannot answer for something prior to the last set time,
    ::  or something beyond the present moment.
    ::
    ?:  ?|  (lth q.p.lot time.endpoint)
            (gth q.p.lot now)
        ==
      ~
    :^  ~  ~  %noun
    !>  ^-  (unit @t)
    =<  eauth-url:eauth:authentication
    (per-server-event [eny *duct now rof] server-state.ax)
  ::
  ?:  ?=([%cache @ @ ~] tyl)
    ?.  &(?=(%x ren) ?=(%$ syd))  ~
    =,  server-state.ax
    ?~  aeon=(slaw %ud i.t.tyl)        [~ ~]
    ?~  url=(slaw %t i.t.t.tyl)        [~ ~]
    ?~  entry=(~(get by cache) u.url)  ~
    ?.  =(u.aeon aeon.u.entry)         ~
    ?~  val=val.u.entry                ~
    ?:  &(auth.u.val !=([~ ~] lyc))    ~
    ``noun+!>(u.val)
  ::
  =^  provenance=(unit (unit desk))  tyl
    ?.  ?=([%desk @ *] tyl)  [~ tyl]
    :_  t.t.tyl
    ?:(=(%$ i.t.tyl) `~ ``i.t.tyl)
  ::
  ?:  &(?=(%x ren) ?=([%range @ @ @ *] tyl))
    ::NOTE  all runtime /_~_/ request handling ends up here,
    ::      if no specific range was requested it will be /range/0//etc
    ::
    |^
    =/  beg=(unit @ud)  (slaw %ud i.t.tyl)
    =/  end=(unit @ud)  (slaw %ud i.t.t.tyl)
    =*  vew   i.t.t.t.tyl
    =*  rest  t.t.t.t.tyl
    =/  =pork  (deft:de-purl:html rest)
    =/  mym  (scry-mime now rof provenance lyc p.pork [%$ vew (en-beam -.bem q.pork)])
    ?:  ?=(%| -.mym)  ~
    =*  mime  p.mym
    ?~  range=(get-range [beg end] p.q.mime)
      :^  ~  ~  %noun
      !>  ^-  cache-entry
      :-  ?=(^ lyc)
      :+  %payload
        :-  416
        ['content-range' (cat 3 'bytes */' (crip (a-co:co p.q.mime)))]^~
      `(as-octs:mimes:html 'requested range not satisfiable')
    ::
    =/  len  +((sub q.u.range p.u.range))
    =/  =octs
      [len (cut 3 [p.u.range len] q.q.mime)]
    :^  ~  ~  %noun
    !>  ^-  cache-entry
    :-  ?=(^ lyc)
    :+  %payload
      :-  ?:(=(p.q.mime p.octs) 200 206)
      :~  ['accept-ranges' 'bytes']
          ['content-type' (rsh 3 (spat p.mime))]
          ['content-length' (crip (a-co:co p.octs))]
          :-  'content-range'
          %+  rap  3
          :~  'bytes '
              (crip (a-co:co p.u.range))  '-'
              (crip (a-co:co q.u.range))  '/'
              (crip (a-co:co p.q.mime))
          ==
      ==
    data=[~ octs]
    ::
    ++  get-range
      |=  [req=(pair (unit @ud) (unit @ud)) len=@ud]
      ^-  (unit (pair @ud @ud))
      ?+    req  ~
          [^ ~]
        ?:  (gth u.p.req (dec len))  ~
        `[u.p.req (dec len)]
      ::
          [~ ^]
        ?.  (gth u.q.req 0)  ~
        `[(sub len (min len u.q.req)) (dec len)]
      ::
          [^ ^]
        ?:  |((gth u.p.req (dec len)) (gth u.p.req u.q.req))
          ~
        `[u.p.req (min (dec len) u.q.req)]
      ==
    --
  ::  private endpoints
  ::
  ?.  ?=([~ ~] lyc)  ~
  ::
  ?:  &(?=(%x ren) ?=(%$ syd))
    =,  server-state.ax
    ?+  tyl  ~
        [%$ %whey ~]
      =-  ``mass+!>(`(list mass)`-)
      :~  bindings+&+bindings.server-state.ax
          cache+&+cache.server-state.ax
          auth+&+auth.server-state.ax
          connections+&+connections.server-state.ax
          channels+&+channel-state.server-state.ax
          axle+&+ax
      ==
    ==
  ?.  ?=(%$ ren)  ~
  ?+  syd  ~
    %bindings              ``noun+!>(bindings.server-state.ax)
    %cache                 ``noun+!>(cache.server-state.ax)
    %connections           ``noun+!>(connections.server-state.ax)
    %authentication-state  ``noun+!>(auth.server-state.ax)
    %channel-state         ``noun+!>(channel-state.server-state.ax)
    %domains               ``noun+!>(domains.server-state.ax)
    %ports                 ``noun+!>(ports.server-state.ax)
    %config                ``noun+!>(http-config.server-state.ax)
    ::
      %host
    %-  (lift (lift |=(a=hart:eyre [%hart !>(a)])))
    ^-  (unit (unit hart:eyre))
    =.  p.lot  ?.(=([%da now] p.lot) p.lot [%tas %real])
    ?+  p.lot
      [~ ~]
    ::
        [%tas %fake]
      ``[& [~ 8.443] %& /localhost]
    ::
        [%tas %real]
      =*  domains  domains.server-state.ax
      =*  ports  ports.server-state.ax
      =/  =host:eyre  [%& ?^(domains n.domains /localhost)]
      =/  port=(unit @ud)
        ?.  ?=(^ secure.ports)
          ?:(=(80 insecure.ports) ~ `insecure.ports)
        ?:(=(443 u.secure.ports) ~ secure.ports)
      ``[?=(^ secure.ports) port host]
    ==
  ==
--
