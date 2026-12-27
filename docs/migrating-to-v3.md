# Migrating from Obelisk v2 to v3

Obelisk v3 serves the backend with [WAI](https://hackage.haskell.org/package/wai)
and [Warp](https://hackage.haskell.org/package/warp) instead of
[Snap](https://hackage.haskell.org/package/snap). An obelisk v2 app with its own Snap handlers will need them rewritten.

## Porting Snap handlers

A Snap handler reads the request and builds the response through the `Snap`
monad. A WAI `Application` gets the `Request` as an argument and calls
`respond` exactly once with a `Response` value: status, headers and body
together.

| Snap | WAI |
|---|---|
| `liftIO action` | `action`: an `Application` runs in `IO` |
| `getRequest`, `getsRequest` | the `Request` argument |
| `getHeader name <$> getRequest` | `lookup name (requestHeaders request)` |
| `getQueryParam "q"` | `join (lookup "q" (queryString request))` |
| `getPostParam "q"` | `parseRequestBody` from wai-extra's `Network.Wai.Parse` |
| `getParam "q"` (query or form body) | both of the above |
| `readRequestBody limit` | `strictRequestBody request`, or `getRequestBodyChunk` to stream. Neither limits the size. |
| `rqCookies`, `getCookie` | `parseCookies` from `Web.Cookie`, on the `Cookie` header |
| `rqClientAddr` | `remoteHost request` |
| `writeBS`, `writeLBS`, `writeText` | `responseLBS status headers body` |
| `modifyResponse (setHeader name value)`, `setContentType` | add `(name, value)` or `(hContentType, …)` to the headers |
| `setResponseCode 404` | the status: `status404` |
| `redirect url` | `responseLBS status302 [(hLocation, url)] ""` |
| `sendFile path` | `responseFile status200 headers path Nothing`. Warp answers range and conditional requests. |
| `pass`, `<\|>` | No equivalent: respond with a 404, or pass the next `Application` in (a `Middleware`) |
| `method GET`, `route`, `dir` | `requestMethod request`. Route with obelisk-route encoders, as the skeleton does. |
| `websockets-snap`'s `runWebSocketsSnap` | wai-websockets' `websocketsOr` |
| snaplets | No equivalent: pass your state to the handlers |

## Command-line flags

The backend no longer takes Snap's flags. It takes:

```
-p PORT     --port=PORT        port to listen on (default: 8000)
-b ADDRESS  --address=ADDRESS  address to bind to (default: 0.0.0.0)
-h          --help             show this help
```

Any other flag, such as Snap's `--proxy` or `--ssl-port`, makes the backend
print this usage and exit.

## Porting checklist

1. Update `deps/obelisk` to v3.
2. In `backend/src/Backend.hs`, rename `_backendConfig_runSnap` to
   `_backendConfig_runApplication` and `runSnapWithCommandLineArgs` to
   `runWarpWithCommandLineArgs`.
3. Rewrite each backend route handler as an `Application`, using the table
   above.
4. Update your dependenices: replace `snap`, `snap-core`, `snap-server`, `obelisk-snap-extras` and
   `obelisk-asset-serve-snap` with `wai`, `http-types` and
   `obelisk-asset-serve-wai` in your `.cabal` files.
5. Hide `Request` and `Response` from `Reflex.Dom.Core` where you also import
   `Network.Wai`.
6. Check `services.obelisk.backendArgs` and any scripts that start the
   backend for flags other than `--port` and `--address`.
