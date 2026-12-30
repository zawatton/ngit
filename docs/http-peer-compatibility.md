# HTTP peer compatibility results

Compared with Git 2.47.3, with four workers per run.

| Seeds | Cases | First differences | Affected seeds |
| --- | ---: | ---: | ---: |
| 1000–1199 | 200 | 59 | 59 |
| 2800–3099 | 300 | 70 | 67 |

Git uses WebDAV for 50 pushes to static servers. For 25 clone differences,
both repositories contain the requested objects in packs and Git also probes their loose paths.
2 differences repeat GETs with the same request shape.
ngit keeps authentication scoped to the redirect target and reports its actual POST sizes.
The three backend-side results at seeds 2821, 2988, and 3014 have identical requests.
The Git 2.47.3 client aborts in both runs with
`The entire rpc->buf should be larger than LARGE_PACKET_MAX`, with different exit statuses.
The targeted reruns of seeds 2504 and 3052 passed the previously differing
discovery and fetch steps. Their first remaining differences are WebDAV pushes.

The counts above are the first mismatch of each seed and side. The kinds are:

| Kind | Git | ngit |
| --- | --- | --- |
| Push to a static server | tries WebDAV through `git http-push` | refuses; WebDAV push is not supported |
| Clone from a static server | also asks for loose copies of objects it found in packs | reads the packs only |
| Authentication after a challenge | libcurl sends the discovery request again | sends it once |
| Redirect to another host | keeps the first host's credentials and extra headers for some requests | uses only what is configured for the target |
| Large stateless request | Git 2.47.3 aborts with a BUG message | completes |

Run `python3 test/http-peer-random.py bin/ngit SEED COUNT WORKERS` to see the
differences of a seed; it exits with status 1 when there are any.
