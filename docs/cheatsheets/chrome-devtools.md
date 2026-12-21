# chrome-devtools Cheatsheet

The `chrome-devtools` CLI drives Chrome from the shell. mise installs it from `npm:chrome-devtools-mcp`. `chrome-devtools <command> --help` lists every option. `mise run install` installs Chrome on macOS only, so on WSL install it yourself or connect to a Chrome with `start --browserUrl`.

## Basic Flow

```bash
chrome-devtools new_page http://localhost:3000     # starts the daemon and prints the page IDs
chrome-devtools take_snapshot 2                    # prints a uid for each element on page 2
chrome-devtools fill 2 1_3 hello                   # 1_3 and 1_4 are uids from the snapshot
chrome-devtools click 2 1_4
chrome-devtools take_screenshot 2 --filePath page.png
chrome-devtools stop
```

Most commands take the page ID first. Take a new snapshot after the page changes, and use its uids.

## Frequently Used

| Command                                        | Purpose                                          |
| ---------------------------------------------- | ------------------------------------------------ |
| `new_page <url>`                               | Open a URL in a new tab                          |
| `list_pages`                                   | List open pages and their IDs                    |
| `take_snapshot <page>`                         | Print the page as text, with a uid per element   |
| `take_screenshot <page> --filePath <file>`     | Save a screenshot of the viewport                |
| `click <page> <uid>`                           | Click an element                                 |
| `fill <page> <uid> <value>`                    | Fill an input or choose a `<select>` option      |
| `evaluate_script '<function>' --pageId <page>` | Run JavaScript, such as `'() => document.title'` |
| `list_console_messages <page>`                 | List console messages since the last navigation  |
| `list_network_requests <page>`                 | List requests since the last navigation          |

## Daemon and Browser

The first command starts a background daemon with a headless Chrome and a temporary profile. `start` restarts a running daemon, so pass every option you need at once.

| Command                     | Purpose                                                                       |
| --------------------------- | ----------------------------------------------------------------------------- |
| `status`                    | Show whether the daemon runs, and its options                                 |
| `stop`                      | Stop the daemon                                                               |
| `start --headless=false`    | Show the Chrome window                                                        |
| `start --userDataDir <dir>` | Keep logins and cookies in a profile directory                                |
| `start --browserUrl <url>`  | Connect to a Chrome with remote debugging on, such as `http://127.0.0.1:9222` |
| `start --autoConnect`       | Connect to your own running Chrome. See the steps below                       |
| `--sessionId <uuid>`        | Use a separate daemon and browser. `CHROME_DEVTOOLS_SESSION_ID` does the same |

### Connect to Your Own Chrome

Requires Chrome 144 or later.

1. Open this URL in Chrome and turn on remote debugging:

   ```text
   chrome://inspect/#remote-debugging
   ```

2. Connect the daemon, then list the open tabs:

   ```bash
   chrome-devtools start --autoConnect
   chrome-devtools list_pages
   ```

`--browserUrl` and `--autoConnect` expose that browser's open tabs and logins to the caller.

## Pages

| Command                                            | Purpose                                     |
| -------------------------------------------------- | ------------------------------------------- |
| `navigate_page <page> --url <url>`                 | Go to a URL                                 |
| `navigate_page <page> --type back`                 | Go back. `forward` and `reload` also work   |
| `navigate_page <page> --type reload --ignoreCache` | Reload without the cache                    |
| `new_page <url> --isolatedContext <name>`          | Open a tab with its own cookies and storage |
| `close_page <page>`                                | Close a page. The last one cannot be closed |

## Input

| Command                                     | Purpose                                         |
| ------------------------------------------- | ----------------------------------------------- |
| `click <page> <uid> --dblClick`             | Double-click an element                         |
| `hover <page> <uid>`                        | Hover over an element                           |
| `drag <page> <from-uid> <to-uid>`           | Drag one element onto another                   |
| `type_text <page> <text> --submitKey Enter` | Type into the focused input, then press a key   |
| `press_key <page> <key>`                    | Press a key or combination, such as `Control+A` |
| `upload_file <page> <uid> <file>...`        | Upload files                                    |
| `handle_dialog <page> accept`               | Accept an open dialog. `dismiss` cancels it     |

## Inspect

| Command                                              | Purpose                                       |
| ---------------------------------------------------- | --------------------------------------------- |
| `take_snapshot <page> --selector <css>`              | Snapshot only the first matching element      |
| `take_screenshot <page> --fullPage`                  | Capture the whole page                        |
| `take_screenshot <page> --uid <uid>`                 | Capture one element                           |
| `get_css_styles <page> <uid>`                        | Show computed styles and matched CSS rules    |
| `list_console_messages <page> --types error`         | List only console errors                      |
| `get_console_message <page> <msgid>`                 | Show one message                              |
| `list_network_requests <page> --resourceTypes fetch` | List only `fetch` requests                    |
| `get_network_request <page> --reqid <reqid>`         | Show one request's headers and bodies         |
| `screencast_start <page> --filePath <file.mp4>`      | Record a video until `screencast_stop <page>` |

## Emulate and Mock

Each `emulate` call replaces the previous settings, so pass them all at once. `emulate <page>` alone resets everything except extra HTTP headers.

| Command                                                         | Purpose                                    |
| --------------------------------------------------------------- | ------------------------------------------ |
| `emulate <page> --viewport 390x844x3,mobile,touch`              | Emulate a phone                            |
| `emulate <page> --colorScheme dark`                             | Emulate dark mode                          |
| `emulate <page> --networkConditions 'Slow 3G'`                  | Throttle the network. `Offline` cuts it    |
| `emulate <page> --cpuThrottlingRate 4`                          | Slow the CPU down four times               |
| `resize_page <page> <width> <height>`                           | Resize the page                            |
| `mock_network <page> --route '*://*:*/data.json' --body <file>` | Answer matching requests with a local file |
| `mock_network <page> --route <pattern> --abort`                 | Fail matching requests                     |
| `remove_network_mock <page>`                                    | Remove every mock on the page              |

## Performance and Memory

| Command                                                          | Purpose                                           |
| ---------------------------------------------------------------- | ------------------------------------------------- |
| `performance_start_trace <page>`                                 | Reload, record, and report LCP, CLS, and insights |
| `performance_start_trace <page> --reload false --autoStop false` | Record until `performance_stop_trace <page>`      |
| `lighthouse_audit <page>`                                        | Audit accessibility, SEO, and best practices      |
| `lighthouse_audit <page> --device mobile`                        | Run the audit as a mobile device                  |
| `take_heapsnapshot <page> <file.heapsnapshot>`                   | Save a heap snapshot                              |
| `compare_heapsnapshots <before> <after>`                         | Compare two heap snapshots to find a leak         |

Performance traces send page URLs to Google's CrUX API. Turn this off with `start --performanceCrux=false`.
