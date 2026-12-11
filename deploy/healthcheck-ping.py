#!/usr/bin/env -S uv run --quiet --script
# /// script
# requires-python = ">=3.9"
# dependencies = []
# ///
"""Dead-man's switch for sungrowd-go data freshness (healthchecks.io).

Pings HEALTHCHECKS_PING_URL only while the local daemon reports 
fresh inverter data on /healthz.

Config comes from the systemd unit's EnvironmentFile (.env):

  HEALTHCHECKS_PING_URL
  SUNGROWD_HEALTHZ_URL
  SUNGROWD_LOG_LEVEL
"""

import logging
import os
import sys
import time
import urllib.error
import urllib.request

HEALTHZ_TIMEOUT = 5
PING_TIMEOUT = 10
PING_ATTEMPTS = 3
PING_RETRY_DELAY = 2

log = logging.getLogger("healthcheck-ping")


def fetch(url: str, timeout: float, body: "bytes | None" = None) -> str:
    req = urllib.request.Request(url, data=body)
    start = time.monotonic()
    with urllib.request.urlopen(req, timeout=timeout) as resp:
        text = resp.read(4096).decode(errors="replace")
    log.debug("%s -> HTTP 200 in %.2fs", url, time.monotonic() - start)
    return text


def ping(url: str, body: "bytes | None" = None) -> bool:
    """Deliver one healthchecks.io ping, with retries. True on success."""
    for attempt in range(1, PING_ATTEMPTS + 1):
        try:
            fetch(url, PING_TIMEOUT, body)
            return True
        except (urllib.error.URLError, OSError) as e:
            log.warning("ping attempt %d/%d failed: %s", attempt, PING_ATTEMPTS, e)
            if attempt < PING_ATTEMPTS:
                time.sleep(PING_RETRY_DELAY)
    return False


def main() -> int:
    levels = {"debug": logging.DEBUG, "info": logging.INFO,
              "warn": logging.WARNING, "warning": logging.WARNING,
              "error": logging.ERROR}
    logging.basicConfig(
        level=levels.get(os.environ.get("SUNGROWD_LOG_LEVEL", "info").lower(), logging.INFO),
        format="%(levelname)s %(message)s",
    )

    ping_url = os.environ.get("HEALTHCHECKS_PING_URL", "").strip()
    if not ping_url:
        log.debug("HEALTHCHECKS_PING_URL not set; nothing to do")
        return 0

    healthz_url = os.environ.get("SUNGROWD_HEALTHZ_URL", "http://localhost:9180/healthz")

    try:
        body = fetch(healthz_url, HEALTHZ_TIMEOUT)
        log.debug("healthz ok: %s", body.strip())
        if ping(ping_url):
            return 0
        log.error("healthz ok but the healthchecks.io ping could not be delivered")
        return 1
    except urllib.error.HTTPError as e:
        reason = f"healthz HTTP {e.code}: {e.read(4096).decode(errors='replace').strip()}"
    except (urllib.error.URLError, OSError) as e:
        reason = f"healthz unreachable: {e}"

    log.error("unhealthy: %s", reason)
    # Best effort: the /fail ping makes healthchecks.io alert immediately, and
    # its body shows the reason in the check's event log.
    ping(ping_url + "/fail", body=reason.encode())
    return 1


if __name__ == "__main__":
    sys.exit(main())
