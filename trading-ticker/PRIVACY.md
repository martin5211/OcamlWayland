# Privacy

This program sends the requested stock symbol and your Finnhub API key to
finnhub.io over HTTPS, once per second, and nothing else to anyone else.

The API key is read from the `FINNHUB_API_KEY` environment variable and
handed to curl through stdin, so it never appears in the process list or
in shell history. No data is written to disk; quotes, positions and
latency samples live only in memory for the lifetime of the window.
