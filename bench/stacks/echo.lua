-- a small form is sent, and comes back
wrk.method = "POST"
wrk.headers["Content-Type"] = "text/plain"
wrk.body = string.rep("a word ", 146)
