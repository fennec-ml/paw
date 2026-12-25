// Idiomatic Go: the standard library net/http server with http.ServeMux's 1.22+
// method+pattern routing. No third-party framework. GOMAXPROCS defaults to all
// cores, so this is multicore out of the box.
package main

import (
	"fmt"
	"io"
	"net/http"
	"os"
	"strings"
)

func main() {
	mux := http.NewServeMux()

	mux.HandleFunc("GET /plaintext", func(w http.ResponseWriter, r *http.Request) {
		w.Header().Set("Content-Type", "text/plain")
		w.Write([]byte("Hello, World!"))
	})

	mux.HandleFunc("GET /json", func(w http.ResponseWriter, r *http.Request) {
		w.Header().Set("Content-Type", "application/json")
		w.Write([]byte(`{"message":"Hello, World!"}`))
	})

	mux.HandleFunc("GET /user/{id}", func(w http.ResponseWriter, r *http.Request) {
		w.Header().Set("Content-Type", "text/plain")
		w.Write([]byte(r.PathValue("id")))
	})

	var lines strings.Builder
	for i := range 400 {
		fmt.Fprintf(&lines, "<li>This is line %d of a page</li>\n", i)
	}
	page := []byte(lines.String())
	mux.HandleFunc("GET /page", func(w http.ResponseWriter, r *http.Request) {
		w.Header().Set("Content-Type", "text/html")
		w.Write(page)
	})

	mux.HandleFunc("POST /echo", func(w http.ResponseWriter, r *http.Request) {
		body, err := io.ReadAll(r.Body)
		if err != nil {
			return
		}
		w.Header().Set("Content-Type", "text/plain")
		w.Write(body)
	})

	port := os.Getenv("PORT")
	if port == "" {
		port = "8080"
	}
	// HTTP/2 without TLS has to be asked for
	protocols := new(http.Protocols)
	protocols.SetHTTP1(true)
	protocols.SetUnencryptedHTTP2(true)
	server := http.Server{Addr: "127.0.0.1:" + port, Handler: mux, Protocols: protocols}
	serve := server.ListenAndServe
	if cert := os.Getenv("CERT"); cert != "" {
		protocols.SetHTTP2(true)
		serve = func() error { return server.ListenAndServeTLS(cert, os.Getenv("KEY")) }
	}
	if err := serve(); err != nil {
		panic(err)
	}
}
