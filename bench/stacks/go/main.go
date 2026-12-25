// Idiomatic Go: the standard library net/http server with http.ServeMux's 1.22+
// method+pattern routing. No third-party framework. GOMAXPROCS defaults to all
// cores, so this is multicore out of the box.
package main

import (
	"net/http"
	"os"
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

	port := os.Getenv("PORT")
	if port == "" {
		port = "8080"
	}
	// HTTP/2 without TLS has to be asked for
	protocols := new(http.Protocols)
	protocols.SetHTTP1(true)
	protocols.SetUnencryptedHTTP2(true)
	server := http.Server{Addr: "127.0.0.1:" + port, Handler: mux, Protocols: protocols}
	if err := server.ListenAndServe(); err != nil {
		panic(err)
	}
}
