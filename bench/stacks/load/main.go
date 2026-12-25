// Asks for the same page over HTTP/2 without TLS, with many requests at a time on each connection, and prints how many
// were answered in a second. It knows as much of the protocol as that takes, so that it costs less than the servers.
package main

import (
	"bufio"
	"encoding/binary"
	"flag"
	"fmt"
	"io"
	"log"
	"net"
	"net/url"
	"sync"
	"sync/atomic"
	"time"
)

const (
	data, headers, reset, settings, ping, goaway, window = 0, 1, 3, 4, 6, 7, 8
	endStream, ack, endHeaders                           = 1, 1, 4
)

func frame(b []byte, kind, flags byte, stream uint32, payload []byte) []byte {
	n := len(payload)
	b = append(b, byte(n>>16), byte(n>>8), byte(n), kind, flags)
	b = binary.BigEndian.AppendUint32(b, stream)
	return append(b, payload...)
}

func literal(b []byte, name byte, value string) []byte {
	return append(append(b, name, byte(len(value))), value...)
}

func ask(where *url.URL, streams int, done *atomic.Bool, answered *atomic.Int64) error {
	conn, err := net.Dial("tcp", where.Host)
	if err != nil {
		return err
	}
	defer conn.Close()
	// GET, http, and the path and the host in letters: the server has to make a table entry for neither
	block := literal(literal([]byte{0x82, 0x86}, 0x04, where.Path), 0x01, where.Host)
	next := uint32(1)
	out := frame([]byte("PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n"), settings, 0, 0, nil)
	request := func() {
		out = frame(out, headers, endStream|endHeaders, next, block)
		next += 2
	}
	for range streams {
		request()
	}
	in := bufio.NewReaderSize(conn, 1<<16)
	head := make([]byte, 9)
	taken := 0
	for !done.Load() {
		// all that is there is answered in one go
		if in.Buffered() < 9 {
			if _, err := conn.Write(out); err != nil {
				return err
			}
			out = out[:0]
		}
		if _, err := io.ReadFull(in, head); err != nil {
			return err
		}
		n := int(head[0])<<16 | int(head[1])<<8 | int(head[2])
		payload := make([]byte, 0)
		if kind := head[3]; kind == ping || kind == goaway || kind == reset {
			payload = make([]byte, n)
			if _, err := io.ReadFull(in, payload); err != nil {
				return err
			}
		} else if _, err := in.Discard(n); err != nil {
			return err
		}
		switch flags := head[4]; head[3] {
		case data, headers:
			if head[3] == data {
				if taken += n; taken > 1<<14 {
					out = frame(out, window, 0, 0, binary.BigEndian.AppendUint32(nil, uint32(taken)))
					taken = 0
				}
			}
			if flags&endStream != 0 {
				answered.Add(1)
				request()
			}
		case settings:
			if flags&ack == 0 {
				out = frame(out, settings, ack, 0, nil)
			}
		case ping:
			if flags&ack == 0 {
				out = frame(out, ping, ack, 0, payload)
			}
		case reset, goaway:
			return fmt.Errorf("the server gives up: frame %d, %x", head[3], payload)
		}
	}
	return nil
}

func main() {
	seconds := flag.Float64("seconds", 10, "")
	connections := flag.Int("connections", 16, "")
	streams := flag.Int("streams", 100, "at a time on each connection")
	flag.Parse()
	where, err := url.Parse(flag.Arg(0))
	if err != nil {
		log.Fatal(err)
	}
	var done atomic.Bool
	var answered atomic.Int64
	var all sync.WaitGroup
	begin := time.Now()
	for range *connections {
		all.Add(1)
		go func() {
			defer all.Done()
			if err := ask(where, *streams, &done, &answered); err != nil && !done.Load() {
				log.Fatal(err)
			}
		}()
	}
	time.Sleep(time.Duration(*seconds * float64(time.Second)))
	done.Store(true)
	rate := float64(answered.Load()) / time.Since(begin).Seconds()
	fmt.Printf("%.0f", rate)
}
