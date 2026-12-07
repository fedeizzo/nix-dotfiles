// tailnet-authz: Traefik forwardAuth endpoint that authorizes tailnet clients per service.
//
// Traefik calls GET /check?svc=<name> for every request on the tailnet entrypoint; the service
// name is fixed per router in the Nix-generated config, so the Host header is never parsed here.
// The client is identified by asking the local tailscaled (LocalAPI whois) about the source IP,
// which Traefik sets in X-Forwarded-For. The decision uses only the peer capabilities that
// Headscale granted that node towards this host (an "app" grant), e.g.
//
//	"fedeizzo.dev/cap/svc": [{"svc": ["jellyfin", "jellyseerr"]}]
//
// Anything unexpected (bad input, non-tailnet IP, whois failure, missing or malformed
// capability) is a deny.
package main

import (
	"context"
	"encoding/json"
	"errors"
	"flag"
	"fmt"
	"log"
	"net"
	"net/http"
	"net/netip"
	"net/url"
	"regexp"
	"strings"
	"time"
)

var (
	svcPattern = regexp.MustCompile(`^[a-z0-9][a-z0-9-]{0,62}$`)
	// Tailscale's address ranges: CGNAT for IPv4, the Tailscale ULA for IPv6.
	tailnetPrefixes = []netip.Prefix{
		netip.MustParsePrefix("100.64.0.0/10"),
		netip.MustParsePrefix("fd7a:115c:a1e0::/48"),
	}
)

// Identity is the part of a whois answer the decision needs.
type Identity struct {
	LoginName string
	CapMap    map[string][]json.RawMessage
}

// Whois resolves a tailnet IP to the identity of the node using it.
type Whois func(ctx context.Context, ip netip.Addr) (Identity, error)

type svcCap struct {
	Svc []string `json:"svc"`
}

type server struct {
	whois Whois
	cap   string
}

func (s *server) check(w http.ResponseWriter, r *http.Request) {
	svc := r.URL.Query().Get("svc")
	ip, err := clientIP(r)
	if err != nil || !svcPattern.MatchString(svc) {
		deny(w, svc, "-", "-", fmt.Sprintf("bad request: %v", err))
		return
	}

	ctx, cancel := context.WithTimeout(r.Context(), 2*time.Second)
	defer cancel()
	id, err := s.whois(ctx, ip)
	if err != nil {
		deny(w, svc, ip.String(), "-", fmt.Sprintf("whois: %v", err))
		return
	}

	ok, err := allowed(id.CapMap[s.cap], svc)
	if err != nil {
		deny(w, svc, ip.String(), id.LoginName, err.Error())
		return
	}
	if !ok {
		deny(w, svc, ip.String(), id.LoginName, "not granted")
		return
	}
	log.Printf("allow svc=%q ip=%s user=%q", svc, ip, id.LoginName)
	w.WriteHeader(http.StatusOK)
}

// clientIP takes the last X-Forwarded-For entry: the one Traefik itself appended from the TCP
// peer. The tailnet entrypoint trusts no forwarded headers, so earlier entries are client input.
func clientIP(r *http.Request) (netip.Addr, error) {
	xff := r.Header.Values("X-Forwarded-For")
	if len(xff) == 0 {
		return netip.Addr{}, errors.New("no X-Forwarded-For")
	}
	parts := strings.Split(xff[len(xff)-1], ",")
	ip, err := netip.ParseAddr(strings.TrimSpace(parts[len(parts)-1]))
	if err != nil {
		return netip.Addr{}, err
	}
	ip = ip.Unmap()
	for _, p := range tailnetPrefixes {
		if p.Contains(ip) {
			return ip, nil
		}
	}
	return netip.Addr{}, fmt.Errorf("%s is not a tailnet address", ip)
}

// allowed reports whether any capability value grants svc. Malformed values are an error.
func allowed(values []json.RawMessage, svc string) (bool, error) {
	for _, raw := range values {
		var c svcCap
		if err := json.Unmarshal(raw, &c); err != nil {
			return false, fmt.Errorf("malformed capability: %v", err)
		}
		for _, s := range c.Svc {
			if s == svc {
				return true, nil
			}
		}
	}
	return false, nil
}

func deny(w http.ResponseWriter, svc, ip, user, reason string) {
	log.Printf("deny svc=%q ip=%s user=%q reason=%q", svc, ip, user, reason)
	http.Error(w, "forbidden", http.StatusForbidden)
}

// localAPIWhois queries tailscaled's LocalAPI over its unix socket.
func localAPIWhois(socket string) Whois {
	client := &http.Client{
		Timeout: 2 * time.Second,
		Transport: &http.Transport{
			DialContext: func(ctx context.Context, _, _ string) (net.Conn, error) {
				var d net.Dialer
				return d.DialContext(ctx, "unix", socket)
			},
		},
	}
	return func(ctx context.Context, ip netip.Addr) (Identity, error) {
		u := "http://local-tailscaled.sock/localapi/v0/whois?addr=" + url.QueryEscape(ip.String())
		req, err := http.NewRequestWithContext(ctx, http.MethodGet, u, nil)
		if err != nil {
			return Identity{}, err
		}
		resp, err := client.Do(req)
		if err != nil {
			return Identity{}, err
		}
		defer resp.Body.Close()
		if resp.StatusCode != http.StatusOK {
			return Identity{}, fmt.Errorf("localapi status %d", resp.StatusCode)
		}
		var body struct {
			UserProfile struct{ LoginName string }
			CapMap      map[string][]json.RawMessage
		}
		if err := json.NewDecoder(http.MaxBytesReader(nil, resp.Body, 1<<20)).Decode(&body); err != nil {
			return Identity{}, err
		}
		return Identity{LoginName: body.UserProfile.LoginName, CapMap: body.CapMap}, nil
	}
}

func main() {
	listen := flag.String("listen", "127.0.0.1:9123", "address to listen on (keep it on loopback)")
	socket := flag.String("socket", "/run/tailscale/tailscaled.sock", "tailscaled LocalAPI socket")
	capName := flag.String("cap", "fedeizzo.dev/cap/svc", "peer capability holding the allowed services")
	flag.Parse()

	s := &server{whois: localAPIWhois(*socket), cap: *capName}
	mux := http.NewServeMux()
	mux.HandleFunc("GET /check", s.check)

	srv := &http.Server{
		Addr:              *listen,
		Handler:           mux,
		ReadHeaderTimeout: 5 * time.Second,
		ReadTimeout:       5 * time.Second,
		WriteTimeout:      5 * time.Second,
	}
	log.Printf("listening on %s", *listen)
	log.Fatal(srv.ListenAndServe())
}
