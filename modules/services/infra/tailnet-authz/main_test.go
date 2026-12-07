package main

import (
	"context"
	"encoding/json"
	"errors"
	"net/http"
	"net/http/httptest"
	"net/netip"
	"net/url"
	"testing"
)

const testCap = "fedeizzo.dev/cap/svc"

func fakeWhois(ids map[string]Identity) Whois {
	return func(_ context.Context, ip netip.Addr) (Identity, error) {
		id, ok := ids[ip.String()]
		if !ok {
			return Identity{}, errors.New("no such peer")
		}
		return id, nil
	}
}

func caps(values ...string) map[string][]json.RawMessage {
	out := make([]json.RawMessage, len(values))
	for i, v := range values {
		out[i] = json.RawMessage(v)
	}
	return map[string][]json.RawMessage{testCap: out}
}

func TestCheck(t *testing.T) {
	ids := map[string]Identity{
		"100.64.0.10":        {LoginName: "alice", CapMap: caps(`{"svc":["jellyfin","jellyseerr"]}`)},
		"100.64.0.11":        {LoginName: "owner", CapMap: caps(`{"svc":["jellyfin"]}`, `{"svc":["immich"]}`)},
		"100.64.0.12":        {LoginName: "nocaps"},
		"100.64.0.13":        {LoginName: "broken", CapMap: caps(`{"svc":"jellyfin"}`)},
		"100.64.0.14":        {LoginName: "other", CapMap: map[string][]json.RawMessage{"example.com/cap/x": {json.RawMessage(`{"svc":["jellyfin"]}`)}}},
		"fd7a:115c:a1e0::10": {LoginName: "alice6", CapMap: caps(`{"svc":["jellyfin"]}`)},
	}
	s := &server{whois: fakeWhois(ids), cap: testCap}

	tests := []struct {
		name string
		svc  string
		xff  []string
		want int
	}{
		{"granted service", "jellyfin", []string{"100.64.0.10"}, http.StatusOK},
		{"second granted service", "jellyseerr", []string{"100.64.0.10"}, http.StatusOK},
		{"not granted service", "immich", []string{"100.64.0.10"}, http.StatusForbidden},
		{"grant spread over several values", "immich", []string{"100.64.0.11"}, http.StatusOK},
		{"ipv6 tailnet address", "jellyfin", []string{"fd7a:115c:a1e0::10"}, http.StatusOK},
		{"no capability", "jellyfin", []string{"100.64.0.12"}, http.StatusForbidden},
		{"malformed capability", "jellyfin", []string{"100.64.0.13"}, http.StatusForbidden},
		{"other capability name", "jellyfin", []string{"100.64.0.14"}, http.StatusForbidden},
		{"unknown peer", "jellyfin", []string{"100.64.0.99"}, http.StatusForbidden},
		{"missing svc", "", []string{"100.64.0.10"}, http.StatusForbidden},
		{"invalid svc", "jelly fin", []string{"100.64.0.10"}, http.StatusForbidden},
		{"uppercase svc", "Jellyfin", []string{"100.64.0.10"}, http.StatusForbidden},
		{"no forwarded header", "jellyfin", nil, http.StatusForbidden},
		{"non-tailnet address", "jellyfin", []string{"192.168.1.20"}, http.StatusForbidden},
		{"garbage address", "jellyfin", []string{"not-an-ip"}, http.StatusForbidden},
		// A client-supplied entry before Traefik's own one must be ignored.
		{"spoofed first entry", "jellyfin", []string{"100.64.0.10, 192.168.1.20"}, http.StatusForbidden},
		{"spoofed first header", "jellyfin", []string{"100.64.0.10", "100.64.0.12"}, http.StatusForbidden},
		{"last entry wins", "jellyfin", []string{"192.168.1.20, 100.64.0.10"}, http.StatusOK},
		{"ipv4-mapped ipv6", "jellyfin", []string{"::ffff:100.64.0.10"}, http.StatusOK},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			req := httptest.NewRequest(http.MethodGet, "/check?svc="+url.QueryEscape(tc.svc), nil)
			for _, v := range tc.xff {
				req.Header.Add("X-Forwarded-For", v)
			}
			rec := httptest.NewRecorder()
			s.check(rec, req)
			if rec.Code != tc.want {
				t.Fatalf("got %d, want %d", rec.Code, tc.want)
			}
		})
	}
}

func TestWhoisErrorDenies(t *testing.T) {
	s := &server{
		whois: func(context.Context, netip.Addr) (Identity, error) { return Identity{}, errors.New("socket down") },
		cap:   testCap,
	}
	req := httptest.NewRequest(http.MethodGet, "/check?svc=jellyfin", nil)
	req.Header.Set("X-Forwarded-For", "100.64.0.10")
	rec := httptest.NewRecorder()
	s.check(rec, req)
	if rec.Code != http.StatusForbidden {
		t.Fatalf("got %d, want 403", rec.Code)
	}
}
