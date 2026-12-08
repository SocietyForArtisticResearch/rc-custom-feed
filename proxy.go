package main

import (
	"fmt"
	"io"
	"log"
	"net/http"
	"net/url"
)

const (
	TargetURL = "https://www.researchcatalogue.net/search/exposition?fulltext=&title=&author=&keyword=%s&portal=%s&format=json&limit=250"
	// Listen on loopback only: Apache (rcfeed.rcdata.org/rcproxy) is the public entry point.
	Port = "127.0.0.1:3000"
)

func handler(w http.ResponseWriter, r *http.Request) {
	keyword := r.URL.Query().Get("keyword")
	portal := r.URL.Query().Get("portal")

	if portal == "" {
		portal = ""
	}

	targetURL := fmt.Sprintf(TargetURL, url.QueryEscape(keyword), url.QueryEscape(portal))
	log.Println("Resolved target URL:", targetURL)

	req, err := http.NewRequest("GET", targetURL, nil)
	if err != nil {
		http.Error(w, "Error creating request", http.StatusInternalServerError)
		log.Println("Error creating request:", err)
		return
	}
	req.Header.Set("User-Agent", r.Header.Get("User-Agent"))

	resp, err := http.DefaultClient.Do(req)
	if err != nil {
		http.Error(w, "Error fetching data", http.StatusInternalServerError)
		log.Println("Error fetching data:", err)
		return
	}
	defer resp.Body.Close()

	_, err = io.Copy(w, resp.Body)
	if err != nil {
		http.Error(w, "Error writing response", http.StatusInternalServerError)
		log.Println("Error writing response:", err)
	}
}

func main() {
	http.HandleFunc("/proxy", handler)

	log.Printf("Proxy server running on http://%s", Port)
	if err := http.ListenAndServe(Port, nil); err != nil {
		log.Fatal("ListenAndServe: ", err)
	}
}
