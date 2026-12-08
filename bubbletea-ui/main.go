package main

import (
	"context"
	"fmt"
	"log"
	"os"

	"bankbuckets/bubbletea-ui/components/bankbuckets_keys"
	"bankbuckets/bubbletea-ui/components/portfolio_display"
	"bankbuckets/bubbletea-ui/gen"

	"charm.land/bubbles/v2/key"
	tea "charm.land/bubbletea/v2"
	"charm.land/lipgloss/v2"
	"github.com/ybbus/jsonrpc/v3"
)

type model struct {
	width      int
	height     int
	inputStyle lipgloss.Style
	isQuitting bool

	rpcClient  jsonrpc.RPCClient
	rpcContext context.Context

	help             bankbuckets_keys.Model
	portfolioDisplay portfolio_display.Model
}

func newModel(rootBucket *gen.BucketMessage, rpcClient jsonrpc.RPCClient, rpcContext context.Context) model {
	return model{
		inputStyle:       lipgloss.NewStyle().Foreground(lipgloss.Color("#FF75B7")),
		rpcClient:        rpcClient,
		rpcContext:       rpcContext,
		help:             bankbuckets_keys.New(),
		portfolioDisplay: portfolio_display.New(1, rootBucket),
	}
}

func (m model) Init() tea.Cmd {
	return tea.Batch(
		m.help.Init(),
		m.portfolioDisplay.Init(),
	)
}

func (m model) Update(msg tea.Msg) (tea.Model, tea.Cmd) {
	switch msg := msg.(type) {
	case tea.WindowSizeMsg:
		m.width = msg.Width
		m.height = msg.Height

	case tea.KeyPressMsg:
		switch {
		case key.Matches(msg, bankbuckets_keys.Keys.Quit):
			m.isQuitting = true
			return m, tea.Quit
		}
	}

	var cmds []tea.Cmd
	var cmd tea.Cmd
	m.help, cmd = m.help.Update(msg)
	cmds = append(cmds, cmd)
	m.portfolioDisplay, cmd = m.portfolioDisplay.Update(msg)
	cmds = append(cmds, cmd)

	return m, tea.Batch(cmds...)
}

func (m model) View() tea.View {
	if m.isQuitting {
		return tea.NewView("Bye!\n")
	}

	helpView := m.help.View()
	mainHeight := m.height - lipgloss.Height(helpView)
	portfolioView := lipgloss.NewStyle().Height(mainHeight).Render(m.portfolioDisplay.View())

	content := lipgloss.
		JoinVertical(lipgloss.Center, portfolioView, helpView)

	v := tea.NewView(content)
	v.AltScreen = true
	return v
}

func main() {
	// cacheDir, err := os.UserCacheDir()
	// if err != nil {
	// 	log.Fatalf("Error getting xdg cache: %s", err)
	// }

	rpcClient := jsonrpc.NewClient("http://localhost:8888")
	ctx := context.Background()

	var getResp gen.GetPortfolioResponse
	if err := rpcClient.CallFor(ctx, &getResp, "getPortfolio", gen.GetPortfolioRequest{ID: 1}); err != nil {
		log.Fatalf("RPC error: %v", err)
	}

	if getResp.Tag != gen.GetPortfolioSuccess {
		var openResp gen.OpenPortfolioResponse
		if err := rpcClient.CallFor(ctx, &openResp, "openPortfolio"); err != nil {
			log.Fatalf("RPC error: %v", err)
		}
	}

	if _, err := rpcClient.Call(ctx, "addBucket", gen.AddBucketRequest{Name: "test", ParentName: "main", PID: 1, Portion: 50.5}); err != nil {
		log.Fatalf("RPC error: %v", err)
	}
	if _, err := rpcClient.Call(ctx, "addBucket", gen.AddBucketRequest{Name: "other", ParentName: "main", PID: 1, Portion: 10.33}); err != nil {
		log.Fatalf("RPC error: %v", err)
	}
	if _, err := rpcClient.Call(ctx, "addBucket", gen.AddBucketRequest{Name: "test2", ParentName: "test", PID: 1, Portion: 20}); err != nil {
		log.Fatalf("RPC error: %v", err)
	}
	if _, err := rpcClient.Call(ctx, "addBucket", gen.AddBucketRequest{Name: "fragle", ParentName: "test", PID: 1, Portion: 10.1}); err != nil {
		log.Fatalf("RPC error: %v", err)
	}

	if err := rpcClient.CallFor(ctx, &getResp, "getPortfolio", gen.GetPortfolioRequest{ID: 1}); err != nil {
		log.Fatalf("RPC error: %v", err)
	}
	rootBucket := getResp.RootBucket

	if _, err := tea.NewProgram(newModel(rootBucket, rpcClient, ctx)).Run(); err != nil {
		fmt.Printf("Could not start program\n%v\n", err)
		os.Exit(1)
	}
}
