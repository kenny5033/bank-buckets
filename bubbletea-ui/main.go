package main

import (
	"context"
	"fmt"
	"log"
	"os"

	"bankbuckets/bubbletea-ui/components/bucket_display"
	"bankbuckets/bubbletea-ui/components/bucket_info"
	"bankbuckets/bubbletea-ui/gen"

	"charm.land/bubbles/v2/help"
	"charm.land/bubbles/v2/key"
	tea "charm.land/bubbletea/v2"
	"charm.land/lipgloss/v2"
	"github.com/ybbus/jsonrpc/v3"
)

type keyMap struct {
	Up    key.Binding
	Down  key.Binding
	Left  key.Binding
	Right key.Binding
	Help  key.Binding
	Quit  key.Binding
}

func (k keyMap) ShortHelp() []key.Binding {
	return []key.Binding{k.Help, k.Quit}
}

func (k keyMap) FullHelp() [][]key.Binding {
	return [][]key.Binding{
		{k.Up, k.Down, k.Left, k.Right}, // first column
		{k.Help, k.Quit},                // second column
	}
}

type model struct {
	width      int
	height     int
	keys       keyMap
	help       help.Model
	inputStyle lipgloss.Style
	isQuitting bool

	rootBucketDisplay          bucket_display.Model
	selectedBucketInfo         bucket_info.Model
	selectedBucketDisplayIndex int
}

var keys = keyMap{
	Up: key.NewBinding(
		key.WithKeys("up", "k"),
		key.WithHelp("↑/k", "move up"),
	),
	Down: key.NewBinding(
		key.WithKeys("down", "j"),
		key.WithHelp("↓/j", "move down"),
	),
	Left: key.NewBinding(
		key.WithKeys("left", "h"),
		key.WithHelp("←/h", "move left"),
	),
	Right: key.NewBinding(
		key.WithKeys("right", "l"),
		key.WithHelp("→/l", "move right"),
	),
	Help: key.NewBinding(
		key.WithKeys("?"),
		key.WithHelp("?", "toggle help"),
	),
	Quit: key.NewBinding(
		key.WithKeys("q", "esc", "ctrl+c"),
		key.WithHelp("q", "quit"),
	),
}

func newModel(rootBucket *gen.BucketMessage) model {
	return model{
		keys:               keys,
		help:               help.New(),
		inputStyle:         lipgloss.NewStyle().Foreground(lipgloss.Color("#FF75B7")),
		rootBucketDisplay:  bucket_display.New(rootBucket, 0, 0),
		selectedBucketInfo: bucket_info.New(),
	}
}

func (m model) Init() tea.Cmd {
	return tea.Batch(
		m.rootBucketDisplay.Init(),
		m.selectedBucketInfo.Init(),
	)
}

func (m model) Update(msg tea.Msg) (tea.Model, tea.Cmd) {
	switch msg := msg.(type) {
	case tea.WindowSizeMsg:
		m.width = msg.Width
		m.height = msg.Height
		m.help.SetWidth(msg.Width)

	case tea.KeyPressMsg:
		switch {
		case key.Matches(msg, m.keys.Help):
			m.help.ShowAll = !m.help.ShowAll
		case key.Matches(msg, m.keys.Quit):
			m.isQuitting = true
			return m, tea.Quit
		case key.Matches(msg, m.keys.Up):
			m.selectedBucketDisplayIndex = max(0, m.selectedBucketDisplayIndex-1)
		case key.Matches(msg, m.keys.Down):
			m.selectedBucketDisplayIndex = min(m.rootBucketDisplay.TotalBucketsCount, m.selectedBucketDisplayIndex+1)
		}
	}

	var selectedBucketInfoCmd tea.Cmd
	m.selectedBucketInfo, selectedBucketInfoCmd = m.selectedBucketInfo.Update(
		msg,
		m.rootBucketDisplay.GetBucketInfoByIndex(m.selectedBucketDisplayIndex),
	)

	return m, selectedBucketInfoCmd
}

func (m model) View() tea.View {
	if m.isQuitting {
		return tea.NewView("Bye!\n")
	}

	helpView := m.help.View(m.keys)
	mainWidth := 3 * (m.width / 4)
	sideWidth := m.width - mainWidth

	mainHeight := m.height - lipgloss.Height(helpView)
	mainView := lipgloss.
		NewStyle().Height(mainHeight).Width(mainWidth).
		MaxHeight(mainHeight).AlignVertical(lipgloss.Top).
		Border(lipgloss.NormalBorder()).
		Render(m.rootBucketDisplay.View(m.selectedBucketDisplayIndex))

	sideView := lipgloss.
		NewStyle().Height(mainHeight).Width(sideWidth).
		Border(lipgloss.NormalBorder()).
		Render(m.selectedBucketInfo.View())

	mainContent := lipgloss.
		JoinHorizontal(lipgloss.Center, mainView, sideView)
	content := lipgloss.
		JoinVertical(lipgloss.Left, mainContent, helpView)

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

	var openResp gen.OpenPortfolioResponse
	if err := rpcClient.CallFor(ctx, &openResp, "openPortfolio"); err != nil {
		log.Fatalf("RPC error: %v", err)
	}
	if openResp.Tag == gen.OpenPortfolioFailure {
		log.Fatalf("Failed to open portfolio: %s", *openResp.Contents)
	}

	var addResp gen.AddBucketResponse
	if err := rpcClient.CallFor(ctx, &addResp, "addBucket", gen.AddBucketRequest{Name: "test", ParentName: "main", PID: *openResp.PID, Portion: 50.5}); err != nil {
		log.Fatalf("RPC error: %v", err)
	}
	if addResp.Tag == gen.AddBucketFailure {
		log.Fatalf("Failed to add bucket: %s", *addResp.Contents)
	}

	var getResp gen.GetPortfolioResponse
	if err := rpcClient.CallFor(ctx, &getResp, "getPortfolio", gen.GetPortfolioRequest{ID: 1}); err != nil {
		log.Fatalf("RPC error: %v", err)
	}
	if getResp.Tag == gen.GetPortfolioFailure {
		log.Fatalf("Failed to get portfolio: %s", *getResp.Contents)
	}

	if _, err := tea.NewProgram(newModel(getResp.RootBucket)).Run(); err != nil {
		fmt.Printf("Could not start program\n%v\n", err)
		os.Exit(1)
	}
}
