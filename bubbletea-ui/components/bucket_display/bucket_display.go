package bucket_display

import (
	"bankbuckets/bubbletea-ui/common"
	"bankbuckets/bubbletea-ui/components/bankbuckets_keys"
	"bankbuckets/bubbletea-ui/gen"

	"charm.land/bubbles/v2/key"
	tea "charm.land/bubbletea/v2"
	"charm.land/lipgloss/v2"
)

type Model struct {
	bucketArray   []common.BucketArrayElement
	selectedIndex int
}

func New(b *gen.BucketMessage) Model {
	return Model{
		bucketArray: common.BucketTreeToArray(*b),
	}
}

func (m Model) Init() tea.Cmd {
	return nil
}

func (m Model) Update(msg tea.Msg) (Model, tea.Cmd) {
	switch msg := msg.(type) {
	case tea.KeyPressMsg:
		switch {
		case key.Matches(msg, bankbuckets_keys.Keys.Up):
			m.selectedIndex = max(0, m.selectedIndex-1)
		case key.Matches(msg, bankbuckets_keys.Keys.Down):
			m.selectedIndex = min(len(m.bucketArray)-1, m.selectedIndex+1)
		}
	}

	return m, nil
}

func (m Model) View() string {
	subs := make([]string, 0, len(m.bucketArray))

	for i, sub := range m.bucketArray {
		subs = append(
			subs,
			lipgloss.NewStyle().
				Reverse(i == m.selectedIndex).MarginLeft(sub.Depth).
				Render(sub.Name),
		)
	}

	return lipgloss.JoinVertical(
		lipgloss.Left,
		subs...,
	)
}

func (m *Model) SelectedIndex() int {
	return m.selectedIndex
}
