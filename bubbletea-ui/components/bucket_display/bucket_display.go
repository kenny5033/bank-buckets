package bucket_display

import (
	"bankbuckets/bubbletea-ui/gen"

	tea "charm.land/bubbletea/v2"
)

type Model struct {
	width  int
	height int
	bucket *gen.BucketMessage
}

func New(b *gen.BucketMessage) Model {
	return Model{bucket: b}
}

func (m Model) Init() tea.Cmd {
	return nil
}

func (m Model) Update(msg tea.Msg) (Model, tea.Cmd) {
	return m, nil
}

func (m Model) View() string {
	return m.bucket.Name + 
}
