package bucket_display

import (
	"strings"

	"bankbuckets/bubbletea-ui/gen"

	tea "charm.land/bubbletea/v2"
	"charm.land/lipgloss/v2"
)

type Model struct {
	bucket            *gen.BucketMessage
	subBucketDisplays []Model
	indent            int
	index             int

	TotalBucketsCount int
}

func New(b *gen.BucketMessage, indent, index int) Model {
	totalCount := 0
	subs := make([]Model, 0, len(b.SubBuckets))
	for _, sub := range b.SubBuckets {
		subs = append(subs, New(&sub, indent+1, index+1))
		totalCount += 1
	}

	return Model{
		bucket:            b,
		indent:            indent,
		subBucketDisplays: subs,
		TotalBucketsCount: totalCount,
		index:             index,
	}
}

func (m Model) Init() tea.Cmd {
	return nil
}

func (m Model) Update(msg tea.Msg) (Model, tea.Cmd) {
	return m, nil
}

func (m Model) View(selectedIndex int) string {
	line := strings.Repeat(" ", m.indent) + m.bucket.Name

	if m.index == selectedIndex {
		line = lipgloss.NewStyle().Reverse(true).Render(line)
	}

	bLines := make([]string, 0, 1+len(m.subBucketDisplays))
	bLines = append(bLines, line)

	for _, sub := range m.subBucketDisplays {
		bLines = append(bLines, sub.View(selectedIndex))
	}

	return strings.Join(bLines, "\n")
}

func (m Model) GetBucketInfoByIndex(index int) *gen.BucketMessage {
	if m.index == index {
		return m.bucket
	}

	for _, sub := range m.subBucketDisplays {
		if res := sub.GetBucketInfoByIndex(index); res != nil {
			return res
		}
	}
	return nil
}
