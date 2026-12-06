package bucket_info

import (
	"fmt"

	"bankbuckets/bubbletea-ui/gen"

	tea "charm.land/bubbletea/v2"
)

type Model struct {
	bucket *gen.BucketMessage
}

func New() Model {
	return Model{}
}

func (m Model) Init() tea.Cmd {
	return nil
}

func (m Model) Update(msg tea.Msg, bucket *gen.BucketMessage) (Model, tea.Cmd) {
	m.bucket = bucket
	return m, nil
}

func (m Model) View() string {
	if m.bucket == nil {
		return ""
	}

	return fmt.Sprintf(
		"%s\nPortion: %.2f%% (%.2f)\nAmount: $%.2f (%.2f)",
		m.bucket.Name,
		m.bucket.Portion, m.bucket.ParentalPortion,
		m.bucket.Amount, m.bucket.ParentalAmount)
}
