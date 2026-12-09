package portfolio_display

import (
	"bankbuckets/bubbletea-ui/common"
	"bankbuckets/bubbletea-ui/components/bucket_display"
	"bankbuckets/bubbletea-ui/components/bucket_info"
	"bankbuckets/bubbletea-ui/gen"

	tea "charm.land/bubbletea/v2"
	"charm.land/lipgloss/v2"
)

type Model struct {
	width           int
	height          int
	pID             int
	rootBucket      *gen.BucketMessage
	rootBucketArray []common.BucketArrayElement

	rootBucketDisplay  bucket_display.Model
	selectedBucketInfo bucket_info.Model
}

func New(pID int, rootBucket *gen.BucketMessage) Model {
	return Model{
		pID:                pID,
		rootBucket:         rootBucket,
		rootBucketArray:    common.BucketTreeToArray(*rootBucket),
		rootBucketDisplay:  bucket_display.New(rootBucket),
		selectedBucketInfo: bucket_info.New(),
	}
}

func (m Model) Init() tea.Cmd {
	return tea.Batch(
		m.rootBucketDisplay.Init(),
		m.selectedBucketInfo.Init(),
	)
}

func (m Model) Update(msg tea.Msg) (Model, tea.Cmd) {
	var cmds []tea.Cmd
	var cmd tea.Cmd
	m.rootBucketDisplay, cmd = m.rootBucketDisplay.Update(msg)
	cmds = append(cmds, cmd)
	m.selectedBucketInfo, cmd = m.selectedBucketInfo.Update(msg)
	cmds = append(cmds, cmd)

	m.selectedBucketInfo.UpdateBucket(
		&m.rootBucketArray[m.rootBucketDisplay.SelectedIndex()].BucketMessage,
	)

	return m, tea.Batch(cmds...)
}

func (m Model) View() string {
	mainWidth := 3 * (m.width / 4)
	mainView := lipgloss.
		NewStyle().Width(mainWidth).
		Border(lipgloss.NormalBorder()).
		Render(m.rootBucketDisplay.View())

	sideWidth := m.width - mainWidth
	sideView := lipgloss.
		NewStyle().Width(sideWidth).
		Border(lipgloss.NormalBorder()).
		Render(m.selectedBucketInfo.View())

	return lipgloss.
		JoinHorizontal(lipgloss.Top, mainView, sideView)
}

func (m *Model) SetWidth(width int) {
	m.width = width
}

func (m *Model) SetHeight(height int) {
	m.height = height
}
