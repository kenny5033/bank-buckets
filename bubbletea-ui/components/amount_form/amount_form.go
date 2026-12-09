package amount_form

import (
	tea "charm.land/bubbletea/v2"
	"charm.land/huh/v2"
)

type Model struct {
	rawData  *rawFormData
	onSubmit func(FormData) tea.Cmd

	*huh.Form
}

type FormData struct {
	amount int
}

type rawFormData struct {
	amount string
}

func New(onSubmit func(FormData) tea.Cmd) Model {
	rawData := rawFormData{}

	return Model{
		rawData:  &rawData,
		onSubmit: onSubmit,
		Form: huh.NewForm(
			huh.NewGroup(
				huh.NewInput().Title("How much?").Value(&rawData.amount),
			),
		),
	}
}

func (m Model) Init() tea.Cmd {
	return m.Form.Init()
}

func (m Model) Update(msg tea.Msg) (Model, tea.Cmd) {
	f, cmd := m.Form.Update(msg)
	if f, ok := f.(*huh.Form); ok {
		m.Form = f
	}

	return m, cmd
}

func (m Model) View() string {
	return m.Form.View()
}

func (m *Model) Reset() {
	newForm := New(m.onSubmit)
	*m = newForm
}
