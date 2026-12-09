package common

import (
	"cmp"
	"slices"

	"bankbuckets/bubbletea-ui/gen"

	"charm.land/lipgloss/v2"
)

type BucketArrayElement struct {
	gen.BucketMessage
	Depth int
}

func BucketTreeToArray(root gen.BucketMessage) []BucketArrayElement {
	type nodeBag struct {
		bucket gen.BucketMessage
		depth  int
	}
	toProcess := []nodeBag{{bucket: root, depth: 0}}

	bucketArray := make([]BucketArrayElement, 0)
	for len(toProcess) > 0 {
		n := len(toProcess) - 1
		node := toProcess[n]
		toProcess = toProcess[:n]

		sortedSubs := node.bucket.SubBuckets
		slices.SortFunc(sortedSubs, func(a, b gen.BucketMessage) int {
			return cmp.Compare(a.Name, b.Name)
		})

		for _, s := range sortedSubs {
			toProcess = append(toProcess, nodeBag{bucket: s, depth: node.depth + 1})
		}

		bucketArray = append(
			bucketArray,
			BucketArrayElement{BucketMessage: node.bucket, Depth: node.depth},
		)
	}

	return bucketArray
}

func NewCenteredCompositor(base, upper string) *lipgloss.Compositor {
	return lipgloss.NewCompositor(
		lipgloss.NewLayer(base),
		lipgloss.NewLayer(upper).
			X(lipgloss.Width(base)/2-lipgloss.Width(upper)/2).
			Y(lipgloss.Height(base)/2-lipgloss.Height(upper)/2).
			Z(1),
	)
}
