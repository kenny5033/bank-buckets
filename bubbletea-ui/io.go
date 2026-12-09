package main

import (
	"context"
	"errors"
	"fmt"

	"bankbuckets/bubbletea-ui/gen"

	tea "charm.land/bubbletea/v2"
	"github.com/ybbus/jsonrpc/v3"
)

type IOResult struct {
	status ioResultStatus
	err    error
	res    any
}

type ioResultStatus int

const (
	Done ioResultStatus = iota
	Loading
	InternalErrored
	ExternalErrored
)

func AddBucketCmd(client jsonrpc.RPCClient, ctx context.Context, req *gen.AddBucketRequest) tea.Cmd {
	return func() tea.Msg {
		var res IOResult
		var resp gen.AddBucketResponse
		if err := client.CallFor(ctx, &resp, "addBucket", req); err != nil {
			res.err = fmt.Errorf("RPC error: %v", err)
		}
		if resp.Tag == gen.AddBucketFailure {
			res.err = errors.New(*resp.Contents)
		}

		return res
	}
}
