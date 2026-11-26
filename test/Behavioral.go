package ffi

import (
	"context"

	"github.com/jackc/pgx/v5"
)

// PoisonRollbackImpl closes the connection under the transaction, so its rollback fails.
func PoisonRollbackImpl[T any](transaction T) {
	any(transaction).(interface{ Conn() *pgx.Conn }).Conn().Close(context.Background())
}
