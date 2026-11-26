package ffi

import (
	"context"
	"errors"
	"fmt"
	"reflect"
	"strconv"
	"strings"
	"sync"
	"time"

	"github.com/i-am-the-slime/iris-go/eventloop"
	"github.com/i-am-the-slime/iris-go/exception"
	"github.com/i-am-the-slime/iris-go/foreignvalue"
	"github.com/i-am-the-slime/iris-go/object"
	"github.com/jackc/pgx/v5"
	"github.com/jackc/pgx/v5/pgconn"
	"github.com/jackc/pgx/v5/pgtype"
	"github.com/jackc/pgx/v5/pgxpool"
)

// Connection is a pgxpool.Pool, or the transaction yoga-postgres-om hands its code as one.
type Connection = *connection

// Transaction is a pgx.Tx on a connection of its own, until it commits or rolls back.
type Transaction = *transaction

// PGValue is a parameter as PureScript made it: a string, an int, a float64, a bool, a slice of
// those, a time.Time, a Foreign object or nothing.
type PGValue = any

type QueryResult struct {
	Rows    []any
	Count   int
	Command string
}

type Notification struct {
	Channel string
	Payload string
}

type ConnectionOptions struct {
	Host     string
	Port     int
	Database string
}

type connection struct {
	pool      *pgxpool.Pool
	inside    *transaction
	options   ConnectionOptions
	prepared  sync.Map
	listening sync.Map
}

type transaction struct {
	tx       pgx.Tx
	finished bool
	lock     sync.Mutex
}

type subscription struct {
	conn *pgxpool.Conn
	stop context.CancelFunc
	done chan struct{}
}

var background = context.Background()

// A connection

func PostgresImpl(config any) Connection {
	settings := readConfig(config)
	poolConfig, err := pgxpool.ParseConfig(settings.connectionString())
	if err != nil {
		panic(exception.NewError(err.Error()))
	}
	poolConfig.MaxConns = int32(settings.max)
	if settings.idleTimeout > 0 {
		poolConfig.MaxConnIdleTime = settings.idleTimeout
	}
	if settings.connectTimeout > 0 {
		poolConfig.ConnConfig.ConnectTimeout = settings.connectTimeout
	}
	if settings.onNotice != nil {
		onNotice := settings.onNotice
		poolConfig.ConnConfig.OnNotice = func(*pgconn.PgConn, *pgconn.Notice) { eventloop.Turn(onNotice) }
	}
	if settings.onParameter != nil {
		watchParameters(poolConfig, settings.onParameter)
	}
	pool, err := pgxpool.NewWithConfig(background, poolConfig)
	if err != nil {
		panic(exception.NewError(err.Error()))
	}
	return &connection{
		pool: pool,
		options: ConnectionOptions{
			Host:     poolConfig.ConnConfig.Host,
			Port:     int(poolConfig.ConnConfig.Port),
			Database: poolConfig.ConnConfig.Database,
		},
	}
}

type settings struct {
	connection     string
	host           string
	port           int
	database       string
	username       string
	password       string
	ssl            bool
	max            int
	idleTimeout    time.Duration
	connectTimeout time.Duration
	onNotice       func()
	onParameter    func(any)
}

// readConfig reads the options record. PureScript passes it as a struct of whichever fields
// the caller set, so they are looked up by name. Timeouts count seconds, as postgres.js does.
func readConfig(config any) settings {
	record := reflect.Indirect(reflect.ValueOf(config))
	field := func(name string) (reflect.Value, bool) {
		if record.Kind() != reflect.Struct {
			return reflect.Value{}, false
		}
		value := record.FieldByName(name)
		return value, value.IsValid()
	}
	text := func(name, fallback string) string {
		if value, ok := field(name); ok {
			return value.String()
		}
		return fallback
	}
	number := func(name string, fallback int) int {
		if value, ok := field(name); ok {
			return int(value.Int())
		}
		return fallback
	}
	seconds := func(name string) time.Duration {
		if value, ok := field(name); ok {
			return time.Duration(value.Float() * float64(time.Second))
		}
		return 0
	}
	result := settings{
		connection:     text("Connection", ""),
		host:           text("Host", "localhost"),
		port:           number("Port", 5432),
		database:       text("Database", ""),
		username:       text("Username", "postgres"),
		password:       text("Password", ""),
		max:            number("Max", 10),
		idleTimeout:    seconds("Idle_timeout"),
		connectTimeout: seconds("Connect_timeout"),
	}
	if value, ok := field("Ssl"); ok {
		result.ssl = value.Bool()
	}
	if value, ok := field("Onnotice"); ok && !value.IsNil() {
		result.onNotice = value.Interface().(func())
	}
	if value, ok := field("Onparameter"); ok && !value.IsNil() {
		result.onParameter = value.Interface().(func(any))
	}
	return result
}

func (s settings) connectionString() string {
	if s.connection != "" {
		return s.connection
	}
	sslMode := "disable"
	if s.ssl {
		sslMode = "require"
	}
	return fmt.Sprintf("host=%s port=%d dbname=%s user=%s password=%s sslmode=%s",
		quoteSetting(s.host), s.port, quoteSetting(s.database), quoteSetting(s.username), quoteSetting(s.password), sslMode)
}

func quoteSetting(value string) string {
	return "'" + strings.NewReplacer(`\`, `\\`, `'`, `\'`).Replace(value) + "'"
}

// The server reports these run-time parameters, at the start and whenever they change.
var reportedParameters = []string{
	"application_name", "client_encoding", "DateStyle", "default_transaction_read_only",
	"in_hot_standby", "integer_datetimes", "IntervalStyle", "is_superuser", "scram_iterations",
	"search_path", "server_encoding", "server_version", "session_authorization",
	"standard_conforming_strings", "TimeZone",
}

// watchParameters calls onParameter with { key, value } for every parameter a new connection
// starts with, and for every one a statement changed, as postgres.js does for each
// ParameterStatus message.
func watchParameters(poolConfig *pgxpool.Config, onParameter func(any)) {
	var seen sync.Map
	report := func(conn *pgconn.PgConn) {
		for _, key := range reportedParameters {
			value := conn.ParameterStatus(key)
			previous, known := seen.Load(conn)
			snapshot, _ := previous.(map[string]string)
			if !known {
				snapshot = map[string]string{}
				seen.Store(conn, snapshot)
			}
			if value == "" || snapshot[key] == value {
				continue
			}
			snapshot[key] = value
			parameter := object.FromEntries([]string{"key", "value"}, []any{key, value})
			eventloop.Turn(func() { onParameter(parameter) })
		}
	}
	poolConfig.AfterConnect = func(_ context.Context, conn *pgx.Conn) error {
		report(conn.PgConn())
		return nil
	}
	poolConfig.AfterRelease = func(conn *pgx.Conn) bool {
		report(conn.PgConn())
		return true
	}
}

func OptionsImpl(conn Connection) ConnectionOptions { return conn.options }

// Running statements

// querier is what both a pool and a transaction run statements on.
type querier interface {
	Query(ctx context.Context, sql string, args ...any) (pgx.Rows, error)
}

func (conn Connection) querier() querier {
	if conn.inside != nil {
		return conn.inside.tx
	}
	return conn.pool
}

// run runs a statement and reads its rows the way postgres.js does: every column arrives as
// text and is parsed by its type, so a row looks the same on Go as on JavaScript. Without
// parameters it goes over the simple protocol, as in postgres.js, so it can be a script of
// several statements; the last one's rows are the result.
func run(on querier, sql string, params []any) QueryResult {
	if len(params) == 0 {
		return runScript(on, sql)
	}
	args := make([]any, 0, len(params)+1)
	args = append(args, pgx.QueryResultFormats{pgx.TextFormatCode})
	for _, value := range params {
		args = append(args, parameter(value))
	}
	rows, err := on.Query(background, sql, args...)
	if err != nil {
		panic(postgresError(err))
	}
	defer rows.Close()
	fields := rows.FieldDescriptions()
	read := rowReader(rows.Conn().TypeMap(), fields)
	result := []any{}
	for rows.Next() {
		result = append(result, read(rows.RawValues()))
	}
	if err := rows.Err(); err != nil {
		panic(postgresError(err))
	}
	return queryResult(result, rows.CommandTag())
}

func runScript(on querier, sql string) QueryResult {
	switch source := on.(type) {
	case *pgxpool.Pool:
		conn, err := source.Acquire(background)
		if err != nil {
			panic(postgresError(err))
		}
		defer conn.Release()
		return script(conn.Conn(), sql)
	case pgx.Tx:
		return script(source.Conn(), sql)
	}
	panic(exception.NewError("no connection to run the statement on"))
}

func script(conn *pgx.Conn, sql string) QueryResult {
	results, err := conn.PgConn().Exec(background, sql).ReadAll()
	if err != nil {
		panic(postgresError(err))
	}
	if len(results) == 0 {
		return QueryResult{Rows: []any{}}
	}
	last := results[len(results)-1]
	read := rowReader(conn.TypeMap(), last.FieldDescriptions)
	rows := make([]any, len(last.Rows))
	for i, raw := range last.Rows {
		rows[i] = read(raw)
	}
	return queryResult(rows, last.CommandTag)
}

// rowReader makes a row's columns a Foreign object of its column names.
func rowReader(types *pgtype.Map, fields []pgconn.FieldDescription) func([][]byte) any {
	names := make([]string, len(fields))
	for i, field := range fields {
		names[i] = field.Name
	}
	return func(raw [][]byte) any {
		values := make([]any, len(raw))
		for i, text := range raw {
			values[i] = columnValue(types, fields[i].DataTypeOID, text)
		}
		return object.FromEntries(names, values)
	}
}

func queryResult(rows []any, tag pgconn.CommandTag) QueryResult {
	count := int(tag.RowsAffected())
	if tag.Select() {
		count = len(rows)
	}
	return QueryResult{Rows: rows, Count: count, Command: commandOf(tag)}
}

func commandOf(tag pgconn.CommandTag) string {
	command, _, _ := strings.Cut(tag.String(), " ")
	return command
}

func postgresError(err error) exception.Error {
	var pgError *pgconn.PgError
	if errors.As(err, &pgError) {
		return exception.ErrorWithName(pgError.Message, "PostgresError")
	}
	return exception.NewError(err.Error())
}

func first(result QueryResult) *any {
	if len(result.Rows) == 0 {
		return nil
	}
	return &result.Rows[0]
}

func exactlyOne(result QueryResult) any {
	if len(result.Rows) == 0 {
		panic(exception.NewError("Expected exactly one row, got zero"))
	}
	return result.Rows[0]
}

// Parameters

// parameter turns a PureScript value into one pgx sends. Postgres works out each parameter's
// type from the statement, and pgx writes strings, numbers and booleans as that type. A
// Foreign object or array, a JSON value, goes as its JSON text.
func parameter(value any) any {
	switch v := value.(type) {
	case nil, string, int, float64, bool, time.Time:
		return v
	case *any:
		if v == nil {
			return nil
		}
		return parameter(*v)
	case []any:
		elements := make([]any, len(v))
		for i, element := range v {
			elements[i] = parameter(element)
		}
		return elements
	case []string, []int, []float64, []bool:
		return v
	case foreignObject:
		return foreignvalue.UnsafeStringify(v)
	}
	return value
}

// foreignObject is a Foreign object: a table of its keys and values.
type foreignObject = *struct {
	Index map[string]int
	Ints  int
	Keys  []string
	Vals  []any
}

// Columns

// columnValue parses a column's text as postgres.js does: integers and floats become numbers,
// booleans booleans, json and jsonb their JSON, dates and timestamps a time.Time, arrays arrays
// of their elements, and everything else, bigint and numeric too, stays a string.
func columnValue(types *pgtype.Map, oid uint32, text []byte) any {
	if text == nil {
		return nil
	}
	switch oid {
	case pgtype.BoolOID:
		return string(text) == "t"
	case pgtype.Int2OID, pgtype.Int4OID, pgtype.OIDOID:
		number, _ := strconv.Atoi(string(text))
		return number
	case pgtype.Float4OID, pgtype.Float8OID:
		return parseFloat(string(text))
	case pgtype.JSONOID, pgtype.JSONBOID:
		return foreignvalue.ParseJSON(string(text))
	case pgtype.DateOID, pgtype.TimestampOID, pgtype.TimestamptzOID:
		return parseTimestamp(string(text))
	case pgtype.ByteaOID:
		return parseBytea(string(text))
	}
	if element, ok := elementOID(types, oid); ok {
		return arrayValue(types, element, string(text))
	}
	return string(text)
}

func parseFloat(text string) float64 {
	number, err := strconv.ParseFloat(text, 64)
	if err != nil && !errors.Is(err, strconv.ErrRange) {
		return 0
	}
	return number
}

var timestampLayouts = []string{
	"2006-01-02 15:04:05.999999999Z07:00:00",
	"2006-01-02 15:04:05.999999999Z07:00",
	"2006-01-02 15:04:05.999999999Z07",
	"2006-01-02 15:04:05.999999999",
	"2006-01-02",
}

func parseTimestamp(text string) any {
	for _, layout := range timestampLayouts {
		if moment, err := time.Parse(layout, text); err == nil {
			return moment
		}
	}
	return text
}

func parseBytea(text string) any {
	hex, ok := strings.CutPrefix(text, `\x`)
	if !ok {
		return text
	}
	bytes := make([]byte, len(hex)/2)
	for i := range bytes {
		value, err := strconv.ParseUint(hex[2*i:2*i+2], 16, 8)
		if err != nil {
			return text
		}
		bytes[i] = byte(value)
	}
	return bytes
}

func elementOID(types *pgtype.Map, oid uint32) (uint32, bool) {
	known, ok := types.TypeForOID(oid)
	if !ok {
		return 0, false
	}
	array, ok := known.Codec.(*pgtype.ArrayCodec)
	if !ok {
		return 0, false
	}
	return array.ElementType.OID, true
}

// arrayValue parses an array literal such as {1,2,NULL} or {"a b",c}, nested ones too.
func arrayValue(types *pgtype.Map, element uint32, text string) any {
	if strings.HasPrefix(text, "[") {
		if _, rest, found := strings.Cut(text, "="); found {
			text = rest
		}
	}
	values, _ := arrayElements(types, element, text, 0)
	return values
}

func arrayElements(types *pgtype.Map, element uint32, text string, at int) ([]any, int) {
	values := []any{}
	at++ // the opening brace
	for at < len(text) {
		switch text[at] {
		case '}':
			return values, at + 1
		case ',':
			at++
		case '{':
			nested, next := arrayElements(types, element, text, at)
			values = append(values, nested)
			at = next
		case '"':
			var item strings.Builder
			at++
			for at < len(text) && text[at] != '"' {
				if text[at] == '\\' {
					at++
				}
				item.WriteByte(text[at])
				at++
			}
			at++
			values = append(values, columnValue(types, element, []byte(item.String())))
		default:
			end := at
			for end < len(text) && text[end] != ',' && text[end] != '}' {
				end++
			}
			item := text[at:end]
			if item == "NULL" {
				values = append(values, nil)
			} else {
				values = append(values, columnValue(types, element, []byte(item)))
			}
			at = end
		}
	}
	return values, at
}

// Dates and timestamps

func InstantMillisImpl(value any) *float64 {
	moment, ok := value.(time.Time)
	if !ok {
		return nil
	}
	millis := float64(moment.UnixMilli())
	return &millis
}

func PgTimestampImpl(millis float64) any {
	return time.UnixMilli(int64(millis)).UTC()
}

// Transactions

func (t Transaction) finish(end func(pgx.Tx) error) {
	t.lock.Lock()
	defer t.lock.Unlock()
	if t.finished {
		return
	}
	t.finished = true
	if err := end(t.tx); err != nil {
		panic(postgresError(err))
	}
}

// Conn is the connection the transaction runs on.
func (t Transaction) Conn() *pgx.Conn { return t.tx.Conn() }

func begin(conn Connection) Transaction {
	var tx pgx.Tx
	var err error
	if conn.inside != nil {
		tx, err = conn.inside.tx.Begin(background)
	} else {
		tx, err = conn.pool.Begin(background)
	}
	if err != nil {
		panic(postgresError(err))
	}
	return &transaction{tx: tx}
}

func commit(t Transaction) {
	t.finish(func(tx pgx.Tx) error { return tx.Commit(background) })
}

func rollback(t Transaction) {
	t.finish(func(tx pgx.Tx) error { return tx.Rollback(background) })
}

func end(conn Connection) {
	if conn.inside == nil {
		conn.pool.Close()
	}
}

// LISTEN and NOTIFY

// listen keeps a connection of the pool for the channel and calls the handler with every
// notification on it, on a goroutine of its own.
func listen(conn Connection, channel string, handle func(Notification)) {
	if conn.pool == nil {
		panic(exception.NewError("LISTEN needs a pool, not a transaction"))
	}
	listener, err := conn.pool.Acquire(background)
	if err != nil {
		panic(postgresError(err))
	}
	if _, err := listener.Exec(background, "LISTEN "+pgx.Identifier{channel}.Sanitize()); err != nil {
		listener.Release()
		panic(postgresError(err))
	}
	waiting, stop := context.WithCancel(background)
	done := make(chan struct{})
	go func() {
		defer close(done)
		for {
			notification, err := listener.Conn().WaitForNotification(waiting)
			if err != nil {
				return
			}
			handle(Notification{Channel: notification.Channel, Payload: notification.Payload})
		}
	}()
	subscriptions, _ := conn.listening.LoadOrStore(channel, &[]*subscription{})
	list := subscriptions.(*[]*subscription)
	*list = append(*list, &subscription{conn: listener, stop: stop, done: done})
}

func unlisten(conn Connection, channel string) {
	subscriptions, found := conn.listening.LoadAndDelete(channel)
	if !found {
		return
	}
	for _, each := range *subscriptions.(*[]*subscription) {
		each.stop()
		<-each.done
		_, err := each.conn.Exec(background, "UNLISTEN "+pgx.Identifier{channel}.Sanitize())
		if err != nil {
			each.conn.Hijack().Close(background)
			continue
		}
		each.conn.Release()
	}
}

func notify(conn Connection, channel string, payload string) {
	run(conn.querier(), "SELECT pg_notify($1, $2)", []any{channel, payload})
}

// Prepared statements live in the connection, by name, as in postgres.js.

func prepare(conn Connection, name string, sql string) { conn.prepared.Store(name, sql) }

func executePrepared(conn Connection, name string, params []any) QueryResult {
	sql, found := conn.prepared.Load(name)
	if !found {
		panic(exception.NewError(`Prepared statement "` + name + `" not found`))
	}
	return run(conn.querier(), sql.(string), params)
}

func deallocate(conn Connection, name string) { conn.prepared.Delete(name) }

func ping(conn Connection) (healthy bool) {
	defer func() {
		if recover() != nil {
			healthy = false
		}
	}()
	run(conn.querier(), "SELECT 1", nil)
	return true
}

// For Aff: each operation runs on a goroutine of its own and answers through one of its
// callbacks. Until it has, the program keeps running.

func inBackground[A any](work func() A, failed func(exception.Error), succeeded func(A)) {
	retire := eventloop.Hold()
	go func() {
		defer retire()
		value, failure, didFail := attempt(work)
		if didFail {
			failed(failure)
			return
		}
		succeeded(value)
	}()
}

func inBackgroundUnit(work func(), failed func(exception.Error), succeeded func(struct{})) {
	inBackground(func() struct{} { work(); return struct{}{} }, failed, succeeded)
}

func attempt[A any](work func() A) (value A, failure exception.Error, failed bool) {
	defer func() {
		if recovered := recover(); recovered != nil {
			failed = true
			if thrown, ok := exception.AsError(recovered); ok {
				failure = thrown
			} else {
				failure = exception.NewError(fmt.Sprint(recovered))
			}
		}
	}()
	return work(), exception.Error{}, false
}

func QueryImpl(conn Connection, sql string, params []any, failed func(exception.Error), succeeded func(QueryResult)) {
	inBackground(func() QueryResult { return run(conn.querier(), sql, params) }, failed, succeeded)
}

func QuerySimpleImpl(conn Connection, sql string, failed func(exception.Error), succeeded func(QueryResult)) {
	inBackground(func() QueryResult { return run(conn.querier(), sql, nil) }, failed, succeeded)
}

func QueryOneImpl(conn Connection, sql string, params []any, failed func(exception.Error), succeeded func(*any)) {
	inBackground(func() *any { return first(run(conn.querier(), sql, params)) }, failed, succeeded)
}

func QueryOneSimpleImpl(conn Connection, sql string, failed func(exception.Error), succeeded func(*any)) {
	inBackground(func() *any { return first(run(conn.querier(), sql, nil)) }, failed, succeeded)
}

func UnsafeImpl(conn Connection, sql string, params []any, failed func(exception.Error), succeeded func(any)) {
	inBackground(func() any { return exactlyOne(run(conn.querier(), sql, params)) }, failed, succeeded)
}

func ExecuteImpl(conn Connection, sql string, params []any, failed func(exception.Error), succeeded func(int)) {
	inBackground(func() int { return run(conn.querier(), sql, params).Count }, failed, succeeded)
}

func ExecuteSimpleImpl(conn Connection, sql string, failed func(exception.Error), succeeded func(int)) {
	inBackground(func() int { return run(conn.querier(), sql, nil).Count }, failed, succeeded)
}

func BeginImpl(conn Connection, failed func(exception.Error), succeeded func(Transaction)) {
	inBackground(func() Transaction { return begin(conn) }, failed, succeeded)
}

func CommitImpl(t Transaction, failed func(exception.Error), succeeded func(struct{})) {
	inBackgroundUnit(func() { commit(t) }, failed, succeeded)
}

func RollbackImpl(t Transaction, failed func(exception.Error), succeeded func(struct{})) {
	inBackgroundUnit(func() { rollback(t) }, failed, succeeded)
}

func TxQueryImpl(t Transaction, sql string, params []any, failed func(exception.Error), succeeded func(QueryResult)) {
	inBackground(func() QueryResult { return run(t.tx, sql, params) }, failed, succeeded)
}

func TxQuerySimpleImpl(t Transaction, sql string, failed func(exception.Error), succeeded func(QueryResult)) {
	inBackground(func() QueryResult { return run(t.tx, sql, nil) }, failed, succeeded)
}

func TxExecuteImpl(t Transaction, sql string, params []any, failed func(exception.Error), succeeded func(int)) {
	inBackground(func() int { return run(t.tx, sql, params).Count }, failed, succeeded)
}

func EndImpl(conn Connection, failed func(exception.Error), succeeded func(struct{})) {
	inBackgroundUnit(func() { end(conn) }, failed, succeeded)
}

// ListenImpl's handler is an Effect, so each notification waits for the event loop.
func ListenImpl(conn Connection, channel string, handler func(Notification), failed func(exception.Error), succeeded func(struct{})) {
	onLoop := func(notification Notification) { eventloop.Turn(func() { handler(notification) }) }
	inBackgroundUnit(func() { listen(conn, channel, onLoop) }, failed, succeeded)
}

func UnlistenImpl(conn Connection, channel string, failed func(exception.Error), succeeded func(struct{})) {
	inBackgroundUnit(func() { unlisten(conn, channel) }, failed, succeeded)
}

func NotifyImpl(conn Connection, channel string, payload string, failed func(exception.Error), succeeded func(struct{})) {
	inBackgroundUnit(func() { notify(conn, channel, payload) }, failed, succeeded)
}

func PrepareImpl(conn Connection, name string, sql string, failed func(exception.Error), succeeded func(struct{})) {
	inBackgroundUnit(func() { prepare(conn, name, sql) }, failed, succeeded)
}

func ExecutePreparedImpl(conn Connection, name string, params []any, failed func(exception.Error), succeeded func(QueryResult)) {
	inBackground(func() QueryResult { return executePrepared(conn, name, params) }, failed, succeeded)
}

func DeallocateImpl(conn Connection, name string, failed func(exception.Error), succeeded func(struct{})) {
	inBackgroundUnit(func() { deallocate(conn, name) }, failed, succeeded)
}

func PingImpl(conn Connection, failed func(exception.Error), succeeded func(bool)) {
	inBackground(func() bool { return ping(conn) }, failed, succeeded)
}

// For IO: the same operations, blocking the goroutine that runs them.

func QueryBlockingImpl(conn Connection, sql string, params []any) QueryResult {
	return run(conn.querier(), sql, params)
}

func TxQueryBlockingImpl(t Transaction, sql string, params []any) QueryResult {
	return run(t.tx, sql, params)
}

func BeginBlockingImpl(conn Connection) Transaction { return begin(conn) }

func CommitBlockingImpl(t Transaction) { commit(t) }

func RollbackBlockingImpl(t Transaction) { rollback(t) }

func EndBlockingImpl(conn Connection) { end(conn) }

// ListenBlockingImpl's handler is an IO action: it runs on the listening goroutine.
func ListenBlockingImpl(conn Connection, channel string, handler func(Notification)) {
	listen(conn, channel, handler)
}

func UnlistenBlockingImpl(conn Connection, channel string) { unlisten(conn, channel) }

func NotifyBlockingImpl(conn Connection, channel string, payload string) {
	notify(conn, channel, payload)
}

func PrepareBlockingImpl(conn Connection, name string, sql string) { prepare(conn, name, sql) }

func ExecutePreparedBlockingImpl(conn Connection, name string, params []any) QueryResult {
	return executePrepared(conn, name, params)
}

func DeallocateBlockingImpl(conn Connection, name string) { deallocate(conn, name) }

func PingBlockingImpl(conn Connection) bool { return ping(conn) }

func UnsafePGValue[A any](value A) any { return value }

func TxToConnection(t Transaction) Connection { return &connection{inside: t} }

func IsTransactionConnection(conn Connection) bool { return conn.inside != nil }
