import postgres from 'postgres';

// Create Postgres connection
export const postgresImpl = (config) => {
  const { connection, ...configOptions } = config;
  const options = {
    ...configOptions,
    onnotice: config.onnotice
      ? () => config.onnotice()
      : undefined,
    onparameter: config.onparameter
      ? (key, value) => config.onparameter({ key, value })()
      : undefined
  };

  return connection
    ? postgres(connection, options)
    : postgres(options);
};

// Query operations

const query = async (sql, queryString, params) => {
  const result = await sql.unsafe(queryString, params);
  return {
    rows: result,
    count: result.count,
    command: result.command
  };
};

const querySimple = async (sql, queryString) => {
  const result = await sql.unsafe(queryString);
  return {
    rows: result,
    count: result.count,
    command: result.command
  };
};

const queryOne = async (sql, queryString, params) => {
  const result = await sql.unsafe(queryString, params);
  return result.length > 0 ? result[0] : null;
};

const queryOneSimple = async (sql, queryString) => {
  const result = await sql.unsafe(queryString);
  return result.length > 0 ? result[0] : null;
};

const unsafe = async (sql, queryString, params) => {
  const result = await sql.unsafe(queryString, params);
  if (result.length === 0) {
    throw new Error('Expected exactly one row, got zero');
  }
  return result[0];
};

const execute = async (sql, queryString, params) => {
  const result = await sql.unsafe(queryString, params);
  return result.count ?? 0;
};

const executeSimple = async (sql, queryString) => {
  const result = await sql.unsafe(queryString);
  return result.count ?? 0;
};

// Transaction operations

// For manual transaction control, we need to reserve a connection
// postgres.js requires this to avoid "UNSAFE_TRANSACTION" errors
const begin = async (sql) => {
  // Reserve a connection from the pool
  const reserved = await sql.reserve();
  
  // Begin transaction on the reserved connection
  await reserved`BEGIN`;
  
  // Return an object that tracks the reserved connection
  return {
    _reserved: reserved,
    _sql: reserved
  };
};

const commit = async (txn) => {
  if (!txn._reserved) return;

  const reserved = txn._reserved;
  txn._reserved = null;
  try {
    await reserved`COMMIT`;
  } finally {
    await reserved.release();
  }
};

const rollback = async (txn) => {
  if (!txn._reserved) return;

  const reserved = txn._reserved;
  txn._reserved = null;
  try {
    await reserved`ROLLBACK`;
  } finally {
    await reserved.release();
  }
};


const txQuery = async (txn, queryString, params) => {
  // Use the underlying SQL connection
  const sql = txn._sql || txn;
  const result = await sql.unsafe(queryString, params);
  return {
    rows: result,
    count: result.count,
    command: result.command
  };
};

const txQuerySimple = async (txn, queryString) => {
  const sql = txn._sql || txn;
  const result = await sql.unsafe(queryString);
  return {
    rows: result,
    count: result.count,
    command: result.command
  };
};

const txExecute = async (txn, queryString, params) => {
  const sql = txn._sql || txn;
  const result = await sql.unsafe(queryString, params);
  return result.count ?? 0;
};

// Connection management

const end = (sql) => sql.end();

// Listen/Notify

const listeners = new WeakMap();

const listen = async (sql, channel, handler) => {
  const subscription = await sql.listen(channel, (payload) => {
    handler({ channel, payload })();
  });
  const byChannel = listeners.get(sql) || new Map();
  const subscriptions = byChannel.get(channel) || [];
  subscriptions.push(subscription);
  byChannel.set(channel, subscriptions);
  listeners.set(sql, byChannel);
};

const unlisten = async (sql, channel) => {
  const byChannel = listeners.get(sql);
  const subscriptions = byChannel?.get(channel) || [];
  await Promise.all(subscriptions.map(({ unlisten }) => unlisten()));
  byChannel?.delete(channel);
};

const notify = (sql, channel, payload) => 
  sql.notify(channel, payload);

// Prepared statements

// Store prepared statements in a WeakMap
const preparedStatements = new WeakMap();

const prepare = async (sql, name, queryString) => {
  // Store the query string associated with this statement name
  if (!preparedStatements.has(sql)) {
    preparedStatements.set(sql, new Map());
  }
  preparedStatements.get(sql).set(name, queryString);
};

const executePrepared = async (sql, name, params) => {
  // Retrieve the query string for this prepared statement
  const stmts = preparedStatements.get(sql);
  if (!stmts || !stmts.has(name)) {
    throw new Error(`Prepared statement "${name}" not found`);
  }
  const queryString = stmts.get(name);
  
  // Execute using the stored query string
  const result = await sql.unsafe(queryString, params);
  return {
    rows: result,
    count: result.count ?? 0,
    command: result.command
  };
};

const deallocate = async (sql, name) => {
  // Remove the prepared statement from our map
  const stmts = preparedStatements.get(sql);
  if (stmts) {
    stmts.delete(name);
  }
};

// Utility functions

const ping = async (sql) => {
  try {
    await sql`SELECT 1`;
    return true;
  } catch (err) {
    return false;
  }
};

export const optionsImpl = (sql) => {
  const opts = sql.options;
  return {
    host: String(opts.host || opts.hostname || 'localhost'),
    port: Number(opts.port || 5432),
    database: String(opts.database || opts.db || '')
  };
};

// Every asynchronous operation answers through exactly one of two callbacks, the error one or
// the result one, so the same PureScript drives it here and on Go.
const answering = (operation) => (...args) => {
  const failed = args[args.length - 2];
  const succeeded = args[args.length - 1];
  new Promise((resolve) => resolve(operation(...args.slice(0, -2))))
    .then((value) => succeeded(value), (error) => failed(error));
};

export const queryImpl = answering(query);
export const querySimpleImpl = answering(querySimple);
export const queryOneImpl = answering(queryOne);
export const queryOneSimpleImpl = answering(queryOneSimple);
export const unsafeImpl = answering(unsafe);
export const executeImpl = answering(execute);
export const executeSimpleImpl = answering(executeSimple);
export const beginImpl = answering(begin);
export const commitImpl = answering(commit);
export const rollbackImpl = answering(rollback);
export const txQueryImpl = answering(txQuery);
export const txQuerySimpleImpl = answering(txQuerySimple);
export const txExecuteImpl = answering(txExecute);
export const endImpl = answering(end);
export const listenImpl = answering(listen);
export const unlistenImpl = answering(unlisten);
export const notifyImpl = answering(notify);
export const prepareImpl = answering(prepare);
export const executePreparedImpl = answering(executePrepared);
export const deallocateImpl = answering(deallocate);
export const pingImpl = answering(ping);

// Dates and timestamps

export const instantMillisImpl = (value) =>
  value instanceof Date && !isNaN(value.getTime()) ? value.getTime() : null;

export const pgTimestampImpl = (millis) => new Date(millis);

// The blocking operations are for Go, where yoga-postgres-io runs them on goroutines. Nothing
// blocks in JavaScript.

const goOnly = (name) => () => {
  throw new Error(`Yoga.Postgres.${name} blocks, so it only runs on Go. On JavaScript use the Aff API.`);
};

export const queryBlockingImpl = goOnly("queryBlockingImpl");
export const txQueryBlockingImpl = goOnly("txQueryBlockingImpl");
export const beginBlockingImpl = goOnly("beginBlockingImpl");
export const commitBlockingImpl = goOnly("commitBlockingImpl");
export const rollbackBlockingImpl = goOnly("rollbackBlockingImpl");
export const endBlockingImpl = goOnly("endBlockingImpl");
export const listenBlockingImpl = goOnly("listenBlockingImpl");
export const unlistenBlockingImpl = goOnly("unlistenBlockingImpl");
export const notifyBlockingImpl = goOnly("notifyBlockingImpl");
export const prepareBlockingImpl = goOnly("prepareBlockingImpl");
export const executePreparedBlockingImpl = goOnly("executePreparedBlockingImpl");
export const deallocateBlockingImpl = goOnly("deallocateBlockingImpl");
export const pingBlockingImpl = goOnly("pingBlockingImpl");

export const unsafePGValue = (value) => value;

const transactionConnections = new WeakSet();

export const txToConnection = (transaction) => {
  const connection = transaction._sql ?? transaction;
  transactionConnections.add(connection);
  return connection;
};

export const isTransactionConnection = (connection) =>
  transactionConnections.has(connection);
