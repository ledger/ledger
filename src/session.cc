/*
 * Copyright (c) 2003-2025, John Wiegley.  All rights reserved.
 *
 * Redistribution and use in source and binary forms, with or without
 * modification, are permitted provided that the following conditions are
 * met:
 *
 * - Redistributions of source code must retain the above copyright
 *   notice, this list of conditions and the following disclaimer.
 *
 * - Redistributions in binary form must reproduce the above copyright
 *   notice, this list of conditions and the following disclaimer in the
 *   documentation and/or other materials provided with the distribution.
 *
 * - Neither the name of New Artisans LLC nor the names of its
 *   contributors may be used to endorse or promote products derived from
 *   this software without specific prior written permission.
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
 * "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
 * LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
 * A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
 * OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
 * SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT
 * LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
 * DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
 * THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
 * (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
 * OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 */

/**
 * @file   session.cc
 * @author John Wiegley
 *
 * @ingroup report
 *
 * @brief Session management: journal loading, commodity initialization,
 *        and session-level function/option lookup.
 *
 * The session is Ledger's "document model."  It owns the journal and is
 * responsible for reading all data files, the price database, and stdin
 * when "-" is given as a file.  The reading order matters because the
 * price database is loaded first (so that commodity prices are available
 * during journal parsing), and session-level options like --strict and
 * --pedantic must be applied to the journal before the first line is
 * read.
 */

#include <system.hh>

#include "session.h"
#include "xact.h"
#include "account.h"
#include "journal.h"

namespace ledger {

/*--- Session Context (Global State) ---*/

/**
 * @brief Initialize or shut down global subsystems tied to the session.
 *
 * When @p session is non-null, this initializes the time, amount, and
 * value subsystems and registers the built-in time unit conversions
 * (minutes to seconds, hours to minutes).  When null, it shuts them
 * down in reverse order.
 *
 * This function exists because several subsystems use file-scope static
 * variables, which every session in the process shares.
 */
void set_session_context(session_t* session) {
  if (session) {
    times_initialize();
    amount_t::initialize();

    amount_t::parse_conversion("1.0m", "60s");
    amount_t::parse_conversion("1.00h", "60m");

    value_t::initialize();
  } else {
    value_t::shutdown();
    amount_t::shutdown();
    times_shutdown();
  }
}

/*--- Construction ---*/

session_t::session_t()
    : flush_on_next_data_file(false), use_default_price_db(true), journal(new journal_t) {
  // Push an initial (empty) parsing context so that the stack is never
  // empty during the session's lifetime.
  parsing_context.push();

  TRACE_CTOR(session_t, "");
}

/*--- Journal Reading ---*/

/**
 * @brief Core data-loading method that reads the price database and all
 *        journal files.
 *
 * The loading sequence is:
 *   1. Determine the data files (from --file or the default ~/.ledger).
 *   2. Apply the session's journal options (configure_journal).
 *   3. Read the price database if one exists.
 *   4. Read each data file in order, accumulating transactions.
 *   5. Verify the journal's internal consistency.
 *
 * When reading from stdin ("-" or "/dev/stdin"), the entire input is
 * buffered into memory first to avoid problems with pipes and TTYs.
 */
std::size_t session_t::read_data(const string& master_account) {
  bool populated_data_files = false;

  // If no --file was specified, try ~/.ledger as a default
  if (HANDLER(file_).data_files.empty()) {
    path file;
    if (const char* home_var = std::getenv("HOME"))
      file = path(home_var) / ".ledger";

    if (!file.empty() && exists(file))
      HANDLER(file_).data_files.push_back(file);
    else
      throw_(parse_error, "No journal file was specified (please use -f)");

    populated_data_files = true;
  }

  // Capture any transactions that already exist in the journal (e.g., added
  // programmatically via journal.add_xact() from Python) before we start
  // reading files, so the consistency check below only validates transactions
  // that were read from files in this call.
  std::size_t initial_xact_count = journal->xacts.size();
  std::size_t xact_count = 0;

  // Determine the master account under which all postings will be placed
  account_t* acct;
  if (master_account.empty())
    acct = journal->master;
  else
    acct = journal->find_account(master_account);

  // Resolve the price database path: the --price-db file, which must exist,
  // or else, while use_default_price_db is set (--args-only clears it),
  // ~/.pricedb (./.pricedb without HOME), read only if it exists.
  optional<path> price_db_path;
  if (HANDLED(price_db_)) {
    price_db_path = resolve_path(HANDLER(price_db_).str());
    if (!exists(*price_db_path)) {
      throw_(parse_error, _f("Could not find specified price-db file %1%") % *price_db_path);
    }
  } else if (use_default_price_db) {
    if (const char* home_var = std::getenv("HOME")) {
      price_db_path = (path(home_var) / ".pricedb");
    } else {
      price_db_path = ("./.pricedb");
    }
  }

  // Apply the session's journal options before any parsing begins,
  // because they affect how the parser validates input.
  configure_journal();

  // Read the price database first so that commodity prices are available
  // during journal parsing (e.g., for balance assertions involving
  // market values).
  if (price_db_path) {
    if (exists(*price_db_path)) {
      parse_context_stack_t::pushed_t pushed(parsing_context, *price_db_path);
      parsing_context.get_current().journal = journal.get();
      if (journal->read(parsing_context, HANDLER(hashes_).hash_type) > 0)
        throw_(parse_error, _("Transactions not allowed in price history file"));
    }
  }

  // Read each journal data file in order
  for (const path& pathname : HANDLER(file_).data_files) {
    std::optional<parse_context_stack_t::pushed_t> pushed;
    if (pathname == "-" || pathname == "/dev/stdin") {
      // To avoid problems with stdin and pipes, etc., we read the entire
      // file in beforehand into a memory buffer, and then parcel it out
      // from there.
      std::ostringstream buffer;
      if (std::cin.good())
        buffer << std::cin.rdbuf();
      // Leave std::cin as a read to its end leaves it, so that a second "-"
      // reads nothing rather than waiting on a terminal.
      std::cin.setstate(std::ios::eofbit | std::ios::failbit);

      std::shared_ptr<std::istream> stream(new std::istringstream(buffer.str()));
      pushed.emplace(parsing_context, stream);
    } else {
      pushed.emplace(parsing_context, pathname);
    }

    parsing_context.get_current().journal = journal.get();
    parsing_context.get_current().master = acct;
    xact_count += journal->read(parsing_context, HANDLER(hashes_).hash_type);
  }

  DEBUG("ledger.read", "xact_count [" << xact_count << "] == journal->xacts.size() ["
                                      << journal->xacts.size() << "] - initial_xact_count ["
                                      << initial_xact_count << "]");
  assert(xact_count == journal->xacts.size() - initial_xact_count);

  if (populated_data_files)
    HANDLER(file_).data_files.clear();

  VERIFY(journal->valid());

  return journal->xacts.size();
}

journal_t* session_t::read_journal_files() {
  INFO_START(journal, "Read journal file");

  string master_account;
  if (HANDLED(master_account_))
    master_account = HANDLER(master_account_).str();

#if DEBUG_ON
  std::size_t count =
#endif
      read_data(master_account);

  INFO_FINISH(journal);

#if DEBUG_ON
  INFO("Found " << count << " transactions");
#endif

  return journal.get();
}

/*--- Programmatic API ---*/

journal_t* session_t::read_journal(const path& pathname) {
  journal.reset(new journal_t);

  HANDLER(file_).data_files.clear();
  HANDLER(file_).data_files.push_back(pathname);

  return read_journal_files();
}

journal_t* session_t::read_journal_from_string(const string& data) {
  journal.reset(new journal_t);
  configure_journal();

  HANDLER(file_).data_files.clear();

  std::shared_ptr<std::istream> stream(new std::istringstream(data));
  parse_context_stack_t::pushed_t pushed(parsing_context, stream);

  parsing_context.get_current().journal = journal.get();
  parsing_context.get_current().master = journal->master;
  journal->read(parsing_context, HANDLER(hashes_).hash_type);

  return journal.get();
}

void session_t::close_journal_files() {
  journal.reset(new journal_t);
}

journal_t* session_t::get_journal() {
  return journal.get();
}

/*--- Built-in Functions ---*/

value_t session_t::fn_account(call_scope_t& args) {
  // NOLINTBEGIN(bugprone-branch-clone)
  if (args[0].is_string())
    return scope_value(journal->find_account(args.get<string>(0), false));
  else if (args[0].is_mask())
    return scope_value(journal->find_account_re(args.get<mask_t>(0).str()));
  else
    return NULL_VALUE;
  // NOLINTEND(bugprone-branch-clone)
}

value_t session_t::fn_min(call_scope_t& args) {
  if (args[0].is_null())
    return args[1];
  if (args[1].is_null())
    return args[0];
  return args[1] < args[0] ? args[1] : args[0];
}
value_t session_t::fn_max(call_scope_t& args) {
  if (args[0].is_null())
    return args[1];
  if (args[1].is_null())
    return args[0];
  return args[1] < args[0] ? args[0] : args[1];
}

value_t session_t::fn_int(call_scope_t& args) {
  return args[0].to_long();
}
value_t session_t::fn_str(call_scope_t& args) {
  return string_value(args[0].to_string());
}

namespace {
/// @brief Resolve the amount to inspect for lot annotation functions.
///
/// If an explicit argument is provided, use it.  Otherwise, look up
/// "amount" from the scope chain (e.g., the current posting's amount),
/// so that lot_price, lot_date, and lot_tag can be called with zero
/// arguments.
amount_t resolve_lot_amount(call_scope_t& args) {
  if (!args.empty())
    return args.get<amount_t>(0, false);

  if (expr_t::ptr_op_t amount_op = args.lookup(symbol_t::FUNCTION, "amount")) {
    value_t val = amount_op->calc(args);
    if (!val.is_null())
      return val.to_amount();
  }
  return amount_t();
}
} // namespace

value_t session_t::fn_lot_price(call_scope_t& args) {
  amount_t amt(resolve_lot_amount(args));
  if (amt.has_annotation() && amt.annotation().price)
    return *amt.annotation().price;
  else
    return NULL_VALUE;
}
value_t session_t::fn_lot_date(call_scope_t& args) {
  amount_t amt(resolve_lot_amount(args));
  if (amt.has_annotation() && amt.annotation().date)
    return *amt.annotation().date;
  else
    return NULL_VALUE;
}
value_t session_t::fn_lot_tag(call_scope_t& args) {
  amount_t amt(resolve_lot_amount(args));
  if (amt.has_annotation() && amt.annotation().tag)
    return string_value(*amt.annotation().tag);
  else
    return NULL_VALUE;
}

/*--- Journal Options ---*/

void session_t::configure_journal() {
  option_t<session_t>* const journal_options[] = {&HANDLER(account_value_expr_),
                                                  &HANDLER(check_in_file_order),
                                                  &HANDLER(check_payees),
                                                  &HANDLER(commodity_value_expr_),
                                                  &HANDLER(day_break),
                                                  &HANDLER(lot_matching_),
                                                  &HANDLER(no_aliases),
                                                  &HANDLER(no_price_inference),
                                                  &HANDLER(pedantic),
                                                  &HANDLER(pedantic_commodity),
                                                  &HANDLER(permissive),
                                                  &HANDLER(recursive_aliases),
                                                  &HANDLER(strict),
                                                  &HANDLER(strict_commodity),
                                                  &HANDLER(time_round_),
                                                  &HANDLER(value_expr_)};
  for (option_t<session_t>* opt : journal_options) {
    if (!*opt)
      continue;
    if (opt->wants_arg)
      opt->handler_thunk(std::nullopt, opt->value);
    else
      opt->handler_thunk(std::nullopt);
  }
}

void session_t::require_checking(journal_t::checking_style_t style) {
  if (!HANDLED(permissive))
    journal->checking_style = std::max(journal->checking_style, style);
  journal->require_commodity_checking(style);
}

int session_t::parse_time_round(const string& minutes) {
  int value = 0;
  if (!boost::conversion::try_lexical_convert(minutes, value) || value <= 0 ||
      value > std::numeric_limits<int>::max() / 60)
    throw_(option_error, _f("Invalid value for --time-round: %1%; expected a positive number "
                            "of minutes") %
                             minutes);
  return value * 60;
}

/*--- Option Lookup ---*/

option_t<session_t>* session_t::lookup_option(const char* p) {
  // NOLINTBEGIN(bugprone-branch-clone)
  switch (*p) {
  case 'Q':
    OPT_CH(download); // -Q
    break;
  case 'Z':
    OPT_CH(price_exp_);
    break;
  case 'a':
    OPT(account_value_expr_);
    break;
  case 'c':
    OPT(check_in_file_order);
    else OPT(check_payees);
    else OPT(commodity_value_expr_);
    break;
  case 'd':
    OPT(download); // -Q
    else OPT(decimal_comma);
    else OPT(day_break);
    break;
  case 'e':
    OPT(explicit);
    break;
  case 'f':
    OPT_(file_); // -f
    break;
  case 'g':
    OPT(getquote_);
    break;
  case 'h':
    OPT(hashes_);
    break;
  case 'i':
    OPT(input_date_format_);
    break;
  case 'l':
    OPT_ALT(price_exp_, leeway_);
    else OPT(lot_matching_);
    break;
  case 'm':
    OPT(master_account_);
    break;
  case 'n':
    OPT(no_aliases);
    else OPT(no_price_inference);
    break;
  case 'p':
    OPT(price_db_);
    else OPT(price_exp_);
    else OPT(pedantic);
    else OPT(pedantic_commodity);
    else OPT(permissive);
    break;
  case 'r':
    OPT(recursive_aliases);
    break;
  case 's':
    OPT(strict);
    else OPT(strict_commodity);
    break;
  case 't':
    OPT(time_colon);
    else OPT(time_round_);
    break;
  case 'v':
    OPT(value_expr_);
    break;
  default:
    break;
  }
  // NOLINTEND(bugprone-branch-clone)
  return nullptr;
}

/*--- Symbol Lookup ---*/

expr_t::ptr_op_t session_t::lookup(const symbol_t::kind_t kind, const string& name) {
  const char* p = name.c_str();

  switch (kind) {
  case symbol_t::FUNCTION:
    // NOLINTBEGIN(bugprone-branch-clone)
    switch (*p) {
    case 'a':
      if (is_eq(p, "account"))
        return MAKE_FUNCTOR(session_t::fn_account);
      break;

    case 'l':
      if (is_eq(p, "lot_price"))
        return MAKE_FUNCTOR(session_t::fn_lot_price);
      else if (is_eq(p, "lot_date"))
        return MAKE_FUNCTOR(session_t::fn_lot_date);
      else if (is_eq(p, "lot_tag"))
        return MAKE_FUNCTOR(session_t::fn_lot_tag);
      break;

    case 'i':
      if (is_eq(p, "int"))
        return MAKE_FUNCTOR(session_t::fn_int);
      break;

    case 'm':
      if (is_eq(p, "min"))
        return MAKE_FUNCTOR(session_t::fn_min);
      else if (is_eq(p, "max"))
        return MAKE_FUNCTOR(session_t::fn_max);
      break;

    case 's':
      if (is_eq(p, "str"))
        return MAKE_FUNCTOR(session_t::fn_str);
      break;

    default:
      break;
    }
    // NOLINTEND(bugprone-branch-clone)
    // Check if they are trying to access an option's setting or value.
    if (option_t<session_t>* handler = lookup_option(p))
      return MAKE_OPT_FUNCTOR(session_t, handler);
    break;

  case symbol_t::OPTION:
    if (option_t<session_t>* handler = lookup_option(p))
      return MAKE_OPT_HANDLER(session_t, handler);
    break;

  default:
    break;
  }

  return symbol_scope_t::lookup(kind, name);
}

} // namespace ledger
