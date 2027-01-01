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
 * @addtogroup data
 */

/**
 * @file   journal.h
 * @author John Wiegley
 *
 * @ingroup data
 *
 * @brief  Central container for all financial data
 *
 * The journal_t class is the top-level data structure that owns the
 * account tree, all parsed transactions (regular, automated, and
 * periodic), and the configuration state accumulated from directives
 * in the input files (aliases, payee mappings, commodity declarations,
 * tag assertions, etc.).
 *
 * There is exactly one journal per session.  Parsing populates it,
 * and the reporting engine reads from it.  The journal is noncopyable
 * because it owns raw pointers to accounts and transactions.
 */
#pragma once

#include "utils.h"
#include "times.h"
#include "mask.h"
#include "expr.h"
#include "types.h"

namespace ledger {

/// Lot matching policy for commodity lots (used with --lot-prices).
enum class lot_policy_t : std::uint8_t {
  none, ///< No lot matching policy; lots are not automatically consumed.
  fifo, ///< First-in, first-out: oldest lots are consumed first.
  lifo  ///< Last-in, first-out: newest lots are consumed first.
};

class xact_base_t;
class parse_context_t;
class parse_context_stack_t;
class temporaries_t;

using payee_alias_mapping_t = std::pair<mask_t, string>; ///< Regex-to-payee-name alias pair.
using payee_alias_mappings_t = std::list<payee_alias_mapping_t>;
using payee_uuid_mappings_t = std::unordered_map<string, string>; ///< UUID-to-payee-name mapping.
using account_mapping_t =
    std::pair<mask_t, account_t*>; ///< Regex-to-account mapping (for payee-based account routing).
using account_mappings_t = std::list<account_mapping_t>;

using payee_rewrite_mapping_t =
    std::pair<mask_t, string>; ///< Regex-to-replacement payee rewrite rule.
using payee_rewrite_mappings_t = std::list<payee_rewrite_mapping_t>;

using account_rewrite_mapping_t =
    std::pair<mask_t, string>; ///< Regex-to-replacement account rewrite rule.
using account_rewrite_mappings_t = std::list<account_rewrite_mapping_t>;
using checksum_map_t = std::map<string, xact_t*>; ///< UUID-to-transaction map for deduplication.

/// Map from tag name to assertion/check expression pairs for metadata validation.
using tag_check_exprs_map = std::multimap<string, expr_t::check_expr_pair>;

/**
 * @brief The central container for all financial data in a Ledger session.
 *
 * journal_t owns the account tree (rooted at @c master), all regular
 * transactions (xacts), automated transactions (auto_xacts), periodic
 * transactions (period_xacts), and the accumulated configuration state
 * from journal directives: account/payee aliases, commodity declarations,
 * tag assertions, and checking-style settings.
 *
 * There is exactly one journal_t per session.  It is noncopyable because
 * it holds owning raw pointers to accounts and transactions.  The
 * destructor deletes transactions before the account tree to avoid
 * use-after-free in auto_xact_t destructors.
 */
class journal_t : public noncopyable {
public:
  /**
   * @brief Provenance of a source file that read() parsed into this journal.
   *
   * read() appends one entry for each file or stream that yielded at least
   * one transaction, stat'ing a file once to record its modification time.
   * Nothing in C++ reads these entries; Python sees them as Journal.sources.
   * When input comes from a stream (stdin), from_stream is true and
   * filename is empty.
   */
  struct fileinfo_t {
    optional<path> filename; ///< Filesystem path, or none if read from a stream.
    datetime_t modtime;      ///< Last modification time at parse time.
    bool from_stream;        ///< True if this data was read from stdin/stream.

    fileinfo_t() : from_stream(true) { TRACE_CTOR(journal_t::fileinfo_t, ""); }
    fileinfo_t(const path& _filename) : filename(_filename), from_stream(false) {
      auto ftime = std::filesystem::last_write_time(*filename);
      auto sctp = std::chrono::time_point_cast<std::chrono::system_clock::duration>(
          ftime - decltype(ftime)::clock::now() + std::chrono::system_clock::now());
      modtime = posix_time::from_time_t(std::chrono::system_clock::to_time_t(sctp));
      TRACE_CTOR(journal_t::fileinfo_t, "const path&");
    }
    fileinfo_t(const fileinfo_t& info)
        : filename(info.filename), modtime(info.modtime), from_stream(info.from_stream) {
      TRACE_CTOR(journal_t::fileinfo_t, "copy");
    }
    fileinfo_t& operator=(const fileinfo_t&) = default;
    ~fileinfo_t() noexcept { TRACE_DTOR(journal_t::fileinfo_t); }
  };

  account_t* master; ///< Invisible root of the account tree (depth 0, empty name).
  /// Account that balances a transaction with a single posting, and every
  /// timelog entry.  Set by the `bucket` (or `A`) directive, by `default`
  /// under an `account` directive, or from Python (Journal.bucket).  Null
  /// when nothing sets it.
  account_t* bucket;
  xacts_list xacts;           ///< All regular (dated) transactions, in parse order.
  auto_xacts_list auto_xacts; ///< Automated transactions (= expr) that extend matching xacts.
  /// Owns the auto_xacts made by `account <name>` / `check|assert <expr>`
  /// sub-directives, indexed by account so that extend_xact() dispatches
  /// them by O(1) lookup instead of an O(n) scan (#562).  They are not in
  /// `auto_xacts`.
  std::unordered_map<account_t*, std::vector<std::unique_ptr<auto_xact_t>>> account_check_xacts;
  period_xacts_list period_xacts; ///< Periodic transactions (~ period) for budgeting/forecasting.
  std::list<fileinfo_t> sources;  ///< Source files that were parsed into this journal.
  std::set<string>
      known_payees; ///< Payees declared with `payee` directive (for --strict validation).
  std::set<string> known_tags; ///< Tags declared with `tag` directive (for --strict validation).
  /// Never set to true: initialize() clears it and nothing assigns it, so
  /// Python's Journal.was_loaded is always False.
  bool was_loaded;
  /// Set only by --check-payees; a `payee` directive does not set it.
  /// Payees are checked only while it is set and checking_style is
  /// CHECK_WARNING or CHECK_ERROR (--strict or --pedantic).
  bool check_payees;
  /// Set by --day-break: the timelog parser splits a clock-in/clock-out
  /// session that crosses midnight into one transaction per day.
  bool day_break;
  int time_round;           ///< Round timelog durations up to this many seconds (0 = no rounding).
  bool recursive_aliases;   ///< If true, alias expansion repeats until no more aliases match.
  bool no_aliases;          ///< If true, all alias expansion is suppressed.
  bool check_in_file_order; ///< If true, balance assertions/assignments use file order, not date
                            ///< order.
  lot_policy_t lot_matching_policy =
      lot_policy_t::none; ///< How commodity lots are matched for consumption.
  payee_alias_mappings_t
      payee_alias_mappings; ///< Regex-based payee alias rules from `alias` directives.
  payee_uuid_mappings_t payee_uuid_mappings;           ///< UUID-to-payee-name mappings.
  payee_rewrite_mappings_t payee_rewrite_mappings;     ///< Regex-based payee rewrite rules.
  account_rewrite_mappings_t account_rewrite_mappings; ///< Regex-based account name rewrite rules.
  accounts_map account_aliases; ///< Account alias map from `alias Name=Target` directives.
  account_mappings_t
      payees_for_unknown_accounts; ///< Payee-to-account mapping for resolving "Unknown" accounts.
  checksum_map_t checksum_map;     ///< UUID-to-transaction map for duplicate detection.
  tag_check_exprs_map tag_check_exprs; ///< Assertion/check expressions for metadata tag values.
  std::optional<expr_t> value_expr;    ///< Journal-level valuation expression.
  std::optional<expr_t> account_value_expr;   ///< Default account-level valuation expression.
  std::optional<expr_t> commodity_value_expr; ///< Default commodity-level valuation expression.
  parse_context_t* current_context; ///< Active parse context during read() (nullptr otherwise).

  /**
   * @brief Controls how strictly unknown accounts/payees/commodities are handled.
   *
   * - CHECK_PERMISSIVE: set by --permissive and by the xact command's draft.
   *   No account, payee or tag checks; balance assertions are skipped, and a
   *   balance assignment that conflicts with the other postings is
   *   rebalanced instead of failing.  Commodity checks follow
   *   commodity_checking_style.
   * - CHECK_NORMAL: the default; no account, payee or tag checks.
   * - CHECK_WARNING: warn on unknown entities (--strict).
   * - CHECK_ERROR: error on unknown entities (--pedantic).
   */
  enum checking_style_t : uint8_t {
    CHECK_PERMISSIVE, ///< --permissive: no account/payee/tag checks; assertions skipped.
    CHECK_NORMAL,     ///< Normal mode (default).
    CHECK_WARNING,    ///< Warn on unknown entities (--strict).
    CHECK_ERROR       ///< Error on unknown entities (--pedantic).
  } checking_style;

  /**
   * @brief Per-commodity checking style.
   *
   * Mirrors @ref checking_style but applies only to commodity validation:
   * unknown commodities (register_commodity()) and amounts more precise
   * than a declared format (parse_post()), both of which read it through
   * effective_commodity_checking_style().  This lets users opt into
   * commodity-only strictness via --strict-commodity / --pedantic-commodity
   * without triggering warnings or errors for undeclared accounts, payees,
   * or tags.  --strict and --pedantic raise both fields, and no option
   * lowers either.
   */
  checking_style_t commodity_checking_style;

  /// Raise commodity_checking_style to at least @a style; never lowers it.
  void require_commodity_checking(checking_style_t style) {
    commodity_checking_style = std::max(commodity_checking_style, style);
  }

  /// The checking style commodity validation uses: commodity_checking_style
  /// once an option has set it, else checking_style (for callers, such as
  /// the unit tests, that set only checking_style).
  [[nodiscard]] checking_style_t effective_commodity_checking_style() const {
    return commodity_checking_style != CHECK_NORMAL ? commodity_checking_style : checking_style;
  }

  journal_t();
  ~journal_t();

  /// The pool that owns the accounts reports hang in this journal's account
  /// tree (the paths --account, --pivot, --pivot-only, --anon, --inject and
  /// account rewrites build).  Reports hold it, so it is shared by every live
  /// report on this journal and ends with the last of them; the journal keeps
  /// only a weak reference.
  std::shared_ptr<temporaries_t> report_accounts_pool();

  /** @brief Reset all members to their initial state and register built-in tags. */
  void initialize();

  std::list<fileinfo_t>::iterator sources_begin() { return sources.begin(); }
  std::list<fileinfo_t>::iterator sources_end() { return sources.end(); }

  void add_account(account_t* acct);
  [[nodiscard]] bool remove_account(account_t* acct);
  [[nodiscard]] account_t* find_account(string_view name, bool auto_create = true);
  [[nodiscard]] account_t* find_account_re(const string& regexp);
  [[nodiscard]] std::vector<account_t*> find_accounts_re(const string& regexp);

  /**
   * @brief True when an account name can be rewritten by an alias: aliases
   * are not suppressed by --no-aliases and at least one is declared.
   */
  [[nodiscard]] bool has_aliases() const { return !no_aliases && !account_aliases.empty(); }

  /**
   * @brief Expand account aliases, returning the resolved account or nullptr.
   *
   * Checks the account_aliases map for a full-name match first, then for
   * a match on the first colon-separated segment, or with
   * --recursive-aliases on any segment (the first match wins).  With
   * recursive_aliases, expansion repeats until no more aliases match.
   * An already_seen set prevents infinite loops.  Returns nullptr,
   * before copying the name for cycle detection, when has_aliases() is
   * false.
   */
  account_t* expand_aliases(string name);

  /**
   * @brief Resolve aliases, create the account, and enforce --strict/--pedantic checking.
   *
   * This is the main entry point for registering an account name seen
   * during parsing.  Steps: (1) expand aliases, (2) find/create the
   * account in the tree, (3) map "Unknown" accounts to payee-based
   * targets, (4) check the ACCOUNT_KNOWN flag for --strict/--pedantic.
   * Template variables ($var, %(expr)) are accepted in the postings of
   * automated and periodic transactions (@p template_post), which resolve
   * them when applied; any other posting's account is checked whatever its
   * name.
   */
  account_t* register_account(string_view name, post_t* post, account_t* master = nullptr,
                              bool template_post = false);

  /**
   * @brief Apply payee_alias_mappings: the payee of the first alias
   *        matching @p name, else @p name.
   */
  string translate_payee_name(const string& name) const;

  /**
   * @brief The account of the first payees_for_unknown_accounts mapping
   *        that matches @p payee, or nullptr.
   */
  account_t* account_for_payee(const string& payee) const;

  /**
   * @brief Record a payee declared by a `payee` directive in known_payees.
   *
   * Records it only while should_check_payees() holds (--check-payees
   * with --strict or --pedantic).
   */
  string register_payee(const string& name);

  /**
   * @brief Translate a payee name through alias mappings and validate it.
   *
   * Applies payee_alias_mappings, then checks the result against
   * known_payees when --check-payees is set and --strict or --pedantic
   * is active (should_check_payees()).
   */
  string validate_payee(const string& name_or_alias);

  /**
   * @brief Validate a commodity against known commodities (--strict/--pedantic).
   * @param context  int(0) for directive context (auto-registers), or xact/post for error context.
   */
  void register_commodity(commodity_t& comm, std::variant<int, xact_t*, post_t*> context);

  /**
   * @brief Validate a commodity used outside a declaration (--strict/--pedantic).
   *
   * Warns (--strict) or errors (--pedantic) when @p comm was not previously
   * declared, without marking it known: a use never declares a commodity.
   * Used for postings (via register_commodity()) and for both sides of a
   * price directive, which likewise does not declare its commodities.
   */
  void validate_commodity(commodity_t& comm);

  /**
   * @brief Validate a metadata tag and evaluate any tag_check_exprs assertions.
   *
   * When --strict/--pedantic is active, warns or errors on unknown tags.
   * Then evaluates any check/assert expressions registered for this tag
   * name via the `tag` directive's value assertions.
   */
  void register_metadata(const string& key, const value_t& value,
                         std::variant<int, xact_t*, post_t*> context);

  /**
   * @brief Add a parsed transaction to the journal.
   *
   * Steps: (1) finalize (balance check), (2) extend with auto_xacts,
   * (3) validate metadata, (4) extend each posting, (5) UUID dedup --
   * if the same UUID was seen before, apply the postings the earlier
   * copy deferred, then verify the postings are equivalent (throwing if
   * not) and reject the duplicate.
   *
   * @return true if the transaction was added, false if rejected (bad balance or duplicate UUID).
   */
  [[nodiscard]] bool add_xact(xact_t* xact);

  /**
   * @brief Apply all auto_xacts and account check directives to @p xact.
   *
   * Runs whether or not a parse is in progress: with no current_context
   * (the xact command's draft, Python's Journal.add_xact) the expressions
   * are evaluated in scope_t::default_scope.
   */
  void extend_xact(xact_base_t* xact);

  [[nodiscard]] bool remove_xact(xact_t* xact);

  xacts_list::iterator xacts_begin() { return xacts.begin(); }
  xacts_list::iterator xacts_end() { return xacts.end(); }
  auto_xacts_list::iterator auto_xacts_begin() { return auto_xacts.begin(); }
  auto_xacts_list::iterator auto_xacts_end() { return auto_xacts.end(); }
  period_xacts_list::iterator period_xacts_begin() { return period_xacts.begin(); }
  period_xacts_list::iterator period_xacts_end() { return period_xacts.end(); }

  /**
   * @brief Parse a journal file (or stream) and add its contents.
   *
   * Sets up the parse context, delegates to read_textual(), records the
   * fileinfo, and clears xdata that may have been set during parsing
   * (e.g., by balance assertions).
   *
   * @return The number of transactions successfully parsed.
   */
  std::size_t read(parse_context_stack_t& context, hash_type_t hash_type,
                   bool should_clear_xdata = true);

  [[nodiscard]] bool has_xdata();
  void clear_xdata();

  [[nodiscard]] bool valid() const;

private:
  std::size_t read_textual(parse_context_stack_t& context, hash_type_t hash_type);

  /** @brief True if payee checking is enabled and the checking style requires it. */
  bool should_check_payees();
  /** @brief True if the payee name has not been declared with a `payee` directive. */
  bool payee_not_registered(const string& name);

  std::weak_ptr<temporaries_t> report_accounts_; ///< The live pool, if any report holds one.
};

} // namespace ledger
