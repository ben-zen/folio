# copyright 2026 Ben Lewis
# License Artistic 2.0

require "parslet"

# example transactions
def transactions
  <<~INPUT
  2025-07-18 Coffee roaster  ; good local coffee
      expenses:groceries        $16
      liabilities:credit card  $-16

  2025-07-18 Grocery store
      expenses:groceries        $28
      liabilities:credit card  $-28

  2025-07-19 Stock trade
      assets:investments  140 FAKE @@ $27.00
      expenses:investing fees          $0.50
      assets:checking                $-27.50

  2025-07-14 Renting a sedan
      expenses:travel:rental car   $800
      liabilities:credit card     $-800

  INPUT
end

def txrow_test = "    expenses:travel:rental car  $800\n"

class LedgerParser < Parslet::Parser
  rule(:space) { str(' ') }
  rule(:space?) { space.maybe }
  rule(:newline) { str("\r\n") | str("\n") }
  rule(:word) { match('[\w]').repeat(1) }
  rule(:word?) { word.maybe }
  rule(:text) { (word >> (space >> word).repeat) }
  # account has a structure that should get captured in the future as I understand it better
  rule(:account) { (text.as(:topline_account) >> (str(':') >> text.as(:subaccount)).repeat).as(:account) }
  rule(:account_directive) { str('account') >> space.repeat >> account.as(:account) >> newline } # add tag support for details
  rule(:number) { match('[0-9]').repeat(1) }
  rule(:quantity) { str('-').maybe >> number >> (str('.') >> number).maybe }
  rule(:symbol) { word.as(:symbol) }
  rule(:commodity) { quantity.as(:quantity) >> space.repeat(1) >> symbol }
  rule(:money) { str('$') >> space.repeat >> quantity.as(:money) } # this needs extension for more currencies
  rule(:amount) { (commodity.as(:commodity) >> space.repeat >> str('@@')).maybe >> space.repeat >> money }
  rule(:comment) { str(';') >> ( newline.absent? >> any ).repeat.as(:comment) }
  rule(:commentline) { space.repeat >> comment.as(:comment) >> newline }
  rule(:txrow) { space.repeat >> account >> space.repeat(2) >> amount >> ( space.repeat(2) >> comment ).maybe >> newline }
  rule(:txrow_balance) { space.repeat >> account >> ( space.repeat(2) >> comment ).maybe >> newline }
  rule(:date) { number.as(:year) >> str('-') >> number.as(:month) >> str('-') >> number.as(:day) }
  rule(:transaction) { date >> space >> text.as(:description) >> (space.repeat(2) >> comment).maybe >> newline >> ((txrow | commentline).repeat >> (txrow_balance.maybe >> commentline.repeat)).as(:rows) >> newline }
  rule(:market_price) { str('P') >> space.repeat(1) >> date >> space.repeat(1) >> symbol >> space.repeat(1) >> money >> newline }
  rule(:posting) { transaction.as(:transaction) | commentline | market_price.as(:market_price) | account_directive }
  rule(:postings) { posting.repeat }
  root :postings
end
