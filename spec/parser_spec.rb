# copyright 2026 Ben Lewis
# Artistic License 2.0

require "parslet/rig/rspec"

require_relative "../lib/parse.rb"

describe LedgerParser do
  let(:parser) { LedgerParser.new }

  context "account parsing" do
    let (:account_parser) { parser.account }

    it "reads top-level accounts" do
      expect(account_parser).to parse "expenses"
      expect(account_parser).to parse "revenue"
      expect(account_parser).to_not parse "test   long"
    end

    it "reads multi-level accounts" do
      expect(account_parser).to parse "expenses:coffee"
      expect(account_parser).to parse "revenue:capital gains"
      expect(account_parser).to_not parse "assets: index funds"
      expect(account_parser).to_not parse "assets:index  funds"
    end
  end
end
