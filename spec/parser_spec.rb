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

  context "money" do
    let (:money_parser) { parser.money }

    it "needs a currency sign" do
      expect(money_parser).to parse "$36"
      expect(money_parser).to_not parse "36"
      expect(money_parser).to_not parse "36 USD" # future maybe
      expect(money_parser).to_not parse "€36" # future
    end

    it "handles cents or none" do
      expect(money_parser).to parse "$36.00"
      expect(money_parser).to parse "$36.0"
      expect(money_parser).to parse "$36"
    end

    it "handles spaces between the currency & the money" do
      expect(money_parser).to parse "$  -36.00"
      expect(money_parser).to parse "$   36.00"
    end
  end

  context "amount parser" do
    let (:amount_parser) { parser.amount }

    it "can be just money" do
      expect(amount_parser).to parse "$14.00"
    end

    it "needs to have a monetary value" do
      expect(amount_parser).to parse "160 FAKE @@ $34"
      expect(amount_parser).to_not parse "80 FAKE"
    end
  end

  context "transaction row" do
    let (:txrow_parser) { parser.txrow }
    
    it "needs both an account & an amount" do
      expect(txrow_parser).to parse "expenses:transportation:fuel  $83\n"
    end
  end
end
