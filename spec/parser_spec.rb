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

  context "account directive parsing" do
    let (:account_parser) { parser.account_directive }

    it "handles top-level-only directives" do
      expect(account_parser).to parse "account expenses\n"
      expect(account_parser).to parse "account   assets\n"
    end

    it "handles multi-level accounts" do
      expect(account_parser).to parse "account expenses:transportation:fuel\n"
      expect(account_parser).to parse "account assets:money market\n"
      expect(account_parser).to_not parse "account assets :bonds\n"
      expect(account_parser).to_not parse "account assets: index funds\n"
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

  context "transaction" do
    let (:txn_parser) { parser.transaction }

    it "can have a balancing account line" do
      expect(txn_parser).to parse "2025-07-14 Test Posting\n  expenses:stuff  $13\n  liabilities:credit card\n\n"
    end
  end

  context "market price" do
    let (:mp_parser) { parser.market_price }

    it "parses a normal price" do
      expect(mp_parser).to parse "P 2025-07-30 FAKE $0.27\n"
    end
  end

  context "postings" do
    let (:postings) { parser.postings }

    it "can handle multiple types" do
      def transactions
        <<~INPUT
        account expenses:groceries
        2025-07-18 Coffee roaster  ; good local coffee
            expenses:groceries        $16
            liabilities:credit card  $-16

        2025-07-18 Grocery store
            expenses:groceries        $28
            liabilities:credit card  $-28

        account assets:investments
        2025-07-19 Stock trade
            assets:investments  140 FAKE @@ $27.00
            expenses:investing fees          $0.50
            assets:checking                $-27.50

        2025-07-14 Renting a sedan
            expenses:travel:rental car   $800
            liabilities:credit card     $-800

        INPUT
      end
      expect(postings).to parse transactions
    end
  end
end
