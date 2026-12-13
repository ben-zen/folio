# Copyright 2026 Ben Lewis
# Artistic License 2.0

begin
  require 'rspec/core/rake_task'

  RSpec::Core::RakeTask.new(:spec) do |t|
    t.rspec_opts = "-f doc"
  end

  task :default => :spec
rescue LoadError
  print "No rspec available"
end
