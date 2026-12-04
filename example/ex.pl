#!/usr/bin/env perl
use strict;
use warnings;
use lib 'lib';
use Log::Any::Adapter 'Stdout', log_level => 'info';
use Sys::Cmd 'runsub';

my $git = runsub('git');

print "lib/\n";
my @list = $git->( 'ls-files', { dir => 'lib' } );
print @list, "\n";

print "t/\n";
my $commit = $git->( 'ls-files', { dir => 't' } );
print $commit, "\n";

my $dummy = runsub( $^X, { input => "Gotcha!\n" } );

eval { $dummy->( '-e', 'print STDERR "err\n"; exit 9' ); };
print "Caught: $@\n";

$git->('bad-cmd');
__END__
