#!/usr/bin/env perl
use v5.18;
use warnings;

use lib 't/lib';

use Log::Any::Adapter;
use Sys::Cmd           qw[run spawn];
use Sys::Cmd::TestUtil qw[info_cmd];
use Test2::V0;

use constant MSWin32 => $^O eq 'MSWin32';

my @messages;
Log::Any::Adapter->set( Capture => to => \@messages );
END { Log::Any::Adapter->set('Null') }

my @info = info_cmd();

sub events {
    my ( $level, $pattern ) = @_;
    return grep { $_->[0] eq $level && $_->[2] =~ $pattern } @messages;
}

subtest 'normal termination' => sub {
    @messages = ();
    run(@info);

    my @ended = events( 'info', qr/^exit:0\b/ );
    is( scalar @ended, 1,          'clean termination logged' );
    is( $ended[0][0],  'info',     'clean termination is info level' );
    is( $ended[0][1],  'Sys::Cmd', 'termination category' );
};

subtest 'spawn logs start' => sub {
    @messages = ();
    my $proc = spawn(@info);
    $proc->wait_child;

    my @started = events( 'info', qr/Started/ );
    is( scalar @started, 1,          'process start logged' );
    is( $started[0][1],  'Sys::Cmd', 'start category' );
};

subtest 'non-zero exit' => sub {
    @messages = ();
    run( @info, { env => { SYS_CMD_EXIT => 3 }, exit => \my $exit } );

    my @warned = events( 'warning', qr/^exit:3\b/ );
    is( scalar @warned, 1,         'non-zero exit logged' );
    is( $warned[0][0],  'warning', 'non-zero exit is warning level' );
};

subtest 'signal termination' => sub {
  SKIP: {
        skip 'signals do not work on Win32', 1 if MSWin32;

        @messages = ();
        run( $^X, '-e', 'kill 9, $$', { exit => \my $exit } );

        my @warned = events( 'warning', qr/^signal:9\b/ );
        is( scalar @warned, 1, 'signal termination logged' );
    }
};

done_testing();
