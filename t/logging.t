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

    my @started = events( 'info', qr/Started/ );
    is( scalar @started, 1,                   'process start logged' );
    is( $started[0][1],  'Sys::Cmd::Process', 'start category' );

    my @ended = events( 'info', qr/Terminated/ );
    is( scalar @ended, 1,      'clean termination logged' );
    is( $ended[0][0],  'info', 'clean termination is info level' );
};

subtest 'non-zero exit' => sub {
    @messages = ();
    run( @info, { env => { SYS_CMD_EXIT => 3 }, exit => \my $exit } );

    my @warned = events( 'warning', qr/Non-zero exit/ );
    is( scalar @warned, 1, 'non-zero exit logged' );
    like( $warned[0][2], qr/exit => 3/, 'exit value in message' );
};

subtest 'signal termination' => sub {
  SKIP: {
        skip 'signals do not work on Win32', 1 if MSWin32;

        @messages = ();
        my $proc = spawn( $^X, '-e', 'sleep 10' );
        kill 9, $proc->pid;
        $proc->wait_child;

        my @warned = events( 'warning', qr/Killed/ );
        is( scalar @warned, 1, 'signal termination logged' );
    }
};

done_testing();
