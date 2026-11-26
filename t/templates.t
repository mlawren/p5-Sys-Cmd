#!/usr/bin/env perl
use v5.18;
use warnings;

use lib 't/lib';

use Sys::Cmd           qw[runsub spawnsub];
use Sys::Cmd::TestUtil qw[info_cmd];
use Test2::V0;

my @info = info_cmd();

subtest 'runsub' => sub {
    my $template =
      runsub( @info, { env => { SHARED => 'template', ONLY_TEMPLATE => 1 } } );

    my $out =
      $template->( 'extra', { env => { SHARED => 'call', ONLY_CALL => 1 } } );
    like( $out, qr/SHARED' => 'call'/, 'call env overrides template env' );
    like( $out, qr/ONLY_TEMPLATE/,     'template-only env kept' );
    like( $out, qr/ONLY_CALL/,         'call-only env added' );
    like( $out, qr/extra/,             'call arguments appended' );

    my $again = $template->();
    like( $again, qr/SHARED' => 'template'/, 'template unchanged by call' );
    unlike( $again, qr/ONLY_CALL/, 'call env did not leak into template' );
    like( $again, qr/\$info =/, 'no-argument call uses template cmd' );
};

subtest 'spawnsub' => sub {
    my $template = spawnsub( @info, { env => { BASE => 'one' } } );

    my $proc = $template->( 'extra', { env => { OVERRIDE => 'two' } } );
    isa_ok( $proc, 'Sys::Cmd::Process' );
    my $out = join '', $proc->stdout->getlines;
    like( $out, qr/BASE/,     'template env present' );
    like( $out, qr/OVERRIDE/, 'call env present' );
    like( $out, qr/extra/,    'call arguments appended' );
    ok( $proc->wait_child, 'wait_child' );

    my $again = $template->();
    $out = join '', $again->stdout->getlines;
    like( $out, qr/BASE/, 'no-argument call uses template env' );
    unlike( $out, qr/OVERRIDE/, 'call env did not leak into template' );
    ok( $again->wait_child, 'wait_child for no-argument call' );
};

done_testing();
