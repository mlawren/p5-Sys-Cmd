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

subtest 'runsub multiple options' => sub {
    my $template = runsub(
        @info,
        { env => { TEMPLATE      => 'base' } },
        { env => { SYS_CMD_INPUT => 1 } },
    );

    my $out = $template->(
        { env => { ONE => '1' } },
        'extra',
        { env => { TEMPLATE => 'call', TWO => '2' }, input => 'first' },
        'arg', { input => 'second' },
    );
    my $info;
    $info = eval $out;
    die $@ if $@;
    is( $info->{argv}, [ 'extra', 'arg' ], 'call arguments appended in order' );
    is( $info->{env}{TEMPLATE}, 'call',    'later env overrides template env' );
    is( $info->{env}{ONE},      '1',       'first call env kept' );
    is( $info->{env}{TWO},      '2',       'second call env kept' );
    is( $info->{input},         'second',  'later call input wins' );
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

subtest 'spawnsub input' => sub {
    my $template = spawnsub(
        @info,
        {
            env   => { SYS_CMD_INPUT => 1 },
            input => 'template input',
        }
    );

    my $proc = $template->();
    my $out  = join '', $proc->stdout->getlines;
    my $info;
    $info = eval $out;
    die $@ if $@;
    is( $info->{input}, 'template input', 'template input written' );
    ok( $proc->wait_child, 'wait_child for template input' );

    $proc = $template->( { input => 'call input' } );
    $out  = join '', $proc->stdout->getlines;
    $info = eval $out;
    die $@ if $@;
    is( $info->{input}, 'call input', 'call input overrides template input' );
    ok( $proc->wait_child, 'wait_child for call input' );
};

subtest 'merge without env option' => sub {
    my $template =
      runsub( @info, { env => { SYS_CMD_TEMPLATE_ONLY => 'yes' } } );

    my $out = $template->( 'extra', {} );
    my $info;
    $info = eval $out;
    die $@ if $@;
    is( $info->{argv}, ['extra'], 'call options are not command arguments' );
    is( $info->{env}{SYS_CMD_TEMPLATE_ONLY},
        'yes', 'template env kept when call options omit env' );

    $out  = $template->('extra');
    $info = eval $out;
    die $@ if $@;
    is( $info->{argv}, ['extra'], 'call without options works' );
    is( $info->{env}{SYS_CMD_TEMPLATE_ONLY},
        'yes', 'template env kept when call has no options' );

    $out  = $template->( 'extra', { env => { SYS_CMD_CALL_ONLY => 'yes' } } );
    $info = eval $out;
    die $@ if $@;
    is( $info->{env}{SYS_CMD_TEMPLATE_ONLY},
        'yes', 'template env kept when call env given' );
    is( $info->{env}{SYS_CMD_CALL_ONLY}, 'yes', 'call env added' );
};

done_testing();
