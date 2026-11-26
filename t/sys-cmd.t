#!/usr/bin/env perl
# Derived from System-Command/t/10-command.t which is
# copyright Phillipe Bruhat (BooK).
use v5.18;
use warnings;
use utf8;

use lib 't/lib';

use Cwd            qw[cwd];
use Encode         qw[encode];
use Encode::Locale qw[$ENCODING_LOCALE];
use File::Spec;
use Sys::Cmd           qw[spawn];
use Sys::Cmd::TestUtil qw[info_cmd no_utf8 temp_dir];
use Test2::V0;

diag "Test locale is '$ENCODING_LOCALE'";

my $no_utf8 = no_utf8();
my $dir     = temp_dir();
my $cwd     = cwd();
my @info_pl = info_cmd();

$ENV{TO_BE_DELETED} = 'LATER';
$ENV{WIDE_CHAR}     = encode( locale => '✅' ) unless $no_utf8;

my @tests = (
    {
        test    => 'standard',
        cmdline => [@info_pl],
        result  => { status => qr/Terminated/ },
    },
    {
        test    => 'arguments UTF-8',
        no_utf8 => $no_utf8,
        cmdline => [ @info_pl, 'ß' ],
        result  => { status => qr/Terminated/ },
    },
    {
        test    => 'env',
        cmdline => [ @info_pl, { env => { SYS_CMD => 'Sys::Cmd' } } ],
        result  => {
            env    => { SYS_CMD => 'Sys::Cmd' },
            status => qr/Terminated/,
        },
    },
    {
        test    => 'env UTF-8',
        no_utf8 => $no_utf8,
        cmdline => [ @info_pl, { env => { UTF8_CHECK => 'Défaut' } } ],
        result  => {
            env    => { UTF8_CHECK => 'Défaut' },
            status => qr/Terminated/,
        },
    },
    {
        test    => 'dir',
        cmdline =>
          [ @info_pl, { dir => $dir, env => { SYS_CMD => 'Sys::Cmd' } }, ],
        result => {
            env    => { SYS_CMD => 'Sys::Cmd' },
            dir    => $dir,
            status => qr/Terminated/,
        },
    },
    {
        test    => 'delete env',
        cmdline => [
            @info_pl,
            {
                env => {
                    SYS_CMD       => 'Sys::Cmd',
                    TO_BE_DELETED => undef,
                    OTHER_ENV     => 'something else',
                }
            },
        ],
        result => {
            env => {
                OTHER_ENV     => 'something else',
                SYS_CMD       => 'Sys::Cmd',
                TO_BE_DELETED => undef,
            },
            status => qr/Terminated/,
        },
    },
    {
        test    => 'empty input',
        cmdline => [
            @info_pl,
            {
                env => {
                    'SYS_CMD_INPUT' => 1,
                    'TO_BE_DELETED' => undef,
                },
                input => ''
            }
        ],
        result => {
            env => {
                'SYS_CMD_INPUT' => 1,
                'TO_BE_DELETED' => undef,
            },
            input  => '',
            status => qr/Terminated/,
        }
    },
    {
        test    => 'input scalar',
        cmdline => [
            @info_pl, { env => { 'SYS_CMD_INPUT' => 1 }, input => 'test input' }
        ],
        result => {
            env    => { 'SYS_CMD_INPUT' => 1 },
            input  => 'test input',
            status => qr/Terminated/,
        }
    },
    {
        test    => 'input list',
        cmdline => [
            @info_pl,
            {
                env   => { 'SYS_CMD_INPUT' => 1 },
                input => [ "line1\n", "line2\n" ],
            }
        ],
        result => {
            env    => { 'SYS_CMD_INPUT' => 1 },
            input  => "line1\nline2\n",
            status => qr/Terminated/,
        }
    },
    {
        test    => 'error output',
        cmdline => [ @info_pl, { env => { SYS_CMD_ERR => 'Meh!' } } ],
        result  => {
            err    => "Meh!\n",
            status => qr/Terminated/,
        },
    },
    {
        test    => 'kitchen sink',
        cmdline => [
            @info_pl, 'a', 'b', 1300,
            {
                env => {
                    'SYS_CMD_INPUT' => 1,
                    TO_BE_DELETED   => undef,
                    SYS_CMD_ERR     => 'Meh!',
                },
                input => 'test input',
                dir   => $dir,
            }
        ],
        result => {
            argv => [ 'a', 'b', 1300 ],
            dir  => $dir,
            env  => {
                'SYS_CMD_INPUT' => 1,
                TO_BE_DELETED   => undef,
            },
            err    => "Meh!\n",
            input  => 'test input',
            status => qr/Terminated/,
        }
    },
);

my @fail = (
    {
        test    => 'chdir fail',
        cmdline =>
          [ @info_pl, { dir => File::Spec->catdir( $dir, 'nothere' ) } ],
        fail => qr/directory not found/,
    },
    {
        test    => 'command not found',
        cmdline => ['no_command_x77328efe'],
        fail    => qr/^command not found/,
    },
    {
        test    => 'not executable',
        cmdline => [__FILE__],
        fail    => qr/^command not executable/,
    },
    {
        test    => 'execute a directory',
        cmdline => ['t'],
        fail    => qr/^command not found/,
    },
);

sub do_test {
    my $t     = shift;
    my @argv  = grep { !ref } @{ $t->{cmdline} };
    my ($opt) = grep { ref } @{ $t->{cmdline} };

    my $proc = eval { spawn( @{ $t->{cmdline} } ) };
    if ( $t->{fail} ) {
        ok( !$proc, "$t->{test}: command failed" );
        like( $@, $t->{fail}, "$t->{test}: expected error message" );
        return;
    }
    die $@ if $@;

    isa_ok( $proc, 'Sys::Cmd::Process' );

    for my $handle (qw[ stdin stdout stderr ]) {
        isa_ok( $proc->$handle, 'IO::Handle' );
        my $opened = $handle eq 'stdin' ? !exists $t->{result}{input} : 1;
        is( $proc->$handle->opened,
            $opened,
            "$t->{test}: $handle " . ( $opened ? 'opened' : 'not opened' ) );
    }

    is( [ $proc->cmdline ], \@argv, "$t->{test}: cmdline @argv" );

    # The first two elements are the perl binary and the fixture script.
    splice @argv, 0, 2;

    is(
        join( '', $proc->stderr->getlines ),
        $t->{result}{err} // '',
        "$t->{test}: stderr match"
    );

    my $output = join '', $proc->stdout->getlines;
    ok( !!$output, "$t->{test}: stdout returned something" ) || return;

    my $info;
    eval $output;
    die $@ if $@;
    ok( !!$info, "$t->{test}: output parses to \$info" );

    is( $info->{argv}, \@argv, "$t->{test}: argument match @argv" );

    {
        local %ENV = %ENV;
        while ( my ( $key, $val ) = each %{ $opt->{env} // {} } ) {
            my $keybytes = encode( $ENCODING_LOCALE, $key, Encode::FB_CROAK );
            if ( defined $val ) {
                $ENV{$keybytes} =
                  encode( $ENCODING_LOCALE, $val, Encode::FB_CROAK );
            }
            else {
                delete $ENV{$keybytes};
            }
        }
        if ( exists $t->{result}{dir} and $^O eq 'MSWin32' ) {
            $ENV{PWD} = $t->{result}{dir};
        }

        is( $info->{env}, \%ENV, "$t->{test}: environments match" );
    }

    is( $info->{input}, $t->{result}{input} || '', "$t->{test}: input match" );
    is( $info->{pid},   $proc->pid,                "$t->{test}: pid match" );
    is( $info->{cwd}, fc( $t->{result}{dir} || $cwd ),
        "$t->{test}: dir match" );

    $proc->close;
    $proc->wait_child;
    is( $proc->exit,   0, "$t->{test}: exit 0" );
    is( $proc->signal, 0, "$t->{test}: no signal received" );
    is( $proc->core,   0, "$t->{test}: no core dumped" );
    like( $proc->status, $t->{result}{status}, "$t->{test}: status" );
}

for my $t ( @tests, @fail ) {
  SKIP: {
        skip "$t->{test} skipped under this locale" if $t->{no_utf8};
        subtest $t->{test} => \&do_test, $t;
    }
}

done_testing();
