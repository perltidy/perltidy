# Test anonymous methods with a signature, as in 'method ($x) { ... }'
# (perl 5.38 feature 'class'), and anonymous sub aliases, as in
# 'fun ($x) { ... }' with -sal=fun: the paren starts a signature, as after
# an anonymous 'sub', and placeholders like '$= 2' and '$,' keep their
# meaning.  A call of an old sub named 'method' is unchanged.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $source = <<'EOS';
my $m = method ($x, $= 2) { $x };
my $n = method ($x, $, $y) { $y };
my $f = fun ($x, $= 2) { $x };
my $v = method($x);
my $w = $c ? method($x) : 0;
EOS

my $expect_default = <<'EOS';
my $m = method ( $x, $ = 2 ) { $x };
my $n = method ( $x, $, $y ) { $y };
my $f = fun ( $x, $ = 2 ) { $x };
my $v = method($x);
my $w = $c ? method($x) : 0;
EOS

my $expect_mangle = <<'EOS';
my$m=method($x,$=2){$x};
my$n=method($x,$,$y){$y};
my$f=fun($x,$=2){$x};
my$v=method($x);
my$w=$c?method($x):0;
EOS

plan tests => 9;

sub tidy {
    my ( $input, @params ) = @_;
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => [ '-npro', '-sal=fun', @params ],
        source      => \$input,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );
    return ( $output, $errorfile_string );
} ## end sub tidy

foreach my $case (
    [ 'default', $expect_default, [] ],
    [ 'mangle',  $expect_mangle,  ['-mangle'] ],
  )
{
    my ( $name, $expect, $rparams ) = @{$case};
    my ( $first,  $errors_1 ) = tidy( $source, @{$rparams} );
    my ( $second, $errors_2 ) = tidy( $first,  @{$rparams} );
    is( $first,  $expect, "$name: first run" );
    is( $second, $expect, "$name: second run" );
    ok( !$errors_1 && !$errors_2, "$name: no error" );
}

# With --extrude, a method or its paren may end a line: the output must
# not change in a second run, and must give the -mangle output back
my ( $extruded, $errors_1 ) = tidy( $source,   '--extrude' );
my ( $second,   $errors_2 ) = tidy( $extruded, '--extrude' );
my ( $back,     $errors_3 ) = tidy( $extruded, '-mangle' );
is( $second, $extruded,      'extrude: second run' );
is( $back,   $expect_mangle, 'extrude: back to the -mangle output' );
ok( !$errors_1 && !$errors_2 && !$errors_3, 'extrude: no error' );
