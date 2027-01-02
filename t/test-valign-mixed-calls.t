# Test --valign-mixed-calls (-vmc), which aligns the args of calls to different
# functions.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

plan tests => 11;

sub tidy {
    my ( $source, @args ) = @_;
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => [ '-npro', @args ],
        source      => \$source,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );
    return $output;
}

my $calls = <<'EOS';
is( $count, 3, "count" );
is_deeply( $list, [ 1, 2 ], "list" );
EOS

is( tidy($calls), $calls,
    'calls to different functions do not align by default' );

is( tidy( $calls, '-vmc' ),
    <<'EOS', '-vmc aligns calls to different functions' );
is( $count,       3,        "count" );
is_deeply( $list, [ 1, 2 ], "list" );
EOS

is( tidy( $calls, '-vmc', '-sfp' ),
    <<'EOS', '-vmc -sfp also aligns the first args' );
is        ( $count, 3,        "count" );
is_deeply ( $list,  [ 1, 2 ], "list" );
EOS

my $parenless_calls = <<'EOS';
is $count, 3, "count";
is_deeply $list, [ 1, 2 ], "list";
EOS

is( tidy( $parenless_calls, '-vmc' ),
    <<'EOS', '-vmc aligns all args of calls without parens' );
is        $count, 3,        "count";
is_deeply $list,  [ 1, 2 ], "list";
EOS

is( tidy( $parenless_calls, '-vmc', '-vxl=U' ),
    <<'EOS', '-vmc -vxl=U does not align the first args of calls without parens' );
is $count,       3,        "count";
is_deeply $list, [ 1, 2 ], "list";
EOS

is( tidy( <<'IN', '-vmc' ), <<'EOS', '-vmc aligns a first arg before a =>' );
has name => ( is => "ro" );
has_many addresses => ( is => "rw" );
IN
has      name      => ( is => "ro" );
has_many addresses => ( is => "rw" );
EOS

my $postfix = <<'EOS';
warning if $verbose;
usage unless $quiet;
EOS
is( tidy( $postfix, '-vmc' ),
    $postfix, '-vmc does not take a postfix if or unless for a first arg' );

is( tidy( <<'IN', '-vmc' ), <<'EOS', '-vmc aligns method calls' );
$users->add( "bob", 12, "admin" );
$users->remove( "alice", 3, "all" );
IN
$users->add( "bob",      12, "admin" );
$users->remove( "alice", 3,  "all" );
EOS

is( tidy( <<'IN', '-vmc' ), <<'EOS', '-vmc aligns calls after an equals' );
my $first = smallest( $aaa, $b, 1 );
my $second = largest( $c, $dddd, 1 );
IN
my $first  = smallest( $aaa, $b,    1 );
my $second = largest( $c,    $dddd, 1 );
EOS

my $builtins = <<'EOS';
push( @names, "bob", 12 );
unshift( @ages, 3, "alice" );
EOS
is( tidy( $builtins, '-vmc' ),
    $builtins, '-vmc leaves builtin functions alone' );

my $expression = <<'EOS';
$sum =
  $x * angle( $x, $long_name ) +
  $yyyy * distance( $long_name, 1 ) -
  $x * angle( $long_name, 1 );
EOS
is( tidy( $expression, '-vmc', '-l=50' ),
    $expression, '-vmc leaves calls inside an expression alone' );
