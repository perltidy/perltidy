# Test that the -html color options are checked.  A color is written as is
# into the style sheet or into html attributes, so that a value such as
# 'red}</style><script>...' in a .perltidyrc could otherwise add a script to
# the page.  Valid colors still work, also for the token types without a
# default color, whose 6 hex digit values were written without a '#'.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

plan tests => 16;

my $source = "my \$x = { a => 1 };    # comment\n";

sub run_perltidy {
    my ( $perltidyrc, @args ) = @_;
    my $html          = q{};
    my $stderr_string = q{};
    my $err           = Perl::Tidy::perltidy(
        argv        => [ '-html', @args ],
        source      => \$source,
        destination => \$html,
        perltidyrc  => \$perltidyrc,
        stderr      => \$stderr_string,
    );
    return ( $err, $html, $stderr_string );
} ## end sub run_perltidy

# Invalid colors, in a config file and on the command line
my $script = '<script>alert(1)</script>';
foreach my $case (
    [ 'config file',  "-hcc='red}</style>$script<style>'\n" ],
    [ 'command line', q{}, qq{-hcbg=white">$script<x} ],
    [ '-nss',         q{}, '-nss', q{-hck=red" onmouseover="alert(1)} ],
  )
{
    my ( $name, $perltidyrc, @args )   = @{$case};
    my ( $err,  $html,       $stderr ) = run_perltidy( $perltidyrc, @args );
    ok( $err, "invalid color, $name: error" );
    like( $stderr, qr/is not a color/, "invalid color, $name: message" );
    unlike( $html, qr/alert/, "invalid color, $name: not written" );
}

# Valid colors
my ( $err, $html, $stderr ) = run_perltidy(
    q{},           '-hcc=00ff00',
    '-hcs=00ff00', '-hck=aqua',
    '-hci=#0a0',   '-hcq=rgb(1, 2, 3)',
    '-hcn=hsl(120deg, 50%, 50%)'
);
like( $html, qr/\.c  \{ color: #00ff00;/, 'hex color' );
like( $html, qr/\.s  \{ color: #00ff00;/, 'hex color, no default color' );
like( $html, qr/\.k  \{ color: aqua;/,    'color name' );
like( $html, qr/\.i  \{ color: #0a0;/,    'short hex color' );
like( $html, qr/\.q  \{ color: rgb\(1, 2, 3\);/,          'rgb() color' );
like( $html, qr/\.n  \{ color: hsl\(120deg, 50%, 50%\);/, 'hsl() color' );
( $err, $html, $stderr ) = run_perltidy( q{}, '-nss', '-hcc=red' );
like( $html, qr/<font color="red"># comment/, 'color attribute' );
