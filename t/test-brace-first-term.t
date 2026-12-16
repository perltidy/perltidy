# Test that a line is not broken between the first term in braces and a
# following ',' or '=>', as in 'sub f { { "a", 1 } }' or 'map { "k$_" => $_
# }, @list'.  At the start of a statement and after map or grep, perl reads
# such braces as an anonymous hash only if it finds the ',' or '=>' on the
# same line as a leading string or word, and otherwise as a block.  A
# second run must not change the output.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $source = <<'EOS';
sub f { { "a", 1 } }
my @m = map { "k$_" => $_ }, 1, 2;
my @n = map {
    # comment
    q(k), $_ }, 1;
EOS

my @cases = (
    {
        name   => 'short lines',
        params => ['-l=12'],
        expect => <<'EOS',
sub f {
    { "a",
        1 }
}
my @m =
  map {
    "k$_" =>
      $_
  }, 1, 2;
my @n =
  map {
   # comment
    q(k), $_
  }, 1;
EOS
    },
    {
        name   => 'extrude',
        params => ['--extrude'],
        expect => <<'EOS',
sub f
{
{
"a",
1
}
}
my@m
=
map
{
"k$_"=>
$_
}
,
1
,
2
;
my@n
=
map
{
# comment
q(k),
$_
}
,
1
;
EOS
    },
);

plan tests => 3 * @cases;

sub tidy {
    my ( $input, @params ) = @_;
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => [ '-npro', @params ],
        source      => \$input,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );
    return ( $output, $errorfile_string );
} ## end sub tidy

foreach my $case (@cases) {
    my @params = @{ $case->{params} };
    my ( $first,  $errors_1 ) = tidy( $source, @params );
    my ( $second, $errors_2 ) = tidy( $first,  @params );
    is( $first,  $case->{expect}, "$case->{name}: first run" );
    is( $second, $case->{expect}, "$case->{name}: second run" );
    ok( !$errors_1 && !$errors_2, "$case->{name}: no error" );
}
