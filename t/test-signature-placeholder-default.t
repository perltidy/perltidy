# Test signatures with a bare '$' followed by a punctuation character.
# A placeholder parameter with a default value given by '//=' or '||=', as
# in 'sub foo ( $x, $ //= 1 )', must not become a variable '$/' or '$|',
# which perl rejects in a signature, also when the '$' ends a line (with
# --extrude).  But in a default value, as in 'sub foo ( $sep = $/ )' or
# 'sub foo ( $x = [ 1, $/ ] )', '$/', '$)', '$|' and '$=' are variables.
# A second run must not change the output.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $placeholders = <<'EOS';
sub a1 ( $x, $ //= 3 ) { $x }

sub a2 ( $x, $ ||= 4 ) { $x }

sub a3 ( $x, $//=5, $||=6, @ ) { $x }
EOS

my $default_values = <<'EOS';
sub b1 ( $s = $/, $g = $), $n = $= ) { $s }
sub b2 ( $x = [ 1, $/ ], $y = { k => [ $), $| ] } ) { $x }
my $v = $ / ;
EOS

my @cases = (
    {
        name   => 'placeholders',
        source => $placeholders,
        params => [],
        expect => <<'EOS',
sub a1 ( $x, $ //= 3 ) { $x }

sub a2 ( $x, $ ||= 4 ) { $x }

sub a3 ( $x, $ //= 5, $ ||= 6, @ ) { $x }
EOS
    },
    {
        name   => 'placeholders, mangle',
        source => $placeholders,
        params => ['-mangle'],
        expect => <<'EOS',
sub a1($x,$//=3){$x}sub a2($x,$||=4){$x}sub a3($x,$//=5,$||=6,@){$x}
EOS
    },
    {
        name   => 'placeholders, extrude',
        source => $placeholders,
        params => ['--extrude'],
        expect => <<'EOS',
sub a1
(
$x
,
$
//=
3
)
{
$x
}
sub a2
(
$x
,
$
||=
4
)
{
$x
}
sub a3
(
$x
,
$
//=
5
,
$
||=
6
,
@
)
{
$x
}
EOS
    },
    {
        name   => 'default values',
        source => $default_values,
        params => [],
        expect => <<'EOS',
sub b1 ( $s = $/, $g = $), $n = $= ) { $s }
sub b2 ( $x = [ 1, $/ ], $y = { k => [ $), $| ] } ) { $x }
my $v = $/;
EOS
    },
    {
        name   => 'default values, mangle',
        source => $default_values,
        params => ['-mangle'],
        expect => <<'EOS',
sub b1($s=$/,$g=$),$n=$=){$s}sub b2($x=[1,$/],$y={k=>[$),$|]}){$x}my$v=$/;
EOS
    },
);

plan tests => 2 * @cases;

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
    return $output;
} ## end sub tidy

foreach my $case (@cases) {
    my @params = @{ $case->{params} };
    my $source = $case->{source};
    my $first  = tidy( $source, @params );
    my $second = tidy( $first,  @params );
    is( $first,  $case->{expect}, "$case->{name}: first run" );
    is( $second, $case->{expect}, "$case->{name}: second run" );
}
