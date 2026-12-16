# Test the last index of an array, as in '$#a' or '$#{$r}', in the default
# value of a signature parameter, in named and anonymous subs.  The '#' must
# not start a comment, as it does after a placeholder '$' which starts a
# parameter, as in 'sub h ( $x, $ # unused'.  A second run must not change
# the output.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $source = <<'EOS';
sub f ($x, $y = $#a,
  $z = 0) { $y }
sub g ($x, $y = $#{$r}, $w = [ 1, $#a ]) { $y }
sub h ($x, $ # unused
  ) { $x }
my $k = sub ($x, $y = $#a,
  $z = 0) { $y };
EOS

my @cases = (
    {
        name   => 'default',
        params => [],
        expect => <<'EOS',
sub f ( $x, $y = $#a, $z = 0 ) { $y }
sub g ( $x, $y = $#{$r}, $w = [ 1, $#a ] ) { $y }

sub h (
    $x, $    # unused
  )
{
    $x;
}
my $k = sub ( $x, $y = $#a, $z = 0 ) { $y };
EOS
    },
    {
        name   => 'mangle',
        params => ['-mangle'],
        expect => <<'EOS',
sub f($x,$y=$#a,$z=0){$y}sub g($x,$y=$#{$r},$w=[1,$#a]){$y}sub h($x,$ # unused
){$x}my$k=sub($x,$y=$#a,$z=0){$y};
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
