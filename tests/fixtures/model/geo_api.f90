! Cross-file model test, 2/3: re-exports geo_base's types, one renamed.
module geo_api
    use geo_base, only: point_t, base_shape => shape_t, origin
    implicit none
    public
end module geo_api
